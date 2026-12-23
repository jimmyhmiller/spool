(ns spool.deps
  "Resolve a deps.edn into an ordered list of source roots. A reduced
  tools.deps: :paths, :deps (`:git/url`+`:git/sha` / `:local/root` /
  `:mvn/version`), :aliases, :tasks. spool's own keys are :spool/native (shared
  libraries to load), :spool/build, :nrepl/middleware, and :spool/min-version —
  the oldest spool the project or library works on, refused rather than run. Alias maps combine with the reference
  tools.deps semantics (spool.deps.edn, lifted from clojure.tools.deps.edn):
  :extra-deps / :override-deps / :default-deps / :replace-deps (legacy :deps),
  :extra-paths / :replace-paths (legacy :paths), :main-opts.

  The deps walk is breadth-first so a top-level coordinate registers before any
  transitive one (a top-level pin wins). Git deps reuse an existing
  tools.gitlibs checkout ($GRENADINE_GITLIBS_DIR / $GITLIBS / ~/.gitlibs)
  when the JVM toolchain already fetched them, else clone into a sha-immutable
  cache ($SPOOL_GITLIBS_DIR, else a spool/ subdir of the shared cache) across
  projects.
  Maven POMs and jars live in the standard local repository
  (~/.m2/repository; :mvn/local-repo in deps.edn relocates it like tools.deps,
  SPOOL_MAVEN_REPOSITORY or GRENADINE_MAVEN_REPOSITORY supplies an environment
  default) shared with the JVM toolchain
  in both directions. Grenadine expands the dependency tree, builds effective
  POMs, and compares Maven versions; files are fetched by spool itself over
  HTTPS (spool.mvn-http);
  git runs as a subprocess (spool.deps.io/sh, no shell); a jar is a source root read in
  place through its central directory, never extracted (nothing here touches
  the JVM)."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [grenadine.expander :as expander]
            [grenadine.pom :as grenadine.pom]
            [grenadine.require-deps :as required]
            [grenadine.version :as grenadine.version]
            [grenadine.xml :as grenadine.xml]
            [spool.deps.edn :as dedn]
            [spool.deps.declarations :as decl]
            [spool.deps.ext :as ext]
            [spool.deps.min-version :as minv]
            [spool.deps.git :as git]
            [spool.deps.cp :as scp]
            [spool.deps.library :as library :refer [info-roots manifest-info read-edn]]
            [spool.deps.path :refer [abspath canonical-path]]
            [spool.deps.settings :as settings]
            [spool.main.natives :as natives]
            [spool.deps.io :refer [getenv home-dir file-exists? mkdirs! rm-f mv! tmp-dir warn warn-once
                                  sanitize offline?]]
            [spool.mvn-http :as http]))

(defonce ^:private required-state
  (atom {:coordinates {} :namespaces {}}))

(defn- find-file
  "Walk `dir` for the first entry whose NAME satisfies `pred`, returning its
  full path, or nil. Every name at a level is checked before any subdirectory
  below it is descended into, and a symlinked directory is not followed — as
  the `find … -print -quit` this replaces did not."
  [dir pred]
  (let [full #(str dir "/" %)]
    (when-let [entries (seq (spool.host/list-dir dir))]
      (or (some #(when (pred %) (full %)) entries)
          (some #(let [p (full %)]
                   (when (and (spool.host/directory? p) (not (spool.host/symlink? p)))
                     (find-file p pred)))
                entries)))))

;; Progress / informational lines (fetching, using-cache, skipping, added-natives)
;; print only when SPOOL_DEBUG is set — otherwise a routine run (e.g. a ys-generated
;; program pulling a native-declaring lib) barfs them on every invocation. Genuine
;; warnings (an unresolvable dep, a malformed deps.edn) always print via `warn`.
(def ^:dynamic *verbose*
  "True while the CLI's -Sverbose is in effect: the progress lines print for this
  resolution without SPOOL_DEBUG being set for the whole process."
  false)
(defn- info [& xs] (when (or *verbose* (getenv "SPOOL_DEBUG")) (apply warn xs)))

;; --- deps that could not be resolved ------------------------------------------
;; A Maven dep whose download failed used to leave procurement with no root, and
;; the expansion treats no-root as {:manifest :none} — contributing nothing,
;; exactly like the DELIBERATELY tolerant case of a jar with no spool-loadable
;; source. So a declared dependency silently left the classpath and the program
;; failed later somewhere that never mentioned it: a transient fetch failure for
;; org.clojure/spec.alpha surfaced as 55 "connect refused" errors in an nREPL
;; suite, because orchard needed it and never loaded.
;;
;; UNRESOLVABLE IS NOW FATAL, which is what the reference implementation does.
;; tools.deps aborts with "Error building classpath. The following artifacts
;; could not be resolved: …" and exits 1, for a missing artifact and for an
;; unreachable repository alike — verified against Clojure CLI 1.12.5.1654.
;; spool already did this for GIT deps (a tag that does not exist throws); Maven
;; was the outlier.
;;
;; A resolved jar can contain Clojure, compiled Java classes or just resources.
;; Only failure to obtain the artifact is fatal.
;;
;; Collected rather than thrown at the first failure, so the message names every
;; unresolvable dep at once the way tools.deps' does, instead of making you fix
;; them one build at a time.
(def ^:private ^:dynamic *unresolvable* nil)
(defn- note-unresolvable! [coord version detail]
  (when *unresolvable*
    (swap! *unresolvable* conj {:coord coord :version version :detail detail})))
(defn- fail-unresolvable! []
  (when-let [missed (some-> *unresolvable* deref seq)]
    (throw (ex-info
            (str "Error building classpath. The following artifacts could not be resolved:\n"
                 (str/join "\n" (map #(str "  " (:coord %) " " (:version %) " — " (:detail %))
                                     missed)))
            {:unresolved (mapv #(select-keys % [:coord :version :detail]) missed)}))))

;; --- git checkouts ------------------------------------------------------------
;; The cache, tag resolution and the clone itself live in spool.deps.git.
(defn- ensure-git
  "Return a checkout dir for url@sha: spool's cached checkout when complete, else
  an existing tools.gitlibs checkout for `lib`, else a fresh clone into spool's
  cache."
  [lib url sha]
  (let [repo-dir (str (git/gitlibs-dir) "/" (sanitize url))
        dir (str repo-dir "/" sha)]
    (if (git/checkout-complete? dir)
      dir
      (or (git/gitlibs-shared-checkout lib sha)
          (if (offline?)
            (throw (ex-info (str "git dep " lib ": " url " at " sha " is in no local cache: there is no "
                                 dir (when-let [d (git/shared-checkout-dir lib sha)] (str " and no " d))
                                 ". SPOOL_OFFLINE is set.")
                            {:type :spool.deps/git-not-cached :lib lib :url url :sha sha}))
            (do (warn "Cloning: " url " at " (subs sha 0 (min 12 (count sha))))
                (git/fetch-git! url sha repo-dir)))))))

;; --- maven cache ------------------------------------------------------------
;; A library's Maven JAR can carry Clojure source and JVM classes. A :mvn/version coordinate
;; resolves by fetching the JAR (Clojars, then Central) and putting the jar
;; itself on the source roots: the loader reads a namespace or a resource out
;; of it through its central directory, as the JVM reads a jar on the
;; classpath, and nothing is extracted (spool issue #1005). Its pom.xml, read
;; the same way, supplies the transitive deps needed by both languages.
;;
;; JARs live at their standard path in the local Maven repository
;; (~/.m2/repository), so they are shared with JVM Clojure/tools.deps in both
;; directions: an artifact clj already fetched is reused without a download, and
;; one spool fetches is there for clj. The repository location is configured the
;; way tools.deps configures it — the :mvn/local-repo top key of deps.edn (also
;; accepted in an add-deps map); anyone already using it gets the same behavior
;; for free. SPOOL_MAVEN_REPOSITORY supplies the dialect override and
;; GRENADINE_MAVEN_REPOSITORY the shared default. Setting SPOOL_MVNLIBS opts out
;; of sharing entirely: jars are kept under it, in a layout of spool's own.

(def ^:private ^:dynamic *mvn-local-repo*
  "The :mvn/local-repo of the resolution in progress (bound by resolve-project /
  add-deps from their deps.edn / deps map), nil for the default." nil)

(defn- m2-repo-dir
  "The local Maven repository dir. An explicit :mvn/local-repo wins, followed
  by Spool's environment setting, Grenadine's shared setting, then the standard
  ~/.m2/repository. Relative environment overrides resolve against SPOOL_PWD,
  matching :mvn/local-repo and every other project-relative path."
  ([] (m2-repo-dir *mvn-local-repo*
                   (getenv "SPOOL_MAVEN_REPOSITORY")
                   (getenv "GRENADINE_MAVEN_REPOSITORY")
                   (home-dir)
                   (or (getenv "SPOOL_PWD") ".")))
  ([cfg spool-override grenadine-override home base]
   (or cfg
       (when spool-override (abspath base spool-override))
       (when grenadine-override (abspath base grenadine-override))
       (str (or home ".") "/.m2/repository"))))

(def ^:private standard-repos
  ;; in the order of tools.deps, so that a name on Clojars can't hide one of Central
  [["central" "https://repo1.maven.org/maven2"] ["clojars" "https://repo.clojars.org"]])
(def ^:private default-mvn-repos (mapv second standard-repos))
;; The names of the repositories by their addresses. ~/.m2/settings.xml has their
;; passwords and mirrors by name.
(def ^:private repo-names (atom (into {} (map (fn [[id url]] [url id])) standard-repos)))

(def ^:private ^:dynamic *mvn-repos*
  "Repository base URLs consulted in order, bound by resolve-project from the
  merged deps.edn's :mvn/repos ({\"name\" {:url \"…\"}}, the tools.deps key) —
  Central and Clojars first, then custom repos sorted by name for a deterministic
  order. A repository named \"central\" or \"clojars\" replaces that one."
  default-mvn-repos)

(defn- mvn-repo-urls [edn]
  (let [given (:mvn/repos edn)
        repos (for [[id url] (concat (map (fn [[id url]] [id (if (contains? given id) (:url (get given id)) url)]) standard-repos)
                                     (map (fn [[id m]] [id (:url m)]) (sort-by key (apply dissoc given (map first standard-repos)))))
                    :when url]
                [id (str/replace url #"/+$" "")])]
    (swap! repo-names into (map (fn [[id url]] [url id])) repos)
    (vec (distinct (map second repos)))))

(defn- mvn-group [coord] (or (namespace coord) (name coord)))

(defn- maven-path
  [{:keys [group artifact version]} extension]
  (str (str/replace group "." "/") "/" artifact "/" version "/"
       artifact "-" version extension))

;; Fetch URL, a file of one of the repositories, into the file TARGET. A
;; repository can be a folder, with a URL like file:///srv/maven, and can have a
;; mirror and a password in the settings of Maven.
(defn- fetch* [url target]
  (let [[base id] (first (filter (fn [[base _]] (str/starts-with? url (str base "/"))) @repo-names))
        {to :url :keys [username] :as server} (when base (settings/route id base))
        url (if base (str to (subs url (count base))) url)]
    (if-not (str/starts-with? url "file:")
      (let [r (http/fetch* url target (when username server))]
        (if (and (#{401 403} (:status r)) base)
          (assoc r :error (str "HTTP " (:status r)
                               (if username
                                 (str " for the user " username)
                                 (str ". A repository that asks for a password needs a server with the id " (:id server) " in " (settings/path)))))
          r))
      (let [file (java.io.File. (java.net.URI. url))]
        (if (.exists file)
          (do (io/copy file (java.io.File. ^String target)) {:outcome :ok})
          {:outcome :not-found})))))

;; What a repository says of a file, which it has beside it as FILE.sha1.
(defn- sha1-of [path]
  (let [digest (.digest (java.security.MessageDigest/getInstance "SHA-1")
                        (java.nio.file.Files/readAllBytes (.toPath (java.io.File. ^String path))))]
    (apply str (map #(format "%02x" %) digest))))

(def ^:private ^:dynamic *procure-memo* nil)
(defn- memoized [k f]
  (if *procure-memo*
    (if-let [e (find @*procure-memo* k)]
      (val e)
      (let [v (f)] (swap! *procure-memo* assoc k v) v))
    (f)))

;; --- snapshots -----------------------------------------------------------------
;; What a repository has as 1.0-SNAPSHOT changes. It is asked once a day, or with
;; -Sforce, whether it has a newer one than the file here, and keeps each under
;; the time when it was made. A file beside ours is as old as the last question.
(def ^:private ^:dynamic *force* false)
(def ^:private printing (Object.))
(def ^:private day-ms 86400000)
(defn- snapshot? [path] (str/includes? path "-SNAPSHOT/"))
(defn- modified [path] (.lastModified (java.io.File. ^String path)))
(defn- asked [target] (str target ".spool-asked"))
(defonce ^:private asked-now (atom #{}))        ; those that this process has asked about

(defn- have?
  "Whether the file TARGET is here, and is not a snapshot to ask about again."
  [target]
  (and (file-exists? target)
       (or (not (snapshot? target)) (offline?) (contains? @asked-now target)
           (and (not *force*)
                (< (- (System/currentTimeMillis) (max (modified target) (modified (asked target)))) day-ms)))))

(declare fetch-text)
(defn- snapshot-metadata
  "What REPO says of the version in the folder FOLDER of a snapshot: when it was
  :updated, in milliseconds, and the :names of its files by extension. Nil if it
  does not have that version."
  [repo folder]
  (memoized [:snapshot repo folder]
    (fn []
      (when-let [text (fetch-text (str repo "/" folder "/maven-metadata.xml"))]
        (let [root (grenadine.xml/parse text)
              children (fn [node tag] (filter #(and (map? %) (= tag (:tag %))) (:content node)))
              child (fn [node tag] (first (children node tag)))
              content (fn [node] (when node (str/trim (apply str (filter string? (:content node))))))
              versioning (child root :versioning)
              artifact (content (child root :artifactId))
              version (content (child root :version))
              snapshot (child versioning :snapshot)
              updated (content (child versioning :lastUpdated))
              ;; repositories from before Maven 3 have one name for all files
              stamp (when-let [t (content (child snapshot :timestamp))]
                      (str (str/replace version #"SNAPSHOT$" "") t "-" (content (child snapshot :buildNumber))))
              listed (for [v (children (child versioning :snapshotVersions) :snapshotVersion)
                           :when (nil? (child v :classifier))]
                       [(content (child v :extension)) (content (child v :value))])]
          {:updated (if (re-matches #"\d{14}" (or updated ""))
                      (.getTime (.parse (doto (java.text.SimpleDateFormat. "yyyyMMddHHmmss") (.setTimeZone (java.util.TimeZone/getTimeZone "UTC"))) updated))
                      Long/MAX_VALUE)
           :names (into {} (map (fn [[extension value]] [extension (str artifact "-" value "." extension)]))
                        (or (seq listed) (when stamp [["jar" stamp] ["pom" stamp]])))})))))

(defn- remote-path
  "The path in REPO of the file whose path here is RELATIVE."
  [repo relative]
  (if-not (snapshot? relative)
    relative
    (let [at (str/last-index-of relative "/") folder (subs relative 0 at)
          named (get (:names (snapshot-metadata repo folder)) (subs relative (inc (str/last-index-of relative "."))))]
      (if named (str folder "/" named) relative))))

(defn- download!
  "Fetch the file RELATIVE of the repository at REPO into TARGET, and check it
  against its SHA-1 if the repository has one. TARGET appears only when the whole
  file is there. Returns what http/fetch* does."
  [repo relative target]
  (let [url (str repo "/" (remote-path repo relative))
        part (str target ".part-" (System/nanoTime) "-" (rand-int 100000))
        part-sum (str part ".sha1")]
    (mkdirs! (subs target 0 (str/last-index-of target "/")))
    (try
      (let [r (fetch* url part)]
        (if-not (= :ok (:outcome r))
          r
          (let [sum? (= :ok (:outcome (fetch* (str url ".sha1") part-sum)))
                expected (when sum? (str/lower-case (or (re-find #"[0-9a-fA-F]{40}" (slurp part-sum)) "")))]
            (cond
              (and (seq expected) (not= expected (sha1-of part)))
              {:outcome :failed :error (str "the SHA-1 of " url " is not " expected)}
              (or (mv! part target) (file-exists? target))
              (do (when (seq expected) (mv! part-sum (str target ".sha1"))) r)
              :else {:outcome :failed :error (str "could not write " target)}))))
      (finally (rm-f part) (rm-f part-sum)))))

(defn- repo-failure
  "Why REPO's fetch result R failed, for the unresolvable message — nil when the
  repo simply answered that it has no such artifact."
  [repo r]
  (when-not (= :not-found (:outcome r))
    (str repo " — "
         (or (:error r)
             (when (:status r) (str "HTTP " (:status r)))
             (name (:outcome r))))))

(defn- refresh!
  "Fetch the snapshot TARGET, which is here, again if a repository has a newer one.
  One that was made here stays while it is the newest."
  [relative target]
  (let [folder (subs relative 0 (str/last-index-of relative "/"))]
    (doseq [repo *mvn-repos*
            :let [{:keys [updated]} (try (snapshot-metadata repo folder)
                                         (catch clojure.lang.ExceptionInfo e (warn "Kept " target ": " (ex-message e)) nil))]
            :when (and updated (> updated (modified target)))]
      (let [r (download! repo relative target)]
        (if (= :ok (:outcome r))
          (when (str/ends-with? relative ".jar") (locking printing (warn "Downloaded: " relative " from " repo)))
          (warn "Kept " target ": " (or (repo-failure repo r) "the repository does not have it"))))))
  (swap! asked-now conj target)
  (spit (asked target) "")
  {:path target})

(defn- fetch-now
  "What fetch-from-repos answers, in this thread."
  [relative target]
  (cond
    (have? target) {:path target}
    (file-exists? target) (refresh! relative target)
    (offline?) {:reason (str "not in the local Maven repository: there is no " target ", and SPOOL_OFFLINE is set")}
    :else
    ;; A repository that failed has not said that it lacks the file.
    (loop [repos *mvn-repos* errors []]
      (if-let [repo (first repos)]
        (let [r (download! repo relative target)]
          (if (= :ok (:outcome r))
            (do (when (str/ends-with? relative ".jar")
                  (locking printing (warn "Downloaded: " relative " from " repo)))
                {:path target})
            (recur (rest repos) (if-let [failure (repo-failure repo r)] (conj errors failure) errors))))
        {:reason (if (seq errors)
                   (str "could not be fetched: " (str/join "; " errors))
                   (str "not found in any repository (tried " (str/join ", " *mvn-repos*) ")"))}))))

;; The files that are being fetched before the expansion asks for them: an atom of
;; target -> future, during a resolution.
(def ^:private ^:dynamic *in-flight* nil)
(def ^:private transfers (java.util.concurrent.Semaphore. 16))

(defn- fetch-from-repos
  "RELATIVE from the first of *mvn-repos* that has it into TARGET. Returns
  {:path target}, or {:reason why} if it can't be had."
  [relative target]
  (if-let [f (some-> *in-flight* deref (get target))]
    @f
    (fetch-now relative target)))

(defn- prefetch!
  "Begin to fetch RELATIVE into TARGET, unless it is there or on its way."
  [relative target]
  (when (and *in-flight* (not (contains? @*in-flight* target)) (not (have? target)))
    (swap! *in-flight* assoc target
           (future (.acquire ^java.util.concurrent.Semaphore transfers)
                   (try (fetch-now relative target)
                        (finally (.release ^java.util.concurrent.Semaphore transfers)))))))

(defn- fetch-text
  "The text at URL, or nil if there is none."
  [url]
  (let [target (str (tmp-dir) "/spool-mvn-meta-" (System/nanoTime) "-" (rand-int 100000) ".xml")
        r (fetch* url target)]
    (try
      (case (:outcome r)
        :ok (slurp target)
        :not-found nil
        (throw (ex-info (str "Cannot fetch " (repo-failure url r)) {:type :spool.deps/not-fetched :url url})))
      (finally (rm-f target)))))

(defn- mvn-http-host
  "The host map grenadine.repo asks for: a GET that answers a text."
  []
  {:http-get
   (fn [url]
     (when (offline?)
       (throw (ex-info (str "Cannot ask " url " for versions: SPOOL_OFFLINE is set. Name an exact :mvn/version.")
                       {:type :spool.deps/offline :url url})))
     (if-let [text (fetch-text url)] {:status 200 :body text} {:status 404}))
   :bytes->utf8 identity})

(defn- pom-text
  "Return a POM as text, sharing the standard Maven repository with tools.deps."
  [coords]
  (let [relative (maven-path coords ".pom")
        target (str (m2-repo-dir) "/" relative)
        {:keys [path reason]} (fetch-from-repos relative target)]
    (if path
      (slurp path)
      (throw
       (ex-info
        (str "POM not found: " (:group coords) "/" (:artifact coords)
             " " (:version coords) ": " reason)
        {:type :spool.deps/pom-not-found
         :coords coords})))))

(defn- jar-path
  "The path of ENTRY inside the jar at JAR, as the loader spells it: the JVM's
  jar: URL, which slurp, io/reader and spool.host/jar-entry-string all read."
  [jar entry]
  (str "jar:file:" jar "!/" entry))

(defn- jar-path? [p] (str/starts-with? (str p) "jar:file:"))

(defn- archive-or-note!
  "The jar's path when `jar` is a whole zip archive — an END record and every
  central-directory header that read — else nil after recording the artifact
  as unresolvable. The jar is on disk but cannot be read (a cut download, a
  file that is not a jar, a full disk) — a failure to OBTAIN the artifact, not
  a skip. Left silent, the resolution completes without the dep's root and
  the cpcache persists the degraded roots until the project's .spool is
  deleted by hand; refusing here fails it before anything is cached."
  [jar coord version]
  (if (spool.host/zip-archive? jar)
    jar
    (do (note-unresolvable! coord version
                            (str jar " is not a whole zip archive (a cut download, or not a jar); delete it to fetch it again"))
        nil)))

(defn- jar-place
  "Where the jar of COORD is in a repository, and its path here."
  [coord version]
  (let [relative (maven-path {:group (mvn-group coord) :artifact (name coord) :version version} ".jar")]
    [relative (if-let [legacy (getenv "SPOOL_MVNLIBS")]
                (str legacy "/" (sanitize (str coord)) "/" (sanitize version) "/" (name coord) "-" version ".jar")
                (str (m2-repo-dir) "/" relative))]))

(defn- prefetch-libs!
  "Begin to fetch what the expansion will ask about these [lib coordinate] pairs."
  [entries]
  (when (and *in-flight* (not (offline?)))
    (doseq [[lib {:mvn/keys [version]}] entries
            :when (and (string? version) (not= lib 'org.clojure/clojure) (re-matches #"[\w.+-]+" version))]
      (let [pom (maven-path {:group (mvn-group lib) :artifact (name lib) :version version} ".pom")
            [relative jar] (jar-place lib version)]
        (prefetch! pom (str (m2-repo-dir) "/" pom))
        (prefetch! relative jar)))))

(defn- ensure-maven
  "Ensure coord@version's JAR is in the local Maven repository (reusing one the
  JVM toolchain already fetched; downloading from Clojars then Central when
  absent) and answer the jar's path, which is the dependency's source root:
  the loader reads it in place. Returns nil after recording the artifact as
  unresolvable (absent from every repo, fetch failures, or a jar that is not a
  whole archive) — the expansion reports every one and aborts at its end."
  [coord version]
  (let [[relative jar] (jar-place coord version)]
    (if (have? jar)
      (do (when-not (getenv "SPOOL_MVNLIBS") (info "using " relative " from the local Maven repository"))
          (archive-or-note! jar coord version))
      (let [{:keys [path reason]} (fetch-from-repos relative jar)]
        (if path
          (archive-or-note! jar coord version)
          (do (note-unresolvable! coord version reason) nil))))))

(defn- raw-pom-deps-from
  "Transitive deps read from a pom.xml — as a deps map so the expansion walks
  them like any other. Repository Maven deps use Grenadine effective POMs; this
  reads whatever the jar itself packages, for a local jar whose Maven
  coordinates are unknown and for a dep whose effective POM wouldn't build. It
  skips a dependency it can't read a literal version for rather than failing."
  [pom]
  (when-let [xml (if (jar-path? pom)
                   (spool.host/jar-entry-string pom)
                   (when (file-exists? pom) (slurp pom)))]
    (decl/pom-xml-deps xml)))

(defn- jar-root?
  "Is `root` a jar rather than a directory? The loader reads a .jar/.zip root
  in place; every other root is a directory."
  [root]
  (let [r (str/lower-case (str root))]
    (and (or (str/ends-with? r ".jar") (str/ends-with? r ".zip"))
         (not (spool.host/directory? root)))))

(defn- has-clj-source?
  "Does this jar contain Clojure source? Used by source-only resolution."
  [root]
  (let [source? #(or (str/ends-with? % ".clj") (str/ends-with? % ".cljc"))]
    (boolean (if (jar-root? root)
               (some source? (spool.host/zip-entry-names root))
               (find-file root source?)))))

;; --- coordinate skips + normalization ----------------------------------------
;; A .cljc library can declare ClojureScript for its :cljs branch. Keep
;; that toolchain off the transitive path, but honor an explicit dependency
;; on the compiler and the Clojure namespaces in its jar.
;; Clojure is built in. Resolve a named Maven release for its spec dependencies
;; and resources such as clojure/core.clj.
(defn- skip-dep? [lib spec scope]
  (or (and (= scope :transitive) (= lib 'org.clojure/clojurescript))
      (and (= lib 'org.clojure/clojure) (not (:mvn/version spec)))))

(defn- maven-jar-path [lib version]
  (str (m2-repo-dir) "/" (str/replace (mvn-group lib) "." "/") "/" (name lib) "/" version
       "/" (name lib) "-" version ".jar"))

(defn- default-clojure
  "The coordinate of Clojure for a project that names none, as the root deps.edn
  of the Clojure CLI supplies one: from the local Maven repository the release
  that this runtime has its line numbers from, or the newest one of 1.12, or nil."
  []
  (let [dir (str (m2-repo-dir) "/org/clojure/clojure")
        found (filter #(and (re-matches #"1\.12\.\d+" %)
                            (file-exists? (maven-jar-path 'org.clojure/clojure %)))
                      (when (file-exists? dir) (.list (java.io.File. dir))))]
    (when (seq found)
      {:mvn/version (if (some #{"1.12.0"} found) "1.12.0" (reduce #(if (neg? (grenadine.version/compare-versions %1 %2)) %2 %1) found))})))

(defn- absolutize-local [spec base-dir]
  (if (and (map? spec) (:local/root spec))
    (update spec :local/root #(abspath base-dir %))
    spec))

(defn- filter-deps
  "Normalize a raw child/top deps map into expansion entries: drop intrinsics
  and obsolete :spool/module coords, absolutize :local/root against the
  declaring project's dir. A nil coordinate survives (an alias's :default-deps
  may fill it during expansion)."
  [deps base-dir scope]
  (let [entries (into []
                      (mapcat (fn [[lib spec]]
                                (cond
                                  (skip-dep? lib spec scope) nil
                                  (:spool/module spec)
                                  (do (info "skipping janet dependency " lib " (:spool/module is obsolete on Chez)") nil)
                                  :else [[lib (absolutize-local spec base-dir)]])))
                      deps)]
    (prefetch-libs! entries)
    entries))

(defn- known-coord? [coord]
  (try (some? (ext/coord-type coord)) (catch :default _ false)))

(defn- warn-unsupported [lib coord]
  (warn "skipping unsupported coordinate " lib " " (pr-str coord)
        "\n  a dependency needs one of:"
        "\n    {:mvn/version \"1.2.3\"}                              a Maven artifact"
        "\n    {:git/url \"https://…\" :git/sha \"<full-sha>\"}       an explicit git repo"
        "\n    {:git/sha \"<full-sha>\"} on io.github.OWNER/REPO     a git repo by host-prefixed name"
        "\n    {:git/tag \"v1.2\" :git/sha \"<short-sha>\"}           a git repo pinned by tag + sha prefix"
        "\n    {:local/root \"../path\"}                             a directory (or jar) on disk"))

;; --- coordinate extensions ----------------------------------------------------
;; The :mvn / :git / :local coordinate types implement the spool.deps.ext SPI
;; over spool's procurement (ensure-maven / ensure-git / local dirs). Procurement
;; is memoized per resolution (*procure-memo*).


;; Class files are executable inputs. Follow their dependencies by default.
(def ^:private ^:dynamic *jvm-deps* true)

(defn- effective-pom-deps
  "Build a Maven dependency map from Grenadine's effective POM model. Parent
  inheritance, properties, dependency management, BOM imports, and exclusions
  have already been resolved by Grenadine.

  nil when the effective POM can't be built — the .pom isn't in the repository
  and can't be fetched (a hand-installed jar, or an offline machine), or the POM
  names something Grenadine won't guess at, such as a version that stays
  `${unresolved}` because it is set in a profile. Grenadine asserts every
  declared coordinate before spool filters by scope, so a test-scoped dependency
  spool drops anyway can be what makes a POM unmodellable. A nil sends the caller
  to whatever pom.xml the jar itself carries; the alternative, failing the whole
  resolution over a dependency that may not even be reachable, is worse.

  quiet? suppresses the fallback warning, for a caller that has its own answer
  for a missing POM and so is not degrading — the Clojure spec substitution
  below reads this way and would otherwise warn on every offline resolution
  about a jar spool never loads."
  ([lib coord] (effective-pom-deps lib coord false))
  ([lib coord quiet?]
  (memoized
   [:effective-pom lib (ext/dep-id lib coord)]
   (fn []
     (let [coords {:group (mvn-group lib)
                   :artifact (name lib)
                   :version (:mvn/version coord)}
           effective (try (grenadine.pom/effective-pom coords pom-text)
                          (catch :default e
                            (when-not quiet?
                              (warn "no effective POM for " lib " "
                                    (:mvn/version coord) ": " (ex-message e)
                                    "\n  falling back to the pom.xml in its jar;"
                                    " transitive deps may be incomplete"))
                            nil))]
       (when effective
         (into
          {}
          (keep
           (fn [{:keys [group artifact version scope optional exclusions]}]
             (when (and group artifact version
                        (not (#{"test" "provided" "system"} scope))
                        (not optional))
               [(symbol group artifact)
                (cond-> {:mvn/version version}
                  (seq exclusions)
                  (assoc :exclusions
                         (set
                          (map
                           (fn [{:keys [group artifact]}]
                             (symbol group artifact))
                           exclusions))))])))
          (:deps effective))))))))

(defmethod ext/coord-type-keys :mvn [_] #{:mvn/version})
(defmethod ext/coord-type-keys :git [_] #{:git/url :git/sha :git/tag})
(defmethod ext/coord-type-keys :local [_] #{:local/root})

(defmethod ext/dep-id :mvn [_ coord] (select-keys coord [:mvn/version]))
(defmethod ext/dep-id :git [_ coord] (select-keys (git/git-coord coord) [:git/url :git/sha :git/tag]))
(defmethod ext/dep-id :local [_ coord] {:local/root (canonical-path (:local/root coord))})

;; What names a version in the dependency tree: the Maven version, the git tag
;; if the coordinate is pinned by one (else the sha, shortened the way git
;; prints it), the directory for a local root.
(defmethod ext/coord-summary :mvn [lib coord] (str lib " " (:mvn/version coord)))
(defmethod ext/coord-summary :git [lib coord]
  (let [coord (git/git-coord coord)
        sha (:git/sha coord)]
    (str lib " " (or (:git/tag coord)
                     (when sha (subs sha 0 (min 7 (count sha))))))))
(defmethod ext/coord-summary :local [lib coord] (str lib " " (:local/root coord)))

(defn- clojure-info
  "Like mvn-info for Clojure itself. Nothing has to be there, as a program runs
  without its jar and without what that depends on."
  [lib {:mvn/keys [version] :as coord}]
  (let [jar (maven-jar-path lib version)]
    (if (and (file-exists? jar) (spool.host/zip-archive? jar))
      {:root jar :manifest :mvn
       :deps (into {} (filter (fn [[dep spec]] (file-exists? (maven-jar-path dep (:mvn/version spec)))))
                   (effective-pom-deps lib coord true))}
      {:root nil :manifest :none})))

(defn- mvn-info [lib coord]
  (memoized [:info lib (ext/dep-id lib coord) (boolean *jvm-deps*)]
    (fn []
     (if (= lib 'org.clojure/clojure)
      (clojure-info lib coord)
      (let [root (ensure-maven lib (:mvn/version coord))]
        (cond
          (nil? root) {:root nil :manifest :none}
          ;; Source-only callers still need the jar for io/resource.
          (and (not *jvm-deps*) (not (has-clj-source? root))) {:root root :manifest :mvn}
          ;; :pom is the fallback children-of reaches for when the effective POM
          ;; can't be built — not every jar carries one, and the ones that do
          ;; predate their own dependencyManagement, so it is second choice.
          :else {:root root :manifest :mvn
                 :deps (effective-pom-deps lib coord)
                 :pom (jar-path root (str "META-INF/maven/" (mvn-group lib) "/"
                                          (name lib) "/pom.xml"))}))))))

(defn- git-info [lib coord]
  (memoized [:info lib (ext/dep-id lib coord)]
    (fn []
      (let [coord (git/git-coord coord)
            url (or (:git/url coord) (git/infer-git-url lib)
                    (throw (ex-info
                             (str "git dep " lib " has no :git/url and none could be inferred "
                                  "from its lib name. Add :git/url, or name the coordinate after "
                                  "its host, e.g. io.github.OWNER/REPO for a GitHub repo.")
                             {:lib lib :coord coord})))
            sha (git/resolve-git-sha lib url coord)
            checkout (ensure-git lib url sha)
            root (if-let [r (:deps/root coord)] (str checkout "/" r) checkout)]
        (assoc (manifest-info root) :sha sha :url url :checkout checkout)))))

(defn- local-info [lib coord]
  (memoized [:info lib (ext/dep-id lib coord)]
    (fn []
      (let [path (:local/root coord)]
        (when-not (file-exists? path)
          (throw (ex-info (str "Local lib " lib " not found: " path)
                          {:type :spool.deps/local-not-found :lib lib :path path})))
        (if (and (str/ends-with? path ".jar") (not (spool.host/directory? path)))
          ;; a jar local root is read in place, like a Maven jar; the pom it
          ;; packages, if any, is the first META-INF/**/pom.xml entry
          (if (archive-or-note! path lib path)
            (let [pom (some #(when (and (str/starts-with? % "META-INF/")
                                        (str/ends-with? % "/pom.xml"))
                               (jar-path path %))
                            (spool.host/zip-entry-names path))]
              {:root path :manifest :mvn :pom pom})
            {:root nil :manifest :none})
          (manifest-info path))))))

(defmethod ext/coord-info :mvn [lib coord] (mvn-info lib coord))
(defmethod ext/coord-info :git [lib coord] (git-info lib coord))
(defmethod ext/coord-info :local [lib coord] (local-info lib coord))

(defn- children-of [{:keys [root manifest edn pom deps]}]
  (cond
    (nil? root) []
    (= manifest :deps-edn) (filter-deps (:deps edn) root :transitive)
    (and (= manifest :mvn) deps) (filter-deps deps root :transitive)
    ;; the pom.xml the jar packages, when no effective POM could be built
    ;; from a .pom beside it: a jar: path, which raw-pom-deps-from reads out
    ;; of the archive and answers nil for when the jar holds none
    (and (= manifest :mvn) pom) (filter-deps (raw-pom-deps-from pom) root :transitive)
    :else []))

(defmethod ext/coord-deps :mvn [lib coord] (children-of (mvn-info lib coord)))
(defmethod ext/coord-deps :git [lib coord] (children-of (git-info lib coord)))
(defmethod ext/coord-deps :local [lib coord] (children-of (local-info lib coord)))

;; version comparison: Maven versions order by ComparableVersion semantics;
;; git shas by commit ancestry when determinable from an existing clone. Any
;; other pairing has no order — the expansion warns and keeps the already-
;; selected coordinate (tools.deps throws instead; spool prefers resolving with
;; the first-seen version over failing the whole resolution).
(defmethod ext/compare-versions [:mvn :mvn] [_ x y]
  (grenadine.version/compare-versions
   (:mvn/version x)
   (:mvn/version y)))

(defmethod ext/compare-versions [:git :git] [lib x y]
  (let [xi (git-info lib x) yi (git-info lib y)
        xs (:sha xi) ys (:sha yi)]
    (cond
      (= xs ys) 0
      :else
      (let [in (fn [dir] (cond (git/git-ancestor? dir xs ys) -1
                               (git/git-ancestor? dir ys xs) 1))]
        (or (in (:checkout xi)) (in (:checkout yi))
            (throw (ex-info (str "No known ancestor relationship between git versions for " lib)
                            {:lib lib :x x :y y})))))))

;; --- dependency expansion --------------------------------------------------

(defn- base-lib
  [lib]
  (let [lib-name (first (str/split (name lib) #"\$"))]
    (symbol (namespace lib) lib-name)))

(defn- expansion-warning
  [{:keys [warning lib coordinate selected candidate message]}]
  (case warning
    :unsupported-coordinate
    (warn-unsupported lib coordinate)

    :versions-not-comparable
    (warn "version conflict for " lib ": keeping " (pr-str selected)
          " over " (pr-str candidate) " (" message ")")

    (warn (pr-str warning))))

;; --- reconciliation ---------------------------------------------------------
;; Dependencies are resolved as a TREE (resolve-deps' BFS, which visits each
;; coordinate once) and then reconciled into a definitive, de-duplicated set —
;; one place, not ad-hoc per call site. dedup-by keeps the first item per key,
;; order preserved; it dedups source roots (by path), native libraries (by
;; identity) and the :allow-dynamic list (by name), so an app pulling two libs
;; that declare the same shared object (e.g. libcrypto via both http-client and
;; the ring adapter) includes and loads it ONCE.
(defn- dedup-by [key xs]
  (second (reduce (fn [[seen acc] x]
                    (let [k (key x)]
                      (if (contains? seen k) [seen acc] [(conj seen k) (conj acc x)])))
                  [#{} []] xs)))

(defn- absolutize-coords
  "An :override-deps / :default-deps map with each :local/root made absolute
  against BASE-DIR; nil stays nil."
  [coords base-dir]
  (some->> coords (map (fn [[l c]] [l (absolutize-local c base-dir)])) (into {})))

(defn- expand
  "Run the tools.deps expansion engine over the TOP entries with spool's
  coordinate extensions."
  [top override-deps default-deps trace?]
  (expander/expand-deps
   top
   {:coord-id ext/dep-id
    :coord-deps ext/coord-deps
    :compare-versions ext/compare-versions
    :known-coordinate? known-coord?
    :base-lib base-lib
    :override-deps override-deps
    :default-deps default-deps
    :trace? trace?
    :on-warning expansion-warning}))

(defn- selected-infos
  "The coord-info of every selected library that procured a root, in ORDER,
  each tagged with its :lib."
  [libmap order]
  (keep (fn [lib]
          (when-let [coord (get libmap lib)]
            (let [info (ext/coord-info lib coord)]
              (when (:root info) (assoc info :lib lib)))))
        order))

;; --- precedence --------------------------------------------------------------
;; What a library declares is overridden by whatever depends on it: the project
;; over library A, A over the library B it depends on, the same way the project's
;; deps.edn overrides the user's. The expansion's inclusion order is breadth-first,
;; which puts a dependent ahead of its dependencies almost always — but not when
;; the project names B itself ahead of A, and then B's declarations won over A's.
;; So the declarations are read from the selected libraries re-ordered
;; dependents-first (stable otherwise), and every first-wins reconciliation of a
;; :spool/native or :spool/provides downstream reads closest-first. The source
;; roots keep the expansion's order, which is the classpath tools.deps computes:
;; precedence between declarations is no reason to move a namespace's root.

(defn- selected-children
  "lib -> the selected libraries its coordinate depends on. coord-deps re-reads
  what the expansion just procured (sharing *procure-memo*), so it fetches
  nothing; a coordinate it cannot answer for contributes no edges."
  [libmap]
  (into {}
        (for [[lib coord] libmap]
          [lib (into []
                     (comp (map first) (filter #(contains? libmap %)) (remove #{lib}))
                     (try (ext/coord-deps lib coord) (catch :default _ nil)))])))

(defn- release-root
  "LIB's root when its selected coordinate is a Maven release (not a SNAPSHOT)."
  [libmap {:keys [lib root]}]
  (let [v (:mvn/version (get libmap lib))]
    (when (and (string? v) (not (str/ends-with? v "-SNAPSHOT")))
      root)))

(defn- resolution
  "resolve-deps' answer, collected from the selected libraries' INFOS (in the
  expansion's order, the classpath's) and, for the declarations a closer library
  overrides, DECL-INFOS (the same libraries dependents-first)."
  [infos decl-infos libmap expansion graph]
  (merge
   (library/declarations infos decl-infos)
   {:roots (vec (mapcat info-roots infos))
    ;; The roots that are Maven RELEASE artifacts: a released version is
    ;; never republished under the same path, so the loader may key its
    ;; entries by the jar's stat instead of reading them on every start. A
    ;; SNAPSHOT is republished in place and is left out.
    :immutable-roots (vec (keep #(release-root libmap %) infos))
    :libs libmap
    :trace (:trace expansion)
    ;; The edges -Sgraph renders. Their labels come from :libs above, which
    ;; is the mediated map — a library reached through two parents is
    ;; labelled with the version that won.
    :graph graph}))

(defn resolve-deps
  "Expand a deps map through the tools.deps expansion engine, then collect the
  selected libraries' source roots, :spool/native and :spool/provides declarations
  in stable first-inclusion order. Returns {:roots [...] :natives [...]
  :allow-dynamic [...] :min-versions [...] :provides [...] :prep [...]
  :libs {lib coord}} — :libs is the tools.deps lib map (selected coordinate per
  library).

  `opts` carries the alias-combined coordinate maps applied at every node like
  tools.deps: :override-deps replaces a lib's coordinate wherever it appears
  (top-level or transitive); :default-deps supplies one where a dependent left
  the coordinate nil. With :trace? the result also carries the expansion
  :trace — {:log [node …] :vmap version-map}, the tools.deps trace shape, which
  dep-tree-lines renders and trace-edn-string writes out. With :jvm-deps? false,
  jars with no Clojure source are leaves. A nested call that doesn't pass
  the key inherits the outer value."
  ([deps base-dir] (resolve-deps deps base-dir nil))
  ([deps base-dir {:keys [override-deps default-deps trace? graph? jvm-deps?] :as opts}]
   ;; A nested resolve-deps inherits the outer atom, so the summary is printed
   ;; ONCE by whichever frame created it rather than once per level.
   (let [outermost? (nil? *unresolvable*)]
   (binding [*procure-memo* (or *procure-memo* (atom {}))
             *unresolvable* (or *unresolvable* (atom []))
             *in-flight* (or *in-flight* (atom {}))
             *jvm-deps* (if (contains? opts :jvm-deps?) (boolean jvm-deps?) *jvm-deps*)]
     (let [top (filter-deps deps base-dir :direct)
           top (if (or (empty? top) (contains? deps 'org.clojure/clojure)) top
                 (if-let [coord (default-clojure)] (conj top ['org.clojure/clojure coord]) top))
           override-deps (absolutize-coords override-deps base-dir)
           default-deps (absolutize-coords default-deps base-dir)
           expansion (expand top override-deps default-deps trace?)
           libmap (:libs expansion)
           ;; The SELECTED-edge graph -Sgraph renders: parent -> child over the
           ;; coordinates that won, which is a different question from :trace,
           ;; whose log carries every decision including the losing ones.
           ;; coord-deps is the same procurement the expansion just did and
           ;; shares its *procure-memo*, so walking it again re-fetches nothing.
           graph (when graph?
                   ((requiring-resolve 'grenadine.tree/dependency-graph)
                    top libmap ext/coord-deps))
           children (selected-children libmap)
           infos (selected-infos libmap (:order expansion))
           by-lib (into {} (map (juxt :lib identity)) infos)
           decl-infos (keep by-lib (decl/dependents-first (map :lib infos) children))]
       (when outermost? (fail-unresolvable!))
       (assoc (resolution infos decl-infos libmap expansion graph)
              :descendants (decl/descendants-by-lib children)))))))

;; --- resolved-roots cache (.spool/cpcache) -----------------------------------
;; tools.deps calls this .cpcache: the resolved classpath keyed on a content
;; hash of the inputs, so a warm run skips dep-graph expansion (POM parsing,
;; version selection, gitlib probing) entirely. The key folds in everything the
;; expansion reads, so changing any of it misses automatically:
;;   - the project deps.edn bytes
;;   - the user deps.edn bytes, or an explicit "absent/skipped" marker
;;     (SPOOL_NO_USER_DEPS / :repro?)
;;   - the active alias set (-M:alias must not share a no-alias entry)
;;   - the runtime version (the same source the AOT cache keys on)
;;   - every :local/root dep's deps.edn bytes (editing a local dep invalidates)
;; Gated the same way the AOT namespace cache is: SPOOL_AOT_CACHE. The dev
;; bin/spool exports SPOOL_AOT_CACHE=0, so source-mode dev never caches — a
;; volatile compiler re-expands every run, same posture as a fasl cache would
;; take. No gate (e.g. a non-binary running with the cache explicitly off) means
;; we cannot safely tell one runtime from another, so the cache stays off.
;;
;; The cache sits AFTER fetch/resolution: a miss runs the full resolve-deps
;; (which fetches missing deps over the network) and then writes; a hit never
;; touches the network. On a hit every cached path is checked to still exist on
;; disk — a pruned gitlib checkout or a deleted jar is a miss, not an
;; error. A corrupt or unreadable cache file is a miss too, never an error.


(defn- cpcache-enabled?
  "Same posture as the AOT namespace cache: ON by default, OFF under
  SPOOL_AOT_CACHE=0/false/no/off (which the dev bin/spool sets). Reachable from
  Clojure because the host already reads it, so no new host seam is needed."
  []
  (let [e (getenv "SPOOL_AOT_CACHE")]
    (if (and (string? e) (pos? (count e)))
      (not (#{"0" "false" "no" "off"} (str/lower-case e)))
      true)))

(defn- slurp-quiet
  "slurp that returns nil for a missing file instead of throwing, for the cache
  key (a deleted local deps.edn folds in as empty, which still moves the key)."
  [p]
  (when (file-exists? p) (slurp p)))

(defn- cpcache-file-key
  "Filename-safe key for the cache entry: spool's own hash of the material. The
  hash only NAMES the file — a collision cannot serve a wrong entry, because
  cpcache-hit? requires the stored material to equal the current one exactly.
  That equality is also what makes the key content-exact (a same-length edit
  moves it), the trap a sampled or truncated hash walks into. No subprocess, no
  temp file: an earlier draft shelled to shasum, which minimal Linux images may
  not carry and which costs a spawn on the path this cache exists to shave."
  [material]
  (str "k" (bit-and (hash material) 0x7fffffff)))

(defn- local-deps-edn-paths
  "The deps.edn files of every :local/root coordinate reachable from `deps`
  (absolutized against base-dir), transitively. Each local dep's own :local/root
  deps are followed so a whole local subgraph folds into the cache key; a jar or
  missing deps.edn contributes nothing. The walk is bounded by the set of dirs
  visited, so a local cycle terminates."
  [deps base-dir]
  (letfn [(locals-in [m dir]
            (when-let [ds (:deps m)]
              (keep (fn [[_ spec]]
                      (when-let [r (:local/root spec)]
                        (abspath dir r)))
                    ds)))
          (walk [queue seen acc]
            (lazy-seq
              (if-let [dir (first queue)]
                (if (contains? seen (canonical-path dir))
                  (walk (rest queue) seen acc)
                  (let [seen (conj seen (canonical-path dir))
                        dep-edn (str dir "/deps.edn")
                        ;; a local dep without a deps.edn (bare source dir, a jar)
                        ;; contributes nothing to the key — its roots are its own.
                        m (read-edn dep-edn)
                        acc (if m (conj acc dep-edn) acc)
                        next (or (locals-in m dir) [])]
                    (walk (concat (rest queue) next) seen acc)))
                acc)))]
    (vec (walk (locals-in {:deps deps} base-dir) #{} []))))

(defn- cpcache-material
  "Everything the expansion reads, as one string — the cache entry stores this
  verbatim and a hit requires exact equality against it. project-edn-bytes is
  the project deps.edn as a string (already read by the caller); user-edn-bytes
  is the user deps.edn as a string, or a fixed marker when it is skipped
  (SPOOL_NO_USER_DEPS / :repro?) or absent. alias-kws is the active alias set.
  Each :local/root dep's deps.edn CONTENT is folded in — its length alone once
  was, and a same-length edit (one version digit for another) then kept serving
  the stale entry.

  `deps` is the EFFECTIVE dep map the expansion is about to run on, with the
  coordinate adjustments (:override-deps / :default-deps) that go with it. The
  files above do not determine it on their own: -Sdeps merges a map that is in
  no file, and a bb.edn contributes :deps for a task run and not otherwise. Key
  on the input to the expansion, not only on the files it was read from."
  [project-edn-bytes user-edn-bytes alias-kws local-dep-edns runtime-version deps opts]
  (str (count project-edn-bytes) ":" project-edn-bytes
       "|" (count user-edn-bytes) ":" user-edn-bytes
       "|" (pr-str (vec (sort alias-kws)))
       "|" (pr-str (vec (sort-by (comp str key) deps)))
       "|" (pr-str (vec (sort-by (comp str key) (:override-deps opts))))
       "|" (pr-str (vec (sort-by (comp str key) (:default-deps opts))))
       ;; :jvm-deps? walks source-less jars, so it changes the result. It is
       ;; resolved the way resolve-deps binds it, and only written when on, so
       ;; every entry cached without it keeps the key it already has.
       (when (if (contains? opts :jvm-deps?) (:jvm-deps? opts) *jvm-deps*)
         "|jvm-deps")
       ;; Older entries omitted even a directly requested compiler.
       (when (contains? deps 'org.clojure/clojurescript) "|direct-cljs")
       "|" runtime-version
       ;; The resolution includes Clojure: the release that a project which
       ;; names none gets, which depends on the local Maven repository.
       "|clojure " (when-not (contains? deps 'org.clojure/clojure) (:mvn/version (default-clojure)))
       ;; the environment-dependent artifact roots resolution materializes into:
       ;; a run pointed at a different gitlibs (SPOOL_GITLIBS_DIR — the
       ;; deps-alias smoke's retry scenarios do exactly this), a different
       ;; HOME (the ~/.m2 and ~/.spool defaults), or a moved Maven repo
       ;; (SPOOL_MVNLIBS / SPOOL_MAVEN_REPOSITORY /
       ;; GRENADINE_MAVEN_REPOSITORY) must
       ;; not share an entry whose cached roots point into the old location —
       ;; the old paths usually still exist, so validation alone won't miss.
       "|" (git/gitlibs-dir)
       "|" (or (getenv "SPOOL_MVNLIBS") "")
       "|" (or (getenv "SPOOL_MAVEN_REPOSITORY") "")
       "|" (or (getenv "GRENADINE_MAVEN_REPOSITORY") "")
       "|" (or (home-dir) "")
       "|" (str/join "|" (for [p (sort local-dep-edns)]
                           (let [b (or (slurp-quiet p) "")]
                             (str p "=" (count b) ":" b))))))
(defn- cpcache-dir
  "The project-local cache dir, under the project's .spool/ state dir."
  [project-dir]
  (str project-dir "/.spool/cpcache"))

(defn- cached-paths
  "Every filesystem path a cached resolution depends on at run time — the roots
  that were resolved, plus the source-tree roots a :local/root dep (or the
  project itself) declared. A missing one means the cache is stale: a pruned
  gitlib checkout, a deleted jar, or a removed local dep dir."
  [resolved]
  ;; roots only: :natives entries are the :spool/native DESCRIPTOR maps from
  ;; dep deps.edn files, not paths — validating them as paths threw off the
  ;; hit path and took Selmer's whole suite down (the fleet gate caught it).
  ;; String-filtered so a future shape change in the result can never turn
  ;; validation into a crash again.
  (let [roots (:roots resolved)
        project-roots (:project-roots resolved)]
    (vec (filter string? (distinct (concat roots project-roots))))))

(defn- cpcache-hit?
  "Read and validate the cache file named by `k`: returns the cached value when
  the file parses, its stored :material EQUALS `material` (the hash in the
  filename only names the entry — equality is what rules a collision out), and
  every cached path still exists. A corrupt/unreadable file is a miss, never an
  error."
  [project-dir k material]
  (let [f (str (cpcache-dir project-dir) "/" k ".edn")]
    ;; ONE guard around parse AND validation: the corrupt-is-a-miss contract
    ;; has to hold for anything a cache file can make this code do, not just
    ;; for read-string — an unexpected shape in a cached value threw from the
    ;; path check and turned every run in the project into the error.
    (try
      (when (file-exists? f)
        (when-let [cached (edn/read-string (slurp f))]
          (when (= (:material cached) material)
            (if (every? have? (cached-paths (:value cached)))
              (:value cached)
              (do (info "cpcache miss (a cached path no longer exists, or is a snapshot to ask about again)")
                  (rm-f f)                         ; stale — don't re-strike
                  nil)))))
      (catch :default _ nil))))

(defn- cpcache-write!
  "Write `resolved` to the cache atomically (temp + rename), so a reader never
  sees a half-written file. A write failure (read-only dir, full disk) is a
  quiet miss: the cache is best-effort, the resolution already succeeded."
  [project-dir k material resolved]
  (let [dir (cpcache-dir project-dir)
        f (str dir "/" k ".edn")
        stage (str f ".part-" (System/currentTimeMillis) "-" (rand-int 100000))]
    (mkdirs! dir)
    (try
      (spit stage (pr-str {:material material :value resolved}))
      ;; rename within one directory is atomic and never copies.
      (when-not (mv! stage f)
        (rm-f stage))
      (catch :default _
         (rm-f stage)))))

(defn- resolution-empty?
  "True when a resolution found nothing at all — no roots, no libs, no natives,
  nothing to prep. Worth its own predicate because that is the common case for
  `spool -e` outside a project, and it is the one case the cache must NOT write.

  Two reasons. The entry would buy nothing: what it stores is the empty map, and
  recomputing that is the 2ms `bench/startup-phases.sh` attributes to dispatch,
  with no graph to expand and no network to touch. And writing it has a cost that
  is not spool's to impose — cpcache-write! mkdirs its directory, so a one-off
  `spool -e` left a .spool/ behind in whatever directory it was run from, project
  or not. A real project resolves something and still caches."
  [r]
  (and (empty? (:roots r))
       (empty? (:libs r))
       (empty? (:natives r))
       (empty? (:provides r))
       (empty? (:prep r))
       (empty? (:min-versions r))))

(declare user-deps-path local-deps-path skip-local-deps?)   ; defined below with the deps.edn readers

(defn- resolve-deps-cached
  "resolve-deps wrapped in the .spool/cpcache cache. On a hit the cached result
  (the resolve-deps return map) is returned without expanding the graph or
  touching the network; on a miss the full expansion runs (which fetches missing
  deps) and the result is written. The cache is OFF when SPOOL_AOT_CACHE is off
  (the dev bin/spool posture) or when trace? is set — a trace is a one-off query
  (-Stree/-Strace), not the resolution a run reuses, so it never caches and a
  cached run never serves one. graph? is off for the same reason: a cached
  basis carries no :graph, and -Sgraph would silently print nothing. Emits the SPOOL_DEBUG-gated hit/miss lines."
  [project-dir deps alias-kws repro? opts]
  (if (and (cpcache-enabled?) (not (:trace? opts)) (not (:graph? opts)))
    (let [proj-bytes (str (or (slurp-quiet (str project-dir "/deps.edn")) "")
                          (when-not (skip-local-deps? repro?)
                            (some->> (slurp-quiet (local-deps-path project-dir))
                                     (str "|local:"))))
          skip-user? (or repro? (getenv "SPOOL_NO_USER_DEPS"))
          user-path (user-deps-path)
          user-bytes (if skip-user?
                        "::no-user-deps::"
                        (or (slurp-quiet user-path) "::absent::"))
          runtime-version (spool.host/spool-version)
          local-edns (local-deps-edn-paths deps project-dir)
          material (cpcache-material proj-bytes user-bytes alias-kws local-edns runtime-version
                                     deps (dissoc opts :force?))
          k (cpcache-file-key material)]
      (if-let [cached (when-not (:force? opts) (cpcache-hit? project-dir k material))]
        (do (info "cpcache hit") cached)
        (let [r (binding [*force* (boolean (:force? opts))] (resolve-deps deps project-dir opts))]
          (info "cpcache miss")
          (if (resolution-empty? r)
            (info "cpcache not written (nothing resolved)")
            (cpcache-write! project-dir k material r))
          r)))
    (binding [*force* (boolean (:force? opts))] (resolve-deps deps project-dir opts))))

;; --- dependency tree --------------------------------------------------------
;; The trace is a flat log of expansion decisions in traversal order; the tree is
;; that log re-hung on the paths the nodes were reached by. Rendering follows
;; clojure.tools.deps.tree so `spool -Stree` reads like `clojure -Stree`.

(defn- supersede
  "A :newer-version decision retroactively unseats the nodes for that lib that
  were included earlier in the walk — they were selected, then lost when the
  newer coordinate turned up. tools.deps marks them :superseded as it goes."
  [log]
  (reduce (fn [acc {:keys [lib reason] :as node}]
            (conj (if (= :newer-version reason)
                    (mapv (fn [n] (if (and (= lib (:lib n)) (:include n))
                                    (assoc n :include false :reason :superseded)
                                    n))
                          acc)
                    acc)
                  node))
          [] log))

(defn- tree-line [{:keys [lib coord include reason]} indent]
  (let [pre (apply str (repeat indent " "))
        summary (ext/coord-summary lib coord)]
    (case reason
      :new-top-dep (str pre summary)
      (:new-dep :same-version) (str pre ". " summary)
      :newer-version (str pre ". " summary " " reason)
      (:use-top :older-version :excluded :parent-omitted :superseded)
      (str pre "X " summary " " reason)
      (str pre "? " summary " " include " " reason))))

(defn dep-tree-lines
  "Render an expansion trace (resolve-project with {:trace? true}) as the lines
  of a dependency tree, in the tools.deps format: a top-level dep unprefixed, a
  child indented under the dep that pulled it in and marked `.` when it made the
  resolution or `X <reason>` when it lost.

    local/app ../app
      . local/lib 1.2.3
        X local/other 1.0.0 :older-version"
  [trace]
  (let [log (supersede (:log trace))
        by-parent (reduce (fn [m {:keys [path] :as node}]
                            (update m (vec path) (fnil conj []) node))
                          {} log)]
    (letfn [(walk [path depth]
              (mapcat (fn [{:keys [lib] :as node}]
                        (cons (tree-line node depth)
                              (walk (conj path lib) (+ depth 2))))
                      (get by-parent path)))]
      (vec (walk [] 0)))))

(defn- graph-label
  "How -Sgraph names a node: the same one-line coordinate summary -Stree
  prints, so the two renderings never disagree about what a version is."
  [libs lib]
  (if-let [coord (get libs lib)]
    (ext/coord-summary lib coord)
    (str lib)))

(defn dep-graph-lines
  "Render the SELECTED dependency graph as an indented tree, the shape
  grenadine's --expand prints:

    ├── babashka/process 0.6.26
    │   └── babashka/fs 0.5.34 (already shown)
    └── rewrite-clj/rewrite-clj 1.1.49

  A library is expanded once — a later parent shows it `(already shown)` rather
  than repeating the subtree — and a coordinate that reaches itself is marked
  `(cycle)` instead of recurring forever. This answers \"what does the program
  depend on\", where -Stree answers \"how did the resolution get here\", so the
  losing candidates -Stree marks `X` are simply absent.

  `updates` is an optional lib -> newer-version map; each entry appends
  ` -> VERSION` to its line (-Soutdated supplies it, -Sgraph does not)."
  ([resolved] (dep-graph-lines resolved nil))
  ([{:keys [graph libs]} updates]
   (if (nil? graph)
     []
     ((requiring-resolve 'grenadine.tree/lines)
      graph
      (fn [lib]
        (str (graph-label libs lib)
             (when-let [v (get updates lib)] (str " -> " v))))))))

;; The remote half of -Soutdated. Only a :mvn coordinate has a version to
;; compare — a git dep is pinned to a sha and a :local/root to a directory, so
;; neither has a \"newer\" to report and both are simply printed as they are.
;;
;; A lookup that fails leaves the library unannotated rather than failing the
;; command: -Soutdated over a dependency set that includes one unreachable
;; repository should still report the rest, the way `grenadine --current` does.
;; The warning goes to stderr so the tree itself still pipes.
(defn dep-updates
  "For each selected Maven library, the newest release available from the
  configured repositories when it is newer than the selected version. Returns a
  lib -> version string map; libraries with no update are absent."
  [{:keys [graph libs mvn-repos]}]
  (let [visible? (requiring-resolve 'grenadine.tree/visible?)
        latest-version (requiring-resolve 'grenadine.repo/latest-version)
        visible (when graph
                  (filter visible?
                          (distinct (concat (:roots graph)
                                            (mapcat val (:children graph))))))]
    (reduce
     (fn [acc lib]
       (let [coord (get libs lib)
             current (:mvn/version coord)]
         (if-not current
           acc
           ;; latest-version answers the version STRING, and THROWS when no
           ;; release is found — it is not a nil-returning lookup.
           (let [latest (try (latest-version {:group (mvn-group lib)
                                              :artifact (name lib)}
                                             {:host (mvn-http-host)
                                              :repos mvn-repos})
                             (catch :default e
                               (warn "cannot determine the latest version of " lib
                                     ": " (ex-message e))
                               nil))]
             (if (and latest (grenadine.version/newer? latest current))
               (assoc acc lib latest)
               acc)))))
     {} visible)))

(defn trace-edn-string
  "The trace as the edn text of `spool -Strace`'s trace.edn: {:log [node …]
  :vmap {…}}, one expansion decision per line so the file can be read by eye as
  well as by `read-string`."
  [{:keys [log vmap]}]
  ;; long-hand keys, not the #:git{…} shorthand — tools.deps writes its trace
  ;; the same way, and every edn reader takes the long form.
  (binding [*print-namespace-maps* false]
    (str "{:log\n [" (str/join "\n  " (map pr-str log)) "]\n"
         " :vmap " (pr-str vmap) "}\n")))

;; --- public -----------------------------------------------------------------
(defn- user-deps-path
  "The user deps.edn location, per the same rules as clj: $CLJ_CONFIG, else
  $XDG_CONFIG_HOME/clojure, else ~/.clojure."
  []
  (let [cfg (getenv "CLJ_CONFIG")
        xdg (getenv "XDG_CONFIG_HOME")
        home (home-dir)]
    (cond cfg (str cfg "/deps.edn")
          xdg (str xdg "/clojure/deps.edn")
          :else (str (or home ".") "/.clojure/deps.edn"))))

(defn- read-deps-file
  "Read + canonicalize a deps.edn file (simple lib symbols qualify with a
  deprecation warning, like tools.deps); nil when absent."
  [path]
  (some-> (read-edn path) dedn/canonicalize))

;; Installed tools. As the Clojure CLI has it, each is a file of its name in the
;; folder tools beside the user's deps.edn, with the library and its coordinate,
;; and the tool's own deps.edn says under :tools/usage where its functions are.
(defn- tools-dir [] (str/replace (user-deps-path) #"deps\.edn$" "tools"))

(defn- tool-file [tool]
  (when-not (re-matches #"[^/\\]+" (str tool)) (throw (ex-info (str "Not a name for a tool: " tool) {:tool tool})))
  (str (tools-dir) "/" tool ".edn"))

(defn installed-tools
  "The names of the installed tools, in order."
  []
  (sort (keep #(second (re-matches #"([^.].*)\.edn" %)) (spool.host/list-dir (tools-dir)))))

(defn installed-tool
  "The :lib and the :coord of the tool named TOOL, or nil if there is none."
  [tool]
  (read-edn (tool-file tool)))

(defn save-tool! [tool lib coord]
  (let [file (tool-file tool)]
    (mkdirs! (tools-dir))
    (spit file (binding [*print-namespace-maps* false *print-length* nil *print-level* nil]
                 (str (pr-str {:lib lib :coord coord}) "\n")))))

(defn forget-tool!
  "Remove the tool named TOOL. Answers whether there was one."
  [tool]
  (let [file (tool-file tool)]
    (and (file-exists? file) (boolean (rm-f file)))))

(defn- jar-usage [root]
  (when (and (str/ends-with? root ".jar") (some #{"deps.edn"} (spool.host/zip-entry-names root)))
    (:tools/usage (edn/read-string (slurp (jar-path root "deps.edn"))))))

(defn tool-usage
  "Download the library of a tool, unless it is there, and answer its
  :tools/usage. EDN has the Maven repositories."
  [edn lib coord]
  (binding [*mvn-local-repo* (:mvn/local-repo edn)
            *mvn-repos* (mvn-repo-urls edn)
            *unresolvable* (atom [])]
    (let [{:keys [root] :as info} (ext/coord-info lib coord)]
      (fail-unresolvable!)
      (or (:tools/usage (:edn info)) (when root (jar-usage root)) {}))))

(defn user-edn
  "The deps.edn of the user, or an empty map."
  []
  (or (read-deps-file (user-deps-path)) {}))

(defn- tool-args
  "What -Tname stands for, as the alias of a tool would say it."
  [edn tool]
  (if (= "tools" tool)
    {:replace-deps {} :replace-paths ["."] :ns-default 'spool.tools}
    (if-let [{:keys [lib coord]} (installed-tool tool)]
      (merge {:replace-deps {lib coord} :replace-paths ["."]}
             (select-keys (tool-usage edn lib coord) [:ns-default :ns-aliases]))
      (throw (ex-info (str "Unknown tool: " tool) {:tool tool})))))

;; bb.edn — babashka's project file, read for the same :paths / :deps / :tasks
;; keys deps.edn carries. Two shapes, and which one a project has decides how
;; far bb.edn reaches:
;;
;;   bb.edn alone   — it IS the project config, standing in for deps.edn
;;                    everywhere (a babashka project has no other file to
;;                    resolve from).
;;   both files     — deps.edn is the project: it alone answers `path`, `run`,
;;                    `build`, the REPL. bb.edn contributes its :tasks, and its
;;                    :paths/:deps join the resolution only for a task run
;;                    (:tasks? below), where babashka's environment is what the
;;                    task was written against. Merging them everywhere would
;;                    let a bb.edn :paths ["script"] displace the app's own
;;                    source roots on every command.
;;
;; :min-bb-version is ignored (spool is not babashka, and a version comparison
;; against it would answer nothing useful); :pods are not supported and say so,
;; since a task that shells to a pod otherwise fails somewhere far from here.
(defn- read-bb-file [path]
  (let [m (read-deps-file path)]
    (when (seq (:pods m))
      (warn path " declares :pods, which spool does not run: "
            (pr-str (vec (keys (:pods m))))))
    m))

;; deps.local.edn — this checkout's own settings, merged over the project's
;; deps.edn the way deps.edn merges over the user's: where a native library lives
;; on this machine, a local checkout of a dependency, an extra alias. It is not
;; meant to be committed (it is what a configure task writes, see spool.configure),
;; so -Srepro leaves it out with the user deps.edn. $SPOOL_DEPS_LOCAL names another
;; file instead (relative to the project when it is not absolute); one that does
;; not exist is warned about and skipped. Wherever the file is, the relative paths
;; in it — :spool/native candidates and :local/root alike — are the project's, as
;; tools.deps resolves every path in the merged config against the project.
;;
;; Its :spool/native specs are the CLOSEST declarations of all: a spec naming a
;; library the project or any dependency declares overrides the keys it states
;; (say just :linux ["/opt/foo/lib/libfoo.so.2"]) and keeps the rest, including
;; when the library loads. They are read apart from the merged map — a plain
;; merge would replace the project's whole :spool/native vector with the local one.
;; A spec that overrides nothing is warned about and dropped: the file says where
;; a library is, not that the project needs one, and a typo'd :name there must
;; not turn into a required library that stops every run.
(defn local-deps-path
  "The project's local override file: $SPOOL_DEPS_LOCAL (relative to PROJECT-DIR
  when it is not absolute), else PROJECT-DIR/deps.local.edn. It need not exist."
  [project-dir]
  (let [env (getenv "SPOOL_DEPS_LOCAL")]
    (if (str/blank? env)
      (str project-dir "/deps.local.edn")
      (abspath project-dir env))))

(defn- skip-local-deps? [repro?] (boolean repro?))

(defn- read-local-edn [project-dir repro?]
  (when-not (skip-local-deps? repro?)
    (let [path (local-deps-path project-dir)]
      (if (file-exists? path)
        (read-deps-file path)
        (when-not (str/blank? (getenv "SPOOL_DEPS_LOCAL"))
          (warn-once "SPOOL_DEPS_LOCAL names " path ", which does not exist"))))))

(defn- local-natives
  "The local file's :spool/native specs, rooted at the project (see above) and
  marked as local overrides (spool.deps.declarations/overlay-native-roots)."
  [project-dir local-edn]
  (mapv #(assoc % :spool.deps/root project-dir :spool.deps/local true) (:spool/native local-edn)))

(defn- drop-unmatched-local-natives [project-dir natives]
  (let [[kept dropped] (decl/split-unmatched-local natives)]
    (doseq [nm dropped]
      (warn-once (local-deps-path project-dir) ": ignoring the :spool/native spec " nm
                 ", which names no library the project or its dependencies declare"))
    kept))

;; What the deps.edn of the Clojure CLI's installation has for every project.
(def ^:private root-edn
  '{:aliases {:deps {:replace-paths [] :replace-deps {} :ns-default spool.deps.api :ns-aliases {help spool.deps.help}}
              :test {:extra-paths ["test"]}}})

(defn- read-project-edns
  "The project files resolve-project reads, merged: {:edn the merged deps.edn
  chain, :bb-edn the project's bb.edn, :bb-extra the bb.edn whose paths/deps
  join this resolution (a task run beside a deps.edn), else nil, :local-natives
  the deps.local.edn :spool/native overrides}."
  [project-dir extra-edn repro? tasks?]
  (let [deps-edn (read-deps-file (str project-dir "/deps.edn"))
        bb-edn (read-bb-file (str project-dir "/bb.edn"))
        ;; with no deps.edn, bb.edn stands in as the project config
        project-edn (or deps-edn bb-edn)
        ;; …and when there is one, bb.edn's own paths/deps are additional, and
        ;; only for a task run. Its paths go LAST (after the project's own), so
        ;; a script root can never shadow the app's namespaces.
        bb-extra (when (and tasks? deps-edn bb-edn) bb-edn)
        user-edn (when-not (or repro? (getenv "SPOOL_NO_USER_DEPS"))
                   (try (read-deps-file (user-deps-path))
                        (catch :default e (warn (ex-message e)) nil)))
        local-edn (read-local-edn project-dir repro?)]
    {:edn (dedn/merge-edns [root-edn user-edn project-edn (dissoc local-edn :spool/native)
                            (some-> extra-edn dedn/canonicalize)])
     :local-natives (local-natives project-dir local-edn)
     :bb-edn bb-edn
     :bb-extra bb-extra}))

;; An alias the merged chain doesn't declare is skipped with a warning,
;; the tools.deps behavior verbatim ("WARNING: Specified aliases are
;; undeclared and are not being used"): loud enough that a typo'd alias
;; doesn't run the program without its deps and fail somewhere far
;; away, but not fatal — an editor sends a fixed alias set (Calva asks
;; for `-A:test:dev -Spath`) and a project that declares only some of
;; them still has a classpath, and a program, to give it.
(defn- warn-undeclared-aliases! [edn alias-kws]
  (let [missing (distinct (remove #(get-in edn [:aliases %]) alias-kws))]
    (when (seq missing)
      (warn "Specified aliases are undeclared and are not being used: "
            (pr-str (vec missing))))))

;; Path order matches the clj CLI: the selected aliases' :extra-paths
;; come FIRST (in alias-selection order), then the project's :paths —
;; or an alias's :replace-paths, which :extra-paths still precedes.
;; `clojure -A:t -Spath` prints `test src`, not `src test`, and the
;; order is load-bearing: the loader takes the first root that has the
;; namespace, so a -A:dev extra path shadows the project's own copy
;; rather than being shadowed by it.
;; tool mode (-T): the project's own paths and deps are replaced —
;; the tool's alias supplies its own (clj CLI tool-basis defaults
;; :replace-paths ["."] :replace-deps {}).
(defn- project-paths-for [edn argmap bb-extra tool?]
  (concat (:extra-paths argmap)
          (or (:replace-paths argmap) (:paths argmap)
              (if tool? ["."] (or (:paths edn) ["src"])))
          ;; last: a task run's bb.edn paths (see read-bb-file)
          (:paths bb-extra)))

(defn- project-deps-for [edn argmap bb-extra tool?]
  (merge (or (:replace-deps argmap) (:deps argmap)
             (if tool? {} (:deps edn)))
         (:deps bb-extra)
         (:extra-deps argmap)))

;; :spool/build from the project, then from each selected alias in order, as
;; `spool -A:release build` reads it: an alias's :spool/build {:opt true
;; :closed-world true} is how a project keeps a release profile, and reading
;; only the top-level map built that profile as a plain build without a word.
;; Scalar keys go to the alias (the later alias over the earlier), and the
;; list-valued ones (:embed, :include, :exclude-resources) add to the project's,
;; as :extra-paths adds to :paths.
(defn- build-options-for [edn argmap]
  (let [alias-build (:spool/build argmap)]
    (if (map? alias-build)
      (dedn/merge-build (or (:spool/build edn) {}) alias-build)
      (:spool/build edn))))

(defn- check-resolved-project!
  "The checks that need the resolution in hand: every :spool/min-version floor,
  and a warning for deps whose :deps/prep-lib steps spool does not run."
  [edn dep-min-versions prep-libs]
  ;; The floor is checked AFTER resolution, so a dep's own declaration is
  ;; in hand — a library is the natural declarer, since it knows which
  ;; spool its bindings need and the app pulling it in does not. The
  ;; project's own declaration is checked here too, and is what an app
  ;; uses to pin the runtime it was written against.
  (minv/check-min-versions!
   (concat (when-let [v (:spool/min-version edn)] [[nil v]])
           dep-min-versions))
  (when (seq prep-libs)
    (warn "deps declare :deps/prep-lib steps spool does not run "
          "(their compiled/generated assets will be missing): "
          (str/join ", " prep-libs))))

(defn- project-resolution
  "resolve-project's answer, from the project's own config (PROJECT) and its
  dependency resolution (DEPS, resolve-deps' answer, or cp-declarations' under :cp)."
  [project-dir cp
   {:keys [edn bb-edn argmap project-paths project-roots local-natives]}
   {dep-roots :roots dep-natives :natives dep-provides :provides
    dep-immutable-roots :immutable-roots dep-trace :trace dep-graph :graph
    dep-libs :libs dep-allow-dynamic :allow-dynamic dep-descendants :descendants}]
  ;; reconcile: the project's own roots/natives + every dep's, deduped once.
  ;; With :cp the given roots ARE the answer — they replace the project's own
  ;; paths too, like the clj CLI, where -Scp is the whole classpath.
  {:edn edn
   :roots (dedup-by identity (or cp (concat project-roots dep-roots)))
   ;; with :cp nothing was resolved, so nothing is known to be a release
   :immutable-roots (if cp [] (vec dep-immutable-roots))
   :main-opts (:main-opts argmap)
   ;; the combined alias args map — the CLI's -X/-T read :exec-fn /
   ;; :exec-args / :ns-default / :ns-aliases from it.
   :argmap argmap
   ;; the project's own paths (relative to project-dir) and absolute resource
   ;; roots, plus its :spool/build options — `spool build` uses these to bundle
   ;; resources into / alongside a standalone binary.
   :project-dir project-dir
   :project-paths (vec project-paths)
   :project-roots (vec project-roots)
   :build (build-options-for edn argmap)
   :embed-dirs (mapv #(abspath project-dir %) (:embed (build-options-for edn argmap)))
   ;; :tasks from both files, bb.edn last — a name in both is babashka's.
   ;; (When bb.edn IS the project config the second merge is a no-op.)
   :tasks (not-empty (merge (:tasks edn) (:tasks bb-edn)))
   ;; the project's own specs are rooted at the project, the deps' at their own
   ;; deps.edn's directory (resolve-deps attached those). Reconciled by
   ;; native-key, which does not read the root — two deps naming the same lib
   ;; still reconcile to one load, keeping the first one's root, and each
   ;; platform key the first is silent about is filled in from the others
   ;; along with the root it was declared under.
   :natives (drop-unmatched-local-natives
             project-dir
             (decl/reconcile-natives
              (concat local-natives
                      (map #(assoc % :spool.deps/root project-dir)
                           (:spool/native edn))
                      dep-natives)))
   ;; the project's own vouched-for defs first, then every dep's, deduped —
   ;; `spool build --tree-shake` hands the union to the bail scan. The
   ;; project's list is where an app allows a site in a library that has
   ;; not shipped its own list yet.
   :allow-dynamic (dedup-by identity
                            ;; a selected alias's :spool/tree-shake vouches too,
                            ;; beside the :spool/build profile it may carry
                            (concat (decl/allow-dynamic-entries edn)
                                    (decl/allow-dynamic-entries argmap)
                                    dep-allow-dynamic))
   ;; declared host-class providers (RFC 0014), the project's own first: a
   ;; project may supply a class itself rather than take a library's.
   ;; A closer declaration overrides a farther one — the project's over any
   ;; dependency's, a library's over the libraries it depends on — and only two
   ;; unrelated claimants are a conflict.
   :provides (decl/host-class-providers
              (concat (decl/provides-entries edn nil) dep-provides)
              (fn [a b] (and (some? b)
                             (or (nil? a) (contains? (get dep-descendants a) b)))))
   ;; :spool/replaces — namespaces spool provides as a host built-in
   ;; (babashka.fs, babashka.process) that THIS project supplies itself, so
   ;; its copy resolves ahead of spool's.
   ;; The PROJECT's only: a library that took a built-in over would decide
   ;; what the namespace means for every other library in the program, which
   ;; is what host-class-providers already refuses for classes.
   :replaces (mapv str (:spool/replaces edn))
   ;; :spool/features — extra reader-conditional keys this project wants read,
   ;; on top of spool's own {:spool :clj :default}. Additive: it cannot remove
   ;; one. The PROJECT's only, for the same reason :spool/replaces is — the
   ;; feature set decides which branch EVERY library in the program is read
   ;; through, so a dependency must not get to change it under the project.
   :features (mapv #(if (keyword? %) (name %) (str %)) (:spool/features edn))
   ;; the expansion trace, when it was asked for (-Stree renders it)
   :trace dep-trace
   ;; the selected-edge graph and its coordinates (-Sgraph renders these),
   ;; with the repositories the resolution used — -Soutdated asks those for
   ;; a newer version, and *mvn-repos* is bound only around the expansion.
   :graph dep-graph
   :libs dep-libs
   :mvn-repos (mvn-repo-urls edn)
   ;; nREPL middleware a library contributes (spool.nrepl composes them over its
   ;; built-in handler) — symbols resolving to a middleware fn or a vector of them.
   :nrepl-middleware (:nrepl/middleware edn)})

(defn resolve-project
  "Resolve `project-dir`'s deps.edn with the selected alias keywords. Returns
  {:roots [...] :main-opts [...] :tasks {...} :natives [...] :allow-dynamic [...]};
  :natives are the project's + deps' :spool/native shared-library declarations,
  :allow-dynamic the project's + deps' :spool/tree-shake {:allow-dynamic […]}
  entries as \"ns/name\" strings.

  :spool/min-version, declared by the project or by any dependency, is the oldest
  spool that entry works on; a runtime below it raises here rather than running
  code written for a newer API. A library is the natural declarer — it knows
  which spool its FFI bindings or host shims need. SPOOL_SKIP_MIN_VERSION=1
  overrides, for a dev build off main (which reads as its last tag).

  A bb.edn beside (or instead of) the deps.edn contributes its :tasks always,
  and its :paths/:deps when the :tasks? option is set — see the comment above.

  The deps.edn chain merges like tools.deps (spool.deps.edn/merge-edns): the
  user deps.edn ($CLJ_CONFIG / $XDG_CONFIG_HOME/clojure / ~/.clojure — skipped
  under SPOOL_NO_USER_DEPS or the :repro? option, the CLI's -Srepro), then the
  project deps.edn, then an optional extra
  map (the CLI's -Sdeps). Aliases combine from the merged map with the
  tools.deps rules (combine-aliases) and apply like tools.deps: :replace-deps
  (legacy :deps) replaces the project deps map, :extra-deps merges into it,
  :override-deps / :default-deps adjust coordinates at every node of the walk;
  :replace-paths (legacy :paths) replaces the project paths, :extra-paths
  precede them; :main-opts is last-wins across the selected aliases. Custom
  Maven repositories come from the merged :mvn/repos.

  :roots is ordered like the clj CLI's classpath — the aliases' :extra-paths,
  then the project's :paths, then the dependency roots — and the loader takes
  the first root that has a namespace, so the order decides which copy wins."
  ([project-dir] (resolve-project project-dir []))
  ([project-dir alias-kws] (resolve-project project-dir alias-kws nil))
  ([project-dir alias-kws extra-edn] (resolve-project project-dir alias-kws extra-edn nil))
  ([project-dir alias-kws extra-edn {:keys [tool? tool repro? trace? graph? cp tasks? force?]}]
   (let [{:keys [edn bb-extra] :as edns} (read-project-edns project-dir extra-edn repro? tasks?)
         argmap (cond-> (dedn/combine-aliases edn alias-kws)
                  tool (dedn/merge-alias-maps (tool-args edn tool)))
         _ (warn-undeclared-aliases! edn alias-kws)
         project-paths (project-paths-for edn argmap bb-extra tool?)
         project-roots (map #(abspath project-dir %) project-paths)
         all-deps (project-deps-for edn argmap bb-extra tool?)
         ;; :cp (the CLI's -Scp) supplies the roots outright, so the dependency
         ;; graph is never expanded and nothing is fetched. The deps.edn chain is
         ;; still read and the aliases still combine — that is only file reads,
         ;; and an alias's :main-opts / :exec-fn and the project's :tasks come
         ;; from there. tools.deps' --skip-cp draws the line in the same place:
         ;; the merged edn and argmap, without calc-basis. What the libraries
         ;; declare in their own deps.edn is still read, from the one above
         ;; each given root (spool.deps.cp/cp-declarations).
         deps (if cp
                (scp/cp-declarations project-dir project-roots all-deps cp)
                (binding [*mvn-local-repo* (when-let [r (:mvn/local-repo edn)]
                                             (abspath project-dir r))
                          *mvn-repos* (mvn-repo-urls edn)]
                  (resolve-deps-cached project-dir all-deps alias-kws repro?
                                       {:override-deps (:override-deps argmap)
                                        :default-deps (:default-deps argmap)
                                        :trace? trace?
                                        :graph? graph?
                                        :force? force?})))]
     (check-resolved-project! edn (:min-versions deps) (:prep deps))
     (project-resolution project-dir cp
                         (assoc edns :argmap argmap :project-paths project-paths
                                     :project-roots project-roots)
                         deps))))

(defn project-tasks
  "The project's :tasks map — deps.edn's and bb.edn's merged, bb.edn last —
  read from the config files alone. Naming what a project can run needs no
  dependency expansion, and a project whose deps don't resolve (offline, a
  typo'd coordinate) should still be able to list its tasks. REPRO? (-Srepro)
  leaves the user deps.edn and deps.local.edn out, as a resolution does."
  ([project-dir] (project-tasks project-dir false))
  ([project-dir repro?]
  (let [user-edn (when-not (or repro? (getenv "SPOOL_NO_USER_DEPS"))
                   (try (read-deps-file (user-deps-path)) (catch :default _ nil)))]
    (not-empty (merge (:tasks user-edn)
                      (:tasks (read-deps-file (str project-dir "/deps.edn")))
                      (:tasks (try (read-local-edn project-dir repro?) (catch :default _ nil)))
                      (:tasks (read-edn (str project-dir "/bb.edn"))))))))

(defn env-info
  "The files a resolution reads and the caches it fetches into, as data. One
  source of truth for the CLI's two renderings of it: -Sdescribe prints the map,
  -Sverbose the same values as lines before resolving. `repro?` reports whether
  the user deps.edn is being skipped (-Srepro / SPOOL_NO_USER_DEPS)."
  ([project-dir] (env-info project-dir false))
  ([project-dir repro?]
   (let [skip-local? (skip-local-deps? repro?)
         repro? (boolean (or repro? (getenv "SPOOL_NO_USER_DEPS")))
         user (user-deps-path)
         project (str project-dir "/deps.edn")
         local (local-deps-path project-dir)
         bb (str project-dir "/bb.edn")]
     {:project-dir project-dir
      :config-user (when-not repro? user)
      :config-project project
      :config-local (when-not skip-local? local)
      :config-files (vec (concat (when (and (not repro?) (file-exists? user)) [user])
                                 (when (file-exists? project) [project])
                                 (when (and (not skip-local?) (file-exists? local)) [local])
                                 (when (file-exists? bb) [bb])))
      :gitlibs-dir (git/gitlibs-dir)
      :mvn-local-repo (m2-repo-dir)
      :repro repro?})))

;; The :spool/provides rows this process has handed to the runtime. A project's
;; resolved deps install theirs at launch and every add-deps call adds its own,
;; so a class is claimed once however many times its library is added: a second
;; claim on a class the first one's install namespace already registered would be
;; dropped as one "this spool provides", with a warning about a stale library.
;; Tracked per [install-ns class], not per row, because the runtime judges each
;; class: a re-add under another coordinate, or a newer version declaring one
;; more class, is a different row that must still claim only what is new.
(defonce ^:private installed-provides (atom []))

(defn- fresh-class-providers
  "The :spool/provides rows in ENTRIES this process hasn't installed yet, checked
  together with the installed ones. Throws, changing nothing, when one would give
  a class a second provider."
  [entries]
  (let [seen @installed-provides
        claimed (set (for [[install-ns _ & classes] seen, c classes] [install-ns c]))
        fresh (vec (keep (fn [[install-ns lib & classes]]
                           (when-let [cs (seq (remove #(claimed [install-ns %]) classes))]
                             (into [install-ns lib] cs)))
                         (distinct entries)))]
    (when (seq fresh)
      (decl/host-class-providers (concat seen fresh)))
    fresh))

(defn- register-class-providers! [fresh]
  (doseq [[install-ns lib & classes] fresh]
    (spool.host/register-class-provider! install-ns lib (vec classes)))
  (when (seq fresh)
    (swap! installed-provides into fresh))
  nil)

(defn install-class-providers!
  "Hand :spool/provides rows (RFC 0014), as host-class-providers returns them, to
  the runtime so a reference to a provided class autoloads its install
  namespace. Classes an install namespace already claimed in this process are
  skipped, and the new rows are checked together with the installed ones, so a
  library added later can't claim a class that another one already provides."
  [entries]
  (register-class-providers! (fresh-class-providers entries)))

;; What resolve-project said of the project that this process runs, or nil.
(defonce ^:private launched (atom nil))
(defn launched! [resolved] (reset! launched resolved))
(defn launch-basis
  "The basis of the project that this process was started in, as
  clojure.java.basis describes one, or nil without a project."
  []
  (when-let [{:keys [edn libs argmap project-paths project-dir roots aliases repro? extra]} @launched]
    (assoc edn
           :libs libs :argmap argmap :classpath-roots (vec roots)
           :paths (vec project-paths)
           :basis-config (cond-> {:aliases (vec aliases) :dir project-dir}
                           repro? (assoc :user nil)
                           extra (assoc :extra extra)))))

(defn project-libs
  "The libraries that the deps.edn of the project of BASIS asks for now, with
  ALIASES beside those that it was started with."
  [basis aliases]
  (let [{:keys [dir extra] :as config} (:basis-config basis)]
    (:libs (resolve-project (or dir ".") (vec (distinct (concat (:aliases config) aliases))) extra
                            {:repro? (and (contains? config :user) (nil? (:user config)))}))))

(defn- add-resolved!
  "Make the sources, classes and native libraries of a resolution available, after
  those that are. Returns the vector of roots added."
  [{:keys [roots natives immutable-roots provides]} base]
  (let [current (vec (spool.host/source-roots))
        added (vec (remove (set current) (dedup-by identity roots)))
        ;; checked before anything changes, so a refused claim leaves the
        ;; loader as it was rather than the library's roots added and its
        ;; classes unregistered
        fresh (fresh-class-providers (decl/host-class-providers provides))]
    (spool.host/add-immutable-roots! immutable-roots)
    (when (seq added)
      (spool.host/set-source-roots! (into current added)))
    ;; after the roots, so the install namespace a class reference loads is
    ;; already findable
    (register-class-providers! fresh)
    ;; after the roots too: a deferred native is keyed by the roots its
    ;; library's namespaces load from
    (let [new? (set added)
          fresh-natives (filterv #(some new? (:spool.deps/paths %)) natives)]
      (when (seq fresh-natives)
        (natives/load-project-natives! (decl/reconcile-natives fresh-natives) true base)))
    added))

(defn add-libs
  "Resolve LIB-COORDS, a map of library to coordinate, beside the libraries of
  BASIS, which keep their versions, and make them available. Returns a map of the
  libraries added to their coordinates."
  [basis lib-coords]
  (let [base (or (getenv "SPOOL_PWD") ".")
        existing (:libs basis)
        resolved (binding [*mvn-local-repo* (when-let [r (:mvn/local-repo basis)] (abspath base r))
                           *mvn-repos* (mvn-repo-urls basis)]
                   (resolve-deps lib-coords base {:override-deps existing}))
        clojure (when-not (contains? lib-coords 'org.clojure/clojure) 'org.clojure/clojure)]
    (add-resolved! resolved base)
    (into {} (remove (fn [[lib _]] (or (= lib clojure) (contains? existing lib)))) (:libs resolved))))

(defn latest-coord
  "The coordinate of the newest release of a Maven library in the repositories of
  BASIS, or nil if none has it."
  [basis lib]
  (when-let [version (try ((requiring-resolve 'grenadine.repo/latest-version)
                           {:group (mvn-group lib) :artifact (name lib)}
                           {:host (mvn-http-host) :repos (mvn-repo-urls basis)})
                          (catch clojure.lang.ExceptionInfo e
                            (when-not (= :grenadine.repo/version-not-found (:type (ex-data e))) (throw e))))]
    {:mvn/version version}))

(defn project-edn
  "The deps.edn of the project in DIR merged with that of the user."
  [dir]
  (:edn (read-project-edns dir nil false false)))

(defn alias-sources
  "The aliases of the project in DIR to the files that have them: :root, :user
  and :project."
  [dir]
  (reduce (fn [m [source edn]] (reduce #(update %1 %2 (fnil conj []) source) m (keys (:aliases edn))))
          {} [[:root root-edn]
              [:user (when-not (getenv "SPOOL_NO_USER_DEPS") (read-deps-file (user-deps-path)))]
              [:project (merge-with merge (read-deps-file (str dir "/deps.edn")) (read-local-edn dir false))]]))

(defn coord-summary
  "A library and its version, tag, commit or folder."
  [lib {:keys [git/tag git/sha mvn/version local/root]}]
  (str lib " " (or version tag (some-> sha (subs 0 7)) root)))

(defn located
  "COORD of the library LIB with the whole commit of its tag, or the whole path of
  its folder."
  [lib coord]
  (let [{:keys [git/tag git/sha git/url local/root]} coord]
    (cond
      root (assoc coord :local/root (canonical-path (abspath "." root)))
      (or tag sha)
      (let [url (or url (git/infer-git-url lib)
                    (throw (ex-info (str "Git library " lib " has no :git/url, and its name does not tell one") {:lib lib :coord coord})))]
        (assoc coord :git/sha
               (if sha
                 (git/resolve-git-sha lib url coord)
                 (or (git/tag-sha url tag)
                     (throw (ex-info (str "Tag " tag " not found in " url) {:lib lib :coord coord}))))))
      :else coord)))

(defn versions-of
  "The coordinates of LIB that the repositories of EDN have, and that its git
  repository has tags for if its name tells where that is, the oldest first."
  [edn lib]
  (let [by-version (fn [version-of xs] (sort-by version-of grenadine.version/compare-versions xs))
        path (str (str/replace (mvn-group lib) "." "/") "/" (name lib) "/maven-metadata.xml")
        found (set (mapcat (fn [repo] (some->> (fetch-text (str repo "/" path)) (re-seq #"<version>\s*([^<\s]+)\s*</version>") (map second)))
                           (mvn-repo-urls edn)))
        url (git/infer-git-url lib)]
    (concat (map (fn [v] {:mvn/version v}) (by-version identity found))
            (when url
              (map (fn [[tag sha]] {:git/tag tag :git/sha (subs sha 0 7)})
                   (by-version #(str/replace (first %) #"^v" "") (git/release-tags url)))))))

(defn add-deps
  "Resolve an inline deps map and add the resulting source roots to the loader,
  so a following `require` can load them — the programmatic twin of a deps.edn
  :deps entry, mirroring babashka.deps/add-deps:

    (add-deps '{:deps {org.clojure/data.json {:mvn/version \"2.5.0\"}}})
    (require '[clojure.data.json :as json])

  Coordinates: :git/url + :git/sha (:git/url may be omitted when the lib name
  names a host, e.g. io.github.OWNER/REPO), :local/root (resolved against
  SPOOL_PWD), and :mvn/version (JAR source fetched from Clojars, then Central). A top-level
  :mvn/local-repo in the map relocates the Maven repository for this call,
  like the deps.edn key. New roots
  are appended AFTER the current roots, so an added dep can never shadow a
  namespace the runtime already resolves. Returns the vector of roots added
  (empty when everything was already on the roots).

  The added libraries' :spool/provides declarations are installed, as a
  project's are at launch, so a class one of them provides autoloads its
  install namespace on first reference.

  The added libraries' :spool/native declarations load as a dependency's do at
  launch: each opens on the first require of one of that library's
  namespaces (or the first call of a foreign symbol nothing loaded defines),
  and an :eager or :process spec opens now. Natives of a library whose roots
  were already present are left alone, since launch registered them. The
  second arity accepts an options map for babashka call-shape compatibility;
  no options are currently honored."
  ([deps-map] (add-deps deps-map nil))
  ([{:keys [deps] :as m} _opts]
   (let [base (or (getenv "SPOOL_PWD") ".")]
     (add-resolved! (binding [*mvn-local-repo* (when-let [r (:mvn/local-repo m)]
                                                 (abspath base r))]
                      (resolve-deps deps base))
                    base))))

(defn- required-host
  []
  {:home-dir home-dir
   :gitlibs-dir git/gitlibs-dir
   :file-exists? file-exists?
   :mkdirs! #(do (mkdirs! %) nil)
   :delete! #(do (rm-f %) nil)
   :read-text slurp
   :download! (fn [url & more]
                (when (offline?)
                  (throw (ex-info (str url " is not in the local cache, and SPOOL_OFFLINE is set.")
                                  {:type :spool.deps/offline :url url})))
                (apply http/fetch url more))
   :atomic-move!
   (fn [from to]
     (when-not (or (mv! from to)
                   (and (rm-f to) (mv! from to)))
       (throw
        (ex-info (str "Unable to move dependency cache file to " to)
                 {:from from :to to})))
     nil)})

(defn- read-first-form
  [source]
  (binding [*read-eval* false]
    (read-string source)))

(defn- loaded-namespace
  [identity]
  (get-in @required-state [:coordinates identity]))

(defn- load-required!
  [coordinate namespace-symbol load!]
  (let [identity (:identity coordinate)
        loaded-coordinate (get-in @required-state
                                  [:namespaces namespace-symbol])]
    (cond
      (= identity (:identity loaded-coordinate)) namespace-symbol
      loaded-coordinate
      (required/namespace-conflict! namespace-symbol loaded-coordinate coordinate)
      :else
      (do
        (load!)
        (swap! required-state
               (fn [state]
                 (-> state
                     (assoc-in [:coordinates identity] namespace-symbol)
                     (assoc-in [:namespaces namespace-symbol] coordinate))))
        namespace-symbol))))

(defn prepare-required!
  "Internal hook used by clojurestar.deps/require-deps."
  [coordinate options]
  (or
   (loaded-namespace (:identity coordinate))
   (case (:provider coordinate)
     :mvn
     (load-required!
      coordinate (:namespace coordinate)
      #(do
         (add-deps
          (cond-> {:deps {(:lib coordinate)
                          {:mvn/version (:version coordinate)}}}
            (:mvn/local-repo options)
            (assoc :mvn/local-repo (:mvn/local-repo options))))
         (require (:namespace coordinate))))

     :gist
     (let [{:keys [path source]}
           (required/acquire-gist! (required-host) options coordinate)
           namespace-symbol
           (required/gist-namespace coordinate (read-first-form source))]
       (load-required! coordinate namespace-symbol
                       #(let [caller (ns-name *ns*)]
                          (try
                            (load-file path)
                            (finally (in-ns caller))))))

     :github
     (let [{:keys [path source]}
           (required/acquire-github! (required-host) options coordinate)
           namespace-symbol
           (required/github-namespace coordinate (read-first-form source))]
       (load-required! coordinate namespace-symbol
                       #(let [caller (ns-name *ns*)]
                          (try
                            (load-file path)
                            (finally (in-ns caller)))))))))
