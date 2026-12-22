(ns spool.main.natives
  "A project's :spool/native libraries: loading them for a run (a dependency's on
  its first require), building a missing one with the task its spec names, and
  describing them for `spool build`, which links :static archives into the binary
  and reports the libraries the binary still loads at runtime."
  (:require [clojure.string :as str]))

;; The key a :spool/native spec's candidates are read under. These three
;; spellings are the whole set — spool.deps.declarations/native-platform-keys,
;; which builds a spec's dedup identity, must list the same ones.
(defn current-platform []
  (let [os (str/lower-case (or (System/getProperty "os.name") ""))]
    (cond (str/includes? os "mac") :darwin
          (str/includes? os "win") :windows
          :else :linux)))

;; Load a library's declared native shared objects (deps.edn :spool/native) before
;; its Clojure is required, so its foreign-fn bindings resolve. Each entry is a
;; map: {:name "sqlite3" :darwin ["libsqlite3.0.dylib" ...] :linux ["libsqlite3.so.0" ...]}
;; with optional :optional (missing is fine — a feature-gated dep) and :process
;; (use the running process's symbols, e.g. libc sockets — no external file).
;; A :spool/native candidate that names a PATH — it has a separator — is relative
;; to the project, not to the current directory. dlopen draws the same line:
;; a name with no separator is searched for, a name with one is used as given.
;; Without this, a project that keeps its shared library beside its sources
;; ("native/libfoo.so", which is what a build task produces) loaded only when
;; spool happened to be run from the project root: `bin/spool` exports SPOOL_PWD and
;; then cd's to its own tree, so the path resolved against the wrong directory
;; and the library read as missing.
;; A leading backslash is rooted for the same reason "/" is: "\\server\share\x.dll"
;; (UNC) and "\Windows\System32\x.dll" (rooted on the current drive) are paths the
;; OS resolves, and joining either to a project directory produces one nothing
;; can open. That matters now that the Windows fallback COMPOSES candidates from
;; the loader's own search directories — a UNC entry on PATH would otherwise
;; come back as "C:/proj/\\srv\share\bin/libcrypto-3-x64.dll".
(defn path-rooted? [p]
  (or (str/starts-with? p "/")
      (str/starts-with? p "\\")
      (boolean (re-find #"^[A-Za-z]:" p))))

(defn- native-candidate [base c]
  (if (and base
           (or (str/includes? c "/") (str/includes? c "\\"))
           (not (path-rooted? c)))
    (str base "/" c)
    c))

;; The base a spec's relative paths resolve against: the deps.edn that DECLARED
;; it (spool.deps attaches the root), falling back to the project for a spec that
;; carries none — a stale cpcache entry, or a caller that built the map itself.
;; Without this a dependency's "native/libfoo.so" resolved against the APP's
;; directory, where it is not. A RECONCILED spec (spool.deps folds two
;; declarations of the same :name into one) carries a per-platform-key root for
;; every key it took from the other declaration, so those candidates still
;; resolve against the deps.edn that wrote them.
(defn- native-root [spec plat base]
  (or (get (:spool.deps/roots spec) plat) (:spool.deps/root spec) base))

;; A reconciled spec keeps each declaration's :build under the root it was
;; declared in (:spool.deps/builds), since a task builds the files ITS deps.edn
;; names. SPEC as seen by whoever needs the files under ROOT: the task declared
;; there as its :build (none when that deps.edn declared none), run in ROOT.
;; A spec that was never reconciled is returned as it is.
(defn- with-build-for [spec root]
  (if-let [bs (:spool.deps/builds spec)]
    (let [task (get bs root)]
      (cond-> (dissoc spec :build :spool.deps/builds)
        task (assoc :build task :spool.deps/build-root root)))
    spec))

;; A BUILD-TIME path (a :static archive, a -L directory) relative to that root.
;; Unlike native-candidate this prefixes a bare filename too: those paths are
;; handed to the linker, which reads "libfoo.a" as a file in the current
;; directory rather than a name to search for — dlopen's rule, which
;; native-candidate implements, is the opposite and must not change.
(defn- native-build-path [base p]
  (if (and base
           (not (str/blank? p))
           (not (path-rooted? p)))
    (str base "/" p)
    p))

;; Does NAME read as a library name — the thing a platform has a conventional
;; spelling of? A :spool/native :name is free text ("libc (POSIX sockets)"), and
;; deriving "libc (POSIX sockets).dll" from one would put noise in the
;; diagnostic and dlopen nothing.
(defn- library-name? [n]
  (and (string? n) (seq n) (re-matches #"[A-Za-z0-9_.+-]+" n)))

;; The candidates SPEC itself declares for PLAT — one string or a list of them.
(defn- native-declared [spec plat]
  (let [c (get spec plat)] (if (string? c) [c] (vec c))))

;; The candidates to try for SPEC on PLAT, in order. A spec that declares the
;; platform's key is taken at its word. One that declares none — every
;; :darwin/:linux library on Windows, which is all of jolt-lang/crypto and
;; jolt-lang/http-client — used to yield the empty list, so nothing was dlopen'd
;; and the failure still read "not found" about a search that never happened
;; (jolt-lang/jolt#989). Fall back to the platform's conventional spellings of
;; the :name, which is what load-system-library would have tried; on Windows
;; that includes the version-suffixed files (libcrypto-3-x64.dll) the OS loader
;; cannot reach from a bare name.
(defn- native-candidates [spec plat base]
  (let [declared (native-declared spec plat)
        raw (if (seq declared)
              declared
              (when (library-name? (:name spec))
                (vec (spool.ffi/system-library-candidates (:name spec)))))]
    (mapv #(native-candidate (native-root spec plat base) %) raw)))

;; What to say when nothing loaded. "tried []" was the tell for a spec with no
;; key for this platform, and it read as a missing library — it named no search
;; because none happened, and "(a task may build it)" pointed at a build for a
;; file that is already on disk. Say which keys the spec DOES declare instead.
;; A candidate that IS on disk but failed to load (a DLL whose own dependency is
;; missing, #1127) is named with the loader's reason rather than reported as
;; not found.
(defn- native-missing-msg [spec plat cands]
  (let [nm (or (:name spec) (first cands) "?")
        declared-keys (filterv #(contains? spec %) [:darwin :linux :windows])
        note (when (seq cands) (spool.ffi/load-failure-note cands))]
    (cond
      note
      (str "required native library " nm " did not load — " note)

      (seq (native-declared spec plat))
      (str "required native library " nm " not found — tried " (pr-str cands)
           " for " (name plat))

      :else
      (str "required native library " nm " has no " plat " candidates"
           (when (seq declared-keys)
             (str " (declares " (str/join ", " declared-keys) ")"))
           (if (seq cands)
             (str " — tried this platform's conventional names " (pr-str cands))
             "")))))

;; --- building a missing :spool/native library --------------------------------
;; A spec may name the task that produces it: {:name "ents" :darwin [...] :build
;; "native"}, where "native" is a task in the DECLARING library's own deps.edn.
;; A library with a C shim reached as a plain git dep then works without the
;; consumer cloning it and running the task by hand: the checkout under
;; ~/.spool/gitlibs holds the sources and nothing else ever built them.
;;
;; The build is a child `spool run <task>` in the library's root. Each [root task]
;; runs at most once per process (several specs may share one task); a lock
;; directory in the root keeps two processes from building into the same
;; checkout at once, the loser waiting and then retrying the load. Roots being
;; built by an ancestor process travel in SPOOL_NATIVE_BUILDING, so the build
;; task's own process (which applies the same project) never starts another
;; build of it — and never waits on the lock its parent holds.
(def ^:private native-builds (atom {}))   ; [root task] -> {:status n} | {:error s}

(def ^:private native-building-env "SPOOL_NATIVE_BUILDING")

(defn- native-build-off? [] (= "0" (spool.host/getenv "SPOOL_NATIVE_BUILD")))

(defn- canonical-dir [d] (.getCanonicalPath (java.io.File. ^String d)))

(defn- native-build-dir [spec base]
  (when-let [d (or (:spool.deps/build-root spec) (:spool.deps/root spec) base)]
    (canonical-dir d)))

(defn- ancestor-building? [dir]
  (let [v (spool.host/getenv native-building-env)]
    (boolean (and v (some #{dir} (str/split v #"\n"))))))

;; Spool runs the task in a process of its own. This runtime has no task runner,
;; so the message about the missing library says that nothing could build it.
(defn- spawn-native-build! [_nm _dir _task]
  {:error "this runtime does not run the tasks of a deps.edn"})

;; The build lock is a directory (mkdir is the atomic create-if-absent) holding
;; an `owner` file: "<pid> <host> <nonce>". Its holder touches the directory
;; every few seconds while the build runs, so a lock is stale once its holder is
;; dead on this host, or once its mtime stops moving — a build killed by Ctrl-C,
;; kill -9 or a crash (which never reaches the `finally` that releases it) costs
;; the next run a moment, not a wait.
(def ^:private native-lock-heartbeat-ms 5000)
(def ^:private native-lock-stale-ms 60000)

(def ^:private native-lock-host
  (delay (try (str (.getHostName (java.net.InetAddress/getLocalHost)))
              (catch Exception _ "unknown"))))

(defn- native-lock-owner-file ^java.io.File [^java.io.File lock]
  (java.io.File. lock "owner"))

;; [pid host token] from LOCK's owner file, nil when it has none (not written
;; yet, a lock an older spool took, or one gone since).
(defn- native-lock-owner [^java.io.File lock]
  (try (let [s (str/trim (slurp (native-lock-owner-file lock)))
             [pid host] (str/split s #" ")]
         (when-let [pid (and pid (parse-long pid))] [pid host s]))
       (catch Exception _ nil)))

(defn- pid-alive? [pid]
  (try (.isPresent (java.lang.ProcessHandle/of pid))
       (catch Exception _ true)))

;; Why LOCK is stale, or nil while its holder may still be building.
(defn- native-lock-stale [^java.io.File lock owner]
  (let [[pid host] owner]
    (cond
      (and pid (= host @native-lock-host) (not (pid-alive? pid)))
      (str "its holder, pid " pid ", is gone")

      (> (- (System/currentTimeMillis) (.lastModified lock)) native-lock-stale-ms)
      "it has not been refreshed for a minute")))

(defn- delete-native-lock! [^java.io.File lock]
  (.delete (native-lock-owner-file lock))
  (.delete lock))

;; Break a stale LOCK. It is renamed aside first, so of two waiters that both
;; judged it stale only one takes it; and the one that did checks it took the
;; lock it judged (same owner line), putting back a fresh lock some other process
;; took in between rather than deleting it.
(defn- break-native-lock! [^java.io.File lock owner]
  (let [aside (java.io.File. (str (.getPath lock) ".stale-"
                                  (.pid (java.lang.ProcessHandle/current)) "-"
                                  (System/nanoTime)))]
    (when (.renameTo lock aside)
      (if (= (nth owner 2 nil) (nth (native-lock-owner aside) 2 nil))
        (delete-native-lock! aside)
        (when-not (.renameTo aside lock) (delete-native-lock! aside))))))

;; Take DIR's build lock, waiting while another process holds it. Answers true
;; when it had to wait — the other process has probably built the library, so
;; the caller tries the load again before building anything itself.
(defn- acquire-native-lock! [^java.io.File lock nm]
  (loop [waited? false, said? false, vanished 0]
    (if (.mkdir lock)
      waited?
      (let [owner (native-lock-owner lock)]
        (cond
          ;; Gone between the mkdir and this check: its holder just released
          ;; it, so try again, as a waiter (its build may have just produced
          ;; the library). Only a lock that never appears (an unwritable or
          ;; missing dir) is an error.
          (not (.exists lock))
          (if (< vanished 50)
            (recur true said? (inc vanished))
            (throw (ex-info (str "cannot create " (.getPath lock)) {})))

          :else
          (if-let [why (native-lock-stale lock owner)]
            (do (binding [*out* *err*]
                  (println (str "spool: removing a stale native build lock for " nm
                                " (" why "): " (.getPath lock))))
                (break-native-lock! lock owner)
                (recur waited? said? vanished))
            (do (when-not said?
                  (binding [*out* *err*]
                    (println (str "spool: waiting for another spool building " nm
                                  (when-let [pid (first owner)] (str " (pid " pid ")"))
                                  "; if no build is running, delete "
                                  (.getPath lock)))))
                (Thread/sleep 200)
                (recur true true vanished))))))))

;; Record this process as LOCK's holder and keep its mtime fresh until the
;; answered fn is called, which stops the heartbeat and releases the lock — only
;; if it is still ours (a waiter may have judged it stale and broken it).
(defn- hold-native-lock! [^java.io.File lock]
  (let [line (str (.pid (java.lang.ProcessHandle/current)) " " @native-lock-host
                  " " (System/nanoTime))
        _ (try (spit (native-lock-owner-file lock) line) (catch Exception _ nil))
        stop (atom false)
        beat (doto (Thread.
                    ^Runnable
                    (fn []
                      (loop []
                        (when-not @stop
                          (try (Thread/sleep native-lock-heartbeat-ms)
                               (catch InterruptedException _ nil))
                          (when-not @stop
                            (.setLastModified lock (System/currentTimeMillis)))
                          (recur)))))
               (.setDaemon true)
               (.start))]
    (fn []
      (reset! stop true)
      (.interrupt beat)
      (when (= line (nth (native-lock-owner lock) 2 nil))
        (delete-native-lock! lock)))))

;; Build SPEC's library with its :build task, then try LOAD! again. Answers
;; [hit result], result being the build's {:status n} / {:error s}.
(defn- build-native! [spec dir load!]
  (let [task (str (:build spec))
        nm (or (:name spec) task)
        k [dir task]]
    (if-let [r (get @native-builds k)]
      [(load!) r]
      (let [lock (java.io.File. (str dir "/.spool-native-build.lock"))
            waited? (try (acquire-native-lock! lock nm)
                         (catch Exception e {:error (ex-message e)}))]
        (if (map? waited?)
          [nil waited?]
          (let [release! (hold-native-lock! lock)]
            (try
              (or (when waited? (when-let [h (load!)] [h {:status 0}]))
                  (let [r (spawn-native-build! nm dir task)]
                    (swap! native-builds assoc k r)
                    [(load!) r]))
              (finally (release!)))))))))

;; Build a missing library whose spec names its task — except the project's own
;; library under a task (strict? false): the task being run may BE that build,
;; or one that must not trigger it (a clean), and a task that needs the library
;; can :depends on its build. DIR is the spec's build dir, nil when it has no
;; :build or nothing is missing.
(defn- auto-build-native? [dir strict? base]
  (boolean (and dir
                (not (native-build-off?))
                (not (ancestor-building? dir))
                (or strict? (not= dir (some-> base canonical-dir))))))

;; What the missing-library message adds about the :build task, if anything.
(defn- native-build-note [spec dir result cands]
  (when-let [task (:build spec)]
    (let [where (str "task " task " in " dir)]
      (cond
        (:error result)
        (str "; building it failed: " (:error result) " (" where ")")

        (and result (not (zero? (:status result))))
        (str "; building it failed: " where " exited with status " (:status result))

        (and result (seq cands) (spool.ffi/load-failure-note cands))
        (str " (built by " where ")")

        result
        (str "; " where " ran but did not produce it")

        (native-build-off?)
        (str "; " where " builds it (auto-build is off: SPOOL_NATIVE_BUILD=0)")

        :else
        (str "; " where " builds it")))))

(defn- native-load-candidates [spec plat base]
  ;; a :static spec's conventional names are not derived here: its
  ;; symbols come from its archive (preloaded by `spool build`,
  ;; linked into the binary), and a same-named shared object the
  ;; loader happens to find is a different library — it answered
  ;; the build's calls in the archive's place, and for "crypto"
  ;; on macOS it is Apple's libcrypto.dylib, which aborts the
  ;; process. Candidates the spec DECLARES are still loaded.
  (if (:static spec)
    (mapv #(native-candidate (native-root spec plat base) %)
          (native-declared spec plat))
    (native-candidates spec plat base)))

;; A required library none of whose candidates loaded: an error when strict?,
;; otherwise a warning (or nothing, under the auto-build that is producing it).
(defn- bare-name? [c] (not (or (str/includes? c "/") (str/includes? c "\\"))))

(defn- discover-note [cands]
  (when (and (some bare-name? cands)
             (not= "0" (spool.host/getenv "SPOOL_NATIVE_DISCOVER")))
    "; autodiscovery found no other copy (set its path in deps.local.edn, or run a spool.configure task)"))

(defn- report-missing-native! [spec plat cands dir result buildable? strict?]
  (let [msg (str (native-missing-msg spec plat cands)
                 (when dir (native-build-note spec dir result cands))
                 (discover-note cands))]
    (cond
      strict?
      (throw (ex-info msg {:native spec}))

      ;; the task an auto-build started: its parent already said
      ;; what is being built, and the library is missing by design
      (and dir (ancestor-building? dir))
      nil

      :else
      (binding [*out* *err*]
        ;; a task may still BUILD a library it declared candidates
        ;; for; it cannot build one this platform was never told
        ;; the name of.
        (println (str "warning: " msg
                      (when (and buildable? (not dir))
                        " (a task may build it)")))))))

;; A bare filename ("libcrypto.3.dylib") names a library, not a place, so it is
;; looked for: first beside the deps.edn that declared it — a project that ships
;; or builds the library into its own folder gets that copy — then wherever the
;; platform's loader finds it, and when neither opens it, autodiscovery
;; (spool.configure/locate): pkg-config's libdirs, Homebrew, the linker's
;; configured directories and the usual system ones, read without running
;; anything. Discovery runs only after every candidate failed, so a library the
;; loader already finds costs nothing extra, and never for an :optional spec: a
;; program runs without that library by design, and looking for one that is
;; absent on every start would load spool.configure and walk the filesystem each
;; time (spool.configure, or a path in deps.local.edn, finds an optional library
;; for a machine that has it somewhere unusual). SPOOL_NATIVE_DISCOVER=0 turns the
;; discovery step off; `spool run configure` records what it finds in
;; deps.local.edn instead, for a machine that wants it pinned.

(defn- project-first [cands root]
  (if root
    (vec (mapcat #(if (bare-name? %) [(str root "/" %) %] [%]) cands))
    cands))

(defn- discover-native [spec cands root]
  (when-not (= "0" (spool.host/getenv "SPOOL_NATIVE_DISCOVER"))
    (when-let [locate (try (requiring-resolve 'spool.configure/locate)
                           (catch Exception _ nil))]
      (some #(locate spec % root) (distinct (filter bare-name? cands))))))

(defn- load-native-spec! [spec plat strict? base]
  (let [spec (with-build-for spec (native-root spec plat base))
        root (native-root spec plat base)
        declared (native-load-candidates spec plat base)
        cands (project-first declared root)
        ;; Load the native RTLD_LOCAL and register its handle, so the
        ;; spec's defcfns resolve from the handle (isolated from the
        ;; process-global namespace) rather than depending on global
        ;; foreign-entry search order. load-native returns #t on success
        ;; (a handle, or Windows-global), #f when no candidate opens.
        load! #(some (fn [c] (when (spool.ffi/load-native c) c)) cands)
        hit (or (load!)
                (when (and (not (:static spec)) (not (:optional spec)) (seq declared))
                  (discover-native spec declared root)))
        ;; a task may build a library it declared candidates for, but
        ;; not one already on disk that failed to load. A :static
        ;; spec's declared shared object is built the same way; only a
        ;; missing one stays silent below.
        buildable? (and (nil? hit)
                        (not (:optional spec))
                        (seq (native-declared spec plat))
                        (nil? (spool.ffi/load-failure-note cands)))
        dir (when (and buildable? (:build spec)) (native-build-dir spec base))
        [hit result] (if (auto-build-native? dir strict? base)
                       (build-native! spec dir load!)
                       [hit nil])]
    ;; A :static spec has no runtime shared object (it's linked into a
    ;; built binary), so an interpreted `run`/`repl` has nothing to load —
    ;; skip it rather than fail. Its foreign calls only resolve in a static
    ;; build; document a dynamic candidate too to use it under `run`.
    (when (and (nil? hit) (not (:optional spec)) (not (:static spec)))
      (report-missing-native! spec plat cands dir result buildable? strict?))))

;; strict? false lets a MISSING required library through with a warning instead of
;; an error. A task is the one command that may be what PRODUCES the library it
;; is declared alongside: a project whose native/ holds C sources and whose
;; :spool/native names the .so/.dylib built from them could not run its own build
;; task, because applying the project loaded the natives first and the artifact
;; was not there yet. Any task that actually needs the library still fails on
;; use, and the warning names what was missing either way.
(defn- load-natives!
  ([natives] (load-natives! natives true))
  ([natives strict?] (load-natives! natives strict? nil))
  ([natives strict? base]
   (when (seq natives)
     (let [plat (current-platform)]
       (doseq [spec natives]
         (if (:process spec)
           (spool.ffi/load-library)
           (load-native-spec! spec plat strict? base)))))))

;; --- a dependency's natives load on its first require ------------------------
;; A dependency's :spool/native libraries are not opened at startup. Each spec
;; carries the source roots of the dependency that declared it (deps.clj
;; resolve-deps), and the loader opens it the first time a namespace is read
;; off one of them, before that namespace's code runs (loader.ss
;; ldr-natives-for-file!). A program that never requires the dependency never
;; opens its library: ring-chez-adapter's hello-world no longer loads OpenSSL
;; because spool.crypto is on the roots.
;;
;; These still load at startup: a :process spec (the process's own symbols),
;; the project's own (no :spool.deps/paths), one a dependency marks :eager
;; because its C must be there before any of its namespaces loads, and any spec
;; a cpcache entry from an older spool recorded without roots.
(defn- deferred-native? [spec]
  (boolean (and (seq (:spool.deps/paths spec))
                (not (:process spec))
                (not (:eager spec)))))

;; A dependency's natives failing at first require name the dependency and the
;; namespace that triggered the load, since the failure no longer happens at
;; startup where "the project's natives" was all the context there was.
(defn- load-dependency-natives! [specs strict? base ns]
  (try
    (load-natives! specs strict? base)
    (catch clojure.lang.ExceptionInfo e
      (if-let [spec (:native (ex-data e))]
        (throw (ex-info (str (ex-message e)
                             " (declared by dependency " (or (:spool.deps/lib spec) "?")
                             (when ns (str ", loaded on first require of " ns))
                             ")")
                        (assoc (ex-data e) :ns (some-> ns str))
                        e))
        (throw e)))))

;; Load what has to be there now, and hand each dependency's natives to the
;; loader under the source roots that load them. Specs sharing a set of roots
;; (one dependency's) go in one group, in declaration order.
(defn load-project-natives! [natives strict? base]
  (load-natives! (vec (remove deferred-native? natives)) strict? base)
  (let [deferred (filter deferred-native? natives)]
    (doseq [roots (distinct (map :spool.deps/paths deferred))]
      (let [specs (vec (filter #(= roots (:spool.deps/paths %)) deferred))]
        (spool.host/defer-natives! roots
                                  (fn [ns] (load-dependency-natives! specs strict? base ns)))))))

;; --- natives in a built binary ---------------------------------------------
;; The root a spec's :static paths resolve against: the deps.edn that declared
;; the :static it carries, which reconciliation records when it took :static from
;; a farther declaration than the one that won the spec.
(defn- static-root [spec base]
  (or (get (:spool.deps/roots spec) :static) (:spool.deps/root spec) base))

;; The static-link description of a :spool/native spec for this platform, or nil.
;; :static may be flat ({:archive "…"} / {:lib "z" :libdir "…"}) or per-platform
;; ({:darwin {…} :linux {…}}). Answers ["archive" abspath] or ["lib" name libdir].
(defn- static-link-spec [spec plat base]
  (when-let [s (:static spec)]
    (let [p (get s plat)
          s (if (map? p) p s)
          ;; relative to the deps.edn that declared it, not to the build's cwd:
          ;; a dependency ships its archive beside its own sources
          root (static-root spec base)]
      (cond
        (:archive s) ["archive" (native-build-path root (:archive s))]
        (:lib s)     ["lib" (:lib s) (if-let [d (:libdir s)]
                                       (native-build-path root d)
                                       "")]
        :else        nil))))

;; The linker's arguments for one. An archive is loaded whole: nothing that is
;; linked refers to its functions, since the binary looks them up by name.
(defn- linker-flags [[kind x dir]]
  (if (= "archive" kind)
    (if (= :darwin (current-platform))
      [(str "-Wl,-force_load," x)]
      ["-Wl,--whole-archive" x "-Wl,--no-whole-archive"])
    (cond-> [] (seq dir) (conj (str "-L" dir)) true (conj (str "-l" x)))))

;; Apple's own one, and the one that tools/link-image takes on Linux.
(defn- c-compiler []
  (if (= :darwin (current-platform))
    "/usr/bin/clang"
    (or (System/getenv "CC")
        (some (fn [dir] (let [f (java.io.File. ^String dir "clang")] (when (.canExecute f) (.getPath f))))
              (str/split (or (System/getenv "PATH") "") #":"))
        "cc")))

(defn- clang [args]
  (let [p (.start (doto (java.lang.ProcessBuilder. ^java.util.List (into [(c-compiler)] args))
                    (.redirectErrorStream true)))]
    (.close (.getOutputStream p))
    (let [out (slurp (.getInputStream p))] {:status (.waitFor p) :out out})))

(defn- with-temp-dir [f]
  (let [dir (.toFile (java.nio.file.Files/createTempDirectory
                      "spool-natives" (make-array java.nio.file.attribute.FileAttribute 0)))]
    (try (f (.getPath dir))
         (finally (run! (fn [^java.io.File x] (.delete x)) (reverse (file-seq dir)))))))

;; Does the linker find a {:lib} form? Asked for :optional specs only.
(defn- lib-links? [static]
  (with-temp-dir
    (fn [dir]
      (spit (str dir "/p.c") "int main(void){return 0;}\n")
      (zero? (:status (clang (concat [(str dir "/p.c")] (linker-flags static) ["-o" (str dir "/p")])))))))

;; `spool build` links a :static archive into the binary, and the run-time load
;; in load-natives! never looks at it, so a missing archive whose spec names a
;; :build task is built here. One the task does not produce fails with what was
;; run rather than as a linker error about a missing file.
(defn- build-static-archives! [natives base]
  (let [plat (current-platform)]
    (doseq [spec (map #(with-build-for % (static-root % base)) natives)
            :when (not (or (:optional spec) (:process spec)))]
      (let [[kind archive] (static-link-spec spec plat base)
            present #(when (spool.host/file-exists? archive) archive)]
        (when (and (= "archive" kind) (not (present)))
          (let [dir (when (:build spec) (native-build-dir spec base))
                [hit result] (if (auto-build-native? dir true base)
                               (build-native! spec dir present)
                               [nil nil])]
            (when-not hit
              (throw (ex-info (str "static archive " archive " for :spool/native "
                                   (or (:name spec) "?") " not found"
                                   (when dir (native-build-note spec dir result [])))
                              {:native spec})))))))))

;; The program is compiled in this process, and its top-level forms run here. So
;; that they can call the functions of the :static archives, one throwaway
;; library is made of all of them, since one archive may refer to another.
(defn- preload-static-archives! [statics]
  (when-let [archives (seq (distinct (map second (filter #(= "archive" (first %)) statics))))]
    (with-temp-dir
      (fn [dir]
        (let [so (str dir "/native-static.so")
              {:keys [status out]} (clang (concat (if (= :darwin (current-platform))
                                                    (concat ["-dynamiclib" "-undefined" "dynamic_lookup" "-Wl,-all_load"] archives)
                                                    (concat ["-shared" "-Wl,--whole-archive"] archives ["-Wl,--no-whole-archive"]))
                                                  ["-o" so]))]
          (when-not (zero? status)
            (throw (ex-info (str "cannot link the :static archives " (str/join ", " archives) ": " (str/trim out))
                            {:archives (vec archives)})))
          (when-not (spool.ffi/load-native so)
            (throw (ex-info (str "cannot open the :static archives " (str/join ", " archives)
                                 " — " (spool.ffi/load-failure-note [so]))
                            {:archives (vec archives)}))))))))

;; An :optional spec whose :static archive is not on disk, or whose {:lib} the
;; linker does not find, is loaded at runtime like any other optional native:
;; optional means the app runs without it.
(defn- linkable [spec static]
  (when static
    (when-not (and (:optional spec)
                   (not (if (= "archive" (first static))
                          (spool.host/file-exists? (second static))
                          (lib-links? static))))
      static)))

;; The binary can be started in any directory, so a path in it is absolute. A
;; symbolic link stays one: it can point to another version later.
(defn- absolute [c]
  (if (bare-name? c) c
    (str (.normalize (.toAbsolutePath (.toPath (java.io.File. ^String c)))))))

;; What the binary does about SPEC, for the builder (src/compiler/build.coil):
;;   ["static" name flags]        — the linker's arguments that put it in the
;;                                  binary, whose own symbols are found by name
;;   ["req"|"opt" name cands]     — open the first candidate at startup
;;   ["req"|"opt" name cands roots] — a dependency's: at startup if the binary has
;;                                  a namespace from one of the roots, and else at
;;                                  the first call that needs it
;; A :process spec needs nothing.
(defn- encode-native [spec plat base]
  (let [static (linkable spec (static-link-spec spec plat base))
        label (str (or (:name spec) "?")
                   (when-let [lib (:spool.deps/lib spec)] (str " (declared by dependency " lib ")")))]
    (cond
      (:process spec) nil
      static ["static" label (linker-flags static)]
      :else
      (cond-> [(if (:optional spec) "opt" "req") label
               (mapv absolute (project-first (native-candidates spec plat base) (native-root spec plat base)))]
        (deferred-native? spec) (conj (vec (:spool.deps/paths spec)))))))

;; Say which :spool/native libraries the built binary will still open. A build is
;; otherwise self-contained, so a library that stayed dynamic is the one reason
;; the binary is not the single dependency-free artifact it is taken to be.
(defn- report-runtime-natives! [encoded]
  (let [dyn (remove #(= "static" (first %)) encoded)]
    (when (seq dyn)
      (binding [*out* *err*]
        (println (str "spool build: " (count dyn) " :spool/native "
                      (if (= 1 (count dyn)) "library is" "libraries are")
                      " loaded at runtime — the binary needs "
                      (if (= 1 (count dyn)) "it" "them")
                      " on the host; declare :static {:archive \"…\"} to link one in:"))
        (doseq [[kind label cands roots] dyn]
          (println (str "  " label
                        (when (= "opt" kind) " (optional)")
                        (when roots
                          (str " (loaded at startup if the binary carries one of the dependency's"
                               " namespaces, else at the first call that needs it)"))
                        " — " (str/join ", " cands))))))))

;; The project's :spool/native libraries for the builder: the archives are there
;; and can be called in this process, and the rest is described.
(defn bundle [natives base]
  (build-static-archives! natives base)
  (let [plat (current-platform)
        encoded (vec (keep #(encode-native % plat base) natives))]
    (preload-static-archives!
     (keep #(when-not (:process %) (linkable % (static-link-spec % plat base))) natives))
    (report-runtime-natives! encoded)
    encoded))
