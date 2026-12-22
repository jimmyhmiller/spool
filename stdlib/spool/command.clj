(ns spool.command
  "The commands of the spool program that are written in Clojure."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [spool.ide.format :as formatter]
            [spool.ide.porting :as porting]
            [spool.ide.runner :as runner]
            [spool.launch :as launch]
            [spool.nrepl :as nrepl]
            [spool.nrepl.tools]
            [spool.repl])
  (:import (java.io File)))

(defn- fail! [message]
  (binding [*out* *err*] (println message))
  (System/exit 2))

(defn- options
  "The options of a command, by name. SPEC maps each spelling to [key parse]."
  [command spec args]
  (loop [[a v & more :as args] (seq args) out {}]
    (if-not args out
      (let [[k parse] (get spec a)]
        (when-not k (fail! (str "spool " command ": unknown option " a)))
        (when (nil? v) (fail! (str "spool " command ": " a " needs a value")))
        (let [x (parse v)]
          (when (nil? x) (fail! (str "spool " command ": " a " can't be " v)))
          (recur more (assoc out k x)))))))

(defn- repl [_] (spool.repl/start) (System/exit 0))

(defn- serve [args]
  (let [port-of #(let [n (parse-long %)] (when (and n (<= 0 n 65535)) n))
        given (options "nrepl" {"--port" [:port port-of] "-p" [:port port-of]
                                "--host" [:host identity] "--bind" [:host identity] "-b" [:host identity]} args)
        {:keys [port host]} (nrepl/start-server given)
        file (File. ".nrepl-port")]
    (spit file (str port))
    (.addShutdownHook (Runtime/getRuntime)
      (Thread. (fn [] (when (and (.exists file) (= (str port) (str/trim (slurp file)))) (.delete file)))))
    ;; Editors look for this line.
    (println (str "nREPL server started on port " port " on host " host " - nrepl://" host ":" port))
    (flush)
    @(promise)))

(defn- test-paths
  "The directories of a project with its tests: what the aliases add, or test."
  [aliases]
  (let [deps (when (.exists (File. "deps.edn")) (edn/read-string (slurp "deps.edn")))
        known (filter #(get-in deps [:aliases %]) aliases)
        added (mapcat #(get-in deps [:aliases % :extra-paths]) known)]
    (when (seq known) (launch/-main (apply str "-A" (map str known)) "test"))
    (or (seq (filter #(.isDirectory (File. ^String %)) added))
        (when (.isDirectory (File. "test"))
          (spool.host/set-source-roots! (distinct (concat (spool.host/source-roots) ["test"])))
          ["test"])
        (fail! "spool test: there is no directory test, and no alias adds paths. Name one with --dir."))))

(defn- format-files [args]
  (let [check? (some #{"--check"} args)
        named (remove #{"--check"} args)
        _ (when-let [bad (first (filter #(str/starts-with? % "-") (remove #{"-"} named)))] (fail! (str "spool fmt: unknown option " bad)))
        options (try (formatter/project-options ".") (catch Exception e (fail! (str "spool fmt: " (ex-message e)))))]
    (if (= ["-"] named)
      (do (print (try (formatter/format-string (slurp *in*) options)
                      (catch Exception e (fail! (str "spool fmt: " (ex-message e))))))
          (flush))
      (let [deps (when (.exists (File. "deps.edn")) (edn/read-string (slurp "deps.edn")))
            roots (or (seq named)
                      (filter #(.exists (File. ^String %))
                              (distinct (concat (or (:paths deps) ["src"]) (mapcat :extra-paths (vals (:aliases deps))) ["test" "deps.edn"]))))
            files (mapcat (fn [root]
                            (let [f (File. ^String root)]
                              (cond (.isFile f) [f]
                                    (.isDirectory f) (sort (filter #(and (.isFile ^File %) (re-find #"\.(clj[cs]?|edn|bb)$" (str %))) (file-seq f)))
                                    :else (fail! (str "spool fmt: there is no " root)))))
                          roots)
            outcomes (doall
                       (for [^File f files :let [before (slurp f)]]
                         (try (let [after (formatter/format-string before options)]
                                (cond (= before after) :same
                                      check? (do (println "Would change" (str f)) :changed)
                                      :else (do (spit f after) (println "Formatted" (str f)) :changed)))
                              (catch clojure.lang.ExceptionInfo e
                                (binding [*out* *err*] (println (str f ": " (ex-message e)))) :broken))))
            {:keys [changed broken] :or {changed 0 broken 0}} (frequencies outcomes)]
        (println (str (count files) " files, " changed (if check? " to change" " changed") (when (pos? broken) (str ", " broken " could not be read"))))
        (flush)
        (System/exit (if (or (pos? broken) (and check? (pos? changed))) 1 0))))))

(defn- library-jar
  "The newest jar of a library, or that of a version, in the local Maven repository."
  [coordinate]
  (let [[lib version] (str/split coordinate #"@" 2)
        [group artifact] (let [[g a] (str/split lib #"/" 2)] [g (or a g)])
        dir (File. (str (System/getProperty "user.home") "/.m2/repository/" (str/replace group "." "/") "/" artifact))
        number-parts (fn [^File f] (mapv #(if (re-matches #"\d+" %) (parse-long %) -1) (re-seq #"\d+|[a-zA-Z]+" (.getName f))))
        padded (fn [f] (vec (take 8 (concat (number-parts f) (repeat 0)))))
        jar (fn [^File d] (File. d (str artifact "-" (.getName d) ".jar")))
        found (filter #(.isFile ^File (jar %)) (if version [(File. dir ^String version)] (sort-by padded (.listFiles dir))))]
    (some-> (last found) jar)))

(defn- check-port [args]
  (let [all? (some #{"--all"} args) named (remove #{"--all"} args)]
    (when-let [bad (first (filter #(str/starts-with? % "-") named))] (fail! (str "spool port: unknown option " bad)))
    (let [reports (doall (mapcat (fn [n]
                                   (let [f (File. ^String n) source (if (.exists f) f (library-jar n))]
                                     (when-not source
                                       (fail! (str "spool port: there is no file, directory or jar " n ", nor such a library in ~/.m2/repository")))
                                     (when-not (.exists f) (println (str "Reading " source "\n")))
                                     (porting/check (porting/sources source))))
                                 (or (seq named) ["."])))]
      (when (empty? reports) (fail! "spool port: there are no .clj or .cljc files"))
      (porting/print-report reports all?)
      (System/exit (if (some #(or (:unreadable %) (some porting/missing? (:problems %))) reports) 1 0)))))

(defn- run-tests [args]
  (loop [[a & more] args o {:aliases [:test] :nss []}]
    (cond
      (nil? a)
      (let [{:keys [aliases nss dir watch var]} o
            dirs (or dir (test-paths aliases))
            all (if (seq nss) nss (runner/namespaces-in dirs))
            options (assoc (select-keys o [:fail-fast?]) :select (when var #(= var (subs (str %) 2))))]
        (when dir (spool.host/set-source-roots! (distinct (concat (spool.host/source-roots) dir))))
        (when (empty? all) (fail! (str "spool test: no namespaces in " (str/join ", " dirs))))
        (if watch (runner/watch all options)
          (let [passed (runner/run all options)] (flush) (shutdown-agents) (System/exit (if passed 0 1)))))
      (#{"-w" "--watch"} a) (recur more (assoc o :watch true))
      (= "--fail-fast" a) (recur more (assoc o :fail-fast? true))
      (= "--dir" a) (recur (rest more) (update o :dir (fnil conj []) (or (first more) (fail! "spool test: --dir needs a directory"))))
      (str/starts-with? a "-A:") (recur more (assoc o :aliases (map keyword (str/split (subs a 3) #":"))))
      (str/starts-with? a "-") (fail! (str "spool test: unknown option " a))
      ;; a namespace, or one test of it
      (str/includes? a "/") (recur more (-> o (assoc :var a) (update :nss conj (symbol (first (str/split a #"/"))))))
      :else (recur more (update o :nss conj (symbol a))))))

(declare commands)

(defn- help [_]
  (println "Usage: spool [COMMAND | FILE | -m NAMESPACE | -e EXPRESSION] [ARGUMENT...]\n\nCommands:")
  (doseq [[n {:keys [doc]}] commands] (println (format "  %-9s %s" n doc)))
  (println "  build     Compile a program to an executable"))

(def ^:private commands
  (array-map
    "repl" {:doc "Evaluate what is typed (the default)" :run repl}
    "nrepl" {:doc "Start a server for editors: [--port N] [--host ADDRESS]" :run serve}
    "test" {:doc "Run the tests: [NAMESPACE | NAMESPACE/TEST]... [--watch] [--fail-fast] [-A:ALIAS] [--dir DIR]" :run run-tests}
    "fmt" {:doc "Set the white space of source files right: [--check] [FILE | DIR | -]..." :run format-files}
    "port" {:doc "Find the uses of Java that would not work here: [--all] [DIR | FILE | JAR | GROUP/NAME[@VERSION]]..." :run check-port}
    "help" {:doc "This text" :run help}
    "version" {:doc "The version of the Clojure language" :run (fn [_] (println "Spool, Clojure" (clojure-version)))}))

(defn -main [& [command & args]]
  (if-let [{:keys [run]} (get commands command)]
    (run args)
    (fail! (str "spool " command " is not implemented yet"))))
