(ns spool.command
  "The commands of the spool program that are written in Clojure."
  (:require [clojure.main]
            [clojure.string :as str]
            [spool.nrepl :as nrepl]
            [spool.nrepl.tools])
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

(defn- repl [_] (clojure.main/repl) (System/exit 0))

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

(declare commands)

(defn- help [_]
  (println "Usage: spool [COMMAND | FILE | -m NAMESPACE | -e EXPRESSION] [ARGUMENT...]\n\nCommands:")
  (doseq [[n {:keys [doc]}] commands] (println (format "  %-9s %s" n doc)))
  (println "  build     Compile a program to an executable"))

(def ^:private commands
  (array-map
    "repl" {:doc "Evaluate what is typed (the default)" :run repl}
    "nrepl" {:doc "Start a server for editors: [--port N] [--host ADDRESS]" :run serve}
    "help" {:doc "This text" :run help}
    "version" {:doc "The version of the Clojure language" :run (fn [_] (println "Spool, Clojure" (clojure-version)))}))

(defn -main [& [command & args]]
  (if-let [{:keys [run]} (get commands command)]
    (run args)
    (fail! (str "spool " command " is not implemented yet"))))
