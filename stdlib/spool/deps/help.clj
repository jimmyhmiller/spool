(ns spool.deps.help
  "help/doc and help/dir of -X:deps and of tools: what a namespace whose functions
  run with -X or -T has to say. `spool -A:deps -Tname help/doc` asks a tool."
  (:require [clojure.string :as str]
            [spool.deps :as deps]))

(defn- space [{:keys [ns]}]
  (let [ns (or ns (get-in (deps/launch-basis) [:argmap :ns-default])
               (throw (ex-info "No namespace: neither :ns nor :ns-default says which" {})))]
    (require ns)
    (the-ns ns)))

(defn- functions [ns]
  (sort-by (comp name :name meta) (filter #(and (fn? @%) (not (:macro (meta %)))) (vals (ns-publics ns)))))

(defn dir
  "Print the names of the functions of :ns, or of the default namespace."
  [args]
  (run! #(println (:name (meta %))) (functions (space args))))

(defn- print-doc [v]
  (let [{:keys [ns name arglists doc]} (meta v)]
    (println "-------------------------")
    (println (str ns "/" name))
    (when arglists (prn arglists))
    (when doc (println (str "  " doc)))))

(defn doc
  "Print the documentation of the function :fn, or of all of :ns, or of the default
  namespace."
  [{f :fn :as args}]
  (if (and f (namespace f))
    (print-doc (or (requiring-resolve f) (throw (ex-info (str "Function not found: " f) {:fn f}))))
    (let [ns (space args)]
      (if f
        (print-doc (or (ns-resolve ns f) (throw (ex-info (str "Function not found: " f) {:fn f}))))
        (do (some-> (:doc (meta ns)) str/trim println)
            (println)
            (run! print-doc (functions ns)))))))
