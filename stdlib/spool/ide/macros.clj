(ns spool.ide.macros
  "Macros, expanded step by step or all the way, for reading."
  (:require [clojure.pprint :as pp] [clojure.walk :as walk]))

(defn- expand-one [form]
  (let [done (volatile! false)]
    (walk/prewalk #(if @done % (let [x (macroexpand-1 %)] (when-not (= x %) (vreset! done true)) x)) form)))

(def ^:private expanders
  {"macroexpand" macroexpand "macroexpand-1" macroexpand-1 "macroexpand-all" walk/macroexpand-all "macroexpand-step" expand-one})

(defn- shorten
  "How a qualified symbol would be written in namespace NS."
  [ns]
  (let [aliases (into {} (map (fn [[a n]] [(name (ns-name n)) (name a)])) (ns-aliases ns))]
    (fn [x]
      (if-not (and (symbol? x) (namespace x)) x
              (let [short (symbol (name x)) v (get (ns-map ns) short)]
                (cond (and (var? v) (= (str "#'" x) (str v))) short
                      (= (namespace x) (str (ns-name ns))) short
                      (aliases (namespace x)) (symbol (aliases (namespace x)) (name x))
                      :else x))))))

(defn expand
  "The expansion of FORM in the current namespace, as text. HOW is the name of a
  function such as macroexpand-1; NAMES is \"tidy\", \"none\" or \"qualified\"."
  [form how names meta?]
  (let [f (or (expanders how) (throw (IllegalArgumentException. (str "Unrecognized expander: " how))))
        show (case (or names "qualified") "qualified" identity "tidy" (shorten *ns*)
                   "none" #(if (and (symbol? %) (namespace %)) (symbol (name %)) %)
                   (throw (IllegalArgumentException. (str "Unrecognized value for display-namespaces: " names))))]
    (with-out-str
      (binding [*print-meta* (boolean meta?)]
        (pp/write (walk/prewalk show (f form)) :dispatch pp/code-dispatch)))))
