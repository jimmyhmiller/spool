(ns spool.exec
  "What runs after -X and -T: a function that gets one map, from :exec-args of
  the aliases and from the command line, as the Clojure CLI has it."
  (:require [clojure.edn :as edn]))

(defn- fail! [& text] (throw (ex-info (apply str text) {:type ::exec})))

(defn- qualified
  "The function named F, with the :ns-aliases and the :ns-default of the aliases."
  [f {:keys [ns-aliases ns-default]}]
  (cond
    (not (symbol? f)) (fail! "Expected function symbol: " (pr-str f))
    (namespace f) (symbol (str (get ns-aliases (symbol (namespace f)) (namespace f))) (name f))
    ns-default (symbol (str ns-default) (name f))
    :else (fail! "Unqualified function can't be resolved: " f)))

(defn- read-arg [text]
  (try (edn/read-string {:default tagged-literal} text)
       (catch RuntimeException e (fail! "Unreadable arg: " (pr-str text) " (" (ex-message e) ")"))))

(defn- arguments
  "BASE with the keys and values of ARGS, where a vector is a path. A map may be
  the last argument, which is merged."
  [base args]
  (loop [m (or base {}) [k & [v & more :as after]] (map read-arg args)]
    (cond
      (and (nil? k) (empty? after)) m
      (seq after) (recur (assoc-in m (if (vector? k) k [k]) v) more)
      (map? k) (merge m k)
      :else (fail! "Key is missing value: " (pr-str k)))))

(defn -main
  "OPTIONS is the edn of the combined aliases. Then come the function, unless the
  aliases have an :exec-fn, and its arguments."
  [options & args]
  (let [{:keys [exec-fn exec-args] :as options} (edn/read-string {:default tagged-literal} options)
        args (if (= ["-"] args) (map pr-str (edn/read-string (str "[" (slurp *in*) "]"))) args)
        named (when (seq args) (read-arg (first args)))
        [f args] (if (symbol? named) [named (rest args)] [exec-fn args])
        _ (when-not f (fail! "No function found on command line or in :exec-fn"))
        f (qualified f options)
        m (arguments exec-args args)
        space (symbol (namespace f))]
    (try (require space)
         (catch java.io.FileNotFoundException e
           (if (find-ns space) nil (throw e))))
    (if-let [v (resolve f)]
      (v m)
      (fail! "Function not found: " f))))
