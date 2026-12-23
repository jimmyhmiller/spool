(ns spool.ide.references
  "Who uses what: read from the sources of the namespaces that are loaded, so that
  macros and what the compiler put into its callers are found, too."
  (:require [clojure.string :as str]
            [spool.ide.symbols :as symbols])
  (:import (java.io File)))

(defn- names-in "The symbols that a binding form binds." [form]
  (filter #(and (symbol? %) (nil? (namespace %)) (not= '& %)) (tree-seq coll? seq form)))

(def ^:private binding-forms
  '#{let loop for doseq dotimes when-let if-let when-some if-some when-first with-open let* loop* binding with-redefs})
(def ^:private type-forms '#{deftype defrecord reify proxy extend-type extend-protocol})
(def ^:private function-forms '#{fn fn* defn defn- defmacro defmethod})

(defn- uses
  "Calls F with each symbol of a form that is not a local, and the place of the
  list that it is in."
  [f form]
  (letfn [(method [[params & body] locals place]
            (let [locals (into locals (names-in params))] (run! #(walk % locals place) body)))
          ;; What follows the name of a function: [params] body, or a list of that for each arity.
          (methods-of [parts locals place]
            (if-let [parts (seq (drop-while #(not (vector? %)) parts))]
              (method parts locals place)
              (doseq [x parts :when (and (seq? x) (vector? (first x)))] (method x locals place))))
          (walk [form locals place]
            (cond
              (symbol? form) (when-not (contains? locals form) (f form place))
              (and (seq? form) (seq form))
              (let [head (first form)
                    m (meta form)
                    place (if (:line m) (select-keys m [:line :column]) place)
                    core (when (and (symbol? head) (not (contains? locals head))) (symbol (name head)))]
                (cond
                  (= 'quote head) nil
                  (and (contains? binding-forms core) (vector? (second form)))
                  (do (walk head locals place)
                      (let [locals (if (contains? '#{binding with-redefs} core)
                                     (do (walk (second form) locals place) locals)
                                     (reduce (fn [locals [target init]]
                                               (if (= :let target)
                                                 (reduce (fn [locals [t i]] (walk i locals place) (into locals (names-in t))) locals (partition 2 init))
                                                 (do (walk init locals place)
                                                     (if (keyword? target) locals (into locals (names-in target))))))
                                             locals (partition-all 2 (second form))))]
                        (run! #(walk % locals place) (drop 2 form))))
                  ;; Its methods are declared there, not used.
                  (= 'defprotocol core) nil
                  (contains? type-forms core)
                  (let [fields (when (contains? '#{deftype defrecord} core) (first (filter vector? form)))
                        locals (cond-> (into locals (names-in fields)) (= 'proxy core) (conj 'this))]
                    (walk head locals place)
                    (doseq [x (rest form) :when (not (identical? x fields))]
                      (if (and (seq? x) (symbol? (first x)))
                        (methods-of (rest x) locals place)
                        (walk x locals place))))
                  (= 'letfn core)
                  (let [locals (into locals (map first (second form)))]
                    (doseq [f (second form)] (methods-of (rest f) locals place))
                    (run! #(walk % locals place) (drop 2 form)))
                  (and (= 'catch head) (symbol? (nth form 2 nil)))
                  (do (walk (second form) locals place)
                      (let [locals (conj locals (nth form 2))] (run! #(walk % locals place) (drop 3 form))))
                  (contains? function-forms core)
                  (let [own (when (contains? '#{fn fn*} core) (filter symbol? [(second form)]))
                        locals (into locals own)]
                    (walk head locals place)
                    (when (= 'defmethod core) (walk (second form) locals place) (walk (nth form 2 nil) locals place))
                    (methods-of (drop (if (= 'defmethod core) 3 1) form) locals place))
                  :else (run! #(walk % locals place) form)))
              (map? form) (doseq [[k v] form] (walk k locals place) (walk v locals place))
              (coll? form) (run! #(walk % locals place) form)))]
    (walk form #{} nil)))

(defn- file-of [url] (when (and url (str/starts-with? url "file:")) (File. (.getPath (java.net.URI. url)))))

(defn- read-uses
  "What the forms of a source file use: maps of :form, its first two elements,
  :name, the var that it defines, :line and :column, and :uses, from each var to
  its places."
  [ns ^File file]
  (binding [*ns* ns *default-data-reader-fn* tagged-literal *read-eval* false]
    (with-open [r (clojure.lang.LineNumberingPushbackReader. (clojure.java.io/reader file))]
      (loop [out []]
        (let [form (try (read {:read-cond :allow :eof ::end} r) (catch Exception _ ::end))]
          (if (= ::end form) out
              (let [found (volatile! {})
                    head (when (seq? form) (first form))
                    n (when (and (symbol? head) (re-find #"^def" (name head)) (symbol? (second form))) (second form))]
                (when-not (= 'ns head)
                  (uses (fn [sym place]
                          (when-let [v (try (ns-resolve ns sym) (catch Exception _ nil))]
                            (vswap! found update v (fnil conj []) place)))
                        form))
                (recur (conj out (merge {:form form :name n :ns (ns-name ns) :uses @found} (select-keys (meta form) [:line :column])))))))))))

(defonce ^:private known (atom {}))

(defn- forms-of [ns]
  (let [url (symbols/namespace-file (ns-name ns)) file (file-of url)]
    (when (and file (.isFile ^File file))
      (let [stamp [url (.lastModified ^File file)] [old forms] (get @known ns)]
        (map #(assoc % :file-url url)
             (if (= stamp old) forms
                 (let [forms (read-uses ns file)] (swap! known assoc ns [stamp forms]) forms)))))))

(defn- all-forms [] (mapcat forms-of (remove #(= 'clojure.core (ns-name %)) (all-ns))))

(defn- described [{:keys [ns name file-url line column]}]
  {:name (str ns (when name (str "/" name))) :file-url file-url :file file-url :line line :column column})

(defn references
  "Where a var is used: a map for each place, whose :name is the definition around it."
  [v]
  (for [form (all-forms) :let [places (get (:uses form) v)]
        ;; The definition itself is no use.
        place (distinct (if (= v (when (:name form) (ns-resolve (:ns form) (:name form)))) (remove #(= % (select-keys form [:line :column])) places) places))]
    (merge (described form) place)))

(defn- var-place [v]
  (let [{:keys [file line column]} (symbols/place v) {:keys [ns name doc]} (meta v)]
    {:name (str (ns-name ns) "/" name) :doc (some-> doc str/split-lines first str/trim) :file file :file-url file :line line :column column}))

(defn dependencies
  "The vars that the definition of a var uses, without those of clojure.core."
  [v]
  (let [{:keys [ns name]} (meta v)]
    (->> (forms-of ns) (filter #(= name (:name %))) (mapcat (comp keys :uses)) distinct
         (filter #(and (var? %) (not= v %) (not= 'clojure.core (ns-name (:ns (meta %))))))
         (map var-place) (sort-by :name))))

(defn- protocol? [x] (and (map? x) (= :spool/protocol (:spool/type x))))

(defn implementations
  "Who implements a protocol, or the methods of a multimethod: {:kind :impls}."
  [v]
  (let [x (when (bound? v) @v)
        head #(let [h (first (:form %))] (when (symbol? h) (name h)))]
    (cond
      (instance? clojure.lang.MultiFn x)
      (let [written (for [f (all-forms) :when (and (= "defmethod" (head f)) (= v (ns-resolve (:ns f) (second (:form f)))))]
                      (let [value (nth (:form f) 2)] (assoc (described f) :dispatch-value (pr-str value) :name (pr-str value))))]
        {:kind "multimethod" :dispatch-values (sort (map pr-str (keys (methods x)))) :impls written})
      (protocol? x)
      {:kind "protocol"
       :impls (vec
               (for [f (all-forms) :when (and (contains? (:uses f) v) (not= "defprotocol" (head f)))
                     n (case (head f)
                         ("deftype" "defrecord") [(str (:ns f) "." (second (:form f)))]
                         "extend-type" [(str (second (:form f)))]
                         "extend-protocol" (map str (filter #(or (symbol? %) (nil? %)) (drop 2 (:form f))))
                         "extend" [(str (second (:form f)))]
                          ;; reify in a function
                         (when (some #(and (seq? %) (= 'reify (first %)) (some #{(:name (meta v))} (map (fn [s] (when (symbol? s) (symbol (name s)))) %)))
                                     (tree-seq coll? seq (:form f)))
                           [(str "reify in " (:ns f) "/" (:name f))]))]
                 (assoc (described f) :name (if (= "" n) "nil" n))))}
      :else {:kind "other"})))

(defn protocols
  "The vars of all protocols, or of those that a class implements or that have a method."
  [& {:keys [class method]}]
  (->> (for [n (all-ns) v (vals (ns-publics n)) :when (and (bound? v) (protocol? @v))] v)
       (filter #(or (nil? class) (some (fn [c] (= c class)) (extenders @%))
                    (let [{:keys [ns name]} (meta %) own (str (munge (str (ns-name ns))) "." (munge (str name)))]
                      (some (fn [^Class i] (= own (.getName i))) (supers class)))))
       (filter #(or (nil? method) (contains? (:sigs @%) (keyword method))))
       (map var-place)))
