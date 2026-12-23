(ns spool.ide.symbols
  "What a name means: documentation, arguments, where it is defined, which names
  there are, and which of them complete a prefix."
  (:require [clojure.java.io :as io]
            [clojure.string :as str])
  (:import (java.io File)))

(defn the-namespace
  "The namespace with a name, else `user`."
  [n]
  (or (when (seq (str n)) (find-ns (symbol (str n)))) (the-ns 'user)))

;; -- places ---------------------------------------------------------------------

(def ^:private core-places
  "Where clojure.core is defined, by name. Var metadata gives the lines of
  Clojure's own core.clj, which isn't what runs here."
  (delay
    (let [dir (io/file (System/getProperty "java.home") "core" "clojure" "core")
          definition #"^\((?:defn-?|defmacro|def|defonce|defmulti|defprotocol)\s+(?:\^\S+\s+)*([^\s()]+)"]
      (reduce (fn [places ^File f]
                (with-open [r (io/reader f)]
                  (reduce (fn [places [n line]]
                            (if-let [[_ sym] (when (str/starts-with? line "(def") (re-find definition line))]
                              (if (places sym) places (assoc places sym {:file (str (.toURI f)) :line n :column 1}))
                              places))
                          places (map vector (iterate inc 1) (line-seq r)))))
              {} (when (.isDirectory dir) (sort (filter #(str/ends-with? (str %) ".clj") (.listFiles dir))))))))

(def ^:private native-places
  "Where the functions of clojure.core are that are written in Coil. Each file
  registers some of its functions under the names that they have in Clojure. A
  function that serves several names compares its own name with them."
  (delay
    (into {}
          (for [part ["rt" "host" "compiler"]
                ^File f (sort (.listFiles (io/file (System/getProperty "java.home") "src" part)))
                :when (str/ends-with? (str f) ".coil")
                :let [lines (with-open [r (io/reader f)] (vec (line-seq r)))
                      registered (concat
                                   (for [line lines :when (str/includes? line "core! \"")
                                         [_ names function] (re-seq #"core! \"([^\"]+)\" \(fnptr-of ([^\s()]+)\)" line)
                                         n (str/split names #" ")]
                                     [n function])
                                   ;; A function that is compiled once for each of its names.
                                   (for [line lines :when (str/starts-with? line "(bind/each-name ")
                                         :let [[_ function names] (re-find #"\"clojure.core\" \S+ (\S+) (.*)\)" line)] :when names
                                         [_ n] (re-seq #"\"([^\"]+)\"" names)]
                                     [n function]))]
                :when (seq registered)
                :let [number (fn [test] (some (fn [[i line]] (when (test line) (inc i))) (map-indexed vector lines)))
                      begins (into {} (for [function (distinct (map second registered))]
                                        [function (number #(or (str/starts-with? % (str "(defn " function " ")) (str/includes? % (str "(blank! " function " "))))]))
                      compared (fn [n] (number #(and (str/includes? % (str " \"" n "\")")) (re-find #"\(= (op|name|nm) " %))))
                      shared (frequencies (map second registered))]
                [n function] registered
                :let [line (or (when (< 1 (shared function)) (compared n)) (begins function))]
                :when line]
            [n {:file (str (.toURI f)) :line line :column 1}]))))

;; Other namespaces with functions in Coil, whose vars have no :file.
(def ^:private native-files
  '{clojure.java.io ["host/java-io.coil"] clojure.math ["host/clj-math.coil"]
    clojure.core.async ["rt/ports.coil" "rt/fibers.coil" "rt/async-dispatch.coil" "rt/async.coil"]})
(defn- native-place [ns-sym n]
  (let [named (re-pattern (str "\"([^\"]* )?" (java.util.regex.Pattern/quote n) "( [^\"]*)?\""))
        lines-of (fn [^File f] (with-open [r (io/reader f)] (vec (line-seq r))))
        files (for [f (native-files ns-sym) :let [f (io/file (System/getProperty "java.home") "src" f)] :when (.isFile f)] [f (lines-of f)])]
    (some (fn [test]
            (some (fn [[^File f lines]]
                    (some (fn [[i line]] (when (test line) {:file (str (.toURI f)) :line (inc i) :column 1})) (map-indexed vector lines)))
                  files))
          ;; Where the name is told from others, else its definition, else where it is registered.
          [#(and (str/includes? % (str " \"" n "\")")) (re-find #"\(= (op|name|nm) " %))
           #(str/starts-with? % (str "(defn " n " "))
           #(and (str/starts-with? (str/triml %) "(") (re-find named %))])))

(defn file-url
  "The URL of a source file as metadata names it, or nil if there is none."
  [file]
  (when (and (seq file) (not (#{"NO_SOURCE_PATH" "NO_SOURCE_FILE"} file)))
    (let [f (io/file file)]
      (cond (.isFile f) (str (.toURI (.getAbsoluteFile f)))
            (.isAbsolute f) nil
            :else (some-> (io/resource file) str)))))

(defn place
  "{:file URL :line :column} of a var, or nil."
  [v]
  (let [{:keys [file line column ns name]} (meta v)]
    (if (= 'clojure.core (some-> ns ns-name)) (or (get @core-places (str name)) (get @native-places (str name)))
        (if-let [url (file-url file)]
          {:file url :line (or line 1) :column (or column 1)}
          (when (and ns (not file)) (native-place (ns-name ns) (str name)))))))

(defn namespace-file
  "The URL of the source of a namespace, or nil."
  [n]
  (let [base (-> (str n) (str/replace "-" "_") (str/replace "." "/"))]
    (or (some #(some-> (io/resource (str base %)) str) [".clj" ".cljc"])
        (when-let [space (find-ns (symbol (str n)))]
          (some #(file-url (:file (meta %))) (vals (ns-interns space)))))))

;; -- information ----------------------------------------------------------------

(defn- special [sym]
  (when (special-symbol? sym)
    (let [doc ((requiring-resolve 'clojure.repl/special-doc) sym)]
      (merge {:name sym :special-form true} (select-keys doc [:doc :forms :url])))))

(defn- members [^Class c member]
  (filter #(= member (.getName ^java.lang.reflect.Member %))
          (concat (.getMethods c) (.getFields c))))

(defn- class-named [ns sym]
  (let [c (try (ns-resolve ns sym) (catch Exception _ nil))] (when (class? c) c)))

(defn- argument-types [m]
  (when (instance? java.lang.reflect.Method m)
    (mapv #(symbol (.getSimpleName ^Class %)) (.getParameterTypes ^java.lang.reflect.Method m))))

(defn- member-info [^Class c member]
  (when-let [found (seq (members c member))]
    {:class (.getName c) :member member
     :arglists (or (seq (distinct (keep argument-types found))) nil)}))

(defn- describe
  "What SYM means in namespace NS, as a map with some of :ns :name :doc
  :arglists :forms :macro :special-form :file :line :column :class :member,
  or nil if it has no meaning there. Without PLACE? the source is not looked for."
  [ns sym place?]
  (let [ns (the-namespace ns)
        sym (symbol (str sym))
        text (str sym)
        qualifier (namespace sym)
        v (try (ns-resolve ns sym) (catch Exception _ nil))]
    (cond
      (special-symbol? sym) (special sym)
      (var? v) (let [m (meta v)
                     bound (when (bound? v) @v)]
                 (merge (dissoc m :file :line :column)
                        {:ns (ns-name (:ns m)) :name (:name m)
                         :kind (cond (:macro m) :macro (or (fn? bound) (instance? clojure.lang.MultiFn bound)) :function :else :var)}
                        (when place? (place v))))
      (class? v) {:class (.getName ^Class v)}
      (and qualifier (class-named ns (symbol qualifier)))
      (member-info (class-named ns (symbol qualifier)) (str/replace (name sym) #"^\." ""))
      :else
      (when-let [n (or (get (ns-aliases ns) sym) (find-ns sym))]
        (merge {:ns (ns-name n) :name (ns-name n) :kind :namespace :doc (:doc (meta n))}
               (when-let [url (when place? (namespace-file (ns-name n)))] {:file url :line 1 :column 1}))))))

(defn info "What a name means, and where it is defined." [ns sym] (describe ns sym true))

(defn eldoc
  "The part of `info` that is shown while typing."
  [ns sym]
  (when-let [{:keys [class member special-form forms arglists] :as i} (describe ns sym false)]
    (let [args (cond special-form (map #(if (seq? %) (vec (rest %)) [%]) forms) :else arglists)]
      (cond-> {:type (if (or args member) "function" "variable")
               :eldoc (mapv (fn [args] (mapv pr-str args)) args)
               :name (str (or member (:name i) class))
               :ns (str (or (:ns i) ""))
               :docstring (or (:doc i) "")}
        class (assoc :class class)
        member (assoc :member member)))))

;; -- completion -----------------------------------------------------------------

(defn- matches?
  "Does PREFIX begin NAME, or do its pieces begin successive words of it, as
  `r-k` does with `reduce-kv`?"
  [^String prefix ^String name]
  (or (str/starts-with? name prefix)
      (and (seq prefix) (seq name) (= (first prefix) (first name))
           (loop [p (seq prefix) n (seq name) inside true]
             (cond (nil? p) true
                   (nil? n) false
                   (and inside (= (first p) (first n))) (recur (next p) (next n) true)
                   (#{\- \. \/} (first n))
                   (if (= (first p) (first n)) (recur (next p) (next n) true) (recur p (next n) true))
                   :else (recur p (next n) false))))))

(defn- var-candidate [prefix v]
  (let [{:keys [ns name macro arglists doc private deprecated]} (meta v)]
    (cond-> {:candidate (str prefix name) :ns (str (some-> ns ns-name)) :arglists (map pr-str arglists)
             :type (cond macro "macro" arglists "function" (and (bound? v) (fn? @v)) "function" :else "var")}
      doc (assoc :doc doc) private (assoc :private "true") deprecated (assoc :deprecated "true"))))

(defn- pattern-names [x]
  (cond (symbol? x) (when-not (= '& x) [x])
        (vector? x) (mapcat pattern-names (remove keyword? x))
        (map? x) (concat (mapcat pattern-names (remove keyword? (keys x)))
                         (mapcat #(map (comp symbol name) (get x %)) (filter #(and (keyword? %) (#{"keys" "syms" "strs"} (name %))) (keys x)))
                         (when-let [as (:as x)] [as]))))

(defn- locals
  "The names that the forms around __prefix__ bind."
  [context]
  (let [form (try (binding [*read-eval* false] (read-string {:read-cond :allow} context)) (catch Exception _ nil))
        here? (fn here? [x] (or (= x '__prefix__) (and (symbol? x) (str/includes? (str x) "__prefix__"))
                                (and (coll? x) (boolean (some here? (if (map? x) (mapcat identity x) x))))))
        bound (fn [x]
                (when (seq? x)
                  (let [head (when (symbol? (first x)) (name (first x)))
                        args (rest x)
                        params (fn [forms] (mapcat #(cond (vector? %) (pattern-names %)
                                                          (and (seq? %) (vector? (first %)) (here? %)) (pattern-names (first %)))
                                                   forms))]
                    (cond
                      (contains? #{"fn" "defn" "defn-" "defmacro" "defmethod" "fn*"} head)
                      (concat (when (and (= "fn" head) (symbol? (first args))) [(first args)])
                              (params (if (vector? (first (drop-while #(not (or (vector? %) (seq? %))) args)))
                                        (take 1 (filter vector? args)) args)))
                      (= "letfn" head) (map first (filter seq? (first args)))
                      (= "as->" head) (filter symbol? (take 1 (rest args)))
                      (vector? (first args))
                      (mapcat pattern-names
                              (mapcat (fn [[k v]] (if (= :let k) (take-nth 2 v) (when-not (keyword? k) [k])))
                                      (partition-all 2 (first args))))))))]
    (loop [x form out []]
      (if (and (coll? x) (here? x))
        (recur (first (filter here? (if (map? x) (mapcat identity x) x))) (into out (bound x)))
        (distinct (remove '#{__prefix__} out))))))

(defn- member-candidates [prefix ns context]
  (when (str/starts-with? prefix ".")
    (let [start (subs prefix 1)
          classes (distinct (filter class? (vals (ns-imports ns))))]
      (->> classes
           (mapcat (fn [^Class c] (try (map #(.getName ^java.lang.reflect.Method %) (.getMethods c)) (catch Exception _ nil))))
           distinct
           (filter #(str/starts-with? % start))
           (map (fn [n] {:candidate (str "." n) :type "method"}))))))

(def ^:private keywords-seen (atom #{}))
(defn- note-keywords! [ns]
  ;; There is no table of all keywords, so those in the metadata and values of
  ;; the vars of a namespace serve.
  (swap! keywords-seen into
         (for [v (vals (ns-interns ns)) :when (and (bound? v) (map? @v) (counted? @v) (< (count @v) 1000))
               k (keys @v) :when (keyword? k)] k)))

(defn- resource-candidates [prefix]
  (for [root (spool.host/source-roots) :let [dir (io/file root)] :when (and (.isDirectory dir) (not= root "."))
        :let [cut (inc (str/last-index-of (str "/" prefix) "/"))
              parent (subs prefix 0 (dec cut)) start (subs prefix (dec cut))]
        ^File f (.listFiles (io/file dir parent))
        :when (str/starts-with? (.getName f) start)]
    {:candidate (str parent (.getName f) (when (.isDirectory f) "/")) :type "resource"}))

(defn- in-string? [context]
  (boolean (and context (re-find #"\"[^\"()]*__prefix__" context))))

(defn complete
  "The candidates for PREFIX in namespace NS, the best first. CONTEXT is the
  form around it with __prefix__ in its place."
  [ns prefix {:keys [context]}]
  (let [ns (the-namespace ns)
        cut (when (< 1 (count prefix)) (str/index-of prefix "/"))
        found
        (cond
          (in-string? context) (resource-candidates prefix)
          (str/starts-with? prefix "::")
          (do (note-keywords! ns)
              (for [k @keywords-seen :when (= (namespace k) (str (ns-name ns)))
                    :let [s (str "::" (name k))] :when (str/starts-with? s prefix)]
                {:candidate s :type "keyword"}))
          (str/starts-with? prefix ":")
          (do (note-keywords! ns)
              (for [k @keywords-seen :when (str/starts-with? (str k) prefix)] {:candidate (str k) :type "keyword"}))
          (str/starts-with? prefix ".") (member-candidates prefix ns context)
          cut
          (let [qualifier (subs prefix 0 cut) start (subs prefix (inc cut)) before (str qualifier "/")
                space (or (get (ns-aliases ns) (symbol qualifier)) (find-ns (symbol qualifier)))]
            (if space
              (for [[n v] (ns-publics space) :when (matches? start (str n))] (var-candidate before v))
              (when-let [^Class c (class-named ns (symbol qualifier))]
                (distinct
                 (for [m (concat (.getMethods c) (.getFields c))
                       :when (and (java.lang.reflect.Modifier/isStatic (.getModifiers ^java.lang.reflect.Member m))
                                  (str/starts-with? (.getName ^java.lang.reflect.Member m) start))]
                   {:candidate (str before (.getName ^java.lang.reflect.Member m))
                    :type (if (instance? java.lang.reflect.Method m) "static-method" "static-field")})))))
          :else
          (concat
           (for [n (when context (locals context)) :when (matches? prefix (str n))] {:candidate (str n) :type "local"})
           (for [n (keys (clojure.lang.Compiler/specials)) :when (and (nil? (namespace n)) (matches? prefix (str n)))]
             {:candidate (str n) :type "special-form"})
           (for [[n x] (ns-map ns) :when (matches? prefix (str n))]
             (if (var? x) (assoc (var-candidate "" x) :candidate (str n)) {:candidate (str n) :type "class"}))
           (for [[n _] (ns-aliases ns) :when (matches? prefix (str n))] {:candidate (str n) :type "namespace"})
           (for [n (map (comp str ns-name) (all-ns)) :when (matches? prefix n)] {:candidate n :type "namespace"})
           (when (str/includes? prefix ".")
             (for [n (map str (spool.host/known-classes)) :when (str/starts-with? n prefix)] {:candidate n :type "class"}))))]
    (->> found
         (reduce (fn [[seen out] c] (if (seen (:candidate c)) [seen out] [(conj seen (:candidate c)) (conj out c)])) [#{} []])
         second
         (sort-by (fn [{:keys [candidate type]}]
                    [(if (= "local" type) 0 1) (if (str/starts-with? candidate prefix) 0 1) (count candidate) candidate])))))

;; -- queries --------------------------------------------------------------------

(defn inlined? "Is it a namespace that a library made for itself?" [n]
  (boolean (re-find #"^(mranderson|.*\.inlined-deps\.)" (str n))))

(defn namespaces
  "The names of the loaded namespaces, except those that match one of the patterns."
  [excluded]
  (let [patterns (map re-pattern excluded)]
    (->> (all-ns) (map (comp str ns-name)) (remove inlined?)
         (remove (fn [n] (some #(re-find % n) patterns))) sort)))

(defn project-file? "Does a file: URL name a file of the project?" [url]
  (and url (str/starts-with? url "file:")
       (let [path (subs url 5) own (str (System/getProperty "user.dir") "/")]
         (and (str/starts-with? path own)
              (not (spool.host/installed-source? (str/replace path #"^.*/(?:stdlib|compatibility|core)/" "")))))))

(defn project-namespace? "Is the source of a loaded namespace in the project?" [ns]
  (project-file? (some #(file-url (:file (meta %))) (vals (ns-interns ns)))))

(defn vars
  "The vars that a query describes. Its keys are those of the editors' `var-query`."
  [{:keys [ns-query private? test? exactly search search-property include-meta-key exclude-meta-key]}]
  (if (seq exactly)
    (keep #(some-> (try (find-var (symbol %)) (catch IllegalArgumentException _ nil))) exactly)
    (let [{names :exactly :keys [project? include-regexps exclude-regexps]} ns-query
          spaces (cond->> (if (seq names)
                            (map #(or (find-ns (symbol (str %)))
                                      (throw (ex-info (str "No namespace " %) {:spool.ide/problem :namespace-not-found}))) names)
                            (sort-by ns-name (all-ns)))
                   project? (filter project-namespace?)
                   (seq include-regexps) (filter (fn [n] (some #(re-find (re-pattern %) (str (ns-name n))) include-regexps)))
                   (seq exclude-regexps) (remove (fn [n] (some #(re-find (re-pattern %) (str (ns-name n))) exclude-regexps))))
          has? (fn [ks v] (some #(get (meta v) (keyword %)) ks))
          pattern (some-> search re-pattern)]
      (cond->> (mapcat #(vals (if (or private? test?) (ns-interns %) (ns-publics %))) spaces)
        test? (filter (comp :test meta))
        (seq include-meta-key) (filter #(has? include-meta-key %))
        (seq exclude-meta-key) (remove #(has? exclude-meta-key %))
        pattern (filter #(some->> (if (= "doc" (some-> search-property name)) (:doc (meta %)) (subs (str %) 2)) (re-find pattern)))))))

(defn apropos [query full-doc?]
  (->> (vars query)
       (map (fn [v]
              (let [{:keys [doc macro arglists]} (meta v)]
                {:name (subs (str v) 2)
                 :type (cond macro :macro arglists :function :else :variable)
                 :doc (cond (nil? doc) "(not documented)" full-doc? doc
                            :else (first (str/split (str/trim doc) #"(?<=\.)\s|\n\s*\n")))})))
       (sort-by :name)))

(defn undef!
  "Take a name out of a namespace, whether it is an alias or a var."
  [ns sym]
  (let [ns (the-namespace ns) sym (symbol (str sym)) n (symbol (name sym))]
    (if-let [q (some-> (namespace sym) symbol)]
      (ns-unmap (get (ns-aliases ns) q q) n)
      (do (ns-unalias ns n) (ns-unmap ns n)))
    nil))
