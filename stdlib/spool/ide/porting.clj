(ns spool.ide.porting
  "Reads the sources of a library as Spool would, and tells which uses of Java in
  them have nothing behind them here, before anything runs.

  A call of a class or method that is missing compiles, and fails when it is
  reached. So a library can load and still have parts that do not work.

  The problems are :class and :member, which are not here; :unknown-method, which
  no class here has; :gen-class; :unchecked, where only a call tells; and :named
  for a missing class that is only imported or a hint, which does no harm."
  (:require [clojure.java.io :as io]
            [clojure.string :as str])
  (:import (java.io File)))

;; Importing a class makes it known, so this is what there was at first.
(def ^:private classes (set (map str (spool.host/known-classes))))

(def ^:private advice
  [[#"^java\.awt\.|^javax\.swing\.|^javafx\." "There is no toolkit for windows. Bind one of the system with spool.ffi."]
   [#"^java(x)?\.sql\." "Database drivers for Java can't run. Bind the C library of the database with spool.ffi, or run its client with spool.process."]
   [#"^java\.net\.http\.|URLConnection$" "Use a client in Clojure over spool.socket, or run curl with spool.process."]
   [#"^sun\.misc\.Unsafe$|^jdk\.internal|^java\.lang\.foreign" "Use spool.ffi, which reads and writes memory and calls C."]
   [#"^java\.lang\.invoke\.|^java\.lang\.reflect\." "Use functions, protocols, or clojure.reflect. Fields and methods can't be looked up by reflection beyond what is implemented."]
   [#"ClassLoader$|^java\.lang\.instrument|^java\.lang\.management" "There are no class files to load. Use eval and require."]
   [#"^javax\.crypto\.|^java\.security\." "Bind the CommonCrypto functions of the system with spool.ffi. MessageDigest and SecureRandom are here."]
   [#"^javax\.xml\.|^org\.w3c\.|^org\.xml\." "Use a parser in Clojure, such as clojure.xml."]
   [#"^java\.beans\." "Write the map that `bean` gave by hand, from the methods that are needed."]
   [#"^java\.util\.concurrent\." "Use core.async, future, promise, agents or java.util.concurrent.ThreadPoolExecutor."]
   [#"^clojure\.lang\." "This is an internal class of Clojure. Use the function or protocol of clojure.core that it is behind."]
   [#"^java\.|^javax\.|^sun\.|^com\.sun\." "Nothing takes its place. Put the use in a #?(:spool ...) branch."]
   [#"" "This is from a library, and one written in Java can't run here. Look for one in Clojure, or bind one in C with spool.ffi."]])

(defn- advice-for [class-name] (some (fn [[p text]] (when (re-find p class-name) text)) advice))

;; -- what is here -------------------------------------------------------------------

(def ^:private object-methods (into #{} (map #(.getName ^java.lang.reflect.Method %)) (.getMethods Object)))

(def ^:private members-of
  "The names of the members of a class, or nil if there is no list of them."
  (memoize
    (fn [class-name]
      (let [c (try (Class/forName class-name) (catch Throwable _ nil))
            names (when c (into #{} (map #(.getName ^java.lang.reflect.Member %)) (concat (.getMethods ^Class c) (.getFields ^Class c))))]
        (when (seq (remove object-methods names)) names)))))

(def ^:private clojure-members
  "Methods of the interfaces of Clojure that its values answer to."
  (into #{} (map str)
        '[addMethod alterRoot applyTo assoc assocN asTransient bindRoot comparator compareAndSet conj cons contains containsKey count
          deref disjoin dispatchFn empty entryAt equiv first get getMethodTable getName getNamespace getRawRoot hasheq hasRoot invoke
          isBound isRealized key kvreduce length meta next ns nth numerator denominator peek persistent pop reduce reset rseq seq setMacro swap sym
          toSymbol val valAt withMeta without]))

(def ^:private any-member
  "The names of the methods of all classes, for a call on something of unknown type."
  (delay (into clojure-members (mapcat members-of) (conj classes "clojure.lang.LineNumberingPushbackReader" "clojure.lang.Namespace"))))

(defn- presence
  "Is a class here? :here, :missing, or :unchecked for a class of Clojure's own
  that shows nothing of itself: the runtime answers for some of their static
  members, and only a call tells which."
  [class-name]
  (cond (contains? classes class-name) :here
        (not (str/starts-with? class-name "clojure.lang.")) :missing
        :else (let [^Class c (try (Class/forName class-name) (catch Throwable _ nil))]
                (if (and c (or (.isInterface c) (< 1 (count (supers c))) (members-of class-name))) :here :unchecked))))

;; -- reading --------------------------------------------------------------------------

(defn- read-forms
  "The forms of a source text. Branches of reader conditionals are chosen as
  Spool does. Aliases that keywords use are made up."
  [text]
  (let [scratch (create-ns (gensym "spool.porting.scratch"))]
    (binding [*ns* scratch *read-eval* false *default-data-reader-fn* tagged-literal]
      (try
        (doseq [[_ a] (re-seq #"::([^\s/()\[\]{}\"]+)/" text) :when (not (get (ns-aliases scratch) (symbol a)))]
          (alias (symbol a) (ns-name (create-ns (symbol a)))))
        (let [r (clojure.lang.LineNumberingPushbackReader. (java.io.StringReader. text))]
          (loop [out []]
            (let [form (read {:read-cond :allow :eof ::end} r)]
              (if (= ::end form) out (recur (conj out form))))))
        (finally (remove-ns (ns-name scratch)))))))

(defn- ns-form [forms] (first (filter #(and (seq? %) (= 'ns (first %))) forms)))

(defn- imports-in [spec]
  (cond (symbol? spec) [(str spec)]
        (sequential? spec) (map #(str (first spec) "." %) (rest spec))))

(def ^:private default-imports
  (into {} (for [[n c] (ns-imports 'user)] [(str n) (.getName ^Class c)])))

;; -- checking --------------------------------------------------------------------------

(defn- check-file
  "The uses of Java in some forms: maps with :line, :what, :class and :problem,
  which is nil for one that works."
  [forms own-package?]
  (let [nsf (ns-form forms)
        clauses (when nsf (filter seq? (rest nsf)))
        imported (concat (mapcat imports-in (mapcat rest (filter #(contains? #{:import 'import} (first %)) clauses)))
                         (mapcat (fn [form] (when (and (seq? form) (= 'import (first form)))
                                              (mapcat #(imports-in (if (and (seq? %) (= 'quote (first %))) (second %) %)) (rest form))))
                                 forms))
        short-names (into default-imports (map (fn [c] [(last (str/split c #"\.")) c])) imported)
        aliases (into #{} (for [c clauses :when (= :require (first c)) lib (rest c) :when (sequential? lib)
                                [k a] (partition 2 1 lib) :when (contains? #{:as :as-alias} k)] (str a)))
        found (volatile! [])
        note! (fn [line class what problem] (vswap! found conj {:line line :class class :what what :problem problem}))
        class-of (fn [n] (or (get short-names n) (when (re-find #"^[a-z][\w-]*(\.[\w-]+)*\.[A-Z][\w$]*$" n) n)))
        ;; A class that the library makes itself with deftype and the like.
        ours? (fn [c] (own-package? c))
        check-class (fn [line c what]
                      (cond (ours? c) nil
                            (= :here (presence c)) (do (note! line c what nil) true)
                            :else (do (note! line c what
                                             (cond (= :unchecked (presence c)) :unchecked
                                                   (re-find #"^(import |\^|implements )" what) :named
                                                   :else :class))
                                      false)))
        check-member (fn [line c member what]
                       (when (check-class line c what)
                         (let [names (members-of c)]
                           (when (and names (not (contains? names member)))
                             (note! line c what (if (str/starts-with? c "clojure.lang.") :unchecked :member))))))
        walk (fn walk [form line hint]
               (let [line (or (:line (meta form)) line)]
                 (when-let [tag (and (instance? clojure.lang.IObj form) (:tag (meta form)))]
                   (when-let [c (and (symbol? tag) (class-of (str tag)))] (check-class line c (str "^" tag))))
                 (cond
                   (symbol? form)
                   (let [q (namespace form) s (str form)]
                     (cond (and q (not (aliases q)) (class-of q)) (check-member line (class-of q) (name form) s)
                           (and (nil? q) (str/ends-with? s ".") (< 1 (count s)) (not (str/starts-with? s "."))
                                (class-of (subs s 0 (dec (count s))))) (check-class line (class-of (subs s 0 (dec (count s)))) s)
                           (and (nil? q) (class-of s) (or (get short-names s) (str/includes? s "."))) (check-class line (class-of s) s)))
                   (and (seq? form) (seq form))
                   (let [head (first form) h (when (symbol? head) (str head))]
                     (cond
                       (contains? #{'quote 'ns 'import} head) nil
                       (contains? #{"reify" "deftype" "defrecord" "extend-type" "extend-protocol"} h)
                       (doseq [x (rest form)]
                         (if-let [c (and (symbol? x) (class-of (str x)))]
                           (check-class line c (str "implements " x))
                           (walk x line nil)))
                       (= 'gen-class head) (note! line nil "(gen-class ...)" :gen-class)
                       (and h (nil? (namespace head)) (re-find #"^\.[^.-]" h))
                       (let [member (subs h 1) target (second form)
                             type (cond (string? target) "java.lang.String"
                                        (and (instance? clojure.lang.IObj target) (symbol? (:tag (meta target)))) (class-of (str (:tag (meta target))))
                                        (and (symbol? target) (nil? (namespace target)) (class-of (str target)) (get short-names (str target))) "java.lang.Class")]
                         (cond (and type (not (ours? type)) (not= :unchecked (presence type))) (check-member line type member (str h " of " type))
                               (contains? @any-member member) (note! line nil h nil)
                               (not (own-package? member)) (note! line nil h :unknown-method))
                         (run! #(walk % line nil) (rest form)))
                       ;; What a method is called on is not in its form.
                       (contains? #{"->" "some->" "cond->" "doto" ".."} h)
                       (do (walk (second form) line nil)
                           (doseq [step (drop 2 form)]
                             (let [m (if (seq? step) (first step) step)
                                   n (when (symbol? m) (str m))
                                   member (cond (nil? n) nil
                                                (= ".." h) (str/replace n #"^\." "")
                                                (re-find #"^\.[^.-]" n) (subs n 1))]
                               (cond (nil? member) (walk step line nil)
                                     :else (do (note! line nil (str "." member)
                                                      (when-not (or (contains? @any-member member) (own-package? member)) :unknown-method))
                                               (when (seq? step) (run! #(walk % line nil) (rest step))))))))
                       :else (run! #(walk % line nil) form)))
                   (map? form) (run! (fn [[k v]] (walk k line nil) (walk v line nil)) form)
                   (coll? form) (run! #(walk % line nil) form))))]
    (doseq [c imported] (check-class (:line (meta nsf)) c (str "import " c)))
    (when (some #(= :gen-class (first %)) clauses) (note! (:line (meta nsf)) nil "(:gen-class)" nil))
    (run! #(walk % nil nil) forms)
    @found))

(defn- made-names
  "The classes, methods and fields that a library defines itself, also with
  macros of its own that are like deftype."
  [all-forms]
  (let [out (volatile! #{})
        add! (fn [n] (vswap! out conj (str n) (munge (str n))))]
    (letfn [(methods-in [form]
              (doseq [x (tree-seq coll? seq form) :when (and (seq? x) (symbol? (first x)) (vector? (second x)))] (add! (name (first x)))))
            (walk [form]
              (when (and (seq? form) (symbol? (first form)))
                (let [head (name (first form))]
                  (when (re-find #"^(def|reify|proxy)" head) (methods-in (rest form)))
                  (when (and (re-find #"^def[a-z-]*(type|record|interface|protocol)" head) (symbol? (second form)))
                    (add! (second form))
                    (doseq [fields (filter vector? (take 3 (drop 2 form))) x fields :when (symbol? x)]
                      (add! x)
                      (vswap! out conj (str "-" x))))))
              (when (coll? form) (run! walk form)))]
      (run! walk all-forms))
    @out))

;; -- sources ------------------------------------------------------------------------------

(defn- source-name? [n] (and (re-find #"\.cljc?$" n) (not (re-find #"(^|/)(META-INF|data_readers)" n))))

(defn sources
  "[name text] of the sources in a directory, file or jar."
  [^File f]
  (cond
    (.isDirectory f) (for [^File x (sort (file-seq f)) :when (and (.isFile x) (source-name? (str x)) (not (re-find #"/\.[^/]|/(target|node_modules)/" (str x))))]
                       [(subs (str x) (inc (count (str f)))) (slurp x)])
    (str/ends-with? (str f) ".jar") (with-open [z (java.util.zip.ZipFile. f)]
                                      (doall (for [e (enumeration-seq (.entries z)) :when (source-name? (.getName ^java.util.zip.ZipEntry e))]
                                               [(.getName ^java.util.zip.ZipEntry e) (slurp (.getInputStream z e))])))
    (.isFile f) [[(.getName f) (slurp f)]]
    :else (throw (ex-info (str "There is no " f) {}))))

(def ^:private namespace-here?
  (memoize (fn [package]
             (let [path (str/replace package "." "/")]
               (boolean (or (find-ns (symbol (str/replace package "_" "-")))
                            (some #(io/resource (str path %)) [".clj" ".cljc"])))))))

(defn check
  "The report on some sources: a map for each file with :file, :namespace,
  :uses (a count) and :problems, or :unreadable."
  [sources]
  (let [read-all (doall (for [[n text] sources]
                          (try [n (read-forms text)] (catch Exception e [n nil (or (ex-message (or (ex-cause e) e)) (str e))]))))
        packages (into #{} (keep (fn [[_ forms]] (when-let [n (second (ns-form forms))] (munge (str n))))) read-all)
        made (made-names (mapcat second read-all))
        ;; A class in the package of a namespace is from a deftype or protocol.
        needed (into #{} (for [[_ forms] read-all clause (ns-form forms) :when (and (seq? clause) (contains? #{:require :use} (first clause)))
                               lib (rest clause) :let [n (if (sequential? lib) (first lib) lib)] :when (symbol? n)]
                           (munge (str n))))
        ours? (fn [s] (or (contains? made s)
                          (and (str/includes? s ".") (not (contains? classes s))
                               (or (some #(str/starts-with? s (str % ".")) packages)
                                   (let [package (subs s 0 (str/last-index-of s "."))]
                                     (or (contains? needed package)
                                         (namespace-here? package)))))))]
    (doall
      (for [[n forms problem] read-all]
        (if problem {:file n :unreadable problem}
          (let [uses (check-file forms ours?)]
            {:file n :namespace (second (ns-form forms)) :uses (count uses)
             :problems (->> uses (filter :problem) (map #(cond-> % (:class %) (assoc :advice (advice-for (:class %)))))
                            distinct (sort-by (juxt (comp #(or % 0) :line) :what)) vec)}))))))

;; -- the report -------------------------------------------------------------------------------

(defn missing?
  "Does this problem stop code that reaches it?"
  [problem] (contains? #{:class :member :unknown-method :gen-class} (:problem problem)))

(defn- describe [{:keys [problem what]}]
  (case problem
    :class (str what "  - this class is not here")
    :member (str what "  - the class is here, this member is not")
    :unknown-method (str what "  - no class here has such a method")
    :gen-class (str what "  - there are no class files to make")
    :unchecked (str what "  - only running it tells")
    :named (str what "  - not here, but only named")))

(defn print-report
  "Prints what CHECK found. With all?, also what does no harm or is not known."
  [reports all?]
  (let [shown? (if all? (constantly true) missing?)
        problems (mapcat :problems reports)
        gone (filter missing? problems)
        unreadable (filter :unreadable reports)
        clean (count (filter #(and (not (:unreadable %)) (not-any? missing? (:problems %))) reports))]
    (doseq [{:keys [file unreadable problems]} reports :let [problems (filter shown? problems)] :when (or unreadable (seq problems))]
      (println file)
      (when unreadable (println (str "  can't be read: " unreadable)))
      (doseq [[text same] (sort-by (comp #(or % 0) :line first val) (group-by describe problems))]
        (println (str "  " (str/join "," (distinct (keep :line same))) ": " text)))
      (println))
    (when-let [groups (seq (group-by :advice (filter :advice gone)))]
      (println "What to do instead")
      (doseq [[text same] (sort-by key groups) :let [names (distinct (map :class same))]]
        (println (str "  " (str/join ", " (take 6 names)) (when (< 6 (count names)) (str " and " (- (count names) 6) " more"))))
        (println (str "    " text)))
      (println))
    (println (str clean " of " (count reports) " files use nothing that is missing. "
                  (reduce + (keep :uses reports)) " uses of Java, " (count gone) " missing"
                  (when-let [n (seq (filter #(= :unchecked (:problem %)) problems))] (str ", " (count n) " that only running tells"))
                  (when (seq unreadable) (str ", " (count unreadable) " files that can't be read")) "."))
    (when (seq gone)
      (println "Code for Spool alone goes in #?(:spool ... :clj ...) in a .cljc file."))
    (flush)))
