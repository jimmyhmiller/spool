(ns spool.analyzer.warnings
  "What the compiler of the JVM says about code that is slow there: calls that
  it resolves at run time, with *warn-on-reflection*, and arithmetic on boxed
  numbers, with *unchecked-math* as :warn-on-boxed. The words and the positions
  are those of the reference, so that a library can be checked for the JVM
  here, and a hint that is missing shows. A call whose types this compiler does
  not know as the JVM would gets no warning: they are never a guess."
  (:require [spool.host :refer [form-elements form-list? form-position method-param-classes method-sig-registered?
                               constructor-fits? member-fit]]
            [spool.analyzer.diagnostics :refer [*positioned-form-box* current-form-position]]
            [spool.analyzer.hints :refer [*warnings* warning! node-jclass tag-class jvm-type]]))

(defn collected
  "What F returns, with the warnings of the code that it analyzes printed."
  [f]
  (if (or *warn-on-reflection* (= :warn-on-boxed *unchecked-math*))
    (let [found (volatile! [])
          node (binding [*warnings* found] (f))]
      (when (seq @found)
        (binding [*out* *err*] (run! println (distinct @found)) (flush)))
      node)
    (f)))

(defn- positioned! [kind text]
  (let [p (current-form-position)]
    (warning! (str kind " warning, " (or (:file p) *file*) ":" (or (:line p) 0) ":" (or (:column p) 0) " - " text))))
(defn- reflection! [& text] (positioned! "Reflection" (apply str text)))
(defn- reflective? [] (and *warnings* *warn-on-reflection*))
(defn- typed [ctx args env] (mapv #(or (node-jclass ctx % env) (jvm-type ctx % env)) args))
(defn- shown [types] (apply str (interpose ", " (map #(if (or (nil? %) (= "null" %)) "unknown" %) types))))

(defn field!
  "A read or an assignment of the field NAME of a target, whose class is CLS if
  known."
  [ctx name cls target env]
  (when (reflective?)
    (let [t (or cls (jvm-type ctx target env)) name (munge name)]
      (cond (nil? t) (reflection! "reference to field " name " can't be resolved.")
            (and (string? t) (= :absent (member-fit t name [])))
            (reflection! "reference to field " name " on " t " can't be resolved.")))))
(defn place!
  "As field!, for the target FORM of a set!, whose position counts."
  [form ctx name target env]
  (when (reflective?)
    (let [box *positioned-form-box* outer @box]
      (when (form-position form) (reset! box form))
      (field! ctx name nil target env)
      (reset! box outer))))

(defn- unmatched?
  "Whether METHOD of the class has overloads for these arguments, and none
  that takes them."
  [cls method types static?]
  (and (not-any? keyword? types)
       (method-sig-registered? cls method static? (count types))
       (nil? (method-param-classes cls method types static?))))

(defn method!
  "A call (.NAME target args*), where CLS is the class of the target if known."
  [ctx name cls target args env]
  (when (reflective?)
    (let [t (or cls (jvm-type ctx target env))]
      (cond
        (keyword? t) nil
        (empty? args) (field! ctx name cls target env)
        (nil? t) (reflection! "call to method " (munge name) " can't be resolved (target class is unknown).")
        (= "null" t) nil
        :else (let [types (typed ctx args env) name (munge name)
                    fit (when (not-any? keyword? types) (member-fit t name types))]
                (cond (= :absent fit)
                      (reflection! "call to method " name " on " t " can't be resolved (no such method).")
                      (or (false? fit) (and (nil? fit) (unmatched? t name types false)))
                      (reflection! "call to method " name " on " t " can't be resolved (argument types: " (shown types) ").")))))))

(defn static!
  "A call (CLASS/NAME args*)."
  [ctx class name args env]
  (when (and (reflective?) (seq args))
    (when-let [cls (tag-class ctx class)]
      (let [types (typed ctx args env)]
        (when (unmatched? cls (munge name) types true)
          (reflection! "call to static method " (munge name) " on " cls " can't be resolved (argument types: " (shown types) ")."))))))

(defn constructor!
  "A call (CLASS. args*)."
  [ctx class args env]
  (when (and (reflective?) (seq args))
    (when-let [cls (tag-class ctx class)]
      (let [types (typed ctx args env)]
        (when (and (not-any? keyword? types) (false? (constructor-fits? cls types)))
          (reflection! "call to " cls " ctor can't be resolved."))))))

;; -- arithmetic -----------------------------------------------------------------

;; The functions of clojure.core that the JVM compiles to a method of
;; clojure.lang.Numbers: the method, for one argument and for two, and what it
;; returns, where :number is a double if an argument is one.
(def ^:private operations
  {"+" [nil "add" :number] "+'" [nil "addP" :number] "-" ["minus" "minus" :number] "-'" ["minusP" "minusP" :number]
   "*" [nil "multiply" :number] "*'" [nil "multiplyP" :number] "/" [nil "divide" :number]
   "unchecked-add" [nil "unchecked_add" :number] "unchecked-subtract" [nil "unchecked_minus" :number]
   "unchecked-multiply" [nil "unchecked_multiply" :number] "unchecked-negate" ["unchecked_minus" nil :number]
   "inc" ["inc" nil :number] "inc'" ["incP" nil :number] "dec" ["dec" nil :number] "dec'" ["decP" nil :number]
   "unchecked-inc" ["unchecked_inc" nil :number] "unchecked-dec" ["unchecked_dec" nil :number]
   "abs" ["abs" nil :number] "num" ["num" nil :number]
   "max" [nil "max" "java.lang.Object"] "min" [nil "min" "java.lang.Object"]
   "quot" [nil "quotient" "java.lang.Number"] "rem" [nil "remainder" "java.lang.Number"]
   "<" [nil "lt" "boolean"] "<=" [nil "lte" "boolean"] ">" [nil "gt" "boolean"] ">=" [nil "gte" "boolean"] "==" [nil "equiv" "boolean"]
   "zero?" ["isZero" nil "boolean"] "pos?" ["isPos" nil "boolean"] "neg?" ["isNeg" nil "boolean"]
   "bit-not" ["not" nil "long"] "bit-and" [nil "and" "long"] "bit-or" [nil "or" "long"] "bit-xor" [nil "xor" "long"]
   "bit-and-not" [nil "andNot" "long"] "bit-shift-left" [nil "shiftLeft" "long"] "bit-shift-right" [nil "shiftRight" "long"]
   "unsigned-bit-shift-right" [nil "unsignedShiftRight" "long"]})
;; Those that take more than two arguments, two at a time from the left.
(def ^:private folded #{"+" "+'" "-" "-'" "*" "*'" "/" "max" "min" "bit-and" "bit-or" "bit-xor" "bit-and-not"})

(defn- parameter [type]
  (cond (#{"long" "int" "short" "byte"} type) "long"
        (#{"double" "float"} type) "double"
        :else "java.lang.Object"))

(defn- operate!
  "The type of METHOD of Numbers for arguments of these types, after a warning
  if it takes one of them as an object."
  [method result types]
  (let [params (if (and (= "equiv" method) (every? #{"java.lang.Number"} types)) types (mapv parameter types))
        boxed? (not-every? #{"long" "double"} params)
        result (cond (not= :number result) result
                     (some #{"double"} params) "double"
                     :else "java.lang.Number")]
    (when boxed?
      (positioned! "Boxed math" (str "call: public static " result " clojure.lang.Numbers." method
                                     "(" (apply str (interpose "," params)) ").")))
    (cond boxed? result
          (some #{"double"} params) "double"
          (= "divide" method) "java.lang.Number"
          :else "long")))

(defn math!
  "A call of the function NAME of clojure.core."
  [ctx name args env]
  (when (and *warnings* (= :warn-on-boxed *unchecked-math*))
    (when-let [[one two result] (operations name)]
      (let [n (count args) method (if (= 1 n) one two)]
        (when (and method (or (<= 1 n 2) (and (> n 2) (folded name))))
          (let [types (typed ctx args env)]
            (when-not (some keyword? types)
              (if (= 1 n)
                (operate! method result types)
                (reduce (fn [t u] (operate! method result [t u])) types)))))))))

;; -- case -----------------------------------------------------------------------

(defn case!
  "A (case expression clauses*). TYPE-OF gives the type of the expression."
  [form type-of]
  (when (reflective?)
    (let [[_ _ & clauses] (form-elements form)
          tests (mapcat (fn [[test :as clause]]
                          (cond (= 1 (count clause)) nil
                                (form-list? test) (form-elements test)
                                :else [test]))
                        (partition-all 2 clauses))]
      (cond
        (empty? tests) nil
        (every? #(and (integer? %) (<= -2147483648 % 2147483647)) tests)
        (let [t (type-of)]
          (when-not (or (keyword? t) (#{"int" "long" "short" "byte" "char" "double" "float" "boolean"} t))
            (positioned! "Performance" "case has int tests, but tested expression is not primitive.")))
        (and (not-every? keyword? tests) (not= (count tests) (count (set (map hash tests)))))
        (positioned! "Performance"
                     "hash collision of some case test constants; if selected, those entries will be tested sequentially.")))))
