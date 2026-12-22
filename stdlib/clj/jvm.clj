(ns clj.jvm
  "Declare typed JVM members in Clojure or inspect declarations from either language."
  (:refer-clojure :exclude [defmethod])
  (:require [spool.host :as host]))

(defn members
  "The registered declarations, optionally for a class, symbol or binary name."
  ([] (host/jvm-members))
  ([cls] (host/jvm-members cls)))

(defn missing
  "JVM member lookups that have failed in this CLI process."
  [] (host/jvm-missing))

(def ^:private aliases
  {"byte" "byte" "short" "short" "int" "int" "long" "long" "char" "char"
    "double" "double" "float" "float" "boolean" "boolean" "void" "void"
    "bytes" "[B" "shorts" "[S" "ints" "[I" "longs" "[J" "chars" "[C"
    "doubles" "[D" "floats" "[F" "booleans" "[Z" "objects" "[Ljava.lang.Object;"})

(defn- binary-name [tag]
  (cond
    (nil? tag) "java.lang.Object"
    (class? tag) (.getName ^Class tag)
    :else (let [n (str tag)]
            (or (get aliases n)
                (when (or (.contains n ".") (.startsWith n "[")) n)
                (let [c (resolve (symbol n))] (when (class? c) (.getName ^Class c)))
                (throw (IllegalArgumentException. (str "Unknown JVM type " n ". Use a fully qualified class name.")))))))

(defn- split-member [member]
  (when-not (and (symbol? member) (namespace member))
    (throw (IllegalArgumentException. "Expected package.Class/member")))
  [(binary-name (namespace member)) (name member)])

(defn- types [params]
  (mapv #(binary-name (:tag (meta %))) params))

(defn- signature [kind class-name member params ret body]
  (when-not (and (vector? params) (every? symbol? params) (not (some #{'&} params)) (seq body))
    (throw (IllegalArgumentException. (str "Expected a fixed argument vector and a body for " class-name "/" member))))
  (when (and (= :method kind) (empty? params))
    (throw (IllegalArgumentException. "An instance method needs a receiver")))
  (let [parameters (if (= kind :method) (rest params) params)
        result (if (= kind :constructor) class-name (binary-name ret))]
    [kind class-name member (types parameters) result
     `(fn ~params ~@body)]))

(defn- declare-member [kind member params result body]
  (let [[cls method] (split-member member)
        row (signature kind cls method params result body)]
    `(host/define-jvm! ~(str member (pr-str (nth row 3))) [~row])))

(defmacro defstatic
  "Declare a static method. Each type hint is a JVM parameter type.
  (defstatic java.util.Objects/isNull [^Object x] boolean (nil? x))"
  [member params result & body]
  (declare-member :static member params result body))

(defmacro defmethod
  "Declare an instance method. The first parameter is the receiver."
  [member params result & body]
  (declare-member :method member params result body))

(defmacro deffield
  "Declare a public static final field. The initializer runs once on first access."
  [member type value]
  (let [[cls field] (split-member member)]
    `(host/define-jvm! ~(str member) [[:field ~cls ~field [] ~(binary-name type) (fn [] ~value)]])))

(defn- class-member [cls [kind & more]]
  (case kind
    constructor
    (let [[params & body] more]
      (when (empty? body)
        (throw (IllegalArgumentException. "A constructor must supply the instance fields")))
      (signature :constructor cls "<init>" params cls [`(host/jvm-object ~cls (do ~@body))]))
    (method static)
    (let [[member params ret & body] more]
      (signature (keyword kind) cls (name member) params ret body))
    field
    (let [[member type value] more]
      (when-not (= 3 (count more))
        (throw (IllegalArgumentException. "Expected field name, type and initializer")))
      [:field cls (name member) [] (binary-name type) `(fn [] ~value)])
    (throw (IllegalArgumentException. (str "Unknown JVM class member " kind)))))

(defmacro defclass
  "Define a class with immutable fields, methods and optional constructors.
  A constructor returns a vector of field values. The default takes all fields."
  [cls fields & forms]
  (when-not (and (symbol? cls) (vector? fields) (every? symbol? fields))
    (throw (IllegalArgumentException. "Expected a class name and a vector of fields")))
  (let [binary (binary-name cls)
        faces (mapv binary-name (mapcat rest (filter #(= 'implements (first %)) forms)))
        declarations (remove #(= 'implements (first %)) forms)
        ctor (when-not (some #(= 'constructor (first %)) forms)
               (list 'constructor fields fields))
        rows (into [[:class binary (mapv name fields) (types fields) faces]]
                   (map #(class-member binary %) (if ctor (cons ctor declarations) declarations)))]
    `(host/define-jvm! ~binary ~rows)))
