;; The methods of a namespace, and what a name may be referred to.
(ns namespace-members (:require [clojure.set :as set]) (:import [clojure.lang Namespace]))
(set! *warn-on-reflection* false)
(defmacro check [label expected form] `(let [v# ~form] (when-not (= ~expected v#) (throw (ex-info (str ~label " " (pr-str v#)) {})))))
(defmacro refused [label class form]
  `(check ~label ~class (try ~form :nothing-thrown (catch Throwable e# (class e#)))))

(def space (create-ns 'namespace-members.space))
(let [own (.intern space 'own)]
  (check "interned" own (.getMapping space 'own))
  (check "class" Integer (.getMapping space 'Integer))
  (.refer space 'union #'set/union)
  (check "referred" #'set/union (.getMapping space 'union))
  (check "rejected" own (let [w (java.io.StringWriter.)]
                          (binding [*err* w] (.refer space 'own #'set/union))
                          (check "report" true (.startsWith (str w) "REJECTED: attempt to replace interned var #'namespace-members.space/own with #'clojure.set/union"))
                          (.getMapping space 'own)))
  (.addAlias space 's (the-ns 'clojure.set))
  (check "alias" (the-ns 'clojure.set) (.lookupAlias space 's))
  (.removeAlias space 's)
  (check "no alias" nil (.lookupAlias space 's))
  (.unmap space 'own)
  (check "unmapped" nil (.getMapping space 'own))
  (refused "qualified" IllegalArgumentException (.intern space 'a/b)))

;; A map whose keys do not compare with a keyword.
(refused "sorted" IllegalArgumentException (.part (sorted-map 1 2)))

;; The names of the Java interface of a protocol.
(defprotocol Shape (area [this]))
(check "on" ['namespace_members.Shape "namespace_members.Shape"]
       [(:on Shape) (.getName ^Class (:on-interface Shape))])
(defrecord Square [side] Shape (area [_] (* side side)))
(defn once? [xs] (= (count xs) (count (set (map #(.getName ^Class %) xs)))))
(check "supers" [true true] [(once? (supers Square)) (contains? (supers Square) (:on-interface Shape))])
(check "bases" true (once? (bases Square)))
(check "isa" [true true] [(isa? Square (:on-interface Shape)) (contains? (ancestors Square) (:on-interface Shape))])

;; Fields with a type are converted and checked.
(defrecord Typed [^long n ^double d])
(check "typed" [1 2.0] ((juxt :n :d) (->Typed 1 2)))
(refused "text in a long" ClassCastException (->Typed "1" 2.0))
(check "literal" (->Typed 1 2.0) (read-string "#namespace_members.Typed[1 2.0]"))
(check "map literal" (->Typed 1 2.0) (read-string "#namespace_members.Typed{:n 1 :d 2.0}"))

;; A type has a method for each list of parameters, as the interfaces declare it.
(definterface Going (go [s]) (stay []))
(defprotocol Two (a [this] [this x]) (b [this]))
(deftype Both [] Two (a [_] 1) (a [_ x] 2) (b [_] 3) Going (go [_ s] 1) (stay [_] 2)
  Object (toString [_] "t") java.util.Comparator (compare [_ x y] 0))
(defn listed [methods] (sort (filter #(re-find #"\.(a|b|go|stay|compare|toString)\(" %) (map str methods))))
(let [all ["public int namespace_members.Both.compare(java.lang.Object,java.lang.Object)"
           "public java.lang.Object namespace_members.Both.a()"
           "public java.lang.Object namespace_members.Both.a(java.lang.Object)"
           "public java.lang.Object namespace_members.Both.b()"
           "public java.lang.Object namespace_members.Both.go(java.lang.Object)"
           "public java.lang.Object namespace_members.Both.stay()"
           "public java.lang.String namespace_members.Both.toString()"]]
  (check "methods" all (listed (.getMethods Both)))
  (check "own methods" all (listed (.getDeclaredMethods Both))))

;; Extending again replaces.
(defprotocol Named (label [this] [this more]))
(extend-type String Named (label ([_] "one") ([_ _] "two")))
(extend-type String Named (label ([_] "new")))
(check "replaced" "new" (label "x"))
(refused "gone" clojure.lang.ArityException (label "x" 1))
(println "Namespaces OK")
