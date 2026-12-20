;; What libraries use of Clojure's own Java classes: static fields, Numbers,
;; the reader of string literals, and the methods of collections.
(ns interfaces
  (:import [clojure.lang Compiler LazilyPersistentVector LispReader$StringReader Numbers RT]))

(defmacro def [k v] `(vector '~k ~v))
(defn after-def [] :function)

(defn thrown [f]
  (try (f) nil (catch Throwable t (.getName (class t)))))
(defmacro fails [& body] `(thrown (fn [] ~@body)))
(defmacro check [expected actual]
  `(let [e# ~expected a# ~actual]
     (when-not (= e# a#) (throw (ex-info (str '~actual) {:expected e# :actual a#})))))

;; A macro named def is not the special form.
(check :function (after-def))
(check '[a 1] (interfaces/def a 1))
(check '(def a 1) (macroexpand-1 '(def a 1)))

(check 'clojure.core/inc (symbol #'inc))
(check 'a/b (symbol :a/b))
(check nil (keyword #'inc))
(check "java.lang.NullPointerException" (fails (with-local-vars [x 1] (symbol x))))
(check "java.lang.IllegalArgumentException" (fails (symbol 1)))

(let [ids (->> (range 8) (mapv (fn [_] (future (vec (repeatedly 500 #(RT/nextID)))))) (mapcat deref))]
  (check 4000 (count (set ids))))
(check true (identical? RT/EMPTY_ARRAY RT/EMPTY_ARRAY))
(check 0 (alength RT/EMPTY_ARRAY))
(check ["_QMARK_" "_" nil] (mapv Compiler/CHAR_MAP [\? \- \a]))
(check #{'if 'def 'clojure.core/import*} (set (filter '#{if def when clojure.core/import*} (keys Compiler/specials))))
(check false RT/checkSpecAsserts)
(check true (set! (. clojure.lang.RT checkSpecAsserts) true))
(check true @(future RT/checkSpecAsserts))
(set! (. clojure.lang.RT checkSpecAsserts) false)
(check false (. RT checkSpecAsserts))
(check "java.lang.ClassCastException" (fails (set! (. clojure.lang.RT checkSpecAsserts) 1)))
(check "java.lang.IllegalAccessError" (fails (set! (. clojure.lang.RT EMPTY_ARRAY) nil)))
(check "java.lang.UnsupportedOperationException" (fails (set! (. clojure.lang.RT missing) nil)))

(check [true false false] (mapv (partial instance? String) ["a" 1 nil]))
(check "java.lang.ClassCastException" (fails ((partial instance? :a) 1)))

(let [read-literal (LispReader$StringReader.)]
  (check true (instance? LispReader$StringReader read-literal))
  (check ["a\nA\u00e9A\"" " rest"]
         (with-in-str "a\\n\\u0041\u00e9\\101\\\"\" rest" [(read-literal *in* \" {} nil) (read-line)]))
  (let [r (java.io.PushbackReader. (java.io.StringReader. "\ud83d\ude00x\"y"))]
    (check ["\ud83d\ude00x" (int \y)] [(read-literal r \" {} nil) (.read r)]))
  (check "java.lang.RuntimeException" (fails (with-in-str "abc" (read-literal *in* \" {} nil))))
  (check "java.lang.ClassCastException" (fails (read-literal "abc" \" {} nil))))

(check [1 2] (LazilyPersistentVector/createOwning (object-array [1 2])))
(check (vec (range 100)) (LazilyPersistentVector/createOwning (to-array (range 100))))
(check {:a 1 :b 2} (#'clojure.core/imap-cons {:a 1} [:b 2]))
(check "\n" @#'clojure.core/system-newline)

(check [3 -3 2 1/2 -2 18446744073709551614N]
       [(Numbers/add 1 2) (Numbers/minus 3) (Numbers/unchecked_minus 3 1) (Numbers/divide 1 2)
        (Numbers/unchecked_multiply Long/MAX_VALUE 2) (Numbers/multiplyP Long/MAX_VALUE 2)])
(check [true false true true] [(Numbers/lt 1 2) (Numbers/gte 1 2) (Numbers/equiv 1 1.0) (Numbers/isNeg -1)])
(check "java.lang.ArithmeticException" (fails (Numbers/multiply Long/MAX_VALUE 2)))
(check "clojure.lang.ArityException" (fails (Numbers/add 1)))

;; The static types are unknown, so that each call is dispatched at run time.
(let [v (identity [1 2 3]) m (identity {:a 1}) s (identity #{1}) e (first m)]
  (check [[9 2 3] [1 2 3 4] [1 9 3] 2 :no true false [1 2] nil 3 false]
         [(.assoc v 0 9) (.assoc v 3 4) (.assocN v 1 9) (.valAt v 1) (.valAt v 9 :no) (.containsKey v 1)
          (.containsKey v 3) (.entryAt v 1) (.entryAt v 5) (.length v) (.isEmpty v)])
  (check "java.lang.IndexOutOfBoundsException" (fails (.assoc v 5 1)))
  (check [:a 1] [(.key e) (.val e)])
  (check [false true false true] [(.isEmpty m) (.isEmpty (dissoc m :a)) (.isEmpty s) (.isEmpty (map inc []))])
  (check {:a 1 :b 2} (.assocEx m :b 2))
  (check "java.lang.RuntimeException" (fails (.assocEx m :a 2)))
  (check [[0 2 3 4] 3] (let [t (.asTransient v)] [(.persistent (.conj (.assoc t 0 0) 4)) (count v)]))
  (check [1 :no {:b 2}] (let [t (.asTransient m)]
                          [(.valAt t :a) (.valAt t :b :no) (.persistent (.without (.assoc t :b 2) :a))]))
  (check [true #{2}] (let [t (.asTransient s)] [(.contains t 1) (.persistent (.disjoin (.conj t 2) 1))])))

;; Records can be functions. apply passes one sequence to applyTo.
(defrecord Invocable [a]
  clojure.lang.IFn
  (invoke [this x] [a x])
  (invoke [this x y] [a x y])
  (applyTo [this xs] [a :applied (take 3 xs)]))
(defrecord Plain [a])
(let [f (->Invocable 1) g (->Plain 1)]
  (check [[1 :a] [1 2 3] [1 :applied [0 0 1]] [[1 4]]] [(f :a) (f 2 3) (apply f 0 (range)) (mapv f [4])])
  (check "java.lang.ClassCastException" (fails (g :a))))

;; Instances of plain classes answer lookups and compare by their own methods.
(deftype Key [id note]
  clojure.lang.ILookup
  (valAt [this k] (.valAt this k nil))
  (valAt [_ k d] (case k :id id :note note d))
  Object
  (equals [_ o] (and (instance? Key o) (= id (:id o))))
  (hashCode [_] (int (mod id 3))))
(deftype Both [x]
  clojure.lang.IPersistentCollection
  (equiv [_ o] (= o :equiv))
  (count [_] 1) (cons [this _] this) (empty [this] this) (seq [_] nil)
  Object (equals [_ o] (= o :equals)) (hashCode [_] 1))
(deftype Bare [x])
(let [a (Key. 1 :a) b (Key. 1 :b) c (Key. 4 :c) m (into {} (for [i (range 40)] [(Key. i :k) i]))]
  (assert (= [1 :a nil :d] [(:id a) (:note a) (:none a) (:none a :d)]))
  (assert (= [true false false false false] [(= a b) (= a c) (= a nil) (= a {:id 1}) (= a [1])]))
  (assert (= [1 4 nil] [(get m a) (get m c) (get m (Key. 99 0))]))
  (assert (= :k (:note (key (find m b)))))
  (assert (= 40 (count (assoc m b 0))))
  (assert (= :x ({a :x} b)))
  (assert (= 2 (count (conj #{} a b c)))))
(let [b (Both. 1)]
  (assert (= [true false] [(= b :equiv) (= b :equals)]))
  (assert (= [false true] [(.equals b :equiv) (.equals b :equals)])))
(let [x (Bare. 1)] (assert (= [true false false] [(= x x) (= x (Bare. 1)) (= x 1)])) (assert (= :d (:x x :d))))
;; definterface makes a class. Its short name means the interface of the
;; namespace whose code uses it, also while another namespace is current.
(def described (definterface Shape (area []) (^long sides [])))
(deftype Square [n] Shape (area [_] (* n n)) (sides [_] 4))
(defn shape? [x] (instance? Shape x))
(defprotocol Described (describe [x]))
(extend-protocol Described Shape (describe [x] [:shape (.area x)]) Object (describe [_] :object))
(defmulti kind class)
(defmethod kind Shape [_] :shape)
(defmethod kind :default [_] :other)
(ns interfaces.other-shapes)
(definterface Shape (area []))
(deftype Circle [] Shape (area [_] 3))
(defn shape? [x] (instance? Shape x))
(assert (= [true false false true]
           [(interfaces/shape? (interfaces/->Square 1)) (interfaces/shape? (Circle.))
            (shape? (interfaces/->Square 1)) (shape? (Circle.))]))
(in-ns (quote interfaces))
(import (quote (interfaces.other_shapes Circle)))
(let [s (->Square 3) c (Circle.)]
  (check [true false false false false false] (mapv shape? [s c 1 nil "s" {}]))
  (check [true true false] [(instance? interfaces.Shape s) (instance? interfaces.other_shapes.Shape c) (instance? interfaces.Shape c)])
  (check [[:shape 9] :object :shape :other] [(describe s) (describe c) (kind s) (kind c)])
  (check [true true] (let [r (reify Shape (area [_] 7) (sides [_] 2))] [(shape? r) (= [7 2] [(.area r) (.sides r)])]))
  (check [true true false] [(class? Shape) (.isInterface Shape) (.isInterface Square)])
  (check ["interfaces.Shape" "interfaces.other_shapes.Shape"] (mapv #(.getName %) [described (resolve (quote interfaces.other_shapes.Shape))]))
  (check [true true] [(= Shape described (resolve (quote Shape)) (get (ns-imports (quote interfaces)) (quote Shape))) (isa? Square Shape)])
  (check #{Shape Object clojure.lang.IType} (supers Square)))
(println "Interfaces OK")
