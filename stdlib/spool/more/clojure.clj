(ns spool.more.clojure
  "What the runtime's own classes of Clojure lack. src/rt/supplements.coil
  lists these members."
  (:require [clojure.edn :as edn])
  (:import (clojure.lang IPending Namespace Reflector)))

;;; Reflection. A field and a method without arguments can have one name, and
;;; REQUIRE-FIELD asks for the field.
(defn- field [x name] (Reflector/invokeInstanceMethod x (str "-" name) (object-array 0)))
(defn- no-arguments
  ([x name] (no-arguments x name false))
  ([x name require-field]
   (if require-field (field x name) (Reflector/invokeInstanceMethod x name (object-array 0)))))
(defn- member
  ([a b] (if (string? b) (no-arguments a b) (no-arguments b a)))
  ([a b c] (if (string? a) (Reflector/invokeInstanceMethod b a c) (Reflector/invokeInstanceMethod a b (object-array [c])))))
(spool.host/supplement! "clojure.lang.Reflector"
  {"invokeNoArgInstanceMember" no-arguments "invokeInstanceMember" member
   "getInstanceField" field "prepRet" (fn [_ x] x)
   "getMethods" (fn [^Class c arity name static]
                  (filterv (fn [^java.lang.reflect.Method m]
                             (and (= name (.getName m)) (= arity (.getParameterCount m)) (= (boolean static) (java.lang.reflect.Modifier/isStatic (.getModifiers m)))))
                           (.getMethods c)))}
  {})

;;; Readers

(defn- options [eof-is-error eof] (if eof-is-error {} {:eof eof}))
(spool.host/supplement! "clojure.lang.LispReader"
  {"read" (fn ([r opts] (read (or opts {}) r))
              ([r eof-is-error eof _] (read r (boolean eof-is-error) eof))
              ([r eof-is-error eof _ opts] (read (merge (options eof-is-error eof) opts) r)))}
  {})
(spool.host/supplement! "clojure.lang.EdnReader"
  {"readString" (fn [s opts] (edn/read-string opts s)) "read" (fn [r opts] (edn/read opts r))} {})

;;; References and namespaces

(spool.host/supplement! "clojure.lang.Delay" {"force" force} {})
(spool.host/supplement! "clojure.lang.Namespace"
  {"find" find-ns "findOrCreate" create-ns "remove" remove-ns "all" all-ns} {})
(spool.host/supplement! "clojure.lang.IReference" {}
  {"alterMeta" (fn [r f args] (apply alter-meta! r f args)) "resetMeta" reset-meta!})
(spool.host/supplement! "clojure.lang.Var" {}
  {"setMeta" (fn [v m] (reset-meta! v (assoc m :name (:name (meta v)) :ns (:ns (meta v)))) nil)})

;;; Numbers and collections

(spool.host/supplement! "clojure.lang.BigInt" {}
  {"toBigInteger" biginteger "toBigDecimal" bigdec "add" +' "multiply" *' "quotient" quot "remainder" rem "lt" <})
(spool.host/supplement! "clojure.lang.Ratio" {}
  {"bigIntegerValue" biginteger
   "decimalValue" (fn ([r] (.divide (bigdec (numerator r)) (bigdec (denominator r)) java.math.MathContext/UNLIMITED))
                      ([r mc] (.divide (bigdec (numerator r)) (bigdec (denominator r)) ^java.math.MathContext mc)))})
(spool.host/supplement! "clojure.lang.PersistentTreeMap" {} {"minKey" #(key (first %)) "maxKey" #(key (first (rseq %)))})
(spool.host/supplement! "clojure.lang.LazySeq" {} {"isRealized" realized?})
(spool.host/supplement! "clojure.lang.ISeq" {} {"more" rest})
(let [of-maps {"mapEquals" #(clojure.lang.APersistentMap/mapEquals %1 %2) "mapHash" #(clojure.lang.APersistentMap/mapHash %)
               "mapHasheq" #(clojure.lang.APersistentMap/mapHasheq %)}]
  (spool.host/supplement! "clojure.lang.PersistentArrayMap"
    ;; The first of equal keys stays, with the last value.
    (assoc of-maps "createAsIfByAssoc" (fn [items] (apply array-map (seq items)))) {})
  (spool.host/supplement! "clojure.lang.PersistentHashMap"
    (assoc of-maps "create" (fn [m items] (with-meta (apply hash-map (seq items)) m))) {})
  (spool.host/supplement! "clojure.lang.PersistentTreeMap"
    (assoc of-maps "create" (fn [m comparator] (with-meta (sorted-map-by (or comparator compare)) m))) {}))
(spool.host/supplement! "clojure.lang.PersistentHashSet"
  {"setEquals" (fn [s x] (or (identical? s x) (and (instance? java.util.Set x) (= (count s) (.size ^java.util.Set x)) (every? #(contains? s %) x))))} {})
(spool.host/supplement! "clojure.lang.AFn"
  {"applyToHelper" (fn [f args] (Reflector/invokeInstanceMethod f "invoke" (to-array args)))}
  {"call" (fn [f] (f)) "run" (fn [f] (f) nil)
   "throwArity" (fn [f n] (throw (clojure.lang.ArityException. n (.getName (class f)))))})
(spool.host/supplement! "clojure.lang.MapEntry" {} {"setValue" (fn [_ _] (throw (UnsupportedOperationException.)))})
(let [distance #(bit-and (int %) 31)]
  (spool.host/supplement! "clojure.lang.Numbers"
    {"shiftLeftInt" (fn [x n] (unchecked-int (bit-shift-left (int x) (distance n)))) "shiftRightInt" (fn [x n] (bit-shift-right (int x) (distance n)))
     "unsignedShiftRightInt" (fn [x n] (unchecked-int (unsigned-bit-shift-right (bit-and (int x) 0xffffffff) (distance n))))} {}))
(spool.host/supplement! "java.util.Collection" {}
  {"containsAll" (fn [^java.util.Collection c xs] (every? #(.contains c %) xs))})
