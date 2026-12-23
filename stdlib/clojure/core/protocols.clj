;; The reduce/datafy extension points core exposes as protocols. spool implements
;; reduce natively over its own collections. A type that extends CollReduce or
;; IKVReduce has reduce and reduce-kv use what it extends them with. The defaults
;; here, for nil and Object, are the native reduce, which does not ask again.
;;
;; Datafiable and Navigable are :extend-via-metadata, as in the reference: a value
;; can carry its own datafy/nav under the method symbol in its metadata.
(ns clojure.core.protocols)

(defprotocol CollReduce
  "Protocol for collection types that can implement reduce faster than the
  sequence walk. Called by clojure.core/reduce."
  (coll-reduce [coll f] [coll f val]))

(defprotocol InternalReduce
  "Protocol for concrete seq types that can reduce themselves faster than the
  first/next walk. Called by clojure.core/reduce."
  (internal-reduce [seq f start]))

(defprotocol IKVReduce
  "Protocol for key/value collections that can implement reduce-kv themselves.
  Called by clojure.core/reduce-kv."
  (kv-reduce [amap f init]))

(let [reduced (fn ([coll f] (spool.host/reduce-natively f coll))
                  ([coll f val] (spool.host/reduce-natively f val coll)))
      reduced-kv (fn [coll f init] (spool.host/reduce-kv-natively f init coll))]
  (spool.host/reduce-defaults! reduced reduced-kv)
  (doseq [type [nil Object]]
    (extend type
      CollReduce {:coll-reduce reduced}
      InternalReduce {:internal-reduce reduced}
      IKVReduce {:kv-reduce reduced-kv})))

(defprotocol Datafiable
  :extend-via-metadata true
  (datafy [o] "Return a representation of o as data (default identity)."))

;; The defaults are what make the "default identity" in those docstrings true:
;; without them every datafy/nav on an un-extended value is a dispatch miss
;; rather than the identity clojure.datafy is written to expect.
(extend-protocol Datafiable
  nil
  (datafy [_] nil)

  Object
  (datafy [x] x))

(defprotocol Navigable
  :extend-via-metadata true
  (nav [coll k v] "Return v as it exists in coll, navigating if needed."))

(extend-protocol Navigable
  Object
  (nav [_ _ x] x))

(defn iterator-reduce!
  "Reduces the remaining elements of a java.util.Iterator with f, as
  coll-reduce does a collection: with no val, the first element is the
  initial value, and (f) is the result when there is none."
  ([iter f]
   (if (.hasNext iter)
     (iterator-reduce! iter f (.next iter))
     (f)))
  ([iter f val]
   (loop [ret val]
     (if (.hasNext iter)
       (let [ret (f ret (.next iter))]
         (if (reduced? ret)
           @ret
           (recur ret)))
       ret))))
