;; clojure.core.rrb-vector over the vectors of Spool, which can be joined and cut in
;; logarithmic time themselves. What these functions return are ordinary vectors, or,
;; from vector-of, those of clojure.core/vector-of.
(ns clojure.core.rrb-vector
  (:refer-clojure :exclude [vector vector-of vec subvec]))

(defn- typed? [v] (instance? clojure.core.Vec v))

(defn- check [what v]
  (when-not (vector? v)
    (throw (IllegalArgumentException. (str what " takes vectors, not " (if (nil? v) "nil" (.getName (class v))))))))

(defn- plain
  "V as a vector that the host joins and cuts: a map entry, or a vector of another
  implementation, is copied."
  [v]
  (if (and (instance? clojure.lang.APersistentVector v) (not (map-entry? v))) v (into [] v)))

(defn- join [a b]
  (check "catvec" a)
  (check "catvec" b)
  (cond
    (zero? (count a)) b
    (zero? (count b)) a
    (typed? a) (into a b)
    :else (with-meta (spool.host/catvec (plain a) (plain b)) (meta a))))

(defn catvec
  "Concatenates the given vectors in logarithmic time. The first that is not empty
  decides the type of the elements, and the metadata. To one of vector-of the others
  are added element by element."
  ([] [])
  ([v1] v1)
  ([v1 v2] (join v1 v2))
  ([v1 v2 v3] (join (join v1 v2) v3))
  ([v1 v2 v3 v4] (join (join v1 v2) (join v3 v4)))
  ([v1 v2 v3 v4 & vn] (join (join (join v1 v2) (join v3 v4)) (apply catvec vn))))

(defn subvec
  "Returns a new vector containing the elements of the given vector v
  lying between the start (inclusive) and end (exclusive) indices in
  logarithmic time. end defaults to end of vector. The result shares
  structure with v and holds on to all of it, but what vector-of returned
  is copied."
  ([v start]
   (check "subvec" v)
   (subvec v start (count v)))
  ([v start end]
   (check "subvec" v)
   (let [start (int start) end (int end)]
     (when (or (neg? start) (> end (count v)))
       (throw (IndexOutOfBoundsException. (str "There is no " start " to " end " in a vector of " (count v)))))
     (when (> start end)
       (throw (IllegalStateException. "start index greater than end index")))
     (with-meta (if (typed? v)
                  (into (empty v) (clojure.core/subvec v start end))
                  (spool.host/slice (plain v) start end))
       (meta v)))))

(defn vector
  "Creates a new vector containing the args."
  [& args]
  (into [] args))

(defn vector-of
  "Creates a new vector capable of storing homogenous items of type t,
  which should be one of :object, :int, :long, :float, :double, :byte,
  :short, :char, :boolean. Primitives are stored unboxed.

  Optionally takes one or more elements to populate the vector."
  [t & elements]
  (into (if (identical? t :object) [] (clojure.core/vector-of t)) elements))

(defn vec
  "Returns a vector containing the contents of coll. A vector is returned as it is."
  [coll]
  (if (vector? coll) coll (into [] coll)))
