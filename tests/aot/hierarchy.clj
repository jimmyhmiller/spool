;; Which interfaces and classes each kind of collection is an instance of,
;; as Clojure on the JVM says: a 1 for each kind that is.
(ns hierarchy)
(def big (zipmap (range 100) (range)))
(def kinds [{} {:a 1} big (hash-map) #{} #{1} [] [1] (subvec [1 2] 1) (sorted-map) (sorted-map 1 2) (sorted-set 1) () '(1) (first {1 2}) (seq {1 2}) (seq big) (seq [1]) (range 3) (map inc [1]) (cons 1 nil) (transient {}) (transient []) (transient #{}) (keys {1 2}) "a" nil])
(def expected
  '[clojure.lang.IEditableCollection [1 1 1 1 1 1 1 1 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0]
   clojure.lang.Associative [1 1 1 1 0 0 1 1 1 1 1 0 0 0 1 0 0 0 0 0 0 0 0 0 0 0 0]
   clojure.lang.Counted [1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 0 1 1 0 1 1 1 1 0 0 0]
   clojure.lang.IPersistentMap [1 1 1 1 0 0 0 0 0 1 1 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0]
   clojure.lang.Reversible [0 0 0 0 0 0 1 1 1 1 1 1 0 0 1 0 0 0 0 0 0 0 0 0 0 0 0]
   clojure.lang.Sorted [0 0 0 0 0 0 0 0 0 1 1 1 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0]
   clojure.lang.IKVReduce [1 1 1 1 0 0 1 1 1 1 1 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0]
   clojure.lang.IReduce [0 0 0 0 0 0 1 1 0 0 0 0 0 1 0 1 0 1 1 0 1 0 0 0 0 0 0]
   clojure.lang.IReduceInit [0 0 0 0 0 0 1 1 0 0 0 0 0 1 0 1 0 1 1 0 1 0 0 0 0 0 0]
   clojure.lang.ILookup [1 1 1 1 0 0 1 1 1 1 1 0 0 0 1 0 0 0 0 0 0 1 1 0 0 0 0]
   clojure.lang.Indexed [0 0 0 0 0 0 1 1 1 0 0 0 0 0 1 0 0 0 0 0 0 0 1 0 0 0 0]
   clojure.lang.Seqable [1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 0 0 0 1 0 0]
   clojure.lang.IMapIterable [1 1 1 1 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0]
   clojure.lang.IFn [1 1 1 1 1 1 1 1 1 1 1 1 0 0 1 0 0 0 0 0 0 1 1 1 0 0 0]
   clojure.lang.Sequential [0 0 0 0 0 0 1 1 1 0 0 0 1 1 1 1 1 1 1 1 1 0 0 0 1 0 0]
   clojure.lang.IObj [1 1 1 1 1 1 1 1 1 1 1 1 1 1 0 1 1 1 1 1 1 0 0 0 1 0 0]
   clojure.lang.IHashEq [1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 0 0 0 1 0 0]
   clojure.lang.MapEquivalence [1 1 1 1 0 0 0 0 0 1 1 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0]
   clojure.lang.ISeq [0 0 0 0 0 0 0 0 0 0 0 0 1 1 0 1 1 1 1 1 1 0 0 0 1 0 0]
   clojure.lang.IChunkedSeq [0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 1 1 0 0 0 0 0 0 0 0]
   clojure.lang.IPending [0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 1 0 0 0 0 0 0 0]
   clojure.lang.IPersistentStack [0 0 0 0 0 0 1 1 1 0 0 0 1 1 1 0 0 0 0 0 1 0 0 0 0 0 0]
   java.util.Map [1 1 1 1 0 0 0 0 0 1 1 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0]
   java.util.List [0 0 0 0 0 0 1 1 1 0 0 0 1 1 1 1 1 1 1 1 1 0 0 0 1 0 0]
   java.util.RandomAccess [0 0 0 0 0 0 1 1 1 0 0 0 0 0 1 0 0 0 0 0 0 0 0 0 0 0 0]
   java.util.Set [0 0 0 0 1 1 0 0 0 0 0 1 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0]
   java.util.Collection [0 0 0 0 1 1 1 1 1 0 0 1 1 1 1 1 1 1 1 1 1 0 0 0 1 0 0]
   java.lang.Iterable [1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 0 0 0 1 0 0]
   java.util.Map$Entry [0 0 0 0 0 0 0 0 0 0 0 0 0 0 1 0 0 0 0 0 0 0 0 0 0 0 0]
   java.lang.Comparable [0 0 0 0 0 0 1 1 1 0 0 0 0 0 1 0 0 0 0 0 0 0 0 0 0 1 0]
   clojure.lang.ITransientMap [0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 1 0 0 0 0 0]
   clojure.lang.ITransientVector [0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 1 0 0 0 0]
   clojure.lang.ITransientAssociative [0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 1 1 0 0 0 0]
   clojure.lang.ITransientCollection [0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 1 1 1 0 0 0]
   clojure.lang.ITransientSet [0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 1 0 0 0]
   clojure.lang.PersistentHashMap [0 0 1 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0]
   clojure.lang.PersistentArrayMap [1 1 0 1 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0]
   clojure.lang.APersistentMap [1 1 1 1 0 0 0 0 0 1 1 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0]])
(doseq [[c row] (partition 2 expected)]
  (let [actual (mapv #(if (instance? (Class/forName (str c)) %) 1 0) kinds)]
    (when-not (= row actual) (println "FAILED" c "\nexpected" row "\ngot     " actual) (System/exit 1))))
(println "Hierarchy OK")
