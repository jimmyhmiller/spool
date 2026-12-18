(defrecord Point [x y])
(defmulti project :axis)
(defmethod project :x [p] (:x p))
(def p (map->Point {:axis :x :x 42 :y 19}))
(def x (project p))
(defn check []
  (assert (= 42 x))
  (assert (= 42 (reduce + 0 (reify clojure.lang.IReduceInit
                              (reduce [_ f init] (f (f init 35) 7))))))
  (let [m (java.util.TreeMap. {3 6 1 2 4 8 2 4})
        view (.subMap m 2 4)
        backwards (.descendingMap view)
        e (.firstEntry backwards)]
    (.put m 3 9)
    (assert (= 6 (val e)))
    (assert (= [3 2] (vec (keys backwards))))
    (.setValue (first view) 10)
    (assert (= 19 (reduce-kv (fn [x _ v] (+ x v)) 0 view)))
    (.clear view)
    (assert (= {1 2 4 8} m)))
  (let [xs (vec (range 2000)) s (subvec (subvec xs 700 750) 9 42)]
    (assert (= (range 709 743) (conj s 742)))
    (assert (= 711 (nth s 2)))
    (assert (= 742 (nth xs 742))))
  (println "Collections OK"))
(check)

(defn check-transients []
  (let [seed (into {} (map (fn [n] [n n])) (range 2500))
        left (transient seed) right (transient seed)]
    (dotimes [n 1000]
      (assoc! left n (- n))
      (dissoc! right n))
    (assoc! left "Aa" :left "BB" :right)
    (assert (= :left (left "Aa")))
    (assert (= :right (left "BB")))
    (dissoc! left "Aa")
    (let [a (persistent! left) b (persistent! right)]
      (System/gc)
      (assert (= 2501 (count a)))
      (assert (= 1500 (count b)))
      (assert (= [nil :right] [(a "Aa") (a "BB")]))
      (assert (= [999 -999 nil] [(seed 999) (a 999) (b 999)]))
      (assert (= :expired (try (count left) (catch IllegalAccessError _ :expired))))
      (assert (= (- 500) (get (persistent! (assoc! (transient a) 1 1000)) 500)))
      (assert (= -1 (a 1)))))
  (let [front (vec (range 49))
        t (transient front)]
    (dotimes [n 200] (conj! t (+ 49 n)))
    (assoc! t 0 :a 248 :b)
    (assert (= [:a 49 :b] [(nth t 0) (get t 49) (t 248)]))
    (assert (= 248 (count (persistent! (pop! t)))))
    (assert (= 0 (first front)))))
(check-transients)
(defn check-tree-boundaries []
  (let [xs (vec (range 2200))]
    (doseq [n [0 1 31 32 33 1023 1024 1025 2048 2199]]
      (let [left (subvec xs n) right (subvec xs 0 n)
            rotated (into left right)]
        (assert (= 2200 (count rotated)))
        (assert (= (reduce + xs) (reduce + rotated)))
        (assert (= (vec (concat left right)) rotated))))
    (assert (= 7/2 (reduce + [1 2 1/2])))
    (assert (= 42 (with-redefs [+ (fn [_ _] 42)] (reduce + [1 2]))))))
(check-tree-boundaries)

;; Unique constants per site. Only the immutable branches can be shared.
(defn literal-a [] {:path ['user :x] :options #{:safe :fast}})
(defn literal-b [] {:path ['user :x] :options #{:safe :fast}})
(assert (= (literal-a) (literal-b)))
(assert (identical? (literal-a) (literal-a)))
(assert (not (identical? (literal-a) (literal-b))))
(def hits (atom 0))
(defn dynamic-literal [] {:path [:id (swap! hits inc)] :flags #{1 2}})
(assert (= [:id 1] (:path (dynamic-literal))))
(assert (= [:id 2] (:path (dynamic-literal))))
(let [q (java.util.PriorityQueue. [7 1 5 2 3]) it (.iterator q)]
  (while (.hasNext it)
    (when (odd? (.next it)) (.remove it)))
  (assert (= [2 nil] [(.poll q) (.poll q)])))
(let [a (proxy [java.util.AbstractList] [] (size [] 4) (get [i] (* i i)))
      prefix (.spliterator a)]
  (assert (= 4 (.estimateSize prefix)))
  (assert (= [0 1 4 9] (vec (.toList (.stream a))))))
(let [values (java.util.ArrayList. [0 1]) tail (.spliterator values)]
  (.add values 2)
  (assert (= 3 (.getExactSizeIfKnown tail)))
  (let [prefix (.trySplit tail)]
    (assert (= [0] (vec (iterator-seq (java.util.Spliterators/iterator prefix)))))
    (.add values 3)
    (assert (= :changed
               (try (.tryAdvance tail (reify java.util.function.Consumer (accept [_ x])))
                    (catch java.util.ConcurrentModificationException _ :changed))))))
(let [v (String. "value") a (String. "key") b (String. "key")
      id (doto (java.util.IdentityHashMap.) (.put a v) (.put b 5))]
  (assert (= 2 (.size id)))
  (assert (false? (.remove id a (String. "value"))))
  (assert (.remove id a v))
  (assert (= 5 (.get id b))))
(defn populate! [m keep]
  (.put m keep 100)
  (dotimes [i 200] (.put m (Object.) i)))
(let [m (java.util.WeakHashMap.) key (Object.)]
  (populate! m key)
  (System/gc)
  (assert (= 100 (.get m key)))
  (assert (< (.size m) 200)))
(let [b (java.util.BitSet.)]
  (.set b 61 131)
  (.clear b 64 128)
  (.flip b 129)
  (assert (= [61 62 63 128 130] (vec (.toArray (.stream b)))))
  (assert (= b (java.util.BitSet/valueOf (.toByteArray b))))
  (assert (= b (java.util.BitSet/valueOf (.toLongArray b))))
  (assert (= "{0, 1, 2, 67}" (str (.get b 61 129))))
  (assert (= 63 (.previousSetBit b 127)))
  (assert (= 129 (.nextClearBit b 128))))
(let [j (doto (java.util.StringJoiner. " / " "[" "]") (.add "é") (.add "雪"))]
  (.merge j j)
  (assert (= "[é / 雪 / é / 雪]" (str j))))
(let [m (java.util.EnumMap. java.util.concurrent.TimeUnit)
      keys (.keySet m) entries (.entrySet m)
      a java.util.concurrent.TimeUnit/HOURS b java.util.concurrent.TimeUnit/DAYS]
  (.put m b 2)
  (.put m a 1)
  (assert (identical? keys (.keySet m)))
  (assert (= [a b] (vec keys)))
  (.setValue (first entries) 4)
  (assert (= 4 (.get m a)))
  (assert (= [a b] (vec (java.util.EnumSet/range a b))))
  (assert (= 7 (count (java.util.EnumSet/allOf java.util.concurrent.TimeUnit)))))
(let [c (java.util.Collections/nCopies 2000000000 :x)]
  (assert (= 2000000000 (count c)))
  (assert (= :x (.get c 1999999999)))
  (assert (= [:x :x :x :x] (vec (.subList c 0 4)))))
(let [^java.util.function.Predicate p even? ^java.util.function.Predicate q pos?
      ^java.util.function.Function f inc ^java.util.function.Function g str]
  (assert (= [true false] [(.test (.and p q) 2) (.test (.and p q) -2)]))
  (assert (= "2" (.apply (.andThen f g) 1))))
(let [a (into-array ["a" "b"]) b (object-array ["a" "b"])]
  (assert (instance? (class b) a))
  (assert (java.util.Arrays/deepEquals (object-array [a]) (object-array [b])))
  (assert (= 1 (java.util.Arrays/binarySearch a "b")))
  (assert (= -2 (java.util.Arrays/binarySearch (long-array [4 6]) 5)))
  (assert (= [3 2 1] (sort (.reversed compare) [1 3 2]))))
(let [a (object-array 2)]
  (aset a 0 a)
  (assert (= "[[...], null]" (java.util.Arrays/deepToString a))))
