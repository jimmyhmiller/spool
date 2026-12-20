;; Concurrent collections that call Clojure code in the middle of an update:
;; comparators, equals and hashCode of elements, and functions for values.
(import '[java.util.concurrent ConcurrentSkipListMap ConcurrentSkipListSet ConcurrentHashMap
          CopyOnWriteArrayList CopyOnWriteArraySet LinkedBlockingQueue LinkedBlockingDeque ConcurrentLinkedQueue ConcurrentLinkedDeque
          ArrayBlockingQueue CountDownLatch TimeUnit]
        '[java.util Comparator Collections ArrayList] '[java.util.function BiFunction Function Predicate])
(defn check [what expected actual]
  (when-not (= expected actual) (throw (ex-info (str what) {:expected expected :actual actual}))))
(defn together [n f]
  (let [gate (CountDownLatch. 1) fs (mapv (fn [i] (future (.await gate) (f i))) (range n))]
    (.countDown gate) (mapv deref fs)))
(def slow-compare (reify Comparator (compare [_ a b] (let [x (reduce + (range 3))] (compare [a x] [b x])))))
(deftype K [n] Object (hashCode [_] (int (rem n 7))) (equals [_ o] (and (instance? K o) (= n (.-n ^K o)))))
(defn drained [^java.util.Queue q] (loop [out []] (let [x (.poll q)] (if (nil? x) out (recur (conj out x))))))
(def N 1500)
(def all (range (* 8 N)))
(dotimes [_ 3]
  (let [m (ConcurrentSkipListMap. ^Comparator slow-compare)]
    (together 8 (fn [i] (dotimes [k N] (.put m (+ i (* 8 k)) i))))
    (check "skip list keys" true (= all (keys m)))
    (together 8 (fn [i] (dotimes [k N] (.remove m (+ i (* 8 k))))))
    (check "skip list empty" 0 (.size m))
    (together 8 (fn [i] (dotimes [k 400] (.merge m (rem k 20) 1 (reify BiFunction (apply [_ a b] (+ a b)))))))
    (check "skip list merge" (repeat 20 160) (vals m)))
  (let [s (ConcurrentSkipListSet. ^Comparator slow-compare)
        wins (together 8 (fn [i] (count (filter true? (mapv #(.add s %) (range 800))))))]
    (check "skip list set" [800 800] [(reduce + wins) (.size s)]))
  (let [m (ConcurrentHashMap.)]
    (together 8 (fn [i] (dotimes [k 800] (.merge m (K. (rem k 40)) 1 (reify BiFunction (apply [_ a b] (+ a b)))))))
    (check "hash map merge" (repeat 40 160) (vals m))
    (together 8 (fn [i] (dotimes [k 800] (.compute m (K. (rem k 40)) (reify BiFunction (apply [_ _ v] (dec v)))))))
    (check "hash map compute" (repeat 40 0) (vals m))
    (let [won (together 8 (fn [i] (count (filter some? (mapv #(.remove m (K. %)) (range 40))))))]
      (check "hash map remove" [40 0] [(reduce + won) (.size m)])))
  (let [m (ConcurrentHashMap.) calls (atom 0)]
    (together 8 (fn [i] (dotimes [k 300] (.computeIfAbsent m (K. k) (reify Function (apply [_ k] (swap! calls inc) i))))))
    (check "computeIfAbsent" [300 300] [@calls (.size m)]))
  (let [l (CopyOnWriteArrayList.) s (CopyOnWriteArraySet.)]
    (together 8 (fn [i] (dotimes [k 60] (.addIfAbsent l (K. k)) (.add s (K. k)))))
    (check "copy on write" [60 60] [(.size l) (.size s)])
    (let [won (together 8 (fn [i] (count (filter true? (mapv #(.remove l ^Object (K. %)) (range 60))))))]
      (check "copy on write remove" [60 0] [(reduce + won) (.size l)])))
  (doseq [make [#(LinkedBlockingQueue.) #(LinkedBlockingDeque.) #(ConcurrentLinkedQueue.) #(ConcurrentLinkedDeque.) #(ArrayBlockingQueue. 1000)]]
    (let [^java.util.Queue q (make)]
      (dotimes [k 200] (.add q (K. k)))
      (let [won (together 8 (fn [i] (let [n (count (filter true? (mapv #(.remove q (K. %)) (range 0 200 2))))]
                                      (dotimes [k 20] (.add q (K. (+ 1000 k (* 100 i))))) n)))]
        (check (str "removed by equals " (class q)) [100 260] [(reduce + won) (.size q)])
        (.removeIf q (reify Predicate (test [_ x] (< (.-n ^K x) 1000))))
        (check (str "left " (class q)) 160 (count (set (map #(.-n ^K %) q)))))))
  (let [l (Collections/synchronizedList (ArrayList.))]
    (together 8 (fn [i] (dotimes [k 100] (.add l (K. k)))))
    (let [won (together 8 (fn [i] (count (filter true? (mapv #(.remove l ^Object (K. %)) (range 100))))))]
      (check "synchronized list" [800 0] [(reduce + won) (.size l)]))))
(println "Callbacks OK")
(shutdown-agents)
