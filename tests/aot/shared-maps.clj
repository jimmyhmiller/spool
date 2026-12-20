;; Java collections that several threads change at the same time.
(import '[java.util.concurrent ConcurrentHashMap CountDownLatch] '[java.util.function Function BiFunction] '[java.util HashMap Collections])
(defn together [n f]
  (let [gate (CountDownLatch. 1) fs (mapv (fn [i] (future (.await gate) (f i))) (range n))]
    (.countDown gate) (mapv deref fs)))
(defn check [nm ok & info] (when-not ok (throw (ex-info (str "Failed: " nm) {:info (vec info)}))))
(def inc1 (reify BiFunction (apply [_ a b] (+ a b))))
(def up (reify BiFunction (apply [_ k v] (inc (or v 0)))))
(deftype K [n] Object (hashCode [_] (int (rem n 7))) (equals [_ o] (and (instance? K o) (= n (.-n ^K o)))))
(dotimes [round 5]
  (let [m (ConcurrentHashMap.)]
    (together 8 (fn [i] (dotimes [k 20000] (.put m (+ (* i 100000) k) k))))
    (check "distinct puts" (= 160000 (.size m)) (.size m))
    (check "values" (every? (fn [i] (every? #(= % (.get m (+ (* i 100000) %))) (range 20000))) (range 8)))
    (check "seq size" (= 160000 (count (seq m)) (count (.keySet m)) (count (set (keys m)))))
    (check "reduce" (= (* 8 (reduce + (range 20000))) (reduce + (vals m)) (reduce + (.values m))))
    (together 8 (fn [i] (dotimes [k 20000] (.remove m (+ (* i 100000) k)))))
    (check "removed" (and (.isEmpty m) (= 0 (.size m)) (nil? (seq m)) (= {} (into {} m))) (.size m)))
  (let [m (ConcurrentHashMap.)]
    (together 8 (fn [i] (dotimes [k 20000] (.merge m (rem k 50) 1 inc1))))
    (check "merge" (= (repeat 50 3200) (vals m)) (.toString m))
    (together 8 (fn [i] (dotimes [k 20000] (.compute m (rem k 50) up))))
    (check "compute" (= (repeat 50 6400) (vals m)) (.toString m)))
  (let [m (ConcurrentHashMap.) calls (atom 0)]
    (together 8 (fn [i] (dotimes [k 5000] (.computeIfAbsent m k (reify Function (apply [_ k] (swap! calls inc) (str k)))))))
    (check "computeIfAbsent once" (= 5000 @calls (.size m)) @calls (.size m)))
  (let [m (ConcurrentHashMap.) wins (together 8 (fn [i] (count (filter nil? (map #(.putIfAbsent m % i) (range 5000))))))]
    (check "putIfAbsent one winner" (= 5000 (reduce + wins) (.size m)) wins))
  (let [m (ConcurrentHashMap.)]
    (.put m :n 0)
    (together 8 (fn [i] (dotimes [_ 2000] (loop [] (let [v (.get m :n)] (when-not (.replace m :n v (inc v)) (recur)))))))
    (check "replace cas" (= 16000 (.get m :n)) (.get m :n)))
  (let [m (ConcurrentHashMap.)]
    (together 8 (fn [i] (dotimes [k 1000] (.merge m (K. (rem k 40)) 1 inc1))))
    (check "keys with own equals" (= (repeat 40 200) (vals m)) (vals m)))
  (let [m (ConcurrentHashMap.)]
    (dotimes [k 1000] (.put m k 0))
    (together 8 (fn [i] (if (even? i) (dotimes [_ 300] (.replaceAll m (reify BiFunction (apply [_ k v] (inc v)))))
                          (dotimes [k 30000] (.merge m (rem k 1000) 1 inc1)))))
    (check "replaceAll atomic" (= #{1320} (set (vals m))) (frequencies (vals m))))
  (let [m (ConcurrentHashMap.)]
    (together 8 (fn [i] (dotimes [k 3000] (.put m [i k] k) (when (= 0 (rem k 500)) (reduce + (vals m)) (doseq [e (.entrySet m)] (when (odd? (val e)) (.remove m (key e))))))))
    (check "iterating while changing" (= (set (keys m)) (set (iterator-seq (.iterator (.keySet m)))))))
  (let [m (ConcurrentHashMap.) lock (Collections/unmodifiableMap m)]
    (together 8 (fn [i] (dotimes [k 5000] (.put m (+ (* i 5000) k) i) (when (= 0 (rem k 1000)) (.size lock)))))
    (check "view of split map" (and (= 40000 (.size lock)) (= 3 (.get lock 15001)) (.containsValue m 7)
                                    (= :no (try (.put lock 1 1) (catch UnsupportedOperationException _ :no)))))
    (.forEach m (reify java.util.function.BiConsumer (accept [_ k v] (.put m k :x))))
    (check "forEach changes" (= #{:x} (set (vals m))))
    (check "equality" (= (into {} m) (into {} (ConcurrentHashMap. m))))
    (.clear m) (check "clear" (= 0 (.size m) (count m)))
    (.put m :a 1) (check "after clear" (= {:a 1} (into {} m)))))
(println "Shared maps OK")
(shutdown-agents)
