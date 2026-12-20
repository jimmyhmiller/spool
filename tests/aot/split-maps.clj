;; Threads collide on a ConcurrentHashMap until it splits into parts, while
;; the keys' own hashCode and equals run in the middle of its operations.
(import '[java.util.concurrent ConcurrentHashMap CountDownLatch] '[java.util.function BiFunction])
(def add (reify BiFunction (apply [_ a b] (+ a b))))
(deftype K [n] Object (hashCode [_] (int (rem n 7))) (equals [_ o] (and (instance? K o) (= n (.-n ^K o)))))
(dotimes [round 40]
  (let [m (ConcurrentHashMap.) gate (CountDownLatch. 1)
        fs (mapv (fn [i] (future (.await gate) (dotimes [k 1000] (.merge m (K. (rem k 40)) 1 add)))) (range 8))]
    (.countDown gate) (run! deref fs)
    (when-not (= (repeat 40 200) (vals m)) (throw (ex-info "merge" {:round round :vals (vals m)})))))
(println "Split maps OK")
(shutdown-agents)
