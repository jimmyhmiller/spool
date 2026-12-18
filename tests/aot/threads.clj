(def ^:dynamic *context* :root)
(defn check-stack []
  (let [ready (promise) done (promise)
        worker (binding [*context* :captured]
                 (future (let [xs (mapv #(str "local-" %) (range 1 240))]
                           (deliver ready true)
                           (deref done 5000 :timeout)
                           [*context* (last xs)])))]
    (assert (deref ready 5000 false))
    (System/gc)
    (deliver done true)
    (assert (= [:captured "local-239"] @worker))
    (assert (= :root *context*))))
(defn check-monitor []
  (let [lock (Object.) parked (promise)
        worker (future
                 (locking lock
                   (locking lock
                     (deliver parked true)
                     (.wait lock 5000)
                     (Thread/holdsLock lock))))]
    (assert (deref parked 5000 false))
    (locking lock (.notify lock))
    (assert (deref worker 5000 false))))
(defn check-pool []
  (let [pool (java.util.concurrent.Executors/newFixedThreadPool 2)
        barrier (java.util.concurrent.CyclicBarrier. 2)]
    (try
      (let [jobs (mapv (fn [_] (.submit pool ^Callable (fn [] [*context* (.await barrier 3 java.util.concurrent.TimeUnit/SECONDS)])))
                       [1 2])]
        (assert (= #{[:root 0] [:root 1]} (set (map deref jobs)))))
      (finally (.shutdownNow pool)))))
(check-stack)
(check-monitor)
(binding [*context* :caller] (check-pool))
(println "Threads OK")
