;; LockSupport: a permit that arrives at any moment ends the next park.
(import '[java.util.concurrent.locks LockSupport] '[java.util.concurrent.atomic AtomicLong])
(defn check [what expected actual]
  (when-not (= expected actual) (throw (ex-info (str what) {:expected expected :actual actual}))))
;; Two threads take turns. A lost permit leaves both asleep.
(defn turns [rounds]
  (let [turn (AtomicLong. 0) threads (object-array 2) slow (AtomicLong. 0)
        run (fn [me] (fn [] (dotimes [k rounds]
                              (while (not= me (rem (.get turn) 2))
                                (let [start (System/nanoTime)]
                                  (LockSupport/parkNanos 2000000000)
                                  (when (> (- (System/nanoTime) start) 1900000000) (.incrementAndGet slow))))
                              (.incrementAndGet turn)
                              (LockSupport/unpark (aget threads (- 1 me))))))]
    (dotimes [i 2] (aset threads i (Thread. ^Runnable (run i))))
    (run! #(.start ^Thread %) threads) (run! #(.join ^Thread %) threads)
    [(.get turn) (.get slow)]))
(dotimes [_ 4] (check "turns and lost permits" [100000 0] (turns 50000)))
(LockSupport/unpark (Thread/currentThread)) (LockSupport/unpark (Thread/currentThread))
(let [start (System/nanoTime)] (LockSupport/park) (LockSupport/parkNanos 30000000)
  (check "one permit at most" true (<= 30000000 (- (System/nanoTime) start) 2000000000)))
(.interrupt (Thread/currentThread)) (LockSupport/park)
(check "an interrupt stays" [true false] [(Thread/interrupted) (Thread/interrupted)])
(println "Parking OK")
(shutdown-agents)
