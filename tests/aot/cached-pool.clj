(import '[java.util.concurrent CountDownLatch Executors TimeUnit])

;; A producer must not keep the workers from running and turn the burst into
;; one native thread per task. No worker may run a task twice or lose it.
(let [pool (Executors/newCachedThreadPool)
      seen (atom #{})
      duplicate (atom false)]
  (try
    (dotimes [i 2000]
      (.execute pool (fn [] (when (contains? @seen i) (reset! duplicate true))
                            (swap! seen conj i))))
    (.shutdown pool)
    (assert (.awaitTermination pool 5 TimeUnit/SECONDS))
    (assert (= 2000 (count @seen)))
    (assert (not @duplicate))
    (assert (= 2000 (.getCompletedTaskCount pool)))
    (assert (<= 1 (.getLargestPoolSize pool) 15))
    (finally (.shutdownNow pool))))

;; A handoff waits for an assigned worker to get a turn, never for the
;; completion of the worker's job. All these jobs need to run at once.
(let [pool (Executors/newCachedThreadPool)
      ready (CountDownLatch. 8)
      release (promise)]
  (try
    (let [fs (mapv (fn [i] (.submit pool ^Callable
                                   (fn [] (.countDown ready) (deref release 5000 :timeout) i)))
                   (range 8))]
      (assert (.await ready 2 TimeUnit/SECONDS))
      (assert (= 8 (.getActiveCount pool)))
      (assert (zero? (.size (.getQueue pool))))
      (deliver release true)
      (assert (= (range 8) (mapv deref fs))))
    (finally
      (deliver release true)
      (.shutdownNow pool)
      (assert (.awaitTermination pool 5 TimeUnit/SECONDS)))))
;; Each first assignment must be returned or run exactly once, even when
;; shutdownNow races the start of the very first worker.
(let [pool (Executors/newCachedThreadPool)
      ran (atom #{})
      jobs (mapv (fn [i] (fn [] (swap! ran conj i))) (range 12))]
  (try
    (doseq [f jobs] (.execute pool f))
    (assert (= 12 (.getTaskCount pool)))
    (let [dropped (.shutdownNow pool)]
      (assert (.awaitTermination pool 5 TimeUnit/SECONDS))
      (assert (= 12 (+ (.size dropped) (count @ran))))
      (assert (= (set jobs) (into (set dropped) (map jobs @ran)))))
    (finally (.shutdownNow pool))))

;; Concurrent producers can wake up to find the next handoff already
;; taken. The rest must be able to reuse capacity while workers drain
;; the burst, even when the native thread budget is smaller than it.
(let [pool (Executors/newCachedThreadPool)
      start (CountDownLatch. 1)
      finished (CountDownLatch. 4)
      completed (atom 0)
      failure (atom nil)
      f (fn [] (swap! completed inc))
      submit (fn []
               (try
                 (.await start)
                 (dotimes [_ 5000] (.execute pool f))
                 (catch Throwable e (reset! failure e))
                 (finally (.countDown finished))))
      producers (mapv (fn [_] (Thread. submit)) (range 4))]
  (try
    (doseq [t producers] (.start t))
    (.countDown start)
    (assert (.await finished 10 TimeUnit/SECONDS))
    (doseq [t producers] (.join t 1000))
    (when @failure (throw @failure))
    (.shutdown pool)
    (assert (.awaitTermination pool 5 TimeUnit/SECONDS))
    (assert (= 20000 @completed (.getCompletedTaskCount pool) (.getTaskCount pool)))
    (finally
      (.countDown start)
      (.shutdownNow pool))))
(println "Cached pool OK")
