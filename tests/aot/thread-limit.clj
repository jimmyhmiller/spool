;; Run in a fresh process with a budget of three, including main. The
;; scheduler must reserve a thread before it has run even one instruction.
(let [pool (java.util.concurrent.Executors/newFixedThreadPool 2)
      gate (promise)
      child (Thread. (fn [] (deref gate 5000 nil)))
      retry (Thread. (fn [] nil))]
  (try
    (.start child)
    (.execute pool (fn [] (deref gate 5000 nil)))
    (assert (= "native thread limit reached"
               (try (.start retry) :started
                    (catch OutOfMemoryError e (.getMessage e)))))
    (assert (not (.isAlive retry)))
    (assert (= :limited
               (try (.execute pool (fn [] nil)) :started
                    (catch OutOfMemoryError _ :limited))))
    (assert (= 1 (.getPoolSize pool)))
    (finally
      (deliver gate true)
      (.shutdown pool)
      (.join child 5000)))
  (assert (.awaitTermination pool 5 java.util.concurrent.TimeUnit/SECONDS))
  (.start retry)
  (.join retry 5000)
  (assert (not (.isAlive retry))))
;; Accepted cached jobs own either a worker or the capacity to create
;; one. Check the limit across pools and after a forced shutdown.
(let [pool (java.util.concurrent.Executors/newCachedThreadPool)
      gate (promise)
      other (Thread. (fn [] (deref gate 5000 nil)))
      work (fn [] (try (deref gate 5000 nil) (catch InterruptedException _ nil)))]
  (try
    (.execute pool work)
    (.execute pool work)
    (assert (= 2 (.getTaskCount pool)))
    (assert (= :limited
               (try (.start other) :started
                    (catch OutOfMemoryError _ :limited))))
    (assert (= :limited
               (try (.execute pool work) :started
                    (catch OutOfMemoryError _ :limited))))
    (finally
      (.shutdownNow pool)
      (deliver gate true)))
  (assert (.awaitTermination pool 5 java.util.concurrent.TimeUnit/SECONDS))
  (let [hold (promise)
        a (Thread. (fn [] (deref hold 5000 nil)))
        b (Thread. (fn [] (deref hold 5000 nil)))]
    (try (.start a) (.start b)
         (finally (deliver hold true) (.join a 5000) (.join b 5000)))))
(println "Thread limit OK")
