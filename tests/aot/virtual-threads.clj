(import '[java.util.concurrent CountDownLatch Executors TimeUnit])

(def ^:dynamic *test-context* :root)
;; This process has room for two carriers. Park many more logical threads,
;; then check each retained its identity, stack and private thread locals.
(let [pool (Executors/newVirtualThreadPerTaskExecutor)
      ready (CountDownLatch. 400)
      gate (promise)
      local (ThreadLocal.)
      inherited (InheritableThreadLocal.)]
  (.set inherited :parent)
  (try
    (let [jobs (binding [*test-context* :bound]
                 (mapv (fn [i]
                         (.submit pool ^Callable
                           (fn []
                             (let [t (Thread/currentThread)]
                               (.set local i)
                               (.countDown ready)
                               (assert (deref gate 5000 false))
                               (assert (identical? t (Thread/currentThread)))
                               (assert (.isVirtual t))
                               (assert (= :root *test-context*))
                               (assert (= :parent (.get inherited)))
                               (assert (= i (.get local)))
                               t))))
                       (range 400)))]
      (assert (.await ready 3 TimeUnit/SECONDS))
      (System/gc)
      (deliver gate true)
      (assert (= 400 (count (set (mapv deref jobs))))))
    (finally
      (deliver gate true)
      (.shutdownNow pool))))

;; The private Clojure worker pool also serves blocking futures. Preserve
;; the Clojure binding conveyor and the worker's platform-thread identity.
(let [ready (CountDownLatch. 128)
      gate (promise)
      jobs (binding [*test-context* :conveyed]
             (mapv (fn [i]
                     (future
                       (let [t (Thread/currentThread)]
                         (.countDown ready)
                         (assert (deref gate 5000 false))
                         (assert (identical? t (Thread/currentThread)))
                         (assert (not (.isVirtual t)))
                         (assert (.startsWith (.getName t) "clojure-agent-send-off-pool-"))
                         (assert (= :conveyed *test-context*))
                         i)))
                   (range 128)))]
  (try
    (assert (.await ready 3 TimeUnit/SECONDS))
    (System/gc)
    (deliver gate true)
    (assert (= (range 128) (mapv deref jobs)))
    (assert (= :root *test-context*))
    (finally
      (deliver gate true)
      (shutdown-agents))))
(println "Virtual threads OK")
