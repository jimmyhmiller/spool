(require '[clojure.core.async :as a] '[spool.fibers :as f])
(f/set-carrier-count! 2)

(defn check-stacks [n]
  (let [cs (vec (repeatedly n a/chan))
        ready (java.util.concurrent.CountDownLatch. n)
        ts (mapv (fn [c]
                   (f/spawn #(let [s (str "fiber-" 7)]
                               (.countDown ready)
                               (a/<!! c)
                               s))) cs)]
    (.await ready)
    (System/gc)
    (dotimes [i n] (a/put! (nth cs i) i))
    (assert (every? #(= "fiber-7" (f/join %)) ts))))

(defn check-kill []
  (let [ch (a/chan) p (promise) entered (promise)
        worker (f/spawn #(try (deliver entered true)
                               (a/<!! ch)
                               (catch Throwable e :caught)
                               (finally (deliver p :finally))))]
    @entered
    (while (not= :parked (f/state worker)) (Thread/yield))
    (f/kill! worker (ex-info "killed" {}))
    (assert (nil? (a/offer! ch :no)))
    (assert (= "killed" (try (f/join worker) (catch Throwable e (ex-message e)))))
    (assert (= :finally @p))))

(defn check-pool []
  (let [p (f/pool {:size 1}) c (a/chan)
        waiter (f/spawn #(a/<!! c) {:pool p})
        sender (f/spawn #(a/>!! c :ok) {:pool p})]
    (f/shutdown! p)
    (assert (= :ok (f/join waiter 5000 :timeout)))
    (assert (true? (f/join sender)))))
(check-stacks 500)
(check-kill)
(check-pool)
(println "Fibers OK")
