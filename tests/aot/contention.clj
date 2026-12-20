;; Threads hand the runtime to each other around blocking calls, while
;; waiting on monitors and promises, and from code which never blocks.
(def threads 8)
(defn together [f]
  (let [ts (mapv (fn [i] (Thread. (fn [] (f i)))) (range threads))]
    (run! #(.start %) ts)
    (run! #(.join %) ts)))

;; Short sleeps release the runtime much more often than they compute.
(let [total (atom 0)]
  (together (fn [_] (dotimes [_ 60] (Thread/sleep 0 1000) (swap! total inc))))
  (assert (= (* threads 60) @total)))

;; A loop with no blocking call must not keep other threads waiting.
(let [stop (volatile! false)
      spins (atom 0)
      busy (Thread. (fn [] (loop [i 0] (if @stop (reset! spins i) (recur (inc i))))))
      begun (System/nanoTime)]
  (.start busy)
  (dotimes [_ 20] (Thread/sleep 1))
  (vreset! stop true)
  (.join busy)
  (assert (pos? @spins))
  (assert (< (- (System/nanoTime) begun) 5000000000)))

;; Both ways of waiting, with many wakeups.
(let [lock (Object.) turn (atom 0) order (atom [])]
  (together (fn [i]
              (dotimes [k 40]
                (locking lock
                  (while (not= i (mod @turn threads)) (.wait lock))
                  (swap! order conj i) (swap! turn inc) (.notifyAll lock)))))
  (assert (= (take (* threads 40) (cycle (range threads))) @order)))
(let [links (vec (repeatedly (inc threads) promise))]
  (deliver (links 0) 0)
  (together (fn [i] (deliver (links (inc i)) (inc @(links i)))))
  (assert (= threads @(peek links))))

;; Garbage collection sees the stacks of threads outside the runtime.
(together (fn [i]
            (let [kept (mapv #(vector i % (str i "-" %)) (range 2000))]
              (dotimes [_ 20] (Thread/sleep 0 1000) (count (mapv str (range 2000))))
              (assert (= kept (mapv #(vector i % (str i "-" %)) (range 2000)))))))
(println "Contention OK")
