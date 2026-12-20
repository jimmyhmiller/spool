;; core.async: no value is lost or doubled between threads and go blocks.
(require '[clojure.core.async :as a :refer [chan go go-loop <! >! <!! >!! alts! alts!! close! thread timeout put! take!]])
(defn check [nm ok & info] (when-not ok (throw (ex-info (str "Failed: " nm) {:info (vec info)}))))
(defn bounded [f] (let [r (deref (future (f)) 20000 ::late)] r))
(def N 20000)
(dotimes [round 3]
 ;; many producers and consumers over one channel, unbuffered and buffered
 (doseq [size [0 1 16]]
  (let [c (if (zero? size) (chan) (chan size))
        ps (mapv (fn [p] (thread (dotimes [i 2000] (>!! c (+ i (* p 10000)))) :done)) (range 6))
        cs (mapv (fn [_] (thread (loop [s 0 n 0] (if-let [v (<!! c)] (recur (+ s v) (inc n)) [s n])))) (range 6))]
    (run! <!! ps) (close! c)
    (let [r (map <!! cs)] (check "mpmc threads" (= [(+ (* 6 (reduce + (range 2000))) (* 2000 10000 15)) 12000] [(reduce + (map first r)) (reduce + (map second r))]) size r))))
 (let [c (chan) ps (mapv (fn [p] (go (dotimes [i 1000] (>! c i)))) (range 20))
       cs (mapv (fn [_] (go-loop [s 0 n 0] (if-let [v (<! c)] (recur (+ s v) (inc n)) [s n]))) (range 20))]
    (run! <!! ps) (close! c)
    (let [r (map <!! cs)] (check "mpmc go" (= [(* 20 (reduce + (range 1000))) 20000] [(reduce + (map first r)) (reduce + (map second r))]) r)))
 ;; alts on both sides: each value is delivered just once
 (let [cs (vec (repeatedly 4 chan)) seen (atom {}) K 1500
       tk (mapv (fn [_] (thread (loop [] (let [[v _] (alts!! cs)] (when (and v (not= v :stop)) (swap! seen update v (fnil inc 0)) (recur)))))) (range 4))
       pt (mapv (fn [p] (thread (dotimes [i K] (let [x (+ i (* p 100000))] (alts!! (mapv (fn [c] [c x]) cs)))))) (range 4))]
   (run! <!! pt) (dotimes [_ 4] (alts!! (mapv (fn [c] [c :stop]) cs))) (run! <!! tk)
   (check "alts both sides" (and (= (* 4 K) (count @seen)) (every? #(= 1 %) (vals @seen))) (count @seen)))
 (let [cs (vec (repeatedly 3 chan)) K 1000
       tk (mapv (fn [_] (go-loop [n 0] (let [[v _] (alts! cs)] (if (= v :stop) n (recur (inc n)))))) (range 5))
       pt (mapv (fn [_] (go (dotimes [i K] (alts! (mapv (fn [c] [c i]) cs))))) (range 5))]
   (run! <!! pt) (dotimes [_ 5] (alts!! (mapv (fn [c] [c :stop]) cs)))
   (check "alts go" (= (* 5 K) (reduce + (map <!! tk)))))
 (let [n 2000 first-ch (chan) last-ch (reduce (fn [in _] (let [out (chan)] (go (>! out (inc (<! in)))) out)) first-ch (range n))]
   (>!! first-ch 0) (check "chain" (= n (<!! last-ch))))
 (let [c (chan 10 (comp (filter odd?) (map inc))) ps (mapv (fn [_] (thread (dotimes [i 1000] (>!! c i)))) (range 4))
       r (thread (loop [s 0] (if-let [v (<!! c)] (recur (+ s v)) s)))]
   (run! <!! ps) (close! c) (check "transducer" (= (* 4 (reduce + (map inc (filter odd? (range 1000))))) (<!! r))))
 (let [c (chan 5 (partition-all 7)) r (go-loop [s 0 n 0] (if-let [v (<! c)] (recur (+ s (count v)) (inc n)) [s n]))]
   (dotimes [i 100] (>!! c i)) (close! c) (check "flush on close" (= [100 15] (<!! r))))
 (let [p (a/promise-chan) rs (mapv (fn [_] (go (<! p))) (range 50)) ts (mapv (fn [_] (thread (<!! p))) (range 5))] (put! p 7) (check "promise-chan" (every? #(= 7 (<!! %)) (into rs ts))))
 (let [t (System/nanoTime) cs (mapv (fn [i] (go (<! (timeout (+ 20 (rem i 10)))) 1)) (range 500))] (check "timeouts" (= 500 (reduce + (map <!! cs))))  (check "timeouts in time" (< (- (System/nanoTime) t) 300000000) (- (System/nanoTime) t)))
 (let [c (chan) n (java.util.concurrent.CountDownLatch. 1000) s (atom 0)]
   (dotimes [i 500] (take! c (fn [v] (swap! s + v) (.countDown n))) (put! c i (fn [_] (.countDown n))))
   (check "callbacks" (and (.await n 5 java.util.concurrent.TimeUnit/SECONDS) (= (reduce + (range 500)) @s)) @s))
 (let [out (chan 10)] (a/pipeline 8 out (map inc) (a/to-chan! (range 2000))) (check "pipeline" (= (map inc (range 2000)) (<!! (a/into [] out)))))
 (let [src (chan) m (a/mult src) taps (mapv (fn [_] (let [c (chan 5)] (a/tap m c) (a/into [] c))) (range 5))] (dotimes [i 200] (>!! src i)) (close! src) (check "mult" (every? #(= (range 200) (<!! %)) taps)))
 (check "merge" (= 3000 (count (<!! (a/into [] (a/merge (mapv #(a/to-chan! (range (* % 1000) (* (inc %) 1000))) (range 3))))))))
 (let [c (chan) t (Thread. (fn [] (try (<!! c) (catch InterruptedException _ :x))))] (.start t) (Thread/sleep 10) (.interrupt t) (.join t 1000)
   (check "interrupted take ends" (not (.isAlive t))) (let [r (thread (<!! c))] (>!! c 5) (check "no value lost" (= 5 (<!! r)))))
 (let [c (chan)] (dotimes [_ 1024] (put! c 1)) (check "overflow" (= :over (try (put! c 1) (catch AssertionError _ :over)))) (check "poll" (= 1 (a/poll! c))) (check "offer" (nil? (a/offer! (chan) 1))))
 (let [c (chan)] (check "default" (= [:d :default] (alts!! [c] :default :d))) (close! c) (check "closed" (= [nil false] [(<!! c) (>!! c 1)]))))
;; interrupts against puts: a value is either received or still there
(let [lost (atom 0)]
 (dotimes [_ 500] (let [c (chan) got (promise) t (Thread. (fn [] (deliver got (try (<!! c) (catch InterruptedException _ :int)))))]
   (.start t) (let [p (thread (>!! c 1))] (.interrupt t)
     (let [g @got] (when (= g :int) (when-not (= 1 (first (alts!! [c (timeout 2000)]))) (swap! lost inc))) (<!! p)))))
 (check "interrupt race" (zero? @lost) @lost))
(println "Shared channels OK")
(shutdown-agents)
