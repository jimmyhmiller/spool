;; A go block that is woken moves to the carrier of the one that woke it.
;; Other carriers have to take it from there if that one is busy.
(require '[clojure.core.async :as a] '[spool.fibers :as f])
(f/set-carrier-count! 4)
(defn check [what expected actual]
  (when-not (= expected actual) (throw (ex-info (str what) {:expected expected :actual actual}))))
(defn spin [ms]
  (let [end (+ (System/nanoTime) (* ms 1000000))]
    (loop [n 0] (if (< (System/nanoTime) end) (recur (inc n)) n))))
(defn take! [c what]
  (let [[v p] (a/alts!! [c (a/timeout 20000)])]
    (when-not (= p c) (throw (ex-info (str what " got stuck") {})))
    v))
;; Every block waits for all of the others while it runs, which can only
;; work if different carriers run them.
(defn together []
  (let [gate (a/chan) met (atom 0)
        blocks (mapv (fn [_] (a/go (a/<! gate)
                                   (swap! met inc)
                                   (let [end (+ (System/nanoTime) 10000000000)]
                                     (while (and (< @met 4) (< (System/nanoTime) end))))
                                   @met))
                     (range 4))]
    (Thread/sleep 5)
    (a/go (a/close! gate))
    (mapv #(take! % "a block") blocks)))
(dotimes [_ 20] (check "blocks run at the same time" [4 4 4 4] (together)))
;; The one who wakes goes on for long, and needs the other to end.
(defn busy-waker []
  (let [c (a/chan) done (atom false)
        other (a/go (a/<! c) (reset! done true) :other)]
    (Thread/sleep 1)
    (check "a busy block is relieved" true
      (take! (a/go (a/>! c 1)
                   (let [end (+ (System/nanoTime) 10000000000)]
                     (while (and (not @done) (< (System/nanoTime) end))))
                   @done) "the waker"))
    (check "the other block" :other (take! other "the other block"))))
(dotimes [_ 50] (busy-waker))
;; The same when it leaves for a native call.
(let [c (a/chan) done (promise)
      other (a/go (a/<! c) (deliver done true))
      _ (Thread/sleep 5)
      p (a/go (a/>! c 1)
              (.waitFor (.start (ProcessBuilder. ^java.util.List ["sleep" "1"])))
              :slept)
      start (System/nanoTime)]
  (check "a blocked block is relieved" true (deref done 20000 :late))
  (check "before the call is over" true (< (- (System/nanoTime) start) 900000000))
  (check "the call" :slept (take! p "the call")))
;; Or when it is busy with one long operation that nothing can interrupt.
(let [digits (reduce *' (range 1 8000))
      early? (fn []
               (let [c (a/chan) at (promise)
                     other (a/go (a/<! c) (deliver at (System/nanoTime)))]
                 (Thread/sleep 2)
                 (let [end (take! (a/go (a/>! c 1) (str digits) (System/nanoTime)) "the operation")]
                   (< (deref at 20000 Long/MAX_VALUE) end))))]
  (check "a block does not wait for a long operation" true (boolean (some true? (repeatedly 5 early?)))))
;; Nothing is lost or served twice with many of them on both sides.
(defn crowd [writers readers each size]
  (let [c (if (pos? size) (a/chan size) (a/chan))
        ws (mapv (fn [w] (a/go (dotimes [i each] (a/>! c (+ i (* w each)))) :ok)) (range writers))
        rs (mapv (fn [r] (a/go (loop [n 0 sum 0]
                                 (if-let [x (a/<! c)]
                                   (do (when (= 0 (rem (long x) 97)) (spin 0.05)) (recur (inc n) (+ sum (long x))))
                                   [n sum]))))
                 (range readers))]
    (run! #(check "a writer" :ok (take! % "a writer")) ws)
    (a/close! c)
    (reduce (fn [[n s] r] (let [[m t] (take! r "a reader")] [(+ n m) (+ s t)])) [0 0] rs)))
(doseq [[w r size] [[1 1 0] [1 8 0] [8 1 0] [16 16 1] [100 100 3] [40 3 32]]]
  (let [each 500 n (* w each)]
    (dotimes [_ 3] (check ["all values" w r size] [n (quot (* n (dec n)) 2)] (crowd w r each size)))))
;; A ring, while other threads wake blocks as well and things are collected.
(let [n 50 cs (vec (repeatedly n #(a/chan 1)))
      _ (dotimes [i n] (a/go-loop [] (when-let [x (a/<! (cs i))]
                                       (when (= 0 (rem (long x) 1000)) (System/gc))
                                       (if (< (long x) 20000) (a/>! (cs (rem (inc i) n)) (inc (long x))) (run! a/close! cs))
                                       (recur))))
      noise (mapv (fn [_] (future (let [d (a/chan)]
                                    (reduce + (map (fn [i] (a/go (a/>! d i)) (a/<!! d)) (range 2000))))))
                  (range 3))]
  (a/>!! (cs 0) 1)
  (check "other threads" [1999000 1999000 1999000] (mapv #(deref % 30000 :stuck) noise))
  (let [end (+ (System/nanoTime) 20000000000)]
    (while (and (a/offer! (cs 7) 20001) (< (System/nanoTime) end)) (Thread/sleep 1))))
;; Blocks in pools of their own, which are closed while they change places.
(dotimes [round 100]
  (let [c (a/chan) d (a/chan 1)
        home (f/pool {:size 3})
        fs (mapv (fn [i] (f/spawn (fn [] (a/>!! d i) (a/<!! c)) {:pool home})) (range 6))]
    (dotimes [_ 6] (take! d "a fiber of a pool"))
    (a/go (dotimes [i 6] (a/>! c i)))
    (when (odd? round) (f/shutdown! home))
    (check "a closed pool ends its fibers" (range 6) (sort (mapv #(f/join % 20000 :stuck) fs)))
    (f/shutdown! home)))
;; Timeouts and alternatives wake blocks from outside of the pool.
(let [cs (vec (repeatedly 200 #(a/chan)))
      rs (mapv (fn [c ms] (a/go (let [[v p] (a/alts! [c (a/timeout ms)])] (if (= p c) v :late))))
               cs (concat (repeat 100 20000) (repeat 100 20)))]
  (dotimes [i 100] (a/>!! (cs i) i))
  (check "alternatives" (concat (range 100) (repeat 100 :late)) (mapv #(take! % "an alternative") rs)))
(println "Moving fibers OK")
(shutdown-agents)
