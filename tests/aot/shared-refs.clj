;; Transactions, commutes, ensures and watches on the same Refs.
(defn par [n f] (run! deref (mapv #(future (f %)) (range n))))
(defn check [nm ok & info] (when-not ok (throw (ex-info (str "Failed: " nm) {:info (vec info)}))))
(let [accts (vec (repeatedly 10 #(ref 100))) bad (atom 0)]
  (par 8 (fn [t] (dotimes [k 5000]
    (if (zero? (mod t 4))
      (let [s (dosync (reduce + (map deref accts)))] (when (not= s 1000) (swap! bad inc)))
      (let [a (accts (rand-int 10)) b (accts (rand-int 10))]
        (dosync (alter a dec) (alter b inc)))))))
  (check "transfers" (and (= 0 @bad) (= 1000 (reduce + (map deref accts))))))
(let [r (ref 0)] (par 8 (fn [_] (dotimes [k 5000] (dosync (alter r inc))))) (check "alter one" (= @r 40000)))
(let [r (ref 0)] (par 8 (fn [_] (dotimes [k 5000] (dosync (commute r inc))))) (check "commute one" (= @r 40000)))
(let [r (ref 0)] (par 8 (fn [t] (dotimes [k 2000] (dosync (if (even? t) (commute r inc) (alter r inc)))))) (check "commute+alter" (= @r 16000)))
;; write skew with ensure
(let [bad (atom 0)]
  (dotimes [_ 1000]
    (let [a (ref 1) b (ref 1)]
      (par 2 (fn [t] (dosync (let [[x y] (if (= t 0) [a b] [b a])] (when (= 1 (ensure y)) (ref-set x 0))))))
      (when (= [0 0] [@a @b]) (swap! bad inc))))
  (check "ensure" (= 0 @bad)))
;; watches see every change in values, validators reject
(let [r (ref 0 :validator #(< % 100)) seen (atom [])]
  (add-watch r :k (fn [_ _ o n] (swap! seen conj [o n])))
  (par 8 (fn [_] (dotimes [k 50] (try (dosync (alter r inc)) (catch IllegalStateException e nil)))))
  (check "validator+watch" (and (= @r 99) (= 99 (count @seen)) (= (set @seen) (set (map #(vector % (inc %)) (range 99)))))))
;; long reader against writers
(let [rs (vec (repeatedly 50 #(ref 0))) stop (atom false) bad (atom 0)
      w (future (while (not @stop) (dosync (doseq [r rs] (alter r inc)))))]
  (par 3 (fn [_] (dotimes [k 300] (dosync (let [vs (mapv deref rs)] (when (not (apply = vs)) (swap! bad inc)))))))
  (reset! stop true) @w (check "long reads" (= 0 @bad)))
;; long writer against short writers
(let [rs (vec (repeatedly 50 #(ref 0))) stop (atom false)
      ws (doall (for [i (range 6)] (future (while (not @stop) (dosync (alter (rs (rand-int 50)) inc))))))]
  (dotimes [_ 20] (dosync (doseq [r rs] (alter r inc) (Thread/yield))))
  (reset! stop true) (run! deref ws) (check "long writer" (<= 20 (apply min (map deref rs)))))
(let [a (agent 0) r (ref 0)] (par 8 (fn [_] (dotimes [_ 500] (dosync (alter r inc) (send a inc))))) (await a) (check "sends" (= @a @r 4000)))
(println "Shared refs OK")
(shutdown-agents)
