;; Exercise integer workers on more logical threads than there are
;; carriers. Garbage collections can run while the workers are computing.
(defn series [start n]
  (loop [i 0 acc start]
    (if (< i n)
      (recur (inc i) (unchecked-add acc i))
      acc)))
(defn checked-series [start n]
  (loop [i 0 acc start]
    (if (< i n)
      (recur (inc i) (+ acc i))
      acc)))
(defn nested [n]
  (loop [i 0 acc 0]
    (if (< i n)
      (recur (inc i) (loop [j 0 total acc]
                       (if (< j i) (recur (inc j) (unchecked-add total 1)) total)))
      acc)))

(let [gate (promise)
      fs (mapv (fn [k] (future @gate (series k 1000000))) (range 24))]
  (deliver gate true)
  (dotimes [_ 4] (System/gc))
  (doseq [k (range (count fs))]
    (assert (= (+ 499999500000 k) (deref (nth fs k) 8000 :timeout)))))
(assert (= 499500 @(future (nested 1000))))
(assert (= -1 @(future (series -7 4))))
(assert (= 8.5 @(future (checked-series 2.5 4))))
(assert (= 4611686018427387904 @(future (checked-series 4611686018427387903 2))))
(assert (= :overflow @(future (try (checked-series Long/MAX_VALUE 2)
                                   (catch ArithmeticException _ :overflow)))))
(assert (= 29 (with-redefs [unchecked-add (fn [a b] (+ a (* 4 b)))]
                @(future (series 5 4)))))
(assert (= 11 @(future (series 5 4))))
(shutdown-agents)
(println "Parallel OK")
