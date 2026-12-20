(defn sum [n]
  (loop [i n acc 0]
    (if (pos? i) (recur (dec i) (+ acc i)) acc)))
(defn polynomial [x] (inc (* x (+ x 3))))
(defn recursion [x] (if (< x 2) x (+ (recursion (- x 1)) (recursion (- x 2)))))
;; Division by a constant, of dividends on both sides of 0.
(defmacro divided [d] `(fn [^long x#] [(quot x# ~d) (rem x# ~d) (mod x# ~d)]))
(doseq [[d f] [[3 (divided 3)] [7 (divided 7)] [10 (divided 10)] [641 (divided 641)] [1000000007 (divided 1000000007)]
               [4611686018427387905 (divided 4611686018427387905)] [16 (divided 16)] [-3 (divided -3)]]
        x [0 1 2 6 7 9 10 99 -1 -7 -10 -99 1000000006 1000000007 Long/MAX_VALUE (dec Long/MAX_VALUE) Long/MIN_VALUE (inc Long/MIN_VALUE)]]
  (let [[q r m] (f x)]
    (assert (= [(quot (bigint x) d) (rem (bigint x) d) (mod (bigint x) d)] [q r m]))
    (assert (= (bigint x) (+ (*' q d) r)))))
(assert (= 608216224 (loop [i 0 h 7] (if (< i 64) (recur (inc i) (rem (+ (* h 31) i) 1000000007)) h))))
(println [(sum 100) (sum 12.0) (with-redefs [+ -] (sum 5)) (sum 5)
          (polynomial 4) (polynomial 2147483648)
          (try (polynomial 5000000000) (catch ArithmeticException _ :overflow))
          (recursion 20)])

;; clojure.math/random has a tagged, zero-argument signature.
(assert (nil? (meta [])))
(assert (identical? [] []))

(defn repeat-add [n acc delta]
  (if (zero? n) acc
    (let [acc (+ acc delta)]
      (repeat-add (dec n) acc delta))))
(assert (= 42 (repeat-add 10 2 4)))
(assert (= -38 (with-redefs [+ -] (repeat-add 10 2 4))))
(assert (= 4611686018427387906 (repeat-add 3 4611686018427387903 1)))
(assert (= :overflow (try (repeat-add 3 9223372036854775806 1) (catch ArithmeticException _ :overflow))))
