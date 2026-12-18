(defn sum [n]
  (loop [i n acc 0]
    (if (pos? i) (recur (dec i) (+ acc i)) acc)))
(defn polynomial [x] (inc (* x (+ x 3))))
(defn recursion [x] (if (< x 2) x (+ (recursion (- x 1)) (recursion (- x 2)))))
(println [(sum 100) (sum 12.0) (with-redefs [+ -] (sum 5)) (sum 5)
          (polynomial 4) (polynomial 2147483648)
          (try (polynomial 5000000000) (catch ArithmeticException _ :overflow))
          (recursion 20)])

;; clojure.math/random has a tagged, zero-argument signature.
(assert (nil? (meta [])))
(assert (identical? [] []))
