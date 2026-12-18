;; Compare specialised and boxed calls, including failures after a loop has
;; already run and a change in a Var whose previous root could be inlined.
(def scale 3)
(defn accumulate [n]
  (loop [i 0 s 0]
    (if (< i n)
      (recur (inc i) (+ s (* i scale))) s)))
(defn outer [n]
  (loop [i 0 s 0]
    (if (< i n) (recur (inc i) (+ s (accumulate i))) s)))
(defn sum [a n]
  (loop [i 0 s 0]
    (if (< i n) (recur (inc i) (+ s (aget a i))) s)))
(defn fill! [^doubles a ^long n]
  (loop [i 0]
    (when (< i n) (aset a i (* 0.5 i)) (recur (inc i))))
  a)
(defn stats ^double [^doubles a ^long n]
  (loop [i 0 s 0.0]
    (if (< i n)
      (let [x (aget a i)]
        (recur (inc i) (+ s (Math/pow x 2.0) (Math/sqrt 4.0) (Math/cos 0.0))))
      s)))
(defn mod-sum [x y]
  (+ (mod x y) (Math/floorDiv (long x) (long y)) (Math/floorMod (long x) (long y))))
(assert (= 30 (outer 5)))
(assert (= 50 (with-redefs [scale 5] (outer 5))))
(assert (= 10 (with-redefs [accumulate identity] (outer 5))))
(assert (= 18 (with-redefs [inc (fn [x] (+ 2 x))] (accumulate 6))))
(assert (= 15.5 (stats (fill! (double-array 4) 4) 4)))
(assert (= 8 (sum (long-array [3 5]) 2)))
(assert (= -3 (sum (byte-array [-1 -2]) 2)))
(assert (= -13 (sum (int-array [3 -16]) 2)))
(assert (= 5/2 (sum (object-array [1 1 1/2]) 3)))
(assert (= 4611686018427387904 (sum (long-array [4611686018427387903 1]) 2)))
(assert (= :overflow (try (sum (long-array [9223372036854775807 1]) 2)
                          (catch ArithmeticException _ :overflow))))
(assert (= :oob (try (sum (long-array [1 2 3]) 4)
                     (catch IndexOutOfBoundsException _ :oob))))
(assert (= 1 (mod-sum -7 3)))
(assert (= -7 (mod-sum 7 -3)))
(println "Numeric OK")
