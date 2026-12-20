;; Arithmetic and comparisons with more than two operands, operands of mixed
;; types, and casts between long and double.
(ns chains)
(defn same [& xs] (assert (apply = xs) (pr-str xs)))
(defn outcome [f & args] (try (apply f args) (catch Throwable e (class e))))
(defn sums [a b c] [(+ a b c) (- a b c) (* a b c) (+' a b c) (-' a b c) (*' a b c) (max a b c) (min a b c)])
(same [[6 -4 6 6 -4 6 3 1] [6.5 -4.5 7.0 6.5 -4.5 7.0 3.5 1] [13/6 -1/6 1/3 13/6 -1/6 1/3 1 1/2]]
      [(sums 1 2 3) (sums 1 2 3.5) (sums 1 1/2 2/3)])
(same [9223372036854775808N 9223372036854775806N] [(+' Long/MAX_VALUE 2 -1) ((fn [a b c] (-' a b c)) Long/MAX_VALUE 2 -1)])
(same [ArithmeticException NullPointerException ClassCastException]
      [(outcome (fn [a b c] (+ a b c)) Long/MAX_VALUE 1 -1) (outcome (fn [a b c] (* a b c)) 1 2 nil) (outcome (fn [a b c] (- a b c)) 1 :b 2)])
(defn orders [a b c] [(< a b c) (<= a b c) (> a b c) (>= a b c) (== a b c) (= a b c)])
(same [[true true false false false false] [false true false false false false] [false true false true true true]
       [false false true true false false] [false true false true true false] [false false false false false false]]
      [(orders 1 2 3) (orders 1 1 2) (orders 2 2 2) (orders 3 2.5 1/2) (orders 2 2.0 2) (orders 1 Double/NaN 3)])
(same [false NullPointerException false] [((fn [a b c] (< a b c)) 2 1 nil) (outcome (fn [a b c] (< a b c)) 1 2 nil) ((fn [a b c d] (= a b c d)) 1 1 2 :x)])
(same [true false true] (map (fn [x] (if (<= 0 x 9 10) true false)) [5 11 0]))
(defn five [a b c d e] [(+ a b c d e) (< a b c d e) (= a b c d e)])
(same [[15 true false] [5 false true]] [(five 1 2 3 4 5) (five 1 1 1 1 1)])
(let [order (atom []) note (fn [x] (swap! order conj x) x)]
  (same false ((fn [] (< (note 3) (note 2) (note 4)))))
  (same [3 2 4] @order))
(same [[:all 1 2 3] 6] [(with-redefs [+ (fn [& xs] (into [:all] xs))] ((fn [a b c] (+ a b c)) 1 2 3)) ((fn [a b c] (+ a b c)) 1 2 3)])

(defn pairs [a b] [(+ a b) (- a b) (* a b) (+' a b) (-' a b) (*' a b) (< a b) (<= a b) (> a b) (>= a b) (== a b) (max a b) (min a b)])
(same [2.5 -0.5 1.5 2.5 -0.5 1.5 true true false false false 1.5 1] (pairs 1 1.5))
(same [2.5 0.5 1.5 2.5 0.5 1.5 false false true true false 1.5 1] (pairs 1.5 1))
(same [4.0 0.0 4.0 4.0 0.0 4.0 false true false true true] (vec (take 11 (pairs 2 2.0))))
(same [4.611686018427388E18 4.611686018427388E18] [((fn [a b] (+ a b)) 4611686018427387904 1.0) ((fn [a b] (* a b)) 1.0 4611686018427387904)])
(same [1.0E10 true] [((fn [a b] (* a b)) 1e10 1) ((fn [a b] (> a b)) 1e300 5)])
(same [false false false] ((fn [a b] [(< a b) (>= a b) (== a b)]) 1 Double/NaN))
(same [5 -5 2 -2 0] ((fn [x y] [(quot x 2) (quot y 2) (rem x 3) (rem y 3) (mod (+ x 1) 3)]) 11 -11))

(defn to-long [x] (long x))
(same [2 -2 3 1000000000000 0 97 5] (mapv to-long [2.9 -2.9 3 1e12 Double/NaN \a 11/2]))
(same [4611686018427387904 -9223372036854775808 9000000000000000000] (mapv to-long [4.611686018427387904e18 -9.223372036854775808e18 9.0e18]))
(same [IllegalArgumentException IllegalArgumentException ClassCastException NullPointerException] (map (partial outcome to-long) [1e19 Double/POSITIVE_INFINITY "1" nil]))
(same [2 9223372036854775807 0] (mapv (fn [x] (unchecked-long x)) [2.5 1e19 Double/NaN]))
(defn to-double [x] (double x))
(same [1.0 1.5 0.5 4.611686018427388E18 -3.0] (mapv to-double [1 1.5 1/2 4611686018427387904 -3]))
(same [ClassCastException NullPointerException] (map (partial outcome to-double) ["1" nil]))
(defn area [f w] (long (Math/floor (* f w))))
(same [7 -8] [(area 0.75 10) (area -0.75 10)])
(same [:cast 3] [(with-redefs [long (fn [_] :cast)] (apply long [3.5])) (to-long 3.5)])
(set! *unchecked-math* true)
(defn wrapping [a b c] [(+ a b) (* a b) (- a c)])
(same [[Long/MIN_VALUE Long/MAX_VALUE Long/MAX_VALUE] [2.5 1.5 -1.0] [3.5 2.5 0.5]] [(wrapping Long/MAX_VALUE 1 0) (wrapping 1.5 1 2.5) (wrapping 1 2.5 0.5)])
(println "Chains OK")
