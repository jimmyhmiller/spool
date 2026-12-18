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
;; Invariant access may only be hoisted speculatively. A loop might never
;; read the element, or a Var may no longer have its original binding.
(defn sum-reads [v n]
  (loop [i 0 s 0]
    (if (< i n)
      (recur (inc i) (+ (+ s (nth v 2)) (+ (nth v 8 0) (count v))))
      s)))
(assert (= 0 (sum-reads [] 0)))
(assert (= :oob (try (sum-reads [] 1)
                     (catch IndexOutOfBoundsException _ :oob))))
(assert (= 7 (sum-reads [0 0 1/2] 2)))
(assert (= 22 (sum-reads [0 0 8] 2)))
(assert (= 26 (with-redefs [nth (constantly 5)] (sum-reads [0 0 8] 2))))
;; Literal scales and contexts are part of the compiled program.
(assert (= ["3.00" "1.50"] (mapv str (.divideAndRemainder 7.50M 2M))))
(assert (= "1.414213562373095" (str (.sqrt 2M java.math.MathContext/DECIMAL64))))
(assert (= 0.1000000000000000055511151231257827021181583404541015625M (BigDecimal. 0.1)))
(assert (= "1.071508607E+301" (str (.pow 2M 1000 (java.math.MathContext. 10)))))
(with-precision 3 :rounding FLOOR
  (assert (= "0.333" (str (/ 1M 3))))
  (assert (= "0.666" (str (- 1M 1/3))))
  (assert (= 1.23456M (.plus 1.23456M)))
  (assert (= "-0.34" (with-precision 2 :rounding FLOOR (str (/ -1M 3M))))))
(assert (nil? *math-context*))
(defn return-zero ^long [] 0)
(defn return-two ^double [] 2.0)
(assert (= ##Inf (/ (return-two) (return-zero))))
(assert (= :div0 (try (/ (identity 2.0) (identity 0.0)) (catch ArithmeticException _ :div0))))
(assert (= "/ by zero" (try (rem 1 (return-zero)) (catch ArithmeticException e (.getMessage e)))))
(assert (= :rebound (with-redefs [/ (constantly :rebound)] (/ 1.0 0.0))))
(assert (= :rebound (with-redefs [quot (constantly :rebound)] (quot 1 0))))
(assert (= :overflow (try (byte 127.5) (catch IllegalArgumentException _ :overflow))))
(assert (= 127 (byte (identity 127.5))))
(assert (= 2147483647 (unchecked-int 1.0e20)))
(let [i (Long/parseLong "4294967297")]
  (assert (= :b (get [:a :b] i)))
  (assert (= :overflow (try (nth [:a :b] i) (catch ArithmeticException _ :overflow)))))
(with-open [s (java.util.Scanner. (java.io.StringReader. "12,345\n雪\u2028東京 1e5"))]
  (assert (not (.hasNextByte s)))
  (assert (= 12345 (.nextInt s)))
  (.skip s "(\r\n|[\n\r\u2028\u2029\u0085])?")
  (assert (= "雪" (.nextLine s)))
  (assert (= "東京" (.next s)))
  (assert (= 1.0e5 (.nextDouble s)))
  (assert (not (.hasNext s))))
(let [reads (atom 0)
      src (proxy [java.io.InputStream] []
            (read [b off len]
              (swap! reads inc)
              (aset-byte b off (byte 97))
              (aset-byte b (inc off) (byte 32))
              2))
      stream (.tokens (java.util.Scanner. src))]
  (assert (= 2 (.count (.limit stream 2))))
  (assert (= 2 @reads)))
(assert (= -256 (BigInteger. (byte-array [-1 0]))))
(assert (= "ffffffffffffffff" (.toString (BigInteger. 1 (byte-array 8 -1)) 16)))
(assert (= -26 (.shiftRight -203 3)))
(assert (= 96 (.bitLength (.shiftLeft -2 95))))
(let [r (java.util.SplittableRandom. -142857)
      q (.split r)]
  (assert (= [563448719 3755393752719311242 1003819158529083152
              0.5900449217280446 -0.9231717493544518 722 42 false]
             [(.nextInt r) (.nextLong q) (.nextLong q -8100000000000000000 7900000000000000000)
              (.nextDouble r) (.nextDouble r -1.2 1.1) (.nextInt q 1000) (.nextInt q 256) (.nextBoolean r)])))
(let [r (java.util.Random. -142857)]
  (assert (= [55 -5336780775167901168 513541410]
             [(.nextInt r 256) (.nextLong r) (.nextInt r 1073741825)])))
(assert (= 1234.56M (BigDecimal. (biginteger 123456) 2)))
(println "Numeric OK")
