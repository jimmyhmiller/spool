;; Conversions of arguments to double, and static methods without arguments.
(ns doubles)
(defn outcome [f & args] (try (apply f args) (catch Throwable e (class e))))
(defmacro check [expected form]
  `(let [x# ~form] (when-not (= ~expected x#) (throw (ex-info "Wrong result" {:form '~form :result x#})))))

(defn floor [x] (Math/floor x))
(defn power [x y] (Math/pow x y))
(defn half ^double [^double x] (/ x 2))
(defn mixed [^double x ^long n] (+ x n))
(dotimes [_ 20]
  (check [2.0 -3.0 5.0 2.0 0.0 1.0 2.0 1.0E20]
         (mapv floor [2.5 -2.5 5 (float 2.25) 1/3 1.5M 2N 100000000000000000000N]))
  (check 4.611686018427388E18 (floor 4611686018427387904))
  (check true (Double/isNaN (floor ##NaN)))
  (check ##-Inf (floor ##-Inf))
  (check "-0.0" (str (floor -0.0)))
  (check [NullPointerException ClassCastException ClassCastException ClassCastException]
         (mapv #(outcome floor %) [nil "1" :a \a]))
  (check [8.0 8.0 2.0] [(power 2 3) (power 2.0 3) (power 4 1/2)])
  (check [1.5 1.5 0.25] [(half 3) (half 3.0) (half 1/2)])
  (check [NullPointerException ClassCastException] [(outcome half nil) (outcome half "a")])
  (check [3.5 4.0] [(mixed 1.5 2) (mixed 2 2)])
  (check [1.5 2.5] (mapv half [3 5.0])))
(check Double (class (half 4)))

;; Each call gives a new result.
(defn id [] (clojure.lang.RT/nextID))
(defn id2 [] (. clojure.lang.RT (nextID)))
(let [ids (into [] (mapcat (fn [_] [(id) (id2)])) (range 50))]
  (check true (apply < ids))
  (check true (every? integer? ids)))
(let [a (System/nanoTime) b (System/currentTimeMillis)]
  (Thread/sleep 3)
  (check true (< a (System/nanoTime)))
  (check true (< b (System/currentTimeMillis)))
  (check true (< 1600000000000 (. System (currentTimeMillis)) 10000000000000)))
(check true (identical? (Thread/currentThread) (. Thread (currentThread))))
(check true (map? (into {} (System/getenv))))
(check Long/MAX_VALUE (. Long MAX_VALUE))
(import 'java.util.UUID)
(check false (= (UUID/randomUUID) (. UUID (randomUUID))))
(check true (pos? (.availableProcessors (Runtime/getRuntime))))
;; A cast of an expression that gives a primitive double.
(defn whole [x] (long (Math/floor x)))
(defn down [x] (int (Math/floor x)))
(defn loose [^double x] (unchecked-long (* 2 x)))
(defn back [^long n] (double (quot n 2)))
(dotimes [_ 20]
  (check [2 -3 0 0 1000000000000000 4600000000000000000 -4700000000000000000 8900000000000000000]
         (mapv whole [2.5 -2.5 0.0 -0.0 1e15 4.6e18 -4.7e18 8.9e18]))
  (check (repeat 4 IllegalArgumentException) (mapv #(outcome whole %) [9.3e18 -9.3e18 ##Inf ##-Inf]))
  (check [5 -5 Long/MAX_VALUE Long/MIN_VALUE 0] (mapv loose [2.5 -2.5 9.3e18 -9.3e18 ##NaN]))
  (check [1.0 -1.0 0.0 4.611686018427388E18] (mapv back [3 -3 0 Long/MAX_VALUE])))

;; Comparisons with longs that have an object of their own.
(defn orders [a b] [(< a b) (<= a b) (> a b) (>= a b)])
(dotimes [_ 20]
  (check [[true true false false] [false false true true] [false true false true] [true true false false]]
         [(orders 5 Long/MAX_VALUE) (orders 5 Long/MIN_VALUE) (orders Long/MAX_VALUE (+ 9223372036854775806 1)) (orders Long/MIN_VALUE Long/MAX_VALUE)])
  (check [true true false false] (orders Long/MAX_VALUE 9223372036854775808N))
  (check [false true false true] (orders Long/MAX_VALUE 9223372036854775807N)))
;; The double nearest to a decimal text, which has an exact ratio.
(defn nearest [n k] (double (/ (bigint n) (reduce * 1N (repeat k 10)))))
(defn decimal-text [n k]
  (let [t (str n) t (str (apply str (repeat (- (inc k) (count t)) "0")) t) at (- (count t) k)] (str (subs t 0 at) "." (subs t at))))
(loop [i 0 seed 12345]
  (when (< i 6000)
    (let [seed (bit-and (unchecked-add (unchecked-multiply seed 25214903917) 11) 281474976710655) n (quot (* seed 31) (nth (iterate (fn [x] (* 10 x)) 1) (rem i 17))) k (rem i 25) t (decimal-text n k)]
      (assert (= (nearest n k) (Double/parseDouble t) (parse-double t) (Double/parseDouble (str "+" t))) t)
      (assert (= (- (nearest n k)) (Double/parseDouble (str "-" t))) t)
      (recur (inc i) seed))))
(assert (= [9.007199254740991E15 9.007199254740992E15 9.007199254740992E15 9.007199254740996E15 0.1 1.0 0.5 1200.0 100.0]
           (mapv #(Double/parseDouble %) ["9007199254740991" "9007199254740992" "9007199254740993" "9007199254740995" ".1" "1." "0.5" "1.2e3" "1E2"])))
(assert (= ["-0.0" "0.0" "-0.0"] (mapv #(str (Double/parseDouble %)) ["-0" "0.000" "-0.00"])))
(assert (= (repeat 9 nil) (mapv parse-double ["" "." "-" "+." "1.2.3" "1-2" "--1" "1e" "x"])))
(println "Doubles OK")
