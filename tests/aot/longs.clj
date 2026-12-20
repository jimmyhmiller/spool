;; Primitive longs: all 64 bits, in locals, loops, branches and closures.
(def big Long/MAX_VALUE)
(def small Long/MIN_VALUE)
(defn message [f & args] (try (apply f args) (catch Throwable e [(class e) (.getMessage e)])))
(defn same [& xs] (assert (apply = xs) (pr-str xs)))

(defn checked [^long a ^long b] [(+ a b 1) (- (- a b) 1) (* (+ a 1) b) (inc (dec a)) (- (- a))])
(same [4 0 3 2 2] (checked 2 1))
(doseq [args [[big 1] [small 1] [big 2] [small -1]]]
  (same ArithmeticException (first (apply message checked args))))
(defn lowest [^long a] (- (+ a 0)))
(same ArithmeticException (first (message lowest small)))
(defn divisions [^long a ^long b] [(quot (+ a 0) b) (rem (+ a 0) b) (max (+ a 0) b) (min (+ a 0) b)])
(same [-3 -1 2 -7] (divisions -7 2))
(same [small 0 -1 small] (divisions small -1))
(same [ArithmeticException "/ by zero"] (message divisions 5 0))
(defn bits [^long a ^long b]
  (let [x (bit-xor a b)]
    [x (bit-and x (bit-not b)) (bit-or x 1) (bit-shift-left x 3) (bit-shift-right x 60) (unsigned-bit-shift-right x 1)
     (bit-shift-left x 64) (Long/bitCount x) (Long/numberOfLeadingZeros x) (Long/numberOfTrailingZeros x)]))
(same [big big big -8 7 4611686018427387903 big 63 1 0] (bits big 0))
(same [0 0 1 0 0 0 0 0 64 64] (bits 5 5))
(same [small small (inc small) 0 -8 4611686018427387904 small 1 0 63] (bits small 0))
(defn tests [^long a ^long b]
  (let [x (+ a 0) y (+ b 0)]
    [(< x y) (<= x y) (> x y) (>= x y) (== x y) (= x y) (not= x y) (zero? x) (pos? x) (neg? x) (even? x) (odd? x)
     (if (< x y) :less :more) (if (= x b) :same :other) (Math/abs x) (Math/max x y) (Math/floorMod x 3)]))
(same [true true false false false false true false false true true false :less :other 4 big 2] (tests -4 big))
(same [false true false true true true false false true false false true :more :same big big 1] (tests big big))

(set! *unchecked-math* true)
(defn mix [^long n]
  (let [x (* (bit-xor n (unsigned-bit-shift-right n 30)) -4658895280553007687)
        y (* (bit-xor x (unsigned-bit-shift-right x 27)) -7723592293110705685)]
    (bit-xor y (unsigned-bit-shift-right y 31))))
(same [0 6238072747940578789 6514504133438201533 -1593582879896560399] (mapv mix [0 1 big 0x1234567890abcde0])
  [0 (mix 1) (mix big) (mix 0x1234567890abcde0)])
(defprotocol Source (advance [s]) (value [s]))
(deftype Generator [^long gamma ^long state]
  Source
  (advance [_] (Generator. gamma (+ gamma state)))
  (value [_] (mix (+ gamma state))))
(same (mapv value (take 4 (iterate advance (Generator. -7046029254386353131 42))))
  (mapv #(mix (+ 42 (* % -7046029254386353131))) [1 2 3 4]))
(defn chain [n] (loop [i 0 h 1125899906842597] (if (= i n) h (recur (inc i) (+ (* 31 h) i)))))
(same [1125899906842597 (+ (* 31 1125899906842597) 0)] [(chain 0) (chain 1)])
(same (chain 100) (reduce (fn [h i] (+ (* 31 (long h)) (long i))) 1125899906842597 (range 100)))
(set! *unchecked-math* false)
(same ArithmeticException (first (message (fn [^long x] (* (+ x 1) 31)) (quot big 2))))

;; A loop local with a recur operand of another type is not primitive.
(defn mixed [n] (loop [i 0 x 0] (if (< i n) (recur (inc i) (if (odd? i) :odd x)) [i x])))
(same [[0 0] [1 0] [2 :odd] [3 :odd]] (mapv mixed (range 4)))
(defn chained [xs] (loop [i 0 last 0 xs (seq xs)] (if xs (recur (inc i) (first xs) (next xs)) [i last])))
(same [3 nil] (chained [1 2 nil]))
(defn swapped [^long n] (loop [a 1 b big n n] (if (pos? n) (recur b a (dec n)) [a b])))
(same [[1 big] [big 1] [1 big]] (mapv swapped [0 1 2]))
(defn nested [^long n]
  (loop [i 0 sum 0]
    (if (< i n)
      (recur (inc i) (long (loop [j 0 s sum] (if (< j i) (recur (inc j) (bit-xor s (bit-shift-left j 61))) s))))
      (let [r sum] (if (neg? r) (- (unchecked-negate r)) r)))))
(same [0 0 0 2305843009213693952 4611686018427387904 4611686018427387904 -4611686018427387904] (mapv nested (range 7)))
(defn restarts [^long a ^long b acc] (if (pos? b) (recur (bit-xor a (bit-shift-left b 60)) (dec b) (conj acc a)) [a acc]))
(same [3458764513820540929 [1 2305843009213693953]] (update (restarts 1 2 []) 0 bit-xor 0))

;; Closures, handlers and deferred code keep the value.
(defn captures [^long n]
  (let [x (+ n 1) f (fn [^long y] (+ x y)) g (fn [] (fn [] [x (f 1)]))] [x (f 2) ((g)) (map #(+ x %) [1])]))
(same [6 8 [6 7] [7]] (captures 5))
(same [(- big 5) (- big 3) [(- big 5) (- big 4)] [(- big 4)]] (captures (- big 6)))
(defn loops [] (loop [i 0 fs []] (if (< i 3) (recur (inc i) (conj fs (fn [] i))) (mapv #(%) fs))))
(same [0 1 2] (loops))
(defn handled [^long a]
  (let [x (+ a 1)] (try (if (= x 1) (throw (ex-info "one" {:x x})) (* x 2)) (catch Exception e [x (ex-data e)]) (finally (+ x 1)))))
(same [[1 {:x 1}] 4] (mapv handled [0 1]))
(defn lists [^long a] (let [x (+ a 1)] (letfn [(f [n] (if (pos? (long n)) (g (dec (long n))) x)) (g [n] (f n))] [(f 3) {:x x x x} #{x} (str x) (= x (f 0))])))
(same [big {:x big big big} #{big} (str big) true] (lists (dec big)))
(defn sized ^long [xs] (+ (count xs) 1))
(same [3 5] [(sized [1 2]) (inc (sized "abc"))])
(defn coerced [x] (let [n (long x) m (+ n 1)] [n m (int n) (long (int m))]))
(same [[2 3 2 3] [97 98 97 98]] (mapv coerced [2.7 \a]))
(same ArithmeticException (first (message coerced 1152921504606846976)))
(defn never [^long x] (let [y (if (pos? x) (+ x 1) (throw (ex-info "negative" {})))] (+ y 1)))
(same [3 "negative"] [(never 1) (second (message never -1))])
(defn conditions [^long a ^long b] (cond (and (< a b) (< b 10)) :small (or (= a b) (> (- a b) big)) :same (not (< a b)) :more :else :large))
(same [:small :same :more :large] [(conditions 1 2) (conditions 12 12) (conditions 13 12) (conditions 1 20)])

;; Operands are evaluated in order, each once, before the operation fails.
(def seen (atom []))
(defn note ^long [x] (swap! seen conj x) x)
(defn ordered [^long a] (+ (* a (note 1)) (- (note 2) (note a))))
(same [2 [1 2 5]] [(ordered 5) @seen])
(same [ArithmeticException [1 2 5 3]] [(first (message (fn [^long a] (+ (+ a (note 3)) (note 4))) big)) @seen])
(defn doubles [^long a ^double b] [(+ a b) (* (+ a 1) 0.5) (< (+ a 1) b) (/ (+ a 1) 2)])
(same [3.5 1.5 false 3/2] (doubles 2 1.5))
(same [0 1 3 6 10] (mapv (fn [^long n] (reduce (fn [a x] (+ (long a) (long x))) 0 (range (+ n 1)))) (range 5)))
(defn arrays [^longs xs] (let [n (alength xs)] (loop [i 0 h 7] (if (< i n) (recur (inc i) (bit-xor (aget xs i) (bit-shift-left h 5))) h))))
(same (bit-xor big (bit-shift-left (bit-xor 3 (bit-shift-left 7 5)) 5)) (arrays (long-array [3 big])))
(same [nil nil] [(seq (let [x (+ (long 1) 1)] (when (> x 5) [x]))) (let [x (+ (long 1) 1)] (if (> x 5) x))])

;; The functions can still be replaced, also between two operations.
(defn tree [^long a ^long b] (let [x (bit-xor (+ a 1) (* b 2))] [(if (< (+ x 1) (- b 1)) :less :more) (+ x b)]))
(defn around [^long a f] (+ (* a (long (f))) (- a 1)))
(defn declared ^long [^long a] (+ (+ a 1) 1))
(same [:more 5] (tree 5 1))
(same [:more 480] (with-redefs [+ (fn [a b] (* a 10 b))] (tree 5 1)))
(same [:less 7] (with-redefs [* (fn [a b] 7)] (tree 5 6)))
(same [:more 5] (with-redefs [< (fn [_ _] nil)] (tree 5 1)))
(same [:less 5] (with-redefs [< (fn [_ _] :yes)] (tree 5 1)))
(same [:more 5] (tree 5 1))
(same 42 (with-redefs [- (fn [_ _] 42)] ((fn [^long a] (- (* a 2) 1)) 1)))
(same ClassCastException (with-redefs [+ (fn [_ _] :sum)] (try (declared 1) (catch Throwable e (class e)))))
(same [5 3] [(around 2 (fn [] 2)) (declared 1)])
(let [plus +]
  (same 103 (try (around 2 (fn [] (alter-var-root #'+ (fn [_] (fn [a b] (plus 100 a b)))) (- 2 1)))
                 (finally (alter-var-root #'+ (constantly plus))))))
(println "Longs OK")
