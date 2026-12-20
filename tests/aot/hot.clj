;; Procedures that run often are compiled again while the program runs. What
;; they do must not change, for closures that were made before and after, in
;; threads that run them at that moment, and after redefinition.
(set! *warn-on-reflection* false)
(defn many [n f] (loop [i 0 r nil] (if (< i n) (recur (inc i) (f i)) r)))
(def N 20000)

;; Arithmetic that overflows, divides and promotes.
(defn add3 [x] (+ x 3))
(defn add-long ^long [^long x] (+ x 3))
(defn quotient [a b] (quot a b))
(defn text-of [f] (try (f) (catch Throwable e [(class e) (ex-message e)])))
(def before [(text-of #(add3 Long/MAX_VALUE)) (text-of #(add-long Long/MAX_VALUE)) (text-of #(quotient 1 0)) (add3 1/2) (add3 1.5) (add3 4N)])
(assert (= (+ 3 (dec N)) (many N add3)))
(assert (= (+ 3 (dec N)) (many N #(add-long %))))
(assert (= 2 (many N (fn [_] (quotient 7 3)))))
(Thread/sleep 50)
(many N add3) (many N #(add-long %)) (many N (fn [_] (quotient 7 3)))
(assert (= before [(text-of #(add3 Long/MAX_VALUE)) (text-of #(add-long Long/MAX_VALUE)) (text-of #(quotient 1 0)) (add3 1/2) (add3 1.5) (add3 4N)]))
(assert (= ArithmeticException (first (nth before 0)) (first (nth before 1)) (first (nth before 2))))

;; Closures of one procedure keep what they captured.
(defn adder [k] (fn add ([] k) ([x] (+ x k)) ([x y & more] (apply + x y k more))))
(def adders (mapv adder (range 50)))
(dotimes [round 4]
  (dotimes [i 2000]
    (doseq [k [0 7 49]]
      (assert (= (+ i k) ((adders k) i)))))
  (Thread/sleep 10))
(assert (= (range 50) (map #(%) adders) (map #((adder %)) (range 50))))
(assert (= [10 17 59] (map #((adders %) 1 2 3 4) [0 7 49])))
(assert (= 3 ((with-meta (adders 1) {:a 1}) 2)))

;; One that clears what it captured.
(defn later [x] (delay (reduce + (map inc [x x]))))
(dotimes [i N] (assert (= (* 2 (inc i)) @(later i))))
(defn countdown [n] (lazy-seq (when (pos? n) (cons n (countdown (dec n))))))
(assert (= (reduce + (range (inc N))) (reduce + (countdown N))))

;; Loops, also in a call that is the only one, with finally and a throw.
(defn turns [n] (loop [i 0 acc []] (cond (= i n) (count acc) (= 100 (count acc)) (recur (inc i) []) :else (recur (inc i) (conj acc i)))))
(def once (turns (* 3 N)))
(dotimes [_ 50] (turns 1000))
(assert (= once (turns (* 3 N))))
(def closed (atom 0))
(defn guarded [i] (try (if (odd? i) (throw (ex-info "odd" {:i i})) i) (catch Exception e (- (:i (ex-data e)))) (finally (swap! closed inc))))
(assert (= (reduce + (map #(if (odd? %) (- %) %) (range N))) (reduce + (map guarded (range N)))))
(assert (= N @closed))

;; Recursion through the Var, and a new function in it.
(defn fib [n] (if (< n 2) n (+ (fib (- n 1)) (fib (- n 2)))))
(assert (= 6765 (fib 20) (fib 20)))
(with-redefs [fib (fn [n] (* 10 n))] (assert (= 50 (fib 5))))
(assert (= 5 (fib 5)))
(defprotocol Size (size [x] [x y]))
(deftype Box [^long n ^:unsynchronized-mutable hits]
  Size (size [_] (set! hits (inc hits)) n) (size [_ y] (+ hits (long y))))
(let [b (Box. 3 0)]
  (assert (= 3 (many N (fn [_] (size b)))))
  (assert (= (+ N 1) (size b 1))))

;; The functions on the stack are the same as before.
(defn fails [x] (/ 1 (long x)))
(defn caller [x] (let [r (fails x)] (inc r)))
(defn named [e] (filterv #{"fails" "caller"} (map #(second (re-find #"[$/](\w+)" (.getClassName ^StackTraceElement %))) (.getStackTrace ^Throwable e))))
(defn trace [] (try (caller 0) (catch ArithmeticException e (named e))))
(def cold-trace (trace))
(dotimes [_ N] (caller 1)) (Thread/sleep 50) (dotimes [_ N] (caller 1))
(assert (= cold-trace (trace)))
(assert (= ["fails" "caller"] (vec (distinct cold-trace))))

;; Threads that run a procedure while its code is replaced.
(defn step [m i] (let [k (mod i 7)] (assoc m k (+ i (get m k 0)))))
(defn walk [n] (loop [i 0 m {}] (if (< i n) (recur (inc i) (step m i)) m)))
(def expected (reduce (fn [m i] (update m (mod i 7) (fnil + 0) i)) {} (range 300)))
(let [start (promise)
      all (mapv (fn [_] (future @start (dotimes [_ 200] (assert (= expected (walk 300)))) :done)) (range 6))]
  (deliver start true)
  (assert (every? #{:done} (map deref all))))
(shutdown-agents)
;; Loops over numbers, texts, vectors and sequences, which have code of their own.
(defn digest [^String s] (let [n (.length s)] (loop [i 0 h 7] (if (< i n) (recur (inc i) (rem (+ (* h 31) (long (int (.charAt s i)))) 1000000007)) h))))
(defn fp-sum [^doubles xs] (let [n (alength xs)] (loop [i 0 t 0.0] (if (< i n) (recur (inc i) (+ t (aget xs i))) t))))
(defn gathered [xs] (reduce (fn [a x] (if (odd? x) (+ a x) a)) 0 xs))
(defn doubled [xs] (into [] (comp (map inc) (filter even?)) xs))
(defn bounced [n] (letfn [(up [i] (if (< i n) (down (+ i 2)) i)) (down [i] (if (< i n) (up (dec i)) i))] (up 0)))
(defn overflows [n] (try (loop [i 0 x 1] (if (< i n) (recur (inc i) (* x 3)) x)) (catch ArithmeticException e (.getMessage e))))
(let [text (apply str (range 300)) xs (double-array (range 100)) v (vec (range 100)) s (map identity v)]
  (dotimes [_ 200]
    (assert (= [(digest text) (fp-sum xs) (gathered v) (gathered s) (doubled v) (bounced 60)] [249719202 4950.0 2500 2500 (vec (range 2 101 2)) 60]))
    (assert (= ["long overflow" 59049] [(overflows 60) (overflows 10)]))))
(println "Hot OK")
