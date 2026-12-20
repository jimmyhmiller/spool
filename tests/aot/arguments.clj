;; Functions are entered with their arguments in registers if they have code
;; for that number of arguments, and otherwise with an array.
(defmacro check [expected form]
  `(let [x# ~form] (when-not (= ~expected x#) (throw (ex-info "wrong" {:form '~form :got x#})))))
(defn thrown [f] (try (f) :none (catch Throwable e [(.getName (class e)) (.getMessage e)])))
(defn hide [x] (if (identical? x :never) nil x))

(defn arities
  ([] [0]) ([a] [1 a]) ([a b] [2 a b]) ([a b c] [3 a b c]) ([a b c d] [4 a b c d])
  ([a b c d e] [5 a b c d e]) ([a b c d e f] [6 a b c d e f]) ([a b c d e f & more] [7 a b c d e f more]))
(doseq [f [arities (hide arities) (fn [& xs] (apply arities xs)) (comp arities)]]
  (check [0] (f)) (check [1 :a] (f :a)) (check [2 :a nil] (f :a nil)) (check [3 1 2 3] (f 1 2 3))
  (check [4 1 2 3 4] (f 1 2 3 4)) (check [5 1 2 3 4 5] (f 1 2 3 4 5)) (check [6 1 2 3 4 5 6] (f 1 2 3 4 5 6))
  (check [7 1 2 3 4 5 6 '(7 8)] (f 1 2 3 4 5 6 7 8)))
(defn some-rest ([a] [:one a]) ([a b & more] [:rest a b more]))
(check [:one 1] (some-rest 1)) (check [:rest 1 2 nil] (some-rest 1 2)) (check [:rest 1 2 '(3 4)] (some-rest 1 2 3 4))
(check [:rest 1 2 '(3 4 5)] (apply some-rest 1 [2 3 4 5]))

(defn pair [a b] [a b])
(def wrong (hide pair))
(doseq [f [#(wrong) #(wrong 1) #(wrong 1 2 3) #(wrong 1 2 3 4) #(wrong 1 2 3 4 5) #(apply wrong [1])]]
  (check "clojure.lang.ArityException" (first (thrown f))))
(check true (boolean (re-find #"^Wrong number of args \(1\) passed to: .*pair" (second (thrown #(wrong 1))))))
(check "clojure.lang.ArityException" (first (thrown #((hide some-rest)))))
(check "java.lang.ClassCastException" (first (thrown #((hide 5) 1))))
(check "java.lang.NullPointerException" (first (thrown #((hide nil) 1))))

;; Other values take the same calls.
(defn call0 [f] (f)) (defn call1 [f a] (f a)) (defn call2 [f a b] (f a b))
(defn call3 [f a b c] (f a b c)) (defn call4 [f a b c d] (f a b c d)) (defn call5 [f a b c d e] (f a b c d e))
(defrecord Adder [n] clojure.lang.IFn (invoke [_ a] (+ n a)) (invoke [_ a b] (+ n a b)))
(defn sum [k] (reify clojure.lang.IFn
                (invoke [_] k) (invoke [_ a] (+ k a)) (invoke [_ a b] (+ k a b)) (invoke [_ a b c] (+ k a b c)) (invoke [_ a b c d] (+ k a b c d))))
(defmulti kind (fn [x & _] (class x)))
(defmethod kind String [x & more] [:string x more])
(dotimes [_ 3]
  (check [1 nil 2 nil] [(call1 :a {:a 1}) (call1 :b {:a 1}) (call2 :b {:a 1} 2) (call1 :a nil)])
  (check [1 nil 2] [(call1 'a {'a 1}) (call1 'b 5) (call2 'b nil 2)])
  (check [1 nil 2 :d] [(call1 {:a 1} :a) (call1 {:a 1} :b) (call2 {:a 1} :b 2) (call2 (zipmap (range 50) (range 50)) 99 :d)])
  (check [:a nil 7] [(call1 #{:a} :a) (call1 #{:a} :b) (call1 [7 8] 0)])
  (check [10 11 13 16 20] [(call0 (sum 10)) (call1 (sum 10) 1) (call2 (sum 10) 1 2) (call3 (sum 10) 1 2 3) (call4 (sum 10) 1 2 3 4)])
  (check [6 8] [(call1 (->Adder 5) 1) (call2 (->Adder 5) 1 2)])
  (check [[] [1] [1 2] [1 2 3] [1 2 3 4] [1 2 3 4 5]]
         [(call0 vector) (call1 vector 1) (call2 vector 1 2) (call3 vector 1 2 3) (call4 vector 1 2 3 4) (call5 vector 1 2 3 4 5)])
  (check [[1 :a] [2 1 2]] [(call1 #'arities :a) (call2 #'arities 1 2)])
  (check [:string "x" '(1 2)] (call3 kind "x" 1 2)))
(doseq [f [#(call0 :a) #(call3 :a 1 2 3) #(call0 {}) #(call3 {} 1 2 3) #(call2 [1] 0 1) #(call1 pair 1)]]
  (check "clojure.lang.ArityException" (first (thrown f))))
(doseq [x [5 "text" \a 1.5 (Object.) (java.io.File. "x")]]
  (check "java.lang.ClassCastException" (first (thrown #(call1 x 1)))))

;; Methods of protocols and interfaces take them too, with the receiver.
(defprotocol Shape (zero [_]) (one [_ a]) (three [_ a b c]) (four [_ a b c d]))
(deftype Square [k] Shape (zero [_] k) (one [_ a] [k a]) (three [_ a b c] [k a b c]) (four [_ a b c d] [k a b c d]))
(extend-protocol Shape String (zero [s] s) (one [s a] [s a]) (three [s a b c] [s a b c]) (four [s a b c d] [s a b c d]))
(defn shape [k] (reify Shape (zero [_] k) (one [_ a] [k a]) (three [_ a b c] [k a b c]) (four [_ a b c d] [k a b c d])))
(dotimes [_ 3]
  (doseq [s [(Square. "k") "k" (shape "k")]]
    (check ["k" ["k" 1] ["k" 1 2 3] ["k" 1 2 3 4]] [(zero s) (one s 1) (three s 1 2 3) (four s 1 2 3 4)]))
  (let [^Square s (Square. 1)]
    (check [1 [1 2] [1 2 3 4] [1 2 3 4 5]] [(.zero s) (.one s 2) (.three s 2 3 4) (.four s 2 3 4 5)])))

;; What the arities of a closure capture is shared, also by functions inside.
(defn maker [a b c]
  (let [k (atom 0)]
    (fn me
      ([] (swap! k inc) [@k a])
      ([x] (swap! k inc) (if (pos? x) (me (dec x)) [@k b x]))
      ([x y] (let [g (fn ([] [c x]) ([z] [a b c x y z (me)]))] [(g) (g 9)]))
      ([x y & zs] [a c x y zs (me 2)]))))
(let [f (maker :a :b :c)]
  (check [1 :a] (f)) (check [4 :b 0] (f 2)) (check [[:c 1] [:a :b :c 1 2 9 [5 :a]]] (f 1 2))
  (check [:a :c 1 2 '(3) [8 :b 0]] (f 1 2 3)))

;; Parameters are locals: they are rebound by recur and captured by closures.
(defn looped ([n] (looped n 0)) ([n acc] (if (zero? n) acc (recur (dec n) (+ acc n)))))
(check 5050 (looped 100))
(check [3 2 1] (mapv #(%) ((fn [n fs] (if (zero? n) fs (recur (dec n) (conj fs (fn [] n))))) 3 [])))
(defn hinted ^long [^long a ^double b c] (+ a (long b) (long c)))
(check 6 ((hide hinted) 1 2.5 3))

;; A call sees the function that the Var holds.
(defn target [x] [:old x])
(defn caller [x] (target x))
(check [:old 1] (caller 1))
(defn target [x] [:new x])
(check [:new 1] (caller 1))
(alter-var-root #'target (fn [f] (fn [x] [:wrapped (f x)])))
(check [:wrapped [:new 1]] (caller 1))
(check [:redef 1] (with-redefs [target (fn [x] [:redef x])] (caller 1)))
(check [:variadic [1]] (with-redefs [target (fn [& xs] [:variadic xs])] (caller 1)))
(check {1 :map} (with-redefs [target (fn [x] {x :map})] (caller 1)))
(check :key (with-redefs [target {1 :key}] (caller 1)))
;; So does a call that expects a native or a variadic function there.
(defn listed [& xs] [:listed xs])
(defn call-listed [a b] [(listed) (listed a) (listed a b)])
(def native compare)
(defn call-native [a b] (native a b))
(dotimes [_ 3]
  (check [[:listed nil] [:listed [1]] [:listed [1 2]]] (call-listed 1 2))
  (check [[0] [1 1] [2 1 2]] (with-redefs [listed arities] (call-listed 1 2)))
  (check [[] [1] [1 2]] (with-redefs [listed vector] (call-listed 1 2)))
  (check -1 (call-native 1 2))
  (check [2 1 2] (with-redefs [native arities] (call-native 1 2)))
  (check [:listed [1 2]] (with-redefs [native listed] (call-native 1 2)))
  (check 2 (with-redefs [native {}] (call-native 1 2)))
  (check "java.lang.NullPointerException" (first (thrown #(with-redefs [native nil] (call-native 1 2)))))
  (check "java.lang.ClassCastException" (first (thrown #(with-redefs [native 5] (call-native 1 2))))))
(def ^:dynamic *f* (fn [x] [:root x]))
(defn dynamic [x] (*f* x))
(check [:root 1] (dynamic 1))
(check [:bound 1] (binding [*f* (fn [x] [:bound x])] (dynamic 1)))
(declare later)
(defn forward [x] (later x))
(check "java.lang.IllegalStateException" (first (thrown #(forward 1))))
(defn later [x] [:later x])
(check [:later 1] (forward 1))

;; Traces name each function, the innermost first.
(defn innermost [x] (throw (ex-info "here" {:x x})))
(defn middle [x] (let [r (innermost x)] [r]))
(defn outermost [x] (let [r ((hide middle) x)] [r]))
(let [e (try (outermost 1) (catch Exception e e))
      names (map #(.getClassName ^StackTraceElement %) (.getStackTrace ^Throwable e))]
  (check ["innermost" "middle" "outermost"] (dedupe (keep #(re-find #"innermost|middle|outermost" %) names))))

;; Arguments stay alive while a callee collects.
(defn churn [n] (loop [i 0 x nil] (if (< i n) (recur (inc i) [i (str i)]) x)))
(defn holds [a b c d] (churn 20000) (System/gc) [a b c d])
(check [["1"] ["2"] ["3"] ["4"]] ((hide holds) [(str 1)] [(str 2)] [(str 3)] [(str 4)]))

;; A frame does not keep what it passed on to a map of weak keys.
(defn weak []
  (let [m (java.util.WeakHashMap.) kept (apply str [\y])]
    (.put m (apply str [\x]) 1) (.put m kept 2) (.put m (Object.) 3)
    [(loop [i 0] (System/gc) (Thread/sleep 1) (if (or (= 1 (.size m)) (> i 100)) (.size m) (recur (inc i))))
     (count (mapv #(.getName (class %)) [(.keySet m) (.values m) (.entrySet m) (.iterator (.keySet m)) (first (.entrySet m))]))
     (count kept)]))
(check [1 5 1] (weak))

;; Other threads run, and can stop a recursion that has no loop.
(def stop (volatile! false))
(defn pong [f n] (if @stop n (if (< n 200) (f pong (inc n)) (f pong 0))))
(defn ping [f n] (if (< n 100) (f ping (inc n)) n))
(check (vec (repeat 8 100)) (mapv deref (mapv (fn [_] (future (last (repeatedly 500 #(ping ping 0))))) (range 8))))
(let [t (future (loop [] (when-not @stop (ping ping 0) (recur))) :stopped)]
  (Thread/sleep 20) (vreset! stop true)
  (check :stopped (deref t 5000 :late)))
;; Objects and sets that are called by compiled code and by the runtime.
(defn call-it ([f a] (f a)) ([f a b] (f a b)))
(defn failure [f] (try (f) (catch Throwable e (class e))))
(let [summed (atom 0)
      f (reify clojure.lang.IFn (invoke [_ a] [:one a]) (invoke [_ a b] (swap! summed + b) (+ a b)))
      one (reify clojure.lang.IFn (invoke [_ a] a))
      stopping (reify clojure.lang.IFn (invoke [_ a b] (if (> b 2) (reduced [a b]) b)))]
  (dotimes [_ 3]
    (assert (= [[:one 1] 3] [(call-it f 1) (call-it f 1 2)]))
    (assert (= [10 15] [(reduce f [1 2 3 4]) (reduce f 5 '(1 2 3 4))]))
    (assert (= [2 3] (reduce stopping 0 (range 1 9))))
    (assert (= [[:one 1] [:one 2]] (map f [1 2]) (mapv f [1 2]) (into [] (map f) [1 2]))))
  (assert (= 63 @summed))
  (assert (every? #(isa? % Throwable) [(failure #(call-it one 1 2)) (failure #(reduce one [1 2])) (failure #(call-it stopping 1))])))
(let [s #{:a nil false "text" 5 [1]}]
  (assert (= [:a nil false "text" 5 [1] nil nil] (mapv #(call-it % %2) (repeat s) [:a nil false (str "te" "xt") 5 '(1) :b 6]) (mapv s [:a nil false "text" 5 [1] :b 6])))
  (assert (= [3 nil] [(call-it (sorted-set 1 2 3) 3) (call-it (sorted-set 1 2 3) 4)]))
  (assert (= clojure.lang.ArityException (failure #(call-it s 1 2)))))
(println "Arguments OK")
