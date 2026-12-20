; The arities of a method in a class are methods of their own. The runtime
; calls the one that the JVM would, and one that the class lacks is an
; AbstractMethodError. All expected values are those of Clojure on the JVM.
(ns arities)

(defmacro result [form]
  `(try ~form
     (catch AbstractMethodError e# (let [[_# m# i#] (re-find #"resolved method '(.*)' of interface (.*)\.$" (ex-message e#))] [:lacks m# i#]))
     (catch Throwable e# [(.getName (class e#)) (ex-message e#)])))
(defn check [expected actual]
  (when-not (= expected actual) (throw (ex-info "Mismatch" {:expected expected :actual actual}))))

; ILookup
(deftype One [] clojure.lang.ILookup (valAt [_ k] [:one k]))
(deftype Default [] clojure.lang.ILookup (valAt [_ k d] [:two k d]))
(deftype Both [] clojure.lang.ILookup (valAt [_ k] [:one k]) (valAt [_ k d] [:two k d]))
(deftype Neither [] clojure.lang.ILookup)
(deftype Plain [])
(defn reified [both]
  (if both (reify clojure.lang.ILookup (valAt [_ k] [:one k]) (valAt [_ k d] [:two k d]))
    (reify clojure.lang.ILookup (valAt [_ k] [:one k]))))
(defn call [f x] (f x))
(defn call-nil [f x] (f x nil))
(defn without [x]
  [(result (:a x)) (result (get x :a)) (result (call :a x)) (result (call 'a x)) (result (let [{:keys [a]} x] a))
   (result (get-in x [:a])) (result (get-in {:q x} [:q :a])) (result (doall (map :a [x]))) (result (reduce (fn [_ y] (:a y)) 0 [x]))
   (result (apply get x [:a])) (result (if (:a x) :yes :no))])
(defn with-nil [x]
  [(result (:a x nil)) (result (get x :a nil)) (result (call-nil :a x)) (result (call-nil 'a x)) (result (apply :a [x nil]))
   (result (reduce (fn [_ y] (:a y nil)) 0 [x]))])
(defn with-default [x] [(result (:a x 7)) (result (get x :a 7)) (result (let [{:keys [a] :or {a 7}} x] a))])
(def lacks-one [:lacks "abstract java.lang.Object valAt(java.lang.Object)" "clojure.lang.ILookup"])
(def lacks-two [:lacks "abstract java.lang.Object valAt(java.lang.Object, java.lang.Object)" "clojure.lang.ILookup"])
(def found [[:one :a] [:one :a] [:one :a] [:one 'a] [:one :a] [:one :a] [:one :a] [[:one :a]] [:one :a] [:one :a] :yes])
(doseq [x [(One.) (Both.) (reified true) (reified false)]] (check found (without x)))
(doseq [x [(One.) (reified false)]] (check (repeat 6 lacks-two) (with-nil x)) (check (repeat 3 lacks-two) (with-default x)))
(doseq [x [(Default.) (Both.) (reified true)]]
  (check [[:two :a nil] [:two :a nil] [:two :a nil] [:two 'a nil] [:two :a nil] [:two :a nil]] (with-nil x))
  (check (repeat 3 [:two :a 7]) (with-default x)))
(check (repeat 11 lacks-one) (without (Default.)))
(check (repeat 11 lacks-one) (without (Neither.)))
(check (repeat 6 lacks-two) (with-nil (Neither.)))
(check [nil nil nil nil nil nil nil [nil] nil nil :no] (without (Plain.)))
(check [[nil nil nil nil nil nil] [7 7 7]] [(with-nil (Plain.)) (with-default (Plain.))])
(check "Receiver class arities.One does not define or inherit an implementation of the resolved method 'abstract java.lang.Object valAt(java.lang.Object, java.lang.Object)' of interface clojure.lang.ILookup."
       (try (get (One.) :a 1) (catch AbstractMethodError e (ex-message e))))
(check [[:one :a] [:two :a 1]] [(.valAt (Both.) :a) (.valAt (Both.) :a 1)])
(check ["java.lang.IllegalArgumentException" "No matching method valAt found taking 3 args for class arities.Both"]
       (result (.valAt (Both.) :a 1 2)))
(doseq [x [(One.) (Both.) (Neither.)]]
  (check ["java.lang.IllegalArgumentException" (str "contains? not supported on type: " (.getName (class x)))] (result (contains? x :a)))
  (check ["java.lang.IllegalArgumentException" (str "find not supported on type: " (.getName (class x)))] (result (find x :a))))
(deftype Table [] clojure.lang.Associative
  (valAt [_ k] (when (= k :a) 5)) (containsKey [_ k] (= k :a)) (entryAt [_ k] (clojure.lang.MapEntry. k 5)))
(let [x (Table.)]
  (check [true false [:a 5] 5 nil lacks-two] [(contains? x :a) (contains? x :b) (find x :a) (:a x) (:b x) (result (get x :b 1))]))

; Indexed
(deftype At [] clojure.lang.Indexed (nth [_ i] [:n i]) (count [_] 3))
(deftype At-default [] clojure.lang.Indexed (nth [_ i d] [:n i d]) (count [_] 3))
(check [[:n 1] [:lacks "abstract java.lang.Object nth(int, java.lang.Object)" "clojure.lang.Indexed"]
        [:lacks "abstract java.lang.Object nth(int, java.lang.Object)" "clojure.lang.Indexed"]]
       (let [x (At.)] [(nth x 1) (result (nth x 1 nil)) (result (let [[a] x] a))]))
(check [[:lacks "abstract java.lang.Object nth(int)" "clojure.lang.Indexed"] [:n 1 nil] [:n 1 5] [:n 0 nil]]
       (let [x (At-default.)] [(result (nth x 1)) (nth x 1 nil) (nth x 1 5) (let [[a] x] a)]))

; IFn
(deftype Fun [] clojure.lang.IFn (invoke [_] 0) (invoke [_ a b] [a b]))
(deftype No-fun [] clojure.lang.IFn)
(defn lacks-invoke [n] [:lacks (str "abstract java.lang.Object invoke(" (apply str (interpose ", " (repeat n "java.lang.Object"))) ")") "clojure.lang.IFn"])
(let [x (Fun.)]
  (check [0 (lacks-invoke 1) [1 2] (lacks-invoke 3) (lacks-invoke 6) (lacks-invoke 1)]
         [(x) (result (x 1)) (x 1 2) (result (x 1 2 3)) (result (x 1 2 3 4 5 6)) (result (doall (map x [1])))]))
(check (lacks-invoke 1) (let [x (No-fun.)] (result (x 1))))

; IReduce and IKVReduce
(deftype Reduce-one [] clojure.lang.IReduce (reduce [_ f] :one))
(deftype Reduce-two [] clojure.lang.IReduce (reduce [_ f i] [:two i]))
(deftype Keys [] clojure.lang.IKVReduce)
(check [:one [:lacks "abstract java.lang.Object reduce(clojure.lang.IFn, java.lang.Object)" "clojure.lang.IReduceInit"]]
       [(reduce + (Reduce-one.)) (result (reduce + 1 (Reduce-one.)))])
(check [[:lacks "abstract java.lang.Object reduce(clojure.lang.IFn)" "clojure.lang.IReduce"] [:two 1]]
       [(result (reduce + (Reduce-two.))) (reduce + 1 (Reduce-two.))])
(check [:lacks "abstract java.lang.Object kvreduce(clojure.lang.IFn, java.lang.Object)" "clojure.lang.IKVReduce"] (result (reduce-kv + 0 (Keys.))))

; Protocols. A function that extends one is not a method of a class.
(defprotocol Sized (size-of [x] [x y] [x y z]))
(deftype Small [] Sized (size-of [x] :one))
(defrecord Row [] Sized (size-of [x] :one) (size-of [x y z] :three))
(extend-protocol Sized Long (size-of [x] :long))
(defn lacks-size [n] [:lacks (str "abstract java.lang.Object size_of(" (apply str (interpose ", " (repeat n "java.lang.Object"))) ")") "arities.Sized"])
(let [x (Small.)] (check [:one (lacks-size 1) (lacks-size 2)] [(size-of x) (result (size-of x 1)) (result (size-of x 1 2))]))
(let [x (Row.)] (check [:one (lacks-size 1) :three] [(size-of x) (result (size-of x 1)) (size-of x 1 2)]))
(let [x (reify Sized (size-of [_] :one))] (check [:one (lacks-size 1)] [(size-of x) (result (size-of x 1))]))
(check "clojure.lang.ArityException" (first (result (size-of 1 2))))
(check "clojure.lang.ArityException" (first (result ((fn [x] x) (Small.) 1))))
(println "Arities OK")
