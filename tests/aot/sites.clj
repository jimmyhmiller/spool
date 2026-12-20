;; Operations with an inline or direct form at the call site: keyword lookup
;; in records, volatiles, Reduced values and arithmetic on other numbers.
(defrecord Wide [a b c])
(defrecord Narrow [b])
(defrecord Empty [])
(defn fields [m] [(:a m) (:b m :none) (:zz m) (:zz m 5) (get m :b) (get m :zz 7)])
(defn both [{:keys [a b] :or {b 3}}] [a b])
(let [wide (->Wide 1 2 3) other (assoc wide :zz 9)]
  ;; Each order of classes trains the sites differently only once, so the
  ;; same sites see all of them.
  (dotimes [_ 3]
    (assert (= [1 2 nil 5 2 7] (fields wide)))
    (assert (= [nil 4 nil 5 4 7] (fields (->Narrow 4))))
    (assert (= [nil nil nil 5 nil 7] (fields (->Narrow nil))))
    (assert (= [1 2 9 9 2 9] (fields other)))
    (assert (= [nil :none nil 5 nil 7] (fields (->Empty)) (fields nil) (fields 3) (fields "x") (fields [1])))
    (assert (= [1 :none nil 5 nil 7] (fields {:a 1})))
    (assert (= [:a :b nil 5 :b 7] (fields #{:a :b})))
    (assert (= [1 2] (both wide)))
    (assert (= [nil 4] (both (->Narrow 4))))
    (assert (= [nil 3] (both (->Empty))))))
(defn other-get [m] (get m :b))
(assert (= :changed (with-redefs [get (fn [_ _] :changed)] (other-get (->Narrow 1)))))
(assert (= 1 (other-get (->Narrow 1))))

(defn message [f & args]
  (try (apply f args) (catch Throwable e (class e))))
(defn put [v x] (vreset! v x))
(defn bump [v] (vswap! v + 1.5))
(let [v (volatile! 1)]
  (assert (= [:x :x] [(put v :x) @v]))
  (assert (= [2 3.5 3.5] [(put v 2) (bump v) @v]))
  (assert (nil? (put v nil)))
  (assert (nil? @v))
  (assert (= ClassCastException (message put (atom 1) 2)))
  (assert (= [:hook nil] [(with-redefs [vreset! (fn [_ _] :hook)] (put v 4)) @v])))
(defn kinds [x] [(reduced? x) (unreduced x)])
(assert (= [[true 4] [false 4] [false nil] [false [1]]] (map kinds [(reduced 4) 4 nil [1]])))
(assert (= [:r :u] (with-redefs [reduced? (fn [_] :r) unreduced (fn [_] :u)] (kinds 1))))

(defn results [a b]
  [(+ a b) (- a b) (* a b) (inc a) (dec a) (max a b) (min a b) (< a b) (<= a b) (> a b) (>= a b) (== a b)])
(assert (= [4.0 -1.0 3.75 2.5 0.5 2.5 1.5 true true false false false] (results 1.5 2.5)))
(assert (= [4.5 0.5 5.0 3.5 1.5 2.5 2 false false true true false] (results 2.5 2)))
(assert (= [5/6 1/6 1/6 3/2 -1/2 1/2 1/3 false false true true false] (results 1/2 1/3)))
(assert (= [3N -1N 2N 2N 0N 2 1N true true false false false] (results 1N 2)))
(assert (= [4.0M 1.0M 3.75M 3.5M 1.5M 2.5M 1.5M false false true true false] (results 2.5M 1.5M)))
(let [big Long/MAX_VALUE]
  (assert (= ArithmeticException (message (fn [x] (inc x)) big) (message (fn [x y] (+ x y)) big 1)
             (message (fn [x y] (- x y)) Long/MIN_VALUE 1) (message (fn [x y] (* x y)) big 2)))
  (assert (= [9223372036854775808N 9223372036854775808N 18446744073709551614N]
             ((fn [x] [(inc' x) (+' x 1) (*' x 2)]) big)))
  (assert (= [Long/MIN_VALUE Long/MIN_VALUE -2] ((fn [x] [(unchecked-inc x) (unchecked-add x 1) (unchecked-multiply x 2)]) big)))
  (assert (= [big (dec big) (dec big) true false] ((fn [x y] [(max x y) (min x y) (- (inc y) 1) (> x y) (== x y)]) big (dec big))))
  (assert (= [big 1 0] ((fn [x y] [(quot x 1) (quot x y) (rem x x)]) big (dec big)))))
(doseq [f [#(+ % 1) #(- 1 %) #(* % 2) #(inc %) #(< % 1) #(>= 1 %) #(max % 1) #(quot % 2)]]
  (assert (= NullPointerException (message f nil)))
  (assert (= ClassCastException (message f :k))))
(let [nan Double/NaN]
  (assert (= [false false false false false] ((fn [a b] [(< a b) (<= a b) (> a b) (>= a b) (== a b)]) nan nan))))
(assert (= "-0.0" (str ((fn [x] (- x)) 0.0)) (str ((fn [x y] (* x y)) -1.0 0.0))))
(assert (= [:sum 2.5] [(with-redefs [+ (fn [_ _] :sum)] ((fn [a b] (+ a b)) 1.0 1.5)) ((fn [a b] (+ a b)) 1.0 1.5)]))
;; One call site for more classes than its table of methods starts with.
(defprotocol Shape (area [x k]) (label [x]))
(defmacro many-types [n]
  `[~@(for [i (range n)]
        (let [t (gensym "Shape")] `(do (deftype ~t [v#] Shape (area [_# k#] (+ k# ~i)) (label [_#] v#)) (~(symbol (str "->" t)) ~i))))])
(defmacro many-forms [n]
  `[~@(for [i (range n)]
        (if (even? i)
          `(let [v# ~i] (reify Shape (area [_# k#] (+ k# v#)) (label [_#] ~i)))
          `(reify Object (toString [_#] "s") Shape (label [_#] ~i) (area [this# k#] (+ k# (label this#))))))])
(defn areas [xs k] (mapv (fn [x] (area x k)) xs))
(let [shapes (into (many-types 150) (many-forms 150)) want (fn [k] (mapv + (repeat k) (concat (range 150) (range 150))))]
  (dotimes [k 4] (assert (= (want k) (areas shapes k))))
  (assert (= (want 0) (mapv label shapes)))
  (assert (= IllegalArgumentException (message areas ["text"] 1)))
  (extend-protocol Shape String (area [x k] (+ k (count x))) (label [x] x))
  (assert (= [5] (areas ["text"] 1)))
  (assert (= (want 7) (areas shapes 7)))
  (extend-protocol Shape String (area [x k] :other) (label [x] x))
  (assert (= (conj (want 2) :other) (areas (conj shapes "text") 2)))
  (assert (= (want 9) (apply concat (pmap (fn [part] (areas part 9)) (partition-all 25 shapes))))))
(deftype Held [x] clojure.lang.IDeref (deref [_] x))
(definterface Other (deref []))
(deftype Unheld [x] Other (deref [_] x))
(assert (= [3 4 ClassCastException] [@(Held. 3) @(reify clojure.lang.IDeref (deref [_] 4)) (message deref (Unheld. 3))]))
;; Sites of a protocol function which see objects of one reify form, of
;; several, and the same form after a change of the protocol.
(defprotocol Node (value [n env]) (other [n]))
(defn leaf [x] (reify Node (value [_ env] (+ x env)) (other [_] x)))
(defn both [a b] (reify Node (value [_ env] (+ (value a env) (value b env))) (other [this] (value this 0)) Object (toString [_] "both")))
(defn half [x] (reify Object (toString [_] (str x)) Node (value [_ env] x)))
(deftype Plain [x] Node (value [_ env] (* x env)) (other [_] :plain))
(defn at-site [n env] (value n env))
(defn tree [n] (if (zero? n) (leaf 1) (both (tree (dec n)) (tree (dec n)))))
(dotimes [i 50] (assert (= (+ i 3) (at-site (leaf i) 3))))
(assert (= [(* 16 6) 16] [(at-site (tree 4) 5) (other (tree 4))]))
(let [nodes [(leaf 1) (both (leaf 1) (leaf 2)) (half 9) (Plain. 4)]]
  (dotimes [i 40] (assert (= [(+ 1 i) (+ 3 i i) 9 (* 4 i)] (mapv #(at-site % i) nodes))))
  (assert (= IllegalArgumentException (message at-site {} 1) (message at-site (reify Object (toString [_] "")) 1)))
  (extend-protocol Node clojure.lang.IDeref (value [n env] [@n env]) (other [n] @n))
  (let [held (fn [x] (reify clojure.lang.IDeref (deref [_] x)))]
    (dotimes [i 40] (assert (= [i :e] (at-site (held i) :e)))))
  (assert (= 8 (at-site (leaf 1) 7)))
  (assert (= :hook (with-redefs [value (fn [n env] :hook)] (at-site {} 7))))
  (assert (= (repeat 8 (* 16 6)) (doall (pmap (fn [_] (last (repeatedly 2000 #(at-site (tree 4) 5)))) (range 8))))))
;; A class test whose type the program computes, and one that changes it.
(def Kind java.util.Map)
(defn kind? [x] (instance? Kind x))
(defn of? [c x] (instance? c x))
(dotimes [_ 3] (assert (= [true false false false] (map kind? [{} [] nil (leaf 1)]))))
(alter-var-root #'Kind (constantly java.util.List))
(assert (= [false true false false] (map kind? [{} [] nil (leaf 1)])))
(dotimes [_ 60]
  (assert (= [true false true false false true true] (map of? [String Long Long Plain Plain Plain Object] ["a" "a" 1 1 (leaf 1) (Plain. 1) (leaf 1)]))))
(println "Sites OK")
