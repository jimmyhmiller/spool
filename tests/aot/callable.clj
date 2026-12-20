;; Calling and dereferencing instances of classes, whose methods are
;; remembered for each class, and protocol functions that see many classes.
(import '[clojure.lang IDeref IFn IPersistentMap IPersistentVector IPersistentSet])
(defn failure [f] (try (f) (catch Throwable e (.getName (class e)))))
(defn check [what expected actual] (when-not (= expected actual) (println "FAILED" what expected actual) (System/exit 1)))
(defn call ([f] (f)) ([f x] (f x)) ([f x y] (f x y)) ([f a b c d] (f a b c d)))
(defn value [x] (deref x))

(deftype Adder [n] IFn (invoke [_] n) (invoke [_ x] (+ n x)) (invoke [_ x y] (+ n x y)) (invoke [_ a b c d] [n a b c d]))
(defrecord Getter [k] IFn (invoke [_ m] (get m k)))
(deftype Box [v] IDeref (deref [_] v))
(defrecord Holder [v] IDeref (deref [_] [:held v]))
(deftype Plain [v])
(defrecord Row [v])
;; A method of that name does not make a reference
(definterface Lookalike (deref []))
(deftype Fake [v] Lookalike (deref [_] v))
(dotimes [_ 3]
  (check "deftype" [1 3 6 [1 2 3 4 5]] [(call (Adder. 1)) (call (Adder. 1) 2) (call (Adder. 1) 2 3) (call (Adder. 1) 2 3 4 5)])
  (check "record" 5 (call (->Getter :a) {:a 5}))
  (check "deref" [1 [:held 2]] [(value (Box. 1)) (value (->Holder 2))])
  (check "not callable" ["java.lang.ClassCastException" "java.lang.ClassCastException"] [(failure #(call (Plain. 1) 1)) (failure #(call (->Row 1) 1))])
  (check "not a reference" (repeat 3 "java.lang.ClassCastException") [(failure #(value (Plain. 1))) (failure #(value (->Row 1))) (failure #(value (Fake. 1)))])
  (check "reify" [[0 7] [1 7] [2 7]] (mapv (fn [i] (let [r (reify IFn (invoke [_ x] [i x]) IDeref (deref [_] i))] (check "reify deref" i (value r)) (call r 7))) (range 3)))
  (check "timeout" "java.lang.ClassCastException" (failure #(deref (Box. 1) 10 :late))))
;; Old instances keep the methods of their class, new ones have the new ones
(def old-adder (Adder. 1)) (def old-box (Box. 1)) (def old-plain (Plain. 1))
(deftype Adder [n] IFn (invoke [_ x] [:new n x]))
(deftype Box [v] IDeref (deref [_] [:new v]))
(deftype Plain [v] IFn (invoke [_ x] [:now v x]))
(dotimes [_ 2]
  (check "old" [3 1 "java.lang.ClassCastException"] [(call old-adder 2) (value old-box) (failure #(call old-plain 1))])
  (check "new" [[:new 1 2] [:new 1] [:now 1 2]] [(call (Adder. 1) 2) (value (Box. 1)) (call (Plain. 1) 2)]))

;; More classes than a protocol function remembers at once
(defprotocol Shape (area [x]) (title [x k]))
(defmacro shapes [n] `(do ~@(for [i (range n) :let [t (symbol (str "S" i))]] `(deftype ~t [] Shape (~'area [_#] ~i) (~'title [_# k#] [k# ~i])))
                          (defn ~'all [] [~@(for [i (range n)] `(new ~(symbol (str "S" i))))])))
(shapes 80)
(dotimes [_ 3] (check "many classes" [(range 80) (map vector (repeat :t) (range 80))] [(map area (all)) (map #(title % :t) (all))]))
(defn pairs [a b] (dotimes [_ 5] (check "two classes" [(area a) (area b) (area a)] (mapv area [a b a]))))
(doseq [a (take 12 (all)) b (take 12 (all))] (pairs a b))
(let [mine (mapv (fn [i] (reify Shape (area [_] [:reify i]) (title [_ k] k))) (range 5))]
  (dotimes [_ 3] (check "reify among classes" (concat (range 80) (map #(vector :reify %) (range 5))) (map area (into (all) mine)))))
(extend-type java.util.Date Shape (area [_] :date) (title [_ k] k))
(check "extended later" [:date 3] [(area (java.util.Date.)) (area (nth (all) 3))])

;; The methods of collections by their Java names
(deftype Own [log] IPersistentSet (cons [_ x] [:own x]) (disjoin [this x] this) (contains [_ x] true) (get [_ x] x) (count [_] 0) (empty [this] this) (seq [_] nil) (equiv [_ x] false))
(deftype Entry [key val])
(defn add [^clojure.lang.IPersistentCollection c x] (.cons c x))
(defn add-any [c x] (.cons c x))
(dotimes [_ 3]
  (check "cons" [[1 2] {:a 1 :b 2} {:a 1 :b 2} #{1 2} '(2 1) [:own 2]]
    [(add [1] 2) (add {:a 1} [:b 2]) (add {:a 1} {:b 2}) (add #{1} 2) (add '(1) 2) (add (Own. nil) 2)])
  (check "cons by reflection" [[1 2] #{1 2} [:own 2]] [(add-any [1] 2) (add-any #{1} 2) (add-any (Own. nil) 2)])
  (check "cons of a bad entry" "java.lang.IllegalArgumentException" (failure #(add {:a 1} [1 2 3])))
  (check "without" [{:b 2} {} {:m 1}]
    [(.without ^IPersistentMap (hash-map :a 1 :b 2) :a) (.without ^IPersistentMap {} :a) (meta (.without ^IPersistentMap (with-meta {:a 1} {:m 1}) :a))])
  (check "entries" [:k :v 1 2] [(.key ^clojure.lang.MapEntry (first {:k :v})) (.val ^clojure.lang.MapEntry (first {:k :v})) (.key ^Entry (Entry. 1 2)) (.val ^Entry (Entry. 1 2))]))
(println "Callable OK")
