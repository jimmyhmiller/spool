; Nested calls of assoc, which are made at once, and members of maps.
(defn check [what expected actual] (when-not (= expected actual) (throw (ex-info (str what) {:expected expected :actual actual}))))
(defrecord One [a]) (defrecord Two [a b]) (defrecord Five [a b c d e])
(def calls (atom []))
(deftype Own [log] clojure.lang.Associative
  (assoc [_ k v] (swap! calls conj [k v]) (Own. (conj log [k v])))
  (containsKey [_ k] false) (entryAt [_ k] nil))
(defn three [m a b c] (-> m (assoc :a a) (assoc :b b) (assoc :z c)))
(defn same [m a b] (-> m (assoc :a a) (assoc :a b)))
(defn note [x] (swap! calls conj x) x)
(defn order [m] (-> m (assoc :a (note 1)) (assoc :b (note 2))))
(defn at [m i x] (-> m (assoc i x) (assoc 0 x)))
(defn with-fn [m f] (-> m (assoc :f f) (assoc :g 1)))
(dotimes [_ 3]
  (let [r (with-meta (->Five 1 2 3 4 5) {:m 1}) s (three r 10 20 30)]
    (check "five" [10 20 3 4 5 30 {:m 1} Five] [(:a s) (:b s) (:c s) (:d s) (:e s) (:z s) (meta s) (class s)])
    (check "untouched" [1 2 nil] [(:a r) (:b r) (:z r)])
    (check "kept" [30 7] [(:z (assoc s :y 7)) (:y (assoc s :y 7))]))
  (check "two" (assoc (->Two 7 8) :z 9) (three (->Two 1 2) 7 8 9))
  (check "one" {:a 7 :b 8 :z 9} (into {} (three (->One 1) 7 8 9)))
  (check "extended twice" {:a 4 :b 5 :z 6} (into {} (three (three (->One 1) 1 2 3) 4 5 6)))
  (check "nil" {:a 1 :b 2 :z 3} (three nil 1 2 3))
  (check "flat" {:a 1 :b 2 :z 3 :q 0} (three {:q 0 :a 0} 1 2 3))
  (check "order of keys" [:q :a :b :z] (keys (three (array-map :q 0) 1 2 3)))
  (check "grows" 43 (count (three (zipmap (range 40) (range)) 1 2 3)))
  (check "sorted" [:a :b :q :z] (keys (three (sorted-map :q 1) 1 2 3)))
  (check "same key" [2 2 {:a 2}] [(:a (same (->Two 0 0) 1 2)) (:a (same {} 1 2)) (same nil 1 2)])
  (check "vector" [:x 1 :x] (at [0 1 2] 2 :x))
  (reset! calls [])
  (check "own" [[:a 1] [:b 2] [:z 3]] (.-log ^Own (three (->Own []) 1 2 3)))
  (check "own calls" [[:a 1] [:b 2] [:z 3]] @calls)
  (reset! calls []) (order {}) (check "order" [1 2] @calls)
  ; The first assoc fails before the second value is made.
  (reset! calls [])
  (check "not associative" :cce (try (order 5) (catch ClassCastException e :cce)))
  (check "until then" [1] @calls)
  (check "bounds" :out (try (at [] 5 :x) (catch IndexOutOfBoundsException e :out))))
(check "rebound" [[:a 1] [:b 2] [:z 3]]
       (with-redefs [assoc (fn [m k v] (conj (or m []) [k v]))] (three nil 1 2 3)))
(check "again" {:a 1 :b 2 :z 3} (three nil 1 2 3))
; Another value for a key that a small map has.
(defn put [m k v] (assoc m k v))
(dotimes [n 9]
  (let [ks (mapv #(keyword (str "k" %)) (range n)) m (with-meta (apply array-map (interleave ks (range))) {:n n})]
    (doseq [k ks]
      (let [r (put m k :new)]
        (check "replaced" [:new n ks {:n n}] [(get r k) (count r) (vec (keys r)) (meta r)])
        (check "others" (dissoc m k) (dissoc r k))
        (check "source" (range n) (vals m))
        (check "same" true (identical? m (put m k (get m k))))))
    (check "added" [(inc n) :new] (let [r (put m :other :new)] [(count r) (:other r)]))))
(check "text key" {"a" 2 :a 1} (put {"a" 1 :a 1} "a" 2))
; Members of maps that keep changing their shape.
(defn part [m] (.part m))
(defn dashed [m] (.-part m))
(let [f (fn [m] [:called (:n m)])
      ms [{:part 1} {:x 0 :part 2} {:part nil :y 1} {:x 0 :y 0 :part false} (into {:part 5} (map (fn [i] [i i]) (range 40))) (sorted-map :part 6) {:part 1}]]
  (dotimes [_ 3]
    (check "parts" [1 2 nil false 5 6 1] (mapv part ms))
    (check "dashed" [1 2 nil false 5 6 1] (mapv dashed ms))
    (check "method" [:called 4] (part {:part f :n 4}))
    (check "function" f (dashed {:part f :n 4}))
    (check "builtin" "{:part 1}" (str (assoc {} :part (part {:part 1}))))
    (check "missing" :none (try (part {:other 1}) (catch IllegalArgumentException e :none)))))
(println "Assocs OK")
