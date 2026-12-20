; map over two collections is a native lazy sequence. It has to take as many
; items, in the same order, as the one of Clojure.
(defn check [label expected actual]
  (when-not (= expected actual)
    (throw (AssertionError. (str label ": expected " (pr-str expected) ", got " (pr-str actual))))))
(defn cells [log n tag] (lazy-seq (when (pos? n) (swap! log conj [tag n]) (cons n (cells log (dec n) tag)))))
(check "results" '([1 :a] [2 :b]) (map vector [1 2 3] [:a :b]))
(check "kinds" '(([1 \a] [2 \b]) () () () ([0 [:k 1]]) (11 22))
       [(map vector '(1 2 3) "ab") (map vector nil [1]) (map vector [1] nil) (map vector [] {}) (map vector (range) {:k 1}) (map + (sorted-set 1 2) (into-array [10 20]))])
(check "a lazy seq" [clojure.lang.LazySeq false true] (let [s (map vector [1] [2])] [(class s) (realized? s) (do (first s) (realized? s))]))
(check "order" [[:f 2 1] [[:a 2] [:b 1] [:a 1]]]
       (let [log (atom []) calls (atom nil) s (map (fn [x y] (reset! calls [:f x y]) [x y]) (cells log 2 :a) (cells log 1 :b))]
         (check "nothing yet" [] @log) (first s) (check "one item" [[:a 2] [:b 1]] @log)
         (dorun s) [@calls @log]))
(check "one item at a time" 1 (let [n (atom 0)] (first (map (fn [x y] (swap! n inc) x) (vec (range 100)) (vec (range 100)))) @n))
(check "an error" :thrown (try (first (map (fn [x y] (throw (IllegalStateException. "no"))) [1] [5])) (catch IllegalStateException e :thrown)))
(check "not a collection" IllegalArgumentException (try (dorun (map vector [1] 5)) (catch IllegalArgumentException e (class e))))
(check "more collections" '([1 2 3] [4 5 6]) (map vector [1 4] [2 5] [3 6]))
(check "applied" '([1 3] [2 4]) (apply map vector [[1 2] [3 4]]))
(check "a long one" 100000 (count (map + (range 100000) (iterate inc 1))))
(check "nested" 3000 (reduce + (nth (iterate #(map + % (repeat 1)) (repeat 3 0)) 1000)))
(check "transducers" [[5 7]] [(into [] (map +) [5 7])])
(check "meta of a function" [3] (map (with-meta (fn [a b] (+ a b)) {:x 1}) [1] [2]))
; The sequences of small maps and sets refer to the pairs of the map.
(let [m (array-map :a 1 :b 2 :c 3) s (seq m) ks (keys m) held (doall (for [i (range 200)] (rest (seq (array-map i (str i) [i] i)))))]
  (check "entries" [[:a 1] [:b 2] [:c 3] nil] [(first s) (second s) (nth s 2) (next (nnext s))])
  (check "keys and values" ['(:a :b :c) '(2 3) 3 2 1] [ks (rest (vals m)) (count s) (count (rest ks)) (count (nnext ks))])
  (check "sets and nothing" [#{1 2} nil nil] [(set (seq #{1 2})) (seq {}) (next (seq {1 2}))])
  (check "reductions" [6 6 [:a :b :c]] [(reduce + (vals m)) (transduce (map val) + s) (reduce conj [] ks)])
  (check "equality and hash" [true true] [(= s [[:a 1] [:b 2] [:c 3]]) (= (hash s) (hash (list [:a 1] [:b 2] [:c 3])))])
  (check "interleaved" '(:a 1 :b 2 :c 3) (interleave ks (vals m)))
  (dotimes [_ 40] (reduce (fn [v i] (conj v [i i])) [] (range 20000)))
  (check "after collections" (for [i (range 200)] [[[i] i]]) held))
(println "Zip OK")
