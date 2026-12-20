;; Loops over the result of a direct call of map, filter, keep or remove. The
;; functions have to run in the order in which a lazy sequence runs them.
(ns streams-of-calls)
(def log (atom []))
(defn note [tag x] (swap! log conj [tag x]) x)
(defn logged [f] (reset! log []) (let [r (try (f) (catch Exception e [(class e) (.getMessage e)]))] [r @log]))
(defn same [a b] (assert (= a b) (str (pr-str a) " is not " (pr-str b))))

; One item after the other, and a chunk at once.
(defn over [xs] (logged #(reduce (fn [a x] (note :r x) (+ a x)) 0 (map (fn [x] (note :m x) (inc x)) xs))))
(same [5 [[:m 1] [:r 2] [:m 2] [:r 3]]] (over (list 1 2)))
(same [5 [[:m 1] [:m 2] [:r 2] [:r 3]]] (over [1 2]))
(same [3 [[:m 0] [:m 1] [:r 1] [:r 2]]] (over (range 2)))
(same [5 [[:m 1] [:r 2] [:m 2] [:r 3]]] (over (sorted-set 1 2)))
(same [5 [[:m 1] [:r 2] [:m 2] [:r 3]]] (over (long-array [1 2])))
(same 5 (first (over (java.util.ArrayList. [1 2]))))
(same [0 []] (over nil)) (same [0 []] (over []))
(same (reduce + (range 1 101)) (first (over (vec (range 100)))))
(let [[r calls] (over (vec (range 40)))] (same [820 80] [r (count calls)]) (same [[:m 31] [:r 1]] (subvec calls 31 33)))

; Two collections have no chunks.
(defn both [xs ys] (logged #(reduce (fn [a x] (note :r x) (conj a x)) [] (map (fn [x y] (note :m x) [x y]) xs ys))))
(same [[[1 3] [2 4]] [[:m 1] [:r [1 3]] [:m 2] [:r [2 4]]]] (both [1 2 5] [3 4]))
(same [[[1 3] [2 4]] [[:m 1] [:r [1 3]] [:m 2] [:r [2 4]]]] (both (list 1 2) (range 3 9)))
(defn zipped [xs ys] (reduce (fn [m [k v]] (assoc m k v)) {} (map vector xs ys)))
(same {:a 1 :b 2} (zipped [:a :b] [1 2 3])) (same {} (zipped nil [1])) (same {} (zipped [1] ()))
(same (zipmap (range 100) (range 100 200)) (zipped (range 100) (vec (range 100 200))))
(same (zipmap (range 70) (map str (range 70))) (zipped (set (range 70)) (map str (set (range 70)))))
(same [\a \b] (reduce (fn [a [x _]] (conj a x)) [] (map vector "ab" (iterate inc 0))))

; A lazy input is not asked for more than what is needed.
(defn source-of [n] (lazy-seq (note :s n) (cons n (source-of (inc n)))))
(same [1 [[:s 0] [:s 1]]] (logged #(reduce (fn [a x] (if (= x 1) (reduced x) x)) nil (map identity (source-of 0)))))
(same [[1 11] [[:s 0] [:s 10] [:s 1] [:s 11]]]
      (logged #(reduce (fn [a x] (if (= x [1 11]) (reduced x) x)) nil (map vector (source-of 0) (source-of 10)))))

; The others, and calls within calls.
(defn chosen [xs] (logged #(reduce (fn [a x] (note :r x) (conj a x)) [] (filter (fn [x] (note :f x) (odd? x)) xs))))
(same [[1 3] [[:f 1] [:r 1] [:f 2] [:f 3] [:r 3]]] (chosen (list 1 2 3)))
(same [[1 3] [[:f 1] [:f 2] [:f 3] [:r 1] [:r 3]]] (chosen [1 2 3]))
(same [[] [[:f 2] [:f 4]]] (chosen [2 4]))
(same [0 2 4] (mapv identity (remove odd? (range 6))))
(same [false 2] (mapv identity (keep #(case (int %) 0 false 1 nil 2 2) (range 3))))
(same [[4 16] [[:f 1] [:f 2] [:f 3] [:f 4] [:m 2] [:m 4] [:r 4] [:r 16]]]
      (logged #(reduce (fn [a x] (note :r x) (conj a x)) [] (map (fn [x] (note :m x) (* x x)) (filter (fn [x] (note :f x) (even? x)) [1 2 3 4])))))
(same [[4 16] [[:f 1] [:f 2] [:m 2] [:r 4] [:f 3] [:f 4] [:m 4] [:r 16]]]
      (logged #(reduce (fn [a x] (note :r x) (conj a x)) [] (map (fn [x] (note :m x) (* x x)) (filter (fn [x] (note :f x) (even? x)) (list 1 2 3 4))))))
(same (filterv even? (map inc (filter #(< % 500) (range 1000)))) (filterv even? (mapv inc (range 500))))
(same 23 (transduce (map inc) (fn ([] 0) ([a] a) ([a x] (+ a x))) (map #(* 2 %) (remove neg? [-1 1 2 7]))))
(same #{1 2} (into #{} (map inc) (keep identity [0 nil 1])))
(let [seen (atom [])] (run! #(swap! seen conj %) (map inc (map inc (list 1 2)))) (same [3 4] @seen))

; Errors come from where they would, after the effects that precede them.
(same [[ArithmeticException "Divide by zero"] [[:r 1]]]
      (logged #(reduce (fn [a x] (note :r x)) 0 (map (fn [x] (quot 1 x)) (list 1 0 2)))))
(same [[ArithmeticException "Divide by zero"] []]
      (logged #(reduce (fn [a x] (note :r x)) 0 (map (fn [x] (quot 1 x)) [1 0 2]))))
(same IllegalArgumentException (try (reduce (fn [a x] x) 0 (map inc 5)) (catch Exception e (class e))))

; Somebody who changes map gets what that returns, which may be shared.
(let [calls (atom 0) kept (doall (map (fn [x] (swap! calls inc) x) [1 2 3])) sum (fn [] (reduce (fn [a x] (+ a x)) 0 (map inc [5])))]
  (same [6 6] (with-redefs [map (fn [& _] kept)] [(sum) (sum)]))
  (same [3 6] [@calls (sum)]))
; A sequence that has begun goes on as it began, and one that map returned
; before can be what a new map returns.
(let [kept (map inc [1 2 3])] (same 9 (with-redefs [map (fn [& _] kept)] (reduce (fn [a x] (+ a x)) 0 (map dec [5])))))
(same '[(2 3 4) (2 3 4) (2 4 6) (1 3) (1 2) (1 2 3 4) (1 4 2 5 3 6) (1 3) (1 3 4) (3 1)]
      [(let [k (map inc [1 2 3])] (with-redefs [map (fn [a b] 7)] (doall k)))
       (let [k (map inc (list 1 2 3))] (first k) (with-redefs [map (fn [a b] [7])] (doall k)))
       (let [k (map + (list 1 2 3) (list 1 2 3))] (first k) (with-redefs [map (fn [& _] [7])] (doall k)))
       (let [k (filter odd? (list 1 2 3))] (first k) (with-redefs [filter (fn [& _] [7])] (doall k)))
       (let [k (take 2 (list 1 2 3))] (first k) (with-redefs [take (fn [& _] [7])] (doall k)))
       (let [k (concat (list 1 2 3) [4])] (first k) (with-redefs [concat (fn [& _] [7])] (doall k)))
       (let [k (interleave (list 1 2 3) (list 4 5 6))] (first k) (with-redefs [interleave (fn [& _] [7])] (doall k)))
       (let [k (take-while odd? (list 1 3 4))] (first k) (with-redefs [take-while (fn [& _] [7])] (doall k)))
       (let [k (keep identity (list 1 3 4))] (first k) (with-redefs [keep (fn [& _] [7])] (doall k)))
       (let [k (filter odd? (rseq [1 2 3]))] (first k) (with-redefs [filter (fn [& _] [7])] (doall k)))])
(dotimes [_ 3000] (zipped [:a :b] (list 1 2)) (over [1 2]))
(same [5 [[:m 1] [:m 2] [:r 2] [:r 3]]] (over [1 2]))
(println "Streams of calls OK")
