;; Compare direct reductions with explicit realizations. Exercise both
;; numeric guards and the ordinary paths with effects or dynamic Vars.
(def bias 5)
(defn sum-odd [n]
  (reduce (fn [a x] (+ a (* x x))) 9
          (map (fn [x] (+ x bias)) (filter odd? (map inc (range n))))))
(defn collected [n]
  (into [] (mapcat (fn [x] [x (inc x)]) (filter even? (range n)))))
(defn listed [n]
  (into [] (mapcat (fn [x] (list x (- x))) (range n))))
(defn generated [n initial]
  (reduce + 0 (take n (iterate (fn [x] (+ x 3)) initial))))
(doseq [n [-1 0 1 2 31 32 33 333]]
  (assert (= (reduce + 9 (for [i (range n) :when (even? i)
                               :let [x (+ i 6)]] (* x x))) (sum-odd n)))
  (assert (= (vec (range (if (odd? n) (inc n) n))) (collected n)))
  (assert (= (vec (interleave (range n) (map - (range n)))) (listed n)))
  (assert (= (reduce + 0 (range 2 (+ 2 (* n 3)) 3)) (generated n 2))))
(assert (= 9 (with-redefs [filter (fn [_ _] nil)] (sum-odd 18))))
(assert (= 13 (with-redefs [bias 1] (sum-odd 2))))
(assert (= 9 (with-redefs [inc (fn [_] -2)] (sum-odd 10))))
(assert (= [99] (with-redefs [mapcat (fn [_ _] [99])] (listed 9))))
(assert (= [1 2] (with-redefs [list (fn [x _] [(inc x)])] (listed 2))))
(assert (= 7 (with-redefs [iterate (fn [_ _] [7])] (generated 20 8))))
(assert (= 3.5 (generated 1 3.5)))
(assert (= 9223372036854775807 (generated 1 9223372036854775807)))
(assert (= 4611686018427387904 (generated 1 4611686018427387904)))
(assert (= :overflow (try (generated 2 4611686018427387903)
                          (catch ArithmeticException _ :overflow))))
(let [calls (atom 0)]
  (assert (= 12 (reduce + 0 (map (fn [x] (swap! calls inc) (* x 2)) (range 4)))))
  (assert (= 4 @calls)))

(def scale 3)
(def pipeline (comp (map inc) (filter odd?) (map (fn [x] (* scale x)))))
(defn sum-pipeline [n]
  (transduce pipeline (fn ([a] a) ([a x] (+ a x))) 1 (range n)))
(defn take-pipeline [n]
  (into [] (comp pipeline (take (quot n 3))) (range n)))
(defn edu-pipeline [n]
  (reduce + 1 (eduction pipeline (range n))))
(defn inline-pipeline [n]
  (transduce (comp (filter odd?) (take 2)) + 1 (range n)))
(defn to-vec [n i]
  (vec (map inc (take n (iterate inc i)))))
(doseq [n [-1 0 1 2 3 4 11 32 333]]
  (let [xs (for [i (range n) :when (even? i)] (* 3 (inc i)))]
    (assert (= (reduce + 1 xs) (sum-pipeline n) (edu-pipeline n)))
    (assert (= (vec (take (quot n 3) xs)) (take-pipeline n)))
    (assert (= (reduce + 1 (take 2 (filter odd? (range n)))) (inline-pipeline n)))
    (assert (= (vec (range 8 (+ n 8))) (to-vec n 7)))))
(assert (= [0 1 2] (with-redefs [pipeline (map identity)] (take-pipeline 9))))
(assert (= 28 (with-redefs [inc (fn [_] 9)] (sum-pipeline 6))))
(assert (= 19 (with-redefs [scale 2] (sum-pipeline 6))))
(assert (= 70 (with-redefs [transduce (fn [& _] 70)] (sum-pipeline 6))))
(assert (= 4 (with-redefs [eduction (fn [_ _] [3])] (edu-pipeline 9))))
(assert (= 28 (sum-pipeline 6)))
(let [calls (atom 0)
      result (transduce (map inc) (fn ([a] (swap! calls inc) (inc a)) ([a x] (+ a x))) 0 (range 10))]
  (assert (= 56 result))
  (assert (= 1 @calls)))
(let [calls (atom [])]
  (assert (= [0 1] (into [] (comp (map #(do (swap! calls conj %) %)) (take 2)) (range 40))))
  (assert (= [0 1] @calls)))
(assert (= [1 4] (into [] (comp (take 2) (map inc) (map #(* % %))) (range 10))))
(assert (= [1] (into [] (comp (map inc) (take 1)) (range 5))))
;; This transformer captures the predicate at construction. Restoring
;; the root before the first call must not change its behavior.
(def saved-odd odd?)
(alter-var-root #'odd? (constantly even?))
(def inverted (filter odd?))
(alter-var-root #'odd? (constantly saved-odd))
(defn inverted-result [n] (into [] inverted (range n)))
(assert (= [0 2 4] (inverted-result 6)))
(assert (= [0 2 4] (with-redefs [odd? nil] (inverted-result 6))))
(assert (= 1 (transduce (comp (map inc) (take 0)) + 1 (range 10))))
(assert (= [] (into [] (comp (map inc) (take -1)) (range 10))))
(defn chunked-take [n]
  (transduce (take 1) + 0 (map (fn [x] (quot 12 (- 4 x))) (range n))))
(assert (= 3 (chunked-take 4)))
(assert (= :overflow (try (chunked-take 10) (catch ArithmeticException _ :overflow))))
(assert (= [3] (into [] (comp (map (fn [x] (quot 12 (- 4 x)))) (take 1)) (range 10))))
(assert (= :overflow
           (try (into [] (take 1) (filter (fn [x] (pos? (quot 12 (- 4 x)))) (range 16)))
                (catch ArithmeticException _ :overflow))))
(println "Fusion OK")
