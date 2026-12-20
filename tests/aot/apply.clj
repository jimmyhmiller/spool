;; RestFn.applyTo selects the fixed arity up to two arguments, then
;; passes the rest as a seq. Numeric folds must keep that boundary.
(assert (= 0 (apply + nil)))
(assert (= 1 (apply * [])))
(assert (= -9 (apply - [9])))
(assert (= 9 (apply max 9 [])))
(assert (= 1/3 (apply / [3])))
(assert (= 1/4 (apply / 5 2 [5 2])))
(assert (= 90 (apply - 100 1 2 [3 4])))
(assert (= 90 (apply -' 100 1 [2 3 4])))
(assert (= 24 (apply * 1 2 3 4 [])))
(assert (= 120N (apply *' 2 (range 3 6))))
(assert (= 9223372036854775808N (apply +' 9223372036854775807 (range 2))))
(assert (= :overflow
           (try (apply + 0 9223372036854775807 (range 2))
                (catch ArithmeticException _ :overflow))))
(assert (= :arity (try (apply min []) (catch clojure.lang.ArityException _ :arity))))
(assert (= :arity (try (apply compare (range 3)) (catch clojure.lang.ArityException _ :arity))))
(assert (= 1.25 (apply max 1.25 (range -9 2))))
(assert (= 1.25 (apply min 1.25 (range 8 1 -1))))
(assert (Double/isNaN (apply max 1 ##NaN (range 4))))
(assert (apply == [1 1.0 1N 1/1]))
(assert (false? (apply == 2 2 (range 2 9))))
(assert (false? (apply < 1 2 (range 1 10))))
(assert (false? (apply >= 5 4 3 (range 1 10))))
(assert (apply <= 1 2 3 (range 3 9)))
(assert (apply >= 10 9 (range 9 0 -1)))
(assert (= -15 (with-redefs [+ -] (apply + (range 6)))))
(assert (= :user (with-redefs [max (fn [& _] :user)] (apply #'max (range 6)))))

(doseq [xs [(range 3) (range -17 98 3) (range 59 -8 -6)
            (range -2147483649 -2147483620 4)
            (range -9223372036854775808 9223372036854775807 4611686018427387904)
            (range 9223372036854775807 -9223372036854775808 -4611686018427387904)]]
  (let [ys (vec xs)]
    (doseq [f [min max < > <= >= ==]]
      (assert (= (apply f ys) (apply f xs)))
      (assert (= (apply f 0 ys) (apply f 0 xs)))
      (assert (= (apply f 2 -3 ys) (apply f 2 -3 xs))))
    (doseq [f [min max]]
      (assert (= (reduce f ys) (reduce f xs)))
      (assert (= (reduce f 0 ys) (reduce f 0 xs))))))

;; The bounded arity probe realizes four elements. A failed comparison
;; must not force the fifth. Check exceptions in the probe and the fold.
(defn probe [seen x]
  (lazy-seq
    (when (= x 5) (throw (Exception. "past end")))
    (swap! seen conj x)
    (cons x (probe seen (inc x)))))
(let [seen (atom [])]
  (assert (false? (apply > (probe seen 1))))
  (assert (= [1 2 3 4] @seen)))
(doseq [start [1 3]]
  (assert (= "past end" (try (apply + (probe (atom []) start))
                             (catch Exception e (.getMessage e))))))
;; partial keeps its arguments and takes the rest as they come.
(let [f (fn [& xs] (vec xs)) two (fn [a b] [a b]) seen (atom 0)]
  (assert (= [[1] [1 2] [1 2 3 4] [1 2 3 4 5 6]]
             [((partial f 1)) ((partial f 1) 2) ((partial f 1) 2 3 4) ((partial f 1) 2 3 4 5 6)]))
  (assert (= (concat (range 30) (range 40)) (apply (apply partial f (range 30)) (range 40))))
  (assert (= (range 30) ((apply partial f (range 22)) 22 23 24 25 26 27 28 29)))
  (assert (= [0 1 2 3 4] (take 5 (apply (partial concat) (map list (range))))))
  (assert (= [:a 0 1 2] (take 4 (apply (partial concat [:a]) (map (fn [x] (swap! seen max x) [x]) (iterate inc 0))))))
  (assert (< @seen 40))
  (assert (= 3 ((partial + 1 2))))
  (assert (identical? f (partial f)))
  (assert (= 1 ((partial {:a 1} :a))))
  (assert (= [1 2] (apply (partial two 1) [2])))
  (assert (= :arity (try ((partial two 1) 2 3) (catch clojure.lang.ArityException _ :arity))))
  (assert (= (range 30) (apply f (range 30))))
  (assert (= 25 (count (apply f 1 2 3 (range 22))))))
(let [f (fn [a b c d e g h i j k l m n o p q r s t u & more] [a u (vec more)])]
  (assert (= [0 19 [20 21]] (apply f (range 22))))
  (assert (= [0 19 []] (apply f 0 1 (range 2 20)))))
(println "Apply OK")
