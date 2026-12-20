;; How far lazy operations realize their sources, and what they give for
;; unusual ones. The expected text is the output of Clojure on the JVM.
(ns sequences (:require [clojure.string :as str]))
(defn probe [f] (let [n (atom 0)] [(try (f (fn [x] (swap! n inc) x)) (catch Throwable e [(class e) (ex-message e)])) @n]))
(def v (vec (range 100)))
(defn nums [k] (lazy-seq (cons k (nums (inc k)))))
(def output (with-out-str
(prn :seq-map (probe #(first (sequence (map %) v))) (probe #(first (sequence (map %) (nums 0)))) (probe #(do (sequence (map %) (nums 0)) nil)))
(prn :seq-nth (probe #(nth (sequence (map %) v) 31)) (probe #(nth (sequence (map %) v) 32)) (probe #(first (next (sequence (map %) (nums 0))))))
(prn :seq-filter (probe #(first (sequence (comp (map %) (filter even?)) (nums 0)))) (probe #(first (sequence (comp (map %) (filter (fn [x] (> x 50)))) v))))
(prn :seq-take (probe #(vec (sequence (comp (map %) (take 3)) (nums 0)))) (probe #(vec (sequence (comp (take 3) (map %)) (nums 0)))))
(prn :seq-cat (probe #(first (sequence (comp (map %) (mapcat (fn [x] (range x)))) (nums 0)))) (probe #(count (sequence (comp (map %) cat) [[1 2] [] [3]]))))
(prn :seq-state (sequence (partition-all 3) (range 8)) (sequence (partition-by odd?) [1 1 2 2 3]) (sequence (dedupe) [1 1 2]) (sequence (take 0) [1 2]) (sequence (map inc) nil) (sequence (map inc) ()) (sequence (comp (partition-all 2) (take 1)) [1 2 3 4]))
(prn :seq-multi (sequence (map +) [1 2 3] [10 20 30 40]) (sequence (map vector) [1 2] [3 4] [5 6]) (sequence [1 2]) (sequence nil) (sequence ()))
(prn :seq-type (chunked-seq? (seq (sequence (map inc) v))) (seq? (sequence (map inc) v)) (realized? (sequence (map inc) v)))
(prn :seq-string (sequence (map int) "abc") (sequence (map key) {1 2 3 4}) (sequence (map inc) (into-array [1 2])))
(prn :seq-throw (probe #(vec (sequence (map (fn [x] (% x) (if (= x 2) (throw (ex-info "boom" {})) x))) [0 1 2 3]))))
(prn :edu (reduce + (eduction (map inc) v)) (reduce + 0 (eduction (map inc) (filter even?) v)) (vec (eduction (take 3) (nums 0))) (reduce + (eduction (map inc) [])) (first (eduction (map inc) v)) (into [] (eduction (map inc) [1 2])))
(prn :edu-count (probe #(reduce + (eduction (map %) v))) (probe #(first (eduction (map %) v))))
(prn :concat (probe #(first (concat (map % v) v))) (probe #(nth (concat (map % v) (map % v)) 100)) (probe #(first (concat (map % (nums 0)) v))) (chunked-seq? (seq (concat v v))) (count (concat v v [1])) (reduce + (concat v v [1.5])) (reduce conj [] (concat [1] nil [] '(2) "ab" {3 4} (range 2) (first {5 6}))))
(prn :concat2 (reduce + 0 (next (concat v v))) (reduce + (nthnext v 7)) (reduce + 1/2 (next v)) (reduce (fn [a x] (if (> x 60) (reduced [a x]) (+ a x))) (concat v v)) (reduce + (cons 1 (range 5))) (reduce + (cons 1 v)) (reduce str (next (seq "abcd"))) (reduce + (next (into-array [1 2 3]))) (reduce + (cons 9007199254740993 (cons 4611686018427387900 (list 4000000000000000000)))) (try (reduce + (concat [9223372036854775807] [1])) (catch ArithmeticException e (ex-message e))))
(prn :concat3 (reduce max (concat v v)) (reduce (fn ([] :none) ([a b] [a b])) (concat)) (reduce + (subvec v 10 60)) (reduce + (next (subvec v 10 60))) (reduce + (concat (subvec v 3 50) (rseq v))) (reduce conj [] (next [1 nil 3])) (reduce (fn [a x] (conj a x)) [] (cons 0 (map inc (range 40)))))
(prn :remove (probe #(first (remove (fn [x] (% x) false) v))) (probe #(first (remove (fn [x] (% x) (< x 40)) v))) (probe #(first (remove (fn [x] (% x) false) (nums 0)))) (remove nil? [1 nil false]) (remove #{1 2} [1 2 3]) (into [] (remove odd?) (range 5)) (remove :a [{:a 1} {}]))
(prn :complement ((complement empty?) [1]) ((complement <) 1 2) ((complement <) 1 2 3 4) ((complement (fn [] nil))) (apply (complement <) [3 2 1]) (apply (complement (fn [& xs] (first xs))) (range)) (try ((complement even?)) (catch clojure.lang.ArityException e :arity)) (fn? (complement even?)) (ifn? (complement even?)) (map (complement even?) [1 2]) ((complement (complement nil?)) nil) ((complement {:a 1}) :a))
(prn :keep (probe #(first (keep % v))) (probe #(first (keep (fn [x] (% x) (when (> x 40) x)) v))) (probe #(first (keep % (nums 0)))) (keep identity [1 nil false 2]) (keep #(if (odd? %) (* % %)) (list 1 2 3 4)) (into [] (keep {1 :a 2 nil 3 false}) [1 2 3 4]) (keep identity nil) (chunked-seq? (seq (keep identity v))) (reduce + (keep identity (range 100))))
(prn :keep-throw (probe #(vec (keep (fn [x] (% x) (if (= x 3) (throw (ex-info "k" {})) x)) (range 10)))))))
(def expected ":seq-map [0 33] [0 33] [nil 1]
:seq-nth [31 33] [32 65] [1 33]
:seq-filter [0 65] [51 84]
:seq-take [[0 1 2] 3] [[0 1 2] 3]
:seq-cat [0 9] [3 3]
:seq-state ([0 1 2] [3 4 5] [6 7]) ([1 1] [2 2] [3]) (1 2) () () () ([1 2])
:seq-multi (11 22 33) ([1 3 5] [2 4 6]) (1 2) () ()
:seq-type true true false
:seq-string (97 98 99) (1 3) (2 3)
:seq-throw [[clojure.lang.ExceptionInfo \"boom\"] 3]
:edu 5050 2550 [0 1 2] 0 1 [2 3]
:edu-count [4950 100] [0 33]
:concat [0 32] [0 132] [0 1] true 201 9901.5 [1 2 \\a \\b [3 4] 0 1 5 6]
:concat2 9900 4929 9901/2 [1830 61] 11 4951 \"bcd\" 5 8620693217682128893 \"long overflow\"
:concat3 99 :none 1725 1715 6172 [nil 3] [0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 25 26 27 28 29 30 31 32 33 34 35 36 37 38 39 40]
:remove [0 32] [40 64] [0 1] (1 false) (3) [0 2 4] ({})
:complement true false false true true false :arity true true (true false) true false
:keep [0 32] [41 64] [0 1] (1 false 2) (1 9) [:a false] () true 4950
:keep-throw [[clojure.lang.ExceptionInfo \"k\"] 4]")
(doseq [[e a] (map vector (str/split-lines expected) (str/split-lines output))]
  (when-not (= e a) (println "FAILED\nexpected" e "\ngot     " a) (System/exit 1)))
(when-not (= expected (str/trim-newline output)) (println "FAILED: different number of lines") (System/exit 1))
;; Chunks whose elements are in one block with them, and what ends them.
(let [xs (map inc (range 3)) ys (filter odd? (vec (range 70))) calls (atom 0)]
  (assert (= [[1 2 3] () nil '(2 3) clojure.lang.LazySeq] [xs (rest (map inc [1])) (next (map inc [1])) (rest xs) (class (rest (map inc [1])))]))
  (assert (= [false true] (let [r (rest (map inc [1]))] [(realized? r) (do (seq r) (realized? r))])))
  (assert (= [35 1 69 (range 33 70 2)] [(count ys) (first ys) (last ys) (drop 16 ys)]))
  (assert (= [1 2 3] [(count (chunk-first (seq (map inc (range 1))))) (count (chunk-first (seq (map inc [1 2])))) (count (chunk-first (seq (range 3))))]))
  (assert (= [0 1 :x] (let [b (chunk-buffer 2)] (dotimes [i 2] (chunk-append b i)) (chunk-cons (chunk b) '(:x)))))
  (assert (= [[] [0] [2 3] [] [0 2] [5 4] [0 1.0]] (map vec [(range 0) (range 1) (range 2 4) (range 4 2) (range 0 4 2) (range 5 3 -1) (range 0 2 1.0)])))
  (assert (= [1 [2 3] nil nil 1 nil 0 [1] 5 (range 6 40)]
             (let [[a & b] [1 2 3] [c & d] [] [e & f] '(1) [g & h] (range 2) [i & j] (vec (range 5 40))] [a b c d e f g h i j])))
  (assert (= [\a [\b] 1 2 [3 4] 2 [3]] (let [[a & b] "ab" [c d & e] [1 2 3 4] [f & g] (subvec [1 2 3] 1)] [a b c d e f g])))
  (assert (= 1 (let [[a & b] (eduction (map (fn [x] (swap! calls inc) x)) [7])] @calls))))
(println "Sequences OK")
