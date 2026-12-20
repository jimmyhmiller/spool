;; The cells of sequences: cons, lazy-seq, and what their parts accept.
(defn check [want got] (when-not (= want got) (throw (ex-info "cells" {:want want :got got}))))
(defmacro thrown [& body] `(try (do ~@body :none) (catch Throwable e# [(class e#) (.getMessage e#)])))
(defn numbers [i n] (lazy-seq (when (< i n) (cons i (numbers (inc i) n)))))
(defn onto [x xs] (cons x xs))
(defn lazily [f] (lazy-seq (f)))
(deftype Items [xs] clojure.lang.Seqable (seq [_] (seq xs)))
(deftype Walk [xs] Iterable (iterator [_] (.iterator ^Iterable xs)))
(def tails [nil () '(2) [2 3] [] {:a 1} {} #{1} "ab" "" (range 3) (range 0.0 2.0) (map inc [1 2]) (numbers 0 3) (seq [1 2]) (rest [1]) (int-array [1 2]) (object-array 0)
            (->Items [1 2]) (->Walk [4 5]) (java.util.ArrayList. [1 2]) (repeat 2 :x) (iterate inc 1) (cycle [1 2]) (first {:a 1})])
(def wants '[(0) (0) (0 2) (0 2 3) (0) (0 [:a 1]) (0) (0 1) (0 \a \b) (0) (0 0 1 2) (0 0.0 1.0) (0 2 3) (0 0 1 2) (0 1 2) (0) (0 1 2) (0)
             (0 1 2) (0 4 5) (0 1 2) (0 :x :x) (0 1 2 3) (0 1 2 1) (0 :a 1)])
;; Cells of endless sequences are only compared in part.
(defn part [xs] (take 4 xs))
(dotimes [_ 300]
  (check (map part wants) (map #(part (onto 0 %)) tails))
  (check (map (comp part rest) wants) (map (fn [xs] (take 3 (lazily (fn [] xs)))) tails)))
(check [clojure.lang.PersistentList clojure.lang.Cons clojure.lang.Cons true true]
       [(class (onto 1 nil)) (class (onto 1 '(2))) (class (onto 1 [2])) (counted? (onto 1 nil)) (= '(1 nil) (onto 1 '(nil)))])
(check [200000 19999900000] [(count (numbers 0 200000)) (reduce + (numbers 0 200000))])
(check [nil ()] [(seq (lazily (constantly nil))) (rest (onto 1 nil))])
;; Only nil makes a list. Nothing to walk in a collection leaves a Cons.
(doseq [xs [[] "" {} #{} (java.util.ArrayList.) (lazy-seq nil) ()]]
  (check [clojure.lang.Cons false '(1) 1 nil] [(class (onto 1 xs)) (list? (onto 1 xs)) (onto 1 xs) (count (onto 1 xs)) (next (onto 1 xs))]))
;; The body runs once, and again after an error.
(let [n (atom 0) xs (lazily #(do (swap! n inc) [1 2]))]
  (check [0 [1 2] [1 2] 1] [@n (vec xs) (vec xs) @n]))
(def tries (atom 0))
(def again (lazy-seq (if (< (swap! tries inc) 3) (throw (ex-info "again" {})) [@tries])))
(check [[clojure.lang.ExceptionInfo "again"] [clojure.lang.ExceptionInfo "again"] [3] [3]] [(thrown (seq again)) (thrown (seq again)) (vec again) (vec again)])
(def no-seq [IllegalArgumentException "Don't know how to create ISeq from: java.lang.Long"])
(check [no-seq no-seq no-seq] [(thrown (onto 1 5)) (thrown (seq (lazily (constantly 5)))) (thrown (doall (onto 1 (lazily (constantly 7)))))])
(check [clojure.lang.ExceptionInfo "inside"] (thrown (onto 1 (reify clojure.lang.Seqable (seq [_] (throw (ex-info "inside" {})))))))
;; Compiled calls see another function in the Var, and the first one after it.
(check [[:other 1 [2]] '(1 2)] [(with-redefs [cons (fn [x xs] [:other x xs])] (onto 1 [2])) (onto 1 [2])])
;; Sorting numbers without a comparator agrees with sorting by one.
(let [r (java.util.Random. 7) same? (fn [xs] (let [xs (vec xs)] (and (= (sort #(compare %1 %2) xs) (sort xs)) (= (sort xs) (sort compare xs)) (apply <= (sort xs)))))]
  (doseq [n (concat (range 1 40) [63 64 65 100 1000])]
    (check true (same? (repeatedly n #(.nextInt r 50))))
    (check true (same? (repeatedly n #(- (.nextInt r 1000000) 500000))))
    (check true (same? (repeatedly n #(.nextLong r))))
    (check true (same? (map #(if (even? %) (.nextLong r) (.nextInt r 9)) (range n))))
    (check true (same? (map #(if (zero? (mod % 3)) (.nextDouble r) (.nextInt r 9)) (range n))))
    (check [true true] [(same? (range n)) (same? (range n 0 -1))])))
(check ['(-3 0 5) [Long/MIN_VALUE -1 0 Long/MAX_VALUE]] [(sort [5 -3 0]) (vec (sort [0 Long/MAX_VALUE -1 Long/MIN_VALUE]))])
(check ['(nil 1 2) () '(3 2 1)] [(sort [2 nil 1]) (sort []) (sort > [1 3 2])])
(check :thrown (try (doall (sort [1 "a"])) (catch ClassCastException _ :thrown)))
(println "Cells OK")
