;; Products by constants next to a power of two, and iterators in loops.
(ns products)
(defn by-31 ^long [^long x] (* x 31))
(defn by-33 ^long [^long x] (* x 33))
(defn by-32 ^long [^long x] (* x 32))
(defn by-2 ^long [^long x] (* 2 x))
(defn turns ^long [^long x ^long n] (loop [i 0 h x] (if (< i n) (recur (inc i) (* h 31)) h)))
(defn wrapping ^long [^long x ^long n] (loop [i 0 h x] (if (< i n) (recur (inc i) (unchecked-multiply h 31)) h)))
(defn outcome [f & args] (try (apply f args) (catch ArithmeticException e (.getMessage e))))

(def limits
  (distinct (concat [0 1 -1 7 -7 Long/MAX_VALUE Long/MIN_VALUE]
                    (for [d [2 31 32 33] o [-1 0 1] s [1 -1]] (* s (+ o (quot Long/MAX_VALUE d))))
                    (for [k (range 50 63) o [-1 0 1] s [1 -1]] (* s (+ o (bit-shift-left 1 k)))))))
(defn expected [x d]
  (let [r (*' x d)] (if (<= Long/MIN_VALUE r Long/MAX_VALUE) (long r) "long overflow")))
(defn check-products []
  (doseq [x limits [f d] [[by-31 31] [by-33 33] [by-32 32] [by-2 2]]]
    (assert (= (expected x d) (outcome f x)) (str x " * " d))))

(defn collected [^Iterable xs]
  (let [it (.iterator xs) out (java.util.ArrayList.)] (while (.hasNext it) (.add out (.next it))) (vec out)))
(defn counted-items [^Iterable xs limit]
  (let [^java.util.Iterator it (.iterator xs)] (loop [n 0] (if (and (< n limit) (.hasNext it)) (do (.next it) (recur (inc n))) n))))
(defn past-end [^Iterable xs]
  (let [^java.util.Iterator it (.iterator xs)]
    (while (.hasNext it) (.next it))
    (try (.next it) (catch java.util.NoSuchElementException _ :none))))

(defn check []
  (dotimes [_ 200] (check-products))
  (assert (= ["long overflow" 5513639486519848327] [(outcome turns 7 13) (turns 7 12)]))
  (assert (= -1 (Long/signum (wrapping -7 12))))
  (doseq [xs [[1 2 3] (seq [1 2 3]) (rest [0 1 2 3]) (list 1 2 3) (map inc [0 1 2]) (sort [3 1 2]) (range 1 4)
              (java.util.ArrayList. [1 2 3]) (java.util.LinkedList. [1 2 3]) (sorted-set 3 1 2) (vec (range 1 4))]]
    (dotimes [_ 50]
      (assert (= [1 2 3] (collected xs)))
      (assert (= 2 (counted-items xs 2)))
      (assert (= :none (past-end xs)))))
  (assert (= [] (collected []) (collected ())))
  (assert (= (range 100) (collected (vec (range 100)))))
  ; The iterator asks a lazy seq for an item only when the program does.
  (let [made (atom 0) ^java.util.Iterator it (.iterator ^Iterable (iterate #(do (swap! made inc) (inc %)) 0))]
    (assert (= [true 0 0] [(.hasNext it) (.next it) @made])))
  (assert (= "stop" (try (collected (lazy-seq (cons 1 (lazy-seq (throw (RuntimeException. "stop"))))))
                      (catch RuntimeException e (.getMessage e)))))
  (println "Products OK"))
(check)
