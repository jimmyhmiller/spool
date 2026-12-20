;; Functions with any number of captured values, and vectors of few values.
(defn check [want got] (when-not (= want got) (throw (ex-info "captures" {:want want :got got}))))
(defn makers [a b c d e]
  [(fn [] :none) (fn [] a) (fn [] [a b]) (fn [] [a b c]) (fn [] [a b c d]) (fn [] [a b c d e])])
(defn same [f] (f))
(check [:none 1 [1 2] [1 2 3] [1 2 3 4] [1 2 3 4 5]] (mapv same (makers 1 2 3 4 5)))
(check [:none nil [nil false] [nil false nil] [nil false nil 0] [nil false nil 0 nil]] (mapv same (makers nil false nil 0 nil)))
;; Each evaluation gives another function, also without captures.
(defn plain [] (fn [x] x))
(check false (identical? (plain) (plain)))
(check [7 {:a 1} nil] [((with-meta (plain) {:a 1}) 7) (meta (with-meta (plain) {:a 1})) (meta (plain))])
;; Functions in functions, mutual recursion, and long captures.
(defn nested [a] (fn [b] (fn [c] (fn [d] [a b c d]))))
(check [1 2 3 4] ((((nested 1) 2) 3) 4))
(check [true false] (letfn [(e [n] (if (zero? n) true (o (dec n)))) (o [n] (if (zero? n) false (e (dec n))))] [(e 10) (e 7)]))
(check [9223372036854775807 2.5] ((let [a Long/MAX_VALUE b 2.5] (fn [] [a b]))))
;; What they refer to lives as long as they do, through many collections.
(defn kept [i] (let [a (str "a" i) b [i] c (list i i)] [(fn [] a) (fn [] [a b]) (fn [] [a b c]) [a] [a b] [a b c] (first {a b})]))
(let [all (mapv kept (range 20000))]
  (dotimes [_ 5] (dotimes [i 100000] (fn [] i)) (System/gc))
  (dotimes [i 20000]
    (let [[f g h x y z e] (all i) a (str "a" i) b [i] c (list i i)]
      (check [a [a b] [a b c] [a] [a b] [a b c] [a b]] [(f) (g) (h) x y z e])
      (check [1 2 3 2 a b] [(count x) (count y) (count z) (count e) (key e) (val e)]))))
;; Vectors of few values are vectors in every respect.
(doseq [[v w] [[[1] '(1)] [[1 nil] '(1 nil)] [[1 nil 2] '(1 nil 2)]]]
  (check w v) (check (hash w) (hash v)) (check (concat w [3]) (conj v 3)) (check (butlast w) (seq (pop v)))
  (check :x (get (assoc v 0 :x) 0)) (check nil (meta v)) (check w (rseq (vec (reverse v)))) (check w (persistent! (transient v))))
(println "Captures OK")
