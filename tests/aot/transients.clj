;; Transients, map functions and sequence steps. The random operations are
;; checked against plain models and, with their iteration order, against
;; digests that Clojure on the JVM gives. The other results are its output.
(ns transients
  (:require [clojure.set :as set] [clojure.string :as str]))
(defn rng [seed] (let [s (volatile! (long seed))] (fn [n] (long (mod (quot (vswap! s (fn [x] (mod (+ (* (long x) 1103515245) 12345) 2147483648))) 1024) n)))))
(def keyfns [identity #(str "k" %) #(keyword (str "k" %)) #(vector % (str %)) #(symbol (str "s" %))])
(defn map-ops [seed n span kf]
  (let [r (rng seed)]
    (loop [i 0 m {} model (sorted-map)]
      (if (= i n) [(= (count m) (count model)) (= (set (map #(hash (kf %)) (keys model))) (set (map hash (keys m)))) (hash m) (hash (seq m)) (reduce-kv (fn [a k v] (+ a v)) 0 m)]
        (let [op (r 6) x (r span) k (kf x)]
          (assert (= (get m k ::no) (get model x ::no)))
          (cond (< op 3) (recur (inc i) (assoc m k i) (assoc model x i))
                (= op 3) (recur (inc i) (dissoc m k) (dissoc model x))
                (= op 4) (let [t (transient m) xs (vec (repeatedly (r 12) #(r span)))
                               t (reduce (fn [t y] (if (even? y) (assoc! t (kf y) (- y)) (dissoc! t (kf y)))) t xs) p (persistent! t)]
                           (recur (inc i) p (reduce (fn [m y] (if (even? y) (assoc m y (- y)) (dissoc m y))) model xs)))
                :else (let [m2 (update-vals m inc)] (assert (= (keys m2) (keys m))) (recur (inc i) m2 (reduce-kv (fn [a k v] (assoc a k (inc v))) (sorted-map) model)))))))))
(def map-digests (vec (for [kf (range 5) span [4 9 12 40 2000] seed [1 2 3]] (map-ops seed 600 span (keyfns kf)))))
(defn vec-ops [seed n]
  (let [r (rng seed)]
    (loop [i 0 v [] model ()]
      (if (= i n) [(count v) (= v (reverse model)) (hash v)]
        (let [op (r 8)]
          (cond (< op 3) (let [k (r 70)] (recur (inc i) (into v (range k)) (into model (range k))))
                (= op 3) (if (seq v) (recur (inc i) (pop v) (rest model)) (recur (inc i) v model))
                (= op 4) (let [old v t (transient v) n (count v) h (vec (seq v))
                               es (vec (for [_ (range (if (pos? n) 20 0))] [(r n) (r 1000)]))
                               t (reduce (fn [t [a b]] (assoc! t a b)) t es)
                               t (if (> n 45) (nth (iterate pop! t) (r 40)) t)
                               t (if (pos? (count t)) (assoc! t (r (count t)) :x) t)
                               t (reduce conj! t (range (r 80)))
                               t (reduce (fn [t _] (if (pos? (count t)) (let [j (r (count t))] (assert (do (nth t j) true)) (assoc! t j j)) t)) t (range 10))
                               p (persistent! t)]
                           (assert (= old h)) (recur (inc i) p (into () p)))
                (= op 5) (if (seq v) (let [j (r (count v)) v2 (assoc v j i)] (assert (= i (nth v2 j))) (recur (inc i) v2 (into () v2))) (recur (inc i) v model))
                (= op 6) (if (> (count v) 10) (let [v2 (into [] (subvec v 3 (- (count v) 2)))] (recur (inc i) v2 (into () v2))) (recur (inc i) v model))
                :else (let [v2 (mapv #(if (number? %) (inc %) %) v)] (recur (inc i) v2 (into () v2)))))))))
(def vector-digests (mapv #(vec-ops % 60) (range 30)))
(defn check [name expected actual]
  (when-not (= expected actual) (println "FAILED" name "\nexpected" expected "\ngot     " actual) (System/exit 1)))
(check :all-models-agree true (every? (comp true? first) map-digests))
(check :vector-models-agree true (every? second vector-digests))
(check :map-digest 1493234466 (hash map-digests))
(check :vector-digest 1954354746 (hash vector-digests))
(def output (with-out-str
(let [a (set (range 128)) b (disj a 13 35 57)]
  (prn (set/difference a b) (count (set/difference b a)) (meta (set/difference (with-meta a {:a 1}) a)) (set/difference a a) (identical? b (set/difference b (set (range 200 240))))))
(prn (zipmap [1 2 3] (range)) (zipmap (range 12) (range)) (zipmap nil [1]) (zipmap [:a :a] [1 2]))
(prn (find {:a nil} :a) (find nil 1) (find [5 6] 1) (find [5 6] 2) (find (transient {1 2}) 1) (find (sorted-map 1 2) 1) (class (find {1 2} 1)))
(prn (try (find #{1} 1) (catch IllegalArgumentException e (ex-message e))) (try (key [1 2]) (catch ClassCastException _ :cce)) (try (val nil) (catch NullPointerException _ :npe)))
(let [k (with-meta [1] {:stored 1})] (prn (meta (key (find {k 1} [1]))) (meta (ffirst (select-keys {k 1} [[1]])))))
(prn (select-keys {:a 1 :b 2 nil 3} [:b nil :c]) (meta (select-keys (with-meta {:a 1} {:m 1}) nil)) (select-keys nil [1]) (select-keys [7 8] [1]))
(prn (get-in {:a [1 {:b 2}]} [:a 1 :b]) (get-in {:a nil} [:a] 5) (get-in {:a nil} [:b] 5) (get-in {:a 1} [:a :b :c]) (get-in 5 []) (get-in {:a 1} nil) (get-in {:a 1} '(:a)) (get-in nil [:a] 9))
(prn (assoc-in {} [:a :b :c] 1) (assoc-in nil [1 2] 3) (assoc-in [1 [2 3]] [1 0] 9) (try (assoc-in 5 [:a] 1) (catch ClassCastException _ :cce)) (assoc-in {} [] 1))
(prn (update-in {:a {:b 1}} [:a :b] inc) (update-in {} [:a :b] conj 1) (update-in {:a 1} [:a] + 2 3) (update-in {:a 1} [:a] + 2 3 4 5) (update-in {} [] (fnil inc 0)) (try (update-in {:a 1} [:a] (fn [_] (throw (ex-info "x" {})))) (catch Exception e (ex-message e))))
(prn (update-vals {} inc) (meta (update-vals (with-meta {1 2} {:a 1}) inc)) (update-vals (sorted-map 2 1 1 2) inc) (try (update-vals {1 :a} inc) (catch ClassCastException _ :cce)))
(prn (rest (cons 1 nil)) (rest (cons 1 [])) (next (cons 1 [])) (rest ()) (next '(1)) (rest '(1)) (seq ()) (seq nil) (first nil) (rest nil) (next nil) (first (cons 1 (lazy-seq nil))) (rest (cons 1 (lazy-seq nil))))
(prn (map first [[1] '(2) "a" {1 2} #{3} nil (range 3) (lazy-seq [4])]) (map next [[1 2] '(2) "ab" {1 2} nil (range 3)]) (map rest [[1 2] '(2) "ab" {1 2} nil]))
(doseq [x (rseq [1 2 3])] (prn x)) (prn (chunked-seq? (rseq [1 2])) (chunked-seq? (seq [1])) (chunked-seq? (seq {1 2})))
(prn (let [s (seq (vec (range 70)))] [(count (chunk-first s)) (nth (chunk-first s) 31) (count (chunk-rest s)) (first (chunk-next (chunk-next s))) (chunk-next (chunk-next (chunk-next s))) (chunk-rest (chunk-next (chunk-next s)))]))
(prn (let [s (seq (range 5 75 3))] [(count (chunk-first s)) (nth (chunk-first s) 2)  (chunk-next s)]))
(let [t (transient {:a 1 :b 2 :c 3})] (prn (persistent! (assoc! (dissoc! t :a) :d 4))))
(let [t (transient [1 2 3])] (persistent! t) (prn (try (conj! t 1) (catch IllegalAccessError e :iae)) (try (assoc! t 0 1) (catch IllegalAccessError e :iae))))
(let [a [1 2 3] t (transient a)] (assoc! t 0 9) (prn a (persistent! t)))
(prn (reduce + '(1 2 3)) (reduce (fn [a x] (if (= x 2) (reduced a) (+ a x))) 0 '(1 2 3)) (reduce conj [] (cons 0 (cons 1 (lazy-seq (list 2 3))))) (reduce + ()) (reduce + 1 ()) (reduce conj [] (concat '(1 2) [3 4] '(5))))
(prn (count nil) (count "abc") (count '(1 2)) (peek []) (peek [1 2]) (pop [1 2]) (peek '(1 2)) (disj #{1 2} 2 3) (disj nil 1) (contains? #{1} 1) (contains? [1] 0) (contains? nil 1) (contains? {:a nil} :a) (meta (with-meta [1] {:a 1})))))
(def expected "#{13 35 57} 0 {:a 1} #{} true
{1 0, 2 1, 3 2} {0 0, 7 7, 1 1, 4 4, 6 6, 3 3, 2 2, 11 11, 9 9, 5 5, 10 10, 8 8} {} {:a 2}
[:a nil] nil [1 6] nil [1 2] [1 2] clojure.lang.MapEntry
\"find not supported on type: clojure.lang.PersistentHashSet\" :cce :npe
{:stored 1} {:stored 1}
{:b 2, nil 3} {:m 1} {} {1 8}
2 nil 5 nil 5 {:a 1} 1 9
{:a {:b {:c 1}}} {1 {2 3}} [1 [9 3]] :cce {nil 1}
{:a {:b 2}} {:a {:b (1)}} {:a 6} {:a 15} {nil 1} \"x\"
{} {:a 1} {1 3, 2 2} :cce
() () nil () nil () nil nil nil () nil 1 ()
(1 2 \\a [1 2] 3 nil 0 4) ((2) nil (\\b) nil nil (1 2)) ((2) () (\\b) () ())
3
2
1
false true false
[32 31 38 64 nil ()]
[24 11 nil]
{:c 3, :b 2, :d 4}
:iae :iae
[1 2 3] [9 2 3]
6 1 [0 1 2 3] 0 1 [1 2 3 4 5]
0 3 2 nil 2 [1] 1 #{1} nil true true false true {:a 1}
")
(doseq [[i e a] (map vector (range) (str/split-lines expected) (str/split-lines output))] (check i e a))
(check :lines (count (str/split-lines expected)) (count (str/split-lines output)))
(println "Transients OK")
