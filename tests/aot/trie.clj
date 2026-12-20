;; Build every branch with a pair, then replace all the pairs by child
;; nodes. Use the same keys throughout so identity equality is sufficient.
(deftype Hashed [h] clojure.lang.IHashEq (hasheq [_] h))
(defn checked [m ks]
  (assert (= (count ks) (count m)))
  (assert (= (vec ks) (vec (keys m))))
  (assert (= (vec ks) (mapv key m)))
  (assert (= (vec ks) (reduce-kv (fn [v k _] (conj v k)) [] m)))
  (assert (= (first ks) (ffirst m)))
  (assert (= (mapv m ks) (vec (vals m))))
  (assert (= (count ks) (count (set ks))))
  (doseq [k ks] (assert (contains? m k))))
(let [a (mapv #(Hashed. %) (range 32))
      b (mapv #(Hashed. (+ 32 %)) (range 32))
      c (mapv #(Hashed. (bit-or -2147483648 %)) (range 32))
      seed (zipmap a (range 32))
      two (reduce (fn [m k] (assoc m k :b)) seed b)
      more (transient two)]
  (checked seed a)
  (checked two (interleave a b))
  (doseq [k c] (assoc! more k :c))
  (let [three (persistent! more)
        drop (transient three)]
    (System/gc)
    (checked three (interleave a c b))
    (doseq [k b] (dissoc! drop k))
    (doseq [k c] (dissoc! drop k))
    (doseq [k (take 7 a)] (dissoc! drop k))
    (let [few (persistent! drop)]
      (checked few (nthrest a 7))
      (assert (= (reduce dissoc seed (take 7 a)) few))
      (assert (= {} (reduce dissoc few a))))
    (checked two (interleave a b))
    (checked seed a)))
;; More equal hashes than can fit in a single bitmap node. A transient
;; removal fills the deleted slot with the last live pair.
(let [ks (mapv (fn [_] (Hashed. -1)) (range 75))
      original (zipmap ks (range 75))
      xs (transient original)]
  (checked original ks)
  (doseq [k (take 50 ks)] (dissoc! xs k))
  (doseq [k (drop 50 ks)] (assoc! xs k nil))
  (let [new (persistent! xs)]
    (checked new (reverse (drop 50 ks)))
    (assert (every? nil? (vals new)))
    (assert (= new (dissoc new (Hashed. -1))))
    (assert (= 74 (get original (peek ks))))
    (assert (= {} (reduce dissoc original ks)))))

;; Replace and remove on initially shared paths, then grow them. An
;; earlier persistent snapshot must stay usable after another transient
;; has claimed a copy of the same nodes and a collection has run.
(let [seed (zipmap (range 4096) (range 4096))
      first-edit (transient seed)
      old (persistent! (dissoc! (assoc! first-edit 17 :one) 211))
      second-edit (transient old)]
  (System/gc)
  (assoc! second-edit 17 :two)
  (dissoc! second-edit 34)
  (doseq [i (range 4096 8192)] (assoc! second-edit i (- i)))
  (let [result (persistent! (assoc! second-edit 211 :restored))]
    (System/gc)
    (assert (= 8191 (count result)))
    (assert (= :two (result 17)))
    (assert (= :restored (result 211)))
    (assert (not (contains? result 34)))
    (assert (every? (fn [k] (= (- k) (result k))) (range 4096 8192)))
    (assert (= 4095 (count old)))
    (assert (= :one (old 17)))
    (assert (not (contains? old 211)))
    (assert (= 34 (old 34)))
    (assert (= (range 4096) (map seed (range 4096))))))

;; The last recur argument may update a fresh private collection. A
;; read in another argument must still refer to the previous iteration.
(defn edit-counts [n modulus]
  (loop [i 0 m {}]
    (if (< i n)
      (recur (inc i) (let [k (mod i modulus)] (assoc m k (inc (get m k 0)))))
      m)))
(defn edit-sums [n]
  (loop [i 0 total 0 v []]
    (if (< i n)
      (recur (inc i) (+ total (get v (dec i) 0))
             (conj v (+ i (count v))))
      total)))
(defn edit-v [n]
  (loop [i 0 v []]
    (if (< i n) (recur (inc i) (if (even? i) (conj v i) v)) v)))
(defn edit-s [n]
  (loop [i 0 s #{}]
    (if (< i n) (recur (inc i) (conj s (mod i 23))) s)))
(defn carry-old [n]
  (loop [i 0 old {} m {}]
    (if (< i n) (recur (inc i) m (assoc m i i)) old)))
(defn carry-earlier [n]
  (loop [i 0 m {} total 0]
    (if (< i n) (recur (inc i) (assoc m i i) (+ total (count m))) total)))
(defn edit-wide [n]
  (loop [i 0 m {}]
    (if (< i n) (recur (inc i) (assoc m i (* i 2305843009213693952))) m)))
(doseq [n [0 1 8 9 31 32 33 1030 4321]]
  (assert (= (frequencies (map #(mod % 127) (range n))) (edit-counts n 127)))
  (assert (= (reduce + 0 (range 0 (* 2 (dec n)) 2)) (edit-sums n)))
  (assert (= (vec (range 0 n 2)) (edit-v n)))
  (assert (= (set (range (min 23 n))) (edit-s n)))
  (assert (= (reduce + 0 (range n)) (carry-earlier n)))
  (assert (= (zipmap (range (dec n)) (range (dec n))) (carry-old n))))
(assert (= {0 0 1 2305843009213693952 2 4611686018427387904} (edit-wide 3)))
(assert (= :overflow (try (edit-wide 5) (catch ArithmeticException _ :overflow))))
(assert (= [99 99] (with-redefs [conj (fn [xs _] (into xs [99]))] (edit-v 4))))
(assert (= {0 8 1 8} (with-redefs [get (fn [_ _ _] 7)] (edit-counts 4 2))))
(assert (= {} (with-redefs [assoc (fn [m _ _] m)] (edit-counts 4 2))))
(println "Trie OK")
