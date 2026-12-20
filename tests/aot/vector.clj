(def sizes [0 1 2 30 31 32 33 34 63 64 65 96 97 1023 1024 1025 1055 1056 1057
            2048 32767 32768 32769 32799 32800 32801])
(def snapshots
  (loop [xs [] ns sizes out {}]
    (if-let [n (first ns)]
      (if (= n (count xs))
        (recur xs (next ns) (assoc out n xs))
        (recur (conj xs (count xs)) ns out))
      out)))
(System/gc)
(doseq [n sizes]
  (let [xs (snapshots n) rebuilt (vec (range n))
        ys (with-meta xs {:n n})]
    (assert (= (range n) xs rebuilt ys))
    (assert (= (hash (range n)) (hash xs) (hash ys)))
    (assert (= (reduce + 0 (range n)) (reduce + 0 xs) (reduce + 0 rebuilt)))
    (assert (= (range (inc n)) (conj xs n) (assoc ys n n)))
    (assert (= {:n n} (meta (conj ys n))))
    (when (pos? n)
      (assert (= (range (dec n)) (pop ys)))
      (assert (= {:n n} (meta (pop ys))))
      (doseq [i [0 (quot n 2) (dec n)]]
        (let [updated (assoc ys i :changed)]
          (assert (= :changed (nth updated i)))
          (assert (= i (get xs i) (nth ys i)))
          (assert (= {:n n} (meta updated))))))
    (doseq [i [0 (quot n 2) (max 0 (- n 33)) (max 0 (- n 32)) (max 0 (- n 1))]]
      (let [part (subvec (subvec xs 0 n) i n)
            built (into (snapshots 33) part)]
        (assert (= (concat (range 33) (range i n)) built))
        (assert (= (range i (inc n)) (conj part n)))))))
(loop [xs (snapshots 32801) n 32801]
  (if (pos? n)
    (do (assert (= (dec n) (peek xs)))
        (when (contains? snapshots n) (assert (= xs (snapshots n))))
        (recur (pop xs) (dec n)))
    (assert (= [] xs))))
(let [v (snapshots 32801)
      t (transient v)]
  (doseq [i sizes] (assoc! t i (- i)))
  (System/gc)
  (let [out (persistent! t)]
    (doseq [i sizes] (assert (= (- i) (out i))))
    (assert (= (range 32801) v))))
;; Splice partial radix leaves, trim both sides, edit an interior slice,
;; and materialize it into an ordinary vector. Old snapshots must survive.
(let [a (snapshots 32801) b (snapshots 1057)
      ab (into (with-meta (subvec a 31 1057) {:source :a}) (subvec b 70 1056))
      expected (vec (concat (range 31 1057) (range 70 1056)))
      part (subvec (subvec ab 38) 100 (- (count ab) 48))
      want (subvec expected 138 (- (count ab) 10))]
  (assert (= {:source :a} (meta ab)))
  (assert (= expected ab))
  (assert (= (hash expected) (hash ab)))
  (assert (= want part (into [] part)))
  (assert (= (reduce + want) (reduce + part)))
  (assert (= (conj want :x) (assoc part (count part) :x)))
  (doseq [i [0 880 887 888 889 (dec (count part))]]
    (assert (= (assoc want i :x) (assoc part i :x)))
    (assert (= (nth want i) (part i))))
  (assert (= (pop want) (pop part)))
  (System/gc)
  (assert (= ab expected)))
;; Grow both spines, then split and rejoin at changing boundaries.
(let [piece (subvec (snapshots 33) 13 31)
      big (loop [i 0 v piece]
            (if (< i 400)
              (recur (inc i) (if (odd? i) (into v piece) (into piece v)))
              v))
      n (count big)
      want (vec (take n (cycle (range 13 31))))]
  (assert (= want big))
  (loop [i 0 v big off 0]
    (when (< i 161)
      (let [at (inc (mod (* 1091 (inc i)) (dec n)))
            next-v (into (subvec v at) (subvec v 0 at))
            next-off (mod (+ off at) n)]
        (when (zero? (mod i 16))
          (System/gc)
          (let [xs (vec (concat (subvec want next-off) (subvec want 0 next-off)))]
            (assert (= xs next-v (into [] next-v)))
            (assert (= (hash xs) (hash next-v)))
            (assert (= (reduce + xs) (reduce + next-v)))))
        (recur (inc i) next-v next-off))))
  (assert (= want big)))
(println "Vector OK")
