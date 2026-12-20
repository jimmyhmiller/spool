;;; Vectors and the nodes of maps are copied in steps of two words. Check all
;;; lengths, with room at every place, against a model.
(ns node-copies)
(defn check [what expected actual]
  (when-not (= expected actual) (throw (ex-info (str what ": expected " (pr-str expected) ", got " (pr-str actual)) {}))))
(doseq [n (range 0 100)]
  (let [v (with-meta (vec (range n)) {:n n}) w (conj v :last) u (conj v :other)]
    (check "conj" (concat (range n) [:last]) (seq w))
    (check "conj again" (concat (range n) [:other]) (seq u))
    (check "source" (range n) (or (seq v) ()))
    (check "meta" {:n n} (meta w))
    (check "subvec" (concat (range 1 n) [:last]) (seq (conj (subvec (conj v 0) (min 1 n) (max n (min 1 n))) :last)))
    (check "pop" v (pop w))))
(check "entry" [1 2 3] (conj (first {1 2}) 3))
(check "entry class" true (instance? clojure.lang.PersistentVector (conj (first {1 2}) 3)))
(let [random (java.util.Random. 7)
      model (fn [m k v] (if v (assoc m k v) (dissoc m k)))]
  (doseq [size [6 12 40 150 1200] kind [identity str (fn [k] (keyword (str "k" k)))]]
    (loop [i 0 m {} t (transient {}) s #{} expected (sorted-map) kept []]
      (if (< i 600)
        (let [n (.nextInt random size) k (kind n) v (when (pos? (.nextInt random 3)) i)]
          (recur (inc i) (if v (assoc m k v) (dissoc m k)) (if v (assoc! t k v) (dissoc! t k))
                 (if v (conj s k) (disj s k)) (model expected n v)
                 (if (zero? (rem i 50)) (conj kept [m (into {} (map (fn [[n v]] [(kind n) v])) expected)]) kept)))
        (let [whole (into {} (map (fn [[n v]] [(kind n) v])) expected) p (persistent! t)]
          (check "size" (count expected) (count m))
          (check "map" whole m) (check "transient" whole p) (check "set" (set (map kind (keys expected))) s)
          (doseq [n (range size)]
            (check "lookup" (get expected n) (get m (kind n))) (check "lookup" (get expected n) (get p (kind n)))
            (check "member" (contains? expected n) (contains? s (kind n))))
          (check "elements" (count m) (count (seq m)))
          ; Later operations leave the earlier maps as they were.
          (doseq [[old then] kept] (check "old" then old) (check "old size" (count then) (count (seq old)))))))))
; The last bits of these hashes are equal, as are all of those of the second.
(let [same ["Aa" "BB"] texts (for [a same b same c same d same] (str a b c d))]
  (doseq [n (range 1 17)]
    (let [ks (take n texts) m (into {} (map (fn [k] [k (str k "!")])) ks)]
      (doseq [k ks]
        (check "equal hashes" (str k "!") (get m k))
        (check "removed" (set (remove #{k} ks)) (set (keys (dissoc m k))))))))
; The hashes of small numbers come from a table. These are the ones of the JVM.
(check "hashes" [0 1392991556 2042471604 1906907725 60715896 1651860712 -52753993 987256456]
       (mapv hash [0 1 1023 1024 1025 -1 255 4294967296]))
(check "hash of hashes" 1178389577 (hash (mapv hash (range -3000 3000))))
(println "Node copies OK")
