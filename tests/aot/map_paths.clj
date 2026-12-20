;; Maps and sets under random operations against a sorted model, with keys
;; that collide. Stacks and queues, and short vectors. The answers are those
;; of the JVM.
(ns map-paths)
(deftype K [n h] Object (hashCode [_] h) (equals [_ o] (and (instance? K o) (= n (.n ^K o)))) (toString [_] (str "K" n)))
(defn check [mk n ops seed]
  (let [r (java.util.Random. seed) ks (mapv mk (range n)) pick #(.nextInt r (int %))]
    (loop [i 0 m {} model (sorted-map) same 0]
      (if (= i ops)
        (do (assert (= m (into {} (map (fn [[k v]] [(ks k) v])) model)))
            (assert (= (count m) (count model) (count (seq m)) (count (keys m))))
            (assert (= (reduce + (vals m)) (reduce-kv (fn [a _ v] (+ a v)) 0 m) (reduce + (vals model))))
            (assert (= (set (keys m)) (set (map ks (keys model)))))
            (assert (and (= (map key m) (keys m)) (= (map val m) (vals m))))
            (doseq [j (range n)] (assert (= (get m (ks j) :none) (get model j :none))))
            [(count m) same])
        (let [j (pick n) k (ks j) op (pick 10)]
          (cond (< op 4) (recur (inc i) (assoc m k i) (assoc model j i) same)
                ; The same value again gives the same map.
                (< op 6) (let [m2 (assoc m k (get m k i))]
                           (recur (inc i) m2 (if (contains? model j) model (assoc model j i)) (if (identical? m m2) (inc same) same)))
                (< op 9) (let [m2 (dissoc m k)] (recur (inc i) m2 (dissoc model j) (if (identical? m m2) (inc same) same)))
                :else (let [js (vec (repeatedly (pick 12) #(pick n))) before (into [] m)
                            m2 (persistent! (reduce (fn [t j] (if (even? j) (assoc! t (ks j) j) (dissoc! t (ks j)))) (transient m) js))]
                        (assert (= before (into [] m)))
                        (recur (inc i) m2 (reduce (fn [x j] (if (even? j) (assoc x j j) (dissoc x j))) model js) same))))))))
(assert (= (check identity 60 2000 1) [34 473]))
(assert (= (check #(* 7919 %) 3000 8000 2) [1794 2007]))
(assert (= (check str 700 4000 3) [414 976]))
(assert (= (check #(K. % (mod % 5)) 60 2000 4) [34 464]))
(assert (= (check #(K. % (* 33554432 (mod % 64))) 400 4000 5) [239 1018]))
(assert (= (check #(case (int (mod % 4)) 0 % 1 (str %) 2 (keyword (str "k" %)) 3 [% %]) 500 4000 6) [294 1024]))
(let [s (reduce conj #{} (range 100))]
  (assert (and (identical? s (conj s 5)) (= 97 (count (disj s 1 2 3 1000))) (= s (into #{} (reverse (range 100)))))))

(defn thrown [f] (try (f) (catch Throwable e (class e))))
(def queue clojure.lang.PersistentQueue/EMPTY)
(assert (= [nil nil 2 3 5 nil] (mapv #(peek %) [nil [] [1 2] '(3 4) (conj queue 5 6) '()])))
(assert (= [nil [1] '(4) '(6) ()] (mapv #(pop %) [nil [1 2] '(3 4) (conj queue 5 6) (with-meta '(1) {:a 1})])))
(assert (= {:a 1} (meta (pop (with-meta '(1) {:a 1}))) (meta (pop (with-meta [1] {:a 1})))
           (meta (pop (with-meta (into queue (range 5)) {:a 1}))) (meta (conj (with-meta queue {:a 1}) 1))))
(assert (= [IllegalStateException IllegalStateException ClassCastException ClassCastException ClassCastException]
           (mapv thrown [#(pop []) #(pop '()) #(peek 5) #(pop {}) #(peek #{1})])))
(let [q (reduce (fn [q i] (conj (pop q) i)) (into queue (range 50)) (range 100))]
  (assert (and (= 50 (count q)) (= (range 50 100) (seq q)) (= 50 (peek q)))))
(assert (= [[1 nil] [1 nil 1] [1] [1 nil 1 nil]] (let [a 1 b nil] [[a b] [a b a] [a] [a b a b]])))
(assert (= [:at 2415] (reduce (fn [a x] (if (= x 70) (reduced [:at a]) (+ a x))) 0 (vec (range 100)))))
(assert (= (range 30 70) (reduce conj [] (subvec (vec (range 100)) 30 70))))
(assert (= ArithmeticException (thrown #(reduce (fn [a x] (/ a x)) 1 [1 2 0 3]))))
(assert (= [[1 2 3] [9 8 3] [9 2 8 7] [1 2 3] nil] (let [v [1 2 3]] [v (assoc v 0 9 1 8) (assoc v 0 9 2 8 3 7) (assoc v 0 :x 0 1 2 3) (meta (assoc v 0 1 1 2))])))
(assert (= {:a 1} (meta (assoc (with-meta [1 2] {:a 1}) 0 5 1 6))))
(assert (= [IndexOutOfBoundsException IllegalArgumentException] (mapv thrown [#(assoc [1 2] 0 1 5 1) #(assoc [1 2] 0 1 :a 1)])))
(assert (= [:a 1] (assoc (first {1 2}) 0 :a 1 1)))
(assert (= (assoc (vec (range 100)) 0 :a 50 :b 99 :c 100 :d) (concat [:a] (range 1 50) [:b] (range 51 99) [:c :d])))
;; Reducing over maps, sets and what is left of their sequences.
(doseq [mk [identity str #(K. % (mod % 5)) #(K. % (* 33554432 (mod % 64)))] n [0 1 5 9 40 700]]
  (let [m (into {} (map (fn [i] [(mk i) i])) (range n)) s (set (map mk (range n))) cells (fn [xs] (loop [xs (seq xs) r []] (if xs (recur (next xs) (conj r (first xs))) r)))]
    (doseq [xs [m s (keys m) (vals m) (seq m) (nthnext m 3) (drop 7 (seq s)) (nthnext (vals m) 30)]]
      (assert (= (cells xs) (reduce conj [] xs) (into [] xs) (vec xs)))
      (assert (= (take 4 (cells xs)) (reduce (fn [a x] (if (= 4 (count a)) (reduced a) (conj a x))) [] xs))))
    (assert (= (reduce + 0.5 (vals m)) (+ 0.5 (quot (* n (dec n)) 2)) (reduce + (cons 0.5 (vals m)))))
    (assert (= (reduce + (vals m)) (quot (* n (dec n)) 2)))
    (assert (every? map-entry? (reduce conj [] m)))))
(assert (= ArithmeticException (thrown #(reduce (fn [a x] (if (= x 50) (/ 1 0) x)) 0 (vals (zipmap (range 100) (range)))))))
(println "Map paths OK")
