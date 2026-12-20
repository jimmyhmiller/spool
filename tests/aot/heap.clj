;; A root in the installed image can be rebound to a closure capturing
;; ordinary application data. Both redefinition and restoration of the
;; original root must survive collection.
(defn change [previous]
  (let [captured (vec (map #(str "captured-" %) (range 300)))]
    (fn [n] (if (= n :probe) (peek captured) (previous n)))))
(defn churn []
  (dotimes [i 4]
    (vec (range 4000))
    (System/gc)))
(with-redefs [name (change name)]
  (churn)
  (assert (= "captured-299" (name :probe)))
  (assert (= "ok" (name :ok))))
(churn)
(assert (= "probe" (name :probe)))
(defn new-keys []
  (dotimes [k 3000] (keyword "heap-test" (str "entry-" k))))
(new-keys)
(churn)
(assert (identical? (keyword "heap-test" "entry-87") (keyword "heap-test" "entry-87")))
;; Keep interior references alive when the initial 32-element vector is
;; shared as a leaf in a larger tree and an array map is retained by keys.
(defn grown [n]
  (reduce (fn [v i] (conj v (str "row" i))) [] (range n)))
(defn suffix [n]
  (let [v (str "key" n)] (next (keys (array-map :head 0 v 1 :tail 2)))))
(let [v (grown 1025) ks (suffix 4)
      a (with-meta (array-map :a "one" :b (str "two" 2) :c "three") {:x 1})
      h (hash a) b (with-meta a {:y 2}) c (persistent! (assoc! (transient b) :b 3))]
  (churn)
  (assert (= ["row0" "row31" "row32" "row1024"] (mapv #(nth v %) [0 31 32 1024])))
  (assert (= ["key4" :tail] (vec ks)))
  (assert (= h (hash a) (hash b)))
  (assert (= ["two2" "two2" 3] [(:b a) (:b b) (:b c)]))
  (assert (= [{:x 1} {:y 2} nil] [(meta a) (meta b) (meta c)])))
(let [m (java.util.WeakHashMap.) kept (Object.)]
  (.put m kept 1)
  (.put m (Object.) 2)
  (System/gc)
  (assert (= 1 (.size m)))
  (assert (= 1 (.get m kept))))
; Objects of every size stay while what lies between them goes, whether they
; hang on a long chain or side by side, and so do those in a lazy sequence.
(defn filled [n] (let [a (object-array n)] (dotimes [i n] (aset a i (+ n i 0.5))) a))
(defn intact? [a] (let [n (alength ^objects a)] (loop [i 0] (or (= i n) (and (= (+ n i 0.5) (aget ^objects a i)) (recur (inc i)))))))
(let [sizes (concat (range 1 140) [200 255 256 257 1000 2000 4095 8191 8192 20000])
      wide (mapv filled sizes)
      chain (reduce (fn [c n] (dotimes [_ 20] (filled (rem n 50))) (cons (filled n) c)) nil sizes)
      texts (mapv (fn [n] (apply str (repeat n \a))) (range 0 1200 7))
      numbers (map (fn [i] [i (str i)]) (range 3000)) ends (take 5 numbers)]
  (dotimes [_ 4]
    (dotimes [_ 20000] (filled 9))
    (System/gc)
    (assert (every? intact? wide))
    (assert (every? intact? chain)))
  (assert (= (reverse sizes) (map alength chain)))
  (assert (= (range 0 1200 7) (map count texts)))
  (assert (every? (fn [t] (every? #{\a} t)) texts))
  (assert (= [[0 "0"] [4 "4"]] [(first ends) (last ends)]))
  (assert (= [2999 "2999"] (last numbers))))
(println "Heap OK")
