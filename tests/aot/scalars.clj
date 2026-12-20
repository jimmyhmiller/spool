;; The projected values are consumed as scalars only when the entire
;; function is known. Compare against values escaping through a vector.
(defn summarize [n]
  (let [s (str n) token (str "id:" n) flagged (if (re-find #"[37]+" s) 1 0)]
    (+ (count s) (count token) (hash token) flagged (if (re-find #"-" s) 4 0))))
(defn observe [n]
  (let [s (str n) token (str "id:" n)]
    [(count s) (count token) (hash token) (if (re-find #"[37]+" s) 1 0) (if (re-find #"-" s) 4 0)]))
(doseq [n [0 2 -1 73 -1400 10000037 4611686018427387903 -4611686018427387904 Long/MIN_VALUE Long/MAX_VALUE 12.5 73N]]
  (assert (= (reduce + (observe n)) (summarize n))))
(defn token-of [n] (let [s (str n)] (if (re-find #"[0-9]+" s) (+ (count s) n 1) 0)))
(assert (= 6 (token-of 4)))
(assert (= 0 (with-redefs [re-find (fn [_ _] nil)] (token-of 4))))
(assert (= 10 (with-redefs [str (fn [_] "56789")] (token-of 4))))
(defn read-point [x]
  (let [p {:x x :y 7} a (assoc p :y x)
        v (with-meta (conj [1 2] x) p)]
    (+ (get a :y) (:x (meta v)) (count v) (nth v 2) (get v 3 10) (get p :y))))
(assert (= 29 (read-point 3)))
(assert (= 28 (with-redefs [assoc (fn [_ _ _] {:y 2})] (read-point 3))))
(assert (= 27 (with-redefs [meta (fn [_] {:x 1})] (read-point 3))))
(defn dynamic-key [i n]
  (let [v [n 4] updated (assoc v i n)]
    (+ (get updated i -1) (nth v i -1) (get v (inc i) 0))))
(assert (= 24 (dynamic-key 0 10)))
(assert (= 14 (dynamic-key 1 10)))
(assert (= 9 (dynamic-key 2 10)))
;; Indexed vector lookup and nth use different conversions to int. Cover
;; both materialized vectors and projections of fresh vector literals.
(defn get-index [v k] (inc (+ 2 (* 3 (get v k -1)))))
(defn nth-index [v k] (inc (+ 2 (* 3 (nth v k -1)))))
(defn get-literal [x] (let [v [x]] (inc (+ 2 (* 3 (get v 4294967296 -1))))))
(defn nth-literal [x] (let [v [x]] (inc (+ 2 (* 3 (nth v 4294967296 -1))))))
(doseq [i [-4294967296 4294967296]]
  (assert (= 54 (get-index [17 23] i)))
  (assert (= :overflow (try (nth-index [17 23] i) (catch ArithmeticException _ :overflow)))))
(assert (= 72 (get-index [17 23] 4294967297)))
(assert (= 0 (nth-index [17 23] 2147483647)))
(assert (= 36 (get-literal 11)))
(assert (= :overflow (try (nth-literal 11) (catch ArithmeticException _ :overflow))))

(defn classify [xs marker]
  (reduce (fn [score x]
            (+ score
               (if (true? x) 1 0) (if (false? x) 2 0)
               (if (boolean? x) 4 0) (if (identical? x marker) 8 0)
               (if (identical? :skip x) 16 0) (if (nil? x) 32 0)
               (if (some? x) 64 0) (if (not x) 128 0) (if x 256 0)))
          0 xs))
(let [marker (Object.)
      xs [true false nil :skip marker (Object.) 0 "" []]
      score (+ 1 2 (* 2 4) 8 16 32 (* 8 64) (* 2 128) (* 7 256))]
  (assert (= score (classify xs marker)))
  (assert (= (* 8 score) (classify (vec (apply concat (repeat 8 xs))) marker)))
  (assert (= (- score 8) (classify xs (Object.))))
  (assert (= (- score 8) (with-redefs [boolean? (constantly false)] (classify xs marker))))
  (assert (= (- score 24) (with-redefs [identical? (constantly false)] (classify xs marker))))
  (assert (= score (classify (apply list xs) marker))))
(defn counter [n]
  (let [a (atom 1) before @a]
    (loop [i 0]
      (if (< i n)
        (do (swap! a inc) (swap! a unchecked-add i) (recur (inc i)))
        (let [after @a]
          (reset! a 10)
          (+ before @a after))))))
(assert (= 22 (counter 4)))
(assert (= 22 @(future (counter 4))))
(assert (= 12 (with-redefs [swap! (fn [_ _ & _] 0)] (counter 4))))
(defn captures [n]
  (let [a (atom n) v [a] before @a]
    (swap! a inc)
    [before @(nth v 0)]))
(assert (= [42 43] (captures 42)))
(defn effects [a]
  (let [p {:x (swap! a inc) :y 42}]
    (+ (:y p) @a 1)))
(let [a (atom 0)] (assert (= 44 (effects a))) (assert (= 1 @a)))
(defn bounds [i] (let [v [i 3]] (+ (nth v 2) i i)))
(assert (= :failed (try (bounds 1) (catch IndexOutOfBoundsException _ :failed))))
(defn replay [n] (let [a (atom n)] (swap! a + 1) (+ @a 0 0)))
(assert (= :overflow (try (replay Long/MAX_VALUE) (catch ArithmeticException _ :overflow))))
(shutdown-agents)
(println "Scalars OK")
