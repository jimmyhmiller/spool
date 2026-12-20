; Lookups that call sites do in place, for receivers and keys of every kind.
(defn check [what expected actual] (when-not (= expected actual) (throw (ex-info (str what) {:expected expected :actual actual}))))
(def none (Object.))
(defn at [^clojure.lang.ILookup m k] (.valAt m k))
(defn at-or [^clojure.lang.ILookup m k] (let [v (.valAt m k none)] (if (identical? v none) :none v)))
(defrecord Pair [a b])
(deftype Own [] clojure.lang.ILookup (valAt [_ k] [:own k]) (valAt [_ k d] [:own k :or]))
(let [full (array-map :a 1 :b nil :c 3 :d 4 :e 5 :f 6 :g 7 :h 8)]
  (dotimes [_ 3]
    (check "flat" [1 nil 8 nil] (mapv (partial at full) [:a :b :h :z]))
    (check "flat or" [1 nil 8 :none] (mapv (partial at-or full) [:a :b :h :z]))
    (check "empty" [nil :none] [(at {} :a) (at-or {} :a)])
    (check "hashed" [1 nil 39 :none] (let [m (into full (map (fn [i] [(keyword (str "k" i)) i]) (range 40)))] (mapv (partial at-or m) [:a :b :k39 :z])))
    (check "sorted" [1 :none] (mapv (partial at-or (sorted-map :a 1)) [:a :z]))
    (check "other keys" [1 2 3 4 :none] (mapv (partial at-or {"a" 1 nil 2 'a 3 5 4}) ["a" nil 'a 5 \a]))
    (check "record" [1 2 3 :none] (mapv (partial at-or (assoc (->Pair 1 2) :c 3)) [:a :b :c :z]))
    (check "vector" [:x :none :none] (mapv (partial at-or [:x]) [0 1 :a]))
    (check "own" [[:own :a] [:own :a :or]] [(at (->Own) :a) (at-or (->Own) :a)])))
(check "nil receiver" :npe (try (at nil :a) (catch NullPointerException e :npe)))
; Members without arguments
(defn params [m] (.params m))
(defn size [m] (.size m))
(dotimes [_ 3]
  (check "members" [1 nil 3 [:called 4] 5]
         [(params {:params 1}) (params {:params nil}) (params (into (sorted-map) {:params 3})) (params {:params (fn [m] [:called (:n m)]) :n 4})
          (params (into {:params 5} (map (fn [i] [i i]) (range 40))))])
  (check "reserved" 2 (size {:size 9 :b 1}))
  (check "missing" :none (try (params {}) (catch IllegalArgumentException e :none))))
; Records of every width keep the rest of themselves.
(defrecord One [a]) (defrecord Five [a b c d e])
(let [r (with-meta (assoc (->Five 1 2 3 4 5) :x 6) {:m 1}) s (assoc r :c 30 :x 60 :y 7)]
  (check "record assoc" [[1 2 30 4 5 60 7] {:m 1} [1 2 3 4 5 6 nil]] [(mapv (partial get s) [:a :b :c :d :e :x :y]) (meta s) (mapv (partial get r) [:a :b :c :d :e :x :y])])
  (check "small" [(->One 2) (->Pair 1 3)] [(assoc (->One 1) :a 2) (assoc (->Pair 1 2) :b 3)]))
; Every kind of Java map looks at its keys in its own way.
(defn from [^java.util.Map m k] [(.get m k) (.getOrDefault m k :none) (.containsKey m k)])
(let [key (String. "k") filled (fn [^java.util.Map m] (.put m key 1) (.put m "n" nil) m)
      kinds [(java.util.HashMap.) (java.util.LinkedHashMap.) (java.util.TreeMap.) (java.util.WeakHashMap.)]]
  (dotimes [_ 3]
    (doseq [m (map filled kinds)]
      (check (class m) [[1 1 true] [nil nil true] [nil :none false]] (mapv (partial from m) ["k" "n" "z"])))
    (check "nil key" [nil :none false] (from (java.util.HashMap.) nil))
    (check "nil as a key" [1 1 true] (from (doto (java.util.HashMap.) (.put nil 1)) nil))
    (let [m (doto (java.util.IdentityHashMap.) (.put key 1))]
      (check "identity" [[1 1 true] [nil :none false]] [(from m key) (from m (String. "k"))]))
    (let [m (doto (java.util.concurrent.ConcurrentHashMap.) (.put key 1))]
      (check "concurrent" [1 1 true] (from m "k"))
      (check "concurrent nil" :npe (try (.get m nil) (catch NullPointerException e :npe))))
    (check "read only" [1 1 true] (from (java.util.Collections/unmodifiableMap (doto (java.util.HashMap.) (.put key 1))) "k"))))
;;; A list of arguments that nobody reads is not made, but they are evaluated.
(defn ignores ([a & _] a))
(defn reads [a & more] (let [more more] more))
(defn nested [& more] (fn [] (count more)))
(defn again [n & more] (if (pos? n) (recur (dec n) (list n)) :end))
(defn shadow [& more] (let [f (fn [more] more)] (f 1)))
(let [n (atom 0)]
  (dotimes [_ 3]
    (check "rest" [1 nil '(2 3) 2 0 :end 1] [(ignores 1 (swap! n inc) 3) (reads 1) (reads 1 2 3) ((nested 1 2)) ((nested)) (again 3 1 2) (shadow 5 6)]))
  (check "evaluated" 3 @n)
  (check "endless" 1 (apply ignores 1 (range)))
  (check "constantly" [4 4 4] (map (constantly 4) [1 2 3])))
;; Functions that call a method of an instance: keywords, get, nth, count,
;; destructuring and assoc.
(defmacro outcome [e] `(try ~e (catch Throwable t# (symbol (.getSimpleName (class t#))))))
(deftype Whole [a b]
  clojure.lang.ILookup (valAt [this k] [:one k a]) (valAt [this k d] [:two k d b])
  clojure.lang.Indexed (nth [_ i] [:nth i]) (nth [_ i d] [:nth i d])
  clojure.lang.Counted (count [_] a)
  clojure.lang.Associative (assoc [this k v] [:assoc k v a]) (containsKey [_ k] true) (entryAt [_ k] nil))
(deftype Partly [a] clojure.lang.ILookup (valAt [_ k] [:only k a]))
(deftype Failing []
  clojure.lang.ILookup (valAt [_ k] (throw (IllegalStateException. "k"))) (valAt [_ k d] (throw (IllegalStateException. "d")))
  clojure.lang.Indexed (nth [_ i] (throw (IllegalStateException. "n"))) (nth [_ i d] (throw (IllegalStateException. "nd")))
  clojure.lang.Counted (count [_] (throw (IllegalStateException. "c"))))
(defn tagged [tag]
  (reify clojure.lang.ILookup (valAt [_ k] [tag k]) (valAt [_ k d] [tag k d])
         clojure.lang.Indexed (nth [_ i] [tag i]) (nth [_ i d] [tag i d]) (count [_] tag)))
(defn asked [x]
  [(outcome (:a x)) (outcome (:a x 9)) (outcome (:a x nil)) (outcome (get x :a)) (outcome (get x :a 9))])
(defn indexed [x]
  [(outcome (nth x 1)) (outcome (nth x 1 :none)) (outcome (nth x -1 :none)) (outcome (nth x 4294967296))
   (outcome (let [[p q] x] [p q])) (outcome (count x))])
(defn put [x] (outcome (assoc x :k :v)))
(def I (quote IllegalStateException))
(dotimes [_ 3]
  (doseq [[a b] [[1 2] [3 4]]]
    (assert (= [[:one :a a] [:two :a 9 b] [:two :a nil b] [:one :a a] [:two :a 9 b]] (asked (Whole. a b))))
    (assert (= [[:nth 1] [:nth 1 :none] [:nth -1 :none] (quote ArithmeticException) [[:nth 0 nil] [:nth 1 nil]] a] (indexed (Whole. a b))))
    (assert (= [:assoc :k :v a] (put (Whole. a b)))))
  (assert (= [[:only :a 6] (quote AbstractMethodError) (quote AbstractMethodError) [:only :a 6] (quote AbstractMethodError)] (asked (Partly. 6))))
  (assert (= [I I I I I] (asked (Failing.))))
  (assert (= [I I I (quote ArithmeticException) I I] (indexed (Failing.))))
  (doseq [t [20 21]]
    (assert (= [[t :a] [t :a 9] [t :a nil] [t :a] [t :a 9]] (asked (tagged t))))
    (assert (= [[t 1] [t 1 :none] [t -1 :none] (quote ArithmeticException) [[t 0 nil] [t 1 nil]] t] (indexed (tagged t)))))
  (assert (= [1 1 1 1 1] (asked {:a 1})))
  (assert (= [nil 9 nil nil 9] (asked nil)))
  (assert (= [[:p :a] [:p :a 9] [:p :a nil] [:p :a] [:p :a 9]]
             (asked (proxy [clojure.lang.ILookup] [] (valAt ([k] [:p k]) ([k d] [:p k d])))))))
(assert (= {:a 1 :k :v} (put {:a 1})))
(assert (= {:k :v} (put nil)))
(println "Lookups OK")
