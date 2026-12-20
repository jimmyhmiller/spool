;; Transients of collection types that a program defines, the methods of
;; transients, and last and butlast. The answers are those of the JVM.
(ns user-transients)
(def log (atom []))
(defn note [& xs] (swap! log conj (vec xs)))
(defn logged [] (let [x @log] (reset! log []) x))
(declare ->Bag)
(deftype TBag [^:unsynchronized-mutable items m]
  clojure.lang.ITransientCollection
  (conj [this x] (note :conj x) (set! items (conj items x)) this)
  (persistent [_] (note :persistent) (->Bag items nil)))
(deftype Bag [items m]
  clojure.lang.IPersistentCollection
  (count [_] (count items)) (cons [_ x] (note :cons x) (->Bag (conj items x) m)) (empty [_] (->Bag [] nil)) (equiv [_ o] (identical? items o))
  (seq [_] (seq items))
  clojure.lang.IObj (meta [_] m) (withMeta [_ mm] (note :with-meta mm) (->Bag items mm))
  clojure.lang.IEditableCollection (asTransient [_] (note :transient) (->TBag items m)))
(deftype TMap [^:unsynchronized-mutable items]
  clojure.lang.ITransientMap
  (conj [this e] (set! items (conj items e)) this) (persistent [_] items) (count [_] (count items))
  (valAt [_ k] (get items k)) (valAt [_ k d] (get items k d))
  (assoc [this k v] (note :assoc k v) (set! items (assoc items k v)) this)
  (without [this k] (note :without k) (set! items (dissoc items k)) this))
(deftype TSet [^:unsynchronized-mutable items]
  clojure.lang.ITransientSet
  (conj [this e] (set! items (conj items e)) this) (persistent [_] items) (count [_] (count items))
  (disjoin [this k] (note :disjoin k) (set! items (disj items k)) this) (contains [_ k] (contains? items k)) (get [_ k] (get items k)))
(def b (->Bag [1] {:a 1}))
(defmacro check [expected & body]
  `(let [actual# [(try (do ~@body) (catch Throwable e# (.getName (class e#)))) (logged)]]
     (when-not (= '~expected actual#) (println "FAILED" '~body "\nexpected" '~expected "\ngot     " actual#) (System/exit 1))))
(check [[(1 2 3) {:a 1}] [[:transient] [:conj 2] [:conj 3] [:persistent] [:with-meta {:a 1}]]] (let [r (into b [2 3])] [(seq r) (meta r)]))
(check [[(1 3 4) {:a 1}] [[:transient] [:conj 3] [:conj 4] [:persistent] [:with-meta {:a 1}]]] (let [r (into b (map inc) [2 3])] [(seq r) (meta r)]))
(check [[(1 2) {:a 1}] [[:transient] [:conj 2] [:persistent] [:with-meta {:a 1}]]] (let [r (into b (take 1) [2 3])] [(seq r) (meta r)]))
(check [[(1) {:a 1}] [[:transient] [:persistent] [:with-meta {:a 1}]]] (let [r (into b nil)] [(seq r) (meta r)]))
(check [true []] (identical? b (into b)))
(check [(1 [1 2] [3]) [[:transient] [:conj [1 2]] [:conj [3]] [:persistent] [:with-meta {:a 1}]]] (let [r (into b (comp (mapcat identity) (partition-all 2)) [[1 2] [3]])] (seq r)))
(check [(1 5) [[:transient] [:conj 5] [:persistent]]] (seq (persistent! (conj! (transient b) 5))))
(check [{1 2} [[:assoc 1 2]]] (persistent! (assoc! (->TMap {}) 1 2)))
(check [{1 2, 3 4} [[:assoc 1 2] [:assoc 3 4]]] (persistent! (assoc! (->TMap {}) 1 2 3 4)))
(check [{5 6} [[:without 1] [:without 3]]] (persistent! (dissoc! (->TMap {1 2 3 4 5 6}) 1 3)))
(check [{} [[:without 1]]] (persistent! (dissoc! (->TMap {1 2}) 1)))
(check [#{3} [[:disjoin 1] [:disjoin 2]]] (persistent! (disj! (->TSet #{1 2 3}) 1 2)))
(check [#{3 2} [[:disjoin 1]]] (persistent! (disj! (->TSet #{1 2 3}) 1)))
(check [1 []] (count (->TMap {1 2})))
(check [2 []] (get (->TMap {1 2}) 1))
(check [:no []] (get (->TMap {1 2}) 3 :no))
(check [true []] (contains? (->TSet #{1}) 1))
(check [:ok []] (conj! (->TBag [] nil)) :ok)
(check ["java.lang.ClassCastException" []] (transient '(1)))
(check ["java.lang.ClassCastException" []] (conj! [1] 2))
(check ["java.lang.ClassCastException" []] (persistent! {}))
(check ["java.lang.ClassCastException" []] (assoc! (->TSet #{}) 1 2))
(check ["java.lang.ClassCastException" []] (disj! (->TMap {}) 1))
(check [{1 2, 3 4} []] (into (sorted-map 1 2) {3 4}))
(check [(3 2 1) []] (into '(1) [2 3]))
(check [:ok []] (reduce conj! (->TMap {}) [[1 2]]) :ok)
(defmacro same [expected & body] `(check [~expected []] ~@body))
;; Interop on the transients of Clojure's own collections.
(same [{1 2 3 4} 2 4 nil :d true false] (let [m (transient {1 2})] (.assoc m 3 4) [(dissoc {1 2 3 4} 9) (.count m) (.valAt m 3) (.valAt m 5) (.valAt m 5 :d) (.containsKey m 1) (.containsKey m 5)]))
(same {3 4} (.persistent (.without (.conj (transient {1 2}) [3 4]) 1)))
(same [[9 2 3] 3 2 :d] (let [v (.conj (transient [1 2]) 3)] (.assocN v 0 9) (let [n (.count v) x (.nth v 1) y (.nth v 7 :d)] [(.persistent v) n x y])))
(same #{2 3} (.persistent (.disjoin (.conj (.conj (transient #{1}) 2) 3) 1)))
(same "java.lang.IllegalAccessError" (let [v (transient [])] (.persistent v) (.conj v 1)))
(same "java.lang.IllegalAccessError" (let [v (transient {})] (.persistent v) (.assoc v 1 2)))
(same [{1 2} #{1} [1]] [(.persistent (.asTransient {1 2})) (.persistent (.asTransient #{1})) (.persistent (.asTransient [1]))])
(same [{:m 1} nil true false true] [(.meta ^{:m 1} [1]) (.meta {}) (.equiv [1 2] '(1 2)) (.equiv {1 2} {1 3}) (.equiv #{1} #{1})])
(same [#{2} [5 2] "java.lang.IndexOutOfBoundsException"] [(.disjoin #{1 2} 1) (.assocN [1 2] 0 5) (try (.assocN [1 2] 5 5) (catch Throwable e (.getName (class e))))])
;; last and butlast
(defn lazy [n] (lazy-seq (when (pos? n) (cons n (lazy (dec n))))))
(same [nil nil 3 nil 39 1 99 63 2 3 nil \c [1 2]] (mapv last [nil [] [1 2 3] [1 nil] (range 40) (lazy 5) (filter odd? (range 100)) (vec (range 64)) (concat [1] [2]) (cons 1 (list 2 3)) #{} "abc" {1 2}]))
(same [nil nil nil (1 2) (5 4 3 2) (1) (\a \b)] (mapv butlast [nil [] [1] [1 2 3] (lazy 5) [1 nil] "abc"]))
(same [9 10] (let [n (atom 0)] [(last (map #(do (swap! n inc) %) (lazy-seq (range 10)))) @n]))
(same ["java.lang.IllegalArgumentException" "clojure.lang.ArityException"] (mapv #(try (%) (catch Throwable e (.getName (class e)))) [#(last 5) #(apply last [])]))
;; keys and vals of other maps
(same [(1) (2) nil] (let [m (java.util.HashMap. {1 2})] [(keys m) (vals m) (keys (java.util.HashMap.))]))
(same [(1) (2)] [(keys (map identity {1 2})) (vals (list (first {1 2})))])
(println "User transients OK")
