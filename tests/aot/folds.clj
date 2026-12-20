;; Reductions that become a single loop, against the closures they stand for.
(defmacro check [what expected actual]
  `(let [e# (try ~expected (catch Throwable t# [:threw (.getMessage t#)])) a# (try ~actual (catch Throwable t# [:threw (.getMessage t#)]))]
     (when-not (and (= e# a#) (= (class e#) (class a#))) (throw (ex-info (str ~what) {:expected e# :actual a#})))))
(def sources [nil [] [1] (vec (range 100)) (subvec (vec (range 100)) 7 80) (range 70) (range 5 -70 -3) '(1 2 3) (map inc (range 50)) (seq [1 2 3])
              (rest (vec (range 40))) (cons 1 [2 3]) (long-array [4 5 6]) (object-array [7 8]) (take 45 (iterate inc 3)) (lazy-seq [1 2])
              (java.util.ArrayList. [1 2 3]) (into-array Long [1 2]) #{3} (concat [1 2] (range 40)) (repeat 3 4) (take 5 (cycle [1 2]))])
(defn slow-map [f] (fn [rf] (fn ([] (rf)) ([a] (rf a)) ([a x] (rf a (f x))))))
(defn slow-filter [f] (fn [rf] (fn ([] (rf)) ([a] (rf a)) ([a x] (if (f x) (rf a x) a)))))
(doseq [[i s] (map-indexed vector sources)]
  (check (str "transduce " i) (transduce (comp (slow-map inc) (slow-filter odd?)) + 0 s) (transduce (comp (map inc) (filter odd?)) + 0 s))
  (check (str "transduce 3 " i) (transduce (comp (slow-map #(* 2 %)) (slow-filter #(> % 4))) conj s) (transduce (comp (map #(* 2 %)) (filter #(> % 4))) conj s))
  (check (str "into " i) (apply vector (map inc s)) (into [] (map inc) s))
  (check (str "into meta " i) {:m 1} (meta (into (with-meta [1] {:m 1}) (map inc) s)))
  (check (str "into set " i) (set (map #(rem % 5) s)) (into #{} (map #(rem % 5)) s))
  (check (str "into map " i) (zipmap (map identity s) (map str s)) (into {} (map (fn [x] [x (str x)])) s))
  (check (str "into list " i) (reverse (map dec s)) (into () (map dec) s))
  (check (str "mapv " i) (vec (doall (map #(vector % %) s))) (mapv #(vector % %) s))
  (check (str "filterv " i) (vec (doall (filter even? s))) (filterv even? s))
  (check (str "reduce " i) (str "x" (apply str s)) (reduce (fn [a x] (str a x)) "x" s))
  (check (str "run! " i) [nil (vec s)] (let [a (atom [])] [(run! #(swap! a conj %) s) @a]))
  (check (str "remove keep " i) (vec (keep #(when (> % 3) (- %)) (remove even? s))) (into [] (comp (remove even?) (keep #(when (> % 3) (- %)))) s))
  (doseq [n [-1 0 1 3 33 200]]
    (check (str "take " n " " i) (vec (take n (map inc s))) (into [] (comp (map inc) (take n)) s))
    (check (str "take first " n " " i) (vec (filter odd? (take n s))) (into [] (comp (take n) (filter odd?)) s))
    (check (str "take twice " n " " i) (vec (take 2 (filter odd? (take n s)))) (into [] (comp (take n) (filter odd?) (take 2)) s))))
;; A map as the source
(check "entries" {:b 2 :c 3} (into {} (filter (fn [[k v]] (> v 1))) {:a 1 :b 2 :c 3}))
(check "entries hash" (reduce + (range 100)) (reduce (fn [a [k v]] (+ a v)) 0 (zipmap (range 100) (range 100))))
(check "sorted" [[1 :a] [2 :b]] (into [] (map identity) (sorted-map 2 :b 1 :a)))
(check "record" [[:a 1] [:b 2]] (do (defrecord R [a b]) (mapv vec (->R 1 2))))
(check "string" [\a \b] (mapv identity "ab"))
;; Early ends
(check "reduced" 10 (reduce (fn [a x] (if (= x 5) (reduced a) (+ a x))) 0 (range)))
(check "reduced nil" nil (reduce (fn [a x] (reduced nil)) 0 [1 2]))
(check "reduced transduce" [[0 1 2] :end] (transduce (map identity) (fn ([a] [a :end]) ([a x] (if (= x 3) (reduced a) (conj a x)))) [] (range 10)))
(check "run! reduced" [nil 2] (let [a (atom 0)] [(run! (fn [x] (swap! a inc) (when (= x 1) (reduced 7))) (range 5)) @a]))
(check "infinite take" [1 2 3] (into [] (comp (map inc) (take 3)) (range)))
;; How far a lazy sequence is realized
(defn counted [a] (fn step [i] (lazy-seq (swap! a inc) (cons i (step (inc i))))))
(check "realized" [[0 1 2] 3] (let [a (atom 0)] [(into [] (take 3) ((counted a) 0)) @a]))
(check "realized 0" [[] 1] (let [a (atom 0)] [(into [] (take 0) ((counted a) 0)) @a]))
(check "order" [[:m 0] [:f 1] [:m 1] [:f 2] [:m 2] [:f 3]]
  (let [a (atom [])] (into [] (comp (map (fn [x] (swap! a conj [:m x]) (inc x))) (filter (fn [x] (swap! a conj [:f x]) true))) (range 3)) @a))
;; Evaluation order of the operands
(check "operands" [:f :g :init :coll] (let [a (atom []) t (fn [k v] (swap! a conj k) v)] (transduce (comp (map (t :f inc)) (filter (t :g odd?))) + (t :init 0) (t :coll [1 2])) @a))
;; Captures, shadowing, nesting, recur and destructuring
(defn shadow [x xs] (let [y 10] (mapv (fn [y] (let [x (+ x y)] (reduce (fn [a x] (+ a x y)) x xs))) xs)))
(check "shadow" [11 15 19] (shadow 1 [1 2 3]) )
(defn nest [xss] (mapv (fn [xs] (filterv (fn [x] (some #{x} (mapv (fn [z] (* z 2)) xs))) xs)) xss))
(check "nest" [[2 4] [] [6]] (nest [[1 2 3 4] [5] [3 6]]))
(check "recur in literal" [3 0 0] (mapv (fn [n] (if (> n 9) (recur (- n 10)) n)) [3 20 10]) )
(check "recur count" [0 1 3 6] (mapv (fn [n] (loop [i 0 a 0] (if (> i n) a (recur (inc i) (+ a i))))) (range 4)))
(check "closures keep their own values" [0 1 2] (mapv #(%) (mapv (fn [x] (fn [] x)) (range 3))))
(check "hint" 6.0 (reduce (fn [^double a ^long x] (+ a x)) 0.0 [1 2 3]))
(check "hint 2" [1 2] (mapv (fn ^long [^double x] (long x)) [1.5 2.5]))
(check "named" [1 2 6] (mapv (fn f [x] (if (< x 2) 1 (* x (f (dec x))))) [1 2 3]))
(check "variadic" [[1 nil] [2 nil]] (mapv (fn [x & r] [x r]) [1 2]))
(check "two arities" [1 2] (mapv (fn ([x] x) ([x y] y)) [1 2]))
(check "keyword" [1 nil 3] (mapv :a [{:a 1} {} {:a 3}]))
(check "map as function" [1 nil] (mapv {:a 1} [:a :b]))
(check "set as predicate" [1 2] (filterv #{1 2} [1 2 3]))
;; Errors
(check "throws" [:threw "x3"] (mapv (fn [x] (if (= x 3) (throw (Exception. (str "x" x))) x)) (range 5)))
(check "always throws" [:threw "no"] (run! (fn [x] (throw (Exception. "no"))) [1]))
(check "always throws, nothing" nil (run! (fn [x] (throw (Exception. "no"))) []))
(check "caught inside" [0 :bad 2] (mapv (fn [x] (try (if (= x 1) (throw (Exception. "e")) x) (catch Exception e :bad))) (range 3)))
(check "caught outside" "e1" (try (reduce (fn [a x] (if (= x 1) (throw (Exception. (str "e" x))) x)) 0 (range 3)) (catch Exception e (.getMessage e))))
(check "finally" [:caught [0 1 :f]] (let [a (atom [])] [(try (run! (fn [x] (swap! a conj x) (when (= x 1) (throw (Exception. "")))) (range 5)) (catch Exception e :caught) (finally (swap! a conj :f))) @a]))
(check "bad source" true (try (mapv inc 5) (catch Throwable e (instance? IllegalArgumentException e))))
(check "wrong arity" true (try (mapv (fn [a b] a) [1]) (catch clojure.lang.ArityException e true)))
;; Changed library functions and reducing functions
(check "with-redefs" [9 9] (with-redefs [inc (fn [x] 9)] (mapv inc [1 2])))
(check "with-redefs mapv" :m (with-redefs [mapv (fn [& _] :m)] (mapv inc [1 2])))
(check "with-redefs map" [5 5] (with-redefs [map (fn [f] (fn [rf] (fn ([a] (rf a)) ([a x] (rf a 5)))))] (into [] (map inc) [1 2])))
(check "redefined midway" [1 2 3] (mapv (fn [x] (when (= x 1) (alter-var-root #'identity identity)) x) [1 2 3]))
(deftype Own [] clojure.lang.IReduceInit (reduce [_ f init] (f (f init 1) 2)))
(check "own reduce" [[2 3] 3] [(into [] (map inc) (Own.)) (reduce (fn [a x] (+ a x)) 0 (Own.))])
;; Collections of every size and a collector while it runs
(doseq [n [31 32 33 63 64 65 1023 1024 1025 1056 1057 40000]]
  (check (str "size " n) true (= (range 1 (inc n)) (mapv inc (vec (range n)))))
  (check (str "size seq " n) true (== n (count (into [] (map str) (map inc (range n)))))))
(check "a new empty vector" [false false false false]
  [(identical? [] (mapv inc [])) (identical? [] (mapv inc nil)) (identical? [] (filterv odd? [2])) (identical? [] (into [] (map inc) []))])
;; Small and larger maps and sets, whole and left early
(defn total [xs] (reduce (fn [acc x] (if (neg? x) (reduced [:stop acc]) (+ acc x))) 0 xs))
(defn fields [m] (reduce (fn [acc [k v :as e]] (if (map-entry? e) (conj acc k v) (reduced :pair))) [] m))
(defn all [xs] (reduce (fn [acc x] (conj acc x)) [] xs))
(doseq [n [0 1 2 7 8 9 40]]
  (let [xs (range 1 (inc n)) m (into {} (map (fn [i] [i (str i)]) xs))]
    (assert (= (total (set xs)) (apply + xs)))
    (assert (= (apply hash-map (fields m)) m))
    (assert (= (all (set xs)) (vec (seq (set xs)))))
    (assert (= (all m) (vec (seq m))))))
(assert (= [[:stop 3] [nil] [[nil nil]]] [(total (let [s #{1 2 -1}] (into [] (sort-by - s)))) (all #{nil}) (all {nil nil})]) "nil") 
;; mapv over two collections asks both for an item before each call, as map does.
(def steps (atom []))
(defn step [k v] (swap! steps conj k) v)
(defn stepped [name n] (lazy-seq (step [name n] (when (pos? n) (cons n (stepped name (dec n)))))))
(defn steps-of [f] (reset! steps []) [(try (f) (catch Throwable e (class e))) @steps])
(defn pair [a b] (step [:f a b] [a b]))
(defn failing [a b] (step :f nil) (if (= a 2) (throw (IllegalStateException.)) (/ a b)))
(check "mapv two" (steps-of #(into [] (map pair (stepped :a 3) (stepped :b 2)))) (steps-of #(mapv pair (stepped :a 3) (stepped :b 2))))
(check "mapv two fails" (steps-of #(into [] (map failing (stepped :a 3) (stepped :b 3)))) (steps-of #(mapv failing (stepped :a 3) (stepped :b 3))))
(let [colls [nil [] [1 2 3] (vec (range 100)) (list 4 5) {:a 1 :b 2} (sorted-map 3 4) #{7} "abcde" (int-array [5 6]) (range 40) (range)
             (repeat 3 :x) (repeat 33 nil) (repeat false) (iterate inc 1) (map inc (range 70)) (filter odd? (range 70))
             (java.util.ArrayList. [1 2]) (java.util.HashMap. {1 2}) (cons 1 [2 3]) (subvec [1 2 3 4] 1) (next (repeat 40 :y)) (rseq [1 2 3])]
      finite? (fn [c] (not (or (identical? c (nth colls 11)) (identical? c (nth colls 14)) (identical? c (nth colls 15)))))]
  (doseq [a colls b colls :when (or (finite? a) (finite? b)) f [vector list (fn [x y] [y x])]]
    (let [r (mapv f a b)] (assert (vector? r)) (check "mapv pairs" (into [] (map f a b)) r)))
  (doseq [a colls :when (finite? a)] (check "mapv three" (into [] (map vector a (range) a)) (mapv vector a (range) a))))
(check "mapv meta" [nil false] [(meta (mapv + [1] [2])) (identical? [] (mapv + [] [1]))])
(check "mapv no collection" [ClassCastException IllegalArgumentException]
       (mapv (fn [f] (try (f) (catch Throwable e (if (instance? ClassCastException e) ClassCastException (class e))))) [#(mapv 5 [1] [2]) #(mapv + [1] 5)]))
;; What a finite repeat has left.
(doseq [n [0 1 2 31 32 33 64 65 1000] x [nil false :x]]
  (let [all (repeat n x) some (next all)]
    (doseq [s [all some (rest all) (drop 1 all) (cons 1 all) (concat all all)]]
      (let [expected (loop [s (seq s) r []] (if s (recur (next s) (conj r (first s))) r))]
        (check (str "repeat " n) [expected expected expected expected expected (count expected)]
               [(vec s) (into [] s) (mapv identity s) (reduce conj [] s) (apply vector s) (reduce (fn [c _] (inc c)) 0 s)])))))
(check "repeat reduced" [3 :done] [(reduce (fn [n _] (if (= n 3) (reduced n) (inc n))) 0 (repeat 50 :x)) (reduce (fn [_ _] (reduced :done)) (repeat 5 1))])
;; take counts down until the number is not positive.
(check "take parts" [0 0 0 0 1 1 2 3 3 50 50 2 3]
       (mapv #(count (take % (range 50))) [0.0 -1.5 -0.0 ##NaN 0.1 1.0 1.5 2.5 3.0 1e300 ##Inf 3/2 5/2]))
(check "take lazily" [[1 2] [[:t 2] [:t 1]]] (steps-of #(mapv inc (map dec (take 2.0 (map (fn [x] (step [:t (- 3 x)] x)) (iterate inc 1)))))))
(check "take unchunked" (steps-of #(vec (take 2 (stepped :c 5)))) (steps-of #(vec (take 2.0 (stepped :c 5)))))
;; count of a transient.
(defn grown [t n add] (loop [t t sizes []] (if (= (count t) n) [sizes (count (persistent! t))] (let [k (count t)] (recur (add t k) (conj sizes k))))))
(dotimes [_ 3]
  (doseq [[t add] [[#(transient []) conj!] [#(transient #{}) conj!] [#(transient {}) (fn [m i] (assoc! m i i))]] n [0 1 8 9 31 32 33 70]]
    (check (str "count transient " n) [(vec (range n)) n] (grown (t) n add))))
(check "count persisted" [IllegalAccessError IllegalAccessError]
       (mapv (fn [c] (let [t (transient c)] (persistent! t) (try (count t) (catch Throwable e (class e))))) [[1] {1 2}]))
;; The array of a map has to end with a value.
(defn thrown [f] (try (pr-str (f)) (catch Throwable e [(class e) (.getMessage e)])))
(check "odd arrays" (conj (vec (for [n [1 3 17 19]] [ArrayIndexOutOfBoundsException (str "Index " n " out of bounds for length " n)])) [IllegalArgumentException "Duplicate key: :a"])
       (mapv (fn [x] (thrown #(clojure.lang.RT/map (to-array x)))) [[:a] [:a 1 :b] (range 17) (range 19) [:a 1 :a]]))
;; Tests of the class of true, false and characters, and which values are sequences.
(defn kinds-of [x] [(instance? Throwable x) (instance? Boolean x) (instance? Character x) (instance? Comparable x) (instance? Number x) (instance? Object x)])
(deftype Sequence [] clojure.lang.ISeq (first [_] 1) (next [_] nil) (more [_] ()) (cons [_ x] nil) (count [_] 1) (empty [_] nil) (equiv [_ x] false) (seq [this] this))
(defrecord Plain [a])
(def sequences [(list 1) () (cons 1 nil) (seq [1]) (seq "a") (lazy-seq nil) (range 3) (range) (range 0.0 1.0) (repeat 2 1) (repeat 1) (iterate inc 1) (cycle [1])
                (seq {1 2}) (keys {1 2}) (seq #{1}) (map inc [1]) (seq (into clojure.lang.PersistentQueue/EMPTY [1])) (seq (int-array 1)) (rseq [1]) (next [1 2])
                (Sequence.) (seq (sorted-map 1 2)) (seq (vec (range 40))) (tree-seq seq? seq (list 1))])
(def others [nil true \a 1 2.5 "a" :a (quote a) [] [1] {} {1 2} #{} (sorted-map) (sorted-set 1) (first {1 2}) inc (atom 1) (delay 1) (Plain. 1) 1N 1/2 1M (int-array 1)
             clojure.lang.PersistentQueue/EMPTY (Object.) (transient []) (var inc) String (java.util.ArrayList.) (reduced 1) (subvec [1 2] 1)])
(dotimes [_ 3]
  (doseq [x [true false]] (assert (= [false true false true false true] (kinds-of x))))
  (assert (= [false false true true false true] (kinds-of \a)))
  (assert (= [false false false true true true] (kinds-of 1)))
  (assert (= [false false false false false false] (kinds-of nil)))
  (doseq [x sequences] (assert (seq? x)))
  (doseq [x others] (assert (not (seq? x)))))
;; Sequences of vectors and of sorted elements are compared by their runs.
(doseq [n [0 1 31 32 33 64 65 1100]]
  (let [v (vec (range n)) more (vec (range -2 n)) alike [(sort v) (sort (reverse v)) (seq v) (next (seq (into [0] v))) (drop 2 more) (nthnext more 2) (subvec more 2) (seq (subvec more 2)) (map identity v) (apply list v) (sort-by identity v)]]
    (doseq [a alike b (cons v alike)]
      (when-not (and (zero? n) (or (nil? a) (nil? b)))
        (assert (= a b)))
      (when (pos? n)
        (assert (not= (next a) b)) (assert (= (next a) (next b)))
        (assert (not= a (conj (pop v) :last))) (assert (not= (sort (conj v -1)) b))))))
(assert (= (sort [1 2]) (sort [2N 1N]) [1 2] (seq [1N 2])))
(assert (not= (sort [1.0 2.0]) (sort [1 2])))
(println "Folds OK")
