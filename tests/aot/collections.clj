(defrecord Point [x y])
(defmulti project :axis)
(defmethod project :x [p] (:x p))
(def p (map->Point {:axis :x :x 42 :y 19}))
(def x (project p))
(require '[clojure.string :as str])

(defn nth-or [xs i d] (nth xs i d))
(defn at [xs i] (nth xs i))
(let [seen (atom 0)
      chars (lazy-seq (swap! seen inc) (seq "aéλ"))
      tail (cons nil chars)]
  (assert (= 4 (count tail)))
  (assert (= 3 (count chars)))
  (assert (= 1 @seen))
  (assert (= 2 (count (drop 3 "abλéδ"))))
  (assert (= 3 (count (drop 4 "abcλéδζ"))))
  (assert (= 100001 (count (cons 0 (range 100000)))))
  (assert (= 63 (count (next (map inc (range 64))))))
  (assert (= :failed (try (count (cons 0 (lazy-seq (throw (Exception. "stop")))))
                          (catch Exception _ :failed)))))
(let [ks (vec (range -20 45))
      m (into (sorted-map) (map (fn [i] [i (* i 2)]) (reverse ks)))
      s (into (sorted-set) ks)
      rev (into (sorted-set-by >) ks)
      steps (atom [])
      entries (next (seq m))]
  (assert (= ks (reduce conj [] s) (reduce conj [] (keys m))
             (reduce conj [] (rseq rev))
             (reduce-kv (fn [a k _] (conj a k)) [] m)))
  (assert (= (mapv #(* 2 %) ks) (reduce conj [] (vals m))))
  (assert (= (reverse ks) (reduce conj [] rev) (reduce conj [] (rseq s))))
  (assert (= (vec (drop 2 (reverse ks))) (reduce conj [] (nnext (rseq s)))))
  (assert (= (vec (range 10 45)) (reduce conj [] (subseq s >= 10))))
  (assert (= (reduce + ks) (reduce + s) (reduce + 0 (keys m))))
  (assert (= 0 (reduce + (sorted-set))))
  (assert (= 123 (reduce + 123 (sorted-set))))
  (assert (= (vec entries) (reduce conj [] entries)))
  (assert (identical? (first entries) (reduce (fn [_ x] (reduced x)) nil entries)))
  (assert (= -18 (reduce-kv (fn [_ k _] (swap! steps conj k) (when (= k -18) (reduced k))) nil m)))
  (assert (= [-20 -19 -18] @steps))
  (assert (= :boom (try (reduce (fn [_ x] (when (= x 10) (throw (Exception. "stop")))) 0 rev)
                         (catch Exception _ :boom))))
  (assert (= 4611686018427387904 (reduce + (sorted-set 1 4611686018427387903))))
  (assert (= :overflow (try (reduce + (sorted-set 1 Long/MAX_VALUE))
                            (catch ArithmeticException _ :overflow)))))
(defn named-count [k] (+ (count (name k)) (count (namespace k))))
(defn part-count [k] (+ (count (.getName k)) (count (.getNamespace k))))
(defn sum-names [xs] (reduce (fn [n x] (+ n (named-count x) (part-count x))) 0 xs))
(let [ks [:thing :one/two 'x 'abc/def (keyword "λ" "CAFÉ")]]
  (assert (= 46 (sum-names ks)))
  (assert (= 14 (with-redefs [name (fn [_] "xxxxx")] (sum-names [:one/two]))))
  (assert (= 9 (with-redefs [namespace (fn [_] nil)] (sum-names [:one/two]))))
  (assert (= 12 (sum-names [:one/two]))))
(let [owner (vec (range 1100)) view (subvec owner 30 1080)
      entry (first {:x 5}) xs (with-meta [1 2] {:tag true})]
  (assert (= [:x 5 :out] [(at entry 0) (at entry 1) (nth-or entry 2 :out)]))
  (assert (= [31 1024 1079 :out :out] [(at view 1) (at view 994) (at view 1049)
                                        (nth-or view -1 :out) (nth-or view 1050 :out)]))
  (assert (= :miss (try (at xs 2) (catch IndexOutOfBoundsException _ :miss))))
  (assert (= :new (with-redefs [nth (fn [_ _] :new)] (at xs 1))))
  (assert (= [1 2 3] (into xs (list 3)) (into xs [3])))
  (assert (= {:tag true} (meta (into xs (list 3))) (meta (into xs [3]))))
  (assert (= (vec (range 30 1081)) (into view [1080])))
  (assert (= (vec (range 1100)) owner)))

(let [q (into clojure.lang.PersistentQueue/EMPTY (range 70))
      v (vec (range 70))
      view (subvec (vec (range -5 77)) 5 75)]
  (assert (= v q view (apply list v)))
  (assert (= (hash v) (hash q) (hash view) (hash (seq v))))
  (assert (= (hash (pop q)) (hash (subvec v 1))))
  (assert (= (hash (conj q 70)) (hash (range 71))))
  (assert (not= q (range 71)))
  (assert (not= v (conj (apply list v) 0))))
(doseq [m [(into {} (map (fn [i] [i (- i)]) (range 1200)))
           (set (range 1000)) {:a 1 :b 2} {} #{}]]
  (assert (= (first m) (first (seq m)))))

(assert (= "-9223372036854775808" (str Long/MIN_VALUE)))
(assert (= "n=9223372036854775807" (str "n=" Long/MAX_VALUE)))
(assert (= ":x/yx/yA0" (str :x/y 'x/y \A 0)))
(assert (= "a|b|ç" (str/join "|" (subvec ["skip" "a" "b" "ç"] 1))))
(assert (= "a::7::β" (str/join "::" ["a" 7 "β"])))
(assert (= "x!x" (with-redefs [str (fn [s] (if (= s ",") "!" "x"))] (str/join "," ["a" "b"]))))
(defn append-any [^StringBuilder b x] (.append b x))
(let [sb (StringBuilder. 1) old (.toString (append-any sb "one"))]
  (assert (identical? sb (append-any sb " two")))
  (assert (= "one" old))
  (assert (= "one two3λ😀" (.toString (append-any (append-any sb 3) "λ😀"))))
  (assert (= "mixed" (.toString (.append (StringBuffer.) "mixed")))))
(let [s "abcd😀eÉfg" b (StringBuilder.)]
  (assert (= 9 (count (seq s))))
  (assert (= 4 (count (drop 5 s))))
  (assert (= "ABCD😀EÉFG" (.toUpperCase s)))
  (assert (= "abcd😀eéfg" (str/lower-case s)))
  (assert (.equalsIgnoreCase "AbC-10" "aBc-10"))
  (assert (.equalsIgnoreCase "Île" "île"))
  (assert (= "😀" (.trim "  😀  ")))
  (assert (= "ABCD[YZ]_" (.toUpperCase "aBcD[yZ]_")))
  (assert (= "a" (.toString (.append b "a"))))
  (assert (= "a😀BC" (.toString (.append (.append b "😀") "BC"))))
  (assert (= (hash s) (hash (str "abcd" "😀" "eÉfg")))))
(defn check []
  (assert (= 42 x))
  (assert (= 42 (reduce + 0 (reify clojure.lang.IReduceInit
                              (reduce [_ f init] (f (f init 35) 7))))))
  (let [m (java.util.TreeMap. {3 6 1 2 4 8 2 4})
        view (.subMap m 2 4)
        backwards (.descendingMap view)
        e (.firstEntry backwards)]
    (.put m 3 9)
    (assert (= 6 (val e)))
    (assert (= [3 2] (vec (keys backwards))))
    (.setValue (first view) 10)
    (assert (= 19 (reduce-kv (fn [x _ v] (+ x v)) 0 view)))
    (.clear view)
    (assert (= {1 2 4 8} m)))
  (let [xs (vec (range 2000)) s (subvec (subvec xs 700 750) 9 42)]
    (assert (= (range 709 743) (conj s 742)))
    (assert (= 711 (nth s 2)))
    (assert (= 742 (nth xs 742)))))
(check)

(defn check-transients []
  (let [seed (into {} (map (fn [n] [n n])) (range 2500))
        left (transient seed) right (transient seed)]
    (dotimes [n 1000]
      (assoc! left n (- n))
      (dissoc! right n))
    (assoc! left "Aa" :left "BB" :right)
    (assert (= :left (left "Aa")))
    (assert (= :right (left "BB")))
    (dissoc! left "Aa")
    (let [a (persistent! left) b (persistent! right)]
      (System/gc)
      (assert (= 2501 (count a)))
      (assert (= 1500 (count b)))
      (assert (= [nil :right] [(a "Aa") (a "BB")]))
      (assert (= [999 -999 nil] [(seed 999) (a 999) (b 999)]))
      (assert (= :expired (try (count left) (catch IllegalAccessError _ :expired))))
      (assert (= (- 500) (get (persistent! (assoc! (transient a) 1 1000)) 500)))
      (assert (= -1 (a 1)))))
  (let [front (vec (range 49))
        t (transient front)]
    (dotimes [n 200] (conj! t (+ 49 n)))
    (assoc! t 0 :a 248 :b)
    (assert (= [:a 49 :b] [(nth t 0) (get t 49) (t 248)]))
    (assert (= 248 (count (persistent! (pop! t)))))
    (assert (= 0 (first front)))))
(check-transients)
(defn check-tree-boundaries []
  (let [xs (vec (range 2200))]
    (doseq [n [0 1 31 32 33 1023 1024 1025 2048 2199]]
      (let [left (subvec xs n) right (subvec xs 0 n)
            rotated (into left right)]
        (assert (= 2200 (count rotated)))
        (assert (= (reduce + xs) (reduce + rotated)))
        (assert (= (vec (concat left right)) rotated))))
    (assert (= 7/2 (reduce + [1 2 1/2])))
    (assert (= 42 (with-redefs [+ (fn [_ _] 42)] (reduce + [1 2]))))))
(check-tree-boundaries)

;; Unique constants per site. Only the immutable branches can be shared.
(defn literal-a [] {:path ['user :x] :options #{:safe :fast}})
(defn literal-b [] {:path ['user :x] :options #{:safe :fast}})
(assert (= (literal-a) (literal-b)))
(assert (identical? (literal-a) (literal-a)))
(assert (not (identical? (literal-a) (literal-b))))
(def hits (atom 0))
(defn dynamic-literal [] {:path [:id (swap! hits inc)] :flags #{1 2}})
(assert (= [:id 1] (:path (dynamic-literal))))
(assert (= [:id 2] (:path (dynamic-literal))))
(let [q (java.util.PriorityQueue. [7 1 5 2 3]) it (.iterator q)]
  (while (.hasNext it)
    (when (odd? (.next it)) (.remove it)))
  (assert (= [2 nil] [(.poll q) (.poll q)])))
(let [a (proxy [java.util.AbstractList] [] (size [] 4) (get [i] (* i i)))
      prefix (.spliterator a)]
  (assert (= 4 (.estimateSize prefix)))
  (assert (= [0 1 4 9] (vec (.toList (.stream a))))))
(let [values (java.util.ArrayList. [0 1]) tail (.spliterator values)]
  (.add values 2)
  (assert (= 3 (.getExactSizeIfKnown tail)))
  (let [prefix (.trySplit tail)]
    (assert (= [0] (vec (iterator-seq (java.util.Spliterators/iterator prefix)))))
    (.add values 3)
    (assert (= :changed
               (try (.tryAdvance tail (reify java.util.function.Consumer (accept [_ x])))
                    (catch java.util.ConcurrentModificationException _ :changed))))))
(let [v (String. "value") a (String. "key") b (String. "key")
      id (doto (java.util.IdentityHashMap.) (.put a v) (.put b 5))]
  (assert (= 2 (.size id)))
  (assert (false? (.remove id a (String. "value"))))
  (assert (.remove id a v))
  (assert (= 5 (.get id b))))
(defn populate! [m keep]
  (.put m keep 100)
  (dotimes [i 200] (.put m (Object.) i)))
(let [m (java.util.WeakHashMap.) key (Object.)]
  (populate! m key)
  (System/gc)
  (assert (= 100 (.get m key)))
  (assert (< (.size m) 200)))
(let [b (java.util.BitSet.)]
  (.set b 61 131)
  (.clear b 64 128)
  (.flip b 129)
  (assert (= [61 62 63 128 130] (vec (.toArray (.stream b)))))
  (assert (= b (java.util.BitSet/valueOf (.toByteArray b))))
  (assert (= b (java.util.BitSet/valueOf (.toLongArray b))))
  (assert (= "{0, 1, 2, 67}" (str (.get b 61 129))))
  (assert (= 63 (.previousSetBit b 127)))
  (assert (= 129 (.nextClearBit b 128))))
(let [j (doto (java.util.StringJoiner. " / " "[" "]") (.add "é") (.add "雪"))]
  (.merge j j)
  (assert (= "[é / 雪 / é / 雪]" (str j))))
(let [m (java.util.EnumMap. java.util.concurrent.TimeUnit)
      keys (.keySet m) entries (.entrySet m)
      a java.util.concurrent.TimeUnit/HOURS b java.util.concurrent.TimeUnit/DAYS]
  (.put m b 2)
  (.put m a 1)
  (assert (identical? keys (.keySet m)))
  (assert (= [a b] (vec keys)))
  (.setValue (first entries) 4)
  (assert (= 4 (.get m a)))
  (assert (= [a b] (vec (java.util.EnumSet/range a b))))
  (assert (= 7 (count (java.util.EnumSet/allOf java.util.concurrent.TimeUnit)))))
(let [c (java.util.Collections/nCopies 2000000000 :x)]
  (assert (= 2000000000 (count c)))
  (assert (= :x (.get c 1999999999)))
  (assert (= [:x :x :x :x] (vec (.subList c 0 4)))))
(let [^java.util.function.Predicate p even? ^java.util.function.Predicate q pos?
      ^java.util.function.Function f inc ^java.util.function.Function g str]
  (assert (= [true false] [(.test (.and p q) 2) (.test (.and p q) -2)]))
  (assert (= "2" (.apply (.andThen f g) 1))))
(let [a (into-array ["a" "b"]) b (object-array ["a" "b"])]
  (assert (instance? (class b) a))
  (assert (java.util.Arrays/deepEquals (object-array [a]) (object-array [b])))
  (assert (= 1 (java.util.Arrays/binarySearch a "b")))
  (assert (= -2 (java.util.Arrays/binarySearch (long-array [4 6]) 5)))
  (assert (= [3 2 1] (sort (.reversed compare) [1 3 2]))))
(let [a (object-array 2)]
  (aset a 0 a)
  (assert (= "[[...], null]" (java.util.Arrays/deepToString a))))
(doseq [xs [(range 23) (range -12 71 4) (range 13 -30 -3)
            (range -2147483648 -2147483630 3) (range 2147483648 2147483641 -2)]]
  (assert (= (reduce + xs) (reduce (fn [a b] (+ a b)) 0 xs)))
  (assert (= (reduce + 4611686018427387903 xs)
             (reduce (fn [a b] (+ a b)) 4611686018427387903 xs))))
(assert (= :overflow (try (reduce + (range 9223372036854775805 9223372036854775807))
                          (catch ArithmeticException _ :overflow))))
(assert (= -10 (with-redefs [+ -] (reduce + 0 (range 5)))))

;; Realizing one chunk must not realize the next. Re-reading the sequence
;; reuses the first chunk and reduced stops before any additional calls.
(let [seen (atom [])
      mapped (map (fn [x] (swap! seen conj x) x) (range 70))
      kept (filter odd? mapped)]
  (assert (not (realized? mapped)))
  (assert (= 1 (first kept)))
  (assert (= (range 32) @seen))
  (assert (= 1 (reduce (fn [_ x] (reduced x)) nil kept)))
  (assert (= (range 32) @seen))
  (assert (= (range 1 70 2) (vec kept)))
  (assert (= (range 70) @seen)))
(let [seen (atom 0)
      xs (map (fn [x] (if (= 1 (swap! seen inc)) (throw (Exception. "retry")) x))
              (list :ok))]
  (assert (= :failed (try (first xs) (catch Exception _ :failed))))
  (assert (= :ok (first xs) (first xs)))
  (assert (= 2 @seen)))
;; An element that filter or keep has passed is not looked at again after an error.
(doseq [source [(list 1 2 3 4 5 6) (rseq [6 5 4 3 2 1]) (iterate inc 1) [1 2 3 4 5 6]] make [filter keep]]
  (let [seen (atom [])
        xs (make (fn [x] (swap! seen conj x)
                   (if (and (= x 3) (= 1 (count (filterv #{3} @seen)))) (throw (Exception. "once")) (if (> x 4) true (if (= make keep) nil false))))
                 source)]
    (assert (= :failed (try (first xs) (catch Exception _ :failed))))
    (assert (= (if (= make keep) true 5) (first xs)))
    (assert (= (if (vector? source) [1 2 3 1 2 3 4 5 6] [1 2 3 3 4 5]) @seen))))
;; map over two collections takes one element of each at a time.
(let [seen (atom []) look (fn [k] (fn [x] (swap! seen conj [k x]) x))
      xs (map (fn [a b] (swap! seen conj [:f a b]) [a b]) (map (look :a) (list 1 2 3)) (map (look :b) (list 4 5)))]
  (assert (= [] @seen))
  (assert (= [1 4] (first xs)))
  (assert (= [[:a 1] [:b 4] [:f 1 4]] @seen))
  (assert (= [[1 4] [2 5]] xs))
  (assert (= 2 (count (filter #(= :f (first %)) @seen)))))
(assert (= [] (map vector [1 2] nil) (map vector nil [1 2])))
(assert (= "Divide by zero" (try (doall (map / [1 2] [1 0])) (catch ArithmeticException e (ex-message e)))))
(assert (= 100000 (count (map vector (range 100000) (iterate inc 0)))))
(assert (= [9 6 3] (filter #(zero? (rem % 3)) (rseq (vec (range 1 11))))))
(assert (= [[10 9 8] [] [1]] (mapv #(vec (filter % (rseq (vec (range 1 11))))) [#(> % 7) neg? #(= 1 %)])))
(assert (= [:a] (keep #{:a} (rseq [:a :b :c]))))
(assert (= 1000 (first (filter #(= 1000 %) (iterate inc 0)))))
(assert (= [100 200] (take 2 (keep #(when (zero? (rem % 100)) %) (iterate inc 1)))))
; A sequence goes on with the function that began it.
(assert (= [:old 3] (let [xs (filter #(= % 3) (list 1 2 3))] (with-redefs [filter (fn [_ _] [7])] [:old (first xs)]))))
(let [xs (map inc (list 1 2 3))]
  (assert (= [2 3 4] (with-redefs [map (fn [_ _] [:tail])] (vec xs)))))
(assert (= [4 6] (vec (apply map + [[1 2] [3 4]]))))
(assert (= [9 12] (vec (apply map + [[1 2] [3 4] [5 6]]))))
(assert (= (range 45) (take 45 (apply concat (map list (range))))))
(assert (= [1 2 3] (take 3 (iterate inc 1))))
(assert (= [1 2 3] (take-while #(< % 4) (iterate inc 1))))
(assert (= [1 3 5] (filter odd? (range 1 7))))
(assert (= [2 4 6] (into [] (comp (map inc) (filter even?) (take 3)) (range 100))))
(let [s (name :x/abcé) a (symbol s) b (symbol s)]
  (assert (= 4 (count s) (count (name b))))
  (assert (not (identical? a b)))
  (assert (= a b (symbol (str "abc" "é"))))
  (assert (= (hash a) (hash b) (hash (symbol nil "abcé"))))
  (assert (= 7 (get {a 7} b))))
(let [s (name (symbol "ns" "a/b"))]
  (assert (= 3 (count s)))
  (assert (= "a" (namespace (symbol s))))
  (assert (= "b" (name (symbol s)))))

(defn probe [m k] [(get m k) (get m k :missing) (contains? m k)])
(doseq [m [{:x nil} {:x false} (sorted-map :x nil) #{:x} (conj (set (range 24)) :x)]]
  (let [expected (if (set? m) :x (:x m))]
    (assert (= [expected expected true] (probe m :x)))
    (assert (= [nil :missing false] (probe m :no)))))
(let [v (subvec [4 nil 2] 1)]
  (assert (= [nil nil true] (probe v 0)))
  (assert (= [nil nil true] (probe v 4294967296)))
  (doseq [k [-1 2 0.0]] (assert (= [nil :missing false] (probe v k)))))
(assert (= [:two :three :other]
           (with-redefs [get (fn ([_ _] :two) ([_ _ _] :three)) contains? (fn [_ _] :other)]
             (probe {:a 1} :a))))
(doseq [m [{} #{1 2 3} {0 1 2 3} #{nil} #{}]]
  (assert (= (vec (seq m)) (reduce conj [] m)))
  (assert (= (first (seq m)) (reduce (fn ([] nil) ([l _] (reduced l))) m))))
(defn as-symbol [k]
  (if-let [ns (namespace k)] (symbol ns (name k)) (symbol (name k))))
(defn symbol-hashes [ks]
  (reduce (fn [a k] (unchecked-add a (hash (as-symbol k)))) 0 ks))
(defn matching-names [ks]
  (reduce (fn [a k] (if (= k (as-symbol k)) (inc a) a)) 0 ks))
(let [ks [:a :b/c :λ/π 'a (symbol "a/b" "c") (symbol nil "x/y")]
      syms ['a 'b/c 'λ/π 'a (symbol "a/b" "c") 'x/y]]
  (assert (= syms (mapv as-symbol ks)))
  (assert (= 2 (matching-names ks)))
  (assert (not (identical? (as-symbol :key) (as-symbol :key))))
  (assert (= (reduce + (map hash syms)) (symbol-hashes ks)))
  (assert (= 'q/other (with-redefs [name (fn [_] "other")] (as-symbol :q/name))))
  (assert (= 42 (with-redefs [hash (fn [_] 7)] (symbol-hashes ks))))
  (assert (= 0 (with-redefs [as-symbol (fn [_] nil)] (symbol-hashes ks)))))
;; An unboxed reduction may use values from its enclosing function.
(defn weighted [xs scale bias] (reduce (fn [a i] (+ a (* scale i) bias)) 0 xs))
(assert (= 32220 (weighted (vec (range 180)) 2 0)))
(assert (= 12.0 (weighted [1 2 3] 1.5 1)))
(assert (= 40 (weighted [1 2 3 4] 2 5)))
(assert (= 0 (weighted [] nil nil)))
(assert (= :overflow (try (weighted [Long/MAX_VALUE] 2 0) (catch ArithmeticException _ :overflow))))
(defn hits [m ks]
  [(reduce (fn [a k] (if (get m k) (inc a) a)) 0 ks)
   (reduce (fn [a k] (if (contains? m k) (inc a) a)) 0 ks)
   (reduce (fn [a k] (if (m k) (inc a) a)) 0 ks)
   (reduce (fn [a k] (if (k m) (inc a) a)) 0 ks)])
(let [m {:a false :b nil :c 0} ks [:a :b :c :d]]
  (assert (= [1 3 1 1] (hits m ks)))
  (assert (= [2 2 2 2] (hits #{:a :b} ks)))
  (assert (= [2 4 2 2] (hits (assoc m 'x 1) (conj ks 'x))))
  (assert (= [4 3 1 1] (with-redefs [get (fn [_ _] true)] (hits m ks))))
  (let [calls (atom 0)
        sorted (into (sorted-map-by (fn [a b] (swap! calls inc) (compare a b))) m)]
    (reset! calls 0)
    (assert (= [1 3 1 1] (hits sorted ks)))
    (let [n @calls]
      (reset! calls 0)
      (assert (= [1 3 1 1] (hits sorted (seq ks))))
      (assert (= n @calls)))))
(defn string-methods [s t]
  [(.startsWith s t) (.endsWith s t) (.contains s t)
   (.indexOf s t) (.lastIndexOf s t)
   (.equals s t) (.equalsIgnoreCase s t) (.compareTo s t)
   (.isBlank s) (.trim s) (.toUpperCase s) (.toLowerCase s)])
(assert (= [true true true 0 3 false false 3 false "éx éx" "ÉX ÉX" "éx éx"]
           (string-methods "éx éx" "éx")))
(assert (= [true true true 0 0 true true 0 true "" "" ""] (string-methods "" "")))
(assert (= [false false false -1 -1 false true -32 false "ABC" "ABC" "abc"]
           (string-methods "ABC" "abc")))
(assert (= 2 (.lastIndexOf "a\u0000a\u0000" "a\u0000")))
(assert (= 1 (.lastIndexOf "banana" "ana" 2)))
(assert (= 1 (.indexOf "abc" (int \b))))
(assert (= "é" (.substring "aéb" 1 2)))
(assert (= :invalid (try (.substring "abc" 2 1) (catch IndexOutOfBoundsException _ :invalid))))
(assert (= "b" (.substring (StringBuilder. "abc") 1 2)))
(assert (= 1 (.compareTo (long 7) (long 2))))

(defn append-each [^StringBuilder b xs]
  (reduce (fn [_ x] (.append b x)) :empty xs))
(defn append-acc [b xs]
  (reduce (fn [^StringBuilder acc x] (.append acc x)) b xs))
(let [parts (mapv #(str % "-") (range 107))
      xs (subvec parts 31 102)
      a (StringBuilder. 1) b (StringBuilder. 1) c (StringBuilder. 1)]
  (assert (= :empty (append-each a [])))
  (assert (identical? b (append-acc b [])))
  (assert (= "" (.toString a)))
  (assert (identical? a (append-each a xs)))
  (assert (identical? b (append-acc b xs)))
  (doseq [x xs] (.append c x))
  (assert (= (.capacity c) (.capacity a) (.capacity b)))
  (assert (= (.toString c) (.toString a) (.toString b)))
  (assert (= :changed (with-redefs [reduce (fn [_ _ _] :changed)] (append-each a ["no"]))))
  (assert (= (.toString c) (.toString a))))
(let [b (StringBuilder.) n (atom 0)
      obj (reify Object (toString [_] (swap! n inc) "X"))]
  (assert (= "aXβnull42" (.toString (append-each b ["a" obj "β" nil 42]))))
  (assert (= 1 @n))
  (assert (= "aXβnull42z😀!" (.toString (append-acc b ["z" "😀" "!"])))))

(defn sum-units [^String s]
  (loop [i 0 acc 0]
    (if (< i (.length s))
      (recur (inc i) (+ acc (int (.charAt s i))))
      acc)))
(defn fold-units [xs]
  (reduce (fn [acc s] (+ acc (sum-units s))) 0 xs))
(let [xs (mapv str (range 1025))]
  (assert (= (reduce + (map sum-units xs)) (fold-units xs)))
  (assert (= 1025 (with-redefs [sum-units (fn [_] 1)] (fold-units xs))))
  (assert (= (+ 97 233 955) (fold-units ["a" "" "é" "λ"])))
  ;; The general path follows Jolt's code-point indexing for strings.
  (assert (= (+ 97 233 955 128512) (fold-units ["a" "" "é" "λ😀"]))))

(defn change-entry [m k v] (assoc m k v))
(defn prepend [l x] (conj l x))
(defn inspect-stack [l] [(peek l) (pop l)])
(let [l (with-meta '(1 2 3) {:a 1})]
  (assert (= [1 '(2 3)] (inspect-stack l)))
  (assert (= {:a 1} (meta (prepend l 0))))
  (assert (= [nil nil] (inspect-stack nil)))
  (assert (= [2 [1]] (inspect-stack [1 2])))
  (assert (= :empty (try (inspect-stack '()) (catch IllegalStateException _ :empty))))
  (assert (= :bad (try (change-entry [1] 3 2) (catch IndexOutOfBoundsException _ :bad))))
  (assert (= [:peeked :popped] (with-redefs [peek (constantly :peeked) pop (constantly :popped)]
                                (inspect-stack l))))
  (assert (= :changed (with-redefs [assoc (constantly :changed)] (change-entry {} :x 42))))
  (assert (= :changed (with-redefs [conj (constantly :changed)] (prepend l 42)))))
;; some asks for one value after the other and stops at the first true answer
(defn asked [pred coll] (let [log (atom [])] [(some (fn [x] (swap! log conj x) (pred x)) coll) @log]))
(assert (= [[:b [\a \b]] [nil [\a \c]] [nil []] [nil []]]
           [(asked #(when (= \b %) :b) "abc") (asked #{\b} "ac") (asked identity "") (asked identity nil)]))
(assert (= [[3 [nil false 3]] [nil [nil false]] [nil []]] [(asked identity [nil false 3 4]) (asked identity [nil false]) (asked identity [])]))
(assert (= [\é \, nil nil 1 nil :v nil] [(some #{\é} "caf\u00e9") (some #{\, \" \return \newline} "a,b") (some #{\, \"} "plain") (some #{nil false} [nil false])
                                         (some {:a 1} [:b :a]) (some {:a nil} [:a]) (some (sorted-map \b :v) "ab") (some #{:x} [:y])]))
(assert (= [2 3 4 [:a 1] nil 9] [(some #{2} '(1 2)) (some #{3} (range 5)) (some #(when (> % 3) %) (map inc (range))) (some #(when (= 1 (val %)) %) {:b 2 :a 1})
                                 (some #{7} #{1 2}) (some #{9} (subvec (vec (range 40)) 5 12))]))
(assert (= [:arithmetic :cast :illegal] [(try (some #(/ 1 %) [0]) (catch ArithmeticException _ :arithmetic))
                                         (try (some (sorted-map 1 2) "a") (catch ClassCastException _ :cast))
                                         (try (some identity 5) (catch IllegalArgumentException _ :illegal))]))
(assert (= :a (some :k [{} {:k :a}])))
;; Characters are only equal to the same character
(assert (= [nil 1 nil nil] [({"a" 1} \a) ({\a 1} \a) ({97 1} \a) ({'a 1} \a)]))
;; Metadata on literals: each evaluation makes its own value
(defn located [a b m] (with-meta [a b] m))
(defn mapped [a m] (with-meta {:a a} m))
(let [m {:k 1} x (located 1 2 m) y (located 1 2 nil) z (mapped 3 m)]
  (assert (= [[1 2] {:k 1} [1 2] nil {:a 3} {:k 1}] [x (meta x) y (meta y) z (meta z)]))
  (assert (identical? m (meta x)))
  (assert (= [{:n 1 :k nil} {:k 1} nil] [(meta (vary-meta x assoc :n 1 :k nil)) (meta x) (meta (with-meta x nil))])))
(defn constant [m] (with-meta [1 2] m))
(assert (= [{:a 1} nil {:b 2}] (mapv meta [(constant {:a 1}) (constant nil) (constant {:b 2})])))
(assert (= [{:o 1} {:s 1}] [(meta (located 1 2 (sorted-map :o 1))) (meta (mapped 1 (into (sorted-map) {:s 1})))]))
(assert (= [:cast :cast] (map #(try (% ) (catch ClassCastException _ :cast)) [#(located 1 2 5) #(mapped 1 "x")])))
(assert (= [:changed [1 2]] [(with-redefs [with-meta (constantly :changed)] (located 1 2 nil)) (located 1 2 nil)]))
(assert (= [{:r 1} 3] (let [v (with-meta [1 2 (inc 2)] {:r 1})] [(meta v) (peek v)])))
;; A keyword held by a var or a local is asked like one in the source
(def field :tag)
(defn ask [f x] [(f x) (field x) (field x :none)])
(defrecord Tagged [tag])
(assert (= [[1 1 1] [nil nil :none] [nil nil :none] [nil nil :none] [nil nil :none] [nil nil :none] [2 2 2] [3 3 3] [nil nil :none]]
           (mapv #(ask :tag %) [{:tag 1} {} "text" [1 2] '(1 2) nil (->Tagged 2) (into (sorted-map) {:tag 3}) 7])))
(assert (= [\b nil 2 nil] [(get "abc" 1) (get "abc" :a) (get [1 2] 1) (get '(1 2) 1)]))
(assert (= [true false true] (let [f (fn [& args] args)] [(= (f 1 2) '(1 2)) (= (f 1 2) '(1 2 3)) (= (hash (f 1 2)) (hash [1 2]))])))
;; mapcat takes as many elements as apply of concat
(defn taken [coll]
  (let [n (atom 0) r (mapcat (fn [x] (swap! n inc) (list x x)) coll) before @n early (realized? r) one (first r) used @n]
    (dorun (take 3 r)) [before early one used (count r) @n]))
(assert (= [[0 false nil 0 0 0] [0 false nil 0 0 0] [0 false nil 0 0 0] [1 false 1 1 2 1] [2 false 1 2 4 2] [3 false 1 3 6 3] [5 false 1 5 10 5] [32 false 0 32 80 40] [4 false 1 4 12 6]]
           (mapv taken [[] nil () [1] [1 2] [1 2 3] [1 2 3 4 5] (range 40) '(1 2 3 4 5 6)])))
(assert (= [4 [0 0 1 1 2]] (let [n (atom 0) r (mapcat (fn [x] (swap! n inc) [x x]) (iterate inc 0))] [@n (take 5 r)])))
(assert (= [[1 :a 2 :b] [1 1 2 2] () [1 2 3]] [(mapcat list [1 2] [:a :b]) (into [] (mapcat #(list % %)) [1 2]) (mapcat identity [nil [] {}]) (mapcat seq [[1] nil [2 3]])]))
(assert (= [:arithmetic :illegal [1]] [(try (mapcat #(/ 1 %) [0]) (catch ArithmeticException _ :arithmetic)) (try (mapcat list 5) (catch IllegalArgumentException _ :illegal))
                                       (take 1 (mapcat (fn [x] (lazy-seq (when (= x 2) (throw (Exception. "late"))) [x])) [1 2]))]))
(assert (= [[1 2] clojure.lang.LazySeq] [(apply mapcat list [[1 2]]) (class (mapcat list []))]))
;; A call site remembers where a keyword is in a small map.
(defn part [m] [(:b m) (get m :b :none) (:b m 7)])
(defrecord Parted [a b])
(dotimes [_ 3]
  (assert (= [[2 2 2] [3 3 3] [nil :none 7] [nil nil nil] [5 5 5] [6 6 6] [nil :none 7] [8 8 8] [nil :none 7]]
             (mapv part [{:a 1 :b 2} {:b 3} {:a 1} {:a 1 :c 2 :b nil} (zipmap [:x :y :z :b] [1 2 3 5]) (->Parted 1 6) nil
                         (assoc (zipmap (map (comp keyword str) (range 40)) (range)) :b 8) {}]))))
(assert (= [[0 0 0] [nil :none 7]] [(part (sorted-map :a 1 :b 0)) (part [1 2])]))
(assert (= (repeat 8 [2 4]) (pmap (fn [_] (last (repeatedly 5000 (fn [] [(first (part {:a 1 :b 2})) (first (part {:b 4 :a 1}))])))) (range 8))))
;; assoc of several keys, apply of long vectors and equality of lists
(let [m (with-meta {:a 1 :b 2} {:m 1}) same (assoc m :a 1 :b 2)]
  (assert (identical? m same))
  (assert (= [{:a 3 :b 4} {:a 1 :b 5 :c 6} {:a 1 :b 2 :c 2} {:a 9 :b 2} {:m 1} {:a 1 :b 2} 3]
             [(assoc m :a 3 :b 4) (assoc m :c 6 :b 5) (assoc m :c 1 :c 2) (assoc m :a 3 :a 9) (meta (assoc m :c 1 :d 2)) m (count (assoc m :c 1 :c 2))]))
  (assert (= [[:a :b :d :c] (zipmap (range 12) (range 12)) {:x 1 :y 2} {"k" 2 "l" 3}]
             [(keys (assoc m :d 4 :c 3 :d 5)) (assoc {0 0 1 1 2 2 3 3 4 4 5 5 6 6} 7 7 8 8 9 9 10 10 11 11) (assoc nil :x 1 :y 2) (assoc {"k" 1} (str "k") 2 "l" 3)]))
  (assert (= [:a 1 :b 2 :c 3] (mapcat identity (assoc m :c 3 :b 2)))))
(doseq [n [0 1 31 32 33 64 100 1100]]
  (let [v (vec (range n)) want (apply str (map str v)) f (fn [& xs] (reduce + 0 xs))]
    (assert (= want (apply str v) (apply str (seq v)) (apply str (lazy-seq v)) (apply str (subvec (into [0] v) 1))))
    (assert (= (subs want (min 1 n)) (apply str (rest v)) (apply str (drop 1 v))))
    (assert (= (reduce + 0 v) (apply f v) (apply + (map identity v))))))
(assert (= [true false false true true false true]
           [(= (list 1 "a" [2]) (list 1 (str "a") (list 2))) (= (list 1 2) (list 1 3)) (= (list 1 2) (list 1 2 3)) (= () (list))
            (= (cons 1 (list 2)) (list 1 2)) (= (list nil) (list false)) (= (hash (list 1 2 nil)) (hash [1 2 nil]))]))
;; comparators of arrays, and bytes of short texts
(defn sorted [f xs] (let [a (object-array xs)] (java.util.Arrays/sort a f) (vec a)))
(assert (= [[1 2 3] [3 2 1] [1 2 3] [3 2 1] [1 2 3] [3 2 1]]
           [(sorted compare [3 1 2]) (sorted #(compare %2 %1) [3 1 2]) (sorted < [3 1 2]) (sorted (fn [a b] (> a b)) [3 1 2])
            (sorted (fn [a b] (if (< a b) -1.5 1.5)) [3 1 2]) (sort (fn [a b] (- (long b) (long a))) [3 1 2])]))
(assert (= :thrown (try (sorted (fn [a b] (throw (IllegalStateException. "x"))) [2 1]) (catch IllegalStateException _ :thrown))))
(assert (= :cast (try (sorted (fn [a b] "x") [2 1]) :no (catch ClassCastException _ :cast))) "a string is not a number")
(let [s "žluť" l (apply str (repeat 63 "a"))]
  (assert (= [6 0 63 64 "žluť" [0 0]] [(alength (.getBytes ^String s "UTF-8")) (alength (.getBytes "")) (alength (.getBytes ^String l)) (alength (.getBytes (str l "b"))) (String. (.getBytes ^String s "UTF-8") "UTF-8")
                                 (vec (.getBytes "\u0000\u0000"))])))
;; the int value of what a function returns is its answer as a comparator
(assert (= [0 0 1 -1 0 1 0 1 -2147483648 0 2147483647 -1 1 NullPointerException ClassCastException]
           (mapv (fn [r] (try (.compare ^java.util.Comparator (fn [a b] (if (= r :flip) (> a b) r)) 2 1) (catch Exception e (class e))))
                 [0.5 -0.5 1.5 -1.5 1/2 3/2 4294967296 4294967297 2147483648 ##NaN ##Inf true 1N nil "x"])))
;; Lookups in values that have no fields, and sums of one number.
(deftype Pairs [m] clojure.lang.ILookup (valAt [_ k] (get m k)) (valAt [_ k d] (get m k d)))
(deftype Nothing [a])
(let [kw (fn [x] (:a x)) full (fn [x k d] (get x k d)) k (fn [f x] (f x))]
  (dotimes [_ 3]
    (doseq [x [nil 1 1.5 true false :a 'a "a" \a inc kw (fn [x] x) [1] '(1) #{1} (Nothing. 1) (reify Object (toString [_] "a")) (atom 1) (object-array 1) 2N 1/2]]
      (assert (= [nil nil :d :d nil] [(kw x) (get x :a) (full x :a :d) (:a x :d) (k :a x)]) (pr-str x)))
    (assert (= [1 1 :d nil] [(kw (Pairs. {:a 1})) (k :a (Pairs. {:a 1})) (full (Pairs. {}) :a :d) (kw (Pairs. {}))]))
    (assert (= [[:a] [:a] :a] [(kw (reify clojure.lang.ILookup (valAt [_ k] [k]) (valAt [_ k d] [k]))) (full (reify clojure.lang.ILookup (valAt [_ k] [k]) (valAt [_ k d] [k])) :a 3)
                         (kw (proxy [clojure.lang.ILookup] [] (valAt ([k] k) ([k d] k))))]))
    (assert (= [:a \a nil] [(full #{:a} :a 1) (full "a" 0 1) (get "a" 1)])))
  (let [one (fn [f x] (f x))]
    (dotimes [_ 3]
      (assert (= [5 -5 5 1.5 2N 1/2 5 5] [(one + 5) (one - 5) (one * 5) (one + 1.5) (one * 2N) (one + 1/2) (one +' 5) (one *' 5)]))
      (assert (= [ClassCastException ClassCastException] (mapv #(try (one % :a) (catch Throwable e (class e))) [+ *])))
      (assert (= [Long/MIN_VALUE Long/MAX_VALUE] [(one + Long/MIN_VALUE) (one * Long/MAX_VALUE)]))
      (assert (= [0 1 3 6 -1] [(+) (*) (apply + [1 2]) (apply + [1 2 3]) (apply - [1 2])])))))
;; merge and merge-with copy a small map only once
(let [m (with-meta {:a 1 :b 2} {:m 1}) big (into {} (map (juxt identity inc) (range 40)))]
  (assert (= [{:a 1 :b 3 :c 4} {:m 1} [:a :b :c]] (let [r (merge m {:b 3 :c 4})] [r (meta r) (keys r)])))
  (assert (= [true true true nil {} nil {:a 1} {:m 1}]
             [(identical? m (merge m {})) (identical? m (merge m nil {:a 1})) (identical? m (merge m)) (merge) (merge {} nil) (merge nil nil) (merge nil {:a 1})
              (meta (merge m {:z 1}))]))
  (assert (= [0 0 1 1 2 2 3 3 4 4 5 5 6 6 :a 1 :b 2] (mapcat identity (sort-by (comp str key) (merge m (zipmap (range 7) (range 7)))))))
  (assert (= (assoc big :a 1 :b 2) (merge big m) (merge m big)))
  (assert (= [{:a 11 :b 2 :c 3} {:a 111} {:a [[1 2] 3]} {0 2 1 4 2 3}]
             [(merge-with + m {:a 10 :c 3}) (merge-with + {:a 1} nil {:a 10} {:a 100}) (merge-with vector {:a 1} {:a 2} {:a 3})
              (merge-with + {0 1 1 2} (select-keys big [0 1 2]))]))
  (assert (= (zipmap (range 40) (map #(* 2 (inc %)) (range 40))) (merge-with + big big)))
  (assert (= {:a nil :b false} (merge-with (fn [a b] b) {:a 1 :b 2} {:a nil :b false})))
  (assert (= [:thrown 1] (let [calls (atom 0)] [(try (merge-with (fn [a b] (swap! calls inc) (throw (ex-info "x" {}))) m {:a 1 :b 1}) (catch Exception _ :thrown)) @calls])))
  (assert (= [{1 2 3 4} (sorted-map 1 2 3 5)] [(merge {1 2} [3 4]) (merge (sorted-map 1 2) {3 5})]))
  (assert (= {:a 2} (merge-with + (sorted-map :a 1) {:a 1}))))
;; a transient array map that grows, shrinks and gets a trie
(let [t (transient {}) t (reduce (fn [t i] (assoc! t i (str i))) t (range 8)) t (dissoc! t 3) t (assoc! t 8 "8")]
  (assert (= ["0" nil 8] [(get t 0) (get t 3) (count t)]))
  (let [t (reduce (fn [t i] (assoc! t i i)) t (range 8 30)) p (persistent! t)]
    (assert (= [29 "7" 8 29] [(count p) (p 7) (p 8) (p 29)]))
    (assert (= :expired (try (assoc! t 1 1) (catch IllegalAccessError _ :expired))))
    (assert (= 30 (count (assoc p 3 3)) ))))
(let [m (reduce #(assoc! %1 %2 %2) (transient {}) (range 8)) p (persistent! m)]
  (assert (= [(range 8) clojure.lang.PersistentArrayMap] [(keys p) (class p)])))
;; what class tests remember about maps, vectors and sets
(defn editable? [x] (instance? clojure.lang.IEditableCollection x))
(defn hashed? [x] (instance? clojure.lang.PersistentHashMap x))
(let [xs [{} {:a 1} (zipmap (range 20) (range)) (sorted-map 1 2) [] [1] (subvec [1 2 3] 1) (first {1 2}) #{} #{1} (sorted-set 1) '(1) nil 1 "a"]]
  (dotimes [_ 3]
    (assert (= [true true true false true true false false true true false false false false false] (mapv editable? xs)))
    (assert (= [false false true false] (mapv hashed? (take 4 xs)))))
  (dotimes [_ 3] (assert (= [false false true true] (mapv editable? [(sorted-map) (sorted-set 2) {} #{}]))))
  (assert (= [[] {} #{} {:m 1} {:m 1}] [(empty [1]) (empty {1 2}) (empty (sorted-set 1)) (meta (empty (with-meta [1] {:m 1}))) (meta (empty (with-meta {1 2} {:m 1})))])))
;; first and next go through sequences of every kind, also in destructuring.
(defn walk-all [x] (loop [s x out []] (if (seq s) (recur (next s) (conj out (first s))) out)))
(defn heads [[a & [b & more :as r]]] [a b (first r) (first more) (vec more)])
(let [wide (vec (range 100)) lists [[1 2 3] '(1 2 3) (seq [1 2 3]) (next [0 1 2 3]) (subvec [0 1 2 3] 1) (seq (subvec [0 1 2 3] 1)) (map inc [0 1 2]) (seq (map inc [0 1 2])) (cons 1 [2 3]) (next (cons 0 (cons 1 [2 3])))
                                    (object-array [1 2 3]) (seq (object-array [1 2 3])) (seq (long-array [1 2 3])) (range 1 4) (seq (java.util.ArrayList. [1 2 3])) (rest [0 1 2 3]) (sorted-set 3 1 2) (seq (sorted-set 1 2 3)) (take 3 (iterate inc 1)) (concat [1] [2 3]) (next (vec (range 4)))]]
  (doseq [l lists] (assert (= [1 2 3] (walk-all l)) (class l)) (when (sequential? l) (assert (= [1 2 2 3 [3]] (heads l)) (class l))))
  (assert (= wide (walk-all wide) (walk-all (seq wide)) (walk-all (seq (subvec (into [-1 -2] wide) 2))) (walk-all (apply vector wide))))
  (assert (= [\a \é \b] (walk-all "aéb") (walk-all (seq "aéb"))))
  (doseq [m [{1 2} {:a nil :b 2} (zipmap wide wide) (array-map 1 2 3 4) (sorted-map 1 2 3 4) #{1 2 3} (set wide) {}]]
    (assert (= (into [] m) (walk-all m) (walk-all (seq m)) (vec (walk-all (map identity m)))))
    (when (map? m) (assert (= (vec (keys m)) (walk-all (keys m)))) (assert (= (vec (vals m)) (walk-all (vals m))))))
  (assert (every? map-entry? (walk-all {1 2 3 4})))
  (assert (= [nil nil nil nil []] (heads nil) (heads [])) ))
(println "Collections OK")
