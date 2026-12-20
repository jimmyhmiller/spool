;; One call site reads a field of instances with different layouts, and
;; comparisons have inline forms. The answers are those of the JVM.
(ns field-reads)
(defmacro same [expected & body]
  `(let [actual# (try (do ~@body) (catch Throwable e# (.getName (class e#))))]
     (when-not (= ~expected actual#) (println "FAILED" '~body "\nexpected" ~expected "\ngot     " actual#) (System/exit 1))))
(deftype A [x y ^:volatile-mutable z] clojure.lang.IDeref (deref [_] z) clojure.lang.IFn (invoke [_ v] (set! z v)))
(deftype B [y x])
(defrecord R1 [x])
(defrecord R2 [x y])
(defrecord R3 [w x y])
(defrecord R9 [a b c d e f g h x])
(definterface IX (x []))
(deftype M [q] IX (x [_] [:method q]))
(defn dashed [o] (.-x o))
(defn plain [o] (.x o))
(defn hinted [^A o] (.y o))
(def all [(A. 1 2 3) (B. 4 5) (R1. 6) (R2. 7 8) (R3. 9 10 11) (R9. 1 2 3 4 5 6 7 8 99) (A. nil 2 3) (A. false 1 2)])
(dotimes [_ 40]
  (same [1 5 6 7 10 99 nil false] (mapv dashed all))
  (same [1 5 6 7 10 99 nil false [:method 5]] (mapv plain (conj all (M. 5)))))
(same 2 (hinted (A. 1 2 3)))
(same "java.lang.IllegalArgumentException" (dashed (M. 1)))
(same "java.lang.NullPointerException" (dashed nil))
(same 9 (let [a (A. 1 2 3)] (a 9) @a))
(same 5 (dashed (assoc (R3. 1 2 3) :x 5 :zz 6)))
(same 2 (dashed (with-meta (R3. 1 2 3) {:a 1})))
(defn order [a b] (Long/compare a b))
(same [-1 0 1 -1 0 1 -1] [(order 1 2) (order 2 2) (order 3 2) (order Long/MIN_VALUE Long/MAX_VALUE) (order Long/MAX_VALUE Long/MAX_VALUE) (Integer/compare 1 -1) (order -5 -4)])
(same [:a :b :c :a/b :a/c] (sort [:b :a/c :c :a :a/b]))
(same '[a b a/b a/c] (sort '[b a/c a a/b]))
(same [0 -2 -2 1 -1 1 -1] [(compare :a :a) (compare :a :c) (compare "a" "abc") (compare "a" nil) (.compareTo :a :b) (compare :b/a :a) (compare :a :b/a)])
(same "java.lang.ClassCastException" (compare :a 'a))
(same "java.lang.ClassCastException" (compare "a" :a))
(same [-1 1 0 -1 1 0 0 1 -1] [(compare [1 2] [1 3]) (compare 1.5 1) (compare 1 1N) (compare nil 1) (compare "b" "a") (compare nil nil) (.compareTo "a" "a") (.compareTo 2 1) (.compareTo 1.0 1.5)])
(same [:c :b :a] (sort (fn [a b] (compare b a)) [:a :c :b]))
;; These have no form for one argument.
(same "clojure.lang.ArityException" (mapv [1 2 3]))
(same "clojure.lang.ArityException" (filterv [1 2 3]))
(same "clojure.lang.ArityException" (run! [1 2 3]))
(defn parts [x] [(rest x) (key (first x)) (val (first x))])
(same [[[3 4]] 1 2] (parts (array-map 1 2 3 4)))
(same [() 1 2] (parts (list (first {1 2}))))
;; Arrays of objects of all sizes: made, copied, moved within themselves.
(doseq [n [0 1 2 7 11 12 13 14 33 200]]
  (same (vec (repeat n nil)) (vec (object-array n)))
  (same (vec (repeat n nil)) (vec (make-array Object n)))
  (let [a (object-array (range n)) b (aclone a)]
    (same (vec (range n)) (vec b))
    (when (pos? n) (aset b 0 :x) (same [0 :x] [(first a) (first b)]))
    (same (concat (range n) [nil nil]) (vec (java.util.Arrays/copyOf a (+ n 2)))))
  (dotimes [i (min n 5)]
    (let [size (+ n 5) c (object-array (range size)) model (vec (range size))
          moved (fn [m from to] (vec (map-indexed (fn [k x] (if (<= to k (+ to n -1)) (m (+ from (- k to))) x)) m)))]
      (System/arraycopy c 0 c i n)
      (let [model (moved model 0 i)]
        (same model (vec c))
        (System/arraycopy c i c 1 n)
        (same (moved model i 1) (vec c))))))
(same "java.lang.NegativeArraySizeException" (object-array -1))
(let [lists (mapv (fn [i] (java.util.Arrays/asList (object-array [i (str i)]))) (range 20000))]
  (System/gc) (count (mapv str (range 50000))) (System/gc)
  (same true (every? true? (map-indexed (fn [i l] (= [i (str i)] (vec l) [(.get ^java.util.List l 0) (.get ^java.util.List l 1)])) lists))))
(println "Field reads OK")
