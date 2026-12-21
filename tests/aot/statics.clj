(import '[clojure.lang Numbers RT])
(defn caught [f] (try (f) (catch Throwable e (.getName (class e)))))
(defmacro same [expected & forms] `(assert (= ~expected [~@(map (fn [f] `(caught (fn [] ~f))) forms)])))
;; Operands that leave the inline form of the primitive
(let [big Long/MAX_VALUE one (identity 1) text (identity "x") arr (object-array [1 2 3]) none (identity nil)]
  (same [3 2.5 3/2 "java.lang.ArithmeticException" 9223372036854775808N Long/MIN_VALUE]
        (Numbers/add one 2) (Numbers/add one 1.5) (Numbers/add one 1/2) (Numbers/add big one) (Numbers/addP big one)
        (Numbers/unchecked_add big one))
  (same [-1 0 -1 "java.lang.ArithmeticException" 2 0]
        (Numbers/minus one) (Numbers/minus one one) (Numbers/unchecked_minus one) (Numbers/multiply big 2) (Numbers/inc one) (Numbers/dec one))
  (same [true false false true true false]
        (Numbers/lt one 2) (Numbers/gt one 2.0) (Numbers/isZero one) (Numbers/isPos one) (Numbers/equiv one 1.0) (Numbers/gte one 3/2))
  (same ["java.lang.ArithmeticException" 1/2 2 1] (Numbers/divide one 0) (Numbers/divide one 2) (Numbers/quotient 5 2) (Numbers/remainder 5 2))
  (same ["java.lang.ClassCastException" "java.lang.NullPointerException"] (Numbers/lt ^Object text one) (Numbers/add ^Object none one))
  (same [2 3 9 9 "java.lang.ArrayIndexOutOfBoundsException" "java.lang.ArrayIndexOutOfBoundsException"]
        (RT/aget ^objects arr 1) (RT/alength ^objects arr) (RT/aset ^objects arr 0 9) (aget arr 0) (RT/aget ^objects arr 3) (RT/aset ^objects arr -1 0))
  (same [[1] 1 1 [1 2] 2 :none nil]
        (RT/seq [one]) (RT/first [one]) (RT/nth [one] 0) (RT/conj [one] 2) (RT/count [1 2]) (RT/get {} 1 :none) (RT/get nil 1)))
;; compareTo
(deftype Length [n] Comparable (compareTo [_ o] (- n (.-n ^Length o))))
(let [cmp (fn [a b] (.compareTo ^Comparable a b)) sign (fn [x] (if (number? x) (Long/signum x) x))]
  (assert (= [-1 1 0 -1 1 -1 -1] (mapv (fn [[a b]] (sign (cmp a b)))
             [[:a :b] [:b/a :a/z] ["x" "x"] ["ab" "abc"] ['b 'a] [1 2] [(Length. 1) (Length. 5)]])))
  (same ["java.lang.ClassCastException" "java.lang.NullPointerException" "java.lang.ClassCastException" "java.lang.NullPointerException"]
        (cmp :a "a") (cmp nil 1) (cmp "a" 1) (cmp "a" nil)))
(dotimes [i 3]
  (let [a (int-array [1 2 3]) b (int-array 3)]
    (System/arraycopy a 0 b 1 2) (assert (= [0 1 2] (vec b)))
    (assert (pos? (System/nanoTime))) (assert (pos? (System/currentTimeMillis))) (assert (some? (System/getProperty "user.dir")))
    (assert (= "java.lang.ArrayIndexOutOfBoundsException" (caught #(System/arraycopy a 0 b 2 2))))))
;; Arrays of one type, of related types, and of primitives
(let [s (into-array String ["a" "b"]) o (object-array 3) s2 (make-array String 2) m (make-array Long/TYPE 2 2) i (int-array [1 2 3])]
  (System/arraycopy s 0 o 1 2) (assert (= [nil "a" "b"] (vec o)))
  (System/arraycopy o 1 s2 0 2) (assert (= ["a" "b"] (vec s2)))
  (System/arraycopy s 1 s2 0 1) (assert (= ["b" "b"] (vec s2)))
  (System/arraycopy i 0 i 1 2) (assert (= [1 1 2] (vec i)))
  (let [bs (boolean-array [true false true]) b2 (boolean-array 3)] (System/arraycopy bs 0 b2 1 2) (assert (= [false true false] (vec b2))))
  (System/arraycopy m 0 m 1 1) (assert (identical? (aget m 0) (aget m 1)))
  (assert (= ["[Ljava.lang.String;" "[[J" "[J" "[Ljava.lang.Object;" "[[Ljava.lang.String;"]
             (mapv #(.getName (class %)) [s2 m (aget m 0) (make-array Object 1) (make-array String 1 1)])))
  (same ["java.lang.ArrayStoreException" "java.lang.ArrayIndexOutOfBoundsException" "java.lang.ArrayIndexOutOfBoundsException"
         "java.lang.ArrayIndexOutOfBoundsException" "java.lang.NullPointerException" "java.lang.ArrayStoreException"
         "java.lang.NegativeArraySizeException" "java.lang.ArrayIndexOutOfBoundsException"]
        (System/arraycopy o 0 i 0 1) (System/arraycopy i 2 i 0 2) (System/arraycopy i 0 i 0 -1) (System/arraycopy i -1 i 0 1)
        (System/arraycopy nil 0 i 0 1) (System/arraycopy "x" 0 i 0 1) (make-array String -1)
        (System/arraycopy i Integer/MAX_VALUE i 0 1)))
;; The host can widen the storage while keeping the original Java class.
(let [a (int-array [1 2 3]) b (int-array [4 5 6]) c (int-array [7 8 9])]
  (aset a 0 :wide)
  (System/arraycopy a 0 b 0 3)
  (assert (= [:wide 2 3] (vec b)))
  (System/arraycopy c 0 a 0 3)
  (assert (= [7 8 9] (vec a))))
;; Conversions that keep the low bits, also inside a loop of primitives
(defn low-byte [x] (unchecked-byte x))
(defn low-int [x] (unchecked-int x))
(defn low-long [x] (unchecked-long x))
(defn byte-sum ^long [^long n]
  (loop [i 0 sum 0] (if (< i n) (recur (inc i) (+ (* 3 sum) (long (unchecked-byte i)) (long (unchecked-int (* i 1000003))))) (rem sum 1000007))))
(assert (= [0 1 -1 127 -128 -1 0 1 -128 127] (mapv low-byte [0 1 -1 127 128 255 256 -255 -128 -129])))
(assert (= [2147483647 -2147483648 -1 0 -2147483648 2147483647] (mapv low-int [2147483647 2147483648 4294967295 4294967296 -2147483648 -2147483649])))
(assert (= [-1 0 -1] [(low-byte Long/MAX_VALUE) (low-byte Long/MIN_VALUE) (low-int Long/MAX_VALUE)]))
(assert (= [Long/MAX_VALUE Long/MIN_VALUE 2 2 97] [(low-long Long/MAX_VALUE) (low-long Long/MIN_VALUE) (low-long 2.9) (low-int 2.9) (low-int \a)]))
(assert (= (reduce (fn [sum i] (+ (* 3 sum) (low-byte i) (low-int (* i 1000003)))) 0 (range 20))
           (loop [i 0 sum 0] (if (< i 20) (recur (inc i) (+ (* 3 sum) (low-byte i) (low-int (* i 1000003)))) sum))))
(assert (= 930042 (byte-sum 20)))
;; Short arrays are sorted in place, with the same order as long ones
(defn sorted! [xs order] (let [a (object-array xs)] [(java.util.Arrays/sort a ^java.util.Comparator order) (vec a)]))
(doseq [n [0 1 2 3 7 8 9 40]]
  (let [xs (map #(vector (mod (* 7 %) 5) %) (range n))]
    (assert (= [nil (vec (sort-by first xs))] (sorted! xs (fn [a b] (compare (first a) (first b))))))
    (assert (= [nil (vec (sort-by first > xs))] (sorted! xs (fn [a b] (> (first a) (first b))))))
    (assert (= [nil (vec (sort-by first xs))] (sorted! xs (reify java.util.Comparator (compare [_ a b] (compare (first a) (first b)))))))))
(same ["java.lang.ArithmeticException" "java.lang.NullPointerException" [nil ["a" "b"]]]
      (sorted! [1 2] (fn [_ _] (/ 1 0))) (java.util.Arrays/sort ^objects (identity nil) ^java.util.Comparator compare) (sorted! ["b" "a"] nil))
;; Literal maps with keys that are known to differ, and others
(defn literals [a b]
  [{:a a "a" b \a 1 1 2} {:x a} {a 1 :x 2} {:a a :b b :c 3 :d 4 :e 5 :f 6 :g 7 :h 8} {:a a :b b :c 3 :d 4 :e 5 :f 6 :g 7 :h 8 :i 9}])
(let [[m one mixed eight nine] (literals 5 nil)]
  (assert (= [5 nil 1 2 4] [(m :a) (m "a" :none) (m \a) (m 1) (count m)]))
  (assert (= [{:x 5} {5 1 :x 2} 8 9 nil] [one mixed (count eight) (count nine) (eight :b :none)]))
  (assert (= [:a :b :c :d :e :f :g :h] (keys eight)))
  (assert (= (hash eight) (hash (into {} (reverse eight)))))
  (assert (= [{:x 6} {:x 5}] [(assoc one :x 6) one])))
(assert (= ["java.lang.IllegalArgumentException" "java.lang.IllegalArgumentException"] [(caught #(literals :x 1)) (caught #(let [k (identity :a)] {:a 1 k 2}))]))
;; Results that are integers on the JVM, also from methods of the program
(import '(java.io DataInputStream ByteArrayInputStream StringReader Reader))
(defn sign [^DataInputStream in] (let [b (.readUnsignedByte in)] (cond (= b 3) :three (> b 200) [b (inc b)] :else b)))
(defn total [^Reader r] (loop [n 0 c (.read r)] (if (neg? c) n (recur (+ n c) (.read r)))))
(defn lengths [^String s ^java.util.List l] [(+ (.length s) (.size l)) (.indexOf l 2) (* 2 (.lastIndexOf s "a"))])
(dotimes [_ 3]
  (let [in (DataInputStream. (ByteArrayInputStream. (byte-array [3 -1 7])))]
    (same [:three [255 256] 7 "java.io.EOFException"] (sign in) (sign in) (sign in) (sign in)))
  (same [294 [6 1 6] "java.lang.NullPointerException" 13 "java.lang.NumberFormatException" 14 0]
        (total (StringReader. "abc")) (lengths "abca" [1 2]) (lengths nil []) (+ 1 (Long/parseLong "12"))
        (+ 1 (Integer/parseInt "x")) (- (Character/digit \f 16) 1)
        (total (proxy [Reader] [] (read ([] -1) ([a] -1) ([a b c] -1)) (close [])))))
;; Conditions on primitive longs
(defn fail [text] (throw (ex-info text {})))
(defn kind [^long x] (cond (< x 3) :low (= x 3) :three (and (> x 3) (even? x)) :even :else (if (pos? x) :odd :no)))
(defn pick [^long x] (let [k (if (zero? x) 1 2)] (when (not= k 1) (if (neg? x) -1 (if (bit-test x 3) 8 0)))))
(dotimes [_ 3]
  (same [[:low :low :three :even :odd :even :odd] [-1 nil 0 8]] (mapv kind (range 1 8)) (mapv pick [-9 0 1 8]))
  (same ["clojure.lang.ExceptionInfo" "clojure.lang.ExceptionInfo"]
        (if (< (long (fail "u")) 3) 1 2) (let [x (long (identity 1))] (if (< x (long (throw (ex-info "v" {})))) 1 2))))
;; Alternatives that compare one long
(defn code [^long x] (cond (= x 200) :a (= 202 x) :b (= x 203) nil (== x 190) false (= x 201) (+ x 1) (> x 300) :large (= x 5) :five (= x 7) :seven (= x -9) :nine :else x))
(defn wide [^long x] (cond (= x Long/MIN_VALUE) :min (= x Long/MAX_VALUE) :max (= x 0) :zero :else :other))
(defn leave [^long n] (loop [i n k 0] (cond (= i 3) (recur (- i 2) (inc k)) (= i 2) [:two k] (= i 4) (recur 3 (+ k 10)) :else (if (neg? i) [:out k] (recur (dec i) (inc k))))))
(defn stop [^long x] (cond (= x 1) (throw (IllegalStateException. "one")) (= x 2) :two (= x 3) (throw (IllegalStateException. "three")) :else (throw (IllegalStateException. "none"))))
(dotimes [_ 3]
  (same [[:a :b nil false 202 :large :five :seven :nine 189 204 6 -10 191]] (mapv code [200 202 203 190 201 301 5 7 -9 189 204 6 -10 191]))
  (same [[:min :max :zero :other :other]] (mapv wide [Long/MIN_VALUE Long/MAX_VALUE 0 1 -1]))
  (same [[[:out 13] [:two 0] [:out 2] [:out 0]]] (mapv leave [4 2 1 -1]))
  (same ["java.lang.IllegalStateException" :two "java.lang.IllegalStateException" "java.lang.IllegalStateException"] (stop 1) (stop 2) (stop 3) (stop 4)))
;; Chains of comparisons, and counts of arrays
(same [true false true false true true false "java.lang.NullPointerException" false true]
      (<= 0 5 127) (<= 0 128 127) (< 1 2 3) (< 1 3 3) (>= 3 3 1) (== 2 2 2.0) (> 3 2 2) (< 1 2 nil) (< 1 Double/NaN 3) (<= -4 -3 1/2))
(same [3 0 2 0 2 4] (count (byte-array 3)) (count (object-array 0)) (count (long-array [1 2])) (count nil) (min 5 2 9) (max 4 4 1))
;; Short and long arrays of numbers start with zeros and keep their elements
(doseq [n [0 1 7 8 15 16 17 31 32 63 64 65 200]]
  (let [bs (byte-array n) ls (long-array n) cs (char-array n) ds (double-array n) is (int-array n (range))]
    (assert (= [n n n n n] (map count [bs ls cs ds is])))
    (assert (and (every? zero? bs) (every? zero? ls) (every? #{\u0000} cs) (every? zero? ds) (= (range n) (or (seq is) ()))))
    (dotimes [i n] (aset bs i (byte (- i 100))) (aset ls i (- Long/MAX_VALUE i)) (aset cs i (char (+ 65 i))) (aset ds i (/ i 2.0)))
    (let [kept (mapv aclone [bs ls cs ds]) text (apply str (map #(char (+ 65 (mod % 26))) (range n)))]
      (dotimes [_ 200] (byte-array n) (long-array n))
      (assert (= (map #(- % 100) (range n)) (or (seq bs) ()) (or (seq (kept 0)) ())))
      (assert (= (map #(- Long/MAX_VALUE %) (range n)) (or (seq ls) ()) (or (seq (kept 1)) ())))
      (assert (= (map #(char (+ 65 %)) (range n)) (or (seq cs) ()) (or (seq (kept 2)) ())))
      (assert (= (map #(/ % 2.0) (range n)) (or (seq ds) ()) (or (seq (kept 3)) ())))
      (assert (= text (String. (.getBytes ^String text "UTF-8") "UTF-8")))
      ;; moves inside one array, in both directions
      (when (> n 1)
        (System/arraycopy bs 0 bs 1 (dec n))
        (assert (= (cons -100 (map #(- % 100) (range (dec n)))) (seq bs)))
        (System/arraycopy ls 1 ls 0 (dec n))
        (assert (= (- Long/MAX_VALUE 1) (first ls)))))))
(println "Core statics OK")
