;; Call sites cache methods, protocol implementations and class lookups,
;; and test common operands inline. Every shortcut must fall back to the
;; general path, notice redefinition and keep the same errors.
(require '[clojure.string :as str])
(defmacro caught [class & body] `(try ~@body :none (catch ~class _# :caught)))

;; Strings count UTF-16 units, in any order of access.
(let [^String s (apply str (interleave (repeat 200 "é") (repeat 200 "ab")))
      n (count s)
      units (vec s)]
  (assert (= 600 n))
  (assert (= units (map #(.charAt s %) (range n))))
  (assert (= (rseq units) (map #(.charAt s %) (range (dec n) -1 -1))))
  (doseq [i (range 0 n 37)] (assert (= (units i) (.charAt s i) (first (subs s i)))))
  (let [into (char-array 8 \-)]
    (.getChars s 3 8 into 2)
    (assert (= (concat "--" (subvec units 3 8) "-") (seq into)))))
(let [^String s "hello"]
  (assert (= [1 -1 2] [(.indexOf s (int \e)) (.indexOf s 122) (.indexOf s "l")]))
  (assert (= ["llo" "ell" ""] [(subs s 2) (subs s 1 4) (subs s 5)]))
  (assert (= :caught (caught StringIndexOutOfBoundsException (subs s 6))))
  (assert (= :caught (caught StringIndexOutOfBoundsException (subs s 3 2))))
  (assert (= :caught (caught ArithmeticException (subs s 4294967296))))
  (assert (= :caught (caught NullPointerException (subs nil 1)))))

;; Builders and writers accept characters of any width.
(doseq [out [(StringBuilder. 1) (java.io.StringWriter.)]]
  (doseq [c "aé🍃b"] (.append out c))
  (dotimes [_ 40] (.append out \x))
  (.append out (char 127))
  (assert (= (str "aé🍃b" (apply str (repeat 40 \x)) (char 127)) (str out))))

;; Text of common values.
(assert (= ["" "true" "false" "a" ":k" "q/s" "12"] (mapv #(str %) [nil true false \a :k 'q/s 12])))
(assert (= ["0.1" "1.0" "-12.5" "0.001" "9999999.0" "1.0E7" "9.0E-4" "123.456"
            "0.30000000000000004" "3.141592653589793" "100.0" "-0.0" "0.0" "1234567.891"
            "NaN" "Infinity" "-Infinity"]
           (mapv #(str %) [0.1 1.0 -12.5 0.001 9999999.0 1e7 9e-4 123.456 (+ 0.1 0.2) Math/PI 100.0
                           -0.0 0.0 1234567.891 ##NaN ##Inf ##-Inf])))
(dotimes [i 20000]
  (let [x (/ (double (rem (* i 7919) 1000003)) (double (inc (rem i 977))))]
    (assert (= x (Double/parseDouble (str x))))))
(assert (= [255 -1 10 3] [(Integer/parseInt "ff" 16) (Integer/parseInt "-1" 16)
                          (Integer/parseInt "1010" 2) (Integer/parseInt "3")]))
(assert (= :caught (caught NumberFormatException (Integer/parseInt "xyz" 16))))
(assert (= :caught (caught NumberFormatException (Integer/parseInt "ffffffff" 16))))
(assert (= [true false true false]
           [(.isNaN (identity ##NaN)) (.isNaN (identity 1.0))
            (.isInfinite (identity ##-Inf)) (.isInfinite (identity ##NaN))]))

;; Fields, casts and arrays.
(definterface Cell (total []) (bump []))
(deftype Counter [^:unsynchronized-mutable a ^double b]
  Cell
  (total [_] (+ a b))
  (bump [this] (set! a (inc a)) this)
  Object (toString [_] (str a "/" b)))
(let [c (Counter. 1 2)]
  (assert (= [3.0 4.0 "2/2.0"] [(.total c) (.total (.bump c)) (str c)])))
(let [a (int-array [1 2 3]) b (char-array 3) o (object-array [:a])]
  (assert (= [1 3 \u0000 :a] [(aget a 0) (aget a 2) (aget b 0) (aget o 0)]))
  (assert (= :caught (caught ArrayIndexOutOfBoundsException (aget a 3))))
  (assert (= :caught (caught ArrayIndexOutOfBoundsException (aget a -1))))
  (assert (= :caught (caught NegativeArraySizeException (char-array -1)))))
(assert (= [1 2 -3] [(int 1.9) (long 2.5) (Math/min -3 4)]))
(assert (= :caught (caught ArithmeticException (int 4294967296))))

;; A warm call site sees new methods, protocols and classes.
(defprotocol Area (area [x]))
(deftype Square [side] Area (area [_] (* side side)))
(defn areas [xs] (mapv area xs))
(assert (= [4 9] (areas [(Square. 2) (Square. 3)])))
(extend-protocol Area String (area [s] (count s)) nil (area [_] 0))
(assert (= [4 3 0] (areas [(Square. 2) "abc" nil])))
(extend-protocol Area String (area [s] (- (count s))))
(assert (= [4 -3 0] (areas [(Square. 2) "abc" nil])))
(defn square? [x] (instance? Square x))
(assert (= [true false] (map square? [(Square. 1) "a"])))
(deftype Square [w h])
(assert (instance? Square (Square. 1 2)))

;; Redefined core functions reach compiled call sites.
(defn kinds [x] [(string? x) (keyword? x) (map? x) (number? x) (= x x) (str x) (assoc x :b 2)])
(let [m {:a 1} plain [false false true false true "{:a 1}" {:a 1 :b 2}]]
  (assert (= plain (kinds m)))
  (assert (= [:r false :r false true :s :c]
             (with-redefs [string? (fn [_] :r) map? (fn [_] :r) str (fn [_] :s) assoc (fn [& _] :c)]
               (kinds m))))
  (assert (= plain (kinds m))))

;; Small maps compare keywords by identity, and other keys by value.
(let [m {:a 1 "b" 2 'c 3 1 4 nil 5 :d nil}]
  (assert (= [1 2 3 4 5 nil :none] [(:a m) (m "b") (m 'c) (get m 1) (get m nil) (:d m :none) (:e m :none)]))
  (assert (= [nil :none] [(:a {}) (:a nil :none)])))
(let [k (gensym) m {k 1 :a 2 :b 3 :c 4 :d 5 :e 6 :f 7 :g 8 :h 9 :i 10}]
  (assert (= [10 1 2 10] [(count m) (m k) (:a m) (:i m)])))
(assert (= :caught (caught IllegalArgumentException (read-string "{:a 1 :a 2}"))))

;; Transients: ordinary use, use after persistent! and wrong arity.
(let [t (transient [])]
  (assert (= [1 2] (persistent! (conj! (conj! t 1) 2))))
  (assert (= :caught (caught IllegalAccessError (conj! t 3)))))
(assert (= {:a 1 :b 2} (persistent! (assoc! (transient {}) :a 1 :b 2))))
(assert (= [[] [1]] [(persistent! (conj!)) (persistent! (conj! (transient [1])))]))
(assert (= :caught (caught clojure.lang.ArityException (apply assoc! [(transient {}) 1]))))

;; Sequences over chunks, views and nested lazy tails.
(let [odd (filter odd? (range 100))]
  (assert (= 50 (count (vec odd)) (count (into [] odd)) (count (sort odd))))
  (assert (= (range 7 100 2) (vec (drop 3 odd)) (sort (shuffle (vec (drop 3 odd))))))
  (assert (= [1 3 5 :x] (vec (concat (take 3 odd) [:x]))))
  (assert (= [2 3] (next [1 2 3]) (rest (subvec [0 1 2 3] 1)) (next (map identity [1 2 3]))))
  (assert (= [nil ()] [(next [1]) (rest [1])]))
  (assert (= [:a 1] (first {:a 1})))
  (assert (= [nil 1] (first (next {:b 2 nil 1})))))

;; Sorting is stable and agrees with compare for every kind of key.
(let [r (java.util.Random. 7)]
  (dotimes [_ 300]
    (let [n (.nextInt r 70)
          xs (mapv #(vector (.nextInt r 9) (- (.nextInt r 5) 2) %) (range n))]
      (doseq [f [first (juxt first second) #(str (first %)) #(double (first %)) #(vector (first %) (str (second %)))]]
        (let [ys (sort-by f xs)]
          (assert (= (set xs) (set ys)))
          (assert (every? (fn [[a b]] (let [c (compare (f a) (f b))] (or (neg? c) (and (zero? c) (< (a 2) (b 2))))))
                          (partition 2 1 ys)))))
      (assert (= (sort (map second xs)) (sort #(< %1 %2) (map second xs))))
      (assert (= (map first (sort-by first > xs)) (reverse (map first (sort-by first xs))))))))
(assert (= [nil 1 1.5 2 5N 9999999999999999999999N] (sort [2 9999999999999999999999N 1 nil 5N 1.5])))
(assert (= [[3] [1 2] [1 2.5] [1 3]] (sort [[1 3] [1 2.5] [3] [1 2]])))
(assert (= :caught (caught ClassCastException (sort [1 "a" 2]))))
(assert (= :caught (caught clojure.lang.ExceptionInfo (sort-by identity (fn [_ _] (throw (ex-info "x" {}))) [3 2 1]))))

;; Regular expressions with text outside ASCII, lookahead and classes.
(assert (= ["é" "ü"] (re-seq #"[é-ü]" "aébü")))
(assert (nil? (re-find #"[é-ü]" "ab")))
(assert (= "a-b c" (str/replace "a b c" #"(a) (?=\w)" "$1-")))
(assert (= ["ab_" nil] [(re-matches #"[\p{L}*_][\p{L}\d_]*" "ab_") (re-matches #"[\p{L}*_][\p{L}\d_]*" "1b")]))
(assert (= "x.y.z" (.replace "x-y-z" "-" ".")))
(println "Dispatch OK")
