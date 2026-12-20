;; Functions of clojure.core that compiled code calls with their values in registers.
(ns native-forms (:import (java.io ByteArrayInputStream PushbackInputStream BufferedInputStream InputStream)))
(defn check [what expected actual]
  (when (not= expected actual) (println "FAIL" what "expected" (pr-str expected) "got" (pr-str actual)) (System/exit 1)))
(defn caught [f] (try (f) (catch Throwable e (class e))))

;; Byte arrays: the size, only zeros, and no element of another one changes.
(defn blank [n] (byte-array n))
(let [all (mapv blank (range 0 300))]
  (doseq [^bytes a all] (check "zeros" true (every? zero? a)) (java.util.Arrays/fill a (byte (rem (alength a) 100))))
  (dotimes [n 300]
    (let [^bytes a (all n)] (check "size" n (alength a)) (check "own elements" true (every? #(= % (rem n 100)) a)))))
(check "from a sequence" [1 2 3] (vec (byte-array [1 2 3])))
(check "size and value" [7 7] (vec (byte-array 2 (byte 7))))
(check "size as a double" 3 (alength ^bytes (blank 3.7)))
(check "negative size" NegativeArraySizeException (caught #(blank -1)))
(check "class" (Class/forName "[B") (class (blank 3)))

;; Reads into an array.
(defn bytes-of [n] (byte-array (map #(unchecked-byte %) (range n))))
(defn fill-from [^InputStream in ^long n]
  (let [content (byte-array n)]
    (loop [offset 0 left n]
      (let [k (.read in content (unchecked-int offset) (unchecked-int left))]
        (cond (neg? k) [:end (vec content)]
              (= k left) (vec content)
              :else (recur (unchecked-add offset k) (unchecked-subtract left k)))))))
(defn pushed [n & back]
  (let [in (PushbackInputStream. (ByteArrayInputStream. (bytes-of n)) 4)] (doseq [b back] (.unread in (int b))) in))
(dotimes [n 80]
  (let [want (vec (take n (bytes-of 100)))]
    (when (pos? n)
      (check ["memory" n] want (fill-from (ByteArrayInputStream. (bytes-of 100)) n))
      (check ["pushback" n] want (fill-from (pushed 100) n))
      (check ["pushed byte first" n] (vec (cons 9 (butlast want))) (fill-from (pushed 100 9) n))
      (check ["two pushed bytes" n] (vec (take n (list* 8 9 want))) (fill-from (pushed 100 9 8) n))
      (check ["buffered" n] want (fill-from (BufferedInputStream. (ByteArrayInputStream. (bytes-of 100)) 16) n)))))
(check "end" [:end [0 1 2 0 0]] (fill-from (pushed 3) 5))
(check "end after a pushed byte" [:end [9 0 1 2 0]] (fill-from (pushed 3 9) 5))
(defn read-part [^InputStream in ^bytes a off n] (.read in a (unchecked-int (long off)) (unchecked-int (long n))))
(let [a (byte-array 10) in (ByteArrayInputStream. (bytes-of 100))]
  (check "offset" 3 (read-part in a 2 3)) (check "placed" [0 0 0 1 2 0 0 0 0 0] (vec a))
  (check "nothing" 0 (read-part in a 2 0))
  (check "past the end" IndexOutOfBoundsException (caught #(read-part in a 8 3)))
  (check "offset too large" IndexOutOfBoundsException (caught #(read-part in a 11 1)))
  (check "negative offset" IndexOutOfBoundsException (caught #(read-part in a -1 3)))
  (check "negative length" IndexOutOfBoundsException (caught #(read-part in a 1 -3)))
  (check "no array" NullPointerException (caught #(read-part in nil 0 3)))
  (check "nothing was read" 3 (.read in))
  (check "ints are truncated" 2 (read-part in a 4294967297 2)) (check "at 1" [0 4 5 1 2] (vec (take 5 a))))
(let [in (pushed 10)]
  (.close in) (check "closed" java.io.IOException (caught #(read-part in (byte-array 3) 0 2))))
(let [src (bytes-of 20) in (ByteArrayInputStream. src)]
  (read-part in (byte-array 1) 0 1) (check "into its own source" 10 (read-part in src 4 10))
  (check "moved" [0 1 2 3 1 2 3 4 5 6 7 8 9 10 14 15 16 17 18 19] (vec src)))

;; Transients.
(defn list-of [n] (loop [i 0 v (transient [])] (if (< i n) (recur (inc i) (conj! v i)) (persistent! v))))
(defn table-of [n] (loop [i 0 m (transient {})] (if (< i n) (recur (inc i) (assoc! m i (str i))) (persistent! m))))
(defn add! [t x] (conj! t x))
(defn put! [t k v] (assoc! t k v))
(defn seal! [t] (persistent! t))
(defn open [c] (transient c))
(doseq [n [0 1 5 31 32 33 100 1100]]
  (check ["vector" n] (vec (range n)) (list-of n)) (check ["map" n] (into {} (map (juxt identity str)) (range n)) (table-of n)))
(check "pair" {:a 1 :b 2} (seal! (add! (open {:a 1}) [:b 2])))
(check "entries of a map" {:a 1 :b 2 :c 3} (seal! (add! (open {:a 1}) {:b 2 :c 3})))
(check "set" #{1 2} (seal! (add! (open #{1}) 2)))
(check "vector slot" [1 :x] (seal! (put! (open [1 2]) 1 :x)))
(check "metadata" {:m 1} (meta (with-meta (seal! (open [1])) {:m 1})))
(check "no pair" IllegalArgumentException (caught #(add! (open {}) [1 2 3])))
(check "index" IndexOutOfBoundsException (caught #(put! (open [1]) 5 :x)))
(check "key" IllegalArgumentException (caught #(put! (open [1]) :k :x)))
(check "sealed twice" IllegalAccessError (caught #(let [t (open [1])] (seal! t) (seal! t))))
(check "changed after the seal" IllegalAccessError (caught #(let [t (open [1])] (seal! t) (add! t 1))))
(check "a list" ClassCastException (caught #(open '(1 2))))
(check "persistent" ClassCastException (caught #(add! [1] 2)))
(doseq [f [#(seal! nil) #(add! nil 1) #(put! nil 1 2) #(open nil) #(pop! nil) #(dissoc! nil 1) #(disj! nil 1)]] (check "nil" NullPointerException (caught f)))
(check "conj! of nothing" nil (conj! nil))
(check "other arities" [[] [1]] [(persistent! (conj!)) (persistent! (conj! (transient [1])))])
(check "pairs" {1 2 3 4} (persistent! (assoc! (transient {}) 1 2 3 4)))
(deftype Tally [^:unsynchronized-mutable n]
  clojure.lang.ITransientAssociative
  (conj [t x] (set! n (+ n x)) t) (persistent [t] [n]) (assoc [t k v] (set! n (* n v)) t)
  (valAt [t k] nil) (valAt [t k d] d))
(check "a transient of one's own" [18] (seal! (put! (add! (Tally. 4) 5) :k 2)))
;; Replaced functions.
(with-redefs [conj! (fn [& xs] (vec (cons :conj xs))) assoc! (fn [& xs] (count xs)) persistent! list transient vector]
  (check "replaced" [[:conj 1 2] 3 '(1) [2]] [(add! 1 2) (put! 1 2 3) (seal! 1) (open 2)]))
(check "put back" [[1 2] 4] [(seal! (add! (open [1]) 2)) (alength ^bytes (blank 4))])
;; The text of one value, and the bytes of a text.
(defn text [x] (str x))
(deftype Named [f] Object (toString [_] (f)))
(check "texts" ["" "a" ":a/b" "c/d" "x" "true" "false" "0" "-12" "9223372036854775807" "1.5" "1/2" "[1 \"a\"]" "{:a nil}" "named"]
  (mapv text [nil "a" :a/b 'c/d \x true false 0 -12 Long/MAX_VALUE 1.5 1/2 [1 "a"] {:a nil} (Named. (fn [] "named"))]))
(check "bigint" "3" (text 3N))
(check "a toString that throws" ArithmeticException (caught #(text (Named. (fn [] (/ 1 0))))))
(check "str replaced" ["<1>" "1"] [(with-redefs [str (fn [x] "<1>")] (text 1)) (text 1)])
(defn encoded [^String s] (.getBytes s java.nio.charset.StandardCharsets/UTF_8))
(defn write-all [^java.io.OutputStream out ^bytes a ^long b] (.write out a) (.write out (unchecked-int b)))
(let [out (java.io.ByteArrayOutputStream.) all (mapv #(apply str (take % (cycle "abcdefghijklmnopqrstuvwxyz"))) (range 150))]
  (doseq [s all] (check "bytes of a text" (mapv int s) (vec (encoded s))) (write-all out (encoded s) 33))
  (check "written" (apply str (map #(str % "!") all)) (.toString out))
  (check "size" (reduce + 150 (map count all)) (.size out)))
(check "wide text" [195 188 226 130 172] (map #(bit-and % 255) (encoded "\u00fc\u20ac")))
(check "write of nothing" NullPointerException (caught #(write-all (java.io.ByteArrayOutputStream.) nil 1)))
(println "Native forms OK")
