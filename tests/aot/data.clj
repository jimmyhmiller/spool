;; DataInputStream and DataOutputStream over memory, buffers, files and
;; streams of the program.
(import '[java.io ByteArrayInputStream ByteArrayOutputStream BufferedInputStream BufferedOutputStream
          DataInputStream DataOutputStream EOFException File FileInputStream FileOutputStream
          InputStream OutputStream PushbackInputStream])

(defn write-all [^DataOutputStream out]
  (.writeByte out 200) (.writeByte out -1) (.write out 7)
  (.writeShort out 0x1234) (.writeShort out -2)
  (.writeInt out 0x12345678) (.writeInt out -3)
  (.writeLong out 0x123456789abcdef0) (.writeLong out Long/MIN_VALUE)
  (.writeDouble out 1.5) (.writeDouble out Double/NaN) (.writeFloat out 0.25)
  (.writeBoolean out true) (.writeBoolean out false) (.writeChar out 0x263a)
  (.writeUTF out "h\u00e9llo") (.writeBytes out "abc")
  (.write out (byte-array [1 2 3])) (.write out (byte-array [9 8 7 6]) 1 2))
(def expected
  [200 255 7 0x12 0x34 255 254 0x12 0x34 0x56 0x78 255 255 255 253
   0x12 0x34 0x56 0x78 0x9a 0xbc 0xde 0xf0 128 0 0 0 0 0 0 0
   0x3f 0xf8 0 0 0 0 0 0 0x7f 0xf8 0 0 0 0 0 0 0x3e 0x80 0 0
   1 0 0x26 0x3a 0 6 104 195 169 108 108 111 97 98 99 1 2 3 8 7])
(defn unsigned [bs] (mapv #(bit-and 255 %) bs))

(defn read-all [^DataInputStream in]
  [(.readUnsignedByte in) (.readByte in) (.read in) (.readUnsignedShort in) (.readShort in)
   (.readInt in) (.readInt in) (.readLong in) (.readLong in) (.readDouble in) (Double/isNaN (.readDouble in))
   (.readFloat in) (.readBoolean in) (.readBoolean in) (.readChar in) (.readUTF in)
   (let [b (byte-array 3)] (.readFully in b) (String. b "UTF-8"))
   (let [b (byte-array 3)] (.readFully in b 1 2) (vec b)) (.readByte in) (.readByte in) (.readByte in) (.read in)])
(def values [200 -1 7 0x1234 -2 0x12345678 -3 0x123456789abcdef0 Long/MIN_VALUE 1.5 true (float 0.25) true false \u263a
             "h\u00e9llo" "abc" [0 1 2] 3 8 7 -1])

(let [bytes (ByteArrayOutputStream.) out (DataOutputStream. bytes)]
  (write-all out)
  (assert (= expected (unsigned (.toByteArray bytes))))
  (assert (= (count expected) (.size out) (.size bytes)))
  (assert (= values (read-all (DataInputStream. (ByteArrayInputStream. (.toByteArray bytes))))))
  ;; A small buffer is refilled in the middle of a number.
  (doseq [n [1 2 3 5 64]]
    (assert (= values (read-all (DataInputStream. (BufferedInputStream. (ByteArrayInputStream. (.toByteArray bytes)) n))))))
  (assert (= values (read-all (DataInputStream. (PushbackInputStream. (ByteArrayInputStream. (.toByteArray bytes)) 4))))))
(doseq [n [1 2 3 5 64]]
  (let [bytes (ByteArrayOutputStream.) out (DataOutputStream. (BufferedOutputStream. bytes n))]
    (write-all out) (.flush out)
    (assert (= expected (unsigned (.toByteArray bytes))))))

;; A part of an array, and a mark.
(let [in (DataInputStream. (BufferedInputStream. (ByteArrayInputStream. (byte-array (range 40)) 4 20) 8))]
  (.mark in 32)
  (assert (= 0x04050607 (.readInt in)))
  (assert (= 0x08090a0b0c0d0e0f (.readLong in)))
  (.reset in)
  (assert (= 0x0405 (.readShort in)))
  (.readFully in (byte-array 18))
  (assert (= :eof (try (.readInt in) (catch EOFException _ :eof)))))
;; The bytes of a number that comes short are gone, as on the JVM.
(let [in (DataInputStream. (ByteArrayInputStream. (byte-array [1 2 3])))]
  (assert (= :eof (try (.readInt in) (catch EOFException _ :eof))))
  (assert (= -1 (.read in))))
(let [b (PushbackInputStream. (ByteArrayInputStream. (byte-array [3 4 5 6])) 2) in (DataInputStream. b)]
  (.unread b 2) (.unread b 1)
  (assert (= [0x01020304 0x0506] [(.readInt in) (.readShort in)])))

;; Files
(let [f (File/createTempFile "data" ".bin")]
  (with-open [out (DataOutputStream. (FileOutputStream. f))] (write-all out))
  (with-open [in (DataInputStream. (FileInputStream. f))] (assert (= values (read-all in))))
  (with-open [out (DataOutputStream. (BufferedOutputStream. (FileOutputStream. f)))] (write-all out))
  (with-open [in (DataInputStream. (BufferedInputStream. (FileInputStream. f)))] (assert (= values (read-all in))))
  (.delete f))

;; Streams that the program implements
(let [seen (atom [])
      sink (proxy [OutputStream] []
             (write ([b] (if (number? b) (swap! seen conj (bit-and 255 b)) (swap! seen into (unsigned b))))
                    ([b off n] (swap! seen into (take n (drop off (unsigned b)))))))]
  (write-all (DataOutputStream. sink))
  (assert (= expected @seen))
  (let [left (atom @seen)
        take-one (fn [] (if-let [[x] (seq @left)] (do (swap! left (comp vec rest)) x) -1))
        source (proxy [InputStream] []
                 (read ([] (take-one))
                       ([b] (.read ^InputStream this b 0 (alength ^bytes b)))
                       ([b off n]
                        ;; One byte at a time, which a reader has to repeat.
                        (let [x (take-one)] (if (neg? x) -1 (do (aset-byte b off (unchecked-byte x)) 1))))))]
    (assert (= values (read-all (DataInputStream. source))))))

;; Conversions and errors
(defn thrown [f] (try (f) :none (catch Throwable e (class e))))
(let [bytes (ByteArrayOutputStream.) out (DataOutputStream. bytes)]
  (.writeDouble out 2) (.writeLong out 3)
  (assert (= [0x40 0 0 0 0 0 0 0 0 0 0 0 0 0 0 3] (unsigned (.toByteArray bytes))))
  (assert (= NullPointerException (thrown #(.write out ^bytes (identity nil)))))
  (assert (= IndexOutOfBoundsException (thrown #(.write out (byte-array 3) 2 2))))
  (assert (= 16 (.size bytes))))
(let [closed (FileInputStream. (File. "/dev/null"))]
  (.close closed)
  (assert (= java.io.IOException (thrown #(.readInt (DataInputStream. closed))))))

;; Text in byte arrays
(assert (= "na\u00efve" (String. (.getBytes "na\u00efve" "UTF-8") "UTF-8") (String. (.getBytes "na\u00efve" "ISO-8859-1") "ISO-8859-1")))
(assert (= "plain" (String. (.getBytes "plain")) (String. (.getBytes "xplainy") 1 5) (String. (.getBytes "plain" "US-ASCII") "US-ASCII")))
(assert (= "\ufffd?" (String. (byte-array [-1 63]) "UTF-8")))
(assert (= [112 63] (vec (.getBytes "p\u263a" "US-ASCII"))))
;; Every length of short reads and texts, at every place in a word
(doseq [n (range 0 70) at (range 0 9)]
  (let [source (byte-array (map #(+ 33 (mod % 90)) (range 100))) in (DataInputStream. (ByteArrayInputStream. source)) dest (byte-array n)]
    (dotimes [_ at] (.readByte in))
    (.readFully in dest)
    (assert (= (map #(+ 33 (mod % 90)) (range at (+ at n))) (vec dest)) [n at])
    (assert (= (apply str (map char dest)) (String. dest) (String. dest "UTF-8") (String. ^bytes source at n "UTF-8")))
    (assert (= n (count (String. dest)) (.length (String. dest))))
    (assert (= (+ 33 (mod (+ at n) 90)) (.readUnsignedByte in)))))
(doseq [n (range 1 30) k (range n)]
  (let [bs (byte-array (repeat n 97))]
    (aset bs k (byte -61)) (when (< (inc k) n) (aset bs (inc k) (byte -87)))
    (assert (= (str (apply str (repeat k \a)) (if (= k (dec n)) "\ufffd" "\u00e9") (apply str (repeat (- n k 2) \a))) (String. bs "UTF-8")))))
;; A stream that reads into the array that it reads from
(let [bs (byte-array (range 20)) in (DataInputStream. (ByteArrayInputStream. bs))]
  (.readFully in bs) (assert (= (range 20) (seq bs))) (assert (= EOFException (thrown #(.readByte in)))))
(let [in (DataInputStream. (ByteArrayInputStream. (byte-array [1 2 3])))]
  (assert (= EOFException (thrown #(.readInt in)))))
;; Texts as keys
(let [texts (for [n (range 0 20)] (apply str (repeat n \x))) fresh (fn [s] (String. (.getBytes ^String s)))
      m (into {} (map vector texts (range))) few (into {} (take 6 (map vector texts (range))))]
  (assert (= (range 20) (map #(get m (fresh %)) texts)))
  (assert (= [0 1 2 3 4 5 nil] (map #(get few (fresh %)) (take 7 texts))))
  (assert (nil? (get m "xxy"))) (assert (nil? (get few "xxy"))) (assert (nil? (get few "xxxxxxxxxxy")))
  (assert (= 6 (count (reduce (fn [t s] (assoc! t (fresh s) s)) (transient few) (take 6 texts)))
             (count (persistent! (reduce (fn [t s] (assoc! t (fresh s) s)) (transient few) (take 6 texts)))))))
;; Symbols made from texts that were made at run time, in each way, are equal to literal ones.
(let [made (fn [& cs] (apply str cs))]
  (doseq [x [(symbol (made \a "bc")) (symbol nil (made "ab" \c)) (with-meta (symbol nil (made "a" "bc")) {:m 1}) (symbol (name (keyword (made "abc"))))]]
    (assert (= [true true true 1 1 true 0 true] [(= x 'abc) (= 'abc x) (= (hash x) (hash 'abc)) (get {'abc 1} x) (get {x 1} 'abc) (contains? #{'abc} x) (compare x 'abc) (= [x {x x}] ['abc {'abc 'abc}])])))
  (doseq [x [(symbol (made "n/" "abc")) (symbol (made "n") (made "ab" "c"))]]
    (assert (= [true true true 1 "n" "abc"] [(= x 'n/abc) (= 'n/abc x) (= (hash x) (hash 'n/abc)) (get {'n/abc 1} x) (namespace x) (name x)]))))
(println "Data streams OK")
