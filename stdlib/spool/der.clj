(ns spool.der
  "Values in DER, which keys, certificates and key stores are written in."
  (:require [clojure.string :as str])
  (:import (java.io ByteArrayOutputStream)
           (java.util Arrays)))

(def BOOLEAN 1) (def INTEGER 2) (def BITS 3) (def OCTETS 4) (def NULL 5) (def OID 6)
(def UTF8 12) (def SEQUENCE 0x30) (def SET 0x31) (def BMP 30)

(defn joined ^bytes [parts]
  (let [out (ByteArrayOutputStream.)] (doseq [^bytes b parts] (.write out b 0 (alength b))) (.toByteArray out)))

(defn item
  "A value with its tag and length."
  ^bytes [tag & parts]
  (let [data (joined parts) n (alength data)
        size (if (< n 128) [n] (let [b (.toByteArray (biginteger n)) b (if (zero? (aget b 0)) (rest b) b)] (cons (+ 128 (count b)) b)))]
    (joined [(byte-array (map unchecked-byte (cons tag size))) data])))
(defn integer ^bytes [n] (item INTEGER (.toByteArray (biginteger n))))
(defn bits ^bytes [data] (item BITS (byte-array 1) data))

(defn- bad [] (throw (java.io.IOException. "Invalid DER")))
(defn- header
  "The tag, the length and the first index of the value at I. The length is nil for
  one that goes on to an end mark, as BER allows."
  [^bytes b i]
  (let [at (fn [i] (if (< (long i) (alength b)) (bit-and 255 (aget b i)) (bad)))
        tag (at i) n (long (at (inc (long i)))) extra (if (< n 128) 0 (- n 128))]
    (when (> extra 3) (bad))
    [tag
     (cond (= n 128) nil
           (< n 128) n
           :else (reduce (fn [n j] (+ (* 256 (long n)) (long (at (+ (long i) 2 (long j)))))) 0 (range extra)))
     (+ (long i) 2 extra)]))
(defn- end-of
  "The index after the value at I."
  ^long [^bytes b i]
  (let [[_ n from] (header b i)]
    (if n (+ (long from) (long n))
      (loop [i (long from)]
        (if (= [0 0] (take 2 (header b i))) (+ i 2) (recur (end-of b i)))))))
(defn parsed
  "The values in a part of DER, or of BER, each {:tag :data :all}, where :data is the
  bytes in it and :all is the value itself. Throws IOException."
  [^bytes b]
  (loop [i 0 found []]
    (if (= i (alength b)) found
      (let [[tag n from] (header b i) to (end-of b i)]
        (when (> to (alength b)) (bad))
        (recur to (conj found {:tag tag :data (Arrays/copyOfRange b (int from) (int (if n to (- to 2))))
                               :all (Arrays/copyOfRange b (int i) (int to))}))))))
(defn value
  "The one value in B."
  [b]
  (let [[x & more] (parsed b)] (if (and x (nil? more)) x (bad))))
(defn inside
  "The bytes in a value that must have a certain tag."
  ^bytes [value tag]
  (if (= tag (:tag value)) (:data value) (bad)))
(defn items
  "The values in a SEQUENCE, or in a value with another tag."
  ([value] (items value SEQUENCE))
  ([value tag] (parsed (inside value tag))))
(defn number ^java.math.BigInteger [value] (java.math.BigInteger. (inside value INTEGER)))
(defn octets
  "The bytes of an OCTET STRING, which BER can give in pieces. TAG is for one that has
  a tag of its own."
  (^bytes [value] (octets value OCTETS))
  (^bytes [value tag]
   (cond (= tag (:tag value)) (:data value)
         (= (bit-or 32 (long tag)) (:tag value)) (joined (map octets (parsed (:data value))))
         :else (bad))))
(defn bit-string
  "The bytes of a BIT STRING of whole bytes."
  ^bytes [value]
  (let [b (inside value BITS)] (Arrays/copyOfRange b 1 (alength b))))

(defn oid-bytes ^bytes [text]
  (let [[a b & more] (map parse-long (str/split text #"\."))]
    (byte-array (map unchecked-byte
      (mapcat (fn [n] (loop [out (list (rem n 128)) n (quot n 128)] (if (zero? n) out (recur (cons (+ 128 (rem n 128)) out) (quot n 128)))))
              (cons (+ (* 40 a) b) more))))))
(defn oid [text] (item OID (oid-bytes text)))
(defn oid-text
  "The text of an OBJECT IDENTIFIER, like 2.5.4.3."
  [value]
  (let [[n & more] (loop [out [] n 0 [b & more] (inside value OID)]
                     (cond (nil? b) out
                           (neg? (long b)) (recur out (+ (* 128 n) (bit-and 127 (long b))) more)
                           :else (recur (conj out (+ (* 128 n) (long b))) 0 more)))
        a (min 2 (quot n 40))]
    (str/join "." (list* a (- n (* 40 a)) more))))

(defn text
  "The text in a value with one of the types for text, or nil."
  [{:keys [tag data]}]
  (case (long tag)
    12 (String. ^bytes data "UTF-8")
    (18 19 20 22 26 27) (String. ^bytes data "ISO-8859-1")
    30 (String. ^bytes data "UTF-16BE")
    28 (String. ^bytes data "UTF-32BE")
    nil))
(defn utf8 [s] (item UTF8 (.getBytes ^String s "UTF-8")))
(defn bmp [s] (item BMP (.getBytes ^String s "UTF-16BE")))

(defn- digits [s from n] (parse-long (subs s from (+ from n))))
(defn date
  "The java.util.Date of a UTCTime or a GeneralizedTime."
  ^java.util.Date [{:keys [tag data]}]
  (let [s (String. ^bytes data "US-ASCII")
        long? (= 24 tag)
        _ (when-not (and (or long? (= 23 tag)) (str/ends-with? s "Z")) (bad))
        year (if long? (digits s 0 4) (let [y (digits s 0 2)] (+ y (if (< y 50) 2000 1900))))
        at (if long? 4 2)]
    (java.util.Date/from
     (.toInstant (java.time.OffsetDateTime/of (int year) (int (digits s at 2)) (int (digits s (+ at 2) 2))
                                              (int (digits s (+ at 4) 2)) (int (digits s (+ at 6) 2)) (int (digits s (+ at 8) 2)) 0
                                              java.time.ZoneOffset/UTC)))))
