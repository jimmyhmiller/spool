(ns spool.java.idn
  "java.net.IDN: names of hosts with letters beyond ASCII (RFC 3490), in Punycode
  (RFC 3492). Characters that came after Unicode 3.2, which Java refuses without
  ALLOW_UNASSIGNED, are always accepted."
  (:require [clojure.string :as str]
            [spool.java :refer [defclass! defstatics!]]))

(def ^:private ALLOW-UNASSIGNED 1) (def ^:private USE-STD3-ASCII-RULES 2)
(def ^:private base 36) (def ^:private least 1) (def ^:private most 26)
(defn- adapt [delta points first?]
  (let [delta (quot (long delta) (if first? 700 2))]
    (loop [delta (+ delta (quot delta (long points))) k 0]
      (if (> delta 455) (recur (quot delta 35) (+ k 36)) (+ k (quot (* 36 delta) (+ delta 38)))))))
(defn- threshold ^long [k bias] (max (long least) (min (long most) (- (long k) (long bias)))))
(defn- digit [n] (char (if (< (long n) 26) (+ 97 (long n)) (+ 22 (long n)))))
(defn- points [^String s] (vec (.toArray (.codePoints s))))
(defn- text [points] (let [b (StringBuilder.)] (doseq [p points] (.appendCodePoint b (int p))) (str b)))

(defn- encoded [label]
  (let [input (points label) basic (filterv #(< (long %) 128) input) out (StringBuilder. ^String (text basic)) total (count input)]
    (when (seq basic) (.append out "-"))
    (loop [n 128 delta 0 bias 72 done (count basic)]
      (if (= done total) (str out)
        (let [m (long (apply min (filter #(>= (long %) n) input)))
              [delta bias done]
              (reduce (fn [[delta bias done] c]
                        (let [c (long c) delta (long delta)]
                          (cond (< c m) [(inc delta) bias done]
                                (> c m) [delta bias done]
                                :else
                                (do (loop [q delta k 36]
                                      (let [t (threshold k bias)]
                                        (if (< q t) (.append out (digit q))
                                          (do (.append out (digit (+ t (rem (- q t) (- 36 t))))) (recur (quot (- q t) (- 36 t)) (+ k 36))))))
                                    [0 (adapt delta (inc (long done)) (= done (count basic))) (inc (long done))]))))
                      [(+ delta (* (- m n) (inc done))) bias done] input)]
          (recur (inc m) (long (inc (long delta))) (long bias) (long done)))))))
(defn- decoded
  "The label that Punycode stands for, or nil if it is none."
  [^String s]
  (let [at (.lastIndexOf s "-") start (if (pos? at) (points (subs s 0 at)) []) input (subs s (if (pos? at) (inc at) 0))
        value (fn [c] (let [c (int c)] (cond (<= 97 c 122) (- c 97) (<= 65 c 90) (- c 65) (<= 48 c 57) (- c 22) :else nil)))]
    (loop [out start chars (seq input) n 128 i 0 bias 72]
      (if (nil? chars) (text out)
        (let [[i* more] (loop [i i w 1 k 36 chars chars]
                          (if-let [d (some-> (first chars) value)]
                            (let [i (+ i (* (long d) w)) t (threshold k bias)]
                              (cond (> i 0x7fffffff) nil (< (long d) t) [i (next chars)] :else (recur i (* w (- 36 t)) (+ k 36) (next chars))))
                            nil))]
          (when i*
            (let [size (inc (count out)) n (+ n (quot (long i*) size)) at (rem (long i*) size)]
              (when (<= n 0x10ffff)
                (recur (into (conj (subvec out 0 at) n) (subvec out at)) more n (inc at) (long (adapt (- (long i*) i) size (zero? i))))))))))))

(defn- illegal [& message] (throw (IllegalArgumentException. ^String (apply str message))))
(defn- ascii? [s] (every? #(< (int %) 128) s))
(defn- prepared [s]
  (if (ascii? s) s
    (let [s (java.text.Normalizer/normalize (str/replace (str/lower-case (java.text.Normalizer/normalize (str/replace s #"[\u00AD\u034F\u1806\u180B-\u180D\u200B-\u200D\u2060\uFE00-\uFE0F\uFEFF]" "") java.text.Normalizer$Form/NFKC)) #"[ßς]" {"ß" "ss" "ς" "σ"}) java.text.Normalizer$Form/NFKC)]
      (when (re-find #"[\u0080-\u009F\u06DD\u070F\u1680\u2000-\u200F\u2028-\u202F\u205F-\u206F\u3000\uE000-\uF8FF\uFFF9-\uFFFD]" s) (illegal "A prohibited code point was found in the input"))
      s)))
(defn- check-rules [s flag]
  (when (pos? (bit-and (long flag) (long USE-STD3-ASCII-RULES)))
    (when (some #(and (< (int %) 128) (not (re-matches #"[A-Za-z0-9-]" (str %)))) s) (illegal "Contains non-LDH ASCII characters"))
    (when (or (str/starts-with? s "-") (str/ends-with? s "-")) (illegal "Has leading or trailing hyphen")))
  s)
(defn- label->ascii [label flag]
  (let [s (check-rules (prepared label) flag)
        s (cond (ascii? s) s
                (str/starts-with? s "xn--") (illegal "The input starts with the ACE Prefix")
                :else (str "xn--" (encoded s)))]
    (when (> (count s) 63) (illegal "The label in the input is too long"))
    s))
(defn- label->unicode [label flag]
  (let [s (try (prepared label) (catch IllegalArgumentException _ label))]
    (or (when (and (ascii? s) (str/starts-with? (str/lower-case s) "xn--"))
          (when-let [out (decoded (subs s 4))]
            (when (.equalsIgnoreCase ^String (try (label->ascii out flag) (catch IllegalArgumentException _ "")) s) out)))
        label)))
(defn- by-label [f ^String s flag empty-label]
  (when (nil? s) (throw (NullPointerException.)))
  (if (#{"" "."} s) s
    (let [labels (str/split s #"[.\u3002\uFF0E\uFF61]" -1) end (and (> (count labels) 1) (= "" (peek labels)))]
      (str (str/join "." (map (fn [l] (if (= "" l) (empty-label) (f l flag))) (if end (pop labels) labels))) (when end ".")))))
(defclass! "java.net.IDN" ["java.lang.Object"])
(defstatics! "java.net.IDN"
  {"ALLOW_UNASSIGNED" ALLOW-UNASSIGNED "USE_STD3_ASCII_RULES" USE-STD3-ASCII-RULES
   "toASCII" (fn [s & [flag]] (by-label label->ascii s (or flag 0) #(illegal "Empty label is not a legal name")))
   "toUnicode" (fn [s & [flag]] (by-label label->unicode s (or flag 0) (constantly "")))})
