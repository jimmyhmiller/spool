(ns spool.more.text
  "What the runtime's own classes for text lack. src/rt/supplements.coil lists
  these members."
  (:require [clojure.string :as str])
  (:import (java.io BufferedReader InputStream OutputStream Reader Writer)
           (java.nio ByteBuffer CharBuffer)
           (java.nio.charset Charset)
           (java.util.function Function Predicate)
           (java.util.regex MatchResult Matcher Pattern)))

(defn- required [x] (when (nil? x) (throw (NullPointerException.))) x)
(defn- stream [xs] (.stream (java.util.ArrayList. ^java.util.Collection (vec xs))))

;;; Strings

(defn- lines [^String s]
  (let [all (str/split s #"\r\n|\r|\n" -1)] (if (= "" (peek all)) (pop all) all)))
(defn- space? [c] (Character/isWhitespace (char c)))
(defn- leading [^String s] (count (take-while space? s)))
(defn- without-tail [^String s] (subs s 0 (- (count s) (count (take-while space? (rseq (vec s)))))))
(defn- indent [s n]
  (if (= "" s) ""
      (let [change (cond (pos? n) #(str (str/join (repeat n " ")) %)
                         (neg? n) #(subs % (min (leading %) (- n)))
                         :else identity)]
        (str (str/join "\n" (map change (lines s))) "\n"))))
(defn- strip-indent [^String s]
  (if (= "" s) ""
      (let [open? (contains? #{\newline \return} (.charAt s (dec (count s))))
            all (lines s)
            counted (concat (remove str/blank? all) (when (and (seq all) (not open?)) [(peek all)]))
            least (if (or open? (empty? counted)) 0 (reduce min (map #(if (str/blank? %) (count %) (leading %)) counted)))]
        (str (str/join "\n" (map #(if (str/blank? %) "" (without-tail (subs % least))) all)) (when open? "\n")))))
(def ^:private escapes {\b \backspace \f \formfeed \n \newline \r \return \s \space \t \tab \' \' \" \" \\ \\})
(defn- translate-escapes [^String s]
  (let [out (StringBuilder.) n (count s)]
    (loop [i 0]
      (when (< i n)
        (let [c (.charAt s i)]
          (if (not= c \\) (do (.append out c) (recur (inc i)))
              (let [e (if (< (inc i) n) (.charAt s (inc i)) \u0000)]
                (cond (escapes e) (do (.append out (char (escapes e))) (recur (+ i 2)))
                      (<= 48 (int e) 55)
                      (let [digits (re-find #"^(?:[0-3][0-7]{0,2}|[4-7][0-7]?)" (subs s (inc i)))]
                        (.append out (char (Integer/parseInt digits 8))) (recur (+ i 1 (count digits))))
                      (= e \newline) (recur (+ i 2))
                      (= e \return) (recur (+ i (if (and (< (+ i 2) n) (= \newline (.charAt s (+ i 2)))) 3 2)))
                      :else (throw (IllegalArgumentException.
                                     (format "Invalid escape sequence: \\%c \\\\u%04X" e (int e))))))))))
    (str out)))
(defn- split-with-delimiters [^Pattern p ^CharSequence text limit]
  (let [s (str text) m (.matcher p s)]
    (loop [out [] from 0]
      (if (and (or (<= limit 0) (< (quot (count out) 2) (dec limit))) (.find m))
        (if (and (zero? (.end m)) (zero? from)) (recur out from)
            (recur (conj out (subs s from (.start m)) (.group m)) (.end m)))
        (let [all (if (and (empty? out) (zero? from)) [s] (conj out (subs s from)))]
          (into-array String (if (zero? limit) (loop [v all] (if (and (next v) (= "" (peek v))) (recur (pop v)) v)) all)))))))
(spool.host/supplement! "java.lang.String" {}
  {"lines" #(stream (lines %)) "indent" indent "stripIndent" strip-indent "translateEscapes" translate-escapes
   "transform" (fn [s ^Function f] (.apply f s))
   "contentEquals" (fn [s ^CharSequence x] (= s (.toString x)))
   "splitWithDelimiters" (fn [s ^String regex limit] (split-with-delimiters (Pattern/compile regex) s limit))})
(spool.host/supplement! "java.lang.CharSequence"
  {"compare" (fn [^CharSequence a ^CharSequence b] (.compareTo (.toString a) (.toString b)))} {})

;;; Regular expressions

(defn- result [^Matcher m]
  (let [found (try (.start m) true (catch IllegalStateException _ false))
        groups (when found (mapv (fn [i] [(.start m (int i)) (.end m (int i)) (.group m (int i))]) (range (inc (.groupCount m)))))
        group (fn [i]
                (when-not found (throw (IllegalStateException. "No match found")))
                (or (get groups i) (throw (IndexOutOfBoundsException. (str "No group " i)))))
        n (.groupCount m)]
    (reify MatchResult
      (start [_] ((group 0) 0)) (start [_ i] ((group i) 0))
      (end [_] ((group 0) 1)) (end [_ i] ((group i) 1))
      (group [_] ((group 0) 2)) (group [_ i] ((group i) 2))
      (groupCount [_] n))))
(defn- results [^Matcher m]
  (.reset m)
  (loop [out []] (if (.find m) (recur (conj out (result m))) (stream out))))
(spool.host/supplement! "java.util.regex.Matcher" {} {"results" results "toMatchResult" result})
(spool.host/supplement! "java.util.regex.Pattern" {}
  {"asPredicate" (fn [^Pattern p] (reify Predicate (test [_ s] (.find (.matcher p s)))))
   "asMatchPredicate" (fn [^Pattern p] (reify Predicate (test [_ s] (.matches (.matcher p s)))))
   "splitAsStream" (fn [^Pattern p ^CharSequence s] (stream (.split p s)))
   "splitWithDelimiters" split-with-delimiters})

;;; Readers, writers and streams

(defn- transfer [^Reader from ^Writer to]
  (required to)
  (let [buffer (char-array 8192)]
    (loop [n 0] (let [k (.read from buffer 0 8192)] (if (neg? k) n (do (.write to buffer 0 k) (recur (+ n k))))))))
(spool.host/supplement! "java.io.BufferedReader" {} {"lines" (fn [^BufferedReader r] (.stream ^java.util.Collection (line-seq r)))})
(spool.host/supplement! "java.io.Reader" {"nullReader" #(java.io.StringReader. "")} {"transferTo" transfer})
(spool.host/supplement! "java.io.Writer"
  {"nullWriter" #(proxy [Writer] [] (write ([_]) ([_ _ _])) (flush []) (close []))} {})
(spool.host/supplement! "java.io.InputStream" {"nullInputStream" #(java.io.ByteArrayInputStream. (byte-array 0))} {})
(spool.host/supplement! "java.io.OutputStream"
  {"nullOutputStream" #(proxy [OutputStream] [] (write ([_]) ([_ _ _])) (flush []) (close []))} {})
(defn- encode [^Charset c text] (ByteBuffer/wrap (.getBytes (str text) c)))
(defn- decode [^Charset c ^ByteBuffer b]
  (let [bytes (byte-array (.remaining b))] (.get b bytes) (CharBuffer/wrap (String. bytes c))))
(spool.host/supplement! "java.nio.charset.Charset" {} {"encode" encode "decode" decode})
