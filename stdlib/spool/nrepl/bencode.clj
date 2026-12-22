(ns spool.nrepl.bencode
  "The wire format of nREPL. Text is UTF-8; the keys of a dictionary are read
  as keywords, and written in the order of their bytes."
  (:import (java.io ByteArrayOutputStream EOFException InputStream OutputStream PushbackInputStream)))

(def ^:private max-length (* 256 1024 1024))

(defn- byte! [^InputStream in]
  (let [b (.read in)]
    (when (neg? b) (throw (EOFException. "The connection ended inside a message")))
    b))

(defn- number! [in first-byte end]
  (loop [b first-byte n 0 negative false start true]
    (cond
      (and start (= b 45)) (recur (byte! in) n true false)
      (= b end) (if negative (- n) n)
      (<= 48 b 57) (recur (byte! in) (+' (*' n 10) (- b 48)) negative false)
      :else (throw (ex-info "Not a bencode number" {:byte b})))))

(defn- text! [^InputStream in first-byte]
  (let [n (number! in first-byte 58)]
    (when-not (<= 0 n max-length) (throw (ex-info "Bad length of a bencode string" {:length n})))
    (let [bytes (byte-array n)]
      (loop [at 0]
        (when (< at n)
          (let [got (.read in bytes at (- n at))]
            (when (neg? got) (throw (EOFException. "The connection ended inside a message")))
            (recur (+ at got)))))
      (String. bytes "UTF-8"))))

(declare value!)

(defn- items! [in]
  (loop [out []]
    (let [b (byte! in)] (if (= b 101) out (recur (conj out (value! in b)))))))

(defn- value! [in b]
  (cond
    (= b 105) (number! in (byte! in) 101)
    (= b 108) (items! in)
    (= b 100) (loop [m {}]
                (let [b (byte! in)]
                  (if (= b 101) m
                      (let [k (keyword (text! in b))] (recur (assoc m k (value! in (byte! in))))))))
    (<= 48 b 57) (text! in b)
    :else (throw (ex-info "Not a bencode value" {:byte b}))))

(defn read-message
  "The next value from a stream, or nil if it has ended."
  [^InputStream in]
  (let [b (.read in)] (when-not (neg? b) (value! in b))))

(defn- name-of [x]
  (cond (string? x) x
        (ident? x) (if-let [n (namespace x)] (str n "/" (name x)) (name x))
        :else (str x)))

(defn- put-text! [^ByteArrayOutputStream out ^String s]
  (let [b (.getBytes s "UTF-8")]
    (.write out (.getBytes (str (alength b) ":") "UTF-8"))
    (.write out b)))

(defn- put! [^ByteArrayOutputStream out x]
  (cond
    (string? x) (put-text! out x)
    (integer? x) (.write out (.getBytes (str "i" x "e") "UTF-8"))
    (ident? x) (put-text! out (name-of x))
    (bytes? x) (do (.write out (.getBytes (str (alength ^bytes x) ":") "UTF-8")) (.write out ^bytes x))
    (map? x) (do (.write out 100)
                 (doseq [[k v] (sort-by first (map (fn [[k v]] [(name-of k) v]) x))]
                   (put-text! out k) (put! out v))
                 (.write out 101))
    (or (nil? x) (coll? x)) (do (.write out 108) (run! #(put! out %) x) (.write out 101))
    (boolean? x) (put-text! out (str x))
    :else (throw (IllegalArgumentException. (str "Bencode has no form for a " (.getName (class x)))))))

(defn encode ^bytes [x]
  (let [out (ByteArrayOutputStream.)] (put! out x) (.toByteArray out)))

(defn write-message
  "Write a value in one piece."
  [^OutputStream out x]
  (.write out (encode x))
  (.flush out))
