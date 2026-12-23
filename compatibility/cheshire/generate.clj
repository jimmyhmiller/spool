;; cheshire.generate for spool, implementing the public API of cheshire
;; (github.com/dakrone/cheshire) without Jackson.
;;
;; cheshire is Copyright (c) 2011 Matthew Lee Hinman, under the MIT License
;; (licenses/MIT-cheshire.txt).

(ns cheshire.generate
  "Writes JSON, and takes encoders for other classes. An encoder is a function of
  a value and a generator, which has the methods of Jackson's JsonGenerator."
  (:require [cheshire.factory :as factory] [clojure.string :as str]
            [spool.json.failures :as failures])
  (:import (java.io Writer)
           (java.text SimpleDateFormat)
           (java.util Base64 Date TimeZone)))

;; --- pretty printing ----------------------------------------------------------

(def default-pretty-print-options
  "cheshire's options for :pretty, the layout of Jackson's default pretty
  printer."
  {:indentation "  "
   :line-break "\n"
   :indent-arrays? false
   :indent-objects? true
   :before-array-values nil
   :after-array-values nil
   :object-field-value-separator nil})

(defn create-pretty-printer
  "A pretty printer for generate-string's :pretty, from options merged over
  default-pretty-print-options. :indentation is a string or a count of spaces."
  [options]
  (let [o (merge default-pretty-print-options options)
        ind (:indentation o)]
    (assoc o
           ::pretty-printer true
           :indentation (cond (number? ind) (apply str (repeat ind \space))
                              (string? ind) ind
                              :else "  "))))

(defn pretty-printer
  "The options for a value of :pretty, or nil."
  [pretty]
  (cond (and (map? pretty) (::pretty-printer pretty)) pretty
        (map? pretty) (create-pretty-printer pretty)
        pretty (create-pretty-printer {})
        :else nil))

;; --- writing ------------------------------------------------------------------

(defn- hex4 [n] (format "%04X" n))

(defn- write-escaped
  "s as a JSON string, escaped as Jackson does: the two-character escapes for
  \\b \\f \\n \\r \\t, \\uXXXX for any other control character, and with
  escape-non-ascii? every character above U+007F as \\uXXXX, one above U+FFFF
  as its UTF-16 surrogate pair."
  [^Writer w ^String s escape-non-ascii?]
  (.write w "\"")
  ;; Characters that need no escape are written as whole runs of s, so a
  ;; surrogate pair is never split into two writes.
  (let [n (.length s)
        flush (fn [from to] (when (< from to) (.write w (subs s from to))))]
    (loop [i 0 run 0]
      (if (< i n)
        (let [c (int (.charAt s i))
              esc (cond
                    (= c 34) "\\\""
                    (= c 92) "\\\\"
                    (= c 8) "\\b"
                    (= c 12) "\\f"
                    (= c 10) "\\n"
                    (= c 13) "\\r"
                    (= c 9) "\\t"
                    (< c 32) (str "\\u" (hex4 c))
                    (and escape-non-ascii? (> c 0xFFFF))
                    (let [v (- c 0x10000)]
                      (str "\\u" (hex4 (+ 0xD800 (bit-shift-right v 10)))
                           "\\u" (hex4 (+ 0xDC00 (bit-and v 0x3FF)))))
                    (and escape-non-ascii? (> c 127)) (str "\\u" (hex4 c))
                    :else nil)]
          (if esc
            (do (flush run i) (.write w ^String esc) (recur (inc i) (inc i)))
            (recur (inc i) run)))
        (flush run n))))
  (.write w "\""))

(defn- named-str
  "A keyword's text without its colon, namespace kept (:a/b is \"a/b\")."
  [k]
  (subs (str k) 1))

(defn- key-str
  "A map key as cheshire writes it: a keyword through key-fn when one is given,
  otherwise without its colon; anything else as its str."
  [k key-fn]
  (cond (keyword? k) (if key-fn (str (key-fn k)) (named-str k))
        (string? k) k
        :else (str k)))

(defn- date-str [^Date d date-format]
  (let [f (SimpleDateFormat. (or date-format "yyyy-MM-dd'T'HH:mm:ss'Z'"))]
    (.setTimeZone f (TimeZone/getTimeZone "UTC"))
    (.format f d)))

(defn- unencodable [x]
  (failures/unwritable (str "Cannot JSON encode object of class: " (class x) ": " (.toString ^Object x))))

(defn- write-double [^Writer w d]
  (cond (Double/isNaN d) (.write w "\"NaN\"")
        (Double/isInfinite d) (.write w (if (pos? d) "\"Infinity\"" "\"-Infinity\""))
        :else (.write w (str d))))


(defn- failure [message] (failures/unwritable message))

;; --- the generator --------------------------------------------------------------

(definterface JsonGenerator
  (writeStartObject []) (writeStartObject [value]) (writeEndObject []) (writeStartArray []) (writeStartArray [size]) (writeEndArray [])
  (writeFieldName [name]) (writeString [text]) (writeNumber [n]) (writeBoolean [x]) (writeNull []) (writeBinary [data])
  (writeRaw [text]) (writeRawValue [text])
  (writeStringField [name text]) (writeNumberField [name n]) (writeBooleanField [name x]) (writeNullField [name]) (writeBinaryField [name data])
  (writeObjectFieldStart [name]) (writeArrayFieldStart [name]) (writeObject [x]) (writeObjectField [name x]) (writePOJO [x]) (writePOJOField [name x])
  (useDefaultPrettyPrinter []) (setPrettyPrinter [printer]) (getOutputTarget []) (flush []) (close []) (isClosed []))

(declare generate)
(def ^:private OBJECT 1) (def ^:private ARRAY 2)

(defn- indent [pp level] (str (:line-break pp) (str/join (repeat level (:indentation pp)))))
(defn- object-gap [pp level] (if (:indent-objects? pp) (indent pp level) " "))
(defn- array-gap [pp level] (if (:indent-arrays? pp) (indent pp level) " "))

;; kind is what is being written: an object, an array, or 0 outside. n counts what it has so
;; far, named says that a field waits for its value, and outer has the same of what is around it.
;; level is Jackson's count for the indentation: an object adds one, and an array only if
;; :indent-arrays? puts its values on their own lines.
(deftype Generator [^Writer out ascii ^:unsynchronized-mutable pp ^:unsynchronized-mutable kind ^:unsynchronized-mutable n
                    ^:unsynchronized-mutable named ^:unsynchronized-mutable level ^:unsynchronized-mutable outer ^:unsynchronized-mutable closed]
  JsonGenerator
  (writeStartObject [this] (.writeRaw this nil) (.write out "{")
    (set! outer [kind n level outer]) (set! kind OBJECT) (set! n 0) (set! level (inc level)) nil)
  (writeStartObject [this _] (.writeStartObject this))
  (writeStartArray [this] (.writeRaw this nil) (.write out "[")
    (set! outer [kind n level outer]) (set! kind ARRAY) (set! n 0) (when (:indent-arrays? pp) (set! level (inc level))) nil)
  (writeStartArray [this _] (.writeStartArray this))
  (writeEndObject [_]
    (when-not (= kind OBJECT) (throw (failure "Current context not Object")))
    (when named (throw (failure "Can not close an object after a field name, expecting a value")))
    (when pp (.write out ^String (if (zero? n) " " (object-gap pp (dec level)))))
    (.write out "}")
    (let [[k c l o] outer] (set! kind k) (set! n c) (set! level l) (set! outer o)) nil)
  (writeEndArray [_]
    (when-not (= kind ARRAY) (throw (failure "Current context not Array")))
    (let [[k c l o] outer]
      (when pp (.write out ^String (or (:after-array-values pp) (if (zero? n) " " (array-gap pp l)))))
      (.write out "]")
      (set! kind k) (set! n c) (set! level l) (set! outer o)) nil)
  (writeFieldName [_ name]
    (when (or named (not= kind OBJECT)) (throw (failure "Can not write a field name, expecting a value")))
    (when (pos? n) (.write out ","))
    (when pp (.write out ^String (object-gap pp level)))
    (write-escaped out (str name) ascii)
    (.write out ^String (if pp (or (:object-field-value-separator pp) " : ") ":"))
    (set! n (inc n)) (set! named true) nil)
  ;; What comes before a value, then the text. Only the methods here give it nil.
  (writeRaw [_ text]
    (if text (.write out (str text))
      (do (cond (= kind OBJECT) (if named (set! named false) (throw (failure "Can not write a value, expecting field name")))
                (= kind ARRAY) (do (when (pos? n) (.write out ","))
                                   (when pp (.write out ^String (or (when (zero? n) (:before-array-values pp)) (array-gap pp level))))
                                   (set! n (inc n)))
                :else (do (when (pos? n) (.write out " ")) (set! n (inc n))))))
    nil)
  (writeRawValue [this text] (.writeRaw this nil) (.write out (str text)) nil)
  (writeString [this text] (.writeRaw this nil) (if (nil? text) (.write out "null") (write-escaped out (str text) ascii)) nil)
  (writeNumber [this x]
    (.writeRaw this nil)
    (cond (nil? x) (.write out "null") (or (ratio? x) (float? x)) (write-double out (double x)) :else (.write out (str x))) nil)
  (writeBoolean [this x] (.writeRaw this nil) (.write out (if x "true" "false")) nil)
  (writeNull [this] (.writeRaw this nil) (.write out "null") nil)
  (writeBinary [this data] (.writeRaw this nil) (write-escaped out (.encodeToString (Base64/getEncoder) ^bytes data) false) nil)
  (writeStringField [this name x] (.writeFieldName this name) (.writeString this x))
  (writeNumberField [this name x] (.writeFieldName this name) (.writeNumber this x))
  (writeBooleanField [this name x] (.writeFieldName this name) (.writeBoolean this x))
  (writeNullField [this name] (.writeFieldName this name) (.writeNull this))
  (writeBinaryField [this name x] (.writeFieldName this name) (.writeBinary this x))
  (writeObjectFieldStart [this name] (.writeFieldName this name) (.writeStartObject this))
  (writeArrayFieldStart [this name] (.writeFieldName this name) (.writeStartArray this))
  (writeObject [this x] (generate this x nil nil nil) nil)
  (writePOJO [this x] (generate this x nil nil nil) nil)
  (writeObjectField [this name x] (.writeFieldName this name) (generate this x nil nil nil) nil)
  (writePOJOField [this name x] (.writeFieldName this name) (generate this x nil nil nil) nil)
  (useDefaultPrettyPrinter [this] (set! pp (pretty-printer true)) this)
  (setPrettyPrinter [this printer] (set! pp (pretty-printer printer)) this)
  (getOutputTarget [_] out)
  (flush [_] (.flush out) nil)
  (isClosed [_] closed)
  (close [_] (set! closed true) (.close out) nil)
  Object
  (toString [_] "#<JsonGenerator>"))

(defn generator
  "A generator that writes to a java.io.Writer."
  [writer pretty escape-non-ascii]
  (Generator. writer (boolean (if (some? escape-non-ascii) escape-non-ascii (:escape-non-ascii (or factory/*json-factory* factory/json-factory))))
              (pretty-printer pretty) 0 0 false 0 nil false))

;; --- encoders -----------------------------------------------------------------------

(defprotocol JSONable
  (to-json [t jg]))

;; The functions of add-encoder. The protocol asks here, so that one can be taken back.
(def ^:private added (atom {}))
(defn add-encoder
  "Write the values of a class with a function of a value and a generator:
  (add-encoder java.net.URL encode-str)"
  [cls encoder]
  (when-not (contains? @added cls)
    (extend cls JSONable
      {:to-json (fn [x jg] (if-let [f (get @added cls)] (f x jg)
                             (throw (IllegalArgumentException. (str "No implementation of method: :to-json of protocol: #'cheshire.generate/JSONable found for class: " (.getName (class x)))))))}))
  (swap! added assoc cls encoder)
  nil)
(defn remove-encoder "Take back an encoder: (remove-encoder java.net.URL)" [cls] (swap! added assoc cls nil) nil)

;; The classes with an encoder, and if none of them is of a kind that the runtime's own writer
;; knows. That one is much faster and does whatever has no other class in it.
(def ^:private known (atom [nil nil #{} true]))
(defn- encoded-classes []
  (let [all (extenders JSONable) mine @added [old-all old-mine _ _ :as old] @known]
    (if (and (identical? mine old-mine) (= all old-all)) old
      (let [classes (set (remove #(and (contains? mine %) (nil? (get mine %))) all))
            plain? (fn [^Class c] (and (not (.isAssignableFrom clojure.lang.IRecord c))
                                       (some #(or (.isAssignableFrom ^Class % c) (.isAssignableFrom c ^Class %))
                                             [java.util.Map java.util.Collection String Number Boolean Character clojure.lang.Named])))]
        (reset! known [all mine classes (not-any? plain? classes)])))))
(defn native?
  "Can the runtime's own writer be used?"
  [] (nth (encoded-classes) 3))

;; --- values ---------------------------------------------------------------------------

(declare value)
(defn- write-map [^JsonGenerator jg m date-format ex key-fn encoded]
  (.writeStartObject jg)
  (reduce (fn [_ kv] (.writeFieldName jg (key-str (key kv) key-fn)) (value jg (val kv) date-format ex key-fn encoded) nil) nil m)
  (.writeEndObject jg))
(defn- write-all [^JsonGenerator jg xs date-format ex key-fn encoded]
  (.writeStartArray jg)
  (reduce (fn [_ x] (value jg x date-format ex key-fn encoded) nil) nil xs)
  (.writeEndArray jg))

(defn- value [^JsonGenerator jg x date-format ex key-fn encoded]
  (cond
    (nil? x) (.writeNull jg)
    (contains? encoded (class x)) (to-json x jg)
    (string? x) (.writeString jg x)
    (boolean? x) (.writeBoolean jg x)
    (number? x) (.writeNumber jg x)
    (keyword? x) (.writeString jg (named-str x))
    (or (symbol? x) (char? x) (uuid? x)) (.writeString jg (str x))
    (map? x) (write-map jg x date-format ex key-fn encoded)
    (instance? java.util.Map x) (write-map jg (into {} x) date-format ex key-fn encoded)
    (bytes? x) (.writeBinary jg x)
    (or (sequential? x) (set? x) (instance? java.util.Collection x)) (write-all jg x date-format ex key-fn encoded)
    (instance? Date x) (.writeString jg (date-str x date-format))
    (instance? java.time.Instant x) (.writeString jg (date-str (Date/from x) date-format))
    ;; An encoder for a superclass or an interface.
    (and (seq encoded) (some #(instance? % x) encoded)) (to-json x jg)
    :else (throw (or ex (unencodable x)))))
(defn generate
  "Write a value to a generator."
  [jg obj date-format ex key-fn]
  (value jg obj date-format ex key-fn (nth (encoded-classes) 2)))

;; --- for encoders ------------------------------------------------------------------------

(defn encode-nil "Write null." [_ ^JsonGenerator jg] (.writeNull jg))
(defn encode-str "Write a string." [s ^JsonGenerator jg] (.writeString jg (str s)))
(defn encode-number "Write a number." [n ^JsonGenerator jg] (.writeNumber jg n))
(defn encode-long "Write a number." [n ^JsonGenerator jg] (.writeNumber jg (long n)))
(defn encode-int "Write a number." [n ^JsonGenerator jg] (.writeNumber jg (long n)))
(defn encode-ratio "Write a ratio as a double." [n ^JsonGenerator jg] (.writeNumber jg (double n)))
(defn encode-seq "Write an array." [s ^JsonGenerator jg] (.writeStartArray jg) (doseq [x s] (generate jg x nil nil nil)) (.writeEndArray jg))
(defn encode-date "Write a java.util.Date." [d ^JsonGenerator jg] (.writeString jg (date-str d nil)))
(defn encode-bool "Write a boolean." [b ^JsonGenerator jg] (.writeBoolean jg b))
(defn encode-named "Write a keyword or symbol, with its namespace." [k ^JsonGenerator jg] (.writeString jg (if-let [ns (namespace k)] (str ns "/" (name k)) (name k))))
(defn encode-map "Write a map as an object." [m ^JsonGenerator jg]
  (.writeStartObject jg)
  (doseq [[k v] m] (.writeFieldName jg (key-str k nil)) (generate jg v nil nil nil))
  (.writeEndObject jg))
(defn encode-symbol "Write a symbol." [s ^JsonGenerator jg] (.writeString jg (str s)))
