;; cheshire.core for spool, implementing the public API of cheshire
;; (github.com/dakrone/cheshire): its names, arities, options and
;; pretty-printer defaults, with output checked against cheshire's own.
;; Written over clojure.data.json, without Jackson.
;;
;; cheshire is Copyright (c) 2011 Matthew Lee Hinman, under the MIT License
;; (licenses/MIT-cheshire.txt).

(ns cheshire.core
  "cheshire's public API, for scripts written for babashka, which bundles
  cheshire. Parsing goes through spool's built-in clojure.data.json, and
  writing is done here, so the text matches what cheshire (Jackson) writes:
  keyword keys keep their namespace, a ratio is written as a double, NaN and
  the infinities as strings, a java.util.Date with :date-format (UTC), a byte
  array as base64, and :pretty in Jackson's default layout.

  Encoders for other classes are those of cheshire.generate. A value with no JSON
  form throws, as cheshire does, and so do the binary formats Smile and CBOR."
  (:require [cheshire.factory :as factory]
            [cheshire.generate :as gen]
            [cheshire.parse :as parse]
            [clojure.data.json :as json]
            [spool.json.failures :as failures])
  (:import (java.io PushbackReader Reader StringReader StringWriter Writer)))

;; --- parsing ------------------------------------------------------------------

(defn- key-fn->f
  "cheshire's key-fn argument: true keywordizes, a fn is applied to each key
  string, anything else leaves the keys as strings."
  [key-fn]
  (cond (true? key-fn) keyword
        (fn? key-fn) key-fn
        (ifn? key-fn) key-fn
        :else nil))

(defn- convert
  "Applies key-fn and array-coerce-fn to a value data.json read. field is the
  key (as read, before key-fn) of the map entry v is the value of, or nil.
  array-coerce-fn is cheshire's: called with that field name, it returns the
  collection an array's elements go into."
  [v field kf coerce]
  (cond
    (map? v) (persistent!
              (reduce-kv (fn [m k x] (assoc! m (if kf (kf k) k) (convert x k kf coerce)))
                         (transient {}) v))
    (vector? v) (let [to (when coerce (coerce field))
                      xs (mapv (fn [x] (convert x nil kf coerce)) v)]
                  (if coerce (into to xs) xs))
    ;; Jackson has no BigInt.
    (instance? clojure.lang.BigInt v) (biginteger v)
    :else v))

(def ^:private eof (Object.))

(defn- read-one
  "The next JSON value from a PushbackReader, or eof when only whitespace is
  left. Anything after the value stays unread, as cheshire leaves it."
  [^PushbackReader r]
  (try (json/read r :eof-error? false :eof-value eof :bigdec (boolean parse/*use-bigdecimals?*))
       (catch Exception e (throw (failures/of-stream e)))))

(defn- finish
  "A value read at the top level, made the way cheshire returns it: a top-level
  array is a lazy seq unless strict? (its own elements' arrays are still
  converted), and array-coerce-fn applies to a strict top-level array."
  [v kf coerce strict?]
  (cond
    (identical? v eof) nil
    (and (vector? v) (not strict?)) (let [xs (mapv (fn [x] (convert x nil kf coerce)) v)]
                                      (lazy-seq (seq xs)))
    :else (convert v nil kf coerce)))

(defn- pushback ^PushbackReader [rdr]
  (if (instance? PushbackReader rdr) rdr (PushbackReader. ^Reader rdr 64)))

(defn- parse* [rdr key-fn array-coerce-fn strict?]
  (finish (read-one (pushback rdr)) (key-fn->f key-fn) array-coerce-fn strict?))

(defn- parse-string*
  "parse-string and parse-string-strict. string must be a string: cheshire
  casts it, so a number or a keyword throws rather than being read as its
  printed form."
  [string key-fn array-coerce-fn strict?]
  (when string
    (when-not (string? string)
      (throw (ClassCastException. (str (.getName (class string)) " cannot be cast to java.lang.String"))))
    (if (or array-coerce-fn parse/*use-bigdecimals?*)
      (parse* (StringReader. ^String string) key-fn array-coerce-fn strict?)
      (let [kf (cond (true? key-fn) true
                     (fn? key-fn) key-fn
                     (ifn? key-fn) key-fn
                     :else false)
            v (try (spool.host/json-parse-string string kf false nil false false false)
                   (catch Exception e (throw (failures/of-text string false e))))]
        (if (and (vector? v) (not strict?))
          (lazy-seq (seq v))
          v)))))

(defn parse-string
  "Returns the Clojure value of the JSON in string, nil for nil or blank.
  key-fn true makes the keys keywords, a fn is applied to each key.
  array-coerce-fn, called with an array's field name, returns the collection
  its elements go into. A top-level array comes back as a lazy seq."
  ([string] (parse-string* string nil nil false))
  ([string key-fn] (parse-string* string key-fn nil false))
  ([^String string key-fn array-coerce-fn]
   (parse-string* string key-fn array-coerce-fn false)))

(defn parse-string-strict
  "parse-string, with a top-level array as a vector."
  ([string] (parse-string* string nil nil true))
  ([string key-fn] (parse-string* string key-fn nil true))
  ([^String string key-fn array-coerce-fn]
   (parse-string* string key-fn array-coerce-fn true)))

(defn parse-stream
  "parse-string over a java.io.Reader: the next JSON value read from it, or nil
  at its end."
  ([rdr] (parse-stream rdr nil nil))
  ([rdr key-fn] (parse-stream rdr key-fn nil))
  ([rdr key-fn array-coerce-fn]
   (when rdr
     (parse* rdr key-fn array-coerce-fn false))))

(defn parse-stream-strict
  "parse-stream, with a top-level array as a vector."
  ([rdr] (parse-stream-strict rdr nil nil))
  ([rdr key-fn] (parse-stream-strict rdr key-fn nil))
  ([rdr key-fn array-coerce-fn]
   (when rdr
     (parse* rdr key-fn array-coerce-fn true))))

(defn parsed-seq
  "A lazy seq of the JSON values read one after another from a
  java.io.Reader, until its end."
  ([reader] (parsed-seq reader nil nil))
  ([reader key-fn] (parsed-seq reader key-fn nil))
  ([reader key-fn array-coerce-fn]
   (when reader
     (let [r (pushback reader)
           kf (key-fn->f key-fn)]
       ((fn step []
          (lazy-seq
           (let [v (read-one r)]
             (when-not (identical? v eof)
               (cons (finish v kf array-coerce-fn true) (step)))))))))))

;; --- writing ------------------------------------------------------------------

(def default-pretty-print-options
  "cheshire's options for :pretty, the layout of Jackson's default pretty
  printer."
  gen/default-pretty-print-options)
(def ^{:arglists '([options])} create-pretty-printer
  "A pretty printer for generate-string's :pretty, from options merged over
  default-pretty-print-options. :indentation is a string or a count of spaces."
  gen/create-pretty-printer)

(defn generate-stream
  "Writes obj as JSON to a java.io.Writer and returns the writer. opts as for
  generate-string."
  ([obj writer] (generate-stream obj writer nil))
  ([obj ^Writer writer opts]
   (gen/generate (gen/generator writer (:pretty opts) (:escape-non-ascii opts)) obj (:date-format opts) (:ex opts) (:key-fn opts))
   (.flush writer)
   writer))

(defn- native
  "The JSON of the runtime's own writer, or nil if it can't do this."
  [obj opts]
  (when (and (not (:pretty opts)) (not (:key-fn opts)) (nil? factory/*json-factory*) (gen/native?))
    (spool.host/json-generate-string obj (if (:escape-non-ascii opts) 250 248) nil)))

(defn generate-string
  "obj as a JSON string. opts: :pretty (true, an options map, or
  create-pretty-printer's result), :escape-non-ascii, :key-fn (applied to
  keyword keys), :date-format (a SimpleDateFormat pattern, written in UTC),
  :ex (what to throw for a value with no JSON form)."
  ([obj] (generate-string obj nil))
  ([obj opts] (or (native obj opts) (str (generate-stream obj (StringWriter.) opts)))))

(defn create-generator
  "A generator that writes to a java.io.Writer."
  [writer] (gen/generator writer nil nil))
(def ^:dynamic *generator* "The generator of with-writer." nil)
(def ^:dynamic *opt-map* "The options of with-writer." nil)
(defmacro with-writer
  "Evaluate the calls of write in the body, which all write to one writer, and
  answer it."
  [[writer opt-map] & body]
  `(let [writer# ~writer]
     (binding [*generator* (create-generator writer#) *opt-map* ~opt-map]
       ~@body
       (.flush *generator*)
       writer#)))
(defn write
  "Write a value within with-writer. wholeness is :all, or for a map or a sequence
  in parts :start, without the end; :start-inner, also without the end of the values
  in it; or :end, only the end."
  ([obj] (write obj nil))
  ([obj wholeness]
   (let [whole (or wholeness :all) jg *generator* {:keys [date-format ex key-fn]} *opt-map*]
     (if (or (= whole :all) (not (coll? obj))) (gen/generate jg obj date-format ex key-fn)
       (let [start (contains? #{:start :start-inner} whole) end (= whole :end)
             inner (fn [x] (if (= whole :start-inner) (write x :start) (gen/generate jg x date-format ex key-fn)))]
         (when-not (or start end) (throw (IllegalArgumentException. (str "Unknown wholeness: " whole))))
         (if (map? obj)
           (do (when start (.writeStartObject jg))
               (doseq [[k v] obj] (.writeFieldName jg (if (keyword? k) (if key-fn (key-fn k) (subs (str k) 1)) (str k))) (inner v))
               (when end (.writeEndObject jg)))
           (do (when start (.writeStartArray jg))
               (run! inner obj)
               (when end (.writeEndArray jg)))))))))

(defn- binary [format] (throw (UnsupportedOperationException. (str "cheshire: the binary format " format " is not supported"))))
(defn generate-smile "Not supported." [& _] (binary "Smile"))
(defn generate-cbor "Not supported." [& _] (binary "CBOR"))
(defn parse-smile "Not supported." [& _] (binary "Smile"))
(defn parse-cbor "Not supported." [& _] (binary "CBOR"))
(defn parsed-smile-seq "Not supported." [& _] (binary "Smile"))

(def ^{:arglists '([string] [string key-fn] [string key-fn array-coerce-fn])}
  decode
  "parse-string."
  parse-string)
(def ^{:arglists '([string] [string key-fn] [string key-fn array-coerce-fn])}
  decode-strict
  "parse-string-strict."
  parse-string-strict)

(def ^{:arglists '([rdr] [rdr key-fn] [rdr key-fn array-coerce-fn])}
  decode-stream
  "parse-stream."
  parse-stream)
(def ^{:arglists '([obj] [obj opts])}
  encode
  "generate-string."
  generate-string)
(def ^{:arglists '([obj writer] [obj writer opts])}
  encode-stream
  "generate-stream."
  generate-stream)
(def encode-smile "Not supported." generate-smile)
(def encode-cbor "Not supported." generate-cbor)
(def decode-smile "Not supported." parse-smile)
(def decode-cbor "Not supported." parse-cbor)
