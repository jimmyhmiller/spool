(ns spool.java.time-format
  "UTC instant formatting. Calendar patterns and named zones can be supplied
  separately by jolt-lang/time."
  (:require [clj.jvm :as jvm]
            [spool.host :as host]
            [spool.time.base]
            [spool.time.instant :as instant]
            [spool.time.util :as time])
  (:import [java.time Instant]
           [java.time.temporal ChronoField TemporalAccessor]
           [java.time.format DateTimeFormatter DateTimeFormatterBuilder]
           [java.util Locale Locale$Category]))

;; Keep implementation state out of the reflected public JVM fields.
(defn- opaque-type! [tag name]
  (host/declare-class! name ["java.lang.Object"])
  (__register-class! #(and (host/table? %) (= tag (host/ref-get % :spool/type)))
                     (constantly name) (constantly [name "java.lang.Object"])))

(opaque-type! ::formatter "java.time.format.DateTimeFormatter")
(opaque-type! ::builder "java.time.format.DateTimeFormatterBuilder")

(defn- formatter [widths locale ignore-case]
  (when (nil? locale) (throw (NullPointerException. "locale")))
  (-> (host/tagged-table ::formatter)
      (host/ref-put! :widths widths)
      (host/ref-put! :locale locale)
      (host/ref-put! :ignore-case ignore-case)))

(defn- default-locale [] (Locale/getDefault Locale$Category/FORMAT))

(jvm/deffield java.time.format.DateTimeFormatter/ISO_INSTANT java.time.format.DateTimeFormatter
  (formatter [:groups] (default-locale) true))

(defn- description [f]
  (str (when (host/ref-get f :ignore-case) "ParseCaseSensitive(false)")
       (apply str (repeat (count (host/ref-get f :widths)) "Instant()"))))

(__register-str! #(and (host/table? %) (= ::formatter (host/ref-get % :spool/type))) description)
(jvm/defmethod java.time.format.DateTimeFormatter/toString [f] String (description f))

(jvm/defmethod java.time.format.DateTimeFormatter/getLocale [f] java.util.Locale
  (host/ref-get f :locale))

(jvm/defmethod java.time.format.DateTimeFormatter/withLocale [f ^java.util.Locale locale] java.time.format.DateTimeFormatter
  (if (= (host/ref-get f :locale) locale) f
    (formatter (host/ref-get f :widths) locale (host/ref-get f :ignore-case))))

(defn- render [f ^TemporalAccessor temporal]
  (when (nil? temporal) (throw (NullPointerException. "temporal")))
  (let [widths (host/ref-get f :widths)]
    (cond
      (empty? widths) ""
      (and (= widths [:groups]) (instance? Instant temporal)) (str temporal)
      :else
      (let [seconds (.getLong temporal ChronoField/INSTANT_SECONDS)
            nanos (if (.isSupported temporal ChronoField/NANO_OF_SECOND)
                    (time/check-field "NanoOfSecond" 0 999999999 (.getLong temporal ChronoField/NANO_OF_SECOND))
                    0)]
        (apply str (map #(instant/format-epoch seconds nanos %) widths))))))

(jvm/defmethod java.time.format.DateTimeFormatter/format
  [f ^TemporalAccessor temporal] String
  (render f temporal))

(jvm/defmethod java.time.format.DateTimeFormatter/formatTo
  [f ^TemporalAccessor temporal ^Appendable out] void
  (when (nil? temporal) (throw (NullPointerException. "temporal")))
  (when (nil? out) (throw (NullPointerException. "appendable")))
  (try
    (.append out (render f temporal))
    (catch java.io.IOException e (throw (java.time.DateTimeException. (.getMessage e) e)))))

;; Builders mutate. Each formatter snapshots the vector of widths at toFormatter.
(host/define-jvm! "java.time.format.DateTimeFormatterBuilder"
  [[:constructor "java.time.format.DateTimeFormatterBuilder" "<init>" [] "java.time.format.DateTimeFormatterBuilder"
    (fn [] (host/ref-put! (host/tagged-table ::builder) :widths []))]])

(defn- append-width [b width]
  (host/ref-put! b :widths (conj (host/ref-get b :widths) width)))

(jvm/defmethod java.time.format.DateTimeFormatterBuilder/appendInstant [b] java.time.format.DateTimeFormatterBuilder
  (append-width b :groups))

(jvm/defmethod java.time.format.DateTimeFormatterBuilder/appendInstant [b ^int digits] java.time.format.DateTimeFormatterBuilder
  (when-not (<= -1 digits 9)
    (throw (IllegalArgumentException.
             (str "The fractional digits must be from -1 to 9 inclusive but was " digits))))
  (append-width b digits))

(jvm/defmethod java.time.format.DateTimeFormatterBuilder/toFormatter [b] java.time.format.DateTimeFormatter
  (formatter (host/ref-get b :widths) (default-locale) false))

(jvm/defmethod java.time.format.DateTimeFormatterBuilder/toFormatter [b ^java.util.Locale locale] java.time.format.DateTimeFormatter
  (formatter (host/ref-get b :widths) locale false))

;; Parsing returns a TemporalAccessor with the resolved instant fields. It
;; does not retain the original offset as a field or turn a leap second into
;; the first second of the next day.
(defn- parsed? [x] (and (host/table? x) (= ::parsed (host/ref-get x :spool/type))))
(__register-class! parsed? (constantly "java.time.format.Parsed")
  (constantly ["java.time.format.Parsed" "java.lang.Object" "java.time.temporal.TemporalAccessor"]))

(defn- parsed [seconds nano leap]
  (-> (host/tagged-table ::parsed)
      (host/ref-put! :leap leap)
      (host/ref-put! :fields
        (if (nil? seconds) {}
          {ChronoField/INSTANT_SECONDS seconds ChronoField/NANO_OF_SECOND nano
           ChronoField/MICRO_OF_SECOND (quot nano 1000) ChronoField/MILLI_OF_SECOND (quot nano 1000000)}))))

(defn- parsed-field [p field]
  (when (nil? field) (throw (NullPointerException. "field")))
  (or (get (host/ref-get p :fields) field)
      (throw (host/throwable "java.time.temporal.UnsupportedTemporalTypeException"
                             (str "Unsupported field: " field)))))

(defn- parsed-string [p]
  (let [fields (host/ref-get p :fields)]
    (if (empty? fields) "{},ISO"
      (str "{InstantSeconds=" (get fields ChronoField/INSTANT_SECONDS)
           ", NanoOfSecond=" (get fields ChronoField/NANO_OF_SECOND)
           ", MilliOfSecond=" (get fields ChronoField/MILLI_OF_SECOND)
           ", MicroOfSecond=" (get fields ChronoField/MICRO_OF_SECOND) "},ISO"))))

(__register-str! parsed? parsed-string)
(__register-class-methods! ::parsed
  {"getLong" parsed-field
   "get" (fn [p field]
           (let [v (parsed-field p field)]
             (when (= field ChronoField/INSTANT_SECONDS)
               (throw (host/throwable "java.time.temporal.UnsupportedTemporalTypeException"
                                      "Invalid field InstantSeconds for get() method, use getLong() instead")))
             v))
   "range" (fn [p field]
             (parsed-field p field)
             (cond
               (= field ChronoField/INSTANT_SECONDS) (java.time.temporal.ValueRange/of Long/MIN_VALUE Long/MAX_VALUE)
               (= field ChronoField/NANO_OF_SECOND) (java.time.temporal.ValueRange/of 0 999999999)
               (= field ChronoField/MICRO_OF_SECOND) (java.time.temporal.ValueRange/of 0 999999)
               (= field ChronoField/MILLI_OF_SECOND) (java.time.temporal.ValueRange/of 0 999)))
   "isSupported" (fn [p field] (contains? (host/ref-get p :fields) field))
   "toString" parsed-string
   "query" (fn [p query] (.queryFrom query p))})

(def ^:private leap-query
  (reify java.time.temporal.TemporalQuery
    (queryFrom [_ t] (boolean (and (parsed? t) (host/ref-get t :leap))))))

(jvm/defstatic java.time.format.DateTimeFormatter/parsedLeapSecond [] java.time.temporal.TemporalQuery
  leap-query)

(defn- parse-text [f text]
  (when (nil? text) (throw (NullPointerException. "text")))
  (let [s (str text) ignore-case (host/ref-get f :ignore-case)]
    (loop [widths (seq (host/ref-get f :widths)) start 0 seconds nil nano nil leap false]
      (if widths
        (let [[sec n ls end] (instant/scan-instant s start (first widths) ignore-case)]
          (when (and (some? seconds) (or (not= seconds sec) (not= nano n)))
            (time/parse-fail-at s start))
          (recur (next widths) end sec n (or leap ls)))
        (do (time/parse-end! s start) (parsed seconds nano leap))))))

(jvm/defmethod java.time.format.DateTimeFormatter/parse [f ^CharSequence text] java.time.temporal.TemporalAccessor
  (parse-text f text))

(jvm/defmethod java.time.format.DateTimeFormatter/parse
  [f ^CharSequence text ^java.time.temporal.TemporalQuery query] Object
  (when (nil? query) (throw (NullPointerException. "query")))
  (let [p (parse-text f text)]
    (try (.queryFrom query p)
         (catch RuntimeException e (time/parse-fail-resolve (str text) e)))))
