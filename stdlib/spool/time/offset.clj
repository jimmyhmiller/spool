(ns spool.time.offset
  "ZoneOffset, and what OffsetDateTime has without a database of time zones. spool.time.zone
  has the rest."
  (:require [spool.host :as host]
            [spool.time.base]
            [spool.time.impl :as impl]
            [spool.time.local :as local]
            [spool.time.util :as time]
            [spool.time.temporal :as temporal]
            [spool.time.enums :as enums])
  (:import [java.time LocalDateTime ZoneOffset]
           [java.time.temporal ChronoField]))

(defn- invalid [message] (throw (host/throwable "java.time.DateTimeException" message)))
(defn- seconds [z] (impl/field z :secs))
(defn- offset-id [z]
  (let [s (seconds z) n (abs s)]
    (if (zero? n) "Z"
      (str (if (neg? s) "-" "+") (time/pad2 (quot n 3600)) ":" (time/pad2 (mod (quot n 60) 60))
           (when-not (zero? (mod n 60)) (str ":" (time/pad2 (mod n 60))))))))

(impl/register-type! :spool.time/zone-offset
  {:eq (fn [a b] (= (seconds a) (seconds b))) :hash seconds :str offset-id
   :cmp (fn [a b] (- (seconds b) (seconds a)))
   :classes #{"java.time.ZoneOffset" "ZoneOffset" "java.time.ZoneId" "ZoneId"
              "java.time.temporal.TemporalAccessor" "TemporalAccessor"
              "java.time.temporal.TemporalAdjuster" "TemporalAdjuster"
              "java.lang.Comparable" "Comparable"}})

;; As in ZoneOffset, intern the bounded set of quarter-hour offsets.
(def ^:private quarter-hour (memoize (fn [s] (impl/value :spool.time/zone-offset {:secs s}))))
(defn- offset [s]
  (when-not (<= -64800 s 64800) (invalid "Zone offset not in valid range: -18:00 to +18:00"))
  (if (zero? (rem s 900)) (quarter-hour s) (impl/value :spool.time/zone-offset {:secs s})))

(defn- components [h m s]
  (let [h (time/->long h) m (time/->long m) s (time/->long s)]
    (cond
      (> (abs h) 18) (invalid (str "Zone offset hours not in valid range: value " h " is not in the range -18 to 18"))
      (and (pos? h) (or (neg? m) (neg? s))) (invalid "Zone offset minutes and seconds must be positive because hours is positive")
      (and (neg? h) (or (pos? m) (pos? s))) (invalid "Zone offset minutes and seconds must be negative because hours is negative")
      (neg? (* m s)) (invalid "Zone offset minutes and seconds must have the same sign")
      (> (abs m) 59) (invalid (str "Zone offset minutes not in valid range: value " m " is not in the range -59 to 59"))
      (> (abs s) 59) (invalid (str "Zone offset seconds not in valid range: value " s " is not in the range -59 to 59"))
      :else (offset (+ (* h 3600) (* m 60) s)))))

(defn- parse-offset [id]
  (when (nil? id) (throw (NullPointerException. "offsetId")))
  (if (= id "Z") (offset 0)
    (if-let [[_ sign hour _ minute second] (or (re-matches #"([+-])([0-9]{2})(:?)([0-9]{2})(?:\3([0-9]{2}))?" id)
                                               (re-matches #"([+-])([0-9]{1,2})" id))]
      (let [number #(* (if (= sign "-") -1 1) (if % (Long/parseLong %) 0))]
        (components (number hour) (number minute) (number second)))
      (invalid (str "Invalid ID for ZoneOffset, invalid format: " id)))))

(__register-class-statics! "java.time.ZoneOffset"
  {"of" parse-offset "ofTotalSeconds" #(offset (time/->long %))
   "ofHours" #(components % 0 0) "ofHoursMinutes" #(components %1 %2 0)
   "ofHoursMinutesSeconds" components "UTC" (offset 0) "MIN" (offset -64800) "MAX" (offset 64800)})

(defn- offset-field [z f]
  (if (= f ChronoField/OFFSET_SECONDS) (seconds z) (temporal/unsupported-field! (enums/cf-name f))))

(__register-class-methods! :spool.time/zone-offset
  {"getId" offset-id "getTotalSeconds" seconds "toString" offset-id
   "isSupported" (fn [_ f] (= f ChronoField/OFFSET_SECONDS))
   "get" offset-field "getLong" offset-field "normalized" identity "compareTo" compare})

(defn- date-time [x] (impl/field x :local))
(defn- zone [x] (impl/field x :offset))
(defn- epoch-second [x] (.toEpochSecond (date-time x) (zone x)))
(defn- to-instant [x] (.toInstant (date-time x) (zone x)))
(defn- stamp [x] (str (date-time x) (zone x)))
(defn with-offset [dt z]
  (when (nil? dt) (throw (NullPointerException. "dateTime")))
  (when (nil? z) (throw (NullPointerException. "offset")))
  (impl/value :spool.time/offset-date-time {:local dt :offset z}))

(impl/register-type! :spool.time/offset-date-time
  {:eq (fn [a b] (and (= (date-time a) (date-time b)) (= (zone a) (zone b))))
   :hash #(hash [(date-time %) (zone %)]) :str stamp
   :cmp (fn [a b] (let [c (compare (to-instant a) (to-instant b))]
                    (if (zero? c) (compare (date-time a) (date-time b)) c)))
   :classes #{"java.time.OffsetDateTime" "OffsetDateTime"
              "java.time.temporal.TemporalAccessor" "TemporalAccessor"
              "java.time.temporal.Temporal" "Temporal"
              "java.time.temporal.TemporalAdjuster" "TemporalAdjuster"
              "java.lang.Comparable" "Comparable"}})

(__register-class-statics! "java.time.OffsetDateTime"
  {"of" (fn ([dt z] (with-offset dt z))
            ([date time z] (with-offset (LocalDateTime/of date time) z))
            ([y m d h minutes s n z] (with-offset (LocalDateTime/of y m d h minutes s n) z)))})

(__register-class-methods! :spool.time/local-date-time {"atOffset" with-offset})
(__register-class-methods! :spool.time/instant
  {"atOffset" (fn [x z]
                (when (nil? z) (throw (NullPointerException. "offset")))
                (with-offset (LocalDateTime/ofEpochSecond (.getEpochSecond x) (.getNano x) z) z))})
(__register-class-methods! :spool.time/offset-date-time
  {"getOffset" zone "toInstant" to-instant "toEpochSecond" epoch-second "toString" stamp
   "toLocalDateTime" date-time "toLocalDate" #(local/ldt-date (date-time %))
   "toLocalTime" #(local/ldt-time (date-time %)) "getNano" #(.getNano (date-time %))
   "getYear" #(.getYear (date-time %)) "getMonth" #(.getMonth (date-time %)) "getMonthValue" #(.getMonthValue (date-time %))
   "getDayOfMonth" #(.getDayOfMonth (date-time %)) "getDayOfYear" #(.getDayOfYear (date-time %)) "getDayOfWeek" #(.getDayOfWeek (date-time %))
   "getHour" #(.getHour (date-time %)) "getMinute" #(.getMinute (date-time %)) "getSecond" #(.getSecond (date-time %))
   "compareTo" compare "isEqual" (fn [a b] (= (to-instant a) (to-instant b)))
   "isSupported" (fn [x f] (or (= f ChronoField/INSTANT_SECONDS) (= f ChronoField/OFFSET_SECONDS)
                               (.isSupported (date-time x) f)))
   "get" (fn [x f] (cond
                     (= f ChronoField/OFFSET_SECONDS) (seconds (zone x))
                     (= f ChronoField/INSTANT_SECONDS)
                     (throw (host/throwable "java.time.temporal.UnsupportedTemporalTypeException"
                                            "Invalid field 'InstantSeconds' for get() method, use getLong() instead"))
                     :else (.get (date-time x) f)))
   "getLong" (fn [x f] (cond
                         (= f ChronoField/INSTANT_SECONDS) (epoch-second x)
                         (= f ChronoField/OFFSET_SECONDS) (seconds (zone x))
                         :else (.getLong (date-time x) f)))})
