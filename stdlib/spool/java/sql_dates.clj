(ns spool.java.sql-dates
  "What java.sql.Timestamp, Date and Time have to do with java.time, and their
  valueOf of a text. src/host/dates.coil asks for these by the name of the class
  and of the method."
  (:require [spool.java :refer [defstatics!]])
  (:import (java.sql Date Time Timestamp)
           (java.time Instant LocalDate LocalDateTime LocalTime ZoneId)))

(defn- millis [^LocalDateTime x] (.toEpochMilli (.toInstant (.atZone x (ZoneId/systemDefault)))))
(defn- local ^LocalDateTime [^java.util.Date x] (LocalDateTime/ofInstant (Instant/ofEpochMilli (.getTime x)) (ZoneId/systemDefault)))
(defn- illegal [& message] (throw (if message (IllegalArgumentException. ^String (first message)) (IllegalArgumentException.))))

(defn- timestamp [x]
  (cond
    (nil? x) (throw (NullPointerException.))
    (instance? LocalDateTime x) (doto (Timestamp. (millis x)) (.setNanos (.getNano ^LocalDateTime x)))
    :else
    (let [bad "Timestamp format must be yyyy-mm-dd hh:mm:ss[.fffffffff]"
          [found y mo d h mi s fraction] (re-find #"^\s*(\d{4})-(\d{1,2})-(\d{1,2}) +(\d{1,2}):(\d{1,2}):(\d{1,2})(?:\.(\d{1,9}))?\s*$" x)
          part #(int (parse-long %))]
      (when-not found (illegal bad))
      (when-not (and (<= 1 (part mo) 12) (<= 1 (part d) 31)) (illegal bad))
      ;; Too large an hour or minute goes over into the next one, as with the old constructor.
      (Timestamp. (- (part y) 1900) (dec (part mo)) (part d) (part h) (part mi) (part s) (part (subs (str fraction "000000000") 0 9))))))

(defn- date [x]
  (cond
    (nil? x) (illegal)
    (instance? LocalDate x) (Date. (long (millis (.atStartOfDay ^LocalDate x))))
    :else (let [[found y m d] (re-find #"^(\d{4})-(\d{1,2})-(\d{1,2})$" x) m (some-> m parse-long) d (some-> d parse-long)]
            (when-not (and found (<= 1 m 12) (<= 1 d 31)) (illegal))
            (Date. (long (millis (.plusDays (LocalDateTime/of (int (parse-long y)) (int m) 1 0 0) (dec d))))))))

(defn- time-of-day [x]
  (let [at (fn [seconds] (Time. (long (millis (.plusSeconds (LocalDateTime/of 1970 1 1 0 0) seconds)))))]
    (cond
      (nil? x) (illegal)
      (instance? LocalTime x) (at (.toSecondOfDay ^LocalTime x))
      :else (let [[found h m s] (re-find #"^(\d+):(\d+):(\d+)$" x)]
              (when-not found (illegal))
              (at (+ (* 3600 (parse-long h)) (* 60 (parse-long m)) (parse-long s)))))))

(defn- from [x] (java.util.Date. (.toEpochMilli ^Instant x)))

(defstatics! "spool.sql.Dates"
  {"java.sql.Timestamp/valueOf" timestamp
   "java.sql.Timestamp/from" (fn [^Instant x] (doto (Timestamp. (* 1000 (.getEpochSecond x))) (.setNanos (.getNano x))))
   "java.sql.Timestamp/toLocalDateTime" (fn [^Timestamp x] (.withNano (local x) (.getNanos x)))
   "java.sql.Date/valueOf" date
   "java.sql.Date/from" from
   "java.sql.Date/toLocalDate" (fn [x] (.toLocalDate (local x)))
   "java.sql.Time/valueOf" time-of-day
   "java.sql.Time/from" from
   "java.sql.Time/toLocalTime" (fn [x] (.withNano (.toLocalTime (local x)) 0))})
