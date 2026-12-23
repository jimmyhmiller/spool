(ns spool.more.calendar
  "What the runtime's Calendar lacks. src/rt/supplements.coil lists these
  members. Its weeks begin on Sunday, and the first one has January 1st."
  (:import (java.time Instant LocalDate Year ZoneId ZonedDateTime)
           (java.util Calendar GregorianCalendar TimeZone)))

(defn- date ^LocalDate [^Calendar c]
  (LocalDate/of (.get c Calendar/YEAR) (inc (.get c Calendar/MONTH)) (.get c Calendar/DAY_OF_MONTH)))
(defn- week-day "0 for Sunday" [^LocalDate d] (mod (.getValue (.getDayOfWeek d)) 7))
(defn- weeks-to "The weeks from the first to the date whose number in the year or month is n." [^LocalDate d n]
  (quot (+ (dec n) (mod (- (week-day d) (dec n)) 7)) 7))

;; Of each field the least value, the greatest one, and the least that the greatest one can be,
;; for which the change to the Gregorian calendar counts, too.
(def ^:private limits
  {Calendar/ERA [0 1 1] Calendar/YEAR [1 292278994 292269054] Calendar/MONTH [0 11 11] Calendar/WEEK_OF_YEAR [1 53 50]
   Calendar/WEEK_OF_MONTH [0 6 3] Calendar/DAY_OF_MONTH [1 31 28] Calendar/DAY_OF_YEAR [1 366 355] Calendar/DAY_OF_WEEK [1 7 7]
   Calendar/DAY_OF_WEEK_IN_MONTH [1 6 3] Calendar/AM_PM [0 1 1] Calendar/HOUR [0 11 11] Calendar/HOUR_OF_DAY [0 23 23]
   Calendar/MINUTE [0 59 59] Calendar/SECOND [0 59 59] Calendar/MILLISECOND [0 999 999]
   Calendar/ZONE_OFFSET [-46800000 50400000 50400000] Calendar/DST_OFFSET [0 7200000 1200000]})
(defn- limit [i] (fn [_ field] (or (get-in limits [field i]) (throw (ArrayIndexOutOfBoundsException. (str "Index " field " out of bounds for length 17"))))))
(defn- weeks-in-year [^LocalDate d]
  ;; A week that has the next January 1st belongs to the next year.
  (let [last-day (LocalDate/of (.getYear d) 12 31)
        n (inc (weeks-to last-day (.getDayOfYear last-day)))]
    (if (= 6 (week-day last-day)) n (dec n))))
(defn- actual-maximum [c field]
  (let [d (date c)]
    (condp = field
      Calendar/DAY_OF_MONTH (.lengthOfMonth d)
      Calendar/DAY_OF_YEAR (.lengthOfYear d)
      Calendar/WEEK_OF_YEAR (weeks-in-year d)
      Calendar/WEEK_OF_MONTH (let [end (.withDayOfMonth d (.lengthOfMonth d))] (inc (weeks-to end (.getDayOfMonth end))))
      Calendar/DAY_OF_WEEK_IN_MONTH (inc (quot (- (.lengthOfMonth d) (inc (mod (dec (.getDayOfMonth d)) 7))) 7))
      ((limit 1) c field))))
(defn- actual-minimum [c field]
  (if (= field Calendar/WEEK_OF_MONTH) 1 ((limit 0) c field)))
(defn- week-year [c]
  (let [d (date c) end (LocalDate/of (.getYear d) 12 31)]
    (if (and (not= 6 (week-day end)) (<= (- (.getDayOfYear end) (.getDayOfYear d)) (week-day end))) (inc (.getYear d)) (.getYear d))))
(defn- moment ^Instant [^Calendar c] (Instant/ofEpochMilli (.getTimeInMillis c)))

(spool.host/supplement! "java.util.Calendar" {}
  {"getMinimum" (limit 0) "getGreatestMinimum" (limit 0) "getMaximum" (limit 1) "getLeastMaximum" (limit 2)
   "getActualMaximum" actual-maximum "getActualMinimum" actual-minimum
   "getFirstDayOfWeek" (constantly 1) "getMinimalDaysInFirstWeek" (constantly 1) "isLenient" (constantly true)
   "getWeekYear" week-year "getWeeksInWeekYear" #(weeks-in-year (LocalDate/of (int (week-year %)) 6 1)) "isWeekDateSupported" (constantly true)
   "getCalendarType" (constantly "gregory") "isSet" (fn [_ field] (<= 0 field 16)) "toInstant" moment
   "clone" (fn [^Calendar c] (doto (GregorianCalendar. (.getTimeZone c)) (.setTimeInMillis (.getTimeInMillis c))))})
(spool.host/supplement! "java.util.GregorianCalendar"
  {"from" (fn [^ZonedDateTime t]
            (doto (GregorianCalendar. (TimeZone/getTimeZone (.getId (.getZone t)))) (.setTimeInMillis (.toEpochMilli (.toInstant t)))))}
  {"isLeapYear" (fn [_ year] (Year/isLeap year))
   "toZonedDateTime" (fn [^Calendar c] (ZonedDateTime/ofInstant (moment c) (ZoneId/of (.getID (.getTimeZone c)) ZoneId/SHORT_IDS)))})
