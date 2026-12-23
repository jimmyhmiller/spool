(ns spool.time.temporal
  "What the temporal types have in common: plus, minus, until, get, with, isSupported,
  range and query with a unit, a field, an amount or an adjuster, and TemporalAdjusters.
  Units and fields that are not of ChronoUnit and ChronoField do it themselves, as
  IsoFields does and a program can."
  (:require [spool.host :as host]
            [spool.time.impl :as impl :refer [civil-from-days days-from-civil]]
            [spool.time.util :as u]
            [spool.time.enums :as e]
            [spool.time.local :as l]
            [spool.time.amount :as a]
            [spool.time.year :as y])
  (:import (java.time.temporal Temporal TemporalAccessor TemporalAdjuster TemporalAmount TemporalField TemporalQuery TemporalUnit)))

(defn- tof [t] (impl/type-of t))
(def ^:private DATE :spool.time/local-date)
(def ^:private TIME :spool.time/local-time)
(def ^:private DT :spool.time/local-date-time)
(def ^:private YEAR :spool.time/year)
(def ^:private YM :spool.time/year-month)

(defn- given [what x] (when (nil? x) (throw (NullPointerException. what))) x)
(defn- unsupported-type [message] (throw (host/throwable "java.time.temporal.UnsupportedTemporalTypeException" message)))
(defn unsupported-field!
  "The exception for a field, by the name of its constant, that a temporal does not have."
  [f]
  (unsupported-type (str "Unsupported field: " (e/chrono-field f))))
(defn unsupported-unit! [u] (unsupported-type (str "Unsupported unit: " (if (string? u) (e/chrono-unit u) u))))

(defn unit-name "The constant's name of a ChronoUnit, or nil." [x] (when (= :spool.time/chrono-unit (tof x)) (e/cu-name x)))
(defn field-name "The constant's name of a ChronoField, or nil." [x] (when (= :spool.time/chrono-field (tof x)) (e/cf-name x)))

;; --- units ---------------------------------------------------------------------------------
;; Other namespaces add their types here: [t n unit-name] -> t.
(defonce plus-unit-fns (atom {}))
(defn register-plus-unit! [type-kw f] (swap! plus-unit-fns assoc type-kw f))

(def ^:private unit-years {"YEARS" 1 "DECADES" 10 "CENTURIES" 100 "MILLENNIA" 1000})
(def ^:private time-units #{"NANOS" "MICROS" "MILLIS" "SECONDS" "MINUTES" "HOURS" "HALF_DAYS"})
(defn- year-of-era [yr] (if (>= yr 1) yr (- 1 yr)))
(defn- checked-year [yr] (u/check-field "Year" -999999999 999999999 yr))

(declare with-field)

(defn- plus-date [d n u]
  (case u
    "DAYS" (if (zero? n) d (l/local-date (+ (l/ld-epoch-day d) n)))
    "WEEKS" (l/local-date (+ (l/ld-epoch-day d) (* 7 n)))
    "MONTHS" (l/ld-plus-months d n)
    "ERAS" (with-field d "ERA" (+ n (if (pos? (first (civil-from-days (l/ld-epoch-day d)))) 1 0)))
    (if-let [years (unit-years u)] (l/ld-plus-years d (* years n)) (unsupported-unit! u))))

(defn- plus-years [t yr n u rebuild]
  (cond (unit-years u) (rebuild (checked-year (+ yr (* n (unit-years u)))))
        (= u "ERAS") (with-field t "ERA" (+ n (if (pos? yr) 1 0)))
        :else (unsupported-unit! u)))

(defn- plus-named [t n u]
  (condp = (tof t)
    DATE (plus-date t n u)
    TIME (if (time-units u) (l/lt-plus t (* n (u/chrono-unit-nanos u))) (unsupported-unit! u))
    DT (cond (time-units u) (l/ldt-plus-nanos t (* n (u/chrono-unit-nanos u)))
             :else (l/local-dt (l/ld-epoch-day (plus-date (l/ldt-date t) n u)) (l/ldt-nod t)))
    YEAR (plus-years t (y/year-val t) n u y/year)
    YM (if (= u "MONTHS")
         (let [months (+ (* 12 (y/ym-year t)) (dec (y/ym-month t)) n)]
           (checked-year (u/floor-div months 12))
           (y/year-month 0 (inc months)))
         (plus-years t (y/ym-year t) n u #(y/year-month % (y/ym-month t))))
    (if-let [f (get @plus-unit-fns (tof t))] (f t n u) (unsupported-unit! u))))

(defn plus-unit [t n unit]
  (if-let [u (unit-name (given "unit" unit))]
    (plus-named t n u)
    (.addTo ^TemporalUnit unit t (long n))))

(defn- plus-amount [t amount sign]
  (given "amountToAdd" amount)
  (cond
    (and (a/dur? amount) (= TIME (tof t))) (l/lt-plus t (* sign (a/dur-total-nanos amount)))
    (and (a/dur? amount) (= DT (tof t))) (l/ldt-plus-nanos t (* sign (a/dur-total-nanos amount)))
    (pos? sign) (.addTo ^TemporalAmount amount t)
    :else (.subtractFrom ^TemporalAmount amount t)))

;; --- between -------------------------------------------------------------------------------
(defn date-months-between [da db]
  (let [[y1 m1 d1] (civil-from-days da) [y2 m2 d2] (civil-from-days db)
        months (- (+ (* y2 12) m2) (+ (* y1 12) m1))]
    (cond (and (pos? months) (< d2 d1)) (dec months)
          (and (neg? months) (> d2 d1)) (inc months)
          :else months)))

(defonce between-fns (atom {}))
(defn register-between! [type-kw f] (swap! between-fns assoc type-kw f))

(defn- era [yr] (if (pos? yr) 1 0))
(defn- months-in [months u]
  (cond (= u "MONTHS") months (unit-years u) (quot months (* 12 (unit-years u))) :else (unsupported-unit! u)))

(defn- date-between [da db u]
  (case u "DAYS" (- db da) "WEEKS" (quot (- db da) 7)
        "ERAS" (- (era (first (civil-from-days db))) (era (first (civil-from-days da))))
        (if (time-units u) (unsupported-unit! u) (months-in (date-months-between da db) u))))

(defn- between-named [u a b]
  (condp = (tof a)
    DATE (date-between (l/ld-epoch-day a) (l/ld-epoch-day (java.time.LocalDate/from b)) u)
    TIME (if (time-units u) (quot (- (l/lt-nano-of-day (java.time.LocalTime/from b)) (l/lt-nano-of-day a)) (u/chrono-unit-nanos u)) (unsupported-unit! u))
    DT (let [b (java.time.LocalDateTime/from b) da (l/ldt-epoch-day a) db (l/ldt-epoch-day b) na (l/ldt-nod a) nb (l/ldt-nod b)]
         (if (time-units u)
           (quot (- (+ (* db u/nanos-per-day) nb) (+ (* da u/nanos-per-day) na)) (u/chrono-unit-nanos u))
           ;; A day that is not over does not count.
           (date-between da (cond (and (> db da) (< nb na)) (dec db) (and (< db da) (> nb na)) (inc db) :else db) u)))
    YEAR (let [ya (y/year-val a) yb (y/year-val (java.time.Year/from b))]
           (cond (unit-years u) (quot (- yb ya) (unit-years u)) (= u "ERAS") (- (era yb) (era ya)) :else (unsupported-unit! u)))
    YM (let [b (java.time.YearMonth/from b)]
         (if (= u "ERAS") (- (era (y/ym-year b)) (era (y/ym-year a)))
             (months-in (- (+ (* 12 (y/ym-year b)) (y/ym-month b)) (+ (* 12 (y/ym-year a)) (y/ym-month a))) u)))
    (if-let [f (get @between-fns (tof a))] (f u a b)
      (.until ^Temporal a b (e/chrono-unit u)))))

(defn unit-between [unit a b]
  (given "endExclusive" b)
  (if-let [u (unit-name (given "unit" unit))]
    (u/exact (between-named u a b))
    (.between ^TemporalUnit unit a b)))

;; --- fields --------------------------------------------------------------------------------
(declare supports-named?)
(defonce get-field-fns (atom {}))
(defn register-get-field! [type-kw f] (swap! get-field-fns assoc type-kw f))
(defonce with-field-fns (atom {}))
(defn register-with-field! [type-kw f] (swap! with-field-fns assoc type-kw f))

(defn- date-field [ed f]
  (let [[yr m d] (civil-from-days ed)]
    (case f "YEAR" yr "MONTH_OF_YEAR" m "DAY_OF_MONTH" d
         "DAY_OF_WEEK" (l/ld-dow ed) "DAY_OF_YEAR" (l/ld-day-of-year ed) "EPOCH_DAY" ed
         "PROLEPTIC_MONTH" (+ (* yr 12) (dec m))
         "YEAR_OF_ERA" (year-of-era yr) "ERA" (era yr)
         "ALIGNED_DAY_OF_WEEK_IN_MONTH" (inc (rem (dec d) 7))
         "ALIGNED_WEEK_OF_MONTH" (inc (quot (dec d) 7))
         "ALIGNED_DAY_OF_WEEK_IN_YEAR" (inc (rem (dec (l/ld-day-of-year ed)) 7))
         "ALIGNED_WEEK_OF_YEAR" (inc (quot (dec (l/ld-day-of-year ed)) 7))
         (unsupported-field! f))))

(defn- time-field [nod f]
  (let [h (l/lt-hour nod) mi (l/lt-minute nod) s (l/lt-second nod) na (l/lt-nano nod)]
    (case f "HOUR_OF_DAY" h "MINUTE_OF_HOUR" mi "SECOND_OF_MINUTE" s "NANO_OF_SECOND" na
         "NANO_OF_DAY" nod "MILLI_OF_DAY" (quot nod 1000000) "MICRO_OF_DAY" (quot nod 1000)
         "SECOND_OF_DAY" (quot nod u/nanos-per-sec) "MINUTE_OF_DAY" (quot nod (* 60 u/nanos-per-sec))
         "MILLI_OF_SECOND" (quot na 1000000) "MICRO_OF_SECOND" (quot na 1000)
         "CLOCK_HOUR_OF_DAY" (if (zero? h) 24 h) "HOUR_OF_AMPM" (mod h 12)
         "CLOCK_HOUR_OF_AMPM" (let [x (mod h 12)] (if (zero? x) 12 x)) "AMPM_OF_DAY" (quot h 12)
         (unsupported-field! f))))

(defn- year-field [yr f] (case f "YEAR" yr "YEAR_OF_ERA" (year-of-era yr) "ERA" (era yr) (unsupported-field! f)))

(defn- get-named [t f]
  (condp = (tof t)
    DATE (date-field (l/ld-epoch-day t) f)
    TIME (time-field (l/lt-nano-of-day t) f)
    DT (if (contains? u/date-based-fields f) (date-field (l/ldt-epoch-day t) f) (time-field (l/ldt-nod t) f))
    YEAR (year-field (y/year-val t) f)
    YM (case f "MONTH_OF_YEAR" (y/ym-month t) "PROLEPTIC_MONTH" (+ (* (y/ym-year t) 12) (dec (y/ym-month t))) (year-field (y/ym-year t) f))
    :spool.time/month-day (case f "MONTH_OF_YEAR" (y/md-month t) "DAY_OF_MONTH" (y/md-day t) (unsupported-field! f))
    :spool.time/month (if (= f "MONTH_OF_YEAR") (e/month-val t) (unsupported-field! f))
    :spool.time/day-of-week (if (= f "DAY_OF_WEEK") (e/dow-val t) (unsupported-field! f))
    (if-let [g (get @get-field-fns (tof t))] (g t f) (.getLong ^TemporalAccessor t (e/chrono-field f)))))

(defn get-long [t field]
  (if-let [f (field-name (given "field" field))] (get-named t f) (.getFrom ^TemporalField field t)))

(defn- get-int [t field]
  (let [f (field-name (given "field" field))]
    (if (and (contains? #{"NANO_OF_DAY" "MICRO_OF_DAY" "EPOCH_DAY" "PROLEPTIC_MONTH" "INSTANT_SECONDS"} f) (supports-named? t f))
      (unsupported-type (str "Invalid field '" field "' for get() method, use getLong() instead"))
      (get-long t field))))

(defn- with-year [d yr] (l/ld-with d :year (checked-year yr)))
(defn- with-date [d f v]
  (let [now #(date-field (l/ld-epoch-day d) f) days #(l/local-date (+ (l/ld-epoch-day d) %))]
    (case f
      "YEAR" (with-year d v) "MONTH_OF_YEAR" (l/ld-with d :month v) "DAY_OF_MONTH" (l/ld-with d :day v) "DAY_OF_YEAR" (l/ld-with d :doy v)
      "EPOCH_DAY" (l/local-date v) "PROLEPTIC_MONTH" (l/ld-plus-months d (- v (now)))
      "YEAR_OF_ERA" (with-year d (if (pos? (date-field (l/ld-epoch-day d) "YEAR")) v (- 1 v)))
      "ERA" (if (= v (now)) d (with-year d (- 1 (date-field (l/ld-epoch-day d) "YEAR"))))
      ("DAY_OF_WEEK" "ALIGNED_DAY_OF_WEEK_IN_MONTH" "ALIGNED_DAY_OF_WEEK_IN_YEAR") (days (- v (now)))
      ("ALIGNED_WEEK_OF_MONTH" "ALIGNED_WEEK_OF_YEAR") (days (* 7 (- v (now))))
      (unsupported-field! f))))

(defn- with-time [t f v]
  (let [now #(time-field (l/lt-nano-of-day t) f) sec u/nanos-per-sec plus #(l/lt-plus t (* %1 %2))]
    (case f
      "HOUR_OF_DAY" (l/lt-with t :hour v) "MINUTE_OF_HOUR" (l/lt-with t :minute v) "SECOND_OF_MINUTE" (l/lt-with t :second v)
      "NANO_OF_SECOND" (l/lt-with t :nano v) "MICRO_OF_SECOND" (l/lt-with t :nano (* v 1000)) "MILLI_OF_SECOND" (l/lt-with t :nano (* v 1000000))
      "NANO_OF_DAY" (l/local-time v) "MICRO_OF_DAY" (l/local-time (* v 1000)) "MILLI_OF_DAY" (l/local-time (* v 1000000))
      "SECOND_OF_DAY" (plus (- v (now)) sec) "MINUTE_OF_DAY" (plus (- v (now)) (* 60 sec))
      "HOUR_OF_AMPM" (plus (- v (now)) (* 3600 sec)) "CLOCK_HOUR_OF_AMPM" (plus (- (rem v 12) (rem (now) 12)) (* 3600 sec))
      "CLOCK_HOUR_OF_DAY" (l/lt-with t :hour (rem v 24)) "AMPM_OF_DAY" (plus (- v (now)) (* 12 3600 sec))
      (unsupported-field! f))))

(defn- with-years [t yr f v rebuild]
  (case f "YEAR" (rebuild v) "YEAR_OF_ERA" (rebuild (if (pos? yr) v (- 1 v))) "ERA" (if (= v (era yr)) t (rebuild (- 1 yr))) (unsupported-field! f)))

(defn- with-field [t f v]
  (when-not (supports-named? t f) (unsupported-field! f))
  (e/check-valid f v)
  (condp = (tof t)
    DATE (with-date t f v)
    TIME (with-time t f v)
    DT (if (contains? u/date-based-fields f)
         (l/ldt-combine (with-date (l/ldt-date t) f v) (l/ldt-time t))
         (l/ldt-combine (l/ldt-date t) (with-time (l/ldt-time t) f v)))
    YEAR (with-years t (y/year-val t) f v y/year)
    YM (case f "MONTH_OF_YEAR" (y/year-month (y/ym-year t) v) "PROLEPTIC_MONTH" (y/year-month 0 (inc v))
             (with-years t (y/ym-year t) f v #(y/year-month (checked-year %) (y/ym-month t))))
    (if-let [g (get @with-field-fns (tof t))] (g t f v) (unsupported-field! f))))

(defn- with-any [t field v]
  (if-let [f (field-name (given "field" field))] (with-field t f v) (.adjustInto ^TemporalField field t (long v))))

;; --- isSupported and range -------------------------------------------------------------------
(def ^:private year-fields #{"YEAR" "YEAR_OF_ERA" "ERA"})
(defn- time-field? [f] (not (or (contains? u/date-based-fields f) (contains? #{"INSTANT_SECONDS" "OFFSET_SECONDS"} f))))
(defn- supports-named? [t f]
  (condp = (tof t)
    DATE (contains? u/date-based-fields f)
    TIME (time-field? f)
    DT (or (contains? u/date-based-fields f) (time-field? f))
    YEAR (contains? year-fields f)
    YM (or (contains? year-fields f) (contains? #{"MONTH_OF_YEAR" "PROLEPTIC_MONTH"} f))
    :spool.time/month-day (contains? #{"MONTH_OF_YEAR" "DAY_OF_MONTH"} f)
    :spool.time/month (= f "MONTH_OF_YEAR")
    :spool.time/day-of-week (= f "DAY_OF_WEEK")
    :spool.time/instant (contains? #{"INSTANT_SECONDS" "NANO_OF_SECOND" "MICRO_OF_SECOND" "MILLI_OF_SECOND"} f)
    false))
(defn- supports-unit? [t u]
  (let [years (or (contains? unit-years u) (= u "ERAS")) dates (or years (contains? #{"DAYS" "WEEKS" "MONTHS"} u))]
    (condp = (tof t)
      DATE dates TIME (contains? time-units u) DT (or dates (contains? time-units u))
      YEAR years YM (or years (= u "MONTHS")) :spool.time/instant (or (contains? time-units u) (= u "DAYS")) false)))

(defn- supported? [t x]
  (cond (nil? x) false
        (field-name x) (supports-named? t (field-name x))
        (unit-name x) (supports-unit? t (unit-name x))
        (instance? TemporalField x) (.isSupportedBy ^TemporalField x t)
        :else (.isSupportedBy ^TemporalUnit x t)))

(defn temporal-range [t field]
  (let [f (field-name (given "field" field)) yr #(get-named t "YEAR") upto #(e/value-range 1 1 % %)]
    (cond
      (nil? f) (.rangeRefinedBy ^TemporalField field t)
      (not (supports-named? t f)) (unsupported-field! f)
      (= f "YEAR_OF_ERA") (upto (if (pos? (yr)) 999999999 1000000000))
      (#{DATE DT} (tof t)) (case f "DAY_OF_MONTH" (upto (u/len-of-month (yr) (get-named t "MONTH_OF_YEAR")))
                                 "DAY_OF_YEAR" (upto (if (u/leap? (yr)) 366 365))
                                 "ALIGNED_WEEK_OF_MONTH" (upto (if (and (= 2 (get-named t "MONTH_OF_YEAR")) (not (u/leap? (yr)))) 4 5))
                                 (e/field-range f))
      (and (= f "DAY_OF_MONTH") (= :spool.time/month-day (tof t)))
      (let [m (y/md-month t)] (e/value-range 1 1 (if (= m 2) 28 (u/len-of-month 1 m)) (u/len-of-month 4 m)))
      :else (e/field-range f))))

;; --- adjusters -------------------------------------------------------------------------------
(defn- adjuster [proc] (impl/value :spool.time/temporal-adjuster {:proc proc}))

(defn- adjust-into
  "The temporal T with the fields of ADJ, a value of java.time."
  [adj t]
  (let [with (fn [t f v] (.with ^Temporal t (e/chrono-field f) (long v)))]
    (condp = (tof adj)
      DATE (with t "EPOCH_DAY" (l/ld-epoch-day adj))
      TIME (with t "NANO_OF_DAY" (l/lt-nano-of-day adj))
      DT (-> t (with "EPOCH_DAY" (l/ldt-epoch-day adj)) (with "NANO_OF_DAY" (l/ldt-nod adj)))
      YEAR (with t "YEAR" (y/year-val adj))
      YM (with t "PROLEPTIC_MONTH" (get-named adj "PROLEPTIC_MONTH"))
      :spool.time/month-day (let [t (with t "MONTH_OF_YEAR" (y/md-month adj))]
                              (with t "DAY_OF_MONTH" (min (y/md-day adj) (.getMaximum (.range ^TemporalAccessor t (e/chrono-field "DAY_OF_MONTH"))))))
      :spool.time/month (with t "MONTH_OF_YEAR" (e/month-val adj))
      :spool.time/day-of-week (with t "DAY_OF_WEEK" (e/dow-val adj))
      :spool.time/instant (-> t (with "INSTANT_SECONDS" (get-named adj "INSTANT_SECONDS")) (with "NANO_OF_SECOND" (get-named adj "NANO_OF_SECOND"))))))

(defn apply-adjuster [t adj]
  (given "adjuster" adj)
  (condp = (tof adj)
    :spool.time/temporal-adjuster (let [proc (impl/field adj :proc)] (if (= DT (tof t)) (l/ldt-combine (proc (l/ldt-date t)) (l/ldt-time t)) (proc t)))
    (tof t) adj
    DATE (if (= DT (tof t)) (l/ldt-combine adj (l/ldt-time t)) (adjust-into adj t))
    TIME (if (= DT (tof t)) (l/ldt-combine (l/ldt-date t) adj) (adjust-into adj t))
    (if (fn? adj) (adj t) (.adjustInto ^TemporalAdjuster adj t))))

(defn- next-dow [d target same?]
  (let [cur (l/ld-dow (l/ld-epoch-day d)) delta (u/floor-mod (- target cur) 7)
        step (if (and same? (zero? delta)) 0 (if (zero? delta) 7 delta))]
    (l/local-date (+ (l/ld-epoch-day d) step))))
(defn- prev-dow [d target same?]
  (let [cur (l/ld-dow (l/ld-epoch-day d)) delta (u/floor-mod (- cur target) 7)
        step (if (and same? (zero? delta)) 0 (if (zero? delta) 7 delta))]
    (l/local-date (- (l/ld-epoch-day d) step))))
(defn- dow-target [dow]
  (if (and (impl/jt? dow) (= :spool.time/day-of-week (impl/type-of dow))) (e/dow-val dow) (u/->long dow)))
(defn- first-day-of-month [d] (let [[yr m _] (civil-from-days (l/ld-epoch-day d))] (l/local-date (days-from-civil yr m 1))))
(defn- last-day-of-month [d] (let [[yr m _] (civil-from-days (l/ld-epoch-day d))] (l/local-date (days-from-civil yr m (u/len-of-month yr m)))))
(defn- dow-in-month [d ordinal target]
  (let [[yr m _] (civil-from-days (l/ld-epoch-day d))]
    (if (>= ordinal 0)
      (let [fm (next-dow (l/local-date (days-from-civil yr m 1)) target true)]
        (l/local-date (+ (l/ld-epoch-day fm) (* 7 (dec (max 1 ordinal))))))
      (let [lm (prev-dow (last-day-of-month d) target true)]
        (l/local-date (- (l/ld-epoch-day lm) (* 7 (dec (- ordinal)))))))))

(doseq [n ["TemporalAdjusters" "java.time.temporal.TemporalAdjusters"]]
  (__register-class-statics! n
    {"firstDayOfMonth" (fn [] (adjuster first-day-of-month))
     "lastDayOfMonth" (fn [] (adjuster last-day-of-month))
     "firstDayOfNextMonth" (fn [] (adjuster (fn [d] (l/local-date (inc (l/ld-epoch-day (last-day-of-month d)))))))
     "firstDayOfYear" (fn [] (adjuster (fn [d] (let [[yr _ _] (civil-from-days (l/ld-epoch-day d))] (l/local-date (days-from-civil yr 1 1))))))
     "lastDayOfYear" (fn [] (adjuster (fn [d] (let [[yr _ _] (civil-from-days (l/ld-epoch-day d))] (l/local-date (days-from-civil yr 12 31))))))
     "firstDayOfNextYear" (fn [] (adjuster (fn [d] (let [[yr _ _] (civil-from-days (l/ld-epoch-day d))] (l/local-date (days-from-civil (inc yr) 1 1))))))
     "dayOfWeekInMonth" (fn [ordinal dow] (adjuster (fn [d] (dow-in-month d (u/->long ordinal) (dow-target dow)))))
     "firstInMonth" (fn [dow] (adjuster (fn [d] (dow-in-month d 1 (dow-target dow)))))
     "lastInMonth" (fn [dow] (adjuster (fn [d] (dow-in-month d -1 (dow-target dow)))))
     "next" (fn [dow] (adjuster (fn [d] (next-dow d (dow-target dow) false))))
     "nextOrSame" (fn [dow] (adjuster (fn [d] (next-dow d (dow-target dow) true))))
     "previous" (fn [dow] (adjuster (fn [d] (prev-dow d (dow-target dow) false))))
     "previousOrSame" (fn [dow] (adjuster (fn [d] (prev-dow d (dow-target dow) true))))
     "ofDateAdjuster" (fn [f] (adjuster (fn [d] (f d))))}))

(impl/register-type! :spool.time/temporal-adjuster
  {:eq identical? :hash (fn [_] 0) :str (fn [_] "TemporalAdjuster") :cmp nil
   :classes #{"java.time.temporal.TemporalAdjuster" "TemporalAdjuster"}})
(__register-class-methods! :spool.time/temporal-adjuster {"adjustInto" (fn [adj t] (apply-adjuster t adj))})

;; --- the methods -------------------------------------------------------------------------------
(def ^:private accessor-methods
  {"get" get-int "getLong" get-long "isSupported" supported? "range" temporal-range
   "query" (fn [t q] (.queryFrom ^TemporalQuery (given "query" q) t))})
(def generic-methods
  (merge accessor-methods
    {"plus" (fn ([t amt] (plus-amount t amt 1)) ([t n unit] (plus-unit t (u/->long n) unit)))
     "minus" (fn ([t amt] (plus-amount t amt -1)) ([t n unit] (plus-unit t (- (u/->long n)) unit)))
     "until" (fn ([t o] (a/per-between t (java.time.LocalDate/from o))) ([t o unit] (unit-between unit t o)))
     "with" (fn ([t adj] (apply-adjuster t adj)) ([t f v] (with-any t f (u/->long v))))
     "adjustInto" adjust-into}))
(def ^:private formatted {"format" (fn [t f] (.format ^java.time.format.DateTimeFormatter (given "formatter" f) t))})

(__register-class-methods! TIME {"truncatedTo" (fn [t unit] (l/local-time (a/truncate-nanos (l/lt-nano-of-day t) unit)))})
(__register-class-methods! DT
  {"truncatedTo" (fn [t unit] (l/local-dt (l/ldt-epoch-day t) (if (= "DAYS" (unit-name unit)) 0 (a/truncate-nanos (l/ldt-nod t) unit))))})
(doseq [tk [DATE TIME DT YEAR YM]] (__register-class-methods! tk (merge generic-methods formatted)))
(__register-class-methods! :spool.time/month-day (merge accessor-methods formatted {"adjustInto" adjust-into}))
(doseq [tk [:spool.time/month :spool.time/day-of-week]]
  (__register-class-methods! tk (assoc accessor-methods "adjustInto" adjust-into)))

;; Month/from and DayOfWeek/from: the constant itself, or the field read off any
;; temporal through its own get, so a type a library adds (ZonedDateTime,
;; OffsetDateTime) answers as soon as it answers get. A temporal without the
;; field is the JDK's DateTimeException, with get's exception as its cause.
(defn- enum-from [what kind field ctor]
  (fn [t]
    (cond
      (nil? t) (throw (spool.host/throwable "java.lang.NullPointerException" "temporal"))
      (and (impl/jt? t) (= kind (tof t))) t
      :else
      (try (ctor (.get ^TemporalAccessor t (e/chrono-field field)))
           (catch java.time.DateTimeException ex
             (throw (spool.host/throwable "java.time.DateTimeException"
                                         (str "Unable to obtain " what " from TemporalAccessor: "
                                              t " of type " (.getName (class t)))
                                         ex)))))))
;; Year/from, YearMonth/from and MonthDay/from: the same shape, reading each of
;; their fields off the temporal through its get.
(defn- fields-from [what kind fields ctor]
  (fn [t]
    (cond
      (nil? t) (throw (spool.host/throwable "java.lang.NullPointerException" "temporal"))
      (and (impl/jt? t) (= kind (tof t))) t
      :else
      (try (apply ctor (mapv #(.get ^TemporalAccessor t (e/chrono-field %)) fields))
           (catch java.time.DateTimeException ex
             (l/from-dte! what t ex))))))
(doseq [n ["Year" "java.time.Year"]]
  (__register-class-statics! n {"from" (fields-from "Year" :spool.time/year ["YEAR"] y/year)}))
(doseq [n ["YearMonth" "java.time.YearMonth"]]
  (__register-class-statics! n {"from" (fields-from "YearMonth" :spool.time/year-month ["YEAR" "MONTH_OF_YEAR"] y/year-month)}))
(doseq [n ["MonthDay" "java.time.MonthDay"]]
  (__register-class-statics! n {"from" (fields-from "MonthDay" :spool.time/month-day ["MONTH_OF_YEAR" "DAY_OF_MONTH"] y/month-day)}))

(doseq [n ["Month" "java.time.Month"]]
  (__register-class-statics! n {"from" (enum-from "Month" :spool.time/month "MONTH_OF_YEAR" e/month)}))
(doseq [n ["DayOfWeek" "java.time.DayOfWeek"]]
  (__register-class-statics! n {"from" (enum-from "DayOfWeek" :spool.time/day-of-week "DAY_OF_WEEK" e/dow)}))

;; --- units, fields and amounts ------------------------------------------------------------------
(__register-class-methods! :spool.time/chrono-unit
  {"between" (fn [u a b] (.until ^Temporal a b u))
   "addTo" (fn [u t n] (.plus ^Temporal t (long n) u))
   "getDuration" (fn [u] (if-let [n (u/chrono-unit-nanos (e/cu-name u))] (a/dur-of-nanos n) (a/dur-of-nanos (+ (* Long/MAX_VALUE (bigint u/nanos-per-sec)) 999999999))))
   "isSupportedBy" (fn [u t] (.isSupported ^Temporal t u))})
(__register-class-methods! :spool.time/chrono-field
  {"getFrom" (fn [f t] (.getLong ^TemporalAccessor t f))
   "adjustInto" (fn [f t v] (.with ^Temporal t f (long v)))
   "isSupportedBy" (fn [f t] (.isSupported ^TemporalAccessor t f))
   "rangeRefinedBy" (fn [f t] (.range ^TemporalAccessor t f))})

(def ^:private seconds (e/chrono-unit "SECONDS"))
(def ^:private nanos (e/chrono-unit "NANOS"))
(def ^:private period-units (mapv e/chrono-unit ["YEARS" "MONTHS" "DAYS"]))
(defn- add [t n unit] (if (zero? n) t (.plus ^Temporal t (long n) unit)))
(defn- add-duration [t d sign] (-> t (add (* sign (a/dur-secs d)) seconds) (add (* sign (a/dur-nanos d)) nanos)))
(defn- add-period [t p sign]
  (let [years (a/per-years p) months (a/per-months p)
        t (if (zero? months) (add t (* sign years) (first period-units)) (add t (* sign (+ (* 12 years) months)) (second period-units)))]
    (add t (* sign (a/per-days p)) (peek period-units))))
(__register-class-methods! :spool.time/duration
  {"addTo" (fn [d t] (add-duration t d 1)) "subtractFrom" (fn [d t] (add-duration t d -1))
   "getUnits" (fn [_] [seconds nanos])
   "get" (fn [d u] (case (unit-name u) "SECONDS" (a/dur-secs d) "NANOS" (a/dur-nanos d) (unsupported-unit! u)))})
(__register-class-methods! :spool.time/period
  {"addTo" (fn [p t] (add-period t p 1)) "subtractFrom" (fn [p t] (add-period t p -1))
   "getUnits" (fn [_] period-units)
   "get" (fn [p u] (case (unit-name u) "YEARS" (a/per-years p) "MONTHS" (a/per-months p) "DAYS" (a/per-days p) (unsupported-unit! u)))})
