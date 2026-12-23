(ns spool.time.local
  "LocalDate, LocalTime, and LocalDateTime — the timezone-free temporals. A date
  is an epoch-day count, a time a nano-of-day count, a date-time the pair.
  atZone/atOffset and toInstant are added by the zone and instant namespaces."
  (:require [spool.time.impl :as impl :refer [days-from-civil civil-from-days]]
            [spool.time.util :as u]
            [spool.time.enums :as e]))

(defn- statics! [names members]
  (doseq [n names] (__register-class-statics! n members)))

(def ^:private npd u/nanos-per-day)
(def ^:private nps u/nanos-per-sec)

;; --- shared date/time helpers ------------------------------------------------
(defn ld-dow [ed] (inc (u/floor-mod (+ ed 3) 7)))
(defn ld-day-of-year [ed] (let [[y _ _] (civil-from-days ed)] (inc (- ed (days-from-civil y 1 1)))))
(defn iso-date-str [ed] (let [[y m d] (civil-from-days ed)] (str (u/pad4 y) "-" (u/pad2 m) "-" (u/pad2 d))))
(defn iso-datetime-str [ed nod] (str (iso-date-str ed) "T" (u/iso-time-str nod)))

(defn- resolve-date
  "The epoch day of fields parsed from text, resolved strictly as the JDK does:
  a month or day out of range is a parse error, not a date rolled over."
  [text y m d]
  (try (u/check-date y m d)
       (catch java.time.DateTimeException e (u/parse-fail-resolve text e)))
  (days-from-civil y m d))

(defn- resolve-time [text h mi sec nano]
  (try (u/check-time h mi sec nano)
       (catch java.time.DateTimeException e (u/parse-fail-resolve text e)))
  (u/hmsn->nano h mi sec nano))

(defn parse-iso-date
  "The epoch day of an ISO_LOCAL_DATE, parsed as strictly as the JDK: text
  that does not match throws DateTimeParseException naming the index it
  failed at, and a field out of range throws one naming the field."
  [s]
  (let [[y m d end] (u/scan-iso-date s 0)]
    (u/parse-end! s end)
    (resolve-date s y m d)))

(defn parse-iso-time "The nano-of-day of an ISO_LOCAL_TIME." [s]
  (let [[h mi sec nano end] (u/scan-iso-time s 0 false)]
    (u/parse-end! s end)
    (resolve-time s h mi sec nano)))

(defn parse-iso-date-time "[epoch-day nano-of-day] of an ISO_LOCAL_DATE_TIME." [s]
  (let [[y m d e1] (u/scan-iso-date s 0)
        _ (when-not (u/char-at? s e1 \T) (u/parse-fail-at s e1))
        [h mi sec nano e2] (u/scan-iso-time s (inc e1) false)]
    (u/parse-end! s e2)
    [(resolve-date s y m d) (resolve-time s h mi sec nano)]))

(defn lt-hour [nod] (quot nod (* 3600 nps)))
(defn lt-minute [nod] (mod (quot nod (* 60 nps)) 60))
(defn lt-second [nod] (mod (quot nod nps) 60))
(defn lt-nano [nod] (mod nod nps))

;; --- LocalDate ---------------------------------------------------------------

(defn- check-day [ed]
  (when-not (<= -365243219162 ed 365241780471)
    (u/check-field "Year" -999999999 999999999 (first (civil-from-days ed)))))
(defn local-date [ed]
  (check-day ed)
  (impl/value :spool.time/local-date {:epoch-day ed}))
(defn ld-epoch-day [d] (impl/field d :epoch-day))
(defn ld? [d] (= :spool.time/local-date (impl/type-of d)))

(defn- ld-of [y m d] (local-date (days-from-civil y m d)))
;; LocalDate.of and LocalTime.of from loose fields, each checked as the JDK checks it.
;; The common case is one inline test; the checkers say which field failed.
(defn- ed-checked [y m d]
  (let [y (u/->long y) m (e/month-num m) d (u/->long d)]
    (when-not (and (<= -999999999 y 999999999) (<= 1 m 12)
                   (or (<= 1 d 28) (and (<= 1 d) (<= d (u/len-of-month y m)))))
      (u/check-date y m d))
    (days-from-civil y m d)))
(defn- ld-of-checked [y m d] (local-date (ed-checked y m d)))
;; Inline at each `of`, so the check adds no call of its own; a literal 0 field
;; (the arities that leave seconds or nanos out) is neither converted nor checked.
(defmacro ^:private nod-of-checked [h m s n]
  (let [arg (fn [x] (if (= x 0) 0 `(u/->long ~x)))
        hs (gensym "h") ms (gensym "m") ss (gensym "s") ns (gensym "n")]
    `(let [~hs ~(arg h) ~ms ~(arg m) ~ss ~(arg s) ~ns ~(arg n)]
       (when-not (and (<= 0 ~hs 23) (<= 0 ~ms 59)
                      ~@(when-not (= s 0) [`(<= 0 ~ss 59)])
                      ~@(when-not (= n 0) [`(<= 0 ~ns 999999999)]))
         (u/check-time ~hs ~ms ~ss ~ns))
       (u/hmsn->nano ~hs ~ms ~ss ~ns))))
(defn- ld-from-ms [ms] (local-date (u/floor-div ms 86400000)))

(defn ld-plus-months [d n]
  (let [[y m dom] (civil-from-days (ld-epoch-day d))
        ym (+ (* y 12) (dec m) n)
        y2 (u/floor-div ym 12) m2 (inc (u/floor-mod ym 12))]
    (local-date (days-from-civil y2 m2 (min dom (u/len-of-month y2 m2))))))
(defn ld-plus-years [d n]
  (let [[y m dom] (civil-from-days (ld-epoch-day d))]
    (local-date (days-from-civil (+ y n) m (min dom (u/len-of-month (+ y n) m))))))
(defn of-year-day [y v]
  (u/check-field "Year" -999999999 999999999 y)
  (e/check-valid "DAY_OF_YEAR" v)
  (when (and (= v 366) (not (u/leap? y)))
    (throw (spool.host/throwable "java.time.DateTimeException" (str "Invalid date 'DayOfYear 366' as '" y "' is not a leap year"))))
  (local-date (+ (days-from-civil y 1 1) (dec v))))
(defn ld-with [d which v]
  (let [[y m dom] (civil-from-days (ld-epoch-day d))]
    (case which
      :year  (do (u/check-field "Year" -999999999 999999999 v) (local-date (days-from-civil v m (min dom (u/len-of-month v m)))))
      :month (do (u/check-field "MonthOfYear" 1 12 v) (local-date (days-from-civil y v (min dom (u/len-of-month y v)))))
      :day   (do (u/check-date y m v) (local-date (days-from-civil y m v)))
      :doy   (of-year-day y v))))

;; LocalDate.compareTo0: the year difference, then the month's, then the day's
(defn ld-cmp [ea eb]
  (let [[ya ma da] (civil-from-days ea) [yb mb db] (civil-from-days eb)]
    (impl/first-nonzero (- ya yb) (- ma mb) (- da db))))

(impl/register-type! :spool.time/local-date
  {:eq   (fn [a b] (= (ld-epoch-day a) (ld-epoch-day b)))
   :hash (fn [d] (ld-epoch-day d))
   :str  (fn [d] (iso-date-str (ld-epoch-day d)))
   :cmp  (fn [a b] (ld-cmp (ld-epoch-day a) (ld-epoch-day b)))
   :classes #{"java.time.LocalDate" "LocalDate"
              "java.time.chrono.ChronoLocalDate" "ChronoLocalDate"
              "java.time.temporal.Temporal" "Temporal"
              "java.time.temporal.TemporalAccessor" "TemporalAccessor"
              "java.time.temporal.TemporalAdjuster" "TemporalAdjuster"
              "java.lang.Comparable" "Comparable"}})

;; forward decl of the LocalDateTime constructor (defined below)
(declare local-dt lt-nano-of-day local-time lt?)

(defn- dates-until [d end step]
  (when-not (= 1 step) (throw (UnsupportedOperationException. "LocalDate.datesUntil with a step is not in Spool; use (iterate #(.plus % step) date)")))
  (when (< (ld-epoch-day end) (ld-epoch-day d)) (throw (IllegalArgumentException. (str (iso-date-str (ld-epoch-day end)) " < " (iso-date-str (ld-epoch-day d))))))
  (.stream ^java.util.Collection (mapv local-date (range (ld-epoch-day d) (ld-epoch-day end)))))
(__register-class-methods! :spool.time/local-date
  {"getYear"        (fn [d] (first (civil-from-days (ld-epoch-day d))))
   "getMonthValue"  (fn [d] (second (civil-from-days (ld-epoch-day d))))
   "getDayOfMonth"  (fn [d] (nth (civil-from-days (ld-epoch-day d)) 2))
   "getMonth"       (fn [d] (e/month (second (civil-from-days (ld-epoch-day d)))))
   "getDayOfWeek"   (fn [d] (e/dow (ld-dow (ld-epoch-day d))))
   "getDayOfYear"   (fn [d] (ld-day-of-year (ld-epoch-day d)))
   "toEpochDay"     (fn [d] (ld-epoch-day d))
   "lengthOfMonth"  (fn [d] (let [[y m _] (civil-from-days (ld-epoch-day d))] (u/len-of-month y m)))
   "lengthOfYear"   (fn [d] (let [[y _ _] (civil-from-days (ld-epoch-day d))] (if (u/leap? y) 366 365)))
   "isLeapYear"     (fn [d] (u/leap? (first (civil-from-days (ld-epoch-day d)))))
   "plusDays"       (fn [d n] (local-date (+ (ld-epoch-day d) (u/->long n))))
   "minusDays"      (fn [d n] (local-date (- (ld-epoch-day d) (u/->long n))))
   "plusWeeks"      (fn [d n] (local-date (+ (ld-epoch-day d) (* 7 (u/->long n)))))
   "minusWeeks"     (fn [d n] (local-date (- (ld-epoch-day d) (* 7 (u/->long n)))))
   "plusMonths"     (fn [d n] (ld-plus-months d (u/->long n)))
   "minusMonths"    (fn [d n] (ld-plus-months d (- (u/->long n))))
   "plusYears"      (fn [d n] (ld-plus-years d (u/->long n)))
   "minusYears"     (fn [d n] (ld-plus-years d (- (u/->long n))))
   "withYear"       (fn [d v] (ld-with d :year (u/->long v)))
   "withMonth"      (fn [d v] (ld-with d :month (u/->long v)))
   "withDayOfMonth" (fn [d v] (ld-with d :day (u/->long v)))
   "withDayOfYear"  (fn [d v] (ld-with d :doy (u/->long v)))
   "isBefore"       (fn [d o] (< (ld-epoch-day d) (ld-epoch-day o)))
   "isAfter"        (fn [d o] (> (ld-epoch-day d) (ld-epoch-day o)))
   "isEqual"        (fn [d o] (= (ld-epoch-day d) (ld-epoch-day o)))
   "compareTo"      compare
   "equals"         (fn [d o] (boolean (and (impl/jt? o) (ld? o) (= (ld-epoch-day d) (ld-epoch-day o)))))
   "hashCode"       (fn [d] (ld-epoch-day d))
   "atStartOfDay"   (fn [d] (local-dt (ld-epoch-day d) 0))
   "toEpochSecond"  (fn [d t offset] (- (+ (* 86400 (ld-epoch-day d)) (quot (lt-nano-of-day t) nps)) (.getTotalSeconds offset)))
   "datesUntil"     (fn ([d end] (dates-until d end 1)) ([d end step] (dates-until d end step)))
   "atTime"         (fn ([d t] (local-dt (ld-epoch-day d) (lt-nano-of-day t)))
                        ([d h m] (local-dt (ld-epoch-day d) (nod-of-checked h m 0 0)))
                        ([d h m s] (local-dt (ld-epoch-day d) (nod-of-checked h m s 0)))
                        ([d h m s nano] (local-dt (ld-epoch-day d) (nod-of-checked h m s nano))))
   "toString"       (fn [d] (iso-date-str (ld-epoch-day d)))})

;; X/from — the JVM TemporalAccessor query: answer from any temporal that
;; carries the needed fields, DateTimeException otherwise. Core knows the core
;; value types; the jolt-lang/time library re-registers these with the
;; zoned/offset types added (same layering as the formatter-aware parse).
(defn from-dte!
  ([what x] (from-dte! what x nil))
  ([what x cause]
   (if (nil? x)
     (throw (spool.host/throwable "java.lang.NullPointerException" "temporal"))
     (throw (spool.host/throwable "java.time.DateTimeException"
                                 (str "Unable to obtain " what " from TemporalAccessor: "
                                      x " of type " (.getName (class x)))
                                 cause)))))
(declare ldt? ldt-epoch-day ldt-nod)
(defn- supports? [x f] (and (some? x) (.isSupported ^java.time.temporal.TemporalAccessor x f)))
(def ^:private epoch-day (e/chrono-field "EPOCH_DAY"))
(def ^:private nano-of-day (e/chrono-field "NANO_OF_DAY"))
(defn- ld-from [x]
  (cond (ld? x) x
        (ldt? x) (local-date (ldt-epoch-day x))
        (supports? x epoch-day) (local-date (.getLong ^java.time.temporal.TemporalAccessor x epoch-day))
        :else (from-dte! "LocalDate" x)))
(defn- lt-from [x]
  (cond (lt? x) x
        (ldt? x) (local-time (ldt-nod x))
        (supports? x nano-of-day) (local-time (.getLong ^java.time.temporal.TemporalAccessor x nano-of-day))
        :else (from-dte! "LocalTime" x)))
(defn- ldt-from [x]
  (cond (ldt? x) x
        (nil? x) (from-dte! "LocalDateTime" x)
        :else (try (local-dt (ld-epoch-day (ld-from x)) (lt-nano-of-day (lt-from x)))
                   (catch java.time.DateTimeException e (from-dte! "LocalDateTime" x e)))))

(statics! ["LocalDate" "java.time.LocalDate"]
  {"of"         ld-of-checked
   "ofEpochDay" (fn [n] (local-date (u/->long n)))
   "ofYearDay"  (fn [y doy] (of-year-day (u/->long y) (u/->long doy)))
   "parse"      (fn ([s] (local-date (parse-iso-date (impl/text-of s)))) ([s f] (impl/parse-with f s ld-from)))
   "from"       ld-from
   "now"        (fn [] (ld-from-ms (impl/local-millis)))
   "EPOCH"      (local-date 0)
   "MIN"        (ld-of -999999999 1 1)
   "MAX"        (ld-of 999999999 12 31)})

;; --- LocalTime ---------------------------------------------------------------

(defn local-time [nod] (impl/value :spool.time/local-time {:nod nod}))
(defn lt-nano-of-day [t] (impl/field t :nod))
(defn lt? [t] (= :spool.time/local-time (impl/type-of t)))

(defn lt-plus [t nanos] (local-time (u/floor-mod (+ (lt-nano-of-day t) nanos) npd)))
(defn lt-with [t which v]
  (e/check-valid (case which :hour "HOUR_OF_DAY" :minute "MINUTE_OF_HOUR" :second "SECOND_OF_MINUTE" :nano "NANO_OF_SECOND") v)
  (let [nod (lt-nano-of-day t) h (lt-hour nod) mi (lt-minute nod) s (lt-second nod) nano (lt-nano nod)]
    (case which
      :hour   (local-time (u/hmsn->nano v mi s nano))
      :minute (local-time (u/hmsn->nano h v s nano))
      :second (local-time (u/hmsn->nano h mi v nano))
      :nano   (local-time (u/hmsn->nano h mi s v)))))

(impl/register-type! :spool.time/local-time
  {:eq   (fn [a b] (= (lt-nano-of-day a) (lt-nano-of-day b)))
   :hash (fn [t] (lt-nano-of-day t))
   :str  (fn [t] (u/iso-time-str (lt-nano-of-day t)))
   :cmp  (fn [a b] (compare (lt-nano-of-day a) (lt-nano-of-day b)))
   :classes #{"java.time.LocalTime" "LocalTime"
              "java.time.temporal.Temporal" "Temporal"
              "java.time.temporal.TemporalAccessor" "TemporalAccessor"
              "java.time.temporal.TemporalAdjuster" "TemporalAdjuster"
              "java.lang.Comparable" "Comparable"}})

(__register-class-methods! :spool.time/local-time
  {"getHour"     (fn [t] (lt-hour (lt-nano-of-day t)))
   "getMinute"   (fn [t] (lt-minute (lt-nano-of-day t)))
   "getSecond"   (fn [t] (lt-second (lt-nano-of-day t)))
   "getNano"     (fn [t] (lt-nano (lt-nano-of-day t)))
   "toNanoOfDay" (fn [t] (lt-nano-of-day t))
   "toSecondOfDay" (fn [t] (quot (lt-nano-of-day t) nps))
   "plusHours"   (fn [t n] (lt-plus t (* (u/->long n) 3600 nps)))
   "minusHours"  (fn [t n] (lt-plus t (- (* (u/->long n) 3600 nps))))
   "plusMinutes" (fn [t n] (lt-plus t (* (u/->long n) 60 nps)))
   "minusMinutes" (fn [t n] (lt-plus t (- (* (u/->long n) 60 nps))))
   "plusSeconds" (fn [t n] (lt-plus t (* (u/->long n) nps)))
   "minusSeconds" (fn [t n] (lt-plus t (- (* (u/->long n) nps))))
   "plusNanos"   (fn [t n] (lt-plus t (u/->long n)))
   "minusNanos"  (fn [t n] (lt-plus t (- (u/->long n))))
   "withHour"    (fn [t v] (lt-with t :hour (u/->long v)))
   "withMinute"  (fn [t v] (lt-with t :minute (u/->long v)))
   "withSecond"  (fn [t v] (lt-with t :second (u/->long v)))
   "withNano"    (fn [t v] (lt-with t :nano (u/->long v)))
   "isBefore"    (fn [t o] (< (lt-nano-of-day t) (lt-nano-of-day o)))
   "isAfter"     (fn [t o] (> (lt-nano-of-day t) (lt-nano-of-day o)))
   "compareTo"   compare
   "equals"      (fn [t o] (boolean (and (impl/jt? o) (lt? o) (= (lt-nano-of-day t) (lt-nano-of-day o)))))
   "hashCode"    (fn [t] (lt-nano-of-day t))
   "atDate"      (fn [t d] (local-dt (ld-epoch-day d) (lt-nano-of-day t)))
   "toString"    (fn [t] (u/iso-time-str (lt-nano-of-day t)))})

(statics! ["LocalTime" "java.time.LocalTime"]
  {"of"           (fn ([h m] (local-time (nod-of-checked h m 0 0)))
                      ([h m s] (local-time (nod-of-checked h m s 0)))
                      ([h m s nano] (local-time (nod-of-checked h m s nano))))
   "ofNanoOfDay"  (fn [n] (local-time (e/check-valid "NANO_OF_DAY" (u/->long n))))
   "ofSecondOfDay" (fn [n] (local-time (* (e/check-valid "SECOND_OF_DAY" (u/->long n)) nps)))
   "parse"        (fn ([s] (local-time (parse-iso-time (impl/text-of s)))) ([s f] (impl/parse-with f s lt-from)))
   "from"         lt-from
   "now"          (fn [] (local-time (* (u/floor-mod (impl/local-millis) 86400000) 1000000)))
   "MIN"          (local-time 0)
   "MAX"          (local-time (dec npd))
   "MIDNIGHT"     (local-time 0)
   "NOON"         (local-time (* 12 3600 nps))})

;; --- LocalDateTime -----------------------------------------------------------

(defn local-dt [ed nod] (check-day ed) (impl/value :spool.time/local-date-time {:epoch-day ed :nod nod}))
(defn ldt-epoch-day [x] (impl/field x :epoch-day))
(defn ldt-nod [x] (impl/field x :nod))
(defn ldt? [x] (= :spool.time/local-date-time (impl/type-of x)))
(defn- ldt-key [x] [(ldt-epoch-day x) (ldt-nod x)])
;; the date's compareTo, then LocalTime's, which is Integer.compare field by field
(defn- ldt-cmp [a b]
  (impl/first-nonzero (ld-cmp (ldt-epoch-day a) (ldt-epoch-day b)) (compare (ldt-nod a) (ldt-nod b))))

(defn ldt-date [x] (local-date (ldt-epoch-day x)))
(defn ldt-time [x] (local-time (ldt-nod x)))
(defn ldt-combine [d t] (local-dt (ld-epoch-day d) (lt-nano-of-day t)))
(defn ldt-plus-nanos [x nanos]
  (let [total (+ (ldt-nod x) nanos)]
    (local-dt (+ (ldt-epoch-day x) (u/floor-div total npd)) (u/floor-mod total npd))))
(defn ldt->ms [x] (+ (* (ldt-epoch-day x) 86400000) (quot (ldt-nod x) 1000000)))
(defn ldt->epoch-second [x] (+ (* (ldt-epoch-day x) 86400) (quot (ldt-nod x) nps)))

(impl/register-type! :spool.time/local-date-time
  {:eq   (fn [a b] (= (ldt-key a) (ldt-key b)))
   :hash (fn [x] (+ (* (ldt-epoch-day x) 31) (ldt-nod x)))
   :str  (fn [x] (iso-datetime-str (ldt-epoch-day x) (ldt-nod x)))
   :cmp  ldt-cmp
   :classes #{"java.time.LocalDateTime" "LocalDateTime"
              "java.time.chrono.ChronoLocalDateTime" "ChronoLocalDateTime"
              "java.time.temporal.Temporal" "Temporal"
              "java.time.temporal.TemporalAccessor" "TemporalAccessor"
              "java.time.temporal.TemporalAdjuster" "TemporalAdjuster"
              "java.lang.Comparable" "Comparable"}})

(__register-class-methods! :spool.time/local-date-time
  {"getYear"       (fn [x] (first (civil-from-days (ldt-epoch-day x))))
   "getMonthValue" (fn [x] (second (civil-from-days (ldt-epoch-day x))))
   "getMonth"      (fn [x] (e/month (second (civil-from-days (ldt-epoch-day x)))))
   "getDayOfMonth" (fn [x] (nth (civil-from-days (ldt-epoch-day x)) 2))
   "getDayOfWeek"  (fn [x] (e/dow (ld-dow (ldt-epoch-day x))))
   "getDayOfYear"  (fn [x] (ld-day-of-year (ldt-epoch-day x)))
   "getHour"       (fn [x] (lt-hour (ldt-nod x)))
   "getMinute"     (fn [x] (lt-minute (ldt-nod x)))
   "getSecond"     (fn [x] (lt-second (ldt-nod x)))
   "getNano"       (fn [x] (lt-nano (ldt-nod x)))
   "toLocalDate"   (fn [x] (ldt-date x))
   "toLocalTime"   (fn [x] (ldt-time x))
   "toEpochSecond" (fn [x offset] (- (ldt->epoch-second x) (.getTotalSeconds offset)))
   "plusDays"      (fn [x n] (local-dt (+ (ldt-epoch-day x) (u/->long n)) (ldt-nod x)))
   "minusDays"     (fn [x n] (local-dt (- (ldt-epoch-day x) (u/->long n)) (ldt-nod x)))
   "plusWeeks"     (fn [x n] (local-dt (+ (ldt-epoch-day x) (* 7 (u/->long n))) (ldt-nod x)))
   "minusWeeks"    (fn [x n] (local-dt (- (ldt-epoch-day x) (* 7 (u/->long n))) (ldt-nod x)))
   "plusMonths"    (fn [x n] (ldt-combine (ld-plus-months (ldt-date x) (u/->long n)) (ldt-time x)))
   "minusMonths"   (fn [x n] (ldt-combine (ld-plus-months (ldt-date x) (- (u/->long n))) (ldt-time x)))
   "plusYears"     (fn [x n] (ldt-combine (ld-plus-years (ldt-date x) (u/->long n)) (ldt-time x)))
   "minusYears"    (fn [x n] (ldt-combine (ld-plus-years (ldt-date x) (- (u/->long n))) (ldt-time x)))
   "plusHours"     (fn [x n] (ldt-plus-nanos x (* (u/->long n) 3600 nps)))
   "minusHours"    (fn [x n] (ldt-plus-nanos x (- (* (u/->long n) 3600 nps))))
   "plusMinutes"   (fn [x n] (ldt-plus-nanos x (* (u/->long n) 60 nps)))
   "minusMinutes"  (fn [x n] (ldt-plus-nanos x (- (* (u/->long n) 60 nps))))
   "plusSeconds"   (fn [x n] (ldt-plus-nanos x (* (u/->long n) nps)))
   "minusSeconds"  (fn [x n] (ldt-plus-nanos x (- (* (u/->long n) nps))))
   "plusNanos"     (fn [x n] (ldt-plus-nanos x (u/->long n)))
   "minusNanos"    (fn [x n] (ldt-plus-nanos x (- (u/->long n))))
   "withYear"      (fn [x v] (ldt-combine (ld-with (ldt-date x) :year (u/->long v)) (ldt-time x)))
   "withMonth"     (fn [x v] (ldt-combine (ld-with (ldt-date x) :month (u/->long v)) (ldt-time x)))
   "withDayOfMonth" (fn [x v] (ldt-combine (ld-with (ldt-date x) :day (u/->long v)) (ldt-time x)))
   "withDayOfYear" (fn [x v] (ldt-combine (ld-with (ldt-date x) :doy (u/->long v)) (ldt-time x)))
   "withHour"      (fn [x v] (ldt-combine (ldt-date x) (lt-with (ldt-time x) :hour (u/->long v))))
   "withMinute"    (fn [x v] (ldt-combine (ldt-date x) (lt-with (ldt-time x) :minute (u/->long v))))
   "withSecond"    (fn [x v] (ldt-combine (ldt-date x) (lt-with (ldt-time x) :second (u/->long v))))
   "withNano"      (fn [x v] (ldt-combine (ldt-date x) (lt-with (ldt-time x) :nano (u/->long v))))
   "isBefore"      (fn [x o] (neg? (ldt-cmp x o)))
   "isAfter"       (fn [x o] (pos? (ldt-cmp x o)))
   "isEqual"       (fn [x o] (= (ldt-key x) (ldt-key o)))
   "compareTo"     compare
   "equals"        (fn [x o] (boolean (and (impl/jt? o) (ldt? o) (= (ldt-key x) (ldt-key o)))))
   "hashCode"      (fn [x] (+ (* (ldt-epoch-day x) 31) (ldt-nod x)))
   "toString"      (fn [x] (iso-datetime-str (ldt-epoch-day x) (ldt-nod x)))})

(statics! ["LocalDateTime" "java.time.LocalDateTime"]
  {"of"      (fn ([d t] (local-dt (ld-epoch-day d) (lt-nano-of-day t)))
                ([y mo d h mi] (local-dt (ed-checked y mo d) (nod-of-checked h mi 0 0)))
                ([y mo d h mi s] (local-dt (ed-checked y mo d) (nod-of-checked h mi s 0)))
                ([y mo d h mi s nano] (local-dt (ed-checked y mo d) (nod-of-checked h mi s nano))))
   "ofEpochSecond" (fn [secs nano offset]
                     (let [es (+ (u/->long secs) (.getTotalSeconds offset))
                           day (u/floor-div es 86400)
                           n (u/check-field "NanoOfSecond" 0 999999999 (u/->long nano))]
                       (u/check-field "EpochDay" -365243219162 365241780471 day)
                       (local-dt day (+ (* (u/floor-mod es 86400) nps) n))))
   "from"    ldt-from
   "parse"   (fn ([s] (let [[ed nod] (parse-iso-date-time (impl/text-of s))] (local-dt ed nod))) ([s f] (impl/parse-with f s ldt-from)))
   "now"     (fn [] (let [ms (impl/local-millis)] (local-dt (u/floor-div ms 86400000) (* (u/floor-mod ms 86400000) 1000000))))
   "MIN"     (local-dt (days-from-civil -999999999 1 1) 0)
   "MAX"     (local-dt (days-from-civil 999999999 12 31) (dec npd))})
