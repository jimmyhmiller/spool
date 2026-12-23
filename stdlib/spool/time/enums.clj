(ns spool.time.enums
  "java.time enum + field types: Month, DayOfWeek, ChronoUnit, ChronoField, and
  ValueRange. Requiring the namespace registers the classes. The temporal-coupled
  operations (Month/from, ChronoUnit.between, ChronoField.getFrom, …) are added by
  the temporal namespaces, which own the receiver types."
  (:require [clojure.string :as str]
            [spool.time.impl :as impl]
            [spool.time.util :as u]))

(defn- statics! [names members]
  (doseq [n names] (__register-class-statics! n members)))

;; The four enums are declared through spool.host/register-enum!, which gives them
;; values/valueOf, Class.isEnum, Enum/valueOf and the JVM's print form. A
;; constant is ONE value, so every constructor below hands back the declared
;; constant rather than building an equal one.
(defn- enum! [fqn names consts]
  (spool.host/register-enum! fqn (mapv vector names consts)))

;; A ChronoUnit's toString: its name in camel case (HALF_DAYS is HalfDays), as
;; the JDK declares it.
(defn- display-name [nm]
  (apply str (map (fn [part]
                    (str (subs part 0 1) (.toLowerCase (subs part 1))))
                  (.split nm "_"))))

;; ---- localized names -----------------------------------------------------------
;; The names of a locale come from the date formats of ICU: a date that has the value is
;; written with a pattern of one field.
(def ^:private names (atom {}))
(defn- given [what x] (when (nil? x) (throw (NullPointerException. what))) x)
(defn localized
  "What a pattern of a date format writes for a time of UTC, in milliseconds, in a locale."
  [pattern ms locale]
  (let [root (= "" (str (given "locale" locale)))
        ;; Java's locale without a language has the short names of English, and numbers for narrow months.
        [pattern locale letters] (if-not root [pattern locale nil]
                                   (case pattern ("MMMMM" "LLLLL") ["M" locale nil] ("EEEEE" "ccccc") ["EEE" locale 1] "cccc" ["ccc" locale nil]
                                         ("QQQQ" "qqqq") ["QQQ" locale nil] ("B" "BBBB" "BBBBB") ["a" locale nil] [pattern locale nil]))
        ;; It is only noon at 12:00, which the host looks at if the pattern has minutes.
        period (str/starts-with? pattern "B") pattern (if period (str pattern "'|'mm") pattern)
        key [pattern ms letters (str locale)]]
    (or (get @names key)
        (let [f (java.text.SimpleDateFormat. ^String pattern ^java.util.Locale locale)]
          (.setTimeZone f (java.util.TimeZone/getTimeZone "UTC"))
          (let [s (.format f (java.util.Date. (long ms))) s (cond letters (subs s 0 letters) period (subs s 0 (str/index-of s "|")) :else s)] (swap! names assoc key s) s)))))
(def style-pattern
  "The pattern of a locale for a date, a time or both, by the numbers of their styles: 0 is
  full, 3 is short, and -1 is none."
  (memoize
    (fn [date time locale]
      (let [of #(spool.host/date-pattern locale %1 %2)]
        (if (or (neg? date) (neg? time)) (of date time)
            ;; What a locale has between them: before it is the short date, and after it the short time.
            (let [both (of 3 3) d (of 3 -1) t (of -1 3) i (str/index-of both d) j (str/index-of both t)]
              (if-not (and i j) (of date time)
                      (let [[first-at first-text first-style] (if (< i j) [i d (of date -1)] [j t (of -1 time)])
                            [second-at second-text second-style] (if (< i j) [j t (of -1 time)] [i d (of date -1)])]
                        (str (subs both 0 first-at) first-style (subs both (+ first-at (count first-text)) second-at) second-style
                             (subs both (+ second-at (count second-text))))))))))))
(defn style-kind
  "[:full or :short or :narrow, and whether the name stands alone] of a TextStyle."
  [style]
  (let [s (str (given "style" style))]
    [(cond (str/starts-with? s "FULL") :full (str/starts-with? s "SHORT") :short :else :narrow) (str/ends-with? s "STANDALONE")]))
(defn- text-name
  "The name of the month or the day of the week that is I days or months after the first."
  [kind i style locale]
  (let [[size alone] (style-kind style)
        n (case size :full 4 :short 3 :narrow 5)
        ;; 2018 began with a Monday.
        [letter day] (if (= kind :months) [(if alone "L" "M") (impl/days-from-civil 2018 (inc i) 1)] [(if alone "c" "E") (+ 17532 i)])]
    (localized (apply str (repeat n letter)) (* 86400000 day) locale)))

;; ---- Month ------------------------------------------------------------------

(def ^:private months (mapv #(impl/value :spool.time/month {:value %}) (range 1 13)))
(defn month [n]
  (or (get months (dec n))
      (throw (spool.host/throwable "java.time.DateTimeException"
                                  (str "Invalid value for MonthOfYear: " n)))))
(defn month-val [e] (impl/field e :value))
(defn- month-name [e] (nth u/month-names (dec (month-val e))))
;; A month argument: the JDK overloads every `of` that takes a month number with
;; one that takes a Month (LocalDate, LocalDateTime, YearMonth, MonthDay).
(defn month-num [m]
  (if (= :spool.time/month (impl/type-of m)) (month-val m) (u/->long m)))

;; The four enums below order as Enum.compareTo does: by the ordinal
;; DIFFERENCE, not its sign, so compare and .compareTo answer the same number.
(impl/register-type! :spool.time/month
  {:eq   (fn [a b] (= (month-val a) (month-val b)))
   :hash (fn [e] (month-val e))
   :str  month-name
   :enum? true
   :cmp  (fn [a b] (- (month-val a) (month-val b)))
   :classes #{"java.time.Month" "Month"
              "java.time.temporal.TemporalAccessor" "TemporalAccessor"
              "java.time.temporal.TemporalAdjuster" "TemporalAdjuster"
              "java.lang.Comparable" "Comparable" "java.lang.Enum" "Enum"}})

(__register-class-methods! :spool.time/month
  {"getValue"  (fn [e] (month-val e))
   "ordinal"   (fn [e] (dec (month-val e)))
   "name"      month-name
   "toString"  month-name
   "getDisplayName" (fn [e style l] (text-name :months (dec (month-val e)) style l))
   "plus"      (fn [e n] (month (inc (u/floor-mod (+ (dec (month-val e)) (u/->long n)) 12))))
   "minus"     (fn [e n] (month (inc (u/floor-mod (- (dec (month-val e)) (u/->long n)) 12))))
   "length"    (fn [e leap] (u/len-of-month (if leap 4 1) (month-val e)))
   "minLength" (fn [e] (if (= 2 (month-val e)) 28 (u/len-of-month 1 (month-val e))))
   "maxLength" (fn [e] (if (= 2 (month-val e)) 29 (u/len-of-month 1 (month-val e))))
   "firstMonthOfQuarter" (fn [e] (month (inc (* 3 (quot (dec (month-val e)) 3)))))
   "compareTo" compare
   "equals"    (fn [e o] (boolean (and (impl/jt? o) (= :spool.time/month (impl/type-of o))
                                        (= (month-val e) (month-val o)))))
   "hashCode"  (fn [e] (month-val e))})

(enum! "java.time.Month" u/month-names months)
(statics! ["Month" "java.time.Month"] {"of" (fn [n] (month (u/->long n)))})

;; ---- DayOfWeek --------------------------------------------------------------

(def ^:private days (mapv #(impl/value :spool.time/day-of-week {:value %}) (range 1 8)))
(defn dow [n]
  (or (get days (dec n))
      (throw (spool.host/throwable "java.time.DateTimeException"
                                  (str "Invalid value for DayOfWeek: " n)))))
(defn dow-val [e] (impl/field e :value))
(defn- dow-name [e] (nth u/day-names (dec (dow-val e))))

(impl/register-type! :spool.time/day-of-week
  {:eq   (fn [a b] (= (dow-val a) (dow-val b)))
   :hash (fn [e] (dow-val e))
   :str  dow-name
   :enum? true
   :cmp  (fn [a b] (- (dow-val a) (dow-val b)))
   :classes #{"java.time.DayOfWeek" "DayOfWeek"
              "java.time.temporal.TemporalAccessor" "TemporalAccessor"
              "java.time.temporal.TemporalAdjuster" "TemporalAdjuster"
              "java.lang.Comparable" "Comparable" "java.lang.Enum" "Enum"}})

(__register-class-methods! :spool.time/day-of-week
  {"getValue"  (fn [e] (dow-val e))
   "ordinal"   (fn [e] (dec (dow-val e)))
   "name"      dow-name
   "toString"  dow-name
   "getDisplayName" (fn [e style l] (text-name :days (dec (dow-val e)) style l))
   "plus"      (fn [e n] (dow (inc (u/floor-mod (+ (dec (dow-val e)) (u/->long n)) 7))))
   "minus"     (fn [e n] (dow (inc (u/floor-mod (- (dec (dow-val e)) (u/->long n)) 7))))
   "compareTo" compare
   "equals"    (fn [e o] (boolean (and (impl/jt? o) (= :spool.time/day-of-week (impl/type-of o))
                                        (= (dow-val e) (dow-val o)))))
   "hashCode"  (fn [e] (dow-val e))})

(enum! "java.time.DayOfWeek" u/day-names days)
(statics! ["DayOfWeek" "java.time.DayOfWeek"] {"of" (fn [n] (dow (u/->long n)))})

;; ---- ChronoUnit -------------------------------------------------------------

(def ^:private units
  (into {} (map (fn [nm] [nm (impl/value :spool.time/chrono-unit {:name nm})]) u/chrono-units)))
(defn chrono-unit [name]
  (or (get units name)
      (throw (spool.host/throwable "java.lang.IllegalArgumentException"
                                  (str "No enum constant java.time.temporal.ChronoUnit." name)))))
(defn cu-name [u] (impl/field u :name))

(impl/register-type! :spool.time/chrono-unit
  {:eq   (fn [a b] (= (cu-name a) (cu-name b)))
   :hash (fn [u] (hash (cu-name u)))
   :str  (fn [u] (display-name (cu-name u)))
   :enum? true
   :cmp  (fn [a b] (- (u/chrono-unit-index (cu-name a))
                      (u/chrono-unit-index (cu-name b))))
   :classes #{"java.time.temporal.ChronoUnit" "ChronoUnit"
              "java.time.temporal.TemporalUnit" "TemporalUnit"
              "java.lang.Comparable" "Comparable" "java.lang.Enum" "Enum"}})

(def ^:private time-based-units
  #{"NANOS" "MICROS" "MILLIS" "SECONDS" "MINUTES" "HOURS" "HALF_DAYS"})

(__register-class-methods! :spool.time/chrono-unit
  {"name"       cu-name
   "toString"   (fn [u] (display-name (cu-name u)))
   "ordinal"    (fn [u] (u/chrono-unit-index (cu-name u)))
   "compareTo"  compare
   "isTimeBased" (fn [u] (contains? time-based-units (cu-name u)))
   "isDateBased" (fn [u] (contains? #{"DAYS" "WEEKS" "MONTHS" "YEARS" "DECADES"
                                      "CENTURIES" "MILLENNIA" "ERAS"} (cu-name u)))
   "isDurationEstimated" (fn [u] (not (contains? time-based-units (cu-name u))))
   "equals"     (fn [u o] (boolean (and (impl/jt? o) (= :spool.time/chrono-unit (impl/type-of o))
                                         (= (cu-name u) (cu-name o)))))
   "hashCode"   (fn [u] (hash (cu-name u)))})

(enum! "java.time.temporal.ChronoUnit" u/chrono-units (map units u/chrono-units))

;; ---- ChronoField ------------------------------------------------------------

(def ^:private fields
  (into {} (map (fn [nm] [nm (impl/value :spool.time/chrono-field {:name nm})]) u/chrono-fields)))
(defn chrono-field [name]
  (or (get fields name)
      (throw (spool.host/throwable "java.lang.IllegalArgumentException"
                                  (str "No enum constant java.time.temporal.ChronoField." name)))))
(defn cf-name [f] (impl/field f :name))
;; the JDK's toString: the camel-case name, AM/PM spelled AmPm (AmPmOfDay)
(defn- cf-display [f] (.replace (display-name (cf-name f)) "Ampm" "AmPm"))

(impl/register-type! :spool.time/chrono-field
  {:eq   (fn [a b] (= (cf-name a) (cf-name b)))
   :hash (fn [f] (hash (cf-name f)))
   :str  cf-display
   :enum? true
   :cmp  (fn [a b] (- (u/chrono-field-index (cf-name a))
                      (u/chrono-field-index (cf-name b))))
   :classes #{"java.time.temporal.ChronoField" "ChronoField"
              "java.time.temporal.TemporalField" "TemporalField"
              "java.lang.Comparable" "Comparable" "java.lang.Enum" "Enum"}})

(__register-class-methods! :spool.time/chrono-field
  {"name"      cf-name
   "toString"  cf-display
   "ordinal"   (fn [f] (u/chrono-field-index (cf-name f)))
   "compareTo" compare
   "getDisplayName" (fn [f l] (given "locale" l) (cf-display f))
   "isDateBased" (fn [f] (contains? u/date-based-fields (cf-name f)))
   "isTimeBased" (fn [f] (not (or (contains? u/date-based-fields (cf-name f))
                                  (contains? #{"INSTANT_SECONDS" "OFFSET_SECONDS"} (cf-name f)))))
   "equals"    (fn [f o] (boolean (and (impl/jt? o) (= :spool.time/chrono-field (impl/type-of o))
                                        (= (cf-name f) (cf-name o)))))
   "hashCode"  (fn [f] (hash (cf-name f)))})

(enum! "java.time.temporal.ChronoField" u/chrono-fields (map fields u/chrono-fields))

;; ---- ValueRange -------------------------------------------------------------

(defn value-range [smin lmin smax lmax]
  (impl/value :spool.time/value-range {:smin smin :lmin lmin :smax smax :lmax lmax}))

(defn- range-string [r]
  (let [[a b c d] (map #(impl/field r %) [:smin :lmin :smax :lmax])]
    (str a (when (not= a b) (str "/" b)) " - " c (when (not= c d) (str "/" d)))))
(defn- valid? [r v] (<= (impl/field r :smin) v (impl/field r :lmax)))
(defn- invalid-value [r v field]
  (spool.host/throwable "java.time.DateTimeException" (str "Invalid value" (when field (str " for " field)) " (valid values " (range-string r) "): " v)))

;; Each field's range, and the units that it counts and counts within.
(def ^:private field-facts
  (let [month (* 12 999999999)]
    {"NANO_OF_SECOND" [0 999999999 "NANOS" "SECONDS"] "NANO_OF_DAY" [0 86399999999999 "NANOS" "DAYS"]
     "MICRO_OF_SECOND" [0 999999 "MICROS" "SECONDS"] "MICRO_OF_DAY" [0 86399999999 "MICROS" "DAYS"]
     "MILLI_OF_SECOND" [0 999 "MILLIS" "SECONDS"] "MILLI_OF_DAY" [0 86399999 "MILLIS" "DAYS"]
     "SECOND_OF_MINUTE" [0 59 "SECONDS" "MINUTES"] "SECOND_OF_DAY" [0 86399 "SECONDS" "DAYS"]
     "MINUTE_OF_HOUR" [0 59 "MINUTES" "HOURS"] "MINUTE_OF_DAY" [0 1439 "MINUTES" "DAYS"]
     "HOUR_OF_AMPM" [0 11 "HOURS" "HALF_DAYS"] "CLOCK_HOUR_OF_AMPM" [1 12 "HOURS" "HALF_DAYS"]
     "HOUR_OF_DAY" [0 23 "HOURS" "DAYS"] "CLOCK_HOUR_OF_DAY" [1 24 "HOURS" "DAYS"] "AMPM_OF_DAY" [0 1 "HALF_DAYS" "DAYS"]
     "DAY_OF_WEEK" [1 7 "DAYS" "WEEKS"] "ALIGNED_DAY_OF_WEEK_IN_MONTH" [1 7 "DAYS" "WEEKS"] "ALIGNED_DAY_OF_WEEK_IN_YEAR" [1 7 "DAYS" "WEEKS"]
     "DAY_OF_MONTH" [1 [28 31] "DAYS" "MONTHS"] "DAY_OF_YEAR" [1 [365 366] "DAYS" "YEARS"] "EPOCH_DAY" [-365243219162 365241780471 "DAYS" "FOREVER"]
     "ALIGNED_WEEK_OF_MONTH" [1 [4 5] "WEEKS" "MONTHS"] "ALIGNED_WEEK_OF_YEAR" [1 53 "WEEKS" "YEARS"]
     "MONTH_OF_YEAR" [1 12 "MONTHS" "YEARS"] "PROLEPTIC_MONTH" [(- month) (+ month 11) "MONTHS" "FOREVER"]
     "YEAR_OF_ERA" [1 [999999999 1000000000] "YEARS" "FOREVER"] "YEAR" [-999999999 999999999 "YEARS" "FOREVER"] "ERA" [0 1 "ERAS" "FOREVER"]
     "INSTANT_SECONDS" [Long/MIN_VALUE Long/MAX_VALUE "SECONDS" "FOREVER"] "OFFSET_SECONDS" [-64800 64800 "SECONDS" "FOREVER"]}))
(def ^:private field-ranges
  (into {} (map (fn [[f [low high]]] (let [[small large] (if (vector? high) high [high high])] [f (value-range low low small large)]))) field-facts))
(defn field-range "The range of a field, by the name of its constant." [f] (get field-ranges f))
(defn check-valid "V, a valid value of the field with that name, or the exception of Java." [f v]
  (let [r (field-range f)] (if (valid? r v) v (throw (invalid-value r v (chrono-field f))))))

(__register-class-methods! :spool.time/chrono-field
  {"range" #(field-range (cf-name %))
   "checkValidValue" #(check-valid (cf-name %1) (u/->long %2)) "checkValidIntValue" #(check-valid (cf-name %1) (u/->long %2))
   "getBaseUnit" #(chrono-unit (nth (field-facts (cf-name %)) 2)) "getRangeUnit" #(chrono-unit (nth (field-facts (cf-name %)) 3))})

(impl/register-type! :spool.time/value-range
  {:eq   (fn [a b] (every? #(= (impl/field a %) (impl/field b %)) [:smin :lmin :smax :lmax]))
   :hash (fn [r] (hash (mapv #(impl/field r %) [:smin :lmin :smax :lmax])))
   :str  range-string
   :cmp  nil
   :classes #{"java.time.temporal.ValueRange" "ValueRange" "java.io.Serializable" "Serializable"}})

(__register-class-methods! :spool.time/value-range
  {"getMinimum" (fn [r] (impl/field r :smin))
   "getLargestMinimum" (fn [r] (impl/field r :lmin))
   "getSmallestMaximum" (fn [r] (impl/field r :smax))
   "getMaximum" (fn [r] (impl/field r :lmax))
   "isFixed" (fn [r] (and (= (impl/field r :smin) (impl/field r :lmin))
                          (= (impl/field r :smax) (impl/field r :lmax))))
   "isIntValue" (fn [r] (and (<= Integer/MIN_VALUE (impl/field r :smin)) (<= (impl/field r :lmax) Integer/MAX_VALUE)))
   "isValidIntValue" (fn [r v] (and (<= Integer/MIN_VALUE (impl/field r :smin)) (<= (impl/field r :lmax) Integer/MAX_VALUE) (valid? r v)))
   "isValidValue" (fn [r v] (valid? r (u/->long v)))
   "checkValidValue" (fn [r v f] (if (valid? r v) v (throw (invalid-value r v f))))
   "checkValidIntValue" (fn [r v f] (if (valid? r v) v (throw (invalid-value r v f))))
   "toString" range-string})

(statics! ["ValueRange" "java.time.temporal.ValueRange"]
  {"of" (fn ([mn mx] (value-range (u/->long mn) (u/->long mn) (u/->long mx) (u/->long mx)))
            ([mn smx lmx] (value-range (u/->long mn) (u/->long mn) (u/->long smx) (u/->long lmx)))
            ([smn lmn smx lmx] (value-range (u/->long smn) (u/->long lmn) (u/->long smx) (u/->long lmx))))})
