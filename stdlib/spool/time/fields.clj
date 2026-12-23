(ns spool.time.fields
  "The fields and units that are not of ChronoField and ChronoUnit: IsoFields, WeekFields and
  JulianFields; and TemporalQueries."
  (:require [spool.host :as host]
            [spool.time.base]
            [spool.time.enums :as e]
            [spool.time.impl :as impl]
            [spool.time.local :as l]
            [spool.time.util :as u])
  (:import (java.time DayOfWeek LocalDate)
           (java.time.temporal ChronoField ChronoUnit Temporal TemporalAccessor TemporalQuery)))

(defn- get-long [t f] (.getLong ^TemporalAccessor t f))
(defn- supports? [t f] (.isSupported ^TemporalAccessor t f))
(defn- plus [t n unit] (.plus ^Temporal t (long n) unit))
(defn- fail [message] (throw (host/throwable "java.time.DateTimeException" message)))

;; A field is a value with functions: :get of a temporal, :with of a temporal and a value,
;; :range of a temporal or nil, :needs the fields that it is made of, and :resolve of the
;; other parsed fields, by which a date can be made: [date fields-used] or nil.
(defn- of [x k] (impl/field x k))
(defn- given [t f]
  (when-not (every? #(supports? t %) (of f :needs))
    (throw (host/throwable "java.time.temporal.UnsupportedTemporalTypeException" (str "Unsupported field: " f)))))
(defn- checked [f v]
  (let [r ((of f :range) nil)]
    (if (.isValidValue ^java.time.temporal.ValueRange r (long v)) v (fail (str "Invalid value for " f " (valid values " r "): " v)))))

(impl/register-type! :spool.time/field
  {:eq #(= [(of %1 :name) (of %1 :key)] [(of %2 :name) (of %2 :key)]) :hash #(hash [(of % :name) (of % :key)]) :str #(of % :name) :cmp nil
   :class "java.time.temporal.TemporalField" :classes #{"java.time.temporal.TemporalField" "TemporalField"}})
(__register-class-methods! :spool.time/field
  {"getFrom" (fn [f t] (given t f) ((of f :get) t))
   "adjustInto" (fn [f t v] (given t f) (let [old ((of f :get) t)] (checked f v) (if (= old v) t ((of f :with) t old v))))
   "isSupportedBy" (fn [f t] (every? #(supports? t %) (of f :needs)))
   "range" (fn [f] ((of f :range) nil)) "rangeRefinedBy" (fn [f t] (given t f) ((of f :range) t))
   "getBaseUnit" #(of % :base) "getRangeUnit" #(of % :within)
   "isDateBased" (constantly true) "isTimeBased" (constantly false)
   "getDisplayName" (fn [f locale] (when (nil? locale) (throw (NullPointerException. "locale"))) (or (of f :shown) (str f)))
   "toString" #(of % :name) "equals" #(= %1 %2) "hashCode" hash})
(defn resolve-field [f fields] (when-let [r (of f :resolve)] (r fields)))

(impl/register-type! :spool.time/unit
  {:eq identical? :hash #(hash (of % :name)) :str #(of % :name) :cmp nil
   :class "java.time.temporal.TemporalUnit" :classes #{"java.time.temporal.TemporalUnit" "TemporalUnit"}})
(__register-class-methods! :spool.time/unit
  {"addTo" (fn [x t n] ((of x :add) t n)) "between" (fn [x a b] ((of x :between) a b))
   "getDuration" #(java.time.Duration/ofSeconds (of % :seconds)) "isDurationEstimated" (constantly true)
   "isDateBased" (constantly true) "isTimeBased" (constantly false) "isSupportedBy" (fn [_ t] (supports? t ChronoField/EPOCH_DAY))
   "toString" #(of % :name)})

(defn- value-range [low small large] (e/value-range low low small large))
(defn- date [y m d] (l/local-date (impl/days-from-civil y m d)))
(defn- year [t] (get-long t ChronoField/YEAR))
(defn- year-days [y] (if (u/leap? y) 366 365))

;; -- IsoFields ---------------------------------------------------------------------------------

(defn- iso-week-year
  "[week year] of the days of the epoch: weeks begin with Monday, and the first has the 4th of January."
  [epoch-day]
  (let [thursday (+ epoch-day (- 4 (l/ld-dow epoch-day))) [y] (impl/civil-from-days thursday)]
    [(inc (quot (- thursday (impl/days-from-civil y 1 1)) 7)) y]))
(defn- week-year [t] (iso-week-year (get-long t ChronoField/EPOCH_DAY)))
(defn- iso-weeks [y] (first (iso-week-year (impl/days-from-civil y 12 28))))
(defn- iso-date [y week day] (let [d (impl/days-from-civil y 1 4)] (l/local-date (+ d (- day (l/ld-dow d)) (* 7 (dec week))))))
(defn- month [t] (get-long t ChronoField/MONTH_OF_YEAR))
(defn- quarter-start [t] (let [m (* 3 (quot (dec (month t)) 3))] (reduce + (map #(u/len-of-month (year t) %) (range 1 (inc m))))))
(defn- quarter-days [y q] (case q 1 (if (u/leap? y) 91 90) 2 91 92))
(def ^:private quarter (delay java.time.temporal.IsoFields/QUARTER_OF_YEAR))

(declare week-years quarter-years)
(def ^:private iso
  (let [field (fn [m] (impl/value :spool.time/field (assoc m :key :iso)))
        week-year-field
        (field {:name "WeekBasedYear" :needs [ChronoField/EPOCH_DAY] :within ChronoUnit/FOREVER
                :get #(second (week-year %)) :range (constantly (value-range -999999999 999999999 999999999))
                :with (fn [t _ y] (let [[week] (week-year t)] (.with ^Temporal t (iso-date y (min week (iso-weeks y)) (get-long t ChronoField/DAY_OF_WEEK)))))})
        quarter-of-year
        (field {:name "QuarterOfYear" :needs [ChronoField/MONTH_OF_YEAR] :within ChronoUnit/YEARS
                :get #(inc (quot (dec (month %)) 3)) :range (constantly (value-range 1 4 4))
                :with (fn [t old v] (.with ^Temporal t ChronoField/MONTH_OF_YEAR (long (+ (month t) (* 3 (- v old))))))})]
    {"WEEK_BASED_YEAR" week-year-field
     "QUARTER_OF_YEAR" quarter-of-year
     "DAY_OF_QUARTER"
     (field {:name "DayOfQuarter" :needs [ChronoField/DAY_OF_YEAR ChronoField/MONTH_OF_YEAR ChronoField/YEAR] :base ChronoUnit/DAYS
             :get #(- (get-long % ChronoField/DAY_OF_YEAR) (quarter-start %))
             :range #(if % (let [n (quarter-days (year %) (inc (quot (dec (month %)) 3)))] (value-range 1 n n)) (value-range 1 90 92))
             :with (fn [t old v] (.with ^Temporal t ChronoField/DAY_OF_YEAR (long (+ (get-long t ChronoField/DAY_OF_YEAR) (- v old)))))
             :resolve (fn [fields]
                        (let [y (fields ChronoField/YEAR) q (fields quarter-of-year) f (some #(when (= "DayOfQuarter" (str %)) %) (keys fields))]
                          (when (and y q)
                            (when-not (<= 1 q 4) (fail (str "Invalid value for QuarterOfYear (valid values 1 - 4): " q)))
                            (let [d (fields f) n (quarter-days y q)]
                              (when-not (<= 1 d n) (fail (str "Invalid value for DayOfQuarter (valid values 1 - " n "): " d)))
                              [(l/local-date (+ (impl/days-from-civil y (- (* 3 q) 2) 1) (dec d))) [ChronoField/YEAR quarter-of-year f]]))))})
     "WEEK_OF_WEEK_BASED_YEAR"
     (field {:name "WeekOfWeekBasedYear" :shown "Week" :needs [ChronoField/EPOCH_DAY] :base ChronoUnit/WEEKS
             :get #(first (week-year %))
             :range #(if % (let [n (iso-weeks (second (week-year %)))] (value-range 1 n n)) (value-range 1 52 53))
             :with (fn [t old v] (plus t (- v old) ChronoUnit/WEEKS))
             :resolve (fn [fields]
                        (let [y (fields week-year-field) f (some #(when (= "WeekOfWeekBasedYear" (str %)) %) (keys fields)) day (fields ChronoField/DAY_OF_WEEK)]
                          (when (and y day)
                            (let [week (fields f) n (iso-weeks y)]
                              (when-not (<= 1 week n) (fail (str "Invalid value for WeekOfWeekBasedYear (valid values 1 - " n "): " week)))
                              (when-not (<= 1 day 7) (fail (str "Invalid value for DayOfWeek (valid values 1 - 7): " day)))
                              [(iso-date y week day) [week-year-field f ChronoField/DAY_OF_WEEK]]))))})}))

(def ^:private iso-units
  (let [week-based (iso "WEEK_BASED_YEAR")]
    {"WEEK_BASED_YEARS" (impl/value :spool.time/unit
                          {:name "WeekBasedYears" :seconds u/seconds-per-year :add (fn [t n] (.with ^Temporal t week-based (long (+ (get-long t week-based) n))))
                           :between (fn [a b] (- (get-long b week-based) (get-long a week-based)))})
     "QUARTER_YEARS" (impl/value :spool.time/unit
                       {:name "QuarterYears" :seconds (quot u/seconds-per-year 4) :add (fn [t n] (plus t (* 3 n) ChronoUnit/MONTHS))
                        :between (fn [a b] (quot (.until ^Temporal a b ChronoUnit/MONTHS) 3))})}))
(host/ref-put! (iso "WEEK_BASED_YEAR") :base (iso-units "WEEK_BASED_YEARS"))
(host/ref-put! (iso "QUARTER_OF_YEAR") :base (iso-units "QUARTER_YEARS"))
(host/ref-put! (iso "DAY_OF_QUARTER") :within (iso-units "QUARTER_YEARS"))
(host/ref-put! (iso "WEEK_OF_WEEK_BASED_YEAR") :within (iso-units "WEEK_BASED_YEARS"))
(__register-class-statics! "java.time.temporal.IsoFields" (merge iso iso-units))

;; -- WeekFields --------------------------------------------------------------------------------

(defn- offset-of-week
  "How many days after the start of a month or a year its first week begins, from a day of it
  and that day's place in the week."
  [minimal day dow]
  (let [start (u/floor-mod (- day dow) 7)] (if (> (inc start) minimal) (- 7 start) (- start))))
(defn- week-at [offset day] (quot (+ 7 offset (dec day)) 7))
(defn- local-day [first-day iso-day] (inc (u/floor-mod (- iso-day first-day) 7)))

(defn- week-in-year
  "[week year] of a day of the epoch."
  [first-day minimal epoch-day]
  (let [[y] (impl/civil-from-days epoch-day) doy (l/ld-day-of-year epoch-day) offset (offset-of-week minimal doy (local-day first-day (l/ld-dow epoch-day)))
        week (week-at offset doy) next-year (week-at offset (+ (year-days y) minimal))]
    (cond (zero? week) [(first (week-in-year first-day minimal (- epoch-day doy))) (dec y)]
          (>= week next-year) [(inc (- week next-year)) (inc y)]
          :else [week y])))
(defn- week-based-date [first-day minimal y week dow]
  (let [start (impl/days-from-civil y 1 1) offset (offset-of-week minimal 1 (local-day first-day (l/ld-dow start)))
        weeks (dec (week-at offset (+ (year-days y) minimal)))]
    (l/local-date (+ start (- offset) (dec dow) (* 7 (dec (min week weeks)))))))

(defn- week-fields [first-day minimal]
  (let [id [first-day minimal] shown (str "WeekFields[" (e/dow first-day) "," minimal "]")
        field (fn [n m] (impl/value :spool.time/field (assoc m :key id :name (str n "[" shown "]") :week-field n)))
        dow #(local-day first-day (get-long % ChronoField/DAY_OF_WEEK))
        weeks (fn [f] #(week-at (offset-of-week minimal (get-long % f) (dow %)) (get-long % f)))
        shift (fn [unit] (fn [t old v] (plus t (- v old) unit)))
        in-year #(week-in-year first-day minimal (get-long % ChronoField/EPOCH_DAY))
        spans (fn [f low small large] #(if % (let [offset (offset-of-week minimal (get-long % f) (dow %)) r (.range ^TemporalAccessor % f)]
                                               (e/value-range (week-at offset (.getMinimum r)) (week-at offset (.getMinimum r)) (week-at offset (.getMaximum r)) (week-at offset (.getMaximum r))))
                                           (e/value-range low (inc low) small large)))
        weeks-of (fn [y] (first (week-in-year first-day minimal (- (l/ld-epoch-day (week-based-date first-day minimal (inc y) 1 1)) 1))))
        day (field "DayOfWeek" {:needs [ChronoField/DAY_OF_WEEK] :base ChronoUnit/DAYS :within ChronoUnit/WEEKS
                                :get dow :range (constantly (value-range 1 7 7)) :with (shift ChronoUnit/DAYS)})
        week (field "WeekOfWeekBasedYear" {:needs [ChronoField/DAY_OF_WEEK ChronoField/DAY_OF_YEAR ChronoField/EPOCH_DAY] :base ChronoUnit/WEEKS :within (iso-units "WEEK_BASED_YEARS")
                                           :get #(first (in-year %)) :with (shift ChronoUnit/WEEKS)
                                           :range #(if % (let [n (weeks-of (second (in-year %)))] (value-range 1 n n)) (value-range 1 52 53))})
        week-year (field "WeekBasedYear" {:needs [ChronoField/DAY_OF_WEEK ChronoField/EPOCH_DAY] :base (iso-units "WEEK_BASED_YEARS") :within ChronoUnit/FOREVER
                                          :get #(second (in-year %)) :range (constantly (e/field-range "YEAR"))
                                          :with (fn [t _ v] (.with ^Temporal t (week-based-date first-day minimal v (first (in-year t)) (dow t))))})
        week-of-month (field "WeekOfMonth" {:needs [ChronoField/DAY_OF_WEEK ChronoField/DAY_OF_MONTH] :base ChronoUnit/WEEKS :within ChronoUnit/MONTHS
                                            :get (weeks ChronoField/DAY_OF_MONTH) :range (spans ChronoField/DAY_OF_MONTH 0 4 6) :with (shift ChronoUnit/WEEKS)})
        week-of-year (field "WeekOfYear" {:needs [ChronoField/DAY_OF_WEEK ChronoField/DAY_OF_YEAR] :base ChronoUnit/WEEKS :within ChronoUnit/YEARS
                                          :get (weeks ChronoField/DAY_OF_YEAR) :range (spans ChronoField/DAY_OF_YEAR 0 52 54) :with (shift ChronoUnit/WEEKS)})
        local-dow (fn [fields] (or (fields day) (some->> (fields ChronoField/DAY_OF_WEEK) (local-day first-day))))
        from-start (fn [start n dow] (l/local-date (+ start (- (offset-of-week minimal 1 (local-day first-day (l/ld-dow start)))) (dec dow) (* 7 (dec n)))))
        check (fn [f v] (checked f v))]
    (host/ref-put! day :resolve
      (fn [fields] (let [v (check day (fields day)) iso-day (inc (u/floor-mod (+ (dec first-day) (dec v)) 7))]
                     [nil [day] {ChronoField/DAY_OF_WEEK iso-day}])))
    (host/ref-put! week :resolve
      (fn [fields] (let [y (fields week-year) d (local-dow fields)]
                     (when (and y d) [(week-based-date first-day minimal y (check week (fields week)) d) [week week-year day ChronoField/DAY_OF_WEEK]]))))
    (host/ref-put! week-of-month :resolve
      (fn [fields] (let [y (fields ChronoField/YEAR) m (fields ChronoField/MONTH_OF_YEAR) d (local-dow fields)]
                     (when (and y m d)
                       [(from-start (impl/days-from-civil y (e/check-valid "MONTH_OF_YEAR" m) 1) (check week-of-month (fields week-of-month)) d)
                        [week-of-month ChronoField/YEAR ChronoField/MONTH_OF_YEAR day ChronoField/DAY_OF_WEEK]]))))
    (host/ref-put! week-of-year :resolve
      (fn [fields] (let [y (fields ChronoField/YEAR) d (local-dow fields)]
                     (when (and y d)
                       [(from-start (impl/days-from-civil y 1 1) (check week-of-year (fields week-of-year)) d)
                        [week-of-year ChronoField/YEAR day ChronoField/DAY_OF_WEEK]]))))
    (impl/value :spool.time/week-fields
      {:id id :shown shown :first (e/dow first-day) :minimal minimal :day day :week week :week-year week-year :week-of-month week-of-month :week-of-year week-of-year})))

(impl/register-type! :spool.time/week-fields
  {:eq #(= (of %1 :id) (of %2 :id)) :hash #(hash (of % :id)) :str #(of % :shown) :cmp nil
   :class "java.time.temporal.WeekFields" :classes #{"java.time.temporal.WeekFields" "WeekFields"}})
(__register-class-methods! :spool.time/week-fields
  {"getFirstDayOfWeek" #(of % :first) "getMinimalDaysInFirstWeek" #(of % :minimal) "dayOfWeek" #(of % :day)
   "weekOfMonth" #(of % :week-of-month) "weekOfYear" #(of % :week-of-year) "weekOfWeekBasedYear" #(of % :week) "weekBasedYear" #(of % :week-year)
   "toString" #(of % :shown) "equals" #(= %1 %2) "hashCode" hash})
(def ^:private known-weeks (atom {}))
(defn- weeks-by [first-day minimal]
  (when-not (<= 1 minimal 7) (throw (IllegalArgumentException. "Minimal number of days is invalid")))
  (or (get @known-weeks [first-day minimal])
      (get (swap! known-weeks update [first-day minimal] #(or % (week-fields first-day minimal))) [first-day minimal])))
(defn weeks-of-locale [locale]
  (when (nil? locale) (throw (NullPointerException. "locale")))
  ;; Without a country Java takes the weeks of the United States.
  (let [n (if (and (= "" (.getCountry ^java.util.Locale locale)) (not= "" (.getLanguage ^java.util.Locale locale))) 11 (host/week-rules locale)) sunday-first (rem n 10)] (weeks-by (if (= 1 sunday-first) 7 (dec sunday-first)) (quot n 10))))
(__register-class-statics! "java.time.temporal.WeekFields"
  {"ISO" (weeks-by 1 4) "SUNDAY_START" (weeks-by 7 1) "WEEK_BASED_YEARS" (iso-units "WEEK_BASED_YEARS")
   "of" (fn ([locale] (weeks-of-locale locale)) ([day minimal] (weeks-by (.getValue ^DayOfWeek day) (u/->long minimal))))})

;; -- JulianFields --------------------------------------------------------------------------------

(def julian
  (into {} (map (fn [[constant shown shift]]
                  [constant (impl/value :spool.time/field
                              {:name shown :key :julian :needs [ChronoField/EPOCH_DAY] :base ChronoUnit/DAYS :within ChronoUnit/FOREVER
                               :get #(+ shift (get-long % ChronoField/EPOCH_DAY))
                               :range (constantly (let [r (e/field-range "EPOCH_DAY")] (value-range (+ shift (.getMinimum r)) (+ shift (.getMaximum r)) (+ shift (.getMaximum r)))))
                               :with (fn [t _ v] (.with ^Temporal t ChronoField/EPOCH_DAY (long (- v shift))))
                               :resolve (fn [fields] (let [f (some #(when (= shown (str %)) %) (keys fields))] [(l/local-date (- (fields f) shift)) [f]]))})]))
        [["JULIAN_DAY" "JulianDay" 2440588] ["MODIFIED_JULIAN_DAY" "ModifiedJulianDay" 40587] ["RATA_DIE" "RataDie" 719163]]))
(__register-class-statics! "java.time.temporal.JulianFields" julian)

;; -- TemporalQueries -------------------------------------------------------------------------------

(defn- query
  "A query with a name: OWN for the values of java.time, and that of another temporal is its own."
  [shown own]
  (reify
    TemporalQuery (queryFrom [this t] (if (impl/jt? t) (own t) (.query ^TemporalAccessor t this)))
    Object (toString [_] shown)))
(defn- typed [t & tags] (some #{(impl/type-of t)} tags))
(def ^:private zone-id
  (query "ZoneId" #(when (typed % :spool.time/zoned-date-time :spool.time/parsed) (impl/field % :zone))))
(def ^:private offset
  (query "ZoneOffset"
         #(cond (typed % :spool.time/zone-offset) %
                (supports? % ChronoField/OFFSET_SECONDS) (java.time.ZoneOffset/ofTotalSeconds (int (get-long % ChronoField/OFFSET_SECONDS))))))
(def ^:private queries
  {"zoneId" zone-id "offset" offset
   "zone" (query "Zone" #(or (.queryFrom ^TemporalQuery zone-id %) (.queryFrom ^TemporalQuery offset %)))
   "localDate" (query "LocalDate" #(when (supports? % ChronoField/EPOCH_DAY) (l/local-date (get-long % ChronoField/EPOCH_DAY))))
   "localTime" (query "LocalTime" #(when (supports? % ChronoField/NANO_OF_DAY) (l/local-time (get-long % ChronoField/NANO_OF_DAY))))
   "chronology" (query "Chronology" (fn [_] (throw (UnsupportedOperationException. "TemporalQueries.chronology is not in Spool: all its dates are of the ISO calendar"))))
   "precision" (query "Precision"
                      #(case (impl/type-of %)
                         (:spool.time/instant :spool.time/local-time :spool.time/local-date-time :spool.time/zoned-date-time :spool.time/offset-date-time :spool.time/offset-time) ChronoUnit/NANOS
                         (:spool.time/local-date :spool.time/day-of-week) ChronoUnit/DAYS (:spool.time/year-month :spool.time/month) ChronoUnit/MONTHS
                         :spool.time/year ChronoUnit/YEARS nil))})
(__register-class-statics! "java.time.temporal.TemporalQueries" (update-vals queries constantly))
