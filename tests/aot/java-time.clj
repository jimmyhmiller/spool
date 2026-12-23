;; java.time: zones, clocks, formatters and the fields of weeks and quarters, and java.text.DateFormat.
;; The strings are what a JVM gives: the class of the answer and its text.
(import '(java.time Clock DateTimeException DayOfWeek Duration Instant LocalDate LocalDateTime LocalTime Month MonthDay OffsetDateTime OffsetTime Period Year YearMonth ZoneId ZoneOffset ZonedDateTime)
        '(java.time.format DateTimeFormatter DateTimeFormatterBuilder FormatStyle TextStyle SignStyle ResolverStyle DateTimeParseException)
        '(java.time.temporal ChronoField ChronoUnit IsoFields WeekFields JulianFields TemporalAdjusters TemporalQueries)
        '(java.text DateFormat DateFormatSymbols SimpleDateFormat) '(java.util Locale TimeZone))
(defn shown [x]
  (cond (instance? Throwable x) (str (.getName (class x)) ": " (ex-message x))
        (nil? x) "nil"
        :else (str (cond (and (instance? java.util.List x) (not (seq? x))) "V" (integer? x) "Long" (and (instance? ZoneId x) (not (instance? ZoneOffset x))) "ZoneId"
                         (instance? Clock x) "Clock" :else (.getSimpleName (class x)))
                   " " (if (or (string? x) (coll? x)) (pr-str x) x))))
(def wrong (atom 0))
(defn check [form expected x]
  (when-not (= expected (shown x)) (swap! wrong inc) (println (pr-str form) "=>" (shown x) "and not" expected)))
(defmacro answers [& pairs]
  `(do ~@(for [[f expected] (partition 2 pairs)] `(check '~f ~expected (try ~f (catch Throwable e# e#))))))

(def ny (ZoneId/of "America/New_York"))
(def z (ZonedDateTime/of 2024 3 9 2 30 15 123000000 ny))
(def ldt (LocalDateTime/of 2024 7 4 13 5 9 987654321))
(def odt (OffsetDateTime/of 2024 7 4 13 5 9 0 (ZoneOffset/ofHours 5)))
(defn p [s] (DateTimeFormatter/ofPattern s Locale/US))
(defn f [s x] (.format ^DateTimeFormatter (p s) x))
(def early (LocalDateTime/parse "1850-01-01T00:00"))
(def late (LocalDateTime/parse "2250-01-01T00:00:00.5"))

;; Zones, zoned times and clocks
(answers
  ny
  "ZoneId America/New_York"
  (ZoneId/of "UTC")
  "ZoneId UTC"
  (ZoneId/of "Z")
  "ZoneOffset Z"
  (ZoneId/of "+05:30")
  "ZoneOffset +05:30"
  (ZoneId/of "GMT")
  "ZoneId GMT"
  (ZoneId/of "UTC+3")
  "ZoneId UTC+03:00"
  (ZoneId/of "GMT-02:30")
  "ZoneId GMT-02:30"
  (ZoneId/of "UT+1")
  "ZoneId UT+01:00"
  (ZoneId/of "Nope/Where")
  "java.time.zone.ZoneRulesException: Unknown time-zone ID: Nope/Where"
  (ZoneId/of "bad zone")
  "java.time.DateTimeException: Invalid ID for region-based ZoneId, invalid format: bad zone"
  (ZoneId/of "")
  "java.time.DateTimeException: Invalid ID for ZoneOffset, invalid format: "
  (ZoneId/of nil)
  "java.lang.NullPointerException: zoneId"
  (ZoneId/of "EST" ZoneId/SHORT_IDS)
  "ZoneOffset -05:00"
  (.getId ny)
  "String \"America/New_York\""
  (.normalized (ZoneId/of "UTC"))
  "ZoneOffset Z"
  (.normalized ny)
  "ZoneId America/New_York"
  (= ny (ZoneId/of "America/New_York"))
  "Boolean true"
  (= (ZoneId/of "Z") ZoneOffset/UTC)
  "Boolean true"
  (instance? ZoneId ZoneOffset/UTC)
  "Boolean true"
  (instance? ZoneId ny)
  "Boolean true"
  (ZoneId/from z)
  "ZoneId America/New_York"
  (ZoneId/from odt)
  "ZoneOffset +05:00"
  (ZoneId/from (LocalDate/of 2020 1 1))
  "java.time.DateTimeException: Unable to obtain ZoneId from TemporalAccessor: 2020-01-01 of type java.time.LocalDate"
  (ZoneId/ofOffset "UTC" (ZoneOffset/ofHours 2))
  "ZoneId UTC+02:00"
  (.getDisplayName ny TextStyle/FULL Locale/US)
  "String \"Eastern Time\""
  (.getDisplayName ny TextStyle/SHORT Locale/US)
  "String \"ET\""
  (compare (ZoneOffset/ofHours 1) (ZoneOffset/ofHours 2))
  "Long 3600"
  (.getOffset (.getRules ny) (Instant/parse "2024-07-01T00:00:00Z"))
  "ZoneOffset -04:00"
  (.getOffset (.getRules ny) (LocalDateTime/of 2024 3 10 2 30))
  "ZoneOffset -05:00"
  (.getValidOffsets (.getRules ny) (LocalDateTime/of 2024 3 10 2 30))
  "V []"
  (.getTransition (.getRules ny) (LocalDateTime/of 2024 3 10 2 30))
  "ZoneOffsetTransition Transition[Gap at 2024-03-10T02:00-05:00 to -04:00]"
  (.getTransition (.getRules ny) (LocalDateTime/of 2024 11 3 1 30))
  "ZoneOffsetTransition Transition[Overlap at 2024-11-03T02:00-04:00 to -05:00]"
  (.getTransition (.getRules ny) (LocalDateTime/of 2024 5 3 1 30))
  "nil"
  (.nextTransition (.getRules ny) (Instant/parse "2024-07-01T00:00:00Z"))
  "ZoneOffsetTransition Transition[Overlap at 2024-11-03T02:00-04:00 to -05:00]"
  (.previousTransition (.getRules ny) (Instant/parse "2024-07-01T00:00:00Z"))
  "ZoneOffsetTransition Transition[Gap at 2024-03-10T02:00-05:00 to -04:00]"
  (.nextTransition (.getRules ny) (Instant/parse "2150-07-01T00:00:00Z"))
  "ZoneOffsetTransition Transition[Overlap at 2150-11-01T02:00-04:00 to -05:00]"
  (.isDaylightSavings (.getRules ny) (Instant/parse "2024-07-01T00:00:00Z"))
  "Boolean true"
  (.getStandardOffset (.getRules ny) (Instant/parse "2024-07-01T00:00:00Z"))
  "ZoneOffset -05:00"
  (.getDaylightSavings (.getRules ny) (Instant/parse "2024-07-01T00:00:00Z"))
  "Duration PT1H"
  (.isFixedOffset (.getRules ny))
  "Boolean false")

(answers
  (.isFixedOffset (.getRules ZoneOffset/UTC))
  "Boolean true"
  (.getOffset (.getRules ny) (Instant/parse "1850-07-01T00:00:00Z"))
  "ZoneOffset -04:56:02"
  (.getOffset (.getRules ny) (Instant/parse "2500-07-01T00:00:00Z"))
  "ZoneOffset -04:00"
  (.isValidOffset (.getRules ny) ldt (ZoneOffset/ofHours -4))
  "Boolean true"
  (.getRules (ZoneOffset/ofHours 2))
  "ZoneRules ZoneRules[currentStandardOffset=+02:00]"
  (let [x (.getTransition (.getRules ny) (LocalDateTime/of 2024 3 10 2 30))] [(.isGap x) (.isOverlap x) (str (.getInstant x)) (str (.getDuration x)) (str (.getOffsetBefore x)) (str (.getOffsetAfter x)) (str (.getDateTimeBefore x)) (str (.getDateTimeAfter x)) (.toEpochSecond x)])
  "V [true false \"2024-03-10T07:00:00Z\" \"PT1H\" \"-05:00\" \"-04:00\" \"2024-03-10T02:00\" \"2024-03-10T03:00\" 1710054000]"
  (.getOffset (.getRules (ZoneId/of "Europe/Dublin")) (Instant/parse "2024-01-01T00:00:00Z"))
  "ZoneOffset Z"
  (.isDaylightSavings (.getRules (ZoneId/of "Europe/Dublin")) (Instant/parse "2024-01-01T00:00:00Z"))
  "Boolean false"
  (.getOffset (.getRules (ZoneId/of "Asia/Kolkata")) Instant/EPOCH)
  "ZoneOffset +05:30"
  (.getOffset (.getRules (ZoneId/of "Australia/Lord_Howe")) (Instant/parse "2060-01-01T00:00:00Z"))
  "ZoneOffset +11:00"
  z
  "ZonedDateTime 2024-03-09T02:30:15.123-05:00[America/New_York]"
  (class z)
  "Class class java.time.ZonedDateTime"
  (.plusDays z 1)
  "ZonedDateTime 2024-03-10T03:30:15.123-04:00[America/New_York]"
  (.plusHours z 24)
  "ZonedDateTime 2024-03-10T03:30:15.123-04:00[America/New_York]"
  (.plusMonths z 1)
  "ZonedDateTime 2024-04-09T02:30:15.123-04:00[America/New_York]"
  (.minusDays z 1)
  "ZonedDateTime 2024-03-08T02:30:15.123-05:00[America/New_York]"
  (.minusHours z 5)
  "ZonedDateTime 2024-03-08T21:30:15.123-05:00[America/New_York]"
  (.plus z (Duration/ofHours 24))
  "ZonedDateTime 2024-03-10T03:30:15.123-04:00[America/New_York]"
  (.plus z (Period/ofDays 1))
  "ZonedDateTime 2024-03-10T03:30:15.123-04:00[America/New_York]"
  (.plus z 3 ChronoUnit/WEEKS)
  "ZonedDateTime 2024-03-30T02:30:15.123-04:00[America/New_York]"
  (.minus z 3 ChronoUnit/HOURS)
  "ZonedDateTime 2024-03-08T23:30:15.123-05:00[America/New_York]"
  (.plusYears z 1)
  "ZonedDateTime 2025-03-09T03:30:15.123-04:00[America/New_York]"
  (.plusWeeks z 1)
  "ZonedDateTime 2024-03-16T02:30:15.123-04:00[America/New_York]"
  (.plusMinutes z 1)
  "ZonedDateTime 2024-03-09T02:31:15.123-05:00[America/New_York]"
  (.plusSeconds z 1)
  "ZonedDateTime 2024-03-09T02:30:16.123-05:00[America/New_York]"
  (.plusNanos z 1)
  "ZonedDateTime 2024-03-09T02:30:15.123000001-05:00[America/New_York]"
  (.minusYears z 1)
  "ZonedDateTime 2023-03-09T02:30:15.123-05:00[America/New_York]"
  (.minusMonths z 1)
  "ZonedDateTime 2024-02-09T02:30:15.123-05:00[America/New_York]"
  (.minusWeeks z 1)
  "ZonedDateTime 2024-03-02T02:30:15.123-05:00[America/New_York]"
  (.minusMinutes z 1)
  "ZonedDateTime 2024-03-09T02:29:15.123-05:00[America/New_York]"
  (.minusSeconds z 1)
  "ZonedDateTime 2024-03-09T02:30:14.123-05:00[America/New_York]"
  (.minusNanos z 1)
  "ZonedDateTime 2024-03-09T02:30:15.122999999-05:00[America/New_York]"
  (ZonedDateTime/of 2024 3 10 2 30 0 0 ny)
  "ZonedDateTime 2024-03-10T03:30-04:00[America/New_York]"
  (ZonedDateTime/of 2024 11 3 1 30 0 0 ny)
  "ZonedDateTime 2024-11-03T01:30-04:00[America/New_York]"
  (.withLaterOffsetAtOverlap (ZonedDateTime/of 2024 11 3 1 30 0 0 ny))
  "ZonedDateTime 2024-11-03T01:30-05:00[America/New_York]"
  (.withEarlierOffsetAtOverlap (.withLaterOffsetAtOverlap (ZonedDateTime/of 2024 11 3 1 30 0 0 ny)))
  "ZonedDateTime 2024-11-03T01:30-04:00[America/New_York]"
  (ZonedDateTime/of ldt ny)
  "ZonedDateTime 2024-07-04T13:05:09.987654321-04:00[America/New_York]"
  (ZonedDateTime/of (LocalDate/of 2024 1 2) (LocalTime/of 3 4) ny)
  "ZonedDateTime 2024-01-02T03:04-05:00[America/New_York]"
  (ZonedDateTime/ofInstant (Instant/ofEpochSecond 1700000000) ny)
  "ZonedDateTime 2023-11-14T17:13:20-05:00[America/New_York]"
  (ZonedDateTime/ofInstant ldt (ZoneOffset/ofHours -4) ny)
  "ZonedDateTime 2024-07-04T13:05:09.987654321-04:00[America/New_York]")

(answers
  (ZonedDateTime/ofLocal (LocalDateTime/of 2024 11 3 1 30) ny (ZoneOffset/ofHours -5))
  "ZonedDateTime 2024-11-03T01:30-05:00[America/New_York]"
  (ZonedDateTime/ofStrict (LocalDateTime/of 2024 3 10 2 30) (ZoneOffset/ofHours -5) ny)
  "java.time.DateTimeException: LocalDateTime '2024-03-10T02:30' does not exist in zone 'America/New_York' due to a gap in the local time-line, typically caused by daylight savings"
  (ZonedDateTime/ofStrict ldt (ZoneOffset/ofHours -9) ny)
  "java.time.DateTimeException: ZoneOffset '-09:00' is not valid for LocalDateTime '2024-07-04T13:05:09.987654321' in zone 'America/New_York'"
  (.withZoneSameInstant z (ZoneId/of "Asia/Tokyo"))
  "ZonedDateTime 2024-03-09T16:30:15.123+09:00[Asia/Tokyo]"
  (.withZoneSameLocal z (ZoneId/of "Asia/Tokyo"))
  "ZonedDateTime 2024-03-09T02:30:15.123+09:00[Asia/Tokyo]"
  (.withFixedOffsetZone z)
  "ZonedDateTime 2024-03-09T02:30:15.123-05:00"
  (.getZone z)
  "ZoneId America/New_York"
  (.getOffset z)
  "ZoneOffset -05:00"
  (.toInstant z)
  "Instant 2024-03-09T07:30:15.123Z"
  (.toEpochSecond z)
  "Long 1709969415"
  (.toLocalDateTime z)
  "LocalDateTime 2024-03-09T02:30:15.123"
  (.toLocalDate z)
  "LocalDate 2024-03-09"
  (.toLocalTime z)
  "LocalTime 02:30:15.123"
  (.toOffsetDateTime z)
  "OffsetDateTime 2024-03-09T02:30:15.123-05:00"
  (.getYear z)
  "Long 2024"
  (.getMonth z)
  "Month MARCH"
  (.getMonthValue z)
  "Long 3"
  (.getDayOfMonth z)
  "Long 9"
  (.getDayOfWeek z)
  "DayOfWeek SATURDAY"
  (.getDayOfYear z)
  "Long 69"
  (.getHour z)
  "Long 2"
  (.getMinute z)
  "Long 30"
  (.getSecond z)
  "Long 15"
  (.getNano z)
  "Long 123000000"
  (.withYear z 2020)
  "ZonedDateTime 2020-03-09T02:30:15.123-04:00[America/New_York]"
  (.withMonth z 7)
  "ZonedDateTime 2024-07-09T02:30:15.123-04:00[America/New_York]"
  (.withDayOfMonth z 31)
  "ZonedDateTime 2024-03-31T02:30:15.123-04:00[America/New_York]"
  (.withDayOfYear z 1)
  "ZonedDateTime 2024-01-01T02:30:15.123-05:00[America/New_York]"
  (.withHour z 0)
  "ZonedDateTime 2024-03-09T00:30:15.123-05:00[America/New_York]"
  (.withMinute z 0)
  "ZonedDateTime 2024-03-09T02:00:15.123-05:00[America/New_York]"
  (.withSecond z 0)
  "ZonedDateTime 2024-03-09T02:30:00.123-05:00[America/New_York]"
  (.withNano z 0)
  "ZonedDateTime 2024-03-09T02:30:15-05:00[America/New_York]"
  (.with z ChronoField/HOUR_OF_DAY 5)
  "ZonedDateTime 2024-03-09T05:30:15.123-05:00[America/New_York]"
  (.with z (TemporalAdjusters/lastDayOfMonth))
  "ZonedDateTime 2024-03-31T02:30:15.123-04:00[America/New_York]"
  (.with z (LocalDate/of 2000 1 1))
  "ZonedDateTime 2000-01-01T02:30:15.123-05:00[America/New_York]"
  (.with z (LocalTime/of 1 1))
  "ZonedDateTime 2024-03-09T01:01-05:00[America/New_York]"
  (.with z ChronoField/INSTANT_SECONDS 0)
  "ZonedDateTime 1969-12-31T19:00:00.123-05:00[America/New_York]"
  (.with z ChronoField/OFFSET_SECONDS 0)
  "ZonedDateTime 2024-03-09T02:30:15.123-05:00[America/New_York]"
  (.truncatedTo z ChronoUnit/HOURS)
  "ZonedDateTime 2024-03-09T02:00-05:00[America/New_York]"
  (.truncatedTo z ChronoUnit/DAYS)
  "ZonedDateTime 2024-03-09T00:00-05:00[America/New_York]")

(answers
  (.isBefore z (.plusDays z 1))
  "Boolean true"
  (.isAfter z (.plusDays z 1))
  "Boolean false"
  (.isEqual z (.withZoneSameInstant z ZoneOffset/UTC))
  "Boolean true"
  (= z (.withZoneSameInstant z ZoneOffset/UTC))
  "Boolean false"
  (= z (ZonedDateTime/of 2024 3 9 2 30 15 123000000 ny))
  "Boolean true"
  (compare z (.plusDays z 1))
  "Long -1"
  (compare z (.withZoneSameInstant z ZoneOffset/UTC))
  "Long -1"
  (.equals z z)
  "Boolean true"
  (.get z ChronoField/HOUR_OF_DAY)
  "Long 2"
  (.getLong z ChronoField/INSTANT_SECONDS)
  "Long 1709969415"
  (.get z ChronoField/INSTANT_SECONDS)
  "java.time.temporal.UnsupportedTemporalTypeException: Invalid field 'InstantSeconds' for get() method, use getLong() instead"
  (.get z ChronoField/OFFSET_SECONDS)
  "Long -18000"
  (.isSupported z ChronoField/OFFSET_SECONDS)
  "Boolean true"
  (.isSupported z ChronoUnit/DAYS)
  "Boolean true"
  (.range z ChronoField/DAY_OF_MONTH)
  "ValueRange 1 - 31"
  (.until z (.plusMonths z 2) ChronoUnit/DAYS)
  "Long 61"
  (.until z (.plusMonths z 2) ChronoUnit/HOURS)
  "Long 1463"
  (.between ChronoUnit/DAYS z (.plusDays z 40))
  "Long 40"
  (.between ChronoUnit/HOURS z (.plusDays z 1))
  "Long 24"
  (.between ChronoUnit/MONTHS z (.plusDays z 40))
  "Long 1"
  (Duration/between z (.plusDays z 1))
  "Duration PT24H"
  (ZonedDateTime/parse "2024-03-09T02:30:15-05:00[America/New_York]")
  "ZonedDateTime 2024-03-09T02:30:15-05:00[America/New_York]"
  (ZonedDateTime/parse "2024-03-09T02:30:15Z")
  "ZonedDateTime 2024-03-09T02:30:15Z"
  (ZonedDateTime/parse "2024-03-10T02:30:00-05:00[America/New_York]")
  "ZonedDateTime 2024-03-10T03:30-04:00[America/New_York]"
  (ZonedDateTime/parse "2024-07-09T02:30:15-05:00[America/New_York]")
  "ZonedDateTime 2024-07-09T03:30:15-04:00[America/New_York]"
  (ZonedDateTime/parse "2024-03-09T02:30:15")
  "java.time.format.DateTimeParseException: Text '2024-03-09T02:30:15' could not be parsed at index 19"
  (ZonedDateTime/parse "nope")
  "java.time.format.DateTimeParseException: Text 'nope' could not be parsed at index 0"
  (ZonedDateTime/from odt)
  "ZonedDateTime 2024-07-04T13:05:09+05:00"
  (ZonedDateTime/from ldt)
  "java.time.DateTimeException: Unable to obtain ZonedDateTime from TemporalAccessor: 2024-07-04T13:05:09.987654321 of type java.time.LocalDateTime"
  (.atZone ldt ny)
  "ZonedDateTime 2024-07-04T13:05:09.987654321-04:00[America/New_York]"
  (.atZone (Instant/ofEpochSecond 0) ny)
  "ZonedDateTime 1969-12-31T19:00-05:00[America/New_York]"
  (.atStartOfDay (LocalDate/of 2024 3 10) ny)
  "ZonedDateTime 2024-03-10T00:00-05:00[America/New_York]"
  (.atStartOfDay (LocalDate/of 2024 3 10))
  "LocalDateTime 2024-03-10T00:00"
  (LocalDateTime/ofInstant (Instant/ofEpochSecond 0) ny)
  "LocalDateTime 1969-12-31T19:00"
  (LocalDate/ofInstant (Instant/ofEpochSecond 0) ny)
  "LocalDate 1969-12-31"
  (LocalTime/ofInstant (Instant/ofEpochSecond 0) ny)
  "LocalTime 19:00"
  (LocalDate/from z)
  "LocalDate 2024-03-09"
  (LocalDateTime/from z)
  "LocalDateTime 2024-03-09T02:30:15.123"
  (LocalTime/from z)
  "LocalTime 02:30:15.123"
  (Instant/from z)
  "Instant 2024-03-09T07:30:15.123Z")

(answers
  (OffsetDateTime/from z)
  "OffsetDateTime 2024-03-09T02:30:15.123-05:00"
  (YearMonth/from z)
  "YearMonth 2024-03"
  (Year/from z)
  "Year 2024"
  (Month/from z)
  "Month MARCH"
  (java.util.Date/from (.toInstant z))
  "Date Sat Mar 09 02:30:15 EST 2024"
  (.instant (Clock/fixed (Instant/ofEpochSecond 5) ny))
  "Instant 1970-01-01T00:00:05Z"
  (.millis (Clock/fixed (Instant/ofEpochSecond 5) ny))
  "Long 5000"
  (.getZone (Clock/fixed (Instant/ofEpochSecond 5) ny))
  "ZoneId America/New_York"
  (LocalDateTime/now (Clock/fixed (Instant/ofEpochSecond 5) ny))
  "LocalDateTime 1969-12-31T19:00:05"
  (ZonedDateTime/now (Clock/fixed (Instant/ofEpochSecond 5) ny))
  "ZonedDateTime 1969-12-31T19:00:05-05:00[America/New_York]"
  (LocalDate/now (Clock/fixed (Instant/ofEpochSecond 5) ny))
  "LocalDate 1969-12-31"
  (Instant/now (Clock/fixed (Instant/ofEpochSecond 5 7) ny))
  "Instant 1970-01-01T00:00:05.000000007Z"
  (LocalTime/now (Clock/fixed (Instant/ofEpochSecond 5 7) ny))
  "LocalTime 19:00:05.000000007"
  (OffsetDateTime/now (Clock/fixed (Instant/ofEpochSecond 5 7) ny))
  "OffsetDateTime 1969-12-31T19:00:05.000000007-05:00"
  (Year/now (Clock/fixed (Instant/ofEpochSecond 5 7) ny))
  "Year 1969"
  (YearMonth/now (Clock/fixed (Instant/ofEpochSecond 5 7) ny))
  "YearMonth 1969-12"
  (.instant (Clock/offset (Clock/fixed (Instant/ofEpochSecond 5) ny) (Duration/ofHours 1)))
  "Instant 1970-01-01T01:00:05Z"
  (= (Clock/fixed (Instant/ofEpochSecond 5) ny) (Clock/fixed (Instant/ofEpochSecond 5) ny))
  "Boolean true")

;; Times with an offset, and formatting
(answers
  odt
  "OffsetDateTime 2024-07-04T13:05:09+05:00"
  (OffsetDateTime/parse "2024-07-04T13:05:09+05:00")
  "OffsetDateTime 2024-07-04T13:05:09+05:00"
  (OffsetDateTime/parse "2024-07-04T13:05+05")
  "OffsetDateTime 2024-07-04T13:05+05:00"
  (OffsetDateTime/parse "2024-07-04")
  "java.time.format.DateTimeParseException: Text '2024-07-04' could not be parsed at index 10"
  (.plusDays odt 1)
  "OffsetDateTime 2024-07-05T13:05:09+05:00"
  (.plusHours odt 24)
  "OffsetDateTime 2024-07-05T13:05:09+05:00"
  (.minusMonths odt 1)
  "OffsetDateTime 2024-06-04T13:05:09+05:00"
  (.plus odt (Duration/ofHours 1))
  "OffsetDateTime 2024-07-04T14:05:09+05:00"
  (.plus odt (Period/ofMonths 1))
  "OffsetDateTime 2024-08-04T13:05:09+05:00"
  (.minusYears odt 1)
  "OffsetDateTime 2023-07-04T13:05:09+05:00"
  (.withOffsetSameInstant odt ZoneOffset/UTC)
  "OffsetDateTime 2024-07-04T08:05:09Z"
  (.withOffsetSameLocal odt ZoneOffset/UTC)
  "OffsetDateTime 2024-07-04T13:05:09Z"
  (.withHour odt 1)
  "OffsetDateTime 2024-07-04T01:05:09+05:00"
  (.withYear odt 1)
  "OffsetDateTime 0001-07-04T13:05:09+05:00"
  (.with odt (LocalDate/of 2000 1 1))
  "OffsetDateTime 2000-01-01T13:05:09+05:00"
  (.truncatedTo odt ChronoUnit/DAYS)
  "OffsetDateTime 2024-07-04T00:00+05:00"
  (.toZonedDateTime odt)
  "ZonedDateTime 2024-07-04T13:05:09+05:00"
  (.atZoneSameInstant odt ny)
  "ZonedDateTime 2024-07-04T04:05:09-04:00[America/New_York]"
  (.atZoneSimilarLocal odt ny)
  "ZonedDateTime 2024-07-04T13:05:09-04:00[America/New_York]"
  (.toOffsetTime odt)
  "OffsetTime 13:05:09+05:00"
  (.isBefore odt (.plusDays odt 1))
  "Boolean true"
  (.isAfter odt (.plusDays odt 1))
  "Boolean false"
  (OffsetDateTime/ofInstant Instant/EPOCH ny)
  "OffsetDateTime 1969-12-31T19:00-05:00"
  (.until odt (.plusDays odt 3) ChronoUnit/HOURS)
  "Long 72"
  (.between ChronoUnit/DAYS odt (.plusDays odt 3))
  "Long 3"
  (Duration/between odt (.plusDays odt 3))
  "Duration PT72H"
  (OffsetDateTime/from z)
  "OffsetDateTime 2024-03-09T02:30:15.123-05:00"
  (inst? odt)
  "Boolean false"
  (compare odt (.plusNanos odt 1))
  "Long -1"
  (.getMonth odt)
  "Month JULY"
  (.format odt DateTimeFormatter/ISO_OFFSET_DATE_TIME)
  "String \"2024-07-04T13:05:09+05:00\""
  (OffsetTime/of 1 2 3 4 (ZoneOffset/ofHours 2))
  "OffsetTime 01:02:03.000000004+02:00"
  (OffsetTime/of (LocalTime/of 1 2) (ZoneOffset/ofHours 2))
  "OffsetTime 01:02+02:00"
  (OffsetTime/parse "10:15+01:00")
  "OffsetTime 10:15+01:00"
  (.plusHours (OffsetTime/parse "10:15+01:00") 20)
  "OffsetTime 06:15+01:00"
  (.toLocalTime (OffsetTime/parse "10:15+01:00"))
  "LocalTime 10:15"
  (.getOffset (OffsetTime/parse "10:15+01:00"))
  "ZoneOffset +01:00"
  (.withOffsetSameInstant (OffsetTime/parse "10:15+01:00") ZoneOffset/UTC)
  "OffsetTime 09:15Z"
  (.atDate (OffsetTime/parse "10:15+01:00") (LocalDate/of 2020 1 1))
  "OffsetDateTime 2020-01-01T10:15+01:00"
  (.atOffset (LocalTime/of 1 2) ZoneOffset/UTC)
  "OffsetTime 01:02Z")

(answers
  (= (OffsetTime/parse "10:15+01:00") (OffsetTime/parse "09:15Z"))
  "Boolean false"
  (.isEqual (OffsetTime/parse "10:15+01:00") (OffsetTime/parse "09:15Z"))
  "Boolean true"
  (.getHour (OffsetTime/parse "10:15+01:00"))
  "Long 10"
  (.format DateTimeFormatter/ISO_LOCAL_DATE ldt)
  "String \"2024-07-04\""
  (.format DateTimeFormatter/ISO_LOCAL_TIME ldt)
  "String \"13:05:09.987654321\""
  (.format DateTimeFormatter/ISO_LOCAL_DATE_TIME ldt)
  "String \"2024-07-04T13:05:09.987654321\""
  (.format DateTimeFormatter/ISO_DATE ldt)
  "String \"2024-07-04\""
  (.format DateTimeFormatter/ISO_DATE odt)
  "String \"2024-07-04+05:00\""
  (.format DateTimeFormatter/ISO_TIME odt)
  "String \"13:05:09+05:00\""
  (.format DateTimeFormatter/ISO_DATE_TIME z)
  "String \"2024-03-09T02:30:15.123-05:00[America/New_York]\""
  (.format DateTimeFormatter/ISO_ZONED_DATE_TIME z)
  "String \"2024-03-09T02:30:15.123-05:00[America/New_York]\""
  (.format DateTimeFormatter/ISO_OFFSET_DATE_TIME z)
  "String \"2024-03-09T02:30:15.123-05:00\""
  (.format DateTimeFormatter/ISO_OFFSET_DATE z)
  "String \"2024-03-09-05:00\""
  (.format DateTimeFormatter/ISO_OFFSET_TIME z)
  "String \"02:30:15.123-05:00\""
  (.format DateTimeFormatter/ISO_INSTANT z)
  "String \"2024-03-09T07:30:15.123Z\""
  (.format DateTimeFormatter/BASIC_ISO_DATE z)
  "String \"20240309-0500\""
  (.format DateTimeFormatter/BASIC_ISO_DATE ldt)
  "String \"20240704\""
  (.format DateTimeFormatter/ISO_ORDINAL_DATE ldt)
  "String \"2024-186\""
  (.format DateTimeFormatter/ISO_WEEK_DATE ldt)
  "String \"2024-W27-4\""
  (.format DateTimeFormatter/RFC_1123_DATE_TIME z)
  "String \"Sat, 9 Mar 2024 02:30:15 -0500\""
  (.format DateTimeFormatter/RFC_1123_DATE_TIME odt)
  "String \"Thu, 4 Jul 2024 13:05:09 +0500\""
  (.format DateTimeFormatter/ISO_OFFSET_DATE_TIME ldt)
  "java.time.temporal.UnsupportedTemporalTypeException: Unsupported field: OffsetSeconds"
  (.format DateTimeFormatter/ISO_LOCAL_TIME (LocalDate/of 2020 1 1))
  "java.time.temporal.UnsupportedTemporalTypeException: Unsupported field: HourOfDay"
  (.format DateTimeFormatter/ISO_INSTANT ldt)
  "java.time.temporal.UnsupportedTemporalTypeException: Unsupported field: InstantSeconds"
  (.format DateTimeFormatter/ISO_LOCAL_TIME (LocalTime/of 1 2))
  "String \"01:02:00\""
  (.format DateTimeFormatter/ISO_LOCAL_TIME (LocalTime/of 1 2 3 120000000))
  "String \"01:02:03.12\""
  (DateTimeFormatter/ofPattern "yyyy-MM-dd'T'HH:mm:ss.SSS[ VV]xxx")
  "DateTimeFormatter Value(YearOfEra,4,19,EXCEEDS_PAD)'-'Value(MonthOfYear,2)'-'Value(DayOfMonth,2)'T'Value(HourOfDay,2)':'Value(MinuteOfHour,2)':'Value(SecondOfMinute,2)'.'Fraction(NanoOfSecond,3,3)[' 'ZoneId()]Offset(+HH:MM,'+00:00')"
  (f "yyyy-MM-dd HH:mm:ss" ldt)
  "String \"2024-07-04 13:05:09\""
  (f "dd/MM/yy" ldt)
  "String \"04/07/24\""
  (f "uuuu" ldt)
  "String \"2024\""
  (f "u" ldt)
  "String \"2024\""
  (f "yyy" ldt)
  "String \"2024\""
  (f "yyyyy" ldt)
  "String \"02024\""
  (f "EEE, d MMM yyyy" ldt)
  "String \"Thu, 4 Jul 2024\""
  (f "EEEE, MMMM d, yyyy h:mm a" ldt)
  "String \"Thursday, July 4, 2024 1:05 PM\""
  (f "EEEEE MMMMM" ldt)
  "String \"T J\""
  (f "LLLL LLL L cccc ccc" ldt)
  "String \"July Jul 7 Thursday Thu\""
  (f "D DDD" ldt)
  "String \"186 186\""
  (f "H HH k kk K KK h hh" ldt)
  "String \"13 13 13 13 1 01 1 01\""
  (f "S SS SSS SSSSSS SSSSSSSSS n N A" ldt)
  "String \"9 98 987 987654 987654321 987654321 47109987654321 47109987\"")

(answers
  (f "'it''s' yyyy" ldt)
  "String \"it's 2024\""
  (f "'T'HH" ldt)
  "String \"T13\""
  (f "'' yy" ldt)
  "String \"' 24\""
  (f "Q QQ QQQ QQQQ q" ldt)
  "String \"3 03 Q3 3rd quarter 3\""
  (f "G GGGG GGGGG" ldt)
  "String \"AD Anno Domini A\""
  (f "w W e E c YYYY" ldt)
  "String \"27 1 5 Thu 5 2024\""
  (f "ppH" ldt)
  "String \"13\""
  (f "pppd" ldt)
  "String \"  4\""
  (f "F" ldt)
  "String \"1\""
  (f "B" ldt)
  "String \"in the afternoon\""
  (f "z zzzz VV" z)
  "String \"EST Eastern Standard Time America/New_York\""
  (f "X XX XXX XXXX XXXXX" z)
  "String \"-05 -0500 -05:00 -0500 -05:00\""
  (f "x xx xxx xxxx xxxxx" z)
  "String \"-05 -0500 -05:00 -0500 -05:00\""
  (f "Z ZZZZ ZZZZZ" z)
  "String \"-0500 GMT-05:00 -05:00\""
  (f "O OOOO" z)
  "String \"GMT-5 GMT-05:00\""
  (f "X XXX x xxx O" (ZonedDateTime/of ldt ZoneOffset/UTC))
  "String \"Z Z +00 +00:00 GMT\""
  (f "O OOOO v vvvv" odt)
  "java.time.DateTimeException: Unable to extract ZoneId from temporal 2024-07-04T13:05:09+05:00"
  (f "z zzzz" (.plusMonths z 4))
  "String \"EDT Eastern Daylight Time\""
  (f "z" odt)
  "java.time.DateTimeException: Unable to extract ZoneId from temporal 2024-07-04T13:05:09+05:00"
  (f "yyyy MM z" ldt)
  "java.time.DateTimeException: Unable to extract ZoneId from temporal 2024-07-04T13:05:09.987654321"
  (f "HH" (LocalDate/of 2020 1 1))
  "java.time.temporal.UnsupportedTemporalTypeException: Unsupported field: HourOfDay"
  (f "b" ldt)
  "java.lang.IllegalArgumentException: Unknown pattern letter: b"
  (f "yyyyyyyyyyyyyyyyyyyyyyy" ldt)
  "java.lang.IllegalArgumentException: The minimum width must be from 1 to 19 inclusive but was 23"
  (f "'open" ldt)
  "java.lang.IllegalArgumentException: Pattern ends with an incomplete string literal: 'open"
  (f "[yyyy" ldt)
  "String \"2024\""
  (f "yyyy]" ldt)
  "java.lang.IllegalArgumentException: Pattern invalid as it contains ] without previous ["
  (f "{yyyy" ldt)
  "java.lang.IllegalArgumentException: Pattern includes reserved character: '{'"
  (f "MMMMMM" ldt)
  "java.lang.IllegalArgumentException: Too many pattern letters: M"
  (f "HHH" ldt)
  "java.lang.IllegalArgumentException: Too many pattern letters: H"
  (f "[yyyy][ z]" ldt)
  "String \"2024\""
  (f "g" ldt)
  "String \"60495\""
  (f "yyyy" (LocalDate/of -5 1 1))
  "String \"0006\""
  (f "uuuu" (LocalDate/of -5 1 1))
  "String \"-0005\""
  (f "uuuu" (LocalDate/of 12345 1 1))
  "String \"+12345\""
  (f "uu" (LocalDate/of 1999 1 1))
  "String \"99\""
  (f "yyyy-MM-dd" (LocalDate/of 1999 1 1))
  "String \"1999-01-01\""
  (.format (DateTimeFormatter/ofPattern "EEEE a" Locale/ROOT) ldt)
  "String \"Thu PM\""
  (f "MMM yyyy" (YearMonth/of 2024 2))
  "String \"Feb 2024\""
  (f "MM-dd" (MonthDay/of 2 3))
  "String \"02-03\""
  (f "EEEE" DayOfWeek/MONDAY)
  "String \"Monday\"")

(answers
  (f "MMMM" Month/MAY)
  "String \"May\""
  (f "yyyy" (Year/of 5))
  "String \"0005\""
  (.format (LocalDate/of 2020 1 2) (DateTimeFormatter/ofPattern "d.M.yyyy"))
  "String \"2.1.2020\""
  (.format (LocalTime/of 1 2) (DateTimeFormatter/ofPattern "h:mma"))
  "String \"1:02AM\""
  (.format z (DateTimeFormatter/ofPattern "yyyy-MM-dd'T'HH:mm:ssXXX"))
  "String \"2024-03-09T02:30:15-05:00\""
  (.format (DateTimeFormatter/ofPattern "HH:mm") (Instant/ofEpochSecond 0))
  "java.time.temporal.UnsupportedTemporalTypeException: Unsupported field: HourOfDay"
  (.format (.withZone (DateTimeFormatter/ofPattern "yyyy-MM-dd HH:mm z") ny) (Instant/ofEpochSecond 0))
  "String \"1969-12-31 19:00 EST\""
  (.format (.withZone (DateTimeFormatter/ofPattern "yyyy-MM-dd HH:mm VV") ny) (.withZoneSameInstant z ZoneOffset/UTC))
  "String \"2024-03-09 02:30 America/New_York\""
  (.format (.withZone (DateTimeFormatter/ofPattern "HH:mm") ny) ldt)
  "String \"13:05\"")

;; Parsing, the builder, and the other fields
(answers
  (LocalDate/parse "2020-01-02" DateTimeFormatter/ISO_LOCAL_DATE)
  "LocalDate 2020-01-02"
  (LocalDate/parse "02/01/2020" (p "dd/MM/yyyy"))
  "LocalDate 2020-01-02"
  (LocalDate/parse "2/1/2020" (p "d/M/yyyy"))
  "LocalDate 2020-01-02"
  (LocalDate/parse "Jan 2, 2020" (p "MMM d, yyyy"))
  "LocalDate 2020-01-02"
  (LocalDate/parse "January 2, 2020" (p "MMMM d, yyyy"))
  "LocalDate 2020-01-02"
  (LocalDate/parse "jan 2, 2020" (p "MMM d, yyyy"))
  "java.time.format.DateTimeParseException: Text 'jan 2, 2020' could not be parsed at index 0"
  (LocalDate/parse "Thu 2 Jan 2020" (p "EEE d MMM yyyy"))
  "LocalDate 2020-01-02"
  (LocalDate/parse "Fri 2 Jan 2020" (p "EEE d MMM yyyy"))
  "java.time.format.DateTimeParseException: Text 'Fri 2 Jan 2020' could not be parsed: Conflict found: Field DayOfWeek 4 differs from DayOfWeek 5 derived from 2020-01-02"
  (LocalDate/parse "02/01/20" (p "dd/MM/yy"))
  "LocalDate 2020-01-02"
  (LocalDate/parse "20200102" (p "yyyyMMdd"))
  "LocalDate 2020-01-02"
  (LocalDate/parse "20200102" DateTimeFormatter/BASIC_ISO_DATE)
  "LocalDate 2020-01-02"
  (LocalDate/parse "2020-13-02" (p "yyyy-MM-dd"))
  "java.time.format.DateTimeParseException: Text '2020-13-02' could not be parsed: Invalid value for MonthOfYear (valid values 1 - 12): 13"
  (LocalDate/parse "2020-02-31" (p "yyyy-MM-dd"))
  "LocalDate 2020-02-29"
  (LocalDate/parse "2021-02-29" (p "uuuu-MM-dd"))
  "LocalDate 2021-02-28"
  (LocalDate/parse "2020-02-32" (p "yyyy-MM-dd"))
  "java.time.format.DateTimeParseException: Text '2020-02-32' could not be parsed: Invalid value for DayOfMonth (valid values 1 - 28/31): 32"
  (LocalDate/parse "2020-2-3" (p "yyyy-MM-dd"))
  "java.time.format.DateTimeParseException: Text '2020-2-3' could not be parsed at index 5"
  (LocalDate/parse "2020-02-03 10" (p "yyyy-MM-dd"))
  "java.time.format.DateTimeParseException: Text '2020-02-03 10' could not be parsed, unparsed text found at index 10"
  (LocalDate/parse "2020-045" DateTimeFormatter/ISO_ORDINAL_DATE)
  "LocalDate 2020-02-14"
  (LocalDate/parse "2020-W05-3" DateTimeFormatter/ISO_WEEK_DATE)
  "LocalDate 2020-01-29"
  (LocalDate/parse "2021-02-29" (.withResolverStyle (p "uuuu-MM-dd") ResolverStyle/STRICT))
  "java.time.format.DateTimeParseException: Text '2021-02-29' could not be parsed: Invalid date 'February 29' as '2021' is not a leap year"
  (LocalDate/parse "2021-02-29" (.withResolverStyle (p "uuuu-MM-dd") ResolverStyle/LENIENT))
  "LocalDate 2021-03-01"
  (LocalDateTime/parse "2020-01-02 03:04:05" (p "yyyy-MM-dd HH:mm:ss"))
  "LocalDateTime 2020-01-02T03:04:05"
  (LocalDateTime/parse "2020-01-02 03:04" (p "yyyy-MM-dd HH:mm"))
  "LocalDateTime 2020-01-02T03:04"
  (LocalDateTime/parse "2020-01-02 3:04 PM" (p "yyyy-MM-dd h:mm a"))
  "LocalDateTime 2020-01-02T15:04"
  (LocalDateTime/parse "2020-01-02 12:04 AM" (p "yyyy-MM-dd h:mm a"))
  "LocalDateTime 2020-01-02T00:04"
  (LocalDateTime/parse "2020-01-02 13:04 AM" (p "yyyy-MM-dd h:mm a"))
  "java.time.format.DateTimeParseException: Text '2020-01-02 13:04 AM' could not be parsed: Invalid value for ClockHourOfAmPm (valid values 1 - 12): 13"
  (LocalDateTime/parse "2020-01-02T03:04:05.123" (p "yyyy-MM-dd'T'HH:mm:ss.SSS"))
  "LocalDateTime 2020-01-02T03:04:05.123"
  (LocalDateTime/parse "2020-01-02 24:00" (p "yyyy-MM-dd HH:mm"))
  "LocalDateTime 2020-01-03T00:00"
  (LocalDateTime/parse "2020-01-02" (p "yyyy-MM-dd"))
  "java.time.format.DateTimeParseException: Text '2020-01-02' could not be parsed: Unable to obtain LocalDateTime from TemporalAccessor: {},ISO resolved to 2020-01-02 of type java.time.format.Parsed"
  (LocalDateTime/parse "2020-01-02 03" (p "yyyy-MM-dd[ HH]"))
  "LocalDateTime 2020-01-02T03:00"
  (LocalDate/parse "2020-01-02" (p "yyyy-MM-dd[ HH]"))
  "LocalDate 2020-01-02"
  (LocalDateTime/parse "2020-01-02 0304" (p "yyyy-MM-dd HHmm"))
  "LocalDateTime 2020-01-02T03:04"
  (LocalDateTime/parse "20200102030405678" (p "yyyyMMddHHmmssSSS"))
  "LocalDateTime 2020-01-02T03:04:05.678"
  (LocalTime/parse "03:04" (p "HH:mm"))
  "LocalTime 03:04"
  (LocalTime/parse "3:04 pm" (p "h:mm a"))
  "java.time.format.DateTimeParseException: Text '3:04 pm' could not be parsed at index 5"
  (LocalTime/parse "3:04 PM" (p "h:mm a"))
  "LocalTime 15:04"
  (LocalTime/parse "25:04" (p "HH:mm"))
  "java.time.format.DateTimeParseException: Text '25:04' could not be parsed: Invalid value for HourOfDay (valid values 0 - 23): 25"
  (LocalTime/parse "10:15:30.5" DateTimeFormatter/ISO_LOCAL_TIME)
  "LocalTime 10:15:30.500"
  (ZonedDateTime/parse "2020-01-02 03:04 America/New_York" (p "yyyy-MM-dd HH:mm VV"))
  "ZonedDateTime 2020-01-02T03:04-05:00[America/New_York]"
  (ZonedDateTime/parse "2020-01-02 03:04 +0530" (p "yyyy-MM-dd HH:mm Z"))
  "ZonedDateTime 2020-01-02T03:04+05:30")

(answers
  (ZonedDateTime/parse "2020-01-02 03:04 +05:30" (p "yyyy-MM-dd HH:mm XXX"))
  "ZonedDateTime 2020-01-02T03:04+05:30"
  (ZonedDateTime/parse "2020-01-02 03:04 Z" (p "yyyy-MM-dd HH:mm X"))
  "ZonedDateTime 2020-01-02T03:04Z"
  (ZonedDateTime/parse "2020-01-02 03:04 EST" (p "yyyy-MM-dd HH:mm z"))
  "ZonedDateTime 2020-01-02T03:04-05:00[America/New_York]"
  (ZonedDateTime/parse "Thu, 2 Jan 2020 03:04:05 GMT" DateTimeFormatter/RFC_1123_DATE_TIME)
  "ZonedDateTime 2020-01-02T03:04:05Z"
  (ZonedDateTime/parse "2 Jan 2020 03:04:05 -0500" DateTimeFormatter/RFC_1123_DATE_TIME)
  "ZonedDateTime 2020-01-02T03:04:05-05:00"
  (ZonedDateTime/parse "2020-01-02 03:04" (.withZone (p "yyyy-MM-dd HH:mm") ny))
  "ZonedDateTime 2020-01-02T03:04-05:00[America/New_York]"
  (OffsetDateTime/parse "2020-01-02T03:04:05-0500" (p "yyyy-MM-dd'T'HH:mm:ssZ"))
  "OffsetDateTime 2020-01-02T03:04:05-05:00"
  (OffsetDateTime/parse "Thu, 2 Jan 2020 03:04:05 GMT" DateTimeFormatter/RFC_1123_DATE_TIME)
  "OffsetDateTime 2020-01-02T03:04:05Z"
  (Instant/from (.parse DateTimeFormatter/ISO_INSTANT "2020-01-02T03:04:05Z"))
  "Instant 2020-01-02T03:04:05Z"
  (Instant/from (.parse DateTimeFormatter/ISO_OFFSET_DATE_TIME "2020-01-02T03:04:05-05:00"))
  "Instant 2020-01-02T08:04:05Z"
  (Instant/from (.parse DateTimeFormatter/ISO_ZONED_DATE_TIME "2020-01-02T03:04:05-05:00[America/New_York]"))
  "Instant 2020-01-02T08:04:05Z"
  (Instant/from (.parse (.withZone (p "yyyy-MM-dd HH:mm") ny) "2020-01-02 03:04"))
  "Instant 2020-01-02T08:04:00Z"
  (YearMonth/parse "2020-02" (p "yyyy-MM"))
  "YearMonth 2020-02"
  (YearMonth/parse "2020-02")
  "YearMonth 2020-02"
  (Year/parse "2020" (p "yyyy"))
  "Year 2020"
  (MonthDay/parse "--02-03")
  "MonthDay --02-03"
  (MonthDay/parse "02/03" (p "MM/dd"))
  "MonthDay --02-03"
  (LocalDate/from (.parse (p "yyyy-MM-dd") "2020-01-02"))
  "LocalDate 2020-01-02"
  (.parse (p "yyyy-MM-dd") "2020-01-02")
  "Parsed {},ISO resolved to 2020-01-02"
  (.parse (p "HH:mm") "10:11")
  "Parsed {},ISO resolved to 10:11"
  (.get (.parse (p "MM") "01") ChronoField/MONTH_OF_YEAR)
  "Long 1"
  (.isSupported (.parse (p "MM") "01") ChronoField/YEAR)
  "Boolean false"
  (.get (.parse (p "MM") "01") ChronoField/YEAR)
  "java.time.temporal.UnsupportedTemporalTypeException: Unsupported field: Year"
  (.parse DateTimeFormatter/ISO_DATE_TIME "2020-01-02T03:04:05")
  "Parsed {},ISO resolved to 2020-01-02T03:04:05"
  (.query (.parse (p "yyyy-MM-dd") "2020-01-02") (TemporalQueries/localDate))
  "LocalDate 2020-01-02"
  (.query z (TemporalQueries/zone))
  "ZoneId America/New_York"
  (.query z (TemporalQueries/zoneId))
  "ZoneId America/New_York"
  (.query ldt (TemporalQueries/zone))
  "nil"
  (.query z (TemporalQueries/offset))
  "ZoneOffset -05:00"
  (.query z (TemporalQueries/localTime))
  "LocalTime 02:30:15.123"
  (.query ldt (TemporalQueries/precision))
  "ChronoUnit Nanos"
  (.format (-> (DateTimeFormatterBuilder.) (.appendPattern "yyyy") (.appendLiteral "/") (.appendValue ChronoField/MONTH_OF_YEAR 2) .toFormatter) ldt)
  "String \"2024/07\""
  (.format (-> (DateTimeFormatterBuilder.) (.appendText ChronoField/DAY_OF_WEEK TextStyle/SHORT) (.appendLiteral \space) (.appendFraction ChronoField/NANO_OF_SECOND 0 9 true) .toFormatter) ldt)
  "String \"Thu .987654321\""
  (LocalDate/parse "JAN 2 2020" (-> (DateTimeFormatterBuilder.) .parseCaseInsensitive (.appendPattern "MMM d yyyy") .toFormatter))
  "LocalDate 2020-01-02"
  (LocalDateTime/parse "2020-01-02" (-> (DateTimeFormatterBuilder.) (.appendPattern "yyyy-MM-dd[ HH:mm]") (.parseDefaulting ChronoField/HOUR_OF_DAY 0) .toFormatter))
  "LocalDateTime 2020-01-02T00:00"
  (LocalDate/parse "2020-03" (-> (DateTimeFormatterBuilder.) (.appendPattern "yyyy-MM") (.parseDefaulting ChronoField/DAY_OF_MONTH 1) .toFormatter))
  "LocalDate 2020-03-01"
  (.format (-> (DateTimeFormatterBuilder.) (.append DateTimeFormatter/ISO_LOCAL_DATE) (.appendLiteral " ") (.appendOptional (p "HH")) (.optionalStart) (.appendZoneId) (.optionalEnd) (.padNext 5) (.appendValue ChronoField/DAY_OF_MONTH) .toFormatter) ldt)
  "String \"2024-07-04 13    4\""
  (.format (-> (DateTimeFormatterBuilder.) (.padNext 5 \*) (.appendValue ChronoField/DAY_OF_MONTH) (.appendOffset "+HH:MM" "none") (.appendOffsetId) .toFormatter) z)
  "String \"****9-05:00-05:00\""
  (.format (-> (DateTimeFormatterBuilder.) (.appendValue ChronoField/YEAR 4 10 SignStyle/EXCEEDS_PAD) (.appendText ChronoField/MONTH_OF_YEAR {7 "seven"}) .toFormatter) ldt)
  "String \"2024seven\""
  (.format (-> (DateTimeFormatterBuilder.) (.appendInstant 3) .toFormatter) z)
  "String \"2024-03-09T07:30:15.123Z\"")

(answers
  (LocalDate/parse "99" (-> (DateTimeFormatterBuilder.) (.appendValueReduced ChronoField/YEAR 2 2 1950) (.parseDefaulting ChronoField/DAY_OF_YEAR 1) .toFormatter))
  "LocalDate 1999-01-01"
  (.get ldt IsoFields/QUARTER_OF_YEAR)
  "Long 3"
  (.get ldt IsoFields/WEEK_OF_WEEK_BASED_YEAR)
  "Long 27"
  (.get ldt IsoFields/WEEK_BASED_YEAR)
  "Long 2024"
  (.get ldt IsoFields/DAY_OF_QUARTER)
  "Long 4"
  (.with ldt IsoFields/QUARTER_OF_YEAR 1)
  "LocalDateTime 2024-01-04T13:05:09.987654321"
  (.with ldt IsoFields/WEEK_OF_WEEK_BASED_YEAR 1)
  "LocalDateTime 2024-01-04T13:05:09.987654321"
  (.plus ldt 1 IsoFields/QUARTER_YEARS)
  "LocalDateTime 2024-10-04T13:05:09.987654321"
  (.plus (LocalDate/of 2020 1 1) 1 IsoFields/WEEK_BASED_YEARS)
  "LocalDate 2021-01-06"
  (.between IsoFields/QUARTER_YEARS (LocalDate/of 2020 1 1) (LocalDate/of 2021 2 1))
  "Long 4"
  (WeekFields/of Locale/US)
  "WeekFields WeekFields[SUNDAY,1]"
  (.get ldt (.weekOfYear (WeekFields/of Locale/US)))
  "Long 27"
  (.get ldt (.weekOfWeekBasedYear WeekFields/ISO))
  "Long 27"
  (.get ldt (.weekOfMonth WeekFields/ISO))
  "Long 1"
  (.get ldt (.dayOfWeek (WeekFields/of Locale/US)))
  "Long 5"
  (.get ldt (.weekBasedYear WeekFields/ISO))
  "Long 2024"
  (.getFirstDayOfWeek (WeekFields/of Locale/US))
  "DayOfWeek SUNDAY"
  (.getMinimalDaysInFirstWeek WeekFields/ISO)
  "Long 4"
  (WeekFields/of DayOfWeek/SUNDAY 1)
  "WeekFields WeekFields[SUNDAY,1]"
  (.with ldt (.dayOfWeek (WeekFields/of Locale/US)) 1)
  "LocalDateTime 2024-06-30T13:05:09.987654321"
  (.getLong ldt JulianFields/JULIAN_DAY)
  "Long 2460496"
  (.getLong ldt JulianFields/MODIFIED_JULIAN_DAY)
  "Long 60495"
  (.getLong ldt JulianFields/RATA_DIE)
  "Long 739071"
  (.getDisplayName Month/MAY TextStyle/FULL Locale/US)
  "String \"May\""
  (.getDisplayName DayOfWeek/MONDAY TextStyle/NARROW Locale/US)
  "String \"M\""
  (.toString (.atOffset ldt ZoneOffset/UTC))
  "String \"2024-07-04T13:05:09.987654321Z\""
  (.until (LocalDate/of 2020 1 1) (LocalDate/of 2021 3 5))
  "Period P1Y2M4D"
  (.toEpochSecond ldt ZoneOffset/UTC)
  "Long 1720098309"
  (LocalDateTime/ofEpochSecond 5 6 ZoneOffset/UTC)
  "LocalDateTime 1970-01-01T00:00:05.000000006"
  (.toEpochSecond (LocalDate/of 2020 1 1) LocalTime/NOON ZoneOffset/UTC)
  "Long 1577880000"
  (.toEpochDay (LocalDate/of 2020 1 1))
  "Long 18262"
  (.adjustInto (LocalDate/of 2020 1 1) ldt)
  "LocalDateTime 2020-01-01T13:05:09.987654321"
  (.adjustInto DayOfWeek/MONDAY ldt)
  "LocalDateTime 2024-07-01T13:05:09.987654321"
  (.adjustInto Month/MAY ldt)
  "LocalDateTime 2024-05-04T13:05:09.987654321"
  (.adjustInto (YearMonth/of 2020 2) (LocalDate/of 2021 1 31))
  "LocalDate 2020-02-29"
  (.with ldt DayOfWeek/FRIDAY)
  "LocalDateTime 2024-07-05T13:05:09.987654321"
  (.with ldt Month/MAY)
  "LocalDateTime 2024-05-04T13:05:09.987654321"
  (.with ldt (MonthDay/of 5 6))
  "LocalDateTime 2024-05-06T13:05:09.987654321"
  (.with ldt ChronoField/AMPM_OF_DAY 0)
  "LocalDateTime 2024-07-04T01:05:09.987654321"
  (.with (LocalDate/of 2020 1 1) ChronoField/DAY_OF_WEEK 7)
  "LocalDate 2020-01-05")

(answers
  (.with ldt ChronoField/ERA 0)
  "LocalDateTime -2023-07-04T13:05:09.987654321"
  (.with ldt ChronoField/MILLI_OF_SECOND 5)
  "LocalDateTime 2024-07-04T13:05:09.005"
  (.range (LocalDate/of 2020 2 1) ChronoField/DAY_OF_YEAR)
  "ValueRange 1 - 366"
  (.range ldt ChronoField/YEAR)
  "ValueRange -999999999 - 999999999"
  (.range ChronoField/DAY_OF_MONTH)
  "ValueRange 1 - 28/31"
  (.rangeRefinedBy ChronoField/DAY_OF_MONTH (LocalDate/of 2021 2 1))
  "ValueRange 1 - 28")

;; Long times, and what does not fit a long
(answers
  (.between ChronoUnit/NANOS early late)
  "java.lang.ArithmeticException: long overflow"
  (.between ChronoUnit/MICROS early late)
  "Long 12622780800500000"
  (.between ChronoUnit/NANOS (.atOffset early ZoneOffset/UTC) (.atOffset late ZoneOffset/UTC))
  "java.lang.ArithmeticException: long overflow"
  (.between ChronoUnit/SECONDS Instant/MIN Instant/MAX)
  "Long 63113904031622399"
  (.toEpochMilli Instant/MAX)
  "java.lang.ArithmeticException: long overflow"
  (.toNanos (Duration/between early late))
  "java.lang.ArithmeticException: long overflow"
  (Duration/between LocalDateTime/MIN LocalDateTime/MAX)
  "Duration PT17531639991215H59M59.999999999S"
  (Duration/ofMillis -1)
  "Duration PT-0.001S"
  (Duration/ofMillis -60001)
  "Duration PT-1M-0.001S"
  (Duration/ofMillis -61500)
  "Duration PT-1M-1.5S"
  (Duration/ofMillis 61500)
  "Duration PT1M1.5S"
  (.with ldt IsoFields/DAY_OF_QUARTER 200)
  "java.time.DateTimeException: Invalid value for DayOfQuarter (valid values 1 - 90/92): 200"
  (.with ldt (.weekOfMonth WeekFields/ISO) 99)
  "java.time.DateTimeException: Invalid value for WeekOfMonth[WeekFields[MONDAY,4]] (valid values 0/1 - 4/6): 99"
  (f "zzz zzzz" (ZonedDateTime/parse "1863-01-08T04:39:42+01:00[Europe/Paris]"))
  "String \"CET Central European Standard Time\""
  (f "zzz zzzz" (ZonedDateTime/parse "2024-07-08T04:39:42-07:00[America/Los_Angeles]"))
  "String \"PDT Pacific Daylight Time\""
  (Locale/forLanguageTag "zh-hant-tw")
  "Locale zh_TW_#Hant"
  (.toLanguageTag (Locale/forLanguageTag "zh-hant-tw"))
  "String \"zh-Hant-TW\""
  (Locale/forLanguageTag "en_US")
  "Locale ")

;; The older formats
(answers
  (mapv #(.toPattern ^SimpleDateFormat (DateFormat/getDateInstance % Locale/US)) [DateFormat/FULL DateFormat/LONG DateFormat/MEDIUM DateFormat/SHORT])
  "V [\"EEEE, MMMM d, y\" \"MMMM d, y\" \"MMM d, y\" \"M/d/yy\"]"
  (mapv #(.toPattern ^SimpleDateFormat (DateFormat/getTimeInstance % Locale/US)) [DateFormat/FULL DateFormat/LONG DateFormat/MEDIUM DateFormat/SHORT])
  "V [\"h:mm:ss a zzzz\" \"h:mm:ss a z\" \"h:mm:ss a\" \"h:mm a\"]"
  (.toPattern ^SimpleDateFormat (DateFormat/getDateTimeInstance DateFormat/LONG DateFormat/SHORT Locale/US))
  "String \"MMMM d, y, h:mm a\""
  (DateFormat/getDateInstance 7 Locale/US)
  "java.lang.IllegalArgumentException: Illegal date style 7"
  (instance? DateFormat (DateFormat/getInstance))
  "Boolean true"
  (contains? (ancestors SimpleDateFormat) java.text.Format)
  "Boolean true"
  (.format (doto (DateFormat/getDateInstance DateFormat/LONG Locale/FRANCE) (.setTimeZone (TimeZone/getTimeZone "UTC"))) #inst "2024-07-04T13:05:09Z")
  "String \"4 juillet 2024\""
  (vec (.getMonths (DateFormatSymbols. Locale/US)))
  "V [\"January\" \"February\" \"March\" \"April\" \"May\" \"June\" \"July\" \"August\" \"September\" \"October\" \"November\" \"December\" \"\"]"
  (vec (.getShortWeekdays (DateFormatSymbols/getInstance Locale/US)))
  "V [\"\" \"Sun\" \"Mon\" \"Tue\" \"Wed\" \"Thu\" \"Fri\" \"Sat\"]"
  (into (vec (.getAmPmStrings (DateFormatSymbols. Locale/US))) (.getEras (DateFormatSymbols. Locale/US)))
  "V [\"AM\" \"PM\" \"BC\" \"AD\"]")

(when (pos? @wrong) (throw (ex-info "java.time differs" {:answers @wrong})))
(println "java.time OK")
