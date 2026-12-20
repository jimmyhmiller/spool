;; This test runs unchanged under JVM Clojure as well as the CLI and AOT.
(ns iso-instant
  (:import [java.time DateTimeException Instant LocalDate LocalDateTime OffsetDateTime ZoneOffset]
           [java.time.format DateTimeFormatter DateTimeFormatterBuilder DateTimeParseException]
           [java.time.temporal ChronoField TemporalAccessor TemporalQuery UnsupportedTemporalTypeException]
           [java.util Locale Locale$Category]))

(defn check [expected actual]
  (when-not (= expected actual)
    (throw (ex-info (str "Expected " (pr-str expected) ", got " (pr-str actual)) {}))))

(defmacro throws [type form]
  `(check true (try ~form false (catch ~type e# true))))

(def ^DateTimeFormatter fmt DateTimeFormatter/ISO_INSTANT)
(check DateTimeFormatter (class fmt))
(check true (instance? DateTimeFormatter fmt))
(check true (identical? fmt DateTimeFormatter/ISO_INSTANT))
(check true (identical? fmt (.get (.getField DateTimeFormatter "ISO_INSTANT") nil)))
(check "ParseCaseSensitive(false)Instant()" (str fmt))

(doseq [[i text] [[Instant/EPOCH "1970-01-01T00:00:00Z"]
                  [(Instant/ofEpochMilli -1) "1969-12-31T23:59:59.999Z"]
                  [(Instant/ofEpochSecond 1 12000000) "1970-01-01T00:00:01.012Z"]
                  [(Instant/ofEpochSecond 1 12000) "1970-01-01T00:00:01.000012Z"]
                  [(Instant/ofEpochSecond 1 42) "1970-01-01T00:00:01.000000042Z"]
                  [(Instant/ofEpochSecond -1 -1) "1969-12-31T23:59:58.999999999Z"]
                  [Instant/MIN "-1000000000-01-01T00:00:00Z"]
                  [Instant/MAX "+1000000000-12-31T23:59:59.999999999Z"]]]
  (check text (.format fmt i))
  (check text (str i))
  (check i (Instant/parse text))
  (check i (Instant/from (.parse fmt text)))
  (let [out (StringBuilder. "prefix ")]
    (check nil (.formatTo fmt i out))
    (check (str "prefix " text) (str out))))
(throws DateTimeException (.minusNanos Instant/MIN 1))
(throws DateTimeException (.plusNanos Instant/MAX 1))
(throws NullPointerException (.format fmt nil))
(throws NullPointerException (.formatTo fmt Instant/EPOCH nil))
(throws UnsupportedTemporalTypeException (.format fmt (LocalDate/of 2020 1 1)))

(let [p (.parse fmt "2024-02-29t14:25:30.123456789+05:30")
      q (reify TemporalQuery (queryFrom [_ t] (Instant/from t)))]
  (check true (instance? TemporalAccessor p))
  (check false (.isSupported p ChronoField/OFFSET_SECONDS))
  (check 123456789 (.get p ChronoField/NANO_OF_SECOND))
  (check 123456 (.get p ChronoField/MICRO_OF_SECOND))
  (check 123 (.get p ChronoField/MILLI_OF_SECOND))
  (check "2024-02-29T08:55:30.123456789Z" (.format fmt p))
  (check false (.query p (DateTimeFormatter/parsedLeapSecond)))
  (check true (.query (.parse fmt "2016-12-31T23:59:60Z") (DateTimeFormatter/parsedLeapSecond)))
  (check Instant/EPOCH (.parse fmt "1969-12-31T24:00:00Z" q))
  (check Instant/EPOCH (.parse fmt "1970-01-01T00:00:01+00:00:01" q)))
(doseq [s ["2026-02-29T00:00:00Z" "1900-02-29T00:00:00Z" "-0000-01-01T00:00:00Z"
           "2020-01-01T00:00:00+01" "2020-01-01T00:00:00+0100" "2020-01-01T00:00:00+18:01"
           "2020-01-01T24:00:00.1Z" "2020-01-01T00:00:00.1234567890Z" "2020-01-01T00:00:00Z!"]]
  (throws DateTimeParseException (.parse fmt s))
  (throws DateTimeParseException (Instant/parse s)))

;; TemporalAccessor can carry only seconds, and an invalid fraction must
;; fail instead of being normalized to a different second.
(defn epoch-accessor [nanos]
  (reify TemporalAccessor
    (isSupported [_ f] (or (= f ChronoField/INSTANT_SECONDS) (some? nanos)))
    (getLong [_ f] (if (= f ChronoField/INSTANT_SECONDS) 0 nanos))))
(check "1970-01-01T00:00:00Z" (.format fmt (epoch-accessor nil)))
(check "1970-01-01T00:00:00.000000007Z" (.format fmt (epoch-accessor 7)))
(throws DateTimeException (.format fmt (epoch-accessor 1000000000)))

;; Exercise the exact builder call and the conversion used by cljs.instant.
(def builder (DateTimeFormatterBuilder.))
(check true (identical? builder (.appendInstant builder 9)))
(def utc (.toFormatter builder (Locale/getDefault Locale$Category/FORMAT)))
(check "1970-01-01T00:00:00.000000000Z" (.format utc Instant/EPOCH))
(check "1969-12-31T23:59:59.999000000Z" (.format utc (Instant/ofEpochMilli -1)))
(check Instant/EPOCH (Instant/from (.parse utc "1970-01-01T00:00:00.000000000Z")))
(throws DateTimeParseException (.parse utc "1970-01-01T00:00:00.000Z"))
(throws DateTimeParseException (.parse utc "1970-01-01t00:00:00.000000000z"))
(.appendInstant builder 0)
(check "1970-01-01T00:00:00.000000000Z1970-01-01T00:00:00Z" (.format (.toFormatter builder) Instant/EPOCH))
(check "1970-01-01T00:00:00.000000000Z" (.format utc Instant/EPOCH))
(let [i (Instant/ofEpochSecond 0 123400000)]
  (check "1970-01-01T00:00:00.123400Z" (.format (.toFormatter (.appendInstant (DateTimeFormatterBuilder.))) i))
  (doseq [[width fraction] [[-1 ".1234"] [0 ""] [1 ".1"] [2 ".12"] [6 ".123400"] [9 ".123400000"]]]
    (let [f (.toFormatter (.appendInstant (DateTimeFormatterBuilder.) (int width)))]
      (check (str "1970-01-01T00:00:00" fraction "Z") (.format f i)))))
(throws IllegalArgumentException (.appendInstant builder -2))
(throws IllegalArgumentException (.appendInstant builder 10))
(throws NullPointerException (.toFormatter builder nil))

(let [zone (ZoneOffset/ofHoursMinutes 5 30)
      stamp (OffsetDateTime/of 2024 2 29 14 25 30 123456789 zone)
      local (.toLocalDateTime stamp)
      instant (Instant/from stamp)]
  (check "2024-02-29T08:55:30.123456789Z" (.format fmt stamp))
  (check "2024-02-29T08:55:30.123456789Z" (str instant))
  (check instant (.toInstant stamp))
  (check instant (.toInstant local zone))
  (check local (LocalDateTime/ofEpochSecond (.getEpochSecond instant) (.getNano instant) zone))
  (check stamp (.atOffset local zone)))
(check "1970-01-01T00:00:00.000000001Z"
       (.format fmt (OffsetDateTime/of 1969 12 31 13 15 0 1 (ZoneOffset/ofHoursMinutes -10 -45))))
(check "1970-01-01T00:30:00Z" (.format fmt (OffsetDateTime/of 1970 1 1 0 0 0 0 (ZoneOffset/ofHoursMinutes 0 -30))))
(check "1969-12-31T23:59:59Z" (.format fmt (OffsetDateTime/of 1970 1 1 0 0 0 0 (ZoneOffset/of "+00:00:01"))))
(throws DateTimeException (ZoneOffset/ofHoursMinutes 1 -30))
(throws DateTimeException (ZoneOffset/ofHoursMinutes -18 -1))
(throws DateTimeException (OffsetDateTime/of 2023 2 29 0 0 0 0 ZoneOffset/UTC))

(let [original (Locale/getDefault Locale$Category/FORMAT)
      display (Locale/getDefault Locale$Category/DISPLAY)]
  (try
    (Locale/setDefault Locale$Category/FORMAT Locale/FRANCE)
    (check Locale/FRANCE (.getLocale (.toFormatter builder)))
    (check display (Locale/getDefault Locale$Category/DISPLAY))
    (check Locale/ROOT (.getLocale (.withLocale fmt Locale/ROOT)))
    (check "1970-01-01T00:00:00Z" (.format (.withLocale fmt Locale/FRANCE) Instant/EPOCH))
    (finally (Locale/setDefault Locale$Category/FORMAT original))))
(println "ISO instant OK")
