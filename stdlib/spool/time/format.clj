(ns spool.time.format
  "DateTimeFormatter and DateTimeFormatterBuilder. A formatter is a sequence of parts, each
  with what it shows itself as, a function that prints and one that parses."
  (:require [clojure.string :as str]
            [spool.host :as host]
            [spool.time.base]
            [spool.time.enums :as e]
            [spool.time.fields :as fields]
            [spool.time.impl :as impl]
            [spool.time.instant :as instant]
            [spool.time.local :as l]
            [spool.time.styles]
            [spool.time.util :as u]
            [spool.time.zone :as zone])
  (:import (java.time DateTimeException LocalDate LocalTime Period ZoneId ZoneOffset)
           (java.time.format FormatStyle ResolverStyle SignStyle TextStyle)
           (java.time.temporal ChronoField IsoFields JulianFields TemporalAccessor TemporalField TemporalQueries TemporalQuery)
           (java.util Locale Locale$Category)))

(defn- fail [message] (throw (DateTimeException. message)))
(defn- illegal [& message] (throw (IllegalArgumentException. ^String (apply str message))))
(defn- given [what x] (when (nil? x) (throw (NullPointerException. what))) x)
(defn- repeated [n c] (apply str (repeat n c)))

;; -- parts -------------------------------------------------------------------------------------
;; :print takes a context {:temporal :locale :zone :optional} and a StringBuilder. It answers
;; false if the temporal lacks what an optional section needs.
;; :parse takes a context {:fields :zone :strict :case :locale}, the text and a place in it. It
;; answers [context place], or the place where the text does not match.

(defn- part [shown print parse] {:shown shown :print print :parse parse})
(defn- value-in [c f]
  (when-not (and (:optional c) (not (.isSupported ^TemporalAccessor (:temporal c) f)))
    (.getLong ^TemporalAccessor (:temporal c) f)))
(defn- parsed
  "The context with a value for a field, that was at a place and ends at another."
  [c f v at end]
  (let [old (get-in c [:fields f])] (if (and old (not= old v)) at [(assoc-in c [:fields f] v) end])))
(defn- same-text? [c ^String text at ^String s] (.regionMatches text (not (:case c)) (int at) s 0 (count s)))
(defn- same-char? [c a b]
  (or (= a b) (and (not (:case c)) (or (= (Character/toUpperCase (char a)) (Character/toUpperCase (char b)))
                                       (= (Character/toLowerCase (char a)) (Character/toLowerCase (char b)))))))
(defn- digit [^String text i] (let [d (Character/digit (.charAt text i) 10)] (when (<= 0 d) d)))

(defn- literal [s]
  (let [s (str s) shown (cond (= s "'") "''" :else (str "'" (str/replace s "'" "''") "'"))]
    (part shown (fn [_ ^StringBuilder b] (.append b s) true)
          (fn [c text at] (if (and (<= (+ at (count s)) (count text)) (same-text? c text at s)) [c (+ at (count s))] at)))))

(defn- setting [shown k v] (part shown (constantly true) (fn [c _ at] [(assoc c k v) at])))

;; Numbers. FOLLOWED is how many digits belong to the numbers of fixed width that come next
;; without anything between, or -1 if this number itself has a fixed width.
(declare number-part)
(defn- fixed-width? [{:keys [low high style followed reduced]} c]
  (and (or (:strict c) (not reduced))
       (or (= -1 followed) (and (pos? followed) (= low high) (= SignStyle/NOT_NEGATIVE style)))))

(defn- print-number [{:keys [field low high style]} value ^StringBuilder b]
  (let [digits (if (= value Long/MIN_VALUE) "9223372036854775808" (str (abs value)))]
    (when (> (count digits) high)
      (fail (str "Field " field " cannot be printed as the value " value " exceeds the maximum print width of " high)))
    (cond (neg? value) (cond (#{SignStyle/NORMAL SignStyle/EXCEEDS_PAD SignStyle/ALWAYS} style) (.append b "-")
                             (= style SignStyle/NOT_NEGATIVE)
                             (fail (str "Field " field " cannot be printed as the value " value " cannot be negative according to the SignStyle")))
          (or (= style SignStyle/ALWAYS) (and (= style SignStyle/EXCEEDS_PAD) (< low 19) (> (count digits) low))) (.append b "+"))
    (.append b (repeated (- low (count digits)) \0))
    (.append b digits)
    true))

(defn- parse-number
  "Reads a number, and gives KEEP the value, where it begins and where it ends."
  [{:keys [low high style followed] :as n} c ^String text at keep]
  (let [size (count text) strict (:strict c) fixed (fixed-width? n c)
        sign (when (< at size) (#{\+ \-} (.charAt text at)))
        refused (cond (= at size) true
                      sign (not (condp = style
                                  SignStyle/NORMAL (or (= sign \-) (not strict))
                                  SignStyle/ALWAYS true SignStyle/EXCEEDS_PAD true
                                  (and (not strict) (not= low high))))
                      :else (and strict (= style SignStyle/ALWAYS)))]
    (if refused at
        (let [start (if sign (inc at) at)
              least (if (or strict fixed) low 1) most (+ (if (or strict fixed) high 9) (max followed 0))
              run (loop [i start] (if (and (< i size) (< (- i start) most) (digit text i)) (recur (inc i)) i))
              end (if (pos? followed) (min run (+ start (max least (- run start followed)))) run)
              length (- end start)]
          (if (< length least) start
              (let [value (reduce (fn [v i] (+' (*' 10 v) (digit text i))) 0 (range start end))]
                (cond (> value Long/MAX_VALUE) (keep c (quot value 10) start (dec end))
                      (and (= sign \-) (zero? value) strict) at
                      (and strict (= style SignStyle/EXCEEDS_PAD) (= sign \+) (<= length low)) at
                      (and strict (= style SignStyle/EXCEEDS_PAD) (nil? sign) (> length low)) start
                      :else (keep c (if (= sign \-) (- value) value) start end))))))))

(defn- power [n] (reduce * (repeat n 10)))
(defn- number-shown [{:keys [field low high style base fraction]}]
  (cond fraction (str "Fraction(" field "," low "," high (when (= fraction :point) ",DecimalPoint") ")")
        base (str "ReducedValue(" field "," low "," high "," base ")")
        (and (= low 1) (= high 19) (= style SignStyle/NORMAL)) (str "Value(" field ")")
        (and (= low high) (= style SignStyle/NOT_NEGATIVE)) (str "Value(" field "," low ")")
        :else (str "Value(" field "," low "," high "," style ")")))

(defn- fraction-digits
  "The value of a field as nine digits after the point: it is a part of its range."
  [f v]
  (let [r (.range ^TemporalField f)]
    (when-not (.isValidValue r (long v)) (fail (str "Invalid value for " f " (valid values " r "): " v)))
    (let [low (.getMinimum r) span (inc (- (.getMaximum r) low))] (u/pad-left (str (quot (* (bigint (- v low)) 1000000000) span)) 9))))
(defn- fraction-value [f digits]
  (let [r (.range ^TemporalField f) low (.getMinimum r) span (inc (- (.getMaximum r) low))]
    (long (+ low (quot (* (bigint (if (= digits "") 0 (parse-long digits))) span) (power (count digits)))))))
(defn- print-fraction [{:keys [field low high fraction]} c ^StringBuilder b]
  (if-let [v (value-in c field)]
    (let [digits (fraction-digits field v) shortest (count (str/replace digits #"0+$" ""))
          n (min (max shortest low) high) digits (str digits (repeated (- n 9) \0))]
      (when (pos? n) (when (= fraction :point) (.append b ".")) (.append b (subs digits 0 n)))
      true)
    false))
(defn- parse-fraction [{:keys [field low high fraction] :as n} c ^String text at]
  (let [size (count text) exact (or (:strict c) (fixed-width? n c)) least (if exact low 0) most (if exact high 9)
        point (= fraction :point)]
    (if (or (= at size) (and point (not= \. (.charAt text at)))) (if (pos? least) at [c at])
        (let [start (if point (inc at) at)
              end (loop [i start] (if (and (< i size) (< (- i start) most) (digit text i)) (recur (inc i)) i))]
          (if (or (< (- end start) least) (and (= end start) (pos? most) (< start size))) start
              (parsed c field (fraction-value field (subs text start end)) start end))))))

(defn- base-year [base] (if (integer? base) base (.getYear ^LocalDate base)))
(defn- number-part [{:keys [field low high base fraction] :as n}]
  (let [n (merge {:followed 0} n)]
    (assoc (cond
             fraction (part (number-shown n) (fn [c b] (print-fraction n c b)) (fn [c text at] (parse-fraction n c text at)))
             base (let [base (base-year base) range-size (power low)]
                    (part (number-shown n)
                          (fn [c b] (if-let [v (value-in c field)]
                                      (print-number n (rem (abs v) (if (and (<= base v) (< v (+ base range-size))) range-size (power high))) b) false))
                          (fn [c text at]
                            (parse-number n c text at
                              (fn [c v at end]
                                (let [v (if (and (= low (- end at)) (<= 0 v))
                                          (let [last-part (rem base range-size) v (if (pos? base) (+ (- base last-part) v) (- (- base last-part) v))]
                                            (if (< v base) (+ v range-size) v))
                                          v)]
                                  (parsed c field v at end)))))))
             :else (part (number-shown n) (fn [c b] (if-let [v (value-in c field)] (print-number n v b) false))
                         (fn [c text at] (parse-number n c text at (fn [c v at end] (parsed c field v at end))))))
           :number n)))

;; Text

(def ^:private quarter IsoFields/QUARTER_OF_YEAR)
(defn- text-letter [f alone]
  (condp = f
    ChronoField/MONTH_OF_YEAR (if alone "L" "M") ChronoField/DAY_OF_WEEK (if alone "c" "E")
    ChronoField/AMPM_OF_DAY "a" ChronoField/ERA "G" quarter (if alone "q" "Q") nil))
(defn- text-day [f v]
  (condp = f
    ChronoField/MONTH_OF_YEAR (when (<= 1 v 12) (impl/days-from-civil 2018 v 1)) ChronoField/DAY_OF_WEEK (when (<= 1 v 7) (+ 17531 v))
    ChronoField/AMPM_OF_DAY (when (<= 0 v 1) (* 1/2 v)) ChronoField/ERA (when (<= 0 v 1) (if (= v 0) -1000000 0))
    quarter (when (<= 1 v 4) (impl/days-from-civil 2018 (- (* 3 v) 2) 1))))
(defn- field-text
  "The text of a value of a field, or nil if it has none."
  [f v style locale]
  (let [[size alone] (e/style-kind style)]
    (when-let [letter (text-letter f alone)]
      (when-let [day (text-day f v)]
        (e/localized (repeated (cond (= letter "a") (case size :narrow 5 1) (= size :full) 4 (= size :narrow) 5 (#{"G"} letter) 1 :else 3) letter)
                     (* 86400000 day) locale)))))
(defn- text-values [f] (condp = f ChronoField/MONTH_OF_YEAR (range 1 13) ChronoField/DAY_OF_WEEK (range 1 8) quarter (range 1 5) [0 1]))
(def ^:private all-styles [TextStyle/FULL TextStyle/SHORT TextStyle/FULL_STANDALONE TextStyle/SHORT_STANDALONE])

(defn- longest-match [c text at pairs]
  (first (sort-by #(- (count (first %))) (filter (fn [[s]] (and (seq s) (same-text? c text at s))) pairs))))

(defn- text-part [f style given-texts]
  (let [plain (number-part {:field f :low 1 :high 19 :style SignStyle/NORMAL})
        text-of (fn [v c] (if given-texts (get given-texts v) (field-text f v style (:locale c))))]
    (part (if (= style TextStyle/FULL) (str "Text(" f ")") (str "Text(" f "," style ")"))
          (fn [c ^StringBuilder b]
            (if-let [v (value-in c f)] (if-let [s (text-of v c)] (do (.append b ^String s) true) ((:print plain) c b)) false))
          (fn [c text at]
            (cond (> at (count text)) at
                  (or given-texts (text-letter f false))
                  (let [pairs (cond given-texts (map (fn [[v s]] [s v]) given-texts)
                                    (:strict c) (for [v (text-values f)] [(text-of v c) v])
                                    :else (for [style all-styles v (text-values f)] [(field-text f v style (:locale c)) v]))]
                    ;; Two values with one narrow name can't be told apart.
                    (if-let [[s v] (longest-match c text at (if (= :narrow (first (e/style-kind style))) (remove #(< 1 (count (filter (fn [p] (= (first p) (first %))) pairs))) pairs) pairs))]
                      (parsed c f v at (+ at (count s)))
                      (if (:strict c) at ((:parse plain) c text at))))
                  :else ((:parse plain) c text at))))))

(defn- day-period-part [style]
  (let [size (first (e/style-kind style)) refuse #(throw (UnsupportedOperationException. "Spool prints periods of the day but does not parse them. Use the pattern letter a."))]
    (part (str "DayPeriod(" style ")")
          (fn [c ^StringBuilder b]
            (if-let [hour (value-in c ChronoField/HOUR_OF_DAY)]
              (let [minute (if (.isSupported ^TemporalAccessor (:temporal c) ChronoField/MINUTE_OF_HOUR) (.getLong ^TemporalAccessor (:temporal c) ChronoField/MINUTE_OF_HOUR) 0)]
                (.append b ^String (e/localized (repeated (case size :full 4 :short 1 :narrow 5) \B) (* 60000 (+ minute (* 60 hour))) (:locale c))) true)
              false))
          (fn [_ _ _] (refuse)))))

;; Offsets and zones

(def ^:private offset-patterns
  ["+HH" "+HHmm" "+HH:mm" "+HHMM" "+HH:MM" "+HHMMss" "+HH:MM:ss" "+HHMMSS" "+HH:MM:SS" "+HHmmss" "+HH:mm:ss"
   "+H" "+Hmm" "+H:mm" "+HMM" "+H:MM" "+HMMss" "+H:MM:ss" "+HMMSS" "+H:MM:SS" "+Hmmss" "+H:mm:ss"])
(defn- offset-regex [type padded lenient]
  (let [h (if padded "([+-])(\\d\\d)" "([+-])(\\d\\d?)") d "(\\d\\d)" n "()"]
    (if lenient (re-pattern (str "([+-])(\\d\\d?)(?::?" d "(?::?" d ")?)?"))
        (re-pattern (case (int type)
                      0 (str h n n) 1 (str h d "?" n) 2 (str h "(?::" d ")?" n) 3 (str h d n) 4 (str h ":" d n) 5 (str h d d "?") 6 (str h ":" d "(?::" d ")?")
                      7 (str h d d) 8 (str h ":" d ":" d) 9 (str h "(?:" d d "?)?") 10 (str h "(?::" d "(?::" d ")?)?"))))))
(defn- match-at [re ^String text at]
  (let [m (re-matcher re text)] (.region m (int at) (count text)) (when (.lookingAt m) (vec (cons (.end m) (map #(.group m (int %)) (range 1 (inc (.groupCount m)))))))))
(defn- offset-seconds-of [sign h m s]
  (let [n #(if (str/blank? %) 0 (parse-long %)) h (n h) m (n m) s (n s)]
    (when (or (> h 23) (> m 59) (> s 59)) (fail "Value out of range: Hour[0-23], Minute[0-59], Second[0-59]"))
    (* (if (= sign "-") -1 1) (+ (* 3600 h) (* 60 m) s))))
(defn- offset-text [type padded none total]
  (let [t (abs total) h (quot t 3600) m (rem (quot t 60) 60) s (rem t 60) colon (if (and (pos? type) (even? type)) ":" "")
        minutes (or (<= 3 type 8) (and (<= 9 type) (or (pos? s) (pos? m))) (and (<= 1 type) (pos? m)))
        seconds (and minutes (or (<= 7 type 8) (and (<= 5 type) (pos? s))))]
    (if (and (zero? h) (or (not minutes) (zero? m)) (or (not seconds) (zero? s))) none
        (str (if (neg? total) "-" "+") (if padded (u/pad2 h) h) (when minutes (str colon (u/pad2 m))) (when seconds (str colon (u/pad2 s)))))))
(defn- offset-part [pattern none]
  (let [i (.indexOf ^java.util.List offset-patterns pattern) _ (when (neg? i) (illegal "Invalid zone offset pattern: " pattern))
        type (rem i 11) padded (< i 11) strict (offset-regex type padded false) lenient (offset-regex type padded true)]
    (part (str "Offset(" pattern ",'" (str/replace none "'" "''") "')")
          (fn [c ^StringBuilder b] (if-let [v (value-in c ChronoField/OFFSET_SECONDS)] (do (.append b ^String (offset-text type padded none v)) true) false))
          (fn [c text at]
            (cond (and (= at (count text)) (seq none)) at
                  (and (seq none) (same-text? c text at none)) (parsed c ChronoField/OFFSET_SECONDS 0 at (+ at (count none)))
                  :else (if-let [[end sign h m s] (match-at (if (:strict c) strict lenient) text at)]
                          (parsed c ChronoField/OFFSET_SECONDS (offset-seconds-of sign h m s) at end)
                          (if (= none "") (parsed c ChronoField/OFFSET_SECONDS 0 at at) at)))))))

(defn- localized-offset-part [style]
  (let [full (= style TextStyle/FULL)]
    (when-not (or full (= style TextStyle/SHORT)) (illegal "Style must be either full or short"))
    (part (str "LocalizedOffset(" style ")")
          (fn [c ^StringBuilder b]
            (if-let [v (value-in c ChronoField/OFFSET_SECONDS)] (do (.append b "GMT") (.append b ^String (offset-text 10 full "" v))
                                                                    (when (and full (zero? (rem v 3600)) (not (zero? v))) (.append b ":00")) true) false))
          (fn [c text at]
            (if-not (same-text? c text at "GMT") at
                    (let [start (+ at 3)]
                      (if-let [[end sign h m s] (match-at (if full #"([+-])(\d\d):(\d\d)(?::(\d\d))?" #"([+-])(\d\d?)(?::(\d\d)(?::(\d\d))?)?") text start)]
                        (parsed c ChronoField/OFFSET_SECONDS (offset-seconds-of sign h m s) at end)
                        (parsed c ChronoField/OFFSET_SECONDS 0 at start))))))))

(defn- zone-of [c what]
  (or (:zone c) (.query ^TemporalAccessor (:temporal c) (TemporalQueries/zoneId))
      (when-not (:optional c) (fail (str "Unable to extract " what " from temporal " (:temporal c))))))
(defn- set-zone [c z at end] (if (and (:zone c) (not= z (:zone c))) at [(assoc c :zone z) end]))

(defn- region-at
  "[zone end] of the longest name of a zone that is in the text here."
  [c text at]
  (when-let [[end] (match-at #"[A-Za-z][A-Za-z0-9~/._+-]+" text at)]
    (loop [end end]
      (when (< (inc at) end)
        (let [id (subs text at end)]
          (if-let [z (zone/region-named (if (:case c) id (zone/exact-id id)))] [z end] (recur (dec end))))))))
(defn- parse-zone [c ^String text at]
  (let [size (count text) by-offset
        (fn [prefix start none]
          (if-let [[end sign h m s] (and (< start size) (match-at (if (:strict c) #"([+-])(\d\d):(\d\d)(?::(\d\d))?" #"([+-])(\d\d?)(?::?(\d\d)(?::?(\d\d))?)?") text start))]
            (let [z (ZoneOffset/ofTotalSeconds (int (offset-seconds-of sign h m s)))] (set-zone c (if (= prefix "") z (ZoneId/ofOffset prefix z)) at end))
            none))]
    (cond (<= size at) at
          (#{\+ \-} (.charAt text at)) (by-offset "" at at)
          :else
          (let [[z end] (region-at c text at) prefix (first (filter #(same-text? c text at %) ["UTC" "GMT" "UT"]))]
            (cond (and prefix (or (nil? z) (<= (- end at) (inc (count prefix))))) (let [start (+ at (count prefix))] (by-offset prefix start (set-zone c (ZoneId/of prefix) at start)))
                  z (set-zone c z at end)
                  (same-char? c (.charAt text at) \Z) (set-zone c ZoneOffset/UTC at (inc at))
                  :else at)))))

(defn- zone-id-part [shown find]
  (part shown (fn [c ^StringBuilder b] (if-let [z (find c)] (do (.append b (str z)) true) false)) parse-zone))

;; The zones whose names a text can have. A name that several zones share means the first.
(def ^:private named-zones
  ["America/New_York" "America/Chicago" "America/Denver" "America/Los_Angeles" "America/Phoenix" "America/Anchorage" "Pacific/Honolulu" "America/Halifax" "America/St_Johns"
   "America/Sao_Paulo" "America/Argentina/Buenos_Aires" "America/Bogota" "America/Lima" "America/Santiago" "America/Mexico_City" "Europe/London" "Europe/Dublin" "Europe/Paris"
   "Europe/Bucharest" "Europe/Lisbon" "Europe/Moscow" "Europe/Istanbul" "Africa/Johannesburg" "Africa/Lagos" "Africa/Nairobi" "Asia/Jerusalem" "Asia/Dubai" "Asia/Karachi"
   "Asia/Kolkata" "Asia/Dhaka" "Asia/Bangkok" "Asia/Jakarta" "Asia/Shanghai" "Asia/Hong_Kong" "Asia/Singapore" "Asia/Manila" "Asia/Tokyo" "Asia/Seoul" "Australia/Perth"
   "Australia/Adelaide" "Australia/Darwin" "Australia/Brisbane" "Australia/Sydney" "Pacific/Auckland"])
(def ^:private abbreviations
  {"CET" "Europe/Paris" "CEST" "Europe/Paris" "EET" "Europe/Bucharest" "EEST" "Europe/Bucharest" "WET" "Europe/Lisbon" "WEST" "Europe/Lisbon" "BST" "Europe/London"
   "MSK" "Europe/Moscow" "IST" "Asia/Kolkata" "PKT" "Asia/Karachi" "JST" "Asia/Tokyo" "KST" "Asia/Seoul" "HKT" "Asia/Hong_Kong" "SGT" "Asia/Singapore" "ICT" "Asia/Bangkok"
   "WIB" "Asia/Jakarta" "GST" "Asia/Dubai" "AWST" "Australia/Perth" "AEST" "Australia/Sydney" "AEDT" "Australia/Sydney" "ACST" "Australia/Adelaide" "ACDT" "Australia/Adelaide"
   "NZST" "Pacific/Auckland" "NZDT" "Pacific/Auckland" "SAST" "Africa/Johannesburg" "WAT" "Africa/Lagos" "EAT" "Africa/Nairobi" "BRT" "America/Sao_Paulo" "ART" "America/Argentina/Buenos_Aires"})
(def ^:private zone-names (atom {}))
(defn- names-of-zones [full generic locale]
  (let [key [full generic (str locale)]]
    (or (get @zone-names key)
        (let [times (if generic [nil] [1704067200 1719792000])
              pairs (concat (for [id named-zones t times :let [s (zone/zone-name (ZoneId/of id) full t locale)] :when (not (re-find #"^GMT|\d" s))] [s id])
                            (when-not (or full generic) (remove (fn [[s]] (= s "GMT")) abbreviations)))
              names (vec (reduce (fn [m [s id]] (if (contains? m s) m (assoc m s id))) {} pairs))]
          (swap! zone-names assoc key names) names))))
(defn- daylight-known [c]
  (let [t ^TemporalAccessor (:temporal c)]
    (cond (.isSupported t ChronoField/INSTANT_SECONDS) (.getLong t ChronoField/INSTANT_SECONDS)
          (and (.isSupported t ChronoField/EPOCH_DAY) (.isSupported t ChronoField/NANO_OF_DAY))
          (.toEpochSecond (zone/zoned (zone/local-date-time-in t) (zone-of c "ZoneId") nil)))))
(defn- zone-text-part [style generic]
  (let [full (= style TextStyle/FULL)]
    (part (str "ZoneText(" style ")")
          (fn [c ^StringBuilder b]
            (if-let [z (zone-of c "ZoneId")] (do (.append b ^String (zone/zone-name z full (when-not generic (daylight-known c)) (:locale c))) true) false))
          (fn [c text at]
            (let [[s id] (longest-match c text at (names-of-zones full generic (:locale c))) [z end] (region-at c text at)]
              (if (and s (or (nil? z) (<= end (+ at (count s))))) (set-zone c (ZoneId/of id) at (+ at (count s))) (parse-zone c text at)))))))

(defn- instant-part [digits]
  (part "Instant()"
        (fn [c ^StringBuilder b]
          (if-let [seconds (value-in c ChronoField/INSTANT_SECONDS)]
            (let [t ^TemporalAccessor (:temporal c)
                  nano (if (.isSupported t ChronoField/NANO_OF_SECOND) (e/check-valid "NANO_OF_SECOND" (.getLong t ChronoField/NANO_OF_SECOND)) 0)]
              (.append b ^String (instant/format-epoch seconds nano digits)) true)
            false))
        (fn [c text at]
          (let [found (try (instant/scan-instant text at digits (not (:case c)))
                           (catch java.time.format.DateTimeParseException e (if (pos? (.getErrorIndex e)) (.getErrorIndex e) (if (ex-cause e) (throw e) at))))]
            (if (integer? found) found
                (let [[seconds nano leap end] found c (parsed c ChronoField/INSTANT_SECONDS seconds at end)]
                  (if (integer? c) c
                      (let [c (parsed (first c) ChronoField/NANO_OF_SECOND nano at end)] (if (integer? c) c [(cond-> (first c) leap (assoc :leap true)) end])))))))))

;; Sections and padding

(defn- section [parts optional]
  (let [prints (mapv :print parts) parses (mapv :parse parts) shown (str/join (map :shown parts))]
    (part (if optional (str "[" shown "]") (str "(" shown ")"))
          (fn [c ^StringBuilder b]
            (let [start (.length b) c (if optional (assoc c :optional true) c)]
              (or (every? #(% c b) prints)
                  (do (.setLength b start) true))))
          (fn [c text at]
            (loop [now c place at left (seq parses)]
              (if-not left [now place]
                      (let [r ((first left) now text place)]
                        (cond (vector? r) (recur (first r) (second r) (next left))
                              optional [c at]
                              :else r))))))))
(defn- pad-part [inner width ch]
  (part (str "Pad(" (:shown inner) "," width (if (= ch \space) ")" (str ",'" ch "')")))
        (fn [c ^StringBuilder b]
          (let [own (StringBuilder.)]
            (if ((:print inner) c own)
              (let [n (.length own)]
                (when (> n width) (fail (str "Cannot print as output of " n " characters exceeds pad width of " width)))
                (.append b ^String (repeated (- width n) ch)) (.append b (str own)) true)
              false)))
        (fn [c text at]
          (let [size (count text) strict (:strict c) end (+ at width)]
            (cond (<= size at) at
                  (and strict (> end size)) at
                  :else (let [end (min end size) start (loop [i at] (if (and (< i end) (same-char? c (nth text i) ch)) (recur (inc i)) i))
                              r ((:parse inner) c (subs text 0 end) start)]
                          (if (and (vector? r) (not= (second r) end) strict) start r)))))))

(defn- default-part [f v] (part (str "DefaultValue(" f "," v ")") (constantly true) (fn [c _ at] [(if (get-in c [:fields f]) c (assoc-in c [:fields f] v)) at])))

(defn- week-part [letter n]
  (let [make (fn [c]
               (let [w (fields/weeks-of-locale (:locale c)) low (if (= n 2) 2 1)]
                 (number-part
                   (case letter
                     \Y (if (= n 2) {:field (.weekBasedYear w) :low 2 :high 2 :style SignStyle/NOT_NEGATIVE :base (l/local-date 10957) :reduced true}
                            {:field (.weekBasedYear w) :low n :high 19 :style (if (< n 4) SignStyle/NORMAL SignStyle/EXCEEDS_PAD) :followed -1})
                     (\e \c) {:field (.dayOfWeek w) :low low :high 2 :style SignStyle/NOT_NEGATIVE}
                     \w {:field (.weekOfWeekBasedYear w) :low low :high 2 :style SignStyle/NOT_NEGATIVE}
                     \W {:field (.weekOfMonth w) :low low :high 2 :style SignStyle/NOT_NEGATIVE}))))]
    (part (str "Localized("
               (case letter \Y (cond (= n 1) "WeekBasedYear" (= n 2) "ReducedValue(WeekBasedYear,2,2,2000-01-01)" :else (str "WeekBasedYear," n ",19," (if (< n 4) "NORMAL" "EXCEEDS_PAD")))
                     (\e \c) (str "DayOfWeek," n) \w (str "WeekOfWeekBasedYear," n) \W (str "WeekOfMonth," n)) ")")
          (fn [c b] ((:print (make c)) c b)) (fn [c text at] ((:parse (make c)) c text at)))))

;; -- styles of a locale ----------------------------------------------------------------------------

(def ^:private style-index (zipmap [FormatStyle/FULL FormatStyle/LONG FormatStyle/MEDIUM FormatStyle/SHORT] (range)))
(defn- style-pattern [date time locale] (e/style-pattern (get style-index date -1) (get style-index time -1) locale))
(declare pattern-parts)
(defn- localized-part [date time]
  (when-not (or date time) (illegal "Either the date or time style must be non-null"))
  (let [inner (fn [c] (section (pattern-parts (style-pattern date time (:locale c))) false))]
    (part (str "Localized(" (or date "") "," (or time "") ")") (fn [c b] ((:print (inner c)) c b)) (fn [c text at] ((:parse (inner c)) c text at)))))

;; -- the builder ---------------------------------------------------------------------------------------
;; A list of open sections. :number is the place of the number that the digits next to it belong to.

(def ^:private empty-frame {:parts [] :number nil :pad nil})
(defn- append [[frame & outer] p]
  (let [[width ch] (:pad frame)]
    (cons (-> frame (update :parts conj (if width (pad-part p width ch) p)) (assoc :number nil :pad nil)) outer)))
(defn- append-number [[frame & outer :as frames] {:keys [low high style] :as n}]
  (if-let [at (:number frame)]
    (let [fixed (and (= low high) (= SignStyle/NOT_NEGATIVE style)) base (get-in frame [:parts at :number])
          base (number-part (if fixed (update base :followed + high) (assoc base :followed -1)))
          [frame & outer] (append frames (number-part (if fixed (assoc n :followed -1) n)))]
      (cons (-> frame (assoc-in [:parts at] base) (assoc :number (if fixed at (dec (count (:parts frame)))))) outer))
    (let [padded (:pad frame) [frame & outer] (append frames (number-part n))]
      (cons (assoc frame :number (when-not padded (dec (count (:parts frame))))) outer))))
(defn- open-section [frames] (cons empty-frame (cons (assoc (first frames) :number nil) (rest frames))))
(defn- close-section [[frame & outer]]
  (when-not outer (throw (IllegalStateException. "Cannot call optionalEnd() as there was no previous call to optionalStart()")))
  (if (seq (:parts frame)) (append outer (section (:parts frame) true)) outer))
(defn- finished [frames] (section (:parts (first (nth (iterate close-section frames) (dec (count frames))))) false))

(defn- plain-number [frames f] (append-number frames {:field f :low 1 :high 19 :style SignStyle/NORMAL}))
(defn- fixed-number [frames f width]
  (when-not (<= 1 width 19) (illegal "The width must be from 1 to 19 inclusive but was " width))
  (append-number frames {:field f :low width :high width :style SignStyle/NOT_NEGATIVE}))
(defn- wide-number [frames f low high style]
  (cond (and (= low high) (= style SignStyle/NOT_NEGATIVE)) (fixed-number frames f high)
        (not (<= 1 low 19)) (illegal "The minimum width must be from 1 to 19 inclusive but was " low)
        (not (<= 1 high 19)) (illegal "The maximum width must be from 1 to 19 inclusive but was " high)
        (< high low) (illegal "The maximum width must exceed or equal the minimum width but " high " < " low)
        :else (append-number frames {:field f :low low :high high :style style})))
(defn- reduced-number [frames f width high base]
  (when-not (<= 1 width 10) (illegal "The width must be from 1 to 10 inclusive but was " width))
  (when-not (<= 1 high 10) (illegal "The maxWidth must be from 1 to 10 inclusive but was " width))
  (when (< high width) (illegal "Maximum width must exceed or equal the minimum width but " high " < " width))
  (append-number frames {:field f :low width :high high :style SignStyle/NOT_NEGATIVE :base base :reduced true}))
(defn- fraction-number [frames f low high point]
  (let [r (.range ^TemporalField f)]
    (cond (not (.isFixed r)) (illegal "Field must have a fixed set of values: " f)
          (not (<= 0 low 9)) (illegal "Minimum width must be from 0 to 9 inclusive but was " low)
          (not (<= 1 high 9)) (illegal "Maximum width must be from 1 to 9 inclusive but was " high)
          (< high low) (illegal "Maximum width must exceed or equal the minimum width but " high " < " low)))
  (let [n {:field f :low low :high high :style SignStyle/NOT_NEGATIVE :fraction (if point :point :digits)}]
    (if (and (= low high) (not point)) (append-number frames n) (append frames (number-part n)))))

;; -- patterns -----------------------------------------------------------------------------------------

(def ^:private letters
  {\G ChronoField/ERA \y ChronoField/YEAR_OF_ERA \u ChronoField/YEAR \Q quarter \q quarter \M ChronoField/MONTH_OF_YEAR \L ChronoField/MONTH_OF_YEAR
   \D ChronoField/DAY_OF_YEAR \d ChronoField/DAY_OF_MONTH \F ChronoField/ALIGNED_WEEK_OF_MONTH \E ChronoField/DAY_OF_WEEK \c ChronoField/DAY_OF_WEEK \e ChronoField/DAY_OF_WEEK
   \a ChronoField/AMPM_OF_DAY \H ChronoField/HOUR_OF_DAY \k ChronoField/CLOCK_HOUR_OF_DAY \K ChronoField/HOUR_OF_AMPM \h ChronoField/CLOCK_HOUR_OF_AMPM
   \m ChronoField/MINUTE_OF_HOUR \s ChronoField/SECOND_OF_MINUTE \S ChronoField/NANO_OF_SECOND \A ChronoField/MILLI_OF_DAY \n ChronoField/NANO_OF_SECOND \N ChronoField/NANO_OF_DAY
   \g JulianFields/MODIFIED_JULIAN_DAY})
(defn- too-many [ch] (illegal "Too many pattern letters: " ch))

(defn- letter-field [frames ch n]
  (let [f (letters ch) alone (contains? #{\L \q \c} ch)
        text (fn [style] (append frames (text-part f (if alone (.asStandalone ^TextStyle style) style) nil)))]
    (case ch
      (\u \y) (cond (= n 2) (reduced-number frames f 2 2 (l/local-date 10957))
                    :else (wide-number frames f n 19 (if (< n 4) SignStyle/NORMAL SignStyle/EXCEEDS_PAD)))
      (\M \L \Q \q \E \e \c)
      (cond (and (= ch \c) (= n 2)) (illegal "Invalid pattern \"cc\"")
            (and (contains? #{\c \e} ch) (<= n 2)) (append frames (week-part ch n))
            (<= n 2) (cond (= ch \E) (text TextStyle/SHORT) (= n 1) (plain-number frames f) :else (fixed-number frames f 2))
            (= n 3) (text TextStyle/SHORT) (= n 4) (text TextStyle/FULL) (= n 5) (text TextStyle/NARROW) :else (too-many ch))
      \a (if (= n 1) (text TextStyle/SHORT) (too-many ch))
      \G (cond (<= n 3) (text TextStyle/SHORT) (= n 4) (text TextStyle/FULL) (= n 5) (text TextStyle/NARROW) :else (too-many ch))
      \S (fraction-number frames f n n false)
      \F (if (= n 1) (plain-number frames f) (too-many ch))
      (\d \h \H \k \K \m \s) (case (int n) 1 (plain-number frames f) 2 (fixed-number frames f 2) (too-many ch))
      \D (cond (= n 1) (plain-number frames f) (<= n 3) (wide-number frames f n 3 SignStyle/NOT_NEGATIVE) :else (too-many ch))
      \g (wide-number frames f n 19 SignStyle/NORMAL)
      (\A \n \N) (wide-number frames f n 19 SignStyle/NOT_NEGATIVE))))

(defn- append-letters [frames ch n]
  (case ch
    \z (cond (> n 4) (too-many ch) :else (append frames (zone-text-part (if (= n 4) TextStyle/FULL TextStyle/SHORT) false)))
    \V (if (= n 2) (append frames (zone-id-part "ZoneId()" #(zone-of % "ZoneId"))) (illegal "Pattern letter count must be 2: " ch))
    \v (case (int n) 1 (append frames (zone-text-part TextStyle/SHORT true)) 4 (append frames (zone-text-part TextStyle/FULL true)) (illegal "Wrong number of pattern letters: " ch))
    \Z (cond (< n 4) (append frames (offset-part "+HHMM" "+0000")) (= n 4) (append frames (localized-offset-part TextStyle/FULL))
             (= n 5) (append frames (offset-part "+HH:MM:ss" "Z")) :else (too-many ch))
    \O (case (int n) 1 (append frames (localized-offset-part TextStyle/SHORT)) 4 (append frames (localized-offset-part TextStyle/FULL)) (illegal "Pattern letter count must be 1 or 4: " ch))
    (\X \x) (if (> n 5) (too-many ch)
                (append frames (offset-part (offset-patterns (if (= n 1) 1 (inc n))) (cond (= ch \X) "Z" (= n 1) "+00" (even? n) "+0000" :else "+00:00"))))
    \W (if (= n 1) (append frames (week-part ch n)) (too-many ch))
    \w (if (<= n 2) (append frames (week-part ch n)) (too-many ch))
    \Y (append frames (week-part ch n))
    \B (case (int n) 1 (append frames (day-period-part TextStyle/SHORT)) 4 (append frames (day-period-part TextStyle/FULL)) 5 (append frames (day-period-part TextStyle/NARROW))
             (illegal "Wrong number of pattern letters: " ch))
    (if (letters ch) (letter-field frames ch n) (illegal "Unknown pattern letter: " ch))))

(defn- letter? [ch] (or (<= 65 (int ch) 90) (<= 97 (int ch) 122)))
(defn- append-pattern [frames ^String pattern]
  (let [size (count pattern) run (fn [i] (let [ch (.charAt pattern i)] (loop [j i] (if (and (< j size) (= ch (.charAt pattern j))) (recur (inc j)) j))))]
    (loop [i 0 frames frames]
      (if (= i size) frames
          (let [ch (.charAt pattern i)]
            (cond
              (= ch \p) (let [j (run i)]
                          (when-not (and (< j size) (letter? (.charAt pattern j))) (illegal "Pad letter 'p' must be followed by valid pad pattern: " pattern))
                          (let [end (run j)] (recur end (append-letters (cons (assoc (first frames) :pad [(- j i) \space] :number nil) (rest frames)) (.charAt pattern j) (- end j)))))
              (letter? ch) (let [end (run i)] (recur end (append-letters frames ch (- end i))))
              (= ch \') (let [end (loop [j (inc i)]
                                    (cond (>= j size) (illegal "Pattern ends with an incomplete string literal: " pattern)
                                          (not= \' (.charAt pattern j)) (recur (inc j))
                                          (and (< (inc j) size) (= \' (.charAt pattern (inc j)))) (recur (+ j 2))
                                          :else j))
                              s (subs pattern (inc i) end)]
                          (recur (inc end) (append frames (literal (if (= s "") "'" (str/replace s "''" "'"))))))
              (= ch \[) (recur (inc i) (open-section frames))
              (= ch \]) (if (next frames) (recur (inc i) (close-section frames)) (illegal "Pattern invalid as it contains ] without previous ["))
              (#{\{ \} \#} ch) (illegal "Pattern includes reserved character: '" ch "'")
              :else (recur (inc i) (append frames (literal ch)))))))))
(defn- start-frames [] (list empty-frame))
(defn- pattern-parts [pattern] [(finished (append-pattern (start-frames) pattern))])

;; -- resolving what was parsed ---------------------------------------------------------------------------

(defn- check [f v style] (if (= style ResolverStyle/LENIENT) v (.checkValidValue ^ChronoField f (long v))))
(defn- put-field [fs f v derived-from]
  (let [old (get fs f)]
    (if (and old (not= old v)) (fail (str "Conflict found: " f " " old " differs from " f " " v " while resolving  " derived-from)) (assoc fs f v))))

(defn- resolve-year [fs style]
  (let [yoe (get fs ChronoField/YEAR_OF_ERA) era (get fs ChronoField/ERA) year (get fs ChronoField/YEAR)]
    (cond yoe (let [yoe (check ChronoField/YEAR_OF_ERA yoe style) fs (dissoc fs ChronoField/YEAR_OF_ERA ChronoField/ERA)
                    put #(put-field fs ChronoField/YEAR % ChronoField/YEAR_OF_ERA)]
                (cond (= era 1) (put yoe) (= era 0) (put (- 1 yoe)) era (fail (str "Invalid value for era: " era))
                      (and (= style ResolverStyle/STRICT) (nil? year)) (assoc fs ChronoField/YEAR_OF_ERA yoe)
                      :else (put (if (or (nil? year) (pos? year)) yoe (- 1 yoe)))))
          era (do (check ChronoField/ERA era ResolverStyle/STRICT) fs)
          :else fs)))

(defn- month-date [y m d style]
  (let [y (.checkValidIntValue ChronoField/YEAR (long y))]
    (condp = style
      ResolverStyle/LENIENT (-> (LocalDate/of y 1 1) (.plusMonths (dec m)) (.plusDays (dec d)))
      (let [m (check ChronoField/MONTH_OF_YEAR m style) d (check ChronoField/DAY_OF_MONTH d style)]
        (LocalDate/of y m (if (= style ResolverStyle/SMART) (min d (u/len-of-month y m)) d))))))

(defn- resolve-date
  "[fields date], where the date is nil if the fields do not make one."
  [fs style]
  (let [fs (if-let [pm (get fs ChronoField/PROLEPTIC_MONTH)]
             (let [pm (check ChronoField/PROLEPTIC_MONTH pm style)]
               (-> (dissoc fs ChronoField/PROLEPTIC_MONTH) (put-field ChronoField/MONTH_OF_YEAR (inc (u/floor-mod pm 12)) ChronoField/PROLEPTIC_MONTH)
                   (put-field ChronoField/YEAR (u/floor-div pm 12) ChronoField/PROLEPTIC_MONTH))) fs)
        fs (resolve-year fs style)
        used (fn [date & keys] [(apply dissoc fs keys) date])
        y (get fs ChronoField/YEAR) m (get fs ChronoField/MONTH_OF_YEAR) d (get fs ChronoField/DAY_OF_MONTH) doy (get fs ChronoField/DAY_OF_YEAR) dow (get fs ChronoField/DAY_OF_WEEK)
        aligned (fn [start week-field day-field]
                  (when-let [w (get fs week-field)]
                    (let [w (check week-field w style) start (.plusWeeks ^LocalDate start (dec w))]
                      (cond (get fs day-field) (used (.plusDays start (dec (check day-field (get fs day-field) style))) ChronoField/YEAR ChronoField/MONTH_OF_YEAR week-field day-field)
                            dow (used (.with start (java.time.temporal.TemporalAdjusters/nextOrSame (java.time.DayOfWeek/of (check ChronoField/DAY_OF_WEEK dow style))))
                                      ChronoField/YEAR ChronoField/MONTH_OF_YEAR week-field ChronoField/DAY_OF_WEEK)))))]
    (cond (get fs ChronoField/EPOCH_DAY) (used (LocalDate/ofEpochDay (get fs ChronoField/EPOCH_DAY)) ChronoField/EPOCH_DAY)
          (nil? y) [fs nil]
          (and m d) (used (month-date y m d style) ChronoField/YEAR ChronoField/MONTH_OF_YEAR ChronoField/DAY_OF_MONTH)
          doy (used (if (= style ResolverStyle/LENIENT) (.plusDays (LocalDate/of y 1 1) (dec doy)) (LocalDate/ofYearDay (.checkValidIntValue ChronoField/YEAR (long y)) (check ChronoField/DAY_OF_YEAR doy style)))
                    ChronoField/YEAR ChronoField/DAY_OF_YEAR)
          :else (or (if m (aligned (LocalDate/of y (.checkValidIntValue ChronoField/MONTH_OF_YEAR (long m)) 1) ChronoField/ALIGNED_WEEK_OF_MONTH ChronoField/ALIGNED_DAY_OF_WEEK_IN_MONTH)
                        (aligned (LocalDate/of y 1 1) ChronoField/ALIGNED_WEEK_OF_YEAR ChronoField/ALIGNED_DAY_OF_WEEK_IN_YEAR))
                    [fs nil]))))

(defn- resolve-own-fields
  "What the fields that are not of ChronoField make: [fields date]."
  [fs style]
  (loop [fs fs date nil tries 0]
    (let [r (some (fn [f] (when-not (instance? ChronoField f)
                            (if (= :spool.time/field (impl/type-of f)) (fields/resolve-field f fs)
                                (let [left (java.util.HashMap. ^java.util.Map fs) made (.resolve ^TemporalField f left nil style)]
                                  (when (or made (not= left fs)) [(some-> made LocalDate/from) (remove #(contains? left %) (keys fs)) (into {} left)])))))
                  (keys fs))]
      (when (> tries 50) (fail "One of the parsed fields has an incorrectly implemented resolve method"))
      (if-not r [fs date]
              (let [[made used more] r]
                (when (and made date (not= made date)) (fail (str "Conflict found: Fields resolved to two different dates: " date " " made)))
                (recur (reduce-kv (fn [fs f v] (put-field fs f v f)) (apply dissoc fs used) (or more {})) (or made date) (inc tries)))))))

(defn- split-day
  "The fields of a count of UNITS-nanoseconds of the day."
  [fs f style per]
  (if-let [v (get fs f)]
    (let [v (check f v style) sec-units (quot 1000000000 per) seconds (u/floor-div v sec-units)]
      (cond-> (dissoc fs f)
        (< per 1000000000) (put-field (case (int per) 1 ChronoField/NANO_OF_SECOND 1000 ChronoField/MICRO_OF_SECOND 1000000 ChronoField/MILLI_OF_SECOND) (u/floor-mod v sec-units) f)
        true (put-field ChronoField/HOUR_OF_DAY (quot seconds 3600) f)
        true (put-field ChronoField/MINUTE_OF_HOUR (rem (quot seconds 60) 60) f)
        true (put-field ChronoField/SECOND_OF_MINUTE (rem seconds 60) f)))
    fs))

(defn- resolve-time
  "[fields time excess-days]"
  [fs style complete]
  (let [lenient (= style ResolverStyle/LENIENT) smart (= style ResolverStyle/SMART)
        clock (fn [fs f to n] (if-let [v (get fs f)]
                                (do (when-not (or lenient (and smart (zero? v))) (check f v style))
                                    (put-field (dissoc fs f) to (if (= v n) 0 v) f)) fs))
        fs (-> fs (clock ChronoField/CLOCK_HOUR_OF_DAY ChronoField/HOUR_OF_DAY 24) (clock ChronoField/CLOCK_HOUR_OF_AMPM ChronoField/HOUR_OF_AMPM 12))
        half (get fs ChronoField/AMPM_OF_DAY) hour (get fs ChronoField/HOUR_OF_AMPM)
        fs (if (and half hour)
             (put-field (dissoc fs ChronoField/AMPM_OF_DAY ChronoField/HOUR_OF_AMPM) ChronoField/HOUR_OF_DAY
                        (+ (* 12 (check ChronoField/AMPM_OF_DAY half style)) (check ChronoField/HOUR_OF_AMPM hour style)) ChronoField/AMPM_OF_DAY) fs)
        fs (-> fs (split-day ChronoField/NANO_OF_DAY style 1) (split-day ChronoField/MICRO_OF_DAY style 1000) (split-day ChronoField/MILLI_OF_DAY style 1000000)
               (split-day ChronoField/SECOND_OF_DAY style 1000000000))
        fs (if-let [v (get fs ChronoField/MINUTE_OF_DAY)]
             (let [v (check ChronoField/MINUTE_OF_DAY v style)]
               (-> (dissoc fs ChronoField/MINUTE_OF_DAY) (put-field ChronoField/HOUR_OF_DAY (quot v 60) ChronoField/MINUTE_OF_DAY) (put-field ChronoField/MINUTE_OF_HOUR (rem v 60) ChronoField/MINUTE_OF_DAY))) fs)
        nano (get fs ChronoField/NANO_OF_SECOND) micro (get fs ChronoField/MICRO_OF_SECOND) milli (get fs ChronoField/MILLI_OF_SECOND)
        _ (doseq [[f v] [[ChronoField/NANO_OF_SECOND nano] [ChronoField/MICRO_OF_SECOND micro] [ChronoField/MILLI_OF_SECOND milli]] :when v] (check f v style))
        nano (cond (and nano micro) (+ (* 1000 micro) (rem nano 1000)) (and nano milli) (+ (* 1000000 milli) (rem nano 1000000))
                   nano nano (and micro milli) (+ (* 1000000 milli) (rem (* 1000 micro) 1000000)) micro (* 1000 micro) milli (* 1000000 milli))
        fs (dissoc fs ChronoField/NANO_OF_SECOND ChronoField/MICRO_OF_SECOND ChronoField/MILLI_OF_SECOND) fs (if nano (assoc fs ChronoField/NANO_OF_SECOND nano) fs)
        h (get fs ChronoField/HOUR_OF_DAY) m (get fs ChronoField/MINUTE_OF_HOUR) s (get fs ChronoField/SECOND_OF_MINUTE)
        undefined (or (nil? h) (and (nil? m) (or s nano)) (and m (nil? s) nano) (and (not complete) (not (and m s nano))))]
    (if undefined
      (do (when-not lenient (doseq [[f v] fs :when (and (instance? ChronoField f) (.isTimeBased ^ChronoField f))] (check f v style))) [fs nil 0])
      (let [m (or m 0) s (or s 0) n (or nano 0) left (dissoc fs ChronoField/HOUR_OF_DAY ChronoField/MINUTE_OF_HOUR ChronoField/SECOND_OF_MINUTE ChronoField/NANO_OF_SECOND)]
        (cond lenient (let [total (u/hmsn->nano h m s n)] [left (l/local-time (u/floor-mod total u/nanos-per-day)) (u/floor-div total u/nanos-per-day)])
              (and smart (= h 24) (= 0 m s n)) [left LocalTime/MIDNIGHT 1]
              :else (do (check ChronoField/MINUTE_OF_HOUR m style) (check ChronoField/HOUR_OF_DAY h style) (check ChronoField/SECOND_OF_MINUTE s style) (check ChronoField/NANO_OF_SECOND n style)
                        [left (l/local-time (u/hmsn->nano h m s n)) 0]))))))

(defn- cross-check
  "The fields without those that a date or a time has, if they say the same."
  [fs x]
  (reduce-kv (fn [fs f v]
               (if (and x (.isSupported ^TemporalAccessor x f))
                 (let [own (.getLong ^TemporalAccessor x f)]
                   (when (not= own v) (fail (str "Conflict found: Field " f " " own " differs from " f " " v " derived from " x)))
                   (dissoc fs f))
                 fs))
             fs fs))

(defn- parsed-value [m] (impl/value :spool.time/parsed m))
(defn- resolved [{:keys [zone leap] fs :fields} override style wanted]
  (let [zone (or zone override) fs (if wanted (select-keys fs wanted) fs) _ nil
        seconds (get fs ChronoField/INSTANT_SECONDS) place (or zone (some-> (get fs ChronoField/OFFSET_SECONDS) int ZoneOffset/ofTotalSeconds))
        [instant-date instant-time fs] (if (and seconds place)
                                         (let [z (zone/zoned-at seconds 0 place) lt (.toLocalTime z)]
                                           [(.toLocalDate z) nil (-> (dissoc fs ChronoField/INSTANT_SECONDS) (put-field ChronoField/SECOND_OF_DAY (.toSecondOfDay lt) ChronoField/INSTANT_SECONDS)
                                                                    (assoc ChronoField/OFFSET_SECONDS (.getTotalSeconds (.getOffset z))))])
                                         [nil nil fs])
        [fs own-date] (resolve-own-fields fs style)
        [fs date] (resolve-date fs style)
        date (let [dates (distinct (remove nil? [instant-date own-date date]))]
               (if (next dates) (fail (str "Conflict found: Fields resolved to two different dates: " (first dates) " " (second dates))) (first dates)))
        [fs time excess] (resolve-time fs style true)
        fs (-> fs (cross-check date) (cross-check time))
        [date excess] (if (and date time) [(.plusDays ^LocalDate date excess) 0] [date excess])
        fs (if (and (nil? time) (some #(contains? fs %) [ChronoField/INSTANT_SECONDS ChronoField/SECOND_OF_MINUTE]))
             (let [n (get fs ChronoField/NANO_OF_SECOND 0)] (assoc fs ChronoField/NANO_OF_SECOND n ChronoField/MILLI_OF_SECOND (quot n 1000000) ChronoField/MICRO_OF_SECOND (quot n 1000))) fs)
        o (get fs ChronoField/OFFSET_SECONDS)
        fs (if (and date time (or o zone))
             (let [dt (l/ldt-combine date time)] (assoc fs ChronoField/INSTANT_SECONDS (.toEpochSecond (zone/zoned dt (if o (ZoneOffset/ofTotalSeconds (int o)) zone) nil)))) fs)]
    (parsed-value {:fields fs :zone zone :date date :time time :excess excess :leap (boolean leap)})))

(defn- p-field [p k] (impl/field p k))
(def ^:private shown-first
  [ChronoField/INSTANT_SECONDS ChronoField/NANO_OF_SECOND ChronoField/MILLI_OF_SECOND ChronoField/MICRO_OF_SECOND
   ChronoField/YEAR_OF_ERA ChronoField/MONTH_OF_YEAR ChronoField/DAY_OF_MONTH ChronoField/YEAR])
(defn- parsed-string [p]
  (let [fs (p-field p :fields) date (p-field p :date) time (p-field p :time)]
    (str "{" (str/join ", " (map (fn [[f v]] (str f "=" v)) (sort-by #(let [i (.indexOf ^java.util.List shown-first (key %))] [(if (neg? i) 100 i) (str (key %))]) fs))) "},ISO"
         (when (p-field p :zone) (str "," (p-field p :zone)))
         (when (or date time) (str " resolved to " (when date date) (when (and date time) "T") (when time time))))))
(defn- parsed-supports? [p f]
  (boolean (or (contains? (p-field p :fields) f) (some #(and (p-field p %) (.isSupported ^TemporalAccessor (p-field p %) f)) [:date :time])
               (and (some? f) (not (instance? ChronoField f)) (instance? TemporalField f) (.isSupportedBy ^TemporalField f p)))))
(defn- parsed-long [p f]
  (given "field" f)
  (or (get (p-field p :fields) f)
      (some #(when-let [x (p-field p %)] (when (.isSupported ^TemporalAccessor x f) (.getLong ^TemporalAccessor x f))) [:date :time])
      (if (instance? ChronoField f) (throw (host/throwable "java.time.temporal.UnsupportedTemporalTypeException" (str "Unsupported field: " f)))
          (.getFrom ^TemporalField f p))))
(impl/register-type! :spool.time/parsed
  {:eq identical? :hash #(System/identityHashCode %) :str parsed-string :cmp nil :class "java.time.format.Parsed"
   :classes #{"java.time.format.Parsed" "java.time.temporal.TemporalAccessor" "TemporalAccessor"}})
(__register-class-methods! :spool.time/parsed
  {"isSupported" parsed-supports? "getLong" parsed-long "toString" parsed-string "query" (fn [p q] (.queryFrom ^TemporalQuery (given "query" q) p))
   "range" (fn [p f] (parsed-long p f) (.range ^TemporalField f))
   "get" (fn [p f] (let [v (parsed-long p f)]
                     (when (contains? #{ChronoField/INSTANT_SECONDS ChronoField/EPOCH_DAY ChronoField/NANO_OF_DAY ChronoField/MICRO_OF_DAY ChronoField/PROLEPTIC_MONTH} f)
                       (throw (host/throwable "java.time.temporal.UnsupportedTemporalTypeException" (str "Invalid field " f " for get() method, use getLong() instead")))) v))})

;; -- DateTimeFormatter ---------------------------------------------------------------------------------------

(defn- default-locale [] (Locale/getDefault Locale$Category/FORMAT))
(defn- formatter [m] (impl/value :spool.time/dt-formatter {:data m}))
(defn- data [f] (impl/field f :data))
(defn- changed [f k v] (if (= v (get (data f) k)) f (formatter (assoc (data f) k v))))
(defn- shown [f] (let [s (:shown (:parts (data f)))] (subs s 1 (dec (count s)))))

(defn- adjusted
  "A temporal in the zone of the formatter, and that zone if it is only a name for it."
  [t override]
  (cond (or (nil? override) (= override (.query ^TemporalAccessor t (TemporalQueries/zoneId)))) [t nil]
        (.isSupported ^TemporalAccessor t ChronoField/INSTANT_SECONDS)
        [(zone/zoned-at (.getLong ^TemporalAccessor t ChronoField/INSTANT_SECONDS)
                        (if (.isSupported ^TemporalAccessor t ChronoField/NANO_OF_SECOND) (.getLong ^TemporalAccessor t ChronoField/NANO_OF_SECOND) 0) override) nil]
        (and (zone/offset? (.normalized ^ZoneId override)) (.isSupported ^TemporalAccessor t ChronoField/OFFSET_SECONDS)
             (not= (.getLong ^TemporalAccessor t ChronoField/OFFSET_SECONDS) (.getTotalSeconds ^ZoneOffset (.normalized ^ZoneId override))))
        (fail (str "Unable to apply override zone '" override "' because the temporal object being formatted has a different offset but does not represent an instant: " t))
        :else [t override]))

(defn- format-with [f t]
  (given "temporal" t)
  (let [{:keys [parts locale] override :zone} (data f) [t zone] (adjusted t override) b (StringBuilder.)]
    ((:print parts) {:temporal t :zone zone :locale locale} b)
    (str b)))

(defn- parse-with [f text]
  (let [text (str (given "text" text)) {:keys [parts locale style wanted] override :zone} (data f)
        r ((:parse parts) {:fields {} :strict true :case true :locale locale} text 0)]
    (cond (integer? r) (u/parse-fail-at text r)
          (< (second r) (count text)) (u/parse-fail-unparsed text (second r))
          :else (try (resolved (first r) override style wanted)
                     (catch java.time.format.DateTimeParseException e (throw e))
                     (catch RuntimeException e (u/parse-fail-resolve text e))))))
(defn- query-with [f text query]
  (given "query" query)
  (let [p (parse-with f text)]
    (try (if (fn? query) (query p) (.queryFrom ^TemporalQuery query p))
         (catch java.time.format.DateTimeParseException e (throw e))
         (catch RuntimeException e (u/parse-fail-resolve text e)))))

(impl/register-type! :spool.time/dt-formatter
  {:eq identical? :hash #(System/identityHashCode %) :str shown :cmp nil :classes #{"java.time.format.DateTimeFormatter" "DateTimeFormatter"}})
(defn- refuse [what] (fn [& _] (throw (UnsupportedOperationException. (str what " is not in Spool")))))
(__register-class-methods! :spool.time/dt-formatter
  {"format" format-with "toString" shown "equals" identical? "hashCode" #(System/identityHashCode %)
   "formatTo" (fn [f t ^Appendable out]
                (given "appendable" out)
                (try (.append out ^CharSequence (format-with f t)) nil (catch java.io.IOException e (throw (DateTimeException. (ex-message e) e)))))
   "parse" (fn ([f text] (parse-with f text)) ([f text query] (query-with f text query)))
   "parseBest" (fn [f text queries]
                 (when (< (count queries) 2) (illegal "At least two queries must be specified"))
                 (let [p (parse-with f text)]
                   (or (some (fn [q] (try (.queryFrom ^TemporalQuery q p) (catch RuntimeException _ nil))) queries)
                       (u/parse-refuse text "Unable to convert parsed text using any of the specified queries"))))
   "getLocale" #(:locale (data %)) "withLocale" (fn [f x] (changed f :locale (given "locale" x))) "localizedBy" (fn [f x] (changed f :locale (given "locale" x)))
   "getZone" #(:zone (data %)) "withZone" (fn [f z] (changed f :zone z))
   "getResolverStyle" #(:style (data %)) "withResolverStyle" (fn [f s] (changed f :style (given "resolverStyle" s)))
   "getResolverFields" #(:wanted (data %)) "withResolverFields" (fn [f fs] (changed f :wanted (some-> fs set)))
   "parseUnresolved" (refuse "DateTimeFormatter.parseUnresolved") "toFormat" (refuse "DateTimeFormatter.toFormat, a java.text.Format,")
   "withDecimalStyle" (refuse "DateTimeFormatter.withDecimalStyle") "withChronology" (refuse "DateTimeFormatter.withChronology")})

(defn- built
  ([frames style] (built frames style (default-locale)))
  ([frames style locale] (formatter {:parts (finished frames) :locale (given "locale" locale) :zone nil :style style})))
(defn- of-pattern ([pattern] (of-pattern pattern (default-locale))) ([pattern locale] (built (append-pattern (start-frames) (given "pattern" pattern)) ResolverStyle/SMART locale)))

(def ^:private insensitive (setting "ParseCaseSensitive(false)" :case false))
(def ^:private lenient (setting "ParseStrict(false)" :strict false))
(def ^:private strict (setting "ParseStrict(true)" :strict true))
(def ^:private offset-id (offset-part "+HH:MM:ss" "Z"))
(defn- parts-of [f] (:parts (data f)))
(defn- optionally [frames & steps] (close-section (reduce #(%2 %1) (open-section frames) steps)))
(def ^:private iso
  (let [start (start-frames) build #(built % ResolverStyle/STRICT) text (fn [s] (fn [frames] (append frames (literal s)))) put (fn [p] (fn [frames] (append frames p)))
        number (fn [f] (fn [frames] (fixed-number frames f 2)))
        year #(wide-number % ChronoField/YEAR 4 10 SignStyle/EXCEEDS_PAD)
        local-date (-> start year ((text \-)) ((number ChronoField/MONTH_OF_YEAR)) ((text \-)) ((number ChronoField/DAY_OF_MONTH)) build)
        local-time (-> start ((number ChronoField/HOUR_OF_DAY)) ((text \:)) ((number ChronoField/MINUTE_OF_HOUR))
                       (optionally (text \:) (number ChronoField/SECOND_OF_MINUTE) #(optionally % (fn [fs] (fraction-number fs ChronoField/NANO_OF_SECOND 0 9 true)))) build)
        with-offset #(-> start (append insensitive) (append (parts-of %)) (append offset-id) build)
        with-optional #(-> start (append insensitive) (append (parts-of %)) (optionally (put offset-id)) build)
        local-date-time (-> start (append insensitive) (append (parts-of local-date)) ((text \T)) (append (parts-of local-time)) build)
        offset-date-time (-> start (append insensitive) (append (parts-of local-date-time)) (append lenient) (append offset-id) (append strict) build)
        region (part "ZoneRegionId()" (:print (zone-id-part "" #(zone-of % "ZoneRegionId()"))) parse-zone)
        zoned (fn [frames] (optionally frames (text \[) (put (setting "ParseCaseSensitive(true)" :case true)) (put region) (text \])))]
    {"ISO_LOCAL_DATE" local-date "ISO_LOCAL_TIME" local-time "ISO_LOCAL_DATE_TIME" local-date-time
     "ISO_OFFSET_DATE" (with-offset local-date) "ISO_DATE" (with-optional local-date) "ISO_OFFSET_TIME" (with-offset local-time) "ISO_TIME" (with-optional local-time)
     "ISO_OFFSET_DATE_TIME" offset-date-time
     "ISO_ZONED_DATE_TIME" (-> start (append (parts-of offset-date-time)) zoned build)
     "ISO_DATE_TIME" (-> start (append (parts-of local-date-time)) (optionally (put offset-id) zoned) build)
     "ISO_ORDINAL_DATE" (-> start (append insensitive) year ((text \-)) (fixed-number ChronoField/DAY_OF_YEAR 3) (optionally (put offset-id)) build)
     "ISO_WEEK_DATE" (-> start (append insensitive) (wide-number IsoFields/WEEK_BASED_YEAR 4 10 SignStyle/EXCEEDS_PAD) ((text "-W"))
                         (fixed-number IsoFields/WEEK_OF_WEEK_BASED_YEAR 2) ((text \-)) (fixed-number ChronoField/DAY_OF_WEEK 1) (optionally (put offset-id)) build)
     "ISO_INSTANT" (-> start (append insensitive) (append (instant-part :groups)) build)
     "BASIC_ISO_DATE" (-> start (append insensitive) (fixed-number ChronoField/YEAR 4) (fixed-number ChronoField/MONTH_OF_YEAR 2) (fixed-number ChronoField/DAY_OF_MONTH 2)
                          (optionally (put lenient) (put (offset-part "+HHMMss" "Z")) (put strict)) build)
     "RFC_1123_DATE_TIME"
     (let [days (zipmap (range 1 8) ["Mon" "Tue" "Wed" "Thu" "Fri" "Sat" "Sun"]) months (zipmap (range 1 13) ["Jan" "Feb" "Mar" "Apr" "May" "Jun" "Jul" "Aug" "Sep" "Oct" "Nov" "Dec"])]
       (-> start (append insensitive) (append lenient) (optionally (put (text-part ChronoField/DAY_OF_WEEK TextStyle/FULL days)) (text ", "))
           (wide-number ChronoField/DAY_OF_MONTH 1 2 SignStyle/NOT_NEGATIVE) ((text \space)) (append (text-part ChronoField/MONTH_OF_YEAR TextStyle/FULL months)) ((text \space))
           (fixed-number ChronoField/YEAR 4) ((text \space)) ((number ChronoField/HOUR_OF_DAY)) ((text \:)) ((number ChronoField/MINUTE_OF_HOUR))
           (optionally (text \:) (number ChronoField/SECOND_OF_MINUTE)) ((text \space)) (append (offset-part "+HHMM" "GMT")) (built ResolverStyle/SMART)))}))

(defn- of-styles [date time] (built (append (start-frames) (localized-part date time)) ResolverStyle/SMART))
(defn- query-of [k default] (reify TemporalQuery (queryFrom [_ t] (if (= :spool.time/parsed (impl/type-of t)) (impl/field t k) default))))
(def ^:private excess-days
  (reify TemporalQuery (queryFrom [_ t] (if (= :spool.time/parsed (impl/type-of t)) (Period/ofDays (impl/field t :excess)) Period/ZERO))))
(def ^:private leap-second (query-of :leap false))
(__register-class-statics! "java.time.format.DateTimeFormatter"
  (merge iso
    {"ofPattern" of-pattern "ofLocalizedDate" #(of-styles (given "dateStyle" %) nil) "ofLocalizedTime" #(of-styles nil (given "timeStyle" %))
     "ofLocalizedDateTime" (fn ([both] (of-styles (given "dateTimeStyle" both) both)) ([date time] (of-styles (given "dateStyle" date) (given "timeStyle" time))))
     "parsedExcessDays" (fn [] excess-days) "parsedLeapSecond" (fn [] leap-second)}))

;; -- DateTimeFormatterBuilder ----------------------------------------------------------------------------------

(defn- frames-of [b] (impl/field b :frames))
(defn- step "A method of the builder that changes its sections." [f] (fn [b & args] (host/ref-put! b :frames (apply f (frames-of b) args)) b))
(defn- putting "One that appends the part which MAKE makes." [make] (step (fn [frames & args] (append frames (apply make args)))))
(defn- built-shown [b] (:shown (finished (frames-of b))))
(impl/register-type! :spool.time/dtf-builder
  {:eq identical? :hash #(System/identityHashCode %) :str (fn [b] (str "java.time.format.DateTimeFormatterBuilder" (built-shown b))) :cmp nil
   :classes #{"java.time.format.DateTimeFormatterBuilder" "DateTimeFormatterBuilder"}})
(__register-class-ctor! "java.time.format.DateTimeFormatterBuilder" (fn [] (impl/value :spool.time/dtf-builder {:frames (start-frames)})))
(defn- checked-digits [n] (if (<= -1 n 9) n (illegal "The fractional digits must be from -1 to 9 inclusive but was " n)))
(__register-class-methods! :spool.time/dtf-builder
  {"append" (step (fn [frames f] (append frames (parts-of (given "formatter" f)))))
   "appendOptional" (step (fn [frames f] (append frames (section [(parts-of (given "formatter" f))] true))))
   "appendLiteral" (step (fn [frames s] (if (= "" (given "literal" s)) frames (append frames (literal s)))))
   "appendPattern" (step (fn [frames s] (append-pattern frames (given "pattern" s))))
   "appendValue" (step (fn ([frames f] (plain-number frames (given "field" f))) ([frames f width] (fixed-number frames (given "field" f) width))
                           ([frames f low high style] (wide-number frames (given "field" f) low high (given "signStyle" style)))))
   "appendValueReduced" (step reduced-number) "appendFraction" (step fraction-number)
   "appendText" (putting (fn ([f] (text-part f TextStyle/FULL nil)) ([f x] (if (instance? java.util.Map x) (text-part f TextStyle/FULL (into {} x)) (text-part f (given "textStyle" x) nil)))))
   "appendInstant" (putting (fn ([] (instant-part :groups)) ([n] (instant-part (checked-digits n)))))
   "appendOffset" (putting offset-part) "appendOffsetId" (putting (fn [] offset-id)) "appendLocalizedOffset" (putting localized-offset-part)
   "appendZoneId" (putting (fn [] (zone-id-part "ZoneId()" #(zone-of % "ZoneId"))))
   "appendZoneRegionId" (putting (fn [] (zone-id-part "ZoneRegionId()" #(zone-of % "ZoneRegionId()"))))
   "appendZoneOrOffsetId" (putting (fn [] (zone-id-part "ZoneOrOffsetId()" #(or (:zone %) (.query ^TemporalAccessor (:temporal %) (TemporalQueries/zone)) (zone-of % "ZoneOrOffsetId()")))))
   "appendZoneText" (putting (fn ([style] (zone-text-part style false)) ([style _preferred] (zone-text-part style false)))) "appendGenericZoneText" (putting (fn [style] (zone-text-part style true)))
   "appendLocalized" (putting localized-part) "appendDayPeriodText" (putting day-period-part)
   "optionalStart" (step open-section) "optionalEnd" (step close-section)
   "padNext" (step (fn ([frames width] (cons (assoc (first frames) :pad [width \space] :number nil) (rest frames)))
                       ([frames width ch] (when (< width 1) (illegal "The pad width must be at least one but was " width))
                                          (cons (assoc (first frames) :pad [width ch] :number nil) (rest frames)))))
   "parseCaseSensitive" (putting (fn [] (setting "ParseCaseSensitive(true)" :case true))) "parseCaseInsensitive" (putting (fn [] insensitive))
   "parseStrict" (putting (fn [] strict)) "parseLenient" (putting (fn [] lenient)) "parseDefaulting" (putting default-part)
   "toFormatter" (fn ([b] (built (frames-of b) ResolverStyle/SMART)) ([b locale] (built (frames-of b) ResolverStyle/SMART locale)))})
(__register-class-statics! "java.time.format.DateTimeFormatterBuilder"
  {"getLocalizedDateTimePattern" (fn [date time _chronology locale] (style-pattern date time locale))})

;; What the types parse with a formatter by default.
(let [parse (fn [f from] (fn ([text] (impl/parse-with f text from)) ([text f] (impl/parse-with f text from))))]
  (__register-class-statics! "java.time.ZonedDateTime" {"parse" (parse (iso "ISO_ZONED_DATE_TIME") #(java.time.ZonedDateTime/from %))})
  (__register-class-statics! "java.time.OffsetDateTime" {"parse" (parse (iso "ISO_OFFSET_DATE_TIME") #(java.time.OffsetDateTime/from %))})
  (__register-class-statics! "java.time.OffsetTime" {"parse" (parse (iso "ISO_OFFSET_TIME") #(java.time.OffsetTime/from %))}))
