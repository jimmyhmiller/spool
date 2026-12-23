(ns spool.time.zone
  "ZoneId, its rules, ZonedDateTime, OffsetTime and Clock. The rules are those of the
  system's time zone database, in the format of RFC 8536."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [spool.host :as host]
            [spool.time.offset :as offset]
            [spool.time.amount :as a]
            [spool.time.enums :as e]
            [spool.time.impl :as impl :refer [days-from-civil]]
            [spool.time.instant :as i]
            [spool.time.local :as l]
            [spool.time.temporal :as t]
            [spool.time.util :as u])
  (:import (java.time ZoneOffset)))

(defn- date-time-exception
  ([message] (host/throwable "java.time.DateTimeException" message))
  ([message cause] (host/throwable "java.time.DateTimeException" message cause)))
(defn- required [what x] (when (nil? x) (throw (NullPointerException. what))) x)
(defn- statics! [class-name members] (__register-class-statics! class-name members))

;; -- the database ---------------------------------------------------------------------------
;; {:times [t...] :offsets [o...] :standard [s...] :first [o s] :rule posix-rule}: offset i
;; is in force from time i on.

(def ^:private directories ["/usr/share/zoneinfo" "/usr/lib/zoneinfo" "/usr/share/lib/zoneinfo" "/etc/zoneinfo"])
(def ^:private directory
  (delay (or (first (filter #(.isDirectory (io/file %)) (remove nil? (cons (System/getenv "TZDIR") directories))))
             (throw (host/throwable "java.time.zone.ZoneRulesException"
                                    (str "This system has no time zone database: there is none of " (str/join ", " directories)
                                         ". Install tzdata, or name its directory in TZDIR."))))))

(defn- posix-offset
  "[seconds index] of an offset hh[:mm[:ss]] of a POSIX rule, which counts to the west."
  [s i]
  (let [sign (case (get s i) \- -1 \+ 1 nil) i (if sign (inc i) i)
        [_ h _ m _ sec :as found] (re-find #"^(\d{1,3})(:(\d\d))?(:(\d\d))?" (subs s i))]
    [(* (or sign 1) (+ (* 3600 (parse-long h)) (* 60 (parse-long (or m "0"))) (parse-long (or sec "0")))) (+ i (count (first found)))]))

(defn- posix-name [s i]
  (if (= \< (get s i)) (inc (str/index-of s ">" i)) (loop [i i] (if (and (< i (count s)) (Character/isLetter (.charAt ^String s i))) (recur (inc i)) i))))

(defn- rule-name [s from to] (str/replace (subs s from to) #"[<>]" ""))

(defn- posix-day [text]
  (let [[day time] (str/split text #"/")
        at (if time (first (posix-offset time 0)) 7200)
        [_ m w d] (re-matches #"M(\d+)\.(\d+)\.(\d+)" day)]
    (cond m {:month (parse-long m) :week (parse-long w) :day (parse-long d) :time at}
          (= \J (first day)) {:julian (parse-long (subs day 1)) :time at}
          :else {:zero (parse-long day) :time at})))

(defn- posix-rule
  "The rule that a file has for the time after its last transition, as EST5EDT,M3.2.0,M11.1.0."
  [s]
  (when-not (str/blank? s)
    (let [name-end (posix-name s 0) [west i] (posix-offset s name-end) standard (- west)]
      (if (= i (count s))
        {:names [(rule-name s 0 name-end)] :standard standard}
        (let [name-end-2 (posix-name s i) j name-end-2
              [west j] (if (or (= j (count s)) (= \, (get s j))) [(- west 3600) j] (posix-offset s j))
              [_ start end] (str/split (subs s j) #",")]
          {:names [(rule-name s 0 name-end) (rule-name s i name-end-2)] :standard standard :summer (- west) :start (posix-day start) :end (posix-day end)})))))

(defn- rule-day
  "The seconds of the epoch, by the clock there, when a day of a rule comes in a year."
  [{:keys [month week day julian zero time]} year]
  (+ time
     (* 86400
        (cond month (let [first-day (days-from-civil year month 1)
                          delta (u/floor-mod (- day (u/floor-mod (+ 4 first-day) 7)) 7)
                          n (+ delta (* 7 (dec week)))]
                      (+ first-day (if (< n (u/len-of-month year month)) n (- n 7))))
              julian (+ (days-from-civil year 1 1) (dec julian) (if (and (u/leap? year) (> julian 59)) 1 0))
              :else (+ (days-from-civil year 1 1) zero)))))

(defn- rule-transitions
  "[[time offset standard]...] of a rule in a year, in order. A daylight time of the rule can be
  the lower one, as in Ireland. For Java the lower one is the standard time."
  [{:keys [standard summer start end]} year]
  (when start
    (sort-by first [[(- (rule-day start year) standard) summer (min standard summer)]
                    [(- (rule-day end year) summer) standard (min standard summer)]])))

(defn- read-zone [^java.io.File file]
  (with-open [in (java.io.DataInputStream. (io/input-stream file))]
    (let [skip! (fn [n] (when-not (= n (.skipBytes in (int n))) (throw (java.io.EOFException. (str file)))))
          header (fn []
                   (when-not (= 0x545a6966 (.readInt in)) (throw (java.io.IOException. (str file " is no time zone file"))))
                   (let [version (.readByte in)] (skip! 15) (into [version] (repeatedly 6 #(.readInt in)))))
          [version isut isstd leap times types chars] (header)
          [size [_ isut isstd leap times types chars]]
          (if (zero? version) [4 [0 isut isstd leap times types chars]]
              (do (skip! (+ (* times 5) (* types 6) chars (* leap 8) isstd isut)) [8 (header)]))
          at (vec (repeatedly times #(if (= size 8) (.readLong in) (long (.readInt in)))))
          index (vec (repeatedly times #(.readUnsignedByte in)))
          kinds (vec (repeatedly types #(let [offset (.readInt in) summer (.readByte in)] [offset (= summer 1) (.readUnsignedByte in)])))
          text (apply str (repeatedly chars #(char (.readUnsignedByte in))))
          kinds (mapv (fn [[offset summer at]] [offset summer (subs text at (str/index-of text "\u0000" at))]) kinds)]
      (skip! (+ (* leap (+ size 4)) isstd isut))
      {:at at :kinds (mapv kinds index) :first (or (first (remove second kinds)) (first kinds)) :local (first kinds)
       :rule (when (= size 8) (.readByte in) (posix-rule (.readLine in)))})))

(defn- compiled
  "The transitions of a file that change the offset or the standard offset. A summer time that
  is behind the other, as Ireland has it in winter, is the standard time for Java."
  [{:keys [at kinds rule local]}]
  (loop [i 0 times [] offsets [] standards [] offset (first local) standard (first local)]
    (if (= i (count at))
      {:summer-names (reverse (distinct (map #(nth % 2) (filter second kinds)))) :names (reverse (distinct (map #(nth % 2) (cons local (remove second kinds))))) :times times :offsets offsets :standards standards :initial (first local) :rule rule}
      (let [[o summer?] (kinds i)
            behind (fn [[other summer?]] (when (and summer? (< other o)) other))
            s (cond (not summer?) (or (when (pos? i) (behind (kinds (dec i)))) (behind (get kinds (inc i))) o)
                    (< o standard) o
                    ;; The zone crossed the date line in its summer.
                    (> (- o standard) 10800) (- o 3600)
                    :else standard)]
        (if (and (= o offset) (= s standard))
          (recur (inc i) times offsets standards offset standard)
          (recur (inc i) (conj times (at i)) (conj offsets o) (conj standards s) o s))))))

(defn- without-ruled
  "A zone without the last transitions of its file that its rule has, too."
  [{:keys [times offsets standards rule] :as data}]
  (let [ruled? (fn [i] (let [at (nth times i)]
                         (some #{[at (nth offsets i) (nth standards i)]} (rule-transitions rule (first (impl/civil-from-days (u/floor-div at 86400)))))))
        n (if (:start rule) (loop [n (count times)] (if (and (> n 1) (ruled? (dec n)) (ruled? (- n 2))) (recur (dec n)) n)) (count times))]
    (assoc data :times (subvec times 0 n) :offsets (subvec offsets 0 n) :standards (subvec standards 0 n))))

(def ^:private zones (atom {}))
;; Some systems have no files with the old names of zones, but list them, as in
;; "L America/New_York US/Eastern".
(def ^:private links
  (delay (let [f (io/file @directory "tzdata.zi")]
           (into {} (map (fn [[_ now old]] [old now])) (when (.isFile f) (re-seq #"(?m)^L (\S+) (\S+)$" (slurp f)))))))
(defn- zone-file [id]
  (let [f (io/file @directory id)] (if (.isFile f) f (io/file @directory (get @links id id)))))
(defn- zone-data [id]
  (or (get @zones id)
      (let [f (zone-file id)]
        (when (and (re-matches #"[A-Za-z][A-Za-z0-9~/._+-]+" id) (not (str/includes? id "..")) (.isFile f)
                   (with-open [in (io/input-stream f)] (= [84 90 105 102] (repeatedly 4 #(.read in)))))
          (let [data (without-ruled (compiled (read-zone f)))]
            (swap! zones assoc id data) data)))))

(defn- last-before
  "The index of the last of the sorted TIMES that is no later than T, or -1."
  [times t]
  (loop [low 0 high (count times)]
    (if (< low high)
      (let [mid (quot (+ low high) 2)] (if (<= (nth times mid) t) (recur (inc mid) high) (recur low mid)))
      (dec low))))

(defn- year-of [t] (first (impl/civil-from-days (u/floor-div t 86400))))

(defn- state-at
  "[offset standard] at a second of the epoch."
  [{:keys [times offsets standards initial rule]} t]
  (let [i (last-before times t)]
    (cond
      (and rule (= i (dec (count times))))
      (if-not (:start rule)
        (if (neg? i) [initial initial] [(nth offsets i) (nth standards i)])
        (let [year (year-of t) all (mapcat #(rule-transitions rule %) [(dec year) year (inc year)])
              [_ o s] (last (take-while #(<= (first %) t) all))]
          [o s]))
      (neg? i) [initial initial]
      :else [(nth offsets i) (nth standards i)])))

(defn- transition-after
  "[time before after] of the next transition that changes the offset after a second, or nil."
  [{:keys [times offsets initial rule] :as data} t]
  (loop [i (inc (last-before times t))]
    (if (< i (count times))
      (let [before (if (zero? i) initial (nth offsets (dec i))) after (nth offsets i)]
        (if (= before after) (recur (inc i)) [(nth times i) before after]))
      (when (:start rule)
        (let [year (year-of t) from (max t (or (peek times) Long/MIN_VALUE))]
          (when (< year 999999999)
            (when-let [[at o] (first (filter #(> (first %) from) (mapcat #(rule-transitions rule %) [year (inc year) (+ 2 year)])))]
              [at (first (state-at data (dec at))) o])))))))

(defn- transition-before [{:keys [times offsets initial rule] :as data} t]
  (let [end (peek times)]
    (or (when (and (:start rule) end (> t end))
          (let [year (year-of t)]
            (when-let [[at o] (last (filter #(< end (first %) t) (mapcat #(rule-transitions rule %) [(dec year) year (inc year)])))]
              [at (first (state-at data (dec at))) o])))
        (loop [i (last-before times (dec t))]
          (when-not (neg? i)
            (let [before (if (zero? i) initial (nth offsets (dec i))) after (nth offsets i)]
              (if (= before after) (recur (dec i)) [(nth times i) before after])))))))

(defn- transition-around
  "The transition [time before after] in whose gap or overlap a local second is, or nil."
  [data local]
  (loop [t (- local 172800)]
    (when-let [[at before after :as found] (transition-after data t)]
      (when (<= at (+ local 172800))
        (if (and (<= (+ at (min before after)) local) (< local (+ at (max before after))))
          found
          (recur at))))))

;; -- rules and transitions ---------------------------------------------------------------

(defn- ofs [seconds] (ZoneOffset/ofTotalSeconds seconds))
(defn- secs [z] (impl/field z :secs))
(defn offset? [x] (= :spool.time/zone-offset (impl/type-of x)))
(defn- type? [kind x] (= kind (impl/type-of x)))

(defn- fixed [seconds] {:times [] :offsets [] :standards [] :initial seconds})
(defn- rules [id data] (impl/value :spool.time/zone-rules {:id id :data data}))
(defn- data-of [r] (impl/field r :data))
(defn- fixed? [r] (let [{:keys [times rule]} (data-of r)] (and (empty? times) (nil? (:start rule)))))

(defn- local-seconds [dt] (+ (* 86400 (l/ldt-epoch-day dt)) (quot (l/ldt-nod dt) u/nanos-per-sec)))
(defn- from-local-seconds
  ([s] (from-local-seconds s 0))
  ([s nano] (l/local-dt (u/floor-div s 86400) (+ (* u/nanos-per-sec (u/floor-mod s 86400)) nano))))

(defn- transition [[at before after]] (impl/value :spool.time/zone-offset-transition {:at at :before before :after after}))
(defn- gap? [x] (> (impl/field x :after) (impl/field x :before)))
(defn- before-local [x] (from-local-seconds (+ (impl/field x :at) (impl/field x :before))))
(defn- after-local [x] (from-local-seconds (+ (impl/field x :at) (impl/field x :after))))
(defn- transition-string [x]
  (str "Transition[" (if (gap? x) "Gap" "Overlap") " at " (before-local x) (ofs (impl/field x :before)) " to " (ofs (impl/field x :after)) "]"))
(defn- transition-key [x] [(impl/field x :at) (impl/field x :before) (impl/field x :after)])

(impl/register-type! :spool.time/zone-offset-transition
  {:eq #(= (transition-key %1) (transition-key %2)) :hash #(hash (transition-key %)) :str transition-string
   :cmp #(compare (impl/field %1 :at) (impl/field %2 :at)) :class "java.time.zone.ZoneOffsetTransition"
   :classes #{"java.time.zone.ZoneOffsetTransition" "ZoneOffsetTransition" "java.lang.Comparable" "Comparable"}})

(defn- valid-offsets [r local]
  (if-let [[_ before after] (transition-around (data-of r) local)]
    (if (> after before) [] [(ofs before) (ofs after)])
    [(ofs (first (state-at (data-of r) (- local (first (state-at (data-of r) (- local 86400)))))))]))

(__register-class-methods! :spool.time/zone-offset-transition
  {"getInstant" (fn [x] (i/instant (* u/nanos-per-sec (impl/field x :at)))) "toEpochSecond" #(impl/field % :at)
   "getDateTimeBefore" before-local "getDateTimeAfter" after-local
   "getOffsetBefore" #(ofs (impl/field % :before)) "getOffsetAfter" #(ofs (impl/field % :after))
   "getDuration" (fn [x] (java.time.Duration/ofSeconds (- (impl/field x :after) (impl/field x :before))))
   "isGap" gap? "isOverlap" (complement gap?) "toString" transition-string "compareTo" compare
   "isValidOffset" (fn [x z] (and (not (gap? x)) (or (= (secs z) (impl/field x :before)) (= (secs z) (impl/field x :after)))))})

(defn- epoch-second [instant] (u/floor-div (i/inst-nanos (required "instant" instant)) u/nanos-per-sec))
(defn- rules-string [r]
  (str "ZoneRules[currentStandardOffset=" (ofs (second (state-at (data-of r) (quot (System/currentTimeMillis) 1000)))) "]"))

(impl/register-type! :spool.time/zone-rules
  {:eq #(= (data-of %1) (data-of %2)) :hash #(hash (data-of %)) :str rules-string :cmp nil
   :classes #{"java.time.zone.ZoneRules" "ZoneRules"}})

(defn- all-transitions [{:keys [times offsets initial]}]
  (into [] (keep-indexed (fn [i at] (let [before (if (zero? i) initial (nth offsets (dec i))) after (nth offsets i)]
                                      (when (not= before after) (transition [at before after]))))) times))

(__register-class-methods! :spool.time/zone-rules
  {"getOffset" (fn [r x]
                 (if (type? :spool.time/local-date-time x)
                   (let [s (local-seconds x)]
                     (if-let [[_ before] (transition-around (data-of r) s)] (ofs before) (first (valid-offsets r s))))
                   (ofs (first (state-at (data-of r) (epoch-second x))))))
   "getValidOffsets" (fn [r x] (valid-offsets r (local-seconds x)))
   "isValidOffset" (fn [r x z] (boolean (some #(= z %) (valid-offsets r (local-seconds x)))))
   "getTransition" (fn [r x] (some-> (transition-around (data-of r) (local-seconds x)) transition))
   "nextTransition" (fn [r x] (some-> (transition-after (data-of r) (epoch-second x)) transition))
   "previousTransition" (fn [r x] (let [n (i/inst-nanos x) s (epoch-second x)]
                                    (some-> (transition-before (data-of r) (if (zero? (u/floor-mod n u/nanos-per-sec)) s (inc s))) transition)))
   "getTransitions" (fn [r] (all-transitions (data-of r)))
   "getTransitionRules" (fn [_] (throw (UnsupportedOperationException. "ZoneRules.getTransitionRules is not in Spool; nextTransition gives each transition")))
   "getStandardOffset" (fn [r x] (ofs (second (state-at (data-of r) (epoch-second x)))))
   "getDaylightSavings" (fn [r x] (let [[o s] (state-at (data-of r) (epoch-second x))] (java.time.Duration/ofSeconds (- o s))))
   "isDaylightSavings" (fn [r x] (let [[o s] (state-at (data-of r) (epoch-second x))] (not= o s)))
   "isFixedOffset" fixed? "toString" rules-string})

;; -- zones -------------------------------------------------------------------------------------

(defn- zone-id [z] (if (offset? z) (str z) (impl/field z :id)))
(defn zone? [x] (or (offset? x) (type? :spool.time/zone-id x)))
(defn zone-rules [z] (or (impl/field z :rules) (rules nil (fixed (secs z)))))

(impl/register-type! :spool.time/zone-id
  {:eq #(= (zone-id %1) (zone-id %2)) :hash #(.hashCode ^String (zone-id %)) :str zone-id :cmp nil :class "java.time.ZoneRegion"
   :classes #{"java.time.ZoneRegion" "ZoneRegion" "java.time.ZoneId" "ZoneId"}})

(defn- region [id data] (impl/value :spool.time/zone-id {:id id :rules (rules id data)}))

(defn- prefixed [prefix z] (region (if (zero? (secs z)) prefix (str prefix z)) (fixed (secs z))))

(defn zone-of [id]
  (required "zoneId" id)
  (let [[_ prefix more] (re-matches #"(UTC|GMT|UT)([+-].*)?" id)]
    (cond
      (or (<= (count id) 1) (#{\+ \-} (first id))) (ZoneOffset/of id)
      (and prefix (nil? more)) (region id (fixed 0))
      prefix (try (prefixed prefix (ZoneOffset/of more))
                  (catch java.time.DateTimeException e
                    (throw (date-time-exception (str "Invalid ID for offset-based ZoneId: " id) e))))
      (not (re-matches #"[A-Za-z][A-Za-z0-9~/._+-]+" id)) (throw (date-time-exception (str "Invalid ID for region-based ZoneId, invalid format: " id)))
      :else (region id (or (zone-data id) (throw (host/throwable "java.time.zone.ZoneRulesException" (str "Unknown time-zone ID: " id))))))))

(defn region-named "The zone of the database with that name, or nil." [id] (when-let [data (zone-data id)] (region id data)))

(def ^:private short-ids
  {"ACT" "Australia/Darwin" "AET" "Australia/Sydney" "AGT" "America/Argentina/Buenos_Aires" "ART" "Africa/Cairo" "AST" "America/Anchorage"
   "BET" "America/Sao_Paulo" "BST" "Asia/Dhaka" "CAT" "Africa/Harare" "CNT" "America/St_Johns" "CST" "America/Chicago" "CTT" "Asia/Shanghai"
   "EAT" "Africa/Addis_Ababa" "ECT" "Europe/Paris" "IET" "America/Indiana/Indianapolis" "IST" "Asia/Kolkata" "JST" "Asia/Tokyo" "MIT" "Pacific/Apia"
   "NET" "Asia/Yerevan" "NST" "Pacific/Auckland" "PLT" "Asia/Karachi" "PNT" "America/Phoenix" "PRT" "America/Puerto_Rico" "PST" "America/Los_Angeles"
   "SST" "Pacific/Guadalcanal" "VST" "Asia/Ho_Chi_Minh" "EST" "-05:00" "MST" "-07:00" "HST" "-10:00"})

(defn- listed-ids []
  (let [root (io/file @directory) skip (inc (count (.getPath root)))]
    (into #{} (for [id (concat (keys @links) (for [^java.io.File f (file-seq root) :when (.isFile f)] (subs (.getPath f) skip)))
                    :when (and id (re-matches #"[A-Z][A-Za-z0-9/_+-]*" id) (not (re-find #"^(posix|right)/|^Factory$|\.|^(EST|MST|HST|ROC)$|^leap" id)))]
                id))))

(def ^:private lower-ids (delay (into {} (map (juxt str/lower-case identity)) (listed-ids))))
(defn exact-id "The name of a zone as it is written, from one in letters of any case." [id] (get @lower-ids (str/lower-case id) id))

(defn- unobtainable [what x] (date-time-exception (str "Unable to obtain " what " from TemporalAccessor: " x " of type " (.getName (class x)))))
(defn- supports? [x f] (.isSupported ^java.time.temporal.TemporalAccessor x f))
(def ^:private offset-seconds (e/chrono-field "OFFSET_SECONDS"))
(def ^:private instant-seconds (e/chrono-field "INSTANT_SECONDS"))

(defn zone-in
  "The zone of a temporal, or if there is none its offset, or nil. What it has under
  region is asked first."
  [x]
  (cond (nil? x) nil
        (impl/jt? x) (case (impl/type-of x)
                       :spool.time/zoned-date-time (impl/field x :zone)
                       (:spool.time/offset-date-time :spool.time/offset-time) (impl/field x :offset)
                       (:spool.time/zone-offset :spool.time/zone-id) x
                       :spool.time/parsed (impl/field x :zone)
                       nil)
        :else (.query ^java.time.temporal.TemporalAccessor x (java.time.temporal.TemporalQueries/zone))))

(defn- offset-in [x]
  (cond (offset? x) x
        (type? :spool.time/zoned-date-time x) (impl/field x :offset)
        (supports? x offset-seconds) (ofs (.get ^java.time.temporal.TemporalAccessor x offset-seconds))))

(defn system-zone [] (zone-of (.getID (java.util.TimeZone/getDefault))))

(statics! "java.time.ZoneId"
  {"of" (fn ([id] (zone-of id)) ([id aliases] (required "zoneId" id) (required "aliasMap" aliases) (zone-of (get aliases id id))))
   "SHORT_IDS" short-ids
   "systemDefault" system-zone
   "getAvailableZoneIds" (let [ids (delay (listed-ids))] (fn [] (java.util.HashSet. ^java.util.Collection @ids)))
   "from" (fn [x] (or (zone-in (required "temporal" x)) (when (supports? x offset-seconds) (offset-in x)) (throw (unobtainable "ZoneId" x))))
   "ofOffset" (fn [prefix z]
                (required "prefix" prefix) (required "offset" z)
                (cond (= "" prefix) z
                      (#{"GMT" "UTC" "UT"} prefix) (prefixed prefix z)
                      :else (throw (IllegalArgumentException. (str "prefix should be GMT, UTC or UT, is: " prefix)))))})
(statics! "java.time.ZoneOffset" {"from" (fn [x] (or (offset-in (required "temporal" x)) (throw (unobtainable "ZoneOffset" x))))})

(defn- abbreviation
  "The abbreviation in the database for the time that a zone has now: its summer time or the
  other. It is nil if that is only a number."
  [z summer]
  (let [{:keys [rule names summer-names]} (data-of (zone-rules z)) [standard-name summer-name] (:names rule)
        s (if summer (or summer-name (first summer-names)) (or standard-name (first names)))]
    (when (and s (re-matches #"[A-Za-z]+" s)) s)))

(defn zone-name
  "A name of a zone: at a time, or without regard to it if that is nil."
  [z full? epoch-second locale]
  (if (offset? z) (str z)
      (let [[o standard] (when epoch-second (state-at (data-of (zone-rules z)) epoch-second))
            summer (not= o standard)
            ;; Java names standard time and summer time without regard to what they were called then.
            at (or (when epoch-second
                     (some #(let [[o s] (state-at (data-of (zone-rules z)) %)] (when (= summer (not= o s)) %)) [1705276800 1721001600]))
                   epoch-second 0)
            pattern (cond epoch-second (if full? "zzzz" "z") full? "vvvv" :else "v")]
        ;; The formats of the host know the short names of the United States and Canada.
        (if (or full? (#{"en" "en_US" "en_CA"} (str locale)))
          (let [f (java.text.SimpleDateFormat. pattern ^java.util.Locale locale)]
            (.setTimeZone f (java.util.TimeZone/getTimeZone ^String (zone-id z)))
            (.format f (java.util.Date. (long (* 1000 at)))))
          (or (abbreviation z summer)
              (if o (str "GMT" (when-not (zero? o) (ofs o))) (zone-id z)))))))

(def ^:private zone-methods
  {"getId" zone-id "getRules" zone-rules "toString" zone-id
   "normalized" (fn [z] (let [r (zone-rules z)] (if (and (not (offset? z)) (fixed? r)) (ofs (first (state-at (data-of r) 0))) z)))
   "getDisplayName" (fn [z style locale] (zone-name z (str/starts-with? (str style) "FULL") nil locale))
   "equals" #(= %1 %2) "hashCode" hash})
(__register-class-methods! :spool.time/zone-id zone-methods)
(__register-class-methods! :spool.time/zone-offset
  (assoc (dissoc zone-methods "getId" "toString") "query" (fn [z q] (.queryFrom ^java.time.temporal.TemporalQuery q z))
         "adjustInto" (fn [z x] (.with ^java.time.temporal.Temporal x offset-seconds (long (secs z))))))

;; -- zoned times --------------------------------------------------------------------------------
;; ZonedDateTime, OffsetDateTime and OffsetTime are a local value with its offset. What they
;; have in common is made from how each goes back to its own type after a change of either.

(defn- local [x] (impl/field x :local))
(defn- offset-of [x] (impl/field x :offset))
(defn- zone-field [x] (impl/field x :zone))

(defn- zoned* [dt z zone] (impl/value :spool.time/zoned-date-time {:local dt :offset z :zone zone}))

(defn zoned
  "The ZonedDateTime of a local time: in a gap it moves on by the length of that, and in an
  overlap it has the preferred offset or the first."
  [dt zone preferred]
  (required "localDateTime" dt)
  (required "zone" zone)
  (if (offset? zone) (zoned* dt zone zone)
      (let [data (data-of (zone-rules zone)) s (local-seconds dt)]
        (if-let [[_ before after] (transition-around data s)]
          (if (> after before)
            (zoned* (l/ldt-plus-nanos dt (* (- after before) u/nanos-per-sec)) (ofs after) zone)
            (zoned* dt (if (and preferred (= after (secs preferred))) preferred (ofs before)) zone))
          (zoned* dt (first (valid-offsets (zone-rules zone) s)) zone)))))

(defn zoned-at
  "The ZonedDateTime at a time of the epoch."
  [seconds nano zone]
  (required "zone" zone)
  (let [o (if (offset? zone) (secs zone) (first (state-at (data-of (zone-rules zone)) seconds)))]
    (zoned* (from-local-seconds (+ seconds o) nano) (ofs o) zone)))

(defn- seconds-of [x] (- (local-seconds (local x)) (secs (offset-of x))))
(defn- nano-of [x] (l/lt-nano (l/ldt-nod (local x))))
(defn- nanos-of [x] (+ (* u/nanos-per-sec (seconds-of x)) (nano-of x)))
(defn- at-nanos [n zone] (zoned-at (u/floor-div n u/nanos-per-sec) (u/floor-mod n u/nanos-per-sec) zone))

(defn- date-unit? [unit] (.isDateBased ^java.time.temporal.TemporalUnit unit))
(defn- unit [n] (e/chrono-unit n))

;; kind -> [rebuild after a change of the local value, plus nanoseconds]
(def ^:private kinds
  {:spool.time/zoned-date-time [(fn [x dt] (zoned dt (zone-field x) (offset-of x))) (fn [x n] (at-nanos (+ (nanos-of x) n) (zone-field x)))]
   :spool.time/offset-date-time [(fn [x dt] (offset/with-offset dt (offset-of x))) (fn [x n] (offset/with-offset (l/ldt-plus-nanos (local x) n) (offset-of x)))]
   :spool.time/offset-time [(fn [x lt] (impl/value :spool.time/offset-time {:local lt :offset (offset-of x)}))
                            (fn [x n] (impl/value :spool.time/offset-time {:local (l/lt-plus (local x) n) :offset (offset-of x)}))]})
(defn- rebuild [x new-local] ((first (kinds (impl/type-of x))) x new-local))
(defn- plus-nanos [x n] ((second (kinds (impl/type-of x))) x n))
(defn- offset-time? [x] (type? :spool.time/offset-time x))

(defn- plus-unit [x n unit]
  (cond (not (type? :spool.time/chrono-unit unit)) (.addTo ^java.time.temporal.TemporalUnit unit x (long n))
        (date-unit? unit) (if (offset-time? x) (throw (host/throwable "java.time.temporal.UnsupportedTemporalTypeException" (str "Unsupported unit: " unit)))
                              (rebuild x (.plus ^java.time.temporal.Temporal (local x) (long n) unit)))
        (= "FOREVER" (e/cu-name unit)) (throw (host/throwable "java.time.temporal.UnsupportedTemporalTypeException" "Unsupported unit: Forever"))
        :else (plus-nanos x (* n (u/chrono-unit-nanos (e/cu-name unit))))))

(defn- plus-amount [x amount sign]
  (cond (a/dur? amount) (plus-nanos x (* sign (a/dur-total-nanos amount)))
        (type? :spool.time/period amount) (rebuild x (if (pos? sign) (.plus ^java.time.temporal.Temporal (local x) amount) (.minus ^java.time.temporal.Temporal (local x) amount)))
        (pos? sign) (.addTo ^java.time.temporal.TemporalAmount (required "amountToAdd" amount) x)
        :else (.subtractFrom ^java.time.temporal.TemporalAmount (required "amountToSubtract" amount) x)))

(defn- field-name [f] (when (type? :spool.time/chrono-field f) (e/cf-name f)))

(defn- get-long [x f]
  (case (field-name f)
    "OFFSET_SECONDS" (secs (offset-of x))
    "INSTANT_SECONDS" (if (offset-time? x) (t/unsupported-field! "INSTANT_SECONDS") (seconds-of x))
    nil (.getFrom ^java.time.temporal.TemporalField f x)
    (.getLong ^java.time.temporal.TemporalAccessor (local x) f)))
(defn- get-int [x f]
  (if (and (= "INSTANT_SECONDS" (field-name f)) (not (offset-time? x)))
    (throw (host/throwable "java.time.temporal.UnsupportedTemporalTypeException" "Invalid field 'InstantSeconds' for get() method, use getLong() instead"))
    (if (field-name f) (let [v (get-long x f)]
                         (if (contains? #{"NANO_OF_DAY" "MICRO_OF_DAY" "EPOCH_DAY" "PROLEPTIC_MONTH"} (field-name f))
                           (.get ^java.time.temporal.TemporalAccessor (local x) f) v))
        (get-long x f))))

(defn- with-offset-kept
  "X with another offset and the same local value."
  [x z]
  (case (impl/type-of x)
    :spool.time/zoned-date-time (if (and (not= z (offset-of x)) (some #(= z %) (valid-offsets (zone-rules (zone-field x)) (local-seconds (local x)))))
                                  (zoned* (local x) z (zone-field x)) x)
    :spool.time/offset-date-time (offset/with-offset (local x) z)
    (impl/value :spool.time/offset-time {:local (local x) :offset z})))

(defn- with-field [x f v]
  (case (field-name f)
    "OFFSET_SECONDS" (with-offset-kept x (ofs v))
    "INSTANT_SECONDS" (case (impl/type-of x)
                        :spool.time/zoned-date-time (zoned-at v (nano-of x) (zone-field x))
                        :spool.time/offset-date-time (offset/with-offset (from-local-seconds (+ v (secs (offset-of x))) (nano-of x)) (offset-of x))
                        (t/unsupported-field! "INSTANT_SECONDS"))
    nil (.adjustInto ^java.time.temporal.TemporalField f x (long v))
    (rebuild x (.with ^java.time.temporal.Temporal (local x) f (long v)))))

(declare odt->zoned)
(defn- with-adjuster [x adjuster]
  (case (impl/type-of adjuster)
    :spool.time/local-date (rebuild x (l/ldt-combine adjuster (l/ldt-time (local x))))
    :spool.time/local-time (rebuild x (if (offset-time? x) adjuster (l/ldt-combine (l/ldt-date (local x)) adjuster)))
    :spool.time/local-date-time (rebuild x adjuster)
    :spool.time/zone-offset (with-offset-kept x adjuster)
    :spool.time/instant (at-nanos (i/inst-nanos adjuster) (or (zone-field x) (offset-of x)))
    :spool.time/offset-date-time (if (type? :spool.time/zoned-date-time x) (zoned (local adjuster) (zone-field x) (offset-of adjuster)) adjuster)
    :spool.time/temporal-adjuster (rebuild x (.with ^java.time.temporal.Temporal (local x) adjuster))
    (.adjustInto ^java.time.temporal.TemporalAdjuster (required "adjuster" adjuster) x)))

(defn- same-kind [x other]
  (cond (= (impl/type-of x) (impl/type-of other)) other
        (type? :spool.time/zoned-date-time x) (java.time.ZonedDateTime/from other)
        (type? :spool.time/offset-date-time x) (java.time.OffsetDateTime/from other)
        :else (java.time.OffsetTime/from other)))
(defn- time-nanos [x] (- (l/lt-nano-of-day (local x)) (* u/nanos-per-sec (secs (offset-of x)))))
(defn- until [x other unit]
  (let [other (same-kind x other)]
    (cond (not (type? :spool.time/chrono-unit unit)) (.between ^java.time.temporal.TemporalUnit unit x other)
          (offset-time? x) (quot (- (time-nanos other) (time-nanos x)) (u/chrono-unit-nanos (e/cu-name unit)))
          (date-unit? unit) (.until ^java.time.temporal.Temporal (local x)
                                    (local (if (type? :spool.time/zoned-date-time x)
                                             (at-nanos (nanos-of other) (zone-field x))
                                             (offset/with-offset (l/ldt-plus-nanos (local other) (* u/nanos-per-sec (- (secs (offset-of x)) (secs (offset-of other))))) (offset-of x)))) unit)
          :else (u/exact (quot (- (nanos-of other) (nanos-of x)) (u/chrono-unit-nanos (e/cu-name unit)))))))

(defn- supported? [x f]
  (cond (nil? f) false
        (type? :spool.time/chrono-field f) (or (= "OFFSET_SECONDS" (e/cf-name f)) (and (= "INSTANT_SECONDS" (e/cf-name f)) (not (offset-time? x))) (.isSupported ^java.time.temporal.TemporalAccessor (local x) f))
        (type? :spool.time/chrono-unit f) (.isSupported ^java.time.temporal.Temporal (local x) f)
        :else (.isSupportedBy f x)))

(defn- range-of [x f]
  (case (field-name f) "OFFSET_SECONDS" (e/value-range -64800 -64800 64800 64800) "INSTANT_SECONDS" (e/value-range Long/MIN_VALUE Long/MIN_VALUE Long/MAX_VALUE Long/MAX_VALUE)
        nil (.rangeRefinedBy ^java.time.temporal.TemporalField f x)
        (.range ^java.time.temporal.TemporalAccessor (local x) f)))

(defn- delegate [name] (fn [x] (clojure.lang.Reflector/invokeInstanceMethod (local x) name (object-array 0))))
(defn- number [n] (u/->long n))

(defn- common [time?]
  (let [fields (concat ["Hour" "Minute" "Second" "Nano"] (when-not time? ["Year" "Month" "DayOfMonth" "DayOfYear"]))]
    (merge
      (into {} (map (fn [n] [(str "get" n) (delegate (str "get" n))])) (concat fields (when-not time? ["MonthValue" "DayOfWeek"])))
      (into {} (map (fn [n] [(str "with" n) (fn [x v] (rebuild x (clojure.lang.Reflector/invokeInstanceMethod (local x) (str "with" n) (object-array [(number v)]))))])) fields)
      (into {} (mapcat (fn [[n u]] [[(str "plus" n) (fn [x v] (plus-unit x (number v) (unit u)))] [(str "minus" n) (fn [x v] (plus-unit x (- (number v)) (unit u)))]]))
            (concat [["Hours" "HOURS"] ["Minutes" "MINUTES"] ["Seconds" "SECONDS"] ["Nanos" "NANOS"]]
                    (when-not time? [["Days" "DAYS"] ["Weeks" "WEEKS"] ["Months" "MONTHS"] ["Years" "YEARS"]])))
      {"getOffset" offset-of "format" (fn [x f] (.format ^java.time.format.DateTimeFormatter (required "formatter" f) x))
       "plus" (fn ([x amount] (plus-amount x amount 1)) ([x n unit] (plus-unit x (number n) unit)))
       "minus" (fn ([x amount] (plus-amount x amount -1)) ([x n unit] (plus-unit x (- (number n)) unit)))
       "with" (fn ([x adjuster] (with-adjuster x adjuster)) ([x f v] (with-field x f (number v))))
       "get" get-int "getLong" get-long "isSupported" supported? "range" range-of "until" until
       "truncatedTo" (fn [x unit] (rebuild x (.truncatedTo (local x) unit)))
       "query" (fn [x q] (.queryFrom ^java.time.temporal.TemporalQuery q x))
       "equals" #(= %1 %2) "hashCode" hash "compareTo" compare}
      (when-not time?
        {"toEpochSecond" seconds-of "toInstant" #(i/instant (nanos-of %)) "toLocalDateTime" local
         "toLocalDate" #(l/ldt-date (local %)) "toLocalTime" #(l/ldt-time (local %))
         "isBefore" #(< (nanos-of %1) (nanos-of %2)) "isAfter" #(> (nanos-of %1) (nanos-of %2)) "isEqual" #(= (nanos-of %1) (nanos-of %2))}))))

(defn- zoned-string [x] (str (local x) (offset-of x) (when-not (offset? (zone-field x)) (str "[" (zone-field x) "]"))))

(impl/register-type! :spool.time/zoned-date-time
  {:eq #(and (= (local %1) (local %2)) (= (offset-of %1) (offset-of %2)) (= (zone-field %1) (zone-field %2)))
   :hash #(hash [(local %) (offset-of %) (zone-field %)]) :str zoned-string
   :cmp (fn [a b] (let [c (compare (seconds-of a) (seconds-of b)) c (if (zero? c) (- (nano-of a) (nano-of b)) c) c (if (zero? c) (compare (local a) (local b)) c)]
                    (if (zero? c) (compare (zone-id (zone-field a)) (zone-id (zone-field b))) c)))
   :classes #{"java.time.ZonedDateTime" "ZonedDateTime" "java.time.chrono.ChronoZonedDateTime" "java.time.temporal.TemporalAccessor" "TemporalAccessor"
              "java.time.temporal.Temporal" "Temporal" "java.lang.Comparable" "Comparable"}})

(__register-class-methods! :spool.time/zoned-date-time
  (merge (common false)
    {"getZone" zone-field "toString" zoned-string
     "toOffsetDateTime" #(offset/with-offset (local %) (offset-of %))
     "withZoneSameInstant" (fn [x z] (zoned-at (seconds-of x) (nano-of x) z))
     "withZoneSameLocal" (fn [x z] (zoned (local x) z (offset-of x)))
     "withFixedOffsetZone" (fn [x] (zoned* (local x) (offset-of x) (offset-of x)))
     "withEarlierOffsetAtOverlap" (fn [x] (if-let [[_ before after] (transition-around (data-of (zone-rules (zone-field x))) (local-seconds (local x)))]
                                            (if (< after before) (zoned* (local x) (ofs before) (zone-field x)) x) x))
     "withLaterOffsetAtOverlap" (fn [x] (if-let [[_ before after] (transition-around (data-of (zone-rules (zone-field x))) (local-seconds (local x)))]
                                          (if (< after before) (zoned* (local x) (ofs after) (zone-field x)) x) x))}))

(__register-class-methods! :spool.time/offset-date-time
  (merge (common false)
    {"toOffsetTime" (fn [x] (impl/value :spool.time/offset-time {:local (l/ldt-time (local x)) :offset (offset-of x)}))
     "toZonedDateTime" (fn [x] (zoned* (local x) (offset-of x) (offset-of x)))
     "atZoneSameInstant" (fn [x z] (zoned-at (seconds-of x) (nano-of x) z))
     "atZoneSimilarLocal" (fn [x z] (zoned (local x) z (offset-of x)))
     "withOffsetSameInstant" (fn [x z] (offset/with-offset (from-local-seconds (+ (seconds-of x) (secs z)) (nano-of x)) z))
     "withOffsetSameLocal" with-offset-kept
     "adjustInto" (fn [x other] (.with (.with (.with ^java.time.temporal.Temporal other (e/chrono-field "EPOCH_DAY") (long (l/ldt-epoch-day (local x))))
                                              (e/chrono-field "NANO_OF_DAY") (long (l/ldt-nod (local x)))) offset-seconds (long (secs (offset-of x)))))}))

(defn- offset-time [lt z] (impl/value :spool.time/offset-time {:local (required "time" lt) :offset (required "offset" z)}))
(impl/register-type! :spool.time/offset-time
  {:eq #(and (= (local %1) (local %2)) (= (offset-of %1) (offset-of %2))) :hash #(hash [(local %) (offset-of %)]) :str #(str (local %) (offset-of %))
   :cmp (fn [a b] (let [c (compare (time-nanos a) (time-nanos b))] (if (zero? c) (compare (local a) (local b)) c)))
   :classes #{"java.time.OffsetTime" "OffsetTime" "java.time.temporal.TemporalAccessor" "TemporalAccessor" "java.time.temporal.Temporal" "Temporal"
              "java.time.temporal.TemporalAdjuster" "TemporalAdjuster" "java.lang.Comparable" "Comparable"}})
(__register-class-methods! :spool.time/offset-time
  (merge (common true)
    {"toLocalTime" local "toString" #(str (local %) (offset-of %))
     "isBefore" #(< (time-nanos %1) (time-nanos %2)) "isAfter" #(> (time-nanos %1) (time-nanos %2)) "isEqual" #(= (time-nanos %1) (time-nanos %2))
     "withOffsetSameLocal" with-offset-kept
     "withOffsetSameInstant" (fn [x z] (offset-time (l/lt-plus (local x) (* u/nanos-per-sec (- (secs z) (secs (offset-of x))))) z))
     "atDate" (fn [x d] (offset/with-offset (l/ldt-combine d (local x)) (offset-of x)))
     "adjustInto" (fn [x other] (.with (.with ^java.time.temporal.Temporal other (e/chrono-field "NANO_OF_DAY") (long (l/lt-nano-of-day (local x)))) offset-seconds (long (secs (offset-of x)))))}))

;; -- clocks ----------------------------------------------------------------------------------------

(defn- clock [fields] (impl/value :spool.time/clock fields))
(defn clock? [x] (type? :spool.time/clock x))
(defn- clock-zone [c] (impl/field c :zone))
(defn- system-nanos []
  (i/host-now))
(defn clock-nanos [c]
  (cond (nil? c) (system-nanos)
        (clock? c) (case (impl/field c :kind)
                     :system (system-nanos)
                     :fixed (i/inst-nanos (impl/field c :instant))
                     :offset (+ (clock-nanos (impl/field c :base)) (impl/field c :nanos))
                     :tick (let [n (clock-nanos (impl/field c :base)) by (impl/field c :nanos)] (- n (u/floor-mod n by))))
        :else (i/inst-nanos (.instant ^java.time.InstantSource c))))
(defn- clock-string [c]
  (case (impl/field c :kind)
    :system (str "SystemClock[" (clock-zone c) "]")
    :fixed (str "FixedClock[" (impl/field c :instant) "," (clock-zone c) "]")
    :offset (str "OffsetClock[" (impl/field c :base) "," (java.time.Duration/ofNanos (impl/field c :nanos)) "]")
    :tick (str "TickClock[" (impl/field c :base) "," (java.time.Duration/ofNanos (impl/field c :nanos)) "]")))
(defn- clock-key [c] [(impl/field c :kind) (clock-zone c) (impl/field c :instant) (impl/field c :base) (impl/field c :nanos)])
(defn- clock-with-zone [c zone]
  (let [base (impl/field c :base)]
    (clock {:kind (impl/field c :kind) :zone zone :instant (impl/field c :instant) :nanos (impl/field c :nanos) :base (when base (clock-with-zone base zone))})))
(impl/register-type! :spool.time/clock
  {:eq #(= (clock-key %1) (clock-key %2)) :hash #(hash (clock-key %)) :str clock-string :cmp nil
   :classes #{"java.time.Clock" "Clock" "java.time.InstantSource" "InstantSource"}})
(__register-class-methods! :spool.time/clock
  {"instant" #(i/instant (clock-nanos %)) "millis" #(u/floor-div (clock-nanos %) 1000000) "getZone" clock-zone "toString" clock-string
   "withZone" (fn [c zone] (clock-with-zone c (required "zone" zone))) "equals" #(= %1 %2) "hashCode" hash})

(defn- system [zone] (clock {:kind :system :zone (required "zone" zone)}))
(defn- tick [base by]
  (let [n (a/dur-total-nanos by)]
    (cond (neg? n) (throw (IllegalArgumentException. "Tick duration must not be negative"))
          (not (or (zero? (rem n 1000000)) (zero? (rem 1000000000 n)))) (throw (IllegalArgumentException. "Invalid tick duration"))
          (<= n 1) base
          :else (clock {:kind :tick :zone (clock-zone base) :base base :nanos n}))))
(statics! "java.time.Clock"
  {"systemUTC" #(system ZoneOffset/UTC) "systemDefaultZone" #(system (system-zone)) "system" system
   "fixed" (fn [x zone] (clock {:kind :fixed :instant (required "fixedInstant" x) :zone (required "zone" zone)}))
   "offset" (fn [c d] (if (zero? (a/dur-total-nanos d)) c (clock {:kind :offset :zone (clock-zone c) :base c :nanos (a/dur-total-nanos d)})))
   "tick" tick "tickMillis" #(tick (system %) (java.time.Duration/ofMillis 1)) "tickSeconds" #(tick (system %) (java.time.Duration/ofSeconds 1))
   "tickMinutes" #(tick (system %) (java.time.Duration/ofMinutes 1))})
(statics! "java.time.InstantSource" {"system" #(system ZoneOffset/UTC)})

;; -- what takes a zone or a clock ------------------------------------------------------------------

(defn- now
  "The ZonedDateTime of the arguments of a method now: none, a zone or a clock."
  ([] (now nil))
  ([x] (cond (nil? x) (at-nanos (system-nanos) (system-zone))
             (zone? x) (at-nanos (system-nanos) x)
             :else (at-nanos (clock-nanos x) (.getZone ^java.time.Clock x)))))
(defn- now-of [f] (fn ([] (f (now))) ([x] (f (now (required "zone" x))))))

(defn- from-parts
  "What F makes of a temporal, or the exception of Java that it can't be had from it."
  [what f]
  (fn [x] (required "temporal" x)
    (try (f x) (catch java.time.DateTimeException e
                 (throw (date-time-exception (str "Unable to obtain " what " from TemporalAccessor: " x " of type " (.getName (class x))) e))))))
(defn local-date-time-in [x] (java.time.LocalDateTime/of (java.time.LocalDate/from x) (java.time.LocalTime/from x)))

(statics! "java.time.ZonedDateTime"
  {"now" (now-of identity)
   "of" (fn ([dt zone] (zoned dt zone nil)) ([d lt zone] (zoned (java.time.LocalDateTime/of d lt) zone nil))
            ([y m d h minute s n zone] (zoned (java.time.LocalDateTime/of y m d h minute s n) zone nil)))
   "ofLocal" zoned
   "ofInstant" (fn ([x zone] (at-nanos (i/inst-nanos (required "instant" x)) zone))
                   ([dt z zone] (zoned-at (- (local-seconds dt) (secs z)) (l/lt-nano (l/ldt-nod dt)) zone)))
   "ofStrict" (fn [dt z zone]
                (let [valid (valid-offsets (zone-rules zone) (local-seconds dt))]
                  (cond (some #(= z %) valid) (zoned* dt z zone)
                        (empty? valid) (throw (date-time-exception (str "LocalDateTime '" dt "' does not exist in zone '" zone "' due to a gap in the local time-line, typically caused by daylight savings")))
                        :else (throw (date-time-exception (str "ZoneOffset '" z "' is not valid for LocalDateTime '" dt "' in zone '" zone "'"))))))
   "from" (from-parts "ZonedDateTime"
            (fn [x] (if (type? :spool.time/zoned-date-time x) x
                        (let [zone (java.time.ZoneId/from x)]
                          (if (supports? x instant-seconds)
                            (zoned-at (.getLong ^java.time.temporal.TemporalAccessor x instant-seconds) (.get ^java.time.temporal.TemporalAccessor x (e/chrono-field "NANO_OF_SECOND")) zone)
                            (zoned (local-date-time-in x) zone nil))))))})

(statics! "java.time.OffsetDateTime"
  {"now" (now-of #(offset/with-offset (local %) (offset-of %)))
   "ofInstant" (fn [x zone] (let [z (at-nanos (i/inst-nanos (required "instant" x)) zone)] (offset/with-offset (local z) (offset-of z))))
   "from" (from-parts "OffsetDateTime"
            (fn [x] (if (type? :spool.time/offset-date-time x) x
                        (let [z (java.time.ZoneOffset/from x)]
                          (if (and (supports? x (e/chrono-field "EPOCH_DAY")) (supports? x (e/chrono-field "NANO_OF_DAY")))
                            (offset/with-offset (local-date-time-in x) z)
                            (java.time.OffsetDateTime/ofInstant (java.time.Instant/from x) z))))))
   "MIN" (offset/with-offset java.time.LocalDateTime/MIN ZoneOffset/MAX) "MAX" (offset/with-offset java.time.LocalDateTime/MAX ZoneOffset/MIN)})

(statics! "java.time.OffsetTime"
  {"now" (now-of #(offset-time (l/ldt-time (local %)) (offset-of %)))
   "of" (fn ([lt z] (offset-time lt z)) ([h m s n z] (offset-time (java.time.LocalTime/of h m s n) z)))
   "ofInstant" (fn [x zone] (let [z (at-nanos (i/inst-nanos (required "instant" x)) zone)] (offset-time (l/ldt-time (local z)) (offset-of z))))
   "from" (from-parts "OffsetTime" #(if (offset-time? %) % (offset-time (java.time.LocalTime/from %) (java.time.ZoneOffset/from %))))
   "MIN" (offset-time java.time.LocalTime/MIN ZoneOffset/MAX) "MAX" (offset-time java.time.LocalTime/MAX ZoneOffset/MIN)})

(let [date #(l/ldt-date (local %)) at (fn [x zone] (at-nanos (i/inst-nanos (required "instant" x)) zone))]
  (statics! "java.time.LocalDate" {"now" (now-of date) "ofInstant" #(date (at %1 %2))})
  (statics! "java.time.LocalTime" {"now" (now-of #(l/ldt-time (local %))) "ofInstant" #(l/ldt-time (local (at %1 %2)))})
  (statics! "java.time.LocalDateTime" {"now" (now-of local) "ofInstant" #(local (at %1 %2))})
  (statics! "java.time.Year" {"now" (now-of #(java.time.Year/of (.getYear ^java.time.LocalDate (date %))))})
  (statics! "java.time.YearMonth" {"now" (now-of #(java.time.YearMonth/of (.getYear ^java.time.LocalDate (date %)) (.getMonthValue ^java.time.LocalDate (date %))))})
  (statics! "java.time.MonthDay" {"now" (now-of #(java.time.MonthDay/of (.getMonthValue ^java.time.LocalDate (date %)) (.getDayOfMonth ^java.time.LocalDate (date %))))})
  (statics! "java.time.Instant" {"now" (fn ([] (i/instant (system-nanos))) ([c] (i/instant (clock-nanos (required "clock" c)))))}))

(__register-class-methods! :spool.time/instant {"atZone" (fn [x zone] (at-nanos (i/inst-nanos x) zone))})
(__register-class-methods! :spool.time/local-date-time {"atZone" (fn [x zone] (zoned x zone nil))})
(__register-class-methods! :spool.time/local-time {"atOffset" offset-time})
(__register-class-methods! :spool.time/local-date
  {"atStartOfDay" (fn ([d] (l/ldt-combine d (l/local-time 0)))
                      ([d zone]
                       (let [dt (l/ldt-combine d (l/local-time 0)) found (when-not (offset? zone) (transition-around (data-of (zone-rules zone)) (local-seconds dt)))]
                         (if (and found (> (nth found 2) (second found)))
                           (zoned (after-local (transition found)) zone nil)
                           (zoned dt zone nil)))))})
(a/register-nanos! :spool.time/zoned-date-time nanos-of)
(a/register-nanos! :spool.time/offset-date-time nanos-of)
(a/register-nanos! :spool.time/offset-time time-nanos)
