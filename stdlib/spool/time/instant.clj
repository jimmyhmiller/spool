(ns spool.time.instant
  "Instant — a nanosecond count from the epoch on the UTC timeline. atZone/atOffset
  are added by the zone namespace."
  (:require [spool.time.impl :as impl]
            [spool.time.util :as u]
            [spool.time.enums :as e]
            [spool.time.local :as l]
            [spool.time.amount :as a]
            [spool.time.temporal :as t])
  (:refer-clojure :exclude [inst?]))

(def ^:private nps u/nanos-per-sec)

;; Instant allows one extra year at either end of the LocalDate range so
;; that any local date-time can be converted to UTC at any legal offset.
(def ^:private min-nanos (* (impl/days-from-civil -1000000000 1 1) u/nanos-per-day))
(def ^:private max-nanos (dec (* (impl/days-from-civil 1000000001 1 1) u/nanos-per-day)))

(defn instant [nanos]
  (when-not (<= min-nanos nanos max-nanos)
    (throw (spool.host/throwable "java.time.DateTimeException" "Instant exceeds minimum or maximum instant")))
  (impl/value :spool.time/instant {:nanos nanos}))
(defn inst-nanos [x] (impl/field x :nanos))
(defn inst? [x] (= :spool.time/instant (impl/type-of x)))

;; epoch nanos of ANY instant-like value. The #inst/Date layer keeps its own
;; instant representation, and tick converts a java.util.Date to one; comparing a
;; library instant against it must still work, at millisecond granularity.
(defn- o-nanos [o]
  (if (inst? o) (inst-nanos o)
    (try (* (.toEpochMilli o) 1000000) (catch Throwable _ (inst-nanos o)))))

(defn- fraction [nano digits]
  (cond
    (= digits :groups) (when (pos? nano) (str "." (u/frac-digits nano)))
    (= digits -1) (when (pos? nano)
                    (loop [n nano width 9]
                      (if (zero? (rem n 10))
                        (recur (quot n 10) (dec width))
                        (str "." (u/frac-fixed nano width)))))
    (pos? digits) (str "." (u/frac-fixed nano digits))))

(defn format-epoch
  "UTC text for Instant.toString and DateTimeFormatterBuilder.appendInstant.
  Use :groups for ISO's 0/3/6/9 digits, -1 for minimal or 0..9 for fixed width."
  [secs nano digits]
  (let [ed (u/floor-div secs 86400) sod (u/floor-mod secs 86400)]
    (str (l/iso-date-str ed) "T"
         (u/pad2 (quot sod 3600)) ":" (u/pad2 (mod (quot sod 60) 60)) ":" (u/pad2 (mod sod 60))
         (fraction nano digits) "Z")))

(defn- iso-instant-str [en]
  (format-epoch (u/floor-div en nps) (u/floor-mod en nps) :groups))

(defn- scan-offset
  "ISO_INSTANT uses Z or a signed HH:mm with optional :ss."
  [s i ignore-case]
  (cond
    (or (= \Z (get s i)) (and ignore-case (= \z (get s i)))) [0 (inc i)]
    (not (#{\+ \-} (get s i))) (u/parse-fail-at s i)
    :else
    (let [h (or (u/two-digits s (inc i)) (u/parse-fail-at s i))
          field (fn [j] (when (= \: (get s j))
                          (when-let [v (u/two-digits s (inc j))] (when (<= v 59) v))))
          m (or (field (+ i 3)) (u/parse-fail-at s i))
          sec (field (+ i 6))]
      (when (> h 23)
        (throw (u/parse-exception (str "Text '" s "' could not be parsed: Value out of range: Hour[0-23], Minute[0-59], Second[0-59]"))))
      [(* (if (= \- (nth s i)) -1 1) (+ (* h 3600) (* m 60) (or sec 0)))
       (+ i (if sec 9 6))])))

(defn scan-instant
  "Read one appendInstant component. Return seconds, nanos, leap-second flag
  and the position following the UTC marker or offset."
  [s start digits ignore-case]
  (let [[y mo d e1] (u/scan-iso-date s start)
        _ (when (and (zero? y) (= \- (get s start))) (u/parse-fail-at s start))
        _ (when-not (or (= \T (get s e1)) (and ignore-case (= \t (get s e1))))
            (u/parse-fail-at s e1))
        [h mi sec nano e2] (u/scan-iso-time s (inc e1) true)
        dot (+ e1 9)
        _ (when (and (number? digits) (>= digits 0))
            (cond
              (zero? digits) (throw (u/parse-exception
                                      (str "Text '" s "' could not be parsed: Maximum width must be from 1 to 9 inclusive but was 0")))
              (= e2 dot) (u/parse-fail-at s dot)
              (< e2 (+ dot 1 digits)) (u/parse-fail-at s (inc dot))
              (> e2 (+ dot 1 digits)) (u/parse-fail-at s (+ dot 1 digits))))
        [off end] (scan-offset s e2 ignore-case)
        midnight (and (= h 24) (= mi 0) (= sec 0) (= nano 0))
        leap (and (= h 23) (= mi 59) (= sec 60))
        hour (if midnight 0 h)
        second (if leap 59 sec)]
    (try (u/check-month-day y mo d) (u/check-time hour mi second nano)
         (catch java.time.DateTimeException _ (u/parse-fail-at s start)))
    (when-not (<= -64800 off 64800) (u/parse-fail-at s start))
    [(+ (* (impl/days-from-civil y mo d) 86400) (if midnight 86400 0)
        (* hour 3600) (* mi 60) second (- off))
     nano leap end]))

(defn parse-iso-instant [s]
  (let [[seconds nano _ end] (scan-instant s 0 :groups true)
        nanos (+ (* seconds nps) nano)]
    (u/parse-end! s end)
    (when-not (<= min-nanos nanos max-nanos) (u/parse-fail-at s 0))
    nanos))

(defn- unit-nanos [unit]
  (let [nm (u/upper (if (and (impl/jt? unit) (= :spool.time/chrono-unit (impl/type-of unit)))
                      (e/cu-name unit) (str unit)))]
    (or (u/chrono-unit-nanos nm) (throw (ex-info (str "no nanos for unit " nm) {})))))

(impl/register-type! :spool.time/instant
  {:eq   (fn [a b] (= (inst-nanos a) (inst-nanos b)))
   :hash (fn [x] (inst-nanos x))
   :str  (fn [x] (iso-instant-str (inst-nanos x)))
   :cmp  (fn [a b] (impl/secs-nanos-cmp (inst-nanos a) (inst-nanos b)))
   :classes #{"java.time.Instant" "Instant"
              "java.time.temporal.Temporal" "Temporal"
              "java.time.temporal.TemporalAccessor" "TemporalAccessor"
              "java.time.temporal.TemporalAdjuster" "TemporalAdjuster"
              "java.lang.Comparable" "Comparable"}})

;; clojure.core's Inst protocol, as core_instant18.clj extends it on the JVM once
;; java.time.Instant exists: inst? and inst-ms answer for an Instant from here.
(extend-protocol Inst
  java.time.Instant
  (inst-ms* [i] (u/floor-div (inst-nanos i) 1000000)))

(__register-class-methods! :spool.time/instant
  (merge t/generic-methods
    {"getEpochSecond" (fn [x] (u/floor-div (inst-nanos x) nps))
     "getNano"     (fn [x] (u/floor-mod (inst-nanos x) nps))
     "toEpochMilli" (fn [x] (u/floor-div (inst-nanos x) 1000000))
     "plusMillis"  (fn [x n] (instant (+ (inst-nanos x) (* (u/->long n) 1000000))))
     "minusMillis" (fn [x n] (instant (- (inst-nanos x) (* (u/->long n) 1000000))))
     "plusSeconds" (fn [x n] (instant (+ (inst-nanos x) (* (u/->long n) nps))))
     "minusSeconds" (fn [x n] (instant (- (inst-nanos x) (* (u/->long n) nps))))
     "plusNanos"   (fn [x n] (instant (+ (inst-nanos x) (u/->long n))))
     "minusNanos"  (fn [x n] (instant (- (inst-nanos x) (u/->long n))))
     "isBefore"    (fn [x o] (< (inst-nanos x) (o-nanos o)))
     "isAfter"     (fn [x o] (> (inst-nanos x) (o-nanos o)))
     "compareTo"   (fn [x o] (impl/secs-nanos-cmp (inst-nanos x) (o-nanos o)))
     "equals"      (fn [x o] (= (inst-nanos x) (o-nanos o)))
     "hashCode"    (fn [x] (inst-nanos x))
     "truncatedTo" (fn [x unit] (let [d (unit-nanos unit)] (instant (* (u/floor-div (inst-nanos x) d) d))))
     "toString"    (fn [x] (iso-instant-str (inst-nanos x)))}))

(defn- statics! [names members] (doseq [n names] (__register-class-statics! n members)))
(statics! ["Instant" "java.time.Instant"]
  {"now"          (fn [& args] (instant (* (impl/clock-millis (first args)) 1000000)))
   "ofEpochMilli" (fn [ms] (instant (* (u/->long ms) 1000000)))
   "ofEpochSecond" (fn ([s] (instant (* (u/->long s) nps)))
                       ([s nano] (instant (+ (* (u/->long s) nps) (u/->long nano)))))
   "parse"        (fn [s] (when (nil? s) (throw (NullPointerException. "text")))
                            (instant (parse-iso-instant (str s))))
   ;; the JDK reads INSTANT_SECONDS and NANO_OF_SECOND: a local date/time has
   ;; no instant, so it is the DateTimeException with get's miss as the cause
   "from"         (fn [t] (cond
                            (nil? t) (l/from-dte! "Instant" t)
                            (= :spool.time/instant (impl/type-of t)) t
                            :else
                            (try (instant (+ (* (.getLong t java.time.temporal.ChronoField/INSTANT_SECONDS) nps)
                                             (.get t java.time.temporal.ChronoField/NANO_OF_SECOND)))
                                 (catch java.time.DateTimeException e (l/from-dte! "Instant" t e)))))
   "EPOCH"        (instant 0)
   "MIN"          (instant min-nanos)
   "MAX"          (instant max-nanos)})

;; wire Instant into the generic temporal machinery
(t/register-plus-nanos! :spool.time/instant (fn [x nanos] (instant (+ (inst-nanos x) nanos))))
(t/register-plus-unit! :spool.time/instant
  (fn [x n u] (instant (+ (inst-nanos x) (if (= u "DAYS") (* n 86400 nps) (* n (u/chrono-unit-nanos u)))))))
(t/register-between! :spool.time/instant
  (fn [u a b] (quot (- (inst-nanos b) (inst-nanos a)) (u/chrono-unit-nanos u))))
(t/register-get-field! :spool.time/instant
  (fn [x f] (case f
              "INSTANT_SECONDS" (u/floor-div (inst-nanos x) nps)
              "NANO_OF_SECOND"  (u/floor-mod (inst-nanos x) nps)
              "MILLI_OF_SECOND" (u/floor-div (u/floor-mod (inst-nanos x) nps) 1000000)
              "MICRO_OF_SECOND" (u/floor-div (u/floor-mod (inst-nanos x) nps) 1000)
              (t/unsupported-field! f))))

;; Resolve the local date-time at its actual offset without a millisecond round trip.
(__register-class-methods! :spool.time/local-date-time
  {"toInstant" (fn [x offset] (instant (+ (* (.toEpochSecond x offset) nps) (.getNano x))))})

(a/register-nanos! :spool.time/instant inst-nanos)

;; java.util.Date/from a library Instant (tick's t/inst goes through this). Builds
;; a Date via its core (#inst-layer) constructor from the instant's epoch millis.
(statics! ["Date" "java.util.Date"]
  {"from" (fn [i] (java.util.Date. (u/floor-div (inst-nanos i) 1000000)))})

;; make the #inst/Date layer's Date.toInstant etc. yield THIS instant, so a Date
;; and a library instant compare and print as one representation. The hook is
;; a static reference: spool.host/set-instant-ctor! is defined by the host that
;; autoloads this namespace (inst-time.ss), and looking it up with `resolve` at
;; load time made every app that reaches java.time resolve a var by name — the
;; one thing `spool build --tree-shake` cannot follow, so each kept every def and
;; the compiler image for this one form.
(spool.host/set-instant-ctor! (fn [nanos] (instant nanos)))
