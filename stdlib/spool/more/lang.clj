(ns spool.more.lang
  "What some of the runtime's own classes lack. src/rt/supplements.coil lists
  these members."
  (:import (java.io File)
           (java.net URL)
           (java.time Instant LocalDateTime Month Year ZoneId)
           (java.time.format DateTimeFormatter)
           (java.util Date Locale TimeZone)))

(defn- required [x] (when (nil? x) (throw (NullPointerException.))) x)

;;; Classes

(def ^:private codes {Byte/TYPE "B" Character/TYPE "C" Double/TYPE "D" Float/TYPE "F" Integer/TYPE "I" Long/TYPE "J" Short/TYPE "S"
                      Boolean/TYPE "Z" Void/TYPE "V"})
(defn- descriptor [^Class c]
  (cond (.isPrimitive c) (codes c)
        (.isArray c) (str (.replace (.getName c) \. \/))
        :else (str "L" (.replace (.getName c) \. \/) ";")))
(defn- array-type [^Class c]
  (when (= c Void/TYPE) (throw (UnsupportedOperationException.)))
  (class (make-array c 0)))
(defn- subclass [^Class c ^Class of]
  (if (.isAssignableFrom of c) c (throw (ClassCastException. (str c)))))
(spool.host/supplement! "java.lang.Class" {}
  {"arrayType" array-type "componentType" #(.getComponentType ^Class %) "descriptorString" descriptor "asSubclass" subclass
   ;; No class of the runtime or of Clojure is a record or a sealed one.
   "isRecord" (constantly false) "isSealed" (constantly false)})

;;; Small ones

(spool.host/supplement! "java.lang.Thread" {"dumpStack" #(.printStackTrace (Exception. "Stack trace"))} {})
(spool.host/supplement! "java.io.File" {"listRoots" #(into-array File [(File. "/")])} {})
(spool.host/supplement! "java.net.URL"
  {"of" (fn [^java.net.URI uri handler]
          (when handler (throw (UnsupportedOperationException. "URL.of with a handler is not implemented")))
          (.toURL uri))}
  {"sameFile" (fn [^URL a ^URL b]
                (let [parts (fn [^URL u] [(.getProtocol u) (.getHost u) (if (neg? (.getPort u)) (.getDefaultPort u) (.getPort u)) (.getFile u)])]
                  (= (parts a) (parts b))))})
(spool.host/supplement! "java.util.Date" {} {"clone" (fn [^Date d] (Date. (.getTime d)))})
(spool.host/supplement! "java.time.Month" {}
  {"firstDayOfYear" (fn [^Month m leap] (.getDayOfYear (java.time.LocalDate/of (if leap 2000 2001) m 1)))})

;;; Time zones, by the rules of java.time

(defn- zone ^ZoneId [^TimeZone z] (ZoneId/of (.getID z) ZoneId/SHORT_IDS))
(defn- rules ^java.time.zone.ZoneRules [z] (.getRules (zone z)))
(defn- summer? [z ^long ms] (.isDaylightSavings (rules z) (Instant/ofEpochMilli ms)))
(defn- offset [z ms] (* 1000 (.getTotalSeconds (.getOffset (rules z) (Instant/ofEpochMilli ms)))))
(defn- next-summer
  "A moment with daylight saving time from now on, or nil."
  [z]
  (let [now (Instant/now) r (rules z)]
    (if (.isDaylightSavings r now) now
        (loop [t (.nextTransition r now) n 0]
          (when (and t (< n 4))
            (if (.isDaylightSavings r (.getInstant t)) (.getInstant t) (recur (.nextTransition r (.getInstant t)) (inc n))))))))
(defn- next-winter [z]
  (let [now (Instant/now) r (rules z)]
    (if (.isDaylightSavings r now) (if-let [t (.nextTransition r now)] (.getInstant t) now) now)))
(defn- display-name
  ([z] (display-name z false TimeZone/LONG (Locale/getDefault)))
  ([z locale] (display-name z false TimeZone/LONG locale))
  ([z daylight style] (display-name z daylight style (Locale/getDefault)))
  ([z daylight style ^Locale locale]
   (let [^Instant at (or (when daylight (next-summer z)) (next-winter z))]
     (.format (doto (java.text.SimpleDateFormat. (if (= style TimeZone/SHORT) "z" "zzzz") locale) (.setTimeZone z)) (Date/from at)))))
(defn- ids
  ([] (into-array String (sort (ZoneId/getAvailableZoneIds))))
  ([raw] (into-array String (filter #(= raw (.getRawOffset (TimeZone/getTimeZone ^String %))) (ids)))))
(spool.host/supplement! "java.util.TimeZone" {"getAvailableIDs" ids}
  {"getDisplayName" display-name "getOffset" offset
   "inDaylightTime" (fn [z ^Date d] (summer? z (.getTime d)))
   "useDaylightTime" #(some? (next-summer %)) "observesDaylightTime" #(some? (next-summer %))
   "getDSTSavings" #(if-let [t (next-summer %)] (.toMillis (.getDaylightSavings (rules %) t)) 0)
   "hasSameRules" (fn [a b] (and (some? b) (= (rules a) (rules b)))) "toZoneId" zone})
