(ns spool.sql.postgres
  "The driver for jdbc:postgresql: addresses. It speaks version 3 of the protocol of
  PostgreSQL over a socket, with TLS if the server has it, and its answers are those
  of org.postgresql/postgresql."
  (:require [clojure.string :as str]
            [spool.java :refer [defclass! defproperties]]
            [spool.java.sql :as jdbc]
            [spool.sql :as sql]
            [spool.tls :as tls])
  (:import (java.io ByteArrayOutputStream EOFException IOException InputStream OutputStream)
           (java.net InetSocketAddress Socket SocketTimeoutException)
           (java.security MessageDigest SecureRandom)
           (java.sql BatchUpdateException Connection DatabaseMetaData Date SQLException SQLWarning Time Timestamp Types)
           (java.time LocalDate LocalDateTime LocalTime OffsetDateTime OffsetTime ZoneId ZoneOffset)
           (java.util Arrays Base64)))

;; -- classes ------------------------------------------------------------------------------------

(defclass! "org.postgresql.Driver" ["java.lang.Object" "java.sql.Driver"])

(definterface Report
  (getSeverity []) (getSQLState []) (getMessage []) (getDetail []) (getHint []) (getPosition []) (getInternalPosition []) (getInternalQuery []) (getWhere [])
  (getSchema []) (getTable []) (getColumn []) (getDatatype []) (getConstraint []) (getFile []) (getLine []) (getRoutine []))

(defn- report-text [fields]
  (let [line (fn [label k] (when-let [x (get fields k)] (str "\n  " label ": " x)))]
    (str (when-let [s (get fields \S)] (str s ": ")) (get fields \M) (line "Detail" \D) (line "Hint" \H) (line "Position" \P)
         (when (get fields \q) (str (line "Internal Query" \q) (line "Internal Position" \p))) (line "Where" \W))))
(def ^:private report-class (spool.host/declare-class! "org.postgresql.util.ServerErrorMessage" ["java.lang.Object"]))
(defn- report [fields]
  (let [number (fn [k] (if-let [s (get fields k)] (parse-long s) 0))]
    (spool.host/classify-proxy! report-class
      (proxy [Report] []
        (getSeverity [] (get fields \S)) (getSQLState [] (get fields \C)) (getMessage [] (get fields \M)) (getDetail [] (get fields \D)) (getHint [] (get fields \H))
        (getPosition [] (number \P)) (getInternalPosition [] (number \p)) (getInternalQuery [] (get fields \q)) (getWhere [] (get fields \W))
        (getSchema [] (get fields \s)) (getTable [] (get fields \t)) (getColumn [] (get fields \c)) (getDatatype [] (get fields \d)) (getConstraint [] (get fields \n))
        (getFile [] (get fields \F)) (getLine [] (number \L)) (getRoutine [] (get fields \R))
        (toString [] (report-text fields))))))

;; The fields of the server's message can be the third argument.
(defclass! "org.postgresql.util.PSQLException" ["java.sql.SQLException"]
  (fn [message state & [more]]
    (let [state (if (or (nil? state) (string? state)) state (str state))
          e (if (instance? Throwable more) (proxy [SQLException] [message state more]) (proxy [SQLException] [message state]))]
      (update-proxy e {"getServerErrorMessage" (fn [_] (when (map? more) (report more)))}))))

(defn- fail
  ([message] (fail message nil))
  ([message state] (throw (org.postgresql.util.PSQLException. message state)))
  ([message state more] (throw (org.postgresql.util.PSQLException. message state more))))
(defn- error [fields] (org.postgresql.util.PSQLException. (report-text fields) (get fields \C) fields))

(definterface Typed (getType []) (setType [type]) (getValue []) (setValue [value]) (isNull []))
(defn- typed-object [type value]
  (let [type (volatile! type) value (volatile! value)]
    (proxy [Typed] []
      (getType [] @type) (setType [t] (vreset! type t) nil)
      (getValue [] @value) (setValue [v] (vreset! value v) nil)
      (isNull [] (nil? @value))
      (equals [other] (and (instance? org.postgresql.util.PGobject other) (= @type (.getType ^Typed other)) (= @value (.getValue ^Typed other))))
      (hashCode [] (.hashCode [@type @value]))
      (toString [] @value))))
(defclass! "org.postgresql.util.PGobject" ["java.io.Serializable" "java.lang.Cloneable"] (fn [] (typed-object nil nil)))
(defn- pg-object [type value]
  (doto ^Typed (org.postgresql.util.PGobject.) (.setType type) (.setValue value)))

(def ^:private interval-units {"year" 0 "years" 0 "mon" 1 "mons" 1 "month" 1 "months" 1 "day" 2 "days" 2 "hour" 3 "hours" 3 "min" 4 "mins" 4 "minute" 4 "minutes" 4 "sec" 5 "secs" 5 "second" 5 "seconds" 5})
(defn- parse-interval [text]
  (let [out (object-array [0 0 0 0 0 0M])]
    (doseq [[_ n unit clock-sign h m s] (re-seq #"([-+]?\d+(?:\.\d+)?)\s+([a-z]+)|([-+]?)(\d+):(\d\d)(?::(\d\d(?:\.\d+)?))?" text)]
      (if unit
        (let [i (or (interval-units unit) (fail (str "Unknown unit in an interval: " unit) "22007"))] (aset out i (if (= i 5) (bigdec n) (parse-long n))))
        (let [sign (if (= clock-sign "-") -1 1)] (aset out 3 (* sign (parse-long h))) (aset out 4 (* sign (parse-long m))) (aset out 5 (* sign (bigdec (or s "0")))))))
    (vec out)))
(defn- interval-text [parts]
  (let [shown (keep (fn [[n unit]] (when-not (zero? n) (str (if (decimal? n) (.toPlainString (.stripTrailingZeros ^BigDecimal n)) n) " " unit)))
                    (map vector parts ["years" "mons" "days" "hours" "mins" "secs"]))]
    (if (seq shown) (str/join " " shown) "0.0 secs")))
(definterface Interval (getYears []) (getMonths []) (getDays []) (getHours []) (getMinutes []) (getSeconds []) (getWholeSeconds []) (getMicroSeconds [])
  (getType []) (setType [type]) (getValue []) (setValue [value]) (isNull []))
(defclass! "org.postgresql.util.PGInterval" ["org.postgresql.util.PGobject"]
  (fn ([] (org.postgresql.util.PGInterval. 0 0 0 0 0 0.0))
      ([text] (let [[y mo d h mi s] (parse-interval text)] (org.postgresql.util.PGInterval. y mo d h mi s)))
      ([years months days hours minutes seconds]
       (let [parts (volatile! [years months days hours minutes (bigdec seconds)])]
         (proxy [Interval] []
           (getYears [] (nth @parts 0)) (getMonths [] (nth @parts 1)) (getDays [] (nth @parts 2)) (getHours [] (nth @parts 3)) (getMinutes [] (nth @parts 4))
           (getSeconds [] (double (nth @parts 5))) (getWholeSeconds [] (long (nth @parts 5))) (getMicroSeconds [] (long (* 1000000 (rem (nth @parts 5) 1))))
           (getType [] "interval") (setType [_] nil) (getValue [] (interval-text @parts)) (setValue [text] (vreset! parts (parse-interval text)) nil) (isNull [] false)
           (equals [other] (and (instance? org.postgresql.util.PGInterval other) (= (interval-text @parts) (.getValue ^Typed other))))
           (hashCode [] (.hashCode ^String (interval-text @parts)))
           (toString [] (interval-text @parts)))))))

;; -- bytes -----------------------------------------------------------------------------------------

(defn- utf8 ^bytes [^String s] (.getBytes s "UTF-8"))

(definterface Input (take1 []) (take2 []) (take4 []) (text [n]) (piece [n]) (chunk [n]))
;; What comes from the server, in a buffer of its own: a row is many small reads.
(deftype Reader [^InputStream in ^:unsynchronized-mutable ^bytes buffer ^:unsynchronized-mutable ^long at ^:unsynchronized-mutable ^long end]
  Input
  (take1 [this] (let [^bytes b (.chunk this 1)] (bit-and 255 (aget b (int (dec at))))))
  (take2 [this] (let [^bytes b (.chunk this 2) i (- at 2)] (short (bit-or (bit-shift-left (long (aget b (int i))) 8) (bit-and 255 (aget b (int (inc i))))))))
  (take4 [this] (let [^bytes b (.chunk this 4) i (- at 4)]
                  (bit-or (bit-shift-left (long (aget b (int i))) 24) (bit-shift-left (bit-and 255 (aget b (int (+ i 1)))) 16)
                          (bit-shift-left (bit-and 255 (aget b (int (+ i 2)))) 8) (bit-and 255 (aget b (int (+ i 3)))))))
  (text [this n] (let [n (long n) ^bytes b (.chunk this n)] (String. b (int (- at n)) (int n) "UTF-8")))
  (piece [this n] (let [n (long n) ^bytes b (.chunk this n)] (Arrays/copyOfRange b (int (- at n)) (int at))))
  ;; The buffer, in which the last N bytes before the place are those that were asked for.
  (chunk [_ n]
    (let [n (long n)]
      (when (> n (- end at))
        (let [left (- end at) ^bytes room (if (> n (alength buffer)) (byte-array (max n (* 2 (alength buffer)))) buffer)]
          (System/arraycopy buffer (int at) room 0 (int left))
          (set! buffer room) (set! at 0) (set! end left)
          (loop [have left]
            (when (< have n)
              (let [got (.read in room (int have) (int (- (alength room) have)))]
                (when (neg? got) (throw (EOFException. "The server closed the connection")))
                (set! end (+ have got))
                (recur (+ have got)))))))
      (set! at (+ at n))
      buffer)))

(defn- put4 [^ByteArrayOutputStream out n]
  (let [n (long n)]
    (.write out (int (bit-and 255 (bit-shift-right n 24)))) (.write out (int (bit-and 255 (bit-shift-right n 16))))
    (.write out (int (bit-and 255 (bit-shift-right n 8)))) (.write out (int (bit-and 255 n)))))
(defn- put2 [^ByteArrayOutputStream out n]
  (let [n (long n)] (.write out (int (bit-and 255 (bit-shift-right n 8)))) (.write out (int (bit-and 255 n)))))
(defn- put-bytes [^ByteArrayOutputStream out ^bytes b] (.write out b 0 (alength b)))
(defn- put-text [^ByteArrayOutputStream out s] (put-bytes out (utf8 s)) (.write out 0))
(defn- message
  "Append a message, whose body the function F writes."
  [^ByteArrayOutputStream out type f]
  (let [body (ByteArrayOutputStream.)]
    (f body)
    (when type (.write out (int type)))
    (put4 out (+ 4 (.size body)))
    (put-bytes out (.toByteArray body))))

(defn- text-end [^bytes b from] (loop [i (long from)] (if (zero? (aget b (int i))) i (recur (inc i)))))
(defn- report-fields [^bytes b]
  (loop [i 0 out {}]
    (let [k (aget b (int i))]
      (if (zero? k) (if-let [severity (get out \V)] (assoc out \S (get out \S severity)) out)
        (let [end (long (text-end b (inc i)))] (recur (inc end) (assoc out (char k) (String. b (int (inc i)) (int (- end i 1)) "UTF-8"))))))))

;; -- the text of a statement -----------------------------------------------------------------------------

(defn- skip-quoted
  "The place after a quoted part of the text that begins at I, or nil if none does."
  [^String s i standard]
  (let [n (.length s) i (int i) c (.charAt s i)
        until (fn [quote from escapes]
                (loop [j (int from)]
                  (cond (>= j n) n
                        (and escapes (= \\ (.charAt s j))) (recur (+ j 2))
                        (= quote (.charAt s j)) (if (and (< (inc j) n) (= quote (.charAt s (inc j)))) (recur (+ j 2)) (inc j))
                        :else (recur (inc j)))))
        next-char (when (< (inc i) n) (.charAt s (inc i)))
        before (when (pos? i) (.charAt s (dec i)))
        word? (fn [c] (and c (or (Character/isLetterOrDigit (char c)) (= c \_) (= c \$))))]
    (case c
      \' (until \' (inc i) (or (not standard) (and (#{\e \E} before) (not (word? (when (> i 1) (.charAt s (- i 2))))))))
      \" (until \" (inc i) false)
      \- (when (= next-char \-) (let [end (.indexOf s "\n" i)] (if (neg? end) n (inc end))))
      \/ (when (= next-char \*)
           (loop [j (+ i 2) depth 1]
             (cond (zero? depth) j (>= j n) n
                   (.startsWith s "*/" (int j)) (recur (+ j 2) (dec depth))
                   (.startsWith s "/*" (int j)) (recur (+ j 2) (inc depth))
                   :else (recur (inc j) depth))))
      \$ (when-not (word? before)
           (when-let [tag (re-find #"^\$(?:[A-Za-z_\x80-\uffff][\w\x80-\uffff]*)?\$" (subs s i (min n (+ i 70))))]
             (let [end (.indexOf s ^String tag (+ i (count tag)))] (if (neg? end) n (+ end (count tag))))))
      nil)))

(defn- statements
  "The statements in a text with ? for parameters, as [{:sql with $1 and so on, :from the number of
  parameters before it, :parameters n}]."
  [^String s standard]
  (let [n (.length s) out (StringBuilder.)]
    (loop [i 0 found [] from 0 parameters 0]
      (let [done (fn [] (let [text (str out)] (.setLength out 0)
                          (if (str/blank? text) found (conj found {:sql text :from from :parameters parameters}))))]
        (if (>= i n) (done)
          (let [c (.charAt s i)]
            (if-let [end (skip-quoted s i standard)]
              (do (.append out (subs s i end)) (recur (long end) found from parameters))
              (cond
                (and (= c \?) (< (inc i) n) (= \? (.charAt s (inc i)))) (do (.append out \?) (recur (+ i 2) found from parameters))
                (= c \?) (do (.append out (str "$" (inc parameters))) (recur (inc i) found from (inc parameters)))
                (= c \;) (let [found (done)] (recur (inc i) found (+ from parameters) 0))
                :else (do (.append out c) (recur (inc i) found from parameters))))))))))

(defn- bare
  "The text without quoted parts and comments, in lower case."
  [^String s]
  (let [n (.length s) out (StringBuilder.)]
    (loop [i 0]
      (if (>= i n) (str/lower-case (str out))
        (if-let [end (skip-quoted s i true)] (do (.append out \space) (recur (long end))) (do (.append out (.charAt s i)) (recur (inc i))))))))
(defn- returning
  "The text of an insert, update, delete or merge with a clause for its keys."
  [text keys]
  (let [plain (bare text)]
    (if (and keys (re-find #"^\s*(?:with\b.*\b)?(?:insert|update|delete|merge)\b" plain) (not (re-find #"\breturning\b" plain)))
      (str text "\nRETURNING " (if (true? keys) "*" (str/join ", " (map #(str "\"" (str/replace % "\"" "\"\"") "\"") keys))))
      text)))

;; -- types ------------------------------------------------------------------------------------------------

;; oid [name type-of-java.sql class precision scale]
(def ^:private known
  {16 ["bool" Types/BIT "java.lang.Boolean" 1 0] 17 ["bytea" Types/BINARY "[B" Integer/MAX_VALUE 0] 18 ["char" Types/CHAR "java.lang.String" 1 0]
   19 ["name" Types/VARCHAR "java.lang.String" 63 0] 20 ["int8" Types/BIGINT "java.lang.Long" 19 0] 21 ["int2" Types/SMALLINT "java.lang.Integer" 5 0]
   23 ["int4" Types/INTEGER "java.lang.Integer" 10 0] 25 ["text" Types/VARCHAR "java.lang.String" Integer/MAX_VALUE 0] 26 ["oid" Types/BIGINT "java.lang.Long" 10 0]
   700 ["float4" Types/REAL "java.lang.Float" 8 8] 701 ["float8" Types/DOUBLE "java.lang.Double" 17 17] 1042 ["bpchar" Types/CHAR "java.lang.String" Integer/MAX_VALUE 0]
   1043 ["varchar" Types/VARCHAR "java.lang.String" Integer/MAX_VALUE 0] 1082 ["date" Types/DATE "java.sql.Date" 13 0] 1083 ["time" Types/TIME "java.sql.Time" 15 6]
   1266 ["timetz" Types/TIME "java.sql.Time" 21 6] 1114 ["timestamp" Types/TIMESTAMP "java.sql.Timestamp" 29 6] 1184 ["timestamptz" Types/TIMESTAMP "java.sql.Timestamp" 35 6]
   1560 ["bit" Types/BIT "java.lang.Boolean" 1 0] 1700 ["numeric" Types/NUMERIC "java.math.BigDecimal" 0 0] 2950 ["uuid" Types/OTHER "java.util.UUID" Integer/MAX_VALUE 0]
   114 ["json" Types/OTHER "org.postgresql.util.PGobject" Integer/MAX_VALUE 0] 3802 ["jsonb" Types/OTHER "org.postgresql.util.PGobject" Integer/MAX_VALUE 0]
   1186 ["interval" Types/OTHER "org.postgresql.util.PGInterval" 49 0] 705 ["unknown" Types/OTHER "org.postgresql.util.PGobject" Integer/MAX_VALUE 0]})
(def ^:private scalar-arrays
  {1000 16 1001 17 1002 18 1003 19 1005 21 1007 23 1009 25 1014 1042 1015 1043 1016 20 1021 700 1022 701 1028 26 1115 1114 1182 1082 1183 1083 1185 1184 1231 1700 1270 1266 2951 2950 199 114 3807 3802 1187 1186})

;; Dates and times are in the zone of this machine, which is that of the session.
(def ^:private forever 9223372036825200000)
(defn- instant-of [^String s]
  (case s
    "infinity" (Timestamp. (long forever))
    "-infinity" (Timestamp. (long -9223372036832400000))
    (let [bc (.endsWith s " BC") s (if bc (subs s 0 (- (count s) 3)) s)
          [_ y mo d h mi sec fraction sign oh om os] (re-find #"^(\d+)-(\d\d)-(\d\d)(?: (\d\d):(\d\d):(\d\d)(?:\.(\d+))?)?(?:([-+])(\d\d)(?::?(\d\d))?(?::?(\d\d))?)?$" s)
          _ (when-not y (fail (str "Bad value for type timestamp/date/time: " s) "22007"))
          int-of (fn [s] (if s (int (parse-long s)) (int 0)))
          year (if bc (- 1 (long (int-of y))) (int-of y))
          local (LocalDateTime/of (int year) (int-of mo) (int-of d) (int-of h) (int-of mi) (int-of sec) (int-of (when fraction (subs (str fraction "000000000") 0 9))))
          zone (if sign (ZoneOffset/ofTotalSeconds (int (* (if (= sign "-") -1 1) (+ (* 3600 (long (int-of oh))) (* 60 (long (int-of om))) (long (int-of os)))))) (ZoneId/systemDefault))]
      (sql/timestamp (.toInstant (.atZone local ^ZoneId zone))))))
(defn- date-of [s] (let [t ^Timestamp (instant-of s)] (Date. (.getTime t))))
(defn- time-of [^String s] (Time. (.getTime ^Timestamp (instant-of (str "1970-01-01 " (if (.startsWith s "24:") (str "00:" (subs s 3)) s))))))

(defn- hex-bytes ^bytes [^String s]
  (if (.startsWith s "\\x")
    (let [n (quot (- (count s) 2) 2) out (byte-array n)]
      (dotimes [i n] (aset out i (unchecked-byte (+ (* 16 (Character/digit (.charAt s (+ 2 (* 2 i))) 16)) (Character/digit (.charAt s (+ 3 (* 2 i))) 16)))))
      out)
    (let [out (ByteArrayOutputStream.) n (count s)]
      (loop [i 0]
        (when (< i n)
          (let [c (.charAt s i)]
            (cond (not= c \\) (do (.write out (int c)) (recur (inc i)))
                  (= \\ (.charAt s (inc i))) (do (.write out 92) (recur (+ i 2)))
                  :else (do (.write out (int (Long/parseLong (subs s (inc i) (+ i 4)) 8))) (recur (+ i 4)))))))
      (.toByteArray out))))
(defn- hex-text [^bytes b]
  (let [out (StringBuilder. "\\x")] (doseq [x b] (let [x (bit-and 255 (long x))] (.append out (Character/forDigit (bit-shift-right x 4) 16)) (.append out (Character/forDigit (bit-and x 15) 16)))) (str out)))

(defn- real [s] (case s "NaN" ##NaN "Infinity" ##Inf "-Infinity" ##-Inf (Double/parseDouble s)))

(defn- parse-array
  "The elements of an array in its text, where DECODE makes one of a string."
  [^String s delimiter decode]
  (let [n (count s) start (.indexOf s "{")
        ;; Each step answers [value place-after-it].
        element (fn element [i]
                  (case (.charAt s (int i))
                    \{ (loop [i (inc (long i)) out []]
                         (case (.charAt s (int i))
                           \} [(object-array out) (inc i)]
                           (let [[x after] (element i)] (recur (if (= delimiter (.charAt s (int after))) (inc (long after)) (long after)) (conj out x)))))
                    \" (let [b (StringBuilder.)]
                         (loop [i (inc (long i))]
                           (case (.charAt s (int i))
                             \" [(decode (str b)) (inc i)]
                             \\ (do (.append b (.charAt s (int (inc i)))) (recur (+ i 2)))
                             (do (.append b (.charAt s (int i))) (recur (inc i))))))
                    (let [end (loop [j (long i)] (if (or (>= j n) (= delimiter (.charAt s (int j))) (= \} (.charAt s (int j)))) j (recur (inc j)))) text (subs s i end)]
                      [(when-not (.equalsIgnoreCase text "NULL") (decode text)) end])))]
    (first (element start))))

(defn- text-of
  "The text of a value in an array."
  [x]
  (cond (bytes? x) (hex-text x) (decimal? x) (.toPlainString ^BigDecimal x) (instance? org.postgresql.util.PGobject x) (.getValue ^Typed x) :else (str x)))
(defn- array-text [xs]
  (str "{" (str/join "," (map (fn [x]
                                (cond (nil? x) "NULL"
                                      (or (sequential? x) (and (.isArray (class x)) (not (bytes? x)))) (array-text x)
                                      :else (let [s (text-of (if (boolean? x) (if x "t" "f") x))]
                                              (if (or (= s "") (.equalsIgnoreCase ^String s "null") (re-find #"[\s\\\"{},]" s))
                                                (str "\"" (str/replace (str/replace s "\\" "\\\\") "\"" "\\\"") "\"") s))))
                              xs)) "}"))

(definterface Listed (getOid []))
(defn- sql-array
  "A java.sql.Array. OID is that of the array's type."
  [oid base text elements]
  (update-proxy
    (proxy [java.sql.Array Listed] [])
    {"getArray" (fn ([_] @elements) ([_ _] @elements)
                    ([_ from n] (Arrays/copyOfRange ^objects @elements (int (dec (long from))) (int (+ (dec (long from)) (long n))))))
     "getBaseType" (fn [_] (base 1)) "getBaseTypeName" (fn [_] (base 0)) "getOid" (fn [_] oid)
     "getResultSet" (fn [_] (sql/unsupported "Array.getResultSet"))
     "free" (fn [_] nil) "toString" (fn [_] text)}))

(declare decoder)
(defn- array-decoder [session oid element-oid base delimiter]
  (let [decode (or (decoder session element-oid base) identity)]
    (fn [text] (sql-array oid base text (delay (parse-array text delimiter decode))))))

(defn- decoder
  "A function from the text of a column to what getObject answers, or nil for the text itself."
  [session oid type]
  (case (int oid)
    16 (fn [s] (= s "t"))
    (20 21 23 26) (fn [s] (Long/parseLong s))
    700 (fn [s] (float (real s))) 701 real
    1700 (fn [s] (case s ("NaN" "Infinity" "-Infinity") (real s) (bigdec s)))
    17 hex-bytes
    1082 date-of (1083 1266) time-of (1114 1184) instant-of
    2950 (fn [s] (java.util.UUID/fromString s))
    1186 (fn [s] (org.postgresql.util.PGInterval. s))
    1560 (fn [s] (if (= 1 (count s)) (= s "1") (pg-object "bit" s)))
    (18 19 25 1042 1043) nil
    (cond (:element type) (array-decoder session oid (:element type) (:base type) (:delimiter type))
          (:enum type) nil
          :else (fn [s] (pg-object (type 0) s)))))

;; -- the connection ------------------------------------------------------------------------------------------

;; A session is a map of :reader, :write, :close, :lock and :state, a volatile map with
;; :status (\I, \T or \E), :parameters of the server, :pending bytes that go before the next message, and so on.

(defn- state [session k] (get @(:state session) k))
(defn- broken! [session ^Throwable e]
  (vswap! (:state session) assoc :broken true)
  (try ((:close session)) (catch IOException _ nil))
  (fail "An I/O error occurred while sending to the backend." "08006" e))

(defn- fields-of
  "The columns that a RowDescription tells."
  [^bytes b]
  (let [n2 (fn [i] (bit-or (bit-shift-left (bit-and 255 (aget b (int i))) 8) (bit-and 255 (aget b (int (inc i))))))
        n4 (fn [i] (bit-or (bit-shift-left (long (n2 i)) 16) (long (n2 (+ (long i) 2)))))]
    (loop [i 2 left (long (n2 0)) out []]
      (if (zero? left) out
        (let [end (long (text-end b i))]
          (recur (+ end 19) (dec left)
                 (conj out {:label (String. b (int i) (int (- end i)) "UTF-8") :relation (n4 (+ end 1)) :attribute (n2 (+ end 5)) :oid (n4 (+ end 7)) :modifier (unchecked-int (n4 (+ end 13)))})))))))

(defn- read-row [^Input r]
  (let [n (long (.take2 r)) out (object-array n)]
    (dotimes [i n] (let [size (long (.take4 r))] (when-not (neg? size) (aset out i (.text r size)))))
    out))

(defn- number4
  "The number in four bytes from I."
  [^bytes b i]
  (let [i (long i)]
    (bit-or (bit-shift-left (bit-and 255 (aget b (int i))) 24) (bit-shift-left (bit-and 255 (aget b (int (+ i 1)))) 16)
            (bit-shift-left (bit-and 255 (aget b (int (+ i 2)))) 8) (bit-and 255 (aget b (int (+ i 3)))))))

(defn- take-message!
  "The next message as [type value], or nil for a notice, a notification or a setting, which can
  come at any time and are kept."
  [session]
  (let [^Input r (:reader session) type (char (long (.take1 r))) n (- (long (.take4 r)) 4)]
    (if (= type \D) [type (read-row r)]
      (let [^bytes body (.piece r n)]
        (case type
          \N (do (vswap! (:state session) update :notices (fnil conj []) (report-fields body)) nil)
          \A (let [end (long (text-end body 4)) after (long (text-end body (inc end)))]
               (vswap! (:state session) update :notifications (fnil conj [])
                       {:pid (number4 body 0) :name (String. body 4 (int (- end 4)) "UTF-8") :parameter (String. body (int (inc end)) (int (- after end 1)) "UTF-8")})
               nil)
          \S (let [end (long (text-end body 0)) after (long (text-end body (inc end)))]
               (vswap! (:state session) assoc-in [:parameters (String. body 0 (int end) "UTF-8")] (String. body (int (inc end)) (int (- after end 1)) "UTF-8"))
               nil)
          [type body])))))
(defn- next-message "The next message that belongs to an answer." [session] (or (take-message! session) (recur session)))

(defn- ready! [session ^bytes body] (vswap! (:state session) assoc :status (char (aget body 0))))

(defn- send! [session ^ByteArrayOutputStream out] ((:write session) (.toByteArray out)))

(defn- tag-count [^bytes b]
  (let [tag (String. b 0 (dec (alength b)) "UTF-8")] (or (some-> (re-find #"(?:^| )(\d+)$" tag) second parse-long) 0)))

(defn- answers
  "Read the answers up to the next ReadyForQuery, as {:results [...] :error e}. A result is
  {:fields :rows} or {:updated n}, and :suspended if it has more rows. FIELDS are the columns of the
  statements for which the server does not tell them."
  [session fields]
  (loop [now nil results [] problem nil]
    (let [[type body] (next-message session)]
      (case type
        \T (recur {:fields (fields-of body) :rows (transient [])} results problem)
        \D (let [now (or now {:fields fields :rows (transient [])})] (recur (assoc now :rows (conj! (:rows now) body)) results problem))
        \C (let [n (tag-count body)]
             (recur nil (conj results (if-let [now (or now (when (and fields (nil? problem)) {:fields fields :rows (transient [])}))]
                                        {:fields (:fields now) :rows (persistent! (:rows now)) :updated n} {:updated n})) problem))
        \s (recur nil (conj results {:fields (or (:fields now) fields) :rows (if now (persistent! (:rows now)) []) :suspended true}) problem)
        \I (recur nil (conj results {:updated 0 :empty true}) problem)
        \E (let [fields (report-fields body)]
             (when (contains? #{"FATAL" "PANIC"} (or (get fields \V) (get fields \S)))
               ;; The server closes the connection after this.
               (vswap! (:state session) assoc :broken true)
               (try ((:close session)) (catch IOException _ nil))
               (throw (error fields)))
             (recur nil results (or problem fields)))
        \Z (do (ready! session body) (vswap! (:state session) dissoc :bound) {:results results :error problem :fields (:fields now)})
        \t (let [n (bit-or (bit-shift-left (bit-and 255 (aget ^bytes body 0)) 8) (bit-and 255 (aget ^bytes body 1)))]
             (vswap! (:state session) assoc :parameter-oids
                     (mapv (fn [i] (number4 body (+ 2 (* 4 (long i))))) (range n)))
             (recur now results problem))
        ;; COPY has an interface of its own, below.
        \G (let [out (ByteArrayOutputStream.)] (message out \f (fn [b] (put-text b "COPY commands are only supported using the CopyManager API."))) 
                 ;; The copy has eaten the Sync of the extended protocol. The simple one has none.
                 (when (state session :bound) (message out \S (fn [_] nil)))
                 (send! session out) (recur now results problem))
        \H (recur now results (or problem {\S "ERROR" \C "0A000" \M "COPY commands are only supported using the CopyManager API."}))
        \2 (do (vswap! (:state session) assoc :bound true) (recur now results problem))
        (\1 \3 \n \d \c) (recur now results problem)
        (fail (str "Unexpected message of the server: " type) "08P01")))))

(defn- exchange
  "Send what F writes, after what has waited for it, and read N answers. All of the connection's
  traffic but the start goes through here."
  [session n fields f]
  (locking (:lock session)
    (when (state session :broken) (fail "This connection has been closed." "08003"))
    (when (state session :copying) (fail "A COPY operation of this connection has not ended." "55006"))
    (let [out (ByteArrayOutputStream.) before (state session :pending)]
      (vswap! (:state session) assoc :pending nil)
      (when before (put-bytes out before))
      (f out)
      (let [out (try (send! session out)
                     (let [begun (when before (answers session nil))
                           found (into [] (map (fn [_] (answers session fields))) (range n))]
                       (if (:error begun) [begun] found))
                     (catch SQLException e (throw e))
                     (catch SocketTimeoutException e (broken! session e))
                     (catch IOException e (broken! session e)))]
        out))))

(defn- results [{:keys [results error]}] (if error (throw (spool.sql.postgres/error error)) results))

(defn- simple
  "Run a text with the simple protocol, which takes several statements."
  [session text]
  (results (first (exchange session 1 nil (fn [out] (message out \Q (fn [b] (put-text b text))))))))
(defn- execute [session text] (simple session text) nil)
(defn- select
  "The rows of a query as vectors of strings, for the driver's own questions."
  [session text] (mapv vec (:rows (first (simple session text)))))
(defn- quoted [s] (str "'" (str/replace (str s) "'" "''") "'"))

;; -- types of the server ----------------------------------------------------------------------------------------

(defn- find-type
  "What there is to know of a type: a vector like the ones above, or a map with the same keys and those of
  an array, :element, :base and :delimiter, or :enum."
  [session oid]
  (or (known oid)
      (when-let [e (scalar-arrays oid)] (let [base (known e)] {0 (str "_" (first base)) 1 Types/ARRAY 2 "java.sql.Array" 3 Integer/MAX_VALUE 4 0 :element e :base base :delimiter \,}))
      (get (state session :types) oid)
      (let [[[type-name kind element delimiter category]]
            (select session (str "select t.typname, t.typtype, case when t.typcategory = 'A' then t.typelem else 0 end, e.typdelim, t.typcategory from pg_catalog.pg_type t left join pg_catalog.pg_type e on e.oid = t.typelem where t.oid = " oid))
            element (some-> element parse-long)
            found (cond (nil? type-name) {0 "unknown" 1 Types/OTHER 2 "org.postgresql.util.PGobject" 3 Integer/MAX_VALUE 4 0}
                        (pos? (long element)) (let [base (find-type session element)]
                                                {0 type-name 1 Types/ARRAY 2 "java.sql.Array" 3 Integer/MAX_VALUE 4 0 :element element :base base :delimiter (or (first delimiter) \,)})
                        (= kind "e") {0 type-name 1 Types/VARCHAR 2 "java.lang.String" 3 Integer/MAX_VALUE 4 0 :enum true}
                        :else {0 type-name 1 (case kind "c" Types/STRUCT "d" Types/DISTINCT Types/OTHER) 2 "org.postgresql.util.PGobject" 3 Integer/MAX_VALUE 4 0})]
        (vswap! (:state session) assoc-in [:types oid] found)
        found)))

(defn- oid-of
  "The number of the type with this name, or nil."
  [session type-name]
  (or (some (fn [[oid [n]]] (when (= n type-name) oid)) known)
      (get (state session :oids) type-name)
      (when-let [[[oid]] (seq (select session (str "select to_regtype(" (quoted type-name) ")::oid")))]
        (when oid (let [oid (parse-long oid)] (vswap! (:state session) assoc-in [:oids type-name] oid) oid)))))

(defn- origins!
  "Look up the tables and names of columns that come from tables."
  [session fields]
  (let [wanted (into #{} (comp (filter #(pos? (long (:relation %)))) (map (juxt :relation :attribute)) (remove (or (state session :origins) {}))) fields)]
    (when (seq wanted)
      (let [found (select session (str "select a.attrelid, a.attnum, a.attname, c.relname, n.nspname, a.attnotnull or (t.typtype = 'd' and t.typnotnull), "
                                       "pg_catalog.pg_get_expr(d.adbin, d.adrelid) like '%nextval(%' or a.attidentity <> '' "
                                       "from pg_catalog.pg_attribute a join pg_catalog.pg_class c on c.oid = a.attrelid join pg_catalog.pg_namespace n on n.oid = c.relnamespace "
                                       "join pg_catalog.pg_type t on t.oid = a.atttypid left join pg_catalog.pg_attrdef d on d.adrelid = a.attrelid and d.adnum = a.attnum "
                                       "where (a.attrelid, a.attnum) in (" (str/join "," (map (fn [[r a]] (str "(" r "," a ")")) wanted)) ")"))]
        (vswap! (:state session) update :origins (fnil into {})
                (map (fn [[r a column table schema not-null auto]] [[(parse-long r) (parse-long a)] {:column column :table table :schema schema :nullable (if (= not-null "t") 0 1) :auto (= auto "t")}])) found)))
    (state session :origins)))

(defn- size-of
  "[precision scale] of a type with its modifier."
  [oid type modifier]
  (let [m (long modifier)]
    (case (int oid)
      1700 (if (= m -1) [0 0] [(bit-and 0xffff (bit-shift-right (- m 4) 16)) (bit-and 0xffff (- m 4))])
      (1042 1043) [(if (= m -1) Integer/MAX_VALUE (- m 4)) 0]
      1560 [(max 1 m) 0]
      (1114 1184 1083 1266) (if (= m -1) [(type 3) 6] [(+ (- (long (type 3)) 6 (if (zero? m) 1 0)) m) m])
      [(type 3) (type 4)])))

(defn- columns [session fields]
  (mapv (fn [{:keys [label oid relation attribute modifier]}]
          (let [type (find-type session oid) [precision scale] (size-of oid type modifier)]
            {:label label :name label :type (type 1) :class (type 2) :type-name (type 0) :precision precision :scale scale :nullable 2
             :decode (decoder session oid type)
             :now (when (pos? (long relation))
                    (fn [] (let [{:keys [table nullable auto]} (get (origins! session fields) [relation attribute])]
                             {:table (or table "") :nullable (or nullable 2) :auto (boolean auto)
                              :type-name (if auto (case (int oid) 23 "serial" 20 "bigserial" 21 "smallserial" (type 0)) (type 0))})))}))
        fields))

;; -- parameters ---------------------------------------------------------------------------------------------------

(defn- offset-text [^ZoneOffset z] (let [id (.getId z)] (if (= id "Z") "+00" id)))
(defn- pad [n width] (let [s (str n)] (str (subs "0000000000" 0 (max 0 (- (long width) (count s)))) s)))
(defn- date-text [^LocalDate d]
  (let [y (.getYear d)] [(str (pad (if (pos? y) y (- 1 y)) 4) "-" (pad (.getMonthValue d) 2) "-" (pad (.getDayOfMonth d) 2)) (when-not (pos? y) " BC")]))
(defn- clock-text [^LocalTime t]
  ;; The server keeps microseconds.
  (let [t (.plusNanos t 500) carried (.isBefore t (.minusNanos t 500)) micros (quot (.getNano t) 1000)]
    [(str (if carried "24:00:00" (str (pad (.getHour t) 2) ":" (pad (.getMinute t) 2) ":" (pad (.getSecond t) 2))) (when (and (pos? micros) (not carried)) (str "." (pad micros 6)))) carried]))
(defn- moment-text [^LocalDateTime x zone]
  (let [x (.plusNanos x 500) x (.withNano x (* 1000 (quot (.getNano x) 1000))) [day era] (date-text (.toLocalDate x)) micros (quot (.getNano x) 1000)]
    (str day " " (pad (.getHour x) 2) ":" (pad (.getMinute x) 2) ":" (pad (.getSecond x) 2) (when (pos? micros) (str "." (pad micros 6))) zone era)))
(defn- instant-text [^java.time.Instant i]
  (let [z (.atZone i (ZoneId/systemDefault))] (moment-text (.toLocalDateTime z) (offset-text (.getOffset z)))))
(defn- date-ish [^java.util.Date x]
  (condp = (.getTime x) forever "infinity" -9223372036832400000 "-infinity"
    (cond (instance? Date x) (apply str (date-text (.toLocalDate (.atZone (java.time.Instant/ofEpochMilli (.getTime x)) (ZoneId/systemDefault)))))
          (instance? Time x) (let [z (.atZone (java.time.Instant/ofEpochMilli (.getTime x)) (ZoneId/systemDefault))] (str (first (clock-text (.toLocalTime z))) (offset-text (.getOffset z))))
          :else (instant-text (.toInstant x)))))

(def ^:private array-types {"java.lang.String" ["varchar" 1015] "long" ["int8" 1016] "int" ["int4" 1007] "short" ["int2" 1005] "double" ["float8" 1022] "float" ["float4" 1021] "boolean" ["bool" 1000]
                            "java.lang.Long" ["int8" 1016] "java.lang.Integer" ["int4" 1007] "java.lang.Double" ["float8" 1022] "java.lang.Boolean" ["bool" 1000] "java.util.UUID" ["uuid" 2951] "java.math.BigDecimal" ["numeric" 1231]})
;; What setObject and setNull take for the types of java.sql.
(def ^:private oid-for-type
  {Types/VARCHAR 1043 Types/LONGVARCHAR 1043 Types/CHAR 1042 Types/INTEGER 23 Types/TINYINT 21 Types/SMALLINT 21 Types/BIGINT 20 Types/REAL 700 Types/DOUBLE 701 Types/FLOAT 701
   Types/NUMERIC 1700 Types/DECIMAL 1700 Types/BIT 16 Types/BOOLEAN 16 Types/BINARY 17 Types/VARBINARY 17 Types/LONGVARBINARY 17 Types/BLOB 17 Types/CLOB 1043})

(defn- encode
  "[oid value] of a parameter, where the value is a string or bytes. Zero leaves the type to the server."
  [session x type]
  (let [wanted (when type (oid-for-type type 0))
        [oid value]
        (cond
          (nil? x) [0 nil]
          (string? x) [(if (:untyped-strings session) 0 1043) x]
          (or (int? x) (instance? Long x)) [20 (str x)]
          (float? x) [(if (instance? Float x) 700 701) (let [d (double x)] (cond (Double/isNaN d) "NaN" (Double/isInfinite d) (if (pos? d) "Infinity" "-Infinity") :else (str x)))]
          (decimal? x) [1700 (.toPlainString ^BigDecimal x)]
          (integer? x) [1700 (str x)]
          (boolean? x) [16 (if x "t" "f")]
          (bytes? x) [17 x]
          (instance? java.util.UUID x) [2950 (str x)]
          (instance? org.postgresql.util.PGobject x) (let [type-name (.getType ^Typed x)] [(or (when type-name (oid-of session type-name)) (fail (str "Unknown type " type-name ".") "07006")) (.getValue ^Typed x)])
          (instance? Listed x) [(.getOid ^Listed x) (str x)]
          (or (instance? Date x) (instance? Time x) (instance? Timestamp x)) [0 (date-ish x)]
          (instance? LocalDate x) [1082 (apply str (date-text x))]
          (instance? LocalDateTime x) [1114 (moment-text x "")]
          (instance? OffsetDateTime x) [1184 (moment-text (.toLocalDateTime ^OffsetDateTime x) (offset-text (.getOffset ^OffsetDateTime x)))]
          (instance? LocalTime x) [1083 (first (clock-text x))]
          (instance? OffsetTime x) [1266 (str (first (clock-text (.toLocalTime ^OffsetTime x))) (offset-text (.getOffset ^OffsetTime x)))]
          ;; The JVM's driver refuses these.
          (instance? java.time.Instant x) [1184 (instant-text x)]
          (instance? java.time.ZonedDateTime x) [1184 (instant-text (.toInstant ^java.time.ZonedDateTime x))]
          (instance? java.util.Date x) [1184 (date-ish x)]
          (char? x) [1043 (str x)]
          (ratio? x) [1700 (str x)]
          (.isArray (class x)) (let [component (loop [c (class x)] (if (.isArray ^Class c) (recur (.getComponentType ^Class c)) (.getName ^Class c)))]
                                 [(second (or (array-types component) (fail (str "Can't infer the SQL type to use for an array of " component) "07006"))) (array-text x)])
          type [wanted (str x)]
          (map? x) (fail "No hstore extension installed." "07006")
          :else (fail (str "Can't infer the SQL type to use for an instance of " (.getName (class x)) ". Use setObject() with an explicit Types value to specify the type to use.") "07006"))]
    (if (and type (not (and (= wanted 0) (or (instance? org.postgresql.util.PGobject x) (instance? java.sql.Array x)))))
      (cond (nil? x) [wanted nil]
            (= wanted 16) [16 (cond (boolean? x) value (number? x) (if (zero? x) "f" "t") :else value)]
            (and (#{20 21 23} wanted) (or (decimal? x) (float? x))) [wanted (str (bigint x))]
            (and (#{20 21 23} wanted) (boolean? x)) [wanted (if x "1" "0")]
            (= wanted 17) [17 (if (bytes? x) x (utf8 (str x)))]
            :else [wanted value])
      [oid value])))

;; -- running ---------------------------------------------------------------------------------------------------------

(defn- parse! [out statement text oids]
  (message out \P (fn [^ByteArrayOutputStream b] (put-text b statement) (put-text b text) (put2 b (count oids)) (doseq [o oids] (put4 b o)))))
(defn- bind! [out portal statement values]
  (message out \B
    (fn [^ByteArrayOutputStream b]
      (put-text b portal) (put-text b statement)
      (put2 b (count values)) (doseq [v values] (put2 b (if (bytes? v) 1 0)))
      (put2 b (count values))
      (doseq [v values] (if (nil? v) (put4 b -1) (let [^bytes data (if (bytes? v) v (utf8 v))] (put4 b (alength data)) (put-bytes b data))))
      (put2 b 0))))
(defn- describe! [out kind named] (message out \D (fn [^ByteArrayOutputStream b] (.write b (int kind)) (put-text b named))))
(defn- execute! [out portal limit] (message out \E (fn [b] (put-text b portal) (put4 b limit))))
(defn- close! [out kind named] (message out \C (fn [^ByteArrayOutputStream b] (.write b (int kind)) (put-text b named))))
(defn- sync! [out] (message out \S (fn [_] nil)))

(def ^:private none (byte-array 0))

(defn- result
  "What the layer above gets for an answer. With KEYS, the rows are those that the statement made."
  [session {:keys [fields rows updated empty] :as answer} keys more]
  (if-not fields {:updated updated}
    (let [left (volatile! (seq rows)) columns (columns session fields)
          found {:columns columns
                 :next (fn [] (or (when-let [s @left] (vreset! left (next s)) (first s))
                                  (when more (when-let [s (seq (more))] (vreset! left (next s)) (first s)))))
                 :close (fn [] (when more (more :close)) nil)}]
      (if keys {:updated updated :generated found} found))))

(defn- statement-name
  "The name under which the server keeps a statement that runs often, and whether it has it already."
  [session text oids]
  (let [threshold (long (:threshold session)) k [text oids] {:keys [n named]} (get (state session :statements) k) n (inc (long (or n 0)))]
    (cond named [named true]
          (or (zero? threshold) (< n threshold))
          (do (vswap! (:state session) update :statements (fn [all] (if (and (> (count all) 1024) (not (contains? all k))) (into {} (filter (comp :named val)) all) (assoc all k {:n n}))))
              ["" false])
          :else (let [named (str "S_" (:serial (vswap! (:state session) update :serial (fnil inc 0))))]
                  [named false]))))
(defn- keep-name! [session text oids named] (when-not (= named "") (vswap! (:state session) assoc-in [:statements [text oids]] {:n 0 :named named})))

(defn- drop-names!
  "Forget the statements that the server keeps, when there are too many of them."
  [session out]
  (let [kept (keep (fn [[_ v]] (:named v)) (state session :statements))]
    (when (> (count kept) 256)
      (doseq [k kept] (close! out \S k))
      (vswap! (:state session) assoc :statements {}))))

(defn- run-one
  "Run a statement with its values, [[oid value] ...]."
  [session text values keys {:keys [fetch-size max-rows]}]
  (locking (:lock session)
    (let [oids (mapv first values) values (mapv second values)
          streams (and fetch-size (pos? (long fetch-size)) (= \T (if (state session :pending) \T (state session :status))) (not keys))
          portal (if streams (str "C_" (:serial (vswap! (:state session) update :serial (fnil inc 0)))) "")
          limit (cond streams (if (and max-rows (pos? (long max-rows))) (min (long max-rows) (long fetch-size)) fetch-size) (and max-rows (not keys)) max-rows :else 0)
          attempt (fn []
                    (let [[named ready] (statement-name session text oids)]
                      [named ready
                       (first (exchange session 1 nil
                                (fn [out]
                                  (drop-names! session out)
                                  (when-not ready (parse! out named text oids))
                                  (bind! out portal named values) (describe! out \P portal) (execute! out portal limit)
                                  (sync! out))))]))
          [named ready answer] (attempt)
          ;; A table can have changed since the server planned a statement that it keeps.
          stale (and ready (:error answer) (#{"0A000" "26000"} (get (:error answer) \C)) (not= \E (state session :status)))
          [named _ answer] (if-not stale [named ready answer]
                             (do (vswap! (:state session) update :statements dissoc [text oids]) (attempt)))
          [found] (do (when-not (:error answer) (keep-name! session text oids named)) (results answer))
          open (volatile! (boolean (and streams (:suspended found))))]
      (result session found keys
              (when @open
                (fn ([] (locking (:lock session)
                          (when @open
                            (let [[more] (results (first (exchange session 1 (:fields found) (fn [out] (execute! out portal fetch-size) (sync! out)))))]
                              (when-not (:suspended more) (vreset! open false))
                              (:rows more)))))
                    ([_] (locking (:lock session)
                           (when (and @open (not (state session :broken)) (= \T (state session :status)))
                             (vreset! open false)
                             (results (first (exchange session 1 nil (fn [out] (close! out \P portal) (sync! out))))))))))))))

(def ^:private at-once 200)
(defn- run-batch [session text rows keys]
  (locking (:lock session)
    (let [encoded (mapv (fn [row] (mapv (fn [[x type]] (encode session x type)) row)) rows)
          ;; A null fits the type that the column has in the other rows.
          width (count (first encoded))
          merged (mapv (fn [i] (let [all (into #{} (comp (map #(first (nth % i))) (remove zero?)) encoded)] (when (= 1 (count all)) (first all)))) (range width))
          groups (partition-by first (map (fn [row] [(mapv (fn [[oid _] m] (if (zero? (long oid)) (or m 0) oid)) row merged) (mapv second row)]) encoded))
          total (count rows)]
      (loop [chunks (mapcat #(partition-all at-once %) groups) done [] made [] fields nil]
        (if-let [[chunk & more] (seq chunks)]
          (let [oids (ffirst chunk) [named ready] (statement-name session text oids)
                {:keys [results error]} (first (exchange session 1 nil
                                                 (fn [out]
                                                   (when-not ready (parse! out named text oids))
                                                   (doseq [[_ values] chunk] (bind! out "" named values) (when keys (describe! out \P "")) (execute! out "" 0))
                                                   (sync! out))))]
            (when error
              (let [at (+ (count done) (count results)) cause (spool.sql.postgres/error error)
                    counts (concat done (map :updated results) (repeat (- total at) java.sql.Statement/EXECUTE_FAILED))]
                (throw (doto (BatchUpdateException. (str "Batch entry " at " " text " was aborted: " (ex-message cause) "  Call getNextException to see other errors in the batch.")
                                                    ^String (get error \C) (int 0) (int-array counts) ^Throwable cause)
                         (.setNextException cause)))))
            (keep-name! session text oids named)
            (recur more (into done (map :updated) results) (if keys (into made (mapcat :rows) results) made) (or fields (some :fields results))))
          {:counts done :generated (when (and keys fields) (:generated (result session {:fields fields :rows made :updated 0} true nil)))})))))

(defn- prepared [session text keys]
  (let [parts (statements (returning text keys) (not= "off" (get (state session :parameters) "standard_conforming_strings")))
        parts (if (seq parts) parts [{:sql "" :from 0 :parameters 0}])
        total (reduce + (map :parameters parts))
        described (delay (locking (:lock session)
                           (vswap! (:state session) dissoc :parameter-oids)
                           (let [{:keys [sql parameters]} (last parts)
                                 answer (first (exchange session 1 nil (fn [out] (parse! out "" sql (repeat parameters 0)) (describe! out \S "") (sync! out))))]
                             (results answer)
                             {:oids (or (state session :parameter-oids) []) :fields (:fields answer)})))]
    {:parameters total
     :columns (delay (when-let [f (:fields @described)] (columns session f)))
     :parameter-types (delay (mapv (fn [oid] (let [type (find-type session oid)] {:type (type 1) :name (type 0)})) (:oids @described)))
     :run (fn [row options]
            (let [values (mapv (fn [[x type]] (encode session x type)) row)]
              (mapv (fn [{:keys [sql from parameters]}] (run-one session sql (subvec values from (+ (long from) (long parameters))) (when (= 1 (count parts)) keys) options)) parts)))
     :run-batch (when (= 1 (count parts)) (fn [rows] (run-batch session (:sql (first parts)) rows keys)))
     :close (fn [] nil)}))

;; -- the start of a connection ----------------------------------------------------------------------------------------------

(defn- hmac ^bytes [^bytes key ^bytes data]
  (.doFinal (doto (javax.crypto.Mac/getInstance "HmacSHA256") (.init (javax.crypto.spec.SecretKeySpec. key "HmacSHA256"))) data))
(defn- md5-hex [& parts]
  (let [d (MessageDigest/getInstance "MD5")] (doseq [^bytes p parts] (.update d p)) (subs (hex-text (.digest d)) 2)))
(defn- xor ^bytes [^bytes a ^bytes b] (byte-array (map bit-xor a b)))

(defn- ask [session type f]
  (let [out (ByteArrayOutputStream.)] (message out type f) (send! session out)))
(defn- rest-text [^bytes b from] (String. b (int from) (int (- (alength b) (long from))) "UTF-8"))
(defn- authentication!
  "The next message of the login, which has to be of this kind."
  [session kind]
  (let [[type ^bytes body] (next-message session)]
    (when (= type \E) (throw (error (report-fields body))))
    (when-not (and (= type \R) (or (nil? kind) (= kind (aget body 3)))) (fail "Protocol error.  Session setup failed." "08P01"))
    [(aget body 3) body]))

(defn- prepared-password
  "A password as the server has it, which prepares it with SASLprep before it hashes it."
  [^String password]
  (if (re-matches #"\p{ASCII}*" password) password
      (-> password
          (str/replace #"[\u00a0\u1680\u2000-\u200b\u202f\u205f\u3000]" " ")
          (str/replace #"[\u00ad\u034f\u1806\u180b-\u180d\u200c\u200d\u2060\ufe00-\ufe0f\ufeff]" "")
          (java.text.Normalizer/normalize java.text.Normalizer$Form/NFKC))))
(defn- scram! [session ^String password ^bytes body]
  (when-not (str/includes? (rest-text body 4) "SCRAM-SHA-256") (fail "The server offers no way to log in that this driver knows." "08004"))
  (let [b64 (fn [^bytes b] (.encodeToString (Base64/getEncoder) b)) un64 (fn [^String s] (.decode (Base64/getDecoder) s))
        nonce (b64 (let [b (byte-array 18)] (.nextBytes (SecureRandom.) b) b))
        first-part (str "n=,r=" nonce)
        _ (ask session \p (fn [b] (put-text b "SCRAM-SHA-256") (let [data (utf8 (str "n,," first-part))] (put4 b (alength data)) (put-bytes b data))))
        [_ challenge] (authentication! session 11)
        server-first (rest-text challenge 4)
        {:strs [r s i]} (into {} (map (fn [p] [(subs p 0 1) (subs p 2)])) (str/split server-first #","))
        _ (when-not (and r s i (str/starts-with? r nonce) (> (count r) (count nonce))) (fail "The server's answer to the login is not valid." "08004"))
        salted (.getEncoded (.generateSecret (javax.crypto.SecretKeyFactory/getInstance "PBKDF2WithHmacSHA256")
                                             (javax.crypto.spec.PBEKeySpec. (.toCharArray ^String (prepared-password password)) (un64 s) (int (parse-long i)) 256)))
        client-key (hmac salted (utf8 "Client Key")) stored (.digest (MessageDigest/getInstance "SHA-256") client-key)
        last-part (str "c=biws,r=" r) whole (utf8 (str first-part "," server-first "," last-part))
        proof (xor client-key (hmac stored whole))
        _ (ask session \p (fn [b] (put-bytes b (utf8 (str last-part ",p=" (b64 proof))))))
        [_ final] (authentication! session 12)]
    (when-not (= (rest-text final 4) (str "v=" (b64 (hmac (hmac salted (utf8 "Server Key")) whole))))
      (fail "The server could not prove that it knows the password." "08004"))))

(defn- log-in! [session user password]
  (let [password! (fn [method] (or password (fail (str "The server requested " method " authentication, but no password was provided.") "08004")))]
    (loop []
      (let [[kind ^bytes body] (authentication! session nil)]
        (case (int kind)
          0 nil
          3 (do (password! "password-based") (ask session \p (fn [b] (put-text b password))) (recur))
          5 (do (password! "password-based")
                (ask session \p (fn [b] (put-text b (str "md5" (md5-hex (utf8 (md5-hex (utf8 password) (utf8 user))) (Arrays/copyOfRange body 4 8))))))
                (recur))
          10 (do (password! "SCRAM-based") (scram! session password body) (recur))
          (fail (str "The authentication type " kind " is not supported.") "08004"))))))

(defn- open-socket ^Socket [host port timeout]
  (let [socket (Socket.) address (InetSocketAddress. ^String host (int port))]
    (try
      (when (.isUnresolved address) (fail "The connection attempt failed." "08001" (java.net.UnknownHostException. host)))
      (.connect socket address (int timeout))
      (.setTcpNoDelay socket true) (.setKeepAlive socket true)
      socket
      (catch java.net.ConnectException e
        (.close socket)
        (fail (str "Connection to " host ":" port " refused. Check that the hostname and port are correct and that the postmaster is accepting TCP/IP connections.") "08001" e))
      (catch IOException e (.close socket) (fail "The connection attempt failed." "08001" e))
      (catch Throwable e (.close socket) (throw e)))))

(defn- transport
  "A connection to the server, with TLS as the mode asks for it."
  [{:keys [host port timeout mode roots]}]
  (let [socket (open-socket host port timeout) in (.getInputStream socket) out (.getOutputStream socket)
        plain {:socket socket :in in :write (fn [^bytes b] (.write out b) (.flush out)) :close (fn [] (.close socket))}
        secure? (and (not (#{"disable" "allow"} mode))
                     (let [b (ByteArrayOutputStream.)]
                       (put4 b 8) (put4 b 80877103)
                       ((:write plain) (.toByteArray b))
                       (case (char (.read in)) \S true \N false (do (.close socket) (fail "An error occurred while setting up the SSL connection." "08P01")))))]
    (cond
      secure? (let [room (byte-array 32768)
                    c (try (tls/client host {:send (:write plain) :close (:close plain)
                                             :recv (fn [] (let [n (.read in room)] (when (pos? n) (Arrays/copyOf room n))))}
                                       (case mode "verify-full" {:verify :full :roots roots} "verify-ca" {:verify :ca :roots roots} {:verify :none}))
                        (catch IOException e (fail (str "SSL error: " (ex-message e)) "08006" e)))]
                {:socket socket :in (tls/input-stream c) :write (fn [b] (tls/write! c b)) :close (fn [] (tls/close! c))})
      (#{"require" "verify-ca" "verify-full"} mode) (do (.close socket) (fail "The server does not support SSL." "08004"))
      :else plain)))

(defn- cancel!
  "Ask the server to stop what the session does, over a connection of its own."
  [session]
  (when-let [[pid secret] (state session :key)]
    (let [{:keys [write close]} (transport (assoc (:target session) :timeout 10000)) b (ByteArrayOutputStream.)]
      (put4 b 16) (put4 b 80877102) (put4 b pid) (put4 b secret)
      (try (write (.toByteArray b)) (finally (close))))))

(defn- start-session [target user database password settings]
  (let [{:keys [socket in write close]} (transport target)
        session {:reader (Reader. in (byte-array 65536) 0 0) :write write :close close :socket socket :lock (Object.) :target target
                 :threshold (:threshold target) :state (volatile! {:status \I :statements {}})}]
    (try
      (when-let [ms (:socket-timeout target)] (.setSoTimeout ^Socket socket (int ms)))
      (let [b (ByteArrayOutputStream.)]
        (message b nil (fn [^ByteArrayOutputStream b]
                         (put4 b 196608)
                         (doseq [[k v] (merge {"user" user "database" database "client_encoding" "UTF8" "DateStyle" "ISO" "TimeZone" (.getId (ZoneId/systemDefault)) "extra_float_digits" "2"
                                               "bytea_output" "hex"} settings)]
                           (put-text b k) (put-text b v))
                         (.write b 0)))
        (write (.toByteArray b)))
      (log-in! session user password)
      (loop []
        (let [[type ^bytes body] (next-message session)]
          (case type
            \K (do (vswap! (:state session) assoc :key [(number4 body 0) (number4 body 4)]) (recur))
            \Z (ready! session body)
            \E (throw (error (report-fields body)))
            (recur))))
      session
      (catch IOException e (try (close) (catch IOException _ nil)) (fail "The connection attempt failed." "08001" e))
      (catch Throwable e (try (close) (catch IOException _ nil)) (throw e)))))

;; -- COPY -------------------------------------------------------------------------------------------------------------------------

(definterface Copy
  (getFormat []) (getFieldCount []) (getFieldFormat [i]) (isActive []) (cancelCopy []) (getHandledRowCount [])
  (writeToCopy [data from n]) (flushCopy []) (endCopy []) (readFromCopy []) (readFromCopy [block]))
(defclass! "org.postgresql.copy.CopyOperation" ["java.lang.Object"])
(def ^:private copy-in-class (spool.host/declare-class! "org.postgresql.copy.CopyIn" ["org.postgresql.copy.CopyOperation"]))
(def ^:private copy-out-class (spool.host/declare-class! "org.postgresql.copy.CopyOut" ["org.postgresql.copy.CopyOperation"]))

(defn- traffic
  "Do some of the connection's traffic. A connection that breaks has no use any more."
  [session f]
  (locking (:lock session)
    (when (state session :broken) (fail "This connection has been closed." "08003"))
    (try (f) (catch SQLException e (throw e)) (catch IOException e (broken! session e)))))

(defn- copying
  "Start a COPY command. The answer is its Copy. IN tells which direction is expected."
  [session text in]
  (traffic session
    (fn []
      (let [out (ByteArrayOutputStream.) before (state session :pending)]
        (when (state session :copying) (fail "A COPY operation of this connection has not ended." "55006"))
        (vswap! (:state session) assoc :pending nil)
        (when before (put-bytes out before))
        (message out \Q (fn [b] (put-text b text)))
        (send! session out)
        (when before (results (answers session nil)))
        (let [^bytes about (loop []
                             (let [[type body] (next-message session)]
                               (cond (= type (if in \G \H)) body
                                     (= type \G) (let [b (ByteArrayOutputStream.)] (message b \f (fn [b] (put-text b "another direction is expected"))) (send! session b)
                                                   (answers session nil) (fail "CopyIn copy direction can't receive data" "55000"))
                                     (= type \H) (do (answers session nil) (fail "CopyOut copy direction can't send data" "55000"))
                                     (= type \E) (do (answers session nil) (throw (error (report-fields body))))
                                     (contains? #{\C \I \T} type) (do (answers session nil) (fail "The statement is not a COPY command." "55000"))
                                     :else (recur))))
              active (volatile! true) handled (volatile! -1)
              _ (vswap! (:state session) assoc :copying true)
              over! (fn [] (vreset! active false) (vswap! (:state session) dissoc :copying))
              ended! (fn [] (over!) (let [n (:updated (first (results (answers session nil))) -1)] (vreset! handled n) n))
              open! (fn [] (when-not @active (fail "Tried to write to or read from an inactive COPY operation" "55000")))
              next! (fn [] (traffic session
                             (fn []
                               (when @active
                                 (loop []
                                   (let [[type body] (next-message session)]
                                     (case type
                                       \d body
                                       \c (recur)
                                       \C (do (vreset! handled (tag-count body)) (over!) (results (answers session nil)) nil)
                                       \E (do (over!) (answers session nil) (throw (error (report-fields body))))
                                       (recur))))))))]
          (spool.host/classify-proxy! (if in copy-in-class copy-out-class)
            (proxy [Copy] []
              (getFormat [] (long (aget about 0)))
              (getFieldCount [] (bit-or (bit-shift-left (bit-and 255 (aget about 1)) 8) (bit-and 255 (aget about 2))))
              (getFieldFormat [i] (long (aget about (int (+ 4 (* 2 (long i)))))))
              (isActive [] @active)
              (getHandledRowCount [] @handled)
              (writeToCopy [data from n]
                (open!)
                (traffic session (fn [] (let [b (ByteArrayOutputStream.)] (message b \d (fn [^ByteArrayOutputStream b] (.write b ^bytes data (int from) (int n)))) (send! session b)))) nil)
              (flushCopy [] nil)
              (endCopy [] (open!) (traffic session (fn [] (let [b (ByteArrayOutputStream.)] (message b \c (fn [_] nil)) (send! session b)) (ended!))))
              (cancelCopy []
                (open!)
                (if in
                  (traffic session (fn [] (let [b (ByteArrayOutputStream.)] (message b \f (fn [b] (put-text b "Copy cancel requested."))) (send! session b))
                                     (over!) (answers session nil)))
                  (do (cancel! session) (try (while (next!)) (catch SQLException e (when-not (= "57014" (.getSQLState e)) (throw e))))))
                nil)
              (readFromCopy ([] (next!)) ([_] (next!))))))))))

(definterface CopyFunctions (copyIn [text]) (copyIn [text from]) (copyIn [text from size]) (copyOut [text]) (copyOut [text to]))
(def ^:private copy-manager-class (spool.host/declare-class! "org.postgresql.copy.CopyManager" ["java.lang.Object"]))
(defn- copy-manager [session before!]
  (let [copying (fn [session text in] (before!) (copying session text in))
        in (fn [text from size]
             (let [^Copy c (copying session text true) reader (instance? java.io.Reader from) room (if reader (char-array size) (byte-array size))]
               (try
                 (loop []
                   (let [n (if reader (.read ^java.io.Reader from ^chars room) (.read ^java.io.InputStream from ^bytes room))]
                     (when-not (neg? n)
                       (when (pos? n)
                         (if reader (let [b (utf8 (String. ^chars room 0 n))] (.writeToCopy c b 0 (alength b))) (.writeToCopy c room 0 n)))
                       (recur))))
                 (.endCopy c)
                 (finally (when (.isActive c) (.cancelCopy c))))))]
    (spool.host/classify-proxy! copy-manager-class
      (proxy [CopyFunctions] []
        (copyIn ([text] (copying session text true)) ([text from] (in text from 65536)) ([text from size] (in text from size)))
        (copyOut
          ([text] (copying session text false))
          ([text to]
           (let [^Copy c (copying session text false)]
             (try
               (if (instance? java.io.Writer to)
                 ;; A message has whole rows, so no character is cut in two.
                 (loop [] (when-let [b (.readFromCopy c)] (.write ^java.io.Writer to (String. ^bytes b "UTF-8")) (recur)))
                 (loop [] (when-let [b (.readFromCopy c)] (.write ^java.io.OutputStream to ^bytes b) (recur))))
               (.getHandledRowCount c)
               (finally (when (.isActive c) (.cancelCopy c)))))))))))
(__register-class-ctor! "org.postgresql.copy.CopyManager" (fn [connection] (.getCopyAPI ^org.postgresql.PGConnection connection)))

;; -- LISTEN -----------------------------------------------------------------------------------------------------------------------

(defclass! "org.postgresql.PGConnection" ["java.lang.Object"])
(defclass! "org.postgresql.core.BaseConnection" ["org.postgresql.PGConnection" "java.sql.Connection"])
(definterface Notification (getName []) (getParameter []) (getPID []))
(def ^:private notification-class (spool.host/declare-class! "org.postgresql.PGNotification" ["java.lang.Object"]))
(defn- notifications!
  "The notifications that have come. Without any, wait for one for this many milliseconds, or for
  as long as it takes with zero."
  [session ms]
  (locking (:lock session)
    (let [^Socket socket (:socket session) before (.getSoTimeout socket)]
      (when (and ms (empty? (state session :notifications)))
        (let [end (when (pos? (long ms)) (+ (System/nanoTime) (* 1000000 (long ms))))]
          (try
            (loop []
              (when (empty? (state session :notifications))
                (let [left (if end (quot (- (long end) (System/nanoTime)) 1000000) 0)]
                  (when (or (nil? end) (pos? left))
                    (.setSoTimeout socket (int left))
                    (when-let [[type body] (take-message! session)]
                      (if (= type \E) (broken! session (error (report-fields body))) (fail (str "Unexpected message of the server: " type) "08P01")))
                    (recur)))))
            (catch SocketTimeoutException _ nil)
            (catch SQLException e (throw e))
            (catch IOException e (broken! session e))
            (finally (when-not (.isClosed socket) (.setSoTimeout socket before))))))
      (let [found (state session :notifications)]
        (vswap! (:state session) dissoc :notifications)
        (object-array (map (fn [{:keys [pid name parameter]}]
                             (spool.host/classify-proxy! notification-class
                               (proxy [Notification] [] (getName [] name) (getParameter [] parameter) (getPID [] pid))))
                           found))))))

;; -- metadata ------------------------------------------------------------------------------------------------------------------

(defn- metadata [session info]
  (let [catalog (:catalog info)
        lit quoted
        where (fn [& pairs] (apply str (for [[column pattern] (partition 2 pairs) :when pattern] (str " and " column " like " (lit pattern)))))
        same (fn [& pairs] (apply str (for [[column value] (partition 2 pairs) :when value] (str " and " column " = " (lit value)))))
        table (fn [labels rows] (sql/rows labels rows))
        number (fn [s] (some-> s parse-long int))
        kind (str "case when n.nspname ~ '^pg_' or n.nspname = 'information_schema' then case "
                  "when c.relkind in ('r','p') and n.nspname = 'pg_toast' then 'SYSTEM TOAST TABLE' when c.relkind in ('i','I') and n.nspname = 'pg_toast' then 'SYSTEM TOAST INDEX' "
                  "when n.nspname ~ '^pg_temp' then case c.relkind when 'r' then 'TEMPORARY TABLE' when 'i' then 'TEMPORARY INDEX' when 'S' then 'TEMPORARY SEQUENCE' when 'v' then 'TEMPORARY VIEW' end "
                  "else case c.relkind when 'r' then 'SYSTEM TABLE' when 'v' then 'SYSTEM VIEW' when 'i' then 'SYSTEM INDEX' end end "
                  "else case c.relkind when 'r' then 'TABLE' when 'p' then 'PARTITIONED TABLE' when 'i' then 'INDEX' when 'I' then 'PARTITIONED INDEX' when 'S' then 'SEQUENCE' when 'v' then 'VIEW' "
                  "when 'c' then 'TYPE' when 'f' then 'FOREIGN TABLE' when 'm' then 'MATERIALIZED VIEW' end end")
        rule "case %s when 'a' then 3 when 'c' then 0 when 'n' then 2 when 'd' then 4 when 'r' then 1 end"
        keys-query (fn [conditions order]
                     (table ["PKTABLE_CAT" "PKTABLE_SCHEM" "PKTABLE_NAME" "PKCOLUMN_NAME" "FKTABLE_CAT" "FKTABLE_SCHEM" "FKTABLE_NAME" "FKCOLUMN_NAME" "KEY_SEQ" "UPDATE_RULE" "DELETE_RULE" "FK_NAME" "PK_NAME" "DEFERRABILITY"]
                       (for [[ps pt pc fs ft fc i u d fk pk deferred]
                             (select session (str "select pn.nspname, pc.relname, pa.attname, fn.nspname, fc.relname, fa.attname, k.i, " (format rule "con.confupdtype") ", " (format rule "con.confdeltype")
                                                  ", con.conname, pkc.relname, case when con.condeferrable and con.condeferred then 5 when con.condeferrable then 6 else 7 end "
                                                  "from pg_catalog.pg_constraint con cross join lateral generate_subscripts(con.conkey, 1) k(i) "
                                                  "join pg_catalog.pg_class pc on pc.oid = con.confrelid join pg_catalog.pg_namespace pn on pn.oid = pc.relnamespace "
                                                  "join pg_catalog.pg_class fc on fc.oid = con.conrelid join pg_catalog.pg_namespace fn on fn.oid = fc.relnamespace "
                                                  "join pg_catalog.pg_attribute pa on pa.attrelid = pc.oid and pa.attnum = con.confkey[k.i] join pg_catalog.pg_attribute fa on fa.attrelid = fc.oid and fa.attnum = con.conkey[k.i] "
                                                  "left join pg_catalog.pg_class pkc on pkc.oid = con.conindid where con.contype = 'f'" conditions " order by " order))]
                         [catalog ps pt pc catalog fs ft fc (number i) (number u) (number d) fk pk (number deferred)])))]
    {"getTables" (fn [_ schema pattern types]
                   (let [types (some-> types vec)]
                     (table ["TABLE_CAT" "TABLE_SCHEM" "TABLE_NAME" "TABLE_TYPE" "REMARKS" "TYPE_CAT" "TYPE_SCHEM" "TYPE_NAME" "SELF_REFERENCING_COL_NAME" "REF_GENERATION"]
                       (for [[s t k r] (select session (str "select * from (select n.nspname s, c.relname t, " kind " k, d.description r from pg_catalog.pg_namespace n join pg_catalog.pg_class c on c.relnamespace = n.oid "
                                                            "left join pg_catalog.pg_description d on d.objoid = c.oid and d.objsubid = 0 and d.classoid = 'pg_class'::regclass where true"
                                                            (where "n.nspname" schema "c.relname" pattern) ") x where k is not null"
                                                            (when types (str " and k in (" (str/join "," (map lit (or (seq types) [""]))) ")")) " order by k, s, t"))]
                         [catalog s t k r "" "" "" "" ""]))))
     "getTableTypes" (fn [] (table ["TABLE_TYPE"] (map vector ["FOREIGN TABLE" "INDEX" "MATERIALIZED VIEW" "PARTITIONED INDEX" "PARTITIONED TABLE" "SEQUENCE" "SYSTEM INDEX" "SYSTEM TABLE" "SYSTEM TOAST INDEX" "SYSTEM TOAST TABLE" "SYSTEM VIEW"
                                                               "TABLE" "TEMPORARY INDEX" "TEMPORARY SEQUENCE" "TEMPORARY TABLE" "TEMPORARY VIEW" "TYPE" "VIEW"])))
     "getSchemas" (fn [& [_ pattern]]
                    (table ["TABLE_SCHEM" "TABLE_CATALOG"]
                      (for [[s] (select session (str "select nspname from pg_catalog.pg_namespace where nspname <> 'pg_toast' and nspname !~ '^pg_(toast_)?temp_'" (where "nspname" pattern) " order by 1"))] [s catalog])))
     "getCatalogs" (fn [] (table ["TABLE_CAT"] (select session "select datname from pg_catalog.pg_database where datallowconn order by 1")))
     "getColumns" (fn [_ schema pattern column]
                    (table ["TABLE_CAT" "TABLE_SCHEM" "TABLE_NAME" "COLUMN_NAME" "DATA_TYPE" "TYPE_NAME" "COLUMN_SIZE" "BUFFER_LENGTH" "DECIMAL_DIGITS" "NUM_PREC_RADIX" "NULLABLE" "REMARKS" "COLUMN_DEF" "SQL_DATA_TYPE"
                            "SQL_DATETIME_SUB" "CHAR_OCTET_LENGTH" "ORDINAL_POSITION" "IS_NULLABLE" "SCOPE_CATALOG" "SCOPE_SCHEMA" "SCOPE_TABLE" "SOURCE_DATA_TYPE" "IS_AUTOINCREMENT" "IS_GENERATEDCOLUMN"]
                      (doall
                        (for [[s t c oid modifier not-null default identity generated i remark]
                              (select session (str "select n.nspname, c.relname, a.attname, a.atttypid, a.atttypmod, a.attnotnull or (t.typtype = 'd' and t.typnotnull), pg_catalog.pg_get_expr(d.adbin, d.adrelid), a.attidentity, "
                                                   (if (>= (long (:major info)) 12) "a.attgenerated" "''")
                                                   ", row_number() over (partition by a.attrelid order by a.attnum), e.description from pg_catalog.pg_namespace n join pg_catalog.pg_class c on c.relnamespace = n.oid "
                                                   "join pg_catalog.pg_attribute a on a.attrelid = c.oid join pg_catalog.pg_type t on t.oid = a.atttypid left join pg_catalog.pg_attrdef d on d.adrelid = a.attrelid and d.adnum = a.attnum "
                                                   "left join pg_catalog.pg_description e on e.objoid = c.oid and e.objsubid = a.attnum and e.classoid = 'pg_class'::regclass "
                                                   "where c.relkind in ('r','p','v','f','m') and a.attnum > 0 and not a.attisdropped" (where "n.nspname" schema "c.relname" pattern) " order by n.nspname, c.relname, a.attnum"))
                              :when (or (nil? column) ((sql/like column) c))]
                          (let [oid (parse-long oid) type (find-type session oid) [size scale] (size-of oid type (parse-long modifier))
                                auto (or (not= identity "") (boolean (some-> default (str/includes? "nextval("))))]
                            [catalog s t c (int (type 1)) (if (and auto (= identity "")) (case (int oid) 23 "serial" 20 "bigserial" 21 "smallserial" (type 0)) (type 0)) (int size) nil (int scale) (int (if (= (type 1) Types/BIT) 2 10))
                             (int (if (= not-null "t") 0 1)) remark (when (= generated "") default) nil nil (when (#{1042 1043 25} oid) (int size)) (number i) (if (= not-null "t") "NO" "YES") nil nil nil nil
                             (if auto "YES" "NO") (if (= generated "") "NO" "YES")])))))
     "getPrimaryKeys" (fn [_ schema name]
                        (table ["TABLE_CAT" "TABLE_SCHEM" "TABLE_NAME" "COLUMN_NAME" "KEY_SEQ" "PK_NAME"]
                          (for [[s t c i pk] (select session (str "select n.nspname, c.relname, a.attname, k.i + 1, ic.relname from pg_catalog.pg_index x join pg_catalog.pg_class c on c.oid = x.indrelid "
                                                                  "join pg_catalog.pg_class ic on ic.oid = x.indexrelid join pg_catalog.pg_namespace n on n.oid = c.relnamespace cross join lateral generate_subscripts(x.indkey, 1) k(i) "
                                                                  "join pg_catalog.pg_attribute a on a.attrelid = c.oid and a.attnum = x.indkey[k.i] where x.indisprimary and k.i < x.indnkeyatts" (same "n.nspname" schema "c.relname" name) " order by c.relname, ic.relname, k.i"))]
                            [catalog s t c (number i) pk])))
     "getImportedKeys" (fn [_ schema name] (keys-query (same "fn.nspname" schema "fc.relname" name) "pn.nspname, pc.relname, con.conname, k.i"))
     "getExportedKeys" (fn [_ schema name] (keys-query (same "pn.nspname" schema "pc.relname" name) "fn.nspname, fc.relname, con.conname, k.i"))
     "getIndexInfo" (fn [_ schema name unique _]
                      (table ["TABLE_CAT" "TABLE_SCHEM" "TABLE_NAME" "NON_UNIQUE" "INDEX_QUALIFIER" "INDEX_NAME" "TYPE" "ORDINAL_POSITION" "COLUMN_NAME" "ASC_OR_DESC" "CARDINALITY" "PAGES" "FILTER_CONDITION" "REMARKS"]
                        (for [[s t unique index type i column down n pages filter remark]
                              (select session (str "select n.nspname, c.relname, x.indisunique, ic.relname, case when x.indisclustered then 1 when am.amname = 'hash' then 2 else 3 end, k.i, "
                                                   "trim(both '\"' from pg_catalog.pg_get_indexdef(ic.oid, k.i, false)), case when am.amname = 'btree' then (x.indoption[k.i - 1] & 1) end, ic.reltuples, ic.relpages, "
                                                   "pg_catalog.pg_get_expr(x.indpred, x.indrelid), pg_catalog.obj_description(ic.oid, 'pg_class') from pg_catalog.pg_index x join pg_catalog.pg_class c on c.oid = x.indrelid "
                                                   "join pg_catalog.pg_class ic on ic.oid = x.indexrelid join pg_catalog.pg_namespace n on n.oid = c.relnamespace join pg_catalog.pg_am am on am.oid = ic.relam "
                                                   "cross join lateral generate_series(1, x.indnatts) k(i) where true" (when unique " and x.indisunique") (same "n.nspname" schema "c.relname" name)
                                                   " order by not x.indisunique, 5, ic.relname, k.i"))]
                          [catalog s t (= unique "f") nil index (number type) (number i) column (case down "0" "A" "1" "D" nil) (some-> n parse-double) (some-> pages parse-long) filter remark])))
     "storesLowerCaseIdentifiers" (fn [] true) "storesUpperCaseIdentifiers" (fn [] false) "storesMixedCaseIdentifiers" (fn [] false) "supportsMixedCaseIdentifiers" (fn [] false)
     "getExtraNameCharacters" (fn [] "") "getCatalogTerm" (fn [] "database") "getSchemaTerm" (fn [] "schema") "supportsForeignKeys" (fn [] true)
     "getDefaultTransactionIsolation" (fn [] Connection/TRANSACTION_READ_COMMITTED)}))

;; -- addresses ---------------------------------------------------------------------------------------------------------------------

(defn- decoded [s] (java.net.URLDecoder/decode ^String s "UTF-8"))
(defn- address
  "The parts of jdbc:postgresql://host:port,host:port/database?settings."
  [url]
  (let [[before query] (str/split (subs url (count "jdbc:postgresql:")) #"\?" 2)
        settings (into {} (map (fn [p] (let [[k v] (str/split p #"=" 2)] [k (decoded (or v ""))]))) (remove str/blank? (str/split (or query "") #"&")))
        [_ hosts database] (re-matches #"(?://([^/]*))?/?(.*)" before)]
    {:hosts (for [h (if (str/blank? hosts) ["localhost"] (str/split hosts #","))]
              (let [[_ v6 host port] (re-matches #"(?:\[([^\]]+)\]|([^:]*))(?::(\d+))?" h)]
                (when-not (or v6 host) (fail (str "Unable to parse URL " url) "08001"))
                [(or v6 (if (= host "") "localhost" host)) (if port (parse-long port) 5432)]))
     :database (when-not (str/blank? database) (decoded database)) :settings settings}))

(def ^:private levels
  {Connection/TRANSACTION_READ_UNCOMMITTED "READ UNCOMMITTED" Connection/TRANSACTION_READ_COMMITTED "READ COMMITTED"
   Connection/TRANSACTION_REPEATABLE_READ "REPEATABLE READ" Connection/TRANSACTION_SERIALIZABLE "SERIALIZABLE"})

;; Settings that make no difference here, or whose effect this driver has anyway.
(def ^:private harmless
  #{"reWriteBatchedInserts" "preparedStatementCacheQueries" "preparedStatementCacheSizeMiB" "databaseMetadataCacheFields" "databaseMetadataCacheFieldsMiB" "tcpKeepAlive" "tcpNoDelay" "binaryTransfer" "loggerLevel" "loggerFile"
    "defaultRowFetchSize" "assumeMinServerVersion" "logUnclosedConnections" "disableColumnSanitiser" "unknownLength" "readOnlyMode" "adaptiveFetch" "receiveBufferSize" "sendBufferSize"
    "preferQueryMode" "cancelSignalTimeout" "allowEncodingChanges" "cleanupSavepoints"})
(def ^:private understood
  #{"user" "password" "ssl" "sslmode" "sslrootcert" "sslfactory" "loginTimeout" "connectTimeout" "socketTimeout" "prepareThreshold" "ApplicationName" "currentSchema" "options" "stringtype" "readOnly"})

(defn- connect [url properties]
  (let [{:keys [hosts database settings]} (address url)
        settings (merge properties settings)
        _ (when-let [odd (seq (remove (some-fn harmless understood) (keys settings)))]
            (fail (str "This driver does not know the settings " (str/join ", " (sort odd))) "08001"))
        {:strs [user password ssl sslmode sslrootcert sslfactory loginTimeout connectTimeout socketTimeout prepareThreshold ApplicationName currentSchema options stringtype readOnly]} settings
        _ (when-not (contains? #{nil "varchar" "unspecified"} stringtype) (fail (str "Unsupported value for stringtype parameter: " stringtype) "22023"))
        user (or user (System/getProperty "user.name")) database (or database user)
        seconds (fn [s default] (if s (* 1000 (long (parse-long s))) default))
        mode (cond sslmode sslmode (not (contains? #{"true" ""} ssl)) "prefer" (= sslfactory "org.postgresql.ssl.NonValidatingFactory") "require" :else "verify-full")
        _ (when-not (contains? #{nil "org.postgresql.ssl.NonValidatingFactory" "org.postgresql.ssl.LibPQFactory" "org.postgresql.ssl.DefaultJavaSSLFactory"} sslfactory) (fail (str "This driver cannot use the sslfactory " sslfactory) "08001"))
        own-roots (java.io.File. (str (System/getProperty "user.home")) ".postgresql/root.crt") roots (or sslrootcert (when (.exists own-roots) (str own-roots)))
        _ (when-not (contains? #{"disable" "allow" "prefer" "require" "verify-ca" "verify-full"} mode) (fail (str "Invalid sslmode value: " mode) "22023"))
        more (cond-> {"application_name" (or ApplicationName "PostgreSQL JDBC Driver")} currentSchema (assoc "search_path" currentSchema) options (assoc "options" options))
        session (loop [[[host port] & others] hosts]
                  (let [target {:host host :port port :timeout (seconds (or connectTimeout loginTimeout) 10000) :mode mode :roots roots :socket-timeout (seconds socketTimeout nil)
                                :threshold (or (some-> prepareThreshold parse-long) 5)}
                        r (try (start-session target user database password more)
                               (catch SQLException e (if (and others (= "08001" (.getSQLState e))) nil (throw e))))]
                    (or r (recur others))))
        session (assoc session :untyped-strings (= stringtype "unspecified"))
        version (get (state session :parameters) "server_version")
        [major minor] (map parse-long (re-seq #"\d+" version))
        info {:url url :user user :catalog database :product "PostgreSQL" :version version :major major :minor (or minor 0) :driver "PostgreSQL JDBC Driver" :read-only (= readOnly "true")
              :isolation Connection/TRANSACTION_READ_COMMITTED :levels (set (keys levels))}
        end! (fn [text] (if (state session :pending) (do (vswap! (:state session) assoc :pending nil) nil) (execute session text)))
        clear! (fn [] (vswap! (:state session) dissoc :notices) nil)]
    (sql/connection
      {:run (fn [text {:keys [keys fetch-size] :as options}]
              (clear!)
              (let [text (returning text keys)]
                ;; Rows by and by need a portal.
                (if (and fetch-size (pos? (long fetch-size)) (or (state session :pending) (= \T (state session :status))) (= 1 (count (statements (str/replace text "?" "??") true))))
                  [(run-one session text [] keys options)]
                  (mapv (fn [r] (result session r keys nil)) (simple session text)))))
       :prepare (fn [text {:keys [keys]}]
                  (let [p (prepared session text keys)] (assoc p :run (let [run (:run p)] (fn [row options] (clear!) (run row options))))))
       :begin (fn [{:keys [read-only]}]
                (let [b (ByteArrayOutputStream.)]
                  (message b \Q (fn [b] (put-text b (if read-only "BEGIN READ ONLY" "BEGIN"))))
                  (vswap! (:state session) assoc :pending (.toByteArray b))))
       :commit (fn [] (end! "COMMIT")) :rollback (fn [] (end! "ROLLBACK"))
       :exec (fn [text] (execute session text))
       :cancel (fn [] (cancel! session))
       :isolation! (fn [level] (execute session (str "SET SESSION CHARACTERISTICS AS TRANSACTION ISOLATION LEVEL " (levels level))))
       :read-only! (fn [x] (execute session (str "SET SESSION CHARACTERISTICS AS TRANSACTION READ " (if x "ONLY" "WRITE"))))
       :network-timeout! (fn [ms] (.setSoTimeout ^Socket (:socket session) (int ms)))
       :warnings (fn [] (map (fn [n] (SQLWarning. ^String (get n \M) ^String (get n \C))) (state session :notices))) :clear-warnings clear!
       :broken? (fn [] (state session :broken))
       :schema (fn [] (ffirst (select session "select current_schema()")))
       :schema! (fn [s] (execute session (str "SET SESSION search_path TO " (if s (quoted s) "DEFAULT"))))
       :array (fn [type-name xs]
                (let [element (or (oid-of session (str/lower-case type-name)) (fail (str "Unable to find server array type for provided name " type-name ".") "42602"))
                      oid (or (some (fn [[a e]] (when (= e element) a)) scalar-arrays) (oid-of session (str type-name "[]")) (fail (str "Unable to find server array type for provided name " type-name ".") "42602"))
                      type (find-type session element)]
                  (when xs (sql-array oid [(type 0) (type 1)] (array-text xs) (delay (object-array xs))))))
       :abort (fn [] (vswap! (:state session) assoc :broken true) (try (.close ^Socket (:socket session)) (catch IOException _ nil)) nil)
       :wraps #{"org.postgresql.PGConnection" "org.postgresql.core.BaseConnection"}
       :methods (fn [before!]
                {"getCopyAPI" (fn [_] (copy-manager session before!))
                 "getBackendPID" (fn [_] (first (state session :key)))
                 "getParameterStatus" (fn [_ k] (get (state session :parameters) k))
                 "getNotifications" (fn ([_] (execute session "") (notifications! session nil)) ([_ ms] (notifications! session ms)))})
       :close (fn [] (locking (:lock session)
                       (when-not (state session :broken)
                         (vswap! (:state session) assoc :broken true)
                         (try (ask session \X (fn [_] nil)) (catch IOException _ nil))
                         (try ((:close session)) (catch IOException _ nil)))
                       nil))
       :metadata (metadata session info)
       :info info}
      {:fail fail})))

(jdbc/add-driver! "jdbc:postgresql:" connect)

(def ^:private source-properties
  (defproperties SourceProperties
    [[url String] [user String] [password String] [databaseName String] [serverName String] [portNumber int] [ssl boolean] [sslMode String]
     [applicationName String] [currentSchema String] [loginTimeout int] [connectTimeout int] [socketTimeout int] [prepareThreshold int]]))
(defclass! "org.postgresql.ds.PGSimpleDataSource" ["spool.sql.postgres.SourceProperties" "javax.sql.DataSource"]
  (fn []
    (jdbc/data-source source-properties {:serverName "localhost" :portNumber 0}
      (fn [{:keys [url databaseName serverName portNumber user password] :as settings}]
        [(or url (str "jdbc:postgresql://" serverName (when (pos? (long portNumber)) (str ":" portNumber)) "/" databaseName)) user password
         (into {} (for [[k setting] {:ssl "ssl" :sslMode "sslmode" :applicationName "ApplicationName" :currentSchema "currentSchema" :loginTimeout "loginTimeout"
                                     :connectTimeout "connectTimeout" :socketTimeout "socketTimeout" :prepareThreshold "prepareThreshold"}
                        :when (some? (get settings k))]
                    [setting (str (get settings k))]))]))))
