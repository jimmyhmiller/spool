(ns spool.sql
  "The objects of JDBC over a session with a database, which is a map of functions:

    :run       [sql options] runs the statements in a text and answers their results
    :prepare   [sql options] answers {:parameters n, :columns [...], :run [values options],
               :run-batch [rows of values], :close []}
    :begin     [{:isolation :read-only}] :commit [] :rollback [] and :exec [sql]
    :isolation! [level] and :close []
    :broken?   [] whether the connection was lost, which can be left out
    :methods   [before] more methods of the connection. Those that run statements call before
               first, which starts a transaction if it is time for one
    :info      facts of the connection, :metadata the methods of DatabaseMetaData

  A result is {:updated n} or {:columns [...], :next [], :close []}, where :next
  answers the values of a row, or nil. :run answers several. :generated can have the result with the
  keys that an insert has made. A column is a map with :label, :name, :table,
  :type (of java.sql.Types), :type-name and :class, and :decode, a function from
  what is in the row to what getObject answers."
  (:require [clojure.string :as str])
  (:import (java.io ByteArrayInputStream InputStream Reader StringReader)
           (java.sql Blob Clob Connection DatabaseMetaData Date ParameterMetaData PreparedStatement ResultSet ResultSetMetaData
                     Savepoint SQLException SQLFeatureNotSupportedException Statement Time Timestamp)
           (java.time LocalDate LocalDateTime LocalTime ZoneId)))

(defn fail
  "Throw an SQLException."
  ([message] (throw (SQLException. ^String message)))
  ([message state] (throw (SQLException. ^String message ^String state)))
  ([message state code] (throw (SQLException. ^String message ^String state (int code)))))
(defn like
  "A predicate for a pattern of LIKE, where nil is for every name."
  [^String pattern]
  (if (nil? pattern) (constantly true)
      (let [re (re-pattern (str "(?is)" (str/join (map (fn [[t]] (cond (= t "%") ".*" (= t "_") "."
                                                                      (= 2 (count t)) (java.util.regex.Pattern/quote (subs t 1)) :else (java.util.regex.Pattern/quote t)))
                                                      (re-seq #"(?s)(\\.|.)" pattern)))))]
        (fn [s] (boolean (re-matches re s))))))
(defn unsupported [what] (throw (SQLFeatureNotSupportedException. (str what " is not supported"))))

;; -- values ------------------------------------------------------------------------------------

(defn blob
  "A Blob with these bytes."
  ^Blob [^bytes data]
  (proxy [Blob] []
    (length [] (alength data))
    (getBytes [position length] (java.util.Arrays/copyOfRange data (int (dec (long position))) (int (min (alength data) (+ (dec (long position)) (long length))))))
    (getBinaryStream ([] (ByteArrayInputStream. data))
                     ([position length] (ByteArrayInputStream. data (int (dec (long position))) (int length))))
    (free [] nil)))
(defn clob
  "A Clob with this text."
  ^Clob [^String text]
  (proxy [Clob] []
    (length [] (count text))
    (getSubString [position length] (subs text (dec (long position)) (min (count text) (+ (dec (long position)) (long length)))))
    (getCharacterStream ([] (StringReader. text)))
    (getAsciiStream [] (ByteArrayInputStream. (.getBytes text "US-ASCII")))
    (free [] nil)))

(def ^:private stamp-pattern #"^\s*(\d{4}-\d\d-\d\d)?(?:[ T]?(\d\d:\d\d(?::\d\d(?:\.\d{1,9})?)?))?\s*(Z|[+-]\d\d(?::?\d\d)?)?$")
(defn timestamp-of
  "The instant that a text or a number of milliseconds is. A text without a zone is in
  the one of the machine."
  ^java.time.Instant [x]
  (cond
    (number? x) (java.time.Instant/ofEpochMilli (long x))
    (instance? java.sql.Timestamp x) (.toInstant ^Timestamp x)
    (instance? java.util.Date x) (java.time.Instant/ofEpochMilli (.getTime ^java.util.Date x))
    :else
    (let [[found date time zone] (re-find stamp-pattern (str x))]
      (when (or (nil? found) (not (or date time))) (fail (str "Bad value for type timestamp/date/time: " x) "22007"))
      (.toInstant (.atZone (LocalDateTime/of (LocalDate/parse (or date "1970-01-01")) (LocalTime/parse (or time "00:00")))
                           (if zone (java.time.ZoneOffset/of (if (re-matches #"[+-]\d{4}" zone) (str (subs zone 0 3) ":" (subs zone 3)) zone)) (ZoneId/systemDefault)))))))

(defn timestamp
  "The Timestamp of an instant."
  ^Timestamp [^java.time.Instant x]
  (doto (Timestamp. (* 1000 (.getEpochSecond x))) (.setNanos (.getNano x))))
(defn- to-timestamp [x] (when (some? x) (timestamp (timestamp-of x))))
(defn- to-date [x] (when (some? x) (Date. (.toEpochMilli (timestamp-of x)))))
(defn- to-time [x] (when (some? x) (Time. (.toEpochMilli (timestamp-of x)))))

(defn- to-number
  "The number of a column. LENIENT takes the digits that a text begins with, as SQLite does."
  [x kind lenient]
  (cond (nil? x) 0
        (number? x) x
        (and lenient (boolean? x)) (if x 1 0)
        (boolean? x) (fail (str "Bad value for type " kind " : " x) "22003")
        lenient (if-let [n (when (string? x) (re-find #"^\s*[-+]?\d+(?:\.\d*)?(?:[eE][-+]?\d+)?" x))] (bigdec (str/trim n)) 0)
        :else (let [s (str/trim (str x))]
                (cond (#{"t" "true"} s) 1 (#{"f" "false"} s) 0
                      (#{"NaN" "Infinity" "-Infinity"} s) (Double/parseDouble s)
                      :else (try (bigdec s) (catch NumberFormatException _ (fail (str "Bad value for type " kind " : " x) "22003")))))))
(defn- to-boolean [x lenient {:keys [fail] :or {fail fail}}]
  (cond (nil? x) false (boolean? x) x
        (or lenient (number? x)) (not (zero? (to-number x "boolean" lenient)))
        :else (let [s (str/lower-case (str/trim (str x)))]
                (cond (#{"t" "true" "1" "y" "yes" "on"} s) true (#{"f" "false" "0" "n" "no" "off"} s) false
                      :else (fail (str "Cannot cast to boolean: \"" x "\"") "42846")))))
(defn- midnight
  "The date of an instant alone."
  [x] (.toInstant (.atStartOfDay (.toLocalDate (.atZone (timestamp-of x) (ZoneId/systemDefault))) (ZoneId/systemDefault))))
(defn- first-day
  "The time of day of an instant, on the first of 1970."
  [x] (.toInstant (.atZone (LocalDateTime/of (LocalDate/of 1970 1 1) (.toLocalTime (.atZone (timestamp-of x) (ZoneId/systemDefault)))) (ZoneId/systemDefault))))
(defn- to-integer [x kind lenient low high]
  (let [n (to-number x kind lenient)
        n (if (or (instance? Double n) (instance? Float n) (decimal? n)) (try (bigint n) (catch NumberFormatException _ (fail (str "Bad value for type " kind " : " x) "22003"))) n)]
    (cond (<= low n high) (long n)
          lenient (.longValue ^Number n)
          :else (fail (str "Bad value for type " kind " : " x) "22003"))))

(defn- to-text [x]
  (cond (nil? x) nil (bytes? x) (String. ^bytes x "UTF-8") (instance? BigDecimal x) (.toPlainString ^BigDecimal x) :else (str x)))
(defn- to-bytes [x]
  (cond (nil? x) nil (bytes? x) x :else (.getBytes ^String (to-text x) "UTF-8")))

;; -- result sets ---------------------------------------------------------------------------------

(defn rows
  "A result with these labels and rows."
  [labels rows]
  (let [left (atom (seq rows))]
    {:columns (mapv (fn [l] {:label l :name l :table "" :type java.sql.Types/VARCHAR :type-name "TEXT" :class "java.lang.String" :nullable 1}) labels)
     :next (fn [] (let [[old _] (swap-vals! left next)] (first old)))
     :close (fn [] nil)}))

(defn result-metadata ^ResultSetMetaData [columns]
  (let [column (fn [i] (let [i (long i)]
                         (when-not (<= 1 i (count columns)) (fail (str "column " i " out of bounds [1," (count columns) "]")))
                         ;; What a column says can depend on the row.
                         (let [c (nth columns (dec i))] (if-let [f (:now c)] (merge c (f)) c))))]
    (proxy [ResultSetMetaData] []
      (getColumnCount [] (count columns))
      (getColumnLabel [i] (:label (column i)))
      (getColumnName [i] (:name (column i)))
      (getTableName [i] (or (:table (column i)) ""))
      (getSchemaName [i] (or (:schema (column i)) ""))
      (getCatalogName [i] (or (:catalog (column i)) ""))
      (getColumnType [i] (:type (column i)))
      (getColumnTypeName [i] (:type-name (column i)))
      (getColumnClassName [i] (:class (column i)))
      (getPrecision [i] (or (:precision (column i)) 0))
      (getScale [i] (or (:scale (column i)) 0))
      (getColumnDisplaySize [i] (or (:display-size (column i)) Integer/MAX_VALUE))
      (isNullable [i] (or (:nullable (column i)) ResultSetMetaData/columnNullableUnknown))
      (isAutoIncrement [i] (boolean (:auto (column i))))
      (isSigned [i] (contains? #{"java.lang.Integer" "java.lang.Long" "java.lang.Double" "java.lang.Float" "java.math.BigDecimal"} (:class (column i))))
      (isCaseSensitive [_] true) (isSearchable [_] true) (isCurrency [_] false)
      (isReadOnly [_] false) (isWritable [_] true) (isDefinitelyWritable [_] false)
      (unwrap [_] this) (isWrapperFor [c] (instance? c this)))))

(defn result-set
  "A ResultSet over a result. LIMIT is the most rows that it has, or 0."
  ^ResultSet [{:keys [columns] :as result} statement {:keys [lenient] :as options} limit]
  (let [row (volatile! nil)
        at (volatile! 0)
        ended (volatile! false)
        closed (volatile! false)
        null (volatile! false)
        fetch (volatile! 0)
        n (count columns)
        fail (:fail options fail)
        by-label (delay (reduce (fn [m i] (let [k (str/lower-case (:label (nth columns i)))] (if (contains? m k) m (assoc m k (inc (long i)))))) {} (range n)))
        metadata (delay (result-metadata columns))
        index (fn [k]
                (if (string? k)
                  (or (get @by-label (str/lower-case k))
                      (when lenient (fail (str "no such column: '" k "'")))
                      (fail (str "The column name " k " was not found in this ResultSet.") "42703"))
                  (let [i (long k)]
                    (when-not (<= 1 i n)
                      (if lenient (fail (str "column " i " out of bounds [1," n "]"))
                          (fail (str "The column index is out of range: " i ", number of columns: " n ".") "22023")))
                    i)))
        raw (fn [k]
              (when @closed (fail "This ResultSet is closed." "55000"))
              (let [i (long (index k)) values @row]
                (when (and (nil? values) (not lenient))
                  (fail "ResultSet not positioned properly, perhaps you need to call next." "24000"))
                (let [x (when values (nth values (dec i)))]
                  (vreset! null (nil? x))
                  x)))
        value (fn [k] (let [x (raw k)]
                        (if (nil? x) nil
                            (if-let [f (:decode (nth columns (dec (long (index k)))))] (f x) x))))
        integer (fn [k kind low high] (try (to-integer (value k) kind lenient low high)
                                           (catch SQLException e (if (:fail options) (fail (str "Bad value for type " kind " : " (to-text (raw k))) (.getSQLState e)) (throw e)))))
        ;; SQLite's driver takes a date with its time.
        date (fn [x] (if (or lenient (nil? x)) x (midnight x)))
        time-of-day (fn [x] (if (or lenient (nil? x)) x (first-day x)))
        forward (fn [] (fail (if lenient "ResultSet is TYPE_FORWARD_ONLY" "Operation requires a scrollable ResultSet, but this ResultSet is FORWARD_ONLY.") (when-not lenient "24000")))
        finish! (fn [] ((:close result)))
        typed (fn [k ^Class c]
                (let [x (value k)]
                  (cond
                    (nil? x) nil
                    (instance? c x) x
                    (= c String) (to-text (raw k))
                    (= c Long) (Long/valueOf (long (integer k "long" Long/MIN_VALUE Long/MAX_VALUE)))
                    (= c Integer) (int (integer k "int" Integer/MIN_VALUE Integer/MAX_VALUE))
                    (= c Short) (short (integer k "short" Short/MIN_VALUE Short/MAX_VALUE))
                    (= c Double) (double (to-number x "double" lenient))
                    (= c Float) (float (to-number x "float" lenient))
                    (= c BigDecimal) (bigdec (to-number x "BigDecimal" lenient))
                    (= c BigInteger) (biginteger (to-number x "BigInteger" lenient))
                    (= c Boolean) (to-boolean x lenient options)
                    (= c Timestamp) (to-timestamp x)
                    (= c Date) (to-date (date x))
                    (= c Time) (to-time (time-of-day x))
                    (= c java.time.Instant) (timestamp-of x)
                    (= c LocalDateTime) (LocalDateTime/ofInstant (timestamp-of x) (ZoneId/systemDefault))
                    (= c LocalDate) (.toLocalDate (.atZone (timestamp-of x) (ZoneId/systemDefault)))
                    (= c LocalTime) (.toLocalTime (.atZone (timestamp-of x) (ZoneId/systemDefault)))
                    (= c java.time.OffsetDateTime) (java.time.OffsetDateTime/ofInstant (timestamp-of x) java.time.ZoneOffset/UTC)
                    (= c java.util.UUID) (java.util.UUID/fromString (to-text x))
                    :else (unsupported (str "conversion to class " (.getName c) " from " (.getName (class x)))))))]
    (proxy [ResultSet] []
      (next []
        (if (or @closed @ended)
          (if (and @closed (not lenient)) (fail "This ResultSet is closed." "55000") false)
          (let [r (when (or (zero? (long limit)) (< (long @at) (long limit))) ((:next result)))]
            (vreset! row r)
            (if r (do (vswap! at inc) true) (do (vreset! ended true) (finish!) false)))))
      (close [] (when-not @closed (vreset! closed true) (vreset! row nil) (finish!)) nil)
      (isClosed [] @closed)
      (wasNull [] @null)
      (findColumn [k] (index k))
      (getMetaData [] @metadata)
      (getStatement [] statement)
      (getRow [] (if @ended 0 @at))
      (isBeforeFirst [] (and (zero? (long @at)) (not @ended)))
      (isFirst [] (and (= 1 @at) (not @ended)))
      (isAfterLast [] (and @ended (pos? (long @at))))
      (isLast [] (forward)) (previous [] (forward)) (first [] (forward)) (last [] (forward)) (beforeFirst [] (forward)) (afterLast [] (forward))
      (absolute [_] (forward)) (relative [_] (forward))
      (getType [] ResultSet/TYPE_FORWARD_ONLY)
      (getConcurrency [] ResultSet/CONCUR_READ_ONLY)
      (getHoldability [] ResultSet/CLOSE_CURSORS_AT_COMMIT)
      (getFetchDirection [] ResultSet/FETCH_FORWARD) (setFetchDirection [_] nil)
      (getFetchSize [] @fetch) (setFetchSize [n] (vreset! fetch n) nil)
      (getWarnings [] nil) (clearWarnings [] nil)
      (getObject ([k] (value k)) ([k c] (if (class? c) (typed k c) (value k))))
      (getString [k] (let [x (raw k)] (to-text x)))
      (getNString [k] (to-text (raw k)))
      (getBoolean [k] (to-boolean (value k) lenient options))
      (getByte [k] (byte (integer k "byte" Byte/MIN_VALUE Byte/MAX_VALUE)))
      (getShort [k] (short (integer k "short" Short/MIN_VALUE Short/MAX_VALUE)))
      (getInt [k] (unchecked-int (integer k "int" Integer/MIN_VALUE Integer/MAX_VALUE)))
      (getLong [k] (integer k "long" Long/MIN_VALUE Long/MAX_VALUE))
      (getFloat [k] (float (to-number (value k) "float" lenient)))
      (getDouble [k] (double (to-number (value k) "double" lenient)))
      (getBigDecimal ([k] (let [x (value k)] (when (some? x) (bigdec (to-number x "BigDecimal" lenient)))))
                     ([k scale] (some-> ^BigDecimal (.getBigDecimal ^ResultSet this ^int k) (.setScale (int scale) java.math.RoundingMode/HALF_UP))))
      (getBytes [k] (to-bytes (value k)))
      (getTimestamp ([k] (to-timestamp (value k))) ([k _] (unsupported "getTimestamp with a Calendar")))
      (getDate ([k] (to-date (date (value k)))) ([k _] (unsupported "getDate with a Calendar")))
      (getTime ([k] (to-time (time-of-day (value k)))) ([k _] (unsupported "getTime with a Calendar")))
      (getBinaryStream [k] (some-> ^bytes (to-bytes (value k)) (ByteArrayInputStream.)))
      (getAsciiStream [k] (some-> ^bytes (to-bytes (value k)) (ByteArrayInputStream.)))
      (getCharacterStream [k] (some-> ^String (to-text (raw k)) (StringReader.)))
      (getNCharacterStream [k] (some-> ^String (to-text (raw k)) (StringReader.)))
      (getBlob [k] (some-> (to-bytes (value k)) blob))
      (getClob [k] (some-> (to-text (raw k)) clob))
      (getArray [k] (value k))
      (unwrap [_] this) (isWrapperFor [c] (instance? c this)))))

;; -- statements ------------------------------------------------------------------------------------

(defn- statement-state [] {:max-rows 0 :fetch-size 0 :timeout 0 :results nil :current nil :batch [] :closed false})

(defn- timed
  "Call f and have the session cancel what it does after this many seconds, unless they are none."
  [session seconds f]
  (if (zero? (long seconds)) (f)
    (let [timer (java.util.Timer. true)]
      (.schedule timer (proxy [java.util.TimerTask] [] (run [] ((:cancel session)))) (* 1000 (long seconds)))
      (try (f) (finally (.cancel timer))))))
(defn- warning
  "The warnings of a session as a chain, or nil."
  [session]
  (when-let [f (:warnings session)]
    (let [all (vec (f))] (dorun (map (fn [^java.sql.SQLWarning a b] (.setNextException a b)) all (rest all))) (first all))))
(defn- clear-warnings! [session] (when-let [f (:clear-warnings session)] (f)) nil)

(defn- base-methods
  "The methods of every statement, over its state, and the functions that run it."
  [connection session options state]
  (let [fail (:fail options fail)
        open! (fn [] (when (and (:closed @state) (not (:lenient options))) (fail "This statement has been closed." "55000")))
        close-current! (fn [] (when-let [^ResultSet r (:set @state)] (.close r)) (swap! state assoc :set nil))
        ;; Take the next result: a set of rows, a number of rows, or nothing.
        advance! (fn [this]
                   (close-current!)
                   (let [[result & more] (:results @state)]
                     (swap! state assoc :results more :current result
                            :set (when (:columns result) (result-set result this options (:max-rows @state))))
                     (boolean (:columns result))))
        execute! (fn [this f]
                   (open!) (close-current!)
                   (swap! state assoc :results nil :current nil)
                   (let [results (timed session (:timeout @state) (fn [] (f (select-keys @state [:max-rows :fetch-size]))))]
                     (swap! state assoc :results results :generated (some :generated results))
                     (advance! this)))
        update-count (fn [] (let [{:keys [current]} @state] (if (and current (not (:columns current))) (:updated current) -1)))
        query! (fn [this f]
                 (if (execute! this f) (:set @state)
                     (if (:lenient options) (fail "query does not return ResultSet" "SQLITE_DONE" 101) (fail "No results were returned by the query." "02000"))))
        update! (fn [this f]
                  (if (and (execute! this f) (not (:lenient options)))
                    (do (close-current!) (fail "A result was returned when none was expected." "0100E"))
                    (do (close-current!) (max 0 (long (update-count))))))]
    {:execute! execute! :query! query! :update! update! :open! open! :close-current! close-current!
     :methods
     {"getResultSet" (fn [_] (:set @state))
      "getUpdateCount" (fn [_] (int (update-count)))
      "getLargeUpdateCount" (fn [_] (update-count))
      "getMoreResults" (fn [this & _] (advance! this))
      "getGeneratedKeys" (fn [this] (result-set (or (:generated @state) (rows [] [])) this options 0))
      "getConnection" (fn [_] connection)
      "getMaxRows" (fn [_] (:max-rows @state))
      "setMaxRows" (fn [_ n] (when (neg? (long n)) (fail "max row count must be >= 0")) (swap! state assoc :max-rows n) nil)
      "getLargeMaxRows" (fn [_] (:max-rows @state))
      "setLargeMaxRows" (fn [_ n] (swap! state assoc :max-rows n) nil)
      "getFetchSize" (fn [_] (:fetch-size @state))
      "setFetchSize" (fn [_ n] (when (neg? (long n)) (fail "Fetch size must be a value greater to or equal to 0." "22023")) (swap! state assoc :fetch-size n) nil)
      "getFetchDirection" (fn [_] ResultSet/FETCH_FORWARD)
      "setFetchDirection" (fn [_ _] nil)
      "getQueryTimeout" (fn [_] (:timeout @state))
      "setQueryTimeout" (fn [_ n] (when (neg? (long n)) (fail "query timeout must be >= 0" "22023")) (swap! state assoc :timeout n) nil)
      "getResultSetType" (fn [_] ResultSet/TYPE_FORWARD_ONLY)
      "getResultSetConcurrency" (fn [_] ResultSet/CONCUR_READ_ONLY)
      "getResultSetHoldability" (fn [_] ResultSet/CLOSE_CURSORS_AT_COMMIT)
      "getMaxFieldSize" (fn [_] 0)
      "setMaxFieldSize" (fn [_ _] nil)
      "setEscapeProcessing" (fn [_ _] nil)
      "setPoolable" (fn [_ _] nil)
      "isPoolable" (fn [_] false)
      "closeOnCompletion" (fn [_] (unsupported "closeOnCompletion"))
      "getWarnings" (fn [_] (warning session))
      "clearWarnings" (fn [_] (clear-warnings! session))
      "cancel" (fn [_] (if-let [f (:cancel session)] (f) (unsupported "cancel")) nil)
      "isClosed" (fn [_] (or (:closed @state) (and (:leased options) (.isClosed ^Connection connection))))
      "unwrap" (fn [this _] this)
      "isWrapperFor" (fn [this c] (instance? c this))}}))

(defn- batch! [options n text f]
  ;; What ran before an error is what a BatchUpdateException tells.
  (let [counts (volatile! [])]
    (try (dotimes [i n] (vswap! counts conj (f i))) @counts
         (catch SQLException e
           (when (:lenient options) (throw e))
           (throw (doto (java.sql.BatchUpdateException. (str "Batch entry " (count @counts) " " (text (count @counts)) " was aborted: " (ex-message e) "  Call getNextException to see other errors in the batch.")
                                                        (.getSQLState e) (.getErrorCode e) (int-array (concat @counts (repeat (- (long n) (count @counts)) Statement/EXECUTE_FAILED))) e)
                    (.setNextException e)))))))

(defn- plain-statement [connection session options before!]
  (let [state (atom (statement-state))
        {:keys [execute! query! update! close-current! methods]} (base-methods connection session options state)
        run (fn [sql keys] (fn [options] (before!) ((:run session) sql (assoc options :keys keys))))
        keys-of (fn [x] (cond (nil? x) nil (= x Statement/RETURN_GENERATED_KEYS) true (number? x) nil (instance? (Class/forName "[I") x) (unsupported "Generated keys by the index of a column") :else (vec x)))
        batch (fn []
                (let [texts (:batch @state)]
                  (swap! state assoc :batch [])
                  (batch! options (count texts) texts (fn [i] (long (or (:updated (first (do (before!) ((:run session) (nth texts i) {})))) 0))))))]
    (update-proxy
      (proxy [Statement] [])
      (merge methods
             {"execute" (fn ([this sql] (execute! this (run sql nil))) ([this sql keys] (execute! this (run sql (keys-of keys)))))
              "executeQuery" (fn [this sql] (query! this (run sql nil)))
              "executeUpdate" (fn ([this sql] (int (update! this (run sql nil)))) ([this sql keys] (int (update! this (run sql (keys-of keys))))))
              "executeLargeUpdate" (fn ([this sql] (update! this (run sql nil))) ([this sql keys] (update! this (run sql (keys-of keys)))))
              "addBatch" (fn [_ sql] (swap! state update :batch conj sql) nil)
              "clearBatch" (fn [_] (swap! state assoc :batch []) nil)
              "executeBatch" (fn [_] (int-array (batch)))
              "executeLargeBatch" (fn [_] (long-array (batch)))
              "close" (fn [_] (when-not (:closed @state) (close-current!) (swap! state assoc :closed true)) nil)}))))

(defn- read-stream [x length]
  (cond (nil? x) nil
        (instance? InputStream x) (if length (.readNBytes ^InputStream x (int length)) (.readAllBytes ^InputStream x))
        :else (let [s (slurp ^Reader x)] (if length (subs s 0 (min (count s) (long length))) s))))

(def ^:private unset (Object.))

(defn- prepared-statement [connection session options before! sql keys]
  (let [state (atom (statement-state))
        fail (:fail options fail)
        prepared ((:prepare session) sql {:keys keys})
        n (long (:parameters prepared))
        values (object-array n) types (object-array n)
        _ (dotimes [i n] (aset values i unset))
        {:keys [execute! query! update! close-current! open! methods]} (base-methods connection session options state)
        put! (fn [i x type]
               (when-not (<= 1 (long i) n)
                 (if (:lenient options) (throw (ArrayIndexOutOfBoundsException. (str "Index " (dec (long i)) " out of bounds for length " n)))
                     (fail (str "The column index is out of range: " i ", number of columns: " n ".") "22023")))
               (aset types (dec (long i)) type) (aset values (dec (long i)) x) nil)
        given (fn []
                (dotimes [i n]
                  (when (identical? unset (aget values i))
                    (if (:lenient options) (aset values i nil) (fail (str "No value specified for parameter " (inc i) ".") "22023"))))
                (mapv vector values types))
        run (fn [] (let [row (given)] (fn [options] (before!) (let [r ((:run prepared) row options)] (if (map? r) [r] r)))))
        batch (fn []
                (let [rows (:batch @state)]
                  (open!)
                  (swap! state assoc :batch [] :generated nil)
                  (cond (empty? rows) []
                        (:run-batch prepared) (do (before!)
                                                  (let [{:keys [counts generated]} ((:run-batch prepared) rows)] (swap! state assoc :generated generated) counts))
                        :else (batch! options (count rows) (constantly sql) (fn [i] (before!) (let [r ((:run prepared) (nth rows i) {}) r (if (map? r) r (peek r))]
                                                                      (when (:columns r) ((:close r)))
                                                                      (swap! state assoc :generated (:generated r))
                                                                      (long (or (:updated r) 0))))))))
        stream (fn ([this i x] (put! i (read-stream x nil) nil)) ([this i x length] (put! i (read-stream x length) nil)))
        setter (fn [f] (fn [_ i x] (put! i (when (some? x) (f x)) nil)))]
    (update-proxy
      (proxy [PreparedStatement] [])
      (merge methods
             {"execute" (fn ([this] (execute! this (run))) ([_ _] (fail "Can't use query methods that take a query string on a PreparedStatement." "42809")))
              "executeQuery" (fn ([this] (query! this (run))) ([_ _] (fail "Can't use query methods that take a query string on a PreparedStatement." "42809")))
              "executeUpdate" (fn ([this] (int (update! this (run)))) ([_ _] (fail "Can't use query methods that take a query string on a PreparedStatement." "42809")))
              "executeLargeUpdate" (fn [this] (update! this (run)))
              "addBatch" (fn ([_] (let [row (given)] (swap! state update :batch conj row) nil)) ([_ _] (fail "Can't add a text to the batch of a PreparedStatement." "42809")))
              "clearBatch" (fn [_] (swap! state assoc :batch []) nil)
              "executeBatch" (fn [_] (int-array (batch)))
              "executeLargeBatch" (fn [_] (long-array (batch)))
              "clearParameters" (fn [_] (dotimes [i n] (aset values i unset) (aset types i nil)) nil)
              "getMetaData" (fn [_] (when-let [c (force (:columns prepared))] (result-metadata c)))
              "getParameterMetaData" (fn [_] (proxy [ParameterMetaData] []
                                               (getParameterCount [] n)
                                               (getParameterMode [_] ParameterMetaData/parameterModeIn)
                                               (isNullable [_] ParameterMetaData/parameterNullableUnknown)
                                               (getParameterType [i] (:type (nth (force (:parameter-types prepared)) (dec (long i)) {:type java.sql.Types/VARCHAR})))
                                               (getParameterTypeName [i] (:name (nth (force (:parameter-types prepared)) (dec (long i)) {:name "VARCHAR"})))))
              "setObject" (fn ([_ i x] (put! i x nil)) ([_ i x type] (put! i x type)) ([_ i x type _] (put! i x type)))
              "setNull" (fn [_ i type & _] (put! i nil type))
              "setString" (setter str) "setNString" (setter str)
              "setInt" (setter int) "setLong" (setter long) "setShort" (setter short) "setByte" (setter byte)
              "setDouble" (setter double) "setFloat" (setter float) "setBoolean" (setter boolean)
              "setBigDecimal" (setter identity) "setBytes" (setter identity) "setArray" (setter identity) "setURL" (setter str)
              "setTimestamp" (fn ([_ i x] (put! i x nil)) ([_ _ _ _] (unsupported "setTimestamp with a Calendar")))
              "setDate" (fn ([_ i x] (put! i x nil)) ([_ _ _ _] (unsupported "setDate with a Calendar")))
              "setTime" (fn ([_ i x] (put! i x nil)) ([_ _ _ _] (unsupported "setTime with a Calendar")))
              "setBinaryStream" stream "setAsciiStream" stream "setCharacterStream" stream "setNCharacterStream" stream
              "setBlob" (fn ([_ i x] (put! i (if (instance? Blob x) (.getBytes ^Blob x 1 (int (.length ^Blob x))) (read-stream x nil)) nil))
                            ([_ i x length] (put! i (read-stream x length) nil)))
              "setClob" (fn ([_ i x] (put! i (if (instance? Clob x) (.getSubString ^Clob x 1 (int (.length ^Clob x))) (read-stream x nil)) nil))
                            ([_ i x length] (put! i (read-stream x length) nil)))
              "toString" (fn [_] sql)
              "close" (fn [_] (when-not (:closed @state) (close-current!) (swap! state assoc :closed true) ((:close prepared))) nil)}))))

;; -- connections ------------------------------------------------------------------------------------

(definterface Leased (lease [finished]))
(declare connection)
(defn- leased
  "A connection over the session of another one, for a pool. Closing it ends what it
  began, sets the session to what it was, and calls (finished usable?)."
  [{:keys [info] :as session} options finished]
  (let [open (volatile! #{}) begun (volatile! false) changed (volatile! #{})
        tracked (fn [{:keys [close] :as x}]
                  (if-not close x
                    (let [once (delay (close))
                          f (fn [] (vswap! open (fn [all] (disj all once))) @once nil)]
                      (vswap! open conj once)
                      (assoc x :close f))))
        changing (fn [session k] (if-let [f (k session)] (assoc session k (fn [x] (vswap! changed conj k) (f x))) session))
        schema (delay (when-let [f (:schema session)] (f)))
        finish! (fn []
                  (finished
                    (try
                      (doseq [once @open] @once)
                      (when @begun ((:rollback session)))
                      (doseq [k @changed]
                        ((k session) (case k :isolation! (:isolation info) :read-only! (boolean (:read-only info)) :network-timeout! 0 :schema! @schema)))
                      true
                      (catch Throwable _ false)))
                  nil)
        ending (fn [k] (fn [] (vreset! begun false) ((k session))))]
    (connection
      (-> (reduce changing session [:isolation! :read-only! :network-timeout!])
          (cond-> (:schema! session) (assoc :schema! (fn [s] @schema (vswap! changed conj :schema!) ((:schema! session) s))))
          (assoc :run (fn [text options] (let [r ((:run session) text options)] (if (map? r) (tracked r) (mapv tracked r))))
                 :prepare (fn [text options] (tracked ((:prepare session) text options)))
                 :begin (fn [x] (vreset! begun true) ((:begin session) x)) :commit (ending :commit) :rollback (ending :rollback)
                 :close finish!
                 :abort (fn [] ((:abort session (:close session))) (finished false) nil)))
      (assoc options :leased true))))

(defn connection
  "The Connection of a session. OPTIONS has :lenient for a database that takes what it
  gets, as SQLite."
  ^Connection [{:keys [info] :as session} options]
  (let [fail (:fail options fail)
        state (atom {:auto true :begun false :closed false :read-only (boolean (:read-only info)) :isolation (:isolation info) :savepoints 0
                     :timeout 0 :client {}})
        open! (fn [] (when (:closed @state)
                       (if (:lenient options) (fail "database connection closed") (fail "This connection has been closed." "08003"))))
        ;; A transaction begins with its first statement.
        before! (fn []
                  (open!)
                  (when-not (or (:auto @state) (:begun @state))
                    ((:begin session) (select-keys @state [:isolation :read-only]))
                    (swap! state assoc :begun true)))
        end! (fn [k]
               (open!)
               (when (:auto @state)
                 (if (:lenient options) (fail "database in auto-commit mode")
                     (fail (str "Cannot " (name k) " when autoCommit is enabled.") "25P01")))
               (when (:begun @state)
                 (swap! state assoc :begun false)
                 ((k session)))
               nil)
        forward! (fn [type concurrency]
                   (when-not (= type ResultSet/TYPE_FORWARD_ONLY)
                     (if (:lenient options) (fail "SQLite only supports TYPE_FORWARD_ONLY cursors") (unsupported "A scrollable ResultSet")))
                   (when-not (= concurrency ResultSet/CONCUR_READ_ONLY)
                     (if (:lenient options) (fail "SQLite only supports CONCUR_READ_ONLY cursors") (unsupported "An updatable ResultSet"))))
        prepare (fn [this sql keys] (open!) (prepared-statement this session options before! sql keys))
        released (volatile! #{})
        alive! (fn [sp] (when (@released (str sp)) (fail "Cannot reference a savepoint after it has been released." "3B000")))
        savepoint (fn [id sp-name]
                    (when (:auto @state) (fail "Cannot establish a savepoint in auto-commit mode." "25P01"))
                    (before!)
                    (let [text (or sp-name (str "SPOOL_SAVEPOINT_" id))]
                      ((:exec session) (str "SAVEPOINT \"" (str/replace text "\"" "\"\"") "\""))
                      (vswap! released disj text)
                      (proxy [Savepoint] []
                        (getSavepointName [] (alive! text) (or sp-name (fail "Cannot retrieve the name of an unnamed savepoint." "3B000")))
                        (getSavepointId [] (alive! text) (if sp-name (fail "Cannot retrieve the id of a named savepoint." "3B000") id))
                        (toString [] text))))
        quoted (fn [sp] (str "\"" (str/replace (str sp) "\"" "\"\"") "\""))
        metadata (atom nil)
        made (proxy [Connection Leased] []
      (lease [finished] (open!) (leased session options finished))
      (createStatement
        ([] (open!) (plain-statement this session options before!))
        ([type concurrency] (open!) (forward! type concurrency) (plain-statement this session options before!))
        ([type concurrency _] (open!) (forward! type concurrency) (plain-statement this session options before!)))
      (prepareStatement
        ([sql] (prepare this sql nil))
        ([sql keys] (prepare this sql (cond (= keys Statement/RETURN_GENERATED_KEYS) true (number? keys) nil :else (vec keys))))
        ([sql type concurrency] (forward! type concurrency) (prepare this sql nil))
        ([sql type concurrency _] (forward! type concurrency) (prepare this sql nil)))
      (prepareCall [& _] (unsupported "prepareCall"))
      (nativeSQL [sql] sql)
      (getAutoCommit [] (open!) (:auto @state))
      (setAutoCommit [auto]
        (open!)
        (let [auto (boolean auto)]
          (when-not (= auto (:auto @state))
            (when (and auto (:begun @state)) (.commit ^Connection this))
            (swap! state assoc :auto auto)))
        nil)
      (commit [] (end! :commit))
      (rollback ([] (end! :rollback))
                ([sp] (open!) (alive! sp) ((:exec session) (str "ROLLBACK TO SAVEPOINT " (quoted sp))) nil))
      (setSavepoint ([] (savepoint (:savepoints (swap! state update :savepoints inc)) nil))
                    ([sp-name] (savepoint (:savepoints (swap! state update :savepoints inc)) sp-name)))
      (releaseSavepoint [sp] (open!) (alive! sp) ((:exec session) (str "RELEASE SAVEPOINT " (quoted sp))) (vswap! released conj (str sp)) nil)
      (close [] (when-not (:closed @state) (swap! state assoc :closed true) ((:close session))) nil)
      (abort [_] (when-not (:closed @state) (swap! state assoc :closed true) ((:abort session (:close session)))) nil)
      (isClosed [] (or (:closed @state) (if-let [f (:broken? session)] (boolean (f)) false)))
      (isValid [seconds]
        (when (neg? (long seconds)) (fail (str "Invalid timeout (" seconds "<0).") "22023"))
        (and (not (:closed @state)) (try ((:run session) "select 1" {}) true (catch SQLException _ false))))
      (getMetaData []
        (open!)
        (or @metadata
            (reset! metadata
                    (update-proxy (proxy [DatabaseMetaData] [])
                                  (merge {"getConnection" (fn [_] this) "getURL" (fn [_] (:url info)) "getUserName" (fn [_] (:user info))
                                          "getDatabaseProductName" (fn [_] (:product info)) "getDatabaseProductVersion" (fn [_] (:version info))
                                          "getDatabaseMajorVersion" (fn [_] (:major info)) "getDatabaseMinorVersion" (fn [_] (:minor info))
                                          "getDriverName" (fn [_] (:driver info)) "getDriverVersion" (fn [_] "spool")
                                          "getDriverMajorVersion" (fn [_] 1) "getDriverMinorVersion" (fn [_] 0)
                                          "getJDBCMajorVersion" (fn [_] 4) "getJDBCMinorVersion" (fn [_] 2)
                                          "getIdentifierQuoteString" (fn [_] "\"") "getSearchStringEscape" (fn [_] "\\")
                                          "supportsTransactions" (fn [_] true) "supportsSavepoints" (fn [_] true) "supportsNamedParameters" (fn [_] false)
                                          "supportsBatchUpdates" (fn [_] true) "supportsGetGeneratedKeys" (fn [_] true)
                                          "supportsResultSetType" (fn [_ t] (= t ResultSet/TYPE_FORWARD_ONLY))
                                          "supportsTransactionIsolationLevel" (fn [_ l] (contains? (:levels info) l))
                                          "supportsMultipleOpenResults" (fn [_] false) "supportsStoredProcedures" (fn [_] false)
                                          "isReadOnly" (fn [_] (:read-only @state)) "unwrap" (fn [this _] this) "isWrapperFor" (fn [this c] (instance? c this))}
                                         (into {} (map (fn [[k f]] [k (fn [_ & args] (let [r (apply f args)] (if (:next r) (result-set r nil options 0) r)))])) (:metadata session)))))))
      (isReadOnly [] (:read-only @state))
      (setReadOnly [x]
        (open!)
        (let [x (boolean x)]
          (when-not (= x (:read-only @state))
            (when-let [f (:read-only! session)] (f x))
            (when (:begun @state) (fail "Cannot change transaction read-only property in the middle of a transaction." "25001"))
            (swap! state assoc :read-only x)))
        nil)
      (getTransactionIsolation [] (open!) (:isolation @state))
      (setTransactionIsolation [level]
        (open!)
        (when-not (contains? (:levels info) level) (fail (str "Unsupported transaction isolation level: " level)))
        (when (:begun @state) (fail "Cannot change transaction isolation level in the middle of a transaction." "25001"))
        ((:isolation! session) level)
        (swap! state assoc :isolation level)
        nil)
      (getCatalog [] (:catalog info)) (setCatalog [_] nil)
      (getSchema [] (open!) (when-let [f (:schema session)] (f)))
      (setSchema [s] (if-let [f (:schema! session)] (f s) nil) nil)
      (getHoldability [] ResultSet/CLOSE_CURSORS_AT_COMMIT) (setHoldability [_] nil)
      (getTypeMap [] {}) (setTypeMap [_] (unsupported "setTypeMap"))
      (getWarnings [] (warning session)) (clearWarnings [] (clear-warnings! session))
      (createBlob [] (unsupported "createBlob; use setBytes")) (createClob [] (unsupported "createClob; use setString"))
      (createArrayOf [type xs] (if-let [f (:array session)] (f type xs) (unsupported "createArrayOf")))
      (createStruct [_ _] (unsupported "createStruct"))
      (getClientInfo ([] (let [p (java.util.Properties.)] (doseq [[k v] (:client @state)] (.setProperty p k v)) p)) ([k] (get (:client @state) k)))
      (setClientInfo ([p] (swap! state assoc :client (into {} p)) nil) ([k v] (swap! state assoc-in [:client k] v) nil))
      (getNetworkTimeout [] (:timeout @state))
      (setNetworkTimeout [_ ms] (swap! state assoc :timeout ms) (when-let [f (:network-timeout! session)] (f ms)) nil)
      (unwrap [_] this) (isWrapperFor [^Class c] (or (instance? c this) (contains? (:wraps session) (.getName c)))))]
    (if-let [more (:methods session)] (update-proxy made (more before!)) made)))
