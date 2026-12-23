(ns spool.sql.sqlite
  "The driver for jdbc:sqlite: addresses, through the C library of SQLite. Its
  answers are those of org.xerial/sqlite-jdbc."
  (:require [clojure.string :as str]
            [spool.ffi :as ffi]
            [spool.java :refer [defclass! defproperties]]
            [spool.java.sql :as jdbc]
            [spool.sql :as sql])
  (:import (java.sql Connection SQLException Types)))

(def ^:private library
  (delay (ffi/load-library {:darwin "libsqlite3.dylib" :linux ["libsqlite3.so.0" "libsqlite3.so"]})))

(ffi/defcfn ^:private c-open "sqlite3_open_v2" [:pointer :pointer :int :pointer] :int :blocking)
(ffi/defcfn ^:private c-close "sqlite3_close_v2" [:pointer] :int :blocking)
(ffi/defcfn ^:private c-prepare "sqlite3_prepare_v2" [:pointer :pointer :int :pointer :pointer] :int :blocking)
(ffi/defcfn ^:private c-step "sqlite3_step" [:pointer] :int :blocking)
(ffi/defcfn ^:private c-reset "sqlite3_reset" [:pointer] :int)
(ffi/defcfn ^:private c-finalize "sqlite3_finalize" [:pointer] :int)
(ffi/defcfn ^:private c-clear "sqlite3_clear_bindings" [:pointer] :int)
(ffi/defcfn ^:private c-parameters "sqlite3_bind_parameter_count" [:pointer] :int)
(ffi/defcfn ^:private c-bind-long "sqlite3_bind_int64" [:pointer :int :int64] :int)
(ffi/defcfn ^:private c-bind-double "sqlite3_bind_double" [:pointer :int :double] :int)
(ffi/defcfn ^:private c-bind-null "sqlite3_bind_null" [:pointer :int] :int)
(ffi/defcfn ^:private c-bind-text "sqlite3_bind_text" [:pointer :int :pointer :int :iptr] :int)
(ffi/defcfn ^:private c-bind-blob "sqlite3_bind_blob" [:pointer :int :pointer :int :iptr] :int)
(ffi/defcfn ^:private c-bind-zeroblob "sqlite3_bind_zeroblob" [:pointer :int :int] :int)
(ffi/defcfn ^:private c-columns "sqlite3_column_count" [:pointer] :int)
(ffi/defcfn ^:private c-column-name "sqlite3_column_name" [:pointer :int] :string)
(ffi/defcfn ^:private c-column-origin "sqlite3_column_origin_name" [:pointer :int] :string)
(ffi/defcfn ^:private c-column-table "sqlite3_column_table_name" [:pointer :int] :string)
(ffi/defcfn ^:private c-column-declared "sqlite3_column_decltype" [:pointer :int] :string)
(ffi/defcfn ^:private c-column-type "sqlite3_column_type" [:pointer :int] :int)
(ffi/defcfn ^:private c-column-long "sqlite3_column_int64" [:pointer :int] :int64)
(ffi/defcfn ^:private c-column-double "sqlite3_column_double" [:pointer :int] :double)
(ffi/defcfn ^:private c-column-text "sqlite3_column_text" [:pointer :int] :pointer)
(ffi/defcfn ^:private c-column-blob "sqlite3_column_blob" [:pointer :int] :pointer)
(ffi/defcfn ^:private c-column-bytes "sqlite3_column_bytes" [:pointer :int] :int)
(ffi/defcfn ^:private c-changes "sqlite3_changes" [:pointer] :int)
(ffi/defcfn ^:private c-total-changes "sqlite3_total_changes" [:pointer] :int)
(ffi/defcfn ^:private c-last-rowid "sqlite3_last_insert_rowid" [:pointer] :int64)
(ffi/defcfn ^:private c-message "sqlite3_errmsg" [:pointer] :string)
(ffi/defcfn ^:private c-error "sqlite3_extended_errcode" [:pointer] :int)
(ffi/defcfn ^:private c-busy-timeout "sqlite3_busy_timeout" [:pointer :int] :int)
(ffi/defcfn ^:private c-interrupt "sqlite3_interrupt" [:pointer] :void)
(ffi/defcfn ^:private c-version "sqlite3_libversion" [] :string)

(def ^:private OK 0) (def ^:private ROW 100) (def ^:private DONE 101)
;; It copies what is bound with this.
(def ^:private TRANSIENT -1)

;; -- errors -----------------------------------------------------------------------------------

(defclass! "org.sqlite.SQLiteException" ["java.sql.SQLException"]
  (fn [message code] (proxy [SQLException] [message nil (int (bit-and (long code) 255))])))
(defclass! "org.sqlite.JDBC" ["java.lang.Object" "java.sql.Driver"])

(def ^:private codes
  {1 ["SQLITE_ERROR" "SQL error or missing database"] 2 ["SQLITE_INTERNAL" "An internal logic error in SQLite"]
   3 ["SQLITE_PERM" "Access permission denied"] 4 ["SQLITE_ABORT" "Callback routine requested an abort"]
   5 ["SQLITE_BUSY" "The database file is locked"] 6 ["SQLITE_LOCKED" "A table in the database is locked"]
   7 ["SQLITE_NOMEM" "A malloc() failed"] 8 ["SQLITE_READONLY" "Attempt to write a readonly database"]
   9 ["SQLITE_INTERRUPT" "Operation terminated by sqlite_interrupt()"] 10 ["SQLITE_IOERR" "Some kind of disk I/O error occurred"]
   11 ["SQLITE_CORRUPT" "The database disk image is malformed"] 12 ["SQLITE_NOTFOUND" "NOT USED. Table or record not found"]
   13 ["SQLITE_FULL" "Insertion failed because database is full"] 14 ["SQLITE_CANTOPEN" "Unable to open the database file"]
   17 ["SQLITE_SCHEMA" "The database schema changed"] 18 ["SQLITE_TOOBIG" "String or BLOB exceeds size limit"]
   19 ["SQLITE_CONSTRAINT" "Abort due to constraint violation"] 20 ["SQLITE_MISMATCH" "Data type mismatch"]
   21 ["SQLITE_MISUSE" "Library used incorrectly"] 23 ["SQLITE_AUTH" "Authorization denied"]
   25 ["SQLITE_RANGE" "2nd parameter to sqlite3_bind out of range"] 26 ["SQLITE_NOTADB" "File opened that is not a database file"]
   261 ["SQLITE_BUSY_RECOVERY" "Another process is busy recovering a WAL mode database file following a crash"]
   517 ["SQLITE_BUSY_SNAPSHOT" "Another database connection has already written to the database"]
   275 ["SQLITE_CONSTRAINT_CHECK" "A CHECK constraint failed"] 787 ["SQLITE_CONSTRAINT_FOREIGNKEY" "A foreign key constraint failed"]
   1299 ["SQLITE_CONSTRAINT_NOTNULL" "A NOT NULL constraint failed"] 1555 ["SQLITE_CONSTRAINT_PRIMARYKEY" "A PRIMARY KEY constraint failed"]
   1811 ["SQLITE_CONSTRAINT_TRIGGER" "A RAISE function within a trigger fired, causing the SQL statement to abort"]
   2067 ["SQLITE_CONSTRAINT_UNIQUE" "A UNIQUE constraint failed"] 2579 ["SQLITE_CONSTRAINT_ROWID" "A rowid is not unique"]})
(defn- raise [db]
  (let [code (long (c-error db)) [code-name text] (or (codes code) (codes (bit-and code 255)) ["UNKNOWN_ERROR" (str "SQLite error " code)])]
    (throw (org.sqlite.SQLiteException. (str "[" code-name "] " text " (" (c-message db) ")") code))))
(defn- check [db code] (when-not (= OK code) (raise db)))

;; -- values ------------------------------------------------------------------------------------

(defn- with-bytes
  "Call f with a pointer to the bytes and their number."
  [^bytes b f]
  (if (zero? (alength b)) (ffi/with-alloc [p 1] (f p 0)) (ffi/with-byte-array-pointer b f)))

(defn- bind! [db st i x]
  (check db
    (cond
      (nil? x) (c-bind-null st i)
      (string? x) (with-bytes (.getBytes ^String x "UTF-8") (fn [p n] (c-bind-text st i p n TRANSIENT)))
      (or (int? x) (and (instance? clojure.lang.BigInt x) (<= Long/MIN_VALUE x Long/MAX_VALUE))) (c-bind-long st i (long x))
      (float? x) (c-bind-double st i (double x))
      (boolean? x) (c-bind-long st i (if x 1 0))
      (bytes? x) (if (zero? (alength ^bytes x)) (c-bind-zeroblob st i 0) (with-bytes x (fn [p n] (c-bind-blob st i p n TRANSIENT))))
      (instance? java.util.Date x) (c-bind-long st i (.getTime ^java.util.Date x))
      :else (let [s (if (decimal? x) (.toPlainString (bigdec x)) (str x))]
              (with-bytes (.getBytes ^String s "UTF-8") (fn [p n] (c-bind-text st i p n TRANSIENT)))))))

(defn- cell [st i]
  (case (int (c-column-type st i))
    1 (let [n (long (c-column-long st i))] (if (<= Integer/MIN_VALUE n Integer/MAX_VALUE) (Integer/valueOf (int n)) n))
    2 (c-column-double st i)
    3 (let [p (c-column-text st i) n (c-column-bytes st i)] (if (zero? (long n)) "" (ffi/read-bytes p n)))
    4 (let [p (c-column-blob st i) n (c-column-bytes st i)] (if (zero? (long n)) (byte-array 0) (ffi/read-array p n)))
    nil))

(defn- sql-type
  "The type of a column by its declaration, or else by the value in it."
  [declared x]
  (let [t (some-> ^String declared str/upper-case (str/replace #"\(.*" "") str/trim)]
    (case t
      "BOOLEAN" Types/BOOLEAN "TINYINT" Types/TINYINT ("SMALLINT" "INT2") Types/SMALLINT
      ("BIGINT" "INT8" "UNSIGNED BIG INT") Types/BIGINT
      ("DATE" "DATETIME") Types/DATE "TIMESTAMP" Types/TIMESTAMP
      ("INT" "INTEGER" "MEDIUMINT") (if (and (integer? x) (not (<= Integer/MIN_VALUE x Integer/MAX_VALUE))) Types/BIGINT Types/INTEGER)
      "DECIMAL" Types/DECIMAL ("DOUBLE" "DOUBLE PRECISION") Types/DOUBLE "NUMERIC" Types/NUMERIC "REAL" Types/REAL "FLOAT" Types/FLOAT
      ("CHARACTER" "NCHAR" "NATIVE CHARACTER" "CHAR") Types/CHAR
      "CLOB" Types/CLOB ("VARCHAR" "VARYING CHARACTER" "NVARCHAR" "TEXT") Types/VARCHAR
      "BINARY" Types/BINARY "BLOB" Types/BLOB
      (cond (integer? x) (if (<= Integer/MIN_VALUE x Integer/MAX_VALUE) Types/INTEGER Types/BIGINT)
            (float? x) Types/REAL (bytes? x) Types/BLOB (nil? x) Types/NUMERIC :else Types/VARCHAR))))

(defn- origin
  "What the library can say if it was built to: the table of a column, or its own name."
  [f st i]
  (try (f st i) (catch Exception _ nil)))

(defn- columns [st row primary?]
  (mapv (fn [i]
          (let [label (c-column-name st i) declared (c-column-declared st i) table (origin c-column-table st i) own (origin c-column-origin st i)]
            {:label label :name label :table (or table "") :nullable 1
             :now (fn []
                    (let [x (some-> @row (nth i))]
                      {:type (sql-type declared x)
                       :type-name (or (some-> declared (str/replace #"\(.*" "") str/trim str/upper-case)
                                      (cond (integer? x) "INTEGER" (float? x) "REAL" (bytes? x) "BLOB" (nil? x) "NUMERIC" :else "TEXT"))
                       :auto (boolean (and table own (primary? table own)))
                       :precision (parse-long (or (second (re-find #"\((\d+)" (or declared ""))) "0"))
                       :scale (parse-long (or (second (re-find #",\s*(\d+)" (or declared ""))) "0"))
                       :class (cond (instance? Integer x) "java.lang.Integer" (integer? x) "java.lang.Long" (float? x) "java.lang.Double"
                                    (string? x) "java.lang.String" :else "java.lang.Object")}))}))
        (range (c-columns st))))

;; -- running -------------------------------------------------------------------------------------

(defn- prepare!
  "[statement rest]: the first statement of the text, which is nil for one without any, and the text after it."
  [db ^String text]
  (let [data (.getBytes (str text "\u0000") "UTF-8") n (dec (alength data))]
    (ffi/with-alloc [out 16]
      (ffi/with-byte-array-pointer data
        (fn [p _]
          (check db (c-prepare db p n out (+ (long out) 8)))
          (let [st (ffi/read out :pointer) tail (- (long (ffi/read out :pointer 8)) (long p))]
            [(when-not (ffi/null? st) st) (String. data (int tail) (int (- n tail)) "UTF-8")]))))))

(defn- step! [db st]
  (let [code (long (c-step st))]
    (cond (= code (long ROW)) true (= code (long DONE)) false
          :else (let [e (try (raise db) (catch SQLException e e))] (c-reset st) (throw e)))))

(defn- insert? [text] (boolean (re-find #"(?is)^\s*(?:--[^\n]*\n\s*|/\*.*?\*/\s*)*(?:insert|replace|with\b.*\binsert)\b" text)))

(defn- run-statement!
  "Run a statement that is ready. FINISH! is called once nothing more is read from it."
  [{:keys [db lock primary?]} st text finish!]
  (locking lock
    (let [before (long (c-total-changes db)) n (long (c-columns st)) more (step! db st)]
      (if (zero? n)
        (let [updated (if (= before (long (c-total-changes db))) 0 (c-changes db))
              generated (when (insert? text)
                          (let [id (long (c-last-rowid db))] (sql/rows ["last_insert_rowid()"] [[(if (<= Integer/MIN_VALUE id Integer/MAX_VALUE) (int id) id)]])))]
          (finish!)
          {:updated updated :generated generated})
        (let [row (volatile! nil) state (volatile! (if more :first :done)) open (volatile! true)
              read! (fn [] (vreset! row (mapv #(cell st %) (range n))))]
          ;; What a column holds is known before the first row is asked for.
          (when more (read!))
          {:columns (columns st row primary?)
           :next (fn []
                   (locking lock
                     (when @open
                       (case @state
                         :first (do (vreset! state :more) @row)
                         :more (if (step! db st) (read!) (do (vreset! state :done) (vreset! row nil)))
                         :done nil))))
           :close (fn [] (locking lock (when @open (vreset! open false) (finish!))))})))))

(defn- all-rows
  "The result with its rows read, so that others can run after it."
  [result]
  (if-not (:columns result) result
    (let [found (loop [out []] (if-let [r ((:next result))] (recur (conj out r)) out)) left (atom (seq found))]
      ((:close result))
      (assoc result :next (fn [] (let [[old _] (swap-vals! left next)] (first old))) :close (fn [] nil)))))

(defn- run-text [{:keys [db lock] :as session} text]
  (locking lock
    (loop [text text results []]
      (let [[st more] (prepare! db text)]
        (cond
          (nil? st) (if (str/blank? more) (if (seq results) results [{:updated 0}]) (recur more results))
          (str/blank? more) (conj results (try (run-statement! session st text (fn [] (c-finalize st))) (catch Throwable e (c-finalize st) (throw e))))
          :else (recur more (conj results (try (all-rows (run-statement! session st text (fn [] (c-reset st)))) (finally (c-finalize st))))))))))

(defn- open! [session]
  (when @(:closed session) (sql/fail "database connection closed")))

(defn- prepared [{:keys [db lock primary? closed] :as session} text]
  (locking lock
    (let [[st _] (prepare! db text) live (volatile! true)]
      (when (nil? st) (sql/fail "The prepared statement has been finalized"))
      {:parameters (c-parameters st)
       :columns (when (pos? (long (c-columns st))) (columns st (volatile! nil) primary?))
       :run (fn [values _]
              (locking lock
                (open! session)
                (when-not @live (sql/fail "The prepared statement has been finalized"))
                (c-reset st)
                (dotimes [i (count values)] (bind! db st (inc i) (first (nth values i))))
                (run-statement! session st text (fn [] (when (and @live (not @closed)) (c-reset st))))))
       :close (fn [] (locking lock (when @live (vreset! live false) (when-not @closed (vswap! (:statements session) disj st) (c-finalize st)))))
       :statement st})))

;; -- facts about the database --------------------------------------------------------------------------

(defn- select
  "The rows of a query, for the metadata."
  [session text & values]
  (let [p (prepared session text)]
    (try (let [r ((:run p) (mapv vector values) {})]
           (loop [out []] (if-let [row ((:next r))] (recur (conj out row)) (do ((:close r)) out))))
         (finally ((:close p))))))
(defn- quoted [s] (str "\"" (str/replace s "\"" "\"\"") "\""))

(defn- tables [session named? types]
  (let [wanted (when types (set (map str/upper-case types)))]
    (for [[table type] (concat [["sqlite_schema" "SYSTEM TABLE"]]
                               (select session "select name, case when name like 'sqlite\\_%' escape '\\' then 'SYSTEM TABLE' else upper(type) end from sqlite_schema where type in ('table','view')
                                                union all select name, 'GLOBAL TEMPORARY' from sqlite_temp_schema where type in ('table','view')"))
          :when (and (or (nil? wanted) (wanted type)) (named? table))]
      [table type])))
(defn- metadata [session]
  (let [none (fn [& labels] (sql/rows labels []))]
    {"getTables" (fn [_ _ pattern types]
                   (sql/rows ["TABLE_CAT" "TABLE_SCHEM" "TABLE_NAME" "TABLE_TYPE" "REMARKS" "TYPE_CAT" "TYPE_SCHEM" "TYPE_NAME" "SELF_REFERENCING_COL_NAME" "REF_GENERATION"]
                             (for [[table type] (sort-by (juxt second first) (tables session (sql/like pattern) types))] [nil nil table type nil nil nil nil nil nil])))
     "getTableTypes" (fn [] (sql/rows ["TABLE_TYPE"] [["GLOBAL TEMPORARY"] ["SYSTEM TABLE"] ["TABLE"] ["VIEW"]]))
     "getSchemas" (fn [& _] (none "TABLE_SCHEM" "TABLE_CATALOG"))
     "getCatalogs" (fn [] (none "TABLE_CAT"))
     "getColumns" (fn [_ _ pattern column]
                    (sql/rows ["TABLE_CAT" "TABLE_SCHEM" "TABLE_NAME" "COLUMN_NAME" "DATA_TYPE" "TYPE_NAME" "COLUMN_SIZE" "BUFFER_LENGTH" "DECIMAL_DIGITS" "NUM_PREC_RADIX"
                               "NULLABLE" "REMARKS" "COLUMN_DEF" "SQL_DATA_TYPE" "SQL_DATETIME_SUB" "CHAR_OCTET_LENGTH" "ORDINAL_POSITION" "IS_NULLABLE" "SCOPE_CATALOG" "SCOPE_SCHEMA"
                               "SCOPE_TABLE" "SOURCE_DATA_TYPE" "IS_AUTOINCREMENT" "IS_GENERATEDCOLUMN"]
                              (for [[table type] (sort (tables session (sql/like pattern) nil)) :when (not= type "SYSTEM TABLE")
                                    [cid column-name declared not-null default pk hidden] (select session (str "pragma table_xinfo(" (quoted table) ")"))
                                    :when ((sql/like column) column-name)
                                    :let [[_ base size digits] (re-find #"^([^(]*)(?:\((\d+)(?:\s*,\s*(\d+))?\))?" (str/upper-case (or declared "")))
                                          size (if size (int (parse-long size)) (int 2000000000)) base (str/trim (or base "")) null (int (if (= 0 not-null) 1 0))]]
                                [nil nil table column-name (int (if (= "" base) Types/VARCHAR (sql-type base nil))) base size (int 2000000000) (if digits (int (parse-long digits)) (int 0)) (int 10)
                                 null nil default (int 0) (int 0) size (int (inc (long cid))) (if (= 1 null) "YES" "NO") nil nil nil nil
                                 (if (and (= pk 1) (= base "INTEGER")) "YES" "NO") (if (#{2 3} hidden) "YES" "NO")])))
     "getPrimaryKeys" (fn [_ _ table]
                        (sql/rows ["TABLE_CAT" "TABLE_SCHEM" "TABLE_NAME" "COLUMN_NAME" "KEY_SEQ" "PK_NAME"]
                                  (for [[_ column-name _ _ _ pk] (sort-by second (select session (str "pragma table_info(" (quoted table) ")"))) :when (pos? (long pk))]
                                    [nil nil table column-name pk nil])))
     "getIndexInfo" (fn [_ _ table unique _]
                      (sql/rows ["TABLE_CAT" "TABLE_SCHEM" "TABLE_NAME" "NON_UNIQUE" "INDEX_QUALIFIER" "INDEX_NAME" "TYPE" "ORDINAL_POSITION" "COLUMN_NAME" "ASC_OR_DESC" "CARDINALITY" "PAGES" "FILTER_CONDITION"]
                                (for [[_ index unique? ] (select session (str "pragma index_list(" (quoted table) ")")) :when (or (not unique) (= 1 unique?))
                                      [position _ column-name] (select session (str "pragma index_info(" (quoted index) ")"))]
                                  [nil nil table (if (= 1 unique?) 0 1) nil index (int 3) (int (inc (long position))) column-name nil (int 0) (int 0) nil])))
     "getImportedKeys" (fn [_ _ table]
                         (sql/rows ["PKTABLE_CAT" "PKTABLE_SCHEM" "PKTABLE_NAME" "PKCOLUMN_NAME" "FKTABLE_CAT" "FKTABLE_SCHEM" "FKTABLE_NAME" "FKCOLUMN_NAME" "KEY_SEQ" "UPDATE_RULE" "DELETE_RULE" "FK_NAME" "PK_NAME" "DEFERRABILITY"]
                                   (let [rule (fn [s] (int (case s "CASCADE" 0 "RESTRICT" 1 "SET NULL" 2 "SET DEFAULT" 4 3)))
                                         key-of (fn [table n] (some (fn [[_ column-name _ _ _ pk]] (when (= pk (inc (long n))) column-name)) (select session (str "pragma table_info(" (quoted table) ")"))))]
                                     (for [[_ n other from to on-update on-delete] (select session (str "pragma foreign_key_list(" (quoted table) ")"))]
                                       [nil nil other (or to (key-of other n)) nil nil table from (int (inc (long n))) (rule on-update) (rule on-delete) nil nil (int 7)]))))
     "storesMixedCaseIdentifiers" (fn [] true) "storesLowerCaseIdentifiers" (fn [] false) "storesUpperCaseIdentifiers" (fn [] false)
     "supportsMixedCaseIdentifiers" (fn [] true) "getExtraNameCharacters" (fn [] "") "getCatalogTerm" (fn [] "catalog") "getSchemaTerm" (fn [] "schema")
     "supportsForeignKeys" (fn [] true) "getDefaultTransactionIsolation" (fn [] Connection/TRANSACTION_SERIALIZABLE)}))

;; -- connections ---------------------------------------------------------------------------------------

(def ^:private pragmas
  #{"application_id" "auto_vacuum" "automatic_index" "cache_size" "cache_spill" "case_sensitive_like" "cell_size_check" "checkpoint_fullfsync" "count_changes"
    "defer_foreign_keys" "encoding" "foreign_keys" "fullfsync" "hard_heap_limit" "ignore_check_constraints" "incremental_vacuum" "journal_mode" "journal_size_limit"
    "legacy_alter_table" "legacy_file_format" "locking_mode" "max_page_count" "mmap_size" "page_size" "query_only" "read_uncommitted" "recursive_triggers" "secure_delete"
    "soft_heap_limit" "synchronous" "temp_store" "temp_store_directory" "threads" "trusted_schema" "user_version" "wal_autocheckpoint"})

(defn- parameters [query]
  (into {} (map (fn [pair] (let [[k v] (str/split pair #"=" 2)] [(str/lower-case k) (java.net.URLDecoder/decode ^String (or v "") "UTF-8")])))
        (remove str/blank? (str/split (or query "") #"&"))))

(defn- connect [url properties]
  @library
  (let [address (subs url (count "jdbc:sqlite:"))
        [path query] (str/split address #"\?" 2)
        file (str/starts-with? path "file:")
        given (parameters query) settings (merge (update-keys properties str/lower-case) given)
        ;; An address of its own keeps what it says to SQLite.
        path (cond (not file) (if (= "" path) ":memory:" path)
                   query (str path "?" query)
                   :else path)
        db (ffi/with-alloc [out 8]
             (let [code (ffi/with-c-string [p path] (c-open p out (bit-or 2 4 0x40 0x10000) ffi/null)) db (ffi/read out :pointer)]
               (when-not (= OK code)
                 (let [e (try (raise db) (catch SQLException e e))] (c-close db) (throw e)))
               db))
        lock (Object.) closed (volatile! false)
        primary (volatile! {})
        session {:db db :lock lock :closed closed :statements (volatile! #{})}
        ;; Whether a column is the one that SQLite numbers rows with.
        primary? (fn [table column]
                   (= column (if-let [e (find @primary table)] (val e)
                               (let [keys (filter #(pos? (long (nth % 5))) (select (assoc session :primary? (constantly false)) (str "pragma table_info(" (quoted table) ")")))
                                     found (when (and (= 1 (count keys)) (= "INTEGER" (some-> (nth (first keys) 2) str/upper-case))) (second (first keys)))]
                                 (vswap! primary assoc table found)
                                 found))))
        session (assoc session :primary? primary?)
        exec (fn [text] (doseq [r (run-text session text)] (when (:close r) ((:close r)))) nil)
        [_ major minor] (re-find #"^(\d+)\.(\d+)" (c-version))]
    (c-busy-timeout db (parse-long (get settings "busy_timeout" "3000")))
    (try (doseq [[k v] settings :when (pragmas k)]
           (when-not (re-matches #"[-\w.]+|'[^']*'" v) (sql/fail (str "Bad value for the setting " k ": " v)))
           (exec (str "pragma " k " = " v)))
         (catch Throwable e (c-close db) (throw e)))
    (sql/connection
      {:run (fn [text _] (open! session) (run-text session text))
       :prepare (fn [text _] (open! session)
                  (let [p (prepared session text)] (vswap! (:statements session) conj (:statement p)) p))
       :begin (fn [_] (exec (str "begin " (get settings "transaction_mode" "")))) :commit (fn [] (exec "commit")) :rollback (fn [] (exec "rollback"))
       :exec exec
       :cancel (fn [] (c-interrupt db))
       :isolation! (fn [level] (exec (str "pragma read_uncommitted = " (if (= level Connection/TRANSACTION_READ_UNCOMMITTED) "true" "false"))))
       :read-only! (fn [_] (sql/fail "Cannot change read-only flag after establishing a connection. Use SQLiteConfig#setReadOnly and SQLiteConfig.createConnection()."))
       :network-timeout! (fn [ms] (c-busy-timeout db ms))
       :close (fn []
                (locking lock
                  (when-not @closed
                    (vreset! closed true)
                    (doseq [st @(:statements session)] (c-finalize st))
                    (vreset! (:statements session) #{})
                    (c-close db)))
                nil)
       :metadata (metadata session)
       :info {:url url :user nil :product "SQLite" :version (c-version) :major (parse-long major) :minor (parse-long minor) :driver "SQLite JDBC"
              :isolation Connection/TRANSACTION_SERIALIZABLE
              :levels #{Connection/TRANSACTION_SERIALIZABLE Connection/TRANSACTION_REPEATABLE_READ Connection/TRANSACTION_READ_COMMITTED Connection/TRANSACTION_READ_UNCOMMITTED}}}
      {:lenient true})))

(jdbc/add-driver! "jdbc:sqlite:" connect)

(def ^:private source-properties (defproperties SourceProperties [[url String] [databaseName String]]))
(defclass! "org.sqlite.SQLiteDataSource" ["spool.sql.sqlite.SourceProperties" "javax.sql.DataSource"]
  (fn [] (jdbc/data-source source-properties {:url "jdbc:sqlite:" :databaseName ""} (fn [{:keys [url]}] [url nil nil {}]))))
