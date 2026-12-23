(ns spool.java.sql
  "java.sql and javax.sql: the interfaces of JDBC, their constants, and
  DriverManager. The databases are SQLite, through its C library, and PostgreSQL,
  whose protocol spool.sql.postgres speaks. Another driver can register itself."
  (:require [clojure.string :as str]
            [spool.java :refer [defclass! defstatics! property-methods]])
  (:import (java.sql SQLException)))

(doseq [[name & bases]
        [["java.sql.Wrapper" "java.lang.Object"]
         ["java.sql.Connection" "java.sql.Wrapper" "java.lang.AutoCloseable"]
         ["java.sql.Statement" "java.sql.Wrapper" "java.lang.AutoCloseable"]
         ["java.sql.PreparedStatement" "java.sql.Statement"]
         ["java.sql.CallableStatement" "java.sql.PreparedStatement"]
         ["java.sql.ResultSet" "java.sql.Wrapper" "java.lang.AutoCloseable"]
         ["java.sql.ResultSetMetaData" "java.sql.Wrapper"]
         ["java.sql.ParameterMetaData" "java.sql.Wrapper"]
         ["java.sql.DatabaseMetaData" "java.sql.Wrapper"]
         ["java.sql.Driver" "java.lang.Object"]
         ["java.sql.Savepoint" "java.lang.Object"]
         ["java.sql.Blob" "java.lang.Object"]
         ["java.sql.Clob" "java.lang.Object"]
         ["java.sql.NClob" "java.sql.Clob"]
         ["java.sql.Array" "java.lang.Object"]
         ["java.sql.Ref" "java.lang.Object"]
         ["java.sql.RowId" "java.lang.Object"]
         ["java.sql.Struct" "java.lang.Object"]
         ["java.sql.SQLXML" "java.lang.Object"]
         ["java.sql.SQLType" "java.lang.Object"]
         ["javax.sql.CommonDataSource" "java.lang.Object"]
         ["javax.sql.DataSource" "javax.sql.CommonDataSource" "java.sql.Wrapper"]
         ["javax.sql.PooledConnection" "java.lang.Object"]
         ["javax.sql.ConnectionPoolDataSource" "javax.sql.CommonDataSource"]]]
  (defclass! name bases))

(defstatics! "java.sql.Types"
  {"ARRAY" 2003 "BIGINT" -5 "BINARY" -2 "BIT" -7 "BLOB" 2004 "BOOLEAN" 16 "CHAR" 1 "CLOB" 2005 "DATALINK" 70 "DATE" 91
   "DECIMAL" 3 "DISTINCT" 2001 "DOUBLE" 8 "FLOAT" 6 "INTEGER" 4 "JAVA_OBJECT" 2000 "LONGNVARCHAR" -16
   "LONGVARBINARY" -4 "LONGVARCHAR" -1 "NCHAR" -15 "NCLOB" 2011 "NULL" 0 "NUMERIC" 2 "NVARCHAR" -9 "OTHER" 1111
   "REAL" 7 "REF" 2006 "REF_CURSOR" 2012 "ROWID" -8 "SMALLINT" 5 "SQLXML" 2009 "STRUCT" 2002 "TIME" 92 "TIMESTAMP" 93
   "TIMESTAMP_WITH_TIMEZONE" 2014 "TIME_WITH_TIMEZONE" 2013 "TINYINT" -6 "VARBINARY" -3 "VARCHAR" 12})
(defstatics! "java.sql.ResultSet"
  {"CLOSE_CURSORS_AT_COMMIT" 2 "CONCUR_READ_ONLY" 1007 "CONCUR_UPDATABLE" 1008 "FETCH_FORWARD" 1000
   "FETCH_REVERSE" 1001 "FETCH_UNKNOWN" 1002 "HOLD_CURSORS_OVER_COMMIT" 1 "TYPE_FORWARD_ONLY" 1003
   "TYPE_SCROLL_INSENSITIVE" 1004 "TYPE_SCROLL_SENSITIVE" 1005})
(defstatics! "java.sql.Statement"
  {"CLOSE_ALL_RESULTS" 3 "CLOSE_CURRENT_RESULT" 1 "EXECUTE_FAILED" -3 "KEEP_CURRENT_RESULT" 2 "NO_GENERATED_KEYS" 2
   "RETURN_GENERATED_KEYS" 1 "SUCCESS_NO_INFO" -2})
(defstatics! "java.sql.Connection"
  {"TRANSACTION_NONE" 0 "TRANSACTION_READ_COMMITTED" 2 "TRANSACTION_READ_UNCOMMITTED" 1
   "TRANSACTION_REPEATABLE_READ" 4 "TRANSACTION_SERIALIZABLE" 8})
(defstatics! "java.sql.ResultSetMetaData"
  {"columnNoNulls" 0 "columnNullable" 1 "columnNullableUnknown" 2})
(defstatics! "java.sql.ParameterMetaData"
  {"parameterModeIn" 1 "parameterModeInOut" 2 "parameterModeOut" 4 "parameterModeUnknown" 0 "parameterNoNulls" 0
   "parameterNullable" 1 "parameterNullableUnknown" 2})
(defstatics! "java.sql.DatabaseMetaData"
  {"attributeNoNulls" 0 "attributeNullable" 1 "attributeNullableUnknown" 2 "bestRowNotPseudo" 1 "bestRowPseudo" 2
   "bestRowSession" 2 "bestRowTemporary" 0 "bestRowTransaction" 1 "bestRowUnknown" 0 "columnNoNulls" 0
   "columnNullable" 1 "columnNullableUnknown" 2 "functionColumnIn" 1 "functionColumnInOut" 2 "functionColumnOut" 3
   "functionColumnResult" 5 "functionColumnUnknown" 0 "functionNoNulls" 0 "functionNoTable" 1 "functionNullable" 1
   "functionNullableUnknown" 2 "functionResultUnknown" 0 "functionReturn" 4 "functionReturnsTable" 2
   "importedKeyCascade" 0 "importedKeyInitiallyDeferred" 5 "importedKeyInitiallyImmediate" 6 "importedKeyNoAction" 3
   "importedKeyNotDeferrable" 7 "importedKeyRestrict" 1 "importedKeySetDefault" 4 "importedKeySetNull" 2
   "procedureColumnIn" 1 "procedureColumnInOut" 2 "procedureColumnOut" 4 "procedureColumnResult" 3
   "procedureColumnReturn" 5 "procedureColumnUnknown" 0 "procedureNoNulls" 0 "procedureNoResult" 1
   "procedureNullable" 1 "procedureNullableUnknown" 2 "procedureResultUnknown" 0 "procedureReturnsResult" 2
   "sqlStateSQL" 2 "sqlStateSQL99" 2 "sqlStateXOpen" 1 "tableIndexClustered" 1 "tableIndexHashed" 2
   "tableIndexOther" 3 "tableIndexStatistic" 0 "typeNoNulls" 0 "typeNullable" 1 "typeNullableUnknown" 2
   "typePredBasic" 2 "typePredChar" 1 "typePredNone" 0 "typeSearchable" 3 "versionColumnNotPseudo" 1
   "versionColumnPseudo" 2 "versionColumnUnknown" 0})

;; -- drivers --------------------------------------------------------------------------------

;; Functions of an address and the properties, by the beginning of the address.
(defonce ^:private built-in (atom {}))
(defn add-driver! [prefix connect] (swap! built-in assoc prefix connect) nil)
(defonce ^:private registered (atom []))

(defn- as-map [^java.util.Properties p]
  (into {} (map (fn [k] [k (.getProperty p k)])) (some-> p .stringPropertyNames)))

(defn- connect [^String url ^java.util.Properties properties]
  (when (nil? url) (throw (SQLException. "The url cannot be null" "08001")))
  (or (some (fn [[prefix f]] (when (str/starts-with? url prefix) (f url (as-map properties)))) @built-in)
      (some (fn [^java.sql.Driver d] (.connect d url (or properties (java.util.Properties.)))) @registered)
      (throw (SQLException. (str "No suitable driver found for " url) "08001"))))

(def ^:private login-timeout (atom 0))
(defstatics! "java.sql.DriverManager"
  {"getConnection" (fn ([url] (connect url nil))
                       ([url properties] (connect url properties))
                       ([url user password]
                        (connect url (doto (java.util.Properties.)
                                       (cond-> user (doto (.setProperty "user" user)))
                                       (cond-> password (doto (.setProperty "password" password)))))))
   "registerDriver" (fn [driver & _] (swap! registered conj driver) nil)
   "deregisterDriver" (fn [driver] (swap! registered (fn [all] (filterv #(not (identical? driver %)) all))) nil)
   "getDrivers" (fn [] (java.util.Collections/enumeration @registered))
   "getDriver" (fn [url] (or (some (fn [^java.sql.Driver d] (when (.acceptsURL d url) d)) @registered)
                             (throw (SQLException. "No suitable driver" "08001"))))
   "getLoginTimeout" (fn [] @login-timeout)
   "setLoginTimeout" (fn [n] (reset! login-timeout n) nil)
   "println" (fn [_] nil) "getLogWriter" (fn [] nil) "setLogWriter" (fn [_] nil)})

(defn data-source
  "A DataSource with PROPERTIES, as of spool.java/defproperties, and their DEFAULTS.
  (connect-to settings) answers the address, user, password and a map of properties."
  [properties defaults connect-to]
  (let [state (atom defaults)
        open (fn [user password]
               (let [[url own-user own-password more] (connect-to @state) user (or user own-user) password (or password own-password)
                     p (java.util.Properties.)]
                 (doseq [[k v] (cond-> more user (assoc "user" user) password (assoc "password" password))] (.setProperty p k v))
                 (connect url p)))]
    (update-proxy
      (proxy [javax.sql.DataSource] []
        (getConnection ([] (open nil nil)) ([user password] (open user password)))
        (getLoginTimeout [] (:loginTimeout @state 0)) (setLoginTimeout [n] (swap! state assoc :loginTimeout n) nil)
        (getLogWriter [] nil)
        (unwrap [_] this) (isWrapperFor [^Class c] (instance? c this)))
      (property-methods state properties))))

(require 'spool.sql.sqlite 'spool.sql.postgres)
