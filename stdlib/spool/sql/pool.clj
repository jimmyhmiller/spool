(ns spool.sql.pool
  "A pool of connections with the names of HikariCP, com.zaxxer.hikari.HikariDataSource
  and HikariConfig, for programs that use these. It opens connections as they are
  needed, up to maximumPoolSize, and closes the ones that are too old or idle. A
  setting that it has nothing for is refused."
  (:require [clojure.string :as str]
            [spool.java :refer [defclass! defproperties property-methods]]
            [spool.java.sql])
  (:import (java.sql Connection DriverManager SQLException SQLFeatureNotSupportedException SQLTransientConnectionException Statement)
           (java.util ArrayDeque Properties)
           (java.util.concurrent TimeUnit)
           (java.util.concurrent.locks Condition ReentrantLock)
           (javax.sql DataSource)
           (spool.sql Leased)))

(defclass! "com.zaxxer.hikari.pool.HikariPool$PoolInitializationException" ["java.lang.RuntimeException"])
(defclass! "com.zaxxer.hikari.HikariPoolMXBean" ["java.lang.Object"])

(def ^:private properties
  (defproperties Settings
    [[jdbcUrl String] [username String] [password String] [driverClassName String] [dataSource javax.sql.DataSource] [dataSourceProperties java.util.Properties]
     [maximumPoolSize int] [minimumIdle int] [connectionTimeout long] [validationTimeout long] [idleTimeout long] [maxLifetime long] [keepaliveTime long]
     [initializationFailTimeout long] [leakDetectionThreshold long] [connectionInitSql String] [connectionTestQuery String] [poolName String]
     [autoCommit boolean] [readOnly boolean] [transactionIsolation String] [catalog String] [schema String]
     [allowPoolSuspension boolean] [isolateInternalQueries boolean] [registerMbeans boolean]
     [dataSourceClassName String] [dataSourceJNDI String] [exceptionOverrideClassName String]
     [metricRegistry Object] [healthCheckRegistry Object] [metricsTrackerFactory Object] [threadFactory java.util.concurrent.ThreadFactory]]))
(def ^:private defaults
  {:maximumPoolSize -1 :minimumIdle -1 :connectionTimeout 30000 :validationTimeout 5000 :idleTimeout 600000 :maxLifetime 1800000 :keepaliveTime 0
   :initializationFailTimeout 1 :leakDetectionThreshold 0 :autoCommit true :readOnly false
   :allowPoolSuspension false :isolateInternalQueries false :registerMbeans false})
(def ^:private refused
  [:leakDetectionThreshold :allowPoolSuspension :registerMbeans :dataSourceClassName :dataSourceJNDI :exceptionOverrideClassName :metricRegistry
   :healthCheckRegistry :metricsTrackerFactory :threadFactory])

(def ^:private levels
  {"TRANSACTION_READ_UNCOMMITTED" 1 "TRANSACTION_READ_COMMITTED" 2 "TRANSACTION_REPEATABLE_READ" 4 "TRANSACTION_SERIALIZABLE" 8})
(def ^:private pools (atom 0))

(defn- validated [settings]
  (doseq [k refused :when (not (contains? #{nil false 0} (get settings k)))]
    (throw (UnsupportedOperationException. (str "The pool of Spool has no " (name k)))))
  (let [{:keys [jdbcUrl dataSource maximumPoolSize minimumIdle connectionTimeout poolName transactionIsolation]} settings
        size (if (neg? (long maximumPoolSize)) 10 maximumPoolSize)]
    (when-not (or jdbcUrl dataSource) (throw (IllegalArgumentException. "dataSource or dataSourceClassName or jdbcUrl is required.")))
    (when (zero? (long size)) (throw (IllegalArgumentException. "maxPoolSize cannot be less than 1")))
    (when (and (pos? (long connectionTimeout)) (< (long connectionTimeout) 250)) (throw (IllegalArgumentException. "connectionTimeout cannot be less than 250ms")))
    (when (and transactionIsolation (not (levels transactionIsolation)))
      (throw (IllegalArgumentException. (str "Transaction isolation value [" transactionIsolation "] is not one this pool knows"))))
    (assoc settings :maximumPoolSize size :minimumIdle (if (or (neg? (long minimumIdle)) (> (long minimumIdle) (long size))) size minimumIdle)
                    :connectionTimeout (if (zero? (long connectionTimeout)) Integer/MAX_VALUE connectionTimeout)
                    :poolName (or poolName (str "HikariPool-" (swap! pools inc))))))

(defn- open-raw [{:keys [jdbcUrl username password dataSource dataSourceProperties connectionInitSql]}]
  (let [^Connection c (if dataSource
                        (if username (.getConnection ^DataSource dataSource username password) (.getConnection ^DataSource dataSource))
                        (let [p (Properties.)]
                          (doseq [^String k (some-> ^Properties dataSourceProperties .stringPropertyNames)] (.setProperty p k (.getProperty ^Properties dataSourceProperties k)))
                          (when username (.setProperty p "user" username)) (when password (.setProperty p "password" password))
                          (DriverManager/getConnection jdbcUrl p)))]
    (try
      (when-not (instance? Leased c)
        (throw (UnsupportedOperationException. (str "The pool of Spool needs a connection made with spool.sql, and not a " (.getName (class c))))))
      (when connectionInitSql (with-open [s (.createStatement c)] (.execute ^Statement s connectionInitSql)))
      c
      (catch Throwable e (.close c) (throw e)))))

(defn- now [] (quot (System/nanoTime) 1000000))
(defn- close-raw! [{:keys [^Connection raw]}] (try (.close raw) (catch SQLException _ nil)))

;; An entry of the pool is {:raw connection :created ms :used ms}. TOTAL counts those that
;; are idle, in use or being opened. LOCK guards all of the state.
(defn- start [settings]
  (let [settings (validated settings) lock (ReentrantLock.)]
    {:settings settings :lock lock :freed (.newCondition lock) :stopped (.newCondition lock) :idle (ArrayDeque.)
     :state (volatile! {:total 0 :waiting 0 :closed false :failure nil :generation 0})}))

(defmacro ^:private guarded [pool & body]
  `(let [^ReentrantLock lock# (:lock ~pool)] (.lock lock#) (try ~@body (finally (.unlock lock#)))))
(defn- change! [{:keys [state]} & args] (vswap! state (fn [s] (apply update s args))))
(defn- counts [{:keys [state ^ArrayDeque idle] :as pool}]
  (guarded pool (let [{:keys [total waiting]} @state] {:total total :idle (.size idle) :active (- total (.size idle)) :waiting waiting})))

(defn- forget! [{:keys [^Condition freed] :as pool} entry]
  (when entry (close-raw! entry))
  (guarded pool (change! pool :total dec) (.signal freed)))

(defn- old? [{{:keys [maxLifetime]} :settings :keys [state]} {:keys [created generation]}]
  (or (not= generation (:generation @state)) (and (pos? (long maxLifetime)) (< (long maxLifetime) (- (now) (long created))))))
(defn- alive? [{{:keys [validationTimeout connectionTestQuery]} :settings} {:keys [^Connection raw used]}]
  (and (not (.isClosed raw))
       (or (< (- (now) (long used)) 500)
           (if connectionTestQuery
             (try (with-open [s (.createStatement raw)] (.execute ^Statement s connectionTestQuery)) true (catch SQLException _ false))
             (.isValid raw (max 1 (quot (long validationTimeout) 1000)))))))

(defn- give-back! [{:keys [state ^ArrayDeque idle ^Condition freed] :as pool} entry usable]
  (if (and usable (not (.isClosed ^Connection (:raw entry))) (not (old? pool entry))
           (guarded pool (when-not (:closed @state) (.addFirst idle (assoc entry :used (now))) (.signal freed) true)))
    nil
    (forget! pool entry)))

(defn- lent [{:keys [settings] :as pool} entry]
  (let [{:keys [autoCommit readOnly transactionIsolation schema catalog]} settings
        ^Connection c (.lease ^Leased (:raw entry) (fn [usable] (give-back! pool entry usable)))]
    (try
      (when-not autoCommit (.setAutoCommit c false))
      (when readOnly (.setReadOnly c true))
      (when transactionIsolation (.setTransactionIsolation c (levels transactionIsolation)))
      (when catalog (.setCatalog c catalog))
      (when schema (.setSchema c schema))
      c
      (catch Throwable e (.close c) (throw e)))))

(defn- take-entry
  "An idle entry, :open if there is room for one more, or nil after DEADLINE."
  [{:keys [settings state ^ArrayDeque idle ^Condition freed] :as pool} deadline]
  (guarded pool
    (change! pool :waiting inc)
    (try
      (loop []
        (when (:closed @state) (throw (SQLException. (str "HikariDataSource HikariDataSource (" (:poolName settings) ") has been closed."))))
        (or (.pollFirst idle)
            (when (< (long (:total @state)) (long (:maximumPoolSize settings))) (change! pool :total inc) :open)
            (let [left (- (long deadline) (long (now)))]
              (when (pos? left) (.await freed left TimeUnit/MILLISECONDS) (recur)))))
      (finally (change! pool :waiting dec)))))

(defn- borrow [{:keys [settings state ^Condition freed] :as pool}]
  (let [began (now) deadline (+ began (long (:connectionTimeout settings)))]
    (loop [pause 10]
      (let [entry (take-entry pool deadline)]
        (cond
          (nil? entry)
          (let [{:keys [total active idle waiting]} (counts pool) ^SQLException failure (:failure @state)]
            (throw (SQLTransientConnectionException.
                     (str (:poolName settings) " - Connection is not available, request timed out after " (- (now) began) "ms (total=" total ", active=" active
                          ", idle=" idle ", waiting=" waiting ")")
                     (some-> failure .getSQLState) failure)))
          (= :open entry)
          (let [generation (:generation @state)
                made (try {:raw (open-raw settings) :created (now) :used (now) :generation generation}
                          (catch SQLException e (forget! pool nil) (guarded pool (vswap! state assoc :failure e)) nil)
                          (catch Throwable e (forget! pool nil) (throw e)))]
            (cond made (do (guarded pool (vswap! state assoc :failure nil)) (lent pool made))
                  ;; The database can be there again before the time is up.
                  (< (+ (now) (long pause)) deadline) (do (Thread/sleep (long pause)) (recur (min 1000 (* 2 pause))))
                  :else (do (Thread/sleep (long (max 0 (- deadline (now))))) (recur pause))))
          (and (not (old? pool entry)) (alive? pool entry)) (lent pool entry)
          :else (do (forget! pool entry) (recur pause)))))))

(defn- tidy!
  "Close what is too old or was idle for too long, and ask the others whether they live."
  [{:keys [settings state ^ArrayDeque idle] :as pool}]
  (let [{:keys [idleTimeout minimumIdle keepaliveTime]} settings
        lazy? (fn [e] (and (pos? (long idleTimeout)) (< (long idleTimeout) (- (now) (long (:used e))))))
        out (guarded pool
              (let [all (vec idle) spare (- (count all) (long minimumIdle))
                    lazy (set (take spare (filter lazy? (rseq all))))
                    out (filterv (fn [e] (or (old? pool e) (contains? lazy e))) all)]
                (doseq [e out] (.remove idle e))
                out))
        quiet (when (pos? (long keepaliveTime))
                (guarded pool
                  (let [quiet (filterv (fn [e] (< (long keepaliveTime) (- (now) (long (:used e))))) (vec idle))]
                    (doseq [e quiet] (.remove idle e))
                    quiet)))]
    (doseq [e out] (forget! pool e))
    (doseq [e quiet] (give-back! pool e (alive? pool e)))))

(defn- keep-tidy! [{:keys [settings state ^Condition stopped] :as pool}]
  (let [{:keys [idleTimeout maxLifetime keepaliveTime]} settings
        period (reduce min 30000 (map (fn [x] (max 100 (quot (long x) 2))) (filter (fn [x] (pos? (long x))) [idleTimeout maxLifetime keepaliveTime])))]
    (doto (Thread. ^Runnable (fn []
                               (loop []
                                 (when (guarded pool (when-not (:closed @state) (.await stopped (long period) TimeUnit/MILLISECONDS) (not (:closed @state))))
                                   (tidy! pool)
                                   (recur))))
                   (str (:poolName settings) " housekeeper"))
      (.setDaemon true) (.start))))

(defn- first-connection! [{:keys [settings] :as pool}]
  ;; Whether the settings are right shows at once.
  (when-not (neg? (long (:initializationFailTimeout settings)))
    (guarded pool (change! pool :total inc))
    (let [e (try {:raw (open-raw settings) :created (now) :used (now) :generation 0}
                 (catch SQLException e
                   (forget! pool nil)
                   (throw (com.zaxxer.hikari.pool.HikariPool$PoolInitializationException. (str "Failed to initialize pool: " (ex-message e)) e))))]
      (give-back! pool e true)))
  (keep-tidy! pool)
  pool)

(defn- stop! [{:keys [state ^ArrayDeque idle ^Condition freed ^Condition stopped] :as pool}]
  (let [out (guarded pool
              (vswap! state assoc :closed true)
              (let [all (vec idle)] (.clear idle) (.signalAll freed) (.signalAll stopped) all))]
    (doseq [e out] (forget! pool e))))

(definterface Pool
  (^java.util.Properties getDataSourceProperties []) (addDataSourceProperty [name value])
  (validate []))
(definterface Source (^boolean isRunning []) (evictConnection [connection]) (getHikariPoolMXBean []))

(defn- config-methods [state]
  (merge (property-methods state properties)
         {"getDataSourceProperties" (fn [_] (or (:dataSourceProperties @state) (:dataSourceProperties (swap! state update :dataSourceProperties #(or % (Properties.))))))
          "addDataSourceProperty" (fn [this k v] (.setProperty ^Properties (.getDataSourceProperties ^Pool this) k (str v)) nil)
          "validate" (fn [_] (validated @state) nil)}))
(def ^:private states (java.util.Collections/synchronizedMap (java.util.WeakHashMap.)))
(defn- settings-from [^Properties p]
  (let [types (into {} (map (fn [[n type]] [(name n) type])) properties)]
    (reduce (fn [settings ^String k]
              (let [v (.getProperty p k)]
                (if (str/starts-with? k "dataSource.")
                  (update settings :dataSourceProperties (fn [^Properties q] (doto (or q (Properties.)) (.setProperty (subs k 11) v))))
                  (assoc settings (keyword k)
                         (case (types k) (int long) (parse-long v) boolean (parse-boolean v) String v
                               (throw (RuntimeException. (str "Property " k " does not exist on target class com.zaxxer.hikari.HikariConfig"))))))))
            defaults (.stringPropertyNames p))))

(defclass! "com.zaxxer.hikari.HikariConfig" ["spool.sql.pool.Settings" "spool.sql.pool.Pool"]
  (fn ([] (com.zaxxer.hikari.HikariConfig. nil))
      ([given]
       (let [state (atom (if given (settings-from given) defaults)) made (update-proxy (proxy [Pool] []) (config-methods state))]
         (.put ^java.util.Map states made state)
         made))))

(defclass! "com.zaxxer.hikari.HikariDataSource" ["com.zaxxer.hikari.HikariConfig" "spool.sql.pool.Source" "javax.sql.DataSource" "java.io.Closeable"]
  (fn ([] (com.zaxxer.hikari.HikariDataSource. nil))
      ([config]
       (let [state (atom (if config @(.get ^java.util.Map states config) defaults)) closed (atom false) lock (Object.) running (atom nil)
             pool (fn [] (or @running (locking lock (or @running (reset! running (first-connection! (start @state)))))))
             pool-name (fn [] (or (:poolName (:settings @running)) (:poolName @state)))
             check! (fn [] (when @closed (throw (SQLException. (str "HikariDataSource HikariDataSource (" (pool-name) ") has been closed.")))))]
         (when config (pool))
         (update-proxy
           (proxy [Pool Source DataSource java.io.Closeable] []
             (getConnection ([] (check!) (borrow (pool))) ([user password] (throw (SQLFeatureNotSupportedException.))))
             (close [] (locking lock (when (compare-and-set! closed false true) (some-> @running stop!))) nil)
             (isRunning [] (boolean (and @running (not @closed))))
             (evictConnection [c] (when-not @closed (.abort ^Connection c nil)) nil)
             (getLoginTimeout [] (quot (long (:connectionTimeout @state)) 1000)) (setLoginTimeout [_] nil) (getLogWriter [] nil)
             (unwrap [^Class c] (if (instance? c this) this (or (:dataSource @state) (throw (SQLException. (str "Wrapped connection is not an instance of " c))))))
             (isWrapperFor [^Class c] (instance? c this))
             (toString [] (str "HikariDataSource (" (or (pool-name) "null") ")")))
           (merge (config-methods state)
                  {"isClosed" (fn [_] @closed)
                   "getHikariPoolMXBean"
                   (fn [_]
                     (when-let [p @running]
                       (update-proxy (proxy [com.zaxxer.hikari.HikariPoolMXBean] [])
                         {"getActiveConnections" (fn [_] (:active (counts p))) "getIdleConnections" (fn [_] (:idle (counts p)))
                          "getTotalConnections" (fn [_] (:total (counts p))) "getThreadsAwaitingConnection" (fn [_] (:waiting (counts p)))
                          "softEvictConnections" (fn [_] (guarded p (change! p :generation inc)) (tidy! p) nil)})))}))))))
