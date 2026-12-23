;; javax.sql.DataSource, java.beans.Introspector and the pool with the names of HikariCP.
(import '(com.zaxxer.hikari HikariConfig HikariDataSource) '(java.beans Introspector PropertyDescriptor)
        '(java.sql Connection ResultSet SQLException SQLTransientConnectionException Statement) 'javax.sql.DataSource)
(defn rows [^Connection c ^String sql]
  (with-open [s (.createStatement c) r (.executeQuery ^Statement s sql)]
    (loop [out []] (if (.next ^ResultSet r) (recur (conj out (.getObject ^ResultSet r 1))) out))))
(defn change! [^DataSource d ^String sql] (with-open [c (.getConnection d)] (with-open [s (.createStatement c)] (.executeUpdate ^Statement s sql))))
(defn query [^DataSource d sql] (with-open [c (.getConnection d)] (rows c sql)))
(defn thrown [f] (try (f) nil (catch Throwable e e)))

(let [file (java.io.File/createTempFile "pool" ".db") url (str "jdbc:sqlite:" file)
      source (doto (org.sqlite.SQLiteDataSource.) (.setUrl url))
      config (doto (HikariConfig.) (.setDataSource source) (.setMaximumPoolSize 3) (.setConnectionTimeout 300) (.setPoolName "p"))
      ^HikariDataSource d (HikariDataSource. config)
      counts (fn [] (let [b (.getHikariPoolMXBean d)] [(.getActiveConnections b) (.getThreadsAwaitingConnection b)]))]
  (assert (= "HikariDataSource (p)" (str d)))
  (change! d "create table t (id integer primary key, n text)")
  (change! d "insert into t (n) values ('a')")
  ;; No more than there may be, and those in turn.
  (let [cs (vec (repeatedly 3 #(.getConnection d))) e (thrown #(.getConnection d))]
    (assert (= [3 0] (counts)))
    (assert (and (instance? SQLTransientConnectionException e) (re-find #"^p - Connection is not available, request timed out after \d+ms \(total=3, active=3, idle=0, waiting=0\)$" (ex-message e))))
    (change! (reify DataSource (getConnection [_] (first cs))) "insert into t (n) values ('b')")
    (doseq [^Connection c cs] (.close c)))
  (assert (= [0 0] (counts)))
  (assert (= (range 100) (map deref (mapv (fn [i] (future (first (query d (str "select " i))))) (range 100)))))
  ;; A connection comes back as it was.
  (let [c (.getConnection d) s (.createStatement c)]
    (.setAutoCommit c false)
    (rows c "select 1")
    (.executeUpdate s "insert into t (n) values ('c')")
    (.close c) (.close c)
    (assert (and (.isClosed c) (.isClosed s) (instance? SQLException (thrown #(.createStatement c))))))
  (with-open [c (.getConnection d)] (assert (.getAutoCommit c)))
  (assert (= [2] (query d "select count(*) from t")))
  (assert (= [0 0] (counts)))
  (.close d)
  (assert (and (.isClosed d) (not (.isRunning d)) (instance? SQLException (thrown #(.getConnection d)))))
  (.delete file))
(let [e (thrown #(HikariDataSource. (doto (HikariConfig.) (.setJdbcUrl "jdbc:sqlite:/nonexistent/x.db"))))]
  (assert (and (instance? com.zaxxer.hikari.pool.HikariPool$PoolInitializationException e) (instance? SQLException (ex-cause e)))))
(assert (re-find #"no metricRegistry" (ex-message (thrown #(HikariDataSource. (doto (HikariConfig.) (.setJdbcUrl "jdbc:sqlite:") (.setMetricRegistry 1)))))))

(definterface Things (^int getSize []) (^void setSize [^int n]) (^boolean isOpen []) (^String getURL []) (^void setOnly [^long x]) (other []))
(assert (= [["URL" String true false] ["only" Long/TYPE false true] ["open" Boolean/TYPE true false] ["size" Integer/TYPE true true]]
           (mapv (fn [^PropertyDescriptor p] [(.getName p) (.getPropertyType p) (some? (.getReadMethod p)) (some? (.getWriteMethod p))])
                 (.getPropertyDescriptors (Introspector/getBeanInfo Things)))))
(shutdown-agents)
(println "Pool OK")
