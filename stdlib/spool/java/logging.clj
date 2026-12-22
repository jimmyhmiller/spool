(ns spool.java.logging
  "java.util.logging."
  (:require [clojure.string :as str]
            [spool.java :refer [defclass! defstatics!]])
  (:import (java.io BufferedWriter FileOutputStream OutputStream OutputStreamWriter Writer)
           (java.util.concurrent.atomic AtomicLong)
           (java.util.function Supplier)))

(defn- unsupported [what]
  (throw (UnsupportedOperationException. (str what " is not supported by this runtime"))))
(defn- null-check [x] (when (nil? x) (throw (NullPointerException.))) x)

;;; Level

(def ^:private levels
  "The levels by name."
  (atom {}))

(defclass! "java.util.logging.Level" ["java.lang.Object" "java.io.Serializable"]
  (fn ([name value] (java.util.logging.Level. name value nil))
      ([name value bundle]
       (null-check name)
       (let [level (proxy [Object] []
                     (getName [] name)
                     (intValue [] value)
                     (getLocalizedName [] name)
                     (getResourceBundleName [] bundle)
                     (toString [] name)
                     (hashCode [] value)
                     (equals [other] (and (instance? java.util.logging.Level other) (= value (.intValue ^java.util.logging.Level other)))))]
         (swap! levels update name #(or % level))
         level))))

(def ^:private OFF (java.util.logging.Level. "OFF" Integer/MAX_VALUE))
(def ^:private SEVERE (java.util.logging.Level. "SEVERE" 1000))
(def ^:private WARNING (java.util.logging.Level. "WARNING" 900))
(def ^:private INFO (java.util.logging.Level. "INFO" 800))
(def ^:private CONFIG (java.util.logging.Level. "CONFIG" 700))
(def ^:private FINE (java.util.logging.Level. "FINE" 500))
(def ^:private FINER (java.util.logging.Level. "FINER" 400))
(def ^:private FINEST (java.util.logging.Level. "FINEST" 300))
(def ^:private ALL (java.util.logging.Level. "ALL" Integer/MIN_VALUE))

(defn- parse-level [^String name]
  (or (@levels (null-check name))
      (if-let [value (try (Integer/parseInt name) (catch NumberFormatException _))]
        (or (some #(when (= value (.intValue ^java.util.logging.Level %)) %) (vals @levels))
            (java.util.logging.Level. name value))
        (throw (IllegalArgumentException. (str "Bad level \"" name "\""))))))

(defstatics! "java.util.logging.Level"
  {"OFF" OFF "SEVERE" SEVERE "WARNING" WARNING "INFO" INFO "CONFIG" CONFIG
   "FINE" FINE "FINER" FINER "FINEST" FINEST "ALL" ALL
   "parse" parse-level})

;;; LogRecord

(def ^:private ^AtomicLong numbers (AtomicLong.))

(defn- caller
  "The class and method that called the logger."
  []
  (let [name #(.getClassName ^StackTraceElement %)
        ;; A handler of the program can ask for it, so look for the logger.
        frame (->> (.getStackTrace (Throwable.))
                   (drop-while #(not (re-find #"^coil\.java\.logging\$.*\$dispatch__" (name %))))
                   (drop-while #(re-find #"^coil\.java\.logging\b" (name %)))
                   first)]
    (when frame [(.getClassName ^StackTraceElement frame) (.getMethodName ^StackTraceElement frame)])))

(defclass! "java.util.logging.LogRecord" ["java.lang.Object" "java.io.Serializable"]
  (fn [level message]
    (null-check level)
    (let [id (.getId (Thread/currentThread))
          state (atom {:level level :message message :thread id :number (.getAndIncrement numbers)
                       :instant (java.time.Instant/now)})
          source #(:source (if (contains? @state :source) @state (swap! state assoc :source (caller))))
          put (fn [k v] (swap! state assoc k v) nil)]
      (proxy [Object] []
        (getLevel [] (:level @state))
        (setLevel [v] (put :level (null-check v)))
        (getMessage [] (:message @state))
        (setMessage [v] (put :message v))
        (getLoggerName [] (:logger @state))
        (setLoggerName [v] (put :logger v))
        (getParameters [] (:parameters @state))
        (setParameters [v] (put :parameters v))
        (getThrown [] (:thrown @state))
        (setThrown [v] (put :thrown v))
        (getThreadID [] (:thread @state))
        (setThreadID [v] (put :thread v))
        (getLongThreadID [] (:thread @state))
        (setLongThreadID [v] (put :thread v) this)
        (getSequenceNumber [] (:number @state))
        (setSequenceNumber [v] (put :number v))
        (getInstant [] (:instant @state))
        (setInstant [v] (put :instant (null-check v)))
        (getMillis [] (.toEpochMilli ^java.time.Instant (:instant @state)))
        (setMillis [v] (put :instant (java.time.Instant/ofEpochMilli v)))
        (getSourceClassName [] (first (source)))
        (setSourceClassName [v] (put :source [v (second (source))]))
        (getSourceMethodName [] (second (source)))
        (setSourceMethodName [v] (put :source [(first (source)) v]))
        (getResourceBundle [] (:bundle @state))
        (setResourceBundle [v] (put :bundle v))
        (getResourceBundleName [] (:bundle-name @state))
        (setResourceBundleName [v] (put :bundle-name v))))))

;;; Formatters

(defclass! "java.util.logging.Filter" ["java.lang.Object"])

(defn- message-of [^java.util.logging.LogRecord record]
  (let [text (.getMessage record) parameters (.getParameters record)]
    (if (and text (seq parameters) (re-find #"\{\d" text))
      (try (java.text.MessageFormat/format text parameters)
           (catch IllegalArgumentException _ text))
      text)))

(defclass! "java.util.logging.Formatter" ["java.lang.Object"]
  (fn []
    (proxy [Object] []
      (format [_] (throw (AbstractMethodError. "java.util.logging.Formatter.format")))
      (formatMessage [record] (message-of record))
      (getHead [_] "")
      (getTail [_] ""))))

(def ^:private configuration (atom {}))
(defn- setting [name] (or (System/getProperty name) (@configuration name)))

(defclass! "java.util.logging.SimpleFormatter" ["java.util.logging.Formatter"]
  (fn []
    (let [layout (or (setting "java.util.logging.SimpleFormatter.format")
                     "%1$tb %1$td, %1$tY %1$tl:%1$tM:%1$tS %1$Tp %2$s%n%4$s: %5$s%6$s%n")]
      (proxy [java.util.logging.Formatter] []
        (format [^java.util.logging.LogRecord record]
          (let [class (.getSourceClassName record) method (.getSourceMethodName record) thrown (.getThrown record)
                source (cond (nil? class) (.getLoggerName record) method (str class " " method) :else class)
                trace (if-not thrown ""
                        (let [out (java.io.StringWriter.) printer (java.io.PrintWriter. out)]
                          (.println printer)
                          (.printStackTrace ^Throwable thrown printer)
                          (.close printer)
                          (str out)))]
            (String/format layout (object-array [(java.util.Date. (long (.getMillis record))) source (.getLoggerName record)
                                                 (.getLocalizedName ^java.util.logging.Level (.getLevel record)) (message-of record) trace]))))))))

;;; Handlers

(defstatics! "java.util.logging.ErrorManager"
  {"GENERIC_FAILURE" 0 "WRITE_FAILURE" 1 "FLUSH_FAILURE" 2 "CLOSE_FAILURE" 3 "OPEN_FAILURE" 4 "FORMAT_FAILURE" 5})
(defclass! "java.util.logging.ErrorManager" ["java.lang.Object"]
  (fn []
    (let [reported (atom false)]
      (proxy [Object] []
        (error [message ^Throwable exception code]
          ;; Only the first one.
          (when (compare-and-set! reported false true)
            (binding [*out* *err*]
              (println (str "java.util.logging.ErrorManager: " code (when message (str ": " message))))
              (when exception (.printStackTrace exception)))))))))

(defn- abstract! [method] (throw (AbstractMethodError. (str "java.util.logging.Handler." method))))

(defclass! "java.util.logging.Handler" ["java.lang.Object"]
  (fn []
    (let [state (atom {:level ALL :errors (java.util.logging.ErrorManager.)})
          put (fn [k v] (swap! state assoc k v) nil)]
      (proxy [Object] []
        (publish [_] (abstract! "publish"))
        (flush [] (abstract! "flush"))
        (close [] (abstract! "close"))
        (getLevel [] (:level @state))
        (setLevel [v] (put :level (null-check v)))
        (getFilter [] (:filter @state))
        (setFilter [v] (put :filter v))
        (getFormatter [] (:formatter @state))
        (setFormatter [v] (put :formatter (null-check v)))
        (getEncoding [] (:encoding @state))
        (setEncoding [v] (put :encoding v))
        (getErrorManager [] (:errors @state))
        (setErrorManager [v] (put :errors (null-check v)))
        (reportError [message exception code]
          (.error ^java.util.logging.ErrorManager (:errors @state) message exception code))
        (isLoggable [^java.util.logging.LogRecord record]
          (let [{:keys [^java.util.logging.Level level filter]} @state value (.intValue level)]
            (boolean (and record
                          (>= (.intValue ^java.util.logging.Level (.getLevel record)) value)
                          (not= value Integer/MAX_VALUE)
                          (or (nil? filter) (.isLoggable ^java.util.logging.Filter filter record))))))))))

(defclass! "java.util.logging.StreamHandler" ["java.util.logging.Handler"]
  (fn ([] (java.util.logging.StreamHandler. nil (java.util.logging.SimpleFormatter.)))
      ([out formatter]
       (let [lock (Object.)
             writer (atom nil)
             open (fn [^OutputStream stream encoding]
                    (when stream
                      (BufferedWriter. (if encoding (OutputStreamWriter. stream ^String encoding) (OutputStreamWriter. stream)))))
             stream (atom out)
             begun (atom false)
             attempt (fn [^java.util.logging.Handler handler code f]
                       (try (f) (catch Exception e (.reportError handler nil e code))))
             begin (fn [^java.util.logging.Handler handler]
                     (when (compare-and-set! begun false true)
                       (.write ^Writer @writer (str (.getHead ^java.util.logging.Formatter (.getFormatter handler) handler)))))
             end (fn [^java.util.logging.Handler handler]
                   (when @writer
                     (begin handler)
                     (.write ^Writer @writer (str (.getTail ^java.util.logging.Formatter (.getFormatter handler) handler)))
                     (.flush ^Writer @writer)))]
         (reset! writer (open out nil))
         (doto (proxy [java.util.logging.Handler] []
                 (publish [record]
                   (locking lock
                     (when (and @writer (.isLoggable ^java.util.logging.Handler this record))
                       (when-let [text (try (.format ^java.util.logging.Formatter (.getFormatter ^java.util.logging.Handler this) record)
                                            (catch Exception e
                                              (.reportError ^java.util.logging.Handler this nil e 5)))]
                         (attempt this 1 (fn [] (begin this) (.write ^Writer @writer (str text))))))
                     nil))
                 (flush [] (locking lock (when @writer (attempt this 2 #(.flush ^Writer @writer))) nil))
                 (close []
                   (locking lock
                     (when @writer
                       (attempt this 3 (fn [] (end this) (.close ^Writer @writer)))
                       (reset! writer nil) (reset! stream nil))
                     nil))
                 (setOutputStream [out]
                   (locking lock
                     (null-check out)
                     (when @writer (attempt this 3 #(end this)))
                     (reset! begun false) (reset! stream out)
                     (reset! writer (open out (.getEncoding ^java.util.logging.Handler this)))
                     nil))
                 (setEncoding [encoding]
                   (locking lock
                     (proxy-super setEncoding encoding)
                     (when @writer (.flush ^Writer @writer) (reset! writer (open @stream encoding)))
                     nil)))
           (.setLevel INFO)
           (.setFormatter formatter))))))

(defn- settings! [^java.util.logging.Handler handler class]
  (when-let [level (setting (str class ".level"))] (.setLevel handler (parse-level (str/trim level))))
  (when-let [formatter (setting (str class ".formatter"))] (.setFormatter handler (.newInstance (Class/forName (str/trim formatter)))))
  handler)

(defclass! "java.util.logging.ConsoleHandler" ["java.util.logging.StreamHandler"]
  (fn []
    (settings!
      (proxy [java.util.logging.StreamHandler] [System/err (java.util.logging.SimpleFormatter.)]
        (publish [record] (proxy-super publish record) (.flush ^java.util.logging.Handler this))
        ;; Standard error stays open.
        (close [] (.flush ^java.util.logging.Handler this)))
      "java.util.logging.ConsoleHandler")))

(defn- log-file [pattern]
  (str/replace pattern #"%[thgu%]"
    (fn [s] (case s "%t" (str/replace (System/getProperty "java.io.tmpdir") #"/$" "") "%h" (System/getProperty "user.home") "%%" "%" "0"))))

(defclass! "java.util.logging.FileHandler" ["java.util.logging.StreamHandler"]
  (fn ([] (java.util.logging.FileHandler. (or (setting "java.util.logging.FileHandler.pattern") "%h/java%u.log")))
      ([pattern] (java.util.logging.FileHandler. pattern false))
      ([pattern append]
       (settings!
         (doto (proxy [java.util.logging.StreamHandler] [(FileOutputStream. ^String (log-file pattern) (boolean append)) (java.util.logging.SimpleFormatter.)]
                 (publish [record] (proxy-super publish record) (.flush ^java.util.logging.Handler this)))
           (.setLevel ALL))
         "java.util.logging.FileHandler"))
      ([_ _ _ & _] (unsupported "A java.util.logging.FileHandler with a limit"))))

;;; Logger

(def ^:private loggers "The named loggers, which stay as long as the program." (atom {}))

(defn- ancestor
  "The closest logger above a name."
  [name]
  (when (and name (not= name ""))
    (let [i (str/last-index-of name ".") above (if i (subs name 0 i) "")]
      (or (@loggers above) (recur above)))))

(defn- text [message] (if (instance? Supplier message) (.get ^Supplier message) message))

(defclass! "java.util.logging.Logger" ["java.lang.Object"]
  (fn [name bundle]
    (let [state (atom {:handlers [] :parents true})
          put (fn [k v] (swap! state assoc k v) nil)
          parent #(if (contains? @state :parent) (:parent @state) (if name (ancestor name) (@loggers "")))
          value (fn []
                  (loop [^java.util.logging.Logger logger nil ^java.util.logging.Level level (:level @state)]
                    (if level (.intValue level)
                      (let [above (if logger (.getParent logger) (parent))]
                        (if above (recur above (.getLevel ^java.util.logging.Logger above)) 800)))))
          record (fn [level message {:keys [parameters thrown class method]}]
                   (let [r (java.util.logging.LogRecord. level message)]
                     (.setLoggerName r name)
                     (when parameters (.setParameters r parameters))
                     (when thrown (.setThrown r thrown))
                     (when class (.setSourceClassName r class) (.setSourceMethodName r method))
                     r))
          dispatch (fn dispatch [^java.util.logging.Logger this ^java.util.logging.LogRecord r]
                     (when (and (.isLoggable this (.getLevel r))
                                (let [f (:filter @state)] (or (nil? f) (.isLoggable ^java.util.logging.Filter f r))))
                       (loop [^java.util.logging.Logger logger this]
                         (when logger
                           (doseq [^java.util.logging.Handler handler (.getHandlers logger)] (.publish handler r))
                           (when (.getUseParentHandlers logger) (recur (.getParent logger)))))
                       nil))
          send (fn [^java.util.logging.Logger logger level message more]
                 (when (.isLoggable logger level) (.log logger (record level (text message) more))))
          argument (fn [x]
                     (cond (instance? Throwable x) {:thrown x}
                           (and x (.isArray (class x))) {:parameters x}
                           :else {:parameters (object-array [x])}))]
      (proxy [Object] []
        (getName [] name)
        (getResourceBundleName [] bundle)
        (getResourceBundle [])
        (getLevel [] (:level @state))
        (setLevel [v] (put :level v))
        (getFilter [] (:filter @state))
        (setFilter [v] (put :filter v))
        (getParent [] (parent))
        (setParent [v] (put :parent (null-check v)))
        (getUseParentHandlers [] (:parents @state))
        (setUseParentHandlers [v] (put :parents (boolean v)))
        (getHandlers [] (into-array java.util.logging.Handler (:handlers @state)))
        (addHandler [handler] (null-check handler) (swap! state update :handlers conj handler) nil)
        (removeHandler [handler]
          (swap! state update :handlers (fn [hs] (let [[a b] (split-with #(not (identical? % handler)) hs)] (into (vec a) (rest b)))))
          nil)
        (isLoggable [^java.util.logging.Level level]
          (let [least (value)] (and (>= (.intValue level) least) (not= least Integer/MAX_VALUE))))
        (log
          ([r] (dispatch this r))
          ([level message] (send this level message nil))
          ([level a b] (if (instance? Throwable a) (send this level b {:thrown a}) (send this level a (argument b)))))
        (logp
          ([level class method message] (send this level message {:class class :method method}))
          ([level class method a b]
           (let [source {:class class :method method}]
             (if (instance? Throwable a) (send this level b (assoc source :thrown a)) (send this level a (merge source (argument b)))))))
        (logrb [& _] (unsupported "java.util.logging.Logger.logrb"))
        (severe [message] (send this SEVERE message nil))
        (warning [message] (send this WARNING message nil))
        (info [message] (send this INFO message nil))
        (config [message] (send this CONFIG message nil))
        (fine [message] (send this FINE message nil))
        (finer [message] (send this FINER message nil))
        (finest [message] (send this FINEST message nil))
        (entering
          ([class method] (send this FINER "ENTRY" {:class class :method method}))
          ([class method x]
           (let [xs (if (and x (.isArray (clojure.core/class x))) x (object-array [x]))]
             (send this FINER (apply str "ENTRY" (map #(str " {" % "}") (range (count xs)))) {:class class :method method :parameters xs}))))
        (exiting
          ([class method] (send this FINER "RETURN" {:class class :method method}))
          ([class method x] (send this FINER "RETURN {0}" {:class class :method method :parameters (object-array [x])})))
        (throwing [class method thrown] (send this FINER "THROW" {:class class :method method :thrown thrown}))))))

(declare configure!)
(def ^:private started
  "The root logger gets its handlers when the first logger is asked for."
  (delay
    (swap! loggers assoc ""
      (doto (java.util.logging.Logger. "" nil)
        (.setLevel INFO)
        (.addHandler (java.util.logging.ConsoleHandler.)))
      "global" (java.util.logging.Logger. "global" nil))
    (when-let [file (System/getProperty "java.util.logging.config.file")]
      (with-open [in (java.io.FileInputStream. ^String file)] (configure! in)))))

(defn- logger
  ([name] (logger name nil))
  ([name bundle]
   @started
   (null-check name)
   (or (@loggers name)
       (let [made (java.util.logging.Logger. name bundle)]
         (when-let [level (setting (str name ".level"))] (.setLevel made (parse-level (str/trim level))))
         (get (swap! loggers update name #(or % made)) name)))))

(defstatics! "java.util.logging.Logger"
  {"GLOBAL_LOGGER_NAME" "global"
   "getLogger" logger
   "getGlobal" (fn [] (logger "global"))
   "getAnonymousLogger" (fn ([] @started (java.util.logging.Logger. nil nil)) ([bundle] @started (java.util.logging.Logger. nil bundle)))})

;;; LogManager

(defn- reset-loggers! []
  (doseq [[name ^java.util.logging.Logger l] @loggers]
    (doseq [^java.util.logging.Handler h (.getHandlers l)]
      (.removeHandler l h)
      (try (.close h) (catch Exception _)))
    (.setLevel l (when (= name "") INFO))))

(defn- configure! [^java.io.InputStream in]
  (let [properties (doto (java.util.Properties.) (.load in))]
    (reset! configuration (into {} properties))
    (reset-loggers!)
    (when-let [level (setting ".level")] (.setLevel ^java.util.logging.Logger (@loggers "") (parse-level (str/trim level))))
    (doseq [class (remove str/blank? (str/split (or (setting "handlers") "") #"[\s,]+"))]
      (.addHandler ^java.util.logging.Logger (@loggers "") (.newInstance (Class/forName class))))
    (doseq [[name ^java.util.logging.Logger l] @loggers :when (not= name "")]
      (when-let [level (setting (str name ".level"))] (.setLevel l (parse-level (str/trim level)))))))

(defclass! "java.util.logging.LogManager" ["java.lang.Object"]
  (fn []
    (proxy [Object] []
      (getLogger [name] @started (@loggers name))
      (getLoggerNames [] @started (java.util.Collections/enumeration (keys @loggers)))
      (addLogger [^java.util.logging.Logger l]
        @started
        (let [name (null-check (.getName l))]
          (identical? l (get (swap! loggers update name #(or % l)) name))))
      (getProperty [name] @started (@configuration name))
      (reset [] @started (reset-loggers!) nil)
      (readConfiguration
        ([] (if-let [file (System/getProperty "java.util.logging.config.file")]
              (with-open [in (java.io.FileInputStream. ^String file)] @started (configure! in))
              (unsupported "java.util.logging.LogManager.readConfiguration without java.util.logging.config.file")))
        ([in] @started (configure! in) nil)))))
(def ^:private manager (delay (java.util.logging.LogManager.)))
(defstatics! "java.util.logging.LogManager" {"getLogManager" (fn [] @manager)})
