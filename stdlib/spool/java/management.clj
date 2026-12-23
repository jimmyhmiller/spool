(ns spool.java.management
  "JMX inside of this process: javax.management's names, beans and the server that keeps
  them, and the beans of the runtime, its memory and the system. Metrics libraries and
  clojure.java.jmx use it. There is no connector, so that no other process can ask, and
  what a bean answers is given as it is, without the open types that Java makes for others."
  (:require [clojure.string :as str]
            [spool.ffi :as ffi]
            [spool.java :refer [defclass! defstatics!]])
  (:import (java.util ArrayList Hashtable)))

(doseq [[name & bases] [["javax.management.JMException" "java.lang.Exception"]
                        ["javax.management.JMRuntimeException" "java.lang.RuntimeException"]
                        ["javax.management.OperationsException" "javax.management.JMException"]
                        ["javax.management.MBeanException" "javax.management.JMException"]
                        ["javax.management.ReflectionException" "javax.management.JMException"]
                        ["javax.management.MBeanRegistrationException" "javax.management.MBeanException"]
                        ["javax.management.MalformedObjectNameException" "javax.management.OperationsException"]
                        ["javax.management.InstanceNotFoundException" "javax.management.OperationsException"]
                        ["javax.management.InstanceAlreadyExistsException" "javax.management.OperationsException"]
                        ["javax.management.NotCompliantMBeanException" "javax.management.OperationsException"]
                        ["javax.management.AttributeNotFoundException" "javax.management.OperationsException"]
                        ["javax.management.InvalidAttributeValueException" "javax.management.OperationsException"]
                        ["javax.management.IntrospectionException" "javax.management.OperationsException"]
                        ["javax.management.RuntimeOperationsException" "javax.management.JMRuntimeException"]
                        ["javax.management.RuntimeMBeanException" "javax.management.JMRuntimeException"]
                        ["javax.management.QueryExp" "java.lang.Object"]
                        ["javax.management.DynamicMBean" "java.lang.Object"]
                        ["javax.management.MBeanRegistration" "java.lang.Object"]
                        ["javax.management.MBeanServerConnection" "java.lang.Object"]
                        ["javax.management.MBeanServer" "javax.management.MBeanServerConnection"]
                        ["javax.management.openmbean.CompositeData" "java.lang.Object"]
                        ["javax.management.openmbean.TabularData" "java.lang.Object"]
                        ["java.lang.management.RuntimeMXBean" "java.lang.management.PlatformManagedObject"]
                        ["java.lang.management.MemoryMXBean" "java.lang.management.PlatformManagedObject"]
                        ["java.lang.management.OperatingSystemMXBean" "java.lang.management.PlatformManagedObject"]]]
  (defclass! name bases))

(defn- required [x ^String what] (when (nil? x) (throw (NullPointerException. what))) x)

;; -- names -----------------------------------------------------------------------------------

(defn- malformed [& text] (throw (javax.management.MalformedObjectNameException. ^String (apply str text))))
(defn- wild? [^String s] (boolean (re-find #"[*?]" s)))

(defn- quoted-end
  "The index after a quoted value that begins at I."
  [^String s i]
  (loop [j (inc (long i))]
    (if (>= j (.length s)) (malformed "Unterminated quoted value")
        (case (.charAt s j)
          \" (inc j)
          \\ (if (and (< (inc j) (.length s)) (str/index-of "\\\"?*n" (str (.charAt s (inc j))))) (recur (+ j 2))
                 (malformed "Invalid escape sequence '\\" (if (< (inc j) (.length s)) (.charAt s (inc j)) "") "' in quoted value"))
          \newline (malformed "Newline in quoted value")
          (recur (inc j))))))

(defn- check-key [^String k]
  (when (= "" k) (malformed "Invalid key (empty)"))
  (when-let [c (re-find #"[*?,:\n]" k)] (malformed "Invalid character '" (if (= c "\n") "\\n" c) "' in key part of property")))
(defn- check-value [^String v]
  (if (str/starts-with? v "\"")
    (when-not (= (.length v) (quoted-end v 0)) (malformed "Invalid value: " v))
    (when-let [c (re-find #"[=:\"\n]" v)] (malformed "Invalid character '" (if (= c "\n") "\\n" c) "' in value part of property"))))
(defn- check-domain [^String d]
  (when-let [c (re-find #"[:\n]" d)] (malformed "Invalid character '" (if (= c "\n") "\\n" c) "' in domain part")))

(defn- parsed
  "The parts of a name: {:domain :pairs [[key value]...] :more?}, where :more? is for a list that ends with *."
  [^String s]
  (let [s (if (= "" s) "*:*" s) n (.length s) colon (.indexOf s ":")]
    (when (or (neg? colon) (= (inc colon) n)) (malformed "Key properties cannot be empty"))
    (check-domain (subs s 0 colon))
    (loop [i (inc colon) pairs [] more? false]
      (if (and (= \* (.charAt s i)) (or (= (inc i) n) (= \, (.charAt s (inc i)))))
        (cond more? (malformed "Cannot have several '*' characters in pattern property list")
              (= (inc i) n) {:domain (subs s 0 colon) :pairs pairs :more? true}
              (= (+ i 2) n) (malformed "Invalid ending comma")
              :else (recur (+ i 2) pairs true))
        (let [equals (.indexOf s "=" i)
              _ (when (neg? equals) (malformed "Unterminated key property part"))
              k (subs s i equals) from (inc equals)
              _ (check-key k)
              to (if (and (< from n) (= \" (.charAt s from))) (quoted-end s from)
                     (let [comma (.indexOf s "," from)] (if (neg? comma) n comma)))
              v (subs s from to)]
          (check-value v)
          (when (some #(= k (first %)) pairs) (malformed "key `" k "' already defined"))
          (cond (= to n) {:domain (subs s 0 colon) :pairs (conj pairs [k v]) :more? more?}
                (not= \, (.charAt s to)) (malformed "Invalid character '" (.charAt s to) "' in value part of property")
                (= (inc to) n) (malformed "Invalid ending comma")
                :else (recur (inc to) (conj pairs [k v]) more?)))))))

(defn- listed [pairs more?] (str/join "," (concat (map (fn [[k v]] (str k "=" v)) pairs) (when more? ["*"]))))
(defn- like?
  "Whether a text is one for a pattern with * and ?."
  [^String pattern s]
  (boolean (re-matches (re-pattern (str "(?s)" (str/join (map #(case % \* ".*" \? "." (java.util.regex.Pattern/quote (str %))) pattern)))) s)))

(definterface Name (parts []) (^String getCanonicalName []))
(defn- object-name [{:keys [domain pairs more?] :as parts}]
  (let [properties (into {} pairs)
        property (fn [k] (get properties (required k "Property key cannot be null")))
        canonical-list (listed (sort-by first pairs) false)
        canonical (str domain ":" (listed (sort-by first pairs) more?))
        shown (str domain ":" (listed pairs more?))
        wild-value? (fn [v] (wild? (if (str/starts-with? v "\"") (str/replace v #"\\." "") v)))
        list-pattern? (boolean more?) value-pattern? (boolean (some (comp wild-value? second) pairs))]
    (proxy [Name Comparable] []
      (parts [] parts)
      (getDomain [] domain)
      (getKeyProperty [k] (property k))
      (getKeyPropertyList [] (Hashtable. ^java.util.Map properties))
      (getKeyPropertyListString [] (listed pairs false))
      (getCanonicalKeyPropertyListString [] canonical-list)
      (getCanonicalName [] canonical)
      (isPattern [] (or (wild? domain) list-pattern? value-pattern?))
      (isDomainPattern [] (wild? domain))
      (isPropertyPattern [] (or list-pattern? value-pattern?))
      (isPropertyListPattern [] list-pattern?)
      (isPropertyValuePattern
        ([] value-pattern?)
        ([k] (if-let [v (property k)] (wild-value? v)
                 (throw (IllegalArgumentException. (str "key property '" k "' not found"))))))
      (apply [other]
        (required other "ObjectName")
        (let [{other-domain :domain other-pairs :pairs} (.parts ^Name other) theirs (into {} other-pairs)]
          (and (not (.isPattern ^javax.management.ObjectName other))
               (like? domain other-domain)
               (or list-pattern? (= (count theirs) (count properties)))
               (every? (fn [[k v]] (when-let [w (theirs k)] (if (wild-value? v) (like? v w) (= v w)))) properties))))
      (setMBeanServer [_] nil)
      (compareTo [other]
        (let [type-of #(or (get (into {} (:pairs (.parts ^Name %))) "type") "")
              by [(compare domain (:domain (.parts ^Name other))) (compare (type-of this) (type-of other))
                  (compare canonical (.getCanonicalName ^Name other))]]
          (int (or (first (remove zero? by)) 0))))
      (equals [other] (and (instance? javax.management.ObjectName other) (= canonical (.getCanonicalName ^Name other))))
      (hashCode [] (.hashCode canonical))
      (toString [] shown))))

(defn- with-pairs [domain pairs]
  (check-domain (required domain "Domain part cannot be null"))
  (when (empty? pairs) (malformed "Key properties cannot be empty"))
  (doseq [[k v] pairs]
    (when-let [c (re-find #"[*?,:=\n]" (required k "Invalid key (null)"))] (malformed "Invalid character in key: `" c "'"))
    (check-key k) (check-value (required v "Invalid value (null)")))
  (object-name {:domain domain :pairs (mapv (fn [[k v]] [k v]) pairs)}))
(defclass! "javax.management.ObjectName" ["javax.management.QueryExp" "java.lang.Comparable"]
  (fn ([text] (object-name (parsed (required text "name cannot be null"))))
      ([domain table] (with-pairs domain table))
      ([domain k v] (with-pairs domain [[k v]]))))

(defn- quoted [^String s]
  (str \" (str/escape (required s "s") {\newline "\\n" \\ "\\\\" \" "\\\"" \* "\\*" \? "\\?"}) \"))
(defn- unquoted [^String q]
  (let [fail (fn [text] (throw (IllegalArgumentException. ^String text)))]
    (when-not (and (< 1 (.length q)) (str/starts-with? q "\"") (str/ends-with? q "\"")) (fail "Argument not quoted"))
    (str/replace (subs q 1 (dec (.length q))) #"(?s)\\(.?)|\""
                 (fn [[all c]] (cond (= all "\"") (fail "Bad character in quoted string: \"") (= c "n") "\n" (#{"\\" "\"" "*" "?"} c) c
                                     :else (fail (str "Bad character '" c "' after backslash")))))))
(def ^:private name-of
  (fn ([x] (if (instance? javax.management.ObjectName x) x (javax.management.ObjectName. x)))
      ([domain table] (javax.management.ObjectName. domain table)) ([domain k v] (javax.management.ObjectName. domain k v))))
(defstatics! "javax.management.ObjectName" {"quote" quoted "unquote" unquoted "getInstance" name-of "WILDCARD" (javax.management.ObjectName. "*:*")})

;; -- what a bean has ----------------------------------------------------------------------------------------

(defclass! "javax.management.Attribute" ["java.lang.Object"]
  (fn [name value]
    (when (nil? name) (throw (javax.management.RuntimeOperationsException. "Attribute name cannot be null ")))
    (proxy [Object] [] (getName [] name) (getValue [] value) (toString [] (str name " = " value))
      (equals [o] (and (instance? javax.management.Attribute o)
                       (= [name value] [(.getName ^javax.management.Attribute o) (.getValue ^javax.management.Attribute o)])))
      (hashCode [] (int (bit-xor (hash name) (hash value)))))))
(defclass! "javax.management.AttributeList" ["java.util.ArrayList"]
  (fn ([] (proxy [ArrayList] [] (asList [] this)))
      ([xs] (if (integer? xs) (proxy [ArrayList] [(int xs)] (asList [] this)) (proxy [ArrayList] [^java.util.Collection xs] (asList [] this))))))

(defn- feature
  "The methods that all of the descriptions have."
  [made name description] (update-proxy made {"getName" (fn [_] name) "getDescription" (fn [_] description)}))
(doseq [kind ["Feature" "Parameter" "Attribute" "Operation" "Constructor" "Notification"]]
  (defclass! (str "javax.management.MBean" kind "Info") [(if (= kind "Feature") "java.lang.Object" "javax.management.MBeanFeatureInfo")]))
(defclass! "javax.management.MBeanFeatureInfo" ["java.lang.Object"] (fn [name description] (feature (proxy [Object] []) name description)))
(defclass! "javax.management.MBeanParameterInfo" ["javax.management.MBeanFeatureInfo"]
  (fn [name type description] (feature (proxy [Object] [] (getType [] type)) name description)))
(defclass! "javax.management.MBeanAttributeInfo" ["javax.management.MBeanFeatureInfo"]
  (fn [name type description readable? writable? is?]
    (feature (proxy [Object] [] (getType [] type) (isReadable [] readable?) (isWritable [] writable?) (isIs [] is?)) name description)))
(defclass! "javax.management.MBeanOperationInfo" ["javax.management.MBeanFeatureInfo"]
  (fn [name description signature type impact]
    (feature (proxy [Object] [] (getSignature [] (or signature (into-array javax.management.MBeanParameterInfo []))) (getReturnType [] type) (getImpact [] (int impact))) name description)))
(defstatics! "javax.management.MBeanOperationInfo" {"INFO" 0 "ACTION" 1 "ACTION_INFO" 2 "UNKNOWN" 3})
(defclass! "javax.management.MBeanInfo" ["java.lang.Object"]
  (fn [class-name description attributes constructors operations notifications]
    (proxy [Object] []
      (getClassName [] class-name) (getDescription [] description)
      (getAttributes [] (or attributes (into-array javax.management.MBeanAttributeInfo [])))
      (getConstructors [] (or constructors (into-array javax.management.MBeanConstructorInfo [])))
      (getOperations [] (or operations (into-array javax.management.MBeanOperationInfo [])))
      (getNotifications [] (or notifications (into-array javax.management.MBeanNotificationInfo []))))))

(defn- interface-of
  "The interface that says what a bean has: ThingMBean for a class Thing, or one whose name ends with MXBean."
  [^Class c]
  (or (some (fn [^Class above]
              (let [all (cons above (supers above)) wanted (str (.getName above) "MBean")]
                (some (fn [^Class i] (when (and (.isInterface i) (= wanted (.getName i))) i)) all)))
            (take-while some? (iterate #(.getSuperclass ^Class %) c)))
      (some (fn [^Class i] (when (and (.isInterface i) (str/ends-with? (.getName i) "MXBean")) i)) (supers c))))

(defn- described
  "The members of an MBean interface: {:attributes {name {:get method :set method :type class :is?}} :operations [...]}."
  [^Class i]
  (reduce (fn [found ^java.lang.reflect.Method m]
            (let [n (.getName m) types (vec (.getParameterTypes m)) type (.getReturnType m) void? (= Void/TYPE type)
                  [_ prefix attribute] (re-matches #"(?s)(get|is|set)(.+)" n)]
              (cond (and (= prefix "get") (empty? types) (not void?)) (update-in found [:attributes attribute] merge {:get n :type type})
                    (and (= prefix "is") (empty? types) (= Boolean/TYPE type)) (update-in found [:attributes attribute] merge {:get n :type type :is? true})
                    (and (= prefix "set") (= 1 (count types)) void?) (update-in found [:attributes attribute] #(merge {:type (types 0)} % {:set n}))
                    :else (update found :operations (fnil conj []) {:name n :types types :type type}))))
          {} (sort-by str (.getMethods i))))

(defn- unsupported [what] (throw (UnsupportedOperationException. (str "Spool's MBeanServer has no " what))))
(defn- call [bean n args]
  (try (clojure.lang.Reflector/invokeInstanceMethod bean n (to-array args))
       (catch RuntimeException e (throw (javax.management.RuntimeMBeanException. (str e) e)))
       (catch Exception e (throw (javax.management.MBeanException. (str e) e)))))

(defn- standard
  "A bean of an ordinary class as functions."
  [bean ^Class i]
  (let [{:keys [attributes operations]} (described i)
        find-attribute (fn [n k] (or (get-in attributes [n k])
                                     (throw (javax.management.AttributeNotFoundException.
                                              (str (cond (not (attributes n)) "No such attribute: " (= k :get) "No getter for attribute: " :else "Read-only attribute: ") n)))))]
    {:get (fn [n] (call bean (find-attribute n :get) []))
     :set (fn [^javax.management.Attribute a] (call bean (find-attribute (.getName a) :set) [(.getValue a)]) nil)
     :invoke (fn [n args signature]
               (let [types (mapv str signature)]
                 (when-not (some #(and (= n (:name %)) (= types (mapv (fn [^Class c] (.getName c)) (:types %)))) operations)
                   (throw (javax.management.ReflectionException. (str "java.lang.NoSuchMethodException: " (when-not (some #(= n (:name %)) operations) "No operation ") n "(" (str/join ", " types) ")")
                                                                 (NoSuchMethodException. (str n "(" (str/join ", " types) ")")))))
                 (call bean n args)))
     :info (fn []
             (javax.management.MBeanInfo. (.getName (class bean)) "Information on the management interface of the MBean"
               (into-array javax.management.MBeanAttributeInfo
                 (for [[n {:keys [^Class type is?] :as a}] (sort attributes)]
                   (javax.management.MBeanAttributeInfo. n (.getName type) "Attribute exposed for management" (some? (:get a)) (some? (:set a)) (boolean is?))))
               nil
               (into-array javax.management.MBeanOperationInfo
                 (for [{:keys [name types ^Class type]} operations]
                   (javax.management.MBeanOperationInfo. name "Operation exposed for management"
                     (into-array javax.management.MBeanParameterInfo
                       (map-indexed (fn [i ^Class t] (javax.management.MBeanParameterInfo. (str "p" (inc i)) (.getName t) "")) types))
                     (.getName type) 3)))
               nil))}))
(defn- dynamic [^javax.management.DynamicMBean bean]
  {:get (fn [n] (.getAttribute bean n)) :set (fn [a] (.setAttribute bean a)) :info (fn [] (.getMBeanInfo bean))
   :gets (fn [names] (.getAttributes bean names)) :sets (fn [all] (.setAttributes bean all))
   :invoke (fn [n args signature] (.invoke bean n args signature))})

;; -- the server ---------------------------------------------------------------------------------------------

(definterface Instance (^String getClassName []))
(defclass! "javax.management.ObjectInstance" ["java.lang.Object"]
  (fn [object-name class-name]
    (let [n (if (string? object-name) (javax.management.ObjectName. object-name) object-name)]
      (proxy [Instance] []
        (getObjectName [] n) (getClassName [] class-name) (toString [] (str class-name "[" n "]")) (hashCode [] (.hashCode ^Object n))
        (equals [o] (and (instance? javax.management.ObjectInstance o)
                         (= [n class-name] [(.getObjectName ^javax.management.ObjectInstance o) (.getClassName ^Instance o)])))))))

(defn- server
  "A server whose first beans are ENTRIES, a map from names."
  [default-domain entries]
  (let [beans (atom entries)
        found (fn [n] (or (get @beans (required n "Object name cannot be null")) (throw (javax.management.InstanceNotFoundException. (str n)))))
        full (fn [^javax.management.ObjectName n]
               (if (= "" (.getDomain n)) (javax.management.ObjectName. (str default-domain n)) n))
        matching (fn [^javax.management.ObjectName pattern query]
                   (when query (unsupported "queries with a QueryExp"))
                   (filter (fn [[n _]] (or (nil? pattern) (= pattern n) (.apply ^javax.management.ObjectName (full pattern) n))) @beans))
        instance (fn [[n bean]] (javax.management.ObjectInstance. n (:class bean)))]
    (proxy [Object] []
      (registerMBean [bean n]
        (when (nil? bean) (throw (javax.management.RuntimeOperationsException. "Object cannot be null")))
        (let [c (class bean) dynamic? (instance? javax.management.DynamicMBean bean) i (when-not dynamic? (interface-of c))
              _ (when-not (or dynamic? i)
                  (throw (javax.management.NotCompliantMBeanException.
                           (str "MBean class " (.getName c) " does not implement DynamicMBean, and neither follows the Standard MBean conventions ("
                                "javax.management.NotCompliantMBeanException: Class " (.getName c) " is not a JMX compliant Standard MBean) nor the MXBean conventions"))))
              ^javax.management.MBeanRegistration own (when (instance? javax.management.MBeanRegistration bean) bean)
              n (if own (.preRegister own this n) n)
              ^javax.management.ObjectName n (full (required n "No object name specified"))
              _ (when (.isPattern n) (throw (javax.management.RuntimeOperationsException. "")))
              entry (assoc (if dynamic? (dynamic bean) (standard bean i)) :bean bean :class (.getName c))
              [old _] (swap-vals! beans (fn [all] (if (contains? all n) all (assoc all n entry))))
              fresh? (not (contains? old n))]
          (when own (.postRegister own fresh?))
          (when-not fresh? (throw (javax.management.InstanceAlreadyExistsException. (str n))))
          (instance [n entry])))
      (unregisterMBean [n]
        (let [{:keys [bean]} (found n) ^javax.management.MBeanRegistration own (when (instance? javax.management.MBeanRegistration bean) bean)]
          (when own (.preDeregister own))
          (swap! beans dissoc n)
          (when own (.postDeregister own))
          nil))
      (isRegistered [n] (contains? @beans (required n "Object name cannot be null")))
      (getMBeanCount [] (int (count @beans)))
      (getDefaultDomain [] default-domain)
      (getDomains [] (into-array String (distinct (map #(.getDomain ^javax.management.ObjectName %) (keys @beans)))))
      (queryNames [pattern query] (java.util.HashSet. ^java.util.Collection (mapv first (matching pattern query))))
      (queryMBeans [pattern query] (java.util.HashSet. ^java.util.Collection (mapv instance (matching pattern query))))
      (getObjectInstance [n] (instance [n (found n)]))
      (getMBeanInfo [n] ((:info (found n))))
      (isInstanceOf [n class-name] (let [{:keys [bean]} (found n)] (boolean (some #(= class-name (.getName ^Class %)) (cons (class bean) (supers (class bean)))))))
      (getAttribute [n attribute] ((:get (found n)) (required attribute "Attribute name cannot be null")))
      (getAttributes [n names]
        (let [{:keys [get gets]} (found n) out (javax.management.AttributeList.)]
          (if gets (gets names)
              ;; An attribute that cannot be read is left out, as the interface says.
              (do (doseq [k names] (try (.add ^ArrayList out (javax.management.Attribute. k (get k))) (catch javax.management.JMException _) (catch javax.management.JMRuntimeException _))) out))))
      (setAttribute [n attribute] ((:set (found n)) (required attribute "Attribute cannot be null")) nil)
      (setAttributes [n attributes]
        (let [{:keys [set sets]} (found n) out (javax.management.AttributeList.)]
          (if sets (sets attributes)
              (do (doseq [a attributes] (try (set a) (.add ^ArrayList out a) (catch javax.management.JMException _) (catch javax.management.JMRuntimeException _))) out))))
      (invoke [n operation args signature] ((:invoke (found n)) (required operation "Operation name cannot be null") args signature))
      (addNotificationListener [_ _ _ _] (unsupported "notifications"))
      (removeNotificationListener ([_ _] (unsupported "notifications")) ([_ _ _ _] (unsupported "notifications"))))))
(defclass! "spool.management.Server" ["javax.management.MBeanServer"] server)

;; -- the beans of the process ---------------------------------------------------------------------------------

(defclass! "java.lang.management.MemoryUsage" ["java.lang.Object"]
  (fn [init used committed most]
    (let [text (fn [n] (str n "(" (bit-shift-right (long n) 10) "K) "))]
      (proxy [Object] []
        (getInit [] init) (getUsed [] used) (getCommitted [] committed) (getMax [] most)
        (toString [] (str "init = " (text init) "used = " (text used) "committed = " (text committed) "max = " (str/trimr (text most))))))))
(defn- composite
  "An object with named values, as Java shows the usage of memory to those who ask the server."
  [type-name items]
  (let [item (fn [k] (if (contains? items k) (items k) (throw (IllegalArgumentException. (str "Argument value " k " : no such item")))))
        type (proxy [Object] [] (keySet [] (java.util.TreeSet. ^java.util.Collection (keys items))) (containsKey [k] (contains? items k)) (getTypeName [] type-name)
               (toString [] type-name))]
    (proxy [Object] [] (get [k] (item k)) (getAll [ks] (object-array (map item ks))) (containsKey [k] (contains? items k)) (values [] (vals items))
      (getCompositeType [] type) (toString [] (str type-name items)))))
(defclass! "spool.management.Composite" ["javax.management.openmbean.CompositeData"] composite)

(defn- heap-usage []
  (let [r (Runtime/getRuntime) total (.totalMemory r)] (java.lang.management.MemoryUsage. 0 (- total (.freeMemory r)) total (.maxMemory r))))
(ffi/defcfn ^:private c-getloadavg "getloadavg" [:pointer :int] :int)
(defn- system-load []
  (ffi/with-alloc [p 24] (if (= 1 (c-getloadavg p 1)) (ffi/read p :double) -1.0)))

(defn- property [k] (System/getProperty k))
(def ^:private runtime-methods
  (let [start (delay (spool.host/started-millis))]
    {"getName" (fn [_] (str (.pid (ProcessHandle/current)) "@" (.getHostName (java.net.InetAddress/getLocalHost)))) "getPid" (fn [_] (.pid (ProcessHandle/current)))
     "getStartTime" (fn [_] @start) "getUptime" (fn [_] (max 0 (- (System/currentTimeMillis) @start)))
     "getVmName" (fn [_] (property "java.vm.name")) "getVmVendor" (fn [_] (property "java.vm.vendor")) "getVmVersion" (fn [_] (property "java.vm.version"))
     "getSpecName" (fn [_] "Java Virtual Machine Specification") "getSpecVersion" (fn [_] (property "java.vm.specification.version"))
     "getClassPath" (fn [_] (property "java.class.path")) "getInputArguments" (fn [_] (ArrayList.))
     "getSystemProperties" (fn [_] (java.util.HashMap. (into {} (System/getProperties))))}))
(def ^:private memory-methods
  {"getHeapMemoryUsage" (fn [_] (heap-usage)) "getNonHeapMemoryUsage" (fn [_] (throw (UnsupportedOperationException. "Spool does not count memory outside of the heap")))
   "gc" (fn [_] (System/gc) nil)})
(def ^:private system-methods
  {"getName" (fn [_] (property "os.name")) "getArch" (fn [_] (property "os.arch")) "getVersion" (fn [_] (property "os.version"))
   "getAvailableProcessors" (fn [_] (int (.availableProcessors (Runtime/getRuntime)))) "getSystemLoadAverage" (fn [_] (system-load))})

(defn- open-value [x]
  (if (instance? java.lang.management.MemoryUsage x)
    (let [^java.lang.management.MemoryUsage m x]
      (spool.management.Composite. "java.lang.management.MemoryUsage" {"init" (.getInit m) "used" (.getUsed m) "committed" (.getCommitted m) "max" (.getMax m)}))
    x))
(defn- platform-entry
  "A bean of the process for the server, whose attributes are its getters."
  [bean methods]
  (let [attributes (into (sorted-map) (keep (fn [[n f]] (when-let [[_ a] (re-matches #"get(.+)" n)] [a f])) methods))
        operations (remove #(str/starts-with? % "get") (keys methods))]
    {:bean bean :class (.getName (class bean))
     :get (fn [n] (open-value ((or (attributes n) (throw (javax.management.AttributeNotFoundException. (str "No such attribute: " n)))) bean)))
     :set (fn [^javax.management.Attribute a] (throw (javax.management.AttributeNotFoundException. (str (if (attributes (.getName a)) "Read-only attribute: " "No such attribute: ") (.getName a)))))
     :invoke (fn [n _ _] (if (some #{n} operations) ((methods n) bean) (throw (javax.management.ReflectionException. (str "No operation " n)))))
     :info (fn [] (javax.management.MBeanInfo. (.getName (class bean)) "Information on the management interface of the MBean"
                    (into-array javax.management.MBeanAttributeInfo (map (fn [n] (javax.management.MBeanAttributeInfo. n "java.lang.Object" n true false false)) (keys attributes)))
                    nil
                    (into-array javax.management.MBeanOperationInfo (map (fn [n] (javax.management.MBeanOperationInfo. n n nil "void" 3)) operations)) nil))}))
(defn- platform-bean [class-name interface object-name methods]
  (defclass! class-name [interface]
    (fn [] (update-proxy (proxy [Object] []) (assoc methods "getObjectName" (fn [_] (javax.management.ObjectName. object-name))))))
  (delay (clojure.lang.Reflector/invokeConstructor (Class/forName class-name) (object-array 0))))
(def ^:private runtime-bean (platform-bean "spool.management.RuntimeImpl" "java.lang.management.RuntimeMXBean" "java.lang:type=Runtime" runtime-methods))
(def ^:private memory-bean (platform-bean "spool.management.MemoryImpl" "java.lang.management.MemoryMXBean" "java.lang:type=Memory" memory-methods))
(def ^:private system-bean (platform-bean "spool.management.OperatingSystemImpl" "java.lang.management.OperatingSystemMXBean" "java.lang:type=OperatingSystem" system-methods))

(def ^:private platform-server
  (delay
    (spool.management.Server. "DefaultDomain"
      (into {} (for [[bean methods] [[@runtime-bean runtime-methods] [@memory-bean memory-methods] [@system-bean system-methods]]]
                 [(clojure.lang.Reflector/invokeInstanceMethod bean "getObjectName" (object-array 0)) (platform-entry bean methods)])))))
(spool.host/supplement! "java.lang.management.ManagementFactory"
  {"getPlatformMBeanServer" (fn [] @platform-server) "getRuntimeMXBean" (fn [] @runtime-bean)
   "getMemoryMXBean" (fn [] @memory-bean) "getOperatingSystemMXBean" (fn [] @system-bean)}
  {})
(defclass! "javax.management.MBeanServerFactory" ["java.lang.Object"])
(let [make (fn ([] (spool.management.Server. "DefaultDomain" {})) ([domain] (spool.management.Server. domain {})))]
  (defstatics! "javax.management.MBeanServerFactory" {"createMBeanServer" make "newMBeanServer" make}))

;; -- other processes ------------------------------------------------------------------------------------------

(defclass! "javax.management.remote.JMXServiceURL" ["java.lang.Object"] (fn [text] (proxy [Object] [] (toString [] text))))
(defclass! "javax.management.remote.JMXConnector" ["java.io.Closeable"])
(defclass! "javax.management.remote.JMXConnectorFactory" ["java.lang.Object"])
(let [no (fn [& _] (throw (UnsupportedOperationException. "JMX speaks with other processes through RMI, which Spool does not have")))]
  (defstatics! "javax.management.remote.JMXConnectorFactory" {"connect" no "newJMXConnector" no}))
