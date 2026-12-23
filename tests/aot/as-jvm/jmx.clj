;; JMX inside of the process: names, beans of three kinds, and what the server answers.
(import '(javax.management Attribute AttributeList DynamicMBean MBeanInfo MBeanAttributeInfo MBeanServer ObjectName))
(import 'java.lang.management.ManagementFactory)
(defmacro t [& fs] `(do ~@(map (fn [f] `(println '~f "=>" (try (pr-str ~f) (catch Throwable e# (str (.getName (class e#)) ": " (ex-message e#)))))) fs)))

(doseq [s ["a:b=1" "a.b:type=X,name=y" "a:z=1,b=2" "*:*" "" "a:b=1,*" "a*:b=?" "a:*,b=1" "a:b=\"x,y\",c=2" "a:b=\"x\\*y\"" "nope" "a:" "a:b" "a:b=" "a:=1" "a:b=1," "a:b=1,b=2" "a:b=1=2" "a:b=\"x"]]
  (println (pr-str s) (try (let [n (ObjectName. s)]
                             [(str n) (.getDomain n) (.getCanonicalName n) (into (sorted-map) (.getKeyPropertyList n)) (.isPattern n) (.isDomainPattern n) (.isPropertyPattern n)
                              (.isPropertyListPattern n) (.isPropertyValuePattern n) (.getKeyPropertyListString n) (.getCanonicalKeyPropertyListString n)])
                           (catch javax.management.MalformedObjectNameException e (str "malformed: " (ex-message e))))))
(def n1 (ObjectName. "a:z=1,b=2"))
(t (= n1 (ObjectName. "a:b=2,z=1")) (= (hash n1) (hash (ObjectName. "a:b=2,z=1"))) (= n1 (ObjectName. "a:b=2")) (.getKeyProperty n1 "z") (.getKeyProperty n1 "no")
   (str (ObjectName. "d" "type" "T")) (ObjectName. "d" "ty*pe" "T") (ObjectName/quote "a\"b*c?d\\e\nf") (ObjectName/unquote (ObjectName/quote "a\"b*c?d\\e\nf")) (ObjectName/unquote "x")
   (mapv (fn [n] (.apply (ObjectName. "a*:type=X?,*") (ObjectName. n))) ["a:type=X1" "ab:type=X1,k=2" "b:type=X1" "a:type=X" "a:k=1"])
   (mapv str (sort (map (fn [n] (ObjectName. n)) ["b:x=1" "a:y=1" "a:type=Z" "a:type=B,q=1"]))))

(definterface CounterMBean (^long getCount []) (^void setCount [^long n]) (^boolean isBig []) (^String describe [^String s]) (^void reset []))
(deftype Counter [^:unsynchronized-mutable ^long n]
  CounterMBean
  (getCount [_] n) (setCount [_ x] (set! n x) nil) (isBig [_] (> n 100)) (describe [_ s] (str s n)) (reset [_] (set! n 0) nil))
(def server (ManagementFactory/getPlatformMBeanServer))
(def nm (ObjectName. "app:type=Counter"))
(def shown (fn [^MBeanInfo i] [(vec (sort (map (juxt #(.getName %) #(.getType %) #(.isReadable %) #(.isWritable %) #(.isIs %)) (.getAttributes i))))
                               (vec (sort (map (fn [o] [(.getName o) (.getReturnType o) (mapv #(.getType %) (.getSignature o))]) (.getOperations i))))]))
(t (str (.registerMBean server (Counter. 5) nm)) (.isRegistered server nm) (.getAttribute server nm "Count")
   (.setAttribute server nm (Attribute. "Count" 500)) (.getAttribute server nm "Count") (.getAttribute server nm "Big") (.getAttribute server nm "Nope")
   (.setAttribute server nm (Attribute. "Big" true))
   (.invoke server nm "describe" (object-array ["n="]) (into-array String ["java.lang.String"])) (.invoke server nm "reset" nil nil) (.getAttribute server nm "Count")
   (mapv (fn [^Attribute a] [(.getName a) (.getValue a)]) (.getAttributes server nm (into-array String ["Count" "Nope" "Big"])))
   (shown (.getMBeanInfo server nm)) (.registerMBean server (Counter. 6) nm) (.registerMBean server (Counter. 6) (ObjectName. "app:*"))
   (map str (.queryNames server (ObjectName. "app:*") nil)) (str (first (.queryMBeans server (ObjectName. "app:*") nil))) (.isInstanceOf server nm "user.CounterMBean")
   (.unregisterMBean server nm) (.isRegistered server nm) (.unregisterMBean server nm) (.getAttribute server nm "Count"))

(def answering (reify DynamicMBean
            (getAttribute [_ a] (if (= a "x") 42 (throw (javax.management.AttributeNotFoundException. a))))
            (getAttributes [_ as] (let [l (AttributeList.)] (doseq [a as] (.add l (Attribute. a 1))) l))
            (setAttribute [_ a] nil) (setAttributes [_ l] l)
            (invoke [_ op args sig] [op (vec args) (vec sig)])
            (getMBeanInfo [_] (MBeanInfo. "Dyn" "test" (into-array [(MBeanAttributeInfo. "x" "long" "an x" true false false)]) nil nil nil))))
(def dyn (ObjectName. "app:type=Dyn"))
(t (do (.registerMBean server answering dyn) nil) (.getAttribute server dyn "x") (.getAttribute server dyn "y") (.invoke server dyn "go" (object-array [1]) (into-array ["long"])) (shown (.getMBeanInfo server dyn))
   (.getDescription (.getMBeanInfo server dyn)) (map str (.getAttributes server dyn (into-array ["p" "q"]))) (.unregisterMBean server dyn))

;; What the process says of itself.
(def memory (ObjectName. "java.lang:type=Memory"))
(let [r (ManagementFactory/getRuntimeMXBean) m (.getHeapMemoryUsage (ManagementFactory/getMemoryMXBean)) os (ManagementFactory/getOperatingSystemMXBean)]
  (t (= (.pid (java.lang.ProcessHandle/current)) (.getPid r)) (.startsWith (.getName r) (str (.getPid r) "@")) (< 0 (.getUptime r) 600000) (< (Math/abs (- (System/currentTimeMillis) (.getUptime r) (.getStartTime r))) 1000)
     (<= 0 (.getUsed m) (.getCommitted m) (.getMax m)) (= (.getAvailableProcessors os) (.availableProcessors (Runtime/getRuntime))) (< 0 (.getSystemLoadAverage os)) (boolean (re-find #"^\d+\." (.getVersion os)))
     (= (.getVersion os) (System/getProperty "os.version"))
     (pos? (.get (.getAttribute server memory "HeapMemoryUsage") "used")) (vec (.keySet (.getCompositeType (.getAttribute server memory "HeapMemoryUsage")))) (.invoke server memory "gc" nil nil)))
