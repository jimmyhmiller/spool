(ns spool.java.bases
  "Classes of Java that others extend: what a proxy or a class of a library inherits from
  them. A method gets the instance first. What the superclass's constructor got is in
  (state x), as these classes have no fields here."
  (:require [spool.java :refer [defclass! defstatics!]])
  (:import (java.nio.file FileVisitResult)
           (java.util NoSuchElementException)
           (java.util.concurrent Callable ExecutionException FutureTask TimeUnit)))

(defn- state [x] (spool.host/proxy-arguments x))
(defn- required [x ^String what] (when (nil? x) (throw (NullPointerException. what))) x)

;; -- java.util --------------------------------------------------------------------------

(defclass! "java.util.EventObject" ["java.lang.Object" "java.io.Serializable"]
  (fn [source] (proxy [java.util.EventObject] [source])))
(spool.host/base-methods! "java.util.EventObject"
  {"<init>" (fn [_ source] (when (nil? source) (throw (IllegalArgumentException. "null source"))))
   "getSource" (fn [e] (first (state e)))
   "source" (fn [e] (first (state e)))
   "toString" (fn [e] (str (.getName (class e)) "[source=" (first (state e)) "]"))})

(defclass! "java.util.Spliterators$AbstractSpliterator" ["java.lang.Object" "java.util.Spliterator"])
(spool.host/base-methods! "java.util.Spliterators$AbstractSpliterator"
  {"<init>" (fn [_ _ _])
   "estimateSize" (fn [s] (first (state s)))
   ;; A size that is known is known of every part.
   "characteristics" (fn [s] (let [c (long (second (state s)))] (if (bit-test c 6) (bit-or c 0x4000) c)))
   "getExactSizeIfKnown" (fn [^java.util.Spliterator s] (if (.hasCharacteristics s 64) (.estimateSize s) -1))
   "hasCharacteristics" (fn [^java.util.Spliterator s c] (= c (bit-and (.characteristics s) (long c))))
   "getComparator" (fn [_] (throw (IllegalStateException.)))
   "forEachRemaining" (fn [^java.util.Spliterator s action]
                        (required action "action is nil")
                        (while (.tryAdvance s action)))
   ;; Without a part to give away it is read by one thread, which is always right.
   "trySplit" (fn [_] nil)})

;; -- java.lang.ClassValue ---------------------------------------------------------------

(defclass! "java.lang.ClassValue" ["java.lang.Object"])
(spool.host/base-methods! "java.lang.ClassValue"
  (let [values (java.util.WeakHashMap.)
        of (fn [this] (locking values (or (.get values this) (let [m (java.util.concurrent.ConcurrentHashMap.)] (.put values this m) m))))]
    {"get" (fn [this c]
             (let [^java.util.concurrent.ConcurrentHashMap known (of this) found (.get known (required c "class is nil"))]
               ;; The first value that is computed stays. It is in a vector, as it can be nil.
               (if found (nth found 0)
                   (let [v [(spool.host/call-implementation this "computeValue" c)]] (nth (or (.putIfAbsent known c v) v) 0)))))
     "remove" (fn [this c] (.remove ^java.util.concurrent.ConcurrentHashMap (of this) (required c "class is nil")) nil)}))

;; -- java.util.concurrent.AbstractExecutorService ---------------------------------------

(defclass! "java.util.concurrent.AbstractExecutorService" ["java.lang.Object" "java.util.concurrent.ExecutorService"])
(defn- task
  (^FutureTask [f] (FutureTask. ^Callable (required f "task is nil")))
  (^FutureTask [^Runnable f value] (required f "task is nil") (FutureTask. ^Callable (fn [] (.run f) value))))
(defn- task-for "What newTaskFor of the executor makes, which a library can replace."
  [e & args] (apply spool.host/call-implementation e "newTaskFor" args))
(defn- start! [^java.util.concurrent.Executor e ^Runnable t] (.execute e t) t)
(defn- wait! [tasks deadline]
  (doseq [^java.util.concurrent.Future t tasks]
    (try (if deadline (.get t (max 0 (- (long deadline) (System/nanoTime))) TimeUnit/NANOSECONDS) (.get t))
         (catch ExecutionException _) (catch java.util.concurrent.CancellationException _)
         (catch java.util.concurrent.TimeoutException _ (run! #(.cancel ^java.util.concurrent.Future % true) tasks))))
  tasks)
(defn- deadline [n ^TimeUnit unit] (+ (System/nanoTime) (.toNanos unit n)))
(defn- invoke-any [e tasks end]
  (when (empty? tasks) (throw (IllegalArgumentException.)))
  (loop [[^java.util.concurrent.Future t & more :as started] (mapv #(start! e (task-for e %)) tasks) failure nil]
    (if (nil? t) (throw failure)
        (let [[done v] (try [true (if end (.get t (max 0 (- (long end) (System/nanoTime))) TimeUnit/NANOSECONDS) (.get t))]
                            (catch ExecutionException x [false x]))]
          (if done (do (run! #(.cancel ^java.util.concurrent.Future % true) more) v)
              (recur more v))))))
(spool.host/base-methods! "java.util.concurrent.AbstractExecutorService"
  {"submit" (fn ([e f] (required f "task is nil") (start! e (if (instance? Callable f) (task-for e f) (task-for e f nil)))) ([e f value] (required f "task is nil") (start! e (task-for e f value))))
   "newTaskFor" (fn ([_ f] (task f)) ([_ f value] (task f value)))
   "invokeAll" (fn ([e tasks] (java.util.ArrayList. ^java.util.Collection (wait! (mapv #(start! e (task-for e %)) tasks) nil)))
                   ([e tasks n unit] (let [end (deadline n unit)] (java.util.ArrayList. ^java.util.Collection (wait! (mapv #(start! e (task-for e %)) tasks) end)))))
   "invokeAny" (fn ([e tasks] (invoke-any e tasks nil)) ([e tasks n unit] (invoke-any e tasks (deadline n unit))))
   "close" (fn [^java.util.concurrent.ExecutorService e]
             (.shutdown e)
             (while (not (.awaitTermination e 1 TimeUnit/DAYS))))})

;; -- java.nio.file.SimpleFileVisitor ----------------------------------------------------

(defclass! "java.nio.file.SimpleFileVisitor" ["java.lang.Object" "java.nio.file.FileVisitor"])
(spool.host/base-methods! "java.nio.file.SimpleFileVisitor"
  {"preVisitDirectory" (fn [_ dir attributes] (required dir "dir is nil") (required attributes "attributes are nil") FileVisitResult/CONTINUE)
   "visitFile" (fn [_ file attributes] (required file "file is nil") (required attributes "attributes are nil") FileVisitResult/CONTINUE)
   "visitFileFailed" (fn [_ file e] (required file "file is nil") (throw e))
   "postVisitDirectory" (fn [_ dir e] (required dir "dir is nil") (if e (throw e) FileVisitResult/CONTINUE))})

;; -- java.text --------------------------------------------------------------------------

(defclass! "java.text.FieldPosition" ["java.lang.Object"]
  (fn ([field] (let [places (atom [0 0])]
                 (proxy [Object] []
                   (getField [] field)
                   (getFieldAttribute [] nil)
                   (getBeginIndex [] (first @places))
                   (getEndIndex [] (second @places))
                   (setBeginIndex [i] (swap! places assoc 0 i) nil)
                   (setEndIndex [i] (swap! places assoc 1 i) nil))))))
(defclass! "java.text.Format" ["java.lang.Object" "java.io.Serializable" "java.lang.Cloneable"])
(spool.host/base-methods! "java.text.Format"
  {;; The method with one argument is final, so that one in a proxy has the other arguments.
   "<init>" (fn [this]
              (when (instance? clojure.lang.IProxy this)
                (when-let [own (get (proxy-mappings this) "format")]
                  (update-proxy this {"format" (fn ([this x] (str (own this x (StringBuffer.) (java.text.FieldPosition. 0))))
                                                   ([this x out position] (own this x out position)))}))))
   "format" (fn [^java.text.Format this x] (str (.format this x (StringBuffer.) (java.text.FieldPosition. 0))))
   "parseObject" (fn [^java.text.Format this s]
                   (let [at (java.text.ParsePosition. 0) x (.parseObject this s at)]
                     (when (zero? (.getIndex at))
                       (throw (java.text.ParseException. "Format.parseObject(String) failed" (.getErrorIndex at))))
                     x))})

;; -- java.security.AccessController ------------------------------------------------------
;; There is no security manager, as in new versions of Java, so everything is allowed.

(defclass! "java.security.PrivilegedAction" ["java.lang.Object"])
(defclass! "java.security.PrivilegedExceptionAction" ["java.lang.Object"])
(defclass! "java.security.PrivilegedActionException" ["java.lang.Exception"]
  (fn [^Exception cause] (proxy [Exception] [nil cause] (getException [] cause))))
(defclass! "java.security.AccessController" ["java.lang.Object"])
(defstatics! "java.security.AccessController"
  {"doPrivileged" (fn [action & _]
                    (if (instance? java.security.PrivilegedExceptionAction action)
                      (try (.run ^java.security.PrivilegedExceptionAction action)
                           (catch RuntimeException e (throw e))
                           (catch Exception e (throw (java.security.PrivilegedActionException. e))))
                      (.run ^java.security.PrivilegedAction action)))
   "getContext" (fn [] nil)
   "checkPermission" (fn [_] nil)})
