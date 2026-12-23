(ns spool.more.util
  "What the runtime's own classes of java.util and java.util.concurrent lack.
  src/rt/supplements.coil lists these members."
  (:import (java.util ArrayList Collections List ListIterator NavigableMap Random TreeMap TreeSet WeakHashMap)
           (java.util.concurrent Callable CompletableFuture ConcurrentHashMap TimeUnit)
           (java.util.function BiConsumer BiFunction Consumer DoubleBinaryOperator DoubleSupplier Function IntBinaryOperator
                               IntSupplier LongBinaryOperator LongSupplier ToDoubleBiFunction ToDoubleFunction ToIntBiFunction
                               ToIntFunction ToLongBiFunction ToLongFunction)
           (java.util.stream DoubleStream IntStream LongStream)))

(defn- required [x] (when (nil? x) (throw (NullPointerException.))) x)

;;; Collections

(defn- swap [^List l i j] (.set l (int i) (.set l (int j) (.get l (int i)))) nil)
(defn- shuffle!
  ([l] (shuffle! l (Random.)))
  ([^List l ^Random random]
   (doseq [i (range (.size l) 1 -1)] (swap l (dec i) (.nextInt random (int i))))))
(defn- fill! [^List l x] (dotimes [i (.size l)] (.set l i x)))
(defn- copy! [^List to ^List from]
  (when (> (.size from) (.size to)) (throw (IndexOutOfBoundsException. "Source does not fit in dest")))
  (dotimes [i (.size from)] (.set to i (.get from i))))
(defn- rotate! [^List l distance]
  (let [n (.size l)]
    (when (pos? n)
      (let [by (mod distance n) all (vec l)]
        (when (pos? by) (dotimes [i n] (.set l (int (mod (+ i by) n)) (nth all i))))))))
(defn- replace-all! [^List l old new]
  (reduce (fn [found i] (if (= old (.get l (int i))) (do (.set l (int i) new) true) found)) false (range (.size l))))
(defn- sub-list-index [indexes ^List l ^List target]
  (let [all (vec l) wanted (vec target) n (count wanted)]
    (or (first (filter #(= wanted (subvec all % (+ % n))) (indexes (range 0 (inc (- (count all) n)))))) -1)))
(defn- add-all! [^java.util.Collection to items] (reduce (fn [changed x] (or (.add to x) changed)) false (required items)))
(defn- disjoint? [^java.util.Collection a ^java.util.Collection b] (not-any? #(.contains b %) (required a)))

(spool.host/supplement! "java.util.Collections"
  {"addAll" add-all! "shuffle" shuffle! "swap" swap "fill" fill! "copy" copy! "rotate" rotate! "replaceAll" replace-all!
   "disjoint" disjoint? "indexOfSubList" (partial sub-list-index identity) "lastIndexOfSubList" (partial sub-list-index reverse)
   "emptySortedMap" #(Collections/unmodifiableSortedMap (TreeMap.)) "emptySortedSet" #(Collections/unmodifiableSortedSet (TreeSet.))
   "emptyNavigableMap" #(Collections/unmodifiableNavigableMap (TreeMap.)) "emptyNavigableSet" #(Collections/unmodifiableNavigableSet (TreeSet.))
   "emptyListIterator" #(.listIterator ^List (Collections/emptyList))}
  {})

;;; The streams of java.util.Random

(defn- bounds! [low high]
  (when-not (< low high) (throw (IllegalArgumentException. "bound must be greater than origin"))))
(defn- size! [n] (when (neg? n) (throw (IllegalArgumentException. "size must be non-negative"))) n)
(defn- next-int ^long [^Random r low high]
  (let [n (- high low) k (.nextInt r)]
    (cond (> n Integer/MAX_VALUE) (loop [k k] (if (and (<= low k) (< k high)) k (recur (.nextInt r))))
          (zero? (bit-and n (dec n))) (+ low (bit-and k (dec n)))
          :else (loop [u (unsigned-bit-shift-right (bit-and k 0xffffffff) 1)]
                  (let [v (rem u n)]
                    (if (> (- (+ u (dec n)) v) Integer/MAX_VALUE)
                      (recur (unsigned-bit-shift-right (bit-and (.nextInt r) 0xffffffff) 1))
                      (+ low v)))))))
(defn- next-long ^long [^Random r low high]
  (let [n (- (bigint high) low) k (.nextLong r)]
    (cond (> n Long/MAX_VALUE) (loop [k k] (if (and (<= low k) (< k high)) k (recur (.nextLong r))))
          (zero? (bit-and (long n) (dec (long n)))) (+ low (bit-and k (dec (long n))))
          :else (let [n (long n)]
                  (loop [u (unsigned-bit-shift-right k 1)]
                    (let [v (rem u n)]
                      (if (neg? (unchecked-subtract (unchecked-add u (dec n)) v))
                        (recur (unsigned-bit-shift-right (.nextLong r) 1))
                        (+ low v))))))))
(defn- next-double ^double [^Random r low high]
  (let [x (+ low (* (.nextDouble r) (- high low)))] (if (>= x high) (Math/nextDown (double high)) x)))
(defn- ints*
  ([^Random r] (IntStream/generate (reify IntSupplier (getAsInt [_] (.nextInt r)))))
  ([r n] (.limit ^IntStream (ints* r) (size! n)))
  ([r low high] (bounds! low high) (IntStream/generate (reify IntSupplier (getAsInt [_] (int (next-int r low high))))))
  ([r n low high] (size! n) (.limit ^IntStream (ints* r low high) n)))
(defn- longs*
  ([^Random r] (LongStream/generate (reify LongSupplier (getAsLong [_] (.nextLong r)))))
  ([r n] (.limit ^LongStream (longs* r) (size! n)))
  ([r low high] (bounds! low high) (LongStream/generate (reify LongSupplier (getAsLong [_] (next-long r low high)))))
  ([r n low high] (size! n) (.limit ^LongStream (longs* r low high) n)))
(defn- doubles*
  ([^Random r] (DoubleStream/generate (reify DoubleSupplier (getAsDouble [_] (.nextDouble r)))))
  ([r n] (.limit ^DoubleStream (doubles* r) (size! n)))
  ([r low high] (bounds! low high) (DoubleStream/generate (reify DoubleSupplier (getAsDouble [_] (next-double r low high)))))
  ([r n low high] (size! n) (.limit ^DoubleStream (doubles* r low high) n)))
(spool.host/supplement! "java.util.Random" {} {"ints" ints* "longs" longs* "doubles" doubles*})

;;; Small ones

(spool.host/supplement! "java.util.Objects"
  {"toIdentityString" (fn [x] (str (.getName (class (required x))) "@" (Integer/toHexString (System/identityHashCode x))))} {})
(spool.host/supplement! "java.util.WeakHashMap"
  {"newWeakHashMap" (fn [n]
                      (when (neg? n) (throw (IllegalArgumentException. (str "Negative number of mappings: " n))))
                      (WeakHashMap.))}
  {})
(spool.host/supplement! "java.util.Properties" {}
  {"list" (fn [^java.util.Properties p out]
            (binding [*out* (if (instance? java.io.OutputStream out) (java.io.OutputStreamWriter. ^java.io.OutputStream out) out)]
              (println "-- listing properties --")
              (doseq [k (.stringPropertyNames p)
                      :let [v (.getProperty p k)]]
                (println (str k "=" (if (> (count v) 40) (str (subs v 0 37) "...") v))))
              (flush)))})

(def ^:private units
  (zipmap [TimeUnit/NANOSECONDS TimeUnit/MICROSECONDS TimeUnit/MILLISECONDS TimeUnit/SECONDS TimeUnit/MINUTES TimeUnit/HOURS TimeUnit/DAYS]
          [java.time.temporal.ChronoUnit/NANOS java.time.temporal.ChronoUnit/MICROS java.time.temporal.ChronoUnit/MILLIS
           java.time.temporal.ChronoUnit/SECONDS java.time.temporal.ChronoUnit/MINUTES java.time.temporal.ChronoUnit/HOURS
           java.time.temporal.ChronoUnit/DAYS]))
(def ^:private nanos (zipmap (keys units) [1 1000 1000000 1000000000 60000000000 3600000000000 86400000000000]))
(spool.host/supplement! "java.util.concurrent.TimeUnit"
  {"of" (fn [unit]
          (or (some (fn [[k v]] (when (= v (required unit)) k)) units)
              (throw (IllegalArgumentException. (str "No TimeUnit equivalent for " unit)))))}
  {"toChronoUnit" units
   "convert" (fn [unit ^java.time.Duration d]
               (-> (quot (+' (*' (.getSeconds d) 1000000000) (.getNano d)) (nanos unit)) (max Long/MIN_VALUE) (min Long/MAX_VALUE) long))})

(spool.host/supplement! "java.util.concurrent.Executors"
  {"callable" (fn ([task] (required task) (reify Callable (call [_] (.run ^Runnable task) nil)))
                  ([task result] (required task) (reify Callable (call [_] (.run ^Runnable task) result))))
   "unconfigurableExecutorService" required "unconfigurableScheduledExecutorService" required}
  {})
(spool.host/supplement! "java.util.concurrent.CompletableFuture"
  {"completedStage" #(CompletableFuture/completedFuture %) "failedStage" #(CompletableFuture/failedFuture %)}
  ;; Only the type hides the other methods.
  {"minimalCompletionStage" #(.copy ^CompletableFuture %)})

;;; The bulk operations of ConcurrentHashMap. They may use several threads,
;;; and one is always allowed.

(defn- pairs [^ConcurrentHashMap m] (.entrySet m))
(defn- parts [what] (case what :key key :value val :entry identity))
(defn- each
  ([what m _ f] (each what m nil identity f))
  ([what m _ change f]
   (required f)
   (doseq [e (pairs m) :let [x (change ((parts what) e))] :when (some? x)] (.accept ^Consumer f x))))
(defn- applied [^Function f] (required f) #(.apply f %))
(defn- applied2 [^BiFunction f] (required f) (fn [e] (.apply f (key e) (val e))))
(defn- reduced-by [^BiFunction f xs] (required f) (let [xs (remove nil? xs)] (when (seq xs) (reduce #(.apply f %1 %2) xs))))
(defn- reduce-parts
  ([what m _ f] (reduced-by f (map (parts what) (pairs m))))
  ([what m _ change f] (reduced-by f (map (comp (applied change) (parts what)) (pairs m)))))
(defn- search [change m] (some change (pairs m)))
(defmacro ^:private reducers
  "The reductions to a primitive, for a map from the ends of their names to the parts."
  [kind one apply-one two apply-two operator apply-operator]
  (let [f (with-meta 'f {:tag one}) g (with-meta 'f {:tag two}) o (with-meta 'o {:tag operator})]
    `(merge
       (into {} (for [[name# what#] {"Keys" :key "Values" :value "Entries" :entry}]
                  [(str "reduce" name# "To" ~kind)
                   (fn [m# _# ~f basis# ~o] (reduce (fn [a# e#] (~apply-operator ~'o a# (~apply-one ~'f ((parts what#) e#)))) basis# (pairs m#)))]))
       {~(str "reduceTo" kind)
        (fn [m# _# ~g basis# ~o] (reduce (fn [a# e#] (~apply-operator ~'o a# (~apply-two ~'f (key e#) (val e#)))) basis# (pairs m#)))})))
(spool.host/supplement! "java.util.concurrent.ConcurrentHashMap"
  {"newKeySet" (fn ([] (Collections/newSetFromMap (ConcurrentHashMap.))) ([n] (Collections/newSetFromMap (ConcurrentHashMap. (int n)))))}
  (merge
    {"forEach" (fn ([m _ ^BiConsumer f] (doseq [e (pairs m)] (.accept f (key e) (val e))))
                   ([m _ change ^Consumer f] (doseq [e (pairs m) :let [x ((applied2 change) e)] :when (some? x)] (.accept f x))))
     "search" (fn [m _ f] (search (applied2 f) m))
     "searchKeys" (fn [m _ f] (search (comp (applied f) key) m))
     "searchValues" (fn [m _ f] (search (comp (applied f) val) m))
     "searchEntries" (fn [m _ f] (search (applied f) m))
     "reduce" (fn [m _ change f] (reduced-by f (map (applied2 change) (pairs m))))}
    (into {} (for [[name what] {"Key" :key "Value" :value "Entry" :entry}]
               [(str "forEach" name) (fn ([m n f] (each what m n f)) ([m n change f] (each what m n (applied change) f)))]))
    (into {} (for [[name what] {"Keys" :key "Values" :value "Entries" :entry}] [(str "reduce" name) (partial reduce-parts what)]))
    (reducers "Long" ToLongFunction .applyAsLong ToLongBiFunction .applyAsLong LongBinaryOperator .applyAsLong)
    (reducers "Int" ToIntFunction .applyAsInt ToIntBiFunction .applyAsInt IntBinaryOperator .applyAsInt)
    (reducers "Double" ToDoubleFunction .applyAsDouble ToDoubleBiFunction .applyAsDouble DoubleBinaryOperator .applyAsDouble)))
