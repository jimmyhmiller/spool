(ns spool.more.streams
  "The collectors and builders of java.util.stream that the runtime lacks.
  src/rt/supplements.coil lists these members."
  (:import (java.util ArrayList Collections DoubleSummaryStatistics IntSummaryStatistics List LongSummaryStatistics Optional)
           (java.util.concurrent ConcurrentHashMap)
           (java.util.function BiConsumer BiFunction BinaryOperator Function Predicate Supplier ToDoubleFunction ToIntFunction ToLongFunction)
           (java.util.stream Collector Collector$Characteristics DoubleStream DoubleStream$Builder IntStream IntStream$Builder
                             LongStream LongStream$Builder Stream Stream$Builder)))

(defn- required [x] (when (nil? x) (throw (NullPointerException.))) x)
(defn- collector
  "A collector whose result is that of finish for a list of all elements."
  [finish]
  (Collector/of (reify Supplier (get [_] (ArrayList.)))
                (reify BiConsumer (accept [_ l x] (.add ^ArrayList l x)))
                (reify BinaryOperator (apply [_ a b] (.addAll ^ArrayList a ^ArrayList b) a))
                (reify Function (apply [_ l] (finish l)))
                (make-array Collector$Characteristics 0)))
(defn- collect [^Collector c ^Iterable items] (.collect (.stream ^java.util.Collection items) c))
(defn- listed ^ArrayList [items] (ArrayList. ^java.util.Collection (vec items)))
(defn- call [^Function f x] (.apply f x))
(defn- chosen [^java.util.Comparator c better]
  (required c)
  (collector (fn [l] (Optional/ofNullable (when (seq l) (reduce #(if (better (.compare c %1 %2)) %1 %2) l))))))

(defn- to-map
  "Fill the map of supply with the results of the functions, and merge values with one key."
  [supply finish key-of value-of merge]
  (collector
    (fn [l]
      (let [^java.util.Map m (supply)]
        (doseq [x l :let [k (required (call key-of x)) v (required (call value-of x))]]
          (if-let [old (.get m k)]
            (if merge (.put m k (.apply ^BiFunction merge old v))
                (throw (IllegalStateException. (str "Duplicate key " k " (attempted merging values " old " and " v ")"))))
            (.put m k v)))
        (finish m)))))
(defn- grouping
  ([f] (grouping f (collector identity)))
  ([f down] (grouping f (reify Supplier (get [_] (ConcurrentHashMap.))) down))
  ([f ^Supplier supply down]
   (collector (fn [l]
                (let [^java.util.Map m (.get supply)]
                  (doseq [[k items] (group-by #(required (call f %)) l)] (.put m k (collect down (listed items))))
                  m)))))
(defn- reducing
  ([^BinaryOperator op] (collector (fn [l] (Optional/ofNullable (when (seq l) (reduce #(.apply op %1 %2) l))))))
  ([start ^BinaryOperator op] (collector (fn [l] (reduce #(.apply op %1 %2) start l))))
  ([start f ^BinaryOperator op] (collector (fn [l] (reduce #(.apply op %1 (call f %2)) start l)))))
(defn- summary [make add] (collector (fn [l] (let [s (make)] (doseq [x l] (add s x)) s))))
(def ^:private summaries
  {"Int" (fn [^ToIntFunction f] (summary #(IntSummaryStatistics.) #(.accept ^IntSummaryStatistics %1 (.applyAsInt f %2))))
   "Long" (fn [^ToLongFunction f] (summary #(LongSummaryStatistics.) #(.accept ^LongSummaryStatistics %1 (long (.applyAsLong f %2)))))
   "Double" (fn [^ToDoubleFunction f] (summary #(DoubleSummaryStatistics.) #(.accept ^DoubleSummaryStatistics %1 (.applyAsDouble f %2))))})
(defn- finished [c f] (collector (fn [l] (f (collect c l)))))

(spool.host/supplement! "java.util.stream.Collectors"
  (merge
    (into {} (for [[kind make] summaries
                   entry [[(str "summarizing" kind) (fn [f] (make (required f)))]
                          [(str "summing" kind) (fn [f] (finished (make (required f)) #(.getSum %)))]
                          [(str "averaging" kind) (fn [f] (finished (make (required f)) #(.getAverage %)))]]]
               entry))
    {"mapping" (fn [f down] (collector (fn [l] (collect down (listed (map #(call f %) l))))))
     "filtering" (fn [^Predicate p down] (collector (fn [l] (collect down (listed (filter #(.test p %) l))))))
     "flatMapping" (fn [f down]
                     (collector (fn [l] (collect down (listed (mapcat #(when-let [s (call f %)] (vec (.toArray ^Stream s))) l))))))
     "collectingAndThen" (fn [down f] (finished down #(call f %)))
     "teeing" (fn [a b ^BiFunction f] (collector (fn [l] (.apply f (collect a l) (collect b l)))))
     "reducing" reducing
     "maxBy" #(chosen % (complement neg?)) "minBy" #(chosen % (complement pos?))
     "toUnmodifiableMap" (fn ([k v] (to-map #(java.util.HashMap.) #(java.util.Map/copyOf %) k v nil))
                             ([k v merge] (to-map #(java.util.HashMap.) #(java.util.Map/copyOf %) k v (required merge))))
     "toConcurrentMap" (fn ([k v] (to-map #(ConcurrentHashMap.) identity k v nil))
                           ([k v merge] (to-map #(ConcurrentHashMap.) identity k v (required merge)))
                           ([k v merge ^Supplier supply] (to-map #(.get supply) identity k v (required merge))))
     "groupingByConcurrent" grouping})
  {})

(defn- adder
  "A function that adds to a list until the builder is done, and one that ends it."
  []
  (let [items (ArrayList.) done (volatile! false)
        open! #(when @done (throw (IllegalStateException.)))]
    [(fn [x] (open!) (.add items x)) (fn [] (open!) (vreset! done true) items)]))
(spool.host/supplement! "java.util.stream.Stream"
  {"builder" (fn [] (let [[add! end!] (adder)]
                      (reify Stream$Builder
                        (accept [_ x] (add! x)) (add [this x] (add! x) this) (build [_] (.stream ^ArrayList (end!))))))}
  {})
(spool.host/supplement! "java.util.stream.IntStream"
  {"builder" (fn [] (let [[add! end!] (adder)]
                      (reify IntStream$Builder
                        (accept [_ x] (add! x)) (add [this x] (add! x) this) (build [_] (IntStream/of (int-array (end!)))))))}
  {})
(spool.host/supplement! "java.util.stream.LongStream"
  {"builder" (fn [] (let [[add! end!] (adder)]
                      (reify LongStream$Builder
                        (accept [_ x] (add! x)) (add [this x] (add! x) this) (build [_] (LongStream/of (long-array (end!)))))))}
  {})
(spool.host/supplement! "java.util.stream.DoubleStream"
  {"builder" (fn [] (let [[add! end!] (adder)]
                      (reify DoubleStream$Builder
                        (accept [_ x] (add! x)) (add [this x] (add! x) this) (build [_] (DoubleStream/of (double-array (end!)))))))}
  {})
