(ns spool.inspect-tasks
  "What runs, and what waits for what: all threads, fibers and go blocks of the
  program as plain data, for tools and the REPL.

    (tasks)                 every task
    (task 42)               one of them, with its stack
    (waited-channels)       the channels that tasks wait for

  It can be called at any time and from any task. Nothing is recorded while
  programs run, so it costs nothing until it is called. Then all threads are
  stopped for a moment, as for a garbage collection, and what is returned is the
  state at that moment. The maps refer to the threads and channels themselves:
  don't keep them if those should be collected."
  (:require [clojure.main :as main]))

(def ^:private fiber-states {0 :ready 1 :running 2 :waiting})
(def ^:private thread-states {0 :new 1 :running 2 :blocked 3 :waiting 4 :waiting 5 :ended})

(defn- frame [^StackTraceElement e]
  (let [line (.getLineNumber e)]
    (cond-> {:function (main/demunge (.getClassName e))}
      (.getFileName e) (assoc :file (.getFileName e))
      (pos? line) (assoc :line line))))

(defn- origin [x]
  (cond (nil? x) nil
        (instance? StackTraceElement x) (frame x)
        (class? x) {:function (.getName ^Class x)}
        :else {:function (str x)}))

(defn- waiting [kind object links]
  (case (int kind)
    0 nil
    1 {:kind :channel
       :operations (mapv (fn [[c put]] {:channel c :operation (if put :put :take)}) (partition 2 links))}
    2 {:kind :monitor :object object}
    3 {:kind :sleep}
    4 {:kind :object :object object}
    5 {:kind :other}))

(defn- describe [frames [kind fiber ^Thread thread state from place wait object links stack]]
  (let [waits-on (waiting wait object links)
        state ((if fiber fiber-states thread-states) state :unknown)
        started (origin from)
        here (identical? thread (Thread/currentThread))]
    (cond-> {:id (.getId thread) :kind kind :name (.getName thread) :state state :thread thread}
      fiber (assoc :fiber fiber)
      started (assoc :started started)
      place (assoc :at (origin place))
      waits-on (assoc :waits-on waits-on)
      ;; The stack of the caller itself is not at rest.
      frames (assoc :frames (mapv frame (if here (.getStackTrace thread) stack))))))

(defn tasks
  "All live tasks as a vector of maps, ordered by :id:

    :id       a number, that of its java.lang.Thread
    :kind     :go, :io-thread, :fiber, :virtual-thread or :thread
    :name     the name of its thread, often empty for fibers
    :state    :running, :ready (could run), :waiting or :blocked (for a monitor)
    :waits-on what it waits for, if anything, by :kind
                :channel  with :operations [{:channel c :operation :take} ...],
                          more than one for alts!
                :monitor  with the locked :object
                :object   with the promise, future, delay or thread as :object
                :sleep
                :other    such as a lock, a queue or a pool without work
    :started  the function it began with: {:function \"user/fn\" :file .. :line ..}
    :at       where a go block that needs no stack of its own will go on, if
              there is more to do
    :thread   its Thread, and :fiber its handle for spool.fibers, if it has one

  With {:frames true} each has its stack as :frames, innermost first. It is
  empty for a go block that needs no stack, and for a task that has not begun.
  The threads that carry fibers are not listed."
  ([] (tasks nil))
  ([{:keys [frames]}]
   (->> (spool.host/task-snapshot (boolean frames))
        (mapv #(describe frames %))
        (sort-by :id)
        vec)))

(defn task
  "The task with this :id, with its :frames, or nil if it has ended."
  [id]
  (first (filter #(= id (:id %)) (tasks {:frames true}))))

(defn waited-channels
  "The channels that tasks wait for right now, as a vector of maps:

    :channel  the channel
    :takers   the ids of the tasks that wait to take from it, and :putters of
              those that wait to put
    :puts     how many puts wait in it, and :takes how many takes, which also
              counts those of put! and take! that no task waits for
    :buffer   {:count n :capacity n}, if it has one"
  []
  (let [waits (for [t (tasks) {:keys [channel operation]} (:operations (:waits-on t))]
                [channel operation (:id t)])]
    (vec (for [[c xs] (group-by first waits)
               :let [[puts takes _ buffer] (clojure.core.async/__inspect c)
                     ids (fn [k] (vec (distinct (keep (fn [[_ op id]] (when (= op k) id)) xs))))]]
           (cond-> {:channel c :takers (ids :take) :putters (ids :put) :puts puts :takes takes}
             buffer (assoc :buffer {:count (count buffer)
                                    :capacity (when (clojure.core.async/__buffer? buffer)
                                                (clojure.core.async/__buffer-capacity buffer))}))))))
