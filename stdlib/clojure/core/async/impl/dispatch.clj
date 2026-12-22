;;   Copyright (c) Rich Hickey and contributors. All rights reserved.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (http://opensource.org/licenses/eclipse-1.0.php)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns ^{:skip-wiki true}
  clojure.core.async.impl.dispatch
  "Which Executor does work of which kind:

    :io       a fiber for each task. What blocks where the runtime can see it,
              as channel operations, sockets, pipes and sleeping do, parks and
              lets go of its carrier.
    :mixed    a cached pool of threads. A task may block anywhere.
    :compute  another cached pool of threads.

  The function that the system property clojure.core.async.executor-factory
  names is asked once for each of them, and an Executor it returns is used
  instead."
  (:import [java.util.concurrent Executor ThreadFactory]))

(defn counted-thread-factory
  "Create a ThreadFactory that maintains a counter for naming Threads.
     name-format specifies thread names - use %d to include counter
     daemon is a flag for whether threads are daemons or not
     opts is an options map:
       init-fn - function to run when thread is created"
  ([name-format daemon]
   (counted-thread-factory name-format daemon nil))
  ([name-format daemon {:keys [init-fn]}]
   (let [counter (atom 0)]
     (reify
       ThreadFactory
       (newThread [_this runnable]
         (let [body (if init-fn
                      (fn [] (init-fn) (.run ^Runnable runnable))
                      runnable)
               t (Thread. ^Runnable body)]
           (doto t
             (.setName (format name-format (swap! counter inc)))
             (.setDaemon daemon))))))))

(defn in-dispatch-thread?
  "Returns true if the current thread is used for go block dispatch. There are
  no such threads here: a go block has a fiber, and may block."
  []
  false)

(defn check-blocking-in-dispatch
  "If the current thread is being used for go block dispatch, throw an exception"
  []
  nil)

(defn ex-handler
  "conveys given Exception to current thread's default uncaught handler. returns nil"
  [ex]
  (-> (Thread/currentThread)
      .getUncaughtExceptionHandler
      (.uncaughtException (Thread/currentThread) ex))
  nil)

(def virtual-threads-available? true)

;; No result channel, since execute returns nothing and nobody would get it.
(def ^:private io-executor
  (reify Executor
    (execute [_ r] (clojure.core.async/fiber-execute r))))

(defn- pool-executor [workload]
  (reify Executor
    (execute [_ r] (clojure.core.async/__exec r workload))))

(def ^:private mixed-executor (pool-executor :mixed))
(def ^:private compute-executor (pool-executor :compute))

(defn executor-for
  "Given a workload tag, returns an Executor instance, always the same one. By
  default, core.async will defer to a user factory (if provided via sys prop) or
  use a specialized Executor instance for each tag :io, :compute, and :mixed.
  When given the tag :core-async-dispatch it will default to the executor for
  :mixed."
  ^Executor [workload]
  (or (clojure.core.async/__factory-executor workload)
      (case workload
        :io io-executor
        :core-async-dispatch (executor-for :mixed)
        :mixed mixed-executor
        :compute compute-executor
        (throw (IllegalArgumentException.
                (str "Invalid workload " (pr-str workload)
                     ", expected :io, :compute or :mixed"))))))

(defn exec
  "Runs Runnable r on the executor for the given workload tag."
  [^Runnable r workload]
  (.execute (executor-for workload) r)
  nil)

(defn run
  "Runs Runnable r on current thread when :on-caller? meta true, else in a thread pool thread."
  [^Runnable r]
  (if (-> r meta :on-caller?)
    (try (.run r) (catch Throwable t (ex-handler t)))
    (exec r :core-async-dispatch)))
