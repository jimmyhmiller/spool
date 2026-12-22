(ns spool.scope
  "Structured concurrency: tasks that cannot outlive the block that starts them.

    (with-scope [s]
      (let [user   (fork s (fetch-user id))
            orders (fork s (fetch-orders id))]
        {:user @user :orders @orders}))

  When with-scope returns or throws, every task forked in it has ended. If a
  task or the body throws, all the others are cancelled, and once they have
  ended with-scope throws that first exception, with those that came later as
  its suppressed ones (.getSuppressed).

  A task is a fiber, so there can be thousands of them. It sees the dynamic
  bindings of the place where it was forked. Waiting for channels, promises,
  sockets and sleeps lets other tasks run; a foreign call that blocks does not.

  Cancelling a task ends it where it waits, or when it next does: at a channel
  operation, deref, sleep, lock or socket that parks it. It is never cut off
  between two steps in which it does not wait, so what with-open and finally
  look after is safe. Its finally blocks run and may wait themselves, even if it
  is cancelled again meanwhile. Its catch clauses do not see it, so that
  (catch Throwable e ...) cannot keep a cancelled task alive. A task that
  computes for long can call (spool.fibers/yield) now and then, which counts as
  waiting. What must not be cancelled although it waits can be wrapped in
  spool.fibers/masked.

  Scopes nest: when a task is cancelled, a with-scope in it cancels its own
  tasks and waits for them first. The body runs on the thread that calls
  with-scope. On a fiber it is cancelled like a task. A plain thread is
  interrupted instead, as by Thread.interrupt: what waits in the body throws
  InterruptedException, but a body that only computes is not stopped. Fork
  such work."
  (:require [spool.fibers :as fibers]
            [spool.host :as host])
  (:import [java.util.concurrent CancellationException TimeoutException]))

;; state: {:phase :open, :cancelled or :closed
;;         :live  the tasks that have not ended, by number
;;         :cause what ended the scope, :later exceptions after it}
;; body:  :running, then :ended or :stopped by whoever is first
;; sent:  delivered once a stopped body has got its kill or interrupt
;; token: what tasks and the body of this scope are killed with
(deftype ^:private Scope [state body sent owner thread token])

(defn- cancelled-exception [] (CancellationException. "The task was cancelled"))

(deftype ^:private Task [scope id fiber result]
  clojure.lang.IDeref
  (deref [_] (let [[how x] @result] (case how :value x :error (throw x) :cancelled (throw (cancelled-exception)))))
  clojure.lang.IBlockingDeref
  (deref [this ms else] (if (= ::late (deref result ms ::late)) else (.deref this)))
  clojure.lang.IPending
  (isRealized [_] (realized? result)))

;; -- cancelling ----------------------------------------------------------------
;; This also runs where a fiber ends, on the thread that carries fibers, so it
;; must not wait for a lock that one of them may hold.

(defn- stop-task! [^Task t]
  (when-let [fiber @(.-fiber t)]
    (host/fiber-cancel! fiber (.-token ^Scope (.-scope t)))))

(defn- stop-body! [^Scope s]
  (when (compare-and-set! (.-body s) :running :stopped)
    (if-let [owner (.-owner s)]
      (host/fiber-cancel! owner (.-token s))
      (.interrupt ^Thread (.-thread s)))
    (deliver (.-sent s) true)))

;; The scope fails with e, unless it has failed already.
(defn- fail! [^Scope s e]
  (let [[old _] (swap-vals! (.-state s)
                            (fn [{:keys [phase cause] :as m}]
                              (cond
                                (= :open phase) (assoc m :phase :cancelled :cause e)
                                ;; only what follows from being cancelled
                                (or (identical? cause e)
                                    (instance? CancellationException e)
                                    (instance? InterruptedException e)) m
                                :else (update m :later conj e))))]
    (when (= :open (:phase old))
      (stop-body! s)
      (run! stop-task! (vals (:live old))))))

;; -- tasks ---------------------------------------------------------------------

(defn- ended! [^Task t err]
  (let [^Scope s (.-scope t)
        cancelled (identical? err (.-token s))]
    (when (and err (not cancelled)) (fail! s err))
    (swap! (.-state s) update :live dissoc (.-id t))
    (deliver (.-result t)
             (cond cancelled [:cancelled]
                   err [:error err]
                   :else [:value (host/fiber-result @(.-fiber t))]))))

(defn- start! [^Scope s f]
  (let [id (Object.)
        t (Task. s id (atom nil) (promise))
        state (.-state s)
        [old _] (swap-vals! state (fn [m] (if (= :open (:phase m)) (assoc-in m [:live id] t) m)))]
    (case (:phase old)
      :closed (throw (IllegalStateException. "The scope has ended"))
      :cancelled (throw (CancellationException. "The scope was cancelled"))
      :open
      (let [fiber (try (fibers/spawn f)
                       (catch Throwable e
                         (swap! state update :live dissoc id)
                         (throw e)))]
        (reset! (.-fiber t) fiber)
        ;; Whoever cancelled the scope meanwhile did not find the fiber.
        (when (= :cancelled (:phase @state)) (stop-task! t))
        (fibers/monitor! fiber (fn [err] (ended! t err)))
        t))))

(defn fork-call
  "Runs (f) as a task of scope s. See fork, which takes a body."
  [s f]
  ;; A kill of the caller must not leave a task half registered. If the task has
  ;; ended already, this is also where its end is handled.
  (fibers/masked (fn [] (start! s f))))

(defmacro fork
  "Runs body as a task of scope s, at the same time as its caller, and returns
  the task. deref it for its value; (deref task ms else) waits no longer than
  that. It throws what the body threw, or a CancellationException if the task
  was cancelled. An exception fails the whole scope even if nobody derefs.

  A task may fork others in the same scope. Forking throws an
  IllegalStateException once with-scope has returned, and a
  CancellationException when the scope has failed."
  [s & body]
  `(fork-call ~s (fn [] ~@body)))

(defn cancel!
  "Cancels a task, or all tasks that scope x has now, and returns at once. This
  is not a failure: the body and later tasks go on, and with-scope returns the
  value of the body, after the cancelled tasks have run their finally blocks.

    (with-scope [s]
      (fork s (report-progress))   ; would never end
      (let [r (work)] (cancel! s) r))"
  [x]
  (if (instance? Scope x)
    (run! stop-task! (vals (:live @(.-state ^Scope x))))
    (stop-task! x))
  nil)

;; -- the block -----------------------------------------------------------------

;; Wait whatever happens. Returns whether the thread was interrupted meanwhile.
(defn- await-anyway [p]
  (loop [interrupted false]
    (if (try @p true (catch InterruptedException _ false))
      interrupted
      (recur true))))

(defn- next-live [^Scope s] (first (vals (:live @(.-state s)))))

;; [true value] or [false exception killed?], where no catch has seen a kill.
(defn- attempt [protected f]
  (if protected
    (try [true (f)] (catch Throwable e [false e false]))
    (host/fiber-attempt f)))

(defn- run-block [^Scope s protected f]
  (let [[ok x killed] (attempt protected
                               (fn []
                                 (let [x (f s)]
                                   (loop []
                                     (when-let [^Task t (next-live s)] @(.-result t) (recur)))
                                   x)))
        ;; From here on nobody can stop the body any more.
        stopped (not (compare-and-set! (.-body s) :running :ended))]
    (when stopped
      (await-anyway (.-sent s))
      (if-let [owner (.-owner s)]
        (host/fiber-withdraw-kill! owner (.-token s))
        (Thread/interrupted)))
    (when-not (or ok (identical? x (.-token s))) (fail! s x))
    (let [interrupted (loop [i false]
                        (if-let [^Task t (next-live s)]
                          (recur (or (await-anyway (.-result t)) i))
                          ;; A last task may have forked another one.
                          (if (seq (:live (swap! (.-state s) (fn [m] (if (seq (:live m)) m (assoc m :phase :closed))))))
                            (recur i)
                            i)))
          {:keys [cause later]} @(.-state s)]
      (when interrupted (.interrupt (Thread/currentThread)))
      (cond
        ;; Somebody else kills this fiber. That goes on outside, where no
        ;; catch must see it either.
        (and killed (not (identical? x (.-token s)))) (host/fiber-kill! (.-owner s) x)
        cause (do (doseq [e later] (.addSuppressed ^Throwable cause e)) (throw cause))
        :else x))))

(defn scope-call
  "Calls (f scope) as with-scope runs its body."
  [{:keys [timeout-ms] :as opts} f]
  (when-let [unknown (seq (remove #{:timeout-ms} (keys opts)))]
    (throw (IllegalArgumentException. (str "Unknown options of with-scope: " (pr-str (vec unknown))))))
  (when-not (or (nil? timeout-ms) (and (integer? timeout-ms) (<= 0 timeout-ms)))
    (throw (IllegalArgumentException. (str ":timeout-ms must be a number of milliseconds, not " (pr-str timeout-ms)))))
  (let [s (Scope. (atom {:phase :open :live {} :cause nil :later []}) (atom :running) (promise)
                  (host/fiber-self) (Thread/currentThread) (cancelled-exception))
        ;; In a masked region only the tasks are cancelled, not the body.
        protected (host/fiber-masked?)
        timer (when timeout-ms
                (host/timer-at! (+ 1 timeout-ms (quot (System/nanoTime) 1000000))
                                (fn [] (fail! s (TimeoutException. (str "Timed out after " timeout-ms " ms"))))))]
    (fibers/masked
     (fn []
       (try (run-block s protected f)
            (finally (when timer (host/timer-cancel! timer))))))))

(defmacro with-scope
  "Runs body with s bound to a new scope, in which fork starts tasks, and returns
  its value after all of them have ended. See the namespace for what happens
  when one fails or is cancelled.

    (with-scope [s] ...)
    (with-scope [s {:timeout-ms 500}] ...)

  opts:
    :timeout-ms  fail with a java.util.concurrent.TimeoutException after this
                 many milliseconds, which cancels the body and all tasks."
  [[s opts] & body]
  `(scope-call ~opts (fn [~s] ~@body)))

(defmacro with-timeout
  "Runs body, and returns its value if it takes no longer than ms milliseconds.
  Otherwise body is cancelled, with its finally blocks, and a
  java.util.concurrent.TimeoutException is thrown. As for with-scope, a plain
  thread can only be cancelled where it waits."
  [ms & body]
  `(scope-call {:timeout-ms ~ms} (fn [_#] ~@body)))

;; -- common shapes ---------------------------------------------------------------

(defn all
  "Calls all functions of no arguments in fs at the same time, and returns a
  vector of their values in order. The first exception cancels the others and
  is thrown.

    (all [#(fetch a) #(fetch b)])"
  [fs]
  (scope-call nil (fn [s] (mapv deref (mapv #(fork-call s %) fs)))))

(defn race
  "Calls all functions of no arguments in fs at the same time, and returns the
  value of the first that returns one. The others are cancelled, and have ended
  when race returns. A function that throws is out of the race. If all do, race
  throws the first exception, with the others suppressed.

    (race [#(fetch mirror-1) #(fetch mirror-2)])"
  [fs]
  (let [fs (vec fs) winner (promise) errors (atom [])]
    (when (empty? fs) (throw (IllegalArgumentException. "A race needs at least one function")))
    (scope-call nil
                (fn [s]
                  (doseq [f fs]
                    (fork-call s (fn []
                                   (when-let [r (try [(f)]
                                                     (catch Throwable e
                                                       (when (= (count fs) (count (swap! errors conj e)))
                                                         (deliver winner nil))
                                                       nil))]
                                     (deliver winner r)))))
                  (if-let [[x] @winner]
                    (do (cancel! s) x)
                    (let [[^Throwable e & more] @errors]
                      (doseq [x more :when (not (identical? x e))] (.addSuppressed e x))
                      (throw e)))))))

(defn pmap-n
  "Like mapv, but with up to n calls of f at the same time. Returns a vector of
  the results in order, when all are there. The first exception cancels the
  other calls and is thrown. coll is read as calls begin, never further ahead.

    (pmap-n 8 fetch urls)"
  ([n f coll]
   (when-not (and (integer? n) (pos? n))
     (throw (IllegalArgumentException. (str "pmap-n needs a positive number of calls, not " (pr-str n)))))
   (let [items (atom {:i 0 :rest coll}) lock (Object.)
         ;; [i x] of the next item. The sequence is only realized by one task.
         take! (fn []
                 (locking lock
                   (let [{:keys [i rest]} @items]
                     (when-let [[x] (seq rest)]
                       (reset! items {:i (inc i) :rest (clojure.core/rest rest)})
                       [i x]))))
         ;; It can be cancelled between two items even if f never waits.
         work (fn [] (loop [done []]
                       (fibers/yield)
                       (if-let [[i x] (take!)] (recur (conj done [i (f x)])) done)))]
     (->> (all (repeat (min n (bounded-count n coll)) work))
          (into (sorted-map) cat)
          vals
          vec)))
  ([n f coll & colls]
   (pmap-n n #(apply f %) (apply map vector coll colls))))
