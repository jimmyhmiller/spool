(ns spool.selector
  "java.nio.channels.Selector and SelectionKey over a kqueue or an epoll
  (spool.io-poller/open-set), for the channels of spool.socket.

  A key says what it is interested in at once, but the kernel hears of it when
  the next select starts, as in the JDK: a thread that changes a key while another
  one selects calls wakeup. The state of a selector is guarded by its :monitor,
  which nobody holds while waiting; select itself holds the selector."
  (:require [spool.io-poller :as poller]))

(def ^:private OP-READ 1)
(def ^:private OP-WRITE 4)
(def ^:private OP-CONNECT 8)
(def ^:private OP-ACCEPT 16)

(defn- server? [ch] (= :server-socket-channel (spool.host/ref-get ch :spool/type)))
(defn valid-ops [ch] (if (server? ch) OP-ACCEPT (bit-or OP-READ OP-WRITE OP-CONNECT)))

(defn- mask [ops]
  (bit-or (if (zero? (bit-and ops (bit-or OP-READ OP-ACCEPT))) 0 poller/readable)
          (if (zero? (bit-and ops (bit-or OP-WRITE OP-CONNECT))) 0 poller/writable)))

(defn- ready-ops
  "The operations that a channel is ready for when its descriptor is."
  [ch m]
  (let [in? (pos? (bit-and m poller/readable)) out? (pos? (bit-and m poller/writable))]
    (cond (server? ch) (if in? OP-ACCEPT 0)
          (spool.host/ref-get ch :connected?) (bit-or (if in? OP-READ 0) (if out? OP-WRITE 0))
          (spool.host/ref-get ch :pending?) (if out? OP-CONNECT 0)
          :else 0)))

(defn- valid? [k] (boolean (spool.host/ref-get k :valid?)))
(defn- ensure-valid! [k]
  (when-not (valid? k) (throw (java.nio.channels.CancelledKeyException.))))
(defn- closed? [sel] (boolean (spool.host/ref-get sel :closed?)))
(defn- ensure-open! [sel]
  (when (closed? sel) (throw (java.nio.channels.ClosedSelectorException.))))

;; -- what the kernel knows: all of this under the selector's :monitor --
(defn- forget-fd! [sel k]
  (let [fd (spool.host/ref-get k :armed-fd) by-fd (spool.host/ref-get sel :by-fd)]
    (when (and fd (identical? k (get by-fd fd)))
      (spool.host/ref-put! sel :by-fd (dissoc by-fd fd))))
  (spool.host/ref-put! k :armed-fd nil)
  (spool.host/ref-put! k :armed 0))

(defn- disarm! [sel k]
  (when-let [fd (spool.host/ref-get k :armed-fd)]
    ;; the descriptor may have been another's since the channel changed its own
    (when (and (= fd (spool.host/ref-get (spool.host/ref-get k :channel) :fd))
               (identical? k (get (spool.host/ref-get sel :by-fd) fd)))
      (poller/watch! (spool.host/ref-get sel :set) fd (spool.host/ref-get k :armed) 0))
    (forget-fd! sel k)))

(defn- arm! [sel k]
  (when (valid? k)
    (let [fd (spool.host/ref-get (spool.host/ref-get k :channel) :fd)
          want (mask (spool.host/ref-get k :interest))]
      (when-not (= fd (spool.host/ref-get k :armed-fd)) (forget-fd! sel k))
      (poller/watch! (spool.host/ref-get sel :set) fd (spool.host/ref-get k :armed) want)
      (spool.host/ref-put! k :armed want)
      (spool.host/ref-put! k :armed-fd fd)
      (spool.host/ref-put! sel :by-fd (assoc (spool.host/ref-get sel :by-fd) fd k)))))

(defn- push! [sel queue k] (spool.host/ref-put! sel queue (conj (spool.host/ref-get sel queue) k)))
(defn- take-all! [sel queue]
  (let [ks (spool.host/ref-get sel queue)] (spool.host/ref-put! sel queue []) ks))

(defn- cancel! [k]
  (let [sel (spool.host/ref-get k :selector)]
    (locking (spool.host/ref-get sel :monitor)
      (when (valid? k)
        (spool.host/ref-put! k :valid? false)
        (when-not (closed? sel) (push! sel :cancelled k)))))
  nil)

(defn cancel-keys!
  "Cancel every key of a channel that is being closed, while its descriptor is
  still open."
  [ch]
  (doseq [k (spool.host/ref-get ch :keys)]
    (let [sel (spool.host/ref-get k :selector)]
      (cancel! k)
      (locking (spool.host/ref-get sel :monitor)
        (when-not (closed? sel) (disarm! sel k))))))

(defn- deregister! [sel k]
  (.remove (spool.host/ref-get sel :keys) k)
  (.remove (spool.host/ref-get sel :selected) k)
  (let [ch (spool.host/ref-get k :channel)]
    (locking ch
      (spool.host/ref-put! ch :keys (vec (remove #(identical? k %) (spool.host/ref-get ch :keys)))))))

(defn- drop-cancelled! [sel]
  (let [ks (locking (spool.host/ref-get sel :monitor)
             (let [ks (take-all! sel :cancelled)]
               (doseq [k ks] (disarm! sel k))
               ks))]
    (doseq [k ks] (deregister! sel k))))

;; -- keys --
(defn moved!
  "A channel has exchanged its descriptor for another one."
  [ch]
  (doseq [k (spool.host/ref-get ch :keys)]
    (let [sel (spool.host/ref-get k :selector)]
      (locking (spool.host/ref-get sel :monitor)
        (when-not (closed? sel) (push! sel :changed k))))))

(defn- change-interest! [k f]
  (let [sel (spool.host/ref-get k :selector) ch (spool.host/ref-get k :channel)]
    (locking (spool.host/ref-get sel :monitor)
      (ensure-valid! k)
      (let [old (spool.host/ref-get k :interest) new (f old)]
        (when-not (zero? (bit-and new (bit-not (valid-ops ch)))) (throw (IllegalArgumentException.)))
        (when (not= old new)
          (spool.host/ref-put! k :interest new)
          (push! sel :changed k))
        old))))

(defn- ready? [op] (fn [k] (ensure-valid! k) (pos? (bit-and op (spool.host/ref-get k :ready)))))

(def ^:private key-methods
  {"channel"       (fn [k] (spool.host/ref-get k :channel))
   "selector"      (fn [k] (spool.host/ref-get k :selector))
   "isValid"       valid?
   "cancel"        cancel!
   "interestOps"   (fn ([k] (ensure-valid! k) (spool.host/ref-get k :interest))
                       ([k ops] (change-interest! k (fn [_] ops)) k))
   "interestOpsOr"  (fn [k ops] (change-interest! k #(bit-or % ops)))
   "interestOpsAnd" (fn [k ops] (change-interest! k #(bit-and % ops)))
   "readyOps"      (fn [k] (ensure-valid! k) (spool.host/ref-get k :ready))
   "isReadable"    (ready? OP-READ)
   "isWritable"    (ready? OP-WRITE)
   "isConnectable" (ready? OP-CONNECT)
   "isAcceptable"  (ready? OP-ACCEPT)
   "attachment"    (fn [k] (spool.host/ref-get k :attachment))
   "attach"        (fn [k x] (let [old (spool.host/ref-get k :attachment)]
                               (spool.host/ref-put! k :attachment x)
                               old))
   "toString"      (fn [k] (str "channel=" (spool.host/ref-get k :channel) ", selector=" (spool.host/ref-get k :selector)
                                (if (valid? k)
                                  (str ", interestOps=" (spool.host/ref-get k :interest) ", readyOps=" (spool.host/ref-get k :ready))
                                  ", invalid")))})

(defn key-for [ch sel] (first (filter #(identical? sel (spool.host/ref-get % :selector)) (spool.host/ref-get ch :keys))))
(defn registered? [ch] (boolean (seq (spool.host/ref-get ch :keys))))
(defn valid-key? [ch] (boolean (some valid? (spool.host/ref-get ch :keys))))

(defn register!
  ([ch sel ops] (register! ch sel ops nil))
  ([ch sel ops attachment]
   (when (nil? sel) (throw (NullPointerException.)))
   (when-not (zero? (bit-and ops (bit-not (valid-ops ch)))) (throw (IllegalArgumentException.)))
   (locking ch
     (when (spool.host/ref-get ch :closed?) (throw (java.nio.channels.ClosedChannelException.)))
     (when-not (spool.host/ref-get ch :nonblocking?) (throw (java.nio.channels.IllegalBlockingModeException.)))
     (if-let [k (key-for ch sel)]
       (do (spool.host/ref-put! k :attachment attachment)
           (change-interest! k (fn [_] ops))
           k)
       (let [k (spool.host/tagged-table :selection-key)]
         (doseq [[field x] {:class "sun.nio.ch.SelectionKeyImpl" :channel ch :selector sel :attachment attachment
                            :interest ops :ready 0 :valid? true :armed 0 :armed-fd nil}]
           (spool.host/ref-put! k field x))
         (locking (spool.host/ref-get sel :monitor)
           (ensure-open! sel)
           (.add (spool.host/ref-get sel :keys) k)
           (push! sel :changed k))
         (spool.host/ref-put! ch :keys (conj (or (spool.host/ref-get ch :keys) []) k))
         k)))))

;; -- selecting --
(defn- wait-ready! [set timeout]
  (if (= 0 timeout)
    (poller/wait-set set (poller/clock-ms))
    (try
      ;; An interrupt writes to the set from here on, so one that came before is
      ;; seen now and a later one ends the wait.
      (spool.host/wake-on-interrupt! (:wake set))
      (poller/wait-set set (cond (.isInterrupted (Thread/currentThread)) (poller/clock-ms)
                                 timeout (poller/deadline-ms timeout)))
      (catch InterruptedException _
        (.interrupt (Thread/currentThread))
        {})
      (finally (spool.host/wake-on-interrupt! 0)))))

(defn- note-ready! [sel ready]
  (let [selected (spool.host/ref-get sel :selected) by-fd (spool.host/ref-get sel :by-fd)]
    (reduce-kv
     (fn [n fd m]
       (let [k (get by-fd fd)
             ops (if (and k (valid? k))
                   (bit-and (spool.host/ref-get k :interest) (ready-ops (spool.host/ref-get k :channel) m))
                   0)]
         (cond (zero? ops) n
               (.contains selected k)
               (let [old (spool.host/ref-get k :ready) new (bit-or old ops)]
                 (spool.host/ref-put! k :ready new)
                 (if (= old new) n (inc n)))
               :else (do (spool.host/ref-put! k :ready ops) (.add selected k) (inc n)))))
     0 ready)))

(defn- select!
  "Wait for up to TIMEOUT milliseconds, nil for as long as it takes, and answer
  the number of keys that became ready."
  [sel timeout]
  (locking sel
    (ensure-open! sel)
    (locking (spool.host/ref-get sel :selected)
      (drop-cancelled! sel)
      (locking (spool.host/ref-get sel :monitor)
        (doseq [k (take-all! sel :changed)] (arm! sel k)))
      (let [ready (wait-ready! (spool.host/ref-get sel :set) timeout)]
        (drop-cancelled! sel)
        (if (closed? sel)
          0
          (locking (spool.host/ref-get sel :monitor) (note-ready! sel ready)))))))

(defn- millis [t]
  (when (neg? t) (throw (IllegalArgumentException. "Negative timeout")))
  (when (pos? t) t))

(defn- select-each!
  "select with an action for every key that is ready."
  [sel action timeout]
  (when (nil? action) (throw (NullPointerException.)))
  (locking sel
    (ensure-open! sel)
    (let [selected (spool.host/ref-get sel :selected)]
      (.clear selected)
      (select! sel timeout)
      (let [ks (vec selected)]
        (.clear selected)
        (doseq [k ks]
          (.accept ^java.util.function.Consumer action k)
          (ensure-open! sel))
        (count ks)))))

(defn- wakeup! [sel]
  (locking (spool.host/ref-get sel :monitor)
    (when-not (closed? sel) (poller/wake-set! (spool.host/ref-get sel :set))))
  sel)

(defn- close! [sel]
  (when (locking (spool.host/ref-get sel :monitor)
          (when-not (closed? sel)
            (poller/wake-set! (spool.host/ref-get sel :set))
            (spool.host/ref-put! sel :closed? true)
            true))
    ;; whoever selects leaves first
    (locking sel
      (doseq [k (vec (spool.host/ref-get sel :keys))]
        (spool.host/ref-put! k :valid? false)
        (deregister! sel k))
      (locking (spool.host/ref-get sel :monitor)
        (poller/close-set! (spool.host/ref-get sel :set)))))
  nil)

(def ^:private selector-methods
  {"select"       (fn ([sel] (select! sel nil))
                      ([sel x] (if (number? x) (select! sel (millis x)) (select-each! sel x nil)))
                      ([sel action t] (select-each! sel action (millis t))))
   "selectNow"    (fn ([sel] (select! sel 0)) ([sel action] (select-each! sel action 0)))
   "wakeup"       wakeup!
   "close"        close!
   "isOpen"       (fn [sel] (not (closed? sel)))
   "keys"         (fn [sel] (ensure-open! sel) (spool.host/ref-get sel :keys-view))
   "selectedKeys" (fn [sel] (ensure-open! sel) (spool.host/ref-get sel :selected))})

(defn open []
  (let [sel (spool.host/tagged-table :selector) ks (java.util.concurrent.ConcurrentHashMap/newKeySet)]
    (doseq [[field x] {:class (if (= "Mac OS X" (System/getProperty "os.name")) "sun.nio.ch.KQueueSelectorImpl" "sun.nio.ch.EPollSelectorImpl")
                       :set (poller/open-set) :monitor (Object.) :closed? false :by-fd {} :changed [] :cancelled []
                       :keys ks :keys-view (java.util.Collections/unmodifiableSet ks) :selected (java.util.HashSet.)}]
      (spool.host/ref-put! sel field x))
    sel))

(defn register-classes! []
  (__register-class-methods! :selector selector-methods)
  (__register-class-methods! :selection-key key-methods)
  (__register-class-statics! "java.nio.channels.Selector" {"open" open})
  (__register-class-statics! "java.nio.channels.SelectionKey"
                             {"OP_READ" OP-READ "OP_WRITE" OP-WRITE "OP_CONNECT" OP-CONNECT "OP_ACCEPT" OP-ACCEPT}))
