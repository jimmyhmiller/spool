;; The less common classes of java.util.concurrent: what each method returns,
;; and that nothing is lost or duplicated when many threads use one object.
(import '[java.util.concurrent PriorityBlockingQueue DelayQueue Delayed LinkedTransferQueue Phaser Exchanger
          ExecutorCompletionService ThreadLocalRandom ForkJoinPool ForkJoinTask RecursiveTask RecursiveAction
          Executors CountDownLatch TimeUnit TimeoutException ExecutionException]
        '[java.util.concurrent.atomic AtomicStampedReference AtomicMarkableReference AtomicLong]
        '[java.util.concurrent.locks StampedLock])
(defn check [what expected actual]
  (when-not (= expected actual) (throw (ex-info (str what) {:expected expected :actual actual}))))
(defmacro thrown [& body] `(try ~@body :nothing (catch Throwable e# (.getSimpleName (class e#)))))
(defn together [n f]
  (let [gate (CountDownLatch. 1) fs (mapv (fn [i] (future (.await gate) (f i))) (range n))]
    (.countDown gate) (mapv deref fs)))
(defn interrupted-while [f]
  (let [result (promise) t (Thread. (fn [] (deliver result (thrown (f)))))]
    (.start t) (Thread/sleep 40) (.interrupt t) (deref result 5000 :stuck)))
(def ms TimeUnit/MILLISECONDS)

;; StampedLock: single-threaded rules, which include the exact stamps.
(let [l (StampedLock.) o (.tryOptimisticRead l)]
  (check "stamps" [256 true false] [o (.validate l o) (.validate l 0)])
  (let [w (.writeLock l)]
    (check "write" [384 true false false 0 0 0] [w (.isWriteLocked l) (.isReadLocked l) (.validate l o) (.tryOptimisticRead l) (.tryReadLock l) (.tryWriteLock l)])
    (check "wrong unlock" ["IllegalMonitorStateException" "IllegalMonitorStateException"] [(thrown (.unlockRead l w)) (thrown (.unlockWrite l (+ w 1)))])
    (check "timeout" [0 0] [(.tryReadLock l 5 ms) (.tryWriteLock l 5 ms)])
    (let [r (.tryConvertToReadLock l w)]
      (check "downgrade" [513 1 true] [r (.getReadLockCount l) (.isReadLocked l)])
      (let [r2 (.readLock l)]
        (check "two readers" [514 0] [r2 (.tryConvertToWriteLock l r)])
        (.unlockRead l r2)
        (let [w2 (.tryConvertToWriteLock l r)]
          (check "upgrade" 640 w2)
          (check "to optimistic" [768 true] (let [o (.tryConvertToOptimisticRead l w2)] [o (.validate l o)]))))))
  (check "unlocked" [false false "IllegalMonitorStateException"] [(.tryUnlockRead l) (.tryUnlockWrite l) (thrown (.unlock l 5))])
  (check "statics" [true false true true] [(StampedLock/isWriteLockStamp 384) (StampedLock/isReadLockStamp 384) (StampedLock/isLockStamp 257) (StampedLock/isOptimisticReadStamp 256)])
  (let [many (mapv (fn [_] (.readLock l)) (range 300))]
    (check "many readers" 300 (.getReadLockCount l))
    (run! #(.unlockRead l %) many) (check "no readers" [0 false] [(.getReadLockCount l) (.isReadLocked l)]))
  (let [view (.asWriteLock l)]
    (.lock view) (check "view" [true false] [(.isWriteLocked l) (.tryLock (.asReadLock l))]) (.unlock view)
    (check "view unlock" ["IllegalMonitorStateException" "UnsupportedOperationException"] [(thrown (.unlock view)) (thrown (.newCondition view))]))
  (let [w (.writeLock l)]
    (check "interrupted lock" ["InterruptedException" "InterruptedException"] [(interrupted-while #(.readLockInterruptibly l)) (interrupted-while #(.tryWriteLock l 10 TimeUnit/SECONDS))])
    (.unlock l w)))
(let [l (StampedLock.) cells (long-array 2) torn (AtomicLong.) seen (AtomicLong.)]
  (together 8 (fn [i]
    (dotimes [k 3000]
      (if (zero? (rem (+ i k) 4))
        (let [s (.writeLock l)] (aset cells 0 (inc (aget cells 0))) (aset cells 1 (inc (aget cells 1))) (.unlockWrite l s))
        (let [s (.tryOptimisticRead l) a (aget cells 0) b (aget cells 1)]
          (if (.validate l s)
            (do (.incrementAndGet seen) (when-not (= a b) (.incrementAndGet torn)))
            (let [s (.readLock l)] (when-not (= (aget cells 0) (aget cells 1)) (.incrementAndGet torn)) (.unlockRead l s))))))))
  (check "stamped counters" [6000 6000 0 false 0] [(aget cells 0) (aget cells 1) (.get torn) (.isWriteLocked l) (.getReadLockCount l)]))

;; References with a stamp or a mark.
(let [r (AtomicStampedReference. :a 1) holder (int-array 1)]
  (check "stamped" [:a 1 :a 1] [(.getReference r) (.getStamp r) (.get r holder) (aget holder 0)])
  (check "stamped cas" [false false true [:b 2] true false 7]
    [(.compareAndSet r :a :b 2 3) (.compareAndSet r :b :c 1 2) (.compareAndSet r :a :b 1 2) [(.getReference r) (.getStamp r)]
     (.attemptStamp r :b 7) (.attemptStamp r :a 8) (.getStamp r)]))
(let [r (AtomicMarkableReference. nil false) holder (boolean-array 1)]
  (check "marked" [nil false true true true nil true]
    [(.getReference r) (.isMarked r) (.attemptMark r nil true) (.isMarked r) (.compareAndSet r nil :x true true)
     (do (.set r nil true) (.get r holder)) (aget holder 0)]))
(let [r (AtomicStampedReference. 0 0) holder-sum (atom 0)]
  (together 8 (fn [_] (dotimes [_ 1000]
    (loop [] (let [h (int-array 1) v (.get r h) s (aget h 0)] (when-not (= v s) (swap! holder-sum inc))
               (when-not (.compareAndSet r v (inc v) s (inc s)) (recur)))))))
  (check "stamped pairs" [8000 8000 0] [(.getReference r) (.getStamp r) @holder-sum]))

;; Exchanger.
(let [x (Exchanger.)]
  (check "exchange timeout" ["TimeoutException" "InterruptedException"] [(thrown (.exchange x 1 5 ms)) (interrupted-while #(.exchange x 1))])
  (check "exchange" [#{[0 1] [1 0]}] [(set (map-indexed vector (together 2 (fn [i] (.exchange x i)))))])
  ; The last thread can be left without a partner.
  (let [pairs (apply concat (together 4 (fn [i] (loop [k 0 out []]
                (let [got (if (= k 500) ::alone (try (.exchange x [i k] 300 ms) (catch TimeoutException _ ::alone)))]
                  (if (= got ::alone) out (recur (inc k) (conj out [[i k] got]))))))))]
    (check "both got the other's" (set pairs) (set (map (fn [[a b]] [b a]) pairs)))
    (check "exchanged once" [true true] [(apply distinct? (map second pairs)) (>= (count pairs) 1000)])))

;; PriorityBlockingQueue.
(let [q (PriorityBlockingQueue. 4 (comparator >))]
  (check "priority" [true 9 [9 5 1] nil nil 0] [(.addAll q [5 9 1]) (.peek q) [(.take q) (.poll q) (.remove q)] (.poll q) (.poll q 5 ms) (.size q)])
  (check "priority errors" ["NullPointerException" "ClassCastException" "NoSuchElementException" "IllegalArgumentException"]
    [(thrown (.offer q nil)) (thrown (.add (PriorityBlockingQueue.) (Object.))) (thrown (.element q)) (thrown (.drainTo q q))])
  (check "priority interrupted" "InterruptedException" (interrupted-while #(.take q)))
  (.addAll q (range 10))
  (let [out (java.util.ArrayList.) it (.iterator q)]
    (check "drain" [3 [9 8 7] 7] [(.drainTo q out 3) (vec out) (.size q)])
    (check "iterator is a copy" 10 (count (iterator-seq it)))
    (check "remove" [true false true 5] [(.remove q 4) (.remove q 99) (.contains q 5) (do (.removeIf q (reify java.util.function.Predicate (test [_ x] (= x 6)))) (.size q))])
    (check "same order" [5 3 2 1 0] (let [c (PriorityBlockingQueue. q)] (vec (repeatedly 5 #(.poll c)))))))
(dotimes [_ 3]
  (let [q (PriorityBlockingQueue. 11 (reify java.util.Comparator (compare [_ a b] (let [x (reduce + (range 3))] (compare [a x] [b x])))))]
    (together 8 (fn [i] (dotimes [k 500] (.put q (+ i (* 8 k))))))
    (check "priority order" true (= (range 4000) (repeatedly 4000 #(.poll q))))
    (let [got (together 8 (fn [i] (if (even? i) (do (dotimes [k 500] (.put q (+ i (* 8 k)))) [])
                                    (vec (repeatedly 500 #(.poll q 20 TimeUnit/SECONDS))))))]
      (check "priority handoff" [true 0] [(= (filter even? (range 4000)) (sort (apply concat got))) (.size q)]))))

;; DelayQueue.
(defn delayed [id millis]
  (let [due (+ (System/nanoTime) (* 1000000 millis))]
    (reify Delayed (getDelay [_ u] (.convert u (- due (System/nanoTime)) TimeUnit/NANOSECONDS))
      (compareTo [this o] (compare (.getDelay this TimeUnit/NANOSECONDS) (.getDelay ^Delayed o TimeUnit/NANOSECONDS)))
      (toString [_] (str id)))))
(let [q (DelayQueue.) start (System/nanoTime)]
  (.put q (delayed :late 5000)) (.put q (delayed :b 60)) (.put q (delayed :a 30))
  (check "nothing due" [nil ":a" 3 0] [(.poll q) (str (.peek q)) (.size q) (.drainTo q (java.util.ArrayList.))])
  (check "due in order" [":a" ":b" nil] [(str (.take q)) (str (.take q)) (.poll q 5 ms)])
  (check "not early" true (>= (- (System/nanoTime) start) 60000000))
  (let [waiting (future (str (.take q)))]
    (Thread/sleep 20) (.put q (delayed :new 10))
    (check "an earlier item" [":new" 1] [(deref waiting 3000 :stuck) (.size q)])))
(let [q (DelayQueue.)]
  (let [got (together 8 (fn [i] (if (even? i) (do (dotimes [k 100] (.put q (delayed (+ i (* 8 k)) (rem k 20)))) [])
                                  (mapv str (repeatedly 100 #(.poll q 20 TimeUnit/SECONDS))))))]
    (check "delayed handoff" [(set (map str (filter even? (range 800)))) 0] [(set (apply concat got)) (.size q)])))

;; LinkedTransferQueue.
(let [q (LinkedTransferQueue.)]
  (check "transfer" [false false false 0 nil] [(.tryTransfer q 1) (.tryTransfer q 1 5 ms) (.hasWaitingConsumer q) (.size q) (.poll q)])
  (check "transfer interrupted" ["InterruptedException" 0] [(interrupted-while #(.transfer q 1)) (.size q)])
  (let [c (future (.take q))]
    (while (not (.hasWaitingConsumer q)) (Thread/yield))
    (check "to a consumer" [1 true 7 0] [(.getWaitingConsumerCount q) (.tryTransfer q 7) @c (.size q)]))
  (.put q 1)
  (let [p (future (.transfer q 2) :done)]
    (while (< (.size q) 2) (Thread/yield))
    (check "waits for its own item" [1 false 2 :done] [(.take q) (realized? p) (.take q) (deref p 3000 :stuck)])))
(dotimes [_ 3]
  (let [q (LinkedTransferQueue.)
        got (together 8 (fn [i] (if (even? i) (do (dotimes [k 500] (let [x (+ i (* 8 k))] (case (int (rem k 3)) 0 (.put q x) 1 (.transfer q x) (when-not (.tryTransfer q x) (.put q x))))) [])
                                  (vec (repeatedly 500 #(.poll q 20 TimeUnit/SECONDS))))))]
    (check "transferred once" [true 0] [(= (filter even? (range 4000)) (sort (apply concat got))) (.size q)])))

;; Phaser.
(let [p (Phaser. 2)]
  (check "phaser" [0 2 0 0 1 1] [(.getPhase p) (.getRegisteredParties p) (.getArrivedParties p) (.arrive p) (.getArrivedParties p) (.getUnarrivedParties p)])
  (check "advance" [0 1 0] [(.arrive p) (.getPhase p) (.getArrivedParties p)])
  (check "register" [1 1 5] [(.register p) (.bulkRegister p 2) (.getRegisteredParties p)])
  (check "await" ["TimeoutException" 1 -1] [(thrown (.awaitAdvanceInterruptibly p 1 5 ms)) (.awaitAdvance p 0) (.awaitAdvance p -1)])
  (check "await interrupted" "InterruptedException" (interrupted-while #(.awaitAdvanceInterruptibly p 1)))
  (dotimes [_ 5] (.arriveAndDeregister p))
  (check "terminates" [true (+ 2 Integer/MIN_VALUE) (+ 2 Integer/MIN_VALUE)] [(.isTerminated p) (.getPhase p) (.arrive p)]))
(check "unregistered" ["IllegalStateException" "IllegalArgumentException" "IllegalArgumentException" "IllegalStateException"]
  [(thrown (.arrive (Phaser.))) (thrown (Phaser. -1)) (thrown (.bulkRegister (Phaser.) -1)) (thrown (.register (Phaser. 65535)))])
(let [log (atom []) p (proxy [Phaser] [1] (onAdvance [phase parties] (swap! log conj [phase parties]) (= phase 2)))]
  (check "onAdvance" [1 2 3 true [[0 1] [1 1] [2 1]]] [(.arriveAndAwaitAdvance p) (.arriveAndAwaitAdvance p) (.arriveAndAwaitAdvance p) (.isTerminated p) @log]))
(let [p (Phaser. 1)] (.forceTermination p) (check "forced" [true Integer/MIN_VALUE Integer/MIN_VALUE] [(.isTerminated p) (.getPhase p) (.register p)]))
(let [root (Phaser.) a (Phaser. root 2) b (Phaser. root)]
  (check "tree" [1 true true nil] [(.getRegisteredParties root) (identical? root (.getRoot a)) (identical? root (.getParent b)) (.getParent root)])
  (.register b)
  (check "tree parties" [2 0] [(.getRegisteredParties root) (.getPhase b)])
  (.arrive a) (.arrive b) (check "not all" 0 (.getPhase a)) (.arrive a)
  (check "tree advances" [1 1 1 0 2] [(.getPhase root) (.getPhase a) (.getPhase b) (.getArrivedParties a) (.getUnarrivedParties a)])
  (.arriveAndDeregister b) (check "leaves its parent" 1 (.getRegisteredParties root)))
(doseq [tiered [false true]]
  (let [n 8 rounds 200 root (Phaser. (if tiered 0 n)) leaves (if tiered (mapv (fn [_] (Phaser. root 2)) (range 4)) (vec (repeat 4 root)))
        arrived (long-array n) bad (AtomicLong.)]
    (together n (fn [i] (let [p (nth leaves (quot i 2))]
      (dotimes [r rounds]
        (aset arrived i (inc r))
        (.arriveAndAwaitAdvance p)
        (when-not (every? #(<= (inc r) % (+ 2 r)) (vec arrived)) (.incrementAndGet bad))))))
    (check "phases" [0 rounds] [(.get bad) (.getPhase root)])))
(let [p (Phaser. 1)]
  (together 8 (fn [_] (dotimes [_ 300] (.register p) (.arriveAndDeregister p))))
  (check "registrations" 1 (.getRegisteredParties p)))

;; ExecutorCompletionService.
(let [ex (Executors/newFixedThreadPool 4) s (ExecutorCompletionService. ex)]
  (check "nothing completed" [nil nil] [(.poll s) (.poll s 5 ms)])
  (let [fs (mapv (fn [i] (.submit s ^Callable (fn [] (Thread/sleep (rem i 5)) i))) (range 50)) done (vec (repeatedly 50 #(.take s)))]
    (check "completed" [(range 50) (set fs)] [(sort (map #(.get %) done)) (set done)]))
  (.submit s ^Callable (fn [] (throw (ex-info "no" {})))) (.submit s ^Runnable (fn []) :given)
  (check "failed" #{"ExecutionException" :given} (set (repeatedly 2 #(let [f (.take s)] (try (.get f) (catch ExecutionException _ "ExecutionException"))))))
  (.shutdown ex))

;; ThreadLocalRandom.
(let [r (ThreadLocalRandom/current)]
  (check "random" [true true "UnsupportedOperationException" "IllegalArgumentException"]
    [(every? #(<= 5 % 9) (repeatedly 200 #(.nextInt r 5 10))) (every? #(and (<= 0.0 %) (< % 1.0)) (repeatedly 200 #(.nextDouble r))) (thrown (.setSeed r 1)) (thrown (.nextInt r 0))])
  (check "every thread has its own numbers" 8000 (count (set (apply concat (together 8 (fn [_] (let [r (ThreadLocalRandom/current)] (vec (repeatedly 1000 #(.nextLong r)))))))))))

;; ForkJoinPool.
(defn fib [n] (proxy [RecursiveTask] []
  (compute [] (if (< n 2) n (let [a (fib (- n 1)) b (fib (- n 2))] (.fork a) (+ (.invoke b) (.join a)))))))
(doseq [size [1 4]]
  (let [pool (ForkJoinPool. size)]
    (check "fork and join" [610 610] [(.invoke pool (fib 15)) (.get (.submit pool (fib 15)))])
    (.shutdown pool)))
(let [cells (long-array 64) pool (ForkJoinPool. 3)
      fill (fn fill [lo hi] (proxy [RecursiveAction] [] (compute [] (if (= 1 (- hi lo)) (aset cells lo lo) (let [m (quot (+ lo hi) 2)] (ForkJoinTask/invokeAll [(fill lo m) (fill m hi)]))))))]
  (check "actions" [nil (range 64)] [(.invoke pool (fill 0 64)) (vec cells)])
  (let [bad (proxy [RecursiveTask] [] (compute [] (throw (IllegalStateException. "bad")))) t (proxy [RecursiveTask] [] (compute [] 1))]
    (check "a failed task" ["IllegalStateException" true false "bad" "ExecutionException"]
      [(thrown (.invoke bad)) (.isCompletedAbnormally bad) (.isCompletedNormally bad) (.getMessage (.getException bad)) (thrown (.get bad))])
    (check "a cancelled task" [true true "CancellationException"] [(.cancel t true) (.isCancelled t) (thrown (.join t))])))
(println "Coordination OK")
(shutdown-agents)
