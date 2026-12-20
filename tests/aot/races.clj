(ns races
  (:import [java.util ArrayList]
           [java.util.concurrent ConcurrentHashMap CountDownLatch LinkedBlockingQueue]
           [java.util.concurrent.atomic AtomicLong AtomicLongArray AtomicReference DoubleAdder LongAccumulator LongAdder]
           [java.util.concurrent.locks ReentrantLock]))

;; Threads run Clojure code at the same time here. Each part shares one
;; kind of state between them and checks what has to hold for any order.
(def threads 8)
(defn together [f]
  (let [gate (CountDownLatch. 1)
        fs (mapv (fn [i] (future (.await gate) (f i))) (range threads))]
    (.countDown gate)
    (mapv deref fs)))

;; A lazy sequence runs its producer once, and everybody sees one result.
(dotimes [_ 60]
  (let [runs (AtomicLong.)
        tick (fn [x] (.incrementAndGet runs) (str x))
        step (fn step [i] (lazy-seq (when (< i 100) (.incrementAndGet runs) (cons (str i) (step (inc i))))))
        a (map tick (range 300)) b (step 0)
        rs (together (fn [_] [(vec a) (vec b)]))]
    (assert (apply = [(mapv str (range 300)) (mapv str (range 100))] rs))
    (assert (apply identical? (map #(nth (first %) 299) (take 2 rs))))
    (assert (every? #(identical? (nth (second (first rs)) 50) (nth (second %) 50)) rs))
    (assert (= 400 (.get runs)))))
(dotimes [_ 200]
  (let [runs (atom 0) d (delay (swap! runs inc) (Object.))
        rs (together (fn [_] @d))]
    (assert (every? #(identical? (first rs) %) rs))
    (assert (= 1 @runs))))
(dotimes [_ 100]
  (let [it (iterate #(* 2 %) 1N) cy (cycle (map inc (range 7)))
        rs (together (fn [_] [(vec (take 80 it)) (vec (take 50 cy))]))]
    (assert (apply = [(vec (reductions * 1N (repeat 79 2))) (mapv #(inc (mod % 7)) (range 50))] rs))))
(let [failing (map (fn [x] (if (= x 40) (throw (IllegalStateException. "forty")) x)) (iterate inc 0))
      rs (together (fn [_] (try (dorun (take 50 failing)) :no (catch IllegalStateException e (.getMessage e)))))]
  ;; The JVM's map forgets its input after an error, so a retry can end early.
  (assert (contains? (set rs) "forty")))

;; Atoms
(let [a (atom 0) m (atom {}) c (atom 0) pairs (atom [])]
  (together (fn [i]
              (dotimes [k 5000]
                (swap! a inc)
                (swap! m assoc [i (mod k 50)] k)
                (loop [] (let [x @c] (when-not (compare-and-set! c x (inc x)) (recur)))))
              (dotimes [_ 100] (let [[old new] (swap-vals! a inc)] (assert (= (inc old) new)) (swap! pairs conj old)))))
  (assert (= (* threads 5100) @a))
  (assert (= (* threads 5000) @c))
  (assert (= (* threads 50) (count @m)))
  (assert (= (count @pairs) (count (set @pairs)))))

;; Names are interned once.
(dotimes [k 50]
  (let [rs (together (fn [_] (mapv #(keyword (str "race" k) (str "n" %)) (range 200))))]
    (assert (every? (fn [r] (every? true? (map identical? (first rs) r))) rs))))

;; Method caches, while types and methods come and go.
(defprotocol Shape (area [x]) (label [x]))
(deftype Square [s] Shape (area [_] (* s s)) (label [_] :square))
(defrecord Circle [r] Shape (area [_] (* 3 r r)) (label [_] :circle))
(defmulti kind class)
(defmethod kind :default [_] :other)
(defmethod kind Long [_] :long)
(defmethod kind String [_] :string)
(let [stop (atom false)
      changer (future (loop [i 0]
                        (if @stop i
                            (do (extend-protocol Shape java.util.Date (area [_] i) (label [_] :date))
                                (defmethod kind java.util.Date [_] :date)
                                (recur (inc i))))))
      xs [(Square. 3) (->Circle 2) (reify Shape (area [_] 5) (label [_] :reified))]]
  (extend-protocol Shape String (area [x] (count x)) (label [_] :text) Long (area [x] x) (label [_] :long))
  (together (fn [_]
              (dotimes [_ 3000]
                (assert (= [9 12 5 3 7] (mapv area (into xs ["abc" 7]))))
                (assert (= [:square :circle :reified :text :long] (mapv label (into xs ["abc" 7]))))
                (assert (= [:long :string :other] (mapv kind [1 "a" :k])))
                (assert (= [true false] (mapv #(instance? CharSequence %) ["a" 1]))))))
  (reset! stop true)
  (assert (pos? @changer)))

;; A pattern is shared, its scratch space is not.
(let [p #"(\d+)-(\w+)" q #"^(a|b|ab)*c$"]
  (together (fn [i]
              (dotimes [k 2000]
                (let [s (str "x " (* i k) "-w" k " y")]
                  (assert (= [(str (* i k) "-w" k) (str (* i k)) (str "w" k)] (re-find p s))))
                (assert (re-matches q "ababbac"))
                (assert (nil? (re-matches q "ababbad")))))))

;; StringBuffer and StringWriter are atomic, and StringBuilder at least
;; stays in one piece.
(let [b (StringBuffer.) w (java.io.StringWriter.) loose (StringBuilder.)]
  (together (fn [i]
              (dotimes [k 3000]
                (.append b "ab") (.append b \c) (.write w "xyz")
                (.append loose "0123456789") (.append loose \u00e9)
                (when (zero? (mod k 100)) (.toString b) (.toString loose) (.setLength loose 0)))))
  (assert (= (* 9000 threads) (.length b)))
  (assert (= {\a (* 3000 threads) \b (* 3000 threads) \c (* 3000 threads)} (frequencies (str b))))
  (assert (= (apply str (repeat (* 3000 threads) "xyz")) (str w))))

;; Each thread has its own bindings and its own output.
(def ^:dynamic *who* nil)
(let [rs (together (fn [i]
                     (binding [*who* i]
                       (with-out-str (dotimes [_ 500] (assert (= i *who*)) (print *who*))))))]
  (assert (= (mapv #(apply str (repeat 500 %)) (range threads)) rs)))

;; Transactions keep the sum.
(let [accounts (vec (repeatedly 10 #(ref 100)))]
  (together (fn [i]
              (dotimes [k 300]
                (let [a (accounts (mod (+ i k) 10)) b (accounts (mod (* 7 (inc k)) 10))]
                  (if (= 0 (mod k 10))
                    (assert (= 1000 (dosync (reduce + (map deref accounts)))))
                    (dosync (alter a dec) (alter b inc)))))))
  (assert (= 1000 (reduce + (map deref accounts)))))
(let [a (agent 0)]
  (together (fn [_] (dotimes [_ 500] (send a inc))))
  (await a)
  (assert (= (* 500 threads) @a)))

;; Monitors and host collections
(let [l (ArrayList.) n (volatile! 0) lock (Object.) chm (ConcurrentHashMap.) q (LinkedBlockingQueue.)]
  (together (fn [i]
              (dotimes [k 1000]
                (locking lock (vswap! n inc) (.add l k))
                (.merge chm (mod k 10) 1 (reify java.util.function.BiFunction (apply [_ x y] (+ x y))))
                (.put q [i k]))))
  (assert (= (* 1000 threads) @n (.size l) (.size q)))
  (assert (= (repeat 10 (* 100 threads)) (map #(.get chm %) (range 10)))))

;; Collections run while all threads allocate, publish and drop structures.
(let [shared (atom nil) slots (object-array 64)]
  (together (fn [i]
              (loop [k 0 mine []]
                (when (< k 20000)
                  (let [x {:id k :name (str i "/" k) :tags [i k (inc k)]}
                        other @shared seen (aget slots (mod (* 31 k) 64))]
                    (when other (assert (= (:id other) (second (:tags other)))))
                    (when seen (assert (= (:name seen) (str (first (:tags seen)) "/" (:id seen)))))
                    (reset! shared x)
                    (aset slots (mod k 64) x)
                    (recur (inc k) (if (< (count mine) 200) (conj mine x) [])))))))
  (dotimes [_ 3] (System/gc))
  (assert (every? map? slots)))
;; A function that computes a new value from the old one takes a while, and
;; no update may be lost in the meantime.
(defn slow-inc [x] (let [y (reduce + (range 20))] (+ x 1 (- y y))))
(def root 0)
(let [n (* 500 threads)
      a (atom nil :meta {:n 0}) r (ref 0) c (ref 0) box (AtomicReference. 0)
      m (ConcurrentHashMap.) made (AtomicLong.) seen (atom 0) watched (atom 0)
      adder (LongAdder.) real (DoubleAdder.) cells (AtomicLongArray. 3)
      most (LongAccumulator. (reify java.util.function.LongBinaryOperator (applyAsLong [_ x y] (max x y))) -1)
      lock (ReentrantLock.) held (volatile! 0)]
  (add-watch watched :sum (fn [_ _ old new] (swap! seen + (- new old))))
  (together (fn [i]
              (dotimes [k 500]
                (alter-var-root #'root slow-inc)
                (alter-meta! #'root update :n (fnil slow-inc 0))
                (alter-meta! a update :n slow-inc)
                (dosync (alter r slow-inc) (commute c slow-inc))
                (.updateAndGet box (reify java.util.function.UnaryOperator (apply [_ x] (slow-inc x))))
                (.computeIfAbsent m k (reify java.util.function.Function (apply [_ x] (.incrementAndGet made) (slow-inc x))))
                (.compute m :sum (reify java.util.function.BiFunction (apply [_ _ x] (slow-inc (or x 0)))))
                (swap! watched slow-inc)
                (.increment adder) (.add real 0.5) (.incrementAndGet cells 1) (.accumulate most (+ k (* 500 i)))
                (.lock lock)
                (try (vswap! held slow-inc) (finally (.unlock lock))))))
  (assert (= n root (:n (meta #'root)) (:n (meta a)) @r @c (.get box) (.get m :sum) @watched @seen @held))
  (assert (= 500 (.get made)))
  (assert (= [n (* 0.5 n) n (dec n)] [(.sum adder) (.sum real) (.get cells 1) (.get most)])))
;; Specialized loops and recursive functions, next to threads that collect.
;; None of them may wait for the end of a long computation.
(defn total ^long [^longs a ^long rounds]
  (loop [r 0 i 0 sum 0]
    (cond (= r rounds) sum
          (= i (alength a)) (recur (inc r) 0 sum)
          :else (recur r (inc i) (+ sum (aget a i))))))
(defn fib [n] (if (< n 2) n (+ (fib (- n 1)) (fib (- n 2)))))
(defrecord Node [left right])
(defn tree [n] (if (zero? n) (->Node nil nil) (->Node (tree (dec n)) (tree (dec n)))))
(defn size [t] (if (nil? (:left t)) 1 (+ 1 (+ (size (:left t)) (size (:right t))))))
(let [a (long-array (range 1000)) v (vec (range 5000)) busy (atom 4)
      work (fn [f] (let [r (f)] (swap! busy dec) r))
      pauses (atom 0)
      rs (together
          (fn [i]
            (case (int i)
              0 (work #(total a 200000))
              1 (work #(fib 36))
              2 (work #(size (tree 18)))
              3 (work #(loop [k 0 t 0] (if (< k 4000) (recur (inc k) (+ t (reduce (fn [x y] (+ x y)) 0 v))) t)))
              (while (pos? @busy)
                (let [start (System/nanoTime)]
                  (System/gc)
                  (swap! pauses max (- (System/nanoTime) start))
                  (Thread/sleep 20))))))]
  (assert (= [99900000000 14930352 524287 49990000000] (take 4 rs)))
  (when (System/getenv "SHOW_PAUSES") (println "longest" (/ @pauses 1e6) "ms"))
  (assert (< @pauses 1000000000)))
;; Errors in one thread stay there.
(let [rs (together (fn [i]
                     (dotimes [k 2000]
                       (assert (= [i k] (try (throw (ex-info "x" {:at [i k]}))
                                             (catch clojure.lang.ExceptionInfo e (:at (ex-data e)))))))
                     i))]
  (assert (= (range threads) rs)))
(shutdown-agents)
(println "Races OK")
