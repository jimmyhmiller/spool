;; What the documentation of refs, agents, futures, reducers and seque
;; promises, with many threads at once.
(require '[clojure.core.reducers :as r])
(defn check [what expected actual]
  (when-not (= expected actual) (throw (ex-info (str what) {:expected expected :actual actual}))))
(defn all [fs] (mapv #(let [x (deref % 20000 ::stuck)] (when (= x ::stuck) (throw (Exception. "stuck"))) x) fs))
(defmacro crowd [n & body] `(all (mapv (fn [i#] (future (let [~'i i#] ~@body))) (range ~n))))
(def ^:dynamic *d* :root)

;; Transfers keep the sum, and no reader sees one half done.
(let [accounts (vec (repeatedly 6 #(ref 100))) stop (atom false)
      readers (mapv (fn [_] (future (loop [ok true n 0] (if @stop [ok (pos? n)] (recur (and ok (= 600 (dosync (reduce + (map deref accounts))))) (inc n)))))) (range 2))]
  (crowd 6 (dotimes [j 300]
             (let [from (accounts (rem (+ i j) 6)) to (accounts (rem (+ i (* 5 j) 1) 6))]
               (when-not (identical? from to) (dosync (alter from - 1) (alter to + 1))))))
  (reset! stop true)
  (check "readers" [[true true] [true true]] (all readers)) (check "sum" 600 (reduce + (map deref accounts))))
;; ensure prevents write skew: two that each look at the other's ref.
(dotimes [_ 150]
  (let [a (ref 1) b (ref 1)
        off (fn [mine other] (dosync (when (= 2 (+ (ensure mine) (ensure other))) (ref-set mine 0))))]
    (all [(future (off a b)) (future (off b a))])
    (check "skew" 1 (+ @a @b))))
;; commute applies to the value at the commit, each once.
(let [n (ref 0) log (ref []) ]
  (crowd 8 (dotimes [j 200] (dosync (commute n inc) (commute log conj [i j]))))
  (check "commute" 1600 @n) (check "log" 1600 (count (set @log)))
  (check "in order for each" true (every? (fn [i] (= (range 200) (map second (filter #(= i (first %)) @log)))) (range 8))))
;; Actions sent in a transaction go once, however often it is tried.
(let [a (agent 0) r (ref 0) tries (atom 0)]
  (crowd 8 (dotimes [_ 100] (dosync (swap! tries inc) (send a inc) (alter r inc))))
  (await a) (check "sent once" [800 800 true] [@a @r (>= @tries 800)]))
;; An agent runs one action at a time, those of a thread in order.
(let [a (agent []) busy (atom 0) worst (atom 0)]
  (crowd 6 (dotimes [j 200] ((if (even? j) send send-off) a (fn [v] (swap! worst max (swap! busy inc)) (swap! busy dec) (conj v [i j])))))
  (await a)
  (check "one at a time" 1 @worst)
  (check "in order" true (every? (fn [i] (= (range 200) (map second (filter #(= i (first %)) @a)))) (range 6))))
;; Sends in an action are held until it has ended.
(let [a (agent 0) b (agent 0)]
  (dotimes [_ 200] (send a (fn [n] (send b (fn [m] (max m @a))) (inc n))))
  (await a) (await b) (check "held" 200 @b))
;; Failures: actions wait until the restart, and the error is there.
(dotimes [_ 50]
  (let [a (agent 0) gate (promise)]
    (send-off a (fn [_] @gate (throw (IllegalStateException. "bad"))))
    (dotimes [_ 5] (send a inc))
    (deliver gate 1)
    (while (not (agent-error a)) (Thread/yield))
    (check "rejected" ["Agent is failed, needs restart" "bad"] (try (send a inc) (catch RuntimeException e [(.getMessage e) (.getMessage (.getCause e))])))
    (check "printed" true (boolean (re-find #":status :failed" (pr-str a))))
    (restart-agent a 10) (await a) (check "resumed" 15 @a)))
;; A future either runs or is canceled. Nobody gets both answers.
(dotimes [_ 200]
  (let [ran (atom 0) f (future (swap! ran inc) :done)
        c (future (future-cancel f)) canceled (first (all [c]))
        got (try @f (catch java.util.concurrent.CancellationException _ :canceled))]
    (check "one answer" (if canceled :canceled :done) got)
    (check "state" [true canceled] [(future-done? f) (future-cancelled? f)])))
;; One delivery of a promise wins, one thread realizes a delay.
(dotimes [_ 100]
  (let [p (promise) n (atom 0) d (delay (swap! n inc) (throw (Exception. "once")))
        wins (crowd 6 (some? (deliver p i))) errors (crowd 6 (try @d (catch Exception e (System/identityHashCode e))))]
    (check "one wins" 1 (count (filter true? wins)))
    (check "one error" [1 1] [@n (count (set errors))])))
;; fold gives the pieces to several threads, in order, with the bindings.
(let [v (vec (range 20000))]
  (check "order" v (r/fold 16 (r/monoid into vector) conj v))
  (check "foldcat" (map inc v) (seq (r/foldcat (r/map inc v))))
  (check "map" (reduce + v) (r/fold 100 + (fn [n k x] (+ n x)) (zipmap v v)))
  (check "bindings" #{7} (binding [*d* 7] (r/fold 1 (r/monoid into hash-set) (fn ([] #{}) ([s _] (conj s *d*))) (vec (range 100)))))
  (let [met (java.util.concurrent.CountDownLatch. 2)]
    ; Neither half can end without the other.
    (check "at once" 2 (r/fold 1 + (fn ([] 0) ([n _] (.countDown met) (if (.await met 10 java.util.concurrent.TimeUnit/SECONDS) (inc n) -9))) [1 2])))
  (check "error" "at 50" (try (r/fold 1 + (fn [n x] (if (= x 50) (throw (IllegalStateException. "at 50")) (+ n x))) (vec (range 100)))
                              (catch IllegalStateException e (.getMessage e))))
  (check "nested" 1600 (apply + (crowd 4 (r/fold 1 + (fn ([] 0) ([n k] (+ n (r/fold 1 + (fn ([] 0) ([m _] (inc m))) (vec (range 20)))))) (vec (range 20)))))))
;; seque reads ahead, but not further than it may.
(let [seen (atom 0) s (seque 5 (map (fn [i] (reset! seen i) i) (iterate inc 1)))]
  (check "first" 1 (first s)) (Thread/sleep 30)
  (check "ahead" true (<= 5 @seen 8)))
(dotimes [_ 20]
  (check "all" (range 500) (seque 3 (range 500)))
  (check "nil" [nil 1 nil] (seque 1 [nil 1 nil]))
  (check "error" [[0 1 2] "source"]
         (let [got (atom [])]
           [(try (run! #(swap! got conj %) (seque 2 (lazy-cat [0 1 2] (throw (Exception. "source"))))) (catch Exception e @got))
            (try (dorun (seque 2 (lazy-cat [0] (throw (Exception. "source"))))) (catch Exception e (.getMessage e)))])))
(check "nested seque" (range 1 101) (seque 2 (map inc (seque 2 (range 100)))))
;; Watches see each change once.
(let [a (atom 0) n (atom 0)]
  (add-watch a :k (fn [_ _ o x] (swap! n + (- x o)))) (crowd 6 (dotimes [_ 300] (swap! a inc))) (check "watch" [1800 1800] [@a @n]))
(let [a (atom 0 :validator #(<= % 100))]
  (crowd 6 (dotimes [_ 50] (try (swap! a inc) (catch IllegalStateException _)))) (check "validator" 100 @a))
(println "Coordination semantics OK")
(shutdown-agents)
