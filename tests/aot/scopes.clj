;; spool.scope: tasks end before the block, whatever happens to them.
(require '[spool.scope :as sc :refer [with-scope with-timeout fork cancel! all race pmap-n]] '[spool.fibers :as f] '[clojure.core.async :as a])
(import '[java.util.concurrent TimeoutException CancellationException])
(defn check [what expected actual]
  (when-not (= expected actual) (throw (ex-info (str what) {:expected expected :actual actual}))))
(def ^:dynamic *d* :root)
(defn error [f] (try [:value (f)] (catch Throwable e [(class e) (.getMessage e) (mapv #(.getMessage ^Throwable %) (.getSuppressed e))])))
;; Everything is checked from a plain thread, a fiber, a go block and a virtual thread.
(defn on-fiber [g] (f/join (f/spawn g)))
(defn on-go [g] (let [r (a/<!! (a/go [(try (g) (catch Throwable e e))]))] (when (instance? Throwable (r 0)) (throw (r 0))) (r 0)))
(defn on-virtual [g] (let [p (promise)] (Thread/startVirtualThread (fn [] (deliver p (try [(g)] (catch Throwable e e))))) (if (vector? @p) (first @p) (throw @p))))
(defn nap [] (Thread/sleep 60000))
(defmacro logged [log k & body] `(try ~@body (finally (Thread/sleep 1) (swap! ~log conj ~k))))
(doseq [on [#(%) on-fiber on-go on-virtual] _ (range 3)]
  (on (fn []
    (check "values" {:a 1 :b 2} (with-scope [s] (let [x (fork s 1) y (fork s (Thread/sleep 1) 2)] {:a @x :b @y})))
    (check "empty" nil (with-scope [s]))
    (check "waits" [:body #{0 1 2}] (let [log (atom #{})] [(with-scope [s] (dotimes [i 3] (fork s (Thread/sleep 2) (swap! log conj i))) :body) @log]))
    (check "bindings" [7 8] (binding [*d* 7] (with-scope [s] (let [x (fork s *d*)] (binding [*d* 8] [@x @(fork s *d*)])))))
    ;; The first failure cancels siblings and body; what fails after it is suppressed.
    (let [log (atom #{})]
      (check "failure" [Exception "first" ["late"]]
             (error #(with-scope [s]
                       (let [ready (vec (repeatedly 2 promise))]
                         (fork s (logged log :sibling (try (deliver (ready 0) 1) (nap) (catch Throwable _ (swap! log conj :caught)))))
                         (fork s (try (deliver (ready 1) 1) (nap) (finally (throw (Exception. "late")))))
                         (run! deref ready)
                         (fork s (throw (Exception. "first")))
                         (logged log :body (nap))))))
      (check "finally" #{:sibling :body} @log))
    (check "body fails" [[Exception "body" []] [:sibling]]
           (let [log (atom []) p (promise)] [(error #(with-scope [s] (fork s (logged log :sibling (deliver p 1) (nap))) @p (throw (Exception. "body")))) @log]))
    (check "deref of a failure" [Exception "x" []] (error #(with-scope [s] @(fork s (throw (Exception. "x"))))))
    (check "same exception" true (let [e (Exception. "x")] (identical? e (try (with-scope [s] (fork s (throw e)) (nap)) (catch Throwable x x)))))
    (check "still usable" 1 (deref (future 1) 1000 :no)) (Thread/sleep 0)
    ;; Deadlines.
    (check "timeout" [TimeoutException "Timed out after 3 ms" []] (error #(with-scope [s {:timeout-ms 3}] @(fork s (nap)))))
    (check "in time" 5 (with-timeout 30000 5))
    (check "with-timeout" [[TimeoutException "Timed out after 2 ms" []] [:cleaned]] (let [log (atom [])] [(error #(with-timeout 2 (logged log :cleaned (nap)))) @log]))
    (check "inner timeout" [:late :rest] (with-timeout 30000 [(try (with-timeout 1 (nap)) (catch TimeoutException _ :late)) :rest]))
    (check "outer timeout" [[TimeoutException "Timed out after 40 ms" []] #{:inner :task}]
           (let [log (atom #{})] [(error #(with-timeout 40 (logged log :inner (with-timeout 30000 (with-scope [s] (fork s (logged log :task (nap))) (nap)))))) @log]))
    ;; Tasks on their own.
    (check "cancel one" [CancellationException :else true :after]
           (with-scope [s] (let [t (fork s (nap)) e (deref t 1 :else)]
                             (cancel! t) [(first (error #(deref t))) e (realized? t) @(fork s :after)])))
    (check "cancel all" [:value #{0 1 2}] (let [log (atom #{}) ps (vec (repeatedly 3 promise))]
                                          [(with-scope [s] (dotimes [i 3] (fork s (logged log i (deliver (ps i) 1) (nap)))) (run! deref ps) (cancel! s) :value) @log]))
    (check "tasks fork" 6 (let [n (atom 0)] (with-scope [s] (fork s (dotimes [_ 5] (fork s (Thread/sleep 1) (swap! n inc))) (swap! n inc))) @n))
    (check "too late" [IllegalStateException "The scope has ended" []] (error #(sc/fork-call (with-scope [s] s) (fn []))))
    (check "options" IllegalArgumentException (first (error #(with-scope [s {:timeout 3}] 1))))
    ;; Shapes.
    (check "all" [1 2 3] (all [(fn [] (Thread/sleep 2) 1) (fn [] 2) (fn [] 3)])) (check "none" [] (all []))
    (check "all fails" [Exception "b" []] (error #(all [nap (fn [] (throw (Exception. "b")))])))
    (check "race" [:fast [:loser]] (let [log (atom []) p (promise)] [(race [#(logged log :loser (deliver p 1) (nap)) (fn [] @p :fast) #(throw (Exception. "out"))]) @log]))
    (check "race nil" nil (race [(fn [] nil) nap]))
    (check "race fails" [Exception #{"a" "b"}] (let [[c m more] (error #(race [(fn [] (throw (Exception. "a"))) (fn [] (throw (Exception. "b")))]))] [c (set (cons m more))]))
    (let [now (atom 0) most (atom 0)]
      (check "pmap-n" (mapv inc (range 50)) (pmap-n 4 (fn [x] (swap! most max (swap! now inc)) (Thread/yield) (when (zero? (rem x 9)) (Thread/sleep 1)) (swap! now dec) (inc x)) (range 50)))
      (check "bounded" true (<= 1 @most 4)))
    (check "pmap-n colls" [[11 22] [] [nil]] [(pmap-n 9 + [1 2] [10 20 30]) (pmap-n 2 inc nil) (pmap-n 2 identity [nil])])
    (check "pmap-n lazy" [Exception "3" []] (error #(pmap-n 2 (fn [x] (if (= x 3) (throw (Exception. "3")) x)) (iterate inc 0)))))))
;; A fiber that is killed from outside takes its scopes along, and no catch keeps it.
(dotimes [_ 50]
  (let [log (atom #{}) p (promise) k (Exception. "kill")
        fb (f/spawn (fn [] (try (with-scope [s] (fork s (logged log :task (deliver p 1) (nap))) (nap)) (catch Throwable _ (swap! log conj :caught))) (swap! log conj :went-on)))]
    @p (f/kill! fb k) (check "killed" [Exception "kill" []] (error #(f/join fb))) (check "cleaned" #{:task} @log)))
;; An interrupt of the owner fails the scope, and none is left behind.
(let [log (atom []) p (promise) out (promise)
      t (doto (Thread. (fn [] (deliver out [(first (error #(with-scope [s] (fork s (logged log :task (deliver p 1) (nap))) nil))) (.isInterrupted (Thread/currentThread))]))) .start)]
  @p (.interrupt t) (check "interrupt" [[InterruptedException false] [:task]] [(deref out 10000 :stuck) @log]))
(check "masked" [:rest [:body]] (let [log (atom [])] (on-fiber (fn [] (f/masked (fn [] [(try (with-scope [s]
                                                                                          (let [t (fork s (throw (Exception. "x")))]
                                                                                            (while (not (realized? t)) (Thread/sleep 1))
                                                                                            (swap! log conj :body)))
                                                                                        (catch Exception _ :rest)) @log]))))))
;; Cancelled only where they wait: whoever has begun without waiting goes on.
(dotimes [_ 60]
  (let [a (atom 0) b (atom 0) spin (fn [] (loop [i 0] (when (< i 3000) (recur (inc i)))))]
    (try (with-timeout (rand-int 3) (all (repeat 6 (fn [] (loop [] (swap! a inc) (spin) (swap! b inc) (f/yield) (recur)))))) (catch TimeoutException _))
    (check "whole steps" @a @b)))
;; A second cancellation leaves the cleanup of the first alone.
(dotimes [_ 30]
  (let [log (atom []) in (promise)
        r (error #(with-scope [outer] ; Either can be the first to fail.
                    (fork outer (with-timeout 1 (try (nap) (finally (deliver in 1) (Thread/sleep 4) (swap! log conj :cleaned)))))
                    @in (throw (Exception. "outer"))))]
    (check "cleanup" [true [:cleaned]] [(contains? #{Exception TimeoutException} (first r)) @log])))
;; Waits in a masked region stay, even if the kill meets its beginning.
(dotimes [_ 300]
  (let [c (a/chan) out (promise)
        fb (f/spawn (fn [] (f/masked (fn [] (deliver out (try (a/<!! c) (catch Throwable e e)))))))]
    (f/interrupt! fb (Exception. "stop")) (a/put! c :value)
    ; It ends before the region, or after it.
    (check "ends" [Exception "stop" []] (error #(f/join fb 10000 :stuck)))
    (when (realized? out) (check "masked wait" :value @out))))
;; Failures, timeouts and ends that meet. Nothing may be left, or lost.
(let [live (atom 0)
      task (fn task [depth] (swap! live inc)
             (try (Thread/sleep (long (rand-int 3)))
                  (when (pos? depth) (with-scope [s {:timeout-ms (rand-int 8)}] (dotimes [_ 2] (fork s (task (dec depth)))) (Thread/sleep (long (rand-int 4)))))
                  (when (zero? (rand-int 6)) (throw (Exception. "random")))
                  (finally (swap! live dec))))
      one (fn [] (try (with-scope [s {:timeout-ms (rand-int 10)}] (dotimes [_ 4] (fork s (task 2))) :ok) (catch TimeoutException _ :timeout) (catch Exception e (keyword (.getMessage e)))))]
  (let [rs (vec (concat (mapcat deref (doall (for [_ (range 4)] (future (vec (repeatedly 40 one)))))) (all (repeat 100 one))))]
    (check "none left" 0 @live) (check "outcomes" true (every? #{:ok :timeout :random} rs)))
  (check "no stray interrupt" false (Thread/interrupted)))
(check "many" 20000 (count (all (repeat 20000 (fn [] (Thread/sleep 1) 1)))))
(println "Scopes OK")
(shutdown-agents)
