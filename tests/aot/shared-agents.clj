;; Order, errors and waiting with agents used by several threads.
(defn check [nm ok & info] (when-not ok (throw (ex-info (str "Failed: " nm) {:info (vec info)}))))
(dotimes [_ 5]
 (let [a (agent 0) fs (mapv (fn [_] (future (dotimes [_ 5000] (send a inc)) (await a) @a)) (range 8))]
  (check "waited for own sends" (every? #(>= % 5000) (map deref fs)))
  (await a) (check "all sends" (= 40000 @a) @a))
 (let [a (agent []) ] (dotimes [i 1000] ((if (odd? i) send send-off) a conj i)) (await a) (check "order" (= (range 1000) @a)))
 (let [as (mapv agent (range 100)) ring (fn f [n] (when (pos? n) (send (rand-nth as) (fn [x] (f (dec n)) (inc x)))))]
  (dotimes [_ 100] (ring 10)) (loop [k 0] (when (and (< k 2000) (not= (+ 4950 1000) (reduce + (map deref as)))) (Thread/sleep 1) (recur (inc k))))
  (check "nested sends" (= 5950 (reduce + (map deref as))))))
(let [a (agent 0) gate (promise)]
 (send a (fn [x] @gate x)) (dotimes [_ 3] (send a inc))
 (Thread/sleep 50) (check "queue count" (= 4 (.getQueueCount ^clojure.lang.Agent a)) (.getQueueCount ^clojure.lang.Agent a))
 (check "await-for times out" (false? (await-for 30 a))) (deliver gate 1) (check "await-for" (true? (await-for 5000 a))) (check "value" (= 3 @a)))
(let [a (agent 1) gate (promise)]
 (send a (fn [x] @gate (/ x 0))) (send a inc) (send a inc) (deliver gate 1) (Thread/sleep 100)
 (check "failed" (instance? ArithmeticException (agent-error a)) (agent-error a))
 (check "send to failed" (= "Agent is failed, needs restart" (try (send a inc) (catch RuntimeException e (.getMessage e)))))
 (check "await failed" (= :ex (try (await a) (catch Exception e :ex))))
 (restart-agent a 10) (await a) (check "restarted" (= 12 @a) @a))
(let [a (agent 1 :error-mode :fail)] (send a (fn [_] (Thread/sleep 50) (throw (Exception. "x")))) (send a inc) (Thread/sleep 100) (restart-agent a 5 :clear-actions true) (await a) (check "cleared" (= 5 @a) @a))
(let [log (atom []) a (agent 1 :error-handler (fn [ag e] (swap! log conj (.getMessage ^Throwable e))))]
 (send a (fn [_] (throw (Exception. "boom")))) (send a inc) (await a) (check "handler continues" (= [["boom"] 2] [@log @a]) @log @a))
(let [a (agent 0) r (ref 0)] (dosync (alter r inc) (send a + 5)) (await a) (check "sent by transaction" (= 5 @a))
 (try (dosync (send a + 5) (throw (Exception. "no"))) (catch Exception _)) (Thread/sleep 20) (check "not sent by aborted" (= 5 @a)))
(let [a (agent 0) seen (atom [])] (add-watch a :k (fn [_ _ o n] (swap! seen conj [o n]))) (send a inc) (send a inc) (await a) (check "watch" (= [[0 1] [1 2]] @seen)))
(let [a (agent 1 :validator pos?)] (send a -) (Thread/sleep 50) (check "validator" (and (= 1 @a) (instance? IllegalStateException (agent-error a)))))
(let [a (agent nil)] (send a (fn [_] *agent*)) (await a) (check "*agent*" (identical? a @a)))
(let [as (mapv (fn [_] (agent 0)) (range 8))]
  (run! deref (mapv (fn [a] (future (dotimes [_ 20000] (send a inc)) (await a))) as))
  (check "separate agents" (every? #(= 20000 @%) as)))
(println "Shared agents OK")
(shutdown-agents)
