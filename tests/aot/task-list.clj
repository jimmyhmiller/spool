;; spool.inspect-tasks: what every task does, while everything goes on.
(ns task-list
  (:require [spool.inspect-tasks :as it] [spool.fibers :as f] [spool.scope :as sc] [clojure.core.async :as a]))
(defn check [what expected actual]
  (when-not (= expected actual) (throw (ex-info (str what) {:expected expected :actual actual}))))
(defn find-task [pred] (loop [n 0] (or (first (filter pred (it/tasks {:frames true}))) (if (< n 5000) (do (Thread/sleep 1) (recur (inc n))) (throw (ex-info "no such task" {:tasks (it/tasks)}))))))
(defn waits-for [x] (fn [t] (let [w (:waits-on t)] (or (identical? x (:object w)) (some #(identical? x (:channel %)) (:operations w))))))
(defn deep [c n] (if (zero? n) (a/<! c) (let [x (deep c (dec n))] [x])))
;; A cheap go block, one that waits in a call, alts!, and io-thread.
(let [c (a/chan) d (a/chan) e (a/chan) g (a/chan 1)
      _ (a/>!! g 0)
      cheap (a/go (let [x (a/<! c)] [:got x])) nested (a/go (deep d 3)) many (a/go (a/alts! [e [g 1]])) io (a/io-thread (a/<!! d))]
  (let [t (find-task (waits-for c))]
    (check "cheap" [:go :waiting :channel [:take] []] [(:kind t) (:state t) (:kind (:waits-on t)) (mapv :operation (:operations (:waits-on t))) (:frames t)])
    (check "place" ["task-list.clj" "task-list.clj"] [(:file (:started t)) (:file (:at t))])
    (check "one" (:id t) (:id (it/task (:id t)))))
  (let [t (find-task #(and (= :go (:kind %)) ((waits-for d) %)))]
    (check "nested" 4 (count (filter #(= "task-list/deep" (:function %)) (:frames t)))))
  (let [t (find-task (waits-for e))]
    (check "alts" {e :take g :put} (into {} (map (juxt :channel :operation)) (:operations (:waits-on t)))))
  (find-task #(and (= :io-thread (:kind %)) ((waits-for d) %)))
  (let [by (into {} (map (juxt :channel identity)) (it/waited-channels))]
    (check "takers" [1 2 1 0] (mapv #(count (:takers (by %))) [c d e g]) ) (check "putters" 1 (count (:putters (by g)))) (check "buffer" {:count 1 :capacity 1} (:buffer (by g))))
  (run! a/close! [c d e g]) (run! a/<!! [cheap nested many io])
  (check "gone" [] (filter (some-fn (waits-for c) (waits-for d) (waits-for e)) (it/tasks))))
;; Threads and fibers, with what else one can wait for.
(let [p (promise) o (Object.) held (promise) go-on (promise) q (java.util.concurrent.LinkedBlockingQueue.)
      holder (Thread. (fn [] (locking o (deliver held 1) @go-on)) "holder") blocked (Thread. (fn [] @held (locking o 1)) "blocked")
      sleeper (f/spawn (fn [] (Thread/sleep 60000))) waiter (f/spawn (fn [] @p)) lazy (Thread. (fn [] (.take q)) "queue")
      virtual (Thread/startVirtualThread (fn [] @p)) fut (future @p)
      busy (atom true) runner (Thread. (fn [] (while @busy)) "busy")]
  (run! #(.start ^Thread %) [holder blocked lazy runner])
  (let [t (find-task #(and (= "blocked" (:name %)) (= :blocked (:state %))))] (check "monitor" [:thread :monitor true] [(:kind t) (:kind (:waits-on t)) (identical? o (:object (:waits-on t)))]))
  (check "sleep" :sleep (:kind (:waits-on (find-task #(and (identical? sleeper (:fiber %)) (:waits-on %))))))
  (check "promise" [:fiber :object] ((juxt :kind (comp :kind :waits-on)) (find-task #(and (identical? waiter (:fiber %)) ((waits-for p) %)))))
  (check "virtual" :virtual-thread (:kind (find-task #(and (identical? virtual (:thread %)) ((waits-for p) %)))))
  (find-task #(and (= :thread (:kind %)) ((waits-for p) %)))
  (check "queue" :other (:kind (:waits-on (find-task #(and (= "queue" (:name %)) (:waits-on %))))))
  (check "busy" [:running nil] ((juxt :state :waits-on) (find-task #(= "busy" (:name %)))))
  (let [me (first (filter #(identical? (Thread/currentThread) (:thread %)) (it/tasks {:frames true})))]
    (check "caller" [:running true] [(:state me) (pos? (count (:frames me)))]))
  (reset! busy false) (deliver go-on 1) (deliver p 1) (.put q 1) (f/kill! sleeper (Exception. "end"))
  (run! #(.join ^Thread %) [holder blocked lazy runner virtual]) (check "future" 1 @fut) (f/join waiter)
  (check "ended" nil (it/task (.getId ^Thread holder))))
;; At any time: tasks come and go, wait, fail, are cancelled, and collect.
(let [stop (atom false) c (a/chan 2) d (a/chan) o (Object.)
      relay (a/go-loop [n 0] (if-some [x (a/<! c)] (do (a/>! d x) (recur (inc n))) (do (a/close! d) n)))
      sink (a/go (reduce (fn [n _] (inc n)) 0 (take-while some? (repeatedly #(a/<! d)))))
      sources (mapv (fn [_] (a/thread (dotimes [i 1500] (a/>!! c i)))) (range 2))
      churn (mapv (fn [_] (future (while (not @stop) (try (sc/with-timeout (rand-int 3) (sc/all (repeat 10 #(locking o (vec (range 100)) (Thread/sleep (long (rand-int 2))))))) (catch java.util.concurrent.TimeoutException _))))) (range 2))
      looks (mapv (fn [frames] (future (loop [n 0 seen 0] (if @stop [n seen] (recur (inc n) (+ seen (count (it/tasks {:frames frames})) (count (it/waited-channels)))))))) [true false])]
  (run! a/<!! sources) (Thread/sleep 100) (a/close! c)
  (check "all relayed" [3000 3000] [(a/<!! relay) (a/<!! sink)])
  (reset! stop true) (run! deref churn)
  (check "looked" true (every? (fn [[n seen]] (and (< 3 n) (< n seen))) (map deref looks))))
;; Many.
(let [c (a/chan) p (promise) n 3000 blocks (doall (concat (for [_ (range 1000)] (a/go (a/<! c))) (for [_ (range (- n 1000))] (a/go ((fn [] @p))))))]
  (loop [i 0] (let [k (count (filter (some-fn (waits-for c) (waits-for p)) (it/tasks)))] (when (< k n) (when (> i 2000) (throw (ex-info "missing" {:seen k}))) (Thread/sleep 1) (recur (inc i)))))
  (check "with frames" n (count (filter #(= :go (:kind %)) (it/tasks {:frames true}))))
  (a/close! c) (deliver p 1) (run! a/<!! blocks))
(println "Task list OK")
(shutdown-agents)
