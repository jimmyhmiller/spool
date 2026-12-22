;; What libraries build on: buffers, handlers and ports of their own, the
;; state of channels, and what happens when transducers fail or stop. The
;; same program passes on the JVM with core.async itself.
(ns async-protocols
  (:require [clojure.core.async :as a :refer [<!! >!! chan close! go go-loop poll! offer! put! take! alts!! thread timeout]]
            [clojure.core.async.impl.protocols :as impl]
            [clojure.core.async.impl.buffers :as buffers]
            [clojure.core.async.impl.channels :as channels]
            [clojure.core.async.impl.dispatch :as dispatch]
            [clojure.core.async.impl.timers :as timers]
            [clojure.core.async.impl.mutex :as mutex]
            [clojure.datafy :refer [datafy]])
  (:import [java.util.concurrent.locks Lock]))
(defn check [what expected actual]
  (when-not (= expected actual) (throw (ex-info (str what) {:expected expected :actual actual}))))
(defmacro thrown [& body] `(try ~@body :nothing (catch Throwable e# (.getSimpleName (class e#)))))
(defn soon [c] (let [[v p] (alts!! [c (timeout 5000)])] (if (= p c) v :stuck)))

;; A buffer that hands out the greatest item first, and logs its end.
(deftype Greatest [items n log]
  impl/Buffer
  (full? [_] (>= (count @items) n))
  (remove! [_] (let [x (first (rseq @items))] (swap! items disj x) x))
  (add!* [this x] (swap! items conj x) this)
  (close-buf! [_] (swap! log conj :closed))
  impl/Capacity
  (capacity [_] n)
  clojure.lang.Counted
  (count [_] (count @items)))
(defn greatest [n log] (Greatest. (atom (sorted-set)) n log))
(let [log (atom []) b (greatest 3 log) c (chan b)]
  (check "puts" [true true true nil] (mapv #(offer! c %) [2 9 4 5]))
  (check "full" [3 true] [(count b) (impl/full? b)])
  (check "greatest first" [9 4 2 nil] (vec (repeatedly 4 #(poll! c))))
  (let [p (thread (dotimes [i 200] (>!! c i)) (close! c) :done)
        got (loop [xs []] (if-some [x (<!! c)] (recur (conj xs x)) xs))]
    (check "all of them" [(range 200) :done] [(sort got) (soon p)]))
  (check "closed once" [:closed] (do (close! c) @log)))
(let [c (chan (greatest 3 (atom [])) (comp (filter odd?) (map inc)))]
  (check "transducer" [true true true true] (mapv #(offer! c %) [1 2 3 4]))
  (check "transduced" [4 2 nil] [(poll! c) (poll! c) (poll! c)]))
(check "blocking" [false true true true]
  (mapv a/unblocking-buffer? [(a/buffer 1) (a/dropping-buffer 1) (a/sliding-buffer 1) (buffers/promise-buffer)]))
(deftype Drain [] impl/UnblockingBuffer impl/Buffer (full? [_] false) (remove! [_] nil) (add!* [b _] b) (close-buf! [_])
  clojure.lang.Counted (count [_] 0))
(check "own unblocking" [true true true] [(a/unblocking-buffer? (Drain.)) (>!! (chan (Drain.)) 1) (nil? (poll! (chan (Drain.))))])
(check "native buffer" [true true false [:a] 1 2]
  (let [b (a/buffer 2)] (impl/add! b :a) (impl/add! b :b)
    [(satisfies? impl/Buffer b) (impl/full? b) (instance? clojure.lang.IFn b) [(impl/remove! b)] (count b) (impl/capacity b)]))

;; Reified ports: the handler reaches a native channel in the end.
(defn doubling [ch]
  (reify
    impl/ReadPort (take! [_ h] (impl/take! ch h))
    impl/WritePort (put! [_ v h] (impl/put! ch (* 2 v) h))
    impl/Channel (close! [_] (impl/close! ch)) (closed? [_] (impl/closed? ch))))
(let [c (chan 1) d (doubling c)]
  (check "offer" [true nil] [(offer! d 1) (offer! d 2)])
  (check "poll" [2 nil] [(poll! d) (poll! d)])
  (check "alts" [[true d] [10 d]] [(alts!! [[d 5] (chan)]) (alts!! [(chan) d])])
  (let [t (thread (alts!! [(chan) d]))] (Thread/sleep 5) (put! d 7) (check "pending alts" [14 d] (soon t)))
  (check "default" [:none :default] (alts!! [d] :default :none))
  (let [t (thread (<!! d))] (Thread/sleep 5) (close! d) (check "close" [:end true] [(or (soon t) :end) (impl/closed? c)])))
(let [c (chan) sum (atom 0) ports (mapv doubling (repeat 4 c)) gate (promise)
      takers (mapv (fn [p] (go-loop [] (when-some [[v] (a/alts! [p])] (when v (swap! sum + v) (recur))))) ports)
      putters (mapv (fn [p] (thread (dotimes [i 500] (alts!! [[p i]])))) ports)]
  (run! soon putters) (close! c) (run! soon takers)
  (check "through ports" (* 4 2 (reduce + (range 500))) @sum))
;; A handler that is not active any more loses nothing.
(let [c (chan) dead (reify Lock (lock [_]) (unlock [_]) impl/Handler (active? [_] false) (blockable? [_] true) (lock-id [_] 1) (commit [_] (throw (Error. "committed"))))]
  (impl/take! c dead)
  (let [t (thread (>!! c :kept))] (check "withdrawn" [:kept true] [(soon c) (soon t)])))
;; A callback marked on-caller runs on the thread that completes the operation.
(let [c (chan) on (promise)
      h (reify Lock (lock [_]) (unlock [_]) impl/Handler (active? [_] true) (blockable? [_] true) (lock-id [_] 0)
          (commit [_] (with-meta (fn [v] (deliver on [v (Thread/currentThread)])) {:on-caller? true})))]
  (impl/take! c h) (>!! c 1)
  (check "on caller" [1 (Thread/currentThread)] (deref on 5000 :stuck)))

;; Errors in a transducer are for the handler, or else for the thread.
(let [seen (promise) t (thread
                         (.setUncaughtExceptionHandler (Thread/currentThread) (reify Thread$UncaughtExceptionHandler (uncaughtException [_ _ e] (deliver seen e))))
                         (let [c (chan 2 (map #(/ 6 %)))] [(>!! c 0) (>!! c 3) (<!! c)]))]
  (check "dropped" [true true 2] (soon t)) (check "reported" ArithmeticException (class (deref seen 5000 nil))))
(let [c (chan 2 (map #(/ 6 %)) (fn [e] (when (instance? ArithmeticException e) :bad)))]
  (check "handled" [true true :bad 2] [(>!! c 0) (>!! c 3) (<!! c) (<!! c)]))
;; Enough: what waits to put succeeds and is lost.
(let [c (chan 1 (take 2)) ps (mapv #(thread (>!! c %)) (range 5))]
  (Thread/sleep 20)
  (check "taken" [2 nil] [(count (filterv number? [(soon c) (soon c)])) (soon c)])
  (check "released" true (every? boolean? (map soon ps)))
  (check "closed" [false true] [(>!! c 9) (impl/closed? c)]))
(let [c (chan 1 (partition-all 3))] (dotimes [i 3] (>!! c i)) (check "part" [0 1 2] (<!! c)) (>!! c 7) (close! c) (check "rest" [[7] nil] [(<!! c) (<!! c)]))

(check "asserts" ["AssertionError" "AssertionError" "AssertionError" "IllegalArgumentException" "AssertionError"]
  [(thrown (a/buffer 0)) (thrown (chan 0)) (thrown (chan nil (map inc))) (thrown (>!! (chan 1) nil)) (thrown (alts!! [[(chan 1) nil]]))])
(let [c (chan 3)] (>!! c 1)
  (check "datafy" '{:put-count 0 :take-count 0 :closed? false :buffer {:type FixedBuffer :count 1 :capacity 3}} (datafy c)))
(let [c (chan)] (put! c 1) (put! c 2) (check "datafy pending" {:put-count 2 :take-count 0 :closed? false} (datafy c)))
(let [f (dispatch/counted-thread-factory "n-%d" true {:init-fn (fn [])}) t (.newThread ^java.util.concurrent.ThreadFactory f (fn []))]
  (check "factory" ["n-1" true] [(.getName t) (.isDaemon t)]))
(let [p (promise)] (dispatch/run #(deliver p :ran)) (check "run" :ran (deref p 5000 :stuck)))
(let [m (mutex/mutex)] (.lock ^Lock m) (.unlock ^Lock m))
(check "timer" nil (<!! (timers/timeout 1)))
(check "box" 5 @(channels/box 5))
;; The old operators are ports on the same channel, without a copy between.
(let [c (chan 1) m (a/map< inc c) f (a/filter> odd? c)]
  (check "map<" [true true 4 nil] [(>!! f 2) (>!! f 3) (<!! m) (poll! c)])
  (check "map>" [true 6] [(>!! (a/map> #(* 2 %) c) 3) (<!! c)]))
(println "Async protocols OK")
(shutdown-agents)
