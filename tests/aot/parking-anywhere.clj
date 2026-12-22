;; A go block parks wherever it waits, in whatever calls it is. The
;; JVM can only do this for what is written in the go block itself.
(require '[clojure.core.async :as a :refer [<! >! <!! >!! go chan close! timeout alts!]] '[clojure.string :as str] '[spool.fibers :as f])
(import '[java.util.concurrent Callable ConcurrentHashMap Semaphore] '[java.util.function Function])
(f/set-carrier-count! 2)
(defn check [what expected actual]
  (when-not (= expected actual) (throw (ex-info (str what) {:expected expected :actual actual}))))
(defn soon [c] (let [[v p] (a/alts!! [c (timeout 10000)])] (if (= p c) v :stuck)))
;; A value that is there only after the block had to wait for it.
(defn later [x] (let [c (chan)] (go (<! (timeout 1)) (>! c x)) c))
(defn src [] (mapv later (range 5)))
(def ^:dynamic *d* 1)
(deftype Slow [c])
(defmethod print-method Slow [x ^java.io.Writer w] (.write w (str (<! (.-c ^Slow x)))))
(defn deep [n] (if (pos? n) (inc (deep (dec n))) (<! (later 0))))
(defmacro parks [& pairs]
  `(do ~@(for [[expected body] (partition 2 pairs)]
           `(let [c# (go (try ~body (catch Throwable e# [:threw (str e#)])))] (check '~body ~expected (soon c#))))))
(dotimes [_ 5]
  (parks
   3 ((fn [] (+ (<! (later 1)) (<! (later 2)))))
   [0 1 2 3 4] (vec (for [c (src)] (<! c)))
   ;; the sequence is realized later, by who reads it
   [0 1 2 3 4] (for [c (src)] (<! c))
   [0 1 2 3 4] (let [s (atom [])] (doseq [c (src)] (swap! s conj (<! c))) @s)
   [0 1 2 3 4] (doall (map #(<! %) (src)))
   [0 1 2 3 4] (mapv <! (src))
   [0 1 2 3 4] (into [] (map <!) (src))
   10 (reduce (fn [n c] (+ n (<! c))) 0 (src))
   [1 2 3] (let [s (atom [])]
             (try (swap! s conj (<! (later 1))) (throw (ex-info "x" {}))
                  (catch Exception _ (swap! s conj (<! (later 2))))
                  (finally (swap! s conj (<! (later 3)))))
             @s)
   [2 2 1] (conj (binding [*d* 2] (<! (timeout 1)) [*d* ((fn [] (<! (timeout 1)) *d*))]) *d*)
   :locked (let [o (Object.)] (locking o (<! (later :locked))))
   [1 2 3] (sort (fn [x y] (<! (timeout 1)) (compare x y)) [3 1 2])
   5 (swap! (atom 0) (fn [x] (+ x (<! (later 5)))))
   [9 :other] (let [c (later 9)] ((fn [] (let [[v p] (alts! [(chan) c])] [v (if (= p c) :other p)]))))
   7 @(delay (<! (later 7)))
   8 (.call ^Callable (reify Callable (call [_] (<! (later 8)))))
   "a7c" (str/replace "abc" #"b" (fn [_] (str (<! (later 7)))))
   :v (.computeIfAbsent (ConcurrentHashMap.) 1 (reify Function (apply [_ _] (<! (later :v)))))
   "[q]" (pr-str [(Slow. (later 'q))])
   200 (deep 200)
   1 (let [r (ref 0)] (dosync (<! (timeout 1)) (alter r inc)))
   [1 2] (let [c (chan)] (a/thread (run! #(>!! c %) [1 2]) (close! c)) (vec (take-while some? (repeatedly #(<! c)))))))
;; Two carriers run any number of blocks that wait in some call, for
;; channels, promises, futures and locks alike.
(let [n 4000 gates (vec (repeatedly 8 chan)) p (promise) s (Semaphore. 0) o (Object.) sum (atom 0)
      blocks (mapv (fn [i] (go ((fn [] (case (rem i 4)
                                         0 (<! (gates (rem i 8)))
                                         1 (deref p)
                                         2 (.acquire s)
                                         3 (Thread/sleep 5))
                                  (locking o (swap! sum + i)) i)))) (range n))]
  (check "still going" :alive (soon (go :alive)))
  (run! close! gates) (deliver p 1) (.release s n)
  (check "all of them" (range n) (map soon blocks)) (check "sum" (reduce + (range n)) @sum))
;; What parks in the body itself keeps no stack, and is cheap.
(let [c (chan) blocks (mapv (fn [_] (go (dotimes [_ 3] (<! c)) 1)) (range 1000))]
  (dotimes [_ 3000] (>!! c 1)) (check "cheap" 1000 (reduce + (map soon blocks))))
(println "Parking anywhere OK")
(shutdown-agents)
