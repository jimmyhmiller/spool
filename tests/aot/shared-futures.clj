;; CompletableFuture: actions run exactly once, whatever comes first.
(import '[java.util.concurrent CompletableFuture CompletionException CountDownLatch TimeUnit CancellationException ExecutionException] '[java.util.function Function Supplier BiFunction Consumer])
(defn check [nm ok & info] (when-not ok (throw (ex-info (str "Failed: " nm) {:info (vec info)}))))
(defmacro fun [args & b] `(reify Function (apply [_ ~@args] ~@b)))
(defmacro bi [args & b] `(reify BiFunction (apply [_ ~@args] ~@b)))
(defmacro sup [& b] `(reify Supplier (get [_] ~@b)))
(dotimes [_ 3]
 (let [fs (mapv (fn [i] (CompletableFuture/supplyAsync (sup i))) (range 2000))
       sums (mapv (fn [^CompletableFuture f] (-> f (.thenApply (fun [x] (inc x))) (.thenApplyAsync (fun [x] (* 2 x))))) fs)]
  (check "chains" (= (map #(* 2 (inc %)) (range 2000)) (map (fn [^CompletableFuture f] (.join f)) sums)))
  (.join (CompletableFuture/allOf (into-array CompletableFuture sums))) (check "allOf" (every? (fn [^CompletableFuture f] (.isDone f)) sums)))
 ;; registration races with completion: each action runs exactly once
 (let [n 3000 runs (atom 0) res (mapv (fn [i] (let [a (CompletableFuture.) b (CompletableFuture.)]
      (future (.complete a i)) (future (.complete b 1))
      (.thenCombine a b (bi [x y] (swap! runs inc) (+ x y))))) (range n))]
  (check "combine" (= (map inc (range n)) (map (fn [^CompletableFuture f] (.get f 5 TimeUnit/SECONDS)) res))) (check "combine once" (= n @runs) @runs))
 (let [n 3000 runs (atom 0) res (mapv (fn [i] (let [a (CompletableFuture.) b (CompletableFuture.)]
      (future (.complete a :a)) (future (.complete b :b))
      (.applyToEither a b (fun [x] (swap! runs inc) x)))) (range n))]
  (check "either" (every? #{:a :b} (map (fn [^CompletableFuture f] (.get f 5 TimeUnit/SECONDS)) res))) (check "either once" (= n @runs) @runs))
 (let [c (CompletableFuture.) won (frequencies (map deref (mapv (fn [i] (future (.complete c i))) (range 50))))] (check "one completion" (= {true 1 false 49} won) won))
 (let [c (CompletableFuture.) n 400 hits (atom 0) ts (mapv (fn [_] (future (dotimes [_ 100] (.thenAccept c (reify Consumer (accept [_ x] (swap! hits + x))))))) (range 4))]
   (Thread/sleep 1) (.complete c 1) (run! deref ts) (check "every dependent" (= n @hits) @hits))
 (let [c (CompletableFuture.) deep (reduce (fn [^CompletableFuture f _] (.thenApply f (fun [x] (inc x)))) c (range 20000))] (.complete c 0) (check "deep" (= 20000 (.join ^CompletableFuture deep))))
 (let [f (reduce (fn [^CompletableFuture f _] (.thenCompose f (fun [x] (CompletableFuture/supplyAsync (sup (inc x)))))) (CompletableFuture/completedFuture 0) (range 500))] (check "compose" (= 500 (.join ^CompletableFuture f)))))
(let [f (-> (CompletableFuture/supplyAsync (sup (throw (IllegalStateException. "x")))) (.thenApply (fun [x] x)))]
 (check "error" (instance? IllegalStateException (.getCause ^Throwable (try (.join f) (catch CompletionException e e)))))
 (check "error get" (instance? IllegalStateException (.getCause ^Throwable (try (.get f) (catch ExecutionException e e)))))
 (check "exceptionally" (= :r (.join (.exceptionally f (fun [e] :r))))) (check "handle" (= :h (.join (.handle f (bi [v e] (when e :h)))))))
(let [c (CompletableFuture.)] (.orTimeout c 20 TimeUnit/MILLISECONDS) (check "orTimeout" (instance? java.util.concurrent.TimeoutException (.getCause ^Throwable (try (.join c) (catch CompletionException e e))))))
(let [c (CompletableFuture.)] (.completeOnTimeout c 7 20 TimeUnit/MILLISECONDS) (check "completeOnTimeout" (= 7 (.join c))))
(let [c (CompletableFuture.)] (check "cancel" (.cancel c true)) (check "cancelled" (= :c (try (.join c) (catch CancellationException _ :c)))))
(let [c (CompletableFuture.) t (Thread. (fn [] (try (.get c) (catch InterruptedException _ :i))))] (.start t) (Thread/sleep 10) (.interrupt t) (.join t 1000) (check "interrupt" (not (.isAlive t))))
(check "delayed" (= 1 (.join (CompletableFuture/supplyAsync (sup 1) (CompletableFuture/delayedExecutor 10 TimeUnit/MILLISECONDS)))))
(println "Shared futures OK")
(shutdown-agents)
