(ns spool.ide.testing
  "Runs clojure.test tests and gives their results as data."
  (:require [clojure.pprint :as pp] [clojure.test :as t] [spool.ide.errors :as errors]
            [spool.ide.symbols :as symbols]))

(def ^:private ^:dynamic *report* nil)

(defn- text [x] (with-out-str (pp/pprint x)))
(defn- took [start]
  (let [ms (quot (- (System/nanoTime) start) 1000000)] {:ms ms :humanized (str "Completed in " ms " ms")}))

(defn- record! [{:keys [type actual expected message] :as m} outside?]
  (let [v (last t/*testing-vars*)
        n (or (some-> v meta :name) :spool.ide.testing/unknown)
        ns (or (some-> v meta :ns ns-name) (:testing-ns @*report*))
        context (when (seq t/*testing-contexts*) (t/testing-contexts-str))
        frame (when (instance? Throwable actual) (first (filter :file-url (:stacktrace (first (errors/causes actual))))))]
    (swap! *report*
           (fn [r]
             (let [result (cond-> {:type type :ns ns :var n :index (count (get-in r [:results ns n])) :context (or context [])
                                   :message (if (nil? message) [] (str message))}
                            (:file m) (assoc :file (:file m))
                            (:line m) (assoc :line (:line m))
                            (and (= :fail type)) (assoc :expected (text expected) :actual (text actual)
                                                        :raw {:expected expected :actual actual})
                            (= :error type) (assoc :error actual)
                            (and (= :error type) (not outside?) (some? expected)) (assoc :expected (text expected))
                            (and (= :error type) (:line frame)) (assoc :line (:line frame))
                            outside? (assoc :fault "true"))]
               (-> r (update-in [:summary :test] inc) (update-in [:summary type] inc)
                   (update-in [:results ns n] (fnil conj []) result)))))))

(defn- report [{:keys [type] :as m}]
  (case type
    (:pass :fail :error) (record! m false)
    :matcher-combinators/mismatch (record! (assoc m :type :fail :actual (:markup m)) false)
    nil))

(defn- run-var! [ns v]
  (let [start (System/nanoTime)]
    (binding [t/*testing-vars* (conj t/*testing-vars* v)]
      (swap! *report* update-in [:summary :var] inc)
      (try ((:test (meta v)))
           (catch ThreadDeath e (throw e))
           (catch Throwable e (record! {:type :error :actual e :message "Uncaught exception, not in assertion"} true)))
      (swap! *report* assoc-in [:var-elapsed-time ns (:name (meta v)) :elapsed-time] (took start)))))

(defn- run-namespace! [ns tests fail-fast?]
  (let [n (ns-name ns) start (System/nanoTime)
        broken? #(let [{:keys [fail error]} (:summary @*report*)] (pos? (+ fail error)))
        fixture (fn [k] (t/join-fixtures (k (meta ns))))]
    (swap! *report* #(-> % (assoc :testing-ns n) (update-in [:summary :ns] inc)))
    (try ((fixture ::t/once-fixtures)
          (fn [] (doseq [v tests :when (not (and fail-fast? (broken?)))] ((fixture ::t/each-fixtures) #(run-var! n v)))))
         (catch ThreadDeath e (throw e))
         (catch Throwable e (record! {:type :error :actual e :message "Uncaught exception in test fixture"} true)))
    (swap! *report* assoc-in [:ns-elapsed-time n] (took start))))

(defn run
  "Run test vars. The result has :summary and :results, a map of namespace to
  test to its assertions."
  [vars {:keys [fail-fast?]}]
  (binding [*report* (atom {:summary {:ns 0 :var 0 :test 0 :pass 0 :fail 0 :error 0} :results {} :testing-ns nil})
            t/report report]
    (let [start (System/nanoTime)
          line #(or (:line (meta %)) 0)]
      (doseq [[ns tests] (sort-by (comp str ns-name key) (group-by (comp :ns meta) vars))
              :when (not (and fail-fast? (pos? (+ (get-in @*report* [:summary :fail]) (get-in @*report* [:summary :error])))))]
        (run-namespace! ns (sort-by line tests) fail-fast?))
      (assoc @*report* :elapsed-time (took start)))))
