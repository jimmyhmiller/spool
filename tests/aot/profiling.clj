;; Where time goes, as the profiler sees it.
(require '[spool.profile :as p] '[clojure.string :as str])
(defn spin [ms] (let [end (+ (System/nanoTime) (* 1000000 ms))] (loop [n 0] (if (< (System/nanoTime) end) (recur (inc n)) n))))
(defn heavy [] (inc (spin 150)))
(defn light [] (inc (spin 30)))
(defn both [] (heavy) (light) :done)
(let [{:keys [value profile]} (p/profile {:quiet true} (both))
      by (into {} (map (juxt :fn identity)) (p/functions profile))
      total (fn [n] (:total-ms (by n) 0))]
  (assert (= :done value))
  (assert (< (* 2 (total "user/light")) (total "user/heavy") (+ 1 (total "user/both"))) (pr-str by))
  (assert (nil? (by "spool.profile/profile-call")))
  (assert (= "profiling.clj" (:file (first (p/lines profile)))))
  (let [f (java.io.File/createTempFile "flame" ".html")]
    (p/write-flame-graph profile (str f)) (assert (str/includes? (slurp f) "user/heavy"))
    (p/write-folded profile (str f)) (assert (re-find #"(?m)^main;.*user/both;user/heavy;user/spin \d+$" (slurp f)))
    (.delete f)))
;; What waits is counted only when that is asked for.
(let [run (fn [options] (let [stop (promise) t (Thread. (fn [] (deref stop)) "waits")]
                          (.start t)
                          (let [r (p/profile-call (merge {:quiet true} options) #(spin 30))] (deliver stop 1) (some #(= "waits" (:thread %)) (:stacks (:profile r))))))]
  (assert (not (run nil))) (assert (run {:waiting true})))
(assert (= "x" (try (p/profile (throw (ex-info "x" {}))) (catch Exception e (ex-message e)))))
(assert (= 3 (:value (p/measure (+ 1 2)))))
(println "Profiling OK")
