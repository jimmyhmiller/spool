(ns apps.harness)

(defn now [] (System/nanoTime))

(defn- ms [ns] (/ (Math/round (/ ns 10000.0)) 100.0))

(defn run
  "Call f for warm-secs, then time calls for run-secs (at least 10). Every
  call must return the same value, which the runner compares across runtimes."
  [label warm-secs run-secs f]
  (let [expected (f)
        check (fn [x] (when (not= x expected)
                        (throw (ex-info (str label ": result changed between calls")
                                        {:expected expected :actual x}))))
        warm-end (+ (now) (long (* warm-secs 1e9)))]
    (loop [] (when (< (now) warm-end) (check (f)) (recur)))
    (let [end (+ (now) (long (* run-secs 1e9)))
          times (loop [times []]
                  (if (and (>= (now) end) (>= (count times) 10))
                    times
                    (let [t0 (now) x (f) t (- (now) t0)]
                      (check x)
                      (recur (conj times t)))))
          sorted (vec (sort times))]
      (println "result:" (pr-str expected))
      (println "samples:" (count sorted)
               "min:" (ms (first sorted))
               "max:" (ms (peek sorted)))
      (println "median:" (ms (nth sorted (quot (count sorted) 2))) "ms"))))

(defn checksum
  "Order-sensitive checksum of a string, the same on every runtime."
  [^String s]
  (let [n (.length s)]
    (loop [i 0 h 7]
      (if (< i n)
        (recur (inc i) (rem (+ (* h 31) (int (.charAt s i))) 1000000007))
        [n h]))))

(defn secs [args i default]
  (if (> (count args) i) (Double/parseDouble (nth args i)) default))
