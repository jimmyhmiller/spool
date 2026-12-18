;; Failure before a read preserves that capture. A last read (including
;; capture by a nested closure) releases it even if the body then throws.
(let [first-run (atom true)
      s (let [a [:a] b (list :b)]
          (lazy-seq
            (let [get-a (fn [] (first a))]
              (when (and first-run (compare-and-set! first-run true false)) (throw (ex-info "stop" {})))
              (cons (get-a) b))))]
  (assert (= "stop" (try (seq s) (catch Exception e (ex-message e)))))
  (assert (not (realized? s)))
  (assert (= [nil :b] (vec s)))
  (assert (realized? s)))
(let [xs (list 1 2 3)
      s (lazy-seq (loop [i 0 acc []]
                    (if (< i 3) (recur (inc i) (conj acc (nth xs i))) (seq acc))))]
  (assert (= [1 2 3] (vec s))))
(let [k (atom 0)
      result (apply concat (map (fn [i] (swap! k inc) [i]) (iterate inc 0)))]
  (assert (= [0 1] (take 2 result)))
  (assert (= 4 @k)))
(defonce marker (atom 1))
(defonce marker (atom 2))
(assert (= 1 @marker))
(println "Realization OK")
