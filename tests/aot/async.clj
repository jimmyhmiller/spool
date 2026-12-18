(require '[clojure.core.async :as a])

(defn run-roundtrip [backend]
  (binding [a/*go-backend* backend]
    (let [n 5000 p (a/chan 3 (map inc))
          producer (a/go-loop [i 0]
                     (if (< i n)
                       (do (a/>! p i) (recur (inc i)))
                       (do (a/close! p) :done)))]
      (assert (= 12502500 (a/<!! (a/reduce + 0 p))))
      (assert (= :done (a/<!! producer)))
      (assert (nil? (a/<!! (a/go-monitor producer)))))))

(defn check-choices []
  (let [c (a/chan) d (a/chan) rx (promise)
        t (a/thread (deliver rx (a/alts!! [c d] :priority true)) :ok)]
    (assert (= [:nothing :default] (a/alts!! [c d] :default :nothing)))
    (assert (a/>!! d 41))
    (assert (= [41 d] @rx))
    (assert (= :ok (a/<!! t)))
    (assert (nil? (a/offer! c 42)))
    (a/put! c 43)
    (a/close! c)
    (assert (= 43 (a/<!! c)))
    (assert (nil? (a/<!! c)))
    (assert (= false (a/>!! c 44)))))

(run-roundtrip :fiber)
(run-roundtrip :thread)
(check-choices)
(println "Async OK")
