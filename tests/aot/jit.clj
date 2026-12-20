; Some threads run procedures while others compile more of them next to them.
(defn fib [n] (if (< n 2) n (+ (fib (- n 1)) (fib (- n 2)))))
(let [stop (atom false)
      runners (doall (for [_ (range 4)] (future (loop [n 0] (if @stop n (do (assert (= 610 (fib 15))) (recur (inc n))))))))
      writers (doall (for [w (range 4)]
                (future (reduce + (for [i (range 300)]
                  (let [f (eval `(fn [x#] (let [g# (fn [y#] (* y# ~i))] (+ ~w (g# x#)))))]
                    (assert (= (+ w (* 7 i)) (f 7)))
                    (f 1)))))))
      sums (mapv deref writers)]
  (reset! stop true)
  (assert (= sums (mapv #(+ (* 300 %) (quot (* 299 300) 2)) (range 4))) (str sums))
  (assert (every? pos? (map deref runners)))
  (println "threads OK"))
(shutdown-agents)
