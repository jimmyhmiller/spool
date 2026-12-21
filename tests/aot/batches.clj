;; A macro uses an earlier definition both before and after the compiler
;; has emitted a batch. The executable must keep every distinct constant,
;; capture and arity even when its entry points finish out of order.
(ns batches)

(defn offset [i] (+ 3 (* 2 i)))
(defmacro make-functions [n]
  (vec (for [i (range n)]
         `(let [x# ~(offset i)]
            (fn ([] x#) ([y#] (+ x# y#)))))))

(def first-set (make-functions 220))
(def second-set (make-functions 29))

(doseq [fs [first-set second-set]
        i (range (count fs))]
  (let [f (nth fs i)]
    (assert (= (offset i) (f)))
    (assert (= (inc (offset i)) (f 1)))
    (assert (= (+ 7 (offset i)) (apply f [7])))))
(println "Batches OK")
