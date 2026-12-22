;; A hundred thousand things at once.
;;
;; A fiber is a thread that costs a few kilobytes. While it waits, for a sleep, a
;; channel, a promise or a socket, the few native threads underneath run others.
;;
;;     bin/spool examples/tour/fibers.clj
(ns fibers
  (:require [spool.scope :refer [with-scope fork]]))

(defn visit "Stands in for a request that takes half a second." [n]
  (Thread/sleep 500)
  n)

(let [n 100000
      start (System/nanoTime)
      total (with-scope [s]
              (let [visits (mapv #(fork s (visit %)) (range n))]
                (reduce + (map deref visits))))]
  (assert (= total (/ (* n (dec n)) 2)))
  (println n "visits of half a second each, in"
           (format "%.1f seconds" (/ (- (System/nanoTime) start) 1e9))))
