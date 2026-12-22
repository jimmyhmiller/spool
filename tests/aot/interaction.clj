(require '[spool.scheme :as s])
(defn static-check []
  (let [v (s/call "vector" 1 2)]
    (assert (s/call "vector?" v))
    (assert (not (s/call "vector?" [1 2])))
    (assert (= 2 (s/call "vector-ref" v 1))))
  (assert (= 42 (s/call "fx+" 40 2)))
  (println "Interaction OK"))
(defn dynamic-check []
  (assert (= 10 (s/scheme (define (foo x) (+ x 3)) (foo 7))))
  (assert (= 18 (s/call "foo" 15)))
  (assert (= 3 (s/scheme (if nil (vector-ref [1 2 3] 2) 4))))
  (assert (= 5 (s/scheme (car (quote (5 . 9))))))
  (assert (= 3628800 (s/eval-string "(let loop ((n 10) (x 1)) (if (zero? n) x (loop (- n 1) (* n x))))")))
  (assert (= 6 (s/eval-string "(apply + '(1 2 3))")))
  (assert (= 12 (s/eval-string "(let* ((n 5) (n (+ n 7))) (cond ((< n 10) #f) (else n)))"))))
(when (seq *command-line-args*) (dynamic-check))
(static-check)
