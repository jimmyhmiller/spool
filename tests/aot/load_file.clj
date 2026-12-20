;; Loading a file keeps the namespace of the caller.
(let [f (java.io.File/createTempFile "loaded" ".clj") here (str *ns*)]
  (spit f "(ns load-file.loaded) (def x 42)")
  (load-file (str f))
  (assert (= here (str *ns*)))
  (assert (= 42 @(resolve 'load-file.loaded/x)))
  (.delete f))
(println "Load file OK")
