;; The shell here is the test payload. ProcessBuilder itself is argv based.
(let [b (ProcessBuilder. ["sh" "-c" "printf %s \"$VALUE\"; printf error >&2; exit 3"])]
  (.put (.environment b) "VALUE" "hello $USER")
  (let [p (.start b) done (.onExit p)]
    (assert (= "hello $USER" (slurp (.getInputStream p))))
    (assert (= "error" (slurp (.getErrorStream p))))
    (assert (= 3 (.waitFor p)))
    (assert (identical? p (.get done 2 java.util.concurrent.TimeUnit/SECONDS)))
    (assert (= 3 (.exitValue (.join (.onExit p)))))
    (assert (not (.isAlive (.toHandle p))))))
(let [stages [(ProcessBuilder. ["cat"]) (ProcessBuilder. ["tr" "a-z" "A-Z"])]
      [a b] (ProcessBuilder/startPipeline stages)]
  (with-open [input (.getOutputStream a)] (.write input (.getBytes "aBc")))
  (assert (= "ABC" (slurp (.getInputStream b))))
  (assert (= [0 0] [(.waitFor a) (.waitFor b)])))
(let [f (java.io.File/createTempFile "clj-process" ".txt")]
  (try
    (let [b (doto (ProcessBuilder. ["printf" "x"]) (.redirectOutput f))]
      (assert (zero? (.waitFor (.start b))))
      (.redirectOutput b (java.lang.ProcessBuilder$Redirect/appendTo f))
      (assert (zero? (.waitFor (.start b))))
      (assert (= "xx" (slurp f))))
    (finally (.delete f))))
(assert (try (.start (ProcessBuilder. ["/invalid/missing-directory/missing-command"])) false
             (catch java.io.IOException _ true)))
(println "Processes OK")
