;; shutdown.clj HOW: programs started with Runtime.exec, and what runs when
;; this one ends.
(require '[clojure.java.shell :as shell])
(def runtime (Runtime/getRuntime))
(assert (= {:exit 3 :out "input\nbar\n/usr\n" :err "e\n"}
           (shell/sh "sh" "-c" "cat; echo $FOO; pwd; echo e >&2; exit 3" :in "input\n" :env {"FOO" "bar"} :dir "/usr")))
(assert (= "a b\n" (slurp (.getInputStream (.exec runtime "echo  a   b")))))
(assert (= "A=1=2\n" (slurp (.getInputStream (.exec runtime "/usr/bin/env" (into-array String ["A=1=2"]))))))
(assert (= IllegalArgumentException (try (.exec runtime "") (catch Exception e (class e)))))
(let [hook (Thread. (fn [] (println "removed")))]
  (.addShutdownHook runtime hook)
  (assert (= :twice (try (.addShutdownHook runtime hook) (catch IllegalArgumentException _ :twice))))
  (assert (true? (.removeShutdownHook runtime hook)))
  (assert (false? (.removeShutdownHook runtime hook))))
(.addShutdownHook runtime
  (Thread. (fn [] (Thread/sleep 50)
             (println "hook" (try (.addShutdownHook runtime (Thread. (fn []))) (catch IllegalStateException _ :closing))))))
(shutdown-agents)
(case (first *command-line-args*)
  "exit" (System/exit 3)
  "halt" (do (flush) (.halt runtime 4))
  "throw" (throw (Exception. "boom"))
  "signal" (do (.exec runtime (str "kill -TERM " (.pid (java.lang.ProcessHandle/current)))) (Thread/sleep 60000))
  (println "end"))
