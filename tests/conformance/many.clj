(require 'clojure.test)
(try (require 'clojure.test-helper) (catch Throwable t (println "no test-helper:" (ex-message t))))
(doseq [a *command-line-args* :let [n (symbol a)]]
  (println "BEGIN" a) (flush)
  (let [r (try (require n)
               (let [r (binding [clojure.test/*test-out* *out*] (clojure.test/run-tests n))]
                 (str "RESULT " (:pass r 0) " " (:fail r 0) " " (:error r 0)))
               (catch Throwable t (str "LOADFAIL " (.getName (class t)) " " (pr-str (str (ex-message t) " / " (some-> t ex-cause ex-message))))))]
    (println) (println "END" a r) (flush)))
(System/exit 0)
