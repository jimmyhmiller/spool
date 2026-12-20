;; nrepl_client.clj PORT: what an editor asks of a server.
(ns nrepl-client (:require [nrepl.core :as nrepl] [clojure.string :as str]))
(def port (parse-long (first *command-line-args*)))
(with-open [conn (nrepl/connect :host "127.0.0.1" :port port)]
  (let [client (nrepl/client conn 30000) id (nrepl/new-session client)
        send (fn [m] (nrepl/message client (assoc m :session id)))
        ask (fn [m] (nrepl/combine-responses (doall (send m))))
        value (fn [code] (first (:value (ask {:op "eval" :code code}))))
        status (fn [r] (set (:status r)))]
    (assert (contains? (:ops (ask {:op "describe"})) :complete))
    (assert (= "3" (value "(+ 1 2)")))
    (assert (= "demo" (:ns (ask {:op "eval" :code "(ns demo) (defn shout \"Louder.\" [s] (str s \"!\")) (defn boom [] (/ 1 0))"}))))
    (assert (= "\"a!\"" (value "(demo/shout \"a\")")))
    (assert (= "\"a!\"" (value "*1")))
    (let [r (ask {:op "eval" :code "(do (print \"out\") (flush) (binding [*out* *err*] (print \"err\") (flush)) nil)"})]
      (assert (= ["out" "err"] [(:out r) (:err r)])))
    (let [r (ask {:op "eval" :code "(demo/boom)"})]
      (assert (contains? (status r) "eval-error"))
      (assert (str/includes? (:err r) "Divide by zero")))
    ;; An endless loop and a sleeping form can both be interrupted.
    (doseq [code ["(loop [] (recur))" "(Thread/sleep 100000)"]]
      (let [answer (future (ask {:op "eval" :code code :id code}))]
        (Thread/sleep 300)
        (ask {:op "interrupt" :interrupt-id code})
        (assert (contains? (status (deref answer 20000 nil)) "interrupted") code)))
    (assert (= "2" (value "(inc 1)")))
    (assert (= "\"typed\"" (do (future (Thread/sleep 200) (ask {:op "stdin" :stdin "typed\n"})) (value "(read-line)"))))
    (assert (some #(= "shout" (:candidate %)) (:completions (ask {:op "complete" :prefix "sho" :ns "demo"}))))
    (assert (some #(= "java.util.ArrayList" (:candidate %)) (:completions (ask {:op "complete" :prefix "java.util.ArrayL" :ns "demo"}))))
    (let [info (ask {:op "info" :sym "shout" :ns "demo"})]
      (assert (= ["Louder." "shout"] [(:doc info) (:name info)])))
    (assert (str/includes? (:file (ask {:op "info" :sym "map" :ns "demo"})) "clojure/core.clj"))
    (assert (= "(if x (do 1))" (:expansion (ask {:op "macroexpand" :code "(when x 1)" :ns "demo" :expander "macroexpand-1" :display-namespaces "tidy"}))))
    (assert (str/includes? (first (:value (ask {:op "eval" :code "{:a 1}" :inspect "true"}))) ":a"))
    (assert (contains? (status (ask {:op "load-file" :file "(ns loaded) (def x 7)" :file-path "loaded.clj" :file-name "loaded.clj"})) "done"))
    (assert (= "7" (value "loaded/x")))
    (ask {:op "eval" :code "(ns checks (:require [clojure.test :refer [deftest is]])) (deftest good (is true)) (deftest bad (is (= 1 2)))"})
    (let [s (:summary (ask {:op "test-var-query" :var-query {:ns-query {:exactly ["checks"]}}}))]
      (assert (= [2 1 1 0] ((juxt :test :pass :fail :error) s))))
    ;; The debugger stops inside a function.
    (let [stops (promise) values (atom [])
          debugging (future (doseq [m (send {:op "init-debugger" :id "debugger"})]
                              (when (:debug-value m)
                                (swap! values conj (:debug-value m)) (deliver stops true)
                                (send {:op "debug-input" :input ":continue" :key (:key m)}))))]
      (Thread/sleep 300)
      (ask {:op "eval" :ns "demo" :code "#dbg (defn twice [x] (let [y (* x 2)] y))"})
      (assert (= "8" (value "(demo/twice 4)")))
      (assert (= true (deref stops 10000 :never)))
      (assert (= "4" (first @values)))
      (future-cancel debugging))))
(println "nREPL OK")
(shutdown-agents)
(System/exit 0)
