;; clojure.java.process, and the other reports of clojure.test.
(ns processes
  (:require [clojure.java.process :as p] [clojure.java.io :as io] [clojure.string :as str]
            [clojure.test :as t] [clojure.test.junit :as junit] [clojure.test.tap :as tap]))
(defn message [f] (try (f) (catch Exception e (ex-message e))))
(assert (= "hi\n" (p/exec "echo" "hi")))
(assert (= "/\n" (p/exec {:dir "/"} "pwd")))
(assert (= "Process failed with exit=1" (message #(p/exec "false"))))
(let [x (p/start "cat")]
  (with-open [w (io/writer (p/stdin x))] (.write w "abc"))
  (assert (= ["abc" 0] [(slurp (p/stdout x)) @(p/exit-ref x)])))
(let [x (p/start {:err :stdout} "sh" "-c" "echo a; echo b >&2; exit 3")]
  (assert (= ["a\nb\n" 3] [(slurp (p/stdout x)) @(p/exit-ref x)])))
(assert (= :late (deref (p/exit-ref (p/start "sleep" "0.3")) 20 :late)))
(let [f (java.io.File/createTempFile "processes" ".txt")]
  @(p/exit-ref (p/start {:out (p/to-file f)} "echo" "one"))
  @(p/exit-ref (p/start {:out (p/to-file f :append true)} "echo" "two"))
  (assert (= "one\ntwo\n" (slurp f) (p/exec {:in (p/from-file f)} "cat")))
  (.delete f))
(assert (= "1\n" (p/exec {:env {"A" "1"} :clear-env true} "/bin/sh" "-c" "echo $A$HOME")))
(assert (str/starts-with? (message #(p/exec "no-such-program")) "Cannot run program \"no-such-program\" (in directory \".\")"))
(let [r (p/io-task #(+ 1 2))] (assert (= [3 true 3] [@r (realized? r) (deref r 10 :x)])))

(t/deftest one (t/testing "x < y" (t/is (= 1 2) "a & b")) (t/is true))
(defn report [f] (with-out-str (binding [t/*test-out* *out*] (f #(t/test-vars [#'one])))))
(let [xml (report #(junit/with-junit-output (%)))]
  (assert (str/includes? xml "<testcase name=\"one\" classname=\"processes\">"))
  (assert (str/includes? xml "expected: (= 1 2)")) (assert (str/includes? xml "a &amp; b")))
(let [tap (report #(tap/with-tap-output (%)))]
  (assert (str/includes? tap "not ok (one)")) (assert (str/includes? tap "# x < y")) (assert (str/includes? tap "ok (one)")))
(println "Processes OK")
(shutdown-agents)
