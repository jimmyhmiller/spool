;; What development tools such as nREPL and CIDER need of the host.
(ns tooling
  (:require [clojure.string :as str] [clojure.test :as t :refer [deftest is testing]] [clojure.repl :as repl])
  (:import (java.io ByteArrayOutputStream PrintStream StringWriter OutputStreamWriter)
           (java.net InetAddress ServerSocket Socket URI)
           (java.text MessageFormat)
           (java.util Properties)
           (java.util.logging Formatter Handler Level Logger)))
(defmacro thrown [c e] `(try ~e :none (catch ~c e# (or (ex-message e#) :thrown))))

;; print-method has its methods by class, and a program can add to them.
(assert (contains? (methods print-method) clojure.lang.IDeref))
(assert (= "\"a\"" (with-out-str ((get-method print-method String) "a" *out*))))
(defmethod print-method clojure.lang.Atom [a ^java.io.Writer w] (.write w (str "<atom " (pr-str @a) ">")))
(assert (= "[<atom 1>]" (pr-str [(atom 1)])))
(remove-method print-method clojure.lang.Atom)
(assert (str/starts-with? (pr-str (atom 1)) "#object[clojure.lang.Atom"))
(assert (= "#'tooling/deep" (do (def deep 1) (pr-str #'deep))))
(assert (= '[name ns] (map symbol (filter #{:name :ns} (keys (meta #'deep))))))

;; java.util.logging
(let [seen (atom []) log (Logger/getLogger "tooling.test")
      handler (proxy [Handler] []
                (publish [r] (swap! seen conj [(str (.getLevel r)) (.getMessage r) (.getLoggerName r)]))
                (flush []) (close []))]
  (.setUseParentHandlers log false)
  (.addHandler log handler)
  (.setLevel log Level/INFO)
  (.info log "one") (.fine log "hidden") (.warning log "two")
  (.removeHandler log handler)
  (.severe log "nobody")
  (assert (= [["INFO" "one" "tooling.test"] ["WARNING" "two" "tooling.test"]] @seen))
  (assert (.isLoggable log Level/SEVERE))
  (assert (not (.isLoggable log Level/FINE))))
(assert (= "a 1 b x {2}" (MessageFormat/format "a {0} b {1} {2}" (object-array [1 "x"]))))
(assert (= "it's 1,234" (MessageFormat/format "it''s {0}" (object-array [1234]))))

;; Bytes go through a PrintStream unchanged.
(let [out (ByteArrayOutputStream.) p (PrintStream. out)]
  (.write p (byte-array [1 -2 3])) (.write p 200) (.flush p)
  (doto (OutputStreamWriter. p "UTF-8") (.write "\u00e9") (.flush))
  (assert (= [1 -2 3 -56 -61 -87] (vec (.toByteArray out)))))

;; Sockets
(with-open [server (ServerSocket. 0 5 (InetAddress/getByName "127.0.0.1"))]
  (let [answer (future (with-open [s (.accept server)]
                         (let [b (.read (.getInputStream s))]
                           (.write (.getOutputStream s) (inc b)) (.flush (.getOutputStream s)))))]
    (with-open [s (Socket. "127.0.0.1" (.getLocalPort server))]
      (.write (.getOutputStream s) 41) (.flush (.getOutputStream s))
      (assert (= 42 (.read (.getInputStream s)))))
    @answer))
(assert (= "b/c" (str (.relativize (URI. "file:/a/") (URI. "file:/a/b/c")))))

;; Thread.stop ends a loop that never looks at anything.
(let [t (Thread. (fn [] (loop [n 0] (recur (unchecked-inc n)))))]
  (.setDaemon t true) (.start t) (Thread/sleep 20)
  (when (try (.stop t) true (catch UnsupportedOperationException _ false))
    (.join t 5000)
    (assert (not (.isAlive t)))))

(let [p (Properties.)]
  (.load p (java.io.StringReader. "a=1\n# no\nb : two \\\n  lines\n"))
  (assert (= {"a" "1" "b" "two lines"} (into {} p))))
(let [seen (promise)] (add-tap (fn tapped [x] (deliver seen x))) (tap> :x) (assert (= :x (deref seen 5000 :late))))

(assert (= "clojure.lang.ChunkedCons" (.getName (class (seq (map inc (range 50)))))))
(let [e (first (.getStackTrace (try (throw (Exception. "x")) (catch Exception e e))))]
  (assert (vector? (read-string (pr-str e))))
  (assert (pos? (.getLineNumber e))))

;; clojure.test is Clojure's own.
(deftest passes (is (= 1 1)) (is (thrown? ArithmeticException (/ 1 0))))
(deftest fails (testing "deep" (testing "er" (is (= 1 (+ 1 1)) "why"))))
(deftest breaks (throw (ex-info "broken" {:a 1})))
(let [w (StringWriter.)
      result (binding [t/*test-out* w] (t/run-tests 'tooling)) text (str w)]
  (assert (= {:test 3 :pass 2 :fail 1 :error 1 :type :summary} result))
  (assert (str/includes? text "FAIL in (fails) (tooling.clj:"))
  (assert (str/includes? text "deep er\nwhy\nexpected: (= 1 (+ 1 1))\n  actual: (not (= 1 2))"))
  (assert (str/includes? text "ERROR in (breaks)")))
(println "Tooling OK")
