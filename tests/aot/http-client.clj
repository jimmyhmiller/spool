;; spool.http against the server of http-server.py.
(ns http-client (:require [clojure.string :as str] [spool.http :as h]))
(def port (or (first *command-line-args*) (System/getenv "HTTP_PORT")))
(defn ask [path & [options]] (h/request (merge {:url (str "http://127.0.0.1:" port path)} options)))
(defn text [path & [options]] (slurp (:body (ask path options))))
(defn message [f] (try (f) (catch Throwable e [(class e) (ex-message e)])))

;; Connections are used again, but not one that the server closed.
(assert (apply = (repeatedly 5 #(text "/port"))))
(dotimes [_ 5] (assert (= "x" (text "/close-after"))))
(assert (= 2 (count (set (repeatedly 2 #(text "/port" {:headers {"Connection" "close"}}))))))
;; Nor one whose body was left unread.
(let [a (text "/port")] (.close (:body (ask "/chunked"))) (assert (not= a (text "/port"))))
;; What a server sends bit by bit can be read as it comes.
;; The server sends the rest after it was asked for /go.
(let [in (:body (ask "/events" {:read-timeout 10000})) b (byte-array 100)]
  (assert (= 2 (.read in b)))
  (assert (= "" (text "/go")))
  (assert (= "1\n2\n" (slurp in))))
(assert (= "POST /echo None None|abc" (text "/echo" {:method "POST" :body (.getBytes "abc")})))
(let [long-text (str/join (range 20000))]
  (assert (= (str "PUT /echo None None|" long-text)
             (text "/echo" {:method "PUT" :body (java.io.ByteArrayInputStream. (.getBytes long-text))})
             (text "/echo" {:method "PUT" :body (.getBytes long-text)}))))
(assert (= [404 "Not Found" "nothing here"] (let [r (ask "/none")] [(:status r) (:reason r) (slurp (:body r))])))
(assert (= [java.io.IOException "Premature end of the response"] (message #(text "/short"))))
(assert (= IllegalArgumentException (first (message #(ask "/" {:headers {"A" "b\nc"}}))) (first (message #(ask "/a b"))) (first (message #(ask "/" {:method "A\r\nB"})))))
(assert (= java.net.SocketTimeoutException (first (message #(ask "/slow" {:read-timeout 100})))))
;; Many at once.
(let [n 200 all (doall (map #(future (text (str "/echo" %))) (range n)))]
  (assert (= (map #(str "GET /echo" % " None None|") (range n)) (map deref all))))
(println "HTTP client OK")
(shutdown-agents)
