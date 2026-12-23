;; A web server and a thousand visitors, in one program.
;;
;; Each connection has a fiber that reads and writes as if it had a thread of its
;; own. There are no callbacks, and no pool whose size has to be right.
;;
;;     bin/spool examples/tour/server.clj
(ns server
  (:require [clojure.java.io :as io]
            [spool.scope :refer [with-scope fork cancel! pmap-n]])
  (:import (java.net InetAddress ServerSocket Socket)))

(def hits (atom 0))

(defn answer [^Socket socket]
  (with-open [socket socket
              in (io/reader (.getInputStream socket))
              out (io/writer (.getOutputStream socket))]
    (let [request (.readLine in)]
      (while (seq (.readLine in)))
      (let [body (str "You are visitor " (swap! hits inc) ", asking for " (second (re-find #" (\S+)" request)) "\n")]
        (.write out (str "HTTP/1.1 200 OK\r\nContent-Length: " (count body) "\r\nConnection: close\r\n\r\n" body))))))

(defn visit [port path]
  (with-open [socket (Socket. "127.0.0.1" (int port))
              out (io/writer (.getOutputStream socket))
              in (io/reader (.getInputStream socket))]
    (.write out (str "GET " path " HTTP/1.1\r\nHost: localhost\r\n\r\n"))
    (.flush out)
    (last (line-seq in))))

(with-open [listener (ServerSocket. 0 200 (InetAddress/getByName "127.0.0.1"))]
  (with-scope [s]
    (let [server (fork s (loop [] (let [socket (.accept listener)] (fork s (answer socket)) (recur))))
          answers (pmap-n 100 #(visit (.getLocalPort listener) (str "/page/" %)) (range 1000))]
      (println (first answers))
      (println (count (set answers)) "different answers to" @hits "visitors")
      (cancel! server))))
