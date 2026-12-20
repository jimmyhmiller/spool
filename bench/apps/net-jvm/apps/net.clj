(ns apps.net
  (:import (java.net InetAddress ServerSocket Socket)))

(defn listen [port] (ServerSocket. (int port) 128 (InetAddress/getByName "127.0.0.1")))

(defn accept [^ServerSocket listener]
  (doto (.accept listener) (.setTcpNoDelay true)))

(defn receive! [^Socket conn]
  (let [buffer (byte-array 8192)
        n (.read (.getInputStream conn) buffer)]
    (when (pos? n) (String. buffer 0 n "ISO-8859-1"))))

(defn send! [^Socket conn ^bytes data]
  (.write (.getOutputStream conn) data))

(defn close! [^Socket conn] (.close conn))
