(ns spool.http
  "An HTTP/1.1 client. request makes one exchange and answers with a stream, over
  TLS (spool.tls) for https. Connections are used again. Redirects, cookies and the
  like are for the callers, such as java.net.HttpURLConnection in
  spool.java.http-connection."
  (:require [clojure.string :as str]
            [spool.tls :as tls])
  (:import (java.io BufferedInputStream ByteArrayOutputStream IOException InputStream OutputStream)
           (java.net InetSocketAddress ProtocolException Socket SocketTimeoutException URL UnknownHostException)
           (java.util Arrays)))

(set! *warn-on-reflection* true)

(def ^:private buffer-size 16384)

(defn check
  "S, unless it has a character that would end the line that it is in."
  ^String [what s]
  (let [s (str s)]
    (when (some #(or (= % \return) (= % \newline) (= % (char 0))) s)
      (throw (IllegalArgumentException. (str "Illegal character in " what ": " (pr-str s)))))
    s))

;; -- connections -----------------------------------------------------------------------
;; A connection is a map of :key, :socket, :in, :write and :close.

(defn- socket-to ^Socket [^String host port connect-timeout]
  (let [socket (Socket.) address (InetSocketAddress. host (int port))]
    (try
      (when (.isUnresolved address) (throw (UnknownHostException. host)))
      (.connect socket address (int connect-timeout))
      (.setTcpNoDelay socket true)
      socket
      (catch Throwable e (.close socket) (throw e)))))

(defn- plain [^Socket socket]
  (let [out (.getOutputStream socket)]
    {:socket socket
     :in (BufferedInputStream. (.getInputStream socket) buffer-size)
     :write (fn [^bytes b] (.write out b) (.flush out))
     :close (fn [] (.close socket))}))

(defn- secure [^Socket socket host]
  (let [in (.getInputStream socket) out (.getOutputStream socket) buffer (byte-array buffer-size)
        connection (tls/client host
                     {:send (fn [^bytes b] (.write out b) (.flush out))
                      :recv (fn [] (let [n (.read in buffer)] (when (pos? n) (Arrays/copyOf buffer n))))
                      :close (fn [] (.close socket))})]
    {:socket socket
     :in (BufferedInputStream. (tls/input-stream connection) buffer-size)
     :write (fn [b] (tls/write! connection b))
     :close (fn [] (tls/close! connection))}))

;; Those that wait for the next request, by :key, the newest last. Servers close them
;; after some time, so an old one is not worth a try.
(def ^:private idle (atom {}))
(def ^:private idle-per-host 16)
(def ^:private idle-ns (* 20 1000000000))

(defn- close-quietly [{:keys [close]}] (try (close) (catch IOException _ nil)))

(defn- keep! [connection]
  (let [now (System/nanoTime)
        fresh? #(< (- now (long (:since %))) (long idle-ns))
        [old new] (swap-vals! idle
                    (fn [all]
                      (let [all (update-vals all #(filterv fresh? %))]
                        (into {} (filter (comp seq val))
                              (update all (:key connection)
                                      #(vec (take-last idle-per-host (conj (or % []) (assoc connection :since now)))))))))
        kept (into #{} (comp cat (map :socket)) (vals new))]
    (doseq [c (into [] cat (vals old)) :when (not (kept (:socket c)))] (close-quietly c))))

(defn- take-idle! [key]
  (let [[old _] (swap-vals! idle (fn [all] (if-let [s (seq (all key))] (assoc all key (pop (vec s))) all)))]
    (when-let [c (peek (get old key))]
      (if (< (- (System/nanoTime) (long (:since c))) (long idle-ns))
        c
        (do (close-quietly c) (recur key))))))

;; -- reading a response -----------------------------------------------------------------

(def ^:private longest-line 65536)

(defn- read-line!
  "The next line without its end, or nil at the end of the stream."
  [^InputStream in]
  (let [out (ByteArrayOutputStream.)]
    (loop []
      (let [c (.read in)]
        (cond
          (= c 10) (let [s (.toString out "ISO-8859-1")] (if (str/ends-with? s "\r") (subs s 0 (dec (count s))) s))
          (neg? c) (when (pos? (.size out)) (throw (IOException. "Unexpected end of the response")))
          (> (.size out) (long longest-line)) (throw (ProtocolException. "A line of the response is too long"))
          :else (do (.write out c) (recur)))))))

(defn- read-headers! [in]
  (loop [headers []]
    (let [line (read-line! in)]
      (cond
        (nil? line) (throw (IOException. "Unexpected end of the response"))
        (= "" line) headers
        (and (seq headers) (#{\space \tab} (first line)))
        (recur (update-in headers [(dec (count headers)) 1] str " " (str/trim line)))
        :else (let [i (str/index-of line ":")]
                (when-not i (throw (ProtocolException. (str "Not a header: " (pr-str line)))))
                (recur (conj headers [(subs line 0 i) (str/trim (subs line (inc i)))])))))))

(defn header
  "The last value of a header, or nil. HEADERS are pairs."
  [headers name]
  (reduce (fn [found [k v]] (if (.equalsIgnoreCase ^String name k) v found)) nil headers))

(defn- framed-stream
  "The body of a response. (next-size!) answers how many bytes come next, 0 at the
  end and nil if only the end of the connection tells. With whole?, the first size is
  that of everything. done! is called once, with whether the connection can be used
  again."
  ^InputStream [^InputStream in next-size! whole? done!]
  (let [left (volatile! 0) state (volatile! :open)
        finish! (fn [reusable] (when (= :open @state) (vreset! state :end) (done! reusable)))
        ;; Whether there is more.
        more! (fn [] (case @state
                       :closed (throw (IOException. "Stream closed"))
                       :end false
                       (or (nil? @left) (pos? (long @left))
                           (let [n (next-size!)]
                             (vreset! left n)
                             (or (nil? n) (pos? (long n)) (do (finish! true) false))))))
        read! (fn [b off len]
                (cond
                  (zero? (long len)) 0
                  (not (more!)) -1
                  :else
                  (let [size @left
                        n (try (.read in b (int off) (int (if size (min (long len) (long size)) len)))
                               (catch SocketTimeoutException e (throw e))
                               (catch IOException e (finish! false) (throw e)))]
                    (cond
                      (pos? n) (do (when size (vreset! left (- (long size) n)))
                                   ;; Callers often stop here, so the end is noticed now, unless
                                   ;; that would be to wait for the next chunk.
                                   (when (and whole? (= @left 0)) (more!))
                                   n)
                      size (do (finish! false) (throw (IOException. "Premature end of the response")))
                      :else (do (finish! false) -1)))))]
    (proxy [InputStream] []
      (read
        ([] (let [one (byte-array 1)] (if (neg? (long (read! one 0 1))) -1 (bit-and 255 (aget one 0)))))
        ([b] (read! b 0 (alength ^bytes b)))
        ([b off len] (read! b off len)))
      (available []
        (if (and (= :open @state) (some? @left)) (int (min (long @left) (.available in))) 0))
      (close [] (finish! false) (vreset! state :closed)))))

(defn- chunk-sizes
  "Answers the size of the next chunk, with what is between them read."
  [in]
  (let [first? (volatile! true)]
    (fn []
      (when-not (or @first? (= "" (read-line! in))) (throw (IOException. "Malformed end of a chunk")))
      (vreset! first? false)
      (let [line (or (read-line! in) (throw (IOException. "Premature end of the response")))
            size (try (Long/parseLong (str/trim (first (str/split line #";" 2))) 16) (catch NumberFormatException _ -1))]
        (when (neg? (long size)) (throw (IOException. (str "Malformed size of a chunk: " (pr-str line)))))
        (when (zero? (long size)) (read-headers! in))
        size))))

(defn- body-stream [method status headers in done!]
  (let [length (header headers "Content-Length")
        coding (header headers "Transfer-Encoding")
        one (fn [n] (let [n (volatile! n)] (fn [] (let [r @n] (vreset! n 0) r))))
        next-size! (cond
                     (or (= method "HEAD") (<= 100 status 199) (= status 204) (= status 304)) (one 0)
                     (and coding (not (.equalsIgnoreCase "identity" coding)))
                     (if (str/ends-with? (str/lower-case coding) "chunked") (chunk-sizes in) (one nil))
                     length (let [n (parse-long length)]
                              (when-not (and n (>= (long n) 0)) (throw (ProtocolException. (str "Malformed Content-Length: " length))))
                              (one n))
                     :else (one nil))
        body (framed-stream in next-size! (nil? coding) done!)]
    ;; Nothing to read: the connection is free at once.
    (when (or (= length "0") (= method "HEAD") (= status 204) (= status 304)) (.read body))
    body))

(defn- parse-status [line]
  (let [[_ version status reason] (re-matches #"(HTTP/1\.\d) +(\d{3})(?: (.*))?" (or line ""))]
    (when-not status (throw (ProtocolException. (str "Not an HTTP response: " (pr-str line)))))
    [version (parse-long status) (or reason "")]))

;; -- requests ----------------------------------------------------------------------------

(def ^:private default-ports {"http" 80 "https" 443})

(defn parse
  "The parts of an address that a request needs."
  [address]
  (let [u (URL. (check "an address" address))
        scheme (str/lower-case (.getProtocol u)) port (.getPort u) file (.getFile u)]
    (when-not (default-ports scheme) (throw (IllegalArgumentException. (str "Not an address for HTTP: " address))))
    (when (str/blank? (.getHost u)) (throw (IllegalArgumentException. (str "There is no host in " address))))
    (when (str/includes? file " ") (throw (IllegalArgumentException. (str "Illegal character in an address: " address))))
    {:scheme scheme
     :host (str/replace (.getHost u) #"^\[|\]$" "")
     :port (if (neg? port) (default-ports scheme) port)
     :authority (str (.getHost u) (when-not (or (neg? port) (= port (default-ports scheme))) (str ":" port)))
     :path (cond (= "" file) "/" (str/starts-with? file "?") (str "/" file) :else file)}))

(defn- direct?
  "Whether http.nonProxyHosts has the host."
  [host]
  (some #(re-matches (re-pattern (str "(?i)" (str/join ".*" (map (fn [part] (java.util.regex.Pattern/quote part)) (str/split % #"\*" -1))))) host)
        (str/split (or (System/getProperty "http.nonProxyHosts") "localhost|127.*|::1|0.0.0.0") #"\|")))

(defn- proxy-for
  "[host port] of the proxy that the system properties of Java name, or nil."
  [{:keys [scheme host]}]
  (let [named (System/getProperty (str scheme ".proxyHost"))]
    (when-not (or (str/blank? named) (direct? host))
      [named (or (some-> (System/getProperty (str scheme ".proxyPort")) parse-long) (default-ports scheme))])))

(defn- bytes-of ^bytes [^String s] (.getBytes s "UTF-8"))

(defn- open! [{:keys [scheme host port]} via layer connect-timeout read-timeout]
  (let [[to at] (or via [host port])
        socket (socket-to to at connect-timeout)]
    (.setSoTimeout socket (int read-timeout))
    (if (= scheme "http")
      (plain socket)
      (do
        (when via
          (try
            (let [name (str (if (str/includes? host ":") (str "[" host "]") host) ":" port) {:keys [in write]} (plain socket)]
              (write (bytes-of (str "CONNECT " name " HTTP/1.1\r\nHost: " name "\r\n\r\n")))
              (let [[_ status reason] (parse-status (read-line! in))]
                (read-headers! in)
                (when-not (= 200 status) (throw (IOException. (str "The proxy refused to connect to " name ": " status " " reason))))))
            (catch Throwable e (.close socket) (throw e))))
        (if layer
          (plain (try (layer socket host port) (catch Throwable e (.close socket) (throw e))))
          (secure socket host))))))

(defn- send! [{:keys [write]} head body]
  (cond
    (instance? InputStream body)
    (let [buffer (byte-array buffer-size)]
      (write head)
      (loop []
        (let [n (.read ^InputStream body buffer)]
          (if (neg? n)
            (write (bytes-of "0\r\n\r\n"))
            (do (when (pos? n)
                  (let [out (ByteArrayOutputStream. (+ n 16))]
                    (.write out (bytes-of (str (Long/toHexString n) "\r\n")))
                    (.write out buffer 0 n)
                    (.write out (bytes-of "\r\n"))
                    (write (.toByteArray out))))
                (recur))))))
    ;; One packet if it fits.
    (and body (< (alength ^bytes body) (long buffer-size)))
    (write (let [out (ByteArrayOutputStream.)] (.write out ^bytes head) (.write out ^bytes body) (.toByteArray out)))
    :else (do (write head) (when body (write body)))))

(defn- respond [connection method keep?]
  (let [in (:in connection)
        line (read-line! in)]
    ;; nil if the server had closed the connection before.
    (when line
      (loop [line line]
        (let [[version status reason] (parse-status line) headers (read-headers! in)]
          (if (and (<= 100 status 199) (not= status 101))
            (recur (read-line! in))
            (let [options (str/lower-case (or (header headers "Connection") ""))
                  keep? (and keep? (if (= version "HTTP/1.1") (not (str/includes? options "close")) (str/includes? options "keep-alive")))
                  done! (fn [whole] (if (and whole keep?) (keep! connection) (close-quietly connection)))]
              {:status status :reason reason :version version :headers headers
               :body (body-stream method status headers in done!)})))))))

(defn request
  "Sends a request and returns a map of the response: :status, :reason, :version,
  :headers, pairs of names and values as the server sent them, and :body, an
  InputStream. Whoever does not read it to its end has to close it.

    :url      the address, http or https
    :method   GET by default
    :headers  pairs of names and values, or a map
    :body     a byte array, or an InputStream, which is sent in chunks
    :connect-timeout, :read-timeout  in milliseconds, 0 for none, which is the default
    :tls      for https, a layer as in spool.tls instead of the client there"
  [{:keys [url method headers body connect-timeout read-timeout tls] :or {method "GET" connect-timeout 0 read-timeout 0}}]
  (let [method (check "a method" method)
        {:keys [scheme host port authority path] :as to} (parse url)
        via (proxy-for to)
        given (set (map (comp str/lower-case str first) headers))
        lines (concat
                [(str method " " (if (and via (= scheme "http")) (str "http://" authority path) path) " HTTP/1.1")]
                (when-not (given "host") [(str "Host: " authority)])
                (when-not (given "user-agent") [(str "User-Agent: spool/" (System/getProperty "spool.version" "1"))])
                (when-not (given "accept") ["Accept: */*"])
                (cond (instance? InputStream body) ["Transfer-Encoding: chunked"]
                      body [(str "Content-Length: " (alength ^bytes body))]
                      (#{"POST" "PUT" "PATCH"} method) ["Content-Length: 0"])
                (for [[k v] headers :when (not (#{"content-length" "transfer-encoding"} (str/lower-case (str k))))]
                  (str (check "a header" k) ": " (check "a header" v))))
        head (bytes-of (str (str/join "\r\n" lines) "\r\n\r\n"))
        keep? (not (some-> (header headers "Connection") str/lower-case (str/includes? "close")))
        layer (when (= scheme "https") (or tls (tls/layer)))
        key [scheme host port via layer]
        exchange (fn [connection]
                   (try
                     (.setSoTimeout ^Socket (:socket connection) (int read-timeout))
                     (send! connection head body)
                     (or (respond connection method keep?) (close-quietly connection))
                     (catch Throwable e (close-quietly connection) (throw e))))
        ;; The server can close an old connection at any time. What can be sent twice
        ;; is sent over a new one then.
        again? (and (not (instance? InputStream body)) (#{"GET" "HEAD" "OPTIONS" "PUT" "DELETE"} method))]
    (or (when-let [old (and again? (take-idle! key))]
          (try (exchange old)
               (catch SocketTimeoutException e (throw e))
               (catch IOException _ nil)))
        (exchange (assoc (open! to via layer connect-timeout read-timeout) :key key))
        (throw (IOException. (str "The server " host " closed the connection without an answer"))))))
