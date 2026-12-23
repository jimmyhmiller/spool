(import '(java.nio ByteBuffer) '(java.security KeyStore) '(javax.net.ssl KeyManagerFactory SSLContext SSLEngine SSLEngineResult SSLEngineResult$HandshakeStatus SSLEngineResult$Status
         SNIHostName SSLParameters SSLSession SSLSocket SSLServerSocket TrustManagerFactory X509TrustManager X509ExtendedTrustManager TrustManager) '(java.security.cert X509Certificate CertificateException))
(def d (if (.exists (java.io.File. "ssl")) "ssl" "tests/aot/as-jvm/ssl"))
(def pw (.toCharArray "secret"))
(defmacro t [l & xs] `(println ~l (try (let [r# (do ~@xs)] (if (nil? r#) "nil" (pr-str r#))) (catch Throwable e# (str (.getName (class e#)) ": " (ex-message e#))))))
(defn store [f] (let [k (KeyStore/getInstance "PKCS12")] (with-open [in (java.io.FileInputStream. (str d "/" f))] (.load k in pw)) k))
(defn kms [f] (.getKeyManagers (doto (KeyManagerFactory/getInstance (KeyManagerFactory/getDefaultAlgorithm)) (.init (store f) pw))))
(defn tms [f] (.getTrustManagers (doto (TrustManagerFactory/getInstance (TrustManagerFactory/getDefaultAlgorithm)) (.init ^KeyStore (store f)))))
(defn context [k t] (doto (SSLContext/getInstance "TLS") (.init (when k (kms k)) (if (string? t) (tms t) t) nil)))
(def server-context (context "server.p12" "trust.p12"))
(def client-context (context nil "trust.p12"))

(defn run
  "Shake hands between two engines, and answer the steps."
  [^SSLEngine a ^SSLEngine b]
  (let [ab (ByteBuffer/allocate 40000) ba (ByteBuffer/allocate 40000) none (ByteBuffer/allocate 0) app (ByteBuffer/allocate 20000) done (atom {})]
    (.beginHandshake a) (.beginHandshake b)
    (loop [n 0]
      (doseq [[k ^SSLEngine e ^ByteBuffer out ^ByteBuffer in] [[:client a ab ba] [:server b ba ab]]]
        (loop [i 0]
          (let [s (str (.getHandshakeStatus e))
                r (case s
                    "NEED_WRAP" (.wrap e none out)
                    "NEED_UNWRAP" (do (.flip in) (try (.unwrap e in app) (finally (.compact in))))
                    "NEED_TASK" (do (loop [] (when-let [r (.getDelegatedTask e)] (.run ^Runnable r) (recur))) nil)
                    nil)]
            (when (and r (= "FINISHED" (str (.getHandshakeStatus ^SSLEngineResult r)))) (swap! done update k (fnil inc 0)))
            (when (and (< i 50) (or (= s "NEED_TASK") (and r (= "OK" (str (.getStatus ^SSLEngineResult r)))))) (recur (inc i))))))
      (when (and (< n 20) (not= #{:client :server} (set (keys @done)))) (recur (inc n))))
    ;; what is left, like tickets
    (.flip ba) (while (.hasRemaining ba) (.unwrap a ba app))
    (into (sorted-map) @done)))
(defn send-text [^SSLEngine a ^SSLEngine b ^String s]
  (let [net (ByteBuffer/allocate 40000) out (ByteBuffer/allocate 20000) src (ByteBuffer/wrap (.getBytes s))
        w (.wrap a src net) _ (.flip net) u (.unwrap b net out)]
    [(str (.getStatus w)) (str (.getHandshakeStatus w)) (.bytesConsumed w) (pos? (.bytesProduced w)) (str (.getStatus u)) (= (.bytesConsumed u) (.bytesProduced w)) (.bytesProduced u) (String. (.array out) 0 (.position out))]))
(defn pair [cc sc host prepare]
  (let [c (.createSSLEngine ^SSLContext cc host 443) s (.createSSLEngine ^SSLContext sc)]
    (.setUseClientMode c true) (.setUseClientMode s false) (prepare c s) [c s]))
(defn shown [^SSLEngine e]
  (let [s (.getSession e)] [(.getProtocol s) (.getApplicationProtocol e) (try (str (.getPeerPrincipal s)) (catch Exception e (str (class e) (ex-message e)))) (some-> (.getLocalPrincipal s) str) (.isValid s) (.getPeerHost s) (.getPeerPort s)]))
(defn with-parameters [^SSLEngine e f] (let [p (.getSSLParameters e)] (f p) (.setSSLParameters e p)))
(defn https! [^SSLEngine e] (with-parameters e (fn [^SSLParameters p] (.setEndpointIdentificationAlgorithm p "HTTPS"))))
(defn attempt [cc sc host prepare] (let [[c s] (pair cc sc host prepare)] [(run c s) (shown c) (shown s)]))

(t "before" (let [e (.createSSLEngine ^SSLContext client-context)] [(str (.getHandshakeStatus e)) (.getPeerHost e) (.getPeerPort e) (.isInboundDone e) (.isOutboundDone e) (.getProtocol (.getSession e)) (.getCipherSuite (.getSession e)) (.getApplicationProtocol e) (.getUseClientMode e)]))
(t "plain" (attempt client-context server-context "localhost" (fn [_ _])))
(t "suite" (let [[^SSLEngine c s] (pair client-context server-context "localhost" (fn [_ _]))] (run c s) (.startsWith (.getCipherSuite (.getSession c)) "TLS_AES")))
(t "1.2" (attempt client-context server-context "localhost" (fn [^SSLEngine c _] (.setEnabledProtocols c (into-array String ["TLSv1.2"])))))
(t "1.2 suite" (let [[^SSLEngine c s] (pair client-context server-context "x" (fn [^SSLEngine c _] (.setEnabledProtocols c (into-array String ["TLSv1.2"])) (.setEnabledCipherSuites c (into-array String ["TLS_ECDHE_RSA_WITH_AES_128_GCM_SHA256"]))))]
                 (run c s) [(.getCipherSuite (.getSession c)) (str (.getPeerPrincipal (.getSession c))) (seq (.getEnabledCipherSuites c))]))
(t "https" (attempt client-context server-context "localhost" (fn [c _] (https! c))))
(t "https by address" (attempt client-context server-context "127.0.0.1" (fn [c _] (https! c))))
(t "wrong name" (attempt client-context server-context "example.org" (fn [c _] (https! c))))
(t "wrong address" (attempt client-context server-context "127.0.0.2" (fn [c _] (https! c))))
(t "wildcard" (first (attempt client-context server-context "a.example.com" (fn [c _] (https! c)))))
(t "alpn" (map second (rest (attempt client-context server-context "localhost" (fn [c s] (with-parameters c (fn [^SSLParameters p] (.setApplicationProtocols p (into-array String ["h2" "http/1.1"])))) (with-parameters s (fn [^SSLParameters p] (.setApplicationProtocols p (into-array String ["http/1.1"])))))))))
(t "alpn of one side" (map second (rest (attempt client-context server-context "localhost" (fn [c s] (with-parameters c (fn [^SSLParameters p] (.setApplicationProtocols p (into-array String ["h2"])))))))))
(t "client certificate" (attempt (context "client.p12" "trust.p12") server-context "localhost" (fn [_ ^SSLEngine s] (.setNeedClientAuth s true))))
(t "wanted, none" (take 2 (attempt client-context server-context "localhost" (fn [_ ^SSLEngine s] (.setWantClientAuth s true)))))
(t "nobody trusts" (attempt (context nil "user.p12") server-context "localhost" (fn [_ _])))
(def seen (atom []))
(def trusting (into-array TrustManager [(reify X509TrustManager (checkServerTrusted [_ chain auth] (swap! seen conj [(count chain) (str (.getSubjectX500Principal ^X509Certificate (first chain)))])) (checkClientTrusted [_ _ _]) (getAcceptedIssuers [_] (make-array X509Certificate 0)))]))
(t "trusts all" [(first (attempt (context nil trusting) server-context "localhost" (fn [_ _]))) @seen])
(t "trusts all, checks the name" (first (attempt (context nil trusting) server-context "example.org" (fn [c _] (https! c)))))
(t "extended" (first (attempt (context nil (into-array TrustManager [(proxy [X509ExtendedTrustManager] [] (checkServerTrusted ([_ _] (throw (Exception. "no"))) ([chain auth engine] (reset! seen [(instance? SSLEngine engine) (count chain)]))) (getAcceptedIssuers [] (make-array X509Certificate 0)))]))
                       server-context "example.org" (fn [c _] (https! c)))) @seen)
(t "refuses" (attempt (context nil (into-array TrustManager [(reify X509TrustManager (checkServerTrusted [_ _ _] (throw (CertificateException. "not today"))) (getAcceptedIssuers [_] (make-array X509Certificate 0)))])) server-context "localhost" (fn [_ _])))
(doseq [versions [["TLSv1.3"] ["TLSv1.2"]]]
  (let [[^SSLEngine c ^SSLEngine s] (pair client-context server-context "localhost" (fn [^SSLEngine c _] (.setEnabledProtocols c (into-array String versions))))]
    (println versions)
    (t "shaken" (run c s))
    (t "to the server" (send-text c s "hello"))
    (t "to the client" (send-text s c "Grüße"))
    (t "small buffers" (let [out (ByteBuffer/allocate 10) net (ByteBuffer/allocate 40000)] [(str (.wrap c (ByteBuffer/wrap (.getBytes "hello")) out)) (do (.wrap c (ByteBuffer/wrap (byte-array 300)) net) (.flip net) (str (.unwrap s net (ByteBuffer/allocate 10)))) (.position net)
                          (let [part (.duplicate net)] (.limit part 20) (str (.unwrap s part (ByteBuffer/allocate 20000)))) (.bytesProduced (.unwrap s net (ByteBuffer/allocate 20000)))]))
    (t "several" (let [net (ByteBuffer/allocate 40000) x (ByteBuffer/allocate 3) y (ByteBuffer/allocate 16384) r (.wrap c (into-array ByteBuffer [(ByteBuffer/wrap (.getBytes "abc")) (ByteBuffer/wrap (.getBytes "defg"))]) net) _ (.flip net) u (.unwrap s net (into-array ByteBuffer [x y]))]
                   [(.bytesConsumed r) (.bytesProduced u) (String. (.array x)) (String. (.array y) 0 (.position y))]))
    (t "large" (let [net (ByteBuffer/allocate 40000) src (ByteBuffer/wrap (byte-array 50000)) r (.wrap c src net)] (.flip net) (.unwrap s net (ByteBuffer/allocate 20000)) [(<= 15000 (.bytesConsumed r) 16384) (.remaining net)]))
    (t "nonsense" (.unwrap ^SSLEngine (second (pair client-context server-context "x" (fn [_ _]))) (ByteBuffer/wrap (.getBytes "HTTP/1.1 400 Bad")) (ByteBuffer/allocate 20000)))
    (t "close" (let [net (ByteBuffer/allocate 40000) net2 (ByteBuffer/allocate 40000) app (ByteBuffer/allocate 20000) none (ByteBuffer/allocate 0) both (fn [^SSLEngineResult r] [(str (.getStatus r)) (str (.getHandshakeStatus r)) (pos? (.bytesProduced r))])]
                 (.closeOutbound c)
                 [(str (.getHandshakeStatus c)) (.isOutboundDone c) (both (.wrap c none net)) (.isOutboundDone c) (str (.getHandshakeStatus c))
                  (do (.flip net) (both (.unwrap s net app))) (.isInboundDone s) (str (.getHandshakeStatus s))
                  (do (.closeOutbound s) (both (.wrap s none net2))) (str (.getHandshakeStatus s)) (do (.flip net2) (both (.unwrap c net2 app))) (.isInboundDone c) (str (.getHandshakeStatus c)) (both (.wrap c none net))]))))
(t "truncated" (let [[^SSLEngine c s] (pair client-context server-context "x" (fn [_ _]))] (run c s) (.closeInbound c)))
(t "no mode" (.beginHandshake (.createSSLEngine ^SSLContext server-context)))
(t "protocol" (.setEnabledProtocols (.createSSLEngine ^SSLContext server-context) (into-array String ["TLSv9"])))
(t "suite" (.setEnabledCipherSuites (.createSSLEngine ^SSLContext server-context) (into-array String ["TLS_NOPE"])))
(t "not ready" (.createSSLEngine (SSLContext/getInstance "TLS")))
(t "unknown" (SSLContext/getInstance "Nope"))
(t "names" [(.getProtocol (SSLContext/getDefault)) (.getProtocol ^SSLContext server-context) (str (SNIHostName. "a.b")) (= (SNIHostName. "a.b") (SNIHostName. "A.b")) (.getAsciiName (SNIHostName. "bücher.de"))])
(t "enums" [(map str (SSLEngineResult$Status/values)) (map #(.ordinal ^Enum %) (SSLEngineResult$HandshakeStatus/values)) (str (SSLEngineResult$Status/valueOf "OK")) (identical? SSLEngineResult$Status/OK (SSLEngineResult$Status/valueOf "OK"))])
(t "result" (str (SSLEngineResult. SSLEngineResult$Status/OK SSLEngineResult$HandshakeStatus/NEED_WRAP 1 2)))

;; sockets
(defn serve [context prepare f]
  (let [s ^SSLServerSocket (.createServerSocket (.getServerSocketFactory ^SSLContext context) 0 5 (java.net.InetAddress/getByName "127.0.0.1"))]
    (prepare s)
    [s (future (try (with-open [c (.accept s)] (f c)) (catch Throwable e (str (.getName (class e))))))]))
(defn echo [^SSLSocket c] (let [r (java.io.BufferedReader. (java.io.InputStreamReader. (.getInputStream c))) line (.readLine r)] (doto (.getOutputStream c) (.write (.getBytes (str "echo " line "\n"))) (.flush)) [line (.readLine r) (.getProtocol (.getSession c)) (try (str (.getPeerPrincipal (.getSession c))) (catch Exception e (ex-message e)))]))
(defn talk [^SSLSocket s] (doto (.getOutputStream s) (.write (.getBytes "hi\n")) (.flush)) (.readLine (java.io.BufferedReader. (java.io.InputStreamReader. (.getInputStream s)))))
(defn exchange [cc prepare connect]
  (let [[^SSLServerSocket l f] (serve server-context prepare echo)
        r (try (with-open [^SSLSocket s (connect (.getSocketFactory ^SSLContext cc) (.getLocalPort l))]
            [(talk s) (.isConnected s) (.isClosed s) (.getProtocol (.getSession s)) (str (.getPeerPrincipal (.getSession s))) (.getUseClientMode s) (instance? java.net.Socket s)])
            (catch Throwable e [(.getName (class e)) (ex-message e)]))]
    (try [r (deref f 20000 :late)] (finally (.close l)))))
(t "socket" (exchange client-context identity (fn [f port] (.createSocket f "127.0.0.1" (int port)))))
(t "over a socket" (exchange client-context identity (fn [f port] (.createSocket f (java.net.Socket. "127.0.0.1" (int port)) "localhost" (int port) true))))
(t "connected later" (exchange client-context identity (fn [f port] (doto (.createSocket f) (.connect (java.net.InetSocketAddress. "127.0.0.1" (int port)) 5000) (.setSoTimeout 5000)))))
(t "with a certificate" (exchange (context "client.p12" "trust.p12") (fn [^SSLServerSocket s] (.setNeedClientAuth s true)) (fn [f port] (.createSocket f "127.0.0.1" (int port)))))
(t "distrusted" (first (exchange (context nil "user.p12") identity (fn [f port] (.createSocket f "127.0.0.1" (int port))))))
(t "wrong host" (first (exchange client-context identity (fn [f port] (let [s ^SSLSocket (.createSocket f (java.net.Socket. "127.0.0.1" (int port)) "example.org" (int port) true) p (.getSSLParameters s)] (.setEndpointIdentificationAlgorithm p "HTTPS") (.setSSLParameters s p) s)))))
(t "listener" (let [p (promise)] [(ffirst (exchange client-context identity (fn [f port] (doto ^SSLSocket (.createSocket f "127.0.0.1" (int port)) (.addHandshakeCompletedListener (reify javax.net.ssl.HandshakeCompletedListener (handshakeCompleted [_ e] (deliver p (.getProtocol (.getSession e))))))))))  (deref p 5000 :late)]))
(t "timeout" (let [l (java.net.ServerSocket. 0)] (try (let [s (doto (java.net.Socket. "127.0.0.1" (.getLocalPort l)) (.setSoTimeout 100))] (.startHandshake ^SSLSocket (.createSocket (.getSocketFactory ^SSLContext client-context) s "x" 1 true))) (finally (.close l)))))
(t "plain server" (let [l (java.net.ServerSocket. 0) f (future (with-open [c (.accept l)] (.read (.getInputStream c)) (.write (.getOutputStream c) (.getBytes "HTTP/1.1 400 Bad Request\r\n\r\n")) (.flush (.getOutputStream c)) (Thread/sleep 200)))]
                    (try (.startHandshake ^SSLSocket (.createSocket (.getSocketFactory ^SSLContext client-context) "127.0.0.1" (.getLocalPort l))) (finally (.close l)))))
(t "large both ways" (let [n 3000000 [^SSLServerSocket l f] (serve server-context identity (fn [^SSLSocket c] (let [w (future (doto (.getOutputStream c) (.write (byte-array n (byte 1))) (.flush)))] [(count (.readNBytes (.getInputStream c) n)) @w]) :ok))]
   (try (with-open [s ^SSLSocket (.createSocket (.getSocketFactory ^SSLContext client-context) "127.0.0.1" (.getLocalPort l))]
     (let [w (future (doto (.getOutputStream s) (.write (byte-array n (byte 2))) (.flush)) :sent) b (.readNBytes (.getInputStream s) n)] [(reduce + b) @w @f])) (finally (.close l)))))
(shutdown-agents)
