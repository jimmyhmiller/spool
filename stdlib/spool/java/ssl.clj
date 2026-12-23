(ns spool.java.ssl
  "The classes of javax.net.ssl: SSLContext, SSLEngine, SSLSocket, SSLServerSocket,
  their factories and parameters, and the managers of keys and of trust. OpenSSL does
  the work in memory, as in spool.tls, so that an engine never touches a socket and a
  socket can have any transport. A trust manager of the program decides during the
  handshake, before anything of the program is sent."
  (:require [clojure.string :as str]
            [spool.ffi :as ffi]
            [spool.java :refer [defclass! defstatics!]]
            [spool.java.certificates :as certificates]
            [spool.java.idn]
            [spool.java.key-store]
            [spool.java.keys :as keys]
            [spool.java.security]
            [spool.tls :as tls])
  (:import (java.io ByteArrayOutputStream IOException InputStream OutputStream)
           (java.net InetAddress InetSocketAddress ServerSocket Socket SocketException)
           (java.nio ByteBuffer)
           (java.security KeyStore)
           (java.security.cert Certificate CertificateException X509Certificate)
           (javax.net.ssl SSLException SSLHandshakeException X509KeyManager X509TrustManager)))

(doseq [[name & bases] [["java.security.KeyManagementException" "java.security.KeyException"]
                        ["javax.net.ssl.SSLPeerUnverifiedException" "javax.net.ssl.SSLException"]
                        ["javax.net.ssl.SSLProtocolException" "javax.net.ssl.SSLException"]
                        ["javax.net.ssl.SSLKeyException" "javax.net.ssl.SSLException"]
                        ["javax.net.ssl.X509ExtendedTrustManager" "java.lang.Object" "javax.net.ssl.X509TrustManager"]
                        ["javax.net.ssl.X509ExtendedKeyManager" "java.lang.Object" "javax.net.ssl.X509KeyManager"]
                        ["javax.net.ssl.HostnameVerifier" "java.lang.Object"]
                        ["javax.net.ssl.SSLSession" "java.lang.Object"]
                        ["javax.net.ssl.SSLSessionContext" "java.lang.Object"]
                        ["javax.net.ssl.SNIServerName" "java.lang.Object"]
                        ["javax.net.SocketFactory" "java.lang.Object"]
                        ["javax.net.ServerSocketFactory" "java.lang.Object"]
                        ["javax.net.ssl.ManagerFactoryParameters" "java.lang.Object"]]]
  (defclass! name bases))

(defn- of-class
  "A proxy as an instance of a class."
  [name x]
  (spool.host/classify-proxy! (spool.host/declare-class! name ["java.lang.Object"]) x))
(defn- illegal [& message] (throw (IllegalArgumentException. ^String (apply str message))))

(defn- defconstants! [class-name names]
  (defclass! class-name ["java.lang.Enum"])
  (let [all (into {} (map-indexed
                       (fn [i n] [n (of-class class-name
                                      (proxy [Object] []
                                        (name [] n) (toString [] n) (ordinal [] i)
                                        (compareTo [o] (- (long i) (long (.ordinal ^Enum o))))))]))
                  names)]
    (defstatics! class-name
      (assoc all
             "values" (fn [] (into-array Object (map all names)))
             "valueOf" (fn [n] (or (all n) (illegal "No enum constant " (str/replace class-name "$" ".") "." n)))))
    all))
(def ^:private statuses (defconstants! "javax.net.ssl.SSLEngineResult$Status" ["BUFFER_UNDERFLOW" "BUFFER_OVERFLOW" "OK" "CLOSED"]))
(def ^:private handshakes
  (defconstants! "javax.net.ssl.SSLEngineResult$HandshakeStatus" ["NOT_HANDSHAKING" "FINISHED" "NEED_TASK" "NEED_WRAP" "NEED_UNWRAP" "NEED_UNWRAP_AGAIN"]))

;; -- OpenSSL -------------------------------------------------------------------------------

(ffi/defcfn ^:private c-method "TLS_method" [] :pointer)
(ffi/defcfn ^:private c-ctx-new "SSL_CTX_new" [:pointer] :pointer)
(ffi/defcfn ^:private c-ctx-free "SSL_CTX_free" [:pointer] :void)
(ffi/defcfn ^:private c-ctx-ctrl "SSL_CTX_ctrl" [:pointer :int :int64 :pointer] :int64)
(ffi/defcfn ^:private c-ctx-certificate "SSL_CTX_use_certificate" [:pointer :pointer] :int)
(ffi/defcfn ^:private c-ctx-key "SSL_CTX_use_PrivateKey" [:pointer :pointer] :int)
(ffi/defcfn ^:private c-ctx-verifier "SSL_CTX_set_cert_verify_callback" [:pointer :pointer :pointer] :void)
(ffi/defcfn ^:private c-ctx-alpn "SSL_CTX_set_alpn_select_cb" [:pointer :pointer :pointer] :void)
(ffi/defcfn ^:private c-ctx-ciphers "SSL_CTX_get_ciphers" [:pointer] :pointer)
(ffi/defcfn ^:private c-new "SSL_new" [:pointer] :pointer)
(ffi/defcfn ^:private c-free "SSL_free" [:pointer] :void)
(ffi/defcfn ^:private c-ctrl "SSL_ctrl" [:pointer :int :int64 :pointer] :int64)
(ffi/defcfn ^:private c-set-verify "SSL_set_verify" [:pointer :int :pointer] :void)
(ffi/defcfn ^:private c-set-bio "SSL_set_bio" [:pointer :pointer :pointer] :void)
(ffi/defcfn ^:private c-connecting "SSL_set_connect_state" [:pointer] :void)
(ffi/defcfn ^:private c-accepting "SSL_set_accept_state" [:pointer] :void)
(ffi/defcfn ^:private c-set-options "SSL_set_options" [:pointer :uint64] :uint64)
(ffi/defcfn ^:private c-set-tickets "SSL_set_num_tickets" [:pointer :size_t] :int)
(ffi/defcfn ^:private c-set-alpn "SSL_set_alpn_protos" [:pointer :pointer :uint] :int)
(ffi/defcfn ^:private c-get-alpn "SSL_get0_alpn_selected" [:pointer :pointer :pointer] :void)
(ffi/defcfn ^:private c-old-suites "SSL_set_cipher_list" [:pointer :string] :int)
(ffi/defcfn ^:private c-new-suites "SSL_set_ciphersuites" [:pointer :string] :int)
(ffi/defcfn ^:private c-suite-name "OPENSSL_cipher_name" [:string] :string)
(ffi/defcfn ^:private c-standard-name "SSL_CIPHER_standard_name" [:pointer] :string)
(ffi/defcfn ^:private c-current-suite "SSL_get_current_cipher" [:pointer] :pointer)
(ffi/defcfn ^:private c-pending-suite "SSL_get_pending_cipher" [:pointer] :pointer)
(ffi/defcfn ^:private c-version "SSL_get_version" [:pointer] :string)
(ffi/defcfn ^:private c-session "SSL_get_session" [:pointer] :pointer)
(ffi/defcfn ^:private c-session-id "SSL_SESSION_get_id" [:pointer :pointer] :pointer)
(ffi/defcfn ^:private c-handshake "SSL_do_handshake" [:pointer] :int)
(ffi/defcfn ^:private c-read "SSL_read" [:pointer :pointer :int] :int)
(ffi/defcfn ^:private c-write "SSL_write" [:pointer :pointer :int] :int)
(ffi/defcfn ^:private c-want "SSL_want" [:pointer] :int)
(ffi/defcfn ^:private c-shutdown "SSL_shutdown" [:pointer] :int)
(ffi/defcfn ^:private c-get-shutdown "SSL_get_shutdown" [:pointer] :int)
(ffi/defcfn ^:private c-bio-new "BIO_new" [:pointer] :pointer)
(ffi/defcfn ^:private c-bio-memory "BIO_s_mem" [] :pointer)
(ffi/defcfn ^:private c-bio-read "BIO_read" [:pointer :pointer :int] :int)
(ffi/defcfn ^:private c-bio-write "BIO_write" [:pointer :pointer :int] :int)
(ffi/defcfn ^:private c-bio-ctrl "BIO_ctrl" [:pointer :int :int64 :pointer] :int64)
(ffi/defcfn ^:private c-error "ERR_get_error" [] :ulong)
(ffi/defcfn ^:private c-forget-errors "ERR_clear_error" [] :void)
(ffi/defcfn ^:private c-reason "ERR_reason_error_string" [:ulong] :string)
(ffi/defcfn ^:private c-stack-size "OPENSSL_sk_num" [:pointer] :int)
(ffi/defcfn ^:private c-stack-item "OPENSSL_sk_value" [:pointer :int] :pointer)
(ffi/defcfn ^:private c-stack-new "OPENSSL_sk_new_null" [] :pointer)
(ffi/defcfn ^:private c-stack-push "OPENSSL_sk_push" [:pointer :pointer] :int)
(ffi/defcfn ^:private c-stack-free "OPENSSL_sk_free" [:pointer] :void)
(ffi/defcfn ^:private c-decode "d2i_X509" [:pointer :pointer :long] :pointer)
(ffi/defcfn ^:private c-encode "i2d_X509" [:pointer :pointer] :int)
(ffi/defcfn ^:private c-free-certificate "X509_free" [:pointer] :void)
(ffi/defcfn ^:private c-check-host "X509_check_host" [:pointer :string :size_t :uint :pointer] :int)
(ffi/defcfn ^:private c-check-ip "X509_check_ip_asc" [:pointer :string :uint] :int)
(ffi/defcfn ^:private c-store-new "X509_STORE_new" [] :pointer)
(ffi/defcfn ^:private c-store-free "X509_STORE_free" [:pointer] :void)
(ffi/defcfn ^:private c-store-defaults "X509_STORE_set_default_paths" [:pointer] :int)
(ffi/defcfn ^:private c-store-add "X509_STORE_add_cert" [:pointer :pointer] :int)
(ffi/defcfn ^:private c-store-flags "X509_STORE_set_flags" [:pointer :ulong] :int)
(ffi/defcfn ^:private c-check-new "X509_STORE_CTX_new" [] :pointer)
(ffi/defcfn ^:private c-check-free "X509_STORE_CTX_free" [:pointer] :void)
(ffi/defcfn ^:private c-check-init "X509_STORE_CTX_init" [:pointer :pointer :pointer :pointer] :int)
(ffi/defcfn ^:private c-check-purpose "X509_STORE_CTX_set_default" [:pointer :string] :int)
(ffi/defcfn ^:private c-check-chain "X509_STORE_CTX_get0_untrusted" [:pointer] :pointer)
(ffi/defcfn ^:private c-check-error "X509_STORE_CTX_get_error" [:pointer] :int)
(ffi/defcfn ^:private c-check-set-error "X509_STORE_CTX_set_error" [:pointer :int] :void)
(ffi/defcfn ^:private c-check-text "X509_verify_cert_error_string" [:long] :string)
(ffi/defcfn ^:private c-verify "X509_verify_cert" [:pointer] :int)
(ffi/defcfn ^:private c-default-file "X509_get_default_cert_file" [] :string)
(ffi/defcfn ^:private c-default-directory "X509_get_default_cert_dir" [] :string)

(def ^:private SET-CACHE-MODE 44) (def ^:private SET-HOSTNAME 55) (def ^:private CHAIN-CERTIFICATE 89)
(def ^:private SET-MIN-VERSION 123) (def ^:private SET-MAX-VERSION 124)
(def ^:private NO-TICKET 0x4000) (def ^:private PARTIAL-CHAIN 0x80000)
(def ^:private READING 3)

(defn- ready! [] (when-let [e (tls/load-error)] (throw (SSLException. ^String e))))
(defn- reason
  "What OpenSSL says went wrong last."
  []
  (let [e (c-error)] (c-forget-errors) (when-not (zero? e) (c-reason e))))
(defn- broken [what] (throw (SSLException. (str "OpenSSL could not " what (some->> (reason) (str ": "))))))
(defn- check [ok what] (when-not (pos? (long ok)) (broken what)))

(defn- with-certificate
  "Call f with OpenSSL's form of a certificate."
  [^Certificate c f]
  (let [b (.getEncoded c)
        x (keys/with-pointer b (fn [p] (ffi/with-alloc [at 8] (ffi/write at :pointer p) (c-decode ffi/null at (alength b)))))]
    (when (ffi/null? x) (c-forget-errors) (throw (java.security.cert.CertificateParsingException. "Invalid certificate")))
    (try (f x) (finally (c-free-certificate x)))))
(defn- from-native ^X509Certificate [x]
  (let [size (c-encode x ffi/null) b (byte-array size)]
    (keys/with-pointer b (fn [p] (ffi/with-alloc [at 8] (ffi/write at :pointer p) (c-encode x at))))
    (certificates/certificate b)))

;; -- trust -----------------------------------------------------------------------------------------

(defn- store-of
  "The certificates in a key store that are to be trusted, those of its keys among them."
  [^KeyStore store]
  (vec (distinct (keep #(.getCertificate store %) (enumeration-seq (.aliases store))))))
(defn- system-certificates []
  (ready!)
  (let [file (java.io.File. ^String (or (System/getenv "SSL_CERT_FILE") (c-default-file)))
        files (if (.isFile file) [file]
                (sort (.listFiles (java.io.File. ^String (or (System/getenv "SSL_CERT_DIR") (c-default-directory))))))]
    (vec (distinct (mapcat (fn [^java.io.File f]
                             (when (.isFile f) (with-open [in (java.io.BufferedInputStream. (java.io.FileInputStream. f))] (try (certificates/certificates in) (catch IOException _ nil)))))
                           files)))))

(defn- address? [^String host] (boolean (or (str/includes? host ":") (re-matches #"\d{1,3}(\.\d{1,3}){3}" host))))
(defn- check-name
  "Throws unless a certificate is for a host."
  [^X509Certificate c host]
  (when (str/blank? host) (throw (CertificateException. "No name of the host to check the certificate with")))
  (let [host (str/replace host #"^\[|\]$" "") address (address? host)]
    (when-not (= 1 (with-certificate c (fn [x] (if address (c-check-ip x host 0) (c-check-host x host 0 0 ffi/null)))))
      (c-forget-errors)
      (throw (CertificateException.
               (cond address (str "No subject alternative names matching IP address " host " found")
                     (some #(= 2 (first %)) (.getSubjectAlternativeNames c)) (str "No subject alternative DNS name matching " host " found.")
                     :else (str "No name matching " host " found")))))))

(defn- check-chain
  "Throws unless a store of OpenSSL trusts the chain."
  [store chain purpose]
  (let [stack (c-stack-new) context (c-check-new)]
    (try
      ((fn step [more]
         (if-let [[c & more] (seq more)]
           (with-certificate c (fn [x] (c-stack-push stack x) (step more)))
           (do
             (check (c-check-init context store (c-stack-item stack 0) stack) "check the certificate")
             (check (c-check-purpose context purpose) "check the certificate")
             (let [ok (c-verify context) error (c-check-error context)]
               (c-forget-errors)
               (when-not (= 1 ok)
                 (throw (CertificateException.
                          (if (#{2 18 19 20 21} error)
                            "PKIX path building failed: sun.security.provider.certpath.SunCertPathBuilderException: unable to find valid certification path to requested target"
                            (str "PKIX path validation failed: " (c-check-text error))))))))))
       chain)
      (finally (c-check-free context) (c-stack-free stack)))))

(defn- https? [endpoint]
  (cond (str/blank? endpoint) false
        (#{"HTTPS" "LDAPS"} (str/upper-case endpoint)) true
        :else (throw (CertificateException. (str "Unknown identification algorithm: " endpoint)))))
(declare peer-of)
(defn- trust-manager
  "The manager that trusts the certificates of a key store, or those of the system."
  [store]
  (let [trusted (delay (if store (store-of store) (system-certificates)))
        ;; Released with the manager.
        arena (ffi/auto-arena)
        native (delay
                 (ready!)
                 (let [s (c-store-new)]
                   (ffi/reinterpret s 1 arena c-store-free)
                   (c-store-flags s PARTIAL-CHAIN)
                   (if store (doseq [c @trusted] (with-certificate c (fn [x] (check (c-store-add s x) "take a certificate"))))
                     (check (c-store-defaults s) "find the certificates of the system"))
                   s))
        verify (fn [chain auth purpose]
                 (when (or (nil? chain) (zero? (count chain))) (illegal "null or zero-length certificate chain"))
                 (when (str/blank? auth) (illegal "null or zero-length authentication type"))
                 (when (and store (empty? @trusted)) (throw (CertificateException. "Unexpected error: java.security.InvalidAlgorithmParameterException: the trustAnchors parameter must be non-empty")))
                 (locking arena (check-chain @native chain purpose)))
        named (fn [chain peer] (when-let [{:keys [endpoint host]} (when peer (peer-of peer))] (when (https? endpoint) (check-name (first chain) host))))]
    (of-class "javax.net.ssl.X509ExtendedTrustManager"
      (proxy [Object] []
        (checkServerTrusted ([chain auth] (verify chain auth "ssl_server")) ([chain auth peer] (verify chain auth "ssl_server") (named chain peer)))
        (checkClientTrusted ([chain auth] (verify chain auth "ssl_client")) ([chain auth _] (verify chain auth "ssl_client")))
        (getAcceptedIssuers [] (into-array X509Certificate @trusted))))))

(defn- factory [class-name algorithm init! made]
  (let [state (volatile! nil)
        get (fn [] (or @state (throw (IllegalStateException. (str (last (str/split class-name #"\.")) " is not initialized")))))]
    (of-class class-name
      (proxy [Object] []
        (getAlgorithm [] algorithm)
        (init ([store] (if (or (nil? store) (instance? KeyStore store)) (vreset! state [(init! store nil)])
                         (throw (java.security.InvalidAlgorithmParameterException. (str "Parameters of the " (.getName (class store)) " are not supported")))) nil)
              ([store password] (vreset! state [(init! store password)]) nil))
        (getTrustManagers [] (into-array javax.net.ssl.TrustManager (get)))
        (getKeyManagers [] (into-array javax.net.ssl.KeyManager (get)))))))
(defn- deffactory! [class-name default names init!]
  (defclass! class-name ["java.lang.Object"])
  (defstatics! class-name
    {"getDefaultAlgorithm" (fn [] default)
     "getInstance" (fn [algorithm & _]
                     (when (nil? algorithm) (throw (NullPointerException. "null algorithm name")))
                     (when-not (names (str/upper-case algorithm)) (throw (java.security.NoSuchAlgorithmException. (str algorithm " " (last (str/split class-name #"\.")) " not available"))))
                     (factory class-name algorithm init! nil))}))
(deffactory! "javax.net.ssl.TrustManagerFactory" "PKIX" #{"PKIX" "SUNPKIX" "SUNX509" "X509" "X.509"} (fn [store _] (trust-manager store)))

;; -- keys -------------------------------------------------------------------------------------------

(defn- key-manager
  "The manager of the private keys in a key store."
  [^KeyStore store password]
  (let [entries (into {}
                  (when store
                    (for [alias (enumeration-seq (.aliases store)) :when (.isKeyEntry store alias)]
                      [alias {:key (.getKey store alias password) :chain (.getCertificateChain store alias)}])))
        aliases (fn [type issuers]
                  (let [type (first (str/split type #"_"))]
                    (for [[alias {:keys [^java.security.Key key chain]}] entries
                          :when (and (.equalsIgnoreCase ^String type (.getAlgorithm key))
                                     (or (empty? issuers) (some (fn [^X509Certificate c] (some #(= % (.getIssuerX500Principal c)) issuers)) chain)))]
                      alias)))
        listed (fn [type issuers] (when-let [found (seq (aliases type issuers))] (into-array String found)))
        chosen (fn [types issuers] (first (mapcat #(aliases % issuers) types)))]
    (of-class "javax.net.ssl.X509ExtendedKeyManager"
      (proxy [Object] []
        (getClientAliases [type issuers] (listed type issuers))
        (getServerAliases [type issuers] (listed type issuers))
        (chooseClientAlias [types issuers _] (chosen types issuers))
        (chooseServerAlias [type issuers _] (chosen [type] issuers))
        (chooseEngineClientAlias [types issuers _] (chosen types issuers))
        (chooseEngineServerAlias [type issuers _] (chosen [type] issuers))
        (getCertificateChain [alias] (:chain (entries alias)))
        (getPrivateKey [alias] (:key (entries alias)))))))
(deffactory! "javax.net.ssl.KeyManagerFactory" "SunX509" #{"SUNX509" "NEWSUNX509" "PKIX"} key-manager)

(def ^:private key-types ["EC" "RSA" "EdDSA"])
(defn- identities
  "The keys that a manager offers, each with its certificates."
  [manager client]
  (when manager
    (let [^X509KeyManager manager manager]
      (distinct
        (for [type key-types
              :let [alias (if client (.chooseClientAlias manager (into-array String [type]) nil nil) (.chooseServerAlias manager type nil nil))]
              :when alias
              :let [key (.getPrivateKey manager alias) chain (.getCertificateChain manager alias)]
              :when (and key (seq chain))]
          [key (vec chain)])))))

;; -- parameters ----------------------------------------------------------------------------------------------

(def ^:private protocols ["TLSv1.3" "TLSv1.2" "TLSv1.1" "TLSv1"])
(def ^:private versions {"TLSv1.3" 0x304 "TLSv1.2" 0x303 "TLSv1.1" 0x302 "TLSv1" 0x301})
(def ^:private suites
  (delay
    (ready!)
    (let [context (c-ctx-new (c-method))]
      (try (let [stack (c-ctx-ciphers context)] (mapv (fn [i] (c-standard-name (c-stack-item stack i))) (range (c-stack-size stack))))
           (finally (c-ctx-free context))))))
(defn- modern? [suite] (boolean (re-find #"^TLS_(AES|CHACHA20)_" suite)))
(defn- known-protocols [names]
  (when (nil? names) (illegal "Protocols cannot be null"))
  (doseq [n names] (when-not (or (versions n) (#{"SSLv2Hello" "SSLv3"} n)) (illegal "Unsupported protocol: " n)))
  (vec names))
(defn- known-suites [names]
  (when (empty? names) (illegal "CipherSuites cannot be null"))
  (doseq [n names] (when-not (some #{n} @suites) (illegal "Unsupported CipherSuite: " n)))
  (vec names))
(defn- strings [xs] (into-array String xs))

(defclass! "javax.net.ssl.SNIHostName" ["javax.net.ssl.SNIServerName"]
  (fn [name]
    (let [name (if (string? name) name (String. ^bytes name "UTF-8")) ascii (try (java.net.IDN/toASCII name) (catch IllegalArgumentException _ (illegal "Server name value of host_name is invalid")))]
      (when (or (str/blank? ascii) (str/ends-with? ascii ".")) (illegal "Server name value of host_name " (if (str/blank? ascii) "cannot be empty" "cannot have the trailing dot")))
      (proxy [Object] []
        (getAsciiName [] ascii) (getType [] 0) (getEncoded [] (.getBytes ^String ascii "US-ASCII"))
        (equals [o] (and (instance? javax.net.ssl.SNIHostName o) (.equalsIgnoreCase ^String ascii (.getAsciiName o))))
        (hashCode [] (.hashCode (str/lower-case ascii)))
        (toString [] (str "type=host_name (0), value=" ascii))))))

(defn- defaults [client] {:client client :protocols ["TLSv1.3" "TLSv1.2"] :alpn [] :creation true :ordered true})
(defn- parameters
  "An SSLParameters over the settings in an atom."
  [state]
  (proxy [Object] []
    (getProtocols [] (some-> (:protocols @state) strings)) (setProtocols [x] (swap! state assoc :protocols (some-> x vec)) nil)
    (getCipherSuites [] (some-> (:suites @state) strings)) (setCipherSuites [x] (swap! state assoc :suites (some-> x vec)) nil)
    (getEndpointIdentificationAlgorithm [] (:endpoint @state)) (setEndpointIdentificationAlgorithm [x] (swap! state assoc :endpoint x) nil)
    (getServerNames [] (some-> (:server-names @state) (java.util.Collections/unmodifiableList)))
    (setServerNames [x] (swap! state assoc :server-names (some-> x vec)) nil)
    (getApplicationProtocols [] (strings (:alpn @state)))
    (setApplicationProtocols [x]
      (when (or (nil? x) (some str/blank? x)) (illegal (if (nil? x) "protocols was null" "An element of protocols was null/empty")))
      (swap! state assoc :alpn (vec x)) nil)
    (getNeedClientAuth [] (boolean (:need @state))) (setNeedClientAuth [x] (swap! state assoc :need x :want false) nil)
    (getWantClientAuth [] (boolean (:want @state))) (setWantClientAuth [x] (swap! state assoc :want x :need false) nil)
    (getUseCipherSuitesOrder [] (:ordered @state)) (setUseCipherSuitesOrder [x] (swap! state assoc :ordered x) nil)
    (getAlgorithmConstraints [] nil)
    (setAlgorithmConstraints [x] (when x (throw (UnsupportedOperationException. "SSLParameters.setAlgorithmConstraints is not supported"))))
    (getSNIMatchers [] nil)
    (setSNIMatchers [x] (when (seq x) (throw (UnsupportedOperationException. "SSLParameters.setSNIMatchers is not supported"))))))
(defclass! "javax.net.ssl.SSLParameters" ["java.lang.Object"]
  (fn ([] (parameters (atom {:alpn [] :ordered true})))
      ([suites] (parameters (atom {:alpn [] :ordered true :suites (some-> suites vec)})))
      ([suites protocols] (parameters (atom {:alpn [] :ordered true :suites (some-> suites vec) :protocols (some-> protocols vec)})))))
(defn- shown-parameters [settings] (of-class "javax.net.ssl.SSLParameters" (parameters (atom (update settings :suites #(or % @suites))))))
(defn- take-parameters
  "The settings with what an SSLParameters says."
  [settings ^javax.net.ssl.SSLParameters p]
  (let [given (.getCipherSuites p) protocols (.getProtocols p) names (.getServerNames p)]
    (cond-> (assoc settings :endpoint (.getEndpointIdentificationAlgorithm p) :alpn (vec (.getApplicationProtocols p))
                   :need (.getNeedClientAuth p) :want (.getWantClientAuth p) :ordered (.getUseCipherSuitesOrder p))
      given (assoc :suites (known-suites given))
      protocols (assoc :protocols (known-protocols protocols))
      names (assoc :server-names (vec names)))))

;; -- connections ----------------------------------------------------------------------------------------------------
;; A link is a connection in memory: a map with :context, :settings (an atom), :host, :port, :self
;; (the engine or the socket, a volatile), :arena, which releases the SSL with the link, and :state,
;; an atom with :ssl :rbio :wbio once it has begun. The caller of a function that uses the SSL holds
;; the lock of the link.

(def ^:private ^:dynamic *link* "The link whose handshake OpenSSL is doing in this thread." nil)

(defn- link [context settings host port] {:context context :settings (atom settings) :host host :port port :self (volatile! nil) :arena (ffi/auto-arena) :state (atom {})})
(def ^:private links "The links of engines and sockets." (java.util.WeakHashMap.))
(defn- known! [link self] (vreset! (:self link) (java.lang.ref.WeakReference. self)) (locking links (.put ^java.util.WeakHashMap links self (:peer link))) self)
(defn- peer-of
  "The name of the host that an engine or a socket connects to, and how to check it."
  [self]
  (when-let [peer (locking links (.get ^java.util.WeakHashMap links self))] (peer)))

(defn- auth-type [ssl]
  (let [suite (c-pending-suite ssl) name (when-not (ffi/null? suite) (c-standard-name suite))]
    (or (second (re-find #"^TLS_(.+)_WITH_" (str name))) "UNKNOWN")))
(defn- judge
  "Ask the trust manager about the certificates of the peer."
  [{:keys [context settings state self host]} chain]
  (let [{:keys [client endpoint]} @settings manager (:trust context) self (.get ^java.lang.ref.WeakReference @self)
        chain-array (into-array X509Certificate chain)
        auth (if client (auth-type (:ssl @state)) (.getAlgorithm (.getPublicKey ^X509Certificate (first chain))))]
    (when (nil? manager) (throw (CertificateException. "No X509TrustManager implementation available")))
    (cond
      (instance? javax.net.ssl.X509ExtendedTrustManager manager)
      (if client (.checkServerTrusted ^javax.net.ssl.X509ExtendedTrustManager manager chain-array auth self) (.checkClientTrusted ^javax.net.ssl.X509ExtendedTrustManager manager chain-array auth self))
      client (do (.checkServerTrusted ^X509TrustManager manager chain-array auth) (when (https? endpoint) (check-name (first chain) host)))
      :else (.checkClientTrusted ^X509TrustManager manager chain-array auth))))

(def ^:private verifier
  "What OpenSSL calls to have a chain of certificates verified."
  (delay
    (ffi/foreign-callable
      (fn [context _]
        (try
          (let [stack (c-check-chain context) chain (when-not (ffi/null? stack) (mapv #(from-native (c-stack-item stack %)) (range (c-stack-size stack))))]
            (try (judge *link* chain) (swap! (:state *link*) assoc :peer chain) 1
              (catch Throwable e
                (swap! (:state *link*) assoc :refused e)
                (c-check-set-error context (if (re-find #"path building" (str (ex-message e))) 20 1))
                0)))
          (catch Throwable e (swap! (:state *link*) assoc :refused e) 0)))
      [:pointer :pointer] :int)))
(def ^:private selector
  "What OpenSSL calls to have the protocol of the application chosen."
  (delay
    (ffi/foreign-callable
      (fn [_ out size offered n _]
        (try
          (let [offers (loop [i 0 found []]
                         (if (>= i (long n)) found
                           (let [k (long (ffi/read (+ (long offered) i) :uint8))] (recur (+ i 1 k) (conj found [(String. ^bytes (ffi/read-array (+ (long offered) i 1) k) "ISO-8859-1") (inc i) k])))))
                ours (:alpn @(:settings *link*))
                [_ at k] (some (fn [p] (some #(when (= p (first %)) %) offers)) ours)]
            (cond (empty? ours) 3
                  at (do (ffi/write out :pointer (+ (long offered) (long at))) (ffi/write size :uint8 k) 0)
                  :else 2))
          (catch Throwable e (swap! (:state *link*) assoc :refused e) 2)))
      [:pointer :pointer :pointer :pointer :uint :pointer] :int)))

(defn- native-context
  "An SSL_CTX with the keys of a context, for clients or for servers."
  [{:keys [keys arena]} client]
  (ready!)
  (let [ctx (c-ctx-new (c-method))]
    (when (ffi/null? ctx) (broken "make a context"))
    (ffi/reinterpret ctx 1 arena c-ctx-free)
    (c-ctx-ctrl ctx SET-CACHE-MODE 0 ffi/null)
    (c-ctx-verifier ctx @verifier ffi/null)
    (when-not client (c-ctx-alpn ctx @selector ffi/null))
    (doseq [[^java.security.Key key chain] (identities keys client)]
      (with-certificate (first chain) (fn [x] (check (c-ctx-certificate ctx x) "use the certificate")))
      (keys/with-key (.getEncoded key) true (fn [k] (check (c-ctx-key ctx k) "use the private key")))
      (doseq [c (rest chain)] (with-certificate c (fn [x] (check (c-ctx-ctrl ctx CHAIN-CERTIFICATE 1 x) "use the chain of the certificate")))))
    ctx))
(defn- context [name keys trust]
  (let [c {:name name :keys keys :trust trust :arena (ffi/auto-arena)}]
    (assoc c :client (delay (native-context c true)) :server (delay (native-context c false)))))

(defn- server-name [{:keys [settings host]}]
  (or (some (fn [n] (when (instance? javax.net.ssl.SNIHostName n) (.getAsciiName ^javax.net.ssl.SNIHostName n))) (:server-names @settings))
      (when (and (nil? (:server-names @settings)) host (not (address? host)) (pos? (long (or (str/index-of host ".") 0))) (not (str/ends-with? host "."))) host)))
(defn- set-suites! [ssl suites]
  (let [{new true old false} (group-by modern? suites)]
    (check (c-new-suites ssl (str/join ":" new)) "use the cipher suites")
    (if (seq old) (check (c-old-suites ssl (str/join ":" (map c-suite-name old))) "use the cipher suites")
      (check (c-ctrl ssl SET-MIN-VERSION 0x304 ffi/null) "use TLSv1.3 alone"))))
(defn- begin! [{:keys [context settings state arena] :as link}]
  (when-not (:ssl @state)
    (let [{:keys [client protocols suites need want alpn]} @settings]
      (when (nil? client) (throw (IllegalStateException. "Client/Server mode has not yet been set.")))
      (let [ssl (c-new @(if client (:client context) (:server context)))
            allowed (sort (keep versions protocols))]
        (when (ffi/null? ssl) (broken "start a connection"))
        (ffi/reinterpret ssl 1 arena c-free)
        (when (empty? allowed) (throw (SSLHandshakeException. "No appropriate protocol (protocol is disabled or cipher suites are inappropriate)")))
        (check (c-ctrl ssl SET-MIN-VERSION (first allowed) ffi/null) "use the protocols")
        (check (c-ctrl ssl SET-MAX-VERSION (last allowed) ffi/null) "use the protocols")
        (when suites (set-suites! ssl suites))
        (c-set-verify ssl (cond (or client want) 1 need 3 :else 0) ffi/null)
        (when (and (not client) (or need want)) ; each connection shows its certificate
          (c-set-options ssl NO-TICKET) (c-set-tickets ssl 0))
        (when client
          (when-let [name (server-name link)]
            (let [p (ffi/string->ptr name)] (try (check (c-ctrl ssl SET-HOSTNAME 0 p) "name the server") (finally (ffi/free p)))))
          (when (seq alpn)
            (let [out (ByteArrayOutputStream.)]
              (doseq [^String p alpn] (let [b (.getBytes p "ISO-8859-1")] (.write out (alength b)) (.write out b 0 (alength b))))
              (let [b (.toByteArray out)] (when-not (zero? (keys/with-pointer b (fn [p] (c-set-alpn ssl p (alength b))))) (broken "offer the protocols"))))))
        (let [rbio (c-bio-new (c-bio-memory)) wbio (c-bio-new (c-bio-memory))]
          (c-set-bio ssl rbio wbio) ; which owns them now
          (if client (c-connecting ssl) (c-accepting ssl))
          (swap! state assoc :ssl ssl :rbio rbio :wbio wbio))))))

(defn- pending
  "The bytes that wait to be sent."
  ^long [{:keys [state]}]
  (if-let [bio (:wbio @state)] (c-bio-ctrl bio 10 0 ffi/null) 0))
(defn- drain
  "The next bytes to be sent, N at most."
  ^bytes [{:keys [state] :as link} n]
  (let [b (byte-array (min (long n) (pending link)))]
    (when (pos? (alength b)) (ffi/with-byte-array-pointer b (fn [p k] (c-bio-read (:wbio @state) p k))))
    b))
(defn- feed!
  "Take bytes that were received."
  [{:keys [state]} ^bytes b off n]
  (when (pos? (long n)) (ffi/with-byte-array-pointer b off n (fn [p k] (check (c-bio-write (:rbio @state) p k) "take what was received")))))

(defn- failure
  "The exception for a connection that went wrong."
  [{:keys [state]} handshake]
  (let [refused (:refused @state) text (reason) [_ alert] (re-find #"alert (.*)$" (str text))]
    (swap! state #(-> % (dissoc :refused) (assoc :failed true)))
    (cond
      refused (doto (SSLHandshakeException. (str (if (instance? CertificateException refused) (ex-message refused) refused))) (.initCause refused))
      alert ((if handshake #(SSLHandshakeException. ^String %) #(SSLException. ^String %)) (str "Received fatal alert: " (str/replace alert #"[ -]" "_")))
      (#{"no shared cipher"} text) (SSLHandshakeException. "no cipher suites in common")
      (#{"wrong version number" "http request" "https proxy request" "packet length too long"} text) (SSLException. "Unsupported or unrecognized SSL message")
      handshake (SSLHandshakeException. (str "The TLS handshake failed" (some->> text (str ": "))))
      :else (SSLException. (str "The TLS connection failed" (some->> text (str ": ")))))))
(defn- step!
  "Go on with the handshake as far as what was received allows. Throws if it fails."
  [{:keys [state] :as link}]
  (let [{:keys [ssl done]} @state]
    (when-not done
      (c-forget-errors)
      (cond (= 1 (binding [*link* link] (c-handshake ssl))) (swap! state assoc :done true)
            (= READING (c-want ssl)) nil
            :else (throw (failure link true))))))
(defn- decrypted!
  "The number of bytes read into B, or 0 if more has to be received, or -1 at the end."
  ^long [{:keys [state] :as link} ^bytes b off n]
  (let [ssl (:ssl @state)]
    (c-forget-errors)
    (let [got (long (ffi/with-byte-array-pointer b off n (fn [p k] (c-read ssl p k))))]
      (cond (pos? got) got
            (= 2 (bit-and 2 (c-get-shutdown ssl))) (do (swap! state assoc :in-closed true) -1)
            (= READING (c-want ssl)) 0
            :else (throw (failure link false))))))
(def ^:private most 16384)
(defn- encrypt! [{:keys [state] :as link} ^bytes b off n]
  (when (pos? (long n))
    (c-forget-errors)
    (when-not (= n (ffi/with-byte-array-pointer b off n (fn [p k] (c-write (:ssl @state) p k)))) (throw (failure link false)))))
(defn- end!
  "Say that nothing more will be sent."
  [{:keys [state]}]
  (let [{:keys [ssl done failed out-closed]} @state]
    (when-not out-closed
      (when (and done (not failed)) (c-shutdown ssl) (c-forget-errors))
      (swap! state assoc :out-closed true))))

;; -- sessions --------------------------------------------------------------------------------------------------------

(defn- unverified [] (throw (javax.net.ssl.SSLPeerUnverifiedException. "peer not authenticated")))
(defn- session [{:keys [state settings context host port] :as link}]
  (let [values (atom {}) made (System/currentTimeMillis) valid (volatile! true)
        ssl (fn [] (let [{:keys [ssl done]} @state] (when done ssl)))
        peer (fn [] (or (seq (:peer @state)) (unverified)))
        ours (fn [] (when (ssl) (second (first (identities (:keys context) (:client @settings))))))]
    (of-class "javax.net.ssl.SSLSession"
      (proxy [Object] []
        (getProtocol [] (if-let [s (ssl)] (c-version s) "NONE"))
        (getCipherSuite [] (if-let [s (ssl)] (c-standard-name (c-current-suite s)) "SSL_NULL_WITH_NULL_NULL"))
        (getPeerCertificates [] (into-array Certificate (peer)))
        (getPeerPrincipal [] (.getSubjectX500Principal ^X509Certificate (first (peer))))
        (getLocalCertificates [] (some->> (ours) (into-array Certificate)))
        (getLocalPrincipal [] (some-> ^X509Certificate (first (ours)) .getSubjectX500Principal))
        (getPeerHost [] host) (getPeerPort [] port)
        (getPacketBufferSize [] 16709) (getApplicationBufferSize [] most)
        (getId [] (if-let [s (ssl)]
                    (ffi/with-alloc [n 4] (let [p (c-session-id (c-session s) n) n (ffi/read n :uint)] (if (zero? (long n)) (byte-array 0) (ffi/read-array p n))))
                    (byte-array 0)))
        (getCreationTime [] made) (getLastAccessedTime [] made)
        (isValid [] (boolean (and @valid (ssl)))) (invalidate [] (vreset! valid false) nil)
        (getSessionContext [] nil)
        (getValue [k] (get @values k)) (putValue [k v] (swap! values assoc k v) nil) (removeValue [k] (swap! values dissoc k) nil)
        (getValueNames [] (strings (keys @values)))
        (toString [] (str "Session(" made "|" (.getCipherSuite ^javax.net.ssl.SSLSession this) ")"))))))
(defn- chosen-protocol
  "The protocol of the application that both sides agreed on, an empty text for none, or
  nil before that is known."
  [{:keys [state]}]
  (let [{:keys [ssl done]} @state]
    (when done
      (ffi/with-alloc [at 8]
        (ffi/with-alloc [n 4]
          (c-get-alpn ssl at n)
          (let [k (ffi/read n :uint)] (if (zero? (long k)) "" (String. ^bytes (ffi/read-array (ffi/read at :pointer) k) "ISO-8859-1"))))))))

;; -- SSLEngine --------------------------------------------------------------------------------------------------------

(defclass! "javax.net.ssl.SSLEngineResult" ["java.lang.Object"]
  (fn [status handshake consumed produced & [sequence]]
    (when (or (nil? status) (nil? handshake) (neg? (long consumed)) (neg? (long produced))) (illegal "Invalid Parameter(s)"))
    (proxy [Object] []
      (getStatus [] status) (getHandshakeStatus [] handshake) (bytesConsumed [] consumed) (bytesProduced [] produced) (sequenceNumber [] (or sequence 0))
      (toString [] (str "Status = " status " HandshakeStatus = " handshake "\nbytesConsumed = " consumed " bytesProduced = " produced)))))
(defclass! "javax.net.ssl.SSLEngine" ["java.lang.Object"])
(defn- handshake-status [{:keys [state] :as link}]
  (let [{:keys [ssl done failed in-closed out-closed]} @state]
    (cond (and ssl (pos? (pending link))) "NEED_WRAP"
          failed "NOT_HANDSHAKING"
          (and ssl (not done) (not in-closed) (not out-closed)) "NEED_UNWRAP"
          :else "NOT_HANDSHAKING")))
(defn- result [{:keys [state] :as link} status consumed produced]
  (let [now (handshake-status link)
        now (if (and (:done @state) (not (:announced @state)) (= now "NOT_HANDSHAKING")) (do (swap! state assoc :announced true) "FINISHED") now)]
    (javax.net.ssl.SSLEngineResult. (statuses status) (handshakes now) consumed produced)))
(defn- start! [{:keys [state] :as link}] (when-not (or (:ssl @state) (:out-closed @state)) (begin! link) (step! link)))
(defn- check-buffers [xs off n]
  (when (or (nil? xs) (some nil? xs)) (illegal "src or dst is null"))
  (when-not (<= 0 (long off) (+ (long off) (long n)) (count xs)) (throw (IndexOutOfBoundsException.)))
  (take n (drop off xs)))
(defn- wrap! [{:keys [state] :as link} srcs ^ByteBuffer dst]
  (start! link)
  (let [room (.remaining dst) {:keys [done failed out-closed]} @state
        put! (fn [consumed]
               (let [b (drain link room)] (.put dst b) (result link (if (:out-closed @state) "CLOSED" "OK") consumed (alength b))))]
    (when (.isReadOnly dst) (throw (java.nio.ReadOnlyBufferException.)))
    (cond
      (pos? (pending link)) (if (zero? room) (result link "BUFFER_OVERFLOW" 0 0) (put! 0))
      (or out-closed failed) (result link "CLOSED" 0 0)
      (not done) (result link "OK" 0 0)
      :else
      (let [n (min (long most) (long (reduce + (map #(.remaining ^ByteBuffer %) srcs))))]
        (if (< room (+ n 256)) (result link "BUFFER_OVERFLOW" 0 0)
          (let [data (byte-array n)]
            (loop [at 0 [^ByteBuffer src & more] srcs]
              (when (< at n) (let [k (min (.remaining src) (- n at))] (.get src data (int at) (int k)) (recur (+ at k) more))))
            (encrypt! link data 0 n)
            (put! n)))))))
(defn- record-size
  "The size of the TLS record at the start of a buffer, or nil if that isn't there yet."
  [{:keys [state]} ^ByteBuffer src]
  (when (>= (.remaining src) 5)
    (let [at (.position src) byte-at (fn [i] (bit-and 255 (.get src (int (+ at (long i))))))]
      (when-not (and (<= 20 (byte-at 0) 24) (= 3 (byte-at 1))) (throw (SSLException. (if (:received @state) "Unsupported or unrecognized SSL message" "Unrecognized SSL message, plaintext connection?"))))
      (swap! state assoc :received true)
      (+ 5 (* 256 (byte-at 3)) (byte-at 4)))))
(defn- unwrap! [{:keys [state] :as link} ^ByteBuffer src dsts]
  (start! link)
  (let [{:keys [done failed in-closed]} @state]
    (cond
      (or in-closed failed) (result link "CLOSED" 0 0)
      (and (not done) (pos? (pending link))) (result link "OK" 0 0)
      :else
      (let [size (record-size link src) room (long (reduce + (map #(.remaining ^ByteBuffer %) dsts)))]
        (cond
          (or (nil? size) (< (.remaining src) (long size))) (result link "BUFFER_UNDERFLOW" 0 0)
          (and done (= 23 (.get src (.position src))) (< room (- (long size) 21))) (result link "BUFFER_OVERFLOW" 0 0)
          :else
          (let [data (byte-array size)]
            (.get src data)
            (feed! link data 0 size)
            (if-not done
              (do (step! link) (result link "OK" size 0))
              (let [plain (byte-array (max 1 (- (long size) 5))) n (decrypted! link plain 0 (alength plain))]
                (when (and (neg? n) (not= "TLSv1.3" (c-version (:ssl @state)))) (end! link))
                (loop [at 0 [^ByteBuffer dst & more] dsts]
                  (when (< at n) (let [k (min (.remaining dst) (- n at))] (.put dst plain (int at) (int k)) (recur (+ at k) more))))
                (result link (if (neg? n) "CLOSED" "OK") size (max 0 n))))))))))
(defn- common-methods
  "What an engine and a socket share, for update-proxy."
  [{:keys [settings state] :as link}]
  (let [change! (fn [k v] (swap! settings assoc k v) nil)]
    {"getSupportedProtocols" (fn [_] (strings protocols))
     "getEnabledProtocols" (fn [_] (strings (:protocols @settings)))
     "setEnabledProtocols" (fn [_ x] (change! :protocols (known-protocols x)))
     "getSupportedCipherSuites" (fn [_] (strings @suites))
     "getEnabledCipherSuites" (fn [_] (strings (or (:suites @settings) @suites)))
     "setEnabledCipherSuites" (fn [_ x] (change! :suites (known-suites x)))
     "getUseClientMode" (fn [_] (boolean (:client @settings)))
     "setUseClientMode" (fn [_ x] (when (:ssl @state) (illegal "Cannot change mode after SSL traffic has started")) (change! :client (boolean x)))
     "getNeedClientAuth" (fn [_] (boolean (:need @settings)))
     "setNeedClientAuth" (fn [_ x] (swap! settings assoc :need x :want false) nil)
     "getWantClientAuth" (fn [_] (boolean (:want @settings)))
     "setWantClientAuth" (fn [_ x] (swap! settings assoc :want x :need false) nil)
     "getEnableSessionCreation" (fn [_] (:creation @settings))
     "setEnableSessionCreation" (fn [_ x] (change! :creation x))
     "getSSLParameters" (fn [_] (shown-parameters @settings))
     "setSSLParameters" (fn [_ p] (swap! settings take-parameters p) nil)
     "getHandshakeApplicationProtocol" (fn [_] nil)
     "getHandshakeApplicationProtocolSelector" (fn [_] nil)
     "setHandshakeApplicationProtocolSelector" (fn [_ f] (when f (throw (UnsupportedOperationException. "Selectors of application protocols are not supported; set them in the SSLParameters"))))}))
(defn- with-peer [{:keys [settings host] :as link}] (assoc link :peer (fn [] {:host host :endpoint (:endpoint @settings)})))
(defn- engine [context host port client]
  (let [{:keys [state] :as link} (with-peer (link context (assoc (defaults client) :protocols (:protocols context)) host port)) session (session link)
        lock (:state link)
        self (proxy [Object] []
               (beginHandshake [] (locking lock (start! link)))
               (getHandshakeStatus [] (locking lock (handshakes (handshake-status link))))
               (getDelegatedTask [] nil)
               (wrap ([src dst] (when (or (nil? src) (nil? dst)) (illegal "src or dst is null")) (locking lock (wrap! link (if (instance? ByteBuffer src) [src] (check-buffers src 0 (count src))) dst)))
                     ([srcs off n dst] (locking lock (wrap! link (check-buffers srcs off n) dst))))
               (unwrap ([src dst] (when (or (nil? src) (nil? dst)) (illegal "src or dst is null")) (locking lock (unwrap! link src (if (instance? ByteBuffer dst) [dst] (check-buffers dst 0 (count dst))))))
                       ([src dsts off n] (locking lock (unwrap! link src (check-buffers dsts off n)))))
               (closeOutbound [] (locking lock (end! link)))
               (closeInbound []
                 (locking lock
                   (let [{:keys [ssl in-closed failed]} @state]
                     (swap! state assoc :in-closed true)
                     (when (and ssl (not in-closed) (not failed)) (throw (SSLException. "closing inbound before receiving peer's close_notify"))))))
               (isOutboundDone [] (locking lock (boolean (and (or (:out-closed @state) (:failed @state)) (zero? (pending link))))))
               (isInboundDone [] (boolean (or (:in-closed @state) (:failed @state))))
               (getSession [] session)
               (getHandshakeSession [] (when (and (:ssl @state) (not (:done @state))) session))
               (getApplicationProtocol [] (locking lock (chosen-protocol link)))
               (getPeerHost [] host) (getPeerPort [] port))]
    (update-proxy self (common-methods link))
    (known! link (of-class "javax.net.ssl.SSLEngine" self))))

;; -- SSLSocket ------------------------------------------------------------------------------------------------------------

(defn- delegate
  "The methods with these names of an object, for update-proxy."
  [target names]
  (into {} (map (fn [n] [n (fn [_ & args] (clojure.lang.Reflector/invokeInstanceMethod target n (to-array args)))])) names))
(def ^:private socket-methods
  ["getInetAddress" "getLocalAddress" "getPort" "getLocalPort" "getRemoteSocketAddress" "getLocalSocketAddress" "isConnected" "isBound" "bind"
   "setSoTimeout" "getSoTimeout" "setTcpNoDelay" "getTcpNoDelay" "setKeepAlive" "getKeepAlive" "setSoLinger" "getSoLinger" "setReuseAddress" "getReuseAddress"
   "setReceiveBufferSize" "getReceiveBufferSize" "setSendBufferSize" "getSendBufferSize" "setTrafficClass" "getTrafficClass" "setOption" "getOption" "supportedOptions"])
(defn- ssl-socket
  "An SSLSocket over a socket. The host is the one that the certificate has to be for."
  [context ^Socket raw host port client auto-close settings]
  (let [host (volatile! host)
        {:keys [state] :as link} (link context (or settings (assoc (defaults client) :protocols (:protocols context))) nil port)
        link (assoc link :peer (fn [] {:host @host :endpoint (:endpoint @(:settings link))}))
        lock (:state link) out-lock (java.util.concurrent.locks.ReentrantLock.) handshake-lock (Object.) in-lock (Object.) listeners (atom []) closed (volatile! false)
        named (fn [] (assoc link :host @host))
        made (delay (session (named)))
        ;; What is encrypted leaves in the same order, so whoever sends has this lock. One
        ;; that reads must not wait for it: the peer may read only when it is read itself.
        sending (fn [f] (.lock out-lock) (try (f) (finally (.unlock out-lock))))
        send! (fn [] (let [b (locking lock (drain link Integer/MAX_VALUE))] (when (pos? (alength b)) (doto (.getOutputStream raw) (.write b) (.flush)))))
        flush! (fn [] (sending send!))
        answer! (fn [] (when (and (pos? (locking lock (pending link))) (.tryLock out-lock)) (try (send!) (finally (.unlock out-lock)))))
        buffer (byte-array 16709)
        receive! (fn []
                   (let [n (.read (.getInputStream raw) buffer 0 (alength buffer))]
                     (when (pos? n)
                       (when-not (:received @state)
                         (when-not (<= 20 (bit-and 255 (aget buffer 0)) 23) (throw (SSLException. "Unsupported or unrecognized SSL message")))
                         (swap! state assoc :received true))
                       (locking lock (feed! link buffer 0 n)))
                     (pos? n)))
        open! (fn [] (when @closed (throw (SocketException. "Socket is closed"))))
        handshake! (fn []
                     (open!)
                     (when-not (:done @state)
                       (locking handshake-lock
                         (when-not (:done @state)
                           (when (:failed @state) (throw (SSLException. "Connection has closed because of a failed handshake")))
                           (when-not (.isConnected raw) (throw (SocketException. "Socket is not connected")))
                           (try
                             (locking lock (begin! (named)))
                             (loop []
                               (try (locking lock (step! (named))) (catch Throwable e (try (flush!) (catch IOException _)) (throw e)))
                               (flush!)
                               (when-not (:done @state)
                                 (when-not (receive!) (throw (SSLHandshakeException. "Remote host terminated the handshake")))
                                 (recur)))
                             (catch java.net.SocketTimeoutException e (throw e))
                             (catch Throwable e (swap! state assoc :failed true) (vreset! closed true) (when auto-close (.close raw)) (throw e)))
                           (doseq [^javax.net.ssl.HandshakeCompletedListener l @listeners]
                             (.handshakeCompleted l (javax.net.ssl.HandshakeCompletedEvent. (.get ^java.lang.ref.WeakReference @(:self link)) @made)))))))
        read! (fn [b off n]
                (handshake!)
                (if (zero? (long n)) 0
                  (locking in-lock
                    (loop []
                      (open!)
                      (let [got (if (:in-closed @state) -1 (locking lock (decrypted! link b off n)))]
                        (answer!)
                        (cond (not (zero? got)) got
                              (receive!) (recur)
                              @closed (throw (SocketException. "Socket closed"))
                              :else (throw (SSLException. "Unexpected end of file: the connection was cut off without a close_notify"))))))))
        write! (fn [^bytes b off n]
                 (when-not (<= 0 (long off) (+ (long off) (long n)) (alength b)) (throw (IndexOutOfBoundsException.)))
                 (handshake!)
                 (sending
                   (fn []
                     (loop [at (long off) left (long n)]
                       (when (pos? left)
                         (open!)
                         (when (:out-closed @state) (throw (SocketException. "Socket output is already shutdown")))
                         (let [k (min left (long most))
                               ^bytes data (locking lock (encrypt! link b at k) (drain link Integer/MAX_VALUE))]
                           (doto (.getOutputStream raw) (.write data) (.flush))
                           (recur (+ at k) (- left k))))))))
        self (volatile! nil)
        close! (fn []
                 (when-not @closed
                   (vreset! closed true)
                   (try (when (:done @state) (locking lock (end! link)) (flush!)) (catch IOException _))
                   (when auto-close (.close raw))))
        in (delay (proxy [InputStream] []
                    (read ([] (let [b (byte-array 1)] (if (neg? (long (read! b 0 1))) -1 (bit-and 255 (aget b 0))))) ([b] (read! b 0 (alength ^bytes b))) ([b off n] (read! b off n)))
                    (available [] 0)
                    (close [] (close!))))
        out (delay (proxy [OutputStream] []
                     (write ([b] (if (number? b) (write! (byte-array [(unchecked-byte b)]) 0 1) (write! b 0 (alength ^bytes b)))) ([b off n] (write! b off n)))
                     (flush [])
                     (close [] (close!))))
        connect! (fn [^InetSocketAddress address timeout]
                   (when (nil? @host) (vreset! host (.getHostString address)))
                   (.connect raw address (int timeout)))
        connected! (fn [] (open!) (when-not (.isConnected raw) (throw (SocketException. "Socket is not connected"))))
        x (proxy [Object java.io.Closeable] []
            (startHandshake [] (handshake!) nil)
            (getInputStream [] (connected!) @in)
            (getOutputStream [] (connected!) @out)
            (getSession [] (try (handshake!) (catch IOException _)) @made)
            (getHandshakeSession [] (when (and (:ssl @state) (not (:done @state))) @made))
            (getApplicationProtocol [] (locking lock (chosen-protocol link)))
            (addHandshakeCompletedListener [l] (when (nil? l) (illegal "listener is null")) (swap! listeners conj l) nil)
            (removeHandshakeCompletedListener [l] (when-not (some #{l} @listeners) (illegal "listener not registered")) (swap! listeners #(vec (remove #{l} %))) nil)
            (setHost [name] (vreset! host name) nil)
            (connect ([address] (connect! address 0)) ([address timeout] (connect! address timeout)))
            (close [] (close!))
            (isClosed [] (or @closed (.isClosed raw)))
            (getChannel [] nil)
            (shutdownOutput [] (connected!) (locking lock (end! link)) (flush!) nil)
            (shutdownInput [] (connected!) (swap! state assoc :in-closed true) nil)
            (isInputShutdown [] (boolean (:in-closed @state)))
            (isOutputShutdown [] (boolean (:out-closed @state)))
            (sendUrgentData [_] (throw (SocketException. "This method is not supported by SSLSockets")))
            (toString [] (str "SSLSocket[" (when @host (str "hostname=" @host ", port=" port ", ")) @made "]")))]
    (update-proxy x (merge (delegate raw socket-methods) (common-methods link)))
    (known! link (of-class "javax.net.ssl.SSLSocket" x))))
(defclass! "javax.net.ssl.HandshakeCompletedEvent" ["java.util.EventObject"]
  (fn [socket ^javax.net.ssl.SSLSession session]
    (proxy [Object] []
      (getSource [] socket) (getSocket [] socket) (getSession [] session) (getCipherSuite [] (.getCipherSuite session))
      (getPeerCertificates [] (.getPeerCertificates session)) (getLocalCertificates [] (.getLocalCertificates session)) (getPeerPrincipal [] (.getPeerPrincipal session)))))

(defn- suite-names [] (strings @suites))
(defclass! "javax.net.ssl.SSLSocketFactory" ["javax.net.SocketFactory"])
(defclass! "javax.net.ssl.SSLServerSocketFactory" ["javax.net.ServerSocketFactory"])
(defn- socket-factory [context]
  (let [text (fn [host] (if (instance? InetAddress host) (.getHostAddress ^InetAddress host) host))
        connected (fn [^Socket raw host port] (ssl-socket context raw (text host) port true true nil))]
    (of-class "javax.net.ssl.SSLSocketFactory"
      (proxy [Object] []
        (createSocket
          ([] (ssl-socket context (Socket.) nil -1 true true nil))
          ([host port] (connected (if (string? host) (Socket. ^String host (int port)) (Socket. ^InetAddress host (int port))) host port))
          ([a b c]
            (when-not (instance? Socket a) (throw (UnsupportedOperationException. "SSLSocketFactory.createSocket: expected a socket")))
            (when-not (.isConnected ^Socket a) (throw (SocketException. "Underlying socket is not connected")))
            (when b (throw (UnsupportedOperationException. "SSLSocketFactory.createSocket with a stream of consumed data is not supported")))
            (ssl-socket context a nil (.getPort ^Socket a) false c nil))
          ([a b c d]
            (if (instance? Socket a)
              (do (when-not (.isConnected ^Socket a) (throw (SocketException. "Underlying socket is not connected"))) (ssl-socket context a b c true d nil))
              (connected (doto (Socket.) (.bind (InetSocketAddress. ^InetAddress c (int d))) (.connect (if (string? a) (InetSocketAddress. ^String a (int b)) (InetSocketAddress. ^InetAddress a (int b))))) a b))))
        (getDefaultCipherSuites [] (suite-names))
        (getSupportedCipherSuites [] (suite-names))))))
(defn- server-socket [context ^ServerSocket raw]
  (let [settings (atom (assoc (defaults false) :protocols (:protocols context))) state (atom {})
        x (proxy [Object java.io.Closeable] []
            (accept [] (let [s (.accept raw)] (ssl-socket context s nil (.getPort s) false true @settings)))
            (close [] (.close raw))
            (toString [] (str "[SSL: " raw "]")))]
    (update-proxy x (merge (delegate raw ["bind" "isBound" "isClosed" "getInetAddress" "getLocalPort" "getLocalSocketAddress" "setSoTimeout" "getSoTimeout" "setReuseAddress" "getReuseAddress"
                                          "setReceiveBufferSize" "getReceiveBufferSize" "setOption" "getOption" "supportedOptions" "getChannel"])
                           (common-methods {:settings settings :state state})))
    (of-class "javax.net.ssl.SSLServerSocket" x)))
(defn- server-socket-factory [context]
  (of-class "javax.net.ssl.SSLServerSocketFactory"
    (proxy [Object] []
      (createServerSocket
        ([] (server-socket context (ServerSocket.))) ([port] (server-socket context (ServerSocket. (int port))))
        ([port backlog] (server-socket context (ServerSocket. (int port) (int backlog))))
        ([port backlog address] (server-socket context (ServerSocket. (int port) (int backlog) ^InetAddress address))))
      (getDefaultCipherSuites [] (suite-names))
      (getSupportedCipherSuites [] (suite-names)))))

;; -- SSLContext --------------------------------------------------------------------------------------------------------------------

(def ^:private context-class (spool.host/declare-class! "javax.net.ssl.SSLContext" ["java.lang.Object"]))
(defn- new-context [protocol state]
  (let [newest (case (str/upper-case protocol) ("TLS" "SSL" "TLSV1.3" "DEFAULT") ["TLSv1.3" "TLSv1.2"] ("TLSV1.2" "TLSV1.1" "TLSV1" "SSLV3") ["TLSv1.2"]
                 (throw (java.security.NoSuchAlgorithmException. (str protocol " SSLContext not available"))))
        get (fn [] (or @state (throw (IllegalStateException. "SSLContext is not initialized"))))]
    (spool.host/classify-proxy! context-class
      (proxy [Object] []
        (getProtocol [] protocol)
        (init [key-managers trust-managers _]
          (when (= "DEFAULT" (str/upper-case protocol)) (throw (java.security.KeyManagementException. "Default SSLContext is initialized automatically")))
          (vreset! state (assoc (context protocol (some #(when (instance? X509KeyManager %) %) key-managers)
                                  (if (nil? trust-managers) (trust-manager nil) (some #(when (instance? X509TrustManager %) %) trust-managers)))
                           :protocols newest))
          nil)
        (createSSLEngine ([] (engine (get) nil -1 nil)) ([host port] (engine (get) host port nil)))
        (getSocketFactory [] (socket-factory (get)))
        (getServerSocketFactory [] (server-socket-factory (get)))
        (getDefaultSSLParameters [] (get) (shown-parameters (assoc (defaults true) :protocols newest)))
        (getSupportedSSLParameters [] (get) (shown-parameters (assoc (defaults true) :protocols protocols)))))))
(defn- property-store [name]
  (when-let [file (System/getProperty (str "javax.net.ssl." name))]
    (let [password (some-> (System/getProperty (str "javax.net.ssl." name "Password")) .toCharArray)
          store (KeyStore/getInstance (or (System/getProperty (str "javax.net.ssl." name "Type")) (KeyStore/getDefaultType)))]
      (with-open [in (java.io.FileInputStream. ^String file)] (.load store in password))
      [store password])))
(def ^:private default-context
  (delay
    (let [[keys password] (property-store "keyStore") [trust] (property-store "trustStore")]
      (new-context "Default" (volatile! (assoc (context "Default" (when keys (key-manager keys password)) (trust-manager trust)) :protocols ["TLSv1.3" "TLSv1.2"]))))))
(def ^:private chosen-context (atom nil))
(defn default "The SSLContext that programs get without making one." ^javax.net.ssl.SSLContext [] (or @chosen-context @default-context))

;; What spool.http uses.
(defn- layer [^javax.net.ssl.SSLSocketFactory factory ^javax.net.ssl.HostnameVerifier verifier ^javax.net.ssl.SSLParameters parameters]
  (fn [socket host port]
    (let [s ^javax.net.ssl.SSLSocket (.createSocket factory ^Socket socket ^String host (int port) true)
          p (or parameters (.getSSLParameters s))]
      (.setEndpointIdentificationAlgorithm p (when-not verifier "HTTPS"))
      (.setSSLParameters s p)
      (.startHandshake s)
      ;; It is asked only about a certificate that is for another host.
      (when verifier
        (let [session (.getSession s)]
          (when-not (or (try (check-name (first (.getPeerCertificates session)) host) true (catch CertificateException _ false)) (.verify verifier host session))
            (.close s)
            (throw (IOException. (str "HTTPS hostname wrong:  should be <" host ">"))))))
      s)))
(reset! tls/java-layer layer)
(defn use-default! "Make the default SSLContext that of spool.http too, and answer its layer." []
  (reset! tls/default-layer (layer (.getSocketFactory (default)) nil nil)))
(defstatics! "javax.net.ssl.SSLContext"
  {"getDefault" default
   "setDefault" (fn [c]
                  (when (nil? c) (throw (NullPointerException.)))
                  (reset! chosen-context c)
                  (reset! tls/default-layer (layer (.getSocketFactory ^javax.net.ssl.SSLContext c) nil nil))
                  nil)
   "getInstance" (fn [protocol & _]
                   (when (nil? protocol) (throw (NullPointerException. "null protocol name")))
                   (if (= "DEFAULT" (str/upper-case protocol)) (default) (new-context protocol (volatile! nil))))})
(defstatics! "javax.net.ssl.SSLSocketFactory" {"getDefault" (fn [] (.getSocketFactory (default)))})
(defstatics! "javax.net.ssl.SSLServerSocketFactory" {"getDefault" (fn [] (.getServerSocketFactory (default)))})
