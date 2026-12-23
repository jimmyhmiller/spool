;; Verified TLS connections over any transport, with the system's OpenSSL.
(ns spool.tls
  "A TLS client whose bytes go through functions of the caller. TLS runs against
  in-memory BIOs over the system's OpenSSL via spool.ffi, so that OpenSSL has no
  file descriptor. libcrypto and then libssl are loaded on first use, from an
  ordered list of candidates: a SPOOL_OPENSSL_LIBDIR directory first when set, then
  on macOS the Homebrew paths, on Windows the OpenSSL 3 of Git for Windows (tried
  before the bare DLL names so that a PATH that happens to hold some other libcrypto
  does not decide), then the bare names that the system's loader searches. The
  server's certificate is verified: default verify paths, VERIFY_PEER and the name of
  the host."
  (:require [spool.ffi :as ffi]
            [spool.winsock :as winsock]
            [clojure.string :as str])
  (:import (java.io InputStream)))

(def ^:private os-name
  (str/lower-case (or (System/getProperty "os.name") "")))
(def ^:private macos? (str/includes? os-name "mac"))
(def ^:private windows? (str/includes? os-name "windows"))

;; libcrypto loads first (libssl links it). On macOS the system /usr/lib
;; libcrypto is a protected Apple image and *aborts the process* if dlopen'd
;; (an uncatchable SIGABRT, not a Scheme error) — so only explicit real-OpenSSL
;; paths are tried; the bare "libcrypto.dylib" name is deliberately NOT a
;; candidate. If none of these exist, fetch fails gracefully.
(def ^:private crypto-names
  (cond
    macos?   ["libcrypto.3.dylib" "libcrypto.dylib"]
    windows? ["libcrypto-3-x64.dll" "libcrypto-3.dll" "libcrypto-1_1-x64.dll"]
    :else    ["libcrypto.so.3" "libcrypto.so.1.1" "libcrypto.so"]))

(def ^:private ssl-names
  (cond
    macos?   ["libssl.3.dylib" "libssl.dylib"]
    windows? ["libssl-3-x64.dll" "libssl-3.dll" "libssl-1_1-x64.dll"]
    :else    ["libssl.so.3" "libssl.so.1.1" "libssl.so"]))

;; Everywhere but macOS the bare names double as the system candidates (the
;; dynamic loader owns the search); macOS gets the explicit real-OpenSSL paths.
(def ^:private crypto-candidates
  (if macos?
    ["/opt/homebrew/opt/openssl@3/lib/libcrypto.dylib"
     "/opt/homebrew/lib/libcrypto.dylib"
     "/usr/local/opt/openssl@3/lib/libcrypto.dylib"]
    crypto-names))

(def ^:private ssl-candidates
  (if macos?
    ["/opt/homebrew/opt/openssl@3/lib/libssl.dylib"
     "/opt/homebrew/lib/libssl.dylib"
     "/usr/local/opt/openssl@3/lib/libssl.dylib"]
    ssl-names))

;; Windows has no OpenSSL of its own, but Git for Windows ships OpenSSL 3: under
;; ucrt64/bin from 2.56 (its MINGW64 -> UCRT64 move left no mingw64 directory),
;; under mingw64/bin before that. Both are tried, the current layout first, in
;; the machine-wide install under ProgramFiles (ProgramW6432 is the same
;; directory as a 32-bit process sees it) and the per-user one under
;; LOCALAPPDATA/Programs. Pure over its three roots so the gate can pin the
;; list. One entry per directory: Windows compares paths without case, and a
;; root may arrive with a trailing separator.
(defn- windows-openssl-libdirs-for [program-files program-w6432 local-app-data]
  (let [trimmed (fn [root] (str/replace root #"[\\/]+$" ""))
        dirs (for [[root git] [[program-files "Git"]
                               [program-w6432 "Git"]
                               [local-app-data "Programs\\Git"]]
                   :when (not (str/blank? root))
                   env ["ucrt64" "mingw64"]]
               (str (trimmed root) "\\" git "\\" env "\\bin"))]
    (loop [dirs dirs seen #{} acc []]
      (if-let [[d & more] (seq dirs)]
        (let [k (str/lower-case d)]
          (recur more (conj seen k) (if (seen k) acc (conj acc d))))
        acc))))

;; The directories whose libcrypto/libssl are tried before the bare names, in
;; order: SPOOL_OPENSSL_LIBDIR when set — the seam for an OpenSSL living outside
;; the built-in paths (Nix, MacPorts, Guix, a nonstandard Homebrew prefix); the
;; macOS hazard above does not apply to it, its entries are absolute paths into
;; the named directory, never the bare Apple-shadowed sonames — then, on
;; Windows, the Git for Windows directories. Pure over what ensure-native!
;; reads from the environment, so the gate pins the order.
(defn- openssl-libdirs-for [explicit windows? program-files program-w6432 local-app-data]
  (cond-> (if (str/blank? explicit) [] [explicit])
    windows? (into (windows-openssl-libdirs-for program-files program-w6432 local-app-data))))

(defn- runtime-openssl-libdirs []
  (openssl-libdirs-for (System/getenv "SPOOL_OPENSSL_LIBDIR") windows?
                       (System/getenv "ProgramFiles")
                       (System/getenv "ProgramW6432")
                       (System/getenv "LOCALAPPDATA")))

;; NAME under DIR, joined with the separator DIR itself uses, so a Windows
;; directory stays one spelling end to end (the loader takes either).
(defn- dir-join [dir name]
  (str dir (if (and (str/includes? dir "\\") (not (str/includes? dir "/"))) "\\" "/") name))

;; NAMES under each of LIBDIRS, directory-major (so libcrypto and libssl come
;; from the same install), then the FALLBACKS. LIBDIRS is a list: a string
;; would walk character by character and the explicit directory would be
;; silently lost.
(defn- lib-candidates [libdirs names fallbacks]
  (when (string? libdirs)
    (throw (ex-info "lib-candidates: libdirs is a list of directories" {:libdirs libdirs})))
  (into (vec (mapcat (fn [libdir] (map #(dir-join libdir %) names)) libdirs))
        fallbacks))

(def ^:private native-ready? (volatile! false))
;; {:crypto path :ssl path} once loaded — which of the candidates this machine
;; actually has — and, after a failed attempt, why it failed.
(def ^:private native-libs (volatile! nil))
(def ^:private native-failure (volatile! nil))

;; Windows sockets live in ws2_32.dll and need WSAStartup(2.2) once before any
;; socket call; POSIX sockets are process symbols, so spool.winsock/ensure! is a
;; no-op there. This used to be a third private copy of that, alongside
;; spool.nrepl's and the one spool.socket did not have (jolt-lang/jolt#1107).

;; ffi/load-library takes the ordered candidates, answers the one that loaded
;; and raises naming every one it tried when none does.
(defn- load-native! []
  (winsock/ensure!)
  (let [libdirs (runtime-openssl-libdirs)
        crypto  (:path (ffi/load-library (lib-candidates libdirs crypto-names crypto-candidates)))
        ssl     (:path (ffi/load-library (lib-candidates libdirs ssl-names ssl-candidates)))]
    {:crypto crypto :ssl ssl}))

;; What the resolver's warning says when the transport did not load: the
;; loader's message names the candidates tried, and the remedy is the
;; directory variable — without it a Windows machine with no Git for Windows
;; reports only that the transport could not be loaded.

(defn- load!
  "Lazy-load the native transport on first use: (Windows) ws2_32 + WSAStartup,
  then libcrypto then libssl. SPOOL_OPENSSL_LIBDIR is read here, at fetch time,
  so baked app binaries and restored images honor the runtime environment.
  Returns true once ready; a later fetch retries."
  []
  (or @native-ready?
      (try
        (vreset! native-libs (load-native!))
        (vreset! native-failure nil)
        (vreset! native-ready? true)
        true
        (catch :default e
          (vreset! native-failure (or (ex-message e) (str e)))
          false))))

(defn load-error
  "Why OpenSSL could not be loaded, or nil if it could."
  []
  (when-not (load!)
    (str "OpenSSL could not be loaded: " @native-failure
         " (SPOOL_OPENSSL_LIBDIR names the directory holding libcrypto and libssl)")))

(defn- ensure! []
  (when-let [e (load-error)] (throw (javax.net.ssl.SSLException. ^String e))))

(defn loaded-native-libraries
  "The OpenSSL libraries the transport loaded, {:crypto path :ssl path} — which
  of the candidates this machine has — or nil before the first fetch or when
  none loaded. The HTTPS smoke asserts on it: a fetch that succeeded says
  nothing about which directory answered."
  []
  @native-libs)

;; --- OpenSSL TLS client (memory-BIO) ---
(def ^:private WANT-READ 2)
(def ^:private WANT-WRITE 3)
(def ^:private ZERO-RETURN 6)
(def ^:private VERIFY-PEER 1)
(def ^:private BIO-PENDING 10)
(def ^:private SET-TLSEXT-HOSTNAME 55)
(def ^:private NAMETYPE-host-name 0)
(def ^:private SET-MIN-PROTO-VERSION 123)
(def ^:private TLS1_2-VERSION 0x0303)
(def ^:private ssl-chunk 16384)

(ffi/defcfn c-TLS-client-method "TLS_client_method" [] :pointer)
(ffi/defcfn c-SSL-CTX-new        "SSL_CTX_new"        [:pointer] :pointer)
(ffi/defcfn c-SSL-CTX-free       "SSL_CTX_free"       [:pointer] :void)
(ffi/defcfn c-SSL-CTX-set-verify "SSL_CTX_set_verify" [:pointer :int :pointer] :void)
(ffi/defcfn c-SSL-CTX-load-verify "SSL_CTX_load_verify_locations" [:pointer :string :pointer] :int)
(ffi/defcfn c-SSL-CTX-default-verify "SSL_CTX_set_default_verify_paths" [:pointer] :int)
(ffi/defcfn c-SSL-new            "SSL_new"            [:pointer] :pointer)
(ffi/defcfn c-SSL-free           "SSL_free"           [:pointer] :void)
(ffi/defcfn c-SSL-set-bio        "SSL_set_bio"        [:pointer :pointer :pointer] :void)
(ffi/defcfn c-SSL-set-connect    "SSL_set_connect_state" [:pointer] :void)
(ffi/defcfn c-SSL-connect        "SSL_connect"        [:pointer] :int)
(ffi/defcfn c-SSL-read           "SSL_read"           [:pointer :pointer :int] :int)
(ffi/defcfn c-SSL-write          "SSL_write"          [:pointer :pointer :int] :int)
(ffi/defcfn c-SSL-get-error      "SSL_get_error"      [:pointer :int] :int)
(ffi/defcfn c-SSL-ctrl           "SSL_ctrl"           [:pointer :int :int64 :pointer] :int64)
(ffi/defcfn c-SSL-CTX-ctrl       "SSL_CTX_ctrl"       [:pointer :int :int64 :pointer] :int64)
(ffi/defcfn c-SSL-shutdown       "SSL_shutdown"       [:pointer] :int)
(ffi/defcfn c-SSL-get-verify-result "SSL_get_verify_result" [:pointer] :long)
(ffi/defcfn c-X509-error-string  "X509_verify_cert_error_string" [:long] :string)
(ffi/defcfn c-SSL-set1-host      "SSL_set1_host"      [:pointer :pointer] :int)
(ffi/defcfn c-BIO-new            "BIO_new"            [:pointer] :pointer)
(ffi/defcfn c-BIO-s-mem          "BIO_s_mem"          [] :pointer)
(ffi/defcfn c-BIO-read           "BIO_read"           [:pointer :pointer :int] :int)
(ffi/defcfn c-BIO-write          "BIO_write"          [:pointer :pointer :int] :int)
(ffi/defcfn c-BIO-ctrl           "BIO_ctrl"           [:pointer :int :int64 :pointer] :int64)

(defn- throw-tls [message]
  (throw (javax.net.ssl.SSLException. ^String message)))

(defn- cstr [s] (ffi/string->ptr (str s)))

(defn- bio-pending [bio] (c-BIO-ctrl bio BIO-PENDING 0 ffi/null))

;; A connection is the map of the transport with :ssl :rbio :wbio, and :clean, whether
;; the server has said that nothing more comes.
;; Send the ciphertext that OpenSSL produced into wbio.
(defn- flush-out [st]
  (let [wbio (:wbio st)]
    (loop []
      (let [p (bio-pending wbio)]
        (when (pos? p)
          (let [buf (ffi/alloc p) n (c-BIO-read wbio buf p)]
            (when (pos? n) ((:send st) (ffi/read-array buf n)))
            (ffi/free buf) (recur)))))))

;; Pull one ciphertext chunk off the transport into rbio; false at EOF.
(defn- feed-in [st]
  (let [data ((:recv st))]
    (if (and data (pos? (alength data)))
      (let [n (alength data) buf (ffi/alloc n)]
        (ffi/write-array buf data)
        (c-BIO-write (:rbio st) buf n)
        (ffi/free buf) true)
      false)))

(defn- throw-handshake [st err]
  (let [verified (c-SSL-get-verify-result (:ssl st))]
    (throw (javax.net.ssl.SSLHandshakeException.
             ^String (if (zero? verified)
                       (str "The TLS handshake failed (SSL_get_error " err ")")
                       (str "The certificate of the server is not valid: " (c-X509-error-string verified)))))))

(defn- handshake! [st]
  (loop []
    (let [ret (c-SSL-connect (:ssl st))]
      (flush-out st)
      (when (not= ret 1)
        (let [err (c-SSL-get-error (:ssl st) ret)]
          (case err
            2 (if (feed-in st) (recur)
                  (throw-tls "The connection was closed during the TLS handshake"))
            3 (recur)
            (throw-handshake st err)))))))

(defn write! [st ^bytes data]
  (let [n (alength data)
        buf (ffi/alloc (max 1 n))]
    (ffi/write-array buf data)
    (try
      (loop [off 0]
        (when (< off n)
          (let [wrote (c-SSL-write (:ssl st) (+ buf off) (- n off))]
            (flush-out st)
            (if (pos? wrote)
              (recur (+ off wrote))
              (let [err (c-SSL-get-error (:ssl st) wrote)]
                (if (or (= err 2) (= err 3))
                  (do (feed-in st) (recur off))
                  (throw-tls "TLS write failed")))))))
      (finally (ffi/free buf)))))

(defn read!
  "The next decrypted bytes as an array, or nil at the end. See clean-end?."
  [st]
  (let [tmp (ffi/alloc ssl-chunk)]
    (try
      (loop []
        (let [got (c-SSL-read (:ssl st) tmp ssl-chunk)]
          (if (pos? got) (ffi/read-array tmp got)
              (let [err (c-SSL-get-error (:ssl st) got)]
                (cond
                  (= err 2) (if (feed-in st) (recur) nil)
                  (= err 3) (do (flush-out st) (recur))
                  :else (do (when (= err ZERO-RETURN) (vreset! (:clean st) true)) nil))))))
      (finally (ffi/free tmp)))))

(defn clean-end?
  "Whether the server ended the connection itself. Otherwise bytes can be missing."
  [st]
  @(:clean st))

(defn close! [st]
  (try (c-SSL-shutdown (:ssl st)) (catch :default _ nil))
  (try (flush-out st) (catch :default _ nil))
  (try ((:close st)) (catch :default _ nil))
  (try (c-SSL-free (:ssl st)) (catch :default _ nil))
  nil)

;; -- TLS as a program set it up with Java's classes ----------------------------------------
;; A layer is a function that gets a connected socket, a host and a port, and answers an
;; SSLSocket whose handshake is done and whose certificate is one for the host.

(def java-layer
  "What makes a layer of an SSLSocketFactory, a HostnameVerifier or nil, and an
  SSLParameters or nil. spool.java.ssl puts it here when it is loaded."
  (atom nil))
(def default-layer "The layer of the SSLContext that a program made the default, or nil." (atom nil))
(defn layer
  "The layer that a program wants for connections it says nothing about, or nil for
  the client of this namespace."
  []
  (or @default-layer
      ;; The properties for the default SSLContext of Java.
      (when (or (System/getProperty "javax.net.ssl.trustStore") (System/getProperty "javax.net.ssl.keyStore"))
        ((requiring-resolve 'spool.java.ssl/use-default!)))))

;; Loading the certificates of the system takes several milliseconds, so all
;; connections share one context, which nothing changes after this.
(def ^:private shared-context (volatile! nil))

(defn- new-context
  "A context that trusts what CONFIGURE makes it trust, which answers what is wrong."
  [verify configure]
  (let [ctx (c-SSL-CTX-new (c-TLS-client-method))]
    (when (ffi/null? ctx) (throw-tls "SSL_CTX_new failed"))
    (when-let [problem (configure ctx)]
      (c-SSL-CTX-free ctx)
      (throw-tls problem))
    (c-SSL-CTX-set-verify ctx (if verify VERIFY-PEER 0) ffi/null)
    (c-SSL-CTX-ctrl ctx SET-MIN-PROTO-VERSION TLS1_2-VERSION ffi/null) ; TLS >= 1.2
    ctx))

(defn- context []
  (or @shared-context
      (locking shared-context
        (or @shared-context
            (vreset! shared-context
              (new-context true (fn [ctx] (when (zero? (c-SSL-CTX-default-verify ctx)) "no CA trust store (SSL_CTX_set_default_verify_paths)"))))))))

;; A connection holds on to its context, so this one can be freed at once.
(defn- with-own-context [{:keys [verify roots]} f]
  (let [ctx (new-context (not= verify :none)
              (fn [ctx]
                (cond (= verify :none) nil
                      roots (when-not (= 1 (c-SSL-CTX-load-verify ctx (str roots) ffi/null)) (str "The certificates in " roots " could not be read"))
                      (zero? (c-SSL-CTX-default-verify ctx)) "no CA trust store (SSL_CTX_set_default_verify_paths)")))]
    (try (f ctx) (finally (c-SSL-CTX-free ctx)))))

(defn client
  "Opens a verified connection to HOST over a transport, which is a map of

    :send   a function that writes all of a byte array
    :recv   a function that answers the next bytes as an array, or nil at the end
    :close  a function that closes it

  Returns what read!, write! and close! take. When this fails, the transport is
  closed. The options are for protocols that have them: :verify is :full, :ca to
  accept a certificate for another host, or :none to accept any, and :roots is a file
  with the certificates to trust in place of the system's."
  ([host transport] (client host transport nil))
  ([host transport {:keys [verify roots] :as options}]
   (let [opened (volatile! nil)]
     (try
       (ensure!)
       (let [ssl (if (or roots (= verify :none)) (with-own-context options c-SSL-new) (c-SSL-new (context)))]
         (when (ffi/null? ssl) (throw-tls "SSL_new failed"))
         (let [rbio (c-BIO-new (c-BIO-s-mem))
               wbio (c-BIO-new (c-BIO-s-mem))
               st   (assoc transport :ssl ssl :rbio rbio :wbio wbio :clean (volatile! false))]
           ;; Hand the BIOs to the SSL up front: SSL_free then owns and frees them.
           (c-SSL-set-bio ssl rbio wbio)
           (vreset! opened st)
           (c-SSL-set-connect ssl)
           (let [host-buf (cstr host)]
             (try
               (c-SSL-ctrl ssl SET-TLSEXT-HOSTNAME NAMETYPE-host-name host-buf) ; SNI
               (when-not (or (#{:ca :none} verify) (= 1 (c-SSL-set1-host ssl host-buf))) ; hostname check
                 (throw-tls "SSL_set1_host failed"))
               (finally (ffi/free host-buf))))
           (handshake! st)
           st))
       (catch :default e
         (if-let [st @opened] (close! st) ((:close transport)))
         (throw e))))))

(defn input-stream
  "An InputStream of what a connection receives."
  ^InputStream [connection]
  (let [now (volatile! nil) at (volatile! 0)
        more! (fn [] (let [^bytes b @now]
                       (or (and b (< (long @at) (alength b)))
                           (when-let [b (read! connection)] (vreset! now b) (vreset! at 0) true)
                           (when-not (clean-end? connection)
                             (throw (javax.net.ssl.SSLException. "The connection was cut off"))))))]
    (proxy [InputStream] []
      (read
        ([] (if (more!)
              (let [i (long @at)] (vreset! at (inc i)) (bit-and 255 (aget ^bytes @now i)))
              -1))
        ([b] (.read ^InputStream this b 0 (alength ^bytes b)))
        ([b off len]
         (cond
           (zero? (long len)) 0
           (more!) (let [i (long @at) n (min (long len) (- (alength ^bytes @now) i))]
                     (System/arraycopy @now i b off n)
                     (vreset! at (+ i n))
                     n)
           :else -1)))
      (available [] (if-let [^bytes b @now] (- (alength b) (long @at)) 0)))))
