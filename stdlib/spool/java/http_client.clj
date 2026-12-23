(ns spool.java.http-client
  "java.net.http.HttpClient, over spool.http. It speaks HTTP/1.1, as the one of Java does
  with servers that have nothing else. Certificates are those of the system."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [spool.http :as http]
            [spool.tls :as tls]
            [spool.java :refer [defclass! defstatics!]])
  (:import (java.io ByteArrayInputStream IOException InputStream)
           (java.net ConnectException SocketTimeoutException URI UnknownHostException)
           (java.net.http HttpConnectTimeoutException HttpTimeoutException)
           (java.time Duration)
           (java.util Optional OptionalLong)
           (java.util.concurrent CompletableFuture Executor)
           (java.util.function Supplier)))

(defn- make [class-name object] (spool.host/classify-proxy! (Class/forName class-name) object))

(defn- unsupported [what]
  (throw (UnsupportedOperationException. (str "java.net.http.HttpClient of Spool has no " what))))

(defn- required [what x] (when (nil? x) (throw (NullPointerException. what))) x)

;; -- constants ---------------------------------------------------------------------------

(defn- constant [class-name constant-name ordinal]
  (make class-name
        (proxy [Object] []
          (name [] constant-name)
          (toString [] constant-name)
          (ordinal [] ordinal))))

(defn- defconstants! [class-name names]
  (defclass! class-name ["java.lang.Enum"])
  (let [all (into {} (map-indexed (fn [i n] [n (constant class-name n i)])) names)]
    (defstatics! class-name
      (assoc all
             "values" (fn [] (into-array Object (map all names)))
             "valueOf" (fn [n] (or (all n) (throw (IllegalArgumentException. (str "No enum constant " (str/replace class-name "$" ".") "." n)))))))
    all))

(def ^:private versions (defconstants! "java.net.http.HttpClient$Version" ["HTTP_1_1" "HTTP_2"]))
(def ^:private redirects (defconstants! "java.net.http.HttpClient$Redirect" ["NEVER" "ALWAYS" "NORMAL"]))

;; -- bodies --------------------------------------------------------------------------------
;; A publisher answers what spool.http takes as :body with spoolBody, and a handler turns
;; the stream of a response into the body with spoolRead.

(defclass! "java.net.http.HttpRequest$BodyPublisher" ["java.util.concurrent.Flow$Publisher"])
(defclass! "java.net.http.HttpResponse$BodyHandler" ["java.lang.Object"])

(defn- publisher [length body]
  (make "java.net.http.HttpRequest$BodyPublisher"
        (proxy [Object] [] (contentLength [] length) (spoolBody [] (body)))))

(defn- of-bytes [^bytes b] (publisher (alength b) (constantly b)))

(defstatics! "java.net.http.HttpRequest$BodyPublishers"
  {"noBody" (fn [] (publisher 0 (constantly nil)))
   "ofString" (fn ([^String s] (of-bytes (.getBytes s "UTF-8")))
                  ([^String s ^java.nio.charset.Charset charset] (of-bytes (.getBytes s charset))))
   "ofByteArray" (fn ([b] (of-bytes b))
                     ([^bytes b offset length] (of-bytes (java.util.Arrays/copyOfRange b (int offset) (int (+ offset length))))))
   "ofInputStream" (fn [^Supplier s] (publisher -1 (fn [] (required "the stream" (.get s)))))
   "ofFile" (fn [path]
              (let [f (io/file (str path))]
                (when-not (.isFile f) (throw (java.io.FileNotFoundException. (str path " not found"))))
                (publisher (.length f) (fn [] (io/input-stream f)))))})

(defn- charset-of [headers]
  (or (some->> (http/header headers "Content-Type") (re-find #"(?i)charset=\"?([^\s;\"]+)") second) "UTF-8"))

(defn- handler [f]
  (make "java.net.http.HttpResponse$BodyHandler" (proxy [Object] [] (spoolRead [response] (f response)))))

(defn- all-bytes ^bytes [{:keys [body]}] (with-open [^InputStream in body] (.readAllBytes in)))

(defstatics! "java.net.http.HttpResponse$BodyHandlers"
  {"ofString" (fn ([] (handler (fn [r] (String. (all-bytes r) ^String (charset-of (:headers r))))))
                  ([^java.nio.charset.Charset charset] (handler (fn [r] (String. (all-bytes r) charset)))))
   "ofByteArray" (fn [] (handler all-bytes))
   "ofInputStream" (fn [] (handler :body))
   "ofLines" (fn [] (handler (fn [r] (.lines (io/reader (:body r) :encoding (charset-of (:headers r)))))))
   "ofFile" (fn [path] (handler (fn [r] (with-open [^InputStream in (:body r)] (io/copy in (io/file (str path)))) path)))
   "discarding" (fn [] (handler (fn [r] (all-bytes r) nil)))
   "replacing" (fn [x] (handler (fn [r] (all-bytes r) x)))})

;; -- headers -------------------------------------------------------------------------------

(defn- http-headers [pairs]
  (let [all (reduce (fn [m [k v]] (let [k (str/lower-case k)] (assoc m k (conj (get m k []) v)))) (sorted-map) pairs)
        values (fn [k] (get all (str/lower-case k) []))]
    (make "java.net.http.HttpHeaders"
          (proxy [Object] []
            (map [] all)
            (allValues [k] (values k))
            (firstValue [k] (Optional/ofNullable (first (values k))))
            (firstValueAsLong [k] (if-let [v (first (values k))] (OptionalLong/of (Long/parseLong v)) (OptionalLong/empty)))
            (toString [] (str "java.net.http.HttpHeaders@" (hash all) " { " all " }"))
            (hashCode [] (hash all))))))

(defclass! "java.net.http.HttpHeaders" ["java.lang.Object"])

;; -- requests -------------------------------------------------------------------------------

(def ^:private restricted #{"connection" "content-length" "expect" "host" "upgrade"})

(defn- check-header [k v]
  (let [k (required "name" k)]
    (http/check "a header" k)
    (http/check "a header" (required "value" v))
    (when (or (= "" k) (not (re-matches #"[!#$%&'*+.^_`|~0-9A-Za-z-]+" k)))
      (throw (IllegalArgumentException. (str "invalid header name: " (pr-str k)))))
    (when (restricted (str/lower-case k))
      (throw (IllegalArgumentException. (str "restricted header name: " (pr-str k)))))
    [k v]))

(defn- check-uri [^URI uri]
  (let [scheme (.getScheme ^URI (required "uri must be non-null" uri))]
    (when-not scheme (throw (IllegalArgumentException. "URI with undefined scheme")))
    (when-not (#{"http" "https"} (str/lower-case scheme)) (throw (IllegalArgumentException. (str "invalid URI scheme " scheme))))
    (when-not (.getHost uri) (throw (IllegalArgumentException. (str "unsupported URI " uri))))
    uri))

(defn- positive [^Duration d]
  (when (or (.isNegative d) (.isZero d)) (throw (IllegalArgumentException. (str "Invalid duration: " d))))
  d)

(declare request-builder)

(defclass! "java.net.http.HttpRequest" ["java.lang.Object"])
(defclass! "java.net.http.HttpRequest$Builder" ["java.lang.Object"])

(defn- request [{:keys [uri method headers timeout body version expect-continue] :as settings}]
  (make "java.net.http.HttpRequest"
        (proxy [Object] []
          (uri [] uri)
          (method [] method)
          (headers [] (http-headers headers))
          (timeout [] (Optional/ofNullable timeout))
          (version [] (Optional/ofNullable version))
          (expectContinue [] (boolean expect-continue))
          (bodyPublisher [] (Optional/ofNullable body))
          (spoolSettings [] settings)
          (toString [] (str uri " " method)))))

(defn- pairs [strings]
  (when (or (empty? strings) (odd? (count strings)))
    (throw (IllegalArgumentException. (str "wrong number, " (count strings) ", of parameters"))))
  (mapv (fn [[k v]] (check-header k v)) (partition 2 strings)))

(defn- request-builder [settings]
  (let [state (atom settings)
        method! (fn [this method body] (swap! state assoc :method method :body body) this)]
    (make "java.net.http.HttpRequest$Builder"
          (proxy [Object] []
            (uri [uri] (swap! state assoc :uri (check-uri uri)) this)
            (GET [] (method! this "GET" nil))
            (HEAD [] (method! this "HEAD" nil))
            (DELETE [] (method! this "DELETE" nil))
            (POST [body] (method! this "POST" (required "body" body)))
            (PUT [body] (method! this "PUT" (required "body" body)))
            (method [method body]
              (when-not (re-matches #"[!#$%&'*+.^_`|~0-9A-Za-z-]+" (required "method" method))
                (throw (IllegalArgumentException. (str "illegal method " (pr-str method)))))
              (when (= method "CONNECT") (throw (IllegalArgumentException. "method CONNECT is not supported")))
              (method! this method (required "body" body)))
            (header [k v] (swap! state update :headers conj (check-header k v)) this)
            (setHeader [k v]
              (let [pair (check-header k v)]
                (swap! state update :headers (fn [all] (conj (filterv #(not (.equalsIgnoreCase ^String k (first %))) all) pair))))
              this)
            (headers [strings] (swap! state update :headers into (pairs strings)) this)
            (timeout [d] (swap! state assoc :timeout (positive d)) this)
            (version [v] (swap! state assoc :version (required "version" v)) this)
            (expectContinue [x] (swap! state assoc :expect-continue x) this)
            (copy [] (request-builder @state))
            (build []
              (when-not (:uri @state) (throw (IllegalStateException. "uri is null")))
              (request @state))))))

(defstatics! "java.net.http.HttpRequest"
  {"newBuilder" (fn ([] (request-builder {:method "GET" :headers []}))
                    ([uri] (request-builder {:method "GET" :headers [] :uri (check-uri uri)})))})

;; -- responses -------------------------------------------------------------------------------

(defclass! "java.net.http.HttpResponse" ["java.lang.Object"])

(defn- response [request ^URI uri {:keys [status headers]} body previous]
  (make "java.net.http.HttpResponse"
        (proxy [Object] []
          (statusCode [] status)
          (headers [] (http-headers headers))
          (body [] body)
          (uri [] uri)
          (request [] request)
          (previousResponse [] (Optional/ofNullable previous))
          (sslSession [] (Optional/empty))
          (version [] (versions "HTTP_1_1"))
          (toString [] (str "(" (.method ^java.net.http.HttpRequest request) " " uri ") " status)))))

(def ^:private most-redirects 5)

(defn- redirect-to
  "Where a response leads by the policy of the client, or nil."
  [policy ^URI from {:keys [status headers]}]
  (when (and (not= policy "NEVER") (#{301 302 303 307 308} status))
    (when-let [location (http/header headers "Location")]
      (let [to (.resolve from (URI/create location))]
        (when (or (= policy "ALWAYS") (= (.getScheme from) (.getScheme to)) (= "https" (.getScheme to)))
          to)))))

(defn- with-cookies
  "The headers with the cookies that the handler has for an address, before the program's own."
  [^java.net.CookieHandler handler ^URI uri headers]
  (let [cookie? #(.equalsIgnoreCase "Cookie" (first %))
        given (.get handler uri (reduce (fn [m [k v]] (update m k (fnil conj []) v)) {} headers))
        found (for [[k values] given :when (cookie? [k]) v values] v)]
    (if (empty? found) headers
        (conj (filterv (complement cookie?) headers)
              ["Cookie" (str/join "; " (concat found (map second (filter cookie? headers))))]))))

(defn- exchange! [settings request handler]
  (let [{:keys [uri method headers timeout body]} (.spoolSettings request)
        millis (fn [^Duration d] (if d (max 1 (.toMillis d)) 0))
        policy (:redirect settings)
        ^java.net.CookieHandler cookies (:cookie-handler settings)]
    (loop [^URI uri uri method method headers headers body body previous nil n 0]
      (let [r (try
                (http/request {:url (str (.getScheme uri) "://" (.getRawAuthority uri)
                                         (let [p (.getRawPath uri)] (if (str/blank? p) "/" p))
                                         (when-let [q (.getRawQuery uri)] (str "?" q)))
                               :method method
                               :headers (cond-> (if cookies (with-cookies cookies uri headers) headers)
                                          (not-any? #(.equalsIgnoreCase "User-Agent" (first %)) headers)
                                          (conj ["User-Agent" "Java-http-client/spool"]))
                               :body (some-> body .spoolBody)
                               :tls (:tls settings)
                               :connect-timeout (millis (or (:connect-timeout settings) timeout))
                               :read-timeout (millis timeout)})
                (catch SocketTimeoutException e
                  (throw (if (= "Connect timed out" (ex-message e))
                           (HttpConnectTimeoutException. "HTTP connect timed out")
                           (HttpTimeoutException. "request timed out"))))
                (catch UnknownHostException e
                  (throw (doto (ConnectException. (str "Unknown host: " (ex-message e))) (.initCause e)))))
            _ (when cookies (.put cookies uri (.map ^java.net.http.HttpHeaders (http-headers (:headers r)))))
            to (when (< n (long most-redirects)) (redirect-to policy uri r))]
        (if-not to
          (response request uri r (.spoolRead handler r) previous)
          (let [get? (or (and (= 303 (:status r)) (not= method "HEAD")) (and (= method "POST") (#{301 302} (:status r))))
                same? (= (.getRawAuthority uri) (.getRawAuthority ^URI to))]
            (.close ^InputStream (:body r))
            (recur to (if get? "GET" method)
                   (if same? headers (filterv #(not (#{"authorization" "cookie"} (str/lower-case (first %)))) headers))
                   (when-not get? body)
                   (response request uri r nil previous)
                   (inc n))))))))

;; -- clients ----------------------------------------------------------------------------------

(defclass! "java.net.http.HttpClient" ["java.lang.Object"])
(defclass! "java.net.http.HttpClient$Builder" ["java.lang.Object"])

(defn- client [{:keys [connect-timeout redirect version executor cookie-handler ssl-context ssl-parameters] :as settings}]
  (make "java.net.http.HttpClient"
        (proxy [Object] []
          (send [request handler] (exchange! settings (required "request" request) (required "handler" handler)))
          (sendAsync [request handler]
            (required "request" request)
            (required "handler" handler)
            (CompletableFuture/supplyAsync
              (reify Supplier (get [_] (exchange! settings request handler)))
              ^Executor (or executor clojure.lang.Agent/soloExecutor)))
          (connectTimeout [] (Optional/ofNullable connect-timeout))
          (followRedirects [] (redirects redirect))
          (version [] (or version (versions "HTTP_2")))
          (executor [] (Optional/ofNullable executor))
          (cookieHandler [] (Optional/ofNullable cookie-handler))
          (sslContext [] (or ssl-context (javax.net.ssl.SSLContext/getDefault)))
          (sslParameters [] (or ssl-parameters (.getDefaultSSLParameters ^javax.net.ssl.SSLContext (or ssl-context (javax.net.ssl.SSLContext/getDefault)))))
          (proxy [] (Optional/empty))
          (authenticator [] (Optional/empty))
          (newWebSocketBuilder [] (unsupported "web sockets")))))

(defn- client-builder []
  (let [state (atom {:redirect "NEVER"})
        put! (fn [this k v] (swap! state assoc k (required (name k) v)) this)]
    (make "java.net.http.HttpClient$Builder"
          (proxy [Object] []
            (connectTimeout [d] (put! this :connect-timeout (positive d)))
            (followRedirects [policy] (put! this :redirect (.name policy)))
            (version [v] (put! this :version v))
            (executor [e] (put! this :executor e))
            (priority [n]
              (when-not (<= 1 n 256) (throw (IllegalArgumentException. "Priority must be between 1 and 256")))
              this)
            (cookieHandler [h] (put! this :cookie-handler h))
            (proxy [_] (unsupported "proxy selectors; the properties https.proxyHost and http.proxyHost name a proxy"))
            (authenticator [_] (unsupported "authenticators; send an Authorization header"))
            (sslContext [c] (put! this :ssl-context c))
            (sslParameters [p] (put! this :ssl-parameters p))
            (build []
              (let [{:keys [^javax.net.ssl.SSLContext ssl-context ssl-parameters] :as settings} @state]
                (client (cond-> settings
                          (or ssl-context ssl-parameters)
                          (assoc :tls (@tls/java-layer (.getSocketFactory (or ssl-context (javax.net.ssl.SSLContext/getDefault))) nil ssl-parameters))))))))))

(defstatics! "java.net.http.HttpClient"
  {"newBuilder" client-builder
   "newHttpClient" (fn [] (client {:redirect "NEVER"}))})
