(ns spool.java.http-connection
  "java.net.HttpURLConnection, over spool.http. URL.openConnection makes them, and
  URL.openStream, slurp and clojure.java.io use them for http and https."
  (:require [clojure.string :as str]
            [spool.http :as http]
            [spool.java :refer [defclass! defstatics!]]
            [spool.tls :as tls])
  (:import (java.io ByteArrayOutputStream FileNotFoundException IOException InputStream)
           (java.net ProtocolException URL)))

(def ^:private follow-redirects (atom true))
(def ^:private known-methods #{"GET" "POST" "HEAD" "OPTIONS" "PUT" "DELETE" "TRACE"})
(def ^:private most-redirects 20)

(defn- set-property [state k v more?]
  (when (:connected @state) (throw (IllegalStateException. "Already connected")))
  (when (nil? k) (throw (NullPointerException. "key is null")))
  (http/check "a header" k)
  (when v (http/check "a header" v))
  (swap! state update :headers
         (fn [headers] (conj (if more? headers (filterv #(not (.equalsIgnoreCase ^String k (first %))) headers)) [k v]))))

(defn- redirect
  "The address that a response leads to, or nil. Like Java, not to another protocol."
  [^URL url {:keys [status headers]}]
  (when (#{300 301 302 303 305 307 308} status)
    (when-let [location (http/header headers "Location")]
      (let [to (URL. url location)] (when (= (.getProtocol url) (.getProtocol to)) to)))))

(defn- exchange! [state]
  (let [{:keys [method headers out connect-timeout read-timeout follow tls]} @state layer (when tls (tls))]
    (loop [^URL url (:url @state) method method headers headers body (some-> ^ByteArrayOutputStream out .toByteArray) n 0]
      (let [response (http/request {:url (str url) :method method :headers headers :body body
                                    :connect-timeout connect-timeout :read-timeout read-timeout :tls layer})
            ^URL to (when follow (redirect url response))]
        (if-not to
          (do (swap! state assoc :url url :method method) response)
          (let [get? (or (= 303 (:status response)) (and (= method "POST") (#{301 302} (:status response))))
                same? (and (= (.getHost url) (.getHost to)) (= (.getPort url) (.getPort to)))]
            (.close ^InputStream (:body response))
            (when (= n (long most-redirects))
              (throw (ProtocolException. (str "Server redirected too many times (" most-redirects ")"))))
            (recur to (if (and get? (not= method "HEAD")) "GET" method)
                   ;; What is a secret between us and one host stays there.
                   (if same? headers (filterv #(not (#{"authorization" "cookie"} (str/lower-case (first %)))) headers))
                   (when-not get? body) (inc n))))))))

(defn- response! [state]
  (locking state
    (swap! state assoc :connected true)
    (or (:response @state)
        (do (when-let [e (:failure @state)] (throw e))
            (try (let [r (exchange! state)] (swap! state assoc :response r) r)
                 (catch IOException e (swap! state assoc :failure e) (throw e)))))))

(defn- quiet
  "The response, or nil if there is none."
  [state]
  (try (response! state) (catch IOException _ nil)))

(defn- status-line [{:keys [version status reason]}] (str version " " status " " reason))

(defn- input [state]
  (when-not (:do-input @state)
    (throw (ProtocolException. "Cannot read from URLConnection if doInput=false (call setDoInput(true))")))
  (let [{:keys [status body]} (response! state) url (str (:url @state))]
    (cond
      (#{404 410} status) (throw (FileNotFoundException. url))
      (>= (long status) 400) (throw (IOException. (str "Server returned HTTP response code: " status " for URL: " url)))
      :else body)))

(defn- output [state]
  (let [{:keys [do-output out response method]} @state]
    (cond
      (not do-output)
      (throw (ProtocolException. "cannot write to a URLConnection if doOutput=false - call setDoOutput(true)"))
      response (throw (ProtocolException. "Cannot write output after reading input."))
      :else (do (when (= method "GET") (swap! state assoc :method "POST"))
                (or out (let [o (ByteArrayOutputStream.)] (swap! state assoc :out o) o))))))

(defn- date-format ^java.text.SimpleDateFormat []
  (doto (java.text.SimpleDateFormat. "EEE, dd MMM yyyy HH:mm:ss zzz" java.util.Locale/US)
    (.setTimeZone (java.util.TimeZone/getTimeZone "GMT"))))

(defn- date-of [text missing]
  (try (.getTime (.parse (date-format) text))
       (catch java.text.ParseException _ missing)))

(defn- connection [^URL url & [more]]
  (let [state (atom {:url url :method "GET" :headers [] :connect-timeout 0 :read-timeout 0 :follow @follow-redirects
                     :do-input true :do-output false :use-caches true :interaction false :since 0})
        put! (fn [k v] (when (:connected @state) (throw (IllegalStateException. "Already connected"))) (swap! state assoc k v) nil)
        timeout! (fn [k v] (when (neg? (long v)) (throw (IllegalArgumentException. "timeouts can't be negative"))) (swap! state assoc k v) nil)
        field (fn [k] (when-let [r (quiet state)] (if (nil? k) (status-line r) (http/header (:headers r) k))))
        field-date (fn [k missing] (if-let [v (field k)] (date-of v missing) missing))
        length (fn [] (or (some-> (field "Content-Length") parse-long) -1))]
    (cond-> (proxy [Object] []
      (toString [] (str "sun.net.www.protocol." (.getProtocol url) ".HttpURLConnection:" url))
      ;; What has a body is sent when that is complete, so that a server which can't be
      ;; reached is noticed then.
      (connect [] (if (:do-output @state) (swap! state assoc :connected true) (response! state)) nil)
      (disconnect [] (when-let [r (:response @state)] (.close ^InputStream (:body r))) nil)
      (usingProxy [] false)
      (getURL [] (:url @state))
      (getRequestMethod [] (:method @state))
      (setRequestMethod [m]
        (when-not (known-methods m) (throw (ProtocolException. (str "Invalid HTTP method: " m))))
        (when (:connected @state) (throw (ProtocolException. "Can't reset method: already connected")))
        (swap! state assoc :method m) nil)
      (getInstanceFollowRedirects [] (:follow @state))
      (setInstanceFollowRedirects [x] (put! :follow x))
      (setFixedLengthStreamingMode [_] nil)
      (setChunkedStreamingMode [_] nil)
      (getResponseCode [] (:status (response! state)))
      (getResponseMessage [] (:reason (response! state)))
      (getInputStream [] (input state))
      (getErrorStream [] (when-let [{:keys [status body]} (:response @state)] (when (>= (long status) 400) body)))
      (getOutputStream [] (output state))
      (getContent ([] (input state)))
      (getContentLength [] (let [n (long (length))] (if (> n Integer/MAX_VALUE) -1 (int n))))
      (getContentLengthLong [] (length))
      (getContentType [] (field "Content-Type"))
      (getContentEncoding [] (field "Content-Encoding"))
      (getDate [] (field-date "Date" 0))
      (getExpiration [] (field-date "Expires" 0))
      (getLastModified [] (field-date "Last-Modified" 0))
      (getHeaderField [k]
        (if (number? k)
          (when-let [r (quiet state)] (if (zero? (long k)) (status-line r) (second (nth (:headers r) (dec (long k)) nil))))
          (field k)))
      (getHeaderFieldKey [i] (when (pos? (long i)) (first (nth (:headers (quiet state)) (dec (long i)) nil))))
      (getHeaderFieldInt [k missing] (or (some-> (field k) parse-long) missing))
      (getHeaderFieldLong [k missing] (or (some-> (field k) parse-long) missing))
      (getHeaderFieldDate [k missing] (field-date k missing))
      (getHeaderFields []
        (if-let [r (quiet state)]
          (reduce (fn [m [k v]] (assoc m k (conj (get m k []) v))) {nil [(status-line r)]} (:headers r))
          {}))
      (setRequestProperty [k v] (set-property state k v false) nil)
      (addRequestProperty [k v] (set-property state k v true) nil)
      (getRequestProperty [k] (http/header (:headers @state) k))
      (getRequestProperties [] (reduce (fn [m [k v]] (assoc m k (conj (get m k []) v))) {} (:headers @state)))
      (getConnectTimeout [] (:connect-timeout @state))
      (setConnectTimeout [ms] (timeout! :connect-timeout ms))
      (getReadTimeout [] (:read-timeout @state))
      (setReadTimeout [ms] (timeout! :read-timeout ms))
      (getDoInput [] (:do-input @state))
      (setDoInput [x] (put! :do-input x))
      (getDoOutput [] (:do-output @state))
      (setDoOutput [x] (put! :do-output x))
      (getUseCaches [] (:use-caches @state))
      (setUseCaches [x] (put! :use-caches x))
      (getAllowUserInteraction [] (:interaction @state))
      (setAllowUserInteraction [x] (put! :interaction x))
      (getIfModifiedSince [] (:since @state))
      (setIfModifiedSince [ms]
        (put! :since ms)
        (set-property state "If-Modified-Since"
                      (.format (date-format) (java.util.Date. (long ms)))
                      false)
        nil))
      more (update-proxy (more state)))))

;; What a program set for all connections: an SSLSocketFactory and a HostnameVerifier.
(def ^:private secure-defaults (atom {}))
(def ^:private layer-of
  "The layer of a factory and a verifier. The same ones have the same layer, so that
  connections can be used again."
  (memoize (fn [factory ^javax.net.ssl.SSLContext context verifier] (@tls/java-layer (or factory (.getSocketFactory context)) verifier nil))))
(defn- given [x what] (when (nil? x) (throw (IllegalArgumentException. (str "no " what " specified")))) x)
(def ^:private name-verifier
  "The verifier of connections without one, which are checked before one is asked."
  (delay (spool.host/classify-proxy! (Class/forName "javax.net.ssl.HostnameVerifier") (proxy [Object] [] (verify [_ _] false)))))
(defn- secure-methods [state]
  (let [{:keys [factory verifier]} @secure-defaults]
    (swap! state assoc :factory factory :verifier verifier
           :tls (fn [] (let [{:keys [factory verifier]} @state] (when (or factory verifier) (layer-of factory (when-not factory (javax.net.ssl.SSLContext/getDefault)) verifier)))))
    {"setSSLSocketFactory" (fn [_ x] (swap! state assoc :factory (given x "SSLSocketFactory")) nil)
     "getSSLSocketFactory" (fn [_] (or (:factory @state) (javax.net.ssl.SSLSocketFactory/getDefault)))
     "setHostnameVerifier" (fn [_ x] (swap! state assoc :verifier (given x "HostnameVerifier")) nil)
     "getHostnameVerifier" (fn [_] (or (:verifier @state) @name-verifier))}))

(defclass! "java.net.HttpURLConnection" ["java.net.URLConnection"])
(defclass! "javax.net.ssl.HttpsURLConnection" ["java.net.HttpURLConnection"])
(defclass! "sun.net.www.protocol.http.HttpURLConnection" ["java.net.HttpURLConnection"] connection)
(defclass! "sun.net.www.protocol.https.HttpsURLConnectionImpl" ["javax.net.ssl.HttpsURLConnection"] (fn [url] (connection url secure-methods)))
(defstatics! "javax.net.ssl.HttpsURLConnection"
  {"setDefaultSSLSocketFactory" (fn [x] (swap! secure-defaults assoc :factory (given x "default SSLSocketFactory")) nil)
   "getDefaultSSLSocketFactory" (fn [] (or (:factory @secure-defaults) (javax.net.ssl.SSLSocketFactory/getDefault)))
   "setDefaultHostnameVerifier" (fn [x] (swap! secure-defaults assoc :verifier (given x "default HostnameVerifier")) nil)
   "getDefaultHostnameVerifier" (fn [] (or (:verifier @secure-defaults) @name-verifier))})

(defstatics! "java.net.HttpURLConnection"
  {"getFollowRedirects" (fn [] @follow-redirects)
   "setFollowRedirects" (fn [x] (reset! follow-redirects x) nil)
   "HTTP_OK" 200 "HTTP_CREATED" 201 "HTTP_ACCEPTED" 202 "HTTP_NOT_AUTHORITATIVE" 203 "HTTP_NO_CONTENT" 204
   "HTTP_RESET" 205 "HTTP_PARTIAL" 206 "HTTP_MULT_CHOICE" 300 "HTTP_MOVED_PERM" 301 "HTTP_MOVED_TEMP" 302
   "HTTP_SEE_OTHER" 303 "HTTP_NOT_MODIFIED" 304 "HTTP_USE_PROXY" 305 "HTTP_BAD_REQUEST" 400 "HTTP_UNAUTHORIZED" 401
   "HTTP_PAYMENT_REQUIRED" 402 "HTTP_FORBIDDEN" 403 "HTTP_NOT_FOUND" 404 "HTTP_BAD_METHOD" 405
   "HTTP_NOT_ACCEPTABLE" 406 "HTTP_PROXY_AUTH" 407 "HTTP_CLIENT_TIMEOUT" 408 "HTTP_CONFLICT" 409 "HTTP_GONE" 410
   "HTTP_LENGTH_REQUIRED" 411 "HTTP_PRECON_FAILED" 412 "HTTP_ENTITY_TOO_LARGE" 413 "HTTP_REQ_TOO_LONG" 414
   "HTTP_UNSUPPORTED_TYPE" 415 "HTTP_INTERNAL_ERROR" 500 "HTTP_NOT_IMPLEMENTED" 501 "HTTP_BAD_GATEWAY" 502
   "HTTP_UNAVAILABLE" 503 "HTTP_GATEWAY_TIMEOUT" 504 "HTTP_VERSION" 505})

;; What src/host/url-connection.coil calls.
(defstatics! "sun.net.www.protocol.http.Handler"
  {"openConnection" (fn [^URL url]
                      (if (= "https" (.getProtocol url))
                        (spool.host/classify-proxy! (Class/forName "sun.net.www.protocol.https.HttpsURLConnectionImpl") (connection url secure-methods))
                        (spool.host/classify-proxy! (Class/forName "sun.net.www.protocol.http.HttpURLConnection") (connection url))))})
