(ns spool.mvn-http
  "HTTPS GET to a file, for the download of dependencies: spool.http with retries, and
  outcomes that say why something could not be had. Without OpenSSL, or with a proxy
  in the environment, curl does it."
  (:require [spool.http :as http]
            [spool.tls :as tls]
            [clojure.java.io :as io]
            [clojure.string :as str])
  (:import (java.util Base64)))

(defn- parse-retry-after
  "Retry-After as whole seconds, or nil. Only the delta-seconds form is used; an
  HTTP-date would mean trusting this machine's clock against the server's."
  [v]
  (when v
    (when-let [n (parse-long (str/trim v))]
      (when-not (neg? n) n))))

;; Resolve a redirect Location against the current base, HTTPS only. A redirect
;; to plain http:// is a downgrade and is refused outright (returns nil) rather
;; than silently followed — defense in depth, independent of parse-url.
(defn- resolve-location [base loc]
  (let [to (str (java.net.URL. (java.net.URL. base) loc))]
    (when (str/starts-with? to "https://") to)))

;; Write via a temp file + atomic rename so a crash/partial write never leaves a
;; corrupt jar at the final path (which deps.clj would then trust and never
;; re-fetch).
(defn- write-to-file [path body]
  (let [t (java.io.File. (str path ".part-" (System/nanoTime))) f (java.io.File. path)]
    (try
      (io/copy body t)
      (catch Throwable e (.delete t) (throw e)))
    (.delete f)
    (when-not (.renameTo t f)
      (.delete t)
      (throw (ex-info "rename of downloaded file failed" {:path path})))))

(def ^:private max-redirects 5)
(def ^:private redirect-codes #{301 302 303 307 308})

;; --- outcome classification ---------------------------------------------------
;; A fetch used to answer one bit, and the caller (spool.deps) printed "not found"
;; for it. Only ONE of the ways a fetch fails means that. The rest — a reset, a
;; TLS failure, a timeout, a 503 — say nothing about whether the artifact exists,
;; and reporting them as absent sent people looking for a missing dependency that
;; was published years ago. So an outcome names its reason:
;;
;;   :ok         2xx, body written
;;   :not-found  the repo answered, definitively, that it does not have this
;;   :retryable  a transient condition; the same request may well succeed
;;   :failed     a real failure that retrying cannot fix (cert, parse, 403)
;;
;; The split matters twice: it decides what to retry, and it decides what the
;; user is told.
(defn- classify-status [status]
  (cond
    (<= 200 status 299)               :ok
    (or (= status 404) (= status 410)) :not-found
    ;; 408 request timeout, 429 rate limited, 5xx server-side — the statuses a
    ;; retry exists for. Central and Clojars serve these under load.
    (or (= status 408) (= status 429) (<= 500 status 599)) :retryable
    ;; 401/403 and the rest: the repo answered and it was not a "no such
    ;; artifact". Retrying cannot help and neither can looking for a typo.
    :else                             :failed))

(def ^:private max-attempts 3)
;; Backoff between attempts. Deliberately short: this sits in front of a
;; developer waiting on a build, and the failures it covers (a reset, a brief
;; 503) clear in well under a second. A long backoff would trade a rare recovery
;; for a guaranteed stall on the genuinely-down case.
(def ^:private retry-backoff-ms [200 600])
;; A 429 is the exception: a rate limit lasts seconds, and Central hands them to
;; shared CI runners, so 800 ms of retries failed whole release runs. The
;; server's Retry-After wins when it sends one, capped so a bad header cannot
;; stall a build for an hour.
(def ^:private rate-limit-backoff-ms [2000 5000])
(def ^:private max-retry-after-ms 30000)

(defn- retry-delay-ms
  "How long to wait after attempt N failed with R."
  [r n]
  (if-let [secs (:retry-after r)]
    (min max-retry-after-ms (* 1000 secs))
    (let [backoff (if (= 429 (:status r)) rate-limit-backoff-ms retry-backoff-ms)]
      (nth backoff (dec n) (peek backoff)))))

(defn- with-retries
  "Call ATTEMPT until it returns a non-:retryable outcome, at most max-attempts
  times. Returns the last outcome — still :retryable when the cap is reached, so
  the caller reports 'could not fetch' rather than 'not found'."
  [attempt]
  (loop [n 1]
    (let [r (attempt)]
      (if (or (not= :retryable (:outcome r)) (>= n max-attempts))
        r
        (do (Thread/sleep (retry-delay-ms r n))
            (recur (inc n)))))))

(def ^:private timeout-ms 30000)

(defn- basic [{:keys [username password]}]
  (str "Basic " (.encodeToString (Base64/getEncoder) (.getBytes (str username ":" password) "UTF-8"))))

(defn- same-host? [a b]
  (let [at (fn [u] (let [u (java.net.URL. u)] [(str/lower-case (.getHost u)) (if (neg? (.getPort u)) (.getDefaultPort u) (.getPort u))]))]
    (= (at a) (at b))))

(defn- fetch-once [url out-path user]
  (let [{:keys [status headers body]} (http/request {:url url :headers (when user [["Authorization" (basic user)]]) :connect-timeout timeout-ms :read-timeout timeout-ms})
        loc (http/header headers "Location")
        retry-after (parse-retry-after (http/header headers "Retry-After"))]
    (with-open [^java.io.InputStream body body]
      (cond
        (and (redirect-codes status) loc)
        (if-let [to (resolve-location url loc)]
          {:redirect to}
          {:outcome :failed :status status :error (str "redirected to " loc ", which is not https")})
        ;; A body that is cut short throws, so what is written is whole.
        (<= 200 status 299) (do (write-to-file out-path body) {:outcome :ok :status status})
        :else (cond-> {:outcome (classify-status status) :status status}
                retry-after (assoc :retry-after retry-after))))))

;; curl is a part of macOS, and knows of proxies. It takes the place of the
;; transport here where OpenSSL is not installed or HTTPS_PROXY is set.
(defn- proxied? []
  (some #(seq (System/getenv %)) ["HTTPS_PROXY" "https_proxy" "ALL_PROXY" "all_proxy"]))

;; Other processes can see the arguments of curl, so a password goes to its input.
(defn- curl-config [{:keys [username password]}]
  (str "user = \"" (str/escape (str username ":" password) {\\ "\\\\" \" "\\\"" \newline "\\n" \return "\\r" \tab "\\t"}) "\"\n"))

(defn- fetch-with-curl [url out-path user]
  (let [tmp (str out-path ".curl-" (System/nanoTime)) out (java.io.File. tmp)]
    (try
      (let [p (.start (ProcessBuilder. ^java.util.List
                        ["curl" "--config" "-" "--silent" "--show-error" "--location" "--proto" "=https" "--proto-redir" "=https"
                         "--max-redirs" (str max-redirects) "--connect-timeout" "30" "--speed-limit" "1" "--speed-time" "30"
                         "--output" tmp "--write-out" "%{http_code}" url]))
            _ (with-open [in (.getOutputStream p)]
                (when user (.write in (.getBytes ^String (curl-config user) "UTF-8"))))
            err (future (slurp (.getErrorStream p)))
            status (or (parse-long (str/trim (slurp (.getInputStream p)))) 0)
            exit (.waitFor p)]
        (cond
          (pos? exit) {:outcome :retryable :error (str/trim @err)}
          (= :ok (classify-status status))
          (if (.renameTo out (java.io.File. ^String out-path))
            {:outcome :ok :status status}
            {:outcome :failed :error (str "could not write " out-path)})
          :else {:outcome (classify-status status) :status status}))
      (catch java.io.IOException e
        {:outcome :failed :error (str "curl can't be run: " (ex-message e))})
      (finally (.delete out)))))

(defn fetch*
  "GET `url` (HTTPS only) over a cert-verified TLS connection and write the
  response body as raw bytes to `out-path`. Follows up to 5 redirects, and
  retries a transient failure up to `max-attempts` times.

  USER is nil or a map with a :username and a :password, which only the host of
  URL gets, and not one that it redirects to.

  Returns {:outcome :ok|:not-found|:retryable|:failed, :status n, :error s}.
  Only :ok wrote a file; a failed fetch never leaves a partial one."
  [url out-path user]
  (when-not (str/starts-with? url "https://")
    (throw (ex-info (str "spool.mvn-http: HTTPS only, got " url) {:url url})))
  (if (or (proxied?) (tls/load-error))
    (let [r (with-retries #(fetch-with-curl url out-path user)) unloaded (tls/load-error)]
      (if (and (:error r) unloaded)
        (assoc r :error (str unloaded ", and " (:error r)))
        r))
    (with-retries
      (fn []
        ;; The catch stays — a fetch must not escape into dependency resolution
        ;; — but the condition is CARRIED now instead of discarded, so the
        ;; warning can name what went wrong. A connect/TLS/parse throw is
        ;; transient far more often than not, so it retries.
        (try
          (loop [u url redirects 0]
            (let [r (fetch-once u out-path (when (same-host? url u) user))]
              (cond
                (:redirect r) (if (>= redirects max-redirects)
                                {:outcome :failed :error "too many redirects"}
                                (recur (:redirect r) (inc redirects)))
                :else r)))
          (catch :default e
            {:outcome :retryable :error (or (ex-message e) (str e))}))))))

(defn fetch
  "GET `url` to `out-path`; true when the body was written. The boolean face of
  `fetch*`, kept for callers that only need to know whether it worked."
  [url out-path]
  (= :ok (:outcome (fetch* url out-path nil))))
