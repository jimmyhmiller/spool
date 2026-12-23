(ns spool.java.cookies
  "The cookies of java.net: HttpCookie, CookieManager with its store in memory,
  and CookiePolicy. They follow Java's reading of the old standards, RFC 2965
  and Netscape's, in what they accept and in how they write a cookie."
  (:require [clojure.string :as str]
            [spool.java :refer [defclass! defstatics!]])
  (:import (java.net CookiePolicy CookieStore HttpCookie URI)
           (java.text ParseException SimpleDateFormat)
           (java.util ArrayList HashMap TimeZone)
           (java.util.logging Level Logger)))

(defn- illegal [message] (throw (IllegalArgumentException. ^String message)))

;; -- cookies -----------------------------------------------------------------------

(def ^:private separators (set ",;"))
(defn- token? [^String s]
  (and (pos? (.length s)) (every? #(and (<= 0x20 (int %) 0x7e) (not (separators %))) s)))
(defn- lower [s] (some-> ^String s (.toLowerCase java.util.Locale/ROOT)))
(defn- same? [^String a ^String b] (if (nil? a) (nil? b) (.equalsIgnoreCase a b)))

(declare cookie-of)
(defn- text-of
  "What a request says for the cookie."
  [{:keys [name value version path domain port]}]
  (if (pos? (long version))
    (str name "=\"" (if (nil? value) "null" value) \"
         (when path (str ";$Path=\"" path \"))
         (when domain (str ";$Domain=\"" domain \"))
         (when port (str ";$Port=\"" port \")))
    (str name "=" (if (nil? value) "null" value))))

(defclass! "java.net.HttpCookie" ["java.lang.Object" "java.lang.Cloneable"]
  (fn [name value]
    (let [^String trimmed (.trim ^String name)]
      (when (or (not (token? trimmed)) (str/includes? trimmed " ") (str/includes? trimmed "\t") (str/starts-with? trimmed "$"))
        (illegal "Illegal cookie name"))
      (cookie-of {:name trimmed :value value :max-age -1 :secure false :http-only false :version 1 :discard false
                  :created (System/currentTimeMillis)}))))

(defn- cookie-of [initial]
  (let [state (atom initial)
        put! (fn [k v] (swap! state assoc k v) nil)]
    (proxy [Object] []
      (spoolState [] @state)
      (getName [] (:name @state))
      (getValue [] (:value @state)) (setValue [x] (put! :value x))
      (getComment [] (:comment @state)) (setComment [x] (put! :comment x))
      (getCommentURL [] (:comment-url @state)) (setCommentURL [x] (put! :comment-url x))
      (getDiscard [] (:discard @state)) (setDiscard [x] (put! :discard x))
      (getPortlist [] (:port @state)) (setPortlist [x] (put! :port x))
      (getDomain [] (:domain @state)) (setDomain [x] (put! :domain (lower x)))
      (getMaxAge [] (:max-age @state)) (setMaxAge [x] (put! :max-age x))
      (getPath [] (:path @state)) (setPath [x] (put! :path x))
      (getSecure [] (:secure @state)) (setSecure [x] (put! :secure x))
      (isHttpOnly [] (:http-only @state)) (setHttpOnly [x] (put! :http-only x))
      (getVersion [] (:version @state))
      (setVersion [x] (when-not (#{0 1} x) (illegal "cookie version should be 0 or 1")) (put! :version x))
      (hasExpired []
        (let [{:keys [max-age created]} @state max-age (long max-age)]
          (cond (zero? max-age) true
                (neg? max-age) false
                :else (> (quot (- (System/currentTimeMillis) (long created)) 1000) max-age))))
      (equals [other]
        (boolean
          (and (instance? HttpCookie other)
               (let [a @state b (.spoolState other)]
                 (and (same? (:name a) (:name b)) (same? (:domain a) (:domain b)) (= (:path a) (:path b)))))))
      (hashCode []
        (let [{:keys [name domain path]} @state]
          (unchecked-int (+ (.hashCode ^String (lower name)) (if domain (.hashCode ^String (lower domain)) 0) (if path (.hashCode ^String path) 0)))))
      (clone [] (spool.host/classify-proxy! HttpCookie (cookie-of @state)))
      (toString [] (text-of @state)))))

(defn- unquoted
  "Without the quotes around it, unless there is nothing between them."
  [^String s]
  (if (and s (> (.length s) 2) (#{\" \'} (first s)) (= (first s) (last s)))
    (subs s 1 (dec (.length s)))
    s))

(def ^:private date-patterns
  ["EEE',' dd-MMM-yyyy HH:mm:ss 'GMT'" "EEE',' dd MMM yyyy HH:mm:ss 'GMT'" "EEE MMM dd yyyy HH:mm:ss 'GMT'Z"
   "EEE',' dd-MMM-yy HH:mm:ss 'GMT'" "EEE',' dd MMM yy HH:mm:ss 'GMT'" "EEE MMM dd yy HH:mm:ss 'GMT'Z"])
(defn- seconds-until
  "The seconds from CREATED until a date, or 0 for one that no pattern reads."
  [^String date created]
  (or (some (fn [^String pattern]
              (let [f (doto (SimpleDateFormat. pattern java.util.Locale/US)
                        (.setTimeZone (TimeZone/getTimeZone "GMT")) (.setLenient false) (.set2DigitYearStart (java.util.Date. 0)))]
                (try (quot (- (.getTime (.parse f date)) (long created)) 1000)
                     (catch ParseException _ nil))))
            date-patterns)
      0))

(defn- set-attribute!
  "Give the cookie an attribute. The first one of a name counts, and unknown ones don't."
  [^HttpCookie c attribute value]
  (case (lower attribute)
    "comment" (when-not (.getComment c) (.setComment c value))
    "commenturl" (when-not (.getCommentURL c) (.setCommentURL c value))
    "discard" (.setDiscard c true)
    "domain" (when-not (.getDomain c) (.setDomain c value))
    "max-age" (let [n (try (Long/parseLong value) (catch NumberFormatException _ (illegal "Illegal cookie max-age attribute")))]
                (when (= -1 (.getMaxAge c)) (.setMaxAge c n)))
    "path" (when-not (.getPath c) (.setPath c value))
    "port" (when-not (.getPortlist c) (.setPortlist c (or value "")))
    "secure" (.setSecure c true)
    "httponly" (.setHttpOnly c true)
    "version" (when-let [n (try (Integer/parseInt value) (catch NumberFormatException _ nil))] (.setVersion c n))
    "expires" (when (= -1 (.getMaxAge c)) (.setMaxAge c (max 0 (long (seconds-until (or value "") (:created (.spoolState c)))))))
    nil))

(defn- parse-one ^HttpCookie [^String text]
  (let [[pair & attributes] (remove #(= "" %) (str/split text #";"))
        at (if pair (.indexOf ^String pair "=") -1)]
    (when (nil? pair) (illegal "Empty cookie header string"))
    (when (neg? at) (illegal "Invalid cookie name-value pair"))
    (let [c (HttpCookie. (.trim (subs pair 0 at)) (unquoted (.trim (subs pair (inc at)))))]
      (doseq [^String a attributes]
        (let [at (.indexOf a "=")]
          (if (neg? at) (set-attribute! c (.trim a) nil)
              (set-attribute! c (.trim (subs a 0 at)) (unquoted (.trim (subs a (inc at))))))))
      c)))

(defn- split-cookies
  "The parts between the commas that are not in quotes."
  [text]
  (loop [[c & more] text part [] quoted false parts []]
    (cond (nil? c) (conj parts (apply str part))
          (and (= c \,) (not quoted)) (recur more [] quoted (conj parts (apply str part)))
          :else (recur more (conj part c) (if (= c \") (not quoted) quoted) parts))))

(defn- parse [^String header]
  (when (nil? header) (throw (NullPointerException. "Cannot invoke \"String.toLowerCase(java.util.Locale)\" because \"header\" is null")))
  (let [^String small (lower header)
        version (cond (str/includes? small "expires=") 0
                      (or (str/includes? small "version=") (str/includes? small "max-age") (str/starts-with? small "set-cookie2:")) 1
                      :else 0)
        text (cond (str/starts-with? small "set-cookie2:") (subs header 12)
                   (str/starts-with? small "set-cookie:") (subs header 11)
                   :else header)
        out (ArrayList.)]
    (doseq [part (if (= 0 version) [text] (split-cookies text))]
      (.add out (doto (parse-one part) (.setVersion version))))
    out))

(defn- embedded-dot? [^String domain]
  (let [at (.indexOf domain "." (if (str/starts-with? domain ".") 1 0))]
    (not (or (neg? at) (= at (dec (.length domain)))))))
(defn- domain-matches?
  "Whether a cookie of DOMAIN is for HOST. By RFC 2965, if STRICT, it has at most
  one name before the domain."
  [^String domain ^String host strict]
  (boolean
    (when (and domain host)
      (let [local (.equalsIgnoreCase ".local" domain) dotless (neg? (.indexOf host ".")) more (- (.length host) (.length domain))]
        (when (or local (embedded-dot? domain))
          (cond (and dotless (or local (and strict (.equalsIgnoreCase domain (str host ".local"))))) true
                (zero? more) (.equalsIgnoreCase host domain)
                (pos? more) (and (or (not strict) (neg? (.indexOf (subs host 0 more) "."))) (.equalsIgnoreCase (subs host more) domain))
                (= -1 more) (and (str/starts-with? domain ".") (.equalsIgnoreCase host (subs domain 1)))))))))

(defstatics! "java.net.HttpCookie"
  {"parse" parse
   "domainMatches" (fn [domain host] (domain-matches? domain host true))})

;; -- the store ---------------------------------------------------------------------

(defclass! "java.net.CookieStore" ["java.lang.Object"])
(defclass! "java.net.InMemoryCookieStore" ["java.lang.Object" "java.net.CookieStore"]
  (fn []
    ;; The cookies in the order that they came in, each with the server it is from.
    (let [state (atom [])
          required (fn [what x] (when (nil? x) (throw (NullPointerException. (str what " is null")))) x)
          server (fn [^URI uri] (when uri (try (URI. "http" (.getHost uri) nil nil nil) (catch java.net.URISyntaxException _ uri))))
          without (fn [entries c] (filterv #(not= c (:cookie %)) entries))
          ;; An index stays when its last cookie is gone, as in Java.
          uris (atom [])
          expire! (fn [] (swap! state (fn [entries] (filterv #(not (.hasExpired ^HttpCookie (:cookie %))) entries))))
          listed (fn [xs] (java.util.Collections/unmodifiableList (ArrayList. ^java.util.Collection (vec xs))))]
      (proxy [java.net.CookieStore] []
        (add [uri ^HttpCookie c]
          (required "cookie" c)
          (let [from (server uri)]
            (swap! state (fn [entries] (cond-> (without entries c) (not= 0 (.getMaxAge c)) (conj {:cookie c :uri from}))))
            (when (and from (not= 0 (.getMaxAge c)))
              (swap! uris (fn [all] (if (some #(= from %) all) all (conj all from))))))
          nil)
        (get [^URI uri]
          (required "uri" uri)
          (expire!)
          (let [entries @state secure (.equalsIgnoreCase "https" (.getScheme uri)) host (.getHost uri) from (server uri)
                usable? (fn [^HttpCookie c] (or secure (not (.getSecure c))))
                of-domain (filter #(let [^HttpCookie c (:cookie %)] (domain-matches? (.getDomain c) host (pos? (long (.getVersion c))))) entries)
                domains (HashMap.)]
            (doseq [{:keys [^HttpCookie cookie]} of-domain] (.put domains (.getDomain cookie) (conj (.getOrDefault domains (.getDomain cookie) []) cookie)))
            (listed (filter usable? (distinct (concat (mapcat val domains) (map :cookie (filter #(and from (= from (:uri %))) entries))))))))
        (getCookies [] (expire!) (listed (map :cookie @state)))
        (getURIs [] (expire!) (ArrayList. ^java.util.Collection (vec @uris)))
        (remove [uri c]
          (required "cookie" c)
          (let [[old new] (swap-vals! state without c)] (not= (count old) (count new))))
        (removeAll []
          (let [[old _] (reset-vals! state [])] (reset! uris []) (boolean (seq old))))))))

;; -- policies and the manager ----------------------------------------------------------

(defclass! "java.net.CookiePolicy" ["java.lang.Object"])
(defn- policy [accept?]
  (proxy [CookiePolicy] [] (shouldAccept [uri c] (boolean (accept? uri c)))))
(def ^:private original-server
  (policy (fn [^URI uri ^HttpCookie c] (and uri c (domain-matches? (.getDomain c) (.getHost uri) true)))))
(defstatics! "java.net.CookiePolicy"
  {"ACCEPT_ALL" (policy (constantly true))
   "ACCEPT_NONE" (policy (constantly false))
   "ACCEPT_ORIGINAL_SERVER" original-server})

(defclass! "java.net.CookieHandler" ["java.lang.Object"] (fn [] (proxy [Object] [])))
(def ^:private default (atom nil))
(defstatics! "java.net.CookieHandler"
  {"getDefault" (fn [] @default)
   "setDefault" (fn [handler] (reset! default handler) nil)})

(defn- port-of [^URI uri]
  (cond (not= -1 (.getPort uri)) (.getPort uri) (= "https" (.getScheme uri)) 443 :else 80))
(defn- in-ports? [ports port]
  (boolean (some #(= (str port) (str/trim %)) (str/split ports #","))))

(defn- accept! [^CookieStore store ^CookiePolicy policy ^URI uri ^HttpCookie c]
  (when-not (.getPath c)
    (let [path (or (.getPath uri) "") at (.lastIndexOf ^String path "/")]
      (.setPath c (cond (str/ends-with? path "/") path (pos? at) (subs path 0 (inc at)) :else "/"))))
  (when-not (.getDomain c)
    (.setDomain c (when-let [host (.getHost uri)] (if (str/includes? host ".") host (str host ".local")))))
  (let [ports (.getPortlist c) port (port-of uri)]
    (when (= "" ports) (.setPortlist c (str port)))
    (when (and (or (str/blank? ports) (in-ports? ports port))
               (try (.shouldAccept policy uri c) (catch Exception _ false)))
      (.add store uri c))))

(defn- sendable? [^URI uri ^HttpCookie c]
  (let [path (if (str/blank? (.getPath uri)) "/" (.getPath uri)) ports (.getPortlist c)
        scheme (lower (.getScheme uri))]
    (and (.getPath c) (str/starts-with? path (.getPath c))
         (or (= scheme "https") (not (.getSecure c)))
         (or (not (.isHttpOnly c)) (contains? #{"http" "https"} scheme))
         (or (str/blank? ports) (in-ports? ports (port-of uri))))))

(defclass! "java.net.CookieManager" ["java.net.CookieHandler"]
  (fn ([] (java.net.CookieManager. nil nil))
      ([store policy]
       (let [store (or store (java.net.InMemoryCookieStore.)) chosen (atom (or policy original-server))
             check (fn [& xs] (when (some nil? xs) (illegal "Argument is null")))]
         (proxy [java.net.CookieHandler] []
           (getCookieStore [] store)
           (setCookiePolicy [p] (when p (reset! chosen p)) nil)
           (get [uri headers]
             (check uri headers)
             (let [found (sort-by (fn [^HttpCookie c] [(- (count (.getPath c))) (or (:created (.spoolState c)) 0)])
                                  (filter #(sendable? uri %) (.get ^CookieStore store uri)))]
               {"Cookie" (vec (concat (when (some-> ^HttpCookie (first found) .getVersion long pos?) ["$Version=\"1\""]) (map str found)))}))
           (put [uri headers]
             (check uri headers)
             (doseq [[^String k values] headers :when (and k (#{"set-cookie" "set-cookie2"} (lower k))) value values
                     c (try (vec (parse value))
                            (catch IllegalArgumentException _
                              (.log (Logger/getLogger "java.net.CookieManager") Level/SEVERE (str "Invalid cookie for " uri ": " value))
                              nil))]
               (accept! store @chosen uri c))
             nil))))))
