(ns spool.java.certificates
  "X.509 certificates: X500Principal, X509Certificate and CertificateFactory. A
  certificate is here the bytes of its DER, and what is read from them."
  (:require [clojure.string :as str]
            [spool.der :as der]
            [spool.java :refer [defclass! defstatics!]]
            [spool.java.keys :as keys]
            [spool.java.security])
  (:import (java.io ByteArrayInputStream ByteArrayOutputStream IOException InputStream)
           (java.security.cert Certificate CertificateException)
           (java.util Arrays Base64 Date)))

(doseq [[name & bases] [["java.security.Principal" "java.lang.Object"]
                        ["java.security.cert.CertificateEncodingException" "java.security.cert.CertificateException"]
                        ["java.security.cert.CertificateParsingException" "java.security.cert.CertificateException"]
                        ["java.security.cert.CertificateExpiredException" "java.security.cert.CertificateException"]
                        ["java.security.cert.CertificateNotYetValidException" "java.security.cert.CertificateException"]]]
  (defclass! name bases))

;; -- names ----------------------------------------------------------------------------------

;; Each keyword with its number, whether RFC 1779 has it, and whether RFC 2253 has it.
(def ^:private keywords
  [["CN" "2.5.4.3" true true] ["C" "2.5.4.6" true true] ["L" "2.5.4.7" true true] ["ST" "2.5.4.8" true true] ["O" "2.5.4.10" true true]
   ["OU" "2.5.4.11" true true] ["T" "2.5.4.12"] ["IP" "1.3.6.1.4.1.42.2.11.2.1"] ["STREET" "2.5.4.9" true true]
   ["DC" "0.9.2342.19200300.100.1.25" false true] ["DNQ" "2.5.4.46"] ["SURNAME" "2.5.4.4"] ["GIVENNAME" "2.5.4.42"] ["INITIALS" "2.5.4.43"]
   ["GENERATION" "2.5.4.44"] ["EMAILADDRESS" "1.2.840.113549.1.9.1"] ["UID" "0.9.2342.19200300.100.1.1" false true] ["SERIALNUMBER" "2.5.4.5"]])
(def ^:private oids (into {"S" "2.5.4.8" "DNQUALIFIER" "2.5.4.46" "EMAIL" "1.2.840.113549.1.9.1"} (map (fn [[k oid]] [k oid])) keywords))
(def ^:private names (into {} (map (fn [[k oid]] [oid k])) keywords))
(def ^:private names-1779 (into {} (keep (fn [[k oid old]] (when old [oid k]))) keywords))
(def ^:private names-2253 (into {} (keep (fn [[k oid _ new]] (when new [oid k]))) keywords))

(defn- hex [^bytes b] (apply str (map #(format "%02x" (bit-and 255 (long %))) b)))
(defn- printable? [c] (or (<= 97 (int c) 122) (<= 65 (int c) 90) (<= 48 (int c) 57) (str/index-of " '()+,-./:=?" (str c))))

(defn- quoted
  "The value of an attribute as toString shows it."
  [{:keys [all] :as value}]
  (if-let [s (der/text value)]
    (let [quoted? (and (> (count s) 1) (str/starts-with? s "\"") (str/ends-with? s "\""))
          space? #{\space \newline}]
      (if quoted? s
        (let [escaped (str/replace s #"[\"\\]" "\\\\$0")]
          (if (or (space? (first s)) (space? (last s)) (re-find #"[,+=\n<>#;\\\"]|[ \n]{2}" s)) (str "\"" escaped "\"") escaped))))
    (str "#" (hex all))))
(defn- escaped
  "The value of an attribute as RFC 2253 writes it."
  [oid {:keys [tag all] :as value}]
  (if (and (names-2253 oid) (#{12 19 20 22 27 28 30} tag))
    (let [s (str/replace (str/replace (der/text value) #"[,=+<>#;\"\\]" "\\\\$0") "\u0000" "\\00")
          lead (count (take-while #{\space \return} s)) trail (- (count s) (count (take-while #{\space \return} (reverse s))))]
      (apply str (map-indexed (fn [i c] (if (or (< i lead) (>= i trail)) (str "\\" c) c)) s)))
    (str "#" (hex all))))
(defn- canonical [oid {:keys [tag all] :as value}]
  (if (and (names-2253 oid) (#{12 19} tag))
    (let [s (str/replace (der/text value) #"^#|[,+<>;\"\\]" "\\\\$0")]
      (str/trim (str/replace s #"(\s)\s+" "$1")))
    (str "#" (hex all))))

(defn- attributes
  "The parts of a name in the order of its DER, each a list of pairs of the number and
  the value."
  [value]
  (mapv (fn [part] (mapv (fn [pair] (let [[oid value] (der/items pair)] [(der/oid-text oid) value])) (der/items part der/SET))) (der/items value)))
(defn- shown [parts between inside keyword value]
  (str/join between (map (fn [part] (str/join inside (map (fn [[oid v]] (str (keyword oid) "=" (value oid v))) part))) (rseq parts))))
(defn- readable [parts] (shown parts ", " " + " #(names % (str "OID." %)) (fn [_ v] (quoted v))))
(defn- canonical-name [parts]
  (let [text (str/join "," (map (fn [part] (str/join "+" (sort (map (fn [[oid v]] (str (names-2253 oid oid) "=" (canonical oid v))) part)))) (rseq parts)))]
    (java.text.Normalizer/normalize (str/lower-case (str/upper-case text)) java.text.Normalizer$Form/NFKD)))

(defn- bad-name [text] (throw (IllegalArgumentException. (str "improperly specified input name: " text))))
(defn- split-name
  "Pieces of a name between any of the characters of SEPARATORS that are not quoted,
  each with the separator before it."
  [text separators]
  (loop [[c & more] (seq text) piece [] before nil out [] in-quotes false]
    (cond
      (nil? c) (if in-quotes (bad-name text) (conj out [before (apply str piece)]))
      (= c \\) (if more (recur (next more) (conj piece c (first more)) before out in-quotes) (bad-name text))
      (= c \") (recur more (conj piece c) before out (not in-quotes))
      (and (not in-quotes) (contains? separators c)) (recur more [] c (conj out [before (apply str piece)]) in-quotes)
      :else (recur more (conj piece c) before out in-quotes))))
(defn- unhex ^bytes [s] (byte-array (map #(unchecked-byte (Integer/parseInt (apply str %) 16)) (partition 2 s))))
(defn- unescaped
  "What a value in a name stands for. Two digits after a backslash are a byte of UTF-8."
  [s]
  (let [out (ByteArrayOutputStream.) put! (fn [c] (let [b (.getBytes (str c) "UTF-8")] (.write out b 0 (alength b))))]
    (loop [[c & [d e :as more]] (seq s)]
      (cond (nil? c) nil
            (not= c \\) (do (put! c) (recur more))
            (and d e (<= 0 (Character/digit (char d) 16)) (<= 0 (Character/digit (char e) 16)))
            (do (.write out (Integer/parseInt (str d e) 16)) (recur (nnext more)))
            :else (do (put! d) (recur (next more)))))
    (String. (.toByteArray out) "UTF-8")))
(defn- encoded-value ^bytes [text oid raw]
  (let [raw (str/triml raw)
        trimmed (str/trimr raw)
        trimmed (if (and (str/ends-with? trimmed "\\") (< (count trimmed) (count raw))) (str trimmed " ") trimmed)]
    (if (str/starts-with? trimmed "#")
      (if (re-matches #"#([0-9A-Fa-f]{2})+" trimmed) (unhex (subs trimmed 1)) (bad-name text))
      (let [s (unescaped (if (and (> (count trimmed) 1) (str/starts-with? trimmed "\"")) (if (str/ends-with? trimmed "\"") (subs trimmed 1 (dec (count trimmed))) (bad-name text)) trimmed))]
        (cond (#{"1.2.840.113549.1.9.1" "0.9.2342.19200300.100.1.25"} oid) (der/item 22 (.getBytes ^String s "ISO-8859-1"))
              (every? printable? s) (der/item 19 (.getBytes ^String s "US-ASCII"))
              :else (der/utf8 s))))))
(defn- parsed-name ^bytes [text]
  (if (str/blank? text) (der/item der/SEQUENCE)
    (apply der/item der/SEQUENCE
      (for [[_ part] (reverse (split-name text #{\, \;}))]
        (apply der/item der/SET
          (for [[_ pair] (split-name part #{\+})]
            (let [at (or (str/index-of pair "=") (bad-name text))
                  k (str/upper-case (str/trim (subs pair 0 at))) k (if (str/starts-with? k "OID.") (subs k 4) k)
                  oid (or (oids k) (when (re-matches #"\d+(\.\d+)+" k) k) (bad-name text))]
              (der/item der/SEQUENCE (der/oid oid) (encoded-value text oid (subs pair (inc (long at))))))))))))

(definterface Name (getName []) (getName [format]) (getEncoded []))
(defclass! "javax.security.auth.x500.X500Principal" ["java.security.Principal" "java.io.Serializable"]
  (fn [source & _]
    (when (nil? source) (throw (NullPointerException. "provided null name")))
    (let [^bytes encoded (cond (string? source) (parsed-name source)
                               (instance? InputStream source) (.readAllBytes ^InputStream source)
                               :else (Arrays/copyOf ^bytes source (alength ^bytes source)))
          parts (try (attributes (der/value encoded)) (catch IOException e (throw (IllegalArgumentException. "improperly specified input stream" e))))
          same (delay (canonical-name parts))]
      (proxy [Name] []
        (getName ([] (shown parts "," "+" #(names-2253 % %) escaped))
                 ([format] (case (str/upper-case format)
                             "RFC2253" (shown parts "," "+" #(names-2253 % %) escaped)
                             "RFC1779" (shown parts ", " " + " #(names-1779 % (str "OID." %)) (fn [_ v] (quoted v)))
                             "CANONICAL" @same
                             (throw (IllegalArgumentException. "invalid format specified")))))
        (getEncoded [] (Arrays/copyOf encoded (alength encoded)))
        (toString [] (readable parts))
        (hashCode [] (.hashCode ^String @same))
        (equals [o] (and (instance? javax.security.auth.x500.X500Principal o) (= @same (.getName ^Name o "CANONICAL"))))))))
(defstatics! "javax.security.auth.x500.X500Principal" {"RFC2253" "RFC2253" "RFC1779" "RFC1779" "CANONICAL" "CANONICAL"})
(defn- principal [value] (javax.security.auth.x500.X500Principal. ^bytes (:all value)))

;; -- certificates ------------------------------------------------------------------------------

(def ^:private signatures
  {"1.2.840.113549.1.1.4" "MD5withRSA" "1.2.840.113549.1.1.5" "SHA1withRSA" "1.2.840.113549.1.1.14" "SHA224withRSA"
   "1.2.840.113549.1.1.11" "SHA256withRSA" "1.2.840.113549.1.1.12" "SHA384withRSA" "1.2.840.113549.1.1.13" "SHA512withRSA"
   "1.2.840.113549.1.1.10" "RSASSA-PSS" "1.2.840.10045.4.1" "SHA1withECDSA" "1.2.840.10045.4.3.1" "SHA224withECDSA"
   "1.2.840.10045.4.3.2" "SHA256withECDSA" "1.2.840.10045.4.3.3" "SHA384withECDSA" "1.2.840.10045.4.3.4" "SHA512withECDSA"
   "1.3.101.112" "Ed25519" "1.3.101.113" "Ed448"})
(def digests
  {"1.2.840.113549.2.5" "MD5" "1.3.14.3.2.26" "SHA-1" "2.16.840.1.101.3.4.2.4" "SHA-224" "2.16.840.1.101.3.4.2.1" "SHA-256"
   "2.16.840.1.101.3.4.2.2" "SHA-384" "2.16.840.1.101.3.4.2.3" "SHA-512"})

(defn- pss-parameters [parameters]
  (let [found (into {} (map (juxt :tag :data)) (der/items parameters))
        digest (fn [value] (let [oid (der/oid-text (first (der/items value)))] (or (digests oid) (throw (java.security.SignatureException. (str "Unsupported digest: " oid))))))
        hash (if-let [d (found 0xA0)] (digest (der/value d)) "SHA-1")
        mask (if-let [d (found 0xA1)] (digest (second (der/items (der/value d)))) "SHA-1")
        salt (if-let [d (found 0xA2)] (int (der/number (der/value d))) (int 20))]
    (java.security.spec.PSSParameterSpec. hash "MGF1" (java.security.spec.MGF1ParameterSpec. mask) salt 1)))

(defn- address-text [^bytes b]
  (if (= 4 (alength b)) (str/join "." (map #(bit-and 255 (long %)) b))
    (str/join ":" (map (fn [[a b]] (Integer/toHexString (+ (* 256 (bit-and 255 (long a))) (bit-and 255 (long b))))) (partition 2 b)))))
(defn- alternative
  "A GeneralName as Java gives it: its type and its value."
  [{:keys [tag data all]}]
  (let [type (bit-and 31 (long tag))]
    (java.util.Collections/unmodifiableList
      (java.util.ArrayList. ^java.util.Collection
        [(int type) (case type
                      (1 2 6) (String. ^bytes data "ISO-8859-1")
                      4 (.getName ^Name (principal (der/value data)))
                      7 (address-text data)
                      8 (der/oid-text {:tag der/OID :data data})
                      all)]))))
(defn- alternatives [^bytes encoded]
  (when encoded (java.util.Collections/unmodifiableCollection (java.util.ArrayList. ^java.util.Collection (mapv alternative (der/items (der/value encoded)))))))

(definterface Facts
  (getEncoded []) (getType []) (getVersion []) (getSerialNumber []) (getIssuerDN []) (getSubjectDN []) (getIssuerX500Principal []) (getSubjectX500Principal [])
  (getNotBefore []) (getNotAfter []) (checkValidity []) (checkValidity [date]) (getSigAlgName []) (getSigAlgOID []) (getSigAlgParams []) (getSignature [])
  (getTBSCertificate []) (getPublicKey []) (getSubjectAlternativeNames []) (getIssuerAlternativeNames []) (getBasicConstraints []) (getKeyUsage [])
  (getExtendedKeyUsage []) (getCriticalExtensionOIDs []) (getNonCriticalExtensionOIDs []) (hasUnsupportedCriticalExtension []) (getExtensionValue [oid])
  (verify [key]) (verify [key provider]) (getIssuerUniqueID []) (getSubjectUniqueID []))

(def ^:private known-extensions #{"2.5.29.14" "2.5.29.15" "2.5.29.17" "2.5.29.18" "2.5.29.19" "2.5.29.30" "2.5.29.31" "2.5.29.32" "2.5.29.33" "2.5.29.35" "2.5.29.36" "2.5.29.37" "2.5.29.46" "2.5.29.54"})
(defn- flags [value] (let [^bytes b (der/inside value der/BITS) unused (aget b 0)]
                       (boolean-array (for [i (range (- (* 8 (dec (alength b))) unused))] (bit-test (aget b (inc (quot (long i) 8))) (- 7 (rem (long i) 8)))))))

(defn- facts
  "What the bytes of a certificate say."
  [^bytes encoded]
  (let [[body algorithm signature] (der/items (der/value encoded))
        fields (der/items body)
        [version fields] (if (= 0xA0 (:tag (first fields))) [(inc (int (der/number (der/value (:data (first fields)))))) (rest fields)] [1 fields])
        [serial _ issuer dates subject key & more] fields
        [from to] (map der/date (der/items dates))
        [oid parameters] (der/items algorithm)]
    {:body body :version version :serial (der/number serial) :issuer issuer :subject subject :from from :to to :key key
     :algorithm (der/oid-text oid) :parameters parameters :signature (der/bit-string signature)
     :unique (into {} (keep (fn [{:keys [tag] :as v}] (when (#{0x81 0x82} tag) [tag (flags (assoc v :tag der/BITS))]))) more)
     :extensions (into {} (for [e (some #(when (= 0xA3 (:tag %)) (der/items (der/value (:data %)))) more)]
                            (let [[oid & more] (der/items e) critical (and (= der/BOOLEAN (:tag (first more))) (not (zero? (aget ^bytes (:data (first more)) 0))))]
                              [(der/oid-text oid) {:critical critical :value (last more)}])))}))

(defn- check-signature [{:keys [body algorithm parameters signature]} key]
  (let [name (or (signatures algorithm) (throw (java.security.NoSuchAlgorithmException. algorithm)))
        s (java.security.Signature/getInstance name)]
    (when (= name "RSASSA-PSS") (.setParameter s (pss-parameters parameters)))
    (.initVerify s ^java.security.PublicKey key)
    (.update s ^bytes (:all body))
    (when-not (.verify s signature) (throw (java.security.SignatureException. "Signature does not match.")))))

(def ^:private certificate-class (spool.host/declare-class! "java.security.cert.X509Certificate" ["java.security.cert.Certificate" "java.security.cert.X509Extension"]))
(defn- parsing [f] (try (f) (catch IOException e (throw (java.security.cert.CertificateParsingException. (str e) e)))))
(defn certificate
  "The X509Certificate in bytes of DER. Throws IOException."
  [^bytes encoded]
  (let [encoded (Arrays/copyOf encoded (alength encoded))
        {:keys [body version serial issuer subject from to key algorithm parameters signature extensions unique] :as all}
        (try (facts encoded) (catch IOException e (throw e)) (catch Exception e (throw (IOException. (str "Invalid certificate: " (ex-message e)) e))))
        issuer (principal issuer) subject (principal subject)
        key (delay (keys/public-key (:all key)))
        extension (fn [oid] (some-> (extensions oid) :value (der/inside der/OCTETS)))
        among (fn [critical] (when (seq extensions) (java.util.HashSet. ^java.util.Collection (keep (fn [[k v]] (when (= critical (boolean (:critical v))) k)) extensions))))
        check-date! (fn [^Date now]
                      (when (.before now from) (throw (java.security.cert.CertificateNotYetValidException. (str "NotBefore: " (.toString ^Date from)))))
                      (when (.after now to) (throw (java.security.cert.CertificateExpiredException. (str "NotAfter: " (.toString ^Date to))))))]
    (spool.host/classify-proxy! certificate-class
      (proxy [Facts java.io.Serializable] []
        (getEncoded [] (Arrays/copyOf encoded (alength encoded)))
        (getType [] "X.509")
        (getVersion [] version)
        (getSerialNumber [] serial)
        (getIssuerDN [] issuer) (getSubjectDN [] subject) (getIssuerX500Principal [] issuer) (getSubjectX500Principal [] subject)
        (getNotBefore [] (Date. (.getTime ^Date from))) (getNotAfter [] (Date. (.getTime ^Date to)))
        (checkValidity ([] (check-date! (Date.))) ([date] (check-date! date)))
        (getSigAlgName [] (signatures algorithm algorithm))
        (getSigAlgOID [] algorithm)
        (getSigAlgParams [] (when (and parameters (not= der/NULL (:tag parameters))) (aclone ^bytes (:all parameters))))
        (getSignature [] (aclone ^bytes signature))
        (getTBSCertificate [] (aclone ^bytes (:all body)))
        (getPublicKey [] @key)
        (getSubjectAlternativeNames [] (parsing #(alternatives (extension "2.5.29.17"))))
        (getIssuerAlternativeNames [] (parsing #(alternatives (extension "2.5.29.18"))))
        (getBasicConstraints []
          (int (if-let [b (extension "2.5.29.19")]
                 (let [[ca length] (der/items (der/value b))]
                   (cond (not (and ca (= der/BOOLEAN (:tag ca)) (not (zero? (aget ^bytes (:data ca) 0))))) -1
                         length (der/number length)
                         :else Integer/MAX_VALUE))
                 -1)))
        (getKeyUsage []
          (when-let [b (extension "2.5.29.15")]
            (let [given (flags (der/value b))] (boolean-array (max 9 (count given)) given))))
        (getExtendedKeyUsage []
          (when-let [b (extension "2.5.29.37")]
            (java.util.Collections/unmodifiableList (java.util.ArrayList. ^java.util.Collection (mapv der/oid-text (der/items (der/value b)))))))
        (getCriticalExtensionOIDs [] (among true))
        (getNonCriticalExtensionOIDs [] (among false))
        (hasUnsupportedCriticalExtension [] (boolean (some (fn [[k v]] (and (:critical v) (not (known-extensions k)))) extensions)))
        (getExtensionValue [oid] (some-> (extensions oid) :value :all aclone))
        (getIssuerUniqueID [] (unique 0x81))
        (getSubjectUniqueID [] (unique 0x82))
        (verify ([key] (check-signature all key)) ([key _] (check-signature all key)))
        (equals [o] (or (identical? this o) (and (instance? Certificate o) (Arrays/equals encoded ^bytes (.getEncoded ^Certificate o)))))
        (hashCode [] (Arrays/hashCode encoded))
        (toString []
          (str "[\n  Version: V" version "\n  Subject: " subject "\n  Signature Algorithm: " (signatures algorithm algorithm) ", OID = " algorithm
               "\n  Key:  " (.getAlgorithm ^java.security.PublicKey @key) "\n  Validity: [From: " (.toString ^Date from) ",\n               To: " (.toString ^Date to)
               "]\n  Issuer: " issuer "\n  SerialNumber: [" (.toString (biginteger serial) 16) "]\n]"))))))

;; -- reading ------------------------------------------------------------------------------------------

(defn- next-block
  "The DER or the PEM that comes next in a stream, as {:kind :data}, or nil at the end."
  [^InputStream in]
  (let [first (loop [] (let [b (.read in)] (if (#{9 10 13 32} b) (recur) b)))]
    (cond
      (neg? first) nil
      (= first 0x30)
      (let [out (ByteArrayOutputStream.) next! (fn [] (let [b (.read in)] (when (neg? b) (throw (IOException. "Incomplete BER/DER data"))) (.write out b) b))
            _ (.write out first)
            n (long (next!)) extra (- n 128)]
        (cond
          (= n 128) (do (.write out (.readAllBytes in)) {:kind "" :data (.toByteArray out)})
          (> extra 4) (throw (IOException. "Invalid BER/DER data (too huge?)"))
          :else
          (let [n (if (neg? extra) n (reduce (fn [n _] (+ (* 256 (long n)) (long (next!)))) 0 (range extra))) data (.readNBytes in (int n))]
            (when (< (alength data) (long n)) (throw (IOException. "Incomplete BER/DER data")))
            (.write out data 0 (alength data))
            {:kind "" :data (.toByteArray out)})))
      :else
      (let [line! (fn [start] (let [text (StringBuilder. ^String start)]
                                (loop [some? (seq start)] (let [b (.read in)] (cond (neg? b) (when (or some? (pos? (.length text))) (str text)) (#{10 13} b) (str text) :else (do (.append text (char b)) (recur true)))))))
            begin (loop [line (line! (str (char first)))]
                    (cond (nil? line) nil
                          (re-find #"^\s*-----BEGIN .*-----\s*$" line) (second (re-find #"-----BEGIN (.*)-----" line))
                          :else (recur (line! ""))))]
        (when begin
          (loop [body (StringBuilder.)]
            (let [line (line! "")]
              (cond (nil? line) (throw (IOException. "Incomplete data"))
                    (str/includes? line "-----END ")
                    (let [end (second (re-find #"-----END (.*)-----" line))]
                      (when-not (= end begin) (throw (IOException. (str "Illegal header: -----BEGIN " begin "----- and footer: -----END " end "-----"))))
                      {:kind begin :data (try (.decode (Base64/getMimeDecoder) (str body)) (catch IllegalArgumentException e (throw (IOException. (ex-message e) e))))})
                    :else (recur (.append body line))))))))))

(defn- signed-data
  "The certificates in the DER of PKCS#7, or nil if it is something else."
  [^bytes data]
  (let [[oid content] (try (der/items (der/value data)) (catch IOException _ nil))]
    (when (and content (= der/OID (:tag oid)) (= "1.2.840.113549.1.7.2" (der/oid-text oid)))
      (for [value (der/items (der/value (:data content))) :when (= 0xA0 (:tag value)) c (der/parsed (:data value))] (certificate (:all c))))))
(defn- failed [^Throwable e] (throw (CertificateException. (str "Could not parse certificate: " e) e)))
(definterface Reader (getType []) (generateCertificate [in]) (generateCertificates [in]) (generateCRL [in]) (generateCRLs [in]) (generateCertPath [x]) (generateCertPath [x encoding]))
(def ^:private factory-class (spool.host/declare-class! "java.security.cert.CertificateFactory" ["java.lang.Object"]))
(defn- absent [what] (throw (UnsupportedOperationException. (str "CertificateFactory." what " is not supported"))))
(defn certificates
  "The certificates in a stream of PEM or DER."
  [in]
  (loop [out []]
    (if-let [{:keys [data]} (next-block in)] (recur (if-let [more (signed-data data)] (into out more) (conj out (certificate data)))) out)))
(defstatics! "java.security.cert.CertificateFactory"
  {"getInstance"
   (fn [type & _]
     (when-not (#{"X.509" "X509"} (some-> type str/upper-case)) (throw (CertificateException. (str type " not found"))))
     (spool.host/classify-proxy! factory-class
       (proxy [Reader] []
         (getType [] type)
         (generateCertificate [in]
           (when (nil? in) (throw (CertificateException. "Missing input stream")))
           (try (certificate (:data (or (next-block in) (throw (IOException. "Empty input"))))) (catch IOException e (failed e))))
         (generateCertificates [in]
           (when (nil? in) (throw (CertificateException. "Missing input stream")))
           (try (java.util.ArrayList. ^java.util.Collection (certificates in)) (catch IOException e (throw (CertificateException. e)))))
         (generateCRL [_] (absent "generateCRL")) (generateCRLs [_] (absent "generateCRLs"))
         (generateCertPath ([_] (absent "generateCertPath")) ([_ _] (absent "generateCertPath"))))))})
