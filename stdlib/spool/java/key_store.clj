(ns spool.java.key-store
  "KeyStore, which reads and writes the files of the types PKCS12 and JKS. Its
  entries are maps in an atom; a private key stays encrypted in them, as in Java."
  (:require [clojure.string :as str]
            [spool.der :as der]
            [spool.java :refer [defclass! defstatics!]]
            [spool.java.certificates :as certificates]
            [spool.java.crypto]
            [spool.java.keys :as keys])
  (:import (java.io ByteArrayInputStream ByteArrayOutputStream DataInputStream DataOutputStream IOException InputStream OutputStream)
           (java.security KeyStoreException MessageDigest UnrecoverableKeyException)
           (java.security.cert Certificate)
           (java.util Arrays Date)
           (javax.crypto Cipher SecretKeyFactory)
           (javax.crypto.spec IvParameterSpec PBEKeySpec SecretKeySpec)))

(defn- random-bytes ^bytes [n] (let [b (byte-array n)] (.nextBytes (java.security.SecureRandom.) b) b))
(defn- oid-is [value text] (= text (der/oid-text value)))
(defn- unsupported [what] (throw (java.security.NoSuchAlgorithmException. (str what " is not supported"))))

;; -- encryption with passwords ---------------------------------------------------------------------

(defn- wide
  "A password as PKCS#12 wants it: UTF-16 with a zero at the end."
  ^bytes [^chars password]
  (.getBytes (str (String. password) "\u0000") "UTF-16BE"))
(defn- stretched
  "The key of PKCS#12 (RFC 7292, B.2) for a purpose: 1 for a key, 2 for an IV and 3
  for a MAC."
  ^bytes [algorithm ^bytes password ^bytes salt iterations purpose size]
  (let [digest (MessageDigest/getInstance algorithm) u (.getDigestLength digest) v (if (> u 32) 128 64)
        fill (fn ^bytes [^bytes b] (let [n (* v (quot (+ (alength b) (dec v)) v)) out (byte-array n)] (dotimes [i n] (aset out i (aget b (rem i (alength b))))) out))
        block (der/joined [(fill salt) (fill password)])
        out (ByteArrayOutputStream.)]
    (loop []
      (.update digest (byte-array v (unchecked-byte purpose)))
      (let [a (loop [a (.digest digest block) i 1] (if (< i (long iterations)) (recur (.digest digest a) (inc i)) a))]
        (.write out ^bytes a 0 (alength ^bytes a))
        (if (>= (.size out) (long size)) (Arrays/copyOf (.toByteArray out) (int size))
          (let [b (byte-array v)]
            (dotimes [i v] (aset b i (aget ^bytes a (rem i u))))
            (doseq [at (range 0 (alength block) v)]
              (loop [j (dec v) carry 1]
                (when-not (neg? j)
                  (let [k (+ (long at) j) sum (+ carry (bit-and 255 (aget block k)) (bit-and 255 (aget b j)))]
                    (aset block k (unchecked-byte sum))
                    (recur (dec j) (bit-shift-right sum 8))))))
            (recur)))))))

(def ^:private pi-table
  (byte-array (map unchecked-byte
    [217 120 249 196 25 221 181 237 40 233 253 121 74 160 216 157 198 126 55 131 43 118 83 142 98 76 100 136 68 139 251 162
     23 154 89 245 135 179 79 19 97 69 109 141 9 129 125 50 189 143 64 235 134 183 123 11 240 149 33 34 92 107 78 130
     84 214 101 147 206 96 178 28 115 86 192 20 167 140 241 220 18 117 202 31 59 190 228 209 66 61 212 48 163 60 182 38
     111 191 14 218 70 105 7 87 39 242 29 155 188 148 67 3 248 17 199 246 144 239 62 231 6 195 213 47 200 102 30 215
     8 232 234 222 128 82 238 247 132 170 114 172 53 77 106 42 150 26 210 113 90 21 73 116 75 159 208 94 4 24 164 236
     194 224 65 110 15 81 203 204 36 145 175 80 161 244 112 57 153 124 58 133 35 184 180 122 252 2 54 91 37 85 151 49
     45 93 250 152 227 138 146 174 5 223 41 16 103 108 186 201 211 0 230 207 225 158 168 44 99 22 1 63 88 226 137 169
     13 56 52 27 171 51 255 176 187 72 12 95 185 177 205 46 197 243 219 71 229 165 156 119 10 166 32 104 254 127 193 173])))
(defn- rc2-words
  "The key of RC2 (RFC 2268) as 64 numbers, for a key all of whose bits count."
  ^longs [^bytes key]
  (let [n (alength key) l (long-array 128) at (fn [i] (bit-and 255 (aget ^bytes pi-table (bit-and 255 (long i)))))]
    (dotimes [i n] (aset l i (bit-and 255 (aget key i))))
    (doseq [i (range n 128)] (aset l (long i) (long (at (+ (aget l (dec (long i))) (aget l (- (long i) n)))))))
    (aset l (- 128 n) (long (at (aget l (- 128 n)))))
    (doseq [i (range (- 127 n) -1 -1)] (aset l (long i) (long (at (bit-xor (aget l (inc (long i))) (aget l (+ (long i) n)))))))
    (let [k (long-array 64)] (dotimes [i 64] (aset k i (+ (aget l (* 2 i)) (* 256 (aget l (inc (* 2 i))))))) k)))
(defn- rc2-decrypted
  "What RC2 in the mode CBC made DATA of, without its padding."
  ^bytes [^bytes key ^bytes iv ^bytes data]
  (let [k (rc2-words key) r (long-array 4) out (byte-array (alength data)) shifts [1 2 3 5]
        at (fn [i] (aget r (bit-and 3 (long i))))
        unmix (fn [j] (doseq [i [3 2 1 0]]
                        (let [i (long i) s (long (shifts i)) x (aget r i) x (bit-and 0xffff (bit-or (bit-shift-right x s) (bit-shift-left x (- 16 s))))]
                          (aset r i (bit-and 0xffff (- x (aget k (+ (* 4 (long j)) i)) (bit-and (long (at (- i 1))) (long (at (- i 2)))) (bit-and (bit-xor 0xffff (long (at (- i 1)))) (long (at (- i 3))))))))))
        unmash (fn [] (doseq [i [3 2 1 0]] (let [i (long i)] (aset r i (bit-and 0xffff (- (aget r i) (aget k (bit-and 63 (long (at (- i 1)))))))))))
        bad (fn [] (throw (javax.crypto.BadPaddingException. "Given final block not properly padded. Such issues can arise if a bad key is used during decryption.")))]
    (when-not (and (pos? (alength data)) (zero? (rem (alength data) 8))) (throw (javax.crypto.IllegalBlockSizeException. "Input length must be multiple of 8 when decrypting with padded cipher")))
    (doseq [from (range 0 (alength data) 8)]
      (let [from (long from)]
        (dotimes [i 4] (aset r i (+ (bit-and 255 (aget data (+ from (* 2 i)))) (* 256 (bit-and 255 (aget data (+ from (* 2 i) 1)))))))
        (doseq [j (range 15 -1 -1)] (unmix j) (when (#{11 5} j) (unmash)))
        (dotimes [i 8]
          (let [b (bit-and 255 (bit-shift-right (aget r (quot i 2)) (* 8 (rem i 2)))) before (if (zero? from) (aget iv i) (aget data (+ from i -8)))]
            (aset out (+ from i) (unchecked-byte (bit-xor b before)))))))
    (let [n (alength out) pad (aget out (dec n))]
      (when-not (and (<= 1 pad 8) (every? #(= pad (aget out (- n (long %)))) (range 1 (inc pad)))) (bad))
      (Arrays/copyOf out (- n pad)))))

(def ^:private PBES2 "1.2.840.113549.1.5.13") (def ^:private PBKDF2 "1.2.840.113549.1.5.12")
(def ^:private DATA "1.2.840.113549.1.7.1") (def ^:private ENCRYPTED-DATA "1.2.840.113549.1.7.6")
(def ^:private hmacs {"1.2.840.113549.2.7" "SHA1" "1.2.840.113549.2.8" "SHA224" "1.2.840.113549.2.9" "SHA256" "1.2.840.113549.2.10" "SHA384" "1.2.840.113549.2.11" "SHA512"})
(def ^:private ciphers {"2.16.840.1.101.3.4.1.2" ["AES" 128] "2.16.840.1.101.3.4.1.22" ["AES" 192] "2.16.840.1.101.3.4.1.42" ["AES" 256] "1.2.840.113549.3.7" ["DESede" 192]})
(def ^:private old-ciphers {"1.2.840.113549.1.12.1.3" [:des3 24] "1.2.840.113549.1.12.1.4" [:des3 16] "1.2.840.113549.1.12.1.5" [:rc2 16] "1.2.840.113549.1.12.1.6" [:rc2 5]})
(defn- in-cbc [mode name ^bytes key ^bytes iv ^bytes data]
  (.doFinal (doto (Cipher/getInstance (str name "/CBC/PKCS5Padding")) (.init (int mode) (SecretKeySpec. key name) (IvParameterSpec. iv))) data))
(defn- pbkdf2 ^bytes [hmac password salt iterations bits]
  (.getEncoded (.generateSecret (SecretKeyFactory/getInstance (str "PBKDF2WithHmac" hmac)) (PBEKeySpec. password salt (int iterations) (int bits)))))
(defn- decrypted
  "What was encrypted with a password. ALGORITHM is its AlgorithmIdentifier."
  ^bytes [algorithm ^bytes data ^chars password]
  (let [[oid parameters] (der/items algorithm) oid (der/oid-text oid)]
    (if (= oid PBES2)
      (let [[derive cipher] (der/items parameters) [kind settings] (der/items derive) [cipher iv] (der/items cipher)
            _ (when-not (oid-is kind PBKDF2) (unsupported (str "The key derivation " (der/oid-text kind))))
            [salt iterations & more] (der/items settings) prf (some #(when (= der/SEQUENCE (:tag %)) (der/oid-text (first (der/items %)))) more)
            hmac (if prf (or (hmacs prf) (unsupported (str "The function " prf))) "SHA1")
            [name bits] (or (ciphers (der/oid-text cipher)) (unsupported (str "The cipher " (der/oid-text cipher))))]
        (in-cbc Cipher/DECRYPT_MODE name (pbkdf2 hmac password (der/octets salt) (der/number iterations) bits) (der/octets iv) data))
      (let [[kind size] (or (old-ciphers oid) (unsupported (str "The encryption " oid)))
            [salt iterations] (der/items parameters) salt (der/octets salt) iterations (der/number iterations)
            open (fn [password]
                   (let [key (stretched "SHA-1" password salt iterations 1 size) iv (stretched "SHA-1" password salt iterations 2 8)]
                     (if (= kind :rc2) (rc2-decrypted key iv data)
                       (in-cbc Cipher/DECRYPT_MODE "DESede" (if (= size 16) (der/joined [key (Arrays/copyOf key 8)]) key) iv data))))]
        (open (wide password))))))
(defn- encrypted
  "DATA encrypted as Java does by default, as its AlgorithmIdentifier and the bytes."
  [^bytes data ^chars password]
  (let [salt (random-bytes 20) iv (random-bytes 16)]
    [(der/item der/SEQUENCE (der/oid PBES2)
       (der/item der/SEQUENCE
         (der/item der/SEQUENCE (der/oid PBKDF2)
           (der/item der/SEQUENCE (der/item der/OCTETS salt) (der/integer 10000) (der/integer 32) (der/item der/SEQUENCE (der/oid "1.2.840.113549.2.9") (der/item der/NULL))))
         (der/item der/SEQUENCE (der/oid "2.16.840.1.101.3.4.1.42") (der/item der/OCTETS iv))))
     (in-cbc Cipher/ENCRYPT_MODE "AES" (pbkdf2 "SHA256" password salt 10000 256) iv data)]))

;; Sun's own protection of the keys in the type JKS.
(def ^:private SUN "1.3.6.1.4.1.42.2.17.1.1")
(defn- sha1 ^bytes [& parts] (let [d (MessageDigest/getInstance "SHA-1")] (doseq [^bytes b parts] (.update d b)) (.digest d)))
(defn- sun-mask ^bytes [^bytes password ^bytes salt ^bytes data]
  (let [out (byte-array (alength data))]
    (loop [at 0 block salt]
      (if (>= at (alength data)) out
        (let [^bytes block (sha1 password block)]
          (dotimes [i (min 20 (- (alength data) at))] (aset out (+ at i) (unchecked-byte (bit-xor (aget data (+ at i)) (aget block i)))))
          (recur (+ at 20) block))))))
(defn- narrow ^bytes [^chars password] (.getBytes (String. password) "UTF-16BE"))
(defn- sun-open [^bytes data ^chars password]
  (let [password (narrow password) n (alength data) plain (sun-mask password (Arrays/copyOf data 20) (Arrays/copyOfRange data 20 (- n 20)))]
    (if (Arrays/equals (sha1 password plain) (Arrays/copyOfRange data (- n 20) n)) plain (throw (UnrecoverableKeyException. "Cannot recover key")))))
(defn- sun-close [^bytes plain ^chars password]
  (let [password (narrow password) salt (random-bytes 20)] (der/joined [salt (sun-mask password salt plain) (sha1 password plain)])))

(defn- lock-key
  "The EncryptedPrivateKeyInfo of a key."
  [kind ^java.security.Key key ^chars password]
  (let [plain (or (.getEncoded key) (throw (KeyStoreException. "The key has no encoded form")))]
    (if (= kind :jks)
      (der/item der/SEQUENCE (der/item der/SEQUENCE (der/oid SUN) (der/item der/NULL)) (der/item der/OCTETS (sun-close plain password)))
      (let [[algorithm data] (encrypted plain password)] (der/item der/SEQUENCE algorithm (der/item der/OCTETS data))))))
(defn- unlock-key [^bytes locked ^chars password]
  (when (nil? password) (throw (UnrecoverableKeyException. "Password must not be null")))
  (let [[algorithm data] (der/items (der/value locked))]
    (if (oid-is (first (der/items algorithm)) SUN)
      (keys/private-key (sun-open (der/octets data) password))
      (try (keys/private-key (decrypted algorithm (der/octets data) password))
           (catch java.security.NoSuchAlgorithmException e (throw e))
           (catch Exception e (throw (UnrecoverableKeyException. (str "Get Key failed: " (ex-message e)))))))))

;; -- PKCS#12 --------------------------------------------------------------------------------------------

(def ^:private NAME "1.2.840.113549.1.9.20") (def ^:private KEY-ID "1.2.840.113549.1.9.21") (def ^:private TRUSTED "2.16.840.1.113894.746875.1.1")
(def ^:private BAG "1.2.840.113549.1.12.10.1.") (def ^:private X509 "1.2.840.113549.1.9.22.1")
(defn- content [value] (let [[oid value] (der/items value)] [(der/oid-text oid) (some-> value :data der/value)]))
(defn- bags
  "The bags in the DER of SafeContents, each {:kind :value} and its attributes."
  [^bytes data]
  (mapcat (fn [bag]
            (let [[oid value attributes] (der/items bag) kind (der/oid-text oid) value (der/value (:data value))]
              (if (= kind (str BAG 6)) (bags (:all value))
                [(into {:kind kind :value value}
                       (for [a (when attributes (der/items attributes der/SET))]
                         (let [[oid values] (der/items a)] [(der/oid-text oid) (first (der/items values der/SET))])))])))
          (der/items (der/value data))))
(defn- wrong-password [] (throw (IOException. "keystore password was incorrect" (UnrecoverableKeyException. "failed to decrypt safe contents entry"))))

(defn- chain-of
  "A certificate with the ones that issued it, among CERTIFICATES."
  [certificates c]
  (loop [chain [c]]
    (let [^java.security.cert.X509Certificate c (peek chain)
          issuer (when-not (= (.getSubjectX500Principal c) (.getIssuerX500Principal c))
                   (some #(when (= (.getSubjectX500Principal ^java.security.cert.X509Certificate %) (.getIssuerX500Principal c)) %) certificates))]
      (if (and issuer (not (some #(= issuer %) chain))) (recur (conj chain issuer)) chain))))

(defn- read-pkcs12 [^bytes data ^chars password]
  (let [[version safe mac] (der/items (der/value data)) [kind authenticated] (content safe)]
    (when-not (= 3 (der/number version)) (throw (IOException. "PKCS12 keystore not in version 3 format")))
    (when-not (= kind DATA) (throw (IOException. "public key protected PKCS12 not supported")))
    (let [authenticated (der/octets authenticated)]
      (when (and mac password)
        (let [[info salt iterations] (der/items mac) [algorithm expected] (der/items info) oid (der/oid-text (first (der/items algorithm)))
              digest (or (certificates/digests oid) (throw (IOException. (str "Integrity check failed: the algorithm " oid " is not supported"))))
              size (.getDigestLength (MessageDigest/getInstance digest)) name (str "Hmac" (str/replace digest "-" ""))
              right? (fn [password]
                       (let [key (stretched digest password (der/octets salt) (if iterations (der/number iterations) 1) 3 size)]
                         (MessageDigest/isEqual (der/octets expected) (.doFinal (doto (javax.crypto.Mac/getInstance name) (.init (SecretKeySpec. key name))) authenticated))))]
          (when-not (or (right? (wide password)) (and (zero? (alength password)) (right? (byte-array 0)))) (wrong-password))))
      (let [found (doall
                    (mapcat (fn [part]
                              (let [[kind value] (content part)]
                                (cond (= kind DATA) (bags (der/octets value))
                                      (not= kind ENCRYPTED-DATA) (throw (IOException. "public key protected PKCS12 not supported"))
                                      password (let [[_ info] (der/items value) [_ algorithm data] (der/items info)]
                                                 (bags (try (decrypted algorithm (der/octets data 0x80) password)
                                                            (catch java.security.GeneralSecurityException e
                                                              (if (or (instance? javax.crypto.BadPaddingException e) (instance? javax.crypto.IllegalBlockSizeException e)) (wrong-password)
                                                                (throw (IOException. (ex-message e) e))))))))))
                            (der/items (der/value authenticated))))
            certs (for [b found :when (= (:kind b) (str BAG 3))]
                    (let [[oid value] (der/items (:value b))]
                      (when-not (oid-is oid X509) (throw (IOException. (str "Unsupported PKCS12 cert value type " (der/oid-text oid)))))
                      (assoc b :certificate (certificates/certificate (der/octets (der/value (:data value)))))))
            id (fn [bag] (some-> (bag KEY-ID) der/octets vec))
            name (fn [bag n] (str/lower-case (or (some-> (bag NAME) der/text) (str n))))
            now (Date.)]
        (into []
          (concat
            (map-indexed
              (fn [i b]
                (let [n (inc (long i))]
                  (condp = (:kind b)
                    (str BAG 5) [(name b n) {:kind :secret :date now}]
                    (let [c (or (when (id b) (some #(when (= (id %) (id b)) (:certificate %)) certs))
                                (when-not (id b) (some #(when (and (b NAME) (% NAME) (= (name % 0) (name b 0))) (:certificate %)) certs)))]
                      [(name b n) {:kind :key :date now :chain (when c (chain-of (map :certificate certs) c))
                                   (if (= (:kind b) (str BAG 1)) :plain :locked) (:all (:value b))}]))))
              (filter #(#{(str BAG 1) (str BAG 2) (str BAG 5)} (:kind %)) found))
            (for [c certs :when (and (c TRUSTED) (not (id c)))]
              [(name c "certificate") {:kind :certificate :date now :certificate (:certificate c)}])))))))

(defn- write-pkcs12 [entries ^OutputStream out ^chars password]
  (when (nil? password) (throw (IllegalArgumentException. "password can't be null")))
  (let [attribute (fn [oid value] (der/item der/SEQUENCE (der/oid oid) (der/item der/SET value)))
        bag (fn [n value & attributes] (der/item der/SEQUENCE (der/oid (str BAG n)) (der/item 0xA0 value) (apply der/item der/SET attributes)))
        cert (fn [^Certificate c & attributes] (apply bag 3 (der/item der/SEQUENCE (der/oid X509) (der/item 0xA0 (der/item der/OCTETS (.getEncoded c)))) attributes))
        named (fn [alias] (attribute NAME (der/bmp alias)))
        numbered (map-indexed (fn [i [alias e]] [alias e (attribute KEY-ID (der/item der/OCTETS (.getBytes (str "Time " (+ (.getTime ^Date (:date e)) (long i))) "UTF-8")))]) entries)
        _ (when (some #(= :secret (:kind (second %))) entries) (throw (KeyStoreException. "Secret keys in a PKCS12 key store are not supported")))
        keys (apply der/item der/SEQUENCE
               (for [[alias e id] numbered :when (= :key (:kind e))]
                 (if (:locked e) (bag 2 (:locked e) (named alias) id) (bag 1 (:plain e) (named alias) id))))
        seen (volatile! #{})
        certs (apply der/item der/SEQUENCE
                (mapcat (fn [[alias e id]]
                          (if (= :certificate (:kind e))
                            [(cert (:certificate e) (named alias) (attribute TRUSTED (der/oid "2.5.29.37.0")))]
                            (when-let [[c & more] (seq (:chain e))]
                              (cons (cert c (named alias) id)
                                    (for [m more :when (not (@seen m))] (do (vswap! seen conj m) (cert m (attribute NAME (der/bmp (str (.getSubjectX500Principal ^java.security.cert.X509Certificate m)))))))))))
                        numbered))
        plain (fn [b] (der/item der/SEQUENCE (der/oid DATA) (der/item 0xA0 (der/item der/OCTETS b))))
        [algorithm data] (encrypted certs password)
        authenticated (der/item der/SEQUENCE (plain keys)
                        (der/item der/SEQUENCE (der/oid ENCRYPTED-DATA)
                          (der/item 0xA0 (der/item der/SEQUENCE (der/integer 0) (der/item der/SEQUENCE (der/oid DATA) algorithm (der/item 0x80 data))))))
        salt (random-bytes 20)
        mac (.doFinal (doto (javax.crypto.Mac/getInstance "HmacSHA256") (.init (SecretKeySpec. (stretched "SHA-256" (wide password) salt 10000 3 32) "HmacSHA256"))) authenticated)]
    (.write out (der/item der/SEQUENCE (der/integer 3) (plain authenticated)
                  (der/item der/SEQUENCE
                    (der/item der/SEQUENCE (der/item der/SEQUENCE (der/oid "2.16.840.1.101.3.4.2.1") (der/item der/NULL)) (der/item der/OCTETS mac))
                    (der/item der/OCTETS salt) (der/integer 10000))))
    (.flush out)))

;; -- JKS ----------------------------------------------------------------------------------------------------------

(def ^:private MAGIC (unchecked-int 0xFEEDFEED))
(defn- jks-digest ^bytes [^chars password ^bytes data] (sha1 (narrow password) (.getBytes "Mighty Aphrodite" "UTF-8") data))
(defn- read-jks [^bytes data ^chars password]
  (let [in (DataInputStream. (ByteArrayInputStream. data))
        exactly (fn ^bytes [n] (let [b (byte-array n)] (.readFully in b) b))
        _ (.readInt in) version (.readInt in)
        _ (when-not (#{1 2} version) (throw (IOException. "Invalid keystore format")))
        certificate! (fn []
                       (let [type (if (= version 2) (.readUTF in) "X.509")]
                         (when-not (#{"X.509" "X509"} type) (throw (IOException. (str "Unsupported certificate type: " type))))
                         (certificates/certificate (exactly (.readInt in)))))
        entries (loop [n (.readInt in) out []]
                  (if (pos? n)
                    (let [tag (.readInt in) alias (.readUTF in) date (Date. (.readLong in))]
                      (recur (dec n)
                        (conj out [alias (case tag
                                           1 (let [locked (exactly (.readInt in)) many (.readInt in)] {:kind :key :date date :locked locked :chain (vec (repeatedly many certificate!))})
                                           2 {:kind :certificate :date date :certificate (certificate!)}
                                           (throw (IOException. "Unrecognized keystore entry")))])))
                    out))
        n (- (alength data) 20)]
    (when (and password (not (MessageDigest/isEqual (jks-digest password (Arrays/copyOf data n)) (Arrays/copyOfRange data n (alength data)))))
      (throw (IOException. "Keystore was tampered with, or password was incorrect" (UnrecoverableKeyException. "Password verification failed"))))
    entries))
(defn- write-jks [entries ^OutputStream target ^chars password]
  (when (nil? password) (throw (IllegalArgumentException. "password can't be null")))
  (let [bytes (ByteArrayOutputStream.) out (DataOutputStream. bytes)
        block! (fn [^bytes b] (.writeInt out (alength b)) (.write out b 0 (alength b)))
        certificate! (fn [^Certificate c] (.writeUTF out "X.509") (block! (.getEncoded c)))]
    (.writeInt out MAGIC) (.writeInt out 2) (.writeInt out (count entries))
    (doseq [[alias {:keys [kind ^Date date locked chain certificate]}] entries]
      (.writeInt out (if (= kind :key) 1 2)) (.writeUTF out alias) (.writeLong out (.getTime date))
      (if (= kind :key) (do (block! locked) (.writeInt out (count chain)) (run! certificate! chain)) (certificate! certificate)))
    (.flush out)
    (let [data (.toByteArray bytes)] (.write target data) (.write target (jks-digest password data)) (.flush target))))

;; -- the class --------------------------------------------------------------------------------------------------

(doseq [[name & bases] [["java.security.KeyStore$ProtectionParameter" "java.lang.Object"] ["java.security.KeyStore$Entry" "java.lang.Object"]
                        ["java.security.KeyStore$LoadStoreParameter" "java.lang.Object"]
                        ["javax.security.auth.DestroyFailedException" "java.lang.Exception"]]]
  (defclass! name bases))
(definterface Password (getPassword []) (destroy []) (isDestroyed []))
(defclass! "java.security.KeyStore$PasswordProtection" ["java.security.KeyStore$ProtectionParameter"]
  (fn [password]
    (let [state (volatile! (some-> ^chars password aclone))]
      (proxy [Password] []
        (getPassword [] (when (= :destroyed @state) (throw (IllegalStateException. "password has been cleared"))) @state)
        (destroy [] (when-not (contains? #{nil :destroyed} @state) (Arrays/fill ^chars @state \space)) (vreset! state :destroyed) nil)
        (isDestroyed [] (= :destroyed @state))))))
(definterface Private (getPrivateKey []) (getCertificateChain []) (getCertificate []))
(defn- chain-array [chain] (when (seq chain) (into-array Certificate chain)))
(defclass! "java.security.KeyStore$PrivateKeyEntry" ["java.security.KeyStore$Entry"]
  (fn [key chain & _]
    (when (or (nil? key) (nil? chain)) (throw (NullPointerException. "invalid null input")))
    (when (empty? chain) (throw (IllegalArgumentException. "invalid zero-length input chain")))
    (when-not (= (.getAlgorithm ^java.security.Key key) (.getAlgorithm (.getPublicKey ^Certificate (first chain)))) (throw (IllegalArgumentException. "private key algorithm does not match algorithm of public key in end entity certificate (at index 0)")))
    (proxy [Private] [] (getPrivateKey [] key) (getCertificateChain [] (chain-array chain)) (getCertificate [] (first chain)))))
(definterface Trusted (getTrustedCertificate []))
(defclass! "java.security.KeyStore$TrustedCertificateEntry" ["java.security.KeyStore$Entry"]
  (fn [certificate & _]
    (when (nil? certificate) (throw (NullPointerException. "invalid null input")))
    (proxy [Trusted] [] (getTrustedCertificate [] certificate) (toString [] (str "Trusted certificate entry:\r\n" certificate)))))

(definterface Store
  (load [parameter]) (load [in password]) (store [parameter]) (store [out password]) (getType []) (size []) (aliases []) (containsAlias [alias])
  (isKeyEntry [alias]) (isCertificateEntry [alias]) (getCertificate [alias]) (getCertificateChain [alias]) (getCertificateAlias [certificate]) (getCreationDate [alias])
  (getKey [alias password]) (setCertificateEntry [alias certificate]) (setKeyEntry [alias key password chain]) (setKeyEntry [alias key chain]) (deleteEntry [alias])
  (getEntry [alias protection]) (setEntry [alias entry protection]) (entryInstanceOf [alias class]))
(def ^:private store-class (spool.host/declare-class! "java.security.KeyStore" ["java.lang.Object"]))
(defn- read-any [^InputStream in password]
  (let [data (.readAllBytes in)]
    (cond (zero? (alength data)) (throw (java.io.EOFException.))
          (and (>= (alength data) 4) (Arrays/equals (Arrays/copyOf data 4) (byte-array (map unchecked-byte [0xFE 0xED 0xFE 0xED])))) (read-jks data password)
          (= 0x30 (aget data 0)) (read-pkcs12 data password)
          :else (throw (IOException. "Invalid keystore format")))))
(defn- key-store [type]
  (let [kind (if (.equalsIgnoreCase "jks" type) :jks :pkcs12)
        ;; The entries by their names, in the order in which they came.
        state (atom nil)
        all (fn [] (or @state (throw (KeyStoreException. "Uninitialized keystore"))))
        at (fn [alias] ((:entries (all)) (str/lower-case alias)))
        put! (fn [alias entry]
               (all)
               (let [alias (str/lower-case alias)]
                 (swap! state (fn [{:keys [entries order]}] {:entries (assoc entries alias (assoc entry :date (Date.))) :order (if (entries alias) order (conj order alias))})) nil))
        load! (fn [in password] (let [found (when in (read-any in password))] (reset! state {:entries (into {} found) :order (vec (distinct (map first found)))}) nil))
        listed (fn [] (let [{:keys [entries order]} (all)] (map (juxt identity entries) order)))
        store! (fn [out password] ((if (= kind :jks) write-jks write-pkcs12) (listed) out password) nil)
        certificate-of (fn [{:keys [certificate chain]}] (or certificate (first chain)))
        key-of (fn [{:keys [kind plain locked]} password]
                 (case kind :key (if plain (keys/private-key plain) (unlock-key locked password))
                            :secret (throw (UnsupportedOperationException. "KeyStore.getKey: secret keys in a PKCS12 key store are not supported"))
                            nil))
        set-key! (fn [alias key password chain]
                   (when-not (instance? java.security.PrivateKey key)
                     (throw (KeyStoreException. (if (= kind :jks) "Cannot store non-PrivateKeys" "Only private keys are supported in a PKCS12 key store"))))
                   (when (empty? chain) (throw (IllegalArgumentException. "Private key must be accompanied by certificate chain")))
                   (when (nil? password) (throw (KeyStoreException. "A password is needed to protect a key")))
                   (put! alias {:kind :key :locked (lock-key kind key password) :chain (vec chain)}))
        set-certificate! (fn [alias certificate]
                           (when (= :key (:kind (at alias))) (throw (KeyStoreException. "Cannot overwrite own certificate")))
                           (put! alias {:kind :certificate :certificate certificate}))]
    (proxy [Store] []
      (load ([parameter] (if (nil? parameter) (load! nil nil) (throw (UnsupportedOperationException. "KeyStore.load with a LoadStoreParameter is not supported"))))
            ([in password] (load! in password)))
      (store ([_] (throw (UnsupportedOperationException. "KeyStore.store with a LoadStoreParameter is not supported"))) ([out password] (store! out password)))
      (getType [] type)
      (size [] (count (:entries (all))))
      (aliases [] (java.util.Collections/enumeration (:order (all))))
      (containsAlias [alias] (some? (at alias)))
      (isKeyEntry [alias] (contains? #{:key :secret} (:kind (at alias))))
      (isCertificateEntry [alias] (= :certificate (:kind (at alias))))
      (getCertificate [alias] (certificate-of (at alias)))
      (getCertificateChain [alias] (chain-array (:chain (at alias))))
      (getCertificateAlias [certificate] (some (fn [[alias e]] (when (= certificate (certificate-of e)) alias)) (listed)))
      (getCreationDate [alias] (:date (at alias)))
      (getKey [alias password] (some-> (at alias) (key-of password)))
      (setCertificateEntry [alias certificate] (set-certificate! alias certificate))
      (setKeyEntry ([alias key password chain] (set-key! alias key password chain))
                   ([alias locked chain] (at alias) (put! alias {:kind :key :locked (aclone ^bytes locked) :chain (vec chain)})))
      (deleteEntry [alias] (all) (let [alias (str/lower-case alias)] (swap! state (fn [{:keys [entries order]}] {:entries (dissoc entries alias) :order (filterv #(not= alias %) order)})) nil))
      (getEntry [alias protection]
        (when-let [{:keys [kind chain certificate] :as e} (at alias)]
          (if (= kind :certificate) (java.security.KeyStore$TrustedCertificateEntry. certificate)
            (java.security.KeyStore$PrivateKeyEntry. (key-of e (if protection (.getPassword ^Password protection) (throw (UnrecoverableKeyException. "requested entry requires a password")))) (chain-array chain)))))
      (setEntry [alias entry protection]
        (cond (instance? java.security.KeyStore$TrustedCertificateEntry entry) (set-certificate! alias (.getTrustedCertificate ^Trusted entry))
              (instance? java.security.KeyStore$PrivateKeyEntry entry) (set-key! alias (.getPrivateKey ^Private entry) (some-> ^Password protection .getPassword) (.getCertificateChain ^Private entry))
              :else (throw (KeyStoreException. (str "unsupported entry type: " (some-> entry class .getName))))))
      (entryInstanceOf [alias class]
        (case (:kind (at alias)) :certificate (= class java.security.KeyStore$TrustedCertificateEntry) :key (= class java.security.KeyStore$PrivateKeyEntry) false)))))
(defstatics! "java.security.KeyStore"
  {"getDefaultType" (fn [] "pkcs12")
   "getInstance" (fn [type & [password]]
                   (if (instance? java.io.File type)
                     (let [data (java.nio.file.Files/readAllBytes (.toPath ^java.io.File type)) jks (and (pos? (alength data)) (= -2 (aget data 0)))]
                       (doto (spool.host/classify-proxy! store-class (key-store (if jks "JKS" "PKCS12"))) (.load (ByteArrayInputStream. data) password)))
                     (do (when-not (#{"PKCS12" "JKS"} (some-> type str/upper-case)) (throw (KeyStoreException. (str type " not found") (java.security.NoSuchAlgorithmException. (str type " KeyStore not available")))))
                         (spool.host/classify-proxy! store-class (key-store type)))))})
