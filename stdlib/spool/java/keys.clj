(ns spool.java.keys
  "Public and private keys: KeyPairGenerator, KeyFactory, Signature and KeyAgreement
  for RSA, elliptic curves, Ed25519, Ed448, X25519 and X448. A key is here the bytes
  that Java's getEncoded gives, and the numbers in them. OpenSSL does the work with
  these bytes, and is loaded when a program first needs it."
  (:require [clojure.string :as str]
            [spool.der :as der :refer [BITS INTEGER NULL OCTETS OID SEQUENCE bits integer item joined oid-bytes]]
            [spool.ffi :as ffi]
            [spool.java :refer [defclass! defstatics!]]
            [spool.java.security]
            [spool.tls :as tls])
  (:import (java.io ByteArrayOutputStream)
           (java.security InvalidAlgorithmParameterException InvalidKeyException NoSuchAlgorithmException)
           (java.util Arrays)))

(doseq [[name & bases] [["java.security.SignatureException" "java.security.GeneralSecurityException"]
                        ["java.security.NoSuchProviderException" "java.security.GeneralSecurityException"]
                        ["java.security.spec.InvalidKeySpecException" "java.security.GeneralSecurityException"]
                        ["java.security.spec.InvalidParameterSpecException" "java.security.GeneralSecurityException"]
                        ["java.security.spec.KeySpec" "java.lang.Object"]
                        ["java.security.spec.AlgorithmParameterSpec" "java.lang.Object"]
                        ["java.security.interfaces.RSAKey" "java.lang.Object"]
                        ["java.security.interfaces.RSAPublicKey" "java.security.PublicKey" "java.security.interfaces.RSAKey"]
                        ["java.security.interfaces.RSAPrivateKey" "java.security.PrivateKey" "java.security.interfaces.RSAKey"]
                        ["java.security.interfaces.RSAPrivateCrtKey" "java.security.interfaces.RSAPrivateKey"]
                        ["java.security.interfaces.ECKey" "java.lang.Object"]
                        ["java.security.interfaces.ECPublicKey" "java.security.PublicKey" "java.security.interfaces.ECKey"]
                        ["java.security.interfaces.ECPrivateKey" "java.security.PrivateKey" "java.security.interfaces.ECKey"]
                        ["java.security.interfaces.EdECKey" "java.lang.Object"]
                        ["java.security.interfaces.EdECPublicKey" "java.security.PublicKey" "java.security.interfaces.EdECKey"]
                        ["java.security.interfaces.EdECPrivateKey" "java.security.PrivateKey" "java.security.interfaces.EdECKey"]
                        ["java.security.interfaces.XECKey" "java.lang.Object"]
                        ["java.security.interfaces.XECPublicKey" "java.security.PublicKey" "java.security.interfaces.XECKey"]
                        ["java.security.interfaces.XECPrivateKey" "java.security.PrivateKey" "java.security.interfaces.XECKey"]]]
  (defclass! name bases))

(defn- copy ^bytes [^bytes b] (Arrays/copyOf b (alength b)))
(defn- required [x what] (when (nil? x) (throw (NullPointerException. what))) x)

(defn- bad-der [] (throw (java.security.spec.InvalidKeySpecException. "Unable to decode key")))
(defn- parsed [b] (try (der/parsed b) (catch java.io.IOException _ (bad-der))))
(defn- inside [value tag] (if (= tag (:tag value)) (:data value) (bad-der)))
(defn- sequence-of [b] (let [[all & more] (parsed b)] (when more (bad-der)) (parsed (inside all SEQUENCE))))
(defn- number ^java.math.BigInteger [value] (java.math.BigInteger. ^bytes (inside value INTEGER)))
(defn- unsigned ^java.math.BigInteger [^bytes b] (java.math.BigInteger. 1 b))
(defn- fixed
  "The bytes of a number, as many as N."
  ^bytes [x n]
  (let [b (.toByteArray (biginteger x)) size (alength b) out (byte-array n) k (min size (long n))]
    (when (> (- size (if (zero? (aget b 0)) 1 0)) (long n)) (throw (java.security.spec.InvalidKeySpecException. "The number is too large for the curve")))
    (System/arraycopy b (- size k) out (- (long n) k) k)
    out))

;; -- curves -----------------------------------------------------------------------------------

(defn- hex [s] (java.math.BigInteger. ^String s 16))
(def ^:private curves
  (for [[name aliases oid size p a b x y n]
        [["prime256v1" ["secp256r1" "P-256" "NIST P-256" "X9.62 prime256v1"] "1.2.840.10045.3.1.7" 32
          "ffffffff00000001000000000000000000000000ffffffffffffffffffffffff" "ffffffff00000001000000000000000000000000fffffffffffffffffffffffc"
          "5ac635d8aa3a93e7b3ebbd55769886bc651d06b0cc53b0f63bce3c3e27d2604b" "6b17d1f2e12c4247f8bce6e563a440f277037d812deb33a0f4a13945d898c296"
          "4fe342e2fe1a7f9b8ee7eb4a7c0f9e162bce33576b315ececbb6406837bf51f5" "ffffffff00000000ffffffffffffffffbce6faada7179e84f3b9cac2fc632551"]
         ["secp384r1" ["P-384" "NIST P-384"] "1.3.132.0.34" 48
          "fffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffeffffffff0000000000000000ffffffff"
          "fffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffeffffffff0000000000000000fffffffc"
          "b3312fa7e23ee7e4988e056be3f82d19181d9c6efe8141120314088f5013875ac656398d8a2ed19d2a85c8edd3ec2aef"
          "aa87ca22be8b05378eb1c71ef320ad746e1d3b628ba79b9859f741e082542a385502f25dbf55296c3a545e3872760ab7"
          "3617de4a96262c6f5d9e98bf9292dc29f8f41dbd289a147ce9da3113b5f0b8c00a60b1ce1d7e819d7a431d7c90ea0e5f"
          "ffffffffffffffffffffffffffffffffffffffffffffffffc7634d81f4372ddf581a0db248b0a77aecec196accc52973"]
         ["secp521r1" ["P-521" "NIST P-521"] "1.3.132.0.35" 66
          "01ffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffff"
          "01fffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffc"
          "0051953eb9618e1c9a1f929a21a0b68540eea2da725b99b315f3b8b489918ef109e156193951ec7e937b1652c0bd3bb1bf073573df883d2c34f1ef451fd46b503f00"
          "00c6858e06b70404e9cd9e3ecb662395b4429c648139053fb521f828af606b4d3dbaa14b5e77efe75928fe1dc127a2ffa8de3348b3c1856a429bf97e7e31c2e5bd66"
          "011839296a789a3bc0045c8a5fb42c7d1bd998f54449579b446817afbd17273e662c97ee72995ef42640c550b9013fad0761353c7086a272c24088be94769fd16650"
          "01fffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffa51868783bf2f966b7fcc0148f709a5d03bb5c9b8899c47aebb6fb71e91386409"]
         ["secp256k1" [] "1.3.132.0.10" 32
          "fffffffffffffffffffffffffffffffffffffffffffffffffffffffefffffc2f" "0" "7"
          "79be667ef9dcbbac55a06295ce870b07029bfcdb2dce28d959f2815b16f81798" "483ada7726a3c4655da4fbfc0e1108a8fd17b448a68554199c47d08ffb10d4b8"
          "fffffffffffffffffffffffffffffffebaaedce6af48a03bbfd25e8cd0364141"]]]
    {:name name :names (set (map str/lower-case (list* name oid aliases))) :id oid :oid (oid-bytes oid) :size size
     :p (hex p) :a (hex a) :b (hex b) :x (hex x) :y (hex y) :n (hex n)}))
(defn- named-curve [name] (some #(when (contains? (:names %) (str/lower-case (str name))) %) curves))

(defclass! "java.security.spec.ECField" ["java.lang.Object"])
(definterface PrimeField (getP []) (getFieldSize []))
(defclass! "java.security.spec.ECFieldFp" ["java.security.spec.ECField"]
  (fn [p]
    (required p "p is null")
    (proxy [PrimeField] [] (getP [] p) (getFieldSize [] (.bitLength (biginteger p)))
      (equals [o] (and (instance? java.security.spec.ECFieldFp o) (= p (.getP ^PrimeField o)))) (hashCode [] (hash p)))))
(definterface Curve (getField []) (getA []) (getB []) (getSeed []))
(defclass! "java.security.spec.EllipticCurve" ["java.lang.Object"]
  (fn [field a b & [seed]]
    (proxy [Curve] [] (getField [] field) (getA [] a) (getB [] b) (getSeed [] seed)
      (equals [o] (and (instance? java.security.spec.EllipticCurve o) (= [field a b] [(.getField ^Curve o) (.getA ^Curve o) (.getB ^Curve o)])))
      (hashCode [] (unchecked-int (hash [a b]))))))
(definterface Point (getAffineX []) (getAffineY []))
(defclass! "java.security.spec.ECPoint" ["java.lang.Object"]
  (fn [x y]
    (required x "affine coordinate x or y is null") (required y "affine coordinate x or y is null")
    (proxy [Point] [] (getAffineX [] x) (getAffineY [] y)
      (equals [o] (and (instance? java.security.spec.ECPoint o) (= [x y] [(.getAffineX ^Point o) (.getAffineY ^Point o)])))
      (hashCode [] (unchecked-int (hash [x y]))))))
(definterface Domain (getCurve []) (getGenerator []) (getOrder []) (getCofactor []))
(defclass! "java.security.spec.ECParameterSpec" ["java.security.spec.AlgorithmParameterSpec"]
  (fn [curve generator order cofactor]
    (proxy [Domain] [] (getCurve [] curve) (getGenerator [] generator) (getOrder [] order) (getCofactor [] cofactor))))
(def ^:private domain
  (memoize (fn [{:keys [p a b x y n]}]
             (java.security.spec.ECParameterSpec.
               (java.security.spec.EllipticCurve. (java.security.spec.ECFieldFp. p) a b) (java.security.spec.ECPoint. x y) n 1))))
(defn- curve-of
  "The curve that an ECParameterSpec describes."
  [^Domain spec]
  (let [^Curve c (.getCurve spec) field (.getField c)]
    (or (when (instance? java.security.spec.ECFieldFp field)
          (some #(when (= [(:p %) (:a %) (:b %) (:n %)] [(.getP ^PrimeField field) (.getA c) (.getB c) (.getOrder spec)]) %) curves))
        (throw (java.security.spec.InvalidKeySpecException. "Only the curves P-256, P-384, P-521 and secp256k1 are supported")))))

;; -- specifications ---------------------------------------------------------------------------

(definterface Named (getName []))
(doseq [name ["java.security.spec.ECGenParameterSpec" "java.security.spec.NamedParameterSpec"]]
  (defclass! name ["java.security.spec.AlgorithmParameterSpec"]
    (fn [name] (required name "stdName can't be null") (proxy [Named] [] (getName [] name)))))
(defstatics! "java.security.spec.NamedParameterSpec"
  (into {} (for [n ["Ed25519" "Ed448" "X25519" "X448"]] [(str/upper-case n) (java.security.spec.NamedParameterSpec. n)])))

(definterface EncodedSpec (getEncoded []) (getFormat []) (getAlgorithm []))
(defclass! "java.security.spec.EncodedKeySpec" ["java.security.spec.KeySpec"])
(doseq [[name format] [["java.security.spec.X509EncodedKeySpec" "X.509"] ["java.security.spec.PKCS8EncodedKeySpec" "PKCS#8"]]]
  (defclass! name ["java.security.spec.EncodedKeySpec"]
    (fn [data & [algorithm]]
      (let [data (copy (required data "encodedKey must not be null"))]
        (proxy [EncodedSpec] [] (getEncoded [] (copy data)) (getFormat [] format) (getAlgorithm [] algorithm))))))

(definterface RsaNumbers
  (getModulus []) (getPublicExponent []) (getPrivateExponent []) (getPrimeP []) (getPrimeQ [])
  (getPrimeExponentP []) (getPrimeExponentQ []) (getCrtCoefficient []) (getParams []))
(defclass! "java.security.spec.RSAPublicKeySpec" ["java.security.spec.KeySpec"]
  (fn [n e & _] (proxy [RsaNumbers] [] (getModulus [] n) (getPublicExponent [] e) (getParams [] nil))))
(defclass! "java.security.spec.RSAPrivateKeySpec" ["java.security.spec.KeySpec"]
  (fn [n d & _] (proxy [RsaNumbers] [] (getModulus [] n) (getPrivateExponent [] d) (getParams [] nil))))
(defclass! "java.security.spec.RSAPrivateCrtKeySpec" ["java.security.spec.RSAPrivateKeySpec"]
  (fn [n e d p q dp dq qi & _]
    (proxy [RsaNumbers] [] (getModulus [] n) (getPublicExponent [] e) (getPrivateExponent [] d) (getPrimeP [] p) (getPrimeQ [] q)
      (getPrimeExponentP [] dp) (getPrimeExponentQ [] dq) (getCrtCoefficient [] qi) (getParams [] nil))))
(definterface KeySize (getKeysize []) (getPublicExponent []))
(defclass! "java.security.spec.RSAKeyGenParameterSpec" ["java.security.spec.AlgorithmParameterSpec"]
  (fn [size e & _] (proxy [KeySize] [] (getKeysize [] size) (getPublicExponent [] e))))
(defstatics! "java.security.spec.RSAKeyGenParameterSpec" {"F0" (biginteger 3) "F4" (biginteger 65537)})

(definterface CurveKey (getW []) (getS []) (getParams []))
(defclass! "java.security.spec.ECPublicKeySpec" ["java.security.spec.KeySpec"]
  (fn [w params] (required w "w is null") (required params "params is null") (proxy [CurveKey] [] (getW [] w) (getParams [] params))))
(defclass! "java.security.spec.ECPrivateKeySpec" ["java.security.spec.KeySpec"]
  (fn [s params] (required s "s is null") (required params "params is null") (proxy [CurveKey] [] (getS [] s) (getParams [] params))))

(definterface MaskDigest (getDigestAlgorithm []))
(defclass! "java.security.spec.MGF1ParameterSpec" ["java.security.spec.AlgorithmParameterSpec"]
  (fn [digest] (required digest "digest algorithm is null") (proxy [MaskDigest] [] (getDigestAlgorithm [] digest))))
(defstatics! "java.security.spec.MGF1ParameterSpec"
  (into {} (for [n [1 224 256 384 512]] [(str "SHA" n) (java.security.spec.MGF1ParameterSpec. (str "SHA-" n))])))
(definterface Padding (getDigestAlgorithm []) (getMGFAlgorithm []) (getMGFParameters []) (getSaltLength []) (getTrailerField []) (getPSource []))
(defclass! "java.security.spec.PSSParameterSpec" ["java.security.spec.AlgorithmParameterSpec"]
  (letfn [(make [digest mask mask-spec salt trailer]
            (when (neg? (long salt)) (throw (IllegalArgumentException. (str "negative saltLen value: " salt))))
            (proxy [Padding] [] (getDigestAlgorithm [] digest) (getMGFAlgorithm [] mask) (getMGFParameters [] mask-spec)
              (getSaltLength [] salt) (getTrailerField [] trailer)))]
    (fn ([salt] (make "SHA-1" "MGF1" (java.security.spec.MGF1ParameterSpec. "SHA-1") salt 1))
        ([digest mask mask-spec salt trailer] (make digest mask mask-spec salt trailer)))))

;; -- OpenSSL --------------------------------------------------------------------------------------

(ffi/defcfn ^:private c-public "d2i_PUBKEY" [:pointer :pointer :long] :pointer)
(ffi/defcfn ^:private c-private "d2i_AutoPrivateKey" [:pointer :pointer :long] :pointer)
(ffi/defcfn ^:private c-encode-public "i2d_PUBKEY" [:pointer :pointer] :int)
(ffi/defcfn ^:private c-to-pkcs8 "EVP_PKEY2PKCS8" [:pointer] :pointer)
(ffi/defcfn ^:private c-encode-pkcs8 "i2d_PKCS8_PRIV_KEY_INFO" [:pointer :pointer] :int)
(ffi/defcfn ^:private c-free-pkcs8 "PKCS8_PRIV_KEY_INFO_free" [:pointer] :void)
(ffi/defcfn ^:private c-free-key "EVP_PKEY_free" [:pointer] :void)
(ffi/defcfn ^:private c-kind "OBJ_txt2nid" [:string] :int)
(ffi/defcfn ^:private c-context-for "EVP_PKEY_CTX_new_id" [:int :pointer] :pointer)
(ffi/defcfn ^:private c-context "EVP_PKEY_CTX_new" [:pointer :pointer] :pointer)
(ffi/defcfn ^:private c-free-context "EVP_PKEY_CTX_free" [:pointer] :void)
(ffi/defcfn ^:private c-option "EVP_PKEY_CTX_ctrl_str" [:pointer :string :string] :int)
(ffi/defcfn ^:private c-start-making "EVP_PKEY_keygen_init" [:pointer] :int)
(ffi/defcfn ^:private c-make "EVP_PKEY_keygen" [:pointer :pointer] :int :blocking)
(ffi/defcfn ^:private c-digest "EVP_get_digestbyname" [:string] :pointer)
(ffi/defcfn ^:private c-new-digest "EVP_MD_CTX_new" [] :pointer)
(ffi/defcfn ^:private c-free-digest "EVP_MD_CTX_free" [:pointer] :void)
(ffi/defcfn ^:private c-start-signing "EVP_DigestSignInit" [:pointer :pointer :pointer :pointer :pointer] :int)
(ffi/defcfn ^:private c-sign "EVP_DigestSign" [:pointer :pointer :pointer :pointer :size_t] :int)
(ffi/defcfn ^:private c-start-verifying "EVP_DigestVerifyInit" [:pointer :pointer :pointer :pointer :pointer] :int)
(ffi/defcfn ^:private c-verify "EVP_DigestVerify" [:pointer :pointer :size_t :pointer :size_t] :int)
(ffi/defcfn ^:private c-start-derive "EVP_PKEY_derive_init" [:pointer] :int)
(ffi/defcfn ^:private c-peer "EVP_PKEY_derive_set_peer" [:pointer :pointer] :int)
(ffi/defcfn ^:private c-derive "EVP_PKEY_derive" [:pointer :pointer :pointer] :int)
(ffi/defcfn ^:private c-start-encrypt "EVP_PKEY_encrypt_init" [:pointer] :int)
(ffi/defcfn ^:private c-encrypt "EVP_PKEY_encrypt" [:pointer :pointer :pointer :pointer :size_t] :int)
(ffi/defcfn ^:private c-start-decrypt "EVP_PKEY_decrypt_init" [:pointer] :int)
(ffi/defcfn ^:private c-decrypt "EVP_PKEY_decrypt" [:pointer :pointer :pointer :pointer :size_t] :int)
(ffi/defcfn ^:private c-start-raw-sign "EVP_PKEY_sign_init" [:pointer] :int)
(ffi/defcfn ^:private c-raw-sign "EVP_PKEY_sign" [:pointer :pointer :pointer :pointer :size_t] :int)
(ffi/defcfn ^:private c-start-recover "EVP_PKEY_verify_recover_init" [:pointer] :int)
(ffi/defcfn ^:private c-recover "EVP_PKEY_verify_recover" [:pointer :pointer :pointer :pointer :size_t] :int)
(ffi/defcfn ^:private c-forget-errors "ERR_clear_error" [] :void)

(defn- ready! [] (when-let [e (tls/load-error)] (throw (java.security.ProviderException. ^String e))))
(defn- failed [what] (c-forget-errors) (throw (java.security.ProviderException. (str "OpenSSL could not " what))))
(defn- check [ok what] (when-not (= 1 ok) (failed what)))
(defn with-pointer
  "Call f with a pointer to the bytes, or to one byte if there are none."
  [^bytes b f]
  (if (zero? (alength b)) (ffi/with-alloc [p 1] (f p)) (ffi/with-byte-array-pointer b (fn [p _] (f p)))))

(defn with-key
  "Call f with OpenSSL's form of a key that is given as Java encodes it."
  [^bytes encoded private f]
  (ready!)
  (let [key (with-pointer encoded
              (fn [p] (ffi/with-alloc [at 8]
                        (ffi/write at :pointer p)
                        ((if private c-private c-public) ffi/null at (alength encoded)))))]
    (when (ffi/null? key) (c-forget-errors) (throw (InvalidKeyException. "Invalid key encoding")))
    (try (f key) (finally (c-free-key key)))))
(defn- with-context [key f]
  (let [c (c-context key ffi/null)]
    (when (ffi/null? c) (failed "use the key"))
    (try (f c) (finally (c-free-context c)))))

(defn- encoded-by
  "The bytes that an encoder of OpenSSL writes."
  ^bytes [encode x]
  (let [n (encode x ffi/null)]
    (when-not (pos? (long n)) (failed "encode the key"))
    (ffi/with-alloc [out n]
      (ffi/with-alloc [at 8] (ffi/write at :pointer out) (encode x at))
      (ffi/read-array out n))))

(defn- output
  "The bytes that (call out length) writes, where a call without out tells how many there can be; nil if it fails."
  ^bytes [call]
  (ffi/with-alloc [n 8]
    (when (= 1 (call ffi/null n))
      (let [size (max 1 (long (ffi/read n :size_t)))]
        (ffi/with-alloc [out size] (when (= 1 (call out n)) (ffi/read-array out (ffi/read n :size_t))))))))

;; -- keys -------------------------------------------------------------------------------------------

(def ^:private RSA (oid-bytes "1.2.840.113549.1.1.1"))
(def ^:private EC (oid-bytes "1.2.840.10045.2.1"))
(def ^:private edwards {"Ed25519" ["1.3.101.112" 32] "Ed448" ["1.3.101.113" 57]})
(def ^:private montgomery {"X25519" ["1.3.101.110" 32] "X448" ["1.3.101.111" 56]})
(def ^:private modern (into {} (for [[name [oid size]] (merge edwards montgomery)] [name {:oid (oid-bytes oid) :size size}])))

(defn- same-key? [encoded kind other]
  (and (instance? kind other) (when-let [b (.getEncoded ^java.security.Key other)] (Arrays/equals ^bytes encoded ^bytes b))))
(defmacro ^:private key-proxy
  "A key: KIND is its interface, FORMAT the name of its encoding."
  [kinds algorithm encoded format general & methods]
  `(let [encoded# ~encoded algorithm# ~algorithm]
     (proxy ~kinds []
       (~'getEncoded [] (copy encoded#)) (~'getAlgorithm [] algorithm#) (~'getFormat [] ~format)
       (~'equals [other#] (boolean (same-key? encoded# ~general other#)))
       (~'hashCode [] (Arrays/hashCode encoded#))
       ~@methods)))

(defn- spki ^bytes [algorithm key] (item SEQUENCE (apply item SEQUENCE algorithm) (bits key)))
(defn- pkcs8 ^bytes [algorithm key] (item SEQUENCE (integer 0) (apply item SEQUENCE algorithm) (item OCTETS key)))
(def ^:private rsa-algorithm [(item OID RSA) (item NULL)])
(defn- ec-algorithm [curve] [(item OID EC) (item OID (:oid curve))])

(defn- named-spec [name] (java.security.spec.NamedParameterSpec. name))

(defn public-key
  "The key in bytes of the form X.509."
  [^bytes encoded]
  (let [[about key] (sequence-of encoded) [oid parameters] (parsed (inside about SEQUENCE)) oid (inside oid OID)
        ^bytes data (let [^bytes b (inside key BITS)] (when (zero? (alength b)) (bad-der)) (Arrays/copyOfRange b 1 (alength b)))]
    (cond
      (Arrays/equals ^bytes oid ^bytes RSA)
      (let [[n e] (map number (sequence-of data))]
        (key-proxy [java.security.interfaces.RSAPublicKey RsaNumbers] "RSA" encoded "X.509" java.security.PublicKey
          (getModulus [] n) (getPublicExponent [] e) (getParams [] nil)))
      (Arrays/equals ^bytes oid ^bytes EC)
      (let [curve (or (some #(when (Arrays/equals ^bytes (:oid %) ^bytes (inside parameters OID)) %) curves)
                      (throw (java.security.spec.InvalidKeySpecException. "Only the curves P-256, P-384, P-521 and secp256k1 are supported")))
            size (long (:size curve))]
        (when-not (and (= (alength data) (inc (* 2 size))) (= 4 (aget data 0)))
          (throw (java.security.spec.InvalidKeySpecException. "Only uncompressed point format supported")))
        (let [w (java.security.spec.ECPoint. (unsigned (Arrays/copyOfRange data 1 (int (inc size)))) (unsigned (Arrays/copyOfRange data (int (inc size)) (alength data))))]
          (key-proxy [java.security.interfaces.ECPublicKey CurveKey] "EC" encoded "X.509" java.security.PublicKey
            (getW [] w) (getParams [] (domain curve)))))
      :else
      (let [[name _] (or (some (fn [[_ m :as found]] (when (Arrays/equals ^bytes (:oid m) ^bytes oid) found)) modern)
                         (throw (java.security.spec.InvalidKeySpecException. "Unknown algorithm of a public key")))]
        (if (edwards name)
          (key-proxy [java.security.interfaces.EdECPublicKey] "EdDSA" encoded "X.509" java.security.PublicKey (getParams [] (named-spec name)))
          (key-proxy [java.security.interfaces.XECPublicKey] "XDH" encoded "X.509" java.security.PublicKey (getParams [] (named-spec name))))))))

(defn private-key
  "The key in bytes of the form PKCS#8."
  [^bytes encoded]
  (let [[_ about key] (sequence-of encoded) [oid parameters] (parsed (inside about SEQUENCE)) oid (inside oid OID) data (inside key OCTETS)]
    (cond
      (Arrays/equals ^bytes oid ^bytes RSA)
      (let [[_ n e d p q dp dq qi] (map number (sequence-of data))]
        (key-proxy [java.security.interfaces.RSAPrivateCrtKey RsaNumbers] "RSA" encoded "PKCS#8" java.security.PrivateKey
          (getModulus [] n) (getPublicExponent [] e) (getPrivateExponent [] d) (getPrimeP [] p) (getPrimeQ [] q)
          (getPrimeExponentP [] dp) (getPrimeExponentQ [] dq) (getCrtCoefficient [] qi) (getParams [] nil)))
      (Arrays/equals ^bytes oid ^bytes EC)
      (let [curve (or (some #(when (Arrays/equals ^bytes (:oid %) ^bytes (inside parameters OID)) %) curves)
                      (throw (java.security.spec.InvalidKeySpecException. "Only the curves P-256, P-384, P-521 and secp256k1 are supported")))
            s (unsigned (inside (second (sequence-of data)) OCTETS))
            ;; Java leaves the public key out.
            encoded (pkcs8 (ec-algorithm curve) (item SEQUENCE (integer 1) (item OCTETS (fixed s (:size curve)))))]
        (key-proxy [java.security.interfaces.ECPrivateKey CurveKey] "EC" encoded "PKCS#8" java.security.PrivateKey
          (getS [] s) (getParams [] (domain curve))))
      :else
      (let [[name _] (or (some (fn [[_ m :as found]] (when (Arrays/equals ^bytes (:oid m) ^bytes oid) found)) modern)
                         (throw (java.security.spec.InvalidKeySpecException. "Unknown algorithm of a private key")))]
        (if (edwards name)
          (key-proxy [java.security.interfaces.EdECPrivateKey] "EdDSA" encoded "PKCS#8" java.security.PrivateKey (getParams [] (named-spec name)))
          (key-proxy [java.security.interfaces.XECPrivateKey] "XDH" encoded "PKCS#8" java.security.PrivateKey (getParams [] (named-spec name))))))))

(defn encoded-key
  "The bytes of a key of the class KIND, whoever made it."
  ^bytes [key ^Class kind]
  (when-not (instance? kind key) (throw (InvalidKeyException. (if (nil? key) "Key must not be null" (str "A " (.getSimpleName kind) " is needed, not a " (.getName (class key)))))))
  (or (.getEncoded ^java.security.Key key) (throw (InvalidKeyException. "The key has no encoded form"))))

;; -- making keys -----------------------------------------------------------------------------------------

(defclass! "java.security.KeyPair" ["java.io.Serializable"]
  (let [face (definterface Pair (getPublic []) (getPrivate []))]
    (fn [public private] (proxy [Pair] [] (getPublic [] public) (getPrivate [] private)))))

(defn- made
  "A pair of keys that OpenSSL makes."
  [kind options]
  (ready!)
  (let [context (c-context-for (c-kind kind) ffi/null)]
    (when (ffi/null? context) (failed (str "make keys for " kind)))
    (try
      (check (c-start-making context) "start making keys")
      (doseq [[k v] options] (check (c-option context k v) (str "make keys with " k " " v)))
      (ffi/with-alloc [at 8]
        (ffi/write at :pointer ffi/null)
        (check (c-make context at) "make keys")
        (let [key (ffi/read at :pointer)]
          (try
            (let [info (c-to-pkcs8 key)]
              (when (ffi/null? info) (failed "encode the key"))
              (try (java.security.KeyPair. (public-key (encoded-by c-encode-public key)) (private-key (encoded-by c-encode-pkcs8 info)))
                   (finally (c-free-pkcs8 info))))
            (finally (c-free-key key)))))
      (finally (c-free-context context)))))

(definterface PairMaker
  (initialize [size]) (initialize [size random]) (generateKeyPair []) (genKeyPair []) (getAlgorithm []))
(def ^:private generator-class (spool.host/declare-class! "java.security.KeyPairGenerator" ["java.lang.Object"]))
(defn- bad-size [message] (throw (java.security.InvalidParameterException. message)))
(defn- pair-maker [algorithm]
  (let [upper (str/upper-case algorithm)
        fixed-name (some #(when (= upper (str/upper-case %)) %) (keys modern))
        plan (volatile! (case upper "RSA" ["rsaEncryption" [["rsa_keygen_bits" "2048"]]]
                          "EC" ["id-ecPublicKey" [["ec_paramgen_curve" "prime256v1"] ["ec_param_enc" "named_curve"]]]
                          "EDDSA" ["ED25519" []] "XDH" ["X25519" []]
                          (if fixed-name [upper []] (throw (NoSuchAlgorithmException. (str algorithm " KeyPairGenerator not available"))))))
        rsa! (fn [size e]
               (when (< (long size) 512) (bad-size "RSA keys must be at least 512 bits long"))
               (when (> (long size) 16384) (bad-size "RSA keys must be no longer than 16384 bits"))
               (vreset! plan ["rsaEncryption" [["rsa_keygen_bits" (str size)] ["rsa_keygen_pubexp" (str e)]]]))
        curve! (fn [name]
                 (let [curve (or (named-curve name) (throw (InvalidAlgorithmParameterException. (str "Curve not supported: " name))))]
                   (vreset! plan ["id-ecPublicKey" [["ec_paramgen_curve" (:name curve)] ["ec_param_enc" "named_curve"]]])))
        start! (fn [x]
                 (cond
                   (and (number? x) (= upper "RSA")) (rsa! x 65537)
                   (and (number? x) (= upper "EC")) (curve! (get {256 "P-256" 384 "P-384" 521 "P-521"} x (when true (or ({256 1 384 1 521 1} x) (bad-size (str "No EC parameters available for key size " x " bits"))))))
                   (number? x) (let [names (if (#{"XDH" "X25519" "X448"} upper) {255 "X25519" 448 "X448"} {255 "ED25519" 448 "ED448"}) n (names x)]
                                 (when-not (and n (or (nil? fixed-name) (= n upper))) (bad-size (str "Unsupported size: " x)))
                                 (vreset! plan [n []]))
                   (and (= upper "RSA") (instance? java.security.spec.RSAKeyGenParameterSpec x)) (rsa! (.getKeysize ^KeySize x) (.getPublicExponent ^KeySize x))
                   (and (= upper "EC") (instance? java.security.spec.ECGenParameterSpec x)) (curve! (.getName ^Named x))
                   (and (= upper "EC") (instance? java.security.spec.ECParameterSpec x)) (curve! (:name (curve-of x)))
                   (and (#{"EDDSA" "XDH"} upper) (instance? java.security.spec.NamedParameterSpec x)
                        (contains? (if (= upper "XDH") montgomery edwards) (.getName ^Named x))) (vreset! plan [(str/upper-case (.getName ^Named x)) []])
                   :else (throw (InvalidAlgorithmParameterException. (str "Unsupported parameters for " algorithm))))
                 nil)
        make (fn [] (apply made @plan))]
    (proxy [PairMaker] []
      (initialize ([x] (start! x)) ([x _] (start! x)))
      (generateKeyPair [] (make)) (genKeyPair [] (make)) (getAlgorithm [] algorithm))))
(defstatics! "java.security.KeyPairGenerator"
  {"getInstance" (fn [algorithm & _] (spool.host/classify-proxy! generator-class (pair-maker (required algorithm "null algorithm name"))))})

;; -- keys from what is known of them -----------------------------------------------------------------------

(defn- factored
  "The primes of a modulus, by both exponents."
  [^java.math.BigInteger n e d]
  (let [one (biginteger 1) k (.subtract (.multiply (biginteger e) (biginteger d)) one)
        twos (.getLowestSetBit k) odd (.shiftRight k twos) less (.subtract n one)]
    (some (fn [base]
            (loop [x (.modPow (biginteger base) odd n) i 0]
              (when-not (or (= x one) (= x less) (= i twos))
                (let [y (.mod (.multiply x x) n)]
                  (if (= y one)
                    (let [p (.gcd (.subtract x one) n) q (.divide n p)] (if (pos? (.compareTo p q)) [p q] [q p]))
                    (recur y (inc i)))))))
          (take 60 (filter #(.isProbablePrime (biginteger %) 20) (iterate inc 2))))))
(defn- rsa-private [n e d p q dp dq qi]
  (private-key (pkcs8 rsa-algorithm (apply item SEQUENCE (map integer [0 n e d p q dp dq qi])))))
(defn- rsa-from-exponent
  "The private key of a modulus and a private exponent alone. OpenSSL works with the primes, which
  the public exponent gives, and that is one of a few numbers."
  [^java.math.BigInteger n ^java.math.BigInteger d]
  (or (some (fn [e]
              (let [probe (biginteger 0x5a5a5a5b)]
                (when (= probe (.modPow (.modPow probe (biginteger e) n) d n))
                  (when-let [[^java.math.BigInteger p ^java.math.BigInteger q] (factored n e d)]
                    (let [one (biginteger 1)]
                      (rsa-private n e d p q (.mod d (.subtract p one)) (.mod d (.subtract q one)) (.modInverse q p)))))))
            [65537 3 17 5 257 7 37 35 41 65539])
      (throw (java.security.spec.InvalidKeySpecException.
               "RSAPrivateKeySpec: the public exponent is none of the usual ones. Give it and the primes with RSAPrivateCrtKeySpec."))))

(defn- wrong-spec [what] (throw (java.security.spec.InvalidKeySpecException. (str "Inappropriate key specification: " what))))
(defn- expected [key names]
  (if (some #{(.getAlgorithm ^java.security.Key key)} names) key (throw (java.security.spec.InvalidKeySpecException. (str "Not a key of " (first names))))))
(defn- public-from [names spec]
  (cond
    (instance? java.security.spec.X509EncodedKeySpec spec) (expected (public-key (.getEncoded ^EncodedSpec spec)) names)
    (instance? java.security.spec.RSAPublicKeySpec spec)
    (expected (public-key (spki rsa-algorithm (item SEQUENCE (integer (.getModulus ^RsaNumbers spec)) (integer (.getPublicExponent ^RsaNumbers spec))))) names)
    (instance? java.security.spec.ECPublicKeySpec spec)
    (let [curve (curve-of (.getParams ^CurveKey spec)) ^Point w (.getW ^CurveKey spec)]
      (expected (public-key (spki (ec-algorithm curve) (joined [(byte-array [4]) (fixed (.getAffineX w) (:size curve)) (fixed (.getAffineY w) (:size curve))]))) names))
    :else (wrong-spec "only RSAPublicKeySpec, ECPublicKeySpec and X509EncodedKeySpec supported for public keys")))
(defn- private-from [names spec]
  (cond
    (instance? java.security.spec.PKCS8EncodedKeySpec spec) (expected (private-key (.getEncoded ^EncodedSpec spec)) names)
    (instance? java.security.spec.RSAPrivateCrtKeySpec spec)
    (let [^RsaNumbers s spec]
      (expected (rsa-private (.getModulus s) (.getPublicExponent s) (.getPrivateExponent s) (.getPrimeP s) (.getPrimeQ s)
                             (.getPrimeExponentP s) (.getPrimeExponentQ s) (.getCrtCoefficient s)) names))
    (instance? java.security.spec.RSAPrivateKeySpec spec) (expected (rsa-from-exponent (.getModulus ^RsaNumbers spec) (.getPrivateExponent ^RsaNumbers spec)) names)
    (instance? java.security.spec.ECPrivateKeySpec spec)
    (let [curve (curve-of (.getParams ^CurveKey spec))]
      (expected (private-key (pkcs8 (ec-algorithm curve) (item SEQUENCE (integer 1) (item OCTETS (fixed (.getS ^CurveKey spec) (:size curve)))))) names))
    :else (wrong-spec "only RSAPrivateKeySpec, ECPrivateKeySpec and PKCS8EncodedKeySpec supported for private keys")))
(defn- spec-of [key ^Class kind]
  (let [is (fn [name] (= name (.getName kind)))]
    (cond
      (and (is "java.security.spec.X509EncodedKeySpec") (instance? java.security.PublicKey key)) (java.security.spec.X509EncodedKeySpec. (encoded-key key java.security.PublicKey))
      (and (is "java.security.spec.PKCS8EncodedKeySpec") (instance? java.security.PrivateKey key)) (java.security.spec.PKCS8EncodedKeySpec. (encoded-key key java.security.PrivateKey))
      (and (is "java.security.spec.RSAPublicKeySpec") (instance? java.security.interfaces.RSAPublicKey key))
      (java.security.spec.RSAPublicKeySpec. (.getModulus ^RsaNumbers key) (.getPublicExponent ^RsaNumbers key))
      (and (is "java.security.spec.RSAPrivateKeySpec") (instance? java.security.interfaces.RSAPrivateKey key))
      (java.security.spec.RSAPrivateKeySpec. (.getModulus ^RsaNumbers key) (.getPrivateExponent ^RsaNumbers key))
      (and (is "java.security.spec.RSAPrivateCrtKeySpec") (instance? java.security.interfaces.RSAPrivateCrtKey key))
      (let [^RsaNumbers k key]
        (java.security.spec.RSAPrivateCrtKeySpec. (.getModulus k) (.getPublicExponent k) (.getPrivateExponent k) (.getPrimeP k) (.getPrimeQ k)
          (.getPrimeExponentP k) (.getPrimeExponentQ k) (.getCrtCoefficient k)))
      (and (is "java.security.spec.ECPublicKeySpec") (instance? java.security.interfaces.ECPublicKey key))
      (java.security.spec.ECPublicKeySpec. (.getW ^CurveKey key) (.getParams ^CurveKey key))
      (and (is "java.security.spec.ECPrivateKeySpec") (instance? java.security.interfaces.ECPrivateKey key))
      (java.security.spec.ECPrivateKeySpec. (.getS ^CurveKey key) (.getParams ^CurveKey key))
      :else (wrong-spec (str (.getName kind) " for a key of the class " (.getName (class key)))))))

(definterface Factory (generatePublic [spec]) (generatePrivate [spec]) (getKeySpec [key kind]) (translateKey [key]) (getAlgorithm []))
(def ^:private factory-class (spool.host/declare-class! "java.security.KeyFactory" ["java.lang.Object"]))
(defstatics! "java.security.KeyFactory"
  {"getInstance"
   (fn [algorithm & _]
     (let [upper (str/upper-case (required algorithm "null algorithm name"))
           names (case upper "RSA" ["RSA"] ("EC" "ECDSA") ["EC"] ("EDDSA" "ED25519" "ED448") ["EdDSA"] ("XDH" "X25519" "X448") ["XDH"]
                   (throw (NoSuchAlgorithmException. (str algorithm " KeyFactory not available"))))]
       (spool.host/classify-proxy! factory-class
         (proxy [Factory] []
           (generatePublic [spec] (public-from names spec))
           (generatePrivate [spec] (private-from names spec))
           (getKeySpec [key kind] (spec-of key kind))
           (translateKey [key] (if (instance? java.security.PrivateKey key) (private-key (encoded-key key java.security.PrivateKey)) (public-key (encoded-key key java.security.PublicKey))))
           (getAlgorithm [] algorithm)))))})

;; -- Signature ------------------------------------------------------------------------------------------------

(def ^:private digests {"MD5" "MD5" "SHA1" "SHA1" "SHA224" "SHA224" "SHA256" "SHA256" "SHA384" "SHA384" "SHA512" "SHA512"})
(def ^:private digest-sizes {"MD5" 16 "SHA1" 20 "SHA224" 28 "SHA256" 32 "SHA384" 48 "SHA512" 64})
(defn- digest-name [name]
  (or (digests (str/replace (str/upper-case name) "-" "")) (throw (InvalidAlgorithmParameterException. (str "Unsupported digest: " name)))))

(defn- signature-kind [algorithm]
  (let [upper (str/upper-case algorithm)
        [_ digest rest] (re-matches #"(MD5|SHA1|SHA224|SHA256|SHA384|SHA512)WITH(.*)" upper)]
    (cond
      (#{"ED25519" "ED448" "EDDSA"} upper) {:keys ["EdDSA" "Ed25519" "Ed448"]}
      (= upper "RSASSA-PSS") {:keys ["RSA" "RSASSA-PSS"] :pss :needed}
      (= rest "RSA") {:keys ["RSA"] :digest digest}
      (#{"RSAANDMGF1" "RSA/PSS"} rest) {:keys ["RSA" "RSASSA-PSS"] :digest digest :pss {:mask digest :salt (digest-sizes digest)}}
      (= rest "ECDSA") {:keys ["EC" "ECDSA"] :digest digest}
      (= rest "ECDSAINP1363FORMAT") {:keys ["EC" "ECDSA"] :digest digest :plain true}
      :else (throw (NoSuchAlgorithmException. (str algorithm " Signature not available"))))))

(defn- signature-error [message] (throw (java.security.SignatureException. ^String message)))
(defn- curve-size [^bytes encoded private]
  (let [[a b] (sequence-of encoded) [_ parameters] (parsed (inside (if private b a) SEQUENCE)) oid (inside parameters OID)]
    (:size (some #(when (Arrays/equals ^bytes (:oid %) ^bytes oid) %) curves))))
(defn- to-plain [^bytes der size] (let [[r s] (map number (sequence-of der))] (joined [(fixed r size) (fixed s size)])))
(defn- from-plain [^bytes b]
  (when (odd? (alength b)) (signature-error "Invalid encoding for signature"))
  (let [n (quot (alength b) 2)] (item SEQUENCE (integer (unsigned (Arrays/copyOf b n))) (integer (unsigned (Arrays/copyOfRange b n (alength b)))))))

(defn- with-digest
  "Call f with a context that is ready to sign or to verify with a key."
  [{:keys [digest pss]} encoded private f]
  (with-key encoded private
    (fn [key]
      (let [context (c-new-digest)]
        (try
          (ffi/with-alloc [at 8]
            (check ((if private c-start-signing c-start-verifying) context at (if digest (c-digest digest) ffi/null) ffi/null key) "start with the key")
            (when pss
              (let [options (ffi/read at :pointer)]
                (doseq [[k v] [["rsa_padding_mode" "pss"] ["rsa_pss_saltlen" (str (:salt pss))] ["rsa_mgf1_md" (:mask pss)]]]
                  (check (c-option options k v) (str "sign with " k " " v))))))
          (f context)
          (finally (c-free-digest context)))))))

(defn- signed [{:keys [plain] :as kind} encoded ^bytes data]
  (let [out (with-digest kind encoded true
              (fn [context] (with-pointer data (fn [p] (output (fn [out n] (c-sign context out n p (alength data))))))))]
    (when (nil? out) (c-forget-errors) (signature-error "Could not sign data"))
    (if plain (to-plain out (curve-size encoded true)) out)))
(defn- verified [{:keys [plain] :as kind} encoded ^bytes data ^bytes signature]
  (let [ec (= "EC" (first (:keys kind)))
        ^bytes signature (if plain (from-plain signature) signature)]
    (when (and ec (not plain)) ; Java tells what is no signature at all from a wrong one
      (try (let [[r s & more] (sequence-of signature)] (number r) (number s) (when more (bad-der)))
           (catch java.security.spec.InvalidKeySpecException _ (signature-error "Could not verify signature"))))
    (when (= "RSA" (first (:keys kind)))
      (let [[_ key] (sequence-of encoded) ^bytes b (:data key) [n] (map number (sequence-of (Arrays/copyOfRange b 1 (alength b)))) size (quot (+ 7 (.bitLength (biginteger n))) 8)]
        (when-not (= size (alength signature)) (signature-error (str "Bad signature length: got " (alength signature) " but was expecting " size)))))
    (let [ok (with-digest kind encoded false
               (fn [context] (with-pointer data (fn [p] (with-pointer signature (fn [s] (c-verify context s (alength signature) p (alength data))))))))]
      (c-forget-errors)
      (= 1 ok))))

(definterface Signer
  (initSign [key]) (initSign [key random]) (initVerify [key]) (update [data]) (update [data offset n])
  (sign []) (sign [out offset n]) (verify [signature]) (verify [signature offset n]) (setParameter [spec]) (getAlgorithm []))
(def ^:private signature-class (spool.host/declare-class! "java.security.Signature" ["java.lang.Object"]))
(defn- part ^bytes [^bytes b from n]
  (when-not (<= 0 (long from) (+ (long from) (long n)) (alength b)) (throw (IllegalArgumentException. "Invalid offset or length")))
  (Arrays/copyOfRange b (int from) (int (+ (long from) (long n)))))
(defn- signer [algorithm]
  (let [kind (volatile! (signature-kind algorithm)) state (volatile! nil) data (ByteArrayOutputStream.)
        start! (fn [private key]
                 (let [encoded (encoded-key key (if private java.security.PrivateKey java.security.PublicKey)) name (.getAlgorithm ^java.security.Key key)]
                   (when-not (some #(.equalsIgnoreCase ^String % name) (:keys @kind)) (throw (InvalidKeyException. (str "A key for " (first (:keys @kind)) " is needed, not one for " name))))
                   (.reset data)
                   (vreset! state {:private private :encoded encoded}) nil))
        add! (fn [^bytes b from n]
               (when-not @state (signature-error "object not initialized for signature or verification"))
               (when-not (<= 0 (long from) (+ (long from) (long n)) (alength b)) (throw (IllegalArgumentException. "Invalid offset or length")))
               (.write data b (int from) (int n)) nil)
        taken! (fn [] (when (= :needed (:pss @kind)) (signature-error "Parameters required for RSASSA-PSS signatures"))
                 (let [b (.toByteArray data)] (.reset data) b))
        sign! (fn [] (when-not (:private @state) (signature-error "object not initialized for signing")) (signed @kind (:encoded @state) (taken!)))
        verify! (fn [signature]
                  (when-not (and @state (not (:private @state))) (signature-error "object not initialized for verification"))
                  (verified @kind (:encoded @state) (taken!) signature))]
    (proxy [Signer] []
      (initSign ([key] (start! true key)) ([key _] (start! true key)))
      (initVerify [key] (start! false key))
      (update ([b] (if (number? b) (add! (byte-array [b]) 0 1) (add! b 0 (alength ^bytes b)))) ([b from n] (add! b from n)))
      (sign ([] (sign!))
            ([out from n] (let [^bytes s (sign!)] (when (< (long n) (alength s)) (signature-error "partial signatures not returned")) (System/arraycopy s 0 out from (alength s)) (alength s))))
      (verify ([s] (verify! s)) ([s from n] (verify! (part s from n))))
      (setParameter [spec]
        (cond
          (and (:pss @kind) (instance? java.security.spec.PSSParameterSpec spec))
          (let [^Padding spec spec mask (.getMGFParameters spec)]
            (when-not (= 1 (.getTrailerField spec)) (throw (InvalidAlgorithmParameterException. "Only supports TrailerFieldBC(1)")))
            (vswap! kind assoc :digest (digest-name (.getDigestAlgorithm spec))
                    :pss {:mask (digest-name (if mask (.getDigestAlgorithm ^MaskDigest mask) "SHA-1")) :salt (.getSaltLength spec)}))
          (nil? spec) nil
          :else (throw (InvalidAlgorithmParameterException. "No parameter accepted")))
        nil)
      (getAlgorithm [] algorithm)
      (toString [] (str "Signature object: " algorithm (cond (nil? @state) "<not initialized>" (:private @state) "<initialized for signing>" :else "<initialized for verifying>"))))))
(defstatics! "java.security.Signature"
  {"getInstance" (fn [algorithm & _] (spool.host/classify-proxy! signature-class (signer (required algorithm "null algorithm name"))))})

;; -- KeyAgreement -----------------------------------------------------------------------------------------------

(definterface Agreement
  (init [key]) (init [key random]) (init [key parameters random]) (doPhase [key last]) (generateSecret []) (generateSecret [algorithm]) (getAlgorithm []))
(def ^:private agreement-class (spool.host/declare-class! "javax.crypto.KeyAgreement" ["java.lang.Object"]))
(defn- shared-secret [private public]
  (with-key private true
    (fn [key]
      (with-key public false
        (fn [peer]
          (with-context key
            (fn [context]
              (check (c-start-derive context) "start the agreement")
              (when-not (= 1 (c-peer context peer)) (c-forget-errors) (throw (InvalidKeyException. "The keys are not for the same curve")))
              (or (output (fn [out n] (c-derive context out n))) (failed "agree on a secret")))))))))
(defstatics! "javax.crypto.KeyAgreement"
  {"getInstance"
   (fn [algorithm & _]
     (let [names (case (str/upper-case (required algorithm "null algorithm name")) "ECDH" ["EC"] ("XDH" "X25519" "X448") ["XDH"]
                   (throw (NoSuchAlgorithmException. (str "Algorithm " algorithm " not available"))))
           private (volatile! nil) public (volatile! nil)
           right (fn [key kind] (let [b (encoded-key key kind)] (when-not (some #{(.getAlgorithm ^java.security.Key key)} names) (throw (InvalidKeyException. "Unsupported key type"))) b))
           start! (fn [key] (vreset! private (right key java.security.PrivateKey)) (vreset! public nil))
           secret (fn [] (when-not (and @private @public) (throw (IllegalStateException. "Not initialized correctly")))
                    (let [b (shared-secret @private @public)] (vreset! public nil) b))]
       (spool.host/classify-proxy! agreement-class
         (proxy [Agreement] []
           (init ([key] (start! key)) ([key _] (start! key)) ([key _ _] (start! key)))
           (doPhase [key last]
             (when-not @private (throw (IllegalStateException. "Not initialized")))
             (when-not last (throw (IllegalStateException. "Only two party agreement supported, lastPhase must be true")))
             (vreset! public (right key java.security.PublicKey)) nil)
           (generateSecret ([] (secret)) ([algorithm] (javax.crypto.spec.SecretKeySpec. (secret) algorithm)))
           (getAlgorithm [] algorithm)))))})

;; -- RSA as a cipher ----------------------------------------------------------------------------------------------

(defn rsa-size "The bytes of the modulus of an RSA key." [key] (quot (+ 7 (.bitLength (biginteger (.getModulus ^RsaNumbers key)))) 8))
(defn rsa-crypt
  "Encrypt or decrypt one block. PADDING is nil for that of PKCS #1, or the digests [data mask] of OAEP.
  The answer is nil if the data is not what was encrypted."
  [key encrypt padding ^bytes data]
  (let [private (instance? java.security.PrivateKey key)
        [start call] (cond (and encrypt private) [c-start-raw-sign c-raw-sign] encrypt [c-start-encrypt c-encrypt]
                           private [c-start-decrypt c-decrypt] :else [c-start-recover c-recover])]
    (with-key (encoded-key key java.security.Key) private
      (fn [k]
        (with-context k
          (fn [context]
            (check (start context) "start the cipher")
            (doseq [[k v] (if padding [["rsa_padding_mode" "oaep"] ["rsa_oaep_md" (digest-name (first padding))] ["rsa_mgf1_md" (digest-name (second padding))]]
                            [["rsa_padding_mode" "pkcs1"]])]
              (check (c-option context k v) (str "use " k " " v)))
            ;; Without this, newer versions answer wrong data with random bytes, where Java throws.
            (when (and private (not encrypt) (nil? padding)) (c-option context "rsa_pkcs1_implicit_rejection" "0"))
            (let [out (with-pointer data (fn [p] (output (fn [out n] (call context out n p (alength data))))))]
              (c-forget-errors)
              out)))))))

;; -- parameters and providers ------------------------------------------------------------------------------------------

(definterface Parameters (init [spec]) (getParameterSpec [kind]) (getAlgorithm []))
(def parameters-class (spool.host/declare-class! "java.security.AlgorithmParameters" ["java.lang.Object"]))
(defstatics! "java.security.AlgorithmParameters"
  {"getInstance"
   (fn [algorithm & _]
     (when-not (= "EC" (str/upper-case (required algorithm "null algorithm name"))) (throw (NoSuchAlgorithmException. (str algorithm " AlgorithmParameters not available"))))
     (let [curve (volatile! nil)]
       (spool.host/classify-proxy! parameters-class
         (proxy [Parameters] []
           (init [spec]
             (vreset! curve (cond (instance? java.security.spec.ECGenParameterSpec spec)
                                  (or (named-curve (.getName ^Named spec)) (throw (java.security.spec.InvalidParameterSpecException. (str "Unknown curve: " (.getName ^Named spec)))))
                                  (instance? java.security.spec.ECParameterSpec spec) (curve-of spec)
                                  :else (throw (java.security.spec.InvalidParameterSpecException. "Only ECParameterSpec and ECGenParameterSpec supported"))))
             nil)
           (getParameterSpec [^Class kind]
             (when-not @curve (throw (java.security.spec.InvalidParameterSpecException. "Not initialized")))
             (case (.getName kind)
               ("java.security.spec.ECParameterSpec" "java.security.spec.AlgorithmParameterSpec") (domain @curve)
               "java.security.spec.ECGenParameterSpec" (java.security.spec.ECGenParameterSpec. (:id @curve))
               (throw (java.security.spec.InvalidParameterSpecException. "Only ECParameterSpec and ECGenParameterSpec supported"))))
           (getAlgorithm [] algorithm)))))})

;; Every algorithm is OpenSSL's, whatever provider a program names. BouncyCastle's is
;; one that only has its name, so that a library which adds it, as buddy-core does, finds it.
(definterface Provided (getName []) (getInfo []) (getVersionStr []))
(defclass! "java.security.Provider" ["java.util.Properties"])
(defn- provider [name info] (proxy [Provided] [] (getName [] name) (getInfo [] info) (getVersionStr [] "1.0") (toString [] (str name " version 1.0"))))
(defclass! "org.bouncycastle.jce.provider.BouncyCastleProvider" ["java.security.Provider"]
  (fn [] (provider "BC" "The algorithms of OpenSSL, for libraries that ask for BouncyCastle")))
(defstatics! "org.bouncycastle.jce.provider.BouncyCastleProvider" {"PROVIDER_NAME" "BC"})
(def ^:private providers
  (atom [(spool.host/classify-proxy! (spool.host/declare-class! "java.security.Provider" ["java.util.Properties"]) (provider "Spool" "The algorithms of Spool and OpenSSL"))]))
(defn- add-provider! [x at]
  (let [name (.getName ^Provided x) has (fn [all] (some #(= name (.getName ^Provided %)) all))
        [old _] (swap-vals! providers (fn [all] (if (has all) all (let [i (min (max 0 (dec (long at))) (count all))] (into (conj (subvec all 0 i) x) (subvec all i))))))]
    (if (has old) -1 (min (max 1 (long at)) (inc (count old))))))
;; There is nothing here that asks for permission, but BouncyCastle's classes extend this one.
(definterface PermissionName (getName []) (getActions []))
(defn- permission [class name actions]
  (when (nil? name) (throw (NullPointerException. "name can't be null")))
  (proxy [PermissionName] []
    (getName [] name)
    (getActions [] (or actions ""))
    (hashCode [] (.hashCode ^String name))
    (equals [x] (and (= class (some-> x clojure.core/class .getName)) (= name (.getName ^PermissionName x)) (= (or actions "") (.getActions ^PermissionName x))))
    (toString [] (str "(\"" class "\" \"" name "\"" (when (seq actions) (str " \"" actions "\"")) ")"))))
(defclass! "java.security.Permission" ["java.io.Serializable"]
  (fn [name] (permission "java.security.Permission" name "")))
(defn- basic-permission [class]
  (fn ([name] (permission class name "")) ([name actions] (permission class name actions))))
(defclass! "java.security.BasicPermission" ["java.security.Permission"] (basic-permission "java.security.BasicPermission"))
(doseq [class ["java.lang.RuntimePermission" "java.lang.reflect.ReflectPermission" "java.util.PropertyPermission" "java.net.NetPermission"]]
  (defclass! class ["java.security.BasicPermission"] (basic-permission class)))
(defclass! "java.security.Security" ["java.lang.Object"])
(defstatics! "java.security.Security"
  {"getProvider" (fn [name] (some #(when (= name (.getName ^Provided %)) %) @providers))
   "getProviders" (fn [] (into-array java.security.Provider @providers))
   "addProvider" (fn [x] (add-provider! x (inc (count @providers))))
   "insertProviderAt" (fn [x at] (add-provider! x at))
   "removeProvider" (fn [name] (swap! providers (fn [all] (vec (remove #(= name (.getName ^Provided %)) all)))) nil)})
