(ns spool.java.crypto
  "javax.crypto: Mac, the PBKDF2 ones of SecretKeyFactory, KeyGenerator, and Cipher
  for AES, ChaCha20-Poly1305 and RSA. The digests are the runtime's own. The ciphers are
  those of OpenSSL, which is loaded when a program first uses one."
  (:require [clojure.string :as str]
            [spool.ffi :as ffi]
            [spool.java :refer [defclass! defstatics!]]
            [spool.java.keys :as keys]
            [spool.java.security]
            [spool.tls :as tls])
  (:import (java.io ByteArrayOutputStream)
           (java.security InvalidAlgorithmParameterException InvalidKeyException MessageDigest NoSuchAlgorithmException SecureRandom)
           (java.util Arrays)))

(doseq [[name & bases] [["javax.crypto.SecretKey" "java.security.Key"]
                        ["javax.crypto.BadPaddingException" "java.security.GeneralSecurityException"]
                        ["javax.crypto.AEADBadTagException" "javax.crypto.BadPaddingException"]
                        ["javax.crypto.IllegalBlockSizeException" "java.security.GeneralSecurityException"]
                        ["javax.crypto.NoSuchPaddingException" "java.security.GeneralSecurityException"]
                        ["javax.crypto.ShortBufferException" "java.security.GeneralSecurityException"]
                        ["javax.crypto.Mac" "java.lang.Object"]
                        ["javax.crypto.Cipher" "java.lang.Object"]
                        ["javax.crypto.KeyGenerator" "java.lang.Object"]
                        ["javax.crypto.SecretKeyFactory" "java.lang.Object"]]]
  (defclass! name bases))

(defn- copy ^bytes [^bytes b] (Arrays/copyOf b (alength b)))
(defn- part ^bytes [^bytes b from n]
  (when (nil? b) (throw (IllegalArgumentException. "IV missing")))
  (when-not (<= 0 (long from) (+ (long from) (long n)) (alength b)) (throw (IllegalArgumentException. "Invalid offset/length combination")))
  (Arrays/copyOfRange b (int from) (int (+ (long from) (long n)))))

;; -- keys and parameters -------------------------------------------------------------------

(defn- secret-key [^bytes data algorithm]
  (when (or (nil? data) (nil? algorithm)) (throw (IllegalArgumentException. "Missing argument")))
  (when (zero? (alength data)) (throw (IllegalArgumentException. "Empty key")))
  (let [data (copy data)]
    (proxy [javax.crypto.SecretKey] []
      (getEncoded [] (copy data))
      (getAlgorithm [] algorithm)
      (getFormat [] "RAW")
      (equals [other]
        (and (instance? javax.crypto.SecretKey other) (.equalsIgnoreCase ^String algorithm (.getAlgorithm ^java.security.Key other))
             (MessageDigest/isEqual data (.getEncoded ^java.security.Key other))))
      (hashCode [] (unchecked-int (bit-xor (Arrays/hashCode data) (.hashCode (str/lower-case algorithm))))))))
(defclass! "javax.crypto.spec.SecretKeySpec" ["javax.crypto.SecretKey" "java.security.spec.KeySpec"]
  (fn ([data algorithm] (secret-key data algorithm))
      ([data offset n algorithm] (secret-key (part data offset n) algorithm))))

(definterface ParameterBytes (getIV []) (getTLen []))
(defclass! "javax.crypto.spec.IvParameterSpec" ["java.security.spec.AlgorithmParameterSpec"]
  (fn ([iv] (when (nil? iv) (throw (NullPointerException. "IV missing"))) (let [iv (copy iv)] (proxy [ParameterBytes] [] (getIV [] (copy iv)))))
      ([iv offset n] (let [iv (part iv offset n)] (proxy [ParameterBytes] [] (getIV [] (copy iv)))))))
(defclass! "javax.crypto.spec.GCMParameterSpec" ["java.security.spec.AlgorithmParameterSpec"]
  (let [make (fn [size iv]
               (when (neg? (long size)) (throw (IllegalArgumentException. "Length argument is negative")))
               (proxy [ParameterBytes] [] (getIV [] (copy iv)) (getTLen [] size)))]
    (fn ([size iv] (when (nil? iv) (throw (IllegalArgumentException. "src array is null"))) (make size (copy iv)))
        ([size iv offset n] (make size (part iv offset n))))))

(definterface PasswordKey (getPassword []) (getSalt []) (getIterationCount []) (getKeyLength []) (clearPassword []))
(defclass! "javax.crypto.spec.PBEKeySpec" ["java.security.spec.KeySpec"]
  (fn [& [password salt iterations bits :as args]]
    (when (> (count args) 1)
      (when (nil? salt) (throw (NullPointerException. "the salt parameter must be non-null")))
      (when (zero? (alength ^bytes salt)) (throw (IllegalArgumentException. "the salt parameter must not be empty")))
      (when-not (pos? (long iterations)) (throw (IllegalArgumentException. "invalid iterationCount value")))
      (when (and bits (not (pos? (long bits)))) (throw (IllegalArgumentException. "invalid keyLength value"))))
    (let [password (volatile! (Arrays/copyOf ^chars (or password (char-array 0)) (alength ^chars (or password (char-array 0))))) salt (some-> salt copy)]
      (proxy [PasswordKey] []
        (getPassword [] (if-let [p @password] (Arrays/copyOf ^chars p (alength ^chars p)) (throw (IllegalStateException. "password has been cleared"))))
        (getSalt [] (some-> salt copy))
        (getIterationCount [] (or iterations 0))
        (getKeyLength [] (or bits 0))
        (clearPassword [] (when-let [p @password] (Arrays/fill ^chars p \space) (vreset! password nil)) nil)))))

;; -- Mac --------------------------------------------------------------------------------------

(def ^:private hmacs
  {"HMACMD5" "MD5" "HMACSHA1" "SHA-1" "HMACSHA224" "SHA-224" "HMACSHA256" "SHA-256" "HMACSHA384" "SHA-384" "HMACSHA512" "SHA-512"})

(defn- padded ^MessageDigest [algorithm ^bytes key pad]
  (let [digest (MessageDigest/getInstance algorithm)
        block (byte-array (if (> (.getDigestLength digest) 32) 128 64))
        key (if (> (alength key) (alength block)) (.digest digest key) key)]
    (System/arraycopy key 0 block 0 (alength ^bytes key))
    (dotimes [i (alength block)] (aset block i (unchecked-byte (bit-xor (aget block i) (long pad)))))
    (.update digest block)
    digest))

(definterface Code
  (init [key]) (init [key parameters]) (update [data]) (update [data offset n]) (doFinal []) (doFinal [data]) (doFinal [out offset])
  (reset []) (getMacLength []) (getAlgorithm []))
(defn- mac [algorithm digest]
  (let [inner (volatile! nil) outer (volatile! nil) now (volatile! nil)
        n (.getDigestLength (MessageDigest/getInstance digest))
        ready ^MessageDigest (fn [] (or @now (throw (IllegalStateException. "MAC not initialized"))))
        restart! (fn [] (vreset! now (.clone ^MessageDigest @inner)) nil)
        finish! (fn [] (let [value (.digest ^MessageDigest (ready))] (restart!) (.digest ^MessageDigest (.clone ^MessageDigest @outer) value)))
        start! (fn [key]
                 (when-not (instance? javax.crypto.SecretKey key) (throw (InvalidKeyException. "Secret key expected")))
                 (let [data (.getEncoded ^java.security.Key key)]
                   (vreset! inner (padded digest data 0x36)) (vreset! outer (padded digest data 0x5c)) (restart!)))]
    (proxy [Code] []
      (init ([key] (start! key)) ([key _] (start! key)))
      (update ([data] (.update ^MessageDigest (ready) data) nil)
              ([data offset n] (.update ^MessageDigest (ready) ^bytes data (int offset) (int n)) nil))
      (doFinal ([] (finish!))
               ([data] (when data (.update ^MessageDigest (ready) ^bytes data)) (finish!))
               ([out offset]
                (when (< (- (alength ^bytes out) (long offset)) n) (throw (javax.crypto.ShortBufferException. "Cannot store MAC in output buffer")))
                (System/arraycopy (finish!) 0 out offset n) nil))
      (reset [] (when @now (restart!)) nil)
      (getMacLength [] n)
      (getAlgorithm [] algorithm))))
(def ^:private mac-class (spool.host/declare-class! "javax.crypto.Mac" ["java.lang.Object"]))
(defstatics! "javax.crypto.Mac"
  {"getInstance" (fn [algorithm & _]
                   (if-let [digest (hmacs (str/upper-case algorithm))]
                     (spool.host/classify-proxy! mac-class (mac algorithm digest))
                     (throw (NoSuchAlgorithmException. (str "Algorithm " algorithm " not available")))))})

;; -- SecretKeyFactory ----------------------------------------------------------------------------

(definterface Factory (generateSecret [spec]) (getAlgorithm []))
(def ^:private factory-class (spool.host/declare-class! "javax.crypto.SecretKeyFactory" ["java.lang.Object"]))
(defn- derived [algorithm digest ^PasswordKey spec]
  (when-not (instance? javax.crypto.spec.PBEKeySpec spec) (throw (java.security.spec.InvalidKeySpecException. "Only PBEKeySpec is accepted")))
  (let [salt (.getSalt spec) bits (long (.getKeyLength spec))]
    (when (nil? salt) (throw (java.security.spec.InvalidKeySpecException. "Salt not found")))
    (when (zero? bits) (throw (java.security.spec.InvalidKeySpecException. "Key length not found")))
    (let [key (spool.host/pbkdf2 digest (.getBytes (String. ^chars (.getPassword spec)) "UTF-8") salt (.getIterationCount spec) (quot bits 8))]
      (secret-key key algorithm))))
(defstatics! "javax.crypto.SecretKeyFactory"
  {"getInstance" (fn [algorithm & _]
                   (let [[_ hmac] (re-matches #"(?i)PBKDF2With(HmacSHA(?:1|224|256|384|512))" algorithm)]
                     (when-not hmac (throw (NoSuchAlgorithmException. (str algorithm " SecretKeyFactory not available"))))
                     (spool.host/classify-proxy! factory-class
                       (proxy [Factory] []
                         (generateSecret [spec] (derived algorithm (hmacs (str/upper-case hmac)) spec))
                         (getAlgorithm [] algorithm)))))})

;; -- KeyGenerator ---------------------------------------------------------------------------------

(definterface Generator (init [size]) (init [size random]) (generateKey []) (getAlgorithm []))
(def ^:private generator-class (spool.host/declare-class! "javax.crypto.KeyGenerator" ["java.lang.Object"]))
(defn- random-bytes ^bytes [n] (let [b (byte-array n)] (.nextBytes (SecureRandom.) b) b))
(defstatics! "javax.crypto.KeyGenerator"
  {"getInstance" (fn [algorithm & _]
                   (let [upper (str/upper-case algorithm) aes (= upper "AES")
                         size (volatile! (case upper "AES" 256 "HMACMD5" 512 "HMACSHA1" 512 "CHACHA20" 256
                                           (if-let [d (hmacs upper)] (* 8 (.getDigestLength (MessageDigest/getInstance d)))
                                             (throw (NoSuchAlgorithmException. (str algorithm " KeyGenerator not available"))))))
                         set-size! (fn [n]
                                     (when (number? n)
                                       (when (and aes (not (#{128 192 256} n))) (throw (java.security.InvalidParameterException. "Wrong keysize: must be equal to 128, 192 or 256")))
                                       (when (and (= upper "CHACHA20") (not= n 256)) (throw (java.security.InvalidParameterException. "Key length for ChaCha20 must be 256 bits")))
                                       (when (< (long n) 40) (throw (java.security.InvalidParameterException. "Key length must be at least 40 bits")))
                                       (vreset! size n))
                                     nil)]
                     (spool.host/classify-proxy! generator-class
                       (proxy [Generator] []
                         (init ([n] (set-size! n)) ([n _] (set-size! n)))
                         (generateKey [] (secret-key (random-bytes (quot (+ 7 (long @size)) 8)) algorithm))
                         (getAlgorithm [] algorithm)))))})

;; -- Cipher ------------------------------------------------------------------------------------------

(ffi/defcfn ^:private c-new "EVP_CIPHER_CTX_new" [] :pointer)
(ffi/defcfn ^:private c-free "EVP_CIPHER_CTX_free" [:pointer] :void)
(ffi/defcfn ^:private c-by-name "EVP_get_cipherbyname" [:string] :pointer)
(ffi/defcfn ^:private c-init "EVP_CipherInit_ex" [:pointer :pointer :pointer :pointer :pointer :int] :int)
(ffi/defcfn ^:private c-update "EVP_CipherUpdate" [:pointer :pointer :pointer :pointer :int] :int)
(ffi/defcfn ^:private c-final "EVP_CipherFinal_ex" [:pointer :pointer :pointer] :int)
(ffi/defcfn ^:private c-ctrl "EVP_CIPHER_CTX_ctrl" [:pointer :int :int :pointer] :int)
(ffi/defcfn ^:private c-padding "EVP_CIPHER_CTX_set_padding" [:pointer :int] :int)
(def ^:private SET-IV-LENGTH 9) (def ^:private GET-TAG 16) (def ^:private SET-TAG 17)

(defn- transformation
  "What the name of a cipher asks for, or nil."
  [^String text]
  (let [[algorithm mode padding & more] (map str/upper-case (map str/trim (str/split text #"/")))
        mode (or mode "ECB") padding (or padding (if (#{"GCM" "CTR"} mode) "NOPADDING" "PKCS5PADDING"))]
    (cond
      more nil
      (#{"CHACHA20-POLY1305"} algorithm) {:name (constantly "chacha20-poly1305") :aead true :sizes #{32} :iv 12 :block 0}
      (and (= algorithm "AES") (#{"ECB" "CBC" "CTR" "GCM" "CFB" "CFB8" "OFB"} mode) (#{"NOPADDING" "PKCS5PADDING"} padding)
           (or (#{"ECB" "CBC"} mode) (= padding "NOPADDING")))
      {:name (fn [size] (str "aes-" (* 8 (long size)) "-" (str/lower-case mode)))
       :aead (= mode "GCM") :sizes #{16 24 32} :iv (when-not (= mode "ECB") (if (= mode "GCM") 12 16)) :any-iv (= mode "GCM")
       :block 16 :blocks (contains? #{"ECB" "CBC"} mode) :padded (= padding "PKCS5PADDING")}
      (and (#{"DESEDE" "TRIPLEDES"} algorithm) (#{"ECB" "CBC"} mode) (#{"NOPADDING" "PKCS5PADDING"} padding))
      {:name (constantly (if (= mode "CBC") "des-ede3-cbc" "des-ede3"))
       :sizes #{24} :iv (when (= mode "CBC") 8) :block 8 :blocks true :padded (= padding "PKCS5PADDING")})))

(defn- with-pointer
  "Call f with a pointer to the bytes, or to one byte if there are none."
  [^bytes b f]
  (if (zero? (alength b)) (ffi/with-alloc [p 1] (f p)) (ffi/with-byte-array-pointer b (fn [p _] (f p)))))
(defn- check [ok what] (when-not (= 1 ok) (throw (java.security.ProviderException. (str "OpenSSL could not " what)))))

(defn- open
  "A context that is ready for the data."
  [{:keys [kind encrypt ^bytes key ^bytes iv aad]}]
  (when-let [e (tls/load-error)] (throw (java.security.ProviderException. ^String e)))
  (let [ctx (c-new) mode (if encrypt 1 0)]
    (try
      (let [cipher (c-by-name ((:name kind) (alength key)))]
        (when (ffi/null? cipher) (throw (java.security.ProviderException. (str "This OpenSSL has no " ((:name kind) (alength key))))))
        (check (c-init ctx cipher ffi/null ffi/null ffi/null mode) "start the cipher"))
      (when (:any-iv kind) (check (c-ctrl ctx SET-IV-LENGTH (alength iv) ffi/null) "set the length of the IV"))
      (with-pointer key (fn [k]
        (if iv (with-pointer iv (fn [v] (check (c-init ctx ffi/null ffi/null k v mode) "take the key")))
          (check (c-init ctx ffi/null ffi/null k ffi/null mode) "take the key"))))
      (c-padding ctx (if (:padded kind) 1 0))
      (doseq [^bytes a aad :when (pos? (alength a))]
        (ffi/with-alloc [n 4] (with-pointer a (fn [p] (check (c-update ctx ffi/null n p (alength a)) "take the additional data")))))
      ctx
      (catch Throwable e (c-free ctx) (throw e)))))

(defn- update-bytes ^bytes [ctx ^bytes data]
  (if (zero? (alength data)) (byte-array 0)
    (let [size (+ (alength data) 32)]
      (ffi/with-alloc [out size]
        (ffi/with-alloc [n 4]
          (with-pointer data (fn [p] (check (c-update ctx out n p (alength data)) "take the data")))
          (ffi/read-array out (ffi/read n :int)))))))
(defn- final-bytes
  "The last bytes, or nil if the data is not what was encrypted."
  [ctx]
  (ffi/with-alloc [out 32] (ffi/with-alloc [n 4] (when (= 1 (c-final ctx out n)) (ffi/read-array out (ffi/read n :int))))))
(defn- joined ^bytes [& parts]
  (let [out (ByteArrayOutputStream.)] (doseq [^bytes b parts :when b] (.write out b 0 (alength b))) (.toByteArray out)))

(definterface Coder
  (init [mode key]) (init [mode key parameters]) (init [mode key parameters random])
  (update [data]) (update [data offset n]) (update [data offset n out]) (update [data offset n out at])
  (updateAAD [data]) (updateAAD [data offset n])
  (doFinal []) (doFinal [data]) (doFinal [out at]) (doFinal [data offset n]) (doFinal [data offset n out]) (doFinal [data offset n out at])
  (getIV []) (getBlockSize []) (getAlgorithm []) (getOutputSize [n]) (getParameters []) (wrap [key]) (unwrap [data algorithm type]))

(definterface Parameters (getParameterSpec [class]) (getAlgorithm []))

(defn- cipher [text kind]
  (let [state (volatile! nil)
        ready (fn [] (or @state (throw (IllegalStateException. "Cipher not initialized"))))
        close! (fn [] (when-let [ctx (:ctx @state)] (vswap! state assoc :ctx nil) (c-free ctx)))
        start! (fn [mode key parameters]
                 (when-not (<= 1 (long mode) 4) (throw (java.security.InvalidParameterException. "Invalid operation mode")))
                 (when-not (instance? java.security.Key key) (throw (InvalidKeyException. "No installed provider supports this key: (null)")))
                 (let [encrypt (odd? (long mode)) ^bytes data (.getEncoded ^java.security.Key key) old @state
                       parameters (when-not (instance? SecureRandom parameters) parameters)
                       iv (when (:iv kind)
                            (cond parameters (.getIV ^ParameterBytes parameters)
                                  encrypt (random-bytes (:iv kind))
                                  :else (throw (InvalidKeyException. "Parameters missing"))))
                       tag (if (instance? javax.crypto.spec.GCMParameterSpec parameters) (.getTLen ^ParameterBytes parameters) 128)]
                   (when-not ((:sizes kind) (alength data)) (throw (InvalidKeyException. (if (= 8 (:block kind)) (str "Invalid key length: " (alength data) " bytes") (str "Invalid AES key length: " (alength data) " bytes")))))
                   (when (and parameters (nil? (:iv kind))) (throw (InvalidAlgorithmParameterException. "ECB mode cannot use IV")))
                   (when (and iv (not (:any-iv kind)) (not= (alength ^bytes iv) (:iv kind)))
                     (throw (InvalidAlgorithmParameterException. (str "Wrong IV length: must be " (:iv kind) " bytes long"))))
                   (when (and (:any-iv kind) parameters (not (instance? javax.crypto.spec.GCMParameterSpec parameters)))
                     (throw (InvalidAlgorithmParameterException. "Unsupported parameter: only GCMParameterSpec is accepted")))
                   (when (and (:any-iv kind) (not (#{96 104 112 120 128} tag)))
                     (throw (InvalidAlgorithmParameterException. "Unsupported TLen value.  Must be one of {128, 120, 112, 104, 96}")))
                   (when (and (:aead kind) encrypt (:spent old) (Arrays/equals ^bytes (:key old) data) (Arrays/equals ^bytes (:iv old) ^bytes iv))
                     (throw (InvalidAlgorithmParameterException. "Cannot reuse iv for GCM encryption")))
                   (close!)
                   (vreset! state {:kind kind :encrypt encrypt :key data :iv iv :tag (quot (long tag) 8) :aad [] :total 0 :held []}))
                 nil)
        fresh (fn [] (when (and (:spent (ready)) (:encrypt @state)) (throw (IllegalStateException. "Must use either different key or  iv for GCM encryption")))
                (or (:ctx @state) (let [ctx (open @state)] (vswap! state assoc :ctx ctx) ctx)))
        ;; What comes out before a tag is verified must not be used, so it waits.
        feed! (fn [^bytes data]
                (let [{:keys [encrypt]} (ready)]
                  (vswap! state update :total + (alength data))
                  (if (and (:aead kind) (not encrypt)) (do (vswap! state update :held conj (copy data)) (byte-array 0))
                      (update-bytes (fresh) data))))
        done! (fn [] (close!) (vswap! state assoc :total 0 :held [] :aad []))
        finish! (fn [^bytes data]
                  (let [{:keys [encrypt tag]} (ready) total (+ (long (:total @state)) (alength data))]
                    (try
                      (when (and (:blocks kind) (pos? (rem total (long (:block kind)))))
                        (cond (not (:padded kind)) (throw (javax.crypto.IllegalBlockSizeException. (str "Input length not multiple of " (:block kind) " bytes")))
                              (not encrypt) (throw (javax.crypto.IllegalBlockSizeException. (str "Input length must be multiple of " (:block kind) " when decrypting with padded cipher")))))
                      (cond
                        (and (not encrypt) (:padded kind) (zero? total)) (byte-array 0)
                        (and (:aead kind) (not encrypt))
                        (let [all (apply joined (conj (:held @state) data)) n (- (alength all) (long tag))]
                          (when (neg? n) (throw (javax.crypto.AEADBadTagException. (str "Input data too short to contain an expected tag length of " tag "bytes"))))
                          (let [ctx (fresh) out (update-bytes ctx (Arrays/copyOf all (int n)))]
                            (with-pointer (Arrays/copyOfRange all (int n) (alength all)) (fn [p] (check (c-ctrl ctx SET-TAG tag p) "take the tag")))
                            (joined out (or (final-bytes ctx) (throw (javax.crypto.AEADBadTagException. "Tag mismatch"))))))
                        :else
                        (let [ctx (fresh) out (update-bytes ctx data)
                              end (or (final-bytes ctx) (throw (javax.crypto.BadPaddingException. "Given final block not properly padded. Such issues can arise if a bad key is used during decryption.")))]
                          (if (:aead kind)
                            (let [mark (ffi/with-alloc [p 16] (check (c-ctrl ctx GET-TAG tag p) "make the tag") (ffi/read-array p tag))]
                              (vswap! state assoc :spent true)
                              (joined out end mark))
                            (joined out end))))
                      (finally (done!)))))
        into! (fn [^bytes out at ^bytes data]
                (when (< (- (alength out) (long at)) (alength data)) (throw (javax.crypto.ShortBufferException. (str "Output buffer must be (at least) " (alength data) " bytes long"))))
                (System/arraycopy data 0 out at (alength data)) (alength data))
        additional! (fn [data]
                      (ready)
                      (when-not (:aead kind) (throw (IllegalStateException. "Cannot accept AAD: this cipher has no authentication")))
                      (when (or (:ctx @state) (pos? (long (:total @state)))) (throw (IllegalStateException. "Update has been called; no more AAD data")))
                      (vswap! state update :aad conj (copy data)) nil)
        none (byte-array 0)]
    (proxy [Coder] []
      (init ([mode key] (start! mode key nil)) ([mode key parameters] (start! mode key parameters)) ([mode key parameters _] (start! mode key parameters)))
      (update ([data] (feed! data)) ([data offset n] (feed! (part data offset n)))
              ([data offset n out] (into! out 0 (feed! (part data offset n)))) ([data offset n out at] (into! out at (feed! (part data offset n)))))
      (updateAAD ([data] (additional! data)) ([data offset n] (additional! (part data offset n))))
      (doFinal ([] (finish! none)) ([data] (finish! data)) ([out at] (into! out at (finish! none)))
               ([data offset n] (finish! (part data offset n))) ([data offset n out] (into! out 0 (finish! (part data offset n))))
               ([data offset n out at] (into! out at (finish! (part data offset n)))))
      (getIV [] (some-> (:iv @state) copy))
      (getBlockSize [] (:block kind))
      (getAlgorithm [] text)
      (getOutputSize [n]
        (let [{:keys [encrypt tag total]} (ready) n (+ (long n) (if (:blocks kind) (rem (long total) (long (:block kind))) 0))]
          (cond (:aead kind) (if encrypt (+ n (long tag)) (max 0 (- n (long tag))))
                (and (:padded kind) encrypt) (* (long (:block kind)) (inc (quot n (long (:block kind)))))
                :else n)))
      (getParameters []
        (when-let [iv (:iv @state)]
          (spool.host/classify-proxy! keys/parameters-class
            (proxy [Parameters] []
              (getParameterSpec [_] (if (:any-iv kind) (javax.crypto.spec.GCMParameterSpec. (* 8 (long (:tag @state))) iv) (javax.crypto.spec.IvParameterSpec. iv)))
              (getAlgorithm [] (if (:any-iv kind) "GCM" (first (str/split text #"/"))))))))
      (wrap [key] (finish! (.getEncoded ^java.security.Key key)))
      (unwrap [data algorithm type]
        (when-not (= 3 type) (throw (UnsupportedOperationException. "Cipher.unwrap: only secret keys can be unwrapped")))
        (secret-key (finish! data) algorithm)))))

;; -- RSA ------------------------------------------------------------------------------------------------

(definterface Source (getAlgorithm []) (getValue []))
(defclass! "javax.crypto.spec.PSource" ["java.lang.Object"])
(defclass! "javax.crypto.spec.PSource$PSpecified" ["javax.crypto.spec.PSource"]
  (fn [label] (proxy [Source] [] (getAlgorithm [] "PSpecified") (getValue [] (copy label)))))
(defstatics! "javax.crypto.spec.PSource$PSpecified" {"DEFAULT" (javax.crypto.spec.PSource$PSpecified. (byte-array 0))})
(definterface OaepParameters (getDigestAlgorithm []) (getMGFAlgorithm []) (getMGFParameters []) (getPSource []))
(defclass! "javax.crypto.spec.OAEPParameterSpec" ["java.security.spec.AlgorithmParameterSpec"]
  (fn [digest mask mask-spec source]
    (proxy [OaepParameters] [] (getDigestAlgorithm [] digest) (getMGFAlgorithm [] mask) (getMGFParameters [] mask-spec) (getPSource [] source))))
(defstatics! "javax.crypto.spec.OAEPParameterSpec"
  {"DEFAULT" (javax.crypto.spec.OAEPParameterSpec. "SHA-1" "MGF1" java.security.spec.MGF1ParameterSpec/SHA1 javax.crypto.spec.PSource$PSpecified/DEFAULT)})

(defn- oaep
  "The padding of an RSA cipher: {:digests [data mask]}, without :digests for that of PKCS #1; or nil. Java's own
  provider makes the mask with SHA-1 unless it is told otherwise, and BouncyCastle's with the digest of the data."
  [text provider]
  (let [[algorithm mode padding & more] (map str/upper-case (map str/trim (str/split text #"/")))
        [_ digest] (when padding (re-matches #"OAEPWITH(MD5|SHA-?1|SHA-?224|SHA-?256|SHA-?384|SHA-?512)ANDMGF1PADDING" padding))
        bc (= "BC" (if (instance? java.security.Provider provider) (.getName ^java.security.Provider provider) provider))]
    (when (and (= algorithm "RSA") (or (nil? mode) (#{"ECB" "NONE"} mode)) (nil? more))
      (cond (or (nil? padding) (= padding "PKCS1PADDING")) {}
            (= padding "OAEPPADDING") {:digests ["SHA-1" "SHA-1"]}
            digest {:digests [digest (if bc digest "SHA-1")]}))))

(defn- rsa-cipher [text padding]
  (let [state (volatile! nil) data (ByteArrayOutputStream.)
        ready (fn [] (or @state (throw (IllegalStateException. "Cipher not initialized"))))
        start! (fn [mode key parameters]
                 (when-not (<= 1 (long mode) 4) (throw (java.security.InvalidParameterException. "Invalid operation mode")))
                 (when-not (instance? java.security.interfaces.RSAKey key) (throw (InvalidKeyException. "No installed provider supports this key: an RSA key is needed")))
                 (let [encrypt (odd? (long mode)) size (long (keys/rsa-size key)) private (instance? java.security.PrivateKey key)
                       digests (if (instance? javax.crypto.spec.OAEPParameterSpec parameters)
                                 (let [^OaepParameters p parameters]
                                   (when-not (:digests padding) (throw (InvalidAlgorithmParameterException. "Unsupported parameters for PKCS1 padding")))
                                   (when (pos? (alength ^bytes (.getValue ^Source (.getPSource p)))) (throw (UnsupportedOperationException. "OAEPParameterSpec with a label is not implemented")))
                                   [(.getDigestAlgorithm p) (.getDigestAlgorithm ^java.security.spec.MGF1ParameterSpec (.getMGFParameters p))])
                                 (:digests padding))]
                   (when (and digests (= encrypt private)) (throw (InvalidKeyException. "OAEP cannot be used to sign or verify signatures")))
                   (.reset data)
                   (vreset! state {:key key :encrypt encrypt :digests digests :size size
                                   :most (cond (not encrypt) size
                                               digests (- size 2 (* 2 (.getDigestLength (MessageDigest/getInstance (first digests)))))
                                               :else (- size 11))}))
                 nil)
        feed! (fn [^bytes b from n] (ready) (when b (.write data b (int from) (int n))) (byte-array 0))
        finish! (fn []
                  (let [{:keys [key encrypt digests most size]} (ready) b (.toByteArray data)]
                    (.reset data)
                    (when (> (alength b) (long most)) (throw (javax.crypto.IllegalBlockSizeException. (str "Data must not be longer than " most " bytes"))))
                    (when (and (not encrypt) (< (alength b) (long size))) (throw (javax.crypto.BadPaddingException. "Decryption error")))
                    (or (keys/rsa-crypt key encrypt digests b) (throw (javax.crypto.BadPaddingException. "Padding error in decryption")))))
        into! (fn [^bytes out at] (let [^bytes b (finish!)]
                                    (when (< (- (alength out) (long at)) (alength b)) (throw (javax.crypto.ShortBufferException. (str "Need " (alength b) " bytes for output"))))
                                    (System/arraycopy b 0 out at (alength b)) (alength b)))]
    (proxy [Coder] []
      (init ([mode key] (start! mode key nil)) ([mode key parameters] (start! mode key parameters)) ([mode key parameters _] (start! mode key parameters)))
      (update ([b] (feed! b 0 (alength ^bytes b))) ([b from n] (feed! b from n)) ([b from n out] (feed! b from n) 0) ([b from n out at] (feed! b from n) 0))
      (doFinal ([] (finish!)) ([b] (feed! b 0 (alength ^bytes b)) (finish!)) ([out at] (into! out at))
               ([b from n] (feed! b from n) (finish!)) ([b from n out] (feed! b from n) (into! out 0)) ([b from n out at] (feed! b from n) (into! out at)))
      (getIV [] nil) (getBlockSize [] 0) (getAlgorithm [] text) (getOutputSize [_] (:size (ready))) (getParameters [] nil)
      (wrap [key] (let [b (.getEncoded ^java.security.Key key)] (feed! b 0 (alength ^bytes b)) (finish!)))
      (unwrap [b algorithm type]
        (when-not (= 3 type) (throw (UnsupportedOperationException. "Cipher.unwrap: only secret keys can be unwrapped")))
        (feed! b 0 (alength ^bytes b))
        (secret-key (try (finish!) (catch javax.crypto.BadPaddingException _ (throw (InvalidKeyException. "Unwrapping failed")))) algorithm)))))

(def ^:private cipher-class (spool.host/declare-class! "javax.crypto.Cipher" ["java.lang.Object"]))
(defstatics! "javax.crypto.Cipher"
  {"ENCRYPT_MODE" 1 "DECRYPT_MODE" 2 "WRAP_MODE" 3 "UNWRAP_MODE" 4 "PUBLIC_KEY" 1 "PRIVATE_KEY" 2 "SECRET_KEY" 3
   "getMaxAllowedKeyLength" (fn [_] Integer/MAX_VALUE)
   "getInstance" (fn [text & [provider]]
                   (if-let [made (or (some->> text transformation (cipher text)) (some->> (some-> text (oaep provider)) (rsa-cipher text)))]
                     (spool.host/classify-proxy! cipher-class made)
                     (throw (NoSuchAlgorithmException. (str "Cannot find any provider supporting " text)))))})
