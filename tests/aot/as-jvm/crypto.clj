;; javax.crypto.
;; tests/aot/as-jvm-run compares what this prints with crypto.out, which a JVM has printed.
(import '(javax.crypto Cipher Mac SecretKeyFactory KeyGenerator SecretKey) '(javax.crypto.spec SecretKeySpec IvParameterSpec GCMParameterSpec PBEKeySpec) '(java.util Base64) '(java.security SecureRandom))
(defn b64 [b] (if (bytes? b) (.encodeToString (Base64/getEncoder) b) b))
(defmacro t [& fs] `(do ~@(map (fn [f] `(println '~f "=>" (try (let [x# ~f] (pr-str (if (bytes? x#) (b64 x#) x#))) (catch Throwable e# (pr-str (class e#) (ex-message e#)))))) fs)))
(def k16 (byte-array (range 16))) (def k32 (byte-array (range 32))) (def iv (byte-array (range 16)))
(defn bs [n] (byte-array (map #(unchecked-byte %) (range n))))
(defn crypt [tr mode key spec data & [aad]] (let [c (Cipher/getInstance tr)] (if spec (.init c (int mode) (SecretKeySpec. key "AES") spec) (.init c (int mode) (SecretKeySpec. key "AES"))) (when aad (.updateAAD c aad)) (.doFinal c data)))
(doseq [a ["HmacSHA1" "HmacSHA224" "HmacSHA256" "HmacSHA384" "HmacSHA512" "HmacMD5" "hmacsha256" "Nope" "SHA-256"]]
  (println a) (t (let [m (Mac/getInstance a)] (.init m (SecretKeySpec. (.getBytes "key") a)) (.update m (.getBytes "a")) (.update m (byte 98)) (.update m (.getBytes "xcdx") 1 2) [(b64 (.doFinal m)) (b64 (.doFinal m (.getBytes "abcd"))) (.getMacLength m) (.getAlgorithm m)])))
(let [m (Mac/getInstance "HmacSHA256")]
  (t (.update m (.getBytes "x")) (.doFinal m) (.init m nil) (.init m (SecretKeySpec. (bs 200) "x")) (.doFinal m (byte-array 0)) (do (.update m k16) (.reset m) (.doFinal m)) (let [o (byte-array 40)] (.update m k16) (.doFinal m o 3) o)))
(t (SecretKeySpec. (byte-array 0) "AES") (SecretKeySpec. nil "AES") (= (SecretKeySpec. k16 "AES") (SecretKeySpec. k16 "AES")) (= (SecretKeySpec. k16 "AES") (SecretKeySpec. k16 "DES")) (= (hash (SecretKeySpec. k16 "AES")) (hash (SecretKeySpec. k16 "AES")))
  (.getEncoded (SecretKeySpec. k16 "AES")) (.getFormat (SecretKeySpec. k16 "AES")) (.getAlgorithm (SecretKeySpec. k16 "AES")) (instance? SecretKey (SecretKeySpec. k16 "AES")) (instance? java.security.Key (SecretKeySpec. k16 "AES")) (.getEncoded (SecretKeySpec. k16 2 5 "AES")))
(doseq [a ["PBKDF2WithHmacSHA1" "PBKDF2WithHmacSHA256" "PBKDF2WithHmacSHA512" "PBKDF2WithHmacSHA384" "x"]]
  (println a) (t (.getEncoded (.generateSecret (SecretKeyFactory/getInstance a) (PBEKeySpec. (.toCharArray "pässword") (.getBytes "salt") 1000 320)))))
(t (PBEKeySpec. (.toCharArray "a") (byte-array 0) 1 8) (PBEKeySpec. (.toCharArray "a") (.getBytes "s") 0 8) (.getEncoded (.generateSecret (SecretKeyFactory/getInstance "PBKDF2WithHmacSHA1") (PBEKeySpec. (.toCharArray "") (.getBytes "s") 2 128))) (.getAlgorithm (.generateSecret (SecretKeyFactory/getInstance "PBKDF2WithHmacSHA1") (PBEKeySpec. (.toCharArray "") (.getBytes "s") 2 128))))
(doseq [[tr spec] [["AES/ECB/PKCS5Padding" nil] ["AES" nil] ["AES/CBC/PKCS5Padding" (IvParameterSpec. iv)] ["AES/CBC/NoPadding" (IvParameterSpec. iv)] ["AES/CTR/NoPadding" (IvParameterSpec. iv)] ["AES/GCM/NoPadding" (GCMParameterSpec. 128 (bs 12))] ["AES/GCM/NoPadding" (GCMParameterSpec. 96 (bs 16))] ["AES/CFB/NoPadding" (IvParameterSpec. iv)] ["AES/OFB/NoPadding" (IvParameterSpec. iv)]]
        key [k16 (byte-array (range 24)) k32] n [0 15 16 33]]
  (println tr (alength key) n)
  (t (let [e (crypt tr 1 key spec (bs n))] [(b64 e) (java.util.Arrays/equals ^bytes (crypt tr 2 key spec e) ^bytes (bs n))])))
(t (crypt "AES/GCM/NoPadding" 1 k16 (GCMParameterSpec. 128 (bs 12)) (bs 5) (bs 7))
   (crypt "AES/GCM/NoPadding" 2 k16 (GCMParameterSpec. 128 (bs 12)) (bs 40) (bs 7)) (crypt "AES/GCM/NoPadding" 2 k16 (GCMParameterSpec. 128 (bs 12)) (bs 4))
   (crypt "AES/CBC/PKCS5Padding" 2 k16 (IvParameterSpec. iv) (bs 16)) (crypt "AES/CBC/PKCS5Padding" 2 k16 (IvParameterSpec. iv) (bs 15))
   (crypt "AES/CBC/PKCS5Padding" 1 (bs 5) (IvParameterSpec. iv) (bs 15)) (crypt "AES/CBC/PKCS5Padding" 1 k16 (IvParameterSpec. (bs 3)) (bs 15)) (crypt "AES/CBC/PKCS5Padding" 2 k16 nil (bs 16))
   (Cipher/getInstance "AES/FOO/NoPadding") (Cipher/getInstance "AES/CBC/Foo") (Cipher/getInstance "Foo") (.doFinal (Cipher/getInstance "AES") k16) (.doFinal (Cipher/getInstance "AES/GCM/NoPadding") k16))
(let [c (Cipher/getInstance "AES/CBC/PKCS5Padding")]
  (.init c Cipher/ENCRYPT_MODE (SecretKeySpec. k16 "AES") (IvParameterSpec. iv))
  (t (.update c (bs 5)) (.update c (bs 20)) (.update c (bs 7) 1 3) (.doFinal c) (.doFinal c (bs 3)) (.getIV c) (.getBlockSize c) (.getAlgorithm c) (.getOutputSize c 5) (.getOutputSize c 16) Cipher/DECRYPT_MODE Cipher/WRAP_MODE))
(let [c (Cipher/getInstance "AES/GCM/NoPadding")] (.init c Cipher/ENCRYPT_MODE (SecretKeySpec. k16 "AES"))
  (t (alength (.getIV c)) (count (.doFinal c (bs 5))) (.doFinal c (bs 5)) (.getOutputSize c 5) (.getTLen (.getParameterSpec (.getParameters c) GCMParameterSpec))))
(let [g (KeyGenerator/getInstance "AES")] (t (alength (.getEncoded (.generateKey g))) (do (.init g 128) (alength (.getEncoded (.generateKey g)))) (.init g 100) (.getAlgorithm (.generateKey g))))
(t (alength (.getEncoded (.generateKey (KeyGenerator/getInstance "HmacSHA256")))) (alength (.getEncoded (.generateKey (KeyGenerator/getInstance "HmacSHA512")))) (KeyGenerator/getInstance "x") (java.security.MessageDigest/isEqual k16 iv) (java.security.MessageDigest/isEqual k16 k32)
  (Cipher/getMaxAllowedKeyLength "AES") (.getIV (IvParameterSpec. iv)) (.getIV (IvParameterSpec. iv 2 3)) (.getTLen (GCMParameterSpec. 96 iv)) (GCMParameterSpec. -1 iv))
