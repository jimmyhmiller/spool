(ns spool.java.security
  "The classes of java.security and javax.net.ssl that a library names to
  offer TLS. There is no TLS for sockets here, so whatever would lead to a
  connection says so."
  (:require [spool.java :refer [defclass! defstatics!]]))

(defn- unsupported [what]
  (throw (UnsupportedOperationException. (str what ": this runtime has no TLS for sockets"))))

(doseq [[name & bases] [["java.security.cert.Certificate" "java.lang.Object"]
                        ["java.security.cert.X509Certificate" "java.security.cert.Certificate"]
                        ["java.security.Key" "java.io.Serializable"]
                        ["java.security.PrivateKey" "java.security.Key"]
                        ["java.security.PublicKey" "java.security.Key"]
                        ["java.security.cert.CertificateException" "java.security.GeneralSecurityException"]
                        ["javax.net.ssl.HandshakeCompletedListener" "java.util.EventListener"]
                        ["javax.net.ssl.KeyManager" "java.lang.Object"]
                        ["javax.net.ssl.X509KeyManager" "javax.net.ssl.KeyManager"]
                        ["javax.net.ssl.TrustManager" "java.lang.Object"]
                        ["javax.net.ssl.X509TrustManager" "javax.net.ssl.TrustManager"]
                        ["javax.net.ssl.SSLException" "java.io.IOException"]
                        ["javax.net.ssl.SSLHandshakeException" "javax.net.ssl.SSLException"]
                        ["javax.net.ssl.SSLSocket" "java.net.Socket"]
                        ["javax.net.ssl.SSLServerSocket" "java.net.ServerSocket"]]]
  (defclass! name bases))

;; nREPL makes this one when it is loaded.
(defclass! "java.security.cert.CertificateFactory" ["java.lang.Object"])
(__register-class-methods! :certificate-factory
  {"getType" (fn [x] (spool.host/ref-get x :type))
   "generateCertificate" (fn [_ _] (unsupported "CertificateFactory.generateCertificate"))
   "generateCertificates" (fn [_ _] (unsupported "CertificateFactory.generateCertificates"))})
(defstatics! "java.security.cert.CertificateFactory"
  {"getInstance" (fn [type & _]
                   (doto (spool.host/tagged-table :certificate-factory)
                     (spool.host/ref-put! :class "java.security.cert.CertificateFactory")
                     (spool.host/ref-put! :type type)))})

(doseq [name ["java.security.KeyFactory" "java.security.KeyStore"
              "javax.net.ssl.KeyManagerFactory" "javax.net.ssl.TrustManagerFactory" "javax.net.ssl.SSLContext"]]
  (defclass! name ["java.lang.Object"])
  (defstatics! name {"getInstance" (fn [& _] (unsupported (str name ".getInstance")))}))
(defstatics! "java.security.KeyStore" {"getDefaultType" (fn [] "pkcs12")})
(defstatics! "javax.net.ssl.SSLContext" {"getDefault" (fn [] (unsupported "SSLContext.getDefault"))})
(defclass! "java.security.spec.PKCS8EncodedKeySpec" ["java.lang.Object"]
  (fn [& _] (unsupported "PKCS8EncodedKeySpec")))
