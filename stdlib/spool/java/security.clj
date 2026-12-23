(ns spool.java.security
  "The interfaces and exceptions of java.security and javax.net.ssl. The
  classes that do something with them are in spool.java.certificates,
  spool.java.key-store, spool.java.keys and spool.java.ssl."
  (:require [spool.java :refer [defclass!]]))

(doseq [[name & bases] [["java.security.cert.Certificate" "java.lang.Object"]
                        ["java.security.cert.X509Extension" "java.lang.Object"]
                        ["java.security.cert.X509Certificate" "java.security.cert.Certificate" "java.security.cert.X509Extension"]
                        ["java.security.Key" "java.io.Serializable"]
                        ["java.security.PrivateKey" "java.security.Key"]
                        ["java.security.PublicKey" "java.security.Key"]
                        ["java.security.cert.CertificateException" "java.security.GeneralSecurityException"]
                        ["java.security.KeyStoreException" "java.security.GeneralSecurityException"]
                        ["java.security.UnrecoverableEntryException" "java.security.GeneralSecurityException"]
                        ["java.security.UnrecoverableKeyException" "java.security.UnrecoverableEntryException"]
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
