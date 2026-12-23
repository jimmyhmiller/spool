;; https against http-server.py. SSL_CERT_FILE has its certificate, unless REFUSED is set.
(def port (System/getenv "HTTPS_PORT"))
(defn message [f] (try (f) (catch Throwable e [(class e) (ex-message e)])))
(if (System/getenv "REFUSED")
  (let [[c m] (message #(slurp (str "https://localhost:" port "/hello")))]
    (assert (= c javax.net.ssl.SSLHandshakeException)) (assert (re-find #"certificate of the server is not valid: self.signed" m)))
  (do
    (assert (= "héllo" (slurp (str "https://localhost:" port "/hello"))))
    (assert (= 15008 (count (slurp (str "https://localhost:" port "/chunked")))))
    (assert (= javax.net.ssl.HttpsURLConnection (some #{javax.net.ssl.HttpsURLConnection} (supers (class (.openConnection (java.net.URL. (str "https://localhost:" port "/hello"))))))))
    ;; The certificate is for localhost only.
    (assert (= javax.net.ssl.SSLHandshakeException (first (message #(slurp (str "https://127.0.0.1:" port "/hello"))))))))
(println "HTTPS OK")
