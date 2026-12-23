;; java.net.http against the server of http-server.py.
(ns http-java-client
  (:import (java.net URI)
           (java.net.http HttpClient HttpClient$Redirect HttpRequest HttpRequest$BodyPublishers HttpResponse HttpResponse$BodyHandlers)
           (java.time Duration)))
(def port (or (first *command-line-args*) (System/getenv "HTTP_PORT")))
(defn uri [path] (URI/create (str "http://127.0.0.1:" port path)))
(defn message [f] (try (f) (catch Throwable e [(class e) (ex-message e)])))
(def client (-> (HttpClient/newBuilder) (.followRedirects HttpClient$Redirect/NORMAL) (.connectTimeout (Duration/ofSeconds 5)) .build))
(defn send! ^HttpResponse [builder] (.send ^HttpClient client (.build builder) (HttpResponse$BodyHandlers/ofString)))

(let [r (send! (HttpRequest/newBuilder (uri "/hello")))]
  (assert (= [200 "héllo" ["1" "2"] "6" true] [(.statusCode r) (.body r) (.allValues (.headers r) "X-A")
                                               (.get (.firstValue (.headers r) "content-length")) (.isEmpty (.firstValue (.headers r) "none"))]))
  (assert (= ["HTTP_1_1" (uri "/hello") true] [(str (.version r)) (.uri r) (instance? HttpResponse r)])))
(assert (= "POST /echo t None|abc"
           (.body (send! (-> (HttpRequest/newBuilder) (.uri (uri "/echo")) (.header "X-T" "t") (.POST (HttpRequest$BodyPublishers/ofString "abc")))))))
(let [r (send! (HttpRequest/newBuilder (uri "/moved")))]
  (assert (= ["GET /echo/moved None None|" (uri "/echo/moved") 302] [(.body r) (.uri r) (.statusCode ^HttpResponse (.get (.previousResponse r)))])))
(assert (= 302 (.statusCode (.send (HttpClient/newHttpClient) (.build (HttpRequest/newBuilder (uri "/moved"))) (HttpResponse$BodyHandlers/discarding)))))
(assert (= [java.net.http.HttpTimeoutException "request timed out"]
           (message #(send! (.timeout (HttpRequest/newBuilder (uri "/slow")) (Duration/ofMillis 200))))))
(assert (= [IllegalArgumentException "restricted header name: \"Host\""] (message #(.header (HttpRequest/newBuilder) "Host" "x"))))
(assert (= [IllegalArgumentException "invalid URI scheme ftp"] (message #(HttpRequest/newBuilder (URI/create "ftp://x")))))
(let [all (mapv #(.sendAsync ^HttpClient client (.build (HttpRequest/newBuilder (uri (str "/echo" %)))) (HttpResponse$BodyHandlers/ofString)) (range 50))]
  (assert (= (map #(str "GET /echo" % " None None|") (range 50)) (map #(.body ^HttpResponse (.get %)) all))))
;; Cookies, also of a response that leads elsewhere.
(let [manager (java.net.CookieManager. nil java.net.CookiePolicy/ACCEPT_ALL)
      c (-> (HttpClient/newBuilder) (.followRedirects HttpClient$Redirect/ALWAYS) (.cookieHandler manager) .build)
      body (fn [^HttpClient c b] (.body (.send c (.build b) (HttpResponse$BodyHandlers/ofString))))]
  (assert (identical? manager (.get (.cookieHandler c))))
  (assert (= ["a=1; c=3" "a=1; c=3; mine=0" "None"]
             [(body c (HttpRequest/newBuilder (uri "/cookies"))) (body c (.header (HttpRequest/newBuilder (uri "/cookie")) "Cookie" "mine=0"))
              (body client (HttpRequest/newBuilder (uri "/cookies")))]))
  (assert (= #{"a" "b" "c"} (set (map #(.getName ^java.net.HttpCookie %) (.getCookies (.getCookieStore manager)))))))
(println "java.net.http OK")
(shutdown-agents)
