;; A small web application: HTTP/1.1 parsing, Ring params and keyword-params
;; middleware, routing, HoneySQL, data.json and Hiccup over an in-memory
;; store. apps.net supplies sockets: java.net on the JVM, and BSD sockets
;; through spool.ffi on Jolt and Spool.
(ns apps.http
  (:require [apps.net :as net]
            [published.data.json :as json]
            [clojure.string :as str]
            [hiccup.core :as hiccup]
            [honey.sql :as sql]
            [ring.middleware.head :refer [wrap-head]]
            [ring.middleware.keyword-params :refer [wrap-keyword-params]]
            [ring.middleware.params :refer [wrap-params]]))

(def products
  (mapv (fn [i] {:id i :name (str "Product <" i ">") :price (+ 10 (* 3 (rem i 7)))
                 :tags [(str "t" (rem i 5)) "stock"]})
        (range 200)))

(defn search [{:keys [q max page]}]
  (let [limit (if max (Long/parseLong max) 1000)
        page (if page (Long/parseLong page) 0)
        rows (->> products
                  (filter #(and (<= (:price %) limit)
                                (or (nil? q) (str/includes? (:name %) q))))
                  (sort-by (juxt :price :id))
                  (drop (* page 20))
                  (take 20)
                  vec)]
    {:query (sql/format {:select [:id :name :price] :from [:products]
                         :where [:and [:<= :price limit] [:like :name (str "%" q "%")]]
                         :order-by [:price :id] :limit 20 :offset (* page 20)})
     :rows rows}))

(defn page [{:keys [rows query]}]
  (str "<!DOCTYPE html>"
       (hiccup/html
        [:html [:head [:title "Products"]]
         [:body [:h1 "Products"] [:pre (hiccup/h (first query))]
          [:table (for [{:keys [id name price tags]} rows]
                    [:tr {:id (str "p" id)} [:td id] [:td (hiccup/h name)] [:td price]
                     [:td (for [t tags] [:span.tag t])]])]]])))

(defn router [{:keys [uri params request-method]}]
  (cond
    (= uri "/api/products")
    {:status 200 :headers {"Content-Type" "application/json"}
     :body (json/write-str (search params))}
    (= uri "/products")
    {:status 200 :headers {"Content-Type" "text/html; charset=utf-8"} :body (page (search params))}
    (= uri "/health") {:status 200 :headers {"Content-Type" "text/plain"} :body "ok"}
    :else {:status 404 :headers {"Content-Type" "text/plain"} :body "not found"}))

(def app (-> router wrap-keyword-params wrap-params wrap-head))

(defn parse-request [^String text]
  (let [lines (str/split text #"\r\n")
        [method target] (str/split (first lines) #" ")
        [uri query] (str/split target #"\?" 2)]
    {:request-method (keyword (str/lower-case method))
     :uri uri :query-string query :scheme :http :protocol "HTTP/1.1"
     :headers (into {} (map (fn [line]
                              (let [[k v] (str/split line #":\s*" 2)]
                                [(str/lower-case k) v])))
                    (rest lines))}))

(def reason {200 "OK" 404 "Not Found" 500 "Internal Server Error"})

(defn response-bytes [{:keys [status headers body]}]
  (let [^String body (or body "")
        size (alength (.getBytes body "UTF-8"))
        sb (StringBuilder.)]
    (.append sb (str "HTTP/1.1 " status " " (reason status) "\r\n"))
    (doseq [[k v] headers] (.append sb (str k ": " v "\r\n")))
    (.append sb (str "Content-Length: " size "\r\n\r\n"))
    (.append sb body)
    (.getBytes (.toString sb) "UTF-8")))

(defn handle [text]
  (response-bytes
   (try (app (parse-request text))
        (catch Exception e
          {:status 500 :headers {"Content-Type" "text/plain"} :body (str e)}))))

(defn serve-connection
  "Requests have no body, so each ends at a blank line. Keeps the connection
  open and handles pipelined input."
  [conn]
  (try
    (loop [pending ""]
      (let [end (str/index-of pending "\r\n\r\n")]
        (if end
          (do (net/send! conn (handle (subs pending 0 end)))
              (recur (subs pending (+ end 4))))
          (when-let [more (net/receive! conn)]
            (recur (str pending more))))))
    (finally (net/close! conn))))

(defn -main [port & _]
  (let [listener (net/listen (Long/parseLong port))]
    (println "listening" port)
    (flush)
    (loop []
      (let [conn (net/accept listener)]
        (.start (Thread. (fn [] (serve-connection conn))))
        (recur)))))
