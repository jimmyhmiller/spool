;; clojure.data.json 2.5.1: serialize and parse an API-shaped document.
(ns apps.json
  (:require [apps.harness :as h]
            [published.data.json :as json]))

(defn user [i]
  (array-map
   "id" i
   "guid" (str "a7f3-" (* i 7919) "-" (rem (* i 104729) 65536))
   "active" (even? i)
   "balance" (/ (rem (* i 48271) 1000000) 8.0)
   "name" (str "User Number " i)
   "email" (str "user" i "@example.com")
   "about" (str "Line one about \"user " i "\".\nCaf\u00e9 \u2603 path/to/" i)
   "tags" ["alpha" "beta" (str "tag-" (rem i 17))]
   "location" (array-map "lat" (- (rem i 90) 0.5) "lon" (+ (rem i 180) 0.25))
   "friends" (mapv (fn [k] (array-map "id" k "name" (str "Friend " k))) (range 3))
   "manager" nil))

(def doc (array-map "count" 500 "users" (mapv user (range 500))))

(defn -main [& args]
  (let [text (json/write-str doc)]
    (when (not= doc (json/read-str text)) (throw (ex-info "JSON round trip differs" {})))
    (println "json:" (pr-str (h/checksum text)))
    (let [[mode warm secs] args
          warm (if warm (Double/parseDouble warm) 20)
          secs (if secs (Double/parseDouble secs) 10)]
      (case mode
        "write" (h/run "json-write" warm secs #(count (json/write-str doc)))
        "read" (h/run "json-read" warm secs
                      #(let [d (json/read-str text)]
                         [(count (get d "users"))
                          (get (peek (get d "users")) "balance")]))))))
