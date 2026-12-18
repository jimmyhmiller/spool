(ns app.main
  (:require [app.helper :as h :refer [twice]]
            [clojure.string :as str]))
(println "loaded")
(defn -main [& args]
  (println (str/upper-case (str/join "," args)) (twice (h/square 7))))
