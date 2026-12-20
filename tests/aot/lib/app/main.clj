(ns app.main
  (:require [app.helper :as h :refer [twice]]
            [clojure.string :as str]))
(println "loaded")
(assert (= [false false] [*warn-on-reflection* *unchecked-math*]))
(assert (= [:a {:b 3}] (h/constant [:a {:b (+ 1 2)}])))
(assert (= 42 (h/registered :answer)))
(assert (= 6 (h/loaded "(def n 2) (* n 3)")))
(defn -main [& args]
  (println (str/upper-case (str/join "," args)) (twice (h/square 7))))
