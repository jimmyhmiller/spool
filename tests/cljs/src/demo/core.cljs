(ns demo.core
  (:require [demo.stats :as stats]
            [clojure.string :as str]))

(defn -main [& args]
  (let [scores [{:score 10 :enabled true}
                {:score 99}
                {:score 11 :enabled true}]]
    (println (str/join "-" args) "λ" (stats/total scores))))

(set! *main-cli-fn* -main)
