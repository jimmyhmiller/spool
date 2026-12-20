(ns demo.stats
  (:require-macros [demo.macros :refer [twice]]))

(defn total [scores]
  (->> scores
       (filter :enabled)
       (map (fn [{:keys [score]}] (twice score)))
       (reduce + 0)))
