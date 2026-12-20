(ns shapes.util
  (:require [clojure.string :as str]))
(def count-of-loads (atom 0))
(swap! count-of-loads inc)
(defn numbers [s] (assert (= 1 @count-of-loads)) (map parse-long (str/split s #",")))
