(ns shapes
  (:require [clojure.string :as str]))
(defprotocol Shape (area [s]) (label [s] "Its name"))
(defrecord Square [side]
  Shape
  (area [_] (* side side))
  (label [_] "square"))
(extend-protocol Shape
  String
  (area [s] (count s))
  nil
  (area [_] 0))
(defmulti grow (fn [s by] (class s)))
(defmethod grow Square [s by] (->Square (* by (:side s))))
(defmethod grow :default [s _] s)
(defn double-up [s] (grow s 2))
(defn shout [area] (str/upper-case (str area)))
(defn total [shapes]
  (reduce + (map area shapes)))
(defn slow [n] (Thread/sleep (long n)) n)
