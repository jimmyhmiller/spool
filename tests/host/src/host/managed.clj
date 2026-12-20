(ns host.managed (:require [clj.jvm :as jvm]))

(jvm/deffield example.Numbers/NAME String "other")
(jvm/defstatic example.Numbers/twice [^long n] long (* 2 n))
(jvm/defstatic example.Numbers/twice [^String s] String (str s s))
(jvm/defmethod java.lang.String/twice [^String this] String (str this this))
(jvm/defstatic java.lang.Long/toString [^long x ^long y ^long z] String (str x y z))
(jvm/defmethod java.lang.String/substring [this ^long x ^long y ^long z] String (str this x y z))
(def initialized (atom 0))
(jvm/defclass example.Pair [^long x ^long y]
  (field EMPTY example.Pair (do (swap! initialized inc) (example.Pair.)))
  (constructor [] [0 0])
  (constructor [^long a ^long b] [a b])
  (method sum [this] long (+ (.-x this) (.-y this)))
  (method pick [this ^int x] String "int")
  (method pick [this ^long x] String "long")
  (static zero [] example.Pair (example.Pair.)))

(jvm/defclass example.Chosen [^String label]
  (constructor [^int x] ["int"])
  (constructor [^long x] ["long"]))
