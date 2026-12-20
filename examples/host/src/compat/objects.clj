(ns compat.objects
  (:require [clj.jvm :as jvm]))

(defn- check-range [from to length]
  (when-not (<= 0 from to length)
    (throw (IndexOutOfBoundsException.
            (str "Range [" from ", " to ") out of bounds for length " length))))
  from)

(jvm/defstatic java.util.Objects/checkFromToIndex [^int from ^int to ^int length] int
  (check-range from to length))

(jvm/defstatic java.util.Objects/checkFromToIndex [^long from ^long to ^long length] long
  (check-range from to length))
