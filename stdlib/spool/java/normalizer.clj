(ns spool.java.normalizer
  "java.text.Normalizer, with the ICU of the system."
  (:require [spool.java :refer [defclass! defstatics!]])
  (:import (java.text Normalizer$Form)))

(defn- run [^CharSequence text ^Normalizer$Form form ask]
  (when (nil? text) (throw (NullPointerException. "src")))
  (when (nil? form) (throw (NullPointerException. "form")))
  (spool.host/normalize (.toString text) (.name form) ask))

(defclass! "java.text.Normalizer" ["java.lang.Object"])
(defstatics! "java.text.Normalizer"
  {"normalize" (fn [text form] (run text form false))
   "isNormalized" (fn [text form] (run text form true))})
