(ns jarlib.core (:require [clojure.java.io :as io]))
(def template (slurp (io/resource "jarlib.txt")))
