(ns dirlib.core (:require [clojure.java.io :as io]))
(def template (slurp (io/resource "dirlib/template.txt")))
(load "core_impl")
