(ns spool.java.lang
  "Small classes of clojure.lang that libraries use directly."
  (:require [spool.java]))

;; A place for one value, whose field anybody can set.
(let [box (make-deftype-ctor 'clojure.lang.Box [:val] [nil] [true] '({:unsynchronized-mutable true}))]
  (__register-class-ctor! "clojure.lang.Box" (fn [x] (box x))))
