(ns clojure.core.async.ioc-macros-test
  (:refer-clojure :exclude [map into reduce transduce merge take partition
                            partition-by])
  (:require [clojure.core.async :refer :all :as async]
            [clojure.set :as set]
            [clojure.test :refer :all])
  (:import [clojure.lang ExceptionInfo]))

;; Upstream compiles these bodies with its state machine. Here each is a go
;; block, which really parks at every pause.
(defn boxed [x] (let [c (chan)] (put! c [x]) c))
(defmacro pause [x] `(first (<! (boxed ~x))))
(defmacro runner [& body]
  `(let [out# (promise)
         c# (go (let [r# (do ~@body)] (deliver out# [r#]) nil))
         e# (<!! (go-monitor c#))]
     (if e# (throw e#) (first @out#))))

