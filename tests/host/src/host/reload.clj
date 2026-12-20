(ns host.reload
  (:require [host.dependent :as native])
  (:import [host.dependent Counter]
           [host Reload]))

(defn read-both [^Counter counter]
  [(Reload/read) (.read counter) (native/answer)])

(defn -main []
  (let [saved native/answer counter (Counter. 1)]
    (assert (= [10 11 10] (read-both counter)))
    (spit "src/host/helper.coil" "(module host.helper)\n(defn number [] (-> i64) 20)\n")
    (require 'host.dependent :reload)
    (assert (= [20 21 20] (read-both counter)))
    (assert (= 10 (saved)))
    (spit "src/host/helper.coil" "(module host.helper)\n(defn number [] (-> i64) (missing-fn))\n")
    (assert (try (require 'host.dependent :reload) false (catch Throwable _ true)))
    (assert (= [20 21 20] (read-both counter)))
    (assert (= 10 (saved)))
    (spit "src/host/dependent.coil"
          "(module host.dependent)\n(import \"clj\" :as clj)\n(clj/defn answer [] (-> i64) 35)\n(clj/defclass Counter [(more i64) (offset i64)])\n")
    (assert (try (require 'host.dependent :reload) false (catch Throwable _ true)))
    (assert (= [20 21 20] (read-both counter)))
    (println "Coil reload OK")))
