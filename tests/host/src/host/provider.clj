(ns host.provider
  (:import [java.awt Point]
           [host.dashed_name Test]))
(defn -main [& _]
  (let [p (Point. 1 2)]
    (assert (= Point (class p)))
    (assert (= 2.0 (.getY p))))
  (assert (= 5 (.read (Test. 5))))
  (println "Coil provider OK"))
