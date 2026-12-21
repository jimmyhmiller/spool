(ns bench.rhino
  (:import [bench RhinoBench]))

(defn -main [& args]
  (RhinoBench/main (into-array String args)))
