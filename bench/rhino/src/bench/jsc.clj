(ns bench.jsc
  (:import [org.mozilla.javascript.tools.jsc Main]))

(defn -main [& args]
  (Main/main (into-array String args)))
