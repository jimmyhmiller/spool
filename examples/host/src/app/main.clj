(ns app.main
  (:require [app.math :as math]
            [compat.objects]
            [compat.point])
  (:import [app.geometry Point]
           [java.util Objects]))

(defn -main [& _]
  (println (map math/fib (range 10)))
  (println (math/sum [1 2 3 4]))
  (println (math/frequencies-by even? [1 2 3 4 6]))
  (let [p (Point. 3.0 4.0)]
    (println (.-x p) (.length p) (.length (.scale p 2.0))))
  (println (Objects/checkFromToIndex 2 4 6) (.getX (java.awt.Point. 42 5))))
