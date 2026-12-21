;; Both the classes and the Clojure source are removed before launch.
(ns fixture.native
  (:import [fixture Example Example$Direction Scale]))

(defn -main [class-name origin]
  (assert (= origin (fixture.Origin/value)))
  (assert (Example/exerciseSites))
  (assert (= 1 Example/initialized))
  (assert (zero? Example/lazyCount))
  (assert (= 42 fixture.Example$Lazy/value))
  (assert (= 1 Example/lazyCount))
  (assert (= 7 (.apply (Example. 3) 2)))
  (assert (= 42 (Example/switchEnum Example$Direction/UP)))
  (assert (= 42 (Example/run (reify Scale (apply [_ n] (inc n))) 41)))
  (assert (= 42 (Example/captured 12 30)))
  (assert (= 42 (Example/refs 4 5)))
  (assert (= 5.5 (Example/fractions (float 3.0) 2.0)))
  (assert (= -1 (Example/divide 0)))
  (assert (= "from Java" (try (Example/fail)
                              (catch IllegalArgumentException e (.getMessage e)))))
  (let [cls (Class/forName class-name)
        sum (.getMethod cls "total" (into-array Class [Integer/TYPE]))]
    (assert (= 45 (.invoke sum nil (object-array [(int 10)])))))
  (let [cls (Class/forName "fixture.Many")
        params (into-array Class [Integer/TYPE])
        args (object-array [(int 7)])]
    (doseq [i (range 1100)]
      (let [method (.getMethod cls (str "m" i) params)]
        (assert (= (+ 7 i) (.invoke method nil args))))))
  (println (Example/concat "total" (Example/sum 10) true)))
