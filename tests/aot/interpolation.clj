;; Forms in texts.
(require '[clojure.core.strint :refer [<<]])
(defmacro check [expected actual] `(let [e# ~expected a# ~actual] (assert (= e# a#) (str '~actual " gave " (pr-str a#)))))
(let [v 30.5 m {:a [1 2 3]}]
  (check "This trial required 30.5ml of solution." (<< "This trial required ~{v}ml of solution."))
  (check "The total is 6." (<< "The total is ~(->> m :a (apply +))."))
  (check "a~b ~{ c)" (<< "a~b ~{\"~{\"} c)"))
  (check "30.530.5" (<< "~{v}~{ v }"))
  (check "x}y30.5" (<< "~(str \"x}\" \\y)" "~{v}"))
  (check "" (<< "")) (check "~" (<< "~")))
(assert (= :no (try (eval '(clojure.core.strint/<< "~{a b}")) (catch Throwable _ :no))))
(println "Interpolation OK")
