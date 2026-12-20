;; A Var that is defined within another top-level form exists for the
;; macros of later forms, also when the file is compiled ahead of time.
(defonce enabled false)
(defmacro when-enabled [& body] (when enabled `(do ~@body)))
(when-enabled (throw (ex-info "enabled" {})))

(let [prefix "item-"]
  (defn labelled [n] (str prefix n))
  (def labels (mapv labelled (range 3))))
(defmacro labels-now [] labels)
(assert (= ["item-0" "item-1" "item-2"] (labels-now)))

(when (= 1 1) (defn chosen [x] [:chosen x]))
(defmacro choose [x] (chosen x))
(assert (= [:chosen 5] (choose 5)))

;; The body of a function doesn't run while compiling.
(defn define-later! [] (def later (throw (ex-info "too early" {}))))
(assert (= "too early" (try (define-later!) (catch Exception e (ex-message e)))))

;; Other forms only run in the program.
(when (= 1 1) (when *compile-files* (throw (ex-info "compiling" {}))))
(println "Nested definitions OK")
