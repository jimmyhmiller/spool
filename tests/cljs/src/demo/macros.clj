(ns demo.macros)

(defmacro twice [value]
  `(let [x# ~value] (+ x# x#)))
