(ns app.helper)
(defmacro twice [expr] `(let [x# ~expr] (+ x# x#)))
(defn square [x] (* x x))
