(ns app.helper)
;; The loader gives each file its own binding of the compiler flags.
(set! *warn-on-reflection* true)
(set! *unchecked-math* true)
(defmacro twice [expr] `(let [x# ~expr] (+ x# x#)))
;; eval and load-string in a macro run at once, even in a build.
(defmacro constant [expr] (eval expr))
(defmacro loaded [text] (load-string text))
(defn square [x] (* x x))
;; A library runs completely while it is compiled, so macros see its state.
(def registry (atom {}))
(swap! registry assoc :answer 42)
(defmacro registered [k] (get @registry k))
