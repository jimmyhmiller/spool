(ns spool.java.compiler
  "The classes of the JVM's compiler with which code walkers, like riddley,
  describe the scope that they are in. Spool's analyzer doesn't use them."
  (:require [spool.java :refer [defclass! defstatics!]]))

(defclass! "clojure.lang.Compiler$Expr" ["java.lang.Object"])
(defclass! "clojure.lang.Compiler$ObjExpr" ["java.lang.Object" "clojure.lang.Compiler$Expr"]
  (fn [tag] (proxy [Object] [] (tag [] tag))))
(defclass! "clojure.lang.Compiler$ObjMethod" ["java.lang.Object"]
  (fn [objx parent] (proxy [Object] [] (objx [] objx) (parent [] parent))))

(defn- class-of-tag [tag]
  (or (when (class? tag) tag)
      (let [c (resolve tag)] (when (class? c) c))
      (throw (IllegalArgumentException. (str "Unable to resolve classname: " tag)))))

;; The bindings in &env are of this class too, but come from the analyzer.
(defclass! "clojure.lang.Compiler$LocalBinding" ["java.lang.Object"]
  (fn [idx sym tag init argument? root]
    (proxy [Object] []
      (idx [] idx) (sym [] sym) (tag [] tag) (init [] init) (isArg [] argument?) (clearPathRoot [] root)
      (name [] (munge (name sym)))
      (hasJavaClass [] (or (some? tag) (boolean (some-> init .hasJavaClass))))
      (getJavaClass [] (if tag (class-of-tag tag) (.getJavaClass init)))
      (getPrimitiveType [] nil))))
;; The class that riddley has in Java. The class of a local without a hint is not
;; known here, so its binding has none.
(defclass! "riddley.Util" ["java.lang.Object"])
(defstatics! "riddley.Util"
  {"localBinding" (fn [idx sym tag _form] (clojure.lang.Compiler$LocalBinding. idx sym tag nil false nil))
   "localArgument" (fn [idx sym tag] (clojure.lang.Compiler$LocalBinding. idx sym tag nil true nil))})
