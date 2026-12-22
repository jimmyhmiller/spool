(ns spool.java
  "Java classes in Clojure, for the ones that libraries ship as class files. A
  namespace that defines some is declared as their provider in
  src/compiler/namespace.coil and is loaded when a program refers to one.")

(defn defclass!
  "Define a class by its name and the names of its superclass and interfaces.
  make takes the arguments of the constructor and answers a proxy of these,
  which becomes an instance of the class. Without make, the class can't be
  instantiated, unless it is a Throwable, which needs none."
  ([name bases] (spool.host/declare-class! name bases) nil)
  ([name bases make]
   (let [class (spool.host/declare-class! name bases)]
     (__register-class-ctor! name (fn [& args] (spool.host/classify-proxy! class (apply make args)))))))

(defn defstatics! [name members] (__register-class-statics! name members))
