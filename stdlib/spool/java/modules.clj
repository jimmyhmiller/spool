(ns spool.java.modules
  "java.lang.module.ModuleFinder, with which tools list the classes of Java.
  There is one module, with the classes that exist in this runtime."
  (:require [clojure.string :as str]
            [spool.java :refer [defclass! defstatics!]]))

(doseq [name ["java.lang.module.ModuleFinder" "java.lang.module.ModuleReference"
              "java.lang.module.ModuleReader" "java.lang.module.ModuleDescriptor"]]
  (defclass! name ["java.lang.Object"]))

(defn- object [tag class]
  (doto (spool.host/tagged-table tag) (spool.host/ref-put! :class class)))

(defn- entries []
  (map #(str (str/replace % "." "/") ".class") (sort (spool.host/known-classes))))

(__register-class-methods! :module-reader
  {"list" (fn [_] (.stream ^java.util.Collection (vec (entries))))
   "close" (fn [_] nil)})
(__register-class-methods! :module-descriptor
  {"name" (fn [_] "java.base")
   "toString" (fn [_] "module { name: java.base }")})
(__register-class-methods! :module-reference
  {"open" (fn [_] (object :module-reader "java.lang.module.ModuleReader"))
   "descriptor" (fn [_] (object :module-descriptor "java.lang.module.ModuleDescriptor"))})
(__register-class-methods! :module-finder
  {"findAll" (fn [_] #{(object :module-reference "java.lang.module.ModuleReference")})
   "find" (fn [_ name]
            (if (= name "java.base")
              (java.util.Optional/of (object :module-reference "java.lang.module.ModuleReference"))
              (java.util.Optional/empty)))})
(defstatics! "java.lang.module.ModuleFinder"
  {"ofSystem" (fn [] (object :module-finder "java.lang.module.ModuleFinder"))})
