(ns spool.java.beans
  "java.beans.Introspector: the properties of a class, from its public methods."
  (:require [spool.java :refer [defclass! defstatics!]])
  (:import (java.lang.reflect Method Modifier)))

(definterface Descriptor
  (^String getName []) (^String getDisplayName []) (^Class getPropertyType [])
  (^java.lang.reflect.Method getReadMethod []) (^java.lang.reflect.Method getWriteMethod []))
(defclass! "java.beans.FeatureDescriptor" ["java.lang.Object"])
(defclass! "java.beans.PropertyDescriptor" ["java.beans.FeatureDescriptor" "spool.java.beans.Descriptor"]
  (fn [property getter setter]
    (let [type (if getter (.getReturnType ^Method getter) (aget (.getParameterTypes ^Method setter) 0))]
      (proxy [Descriptor] []
        (getName [] property) (getDisplayName [] property) (getPropertyType [] type) (getReadMethod [] getter) (getWriteMethod [] setter)
        (toString [] (str "java.beans.PropertyDescriptor[name=" property "; propertyType=" type "]"))))))
(defclass! "java.beans.IntrospectionException" ["java.lang.Exception"])
(definterface Info (getPropertyDescriptors []))
(defclass! "java.beans.BeanInfo" ["spool.java.beans.Info"])

(defn- decapitalize [^String s]
  (if (or (= "" s) (and (< 1 (count s)) (Character/isUpperCase (.charAt s 0)) (Character/isUpperCase (.charAt s 1)))) s
      (str (Character/toLowerCase (.charAt s 0)) (subs s 1))))

(defn- described [^Class c]
  (let [methods (remove (fn [^Method m] (Modifier/isStatic (.getModifiers m))) (.getMethods c))
        named (fn [^String prefix ^Method m] (let [n (.getName m)] (when (and (.startsWith n prefix) (< (count prefix) (count n))) (decapitalize (subs n (count prefix))))))
        takes (fn [n ^Method m] (= n (alength (.getParameterTypes m))))
        getters (reduce (fn [found ^Method m]
                          (let [type (.getReturnType m) p (when (and (takes 0 m) (not= Void/TYPE type)) (named "get" m)) q (when (and (takes 0 m) (= Boolean/TYPE type)) (named "is" m))]
                            ;; The method with is counts before the one with get.
                            (cond q (assoc found q m) (and p (not (contains? found p))) (assoc found p m) :else found)))
                        {} methods)
        setters (group-by (fn [m] (named "set" m)) (filter (fn [^Method m] (and (takes 1 m) (= Void/TYPE (.getReturnType m)) (named "set" m))) methods))]
    (for [p (sort (distinct (concat (keys getters) (keys setters))))
          :let [getter (getters p)
                setter (if getter (first (filter (fn [^Method m] (= (.getReturnType ^Method getter) (aget (.getParameterTypes m) 0))) (setters p))) (first (setters p)))]]
      (java.beans.PropertyDescriptor. p getter setter))))

(defstatics! "java.beans.Introspector"
  {"getBeanInfo" (fn [c & _]
                   (let [found (into-array java.beans.PropertyDescriptor (described c))]
                     (proxy [java.beans.BeanInfo] [] (getPropertyDescriptors [] found))))
   "decapitalize" decapitalize
   "flushCaches" (fn [] nil)})
