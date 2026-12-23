(ns spool.java.service-loader
  "java.util.ServiceLoader: the providers that META-INF/services names on the
  source roots and in jars, each made when it is asked for."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [spool.java :refer [defclass! defstatics!]])
  (:import (java.util ServiceConfigurationError)))

(defn- provider-names
  "The class names of the files for SERVICE, without comments, each once."
  [^Class service ^ClassLoader loader]
  (distinct
    (for [url (enumeration-seq (.getResources loader (str "META-INF/services/" (.getName service))))
          line (str/split-lines (slurp url))
          :let [name (str/trim (first (str/split line #"#" 2)))]
          :when (seq name)]
      name)))

(defn- provider [^Class service ^ClassLoader loader ^String name]
  (let [fail (fn [text cause] (throw (ServiceConfigurationError. (str (.getName service) ": Provider " name " " text) cause)))
        ^Class c (try (Class/forName name false loader)
                      (catch ClassNotFoundException _ (fail "not found" nil)))]
    (when-not (.isAssignableFrom service c) (fail "not a subtype" nil))
    (try (.newInstance c) (catch Throwable e (fail "could not be instantiated" e)))))

(defclass! "java.util.ServiceLoader" ["java.lang.Iterable"]
  (fn [^Class service loader]
    (when (nil? service) (throw (NullPointerException. "Service interface cannot be null")))
    (let [loader (or loader (clojure.lang.RT/baseLoader))
          ;; not map, which makes 32 at once from a chunk
          found (fn [] ((fn step [names] (lazy-seq (when-let [s (seq names)] (cons (provider service loader (first s)) (step (rest s))))))
                        (provider-names service loader)))
          providers (atom (found))]
      (proxy [Object] []
        (iterator [] (.iterator ^Iterable @providers))
        (findFirst [] (java.util.Optional/ofNullable (first @providers)))
        (reload [] (reset! providers (found)) nil)
        (toString [] (str "java.util.ServiceLoader[" (.getName service) "]"))))))

(defstatics! "java.util.ServiceLoader"
  {"load" (fn ([service] (java.util.ServiceLoader. service nil)) ([service loader] (java.util.ServiceLoader. service loader)))
   "loadInstalled" (fn [service] (java.util.ServiceLoader. service nil))})
