(ns spool.java.changes
  "The listeners of java.beans: PropertyChangeSupport and VetoableChangeSupport, which
  tell them of the changes of a bean, and the events that they get."
  (:require [spool.java :refer [defclass!]])
  (:import (java.util EventObject)))

(set! *warn-on-reflection* true)

(defn- state [x] (spool.host/proxy-arguments x))

;; -- events -----------------------------------------------------------------------------
;; The state is an atom with a map.

(defn- event-text [e]
  (let [{:keys [source property old new id index]} @(state e)]
    (str (.getName (class e)) "[propertyName=" property (when index (str "; index=" index))
         "; oldValue=" (if (nil? old) "null" old) "; newValue=" (if (nil? new) "null" new)
         "; propagationId=" (if (nil? id) "null" id) "; source=" source "]")))
(defn- event! [e source property old new index]
  (when (nil? source) (throw (IllegalArgumentException. "null source")))
  (spool.host/proxy-state! e (atom {:source source :property property :old old :new new :index index})))
(def ^:private event-methods
  {"getSource" (fn [e] (:source @(state e)))
   "source" (fn [e] (:source @(state e)))
   "getPropertyName" (fn [e] (:property @(state e)))
   "getOldValue" (fn [e] (:old @(state e)))
   "getNewValue" (fn [e] (:new @(state e)))
   "getPropagationId" (fn [e] (:id @(state e)))
   "setPropagationId" (fn [e id] (swap! (state e) assoc :id id) nil)
   "toString" event-text})

(defclass! "java.beans.PropertyChangeEvent" ["java.util.EventObject"]
  (fn [source property old new] (proxy [java.beans.PropertyChangeEvent] [source property old new])))
(spool.host/base-methods! "java.beans.PropertyChangeEvent"
  (assoc event-methods "<init>" (fn [e source property old new] (event! e source property old new nil))))
(defclass! "java.beans.IndexedPropertyChangeEvent" ["java.beans.PropertyChangeEvent"]
  (fn [source property old new index] (proxy [java.beans.IndexedPropertyChangeEvent] [source property old new index])))
(spool.host/base-methods! "java.beans.IndexedPropertyChangeEvent"
  (assoc event-methods
         "<init>" (fn [e source property old new index] (event! e source property old new (int index)))
         "getIndex" (fn [e] (:index @(state e)))))

(defclass! "java.beans.PropertyVetoException" ["java.lang.Exception"]
  (fn [^String message event] (proxy [Exception] [message] (getPropertyChangeEvent [] event))))

;; -- listeners --------------------------------------------------------------------------

(definterface OfChange (^void propertyChange [^java.beans.PropertyChangeEvent event]))
(definterface OfVetoableChange (^void vetoableChange [^java.beans.PropertyChangeEvent event]))
(defclass! "java.beans.PropertyChangeListener" ["java.util.EventListener" "spool.java.changes.OfChange"])
(defclass! "java.beans.VetoableChangeListener" ["java.util.EventListener" "spool.java.changes.OfVetoableChange"])
(defclass! "java.util.EventListenerProxy" ["java.lang.Object" "java.util.EventListener"])

;; A listener of one property, in the list of all.
(defclass! "java.beans.PropertyChangeListenerProxy" ["java.util.EventListenerProxy" "java.beans.PropertyChangeListener"]
  (fn [property ^java.beans.PropertyChangeListener listener]
    (proxy [java.beans.PropertyChangeListener] []
      (getPropertyName [] property) (getListener [] listener) (propertyChange [event] (.propertyChange listener event)))))
(defclass! "java.beans.VetoableChangeListenerProxy" ["java.util.EventListenerProxy" "java.beans.VetoableChangeListener"]
  (fn [property ^java.beans.VetoableChangeListener listener]
    (proxy [java.beans.VetoableChangeListener] []
      (getPropertyName [] property) (getListener [] listener) (vetoableChange [event] (.vetoableChange listener event)))))

;; -- support ----------------------------------------------------------------------------
;; The state is {:source, :listeners}, with an atom of the listeners by property, and
;; those of all properties by nil. One that was added twice hears twice.

(defn- without [listeners listener]
  (let [[before [_ & after]] (split-with #(not (.equals ^Object listener %)) listeners)] (into (vec before) after)))

(defn- support-methods
  "The methods that both kinds have. ONE is the name of the kind in those of a single
  listener, PROXY the class of the listeners of one property."
  [one ^Class of ^Class proxy-class proxied]
  (let [listeners (fn [s] (:listeners (state s)))
        ;; A listener of one property that a list gave stands for that property.
        unwrapped (fn [property listener]
                    (if (instance? proxy-class listener)
                      (let [[own inner] (proxied listener)] (recur (or property own) inner))
                      [property listener]))
        add! (fn [s property listener] (when listener (swap! (listeners s) update property (fnil conj []) listener)) nil)
        remove! (fn [s property listener]
                  (when listener
                    (swap! (listeners s) (fn [all] (let [left (without (get all property) listener)] (if (seq left) (assoc all property left) (dissoc all property))))))
                  nil)
        change (fn [change!]
                 (fn ([s listener] (let [[property listener] (unwrapped nil listener)] (change! s property listener)))
                   ([s property listener] (when property (change! s property (second (unwrapped property listener)))))))
        make (fn [property listener] (clojure.lang.Reflector/invokeConstructor proxy-class (object-array [property listener])))]
    {"<init>" (fn [s source]
                (when (nil? source) (throw (NullPointerException.)))
                (spool.host/proxy-state! s {:source source :listeners (atom {})}))
     (str "add" one) (change add!)
     (str "remove" one) (change remove!)
     (str "get" one "s") (fn ([s] (let [all @(listeners s)]
                                    (into-array of (concat (get all nil) (for [[property ls] all :when property l ls] (make property l))))))
                           ([s property] (into-array of (when property (get @(listeners s) property)))))
     "hasListeners" (fn [s property] (let [all @(listeners s)] (or (contains? all nil) (contains? all property))))}))

(defn- hearers [s property]
  (let [all @(:listeners (state s))] (if (nil? property) (get all nil) (into (vec (get all nil)) (get all property)))))
(defn- changed? [^Object old new] (or (nil? old) (nil? new) (not (.equals old new))))
(defn- event ^java.beans.PropertyChangeEvent [s property old new] (java.beans.PropertyChangeEvent. (:source (state s)) property old new))

(defn- tell! [s ^java.beans.PropertyChangeEvent e]
  (when (changed? (.getOldValue e) (.getNewValue e))
    (doseq [^java.beans.PropertyChangeListener l (hearers s (.getPropertyName e))] (.propertyChange l e))))

(defclass! "java.beans.PropertyChangeSupport" ["java.lang.Object" "java.io.Serializable"]
  (fn [source] (proxy [java.beans.PropertyChangeSupport] [source])))
(spool.host/base-methods! "java.beans.PropertyChangeSupport"
  (assoc (support-methods "PropertyChangeListener" java.beans.PropertyChangeListener java.beans.PropertyChangeListenerProxy
                          (fn [^java.beans.PropertyChangeListenerProxy p] [(.getPropertyName p) (.getListener p)]))
         "firePropertyChange" (fn ([s e] (tell! s e)) ([s property old new] (when (changed? old new) (tell! s (event s property old new)))))
         "fireIndexedPropertyChange" (fn [s property index old new]
                                       (when (changed? old new)
                                         (tell! s (java.beans.IndexedPropertyChangeEvent. (:source (state s)) property old new index))))))

(defn- ask!
  "Ask the listeners about a change. If one refuses, those that agreed hear of the
  change back."
  [s ^java.beans.PropertyChangeEvent e]
  (when (changed? (.getOldValue e) (.getNewValue e))
    (let [property (.getPropertyName e)]
      (loop [[^java.beans.VetoableChangeListener l & more] (hearers s property) agreed []]
        (when l
          (try (.vetoableChange l e)
               (catch java.beans.PropertyVetoException veto
                 (let [back (event s property (.getNewValue e) (.getOldValue e))]
                   (doseq [^java.beans.VetoableChangeListener l agreed]
                     (try (.vetoableChange l back) (catch java.beans.PropertyVetoException _ nil))))
                 (throw veto)))
          (recur more (conj agreed l)))))))

(defclass! "java.beans.VetoableChangeSupport" ["java.lang.Object" "java.io.Serializable"]
  (fn [source] (proxy [java.beans.VetoableChangeSupport] [source])))
(spool.host/base-methods! "java.beans.VetoableChangeSupport"
  (assoc (support-methods "VetoableChangeListener" java.beans.VetoableChangeListener java.beans.VetoableChangeListenerProxy
                          (fn [^java.beans.VetoableChangeListenerProxy p] [(.getPropertyName p) (.getListener p)]))
         "fireVetoableChange" (fn ([s e] (ask! s e)) ([s property old new] (when (changed? old new) (ask! s (event s property old new)))))))
