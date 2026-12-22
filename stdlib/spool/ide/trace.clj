(ns spool.ide.trace
  "Shows the calls of functions while they run."
  (:require [clojure.string :as str]))

(defonce ^:private traced (atom {}))
(defonce ^{:doc "Functions that get each event. Without any, calls are printed."} listeners (atom {}))
(def ^:private ^:dynamic *depth* 0)

(defn- short-text [x] (binding [*print-length* 10 *print-level* 4] (try (pr-str x) (catch Exception _ (str "#<" (class x) ">")))))
(defn- event! [{:keys [phase name depth args value] :as e}]
  (if-let [fs (seq (vals @listeners))]
    (doseq [f fs] (f e))
    (let [bars (str/join (repeat depth "│ "))]
      (println (case phase
                 "call" (str bars "(" (str/join " " (cons name args)) ")")
                 "return" (str bars "└─→ " value)
                 "throw" (str bars "└─✕ " value))))))

(defn- wrap [f n]
  (fn [& args]
    (let [depth *depth* id (str (random-uuid)) base {:name n :depth depth :id id}]
      (event! (assoc base :phase "call" :args (mapv short-text args)))
      (try (let [r (binding [*depth* (inc depth)] (apply f args))]
             (event! (assoc base :phase "return" :value (short-text r)))
             r)
           (catch Throwable e
             (event! (assoc base :phase "throw" :value (str e)))
             (throw e))))))

(defn traceable? [v] (and (bound? v) (fn? @v) (not (:macro (meta v))) (not= 'clojure.core (ns-name (:ns (meta v))))))
(defn traced? [v] (let [t (get @traced v)] (and (some? t) (identical? (:wrapped t) @v))))
(defn trace! [v]
  (when-not (traced? v)
    (let [f @v w (wrap f (subs (str v) 2))]
      (swap! traced assoc v {:original f :wrapped w})
      (alter-var-root v (constantly w)) (alter-meta! v assoc :spool.ide.trace/traced true))))
(defn untrace! [v]
  (when-let [{:keys [original wrapped]} (get @traced v)]
    ;; One that was defined anew in the meantime stays as it is.
    (when (identical? wrapped @v) (alter-var-root v (constantly original)))
    (alter-meta! v dissoc :spool.ide.trace/traced)
    (swap! traced dissoc v)))
(defn traced-vars [] (filter traced? (keys @traced)))
