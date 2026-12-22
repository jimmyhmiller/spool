(ns spool.java.text
  "java.text.MessageFormat."
  (:require [clojure.string :as str]
            [spool.java :refer [defclass! defstatics!]])
  (:import (java.text DecimalFormat NumberFormat)))

(defn- bad [message] (throw (IllegalArgumentException. ^String message)))

(defn- split-pattern
  "The parts of a pattern: strings, and vectors with the number, the type and
  the style of an argument. A quote starts and ends literal text, and two of
  them are one quote."
  [^String pattern]
  (loop [i 0 text [] parts [] quoted false]
    (let [c (when (< i (count pattern)) (.charAt pattern i))
          done #(if (seq text) (conj parts (apply str text)) parts)]
      (cond
        (nil? c) (done)
        (and (= c \') (< (inc i) (count pattern)) (= \' (.charAt pattern (inc i)))) (recur (+ i 2) (conj text \') parts quoted)
        (= c \') (recur (inc i) text parts (not quoted))
        (and (= c \{) (not quoted))
        (let [end (loop [j (inc i) depth 1 q false]
                    (if (>= j (count pattern)) (bad "Unmatched braces in the pattern.")
                      (case (.charAt pattern j)
                        \' (recur (inc j) depth (not q))
                        \{ (recur (inc j) (if q depth (inc depth)) q)
                        \} (cond q (recur (inc j) depth q) (= depth 1) j :else (recur (inc j) (dec depth) q))
                        (recur (inc j) depth q))))
              [index type style] (str/split (subs pattern (inc i) end) #"," 3)
              n (try (Integer/parseInt (str/trim index)) (catch NumberFormatException _ (bad (str "can't parse argument number: " index))))]
          (when (neg? n) (bad (str "negative argument number: " index)))
          (recur (inc end) [] (conj (done) [n (some-> type str/trim str/lower-case) style]) false))
        :else (recur (inc i) (conj text c) parts quoted)))))

(defn- number [type style x]
  (case [type (some-> style str/trim)]
    (["number" nil] ["number" ""]) (.format (NumberFormat/getInstance) x)
    ["number" "integer"] (.format (NumberFormat/getIntegerInstance) x)
    ["number" "percent"] (.format (NumberFormat/getPercentInstance) x)
    (.format (DecimalFormat. ^String style) x)))

(defn- argument [[n type style] args]
  (cond
    (or (nil? args) (>= n (count args))) (str "{" n "}")
    (nil? (nth args n)) "null"
    :else
    (let [x (nth args n)]
      (cond
        (= type "number") (if (number? x) (number type style x) (bad "Cannot format given Object as a Number"))
        (seq type) (throw (UnsupportedOperationException. (str "java.text.MessageFormat: the type " type " is not supported by this runtime")))
        (number? x) (number "number" nil x)
        (instance? java.util.Date x)
        (throw (UnsupportedOperationException. "java.text.MessageFormat: dates are not supported by this runtime"))
        :else (str x)))))

(defn- render [parts args]
  (let [args (when args (vec args))]
    (apply str (map #(if (string? %) % (argument % args)) parts))))

(defclass! "java.text.MessageFormat" ["java.text.Format"]
  (fn ([pattern] (java.text.MessageFormat. pattern nil))
      ([pattern _]
       (let [state (atom [pattern (split-pattern pattern)])]
         (proxy [Object] []
           (applyPattern [p] (reset! state [p (split-pattern p)]) nil)
           (toPattern [] (first @state))
           (format [args] (render (second @state) args)))))))
(defstatics! "java.text.MessageFormat"
  {"format" (fn [pattern & args]
              ;; From Clojure the arguments are an array, too.
              (render (split-pattern pattern) (if (and (= 1 (count args)) (some-> (first args) class .isArray)) (first args) args)))})
