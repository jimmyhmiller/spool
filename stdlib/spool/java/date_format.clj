(ns spool.java.date-format
  "The formats that java.text.DateFormat makes for a locale, and
  java.text.DateFormatSymbols. The patterns and names are those of ICU."
  (:require [spool.java :refer [defclass! defstatics!]]
            [spool.time.enums :as e])
  (:import (java.text SimpleDateFormat)
           (java.util Locale)))

(defn- here [] (Locale/getDefault java.util.Locale$Category/FORMAT))
(defn- checked [what style]
  (if (#{0 1 2 3} style) style (throw (IllegalArgumentException. (str "Illegal " what " style " style)))))
(defn- date-format
  "A format for a date, a time or both, by the numbers of their styles."
  [date time locale]
  (when (nil? locale) (throw (NullPointerException. "locale")))
  (SimpleDateFormat. ^String (e/style-pattern (if date (checked "date" date) -1) (if time (checked "time" time) -1) locale) ^Locale locale))

(defstatics! "java.text.DateFormat"
  {"FULL" 0 "LONG" 1 "MEDIUM" 2 "SHORT" 3 "DEFAULT" 2
   "getInstance" (fn [] (date-format 3 3 (here)))
   "getDateInstance" (fn ([] (date-format 2 nil (here))) ([style] (date-format style nil (here))) ([style locale] (date-format style nil locale)))
   "getTimeInstance" (fn ([] (date-format nil 2 (here))) ([style] (date-format nil style (here))) ([style locale] (date-format nil style locale)))
   "getDateTimeInstance" (fn ([] (date-format 2 2 (here))) ([date time] (date-format date time (here)))
                           ([date time locale] (date-format date time locale)))
   "getAvailableLocales" (fn [] (throw (UnsupportedOperationException. "Spool has no list of the locales of ICU")))})

(def ^:private day 86400000)
(defn- symbols
  "The names of a locale by the methods that get them, as vectors."
  [locale]
  (when (nil? locale) (throw (NullPointerException. "locale")))
  ;; The epoch begins with a Thursday, 31 days before the 1st of February.
  (let [months (fn [pattern] (conj (mapv #(e/localized pattern (* day (+ 14 (* 30.5 %))) locale) (range 12)) ""))
        days (fn [pattern] (into [""] (map #(e/localized pattern (* day (+ 3 %)) locale)) (range 7)))]
    {:months (months "MMMM") :short-months (months "MMM") :weekdays (days "EEEE") :short-weekdays (days "EEE")
     :am-pm [(e/localized "a" 0 locale) (e/localized "a" (* 13 3600000) locale)]
     :eras [(e/localized "G" (* -800000 day) locale) (e/localized "G" 0 locale)]}))

(defclass! "java.text.DateFormatSymbols" ["java.io.Serializable" "java.lang.Cloneable"]
  (fn ([] (java.text.DateFormatSymbols. (here)))
      ([locale]
       (let [state (atom (symbols locale))
             texts #(into-array String (% @state))
             put (fn [k xs] (when (nil? xs) (throw (NullPointerException.))) (swap! state assoc k (vec xs)) nil)]
         (proxy [Object] []
           (getMonths [] (texts :months)) (getShortMonths [] (texts :short-months))
           (getWeekdays [] (texts :weekdays)) (getShortWeekdays [] (texts :short-weekdays))
           (getAmPmStrings [] (texts :am-pm)) (getEras [] (texts :eras))
           (setMonths [xs] (put :months xs)) (setShortMonths [xs] (put :short-months xs))
           (setWeekdays [xs] (put :weekdays xs)) (setShortWeekdays [xs] (put :short-weekdays xs))
           (setAmPmStrings [xs] (put :am-pm xs)) (setEras [xs] (put :eras xs)))))))
(defstatics! "java.text.DateFormatSymbols"
  {"getInstance" (fn ([] (java.text.DateFormatSymbols. (here))) ([locale] (java.text.DateFormatSymbols. locale)))})
