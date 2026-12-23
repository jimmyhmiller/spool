(ns spool.java.currency
  "java.util.Currency, with the data of ICU."
  (:require [spool.java :refer [defclass! defstatics!]])
  (:import (java.util Currency Locale Locale$Category)))

(defn- required [x] (when (nil? x) (throw (NullPointerException.))) x)
(defn- icu-name [^Locale l] (.replace (.toLanguageTag ^Locale (required l)) \- \_))
(defn- here [] (Locale/getDefault Locale$Category/DISPLAY))
(defn- about [what code] (spool.host/currency what code nil))
(defn- text [what code locale]
  (let [s (spool.host/currency what code (icu-name locale))]
    ;; ICU has another symbol for a use within the country.
    (if (= "" s) code s)))

(defclass! "java.util.Currency" ["java.io.Serializable"]
  (fn [code]
    (proxy [Object] []
      (getCurrencyCode [] code) (toString [] code)
      (getDefaultFractionDigits [] (if (#{"XXX" "XAU" "XAG" "XPT" "XPD" "XTS" "XDR"} code) -1 (about "digits" code)))
      (getNumericCode [] (about "number" code)) (getNumericCodeAsString [] (format "%03d" (about "number" code)))
      (getSymbol ([] (text "symbol" code (here))) ([locale] (text "symbol" code locale)))
      (getDisplayName ([] (text "name" code (here))) ([locale] (text "name" code locale))))))

;; There is one instance of each.
(def ^:private made (atom {}))
(defn- currency [code]
  (or (@made code) (get (swap! made (fn [m] (if (m code) m (assoc m code (Currency. code))))) code)))
(defn- of-code [code]
  (if (and (re-matches #"[A-Z]{3}" (required code)) (pos? (about "number" code))) (currency code) (throw (IllegalArgumentException.))))
(defn- of-locale [^Locale l]
  (when-not (re-matches #"[a-zA-Z]{2}" (.getCountry ^Locale (required l))) (throw (IllegalArgumentException.)))
  (some-> (spool.host/currency "of-locale" "" (icu-name l)) currency))
(defstatics! "java.util.Currency"
  {"getInstance" (fn [x] (if (instance? Locale x) (of-locale x) (of-code x)))
   "getAvailableCurrencies" (fn [] (throw (UnsupportedOperationException. "Currency.getAvailableCurrencies is not implemented")))})
