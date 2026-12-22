; The runtime follows a java.util.Locale, which is a class of a library. This
; one stands for the class of jolt-lang/time.
(ns locales
  (:require [spool.host :as host])
  (:import (java.text NumberFormat SimpleDateFormat)))

(defn locale [tag] (host/ref-put! (host/tagged-table :locales/locale) :tag tag))
(defn locale? [x] (and (host/table? x) (= :locales/locale (host/ref-get x :spool/type))))
(__register-class-methods! :locales/locale {"toLanguageTag" (fn [l] (host/ref-get l :tag))})
(__register-class! locale? (fn [_] "java.util.Locale") (fn [_] ["java.util.Locale" "java.lang.Object"]))

(defmacro thrown [form]
  `(try ~form :none (catch Throwable e# [(.getName (class e#)) (ex-message e#)])))
(defn check [expected actual]
  (when-not (= expected actual) (throw (ex-info "Mismatch" {:expected expected :actual actual}))))
(def root (locale "und"))
(def us (locale "en-US"))
(def german (locale "de-DE"))
(def turkish (locale "tr-TR"))

; The case of letters
(check ["TİTLE I" "title ı"] [(.toUpperCase "title ı" turkish) (.toLowerCase "TİTLE I" turkish)])
(check ["TİTLE" "ı"] [(.toUpperCase "title" (locale "az")) (.toLowerCase "I" (locale "az"))])
(check "i̇̀" (.toLowerCase "Ì" (locale "lt")))
(check ["TITLESS" "title"] [(.toUpperCase "titleß" german) (.toLowerCase "TITLE" german)])
(check ["TITLE" "title"] [(.toUpperCase "title" root) (.toLowerCase "TITLE" root)])
(check ["TITLE" "title"] [(.toUpperCase "title") (.toLowerCase "TITLE")])
(check ["TİTLE" "TITLE"] (map (fn [l] (.toUpperCase "title" l)) [turkish us]))
(check "java.lang.NullPointerException" (first (thrown (.toUpperCase "title" nil))))
(check "java.lang.ClassCastException" (first (thrown (.toUpperCase "title" "tr"))))

; String.format
(defn fmt [l s & xs] (String/format l s (to-array xs)))
(check "1.234.567,89|1234567,89|-007,5" (fmt german "%,.2f|%.2f|%06.1f" 1234567.891 1234567.891 -7.5))
(check "1,234,567.89" (fmt us "%,.2f" 1234567.891))
(check "1,234,567.89" (fmt root "%,.2f" 1234567.891))
(check "1,234.5" (fmt nil "%,.1f" 1234.5))
(check "1.234.567|(1.234)|ff|1,500000e+03" (fmt german "%,d|%(,d|%x|%e" 1234567 -1234 255 1500.0))
(check "12.345,679" (fmt german "%,.3f" 12345.6789M))
(check "TİTLE TITLE" (str (fmt turkish "%S" "title") " " (fmt us "%S" "title")))
(check "plain" (String/format "plain" (to-array [])))
(check "1.50" (String/format "%.2f" (to-array [1.5])))
(check "1.50" (format "%.2f" 1.5))
(check "1,5 1.5" (let [w (java.io.StringWriter.) p (java.io.PrintWriter. w)]
                   (.printf p german "%.1f " (to-array [1.5])) (.format p "%.1f" (to-array [1.5])) (.flush p) (str w)))

; Dates
(def date (java.util.Date. 1766145805000))
(check "Dezember Freitag" (fmt german "%1$tB %1$tA" date))
(check "décembre vendredi" (fmt (locale "fr-FR") "%1$tB %1$tA" date))
(check "Freitag, 19. Dezember 2025" (.format (SimpleDateFormat. "EEEE, d. MMMM yyyy" german) date))
(check "December" (.format (SimpleDateFormat. "MMMM" us) date))
(let [f (SimpleDateFormat. "d MMMM yyyy" german)] (check "19 Dezember 2025" (.format f (.parse f (.format f date)))))
(check "java.lang.UnsupportedOperationException"
       (let [f (SimpleDateFormat. "z" german)] (.setTimeZone f (java.util.TimeZone/getTimeZone "America/New_York")) (first (thrown (.format f date)))))

(check ["Dec Fri" "Dec Fri" "December Friday"] (map (fn [l] (fmt l "%1$tB %1$tA" date)) [root (locale "tlh") us]))
(check "Fri Dec" (.format (SimpleDateFormat. "EEEE MMMM" root) date))
(check "Fri Dec" (.format (SimpleDateFormat. "EEEE MMMM" "tlh") date))

; A locale without data of its own has those of its language, or of ROOT.
(check ["1.234,5" "1,234.5" "1,234.5"] (map (fn [tag] (fmt (locale tag) "%,.1f" 1234.5)) ["de-US" "xx-YY" "zh-TW"]))
(check ["java.lang.UnsupportedOperationException" "The extensions of a locale are not implemented: de-u-nu-thai"]
       (thrown (fmt (locale "de-u-nu-thai") "%d" 1)))

; java.text.NumberFormat
(check ["1.234.567,891" "1,234,567.891"] (map (fn [l] (.format (NumberFormat/getInstance l) 1234567.891)) [german us]))
(check 1234.5 (.parse (NumberFormat/getInstance german) "1.234,5"))
(check "1,234,567" (.format (NumberFormat/getInstance (locale "gu-IN")) 1234567))

; The symbols that a library registers are used first.
(host/register-extension! :number-symbols "de-DE" {:decimal-sep "," :grouping-sep "_"})
(check ["1_234,5" "1_234,5"] [(fmt german "%,.1f" 1234.5) (.format (NumberFormat/getInstance german) 1234.5)])
(check "1.234,5" (fmt (locale "de") "%,.1f" 1234.5))
(println "Locales OK")
