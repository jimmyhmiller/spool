(ns spool.java.locale-category
  "The two JVM locale categories are available even with a library-supplied Locale."
  (:require [spool.host :as host]))

(__register-class!
  #(and (host/table? %) (= :spool.java/locale-category (host/ref-get % :spool/type)))
  (constantly "java.util.Locale$Category")
  (constantly ["java.util.Locale$Category" "java.lang.Enum" "java.lang.Object"]))

(host/register-enum! "java.util.Locale$Category"
  (mapv (fn [name] [name (host/tagged-table :spool.java/locale-category)]) ["DISPLAY" "FORMAT"]))
