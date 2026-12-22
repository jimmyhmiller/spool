(ns spool.java.resource-bundle
  "Property resource bundles on the active classpath."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [spool.java :refer [defclass! defstatics!]])
  (:import [java.util Locale Properties ResourceBundle PropertyResourceBundle MissingResourceException]))

(defclass! "java.util.MissingResourceException" ["java.lang.RuntimeException"]
  (fn [message class-name key]
    (proxy [RuntimeException] [message]
      (getClassName [] class-name)
      (getKey [] key))))

(defclass! "java.util.ResourceBundle" ["java.lang.Object"])

(defn- required [value]
  (or value (throw (NullPointerException.))))

(defn- read-properties [input]
  (let [p (Properties.)]
    (.load p (if (instance? java.io.Reader input) input (io/reader input :encoding "UTF-8")))
    p))

(defn- bundle [base locale ^Properties props]
  (let [lookup (fn [key]
                 (or (.getProperty props (required key))
                     (throw (MissingResourceException.
                              (str "Can't find resource for bundle java.util.PropertyResourceBundle, key " key)
                              "java.util.PropertyResourceBundle" key))))]
    (proxy [Object] []
      (getBaseBundleName [] base)
      (getLocale [] locale)
      (getObject [key] (lookup key))
      (getString [key] (lookup key))
      (getStringArray [key] (cast (class (make-array String 0)) (lookup key)))
      (containsKey [key] (.containsKey props (required key)))
      (getKeys [] (.propertyNames props))
      (keySet [] (.stringPropertyNames props)))))

(defclass! "java.util.PropertyResourceBundle" ["java.util.ResourceBundle"]
  (fn
    ([input] (bundle nil nil (read-properties input)))
    ([base locale props] (bundle base locale props))))

(defn- candidates [^Locale locale]
  (let [language (.getLanguage locale)
        region (.getCountry locale)
        variant (.getVariant locale)]
    (concat
      (when (seq language) [(Locale. language)])
      (when (seq region) [(Locale. language region)])
      (when (seq variant)
        (map #(Locale. language region %)
             (reductions #(str %1 "_" %2) (str/split variant #"_")))))))

(defn- resolve-bundle [base requested loader]
  (let [path (str/replace base "." "/")
        locate (fn [locale]
                 (let [resource (str path (when (seq (str locale)) (str "_" locale)) ".properties")
                       url (if loader (.getResource ^ClassLoader loader resource) (io/resource resource))]
                   (when url [locale url])))
        specific (seq (keep locate (candidates requested)))
        fallbacks (when (and (not specific) (not= requested (Locale/getDefault)))
                    (keep locate (candidates (Locale/getDefault))))
        files (concat (keep locate [Locale/ROOT]) (or specific fallbacks))
        p (Properties.)]
    (when-not (seq files)
      (throw (MissingResourceException.
               (str "Can't find bundle for base name " base ", locale " requested) base "")))
    (doseq [[_ url] files]
      (with-open [reader (io/reader url :encoding "UTF-8")]
        (.load p reader)))
    (PropertyResourceBundle. base (first (last files)) p)))

(def ^:private bundles (atom {}))

(defn- get-bundle
  ([base] (get-bundle base (Locale/getDefault)))
  ([base locale] (get-bundle base locale nil))
  ([base locale loader]
   (let [key [(required base) (required locale) loader (Locale/getDefault)]]
     (or (@bundles key)
         (let [found (resolve-bundle base locale loader)]
           (get (swap! bundles #(if (contains? % key) % (assoc % key found))) key))))))

(defstatics! "java.util.ResourceBundle"
  {"getBundle" get-bundle
   "clearCache" (fn
                  ([] (reset! bundles {}) nil)
                  ([loader]
                   (required loader)
                   (swap! bundles #(into {} (remove (fn [[k _]] (= loader (nth k 2))) %)))
                   nil))})
