(ns spool.java.locale
  "Locale values and category defaults for formatters. The host resolves
  language tags against ICU when a number, date or string needs them."
  (:require [clojure.string :as str]
            [spool.java.locale-category]
            [spool.time.impl :as impl])
  (:import [java.util Locale Locale$Category]))

(defn- required [x name]
  (or x (throw (NullPointerException. name))))
(defn- text [x name] (cast String (required x name)))

(defn- locale
  ([language] (locale language ""))
  ([language country] (locale language country ""))
  ([language country variant]
   (let [lang (str/lower-case (text language "language"))
         region (str/upper-case (text country "country"))
         variant (text variant "variant")]
     (impl/value :spool.time/locale {:lang lang :country region :variant variant}))))

(defn- parts [l] (mapv #(impl/field l %) [:lang :country :variant]))
(defn- locale-string [l]
  (let [[lang country variant] (parts l)]
    (str lang (when (or (seq country) (and (seq lang) (seq variant))) (str "_" country))
         (when (and (seq variant) (or (seq lang) (seq country))) (str "_" variant)))))

(defn- language-tag [l]
  (let [[lang country variant] (parts l)]
    (str/join "-" (remove empty? (concat [(if (empty? lang) "und" lang) country]
                                         (str/split variant #"_"))))))

(impl/register-type! :spool.time/locale
  {:eq (fn [a b] (= (parts a) (parts b))) :hash #(hash (parts %)) :str locale-string
   :classes #{"java.util.Locale" "Locale" "java.lang.Cloneable" "Cloneable"}})

(__register-class-methods! :spool.time/locale
  {"getLanguage" #(impl/field % :lang) "getCountry" #(impl/field % :country)
   "getVariant" #(impl/field % :variant) "toLanguageTag" language-tag "toString" locale-string})

(defn- initial-defaults []
  (let [language (System/getProperty "user.language" "en")
        country (System/getProperty "user.country" "")
        variant (System/getProperty "user.variant" "")
        base (locale language country variant)
        category (fn [suffix]
                   (let [l (locale (System/getProperty (str "user.language." suffix) language)
                                   (System/getProperty (str "user.country." suffix) country)
                                   (System/getProperty (str "user.variant." suffix) variant))]
                     (if (= base l) base l)))]
    {:default base Locale$Category/DISPLAY (category "display") Locale$Category/FORMAT (category "format")}))

(defonce ^:private defaults (atom (initial-defaults)))

(__register-class-ctor! "java.util.Locale" locale)
(__register-class-statics! "java.util.Locale"
  {"getDefault" (fn ([] (:default @defaults))
                    ([category] (get @defaults (required category "category"))))
   "setDefault" (fn ([l] (required l "newLocale")
                     (reset! defaults {:default l Locale$Category/DISPLAY l Locale$Category/FORMAT l}) nil)
                    ([category l]
                     (swap! defaults assoc (required category "category") (required l "newLocale")) nil))
   "ROOT" (locale "") "ENGLISH" (locale "en") "US" (locale "en" "US")
   "UK" (locale "en" "GB") "GERMAN" (locale "de") "GERMANY" (locale "de" "DE")
   "FRENCH" (locale "fr") "FRANCE" (locale "fr" "FR") "JAPANESE" (locale "ja") "JAPAN" (locale "ja" "JP")
   "ITALIAN" (locale "it") "ITALY" (locale "it" "IT") "CANADA" (locale "en" "CA") "CANADA_FRENCH" (locale "fr" "CA")
   "CHINESE" (locale "zh") "KOREAN" (locale "ko") "KOREA" (locale "ko" "KR")
   "CHINA" (locale "zh" "CN") "PRC" (locale "zh" "CN") "TAIWAN" (locale "zh" "TW")
   "SIMPLIFIED_CHINESE" (locale "zh" "CN") "TRADITIONAL_CHINESE" (locale "zh" "TW")})
