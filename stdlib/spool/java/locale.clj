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
  ([language country variant] (locale language country variant ""))
  ([language country variant script]
   (let [lang (str/lower-case (text language "language"))
         region (str/upper-case (text country "country"))
         variant (text variant "variant")]
     (impl/value :spool.time/locale {:lang lang :country region :variant variant :script script}))))

(defn- parts [l] (mapv #(impl/field l %) [:lang :country :variant :script]))
(defn- locale-string [l]
  (let [[lang country variant script] (parts l)]
    (str lang (when (or (seq country) (and (seq lang) (or (seq variant) (seq script)))) (str "_" country))
         (when (and (seq variant) (or (seq lang) (seq country))) (str "_" variant))
         (when (and (seq script) (or (seq lang) (seq country))) (str "_#" script)))))

(defn- language-tag [l]
  (let [[lang country variant script] (parts l)]
    (str/join "-" (remove empty? (concat [(if (empty? lang) "und" lang) script country]
                                         (str/split variant #"_"))))))

(defn- from-tag
  "The locale of a language tag. As in Java, what is not well formed ends it."
  [tag]
  (let [[lang & more] (str/split (text tag "languageTag") #"-")
        take-one (fn [re [x & more :as all]] (if (and x (re-matches re x)) [x more] ["" all]))]
    (if-not (re-matches #"[A-Za-z]{2,8}" lang) (locale "")
            (let [[script more] (take-one #"[A-Za-z]{4}" more) [country more] (take-one #"[A-Za-z]{2}|\d{3}" more)
                  [variants more] (split-with #(re-matches #"[A-Za-z0-9]{5,8}|\d[A-Za-z0-9]{3}" %) more)]
              (when (and (next more) (re-matches #"[A-WYZa-wyz0-9]" (first more)) (re-matches #"[A-Za-z0-9]{2,8}" (second more)))
                (throw (UnsupportedOperationException. (str "Spool has no locales with an extension: " tag))))
              (locale (if (= "und" (str/lower-case lang)) "" lang) country (str/join "_" variants) (str/capitalize script))))))

(impl/register-type! :spool.time/locale
  {:eq (fn [a b] (= (parts a) (parts b))) :hash #(hash (parts %)) :str locale-string
   :classes #{"java.util.Locale" "Locale" "java.lang.Cloneable" "Cloneable"}})

(declare default-for)
(defn- icu-name [l]
  (let [[lang country variant script] (parts l)]
    (str lang (when (seq script) (str "_" script)) (when (or (seq country) (seq variant)) (str "_" country)) (when (seq variant) (str "_" variant)))))
(defn- shown
  "The name of a part of the locale L, in the language of the locale IN."
  ([part l] (shown part l (default-for Locale$Category/DISPLAY)))
  ([part l in]
   (if (empty? (impl/field l (case part "language" :lang "country" :country "script" :script "variant" :variant))) ""
       (spool.host/locale-text part (icu-name l) (icu-name (required in "inLocale"))))))
(defn- shown-name
  ([l] (shown-name l (default-for Locale$Category/DISPLAY)))
  ([l in]
   (if (seq (impl/field l :lang)) (spool.host/locale-text "name" (icu-name l) (icu-name (required in "inLocale")))
       ;; Without a language the first of the other parts is the main one.
       (let [[main & more] (remove empty? (map #(shown % l in) ["script" "country" "variant"]))]
         (cond (nil? main) "" more (str main " (" (str/join ", " more) ")") :else main)))))
(defn- iso3 [part key l]
  (let [code (spool.host/locale-text part (icu-name l) nil)]
    (if (and (= "" code) (seq (impl/field l key)))
      (throw (java.util.MissingResourceException. (str "Couldn't find 3-letter " (subs part 5) " code for " (impl/field l key))
                                                  (str "FormatData_" (locale-string l)) (if (= key :lang) "ShortLanguage" "ShortCountry")))
      code)))

(__register-class-methods! :spool.time/locale
  {"getDisplayLanguage" (partial shown "language") "getDisplayCountry" (partial shown "country") "getDisplayScript" (partial shown "script")
   "getDisplayVariant" (partial shown "variant") "getDisplayName" shown-name
   "getISO3Language" (partial iso3 "iso3-language" :lang) "getISO3Country" (partial iso3 "iso3-country" :country)
   "getUnicodeLocaleAttributes" (constantly #{}) "getUnicodeLocaleKeys" (constantly #{}) "getExtensionKeys" (constantly #{})
   "getLanguage" #(impl/field % :lang) "getCountry" #(impl/field % :country)
   "getVariant" #(impl/field % :variant) "getScript" #(impl/field % :script)
   "stripExtensions" identity "hasExtensions" (constantly false) "toLanguageTag" language-tag "toString" locale-string})

(defn- names [kind] (str/split (spool.host/locale-names kind) #" "))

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

(defn- default-for [category] (get @defaults category))

(__register-class-ctor! "java.util.Locale" locale)
(__register-class-statics! "java.util.Locale"
  {"forLanguageTag" from-tag "of" locale
   "getISOCountries" #(into-array String (names "countries")) "getISOLanguages" #(into-array String (names "languages"))
   "getAvailableLocales" #(into-array Object (cons (locale "") (map (fn [n] (from-tag (str/replace n "_" "-"))) (names "locales"))))
   "getDefault" (fn ([] (:default @defaults))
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
