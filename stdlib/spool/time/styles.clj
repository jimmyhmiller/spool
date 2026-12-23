(ns spool.time.styles
  "The enums of java.time.format: TextStyle, FormatStyle, SignStyle and ResolverStyle."
  (:require [clojure.string :as str]
            [spool.host :as host]
            [spool.time.impl :as impl]))

(defn- enum!
  "Makes an enum class, and answers its constants by their names."
  [tag class-name names]
  (let [constants (into {} (map-indexed (fn [i n] [n (impl/value tag {:name n :index i})])) names)
        name-of #(impl/field % :name) index #(impl/field % :index)]
    (impl/register-type! tag
      {:eq identical? :hash #(hash (name-of %)) :str name-of :cmp #(- (index %1) (index %2)) :enum? true :class class-name
       :classes #{class-name (subs class-name (inc (str/last-index-of class-name "."))) "java.lang.Enum" "Enum" "java.lang.Comparable" "Comparable"}})
    (__register-class-methods! tag
      {"name" name-of "toString" name-of "ordinal" index "compareTo" compare "equals" identical? "hashCode" #(hash (name-of %))})
    (host/register-enum! class-name (mapv (juxt identity constants) names))
    constants))

(def ^:private text (enum! :spool.time/text-style "java.time.format.TextStyle"
                           ["FULL" "FULL_STANDALONE" "SHORT" "SHORT_STANDALONE" "NARROW" "NARROW_STANDALONE"]))
(defn- alone? [style] (str/ends-with? (str style) "_STANDALONE"))
(__register-class-methods! :spool.time/text-style
  {"isStandalone" alone? "asStandalone" #(if (alone? %) % (text (str % "_STANDALONE")))
   "asNormal" #(text (str/replace (str %) "_STANDALONE" ""))})

(enum! :spool.time/format-style "java.time.format.FormatStyle" ["FULL" "LONG" "MEDIUM" "SHORT"])
(enum! :spool.time/sign-style "java.time.format.SignStyle" ["NORMAL" "ALWAYS" "NEVER" "NOT_NEGATIVE" "EXCEEDS_PAD"])
(enum! :spool.time/resolver-style "java.time.format.ResolverStyle" ["STRICT" "SMART" "LENIENT"])
