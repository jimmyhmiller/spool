(ns spool.java.qname
  "javax.xml.namespace.QName and the constants of javax.xml.XMLConstants."
  (:require [clojure.string :as str]
            [spool.java :refer [defclass! defstatics!]])
  (:import (javax.xml.namespace QName)))

(defn- illegal [message] (throw (IllegalArgumentException. ^String message)))

(defclass! "javax.xml.namespace.NamespaceContext" ["java.lang.Object"])
(defclass! "javax.xml.namespace.QName" ["java.lang.Object" "java.io.Serializable"]
  (fn ([local] (javax.xml.namespace.QName. "" local ""))
      ([uri local] (javax.xml.namespace.QName. uri local ""))
      ([uri local prefix]
       (when (nil? local) (illegal "local part cannot be \"null\" when creating a QName"))
       (when (nil? prefix) (illegal "prefix cannot be \"null\" when creating a QName"))
       (let [^String uri (or uri "")]
         (proxy [Object] []
           (getNamespaceURI [] uri)
           (getLocalPart [] local)
           (getPrefix [] prefix)
           (equals [other]
             (and (instance? QName other) (= local (.getLocalPart ^QName other)) (= uri (.getNamespaceURI ^QName other))))
           (hashCode [] (bit-xor (.hashCode uri) (.hashCode ^String local)))
           (toString [] (if (= "" uri) local (str "{" uri "}" local))))))))

(defstatics! "javax.xml.namespace.QName"
  {"valueOf" (fn [^String s]
               (cond (nil? s) (illegal "cannot create QName from \"null\" or \"\" String")
                     (not (str/starts-with? s "{")) (QName. s)
                     (str/starts-with? s "{}")
                     (illegal (str "Namespace URI .equals(XMLConstants.NULL_NS_URI), .equals(\"\"), only the local part, \"" (subs s 2) "\", should be provided."))
                     :else (let [end (.indexOf s "}")]
                             (when (neg? end) (illegal (str "cannot create QName from \"" s "\", missing closing \"}\"")))
                             (QName. (subs s 1 end) (subs s (inc end))))))})

(defstatics! "javax.xml.XMLConstants"
  {"NULL_NS_URI" "" "DEFAULT_NS_PREFIX" "" "XML_NS_PREFIX" "xml" "XML_NS_URI" "http://www.w3.org/XML/1998/namespace"
   "XMLNS_ATTRIBUTE" "xmlns" "XMLNS_ATTRIBUTE_NS_URI" "http://www.w3.org/2000/xmlns/"
   "W3C_XML_SCHEMA_NS_URI" "http://www.w3.org/2001/XMLSchema" "W3C_XML_SCHEMA_INSTANCE_NS_URI" "http://www.w3.org/2001/XMLSchema-instance"
   "W3C_XPATH_DATATYPE_NS_URI" "http://www.w3.org/2003/11/xpath-datatypes" "XML_DTD_NS_URI" "http://www.w3.org/TR/REC-xml"
   "RELAXNG_NS_URI" "http://relaxng.org/ns/structure/1.0"
   "FEATURE_SECURE_PROCESSING" "http://javax.xml.XMLConstants/feature/secure-processing"
   "ACCESS_EXTERNAL_DTD" "http://javax.xml.XMLConstants/property/accessExternalDTD"
   "ACCESS_EXTERNAL_SCHEMA" "http://javax.xml.XMLConstants/property/accessExternalSchema"
   "ACCESS_EXTERNAL_STYLESHEET" "http://javax.xml.XMLConstants/property/accessExternalStylesheet"
   "USE_CATALOG" "http://javax.xml.XMLConstants/feature/useCatalog"})
