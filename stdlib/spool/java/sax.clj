(ns spool.java.sax
  "A SAX parser: org.xml.sax and javax.xml.parsers.SAXParser, over spool.xml."
  (:require [clojure.string :as str]
            [spool.java :refer [defclass! defstatics!]]
            [spool.xml :as xml])
  (:import (org.xml.sax SAXParseException)))

(defn- sax-exception
  "A proxy with a message and the exception that it stands for. Each can be nil."
  [message cause]
  (let [message (or message (some-> ^Exception cause .getMessage))]
    (proxy [Exception] [message cause] (getException [] cause))))
(defclass! "org.xml.sax.SAXException" ["java.lang.Exception"]
  (fn ([] (sax-exception nil nil))
    ([x] (if (instance? Exception x) (sax-exception nil x) (sax-exception x nil)))
    ([message cause] (sax-exception message cause))))
(defclass! "org.xml.sax.SAXParseException" ["org.xml.sax.SAXException"]
  (let [make (fn [message public system line column cause]
               (let [message (or message (some-> ^Exception cause .getMessage))]
                 (proxy [Exception] [message cause]
                   (getException [] cause)
                   (getPublicId [] public) (getSystemId [] system) (getLineNumber [] line) (getColumnNumber [] column)
                   (toString [] (str "org.xml.sax.SAXParseException" (when public (str "; publicId: " public)) (when system (str "; systemId: " system))
                                     (when (not= -1 line) (str "; lineNumber: " line)) (when (not= -1 column) (str "; columnNumber: " column))
                                     (when message (str "; " message)))))))
        at (fn [message ^org.xml.sax.Locator l cause]
             (if l (make message (.getPublicId l) (.getSystemId l) (.getLineNumber l) (.getColumnNumber l) cause)
                 (make message nil nil -1 -1 cause)))]
    (fn ([message locator] (at message locator nil))
      ([message locator cause] (at message locator cause))
      ([message public system line column] (make message public system line column nil))
      ([message public system line column cause] (make message public system line column cause)))))
(defclass! "org.xml.sax.SAXNotRecognizedException" ["org.xml.sax.SAXException"]
  (fn ([] (sax-exception nil nil)) ([message] (sax-exception message nil))))
(defclass! "org.xml.sax.SAXNotSupportedException" ["org.xml.sax.SAXException"]
  (fn ([] (sax-exception nil nil)) ([message] (sax-exception message nil))))
(doseq [name ["org.xml.sax.ContentHandler" "org.xml.sax.Attributes" "org.xml.sax.DTDHandler" "org.xml.sax.EntityResolver"
              "org.xml.sax.ErrorHandler" "org.xml.sax.Locator" "org.xml.sax.ext.LexicalHandler"]]
  (defclass! name ["java.lang.Object"]))

(defclass! "org.xml.sax.InputSource" ["java.lang.Object"]
  (fn ([] (org.xml.sax.InputSource. nil))
    ([source]
     (let [parts (atom {(cond (nil? source) :nothing (string? source) :system (instance? java.io.InputStream source) :bytes
                              (instance? java.io.Reader source) :characters
                              :else (throw (IllegalArgumentException. (str "No matching ctor found for class org.xml.sax.InputSource: " (class source)))))
                        source})
           put! (fn [k v] (swap! parts assoc k v) nil)]
       (proxy [Object] []
         (getPublicId [] (:public @parts)) (setPublicId [x] (put! :public x))
         (getSystemId [] (:system @parts)) (setSystemId [x] (put! :system x))
         (getByteStream [] (:bytes @parts)) (setByteStream [x] (put! :bytes x))
         (getCharacterStream [] (:characters @parts)) (setCharacterStream [x] (put! :characters x))
         (getEncoding [] (:encoding @parts)) (setEncoding [x] (put! :encoding x))
         (isEmpty [] (every? nil? ((juxt :public :system :bytes :characters :encoding) @parts))))))))

;; It has a method for everything that a parser tells, and only errors do something.
(defclass! "org.xml.sax.helpers.DefaultHandler"
  ["java.lang.Object" "org.xml.sax.EntityResolver" "org.xml.sax.DTDHandler" "org.xml.sax.ContentHandler" "org.xml.sax.ErrorHandler"]
  (fn [] (proxy [org.xml.sax.helpers.DefaultHandler] [])))
(spool.host/base-methods! "org.xml.sax.helpers.DefaultHandler"
  {"<init>" (fn [_])
   "resolveEntity" (fn [_ _ _]) "notationDecl" (fn [_ _ _ _]) "unparsedEntityDecl" (fn [_ _ _ _ _]) "setDocumentLocator" (fn [_ _])
   "startDocument" (fn [_]) "endDocument" (fn [_]) "startPrefixMapping" (fn [_ _ _]) "endPrefixMapping" (fn [_ _])
   "startElement" (fn [_ _ _ _ _]) "endElement" (fn [_ _ _ _]) "characters" (fn [_ _ _ _]) "ignorableWhitespace" (fn [_ _ _ _])
   "processingInstruction" (fn [_ _ _]) "skippedEntity" (fn [_ _])
   "warning" (fn [_ _]) "error" (fn [_ _]) "fatalError" (fn [_ e] (throw e))})

(defn- attributes [pairs]
  (let [pairs (vec pairs) index (zipmap (map first pairs) (range))]
    (proxy [org.xml.sax.Attributes] []
      (getLength [] (count pairs))
      (getQName [i] (first (get pairs i)))
      (getLocalName [i] "")
      (getURI [i] "")
      (getType [i] "CDATA")
      (getIndex [name] (get index name -1))
      (getValue [k] (second (get pairs (if (string? k) (get index k -1) k)))))))

(defn- parse!
  "Tell the handler what is in a document. ERRORS, an ErrorHandler, hears of an error before
  it is thrown, and LEXICAL, a LexicalHandler, of comments and the sections of characters."
  [handler {:keys [errors lexical]} features document]
  (try
    (let [place (volatile! 0)
          ctx (xml/context {:external? (get features "http://xml.org/sax/features/external-general-entities" true)
                            :base (:base document)
                            :instruction (fn [target text] (.processingInstruction handler target text))})]
      (when (instance? org.xml.sax.ContentHandler handler)
        (.setDocumentLocator ^org.xml.sax.ContentHandler handler
          (proxy [org.xml.sax.Locator] []
            (getPublicId [] nil) (getSystemId [] (some-> (:base document) str))
            (getLineNumber [] (first (xml/line-and-column (:text document) @place)))
            (getColumnNumber [] (second (xml/line-and-column (:text document) @place))))))
      (loop [[event state] (do (when (str/blank? (:text document)) (xml/next-event ctx (xml/start document)))
                               (.startDocument handler)
                               (xml/next-event ctx (xml/start document)))]
        (vreset! place (xml/position state))
        (case (:type event)
          :start (.startElement handler "" "" (:name event) (attributes (:attributes event)))
          :end (.endElement handler "" "" (:name event))
          (:text :cdata) (let [^String text (:text event) section (and lexical (= :cdata (:type event)))]
                           (when section (.startCDATA ^org.xml.sax.ext.LexicalHandler lexical))
                           (when (pos? (.length text)) (.characters handler (.toCharArray text) 0 (.length text)))
                           (when section (.endCDATA ^org.xml.sax.ext.LexicalHandler lexical)))
          :instruction (.processingInstruction handler (:target event) (:text event))
          :skipped (.skippedEntity handler (:name event))
          :comment (when lexical
                     (let [^String text (:text event)] (.comment ^org.xml.sax.ext.LexicalHandler lexical (.toCharArray text) 0 (.length text))))
          :doctype nil
          :finish (.endDocument handler))
        (when-not (= :finish (:type event))
          (recur (xml/next-event ctx state)))))
    (catch clojure.lang.ExceptionInfo e
      (if-let [[line column] (xml/error e)]
        (let [e (SAXParseException. ^String (ex-message e) nil (some-> (:base document) str) (int line) (int column))]
          (when errors (.fatalError ^org.xml.sax.ErrorHandler errors e))
          (throw e))
        (throw e)))))

(def ^:private known-features
  #{"http://xml.org/sax/features/external-general-entities"
    "http://xml.org/sax/features/external-parameter-entities"
    "http://xml.org/sax/features/namespaces"
    "http://xml.org/sax/features/validation"
    "http://apache.org/xml/features/nonvalidating/load-external-dtd"
    "http://apache.org/xml/features/disallow-doctype-decl"})
(defn- document
  "What a source names: an InputSource, or whatever spool.xml can fetch."
  [source]
  (if (instance? org.xml.sax.InputSource source)
    (let [^org.xml.sax.InputSource source source system (.getSystemId source) bytes (.getByteStream source) encoding (.getEncoding source)]
      (cond (.getCharacterStream source) (assoc (xml/document (slurp (.getCharacterStream source))) :base (some-> system java.net.URI.))
            (and bytes encoding) (assoc (xml/document (slurp bytes :encoding encoding)) :base (some-> system java.net.URI.))
            bytes (assoc (xml/fetch bytes nil) :base (some-> system java.net.URI.))
            system (xml/fetch system nil)
            :else (throw (java.net.MalformedURLException.))))
    (xml/fetch source nil)))
(def ^:private lexical-property "http://xml.org/sax/properties/lexical-handler")

(defclass! "org.xml.sax.XMLReader" ["java.lang.Object"])
(defclass! "javax.xml.parsers.SAXParser" ["java.lang.Object"]
  (fn []
    (let [features (volatile! {}) handlers (volatile! {})
          put! (fn [k handler] (vswap! handlers assoc k handler) nil)
          property (fn [name]
                     (when-not (= name lexical-property)
                       (throw (org.xml.sax.SAXNotRecognizedException. (str "Property '" name "' is not recognized.")))))
          read! (fn [handler source] (parse! handler @handlers @features (document source)))
          reader (proxy [org.xml.sax.XMLReader] []
                   (getFeature [name] (boolean (get @features name)))
                   (setFeature [name value]
                     (when-not (known-features name)
                       (throw (org.xml.sax.SAXNotRecognizedException. (str "Feature '" name "' is not recognized."))))
                     (when (and value (contains? #{"http://xml.org/sax/features/validation" "http://xml.org/sax/features/namespaces"
                                                   "http://apache.org/xml/features/disallow-doctype-decl"} name))
                       (throw (UnsupportedOperationException. (str "The SAX parser of Spool has no feature " name))))
                     (vswap! features assoc name value)
                     nil)
                   (getProperty [name] (property name) (:lexical @handlers))
                   (setProperty [name value] (property name) (put! :lexical value))
                   (getContentHandler [] (:content @handlers)) (setContentHandler [h] (put! :content h))
                   (getErrorHandler [] (:errors @handlers)) (setErrorHandler [h] (put! :errors h))
                   (getDTDHandler [] nil)
                   (setDTDHandler [h] (when h (throw (UnsupportedOperationException. "The SAX parser of Spool has no DTDHandler"))))
                   (getEntityResolver [] nil)
                   (setEntityResolver [h] (when h (throw (UnsupportedOperationException. "The SAX parser of Spool has no EntityResolver"))))
                   (parse [source] (read! (or (:content @handlers) (org.xml.sax.helpers.DefaultHandler.)) source)))]
      (proxy [Object] []
        (getXMLReader [] reader)
        (setProperty [name value] (.setProperty ^org.xml.sax.XMLReader reader name value))
        (getProperty [name] (.getProperty ^org.xml.sax.XMLReader reader name))
        (isNamespaceAware [] false)
        (isValidating [] false)
        (parse [source handler]
          (when (instance? org.xml.sax.ErrorHandler handler) (put! :errors handler))
          (read! handler source))))))
(defclass! "javax.xml.parsers.SAXParserFactory" ["java.lang.Object"]
  (fn [] (proxy [Object] []
           (newSAXParser [] (javax.xml.parsers.SAXParser.)))))
(defstatics! "javax.xml.parsers.SAXParserFactory"
  {"newInstance" (fn [] (javax.xml.parsers.SAXParserFactory.))})
