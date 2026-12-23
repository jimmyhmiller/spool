(ns spool.java.stax
  "javax.xml.stream: XMLStreamReader over spool.xml, and XMLStreamWriter. What
  they answer and write is what Java's own implementation does. A reader takes
  the whole text of its source first."
  (:require [clojure.string :as str]
            [spool.java :refer [defclass! defstatics!]]
            [spool.java.qname]
            [spool.xml :as xml])
  (:import (java.io InputStream OutputStream OutputStreamWriter Reader Writer)
           (java.nio.charset Charset CharsetEncoder)
           (java.util NoSuchElementException)
           (javax.xml.namespace NamespaceContext QName)
           (javax.xml.stream Location XMLStreamException XMLStreamReader XMLStreamWriter)))

(def ^:private xml-uri "http://www.w3.org/XML/1998/namespace")
(def ^:private xmlns-uri "http://www.w3.org/2000/xmlns/")
(defn- illegal [message] (throw (IllegalArgumentException. ^String message)))
(defn- unsupported [what] (throw (UnsupportedOperationException. (str "javax.xml.stream of Spool has no " what))))

;; -- errors and constants -------------------------------------------------------------

(defclass! "javax.xml.stream.Location" ["java.lang.Object"])
(defn- location [line column offset]
  (proxy [Location] []
    (getLineNumber [] line) (getColumnNumber [] column) (getCharacterOffset [] offset)
    (getPublicId [] nil) (getSystemId [] nil)
    (toString [] (str "Line number = " line "\nColumn number = " column "\nSystem Id = null\nPublic Id = null\nCharacterOffset = " offset "\n"))))

(defclass! "javax.xml.stream.XMLStreamException" ["java.lang.Exception"]
  (let [make (fn [^String message ^Throwable cause place]
               (proxy [Exception] [message cause]
                 (getLocation [] place)
                 (getNestedException [] cause)))
        at (fn [message ^Location l] (str "ParseError at [row,col]:[" (.getLineNumber l) "," (.getColumnNumber l) "]\nMessage: " message))]
    (fn ([] (make nil nil nil))
        ([x] (if (instance? Throwable x) (make (str x) x nil) (make x nil nil)))
        ([message x] (if (instance? Throwable x) (make message x nil) (make (at message x) nil x)))
        ([message place cause] (make (at message place) cause place)))))

(def ^:private codes
  {:start 1 :end 2 :instruction 3 :text 4 :cdata 4 :comment 5 :begin 7 :finish 8 :entity 9 :doctype 11})
(def ^:private code-names
  ["START_ELEMENT" "END_ELEMENT" "PROCESSING_INSTRUCTION" "CHARACTERS" "COMMENT" "SPACE" "START_DOCUMENT" "END_DOCUMENT"
   "ENTITY_REFERENCE" "ATTRIBUTE" "DTD" "CDATA" "NAMESPACE" "NOTATION_DECLARATION" "ENTITY_DECLARATION"])
(defn- code-name [code] (get code-names (dec (long code)) "UNKNOWN_EVENT_TYPE"))
(let [constants (zipmap code-names (range 1 16))]
  (defstatics! "javax.xml.stream.XMLStreamConstants" constants)
  (defstatics! "javax.xml.stream.XMLStreamReader" constants))

;; -- namespaces -----------------------------------------------------------------------

(defn- split-name
  "[prefix local] of a name, where the prefix can be empty."
  [^String name]
  (let [at (.indexOf name ":")] (if (neg? at) ["" name] [(subs name 0 at) (subs name (inc at))])))

(defn- w3c [problem & arguments]
  (str "http://www.w3.org/TR/1999/REC-xml-names-19990114#" problem "?" (str/join "&" arguments)))

(defn- resolve-names
  "The event for a start tag with its names resolved: :prefix, :local, :uri, the
  :declared namespaces, and all that hold in it as :scope. An uri is nil for none."
  [{:keys [name attributes given] :as event} scope fail]
  (let [declaration (fn [^String k] (cond (= k "xmlns") "" (str/starts-with? k "xmlns:") (subs k 6)))
        declared (vec (for [[k v] attributes :let [prefix (declaration k)] :when prefix]
                        (do (when (and (= v "") (not= prefix ""))
                              (fail (w3c "EmptyPrefixedAttName" (str "prefix=\"xmlns\",localpart=\"" prefix "\",rawname=\"" k "\""))))
                            [prefix (when (not= v "") v)])))
        scope (into scope declared)
        [prefix local] (split-name name)
        uri (get scope prefix)
        plain (vec (keep-indexed
                     (fn [i [k v]]
                       (when-not (declaration k)
                         (let [[prefix local] (split-name k)]
                           (when (and (not= prefix "") (nil? (get scope prefix))) (fail (w3c "AttributePrefixUnbound" name k prefix)))
                           {:prefix prefix :local local :uri (when (not= prefix "") (get scope prefix)) :value v :given (< (long i) (long given))})))
                     attributes))]
    (when (str/includes? local ":")
      (fail (str "Element type \"" (subs name 0 (str/last-index-of name ":")) "\" must be followed by either attribute specifications, \">\" or \"/>\".")))
    (when (and (nil? uri) (not= prefix "")) (fail (w3c "ElementPrefixUnbound" prefix name)))
    (doseq [[[uri local] same] (group-by (juxt :uri :local) plain) :when (and uri (next same))]
      (fail (w3c "AttributeNSNotUnique" name local uri)))
    (assoc event :prefix prefix :local local :uri uri :scope scope :declared declared :attributes plain)))

(defn- plain-names
  "The event for a start tag for a reader that doesn't know namespaces."
  [{:keys [name attributes given] :as event}]
  (assoc event :prefix "" :local name :scope {} :declared []
         :attributes (vec (map-indexed (fn [i [k v]]
                                         (let [[prefix local] (split-name k)]
                                           {:prefix prefix :local local :uri (when (= prefix "xmlns") xmlns-uri) :value v :given (< (long i) (long given))}))
                                       attributes))))

(defn- qname [{:keys [uri local prefix]}] (QName. uri local prefix))

(defclass! "javax.xml.stream.XMLStreamReader" ["java.lang.Object" "javax.xml.stream.XMLStreamConstants"])

(defn- blank-text? [^String s] (every? #(case % (\space \tab \newline \return) true false) s))

(defn- stream-reader [document properties]
  (let [option (fn [k] (get properties (str "javax.xml.stream." k)))
        aware (option "isNamespaceAware")
        ctx (xml/context {:join (option "isCoalescing") :entities? (option "isReplacingEntityReferences")
                          :external? (option "isSupportingExternalEntities") :dtd? (option "supportDTD")})
        ^String text (:text document)
        state (volatile! (xml/start document))
        event (volatile! {:type :begin})
        scopes (volatile! (list {"xml" xml-uri "xmlns" xmlns-uri}))
        opened (volatile! ())
        ;; The last position whose line was asked for, that line, and where it begins.
        line-mark (volatile! [0 1 0])
        there (fn [at]
                 (let [at (long at)
                       [from line begin] (if (<= (long (first @line-mark)) at) @line-mark [0 1 0])
                       [line begin] (loop [line (long line) begin (long begin) j (.indexOf text "\n" (int from))]
                                      (if (or (neg? j) (>= j at)) [line begin] (recur (inc line) (inc j) (.indexOf text "\n" (inc j)))))]
                   (vreset! line-mark [at line begin])
                   (location line (inc (- at (long begin))) at)))
        here (fn []
               (case (:type @event)
                 :begin (location 1 1 0)
                 :finish (location -1 -1 -1)
                 ;; Java has read the beginning of the markup that ends a text.
                 :text (let [i (long (xml/position @state))]
                         (there (cond (.startsWith text "</" (int i)) (+ i 2) (.startsWith text "<" (int i)) (inc i) :else i)))
                 (there (xml/position @state))))
        fail (fn [message] (throw (XMLStreamException. ^String message ^Location (there (xml/position @state)))))
        advance! (fn advance! []
                   (when (= :finish (:type @event)) (throw (NoSuchElementException. "END_DOCUMENT reached: no more elements on the stream.")))
                   (let [[e after] (try (xml/next-event ctx @state)
                                        (catch clojure.lang.ExceptionInfo e
                                          (if-let [[line column] (xml/error e)]
                                            (throw (XMLStreamException. (ex-message e) ^Location (location line column -1)))
                                            (throw e)))
                                        (catch java.io.IOException e (fail (ex-message e))))]
                     (vreset! state after)
                     (case (:type e)
                       :skipped (advance!)
                       :start (let [e (if aware (resolve-names e (first @scopes) fail) (plain-names e))]
                                (vswap! scopes conj (:scope e))
                                (vswap! opened conj e)
                                (vreset! event e))
                       :end (let [start (first @opened)]
                              (vswap! opened rest)
                              (vreset! event (assoc start :type :end)))
                       (vreset! event e))
                     (codes (:type e))))
        advance! (fn [] (advance!) (codes (:type @event)))
        code (fn [] (codes (:type @event)))
        element (fn [] (let [e @event] (if (#{:start :end} (:type e)) e
                                           (throw (IllegalStateException. "Method cannot be called at this state: the event is no START_ELEMENT or END_ELEMENT")))))
        attributes (fn [method]
                     (let [e @event]
                       (if (= :start (:type e)) (:attributes e)
                           (throw (IllegalStateException. (str "Current state is not among the states START_ELEMENT , ATTRIBUTEvalid for " method "()"))))))
        attribute (fn [method i] (get (attributes method) i))
        text-of (fn [method]
                  (let [e @event]
                    (if (#{:text :cdata :comment :entity :doctype} (:type e)) (:text e)
                        (throw (IllegalStateException. (str "Current state " (code-name (code)) " is not among the statesCHARACTERS, COMMENT, CDATA, SPACE, ENTITY_REFERENCE, DTD valid for " method "() "))))))
        instruction (fn [k]
                      (if (= :instruction (:type @event)) (k @event)
                          (throw (IllegalStateException. (str "Current state of the parser is " (code-name (code)) " But Expected state is 3")))))
        uri-of (fn [prefix]
                 (when (nil? prefix) (illegal "prefix cannot be null."))
                 (get (if (= :end (:type @event)) (:scope @event) (first @scopes)) prefix))]
    (vswap! event merge (select-keys document [:version :encoding :standalone]))
    (proxy [XMLStreamReader] []
      (next [] (let [ended (= :end (:type @event))]
                 (when ended (vswap! scopes rest))
                 (advance!)))
      (hasNext [] (not= :finish (:type @event)))
      (getEventType [] (code))
      (nextTag []
        (loop []
          (let [c (.next this)]
            (cond (or (= 1 c) (= 2 c)) c
                  (or (and (= 4 c) (.isWhiteSpace this)) (= 3 c) (= 5 c)) (recur)
                  :else (fail (str "found: " (code-name c) ", expected START_ELEMENT or END_ELEMENT"))))))
      (getElementText []
        (when-not (= :start (:type @event)) (fail "parser must be on START_ELEMENT to read next text"))
        (let [sb (StringBuilder.)]
          (loop []
            (.next this)
            (case (:type @event)
              :end (.toString sb)
              (:text :cdata :entity) (do (.append sb ^String (:text @event)) (recur))
              (:instruction :comment) (recur)
              :finish (fail "unexpected end of document when reading element text content")
              (fail (str "elementGetText() function expects text only elment but " (code-name (code)) " was encountered."))))))
      (require [type uri local]
        (when-not (= type (code))
          (throw (XMLStreamException. (str "Event type " (code-name type) " specified did not match with current parser event " (code-name (code))))))
        (when (and uri (not= uri (:uri @event)))
          (throw (XMLStreamException. (str "Namespace URI " uri " specified did not match with current namespace URI"))))
        (when (and local (not= local (:local @event)))
          (throw (XMLStreamException. (str "LocalName " local " specified did not match with current local name")))))
      (isStartElement [] (= :start (:type @event)))
      (isEndElement [] (= :end (:type @event)))
      (isCharacters [] (= 4 (code)))
      (isWhiteSpace [] (boolean (and (= 4 (code)) (blank-text? (:text @event)))))
      (hasName [] (contains? #{:start :end} (:type @event)))
      (hasText [] (boolean (and (#{:text :cdata :comment :entity :doctype} (:type @event)) (pos? (count (:text @event))))))
      (getName [] (qname (element)))
      (getLocalName [] (if (= :entity (:type @event)) (:name @event) (:local (element))))
      (getPrefix [] (:prefix (element)))
      (getAttributeCount [] (count (attributes "getAttributeCount")))
      (getAttributeName [i] (some-> (attribute "getAttributeName" i) qname))
      (getAttributeLocalName [i] (:local (attribute "getAttributeLocalName" i)))
      (getAttributeNamespace [i] (:uri (attribute "getAttributeNamespace" i)))
      (getAttributePrefix [i] (:prefix (attribute "getAttributePrefix" i)))
      (getAttributeType [i] (when (attribute "getAttributeType" i) "CDATA"))
      (isAttributeSpecified [i] (boolean (:given (attribute "isAttributeSpecified" i))))
      (getAttributeValue
        ([i] (:value (attribute "getAttributeValue" i)))
        ([uri local]
         (some #(when (and (= local (:local %)) (or (nil? uri) (= uri (or (:uri %) "")))) (:value %)) (attributes "getAttributeValue"))))
      (getNamespaceCount [] (count (:declared (element))))
      (getNamespacePrefix [i] (let [p (first (nth (:declared (element)) i))] (when (not= p "") p)))
      (getNamespaceURI
        ([] (:uri @event))
        ([x] (if (string? x) (uri-of x) (second (nth (:declared (element)) x)))))
      (getNamespaceContext []
        (let [scope (first @scopes)]
          (proxy [NamespaceContext] []
            (getNamespaceURI [prefix] (or (get scope prefix) ""))
            (getPrefix [uri] (some (fn [[k v]] (when (= v uri) k)) scope))
            (getPrefixes [uri] (.iterator ^Iterable (vec (keep (fn [[k v]] (when (= v uri) k)) scope)))))))
      (getText [] (text-of "getText"))
      (getTextLength [] (count (text-of "getTextLength")))
      (getTextStart [] (text-of "getTextStart") 0)
      (getTextCharacters
        ([] (.toCharArray ^String (text-of "getTextCharacters")))
        ([from ^chars target start length]
         (let [^String s (text-of "getTextCharacters") n (min (long length) (- (count s) (long from)))]
           (when (neg? n) (throw (IndexOutOfBoundsException. "sourceStart is greater than number of characters associated with this event")))
           (.getChars s (int from) (int (+ (long from) n)) target (int start))
           n)))
      (getPITarget [] (instruction :target))
      (getPIData [] (instruction :text))
      (getVersion [] (:version document))
      (getEncoding [] (:read-as document))
      (getCharacterEncodingScheme [] (:encoding document))
      (isStandalone [] (= "yes" (:standalone document)))
      (standaloneSet [] (some? (:standalone document)))
      (getLocation [] (here))
      (getProperty [k] (when (nil? k) (illegal "name cannot be null")) (get properties k))
      (close [] nil))))

(def ^:private input-defaults
  {"javax.xml.stream.isCoalescing" false "javax.xml.stream.isNamespaceAware" true
   "javax.xml.stream.isReplacingEntityReferences" true "javax.xml.stream.isSupportingExternalEntities" true
   "javax.xml.stream.isValidating" false "javax.xml.stream.supportDTD" true
   "javax.xml.stream.allocator" nil "javax.xml.stream.reporter" nil "javax.xml.stream.resolver" nil})

(defclass! "javax.xml.stream.XMLInputFactory" ["java.lang.Object"]
  (fn []
    (let [properties (atom input-defaults)
          from-text (fn [text] (stream-reader (xml/document text) @properties))]
      (proxy [Object] []
        (setProperty [k v]
          (cond (nil? k) (illegal "Property name cannot be null")
                (and (= k "javax.xml.stream.isValidating") v) (illegal "true value of isValidating not supported")
                (= k "javax.xml.stream.allocator") (illegal "Property javax.xml.stream.allocator is not supported")
                (and v (#{"javax.xml.stream.reporter" "javax.xml.stream.resolver"} k)) (unsupported (str "property " k))
                ;; Nothing outside the document is read then.
                (= k "http://javax.xml.XMLConstants/property/accessExternalDTD")
                (swap! properties assoc "javax.xml.stream.isSupportingExternalEntities" (not= v ""))
                (= k "http://java.sun.com/xml/stream/properties/report-cdata-event") (swap! properties assoc k v)
                (contains? input-defaults k) (swap! properties assoc k (if (string? v) (= "true" (str/lower-case v)) v))
                :else (illegal (str "Property " k " is not supported")))
          nil)
        (getProperty [k] (if (contains? @properties k) (get @properties k) (illegal "Property not supported")))
        (isPropertySupported [k] (contains? input-defaults k))
        (getXMLReporter [] nil) (getXMLResolver [] nil)
        (setXMLReporter [r] (when r (unsupported "XMLReporter"))) (setXMLResolver [r] (when r (unsupported "XMLResolver")))
        (createXMLStreamReader
          ([source]
           (cond (instance? Reader source) (from-text (slurp source))
                 (instance? InputStream source) (stream-reader (xml/decoded (.readAllBytes ^InputStream source)) @properties)
                 (nil? source) (illegal "The source is null")
                 :else (unsupported (str "reader for a " (.getName (class source))))))
          ([a b]
           (cond (instance? InputStream a) (from-text (String. (.readAllBytes ^InputStream a) ^String b))
                 (instance? Reader b) (from-text (slurp b))
                 :else (stream-reader (xml/decoded (.readAllBytes ^InputStream b)) @properties))))
        (createFilteredReader [_ _] (unsupported "filtered readers"))
        (createXMLEventReader [& _] (unsupported "XMLEventReader; use createXMLStreamReader"))))))
(let [make (fn [& _] (javax.xml.stream.XMLInputFactory.))]
  (defstatics! "javax.xml.stream.XMLInputFactory"
    {"newInstance" make "newFactory" make "newDefaultFactory" make
     "ALLOCATOR" "javax.xml.stream.allocator" "IS_COALESCING" "javax.xml.stream.isCoalescing"
     "IS_NAMESPACE_AWARE" "javax.xml.stream.isNamespaceAware"
     "IS_REPLACING_ENTITY_REFERENCES" "javax.xml.stream.isReplacingEntityReferences"
     "IS_SUPPORTING_EXTERNAL_ENTITIES" "javax.xml.stream.isSupportingExternalEntities"
     "IS_VALIDATING" "javax.xml.stream.isValidating" "REPORTER" "javax.xml.stream.reporter"
     "RESOLVER" "javax.xml.stream.resolver" "SUPPORT_DTD" "javax.xml.stream.supportDTD"}))

;; -- the writer ---------------------------------------------------------------------------

(defn- escape
  "Write text with references for what can't stand there."
  [^Appendable out ^String s attribute ^CharsetEncoder encoder]
  (loop [i 0]
    (when (< i (.length s))
      (let [c (.charAt s i) pair (and (Character/isHighSurrogate c) (< (inc i) (.length s)) (Character/isLowSurrogate (.charAt s (inc i))))
            unit (if pair (subs s i (+ i 2)) (str c))]
        (cond (= c \<) (.append out "&lt;")
              (= c \>) (.append out "&gt;")
              (= c \&) (.append out "&amp;")
              (and attribute (= c \")) (.append out "&quot;")
              (and encoder (>= (int c) 128) (not (.canEncode encoder ^CharSequence unit)))
              (.append out (str "&#x" (Integer/toHexString (.codePointAt s i)) ";"))
              :else (.append out ^CharSequence unit))
        (recur (+ i (if pair 2 1)))))))

(defclass! "javax.xml.stream.XMLStreamWriter" ["java.lang.Object"])

(defn- stream-writer [^Writer out ^String encoding properties]
  (let [fail (fn [message] (throw (XMLStreamException. ^String message)))
        encoder (when (and encoding (not (#{"UTF-8" "UTF-16"} (.name (Charset/forName encoding))))) (.newEncoder (Charset/forName encoding)))
        repairing (get properties "javax.xml.stream.isRepairingNamespaces")
        put (fn [& strings] (doseq [s strings] (.append ^Appendable out ^CharSequence s)))
        qualified (fn [prefix local] (if (str/blank? prefix) local (str prefix ":" local)))
        ;; The elements that are open, the innermost first: their names, the
        ;; prefixes that they bind, and those that are written.
        elements (volatile! ())
        root (volatile! {"xml" xml-uri "xmlns" xmlns-uri})
        ;; The start tag that is not complete yet: what it holds for later.
        tag (volatile! nil)
        scope (fn [] (or (:scope @tag) (:scope (first @elements)) @root))
        bind! (fn [prefix uri]
                (cond @tag (vswap! tag assoc-in [:scope prefix] uri)
                      (seq @elements) (vswap! elements (fn [[e & more]] (cons (assoc-in e [:scope prefix] uri) more)))
                      :else (vswap! root assoc prefix uri)))
        prefix-of (fn [uri] (some (fn [[k v]] (when (= v uri) k)) (scope)))
        attribute! (fn [name value]
                     (put " " name "=\"")
                     (when (nil? value) (throw (NullPointerException. "Cannot invoke \"String.length()\" because \"content\" is null")))
                     (escape out value true encoder)
                     (put "\""))
        ;; A repairing writer declares the namespaces that a tag needs.
        repair! (fn []
                  (let [{:keys [prefix uri attributes declared]} @tag
                        declared (reduce (fn [d {:keys [prefix uri]}]
                                           (if (or (str/blank? uri) (= prefix "xml") (= uri (get (merge (:outer @tag) d) (or prefix ""))))
                                             d
                                             (assoc d (or prefix "") uri)))
                                         declared (cons {:prefix prefix :uri uri} attributes))]
                    (doseq [[k v] declared] (attribute! (if (= k "") "xmlns" (str "xmlns:" k)) v) (bind! k v))
                    (doseq [{:keys [prefix local value]} attributes] (attribute! (qualified prefix local) value))))
        close-tag! (fn []
                     (when-let [{:keys [empty name]} @tag]
                       (when repairing (repair!))
                       (let [scope (:scope @tag)]
                         (put (if empty "/>" ">"))
                         (vreset! tag nil)
                         (when-not empty (vswap! elements conj {:name name :scope scope})))))
        start! (fn [prefix local uri empty]
                 (when (nil? local) (fail "Local Name cannot be null"))
                 (close-tag!)
                 (let [name (qualified prefix local) outer (scope)]
                   (put "<" name)
                   (vreset! tag {:name name :empty empty :scope outer :outer outer :prefix prefix :uri uri :declared (array-map) :attributes []})))
        known-prefix (fn [uri] (when (nil? uri) (fail "NamespaceURI cannot be null")) (or (prefix-of uri) (fail "Prefix cannot be null")))
        element! (fn ([empty local] (start! "" local nil empty))
                     ([empty uri local] (start! (if repairing (or (prefix-of uri) "") (known-prefix uri)) local uri empty))
                     ([empty prefix local uri]
                      (when (nil? uri) (fail "NamespaceURI cannot be null"))
                      (when (nil? prefix) (fail "Prefix cannot be null"))
                      (start! prefix local uri empty)
                      (when-not repairing (bind! prefix uri))))
        in-tag! (fn [] (when-not @tag (fail "Attribute not associated with any element")))
        add! (fn [prefix uri local value]
               (when (nil? local) (fail "Local name cannot be null"))
               (if-not repairing
                 (attribute! (qualified prefix local) value)
                 (let [prefix (if (and (str/blank? prefix) (not (str/blank? uri)))
                                (or (prefix-of uri) (str "zdef" (count (:attributes @tag))))
                                prefix)]
                   (vswap! tag update :attributes conj {:prefix prefix :uri uri :local local :value value}))))
        declare! (fn [prefix uri]
                   (when-not @tag (fail "Invalid state: start tag is not opened at writeNamespace"))
                   (let [prefix (if (or (nil? prefix) (= prefix "xmlns")) "" prefix) uri (or uri "") before (get (:declared @tag) prefix)]
                     (cond (and before (not= before uri))
                           (fail (str (if (= prefix "") "xmlns" prefix) " has been already bound to " before ". Rebinding it to " uri " is an error"))
                           before nil
                           :else (do (vswap! tag assoc-in [:declared prefix] uri)
                                     (when-not repairing
                                       (attribute! (if (= prefix "") "xmlns" (str "xmlns:" prefix)) uri)
                                       (bind! prefix uri))))))
        end! (fn []
               (close-tag!)
               (if-let [e (first @elements)]
                 (do (vswap! elements rest) (put "</" (:name e) ">"))
                 (fail "No element was found to write")))
        same-charset? (fn [a b] (or (.equalsIgnoreCase ^String a b) (= (Charset/forName a) (try (Charset/forName b) (catch IllegalArgumentException _ nil)))))]
    (proxy [XMLStreamWriter] []
      (writeStartDocument
        ([] (put "<?xml version=\"1.0\" ?>"))
        ([version] (put "<?xml version=\"" (or version "1.0") "\"?>"))
        ([declared version]
         (when (and encoding declared (not (same-charset? encoding declared)))
           (fail (str "Underlying stream encoding '" encoding "' and input parameter for writeStartDocument() method '" declared "' do not match.")))
         (put "<?xml version=\"" (or version "1.0") "\"" (if declared (str " encoding=\"" declared "\"") "") "?>")))
      (writeEndDocument [] (close-tag!) (while (seq @elements) (end!)))
      (writeStartElement ([local] (element! false local)) ([uri local] (element! false uri local)) ([prefix local uri] (element! false prefix local uri)))
      (writeEmptyElement ([local] (element! true local)) ([uri local] (element! true uri local)) ([prefix local uri] (element! true prefix local uri)))
      (writeEndElement [] (end!))
      (writeAttribute
        ([local value] (in-tag!) (add! "" nil local value))
        ([uri local value] (in-tag!) (add! (if (or repairing (= uri "")) (prefix-of uri) (known-prefix uri)) uri local value))
        ([prefix uri local value]
         (in-tag!)
         (when (nil? uri) (fail "NamespaceURI cannot be null"))
         (when (and (nil? prefix) (not repairing)) (fail "Prefix cannot be null"))
         (add! prefix uri local value)
         (when-not (or repairing (str/blank? prefix)) (bind! prefix uri))))
      (writeNamespace [prefix uri] (declare! prefix uri))
      (writeDefaultNamespace [uri] (declare! "" uri))
      (writeCharacters
        ([s] (close-tag!) (when s (escape out s false encoder)))
        ([^chars text start length] (close-tag!) (escape out (String. text (int start) (int length)) false encoder)))
      (writeCData [s] (when (nil? s) (fail "cdata cannot be null")) (close-tag!) (put "<![CDATA[" s "]]>"))
      (writeComment [s] (close-tag!) (put "<!--" (or s "") "-->"))
      (writeProcessingInstruction
        ([target] (when (nil? target) (fail "PI target cannot be null")) (close-tag!) (put "<?" target "?>"))
        ([target text] (when (or (nil? target) (nil? text)) (fail "PI target cannot be null")) (close-tag!) (put "<?" target " " text "?>")))
      (writeEntityRef [name] (close-tag!) (put "&" name ";"))
      (writeDTD [dtd] (close-tag!) (put dtd))
      (setPrefix [prefix uri]
        (when (nil? prefix) (fail "Prefix cannot be null"))
        (when (nil? uri) (fail "URI cannot be null"))
        (bind! prefix uri) nil)
      (setDefaultNamespace [uri] (bind! "" (or uri "")) nil)
      (getPrefix [uri] (prefix-of uri))
      (getNamespaceContext []
        (let [scope (scope)]
          (proxy [NamespaceContext] []
            (getNamespaceURI [prefix] (or (get scope prefix) ""))
            (getPrefix [uri] (some (fn [[k v]] (when (= v uri) k)) scope))
            (getPrefixes [uri] (.iterator ^Iterable (vec (keep (fn [[k v]] (when (= v uri) k)) scope)))))))
      (setNamespaceContext [^NamespaceContext _] (unsupported "setNamespaceContext; use setPrefix"))
      (getProperty [k] (if (contains? properties k) (get properties k) (illegal (str "Property '" k "' is not supported"))))
      (flush [] (.flush out))
      (close [] (.flush out)))))

(defclass! "javax.xml.stream.XMLOutputFactory" ["java.lang.Object"]
  (fn []
    (let [properties (atom {"javax.xml.stream.isRepairingNamespaces" false})
          on-stream (fn [^OutputStream out ^String encoding] (stream-writer (OutputStreamWriter. out encoding) encoding @properties))]
      (proxy [Object] []
        (setProperty [k v]
          (if (contains? @properties k) (swap! properties assoc k (boolean v)) (illegal (str "Property " k "is not supported")))
          nil)
        (getProperty [k] (if (contains? @properties k) (get @properties k) (illegal "Property not supported")))
        (isPropertySupported [k] (contains? @properties k))
        (createXMLStreamWriter
          ([out]
           (cond (instance? OutputStreamWriter out) (stream-writer out (.getEncoding ^OutputStreamWriter out) @properties)
                 (instance? Writer out) (stream-writer out nil @properties)
                 (instance? OutputStream out) (on-stream out "UTF-8")
                 :else (unsupported (str "writer for a " (if (nil? out) "null" (.getName (class out)))))))
          ([out encoding] (on-stream out (or encoding "UTF-8"))))
        (createXMLEventWriter [& _] (unsupported "XMLEventWriter; use createXMLStreamWriter"))))))
(let [make (fn [& _] (javax.xml.stream.XMLOutputFactory.))]
  (defstatics! "javax.xml.stream.XMLOutputFactory"
    {"newInstance" make "newFactory" make "newDefaultFactory" make
     "IS_REPAIRING_NAMESPACES" "javax.xml.stream.isRepairingNamespaces"}))
