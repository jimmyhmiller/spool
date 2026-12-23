(ns spool.java.transform
  "javax.xml.transform: a Transformer that copies a document from a StreamSource
  to a StreamResult, and can indent it. There are no style sheets."
  (:require [clojure.string :as str]
            [spool.java :refer [defclass! defstatics!]]
            [spool.xml :as xml])
  (:import (java.io File InputStream OutputStream OutputStreamWriter Reader Writer)
           (java.nio.charset Charset CharsetEncoder)
           (javax.xml.transform TransformerException)
           (javax.xml.transform.stream StreamResult StreamSource)))

(defn- illegal [message] (throw (IllegalArgumentException. ^String message)))
(defn- unsupported [what] (throw (UnsupportedOperationException. (str "javax.xml.transform of Spool has no " what))))

(defclass! "javax.xml.transform.TransformerException" ["java.lang.Exception"]
  (fn ([x] (if (instance? Throwable x)
             (proxy [Exception] [(str x) x] (getException [] x))
             (proxy [Exception] [x] (getException [] nil))))
      ([message ^Throwable cause] (proxy [Exception] [message cause] (getException [] cause)))))
(defclass! "javax.xml.transform.Source" ["java.lang.Object"])
(defclass! "javax.xml.transform.Result" ["java.lang.Object"])

(defn- holder
  "An object with a place for a stream of each kind and the name of a file."
  [class x system-id stream? writer?]
  (let [state (atom {:id system-id})
        put! (fn [k v] (swap! state assoc k v) nil)]
    (cond (nil? x) nil
          (stream? x) (put! :stream x)
          (writer? x) (put! :text x)
          (instance? File x) (put! :id (str (.toURI ^File x)))
          (string? x) (put! :id x)
          :else (illegal (str "Expected a stream, not a " (.getName ^Class (clojure.core/class x)))))
    [state put!]))
(defclass! "javax.xml.transform.stream.StreamSource" ["java.lang.Object" "javax.xml.transform.Source"]
  (fn ([] (StreamSource. nil nil))
      ([x] (StreamSource. x nil))
      ([x id]
       (let [[state put!] (holder StreamSource x id #(instance? InputStream %) #(instance? Reader %))]
         (proxy [Object] []
           (getInputStream [] (:stream @state)) (setInputStream [x] (put! :stream x))
           (getReader [] (:text @state)) (setReader [x] (put! :text x))
           (getSystemId [] (:id @state)) (setSystemId [x] (put! :id (if (instance? File x) (str (.toURI ^File x)) x))))))))
(defclass! "javax.xml.transform.stream.StreamResult" ["java.lang.Object" "javax.xml.transform.Result"]
  (fn ([] (StreamResult. nil))
      ([x]
       (let [[state put!] (holder StreamResult x nil #(instance? OutputStream %) #(instance? Writer %))]
         (proxy [Object] []
           (getOutputStream [] (:stream @state)) (setOutputStream [x] (put! :stream x))
           (getWriter [] (:text @state)) (setWriter [x] (put! :text x))
           (getSystemId [] (:id @state)) (setSystemId [x] (put! :id (if (instance? File x) (str (.toURI ^File x)) x))))))))

(def ^:private keys-of-output
  {"METHOD" "method" "VERSION" "version" "ENCODING" "encoding" "OMIT_XML_DECLARATION" "omit-xml-declaration"
   "STANDALONE" "standalone" "DOCTYPE_PUBLIC" "doctype-public" "DOCTYPE_SYSTEM" "doctype-system"
   "CDATA_SECTION_ELEMENTS" "cdata-section-elements" "INDENT" "indent" "MEDIA_TYPE" "media-type"})
(defstatics! "javax.xml.transform.OutputKeys" keys-of-output)

;; -- reading -----------------------------------------------------------------------------

(defn- events [document]
  (let [ctx (xml/context {})]
    (loop [state (xml/start document) out (transient [])]
      (let [[e state] (xml/next-event ctx state)]
        (if (= :finish (:type e)) (persistent! out) (recur state (conj! out e)))))))

(defn- joined
  "The events with adjacent text in one, without those that a copy leaves out."
  [events]
  (reduce (fn [out {:keys [type text] :as e}]
            (cond (= :skipped type) out
                  (and (= :text type) (= "" text)) out
                  (and (= :text type) (= :text (:type (peek out)))) (conj (pop out) (update (peek out) :text str text))
                  :else (conj out e)))
          [] events))

(defn- read-source [source]
  (when-not (instance? StreamSource source) (unsupported (str "source like " (if source (.getName (class source)) "null"))))
  (let [^StreamSource source source]
    (try
      (events (cond (.getReader source) (xml/document (slurp (.getReader source)))
                    (.getInputStream source) (xml/decoded (.readAllBytes (.getInputStream source)))
                    (.getSystemId source) (xml/fetch (.getSystemId source) nil)
                    :else (xml/document "")))
      (catch clojure.lang.ExceptionInfo e
        (if-let [[line column] (xml/error e)]
          (throw (TransformerException. (str "org.xml.sax.SAXParseException; lineNumber: " line "; columnNumber: " column "; " (ex-message e)) e))
          (throw e))))))

;; -- writing -----------------------------------------------------------------------------

(defn- escape [^Appendable out ^String s attribute ^CharsetEncoder encoder]
  (let [reference (fn [i] (.append out (str "&#" (.codePointAt s (int i)) ";")))]
    (loop [i 0]
      (when (< i (.length s))
        (let [c (.charAt s i) pair (and (Character/isHighSurrogate c) (< (inc i) (.length s)) (Character/isLowSurrogate (.charAt s (inc i))))
              unit (if pair (subs s i (+ i 2)) (str c))]
          (cond (= c \<) (.append out "&lt;")
                (= c \>) (.append out "&gt;")
                (= c \&) (.append out "&amp;")
                (= c \return) (reference i)
                (and attribute (= c \")) (.append out "&quot;")
                (and attribute (or (= c \newline) (= c \tab))) (reference i)
                (and encoder (>= (int c) 128) (not (.canEncode encoder ^CharSequence unit))) (reference i)
                :else (.append out ^CharSequence unit))
          (recur (+ i (if pair 2 1))))))))

(defn- mixed
  "The places of the start tags whose elements hold more than text, or nothing."
  [events]
  (loop [i 0 open () out #{}]
    (if (= i (count events)) out
        (case (:type (nth events i))
          :start (recur (inc i) (cons i open) (cond-> out (seq open) (conj (first open))))
          :end (recur (inc i) (rest open) out)
          (:text :cdata) (recur (inc i) open out)
          (recur (inc i) open (cond-> out (seq open) (conj (first open))))))))

(defn- write! [^Appendable out ^CharsetEncoder encoder events {:strs [method indent encoding standalone omit-xml-declaration doctype-public doctype-system cdata-section-elements] :as properties}]
  (let [put (fn [& strings] (doseq [s strings] (.append out ^CharSequence s)))
        events (joined events)
        yes? (fn [x] (= "yes" x))
        indent (yes? indent)
        amount (Long/parseLong (or (get properties "{http://xml.apache.org/xslt}indent-amount") (get properties "{http://xml.apache.org/xalan}indent-amount") "4"))
        broken (if indent (mixed events) #{})
        doctype (some #(when (= :doctype (:type %)) %) events)
        cdata-names (set (str/split (or cdata-section-elements "") #"\s+"))]
    (if (= "text" method)
      (doseq [{:keys [type text]} events :when (#{:text :cdata} type)] (put text))
      (do
        (when-not (yes? omit-xml-declaration)
          (put "<?xml version=\"1.0\" encoding=\"" (or encoding "UTF-8") "\"" (if standalone (str " standalone=\"" standalone "\"") "") "?>")
          (when (and indent (or standalone doctype-public)) (put "\n")))
        ;; OPEN has for each element its name, whether its children are on lines of
        ;; their own, and whether its space is to be preserved.
        (loop [i 0 open ()]
          (when (< i (count events))
            (let [{:keys [type name text] :as e} (nth events i)
                  [_ lines _] (first open)
                  line! (fn [depth] (put "\n" (apply str (repeat (* amount (long depth)) \space))))]
              (case type
                :start
                (let [preserve (let [own (some (fn [[k v]] (when (= k "xml:space") v)) (:attributes e))]
                                 (if own (= own "preserve") (nth (first open) 2 false)))
                      empty (= :end (:type (nth events (inc i))))]
                  (when lines (line! (count open)))
                  (when (and (empty? open) (or doctype-system (and doctype doctype-public)))
                    (put "<!DOCTYPE " name (if doctype-public (str " PUBLIC \"" doctype-public "\"") " SYSTEM")
                         (if doctype-system (str " \"" doctype-system "\"") "") ">\n"))
                  (put "<" name)
                  (doseq [[k v] (:attributes e)] (put " " k "=\"") (escape out v true encoder) (put "\""))
                  (put (if empty "/>" ">"))
                  (if empty (recur (+ i 2) open)
                      (recur (inc i) (cons [name (and (contains? broken i) (not preserve)) preserve] open))))
                :end (do (when lines (line! (dec (count open))))
                         (put "</" name ">")
                         (recur (inc i) (rest open)))
                (do
                  ;; Java leaves a CDATA section on the line of an element before it.
                  (when (and lines (not (and (= :cdata type) (= :end (:type (nth events (dec i))))))) (line! (count open)))
                  (case type
                    :text (cond (contains? cdata-names (first (first open))) (put "<![CDATA[" (str/replace text "]]>" "]]]]><![CDATA[>") "]]>")
                                (and lines (str/blank? text)) (put (str/replace text "\n" ""))
                                :else (escape out text false encoder))
                    :cdata (put "<![CDATA[" text "]]>")
                    :comment (put "<!--" text "-->")
                    :instruction (put "<?" (:target e) (if (= "" text) "" " ") text "?>")
                    :doctype nil)
                  (recur (inc i) open))))))
        (when indent (put "\n"))))))

(defn- transform! [source result properties]
  (when-not (instance? StreamResult result) (unsupported (str "result like " (if result (.getName (class result)) "null"))))
  (when-not (contains? #{nil "xml" "text"} (get properties "method")) (unsupported (str "output method " (get properties "method"))))
  (let [^StreamResult result result
        events (read-source source)
        ^String encoding (or (get properties "encoding") "UTF-8")
        encoder (when-not (#{"UTF-8" "UTF-16"} (str/upper-case encoding)) (.newEncoder (Charset/forName encoding)))
        write (fn [^Writer out] (write! out encoder events properties) (.flush out))]
    (cond (.getWriter result) (write (.getWriter result))
          (.getOutputStream result) (write (OutputStreamWriter. ^OutputStream (.getOutputStream result) encoding))
          (.getSystemId result) (let [id (.getSystemId result)]
                                  (with-open [out (OutputStreamWriter. (java.io.FileOutputStream. (if (str/starts-with? id "file:") (File. (java.net.URI. id)) (File. ^String id))) encoding)]
                                    (write out)))
          :else (throw (TransformerException. "No output specified")))
    nil))

(defclass! "javax.xml.transform.Transformer" ["java.lang.Object"]
  (fn []
    (let [properties (atom {})
          known? (into #{} (vals keys-of-output))
          check (fn [k] (when-not (or (known? k) (str/starts-with? k "{")) (illegal (str "Attempting to access invalid Transformer property '" k "'."))))]
      (proxy [Object] []
        (setOutputProperty [k v] (check k) (swap! properties assoc k v) nil)
        (getOutputProperty [k] (check k) (get (merge {"indent" "no" "method" "xml" "encoding" "UTF-8" "version" "1.0" "omit-xml-declaration" "no"} @properties) k))
        (setOutputProperties [m] (reset! properties (into {} m)) nil)
        (getOutputProperties [] (let [p (java.util.Properties.)] (doseq [[k v] @properties] (.setProperty p k v)) p))
        (setParameter [_ _] nil) (getParameter [_] nil) (clearParameters [] nil)
        (reset [] (reset! properties {}) nil)
        (transform [source result] (transform! source result @properties))))))
(defclass! "javax.xml.transform.TransformerFactory" ["java.lang.Object"]
  (fn []
    (let [attributes (atom {})]
      (proxy [Object] []
        (newTransformer ([] (javax.xml.transform.Transformer.)) ([_] (unsupported "style sheets")))
        (newTemplates [_] (unsupported "style sheets"))
        ;; It reads nothing but the source and its entities.
        (setFeature [k v] (when-not (= k "http://javax.xml.XMLConstants/feature/secure-processing") (unsupported (str "feature " k))) nil)
        (getFeature [k] (= k "http://javax.xml.XMLConstants/feature/secure-processing"))
        (setAttribute [k v]
          (when-not (contains? #{"http://javax.xml.XMLConstants/property/accessExternalDTD" "http://javax.xml.XMLConstants/property/accessExternalStylesheet" "indent-number"} k)
            (illegal (str "Not supported: " k)))
          (swap! attributes assoc k v) nil)
        (getAttribute [k] (get @attributes k))))))
(let [make (fn [& _] (javax.xml.transform.TransformerFactory.))]
  (defstatics! "javax.xml.transform.TransformerFactory" {"newInstance" make "newDefaultInstance" make}))
