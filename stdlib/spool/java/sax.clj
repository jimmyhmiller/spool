(ns spool.java.sax
  "A SAX parser: org.xml.sax and javax.xml.parsers.SAXParser. It reads whole
  documents without checking them against their DTD, of which it takes the
  entities and the default values of attributes."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [spool.java :refer [defclass! defstatics!]])
  (:import (java.io File InputStream Reader)
           (org.xml.sax SAXParseException)))

(defclass! "org.xml.sax.SAXException" ["java.lang.Exception"]
  (fn ([] (proxy [Exception] []))
    ([message] (proxy [Exception] [message]))
    ([message cause] (proxy [Exception] [message cause]))))
(defclass! "org.xml.sax.SAXParseException" ["org.xml.sax.SAXException"]
  (fn [message line column]
    (proxy [Exception] [message]
      (getLineNumber [] line)
      (getColumnNumber [] column))))
(defclass! "org.xml.sax.SAXNotRecognizedException" ["org.xml.sax.SAXException"]
  (fn [message] (proxy [Exception] [message])))
(defclass! "org.xml.sax.ContentHandler" ["java.lang.Object"])
(defclass! "org.xml.sax.Attributes" ["java.lang.Object"])

(defn- fail [^String s at message]
  (let [before (subs s 0 (min at (count s)))
        line-start (inc (or (str/last-index-of before "\n") -1))]
    (throw (SAXParseException. message
                               (inc (count (filter #(= \newline %) before)))
                               (inc (- (count before) line-start))))))

(defn- space? [c] (case c (\space \tab \newline \return) true false))
(defn- skip-space ^long [^String s ^long i]
  (loop [i i] (if (and (< i (count s)) (space? (.charAt s i))) (recur (inc i)) i)))
(defn- at? [^String s ^long i ^String token] (.startsWith s token (int i)))

(defn- name-char? [c]
  (or (Character/isLetterOrDigit (char c)) (case c (\_ \: \- \. \u00b7) true false)
      (Character/isSurrogate (char c))
      (= 6 (Character/getType (char c)))))
(defn- name-at
  "The name that begins at I, or an error that says what is missing."
  [^String s ^long i message]
  (let [end (long (loop [j i] (if (and (< j (count s)) (name-char? (.charAt s j))) (recur (inc j)) j)))]
    (when (or (= i end) (Character/isDigit (.charAt s i)) (case (.charAt s i) (\- \.) true false))
      (fail s i message))
    (subs s i end)))

(defn- until
  "The place of TOKEN after I."
  ^long [^String s ^long i token message]
  (let [end (.indexOf s ^String token (int i))]
    (if (neg? end) (fail s (count s) message) end)))

(def ^:private predefined {"lt" "<" "gt" ">" "amp" "&" "apos" "'" "quot" "\""})
;; As many as the JDK allows, against documents whose entities refer to each
;; other to grow without limit.
(def ^:private entity-limit 64000)

(defn- character-reference [s i digits radix]
  (let [cp (try (Integer/parseInt digits radix) (catch NumberFormatException _ -1))]
    (if (or (= cp 9) (= cp 10) (= cp 13) (<= 0x20 cp 0xd7ff) (<= 0xe000 cp 0xfffd) (<= 0x10000 cp 0x10ffff))
      (String. (Character/toChars cp))
      (fail s i (str "Character reference \"&#" (when (= 16 radix) "x") digits "\" is an invalid XML character.")))))

(defn- reference
  "What the reference at I is: [end text] for a character, or [end nil name]."
  [^String s ^long i]
  (let [semi (long (loop [j (inc i)]
                     (cond (and (< j (count s)) (or (name-char? (.charAt s j)) (= \# (.charAt s j)))) (recur (inc j))
                           (and (< j (count s)) (= \; (.charAt s j))) j
                           :else (fail s j (if (= j (inc i)) "The entity name must immediately follow the '&' in the entity reference."
                                               (str "The reference to entity \"" (subs s (inc i) j) "\" must end with the ';' delimiter."))))))
        body (subs s (inc i) semi) end (inc semi)]
    (cond (str/starts-with? body "#x") [end (character-reference s i (subs body 2) 16)]
          (str/starts-with? body "#") [end (character-reference s i (subs body 1) 10)]
          (predefined body) [end (predefined body)]
          (= body "") (fail s i "The entity name must immediately follow the '&' in the entity reference.")
          :else [end nil body])))

(defn- entered
  "The entity NAME, which is not one of those that are being read."
  [ctx s i name inside]
  (let [entity (get @(:entities ctx) name)]
    (when (nil? entity) (fail s i (str "The entity \"" name "\" was referenced, but not declared.")))
    (when (contains? inside name) (fail s i (str "Recursive entity reference \"" name "\".")))
    (when (< entity-limit (vswap! (:count ctx) inc))
      (fail s i (str "The parser has encountered more than \"" entity-limit "\" entity expansions in this document.")))
    entity))

(defn- attribute-text
  "The value of an attribute: references replaced and white space made spaces."
  [ctx ^String s start end inside]
  (let [sb (StringBuilder.)]
    (loop [i (long start)]
      (if (< i (long end))
        (let [c (.charAt s i)]
          (case c
            \& (let [[next text name] (reference s i)]
                 (if name
                   (let [entity (entered ctx s i name inside)]
                     (when-not (:text entity)
                       (fail s i (str "The external entity reference \"&" name ";\" is not permitted in an attribute value.")))
                     (.append sb ^String (attribute-text ctx (:text entity) 0 (count (:text entity)) (conj inside name))))
                   (.append sb ^String text))
                 (recur (long next)))
            \< (fail s i "The value of an attribute must not contain the '<' character.")
            (do (.append sb (if (space? c) \space c)) (recur (inc i)))))
        (.toString sb)))))

(defn- quoted
  "[start end] of the quoted literal at I."
  [^String s ^long i message]
  (let [q (when (< i (count s)) (.charAt s i))]
    (if (or (= q \") (= q \')) [(inc i) (until s (inc i) (str q) message)] (fail s i message))))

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

(defn- start-tag
  "Read the tag at I. Answers [end name attributes empty?]."
  [ctx ^String s ^long i]
  (let [name (name-at s (inc i) "The content of elements must consist of well-formed character data or markup.")]
    (loop [j (+ i 1 (count name)) pairs []]
      (let [k (skip-space s j)]
        (cond
          (>= k (count s)) (fail s k "XML document structures must start and end within the same entity.")
          (or (at? s k ">") (at? s k "/>"))
          (let [given (set (map first pairs)) empty (at? s k "/>")]
            [(+ k (if empty 2 1)) name (into pairs (remove (comp given first)) (get @(:defaults ctx) name)) empty])
          (= k j) (fail s k (str "Element type \"" name "\" must be followed by either attribute specifications, \">\" or \"/>\"."))
          :else
          (let [key (name-at s k (str "Element type \"" name "\" must be followed by either attribute specifications, \">\" or \"/>\"."))
                equals (skip-space s (+ k (count key)))
                _ (when-not (at? s equals "=")
                    (fail s equals (str "Attribute name \"" key "\" associated with an element type \"" name "\" must be followed by the ' = ' character.")))
                [from to] (quoted s (skip-space s (inc equals))
                                  (str "Open quote is expected for attribute \"" key "\" associated with an  element type  \"" name "\"."))]
            (when (some #(= key (first %)) pairs)
              (fail s k (str "Attribute \"" key "\" was already specified for element \"" name "\".")))
            (recur (inc (long to)) (conj pairs [key (attribute-text ctx s from to #{})]))))))))

(declare fetch)
(defn- characters [ctx ^String text]
  (when (pos? (count text))
    (.characters (:handler ctx) (.toCharArray text) 0 (.length text))))
(defn- instruction
  "Read the processing instruction at I and answer its end."
  [ctx ^String s ^long i]
  (let [end (until s i "?>" "XML document structures must start and end within the same entity.")
        target (name-at s (+ i 2) "The processing instruction must begin with the name of the target.")]
    (when (= "xml" (str/lower-case target))
      (fail s i "The processing instruction target matching \"[xX][mM][lL]\" is not allowed."))
    (.processingInstruction (:handler ctx) target (str/triml (subs s (+ i 2 (count target)) end)))
    (+ end 2)))
(defn- comment-end [^String s ^long i]
  (let [end (until s (+ i 4) "--" "XML document structures must start and end within the same entity.")]
    (when-not (at? s end "-->") (fail s end "The string \"--\" is not permitted within comments."))
    (+ end 3)))

(defn- content
  "Read elements and text from I: one element if ROOT, or else all that is there.
  Answers where it ends. INSIDE has the names of the entities that led here."
  [ctx ^String s i root inside]
  (let [handler (:handler ctx)]
    (loop [i (long i) open ()]
      (cond
        (>= i (count s))
        (if (or root (seq open)) (fail s i "XML document structures must start and end within the same entity.") i)
        (at? s i "</")
        (let [name (name-at s (+ i 2) "The end-tag must have a name.")
              end (skip-space s (+ i 2 (count name)))]
          (when (or (empty? open) (not= name (first open)))
            (fail s end (if (empty? open) "The markup in the document following the root element must be well-formed."
                            (str "The element type \"" (first open) "\" must be terminated by the matching end-tag \"</" (first open) ">\"."))))
          (when-not (at? s end ">") (fail s end (str "The end-tag for element type \"" name "\" must end with a '>' delimiter.")))
          (.endElement handler "" "" name)
          (if (and root (empty? (rest open))) (inc end) (recur (inc end) (rest open))))
        (at? s i "<!--") (recur (long (comment-end s i)) open)
        (at? s i "<![CDATA[")
        (let [end (until s i "]]>" "XML document structures must start and end within the same entity.")]
          (characters ctx (subs s (+ i 9) end)) (recur (+ end 3) open))
        (at? s i "<?") (recur (long (instruction ctx s i)) open)
        (at? s i "<")
        (let [[end name pairs empty] (start-tag ctx s i)]
          (.startElement handler "" "" name (attributes pairs))
          (when empty (.endElement handler "" "" name))
          (cond (not empty) (recur (long end) (cons name open))
                (and root (empty? open)) end
                :else (recur (long end) open)))
        (at? s i "&")
        (let [[end text name] (reference s i)]
          (if name
            (let [entity (entered ctx s i name inside)]
              (cond (:text entity) (content ctx (:text entity) 0 false (conj inside name))
                    (get @(:features ctx) "http://xml.org/sax/features/external-general-entities" true)
                    (let [[text base] (fetch (:system entity) (:base entity))]
                      (content (assoc ctx :base base) text 0 false (conj inside name)))
                    :else (.skippedEntity handler name)))
            (characters ctx text))
          (recur (long end) open))
        :else
        (let [end (long (loop [j i] (if (or (>= j (count s)) (case (.charAt s j) (\< \&) true false)) j (recur (inc j)))))
              text (subs s i end)]
          (when-let [k (str/index-of text "]]>")]
            (fail s (+ i (long k)) "The character sequence \"]]>\" must not appear in content unless used to mark the end of a CDATA section."))
          (characters ctx text) (recur end open))))))

(defn- references-replaced
  "The replacement text of an entity: only its character references are read."
  [s text]
  (str/replace text #"&#(x?)([0-9a-fA-F]+);" (fn [[_ hex digits]] (character-reference s 0 digits (if (= hex "x") 16 10)))))

(defn- declarations
  "Read the internal subset of a DTD from I until its bracket and answer the end."
  [ctx ^String s i]
  (loop [i (skip-space s i)]
    (cond
      (>= i (count s)) (fail s i "The internal subset of the document type declaration must end with ']'.")
      (at? s i "]") (inc i)
      (at? s i "<!--") (recur (skip-space s (comment-end s i)))
      (at? s i "<?") (recur (skip-space s (instruction ctx s i)))
      (at? s i "%") (recur (skip-space s (inc (until s i ";" "The parameter entity reference must end with ';'."))))
      (at? s i "<!")
      (let [end (long (loop [j (+ i 2)]
                        (cond (>= j (count s)) (fail s j "The declaration in the document type declaration must end with '>'.")
                              (at? s j ">") j
                              (or (at? s j "\"") (at? s j "'")) (recur (inc (until s (inc j) (str (.charAt s j)) "The literal must end with its quote.")))
                              :else (recur (inc j)))))
            text (subs s i end)]
        (if-let [[_ parameter name kind a b] (re-find #"(?s)^<!ENTITY\s+(%\s+)?(\S+)\s+(?:(SYSTEM|PUBLIC)\s+)?(\"[^\"]*\"|'[^']*')(?:\s+(\"[^\"]*\"|'[^']*'))?" text)]
          (let [bare #(when % (subs % 1 (dec (count %))))]
            ; The first declaration of an entity counts.
            (when-not parameter
              (vswap! (:entities ctx)
                      #(merge {name (case kind
                                      nil {:text (references-replaced s (bare a))}
                                      "SYSTEM" {:system (bare a) :base (:base ctx)}
                                      "PUBLIC" {:system (bare b) :base (:base ctx)})} %))))
          (when-let [[_ element rest] (re-find #"(?s)^<!ATTLIST\s+(\S+)(.*)$" text)]
            (doseq [[_ name value] (re-seq #"(?s)(\S+)\s+(?:CDATA|IDREFS?|ID|ENTITY|ENTITIES|NMTOKENS?|(?:NOTATION\s*)?\([^)]*\))\s+(?:#REQUIRED|#IMPLIED|(?:#FIXED\s+)?(\"[^\"]*\"|'[^']*'))" rest)
                    :when value]
              (vswap! (:defaults ctx) update element
                      #(if (some (comp #{name} first) %) % (conj (or % []) [name (attribute-text ctx value 1 (dec (count value)) #{})]))))))
        (recur (skip-space s (inc end))))
      :else (fail s i "The markup declarations contained or pointed to by the document type declaration must be well-formed."))))

(defn- doctype [ctx ^String s ^long i]
  (loop [j (+ i 9)]
    (cond (>= j (count s)) (fail s j "The document type declaration must end with '>'.")
          (at? s j ">") (inc j)
          (at? s j "[") (recur (long (declarations ctx s (inc j))))
          (or (at? s j "\"") (at? s j "'")) (recur (inc (until s (inc j) (str (.charAt s j)) "The identifier must end with its quote.")))
          :else (recur (inc j)))))

(defn- document [ctx ^String s]
  (when (str/blank? s) (fail s (count s) "Premature end of file."))
  (let [handler (:handler ctx)
        misc (fn [i after]
               (loop [i (skip-space s i)]
                 (cond (at? s i "<!--") (recur (skip-space s (comment-end s i)))
                       (at? s i "<?") (recur (skip-space s (instruction ctx s i)))
                       (and (not after) (at? s i "<!DOCTYPE")) (recur (skip-space s (doctype ctx s i)))
                       :else i)))]
    (.startDocument handler)
    (let [start (misc 0 false)
          _ (when-not (at? s start "<") (fail s start "Content is not allowed in prolog."))
          end (misc (content ctx s start true #{}) true)]
      (when (< (long end) (count s))
        (fail s end (if (at? s end "<") "The markup in the document following the root element must be well-formed."
                        "Content is not allowed in trailing section."))))
    (.endDocument handler)))

(defn- decoded
  "The text of a document or an external entity, in the encoding that it says it
  has, without its declaration and with one kind of line end."
  [^bytes bytes]
  (let [byte-at #(if (< % (alength bytes)) (bit-and 255 (aget bytes %)) -1)
        mark (case [(byte-at 0) (byte-at 1)]
               ([254 255] [0 60]) "UTF-16BE"
               ([255 254] [60 0]) "UTF-16LE"
               nil)
        head (String. bytes 0 (min 200 (alength bytes)) "ISO-8859-1")
        declared (second (re-find #"^(?:\u00ef\u00bb\u00bf)?<\?xml[^>]*?encoding\s*=\s*[\"']([A-Za-z0-9._-]+)[\"']" head))
        text (String. bytes ^String (or mark declared "UTF-8"))
        text (if (str/starts-with? text "\ufeff") (subs text 1) text)
        text (str/replace text #"\r\n?" "\n")]
    (if (re-find #"^<\?xml\s" text)
      ; Blanks keep the columns of errors.
      (let [end (+ 2 (until text 0 "?>" "The XML declaration must end with \"?>\"."))]
        (str (str/replace (subs text 0 end) #"[^\n]" " ") (subs text end)))
      text)))

(defn- opened [source base]
  (cond (instance? InputStream source) [source nil]
        (instance? File source) [(io/input-stream source) (.toURI ^File source)]
        (string? source)
        (let [uri (cond (re-find #"^[a-zA-Z][a-zA-Z0-9+.-]+:" source) (java.net.URI. source)
                        base (.resolve ^java.net.URI base ^String source)
                        :else (.toURI (File. ^String source)))]
          [(io/input-stream (.toURL ^java.net.URI uri)) uri])
        (nil? source) (throw (IllegalArgumentException. "InputStream cannot be null"))
        :else (throw (IllegalArgumentException. (str "Cannot parse XML from a " (.getName (class source)))))))
(defn- fetch [source base]
  (let [[in base] (opened source base)]
    [(decoded (with-open [in ^InputStream in] (.readAllBytes in))) base]))

(def ^:private known-features
  #{"http://xml.org/sax/features/external-general-entities"
    "http://xml.org/sax/features/external-parameter-entities"
    "http://xml.org/sax/features/namespaces"
    "http://xml.org/sax/features/validation"
    "http://apache.org/xml/features/nonvalidating/load-external-dtd"
    "http://apache.org/xml/features/disallow-doctype-decl"})
(defclass! "org.xml.sax.XMLReader" ["java.lang.Object"])
(defclass! "javax.xml.parsers.SAXParser" ["java.lang.Object"]
  (fn []
    (let [features (volatile! {})
          reader (proxy [org.xml.sax.XMLReader] []
                   (getFeature [name] (boolean (get @features name)))
                   (setFeature [name value]
                     (when-not (known-features name)
                       (throw (org.xml.sax.SAXNotRecognizedException. (str "Feature '" name "' is not recognized."))))
                     (when (and value (contains? #{"http://xml.org/sax/features/validation" "http://xml.org/sax/features/namespaces"
                                                   "http://apache.org/xml/features/disallow-doctype-decl"} name))
                       (throw (UnsupportedOperationException. (str "The SAX parser of Spool has no feature " name))))
                     (vswap! features assoc name value)
                     nil))]
      (proxy [Object] []
        (getXMLReader [] reader)
        (parse [source handler]
          (let [[text base] (fetch source nil)]
            (document {:handler handler :features features :base base
                       :entities (volatile! {}) :defaults (volatile! {}) :count (volatile! 0)}
                      text)))))))
(defclass! "javax.xml.parsers.SAXParserFactory" ["java.lang.Object"]
  (fn [] (proxy [Object] []
           (newSAXParser [] (javax.xml.parsers.SAXParser.)))))
(defstatics! "javax.xml.parsers.SAXParserFactory"
  {"newInstance" (fn [] (javax.xml.parsers.SAXParserFactory.))})
