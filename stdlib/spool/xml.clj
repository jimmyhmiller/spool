(ns spool.xml
  "A reader of XML documents, one event at a time, for the parsers of Java: SAX,
  StAX and the transformer. It holds the text of the document, and doesn't check
  it against its DTD, of which it takes the entities and the default values of
  attributes."
  (:require [clojure.java.io :as io]
            [clojure.string :as str])
  (:import (java.io File InputStream)))

(defn place
  "The line and column at a position, from 1."
  [^String s at]
  (let [before (subs s 0 (min (long at) (count s)))]
    [(inc (count (filter #(= \newline %) before)))
     (- (count before) (long (or (str/last-index-of before "\n") -1)))]))
(defn- fail
  "Every error in a document has its message and the place."
  [s at message]
  (let [[line column] (place s at)]
    (throw (ex-info message {::error true :line line :column column}))))
(defn error
  "The line and column of an error in a document, or nil for another exception."
  [e]
  (let [{::keys [error] :keys [line column]} (ex-data e)] (when error [line column])))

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
    (cond (str/starts-with? body "#x") [end (character-reference s end (subs body 2) 16)]
          (str/starts-with? body "#") [end (character-reference s end (subs body 1) 10)]
          (predefined body) [end (predefined body)]
          (= body "") (fail s i "The entity name must immediately follow the '&' in the entity reference.")
          :else [end nil body])))

(defn- entered
  "The entity NAME, which is not one of those that are being read."
  [ctx s i name inside]
  (let [entity (get @(:entities ctx) name)]
    (when (nil? entity) (fail s (+ (long i) 2 (count name)) (str "The entity \"" name "\" was referenced, but not declared.")))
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

(defn- start-tag
  "Read the tag at I. Answers [end name attributes empty?
  given], where the first GIVEN attributes are not from the DTD."
  [ctx ^String s ^long i]
  (let [name (name-at s (inc i) "The content of elements must consist of well-formed character data or markup.")]
    (loop [j (+ i 1 (count name)) pairs []]
      (let [k (skip-space s j)]
        (cond
          (>= k (count s)) (fail s k "XML document structures must start and end within the same entity.")
          (or (at? s k ">") (at? s k "/>"))
          (let [given (set (map first pairs)) empty (at? s k "/>")]
            [(+ k (if empty 2 1)) name (into pairs (remove (comp given first)) (get @(:defaults ctx) name)) empty (count pairs)])
          (= k j) (fail s k (str "Element type \"" name "\" must be followed by either attribute specifications, \">\" or \"/>\"."))
          :else
          (let [key (name-at s k (str "Element type \"" name "\" must be followed by either attribute specifications, \">\" or \"/>\"."))
                equals (skip-space s (+ k (count key)))
                _ (when-not (at? s equals "=")
                    (fail s equals (str "Attribute name \"" key "\" associated with an element type \"" name "\" must be followed by the ' = ' character.")))
                [from to] (quoted s (skip-space s (inc equals))
                                  (str "Open quote is expected for attribute \"" key "\" associated with an  element type  \"" name "\"."))]
            (when (some #(= key (first %)) pairs)
              (fail s (inc (long to)) (str "Attribute \"" key "\" was already specified for element \"" name "\".")))
            (when-let [at (str/index-of (subs s from to) "<")]
              (fail s (+ (long from) (long at) 1) (str "The value of attribute \"" key "\" associated with an element type \"" name "\" must not contain the '<' character.")))
            (recur (inc (long to)) (conj pairs [key (attribute-text ctx s from to #{})]))))))))

(defn- instruction-at
  "Read the processing instruction at I. Answers [end target text]."
  [^String s ^long i]
  (let [end (until s i "?>" "XML document structures must start and end within the same entity.")
        target (name-at s (+ i 2) "The processing instruction must begin with the name of the target.")]
    (when (= "xml" (str/lower-case target))
      (fail s i "The processing instruction target matching \"[xX][mM][lL]\" is not allowed."))
    [(+ end 2) target (str/triml (subs s (+ i 2 (count target)) end))]))
(defn- instruction
  "Read an instruction of the DTD and answer its end."
  [ctx s i]
  (let [[end target text] (instruction-at s i)]
    (when-let [f (:instruction ctx)] (f target text))
    end))
(defn- comment-end [^String s ^long i]
  (let [end (until s (+ i 4) "--" "XML document structures must start and end within the same entity.")]
    (when-not (at? s end "-->") (fail s (+ end 2) "The string \"--\" is not permitted within comments."))
    (+ end 3)))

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


;; -- events -------------------------------------------------------------------------
;; The state of a reader is a map with the text :s that is being read and the
;; position :i in it, the names of the :open elements, and the :frames that it
;; returns to after the text of an entity. INSIDE has the names of the entities
;; that led here.

(defn- ended [s i] (fail s i "XML document structures must start and end within the same entity."))

(defn- enter [st text name base]
  (assoc st :s text :i 0 :base base :inside (conj (:inside st) name) :depth (count (:open st))
         :frames (cons (select-keys st [:s :i :base :inside :depth]) (:frames st))))
(defn- leave [{:keys [s i frames open depth] :as st}]
  (when (or (empty? frames) (not= depth (count open))) (ended s i))
  (merge st (first frames) {:frames (rest frames)}))

(declare fetch context)
(defn- text-event
  "The text from here to the next markup, or nil if there is none, as when an entity
  begins with markup. References and CDATA sections are events of their own unless
  the reader joins them."
  [{:keys [join entities? external?] :as ctx} st]
  (let [sb (StringBuilder.)
        event (fn [st] [{:type :text :text (.toString sb)} st])]
    (loop [{:keys [^String s i] :as st} st any false]
      (let [i (long i)]
        (cond
          (>= i (count s))
          (cond (seq (:frames st)) (recur (leave st) any)
                any (event st)
                :else (ended s i))
          (at? s i "<![CDATA[")
          (if (and any (not join)) (event st)
              (let [end (until s i "]]>" "XML document structures must start and end within the same entity.")
                    text (subs s (+ i 9) end) st (assoc st :i (+ end 3))]
                (if-not join [{:type :cdata :text text} st]
                  (do (.append sb text) (recur st true)))))
          (at? s i "<") (if any (event st) [nil st])
          (at? s i "&")
          (let [[end text name] (reference s i) after (assoc st :i end)]
            (cond
              (and any (not join)) (event st)
              (nil? name) (do (.append sb ^String text) (if join (recur after true) (event after)))
              :else
              (let [entity (entered ctx s i name (:inside st))]
                (cond (not entities?) (if any (event st) [{:type :entity :name name :text (:text entity)} after])
                      (:text entity) (recur (enter after (:text entity) name (:base st)) any)
                      external? (let [{:keys [text base]} (fetch (:system entity) (:base entity))]
                                  (recur (enter after text name base) any))
                      any (event st)
                      :else [{:type :skipped :name name} after]))))
          :else
          (let [end (long (loop [j i] (if (or (>= j (count s)) (case (.charAt s j) (\< \&) true false)) j (recur (inc j)))))
                text (subs s i end)]
            (when-let [k (str/index-of text "]]>")]
              (fail s (+ i (long k) 3) "The character sequence \"]]>\" must not appear in content unless used to mark the end of a CDATA section."))
            (.append sb text)
            (recur (assoc st :i end) true)))))))

(defn- start-event [ctx {:keys [s i open] :as st}]
  (let [[end name attributes empty given] (start-tag ctx s i)]
    [{:type :start :name name :attributes attributes :given given}
     (assoc st :i end :open (cons name open) :phase (if empty :empty :content))]))
(defn- closed [st] (let [open (rest (:open st))] (assoc st :open open :phase (if (seq open) :content :after))))

(defn- markup
  "A comment or a processing instruction, or nil."
  [{:keys [s i] :as st}]
  (cond (at? s i "<!--") (let [end (long (comment-end s i))] [{:type :comment :text (subs s (+ (long i) 4) (- end 3))} (assoc st :i end)])
        (at? s i "<?") (let [[end target text] (instruction-at s i)] [{:type :instruction :target target :text text} (assoc st :i end)])))

(defn next-event
  "The next event of a reader, and its state after that. The :type is :start,
  :end, :text, :cdata, :entity, :skipped, :comment, :instruction, :doctype or
  :finish."
  [ctx {:keys [s phase open depth] :as st}]
  (case phase
    :empty [{:type :end :name (first open)} (closed st)]
    :content
    (let [i (long (:i st))]
      (or (when-not (at? s i "<![CDATA[")
            (if (at? s i "</")
              (let [name (name-at s (+ i 2) (str "The element type \"" (first open) "\" must be terminated by the matching end-tag \"</" (first open) ">\"."))
                    end (skip-space s (+ i 2 (count name)))]
                (when (= (long depth) (count open)) (ended s i))
                (when (not= name (first open))
                  (fail s (+ i 2) (str "The element type \"" (first open) "\" must be terminated by the matching end-tag \"</" (first open) ">\".")))
                (when-not (at? s end ">") (fail s end (str "The end-tag for element type \"" name "\" must end with a '>' delimiter.")))
                [{:type :end :name name} (closed (assoc st :i (inc end)))])
              (or (markup st) (when (at? s i "<") (start-event ctx st)))))
          (let [[event st] (text-event ctx st)] (if event [event st] (recur ctx st)))))
    (:before :after)
    (let [i (skip-space s (:i st)) st (assoc st :i i) before (= phase :before)]
      (cond
        (and before (str/blank? s)) (fail s (count s) "Premature end of file.")
        (>= i (count s)) (if before (ended s i) [{:type :finish} (assoc st :phase :done)])
        (and before (at? s i "<!DOCTYPE"))
        (let [end (doctype (if (:dtd? ctx) ctx (context {})) s i)] [{:type :doctype :text (subs s i end)} (assoc st :i end)])
        :else
        (or (markup st)
            (cond (and before (at? s i "<")) (start-event ctx st)
                  before (fail s i "Content is not allowed in prolog.")
                  (at? s i "<") (fail s (inc i) "The markup in the document following the root element must be well-formed.")
                  :else (fail s i "Content is not allowed in trailing section.")))))
    :done [{:type :finish} st]))

;; -- documents -----------------------------------------------------------------------

(def ^:private declaration-pattern #"(?s)^<\?xml\s(.*?)\?>")
(defn- declared
  "What the declaration of a document says: :version, :encoding, :standalone."
  [text]
  (into {} (map (fn [[_ k a b]] [(keyword k) (or a b)]))
        (re-seq #"(\w+)\s*=\s*(?:\"([^\"]*)\"|'([^']*)')" (or (second (re-find declaration-pattern text)) ""))))

(defn document
  "A document from its text: its :text without the declaration and with one kind
  of line end, and what the declaration says."
  [text]
  (let [text (str/replace text #"\r\n?" "\n")]
    (assoc (declared text)
           :text (if (re-find #"^<\?xml\s" text)
                   ; Blanks keep the columns of errors.
                   (let [end (+ 2 (until text 0 "?>" "The XML declaration must end with \"?>\"."))]
                     (str (str/replace (subs text 0 end) #"[^\n]" " ") (subs text end)))
                   text))))

(defn decoded
  "A document from its bytes, in the encoding that it says it has, which is the
  :read-as of the result."
  [^bytes bytes]
  (let [byte-at #(if (< % (alength bytes)) (bit-and 255 (aget bytes %)) -1)
        mark (case [(byte-at 0) (byte-at 1)]
               ([254 255] [0 60]) "UTF-16BE"
               ([255 254] [60 0]) "UTF-16LE"
               nil)
        head (String. bytes 0 (min 200 (alength bytes)) "ISO-8859-1")
        named (second (re-find #"^(?:\u00ef\u00bb\u00bf)?<\?xml[^>]*?encoding\s*=\s*[\"']([A-Za-z0-9._-]+)[\"']" head))
        read-as (or mark named "UTF-8")
        text (String. bytes ^String read-as)]
    (assoc (document (if (str/starts-with? text "\ufeff") (subs text 1) text)) :read-as read-as)))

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
(defn fetch
  "The document at a file, a stream or an address, which can be relative to BASE."
  [source base]
  (let [[in base] (opened source base)]
    (assoc (decoded (with-open [in ^InputStream in] (.readAllBytes in))) :base base)))

(defn line-and-column
  "Where the index I is in a text, both counted from one."
  [^String text i]
  (let [i (min (long i) (count text)) start (.lastIndexOf text 10 (int (dec i)))]
    [(inc (count (re-seq #"\n" (subs text 0 i)))) (- i start)]))

(defn context
  "What a reader needs besides its state. :join makes one event of adjacent text,
  :entities? replaces references to entities, also external ones if :external?.
  :instruction is a function for the instructions in the DTD, of which nothing
  else counts without :dtd?."
  [options]
  (merge {:dtd? true :entities? true :external? true :entities (volatile! {}) :defaults (volatile! {}) :count (volatile! 0)} options))
(defn start
  "The state of a reader at the beginning of a document."
  [{:keys [text base]}]
  {:s text :i 0 :base base :inside #{} :depth 0 :frames () :open () :phase :before})
(defn position
  "Where in its document a reader is."
  [{:keys [i frames]}]
  (if (seq frames) (:i (last frames)) i))
