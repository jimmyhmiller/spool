;; XML of javax.xml, cookies of java.net.
;; tests/aot/as-jvm-run compares what this prints with xml.out, which a JVM has printed.
(import '(clojure.lang APersistentMap) '(java.io ByteArrayInputStream ByteArrayOutputStream StringReader StringWriter) '(java.net CookieManager CookiePolicy HttpCookie URI) '(javax.xml.namespace QName) '(javax.xml.stream XMLInputFactory XMLOutputFactory XMLStreamReader XMLStreamWriter) '(javax.xml.transform OutputKeys TransformerFactory) '(javax.xml.transform.stream StreamResult StreamSource))
(defmacro caught [& body] `(try ~@body (catch Throwable e# [(symbol (.getSimpleName (class e#))) (ex-message e#)])))
(defmacro t [& forms] `(do ~@(map (fn [f] `(println (pr-str '~f) "\n  =>" (pr-str (caught ~f)))) forms)))
(defn reader
  (^XMLStreamReader [s] (reader {} s))
  (^XMLStreamReader [properties s]
   (let [f (XMLInputFactory/newInstance)]
     (doseq [[k v] properties] (.setProperty f k v))
     (if (string? s) (.createXMLStreamReader f (StringReader. s)) (.createXMLStreamReader f (ByteArrayInputStream. s))))))
(defn event [^XMLStreamReader r]
  (let [e (.getEventType r)]
    (case (int e)
      1 [e (.getPrefix r) (.getLocalName r) (.getNamespaceURI r)
         (vec (for [i (range (.getAttributeCount r))] [(str (.getAttributeName r i)) (.getAttributePrefix r i) (.getAttributeValue r (int i)) (.isAttributeSpecified r i)]))
         (vec (for [i (range (.getNamespaceCount r))] [(.getNamespacePrefix r i) (.getNamespaceURI r (int i))]))]
      2 [e (str (.getName r))]
      (4 5 11) [e (.getText r) (.isWhiteSpace r)]
      3 [e (.getPITarget r) (.getPIData r)]
      7 [e (.getVersion r) (.getEncoding r) (.getCharacterEncodingScheme r) (.isStandalone r)]
      9 [e (.getLocalName r) (.getText r)]
      [e])))
(defn events
  ([s] (events {} s))
  ([properties s]
   (let [r (reader properties s)]
     (loop [out [(event r)]]
       (let [e (caught (if (.hasNext r) (do (.next r) (event r)) :end))]
         (cond (= e :end) out (symbol? (first e)) (conj out e) :else (recur (conj out e))))))))
(defn written [f] (let [out (StringWriter.) w (.createXMLStreamWriter (XMLOutputFactory/newInstance) out)] (f w) (.flush w) (str out)))
(defn transformed [properties s]
  (let [t (.newTransformer (TransformerFactory/newInstance)) out (StringWriter.)]
    (doseq [[k v] properties] (.setOutputProperty t k v))
    (.transform t (StreamSource. (StringReader. s)) (StreamResult. out))
    (str out)))
(defn cookies [header] (mapv (fn [^HttpCookie c] [(.getName c) (.getValue c) (.getDomain c) (.getPath c) (.getMaxAge c) (.getSecure c) (.isHttpOnly c) (.getVersion c) (str c)]) (HttpCookie/parse header)))
(def docs ["<a>x</a>" "<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?>\n<!-- c -->\n<a x='1' y=\"&lt;2&#65;\">one&amp;two<![CDATA[<raw>]]>three<b/> <!--in--><?pi some data?></a>\n<!--end-->\n"
 "<p:a xmlns:p='urn:p' xmlns='urn:d' p:x='1' y='2'><b xmlns=''/><c/></p:a>" "<a><b></a>" "<a>" "<a></a><b/>" "" "x" "<p:a/>" "<a p:x='1'/>" "<a>&foo;</a>" "<a><!-- a -- b --></a>"
 "<!DOCTYPE a [<!ENTITY e 'hi<b/>there'><!ENTITY f \"F\"><!ATTLIST a d CDATA 'dflt'>]><a z='&f;'>1&e;2&f;</a>" "<a>\r\n x\ty\r</a>" "<a>]]></a>" "<a>&#0;</a>" "<a xml:lang='en'/>" "<a><![CDATA[]]></a>" "<a xmlns:p='u' xmlns:q='u' p:x='1' q:x='2'/>" "<a>x</ a>" "<a><</a>" "<a>&amp</a>"])
(doseq [d docs] (println (pr-str d) "\n  =>" (pr-str (events d))))
(t (events {XMLInputFactory/IS_COALESCING true} (nth docs 1)) (events {XMLInputFactory/IS_COALESCING true} (nth docs 2)))
(t (events {XMLInputFactory/IS_NAMESPACE_AWARE false} "<p:a xmlns:p='u' p:x='1' xmlns='v'>&lt;<b/></p:a>")
   (events {XMLInputFactory/IS_REPLACING_ENTITY_REFERENCES false} "<!DOCTYPE a [<!ENTITY e 'hi'>]><a>1&e;2</a>")
   (events {XMLInputFactory/IS_SUPPORTING_EXTERNAL_ENTITIES false} "<!DOCTYPE a [<!ENTITY e SYSTEM 'file:///nonexist'>]><a>1&e;2</a>")
   (events (.getBytes "<?xml version='1.0' encoding='ISO-8859-1'?><a>é</a>" "ISO-8859-1"))
   (events (.getBytes "\ufeff<a>é</a>" "UTF-16LE"))
   (.setProperty (XMLInputFactory/newInstance) "junk" 1)
   (.setProperty (XMLInputFactory/newInstance) XMLInputFactory/IS_VALIDATING true)
   (let [r (reader "<a k='v' n:k='w' xmlns:n='N'>text<b>in</b></a>")] [(.nextTag r) (.getAttributeValue r nil "k") (.getAttributeValue r "N" "k") (.getAttributeValue r nil "zz") (.getNamespaceURI r "n") (.next r) (.next r) (.getElementText r) (.getEventType r)])
   (let [r (reader "<a>\n  <b c='1'/>\n x</a>")] (loop [out []] (if (.hasNext r) (let [e (.next r) l (.getLocation r)] (recur (conj out [e (.getLineNumber l) (.getColumnNumber l) (.getCharacterOffset l)]))) out)))
   (.getText (reader "<a/>"))
   (written (fn [^XMLStreamWriter x] (.writeStartDocument x) (.writeStartElement x "a") (.writeAttribute x "k" "<&>\"'é") (.writeCharacters x "<&>\"'é😀") (.writeEndElement x) (.writeEndDocument x)))
   (written (fn [^XMLStreamWriter x] (.writeStartDocument x "UTF-8" "1.0") (.writeEmptyElement x "a") (.writeAttribute x "k" "v") (.writeEmptyElement x "b") (.writeEndDocument x)))
   (written (fn [^XMLStreamWriter x] (.writeStartElement x "a") (.writeStartElement x "b") (.writeEndDocument x)))
   (written (fn [^XMLStreamWriter x] (.writeStartElement x "p" "a" "urn:p") (.writeNamespace x "p" "urn:p") (.writeDefaultNamespace x "urn:d") (.writeAttribute x "p" "urn:p" "k" "v") (.writeEmptyElement x "p" "e" "urn:p") (.writeCData x "a<b") (.writeComment x " c ") (.writeProcessingInstruction x "t" "d") (.writeEntityRef x "nbsp") (.writeEndElement x)))
   (written (fn [^XMLStreamWriter x] (.writeStartElement x "urn:p" "a")))
   (written (fn [^XMLStreamWriter x] (.setPrefix x "p" "urn:p") (.writeStartElement x "urn:p" "a") (.writeAttribute x "urn:p" "k" "v") (.writeEndElement x)))
   (written (fn [^XMLStreamWriter x] (.writeStartElement x "a") (.writeCharacters x "x") (.writeAttribute x "k" "v")))
   (let [f (doto (XMLOutputFactory/newInstance) (.setProperty XMLOutputFactory/IS_REPAIRING_NAMESPACES true)) out (StringWriter.) x (.createXMLStreamWriter f out)]
     (.writeStartElement x "p" "a" "urn:p") (.writeAttribute x "q" "urn:q" "k" "v") (.writeEmptyElement x "p" "b" "urn:p") (.writeEndElement x) (.flush x) (str out))
   (let [out (ByteArrayOutputStream.) x (.createXMLStreamWriter (XMLOutputFactory/newInstance) out "ISO-8859-1")] (.writeStartElement x "a") (.writeCharacters x "é€") (.writeEndElement x) (.close x) (String. (.toByteArray out) "ISO-8859-1")))
(doseq [p [{} {OutputKeys/INDENT "yes"} {OutputKeys/METHOD "xml" OutputKeys/INDENT "yes" "{http://xml.apache.org/xslt}indent-amount" "2" OutputKeys/DOCTYPE_PUBLIC "yes"}]
       d ["<a><b>x</b><c><d/><e k='v'>t<f/>u</e></c></a>" "<a>\n  <b/>\n\n <c>x</c>\n</a>" "<a>é&lt;&amp;&gt;\"'<!-- c --><?p d?><![CDATA[x<y]]></a>" "<!-- c --><a/><!-- d -->" "<a k='&lt;&quot;&apos;&#10;&gt;&#9;é'/>" "<a xml:space='preserve'><b/><c/></a>" "<!DOCTYPE a><a><b/></a>"]]
   (println (pr-str p d) "\n  =>" (pr-str (caught (transformed p d)))))
(t (transformed {OutputKeys/OMIT_XML_DECLARATION "yes"} "<a><b/></a>") (transformed {OutputKeys/ENCODING "ISO-8859-1"} "<a>é€</a>") (transformed {OutputKeys/DOCTYPE_SYSTEM "x.dtd"} "<a/>") (transformed {OutputKeys/METHOD "text"} "<a>x&lt;<b>y</b></a>") (transformed {"junk" "x"} "<a/>") (transformed {} "<a>")
   (let [q (QName. "u" "l" "p")] [(str q) (.getPrefix q) (= q (QName. "u" "l")) (.hashCode q) (str (QName/valueOf "{u}l")) (get {(QName. "u" "l") 1} q)]) (QName/valueOf "{u") (str (QName. nil "l")))
(doseq [h ["a=b" "Set-Cookie: a=b; Path=/x; Secure; HttpOnly" "a=\"b c\"; path=/" "a=b; Max-Age=100; Path=/" "a=b; Expires=Wed, 21 Oct 1995 07:28:00 GMT; domain=.X.com" "a=b; expires=junk" "a" "$a=b" "" "set-cookie2: a=b;Version=1;Port=\"80,81\";Discard, c=d;version=1" "a=b; max-age=x"]] (println (pr-str h) "\n  =>" (pr-str (caught (cookies h)))))
(t (mapv (fn [[d h]] (HttpCookie/domainMatches d h)) [[".a.com" "x.a.com"] [".a.com" "x.y.a.com"] ["a.com" "a.com"] [".com" "a.com"] [".local" "x"] [nil "a"] [".a.com" "a.com"]])
   (let [m (CookieManager. nil CookiePolicy/ACCEPT_ALL) read (fn [u] (vec (get (.get m (URI. u) {}) "Cookie")))]
     (.put m (URI. "http://a.x.com/p/q") {"Set-Cookie" ["a=1" "c=3; Domain=.x.com; path=/" "s=4; Secure; Path=/" "z=7; max-age=0; path=/"]})
     [(read "http://a.x.com/p/z") (read "https://a.x.com/") (read "http://b.x.com/p") (read "http://y.com/")])
   (APersistentMap/mapEquals {:a 1} (java.util.HashMap. {:a 1})) (APersistentMap/mapEquals {:a 1} {:a 1N}) (= (APersistentMap/mapHash {:a 1 "b" [2]}) (.hashCode {:a 1 "b" [2]})))
