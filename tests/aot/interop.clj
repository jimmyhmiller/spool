;; Calls of host methods, statics, constructors and fields. Compiled code
;; has a direct way for many of them, which has to agree with the general
;; one for every receiver and operand. Runs on the JVM, too.
(defn check [what expected actual]
  (when-not (= expected actual) (throw (ex-info (str what " " (pr-str actual)) {:expected expected :actual actual}))))
(defn failure [f] (try (f) (catch Throwable e (.getName (class e)))))
(def iob "java.lang.StringIndexOutOfBoundsException")
(def npe "java.lang.NullPointerException")
(def iae "java.lang.IllegalArgumentException")

;; Strings
(defn replaced [^String s ^CharSequence a ^CharSequence b] (.replace s a b))
(check "replace" ["a&lt;b&lt;" "abc" "-a-b-" "x" "\u00e9b" "b"]
  [(replaced "a<b<" "<" "&lt;") (replaced "abc" "z" "y") (replaced "ab" "" "-") (replaced "xyy" "yy" "") (replaced "\u00e9a" "a" "b") (replaced "aa" "aa" "b")])
(check "replace untyped" ["a-b" "a-b" "\u00e9-"] [(.replace "a+b" "+" "-") (.replace "a+b" \+ \-) (.replace "\u00e9+" \+ \-)])
(let [s "abc"] (check "same string" true (identical? s (.replace s \x \y))))
(check "replace null" npe (failure #(replaced "a" nil "b")))
(check "replace other sequences" "xbc" (replaced "abc" (StringBuilder. "a") (StringBuilder. "x")))
(check "substring" ["cd" "" "abcd" "\u00e9x" iob iob]
  [(.substring "abcd" 2) (.substring "abcd" 4) (.substring "abcd" 0) (.substring "a\u00e9x" 1) (failure #(.substring "abcd" 5)) (failure #(.substring "abcd" -1))])
(check "indexOf from" [2 -1 -1 2 3 3 0]
  [(.indexOf "ababc" "ab" 1) (.indexOf "abc" "a" 1) (.indexOf "abc" "a" 9) (.indexOf "abcabc" (int \c) 0) (.indexOf "\u00e9\u00e9abc" "bc" 0) (.indexOf "aaab" "b" -5) (.indexOf "abc" "" 0)])
(check "isEmpty" [true false] [(.isEmpty "") (.isEmpty "a")])
(check "startsWith from" [true false false true false] [(.startsWith "abc" "bc" 1) (.startsWith "abc" "bc" 2) (.startsWith "abc" "c" 7) (.startsWith "\u00e9bc" "bc" 1) (.startsWith "abc" "a" -1)])
(check "codePointAt" [98 233 iob] [(.codePointAt "abc" 1) (.codePointAt "\u00e9" 0) (failure #(.codePointAt "abc" 3))])
(check "concat" ["ab" "a" "b"] [(.concat "a" "b") (.concat "a" "") (.concat "" "b")])
(check "hashCode" [96354 0 -538398936] [(.hashCode "abc") (.hashCode "") (.hashCode "hello world, again")])
;; The same string can enter a Java collection or a Clojure hash trie first.
;; Force distinct, equal keys, and compute their hashes in opposite orders.
(let [trie (zipmap (range 32) (range 32))]
  (doseq [s ["" "\u0000" "abc" "hello world, again" "a\u03bb\u0000b"]]
    (let [^String a (String. (.toCharArray ^String s))
          ^String b (String. (.toCharArray ^String s))
          j (.hashCode a)
          h (hash b)]
      (check "java first" [j h] [(.hashCode b) (hash a)])
      (check "shared hashes" [:a :b] [(get (assoc trie a :a) b) (get (assoc trie b :b) a)])
      (check "count and hashes" [(count s) h j] [(count a) (hash a) (.hashCode a)]))))

;; StringBuilder
(let [sb (StringBuilder. "hello")]
  (check "builder" ["hexlo" 5 "olxeh" "ol" "Zl" "Z12l" "Zl"]
    [(do (.setCharAt sb 2 \x) (.toString sb)) (.length sb) (str (.reverse sb)) (do (.setLength sb 2) (str sb)) (do (.setCharAt sb 0 \Z) (str sb))
     (str (.insert sb 1 "12")) (str (.deleteCharAt (.deleteCharAt sb 1) 1))])
  (check "builder errors" [iob iob iob iob]
    [(failure #(.deleteCharAt sb 2)) (failure #(.setCharAt sb 2 \a)) (failure #(.insert sb 9 "a")) (failure #(.setLength sb -1))])
  (check "insert" "\u00e9aZl" (str (.insert (.insert sb 0 \a) 0 "\u00e9")))
  (check "longer" [8 (int 0)] (do (.setLength sb 8) [(.length sb) (int (.charAt sb 7))])))
(check "new builder" ["" "ab" "" "\u00e9" "ab"] [(str (StringBuilder.)) (str (StringBuilder. "ab")) (str (StringBuilder. 10)) (str (StringBuilder. "\u00e9")) (str (StringBuilder. (StringBuilder. "ab")))])
(check "new builder errors" "java.lang.NegativeArraySizeException" (failure #(StringBuilder. -1)))
(check "capacity" [16 18 5] [(.capacity (StringBuilder.)) (.capacity (StringBuilder. "ab")) (.capacity (StringBuilder. 5))])

;; Readers and writers
(let [r (java.io.PushbackReader. (java.io.StringReader. "a\u00e9") 1) a (.read r)]
  (.unread r a)
  (check "reader" [97 97 233 -1 -1] [a (.read r) (.read r) (.read r) (.read r)])
  (check "overflow" "java.io.IOException" (failure #(do (.unread r 1) (.unread r 2))))
  (.close r)
  (check "closed" ["java.io.IOException" "java.io.IOException"] [(failure #(.read r)) (failure #(.unread r 1))]))
(let [r (java.io.BufferedReader. (java.io.StringReader. "a\nb\r\nc"))]
  (check "readLine" ["a" "b" "c" nil] [(.readLine r) (.readLine r) (.readLine r) (.readLine r)]))
(let [w (java.io.StringWriter.)]
  (check "writer" [nil "ab\u00e9cde"] [(do (.write w "ab") (.write w 233) (.write w (int \c)) (.append w \d) (.append w "e") (.write w "")) (str w)]))

;; Persistent collections
(defn drained [^Iterable c] (let [it (.iterator c)] (loop [out []] (if (.hasNext it) (recur (conj out (.next it))) out))))
(check "iterators" [[1 2] [1 2] [2 3] [[:a 1]] [1] [] [0 1 2] [1 2] [5 5]]
  [(drained [1 2]) (drained '(1 2)) (drained (map inc [1 2])) (drained {:a 1}) (drained #{1}) (drained ()) (drained (range 3)) (drained (cons 1 [2])) (drained (repeat 2 5))])
(let [it (.iterator ^Iterable (map (fn [x] (if (= x 2) (throw (IllegalStateException.)) x)) (list 1 2 3)))]
  (check "lazy" [true 1] [(.hasNext it) (.next it)]))
(let [it (.iterator ^Iterable (list 1 nil 2))]
  (check "repeated" [true true 1 nil true 2 false false] [(.hasNext it) (.hasNext it) (.next it) (.next it) (.hasNext it) (.next it) (.hasNext it) (.hasNext it)])
  (check "end" "java.util.NoSuchElementException" (failure #(.next it)))
  (check "remove" "java.lang.UnsupportedOperationException" (failure #(.remove it))))
(let [it (.iterator ^Iterable (list 1 2 3)) seen (atom [])]
  (.next it)
  (.forEachRemaining it (reify java.util.function.Consumer (accept [_ x] (swap! seen conj x))))
  (check "forEachRemaining" [[2 3] false] [@seen (.hasNext it)]))
(check "maps" [1 nil nil :d 1 true false [:a 1]]
  (let [m {:a 1 :b nil}] [(.valAt m :a) (.valAt m :b) (.valAt m :c) (.valAt m :c :d) (.get m :a) (.containsKey m :b) (.containsKey m :c) (let [e (first m)] [(.getKey e) (.getValue e)])]))
(check "vectors" [2 2 nil :x 3 3 2 "java.lang.IndexOutOfBoundsException"]
  (let [v [1 2 nil]] [(.nth v 1) (.get v 1) (.nth v 2 :x) (.nth v 3 :x) (.count v) (.size v) (.valAt v 1) (failure #(.nth v 3))]))
(check "assoc" [{:a 1 :b 2} [1 5]] [(.assoc {:a 1} :b 2) (.assoc [1 2] 1 5)])
(check "seq" [nil [1 2] nil] [(.seq []) (.seq [1 2]) (.seq {})])

;; URLEncoder and URLDecoder
(defn encode [^String s ^String enc] (java.net.URLEncoder/encode s enc))
(defn decode [^String s ^String enc] (java.net.URLDecoder/decode s enc))
(defn message [f] (try (f) (catch Throwable e (.getMessage e))))
(dotimes [_ 3]
  (check "encode" ["" "a+b" "%C3%A9%E2%82%AC%F0%9F%98%80%7E*-_." "a%E9b+c%3F" "%FE%FF%00%7E" "a%0Ab%25"]
    [(encode "" "UTF-8") (encode "a b" "UTF-8") (encode "\u00e9\u20ac\ud83d\ude00~*-_." "UTF-8") (encode "a\u00e9b c\ud83d\ude00" "ISO-8859-1") (encode "~" "UTF-16") (encode "a\nb%" "UTF-8")])
  (check "decode" ["" "a b" "ABc" "\u00e9x" "\ufffd" "\ufffd\u00e9" "\ufffd(" "\u00e9  " "\ufffd" "\u0012" "\u0001" "\u0000" "++" "\u00e9"]
    (mapv #(decode % "UTF-8") ["" "a+b" "%41%42c" "%C3%A9x" "%C3" "%C3\u00e9" "%C3%28" "\u00e9%20+" "%E2%82" "%\uff11\uff12" "%+1" "%-0" "%2B%2b" "%c3%a9"]))
  (check "bad escapes" ["URLDecoder: Incomplete trailing escape (%) pattern" "URLDecoder: Incomplete trailing escape (%) pattern" "URLDecoder: Incomplete trailing escape (%) pattern"
                        "URLDecoder: Illegal hex characters in escape (%) pattern - Error at index 0 in: \"zz\"" "URLDecoder: Illegal hex characters in escape (%) pattern - Error at index 1 in: \"1\u00e9\""
                        "URLDecoder: Illegal hex characters in escape (%) pattern - negative value"]
    (mapv (fn [s] (message #(decode s "UTF-8"))) ["%" "%41%4" "%\u00e9" "a%zz" "%1\u00e9b" "%-1"])))
(let [s (str "ab" 1)]
  (check "unchanged text" [true true] [(identical? s (encode s "UTF-8")) (identical? s (decode s "UTF-8"))])
  (check "default charset" ["%C3%A9+b" "\u00e9 b"] [(java.net.URLEncoder/encode "\u00e9 b") (java.net.URLDecoder/decode "%C3%A9+b")])
  (check "null text" [npe npe npe npe] [(failure #(encode nil "UTF-8")) (failure #(decode nil "UTF-8")) (failure #(encode s nil)) (failure #(decode s nil))])
  (check "charsets" ["java.io.UnsupportedEncodingException" "java.io.UnsupportedEncodingException" "%C3%A9" "\u00e9"]
    [(failure #(encode s "nope")) (failure #(decode s "")) (java.net.URLEncoder/encode "\u00e9" java.nio.charset.StandardCharsets/UTF_8) (java.net.URLDecoder/decode "%C3%A9" java.nio.charset.StandardCharsets/UTF_8)]))

;; StringTokenizer
(defn tokens [^java.util.StringTokenizer t] (loop [out []] (if (.hasMoreTokens t) (recur (conj out (.nextToken t))) out)))
(check "tokens" [["a" "b" "c"] ["a" "=" "b"] ["\u00e9" "x\u20ac"] ["a" "b"] [] [] ["abc"]]
  [(tokens (java.util.StringTokenizer. "a&&b&c&" "&")) (tokens (java.util.StringTokenizer. "a=b" "=" true)) (tokens (java.util.StringTokenizer. "\u00e9;x\u20ac" ";"))
   (tokens (java.util.StringTokenizer. "a\u20acb" "\u20ac")) (tokens (java.util.StringTokenizer. "" "&")) (tokens (java.util.StringTokenizer. "&&" "&")) (tokens (java.util.StringTokenizer. "abc" ""))])
(let [t (java.util.StringTokenizer. "a b,c")]
  (check "other delimiters" [2 "a" " b" 1 ",c" false "java.util.NoSuchElementException"]
    [(.countTokens t) (.nextToken t) (.nextToken t ",") (.countTokens t) (.nextToken t "x") (.hasMoreTokens t) (failure #(.nextToken t))]))

;; Numbers
(check "numbers" [5 5 5.0 -1 2.5 2 2] [(.longValue 5) (.intValue 5) (.doubleValue 5) (.intValue 4294967295) (.doubleValue 2.5) (.longValue 2.5) (.intValue 2.9)])
(check "Math" [5 5 2.5 2.0 -3.0 3.0 1.5] [(Math/abs -5) (Math/abs 5) (Math/abs -2.5) (Math/floor 2.5) (Math/floor -2.5) (Math/ceil 2.5) (Math/sqrt 2.25)])
(check "bits" [3 0 64 61 3 64] [(Long/bitCount 7) (Long/bitCount 0) (Long/bitCount -1) (Long/numberOfLeadingZeros 5) (Long/numberOfTrailingZeros 8) (Long/numberOfLeadingZeros 0)])
(check "compare" [-1 0 1] [(Long/compare 1 2) (Long/compare 2 2) (Long/compare 3 2)])
(check "constants" [9223372036854775807 -9223372036854775808 2147483647 ##Inf 65535 true]
  [Long/MAX_VALUE Long/MIN_VALUE Integer/MAX_VALUE Double/POSITIVE_INFINITY (int Character/MAX_VALUE) (Double/isNaN Double/NaN)])
(check "text" ["5" "-5" "a" "null" "true" ":k" "1.5" "abc"]
  [(String/valueOf 5) (Long/toString -5) (String/valueOf \a) (String/valueOf ^Object (identity nil)) (String/valueOf true) (String/valueOf :k) (String/valueOf 1.5) (String/valueOf (char-array "abc"))])

;; Characters: every property for ASCII and for some others
(defn flags [c] [(Character/isLetter ^char c) (Character/isDigit ^char c) (Character/isLetterOrDigit ^char c) (Character/isLowerCase ^char c) (Character/isUpperCase ^char c) (Character/isWhitespace ^char c)])
(check "properties" [[[true false true false true false] [true false true true false false] [false true true false false false] [false false false false false true] [false false false false false false] [true false true true false false] [false false false false false false] [false false false false false true]]]
  [(mapv flags [\A \z \5 \space \- \u00e9 \u00a0 \u2003])])
(check "ASCII spaces" [9 10 11 12 13 28 29 30 31 32] (filterv #(Character/isWhitespace (char %)) (range 128)))
(check "ASCII digits and letters" [10 52 26 26] [(count (filter #(Character/isDigit (char %)) (range 128))) (count (filter #(Character/isLetter (char %)) (range 128)))
  (count (filter #(Character/isUpperCase (char %)) (range 128))) (count (filter #(Character/isLowerCase (char %)) (range 128)))])
(check "digit" [7 15 -1 -1 -1 5 -1 10] [(Character/digit \7 10) (Character/digit \f 16) (Character/digit \9 8) (Character/digit \a 1) (Character/digit \a 40) (Character/digit (int 53) 10) (Character/getNumericValue \-) (Character/getNumericValue \a)])
(defn first-of-objects [xs] (aget ^objects xs 0))
(dotimes [_ 3]
  (check "array hints" [1 "s" "java.lang.ClassCastException"]
    [(first-of-objects (object-array [1])) (first-of-objects (into-array String ["s"])) (failure #(first-of-objects "x"))]))
;; An array in a hinted field, whichever function made it.
(defprotocol Held (held [x]))
(deftype Holder [^objects xs] Held (held [x] (aget xs 0)))
(dotimes [_ 3]
  (check "array fields" [1 2 nil "s" "java.lang.ClassCastException" "java.lang.ClassCastException" "[Ljava.lang.Object;"]
    [(held (Holder. (object-array [1]))) (held (Holder. (into-array Object [2]))) (held (Holder. (make-array Object 1)))
     (held (Holder. (into-array String ["s"]))) (failure #(held (Holder. (int-array 1)))) (failure #(held (Holder. "no")))
     (.getName (class (make-array Object 1)))]))
(check "getClass" ["java.lang.String" "java.lang.Long" "clojure.lang.PersistentVector"] (mapv (fn [x] (.getName (.getClass ^Object x))) ["a" 1 [1]]))
(check "code points" [true false true] [(Character/isWhitespace (int 32)) (Character/isDigit (int 65)) (Character/isLetter (int 0x1d400))])
(check "case" [\a \a \1 \A \1 \u00c9] [(Character/toLowerCase \A) (Character/toLowerCase \a) (Character/toLowerCase \1) (Character/toUpperCase \a) (Character/toUpperCase \1) (Character/toUpperCase \u00e9)])

;; Matcher
(let [m (re-matcher #"(a)(x)?" "ba-a")]
  (check "matcher" [true 1 2 "a" "a" nil true false] [(.find m) (.start m) (.end m) (.group m) (.group m 1) (.group m 2) (.find m) (.find m)])
  (check "no match" ["java.lang.IllegalStateException"] [(failure #(.group m))]))
(let [m (.matcher #"\d+" "12")] (check "matches" [true "12" "java.lang.IndexOutOfBoundsException"] [(.matches m) (.group m) (failure #(.group m 1))]))

;; Types: methods, fields and constructors at sites that see several classes
(deftype Point [x y] Object (toString [_] (str x "," y)) (equals [_ o] (and (instance? Point o) (= x (.-x ^Point o)))) (hashCode [_] 7))
(deftype Named [x ^:unsynchronized-mutable n a-b] Object (toString [_] "named"))
(defrecord Rec [x size])
(deftype Coll [items]
  clojure.lang.Counted (count [_] (count items))
  clojure.lang.ILookup (valAt [_ k] [:at k]) (valAt [_ k d] [:or k d])
  clojure.lang.Indexed (nth [_ i] [:nth i]) (nth [_ i d] [:nth i d])
  Iterable (iterator [_] (.iterator ^Iterable items)))
(defprotocol Area (area [_]))
(deftype Square [n] Area (area [_] (* n n)))
(defn x-of [p] (.-x p))
(defn x-or-call [p] (.x p))
(dotimes [_ 3]
  (check "fields" [1 :b 3 1 :b 3] [(x-of (Point. 1 2)) (x-of (Named. :b 0 0)) (x-of (Rec. 3 4)) (x-or-call (Point. 1 2)) (x-or-call (Named. :b 0 0)) (x-or-call (Rec. 3 4))])
  (check "dashes" 5 (.-a-b (Named. 1 2 5)))
  (check "names of methods" [4 2] [(.-size (Rec. 3 4)) (.size (Rec. 3 4))])
  (check "strings" ["1,2" "named" "s" "5" "[1]" ":k"] (mapv (fn [o] (.toString o)) [(Point. 1 2) (Named. 1 2 3) "s" 5 [1] :k]))
  (check "equals" [true false true false true] (mapv (fn [[a b]] (.equals a b)) [[(Point. 1 2) (Point. 1 3)] [(Point. 1 2) (Point. 2 2)] ["a" "a"] ["a" :a] [[1] [1]]]))
  (check "hashCode" [7 97 1] (mapv (fn [o] (.hashCode o)) [(Point. 1 2) "a" 1]))
  (check "own collection" [2 [:at 1] [:or 1 2] [:nth 1] [:nth 1 2] [4 5]]
    (let [c (Coll. [4 5])] [(.count c) (.valAt c 1) (.valAt c 1 2) (.nth c 1) (.nth c 1 2) (drained c)]))
  (check "several receivers" [1 [:at :a] nil] (mapv (fn [m] (.valAt m :a)) [{:a 1} (Coll. []) {}]))
  (check "protocol method" 9 (.area (Square. 3)))
  (check "missing field" iae (failure #(.-nope (Point. 1 2)))))
(check "constructor arity" :refused (try (clojure.lang.Reflector/invokeConstructor Point (object-array [1])) (catch IllegalArgumentException e :refused)))
(check "record" {:x 1 :size 2 :z 3} (into {} (Rec. 1 2 {:m 1} {:z 3})))
(check "record metadata" {:m 1} (meta (Rec. 1 2 {:m 1} nil)))
(deftype Wide [a b c d ^double e]) (deftype Empty [])
(check "wide" [1 2 3 4 5.0] (let [w (Wide. 1 2 3 4 5)] [(.-a w) (.-b w) (.-c w) (.-d w) (.-e w)]))
(check "empty" true (instance? Empty (Empty.)))
(defn consumer [k] (reify java.util.function.Function (apply [_ x] [k x]) Object (toString [_] (str "f" k))))
(let [other (reify java.util.function.Function (apply [_ x] x))]
  (check "reify" [[1 5] [2 5] 5 "f1"] [(.apply (consumer 1) 5) (.apply (consumer 2) 5) (.apply other 5) (.toString (consumer 1))])
  (check "reify at one site" [[1 0] [2 0] 0 [3 0]] (mapv (fn [f] (.apply f 0)) [(consumer 1) (consumer 2) other (consumer 3)])))
;; A class that is defined again: old instances keep theirs
(deftype Again [v] Object (toString [_] "old"))
(defn make-again [] (Again. 1))
(def old (make-again))
(defn text-of [o] (.toString o))
(check "before" ["old" 1] [(text-of old) (.-v old)])
(check "entry" [1 2 true] (let [e (clojure.lang.MapEntry. 1 2)] [(key e) (val e) (instance? java.util.Map$Entry e)]))
;; Java collections
(let [al (java.util.ArrayList. [1 2 3]) hm (java.util.HashMap. {:a 1})]
  (check "java" [2 3 1 true false "java.lang.IndexOutOfBoundsException" 2 2]
    [(.get al 1) (.size al) (.get hm :a) (.containsKey hm :a) (.isEmpty hm) (failure #(.get al 3)) (.indexOf al 3) (.remove al (int 1))])
  (check "java later" ["[1, 3]" "{:a=1}" [1 3]] [(.toString al) (.toString hm) (drained al)]))
(check "null receiver" [npe npe npe npe] [(failure #(.length ^String (identity nil))) (failure #(.iterator ^Iterable (identity nil))) (failure #(.foo (identity nil))) (failure #(.replace ^String (identity nil) "a" "b"))])
(println "Interop OK")
(shutdown-agents)
