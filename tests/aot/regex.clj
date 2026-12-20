(require '[clojure.string :as str])

(assert (= ["a" "b" "c"] (str/split-lines "a\nb\r\nc\n")))
(assert (= ["aa" "bb" ""] (str/split "aa{}bb{}" #"\{\}" -1)))
(assert (= "XXa" (str/replace "aaaaa" #"aa" "X")))
(assert (= "XXaaa" (str/replace-first "aaaaa" "aa" "XX")))
(assert (= "π🍃Xπ🍃X" (str/replace "π🍃abπ🍃ab" #"ab" "X")))
(assert (= "🦀🦀" (str/replace "πaπa" "πa" "🦀")))
(assert (= "aaa" (str/replace "ababa" "ba" "a")))
(assert (= "$0$0" (str/replace "xyxy" "xy" "$0")))
(assert (= "<xy><xy>" (str/replace "xyxy" #"xy" "<$0>")))
(assert (= "x$x$" (str/replace "xyxy" #"y" "\\$")))
(assert (= "a[b]c" (str/replace "abc" #"b" (fn [s] (str "[" s "]")))))
(assert (= "-a-b-" (str/replace "ab" #"" "-")))
(assert (= "1-22-333" (str/replace "<1>-<22>-<333>" #"<([0-9]+)>" "$1")))
(assert (= 2 (str/index-of "ππabc" "abc")))
(assert (= "zz" (re-find #"zz" "a\u0000zz")))

;; Exercise captures over successive searches. Transparent bounds on
;; the full input use the Unicode engine with the same visible text.
(defn matches [re s transparent]
  (let [m (.useTransparentBounds (re-matcher re s) transparent)]
    (loop [found []]
      (if (.find m)
        (recur (conj found [(.start m) (.end m) (re-groups m)]))
        found))))
(doseq [re [#"x" #"xx" #"x+" #"." #".+" #"x+?" #"[\r\n]+" #"\r?\n"
            #"\d+" #"[^y]+" #"x(y)?x" #"xy|yx" #"(\n|.)" #"(x?)(y*)"
            #"(?:xy)?x" #"x(x+)?y" #"x.*?y" #"x+xy" #"^x" #"(x)|(y)" #""]
        s ["" "x" "xyxy" "xxxyxxy" "0x 123 y45" "\rx\n2\r\n" "a🍃b"]]
  (assert (= (matches re s false) (matches re s true))))
(let [m (re-matcher #"abc" "abc abc")]
  (.region m 1 6)
  (assert (not (.find m)))
  (.region m 4 7)
  (assert (.matches m))
  (.reset m "abc123 xy4")
  (assert (.lookingAt m))
  (assert (not (.matches m)))
  (.reset m)
  (.usePattern m #"([a-z]+)(\d+)")
  (assert (= ["abc123" "abc" "123"] (re-find m)))
  (System/gc)
  (assert (= ["xy4" "xy" "4"] (re-find m)))
  (assert (nil? (re-find m))))
;; A word at the edge of an opaque region is a complete word. Keep
;; capture offsets relative to the original UTF-16 text across resets.
(let [m (re-matcher #"\b(a)(z)?\b" "πaab")]
  (System/gc)
  (.region m 2 3)
  (assert (= ["a" "a" nil] (re-find m)))
  (assert (= [2 3 -1 -1] [(.start m 1) (.end m 1) (.start m 2) (.end m 2)]))
  (.useTransparentBounds m true)
  (.region m 2 3)
  (assert (nil? (re-find m)))
  (.useTransparentBounds m false)
  (assert (.matches m))
  (.reset m "a a")
  (assert (= ["a" "a" nil] (re-find m)))
  (System/gc)
  (assert (= ["a" "a" nil] (re-find m))))
(let [m (re-matcher #"\b" "aab")]
  (.region m 1 1)
  (assert (not (.find m)))
  (.region m 1 2)
  (assert (and (.find m) (= 1 (.start m))))
  (assert (and (.find m) (= 2 (.start m))))
  (assert (not (.find m))))
;; Reaching the last character and probing past the end are different
;; observations. Priority decides whether a later alternative is probed.
(doseq [[re text matched hit]
        [[#"a" "a" true false] [#"a?" "a" true false]
         [#"a+" "a" true true] [#"a+" "ab" false false]
         [#"ab" "a" false true] [#"ab" "z" false false]
         [#"ab|a" "a" true true] [#"a|ab" "a" true false]
         [#"a\z|a" "a" true true] [#"a|a\z" "a" true false]]]
  (let [m (re-matcher re text)]
    (assert (= matched (.matches m)))
    (assert (= hit (.hitEnd m)))
    (assert (not (.requireEnd m)))))
(let [m (re-matcher #"x$" "xx")]
  (assert (.find m))
  (assert (.requireEnd m))
  (.usePattern m #"x")
  (.reset m)
  (assert (.find m))
  (assert (not (or (.hitEnd m) (.requireEnd m))))
  (assert (.find m))
  (assert (not (.hitEnd m)))
  (assert (not (.find m)))
  (assert (.hitEnd m)))
;; The syntax is Java's. ICU reads these differently, or not at all.
(doseq [[re text found]
        [["[[:alpha:]&&[^a]]+" "ab:lp" [":lp"]] ["[a-d&&[^bc]]+" "abcd" ["a" "d"]] ["[^a&&b]" "abc" ["a" "b" "c"]]
         ["[^]a]+" "b]a" ["b"]] ["[-a]+" "a-b" ["a-"]] ["[a-]+" "a-b" ["a-"]] ["[&]+" "a&&b" ["&&"]]
         ["[a#b ]+" "a# b" ["a# b"]] ["a{,2}" nil "Illegal repetition"] ["}" "a}" ["}"]] ["]" "a]" ["]"]]
         ["\\h+" "a \t" [" \t"]] ["\\Qa.b\\E+" "a.bb a.b" ["a.bb" "a.b"]] ["\\x{1F343}" "a🍃" ["🍃"]] ["\\0101" "AB" ["A"]]
         ["\\p{Alpha}+" "ab1é" ["ab"]] ["\\p{javaUpperCase}" "aB" ["B"]] ["\\p{IsLatin}+" "aé1" ["aé"]] ["\\p{L}+" "aé1" ["aé"]]
         ["(?i)[a-c]+" "aBCd" ["aBC"]] ["(?x) a  b # c" "ab" ["ab"]] ["(?x) a + # more\n b {2}" "xaabb" ["aabb"]] ["a (?x) b \\ c" "a b cab c" ["a b c"]]
         ["(?x)( ?: a | b ) c(?-x) d" "bc d" ["bc d"]] ["(?x)[a#] b" nil "Unclosed character class"] ["(?x)a#b\rc" "ac" ["ac"]] ["(?ix) A * ? b" "aab" ["aab"]] ["(?i:a)b" "Ab AB" ["Ab"]]
         ["\\b++a" "a ba" ["a"]] ["(?=a)*a" "a" ["a"]] ["(a?)*+b" "aab" [["aab" ""]]] ["(?<=x(a)??)b" "xb xab" [["b" nil] ["b" "a"]]]
         ["\\R[^c]" "\r\n" ["\r\n"]] ["\\R{2}" "\r\n" nil]
         ["*a" nil "Dangling meta character '*'"] ["a(" nil "Unclosed group"] ["a)" nil "Unmatched closing ')'"]
         ["[a" nil "Unclosed character class"] ["[b-a]" nil "Illegal character range"] ["\\p{Nope}" nil "Unknown character property name {Nope}"]
         ["(?<=a+b)c" nil nil] ["(?<n>a)(?<n>b)" nil "Named capturing group <n> is already defined"] ["\\y" nil "Illegal/unsupported escape sequence"]]]
  (cond
    text (assert (= found (re-seq (re-pattern re) text)) re)
    found (let [e (try (re-pattern re) (catch java.util.regex.PatternSyntaxException e e))]
            (assert (= found (.getDescription e)) re)
            (assert (= re (.getPattern e))))))
(let [e (try (re-pattern "ab[c") (catch java.util.regex.PatternSyntaxException e e))]
  (assert (= 3 (.getIndex e)))
  (assert (= "Unclosed character class near index 3\nab[c\n   ^" (.getMessage e))))

;; What has been compiled is shared, but the patterns are not the same.
(let [a (re-pattern "shared-(\\d+)") b (re-pattern "shared-(\\d+)")]
  (assert (not (identical? a b)))
  (assert (not= a b))
  (assert (= (re-find a "shared-12") (re-find b "shared-12")))
  (assert (nil? (re-find (java.util.regex.Pattern/compile "SHARED-1") "shared-1")))
  (assert (= "shared-1" (re-find (java.util.regex.Pattern/compile "SHARED-1" java.util.regex.Pattern/CASE_INSENSITIVE) "shared-1"))))
;; More patterns than there is room for, compiled by many threads at once.
(let [work (fn [k]
             (dotimes [i 1500]
               (let [n (mod (* (+ i k) 7) 900)
                     m (re-matches (re-pattern (str "k" n "-(a+)(b|c)?$")) (str "k" n "-aab"))]
                 (when (not= m [(str "k" n "-aab") "aa" "b"]) (throw (ex-info "wrong match" {:n n :m m})))))
             :done)]
  (assert (= (repeat 8 :done) (map deref (mapv #(future (work %)) (range 8))))))
;; No pattern takes exponential time here, whatever the JVM does.
(let [as (apply str (repeat 2000 \a))]
  (assert (nil? (re-matches #"(a+)+b" as)))
  (assert (nil? (re-find #"(a|aa)+$" (str as "b"))))
  (assert (nil? (re-find #"(?:a*)*b(?=c)" as)))
  (assert (= as (first (re-matches #"(a|aa)+" as)))))
;; Searches that are repeated over a long text with wide characters.
(let [s (apply str (repeat 3000 "πa🍃b "))]
  (assert (= 3000 (count (re-seq #"🍃(b)" s))))
  (assert (= ["🍃b" "b"] (last (re-seq #"🍃(b)" s))))
  (let [m (re-matcher #"(🍃)(b)" s)]
    (dotimes [i 3000]
      (assert (.find m))
      (assert (= [(+ 2 (* i 6)) (+ 4 (* i 6)) (+ 5 (* i 6))] [(.start m) (.start m 2) (.end m)]))
      (assert (= ["🍃b" "🍃" "b"] (re-groups m))))
    (assert (not (.find m)))))
;; Captures of repeated groups, lazy and possessive loops, lookaround,
;; atomic groups, flags and line ends.
(doseq [[re text found]
        [[#"(a|(b))+" "ab" [["ab" "b" "b"]]] [#"(a|(b))+" "ba" [["ba" "a" "b"]]] [#"(a*)+" "aa" [["aa" ""] ["" ""]]]
         [#"(?:(a)|b)*" "ab" [["ab" "a"] ["" nil]]] [#"(a*?)*" "aa" [["" ""] ["" ""] ["" ""]]]
         [#"a*+a" "aaa" nil] [#"(?>a|ab)c" "abc" nil] [#"(?:a|ab)c" "abc" ["abc"]] [#"a{2,3}?" "aaaaa" ["aa" "aa"]]
         [#"(?<!\d)\d{2}(?!\d)" "123 45 6" ["45"]] [#"(?<=^|,)[^,]*" "a,,b" ["a" "" "b"]] [#"(?<=(a|bc))x" "axbcx" [["x" "a"] ["x" "bc"]]]
         [#"(?m)^.*$" "a\nb\r\nc" ["a" "b" "c"]] [#"a$" "a\n" ["a"]] [#"a\z" "a\n" nil] [#"(?m)$" "a\n" ["" ""]]
         [#"(?s)a.b" "a\nb" ["a\nb"]] [#"a.b" "a\nb" nil] [#"(?i)straße" "STRAßE" ["STRAßE"]] [#"(?i)é" "É" nil] [#"(?iu)é" "É" ["É"]]
         [#"(?iu)k" "\u212a" ["\u212a"]] [#"\bé\b" "é" nil] [#"\w+" "aé" ["a"]] [#"[^\w\s]" "a é" ["é"]] [#"." "a🍃" ["a" "🍃"]]
         [#"(?<year>\d+)-(?<month>\d+)" "2024-05" [["2024-05" "2024" "05"]]]
         [#"(.)\1" "abba" [["bb" "b"]]]]]
  (assert (= found (re-seq re text)) (str re)))
(assert (= "05/2024" (str/replace "2024-05" #"(?<year>\d+)-(?<month>\d+)" "${month}/${year}")))
;; A text of the program's own type.
(let [text (reify CharSequence (length [_] 3) (charAt [_ i] (get "xab" i)) (subSequence [_ a b] (subs "xab" a b)) (toString [_] "xab"))]
  (assert (= "ab" (re-find #"a(?x) b # end" text)))
  (assert (= "xab" (str text)))
  (assert (= "ab" (str (.append (StringBuilder.) "\u00e9ab" 1 3)))))
;; Patterns that begin with a text, and matches that are all of the text
(doseq [[found text] [["SKU-12" "SKU-12"] ["SKU-12" "xSKU-12"] ["SKU-3" "SKU-SKU-3é"] [nil "SKU"] [nil "SK"] [nil ""] [nil "SKU-x"] ["SKU-1" "éSKU-1"]]]
  (assert (= found (re-find #"SKU-\d+" text))))
(assert (= ["é1é" "1"] (re-find #"é(\d)é" "é1é") (re-matches #"é(\d)é" "é1é")))
(let [t (apply str ["é" 1])] (assert (= [2 t "é1x"] [(count (re-find #"é\d" t)) (re-matches #".*" t) (str (re-find #"é\d" t) "x")])))
;; Matches that fail in the text that the pattern begins with, or at the end.
(let [end (fn [re s] (let [m (re-matcher re s)] [(.matches m) (.hitEnd m) (.lookingAt m)]))]
  (assert (= [[false false false] [false true false] [true false true] [false false true] [false true false] [false false false] [false true false] [false false true]]
             [(end #"/users/([^/]+)" "/usets/1") (end #"/users/([^/]+)" "/use") (end #"/users/(\d)" "/users/1") (end #"/users/" "/users/1")
              (end #"/users/" "") (end #"longer than eight" "longer tham eight") (end #"longer than eight" "longer than e") (end #"a|ab\b" "ab ")])))
(let [m (re-matcher #"(b+)(c)?" "abbcxb")]
  (assert (= [false 2 true "bbc" "bb" "c" true "b" nil false] [(.matches m) (.groupCount m) (.find m) (.group m) (.group m 1) (.group m 2) (.find m) (.group m 1) (.group m 2) (.find m)]))
  (assert (= [true 1] [(.find (.reset m "xb")) (.start m)]))
  (assert (= "x" (try (.group m 3) (catch IndexOutOfBoundsException _ "x")))))
(assert (= ["none" "<b>ound" "é <b>"] (map #(str/replace % #"b" (fn [x] (str "<" x ">"))) ["none" "bound" "é b"])))
(println "Regex OK")
