;; clojure.data.json, which reads and writes most values natively. All of
;; this is what the library does on the JVM.
(require '[clojure.data.json :as json] '[clojure.string :as str])
(defn check [what expected actual]
  (when-not (= expected actual) (throw (ex-info (str what) {:expected expected :actual actual}))))
(defn thrown [f] (try (f) :none (catch Throwable e [(.getName (class e)) (.getMessage e)])))
(doseq [[text value] {"1" 1, "-0" 0, "9223372036854775807" Long/MAX_VALUE, "9223372036854775808" 9223372036854775808N
                      "1.5" 1.5, "-2.5e-3" -0.0025, "1E400" ##Inf, "0.1" 0.1, "123456789.123456789" 123456789.123456789
                      "0.30000000000000004" 0.30000000000000004, "1e22" 1e22, "1e23" 1e23, "4.9e-324" 4.9e-324
                      " [ ] " [], "{}" {}, "null" nil, "true" true, "false " false
                      "\"a\\u00e9\\ud83d\\ude00\\n\\/\\\"\\\\\"" "aé😀\n/\"\\", "\"\\u+041\"" "A", "\"éü and more than eight bytes\"" "éü and more than eight bytes"
                      "[1,[2,[3,{\"a\":[]}]]]" [1 [2 [3 {"a" []}]]], "{\"a\":1,\"b\":2,\"a\":3}" {"a" 3 "b" 2}}]
  (check text value (json/read-str text)))
(check "negative zero" ##-Inf (/ 1.0 (json/read-str "-0.0")))
(check "keywords" {:a 1 :b/c {:d nil}} (json/read-str "{\"a\":1,\"b/c\":{\"d\":null}}" :key-fn keyword))
(check "key function" {"a!" 1} (json/read-str "{\"a\":1}" :key-fn #(str % "!")))
(check "value function" {"a" 2} (json/read-str "{\"a\":1}" :value-fn (fn [_ v] (inc v))))
(check "order" (map str (range 8)) (keys (json/read-str (str "{" (str/join "," (map #(str "\"" % "\":" %) (range 8))) "}"))))
(doseq [n [9 31 32 33 1024 1025 40000]]
  (check n (vec (range n)) (json/read-str (json/write-str (range n))))
  (let [m (zipmap (map str (range n)) (range))] (check [:map n] m (json/read-str (json/write-str m)))))
(check "end" :eof (json/read-str " " :eof-error? false :eof-value :eof))
(let [depth 1000 x (json/read-str (str (apply str (repeat depth "[")) (apply str (repeat depth "]"))))]
  (check "depth" depth (loop [x x n 0] (if x (recur (first x) (inc n)) n))))
(doseq [[text name message]
        [["" "java.io.EOFException" "JSON error (end-of-file)"] ["[1" "java.io.EOFException" "JSON error (EOF in array)"]
         ["{\"a\":1" "java.io.EOFException" "JSON error (EOF in object)"] ["\"ab" "java.io.EOFException" "JSON error (end-of-file inside string)"]
         ["\"\\" "java.io.EOFException" "JSON error (end-of-file inside escaped char)"]
         ["\"\\u12" "java.io.EOFException" "JSON error (end-of-file inside Unicode character escape)"]
         ["[1 2]" "java.lang.Exception" "JSON error (invalid array)"] ["{\"a\" 1}" "java.lang.Exception" "JSON error (missing `:` in object)"]
         ["{\"a\":1,}" "java.lang.Exception" "JSON error empty entry in object is not allowed"]
         ["{a:1}" "java.lang.Exception" "JSON error (non-string key in object), found `a`, expected `\"`"]
         ["01" "java.lang.Exception" "JSON error (invalid number literal)"] ["1.x" "java.lang.Exception" "JSON error (invalid number literal)"]
         ["1ex" "java.lang.IllegalArgumentException" "No matching clause: 120"] ["\"\\x\"" "java.lang.IllegalArgumentException" "No matching clause: 120"]
         ["\"\\uzzzz\"" "java.lang.NumberFormatException" "For input string: \"zzzz\" under radix 16"]
         ["\"\\u-041\"" "java.lang.IllegalArgumentException" "Value out of range for char: -65"]
         ["nul" "java.lang.Exception" "JSON error (expected null)"] ["x" "java.lang.Exception" "JSON error (unexpected character): x"]]]
  (check text [name message] (thrown #(json/read-str text))))
(defrecord Row [a b])
(doseq [[value text]
        [[nil "null"] ["a/b\"\\\n\u0001é\u2028😀" "\"a\\/b\\\"\\\\\\n\\u0001\\u00e9\\u2028\\ud83d\\ude00\""] [:a/b "\"b\""] ['c "\"c\""]
         [Long/MIN_VALUE "-9223372036854775808"] [1000000000000000000000N "1000000000000000000000"] [1.5 "1.5"] [1e30 "1.0E30"] [1/4 "0.25"]
         [1.25M "1.25"] [[] "[]"] [() "[]"] [{} "{}"] [#{} "[]"] [(map inc [1 2]) "[2,3]"] [(list 1 [2]) "[1,[2]]"] [(seq {:a 1}) "[[\"a\",1]]"]
         [(sorted-map :b 1 :a 2) "{\"a\":2,\"b\":1}"] [(sorted-set 3 1 2) "[1,2,3]"] [(array-map :a 1 "b" [true false] 3 nil) "{\"a\":1,\"b\":[true,false],\"3\":null}"]
         [(->Row 1 {:c [2]}) "{\"a\":1,\"b\":{\"c\":[2]}}"] [[(->Row 1 2)] "[{\"a\":1,\"b\":2}]"] [(subvec [1 2 3] 1) "[2,3]"]
         [(conj clojure.lang.PersistentQueue/EMPTY 1) "[1]"] [(int-array [1 2]) "[1,2]"]]]
  (check text text (json/write-str value)))
(check "options" "{\"é/\":1}" (json/write-str {"é/" 1} :escape-unicode false :escape-slash false))
(check "separators" ["\"\u2028é\"" "\"\\u2028é\"" "\"\u2028\\u00e9\""]
       [(json/write-str "\u2028é" :escape-unicode false :escape-js-separators false) (json/write-str "\u2028é" :escape-unicode false)
        (json/write-str "\u2028é" :escape-js-separators false)])
(check "key function" "{\"a-b\":1}" (json/write-str {:a/b 1} :key-fn #(str (namespace %) "-" (name %))))
(check "indent" "{\n  \"a\": [\n    1\n  ]\n}" (json/write-str {:a [1]} :indent true))
(check "infinite" ["java.lang.Exception" "JSON error: cannot write Double Infinity"] (update (thrown #(json/write-str [##Inf])) 1 str/replace #"infinite Double" "Double Infinity"))
(check "nil key" "java.lang.Exception" (first (thrown #(json/write-str {nil 1}))))
(check "unknown" "java.lang.Exception" (first (thrown #(json/write-str [(Object.)]))))
(check "lazy failure" ["java.lang.IllegalStateException" "late"] (thrown #(json/write-str {:a (map (fn [_] (throw (IllegalStateException. "late"))) [1])})))
;; A program can write any type in its own way, at any time
(defn kinds [] (json/write-str [:a 1 "s" {:b (map inc [1])} (sorted-map :c 1)]))
(check "before" "[\"a\",1,\"s\",{\"b\":[2]},{\"c\":1}]" (kinds))
(extend clojure.lang.PersistentTreeMap json/JSONWriter {:-write (fn [_ ^Appendable out _] (.append out "tree"))})
(check "sorted" "[\"a\",1,\"s\",{\"b\":[2]},tree]" (kinds))
(extend clojure.lang.LazySeq json/JSONWriter {:-write (fn [_ ^Appendable out _] (.append out "lazy"))})
(check "lazy" "[\"a\",1,\"s\",{\"b\":lazy},tree]" (kinds))
(extend clojure.lang.Keyword json/JSONWriter {:-write (fn [x ^Appendable out _] (.append out (str x)))})
(check "keyword" "[:a,1,\"s\",{\"b\":lazy},tree]" (kinds))
(println "JSON OK")
