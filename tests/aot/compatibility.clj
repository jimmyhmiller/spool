;; Libraries for another runtime, which come with an implementation that
;; needs no Java library: cheshire, jsonista and bencode.
(require '[cheshire.core :as c] '[jsonista.core :as j] '[bencode.core :as b])
(import '[java.io ByteArrayInputStream ByteArrayOutputStream PushbackInputStream StringReader StringWriter])
(defn check [what expected actual]
  (when-not (= expected actual) (throw (ex-info (str what) {:expected expected :actual actual}))))
(def big (zipmap (map #(str "k" %) (range 100)) (range)))
(check "parse" [{"a" [1 2.5 nil]} {:a/b true} nil] [(c/parse-string "{\"a\":[1,2.5,null]}") (c/parse-string "{\"a/b\":true}" true) (c/parse-string "")])
(check "key function" {"a!" 1} (c/parse-string "{\"a\":1}" #(str % "!")))
(check "generate" "{\"a/b\":[1,\"x\",0.25,null,\"c/d\"],\"e\":\"/é\"}" (c/generate-string (array-map :a/b [1 \x 1/4 nil 'c/d] "e" "/é")))
(check "not a number" "[\"NaN\",\"Infinity\"]" (c/generate-string [##NaN ##Inf]))
(check "escapes" "\"\\u00E9\\uD83D\\uDE00\"" (c/generate-string "é😀" {:escape-non-ascii true}))
(check "pretty" "{\n  \"a\" : [ 1, {\n    \"b\" : 2\n  } ]\n}" (c/generate-string {:a [1 {:b 2}]} {:pretty true}))
(check "large" big (c/parse-string (c/generate-string big)))
(check "streams" [[1 {"a" 2}] "[1]"] [(vec (c/parsed-seq (StringReader. "1 {\"a\":2}"))) (str (c/generate-stream [1] (StringWriter.)))])
(check "read" [{"a" 1} {:a 1}] [(j/read-value "{\"a\":1}") (j/read-value "{\"a\":1}" j/keyword-keys-object-mapper)])
(check "hash order" (keys (hash-map "b" 1 "a" 2 "c" 3)) (keys (j/read-value "{\"a\":2,\"b\":1,\"c\":3}")))
(check "write" "{\"a/b\":[1,null,true]}" (j/write-value-as-string {:a/b [1 nil true]}))
(let [out (proxy [StringWriter] [] (close []))] (j/write-value out {:a 1}) (check "write to" "{\"a\":1}" (str out)))
(let [value {"a" [1 "xy" {}] "b" -5} out (ByteArrayOutputStream.)]
  (b/write-bencode out value)
  (check "bencode" "d1:ali1e2:xydee1:bi-5ee" (.toString out "UTF-8"))
  (check "bdecode" ["a" "b"] (keys (b/read-bencode (PushbackInputStream. (ByteArrayInputStream. (.toByteArray out)))))))
(println "Compatibility OK")
