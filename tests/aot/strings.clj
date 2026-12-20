;; Texts of values, percent escapes, addresses and searches from the end.
(assert (= "" (str) (str nil) (str nil nil)))
(assert (= "1:a/bc/dxé€🍃ztruefalse-1" (str 1 :a/b 'c/d \x \é \€ "🍃" "z" true false nil -1)))
(assert (= "-92233720368547758089223372036854775807" (str Long/MIN_VALUE Long/MAX_VALUE)))
(assert (= ["-9223372036854775808" "0" "-10" "100"] (map str [Long/MIN_VALUE 0 -10 100])))
(assert (= "1.5[1 \"a\" \\b nil]{:a 1}" (str 1.5 [1 "a" \b nil] {:a 1})))
(assert (= 3 (count (str "a" \€ 1))))
(assert (= (repeat 1000 \é) (seq (apply str (repeat 1000 \é)))))
(assert (= [\a \é \b] (map identity "aéb")))
(assert (= [true false true true false] [(apply == [1 1]) (apply == [1 2]) (apply == [1 1.0]) (apply <= [2 2]) (apply > [2 2])]))
(assert (= [3 2 -5 -1] [(apply max [3 2]) (apply min [3 2]) (apply min [-1 -5]) (apply max [-1 -5])]))
(import '[java.net URI URL URLDecoder URLEncoder URISyntaxException])
(assert (= (URI. "HTTP://User@Example.COM:80/a%2fb?q%aa#f") (URI. "http://User@example.com:80/a%2Fb?q%AA#f")))
(assert (= -699652839 (hash (URI. "http://User@example.com:80/a%2Fb?q%AA#f"))))
(assert (= 1751463991 (hash (URI. "mailto:a@b%2f.com"))))
(doseq [[s message] [["http://a b" "Illegal character in authority at index 8: http://a b"] ["a^b" "Illegal character in path at index 1: a^b"]
                     ["1a:b" "Illegal character in scheme name at index 0: 1a:b"] ["http://h/%2" "Malformed escape pair at index 9: http://h/%2"]
                     ["//h/p?q#r|" "Illegal character in fragment at index 9: //h/p?q#r|"]]]
  (assert (= message (try (URI. s) (catch URISyntaxException e (.getMessage e))))))
(assert (= "a bA€z\ufffdA\ufffd" (URLDecoder/decode "a+b%41%e2%82%acz%E2%82%41%ff" "UTF-8")))
(assert (= "éAx" (URLDecoder/decode "%e9%41x" "ISO-8859-1")))
(assert (= "a+b%26%C3%A9%E2%82%AC*%7E%0A" (URLEncoder/encode "a b&é€*~\n" "UTF-8")))
(assert (= "a+b%26%E9" (URLEncoder/encode "a b&é" "ISO-8859-1")))
(doseq [s ["%4" "%zz" "a%" "%41%4"]]
  (assert (= :bad (try (URLDecoder/decode s "UTF-8") (catch IllegalArgumentException e :bad)))))
(assert (= [["testis" "test"]] (re-seq #"(?i)(ax|test)is$" "axistestis\n")))
(assert (= [["€" "€"] "€" "cd" "b" nil] [(re-find #"(€|b)$" "xx€") (re-find #"[^a]$" "a€") (re-find #"\b\w{2}\z" "ab cd")
                                        (re-find #".$" "ab\u2028") (re-find #"b$" "ab\n\n")]))
(assert (= ["" ""] (re-seq #"$" "ab\r\n")))
;; Functions that go through characters and items without a sequence.
(require '[clojure.string :as str])
(assert (= [[2 3] [2] [] [2 3 9] [3 4]]
           [(subvec [1 2 3] 1) (subvec [1 2 3] 1 2) (subvec [1 2 3] 3) (conj (subvec [1 2 3 4] 1 3) 9) (subvec (subvec [1 2 3 4] 1) 1)]))
(assert (nil? (meta (subvec (with-meta [1 2] {:a 1}) 0))))
(doseq [[a b] [[2 1] [0 4] [-1 2]]]
  (assert (= :bounds (try (subvec [1 2 3] a b) (catch IndexOutOfBoundsException e :bounds)))))
(assert (= [\é nil true nil nil 3 5] [(some #{\b \é} "aéb") (some #{\z} "aéb") (some even? [1 3 4]) (some even? [1 3])
                                      (some even? nil) (some #{3} '(1 2 3)) (some identity [nil false 5])]))
(assert (= [:b [:a 1] "x" nil nil 0] [(some (fn [[k v]] (when (= v 2) k)) {:a 1 :b 2}) (some #{[:a 1]} {:a 1}) (some #(when (string? %) %) (list 1 "x" 2))
                                      (some nil? '()) (some identity "") (some #(when (zero? (key %)) (key %)) (zipmap (range 40) (range 40)))]))
(assert (= :div (try (some #(/ 1 %) [0 1]) (catch ArithmeticException e :div))))
(assert (= [nil 2 nil nil \b 1 2 [:b 2] 1] [(second [1]) (second [1 2]) (second []) (second nil) (second "ab") (second (first {:a 1})) (second '(1 2))
                                           (second {:a 1 :b 2}) (second (range 5))]))
(assert (= [[:a false] [1 false 2] [] [1 2] [1 3 5] [3 1]]
           [(keep {1 :a 2 false} [1 2 3]) (keep identity (list 1 nil false 2)) (keep identity nil) (into [] (keep identity) [1 nil 2])
            (take 3 (keep #(when (odd? %) %) (iterate inc 1))) (keep identity (rseq [1 nil 3]))]))
(assert (= (filter odd? (range 70)) (keep #(when (odd? %) %) (range 70))))
(assert (chunked-seq? (seq (keep identity (range 40)))))
(assert (= :div (try (dorun (keep #(/ 1 %) (list 1 0))) (catch ArithmeticException e :div))))
(assert (= ["1:ab\\c2.5x" "1, :a/b, , true" "1-[2]-é" "1,2,3,4,5" "" "12" "a1b" "[:a 1]" "R,1" ","]
           [(str/join [1 :a 'b "\\" \c nil 2.5 "x"]) (str/join ", " [1 :a/b nil true]) (str/join "-" '(1 [2] "é")) (str/join \, (map inc (range 5)))
            (str/join "," []) (str/join nil [1 2]) (str/join 1 ["a" "b"]) (str/join "," {:a 1}) (str/join "," [(reify Object (toString [_] "R")) 1])
            (str/join "," [nil nil])]))
(assert (= "x" (try (str/join "," [1 (reify Object (toString [_] (throw (ex-info "x" {}))))]) (catch Exception e (ex-message e)))))
(assert (= [\a \é \b] (mapv identity "aéb") (reduce conj [] "aéb")))
(assert (= (take 80 (cycle [97 98])) (mapv int (apply str (repeat 40 "ab")))))
(assert (= [false true false false true true false false]
           (mapv (fn [[a b]] (= a b)) [[:a :b] [:a/b :a/b] [:a 'a] [\a 97] [1 1N] ["ab" (str "a" "b")] [1 1.0] [nil :a]])))
(assert (= (URI. "http:///x") (URI. "http:/x")))
(assert (= (URI. "HTTP://Host/%2f") (URI. "http://host/%2F")))
(assert (not= (URI. "http://host/a") (URI. "http://host/A")))
(assert (= (URI. "http://host:/a") (URI. "http://host/a")))
(assert (= ["bidi.bidi" "/about" "bidi.bidi"] (let [u (URL. "http://bidi.bidi/about")] [(.getHost u) (.getPath u) (.getAuthority u)])))
(doseq [[s e] [["a+b%20c" "a b c"] ["%C3%A9t%C3%A9+x" "\u00e9t\u00e9 x"] ["\u00e9%20" "\u00e9 "] ["%C3" "\ufffd"] ["%00" "\u0000"]]]
  (assert (= [(count e) e] ((juxt count identity) (java.net.URLDecoder/decode s "UTF-8")))))
(doseq [s ["%zz" "%2" "%" "%-1a"]]
  (assert (= :illegal (try (java.net.URLDecoder/decode s "UTF-8") (catch IllegalArgumentException _ :illegal)))))
;; Both hashes of a text, in either order and again.
(let [texts (concat ["" "a" "ab" "abc" "hello world" "\u0000" "\u0000\u0000" "é" "naïve" "Aa" "BB" "polygenelubricants" "f5a5a608"] (map #(str "key" %) (range 2000)) (map #(apply str (repeat % "xyz")) (range 60)))
      java-hash (fn [s] (unchecked-int (reduce (fn [h c] (unchecked-int (+ (* 31 (long h)) (long (int c))))) 0 s)))
      again (fn [s] (String. (char-array s)))]
  (doseq [s texts]
    (let [a (again s) b (again s) j (java-hash s)]
      (assert (= j (.hashCode ^String a) (.hashCode ^String a)) s)
      (assert (= (hash b) (hash a) (hash b)) s)
      (assert (= j (.hashCode ^String b)) s)))
  (assert (= [0 0 1715862179 (hash "hello world") 1772899] [(hash "") (.hashCode "") (hash "hello") (hash (again "hello world")) (.hashCode "😀")]))
  (assert (= 18149833184 (reduce + (map hash texts)))))
(println "Strings OK")
