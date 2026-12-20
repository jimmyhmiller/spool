(require (quote [clojure.string]))
; Patterns that end with a run of characters, which need no choices.
(defn check [what expected actual] (when-not (= expected actual) (throw (ex-info (str what) {:expected expected :actual actual}))))
(defn both [re s] [(re-find re s) (re-matches re s)])
(defn ends [re s] (let [m (re-matcher re s) f (.find m)] [f (.hitEnd m) (when f [(.start m) (.end m) (.group m)])]))
(dotimes [_ 3]
  (check "prefix" [["SKU-12" "SKU-12"] ["SKU-12" nil] [nil nil] ["SKU-3" nil] [nil nil]]
         (mapv #(both #"SKU-\d+" %) ["SKU-12" "xSKU-12y" "SKU-" "SKU-a SKU-3" ""]))
  (check "plus" [["12" "12"] ["12" nil] [nil nil] [nil nil]] (mapv #(both #"\d+" %) ["12" "a12b3" "ab" ""]))
  (check "star" [["12" "12"] ["" nil] ["" ""]] (mapv #(both #"\d*" %) ["12" "a12" ""]))
  (check "option" [["1" "1"] ["1" nil] ["" nil] ["" ""]] (mapv #(both #"\d?" %) ["1" "12" "a" ""]))
  (check "bounds" [["123" nil] ["12" "12"] [nil nil] ["123" nil]] (mapv #(both #"\d{2,3}" %) ["1234" "12" "1" "a123"]))
  (check "exact" [["12" nil] ["12" "12"]] (mapv #(both #"\d{2}" %) ["123" "12"]))
  (check "others" [["1" nil] ["ab" nil]] [(both #"\d+" "é1é") (both #"[a-z]+" "ab😀")])
  ; Whether more text could change the answer.
  (check "ends" [[true true [1 3 "12"]] [true false [1 3 "12"]] [true false [0 2 "12"]] [false true nil]]
         [(ends #"\d+" "a12") (ends #"\d+" "a12b") (ends #"\d{2}" "12") (ends #"\d{2}" "a1")])
  (check "all" ["1" "22" "333"] (re-seq #"\d+" "a1b22c333"))
  (check "replaced" "a<1>b<22>" (clojure.string/replace "a1b22" #"\d+" "<$0>")))
(println "Runs OK")
