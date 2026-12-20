; boolean in place, and the two searches with entries of their own.
(defn check [what expected actual] (when-not (= expected actual) (throw (ex-info (str what) {:expected expected :actual actual}))))
(def values [nil false true 0 1 "" :a [] (Object.) 0.0 \a (list)])
(def expected [false false true true true true true true true true true true])
(defn direct [x] (boolean x))
(defn branch [x] (if (boolean x) :yes :no))
(defn inverse [x] (not (boolean x)))
(defn text [^String s] (loop [i 0 n 0] (if (< i (count s)) (recur (inc i) (if (boolean (= \a (.charAt s i))) (inc n) n)) n)))
(dotimes [_ 3]
  (check "direct" expected (mapv direct values))
  (check "as a value" expected (mapv boolean values))
  (check "branch" (mapv #(if % :yes :no) expected) (mapv branch values))
  (check "inverse" (mapv not expected) (mapv inverse values))
  (check "loop" 3 (text "banana"))
  (check "class" [Boolean Boolean] [(class (direct 1)) (class (direct nil))])
  (check "find" ["12" nil ["a1" "a" "1"]] [(re-find #"\d+" "ab12") (re-find #"\d+" "ab") (re-find #"([a-z])(\d)" "--a1")])
  (check "matches" [nil "12" ["a1" "a" "1"]] [(re-matches #"\d+" "ab12") (re-matches #"\d+" "12") (re-matches #"([a-z])(\d)" "a1")])
  (let [m (re-matcher #"\d" "1a2")] (check "matcher" ["1" "2" nil] [(re-find m) (re-find m) (re-find m)]))
  (check "as values" [["1" nil] ["1" nil]] [(mapv (partial re-find #"\d") ["a1" "a"]) (mapv (partial re-matches #"\d") ["1" "a"])])
  (check "numbers" [true true true true true false false] (mapv number? [1 1.5 1N 1.5M 1/2 "1" nil]))
  (check "not a text" [:cce :npe] [(try (re-find #"a" 5) (catch ClassCastException e :cce)) (try (re-find #"a" nil) (catch NullPointerException e :npe))]))
(check "arity" :arity (try (apply boolean [1 2]) (catch clojure.lang.ArityException e :arity)))
; Functions of the runtime as values, called with one argument and with others.
(defn one [f x] (f x))
(defn arity [f & xs] (try (apply f xs) (catch clojure.lang.ArityException e :arity)))
(let [preds [nil? some? not map? vector? list? seq? keyword? symbol? string? set? number? integer? char? int? double? fn? ifn? coll? true? false?]
      table (fn [x] (apply str (map #(if (one % x) 1 0) preds)))]
  (dotimes [_ 3]
    (check "table" ["101000000000000000000" "010100000000000001100" "010010000000000001100" "010001100000000000100" "010000010000000001000"
                    "010000001000000001000" "010000000100000000000" "010000000010000001100" "010000000001101000000" "010000000001000100000"
                    "010000000000010000000" "010000000000000011000" "010000000000000000010" "011000000000000000001"]
           (mapv table [nil {} [] '(1) :a 'a "a" #{} 1 1.5 \a inc true false])))
  (check "others" [2 -1 0.5 true true "a" 3 '(1) [1 2] :b 'b 2 1]
         [(one inc 1) (one - 1) (one / 2.0) (one even? 2) (one < 1) (one name :a) (one count [1 2 3]) (one list 1) (one vec '(1 2)) (one keyword "b") (one symbol "b")
          (one peek [1 2]) (one first [1 2])] )
  (check "arity" [:arity :arity :arity] [(arity string?) (arity string? 1 2) (arity even? 1 2)])
  (check "fails" [:cce :npe :illegal] [(try (one inc "a") (catch ClassCastException e :cce)) (try (one inc nil) (catch NullPointerException e :npe))
                                       (try (one even? 1.5) (catch IllegalArgumentException e :illegal))])
  (check "with metadata" [true false {:a 1} nil] (let [f (with-meta string? {:a 1})] [(one f "a") (one f 1) (meta f) (meta string?)]))
  (check "apply" [true 6 1] [(apply string? ["a"]) (apply + [1 2 3]) (apply + [1])]))
(println "Truths OK")
