;; Comparisons with short literal texts, and arrays and maps made of vectors
(defmacro same [expected actual] `(let [a# ~actual] (when-not (= ~expected a#) (throw (ex-info (str "expected " (pr-str ~expected) " got " (pr-str a#)) {})))))
(defn is [x] [(= "" x) (= "a" x) (= x "abc") (= "seven77" x) (= "eight888" x) (= x "nine99999") (= "sixteen-letters!" x) (= "seventeen letters" x) (= "é→" x)])
(defn isnt [x] [(not= "" x) (not= x "abc") (not= "nine99999" x)])
(def texts ["" "a" "abc" "seven77" "eight888" "nine99999" "sixteen-letters!" "seventeen letters" "é→"])
(doseq [i (range 9)] (same (mapv #(= i %) (range 9)) (is (str (texts i) ""))))
(doseq [x ["b" "abd" "ab" "abcd" "seven78" "eight889" "nine99998" "Nine99999" "sixteen-letters?" "é-" 'a :a \a nil 1 1.5 [] ["a"] {} #{} (StringBuilder. "a") (Object.) (java.util.ArrayList.) (java.util.Date.)]]
  (same (repeat 9 false) (is x)) (same [true true true] (isnt x)))
(same [[false true true] [true false true] [true true false]] (mapv isnt ["" (str "ab" "c") (str "nine" "99999")]))
(same [:yes :no] (mapv #(if (= "abc" %) :yes :no) [(str "ab" \c) "abx"]))
(defn pick [x] (case x "" :empty "a" :a "ab" :ab "true" :true "false" :false "a rather long key" :long nil :nil :other))
(same [:empty :a :ab :true :false :long :nil :other :other :other :other] (mapv pick ["" (str \a) (str "a" "b") (str "tru" "e") "false" (str "a rather long " "key") nil "b" "truf" 'a 1]))
(defn tests [^String s] [(.startsWith s "::") (.endsWith s ":") (.endsWith s "eight888") (.startsWith s "é") (.endsWith s "→x") (.indexOf s "/") (.equals s "a/b")])
(same [[false false false false false -1 false] [false true false false false -1 false] [true true false false false -1 false] [true false false false false 3 false]
       [false false true false false -1 false] [false false true false false -1 false] [false false false true true 3 false] [false false false false false 1 true] [false false false false false 1 false]]
      (mapv #(tests (str % "")) ["" ":" "::" "::a/b" "eight888" "-eight888" "é→x/→x" "a/b" "a/bc/"]))
(same [[true false] [:npe :npe]] [[(.startsWith "ab" "a") (.endsWith "ab" "a")] (mapv #(try (%) (catch NullPointerException _ :npe)) [#(.startsWith ^String (identity nil) "a") #(.indexOf ^String (identity nil) "a")])])
(same [1 2] [(.indexOf (java.util.ArrayList. ["b" "a"]) "a") (.indexOf (StringBuilder. "xya") "a")])
;; Arrays of vectors of every shape
(doseq [v [[] [1] (vec (range 32)) (vec (range 33)) (vec (range 1100)) (subvec (vec (range 100)) 10 90) (subvec [1 2 3] 1) (first {1 2}) (with-meta [1 2] {:a 1}) (into (subvec (vec (range 50)) 3) (range 70))]]
  (let [a (to-array v)] (same [(class (object-array 0)) (seq v) (count v)] [(class a) (seq a) (alength a)])))
(same [[1 5] [1 2]] (let [v [1 2] a (to-array v)] (aset a 1 5) [(vec a) v]))
(same [0 [1 2] [[:a 1]] [\a]] [(alength (to-array nil)) (vec (to-array '(1 2))) (vec (to-array {:a 1})) (vec (to-array "a"))])
(import '(clojure.lang RT PersistentArrayMap PersistentHashMap))
(defn thrown [f] (try (f) (catch IllegalArgumentException e (.getMessage e))))
(same [{} {:a 1} {:a 1 :b nil} [:z :y :x]] [(RT/map (to-array [])) (RT/map (to-array [:a 1])) (RT/map (to-array [:a 1 :b nil])) (keys (RT/map (to-array [:z 1 :y 2 :x 3])))])
(same [(zipmap (range 20) (range 20 40)) #{1 2 3} #{}] [(RT/map (to-array (mapcat list (range 20) (range 20 40)))) (RT/set (to-array [1 2 3])) (RT/set (to-array []))])
(same ["Duplicate key: :a" "Duplicate key: 3" "Duplicate key: 2"]
      (mapv thrown [#(RT/map (to-array [:a 1 :b 2 :a 3])) #(RT/map (to-array (concat (mapcat list (range 10) (range 10)) [3 3]))) #(RT/set (to-array [1 2 2]))]))
;; Stores into arrays
(defn put [a i v] (aset a i v))
(defn puts [^objects a i v] (aset a i v))
(defn caught [f] (try (f) (catch ArrayIndexOutOfBoundsException _ :bounds) (catch IllegalArgumentException _ :illegal) (catch ClassCastException _ :cast) (catch NullPointerException _ :npe) (catch ArrayStoreException _ :illegal)))
(let [vals [1 nil true false \a :k "text" 1.5 [1 2] 'x 99999999999 (Object.) \→] a (object-array (count vals))]
  (same vals (map-indexed (fn [i v] (put a i v)) vals)) (same vals (vec a))
  (same (reverse vals) (map-indexed (fn [i v] (puts a i v)) (reverse vals))) (same (reverse vals) (vec a)))
(same [:bounds :bounds :npe] [(caught #(puts (object-array 2) 2 1)) (caught #(puts (object-array 2) -1 1)) (caught #(puts nil 0 1))])
(same [:illegal ["a" nil] [\a \b]] (let [s (into-array String ["a" "b"]) c (char-array "ab")] [(caught #(put s 0 1)) (do (put s 1 nil) (vec s)) (vec c)]))
(same [[5 2] [7.5]] (let [l (long-array [1 2]) d (double-array 1)] (put l 0 5) (put d 0 7.5) [(vec l) (vec d)]))
; Elements stay alive through collections.
(let [a (object-array 100)]
  (dotimes [n 200] (dotimes [i 100] (puts a i (str "item" n "-" i))) (dotimes [_ 200] (object-array 50)))
  (same (map #(str "item199-" %) (range 100)) (seq a)))
(println "Short texts OK")
