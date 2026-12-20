;; Operations on values that they are not for.
(defmacro thrown [& body] `(try (do ~@body) (catch Throwable e# [(class e#) (.getMessage e#)])))
(defmacro check [want & body] `(let [got# (thrown ~@body)] (when-not (= ~want got#) (throw (ex-info "unsupported" {:form '~body :want ~want :got got#})))))
(defn no-seq [name] [IllegalArgumentException (str "Don't know how to create ISeq from: " name)])
(defn no [op name] [UnsupportedOperationException (str op " not supported on this type: " name)])
(defn cast-of [f] (let [[c m] (thrown (f))] [c (when m (second (re-find #"^class (\S+) cannot be cast to class java.util.Map\$Entry \(" m)))]))

(doseq [[x name] [[1 "java.lang.Long"] [1.5 "java.lang.Double"] [:k "clojure.lang.Keyword"] ['a "clojure.lang.Symbol"] [\c "java.lang.Character"]
                  [true "java.lang.Boolean"] [#"re" "java.util.regex.Pattern"] [inc "clojure.core$inc"] [(Object.) "java.lang.Object"]
                  [(atom 1) "clojure.lang.Atom"] [1N "clojure.lang.BigInt"] [1/2 "clojure.lang.Ratio"]]]
  (doseq [f [seq first rest next second last empty? set reverse sort #(doall (map inc %)) #(doall (concat [1] %)) #(cons 1 %)
             #(reduce + %) #(apply + %) #(into [] %) #(into {} %) #(mapv inc %) #(every? odd? %) #(let [[a & b] %] a)]]
    (check (no-seq name) (f x)))
  (let [simple (if (= x inc) "core$inc" (subs name (inc (.lastIndexOf ^String name "."))))]
    (check (no "count" simple) (count x))
    (check (no "nth" simple) (nth x 0)) (check (no "nth" simple) (nth x 0 :default)) (check (no "nth" simple) (let [[a b] x] a))))
(check (no-seq "java.lang.Long") (conj {} 5))
(check (no-seq "clojure.lang.Keyword") (conj {} :a))
(check (no "nth" "PersistentHashSet") (nth #{1} 0))
(check (no "nth" "PersistentHashSet") (nth #{1} -1))
(check :default (nth #{1} -1 :default))
(check :default (nth 5 -1 :default))
(check (no "nth" "PersistentArrayMap") (nth {:a 1} 0))
(check (no "nth" "PersistentTreeMap") (let [[a] (sorted-map 1 2)] a))

;; What still has a count and places.
(defrecord Point [a b])
(assert (= [0 0 2 3 2 3 2 2 1 3 2 4 1 2] (map count [nil () [1 2] "abc" {1 2 3 4} #{1 2 3} (->Point 1 2) (first {1 2}) (transient [1]) (map inc [1 2 3]) (java.util.ArrayList. [1 2])
                                                  (int-array 4) (java.util.HashMap. {1 2}) (StringBuilder. "ab")])))
(assert (= [nil 1 \a 2 1 3 2 \b :d] [(nth nil 0) (nth [1] 0) (nth "abc" 0) (nth (first {1 2}) 1) (nth '(1) 0) (nth (map inc [1 2]) 1) (nth (java.util.ArrayList. [1 2]) 1) (nth (StringBuilder. "ab") 1) (nth [1] 5 :d)]))

;; conj of something else than an entry, a pair or a map onto a map takes entries only.
(defn args [& {:keys [a b] :as m}] [a b m])
(doseq [m [{} {:z 1} (hash-map 1 2) (sorted-map) (->Point 1 2)]]
  (assert (= [ClassCastException "clojure.lang.PersistentVector"] (cast-of #(conj m '([:a 1])))))
  (assert (= [ClassCastException "clojure.lang.PersistentVector"] (cast-of #(conj m (map vec {:a 1})))))
  (assert (= [ClassCastException "clojure.lang.Keyword"] (cast-of #(conj m '(:a 1)))))
  (assert (= [ClassCastException "clojure.lang.PersistentArrayMap"] (cast-of #(conj m (list {:a 1})))))
  (assert (= (assoc m :a 1 :b 2) (conj m (seq {:a 1 :b 2})) (conj m {:a 1 :b 2}) (conj m [:a 1] (first {:b 2})) (into m [[:a 1] [:b 2]]) (into m {:a 1 :b 2})))
  (assert (= m (conj m nil) (conj m ()) (conj m {}))))
(assert (= [ClassCastException "clojure.lang.PersistentVector"] (cast-of #(conj! (transient {}) '([:a 1]))) (cast-of #(merge {} '([:a 1])))
           (cast-of #(conj {} #{[1 2]})) (cast-of #(args :a 1 '([:b 2]))) (cast-of #(args :a 1 #{[:b 2]}))))
(assert (= [ClassCastException "java.lang.Character"] (cast-of #(conj {} "ab")) (cast-of #(args :a 1 "xy"))))
(assert (= [ClassCastException "java.lang.Long"] (cast-of #(into {} ['(1 2)])) (cast-of #(into {} [#{1 2}]))))
(assert (= {:a 1 :b 2} (persistent! (conj! (transient {}) (seq {:a 1 :b 2}))) (conj {} (java.util.HashMap. {:a 1 :b 2})) (merge {:a 1} (java.util.HashMap. {:b 2}))))
(assert (= [1 2 {:a 1 :b 2}] (args :a 1 {:b 2}) (args :a 1 [:b 2]) (args :a 1 (seq {:b 2})) (args {:a 1 :b 2})))
;; Pairs of which the last has only a key.
(defn no-value [key] [IllegalArgumentException (str "No value supplied for key: " key)])
(check (no-value ":a") (hash-map :a))
(check (no-value "{:b 2}") (args :a 1) (hash-map :a 1 {:b 2}))
(check (no-value "null") (apply hash-map [1 2 nil]))
(check (no-value "x") (apply array-map [1 2 "x"]))
(check [IllegalArgumentException "assoc expects even number of arguments after map/vector, found odd number"] (apply assoc {} [:a 1 :b]))
(doseq [[x name] [[5 "java.lang.Long"] [:a "clojure.lang.Keyword"] [1.5 "java.lang.Double"] ['x "clojure.lang.Symbol"] [(atom 1) "clojure.lang.Atom"]]]
  (check [RuntimeException (str "Unable to convert: class " name " to Object[]")] (vec x)))
(assert (= [[] [\a \b] [[:a 1]] [1 2]] (map vec [nil "ab" {:a 1} (int-array [1 2])])))
;; nth of a Matcher is a group of its match.
(let [m (re-matcher #"(a)(b)?(c)?" "xab") none (re-matcher #"a(b)" "ab") unmatched [IllegalStateException "No match found"]]
  (assert (.find m))
  (assert (= ["ab" "a" "b" nil] (map #(nth m %) (range 4)) (map #(nth m % :d) (range 4))))
  (assert (= [:d :d :d] [(nth m 4 :d) (nth m -1 :d) (nth none 5 :d)]))
  (assert (= ["ab" "a" "b"] (let [[a b c] m] [a b c])))
  (check [IndexOutOfBoundsException "No group 4"] (nth m 4))
  (check [IndexOutOfBoundsException "No group -1"] (nth m -1))
  (check unmatched (nth none 0))
  (check unmatched (nth none 1 :d)))
(println "Unsupported OK")
