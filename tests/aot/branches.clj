;; case, and, or and chains of tests of one value, which are compiled to
;; branches. This runs on the JVM too.
(defn check [label expected actual]
  (when-not (= expected actual) (throw (ex-info (str label " " (pr-str actual)) {:expected expected :actual actual}))))
(defn failure [f] (try (f) (catch Throwable e (.getName (class e)))))

(defn chars-of [ch] (case ch (\" \; \@ \^ \` \~ \( \) \[ \] \{ \} \\) :end \a :a (\b \c) :bc nil :nil true :true :other))
(defn ints-of [x] (case x 1 :one 2 :two (3 -4) :three 100 :hundred -2147483648 :low 0 :zero 7 :seven :other))
(defn longs-of [^long x] (case x 1 :one 2 :two (3 -4) :three 100 :hundred 0 :zero :other))
(defn int-cast [x] (case (int x) 97 :a 98 :b 99 :c 100 :d :other))
(defn words-of [x] (case x "nil" :nil "true" :true "false" :false "/" :slash "" :empty "\u00e9" :accent :other))
(defn names-of [x] (case x :a 1 :b 2 :a/b 3 (:c :d) 4 a 5 b/c 6 0))
(defn mixed [x] (case x "a" 1 7 2 nil 3 :k 4 \c 5 [1 2] 6 s 7 true 8 1.5 9 0))
(defn no-default [x] (case x 1 :a 2 :b 3 :c))
(dotimes [_ 3]
  (check "characters" [:end :end :end :a :bc :bc :nil :true :other :other :other :other :other]
    (mapv chars-of [\" \\ \} \a \b \c nil true false \z "a" 97 :a]))
  (check "every character" (concat (repeat 34 :other) [:end]) (map #(chars-of (char %)) (range 35)))
  (check "integers" [:one :two :three :three :hundred :low :zero :seven :other :other :other :other :other :other]
    (mapv ints-of [1 2 3 -4 100 -2147483648 0 7 8 -3 99 nil "1" \a]))
  (check "big integers" [:one :hundred :other] (mapv ints-of [1N 100N 5N]))
  (check "other numbers" [:other :other :other] (mapv ints-of [1.0 1/2 1M]))
  (check "primitive longs" [:one :two :three :three :hundred :zero :other :other :other]
    (mapv #(longs-of %) [1 2 3 -4 100 0 5 Long/MAX_VALUE Long/MIN_VALUE]))
  (check "int" [:a :b :c :d :other "java.lang.ClassCastException"] (conj (mapv int-cast [\a 98 \c 100 \e]) (failure #(int-cast "a"))))
  (check "strings" [:nil :true :false :slash :empty :accent :other :other :other :other :other]
    (mapv words-of [(str "n" "il") (str "tr" "ue") "false" "/" "" "\u00e9" "nix" nil 'nil :nil \/]))
  (check "names" [1 2 3 4 4 5 6 0 0 0 0] (mapv names-of [:a :b :a/b :c :d 'a 'b/c :e 'c "a" nil]))
  (check "mixed" [1 2 2 3 4 5 6 6 7 8 9 0 0 0] (mapv mixed ["a" 7 7N nil :k \c [1 2] '(1 2) 's true 1.5 false [1] "b"]))
  (check "no default" [:a "java.lang.IllegalArgumentException" "java.lang.IllegalArgumentException"] [(no-default 1) (failure #(no-default 4)) (failure #(no-default nil))]))

;; Chains that people write
(deftype Same [v] Object (equals [_ o] (= v o)) (hashCode [_] 1))
(defn chain [x] (cond (= x 1) :one (= 2 x) :two (= x 1) :again (= x "s") :s (= "s" x) :again (= x :k) :k (= x nil) :nil :else (do (= x 3) :none)))
(dotimes [_ 3]
  (check "chain" [:one :two :s :k :nil :none] (mapv chain [1 2 "s" :k nil 3]))
  (check "own equality on the left" [:one :none :k] [(chain (Same. 1)) (chain (Same. 5)) (chain (Same. :k))])
  (check "one string" [true false false false] (mapv #(if (= % "ab") true false) ["ab" "ac" :ab nil])))
(defn rebind [x y] (if (= x 1) :a (let [x y] (if (= x 2) :b (if (= x 3) :c :d)))))
(check "a shadowed name" [:a :b :c :d] [(rebind 1 1) (rebind 0 2) (rebind 2 3) (rebind 3 1)])

;; and, or
(def order (atom []))
(defn say [k v] (swap! order conj k) v)
(defn joint [a b c] (reset! order []) [(if (and (or (say :a a) (say :b b)) (say :c c)) 1 2) @order])
(check "order" [[1 [:a :c]] [2 [:a :c]] [1 [:a :b :c]] [2 [:a :b]] [2 [:a :b]]]
  [(joint 1 1 1) (joint 1 1 nil) (joint nil 1 1) (joint nil false 1) (joint false nil nil)])
(check "values" [nil false 3 1 nil false] [(and nil 1) (and 1 false 2) (and 1 2 3) (or nil 1) (or false nil) (or nil false)])
(defn guarded [x] (if (or x (throw (IllegalStateException. "no"))) :yes :no))
(defn refused [x] (if (and x (throw (IllegalStateException. "no"))) :yes :no))
(defn always [x] (if (throw (IllegalStateException. "no")) :yes :no))
(defn both [x] (if (or (throw (IllegalStateException. "no")) x) :yes :no))
(defn nested [x] (if (or x (not (throw (IllegalStateException. "no")))) :yes :no))
(defn looped [n] (loop [i 0] (if (or (= i n) (> i 10)) i (recur (inc i)))))
(defn arms [xs] (loop [[x & more] xs out []] (case x \a (recur more (conj out 1)) \b (recur more (conj out 2)) \c (throw (IllegalStateException. "c")) nil out (recur more (conj out 0)))))
(dotimes [_ 3]
  (check "parts that throw" [:yes "java.lang.IllegalStateException" "java.lang.IllegalStateException" :no "java.lang.IllegalStateException" "java.lang.IllegalStateException" :yes "java.lang.IllegalStateException"]
    [(guarded 1) (failure #(guarded nil)) (failure #(refused 1)) (refused nil) (failure #(always 1)) (failure #(both 1)) (nested 1) (failure #(nested nil))])
  (check "loops" [0 5 11] (mapv looped [0 5 50]))
  (check "recur in arms" [[1 2 0 1] "java.lang.IllegalStateException"] [(arms "abza") (failure #(arms "abc"))]))
;; Names like those of the macros, and a name that the second part needs.
(defmacro either [a f] `(let [or# ~a] (if or# or# (~f or#))))
(defn needs [x] (if (either x nil?) :yes :no))
(defn also [x] (if (let [y x] (if y (pos? y) y)) :yes :no))
(check "names that are needed" [:yes :yes :yes :no :no] [(needs 1) (needs nil) (also 1) (also -1) (also nil)])
;; A part that gives the name of the first one to a value made from it.
(defn renamed [x] (if (let [y x] (if y y (let [y (nil? y)] (if y y false)))) :yes :no))
(check "a name given again" [:yes :yes :no] (mapv renamed [1 nil false]))
(check "in a closure" [:yes :no] (mapv (fn [x] (if (let [y x] (if y y ((fn [] (= y false))))) :yes :no)) [false nil]))
;; The tests of identity
(check "identity" [[:nil :other :other] [:t :f :other] [:same :other]]
  [(mapv #(if (nil? %) :nil :other) [nil false 1]) (mapv #(if (true? %) :t (if (false? %) :f :other)) [true false nil]) (mapv #(if (identical? % :k) :same :other) [:k :j])])
;; A value in a long local, with constants of other types
(defn long-local [^long x] (cond (= x 5) :five (= x "5") :text (= x 6) :six (= x \a) :char (= x nil) :nil :else :none))
(check "a long local" [:five :six :none] (mapv #(long-local %) [5 6 97]))
(println "Branches OK")
