(ns members)

(defn failure [f] (try (f) (catch Throwable e (class e))))
(defmacro check [expected form]
  `(let [x# ~form] (when-not (= ~expected x#) (throw (ex-info "Wrong result" {:form '~form :result x#})))))

;; Lookups in maps by the methods of java.util.Map and ILookup.
(defn get-hinted [m k] (.get ^java.util.Map m k))
(defn get-free [m k] (.get m k))
(defn val-at [m k] (.valAt ^clojure.lang.ILookup m k))
(defn val-at-or [m k d] (.valAt ^clojure.lang.ILookup m k d))

(defrecord Point [x y])
(deftype Table [m]
  clojure.lang.ILookup
  (valAt [_ k] [:table (get m k)])
  (valAt [_ k d] [:table (get m k d)]))

(def big (zipmap (range 100) (map str (range 100))))

(dotimes [_ 50]
  (doseq [f [get-hinted get-free val-at]]
    (check 1 (f {:a 1} :a))
    (check nil (f {:a 1} :b))
    (check nil (f {:a nil} :a))
    (check nil (f {} :a))
    (check "42" (f big 42))
    (check nil (f big nil))
    (check :none (f {nil :none} nil))
    (check 2 (f (sorted-map 1 2 3 4) 1))
    (check 5 (f (->Point 5 6) :x)))
  (check 7 (val-at-or {:a 1} :b 7))
  (check [:table 1] (val-at (->Table {:a 1}) :a))
  (check [:table 9] (val-at-or (->Table {:a 1}) :b 9))
  (check 3 (get-hinted (doto (java.util.HashMap.) (.put :a 3)) :a))
  (check "b" (get-free ["a" "b"] 1))
  (check NullPointerException (failure #(get-hinted nil :a))))

;; A name that a class does not have by itself stays with the general path,
;; also when the calls alternate between classes.
(defprotocol Shape (area [this]))
(deftype Square [side]
  Shape (area [_] (* side side))
  Object (toString [_] (str "square " side)))
(deftype Plain [side])
(defn describe [x] (.toString x))
(defn same [x y] (.equals x y))
(defn missing [x] (failure #(.nothing x)))
(dotimes [_ 50]
  (let [a (->Square 2) b (->Plain 3)]
    (check "square 2" (describe a))
    (check true (.startsWith ^String (describe b) "members.Plain"))
    (check true (same a a)) (check false (same a b))
    (check true (same b b)) (check false (same b a))
    (check IllegalArgumentException (missing a))
    (check IllegalArgumentException (missing b))
    (check 3 (.side b)) (check 2 (.-side a))))

;; Arrays of any objects.
(defn objects [xs] (into-array Object xs))
(doseq [xs [nil [] [1] '(1 2 3) (range 40) (map inc (range 70)) (vec (range 70)) #{1} {:a 1} "text"
            (lazy-seq [nil :a nil]) (java.util.ArrayList. [1 2])]]
  (let [a (objects xs)]
    (check "[Ljava.lang.Object;" (.getName (class a)))
    (check (count xs) (alength a))
    (check (vec xs) (vec a))))
(let [v [1 2 3] a (objects v)]
  (aset a 0 :changed)
  (check [1 2 3] v)
  (check [:changed 2 3] (vec a)))
(check ArithmeticException (failure #(objects (map (fn [x] (quot 1 x)) [1 0]))))
(check IllegalArgumentException (failure #(objects 5)))
(check "[Ljava.lang.Long;" (.getName (class (into-array [1 2]))))
(check "[Ljava.lang.String;" (.getName (class (into-array String ["a"]))))
(check IllegalArgumentException (failure #(into-array String [1])))
(check [1 2] (vec (into-array Long/TYPE [1 2])))

; A name that means nothing else for a map reads its keyword, and calls a
; function under it.
(defn part [m] (.params m))
(check [1 nil [:called 2] 3 4]
       [(part {:params 1}) (part {:params nil}) (part {:params (fn [m] [:called (:x m)]) :x 2}) (part (sorted-map :params 3)) (.-params {:params 4})])
(check [1 9 true] [(.size {:size 9}) (.-size {:size 9}) (fn? (.-run {:run (fn [x] x)}))])
(check IllegalArgumentException (failure #(part {:other 1})))
(check [1 1] [(part (assoc (zipmap (range 100) (range 100)) :params 1)) (part {"a" 1 :params 1})])
(defrecord Parts [params])
(check [5 6] (mapv part [(->Parts 5) (assoc {} :params 6)]))
; Constant fields
(defn constants [] [java.math.RoundingMode/HALF_UP java.util.concurrent.TimeUnit/SECONDS (.name java.math.RoundingMode/HALF_UP)])
(check true (and (= (constants) (constants)) (= "HALF_UP" (peek (constants)))))
(check clojure.lang.Compiler$CompilerException (failure #(eval 'java.math.RoundingMode/NOPE)))

; The symbol of a keyword
(defn sym [k] (.sym ^clojure.lang.Keyword k))
(check '[a b/c] [(sym :a) (sym :b/c)])
(check [nil "c" 'b/c] [(namespace (sym :a)) (name (sym :b/c)) (get {'b/c 'b/c} (sym :b/c))])
(check IllegalArgumentException (failure #(sym "a")))
; Keys of flat and larger maps, of any kind
(let [small {:a 1 "b" 2 'c 3 nil 4 :d nil} large (into small (map (fn [i] [i i]) (range 20))) none (Object.)
      at (fn [^clojure.lang.ILookup m k] (let [v (.valAt m k none)] (if (identical? v none) :none v)))]
  (doseq [m [small large]]
    (check [1 2 3 4 nil :none :none] (mapv (partial at m) [:a "b" 'c nil :d :e "bc"])))
  (check [{:a 1 :b 3 :c 4} {:a 2 :b 3} {:a 1 :b 3}] (let [m {:a 1 :b 3}] [(assoc m :c 4) (assoc m :a 2) (assoc m :b 3)])))

; Texts among other keys
(let [m {"a" 1 :a 2 "ab" 3 'a 4 "" 5 "ac" 6 [1] 7}]
  (check [1 3 5 6 nil 4] (mapv m [(str \a) (str "a" "b") (str) (str "a" \c) "b" (symbol "a")])))(let [m {'a 1 :a 2 'b/a 3 "a" 4 'c 5}]
  (check [1 3 5 nil nil] (mapv m [(symbol "a") (symbol "b" "a") (symbol nil "c") 'b 'a/b]))
  (check [[nil "a"] ["b" "a"] ["" "a"] [nil "/"] ["b" "/"]] (mapv (fn [s] (let [k (keyword s)] [(namespace k) (name k)])) ["a" "b/a" "/a" "/" "b//"])))
; Metadata that is nil
(def bare 1)
(reset-meta! #'bare nil)
(check nil (:doc (meta #'bare)))
(.setMacro #'bare)
(check true (:macro (meta #'bare)))
(check true (var? (eval '(defmacro one [] 1))))
(check [true nil] [(var? (eval '(defmulti two :k))) (eval '(defmulti two :k))])
;; What is refused, with the words of the JVM
(defn says [form] (try (eval form) (catch Throwable e (let [e (or (ex-cause e) e)] [(symbol (.getSimpleName (class e))) (second (re-find #"^(.*?)( \(|$)" (ex-message e)))]))))
(doseq [[form wanted]
        '{(+ "a" 1) [ClassCastException "class java.lang.String cannot be cast to class java.lang.Number"]
          (< 1 :a) [ClassCastException "class clojure.lang.Keyword cannot be cast to class java.lang.Number"]
          (conj 1 2) [ClassCastException "class java.lang.Long cannot be cast to class clojure.lang.IPersistentCollection"]
          (swap! 1 inc) [ClassCastException "class java.lang.Long cannot be cast to class clojure.lang.IAtom"]
          (deref 1) [ClassCastException "class java.lang.Long cannot be cast to class java.util.concurrent.Future"]
          (in-ns 1) [ClassCastException "class java.lang.Long cannot be cast to class clojure.lang.Symbol"]
          (create-ns "a") [ClassCastException "class java.lang.String cannot be cast to class clojure.lang.Symbol"]
          (resolve 1) [ClassCastException "class java.lang.Long cannot be cast to class clojure.lang.Symbol"]
          (sorted-map-by 1 2 3) [ClassCastException "class java.lang.Long cannot be cast to class java.util.Comparator"]
          (ex-info 1 {}) [ClassCastException "class java.lang.Long cannot be cast to class java.lang.String"]
          (aset (int-array 1) 0 "a") [IllegalArgumentException "No matching method aset found taking 3 args"]
          (aset (int-array 1) 0 1.5) [IllegalArgumentException "No matching method aset found taking 3 args"]
          (int-array "a") [ClassCastException "class java.lang.Character cannot be cast to class java.lang.Number"]
          (parse-long 1) [IllegalArgumentException "Expected string, got java.lang.Long"]
          (even? 1.5) [IllegalArgumentException "Argument must be an integer: 1.5"]
          (new Unheard) [IllegalArgumentException "Unable to resolve classname: Unheard"]
          (Unheard.) [IllegalArgumentException "Unable to resolve classname: Unheard"]
          (new) [RuntimeException "wrong number of arguments, expecting:"]}]
  (check wanted (says form)))
(check 5 (eval '(let [] (deftype Local1 [a]) (.a (Local1. 5)))))
(println "Members OK")
