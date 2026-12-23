; Tests of the type of a value keep their results per class. Every way to
; ask has to agree, and later definitions have to count.
(defn check [label expected actual]
  (when-not (= expected actual)
    (throw (AssertionError. (str label ": expected " (pr-str expected) ", got " (pr-str actual))))))
(defprotocol P (one [x]) (rest4 [x a b c]) (rest5 [x a b c d]))
(defprotocol M :extend-via-metadata true (via [x]) (via2 [x y]))
(defrecord R [a b])
(defrecord Wide [a b c d])
(deftype T [a] P (one [_] [:t a]) (rest4 [_ a b c] [a b c]) (rest5 [_ a b c d] [a b c d]))
(deftype Look [v] clojure.lang.ILookup (valAt [_ k] [v k]) (valAt [_ k d] [v k d])
  clojure.lang.Counted (count [_] 3) clojure.lang.Seqable (seq [_] (list v)))
(deftype Plain [x])
(defmulti multi (fn [x] 1))
(defn values []
  (let [n (atom 0)]
    [nil true false 1 -1 1.5 (float 1.5) \a "s" "" :k :n/k 'sym 'n/sym [1 2] [] (subvec [1 2 3] 1) (first {:a 1})
     {} {:a 1} (into {} (map vector (range 40) (range))) (sorted-map 1 2) #{} #{1} (into #{} (range 40)) (sorted-set 1)
     () '(1) (cons 1 nil) (seq [1 2]) (rseq [1 2]) (seq "ab") (map inc [1]) (range 3) (range) (repeat 1) (iterate inc 1) (cycle [1])
     (keys {:a 1}) (vals {:a 1}) (seq {:a 1}) (seq (sorted-map 1 2)) (rest [1 2])
     (fn [x] x) (let [k 1] (fn [] k)) inc map #'inc *ns* multi (atom 1) (volatile! 1) (ref 1) (agent 1) (delay 1) (reduced 1)
     (transient []) (transient {}) (transient #{}) (transient (into {} (map vector (range 40) (range))))
     (int-array 2) (object-array 2) (byte-array 1) (make-array String 1)
     (->R 1 2) (assoc (->R 1 2) :c 3) (->Wide 1 2 3 4) (T. 1) (Look. 1) (Plain. 1)
     (reify P (one [_] n)) (reify clojure.lang.IDeref (deref [_] 1)) (proxy [Object] [])
     12345678901234567890N 1/2 1.5M (java.math.BigInteger. "5") #"re" (re-matcher #"a" "a") (java.util.UUID/randomUUID) #inst "2020"
     (tagged-literal 'a 1) (reader-conditional '(:clj 1) false) (Exception. "x") (ex-info "x" {}) (IllegalArgumentException. "y")
     String R (java.util.ArrayList.) (java.util.HashMap.) (java.util.HashSet.) (StringBuilder. "x") (java.io.StringWriter.)
     (java.io.File. "x") (future 1) (promise) (Object.) clojure.lang.PersistentQueue/EMPTY (conj clojure.lang.PersistentQueue/EMPTY 1)]))
(defmacro agree [& names]
  `(doseq [~'x (values)]
     ~@(for [n names] `(check (str '~n " of " (class ~'x)) (apply ~n [~'x]) (~n ~'x)))))
(dotimes [_ 3]
  (agree nil? some? not boolean false? true? boolean? symbol? char? rational? chunked-seq?
         list? fn? ifn? coll? record? sequential? associative? seqable? counted? indexed? integer? int? double? float? decimal? ratio?
         delay? volatile? reduced? var? class? map-entry? tagged-literal? reader-conditional? uuid? ident? string? keyword? map? vector? set? number? seq?))
(defmacro classes [& cs]
  `(doseq [~'x (values)]
     ~@(for [c cs] `(check (str '~c " of " (class ~'x)) [(.isInstance ~c ~'x) (isa? (class ~'x) ~c) (apply instance? [~c ~'x]) (let [k# ~c] (instance? k# ~'x))]
                           (let [r# (instance? ~c ~'x)] [r# (if (nil? ~'x) false r#) r# r#])))))
(dotimes [_ 3]
  (classes Object String Number Long java.util.Map java.util.List java.util.Collection Iterable Runnable java.util.concurrent.Callable Comparable CharSequence
           clojure.lang.IPersistentMap clojure.lang.IPersistentVector clojure.lang.IPersistentCollection clojure.lang.ISeq clojure.lang.Seqable clojure.lang.Sequential
           clojure.lang.IFn clojure.lang.Fn clojure.lang.AFn clojure.lang.IDeref clojure.lang.IObj clojure.lang.ILookup clojure.lang.Named clojure.lang.IRecord
           clojure.lang.ITransientMap clojure.lang.ITransientVector clojure.lang.PersistentArrayMap clojure.lang.MapEntry clojure.lang.PersistentVector$ChunkedSeq
           Throwable Exception RuntimeException clojure.lang.IExceptionInfo Class R T Look))
(doseq [x (values)] (check "nil has no class" false (instance? Object nil)) (check "Object" (some? x) (instance? Object x)))
; The same sites see classes and extensions that come later.
(defn kind [x] (cond (satisfies? P x) (one x) :else :none))
(defn all [] (mapv kind [nil 1 "s" :k [1] (subvec [1 2] 1) {} (sorted-map) '(1) (seq [1]) inc (fn []) (Plain. 1) (->R 1 2) (int-array 1) (Exception.)]))
(check "before" (vec (repeat 16 :none)) (all))
(extend-protocol P clojure.lang.IPersistentVector (one [_] :vec) (rest4 [_ a b c] [:vec a b c]))
(check "vectors" [:none :none :none :none :vec :vec :none :none :none :none :none :none :none :none :none :none] (all))
(extend-protocol P clojure.lang.PersistentTreeMap (one [_] :tree))
(check "one kind of map" [:none :none :none :none :vec :vec :none :tree :none :none :none :none :none :none :none :none] (all))
(extend-protocol P Object (one [_] :object) (rest4 [_ a b c] [:object a b c]) nil (one [_] :nil))
(check "objects" [:nil :object :object :object :vec :vec :object :tree :object :object :object :object :object :object :object :object] (all))
(extend-protocol P clojure.lang.Fn (one [_] :fn) clojure.lang.Seqable (one [_] :seqable) clojure.lang.IRecord (one [_] :record) Throwable (one [_] :thrown)
                   String (one [_] :string) Number (one [_] :number) clojure.lang.Keyword (one [_] :keyword))
(check "kinds" [:nil :number :string :keyword :vec] (vec (take 5 (all))))
(check "functions" [:fn :fn] (subvec (all) 10 12))
(defn special [] 1)
(extend (class special) P {:one (fn [_] :special)})
(check "one function" [:special :fn :fn] (mapv one [special inc (fn [] 1)]))
(check "rest arguments" [[1 2 3] [:vec 1 2 3] [:object 1 2 3] [1 2 3 4]] [(rest4 (T. 0) 1 2 3) (rest4 [] 1 2 3) (rest4 \a 1 2 3) (rest5 (T. 0) 1 2 3 4)])
(let [order (atom []) f (fn [x] (swap! order conj x) x)]
  (rest4 (do (f 0) (T. 0)) (f 1) (f 2) (f 3)) (check "order" [0 1 2 3] @order))
(check "no method" true (try (rest5 [] 1 2 3 4) false (catch IllegalArgumentException e (boolean (re-find #"No implementation of method: :rest5" (.getMessage e))))))
; Methods in metadata go behind those of the class itself, and before extensions.
(defrecord Own [a] M (via [_] :own) (via2 [_ y] [:own y]))
(extend-protocol M Object (via [_] :object) (via2 [_ y] [:object y]))
(dotimes [_ 3]
  (let [m {`via (fn [_] :meta) `via2 (fn [_ y] [:meta y])}]
    (check "metadata" [:object :meta :own :own :object [:meta 2] [:own 2] [:object 2]]
           [(via []) (via (with-meta [] m)) (via (->Own 1)) (via (with-meta (->Own 1) m)) (via (with-meta [] {:a 1}))
            (via2 (with-meta {} m) 2) (via2 (->Own 1) 2) (via2 1 2)])))
; Instances of one reify form, and of forms with the same methods.
(defprotocol Q (q1 [x]) (q2 [x]) (q3 [x y]) (q4 [x]) (q5 [x]))
(defn made [n] (reify Q (q1 [_] [1 n]) (q2 [_] [2 n]) (q3 [_ y] [3 n y]) (q4 [_] [4 n]) (q5 [_] [5 n]) Object (toString [_] (str "<" n ">"))))
(defn few [n] (reify Q (q2 [_] [:two n])))
(doseq [i (range 40)]
  (let [x (made i)]
    (check "reify" [[1 i] [2 i] [3 i :y] [4 i] [5 i] (str "<" i ">")] [(q1 x) (q2 x) (q3 x :y) (q4 x) (q5 x) (str x)])
    (check "reify with metadata" [nil {:m i} [4 i] nil [4 i]] (let [y (with-meta x {:m i})] [(meta x) (meta y) (q4 y) (meta x) (q4 x)]))
    (check "few" [:two i] (q2 (few i)))
    (check "missing" :thrown (try (q1 (few i)) (catch Throwable _ :thrown)))))
(check "tests of reify" [true true true false] [(satisfies? Q (made 1)) (satisfies? P (reify clojure.lang.IDeref (deref [_] 1) Runnable (run [_]))) (instance? clojure.lang.IObj (made 1)) (instance? Runnable (made 1))])
(let [xs (mapv made (range 2000))]
  (System/gc)
  (check "after a collection" (mapv #(vector 5 %) (range 2000)) (mapv q5 xs)))
; A new class of the same name is another class.
(def old (->R 1 2))
(defn r? [x] (instance? R x))
(check "record" [true false] [(r? old) (r? {})])
(defrecord R [a b])
(defn r2? [x] (instance? R x))
(check "redefined" [false true] [(r2? old) (r2? (->R 1 2))])
(deftype Late [])
(defn runnable? [x] (instance? Runnable x))
(check "functions are Runnable" [true false] [(runnable? (fn [])) (runnable? (Late.))])
; Metadata of a reify form, without its position, belongs to the instance.
(defmacro marked [] (with-meta `(reify Q (~'q2 [~'_] :marked)) {:via :macro}))
(let [k 5]
  (check "metadata of the form" [{:a 5 :b 6} nil {:flag true} {:tag String} {:via :macro} {:c 1}]
         [(meta ^{:a k :b (inc k)} (reify Q (q2 [_] 1))) (meta (reify Q (q2 [_] 1))) (meta ^:flag (reify Q (q2 [_] 1)))
          (meta ^String (reify Q (q2 [_] 1))) (meta (marked)) (meta (with-meta ^:flag (reify Q (q2 [_] 1)) {:c 1}))])
  (check "with metadata" [:marked 5] [(q2 (marked)) (q2 ^{:a 1} (reify Q (q2 [_] k)))]))
; The runtime finds the methods of a type itself when a function needs them.
(deftype Whole [m] clojure.lang.IPersistentMap (valAt [_ k] (get m k)) (valAt [_ k d] (get m k d)) (count [_] (count m)) (seq [_] (seq m))
  (assoc [_ k v] (Whole. (assoc m k v))) (assocEx [_ k v] (Whole. (assoc m k v))) (without [_ k] (Whole. (dissoc m k)))
  (containsKey [_ k] (contains? m k)) (entryAt [_ k] (find m k)) (cons [_ e] (Whole. (conj m e))) (empty [_] (Whole. {}))
  (equiv [_ o] (= m (if (instance? Whole o) (.m ^Whole o) o))) (iterator [_] (.iterator ^Iterable m))
  clojure.lang.IFn (invoke [_ k] (get m k)) (invoke [_ k d] (get m k d)) (applyTo [_ args] (apply m args))
  clojure.lang.IMeta (meta [_] {:whole 1}) Object (toString [_] "whole") (hashCode [_] 7))
(dotimes [_ 3]
  (let [w (Whole. {:a 1})]
    (check "a map type" [1 :d 1 [[:a 1]] 2 0 true [:a 1] 2 0 true 1 :d 1 {:whole 1} "whole" 7 1]
           [(get w :a) (get w :x :d) (count w) (seq w) (count (assoc w :b 2)) (count (dissoc w :a)) (contains? w :a) (find w :a)
            (count (conj w [:c 3])) (count (empty w)) (= w {:a 1}) (w :a) (w :x :d) (apply w [:a]) (meta w) (str w) (.hashCode w) (:a w)])))
; The predicates answer for user types by their interfaces, as instance? does.
(deftype ASet [m] clojure.lang.IPersistentSet (contains [_ k] (contains? m k)) (count [_] (count m)) (seq [_] (seq m)) (get [_ k] (get m k)))
(deftype AVector [m] clojure.lang.IPersistentVector (nth [_ i] (nth m i)) (count [_] (count m)) (seq [_] (seq m)) (valAt [_ k] (get m k)) (valAt [_ k d] (get m k d))
  (containsKey [_ k] (contains? m k)) (entryAt [_ k] (find m k)))
(deftype Assoc [] clojure.lang.Associative (valAt [_ k] :v) (containsKey [_ k] (= k 1)) (entryAt [_ k] (when (= k 1) (clojure.lang.MapEntry. k :entry))))
(deftype AList [] clojure.lang.IPersistentList)
(deftype ASeq [] clojure.lang.ISeq (first [_] 1) (next [_] nil) (seq [this] this))
(deftype ASorted [] clojure.lang.Sorted)
(deftype AReversible [] clojure.lang.Reversible)
(defn user-values []
  (concat (values) [(Whole. {:a 1}) (ASet. #{1}) (AVector. [5]) (Assoc.) (AList.) (ASeq.) (ASorted.) (AReversible.)
                    (proxy [clojure.lang.IPersistentMap] []) (reify clojure.lang.Counted (count [_] 1))]))
(defmacro by-interface [& pairs]
  `(doseq [~'x (user-values)]
     ~@(for [[p c] (partition 2 pairs)]
         `(do (check (str '~p " of " (class ~'x)) (if (instance? ~c ~'x) [true true] [false false]) [(~p ~'x) (apply ~p [~'x])])
             (check (str '~p " as a condition of " (class ~'x)) (if (apply ~p [~'x]) [:yes :no :and true] [:no :yes false false])
                 [(if (~p ~'x) :yes :no) (if (not (~p ~'x)) :yes :no) (and (~p ~'x) :and) (if (or (instance? ~c ~'x) (~p ~'x)) true false)])))))
(dotimes [_ 3]
  (by-interface map? clojure.lang.IPersistentMap set? clojure.lang.IPersistentSet vector? clojure.lang.IPersistentVector
                list? clojure.lang.IPersistentList seq? clojure.lang.ISeq coll? clojure.lang.IPersistentCollection associative? clojure.lang.Associative
                sequential? clojure.lang.Sequential counted? clojure.lang.Counted sorted? clojure.lang.Sorted reversible? clojure.lang.Reversible ifn? clojure.lang.IFn))
(check "keys of user types" [[true false] [[1 :entry] nil] true [:a nil] true [0 5] false [true false]]
       [(mapv #(contains? (Assoc.) %) [1 2]) (mapv #(find (Assoc.) %) [1 2]) (contains? (Whole. {:a nil}) :a) (find (Whole. {:a nil}) :a)
        (contains? (AVector. [5]) 0) (find (AVector. [5]) 0) (contains? (Whole. {}) :a) (mapv #(contains? (ASet. #{1}) %) [1 2])])
; A proxy finds its own methods.
(let [p (proxy [clojure.lang.ILookup clojure.lang.IFn] [] (valAt ([k] [:proxy k]) ([k d] [:proxy k])) (invoke [x] [:called x]))]
  (check "proxy" [[:proxy :a] [:called 1]] [(get p :a) (p 1)]))
(deftype Full [m] clojure.lang.IPersistentSet (contains [_ k] (contains? m k)) (count [_] (count m)) (seq [_] (seq m)) (get [_ k] (get m k))
  (cons [_ x] (Full. (conj m x))) (disjoin [_ x] (Full. (disj m x))) (empty [_] (Full. #{})) (equiv [_ o] (= m o)))
(require '[clojure.set :as set])
(let [s (Full. #{1 2 3})]
  (check "a set type" [[2 3] [3] true [1] [2 3] {:a 1}]
         [(sort (seq (disj s 1))) (seq (disj s 1 2)) (set/subset? #{1} s) (seq (set/intersection #{1 9} s)) (sort (seq (set/difference s #{1}))) (select-keys (Whole. {:a 1 :b 2}) [:a])]))
(check "an empty queue" [clojure.lang.PersistentQueue 0 {:m 1}] (let [q (empty (with-meta (conj clojure.lang.PersistentQueue/EMPTY 1) {:m 1}))] [(class q) (count q) (meta q)]))
(check "a ref calls what it holds" [2 3] [((ref inc) 1) (apply (ref +) [1 2])])
(defprotocol Ext (ext [x]))
(check "extends?" [false false] [(extends? Ext String) (extends? Ext Whole)])
(extend-type String Ext (ext [_] 1))
(check "extends? later" [true false true] [(extends? Ext String) (extends? Ext Whole) (extends? Q (class (made 1)))])
; Multimethods on classes and derived names.
(defmulti by-class class)
(defmethod by-class Number [_] :number) (defmethod by-class java.util.Map [_] :map) (defmethod by-class :default [_] :default)
(check "by class" [:number :number :map :map :default :default] (mapv by-class [1 1.5 {} (sorted-map) "s" nil]))
(defmethod by-class String [_] :string)
(defmethod by-class clojure.lang.Counted [_] :counted)
(prefer-method by-class java.util.Map clojure.lang.Counted)
(check "preferred" [:map :counted :string] (mapv by-class [{} [1] "s"]))
(remove-method by-class String)
(check "removed" :default (by-class "s"))
(defmethod by-class String [_] :string)
(defmulti by-value identity)
(defmethod by-value 1 [_] :one) (defmethod by-value [1 2] [_] :pair) (defmethod by-value "a" [_] :a) (defmethod by-value nil [_] :nil) (defmethod by-value :default [x] [:other x])
(dotimes [_ 3]
  (check "by value" [:one :pair :a :nil [:other 2] [:other :k] [:other [1]]] (mapv by-value [1 (vec (list 1 2)) (str "a") nil 2 :k [1]])))
(check "later method" [:string :default] (mapv by-class ["s" nil]))
(def family (make-hierarchy))
(defmulti by-kind :kind :hierarchy #'family)
(defmethod by-kind :base [_] :base) (defmethod by-kind :default [_] :none)
(check "not derived" :none (by-kind {:kind :leaf}))
(alter-var-root #'family derive :leaf :base)
(check "derived" :base (by-kind {:kind :leaf}))
(check "isa?" [true false true true false] [(isa? String Object) (isa? Object String) (isa? Long Number) (isa? [String Long] [Object Number]) (isa? :a :b)])
(check "class" [nil String (class "x") R] [(class nil) (class "s") String (class (->R 1 2))])
(check "type" [:t Long nil] [(type (with-meta [] {:type :t})) (type 1) (type nil)])
(with-redefs [list? (constantly :redefined) coll? (fn [_] :redefined)]
  (check "redefinition" [:redefined :redefined] [(list? 1) (coll? 1)]))
(check "restored" [false true] [(list? 1) (coll? [])])
; More classes than a site has places for, in different orders.
(defprotocol Many (many [x]))
(defmacro classes-of [n] `(do ~@(for [i (range n)] `(deftype ~(symbol (str "Many" i)) [] Many (many [~'_] ~i)))
                              (def ~'all-many [~@(for [i (range n)] `(new ~(symbol (str "Many" i))))])))
(classes-of 150)
(dotimes [_ 3]
  (check "many classes" (vec (range 150)) (mapv many all-many))
  (check "in reverse" (reverse (range 150)) (map many (reverse all-many)))
  (check "alternating" true (every? true? (for [i (range 0 150 7) j (range 0 150 11)] (= [i j i j] [(many (all-many i)) (many (all-many j)) (many (all-many i)) (many (all-many j))]))))
  (check "one class of many" [75] (keep-indexed (fn [i x] (when (instance? Many75 x) i)) all-many)))
; Functions of clojure.core, keywords and maps that a local holds.
(defn call-1 [f x] (f x))
(defn call-2 [f x y] (f x y))
(let [big Long/MAX_VALUE small 4611686018427387903 fails (fn [f & xs] (try (apply f xs) (catch Throwable e (class e))))]
  (check "held arithmetic" [3 -1 4 2 5 -5] [(call-2 + 1 2) (call-2 - 1 2) (call-1 inc 3) (call-1 dec 3) (call-1 + 5) (call-1 - 5)])
  (check "past the small integers" [4611686018427387904 -4611686018427387905 4611686018427387904 -4611686018427387905 9223372036854775806]
         [(call-1 inc small) (call-2 - (- (- small) 1) 1) (call-2 + small 1) (call-1 dec (- (- small) 1)) (call-2 + small small)])
  (check "overflow" [ArithmeticException ArithmeticException ArithmeticException 9223372036854775808N 9223372036854775808N Long/MIN_VALUE Long/MIN_VALUE]
         [(fails + big 1) (fails inc big) (fails - (- big) 2) (call-1 inc' big) (call-2 +' big 1) (call-1 unchecked-inc big) (call-2 unchecked-add big 1)])
  (check "other numbers" [3.5 3/2 3N 1.0] [(call-2 + 1 2.5) (call-2 + 1 1/2) (call-2 + 1 2N) (call-1 dec 2.0)])
  (check "wrong arguments" [ClassCastException NullPointerException] [(fails + 1 "a") (fails inc nil)])
  (check "held lookups" [1 nil :d :d 1 nil :d nil 2 :d]
         [(call-1 :a {:a 1}) (call-1 :b {:a 1}) (call-2 :b {:a 1} :d) (call-2 :b nil :d) (call-1 {:a 1} :a) (call-1 {:a 1} :b) (call-2 {:a 1} :b :d)
          (call-1 :a 5) (call-1 (into {} (map (juxt identity inc)) (range 50)) 1) (call-2 :z (transient {:a 1}) :d)])
  (check "transient lookups" [1 nil :x 7 true] (let [t (transient {:a 1}) s (transient #{:x}) v (transient [7])]
                                                 [(call-1 t :a) (call-1 t :b) (get s :x) (call-1 v 0) (do (persistent! t) (= IllegalAccessError (fails get t :a)))]))
  (check "arity" true (every? #{clojure.lang.ArityException IllegalArgumentException} [(fails :a) (fails :a {} 1 2) (fails {} 1 2 3)])))
; More classes than a class test has places for.
(defmacro forms-of [n] `[~@(for [i (range n)] (if (even? i) `(reify Many (many [~'_] ~i)) `(reify java.util.Comparator (compare [~'_ a# b#] ~i))))])
(let [forms (forms-of 120)]
  (dotimes [_ 3] (check "tests of many forms" (map even? (range 120)) (map (fn [x] (instance? user.Many x)) forms))))
; Threads fill the same sites while a protocol changes.
(defprotocol Busy (busy [x]))
(extend-protocol Busy Object (busy [_] :o))
(let [stop (atom false) xs [1 "s" [] {} :k '(1) inc (->R 1 2) (made 1)] seen (atom #{})
      ts (doall (for [_ (range 6)] (future (loop [n 0] (doseq [x xs] (swap! seen conj (busy x)) (when-not (instance? Object x) (throw (Exception. "class"))))
                                        (if @stop n (recur (inc n)))))))]
  (dotimes [i 60] (extend Object Busy {:busy (fn [_] i)}) (Thread/sleep 1))
  (reset! stop true)
  (doseq [t ts] (check "ran" true (pos? @t)))
  (check "last one wins" (vec (repeat 9 59)) (mapv busy xs))
  (check "only valid methods" #{} (reduce disj @seen (cons :o (range 60)))))
;; Functions that only ask for types, and conditions with them.
(defrecord Failure [error])
(defn failure? [x] (instance? Failure x))
(defn named? [x] (or (keyword? x) (symbol? x)))
(defn good [x] (when (not (failure? x)) x))
(defn kind-of [x] (cond (failure? x) :failure (named? x) :named (map? x) :map (nil? x) :nil :else :other))
(defn count-kinds [xs] (loop [xs (seq xs) n 0] (if xs (recur (next xs) (if (or (failure? (first xs)) (named? (first xs))) (inc n) n)) n)))
(dotimes [_ 3]
  (check "kinds" [:failure :named :named :map :nil :other :other :map] (mapv kind-of [(->Failure 1) :a 'b {} nil 1 "s" (Whole. {})]))
  (check "good" [nil :a nil 0] (mapv good [(->Failure 1) :a nil 0]))
  (check "counts" 3 (count-kinds [(->Failure 1) 2 :a "x" nil 'b (Whole. {})])))
(check "other functions" [:named :map :named :failure]
       [(with-redefs [failure? (fn [_] false) named? (fn [_] true)] (kind-of 1)) (with-redefs [map? (fn [_] true)] (kind-of 1))
        (with-redefs [keyword? (fn [x] (= x 1))] (kind-of 1)) (with-redefs [failure? number?] (kind-of 1))])
(check "itself again" [:other :named] [(kind-of 1) (kind-of :a)])
;; Conditions that go to their branches without a boolean in between.
(deftype Any [x] Object (equals [_ o] (or (= o :any) (= o "any") (= o 5))) (hashCode [_] 1) clojure.lang.IPersistentCollection (equiv [_ o] (or (= o :any) (= o "any") (= o 5))) (count [_] 0) (cons [this _] this) (empty [this] this) (seq [_] nil))
(defmacro both-ways [args & tests]
  `(let [value# (fn ~args [~@tests]) branch# (fn ~args [~@(for [t tests] `(if ~t true false))]) negated# (fn ~args [~@(for [t tests] `(if (not ~t) false true))])
         when# (fn ~args [~@(for [t tests] `(loop [i# 0] (if (and (< i# 2) ~t) (recur (inc i#)) (= i# 2))))])]
     (fn ~args (let [v# (mapv boolean (value# ~@args))] (check ["conditions" ~@args] [v# v# v#] [(branch# ~@args) (negated# ~@args) (when# ~@args)]) v#))))
(def tests (both-ways [x y] (string? x) (keyword? x) (symbol? x) (map? x) (set? x) (char? x) (vector? x) (number? x) (seq? x) (reduced? x)
                      (= x y) (not= x y) (= x :any) (= :any x) (not= x :any) (= x "any") (= "any" x) (not= "any" x) (= x 5) (= nil x) (= x 1.5)))
(let [items (concat [(Any. 1) (Whole. {:a 1}) (Full. #{1}) (->Failure 1) :any "any" "other" "a longer text than sixteen bytes" 5 5N 5.0 1.5 1/2 2M \a 'any (reduced 1) ##NaN [1] '(1) (map inc [0]) (range 1 2) (first {1 2}) #{:any} {:any 1} (object-array 1) nil true false])
      by-hand (fn [x y] (mapv boolean [(apply string? [x]) (apply keyword? [x]) (apply symbol? [x]) (apply map? [x]) (apply set? [x]) (apply char? [x]) (apply vector? [x]) (apply number? [x]) (apply seq? [x]) (apply reduced? [x])
                                       (apply = [x y]) (apply not= [x y]) (apply = [x :any]) (apply = [:any x]) (apply not= [x :any]) (apply = [x "any"]) (apply = ["any" x]) (apply not= ["any" x]) (apply = [x 5]) (apply = [nil x]) (apply = [x 1.5])]))]
  (doseq [x items y items] (check "by hand" (by-hand x y) (tests x y))))
(defn empty-name? [x] (if (not (string? x)) :no-text (if (= x "") :empty :text)))
(check "conditions again" [[:no-text :empty :text] [:text :empty :text] [:no-text :no-text :no-text]]
       [(mapv empty-name? [1 "" "a"]) (with-redefs [string? (constantly true)] (mapv empty-name? [1 "" "a"])) (with-redefs [not (constantly true)] (mapv empty-name? [1 "" "a"]))])
(deftype Same [x] Object (equals [_ o] false) (hashCode [_] 1))
(check "a collection on the right" [true true true false false false false true]
       [(= :any (Any. 1)) (= "any" (Any. 1)) (= 5 (Any. 1)) (= nil (Any. 1)) (= [1] (Any. 1)) (= {} (Any. 1)) (= (Same. 1) (Any. 1)) (= (Any. 1) :any)])
;; A Var may hold a class that has the name of the Var.
(def MapEntry clojure.lang.MapEntry)
(assert (= #'MapEntry (resolve 'MapEntry) (get (ns-publics *ns*) 'MapEntry)))
(deftype Own [])
(assert (and (class? (resolve 'Own)) (not (contains? (ns-publics *ns*) 'Own))))
(println "Types OK")
(shutdown-agents)
