;; Protocol calls from compiled code: one class, several classes, instances
;; with methods of their own, and changes to a protocol while it is in use.
(defn check [what expected actual]
  (when-not (= expected actual) (throw (ex-info (str what) {:expected expected :actual actual}))))
(defprotocol P (one [x]) (two [x a]) (three [x a b]) (more [x a b c]))
(defrecord R [a] P (one [_] [:r a]) (two [_ b] [:r a b]) (three [_ b c] [:r a b c]) (more [_ b c d] [:r a b c d]))
(deftype T [a] P (one [_] [:t a]) (two [_ b] [:t a b]) (three [_ b c] [:t a b c]) (more [_ b c d] [:t a b c d]))
(defn all [x] [(one x) (two x 1) (three x 1 2) (more x 1 2 3)])
(dotimes [_ 3]
  (check "record" [[:r 0] [:r 0 1] [:r 0 1 2] [:r 0 1 2 3]] (all (->R 0)))
  (check "type" [[:t 0] [:t 0 1] [:t 0 1 2] [:t 0 1 2 3]] (all (->T 0)))
  (check "with a field more" [:r 0] (one (assoc (->R 0) :z 1)))
  (check "with metadata" [:r 0] (one (with-meta (->R 0) {:z 1}))))
;; Each evaluation closes over other values
(defn made [n] (reify P (one [_] [:reify n]) (two [_ b] [:reify n b])))
(check "reify" (mapv #(vector :reify %) (range 50)) (mapv one (mapv made (range 50))))
(defn other [n] (reify P (one [_] [:other n])))
(check "two kinds of reify" [[:reify 1] [:other 2] [:reify 3]] (mapv one [(made 1) (other 2) (made 3)]))
(check "missing method" :none (try (two (other 1) 2) (catch AbstractMethodError e :none) (catch IllegalArgumentException e :none)))
;; More classes than a table has room for
(defmacro classes [n]
  `(do ~@(for [i (range n)] `(defrecord ~(symbol (str "C" i)) [~'v] P (~'one [~'_] [~i ~'v])))
       (def ~'makers ~(vec (for [i (range n)] (symbol (str "->C" i)))))))
(classes 40)
(dotimes [_ 5]
  (check "many classes" (mapv #(vector % (* 2 %)) (range 40)) (mapv one (map-indexed (fn [i f] (f (* 2 i))) makers))))
;; Values that are no instances
(extend-protocol P
  nil (one [_] :nil) Object (one [x] [:object x]) String (one [x] [:string x]) Long (one [x] [:long x])
  clojure.lang.IPersistentVector (one [x] [:vector x]))
(dotimes [_ 3]
  (check "extended" [:nil [:string "a"] [:long 1] [:vector [1]] [:object :k] [:object 1.5] [:r 1] [:t 2]]
         (mapv one [nil "a" 1 [1] :k 1.5 (->R 1) (->T 2)])))
;; A change takes effect at call sites that have run
(defrecord Late [a])
(defn call [x] (try (one x) (catch IllegalArgumentException e :none)))
(check "from Object" [:object (->Late 1)] (call (->Late 1)))
(extend-type Late P (one [x] [:late (:a x)]))
(check "extended later" [:late 1] (call (->Late 1)))
(extend-type Late P (one [x] [:later (:a x)]))
(check "extended again" [:later 1] (call (->Late 1)))
;; Methods in metadata come before an extension, and after the class's own
(defprotocol M :extend-via-metadata true (meta-one [x]))
(defrecord Own [a] M (meta-one [_] :class))
(defrecord Extended [a])
(extend-type Extended M (meta-one [_] :extension))
(defn marked [x] (with-meta x {`meta-one (fn [_] :meta)}))
(dotimes [_ 3]
  (check "metadata" [:class :class :extension :meta :extension]
         (mapv meta-one [(->Own 1) (marked (->Own 1)) (->Extended 1) (marked (->Extended 1)) (->Extended 2)])))
(check "throws" "boom" (try (one (reify P (one [_] (throw (Exception. "boom"))))) (catch Exception e (.getMessage e))))
(check "wrong arity" true (try (one (->R 1) 2) (catch clojure.lang.ArityException e true)))
;; Imported names, interfaces of built-in types, and the order of specificity
(ns kinds (:import [clojure.lang IPersistentCollection IPersistentMap]))
(defprotocol Kind (kind [x]))
(extend-protocol Kind
  IPersistentCollection (kind [_] :coll) IPersistentMap (kind [_] :map)
  clojure.lang.Named (kind [_] :named) Number (kind [_] :number) Long (kind [_] :long) Object (kind [_] :object))
(defrecord Row [a])
(dotimes [_ 3]
  (user/check "kinds" [:coll :coll :coll :coll :coll :coll :map :map :map :named :named :long :number :object]
              (mapv kind [[1] '(1) #{1} (range 3) (map inc [1]) (cons 1 nil) {} (zipmap (range 20) (range)) (->Row 1) :a 'a 1 1.5 "s"])))
(defprotocol Wide (wide [x]))
(extend clojure.lang.Associative Wide {:wide (fn [_] :associative)})
(extend clojure.lang.IPersistentCollection Wide {:wide (fn [_] :coll)})
(user/check "specific" [:associative :associative :coll] (mapv wide [[1] {} #{}]))
;; A call site of a protocol function remembers the method for a class.
(defprotocol Counted (tally [x] [x k] [x a b c d e]) (naming [x]))
(deftype One [v] Counted (tally [_] v) (tally [_ k] (+ v k)) (tally [_ a b c d e] [v a b c d e]) (naming [x] (str "one" (tally x))))
(defrecord Two [v] Counted (tally [_] (* 2 v)) (tally [_ k] (* k v)) (tally [_ a b c d e] [e d c b a v]) (naming [_] "two"))
(deftype Three [v])
(defn tally-at [x] (tally x))
(defn tally-more [x k] [(tally x k) (tally x k 2 3 4 5)])
(defn fails [f] (try (f) (catch Throwable e (class e))))
(dotimes [_ 3]
  (assert (= [1 1 1 4 1 4] (mapv tally-at [(One. 1) (One. 1) (One. 1) (Two. 2) (One. 1) (Two. 2)])))
  (assert (= [[3 [1 2 2 3 4 5]] [4 [5 4 3 2 2 2]]] (mapv #(tally-more % 2) [(One. 1) (Two. 2)])))
  (assert (= ["one7" "two"] (mapv naming [(One. 7) (Two. 1)]))))
(assert (= IllegalArgumentException (fails #(tally-at (Three. 1)))))
(assert (= IllegalArgumentException (fails #(tally-at "text"))))
(assert (= IllegalArgumentException (fails #(tally-at nil))))
(extend-protocol Counted Three (tally ([x] (.-v ^Three x)) ([x k] k)) String (tally ([x] (count x)) ([x k] k)) nil (tally ([_] :nil) ([_ k] k)))
(assert (= [9 9 4 :nil 1] (mapv tally-at [(Three. 9) (Three. 9) "text" nil (One. 1)])))
(extend-protocol Counted Three (tally ([x] :again) ([x k] k)))
(assert (= [:again :again] (mapv tally-at [(Three. 9) (Three. 9)])))
(assert (= [1 2 3] (mapv (fn [i] (tally-at (reify Counted (tally [_] i)))) [1 2 3])))
(assert (= [:other :other :again] (conj (with-redefs [tally (fn [x] :other)] (mapv tally-at [(Three. 5) "text"])) (tally-at (Three. 5)))))
(defn many [x f] (f x) (tally x))
(assert (= [1 1] [(many (One. 1) (fn [_] (extend-protocol Counted Long (tally ([x] 1) ([x k] 1))))) (tally-at 4)]))
(defmacro classes [n] `(do ~@(for [i (range n)] (let [t (symbol (str "Many" i))] `(do (deftype ~t [] Counted (tally [_#] ~i)))))
                          (def ~'many-of [~@(for [i (range n)] (list (symbol (str "->Many" i))))])))
(classes 40)
(let [xs many-of] (dotimes [_ 3] (assert (= (range 40) (map tally-at xs)))) (dotimes [_ 100] (assert (= 39 (tally-at (last xs))))))
(let [xs [(One. 1) (Two. 2) (One. 3)]]
  (assert (= (repeat 8 (repeat 500 8)) (doall (pmap (fn [_] (doall (repeatedly 500 #(reduce + (map tally-at xs))))) (range 8))))))
(defprotocol Marked :extend-via-metadata true (mark [x]))
(defrecord Plain [])
(defn mark-of [x] (mark x))
(assert (= [:meta :meta2] [(mark-of (with-meta (->Plain) {`mark (fn [_] :meta)})) (mark-of (with-meta [] {`mark (fn [_] :meta2)}))]))
;; Call sites that see values of the host, before and after more of them implement it.
(defprotocol Shown (shown [x] [x y]))
(extend-protocol Shown nil (shown ([_] :nil) ([_ y] [:nil y])) Long (shown ([x] [:long x]) ([x y] [:long x y]))
  clojure.lang.Keyword (shown ([x] [:key x]) ([x y] [:key x y])) clojure.lang.IPersistentVector (shown ([x] [:vec (count x)]) ([x y] [:vec y])))
(defn show-all [xs] (mapv (fn [x] (try (shown x) (catch IllegalArgumentException _ :none))) xs))
(def samples [nil 1 :a [1 2] "s" {:a 1} #{} '(1) 2.5 \a true 'x 1N])
(dotimes [_ 3] (assert (= [:nil [:long 1] [:key :a] [:vec 2] :none :none :none :none :none :none :none :none :none] (show-all samples))))
(extend-protocol Shown Object (shown ([_] :object) ([_ y] [:object y])) String (shown ([x] [:str x]) ([x y] [:str y])) clojure.lang.ISeq (shown [_] :seq))
(dotimes [_ 3] (assert (= [:nil [:long 1] [:key :a] [:vec 2] [:str "s"] :object :object :seq :object :object :object :object :object] (show-all samples))))
(assert (= [[:nil 1] [:str 2] [:object 3]] [(shown nil 1) (shown "a" 2) (shown 1.5 3)]))
;; A site that sees two kinds of instances in turn, then others, and new methods for them.
(defn in-turn [a b n] (loop [i 0 r []] (if (< i n) (recur (inc i) (conj r (tally (if (even? i) a b)))) (frequencies r))))
(let [own (reify Counted (tally [_] :own))]
  (dotimes [_ 40] (assert (= {1 5, 4 5} (in-turn (One. 1) (Two. 2) 10))))
  (dotimes [_ 40] (assert (= {:own 5, 4 5} (in-turn own (Two. 2) 10))))
  (extend-protocol Counted Three (tally ([x] :third) ([x k] k)))
  (dotimes [_ 40] (assert (= {:own 5, :third 5} (in-turn own (Three. 2) 10))))
  (extend-protocol Counted Three (tally ([x] :last) ([x k] k)))
  (dotimes [_ 40] (assert (= {1 5, :last 5} (in-turn (One. 1) (Three. 2) 10))) (assert (= {:last 5, :own 5} (in-turn (Three. 1) own 10)))))
(println "Protocols OK")
