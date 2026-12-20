;; Calls of instances that implement IFn: types, records and reify.
(defn check [want got] (when-not (= want got) (throw (ex-info "callable" {:want want :got got}))))
(defmacro thrown [& body] `(try (do ~@body :none) (catch Throwable e# (class e#))))
(deftype Adder [k ^:unsynchronized-mutable n]
  clojure.lang.IFn
  (invoke [_] k) (invoke [_ a] (set! n (inc n)) (+ k a)) (invoke [_ a b] (+ k a b)) (invoke [_ a b c] (+ k a b c)) (invoke [_ a b c d] [k a b c d])
  (applyTo [_ xs] [:applied k (vec xs)])
  clojure.lang.IDeref (deref [_] n))
(defrecord Scale [k] clojure.lang.IFn (invoke [_ a] (* k a)) (invoke [this a b] (* (:k this) a b)))
(deftype Plain [a])
(defrecord Data [a])
(defn call0 [f] (f)) (defn call1 [f a] (f a)) (defn call2 [f a b] (f a b)) (defn call3 [f a b c] (f a b c)) (defn call4 [f a b c d] (f a b c d))
(let [f (->Adder 10 0) r (->Scale 3) x (reify clojure.lang.IFn (invoke [_] :none) (invoke [_ a] [:x a]) (invoke [_ a b] [:x a b]))]
  (dotimes [_ 3000]
    (check [10 11 13 16 [10 1 2 3 4]] [(call0 f) (call1 f 1) (call2 f 1 2) (call3 f 1 2 3) (call4 f 1 2 3 4)])
    (check [6 24] [(call1 r 2) (call2 r 2 4)])
    (check [:none [:x 1] [:x 1 2]] [(call0 x) (call1 x 1) (call2 x 1 2)]))
  (check 3000 @f)
  (check [[11 12 13] [3 6 9] [[:x 1] [:x 2]]] [(mapv f [1 2 3]) (map r [1 2 3]) (mapv x [1 2])])
  (check [26 90 [11 12]] [(reduce f [1 2 3]) (reduce r [1 2 5]) (sort-by f [12 11])])
  (check [:applied 10 [1 2 3]] (apply f [1 2 3]))
  ; A call leaves the dynamic bindings and the exceptions of the method alone.
  (check ArithmeticException (thrown (call1 (reify clojure.lang.IFn (invoke [_ a] (/ a 0))) 1)))
  (check ClassCastException (thrown (call1 (->Scale :k) 2)))
  (check [ClassCastException ClassCastException] [(thrown (call1 (->Plain 1) 1)) (thrown (call1 (->Data 1) 1))])
  (check [true true] [(not= :none (thrown (call3 r 1 2 3))) (not= :none (thrown (call0 r)))]))
;; The methods of a class that is defined again are the new ones for new instances.
(def olds (->Scale 2))
(defrecord Scale [k] clojure.lang.IFn (invoke [_ a] [:new k a]))
(check [4 [:new 2 2]] [(call1 olds 2) (call1 (->Scale 2) 2)])
(println "Callable types OK")
