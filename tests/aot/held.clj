;; deref and meta of instances of a program's classes, at call sites that see
;; one class, several, and ones without the method.
(ns held)
(defn outcome [f & args] (try (apply f args) (catch Throwable e (class e))))
(defmacro check [expected form]
  `(let [x# ~form] (when-not (= ~expected x#) (throw (ex-info "Wrong result" {:form '~form :result x#})))))

(defprotocol Other (other [this]))
(deftype Cell [v] clojure.lang.IDeref (deref [_] v))
(deftype Counter [^:volatile-mutable n] clojure.lang.IDeref (deref [_] (set! n (inc n)) n))
(deftype Broken [] clojure.lang.IDeref (deref [_] (throw (ex-info "broken" {}))))
(deftype Plain [v])
(defrecord Held [v] clojure.lang.IDeref (deref [_] [:held v]))
(defrecord Bare [v])
(deftype Tagged [m] clojure.lang.IObj (meta [_] m) (withMeta [_ m] (Tagged. m)))
(definterface Reads (deref []))
(deftype Fake [v] Reads (deref [_] v))

(defn one [x] @x)
(dotimes [i 50] (check i (one (Cell. i))))
(defn many [x] @x)
(defn reified [v] (reify clojure.lang.IDeref (deref [_] [:reified v])))
(let [c (Counter. 0) d (delay :late) r (ref 5) f (future 6)]
  (dotimes [i 50]
    (check [i [:held i] [:reified i] i i :late 5 6 (inc i)]
           (mapv many [(Cell. i) (Held. i) (reified i) (atom i) (volatile! i) d r f c]))
    (check [clojure.lang.ExceptionInfo NullPointerException ClassCastException ClassCastException ClassCastException ClassCastException]
           (mapv #(outcome many %) [(Broken.) nil (Plain. 1) (Bare. 1) (Fake. 2) 7]))
    (check :reduced (many (reduced :reduced))) (check one (many #'one))))

(defn about [x] (meta x))
(dotimes [i 50]
  (check [{:i i} {:a 1} nil nil {:r i} nil {:v 1} nil nil nil]
         (mapv about [(Tagged. {:i i}) (with-meta (Tagged. nil) {:a 1}) (Tagged. nil) (Plain. 1)
                      (with-meta (Bare. 1) {:r i}) (Bare. 1) (with-meta [1] {:v 1}) "text" 5 nil]))
  (check {:x i} (about (with-meta (reify Other (other [_] 1)) {:x i}))))
(dotimes [i 50] (check {:only i} (about (Tagged. {:only i}))))
;; A program can redefine both.
(check [:mine :mine] (with-redefs [deref (fn [_] :mine) meta (fn [_] :mine)] [(one (Cell. 1)) (about (Tagged. {}))]))
(check [1 {}] [(one (Cell. 1)) (about (Tagged. {}))])
(println "Held OK")
(shutdown-agents)
