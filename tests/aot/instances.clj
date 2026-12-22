;; deref and meta of instances of a program's classes, and arrays for a few objects.
(defn check [want got] (when-not (= want got) (throw (ex-info "instances" {:want want :got got}))))
(defmacro thrown [& body] `(try (do ~@body) (catch Throwable e# [(class e#) (.getMessage e#)])))
(deftype Cell [^:volatile-mutable x m]
  clojure.lang.IDeref (deref [_] x)
  clojure.lang.IObj (meta [_] m) (withMeta [_ m] (Cell. x m))
  clojure.lang.IFn (invoke [_ v] (set! x v) v))
(deftype Twice [c] clojure.lang.IDeref (deref [this] [@c @c]) clojure.lang.IMeta (meta [this] {:of (meta c)}))
(deftype Fails [] clojure.lang.IDeref (deref [_] (throw (ex-info "no value" {}))) clojure.lang.IMeta (meta [_] (throw (ex-info "no meta" {}))))
(defrecord Both [a] clojure.lang.IDeref (deref [_] [:both a]))
(defn look [x] @x)
(defn about [x] (meta x))
(defn safe [x] (try [@x (meta x)] (catch clojure.lang.ExceptionInfo e (.getMessage e))))
(let [c (Cell. 1 {:m 1}) t (Twice. c) r (reify clojure.lang.IDeref (deref [_] :reified)) b (with-meta (->Both 5) {:k 1})]
  (dotimes [i 5000]
    (c i)
    (check [i [i i] :reified [:both 5]] [(look c) (look t) (look r) (look b)])
    (check [{:m 1} {:of {:m 1}} {:k 1}] [(about c) (about t) (about b)])
    (check ["no value" [i {:m 1}]] [(safe (Fails.)) (safe c)]))
  (check [7 8 [:x] 9] [(look (atom 7)) (look (volatile! 8)) (look (delay [:x])) (look (ref 9))])
  (check [[clojure.lang.ExceptionInfo "no value"] [clojure.lang.ExceptionInfo "no meta"]] [(thrown (look (Fails.))) (thrown (about (Fails.)))])
  (check {:n 2} (about (with-meta c {:n 2})))
  (check [nil nil] [(about 1) (about "a")])
  (check ClassCastException (first (thrown (look 1)))))
;; A binding of the thread that calls, and one that the method makes.
(def ^:dynamic *here* :root)
(deftype Here [] clojure.lang.IDeref (deref [_] (binding [*here* [*here*]] *here*)))
(check [[:root] [:bound] :root] [(look (Here.)) (binding [*here* :bound] (look (Here.))) *here*])
(check (repeat 8 1000) (mapv deref (mapv (fn [_] (future (let [c (Cell. 0 nil)] (dotimes [_ 1000] (c (inc (look c)))) (look c)))) (range 8))))
;; Arrays.
(defn objects [n] (object-array n))
(defn filled [n] (let [a (object-array n)] (dotimes [i n] (aset a i (str i))) a))
(dotimes [_ 300]
  (doseq [n [0 1 2 11 12 13 40 200]]
    (check [n (vec (repeat n nil)) (mapv str (range n))] [(alength (objects n)) (vec (objects n)) (vec (filled n))])))
(check [[1 2] [] [\a] [[:k 1]]] (mapv #(vec (objects %)) [[1 2] nil "a" {:k 1}]))
(check [3 true] [(alength (objects 3.7)) (instance? (Class/forName "[Ljava.lang.Object;") (objects 2))])
(check [NegativeArraySizeException "-1"] (thrown (objects -1)))
(check IllegalArgumentException (first (thrown (objects :a))))
;; The JVM has inlined object-array, so it does not see another definition.
(when (find-ns 'spool.host)
  (check [[:mine 3] 3] [(with-redefs [object-array (fn [n] [:mine n])] (objects 3)) (alength (objects 3))]))
(let [a (objects 2) b (aclone ^objects a)] (aset ^objects a 0 :x) (check [[:x nil] [nil nil]] [(vec a) (vec b)]))
;; Arrays survive a collection with what they hold.
(let [kept (mapv (fn [i] (doto ^objects (objects 3) (aset 1 [i (str i)]))) (range 20000))]
  (dotimes [_ 200000] (objects 5))
  (check true (every? (fn [i] (= [nil [i (str i)] nil] (vec (kept i)))) (range 20000))))
(shutdown-agents)
(println "Instances OK")
