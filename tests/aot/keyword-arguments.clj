;; The map of keyword arguments has the class and the order that it has on
;; the JVM, and later duplicates win at the place of the first one.
(ns keyword-arguments)
(defn outcome [f & args] (try (apply f args) (catch Throwable e (class e))))
(defmacro check [expected form]
  `(let [x# ~form] (when-not (= ~expected x#) (throw (ex-info "Wrong result" {:form '~form :result x#})))))
(defn f [& {:keys [a] :as m}] [a m (vec (keys m))])
(defn array? [m] (instance? clojure.lang.PersistentArrayMap m))

(dotimes [_ 20]
  (check [2 {:z 1 :a 2 :q 3 :b 4} [:z :a :q :b]] (f :z 1 :a 2 :q 3 :b 4))
  (check [2 {:a 2 :b 3} [:a :b]] (f :a 1 :b 3 :a 2))
  (check [5 {:a 5 :b 2} [:a :b]] (f :a 1 {:b 2 :a 5}))
  (check [1 {:a 1 :c 2} [:a :c]] (f {:a 1 :c 2}))
  (check [1 {:a 1 :b 2} [:a :b]] (f :a 1 [:b 2]))
  (check [1 {:a 1} [:a]] (f :a 1 nil))
  (check [nil nil []] (f))
  (check [nil nil []] (f nil))
  (check [3 {:a 3} [:a]] (apply f (lazy-seq (cons :a (lazy-seq (cons 3 nil))))))
  (check true (array? (second (f :z 1 :a 2)))))
(check [IllegalArgumentException IllegalArgumentException IllegalArgumentException]
       [(outcome f :a 1 :b) (outcome f :a) (outcome f :a 1 [:b 2 3])])
(check clojure.lang.ExceptionInfo (outcome f :a 1 (lazy-seq (throw (ex-info "lazy" {})))))
(let [[_ m ks] (apply f (concat (mapcat (fn [i] [i i]) (range 9)) [{3 :x 10 :y}]))]
  (check [0 1 2 3 4 5 6 7 8 10] ks) (check :x (m 3)) (check true (array? m)))

(defn both [x & [y {:keys [z] :or {z 9} :as o} & more]] [x y z o more])
(check [[1 nil 9 nil nil] [1 2 3 {:z 3} nil] [1 2 4 {:z 4} [5]]] [(both 1) (both 1 2 {:z 3}) (both 1 2 {:z 4} 5)])
(check [1 [2 3] 7] (let [{[p & ps] :v {:keys [q]} :w} {:v [1 2 3] :w '(:q 7)}] [p ps q]))
(check [{:a 1 :b 2} {} 5] (map seq-to-map-for-destructuring ['(:a 1 :b 2) nil '(5)]))
;; Destructuring does not depend on functions that a program can redefine.
(check [1 {:a 1 :b 2} [:a :b]] (with-redefs [hash-map (fn [& _] :bad) merge (fn [& _] :bad)] (f :a 1 :b 2)))
(println "Keyword arguments OK")
