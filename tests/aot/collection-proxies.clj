;; Proxies of the abstract collections of clojure.lang, bean, and the equality of dates.
;; The JVM gives the same answers.
(require 'clojure.instant)
(defn thrown [f] (try (f) nil (catch Throwable e (class e))))

(defn map-proxy [m]
  (proxy [clojure.lang.APersistentMap] []
    (iterator [] (.iterator ^Iterable m)) (containsKey [k] (contains? m k)) (entryAt [k] (find m k))
    (valAt ([k] (get m k)) ([k d] (get m k d))) (cons [x] (conj m x)) (assoc [k v] (assoc m k v))
    (without [k] (dissoc m k)) (count [] (count m)) (seq [] (seq m))))
(let [m {:a 1 :b 2} ^java.util.Map p (map-proxy m)]
  (assert (= p m)) (assert (= m p)) (assert (= p (map-proxy m))) (assert (not= p {:a 1})) (assert (not= {:a 1 :b 3} p))
  (assert (= (hash p) (hash m))) (assert (= (.hashCode p) (.hashCode m))) (assert (= 5 (get {m 5} p) (get {p 5} m)))
  (assert (= [1 4 1 [1 2]] [(p :a) (p :c 4) (apply p [:a]) (map p [:a :b])]))
  (assert (= clojure.lang.ArityException (thrown #(p)) (thrown #(p 1 2 3))))
  (assert (= ["{:a 1, :b 2}" #{:a :b} [1 2] 2 false 1 7] [(str p) (.keySet p) (vec (.values p)) (.size p) (.isEmpty p) (.get p :a) (.getOrDefault p :z 7)]))
  (assert (= UnsupportedOperationException (thrown #(.put p 1 2)) (thrown #(.clear p)))))

(let [s (proxy [clojure.lang.ASeq] [] (first [] 1) (next [] (seq [2 3])) (withMeta [m] this))]
  (assert (= s [1 2 3])) (assert (= [1 2 3] s)) (assert (= (hash s) (hash [1 2 3])))
  (assert (= [3 '(2 3) '(0 1 2 3) 6 2 "(1 2 3)"] [(count s) (rest s) (conj s 0) (reduce + s) (nth s 1) (str s)])))

(let [v (proxy [clojure.lang.APersistentVector] []
          (count [] 3) (nth ([i] (if (< -1 i 3) (* i 10) (throw (IndexOutOfBoundsException.)))) ([i d] (if (< -1 i 3) (* i 10) d)))
          (cons [x] [0 10 20 x]) (assocN [i x] (assoc [0 10 20] i x)) (empty [] []) (pop [] [0 10]))]
  (assert (= v [0 10 20])) (assert (= [0 10 20] v)) (assert (= (hash v) (hash [0 10 20])))
  (assert (= [10 10 :d 20 '(0 10 20) '(20 10 0) 20 [5 10 20] 30 [1 10]]
             [(v 1) (get v 1) (get v 9 :d) (nth v 2) (seq v) (rseq v) (peek v) (assoc v 0 5) (reduce + v) (find v 1)]))
  (assert (= IndexOutOfBoundsException (thrown #(v 5)))))

(let [f (proxy [clojure.lang.AFn] [] (invoke ([] 0) ([a b] [a b])))]
  (assert (= [0 [1 2] 0] [(f) (apply f [1 2]) (.call ^Callable f)])))

(let [c (get-proxy-class Object) p (construct-proxy c)]
  (assert (= c (class p)))
  (assert (= "chain" (str (-> p (init-proxy {}) (update-proxy {"toString" (fn [_] "chain")}))))))

;; bean
(let [b (bean (java.util.Date. 86400000))]
  (assert (= [86400000 java.util.Date 86400000 nil :none] [(:time b) (:class b) (b :time) (:nothing b) (get b :nothing :none)]))
  (assert (= #{:day :date :time :month :seconds :year :class :timezoneOffset :hours :minutes} (set (keys b)))))
(assert (= {:class Object} (bean (Object.))))
(assert (= {:path "/b/c" :name "c" :parent "/b" :absolute true} (select-keys (bean (java.io.File. "/b/c")) [:path :name :parent :absolute])))
(assert (= NullPointerException (thrown #(bean nil))))

;; Dates
(defn as [f s] (binding [*data-readers* {'inst f}] (read-string s)))
(let [at #(as clojure.instant/read-instant-calendar (str "#inst \"2010-11-12T13:14:15.666" % "\""))]
  (assert (= (at "-06:00") (at "-06:00")))
  (assert (= (hash (at "-06:00")) (hash (at "-06:00"))))
  (assert (not= (at "-06:00") (at "-05:00"))))
(let [at #(as clojure.instant/read-instant-timestamp (str "#inst \"2010-11-12T13:14:15." % "\""))
      a (at "123456789") b (at "123") d (java.util.Date. (.getTime ^java.util.Date b))]
  (assert (= [true false 1 -1 true false] [(= a (at "123456789")) (= a b) (compare a b) (compare b a) (= d b) (= b d)])))

(defrecord Pair [k v] java.util.Map$Entry (getKey [_] k) (getValue [_] v))
(assert (= {:a 1 :b 5} (conj {:a 1} (->Pair :b 5))))
(assert (= (->Pair 1 5) (conj (->Pair 1 2) (->Pair :v 5))))

;; Method values with parameters by :param-tags
(assert (= [Float [1.5] [1.0 2.0]] [(class (^[float] Math/abs 1.5)) (map ^[double] Math/abs [-1.5]) (map ^[double] Math/abs [1 2.0])]))
(assert (re-find #"expected 1 arguments, but received 3"
                 (try (eval '(^[long] Math/abs -1 -2 -3)) (catch Throwable e (ex-message (ex-cause e))))))
(assert (= "" (let [e (java.io.StringWriter.)] (binding [*err* e *warn-on-reflection* true] (eval '(Long. (case 1 1 1)))) (str e))))
;; Our maps and sets compared with others.
(deftype AMap [m] java.util.Map (size [_] (count m)) (containsKey [_ k] (contains? m k)) (get [_ k] (get m k)))
(deftype ASet [m] java.util.Set (size [_] (count m)) (contains [_ k] (contains? m k)) (iterator [_] (.iterator ^Iterable m)))
(let [m {:a 1 :b nil}]
  (assert (= [true true false false true] [(= m (AMap. m)) (= (AMap. m) m) (= m (AMap. {:a 1 :b 2})) (= m (AMap. {:a 1 :c nil})) (= [m] [(AMap. m)])]))
  (assert (= [true true false false] [(= #{1} (ASet. #{1})) (= (ASet. #{1}) #{1}) (= #{1} (ASet. #{2})) (= #{1} (ASet. #{1 2}))])))
(let [f (proxy [clojure.lang.AFn] [] (invoke ([] 0) ([a] [a]) ([a b] [a b])))]
  (assert (= [[1 2] [1] 0] [(apply f [1 2]) (.applyTo f '(1)) (apply f [])])))
(assert (= [[2] [1 2] -1] [(.subList [1 2 3] 1 2) (.subList '(1 2 3) 0 2) (.compareTo [1 2] [1 3])]))
(println "Collection proxies OK")
