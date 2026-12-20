;; Recursion that is too deep throws a StackOverflowError that a program can
;; catch, again and again, in every kind of thread, and in the runtime's own
;; recursive functions as well.
(require 'clojure.walk)
;; Make gives its children the largest stack there is, 64 MB on macOS.
(def deep-enough 4000000)
(defn down [x] (inc (down x)))
(defn nest [n] (reduce (fn [a _] (vector a)) 1 (range n)))
(defn nested-map [n] (reduce (fn [a _] {:a a}) 1 (range n)))
(defprotocol Deep (deep [x]))
(deftype Thing [] Deep (deep [x] (inc (deep x))))
(defmulti multi identity)
(defmethod multi :default [x] (inc (multi x)))
(defmacro overflows [e]
  `(assert (= :overflow (try ~e :none (catch StackOverflowError e# :overflow))) (pr-str '~e)))
(overflows (down 1))
(assert (= StackOverflowError (try (down 1) (catch Throwable e (class e)))))
(overflows (= (nest deep-enough) (nest deep-enough)))
(overflows (hash (nest deep-enough)))
(overflows (hash (nested-map deep-enough)))
(overflows (= (nested-map deep-enough) (nested-map deep-enough)))
(overflows (str (nest deep-enough)))
(overflows (read-string (apply str (repeat deep-enough "["))))
(overflows (deep (Thing.)))
(overflows (multi 1))
(overflows (clojure.walk/postwalk identity (nest deep-enough)))
(overflows (letfn [(a [x] (conj (b x) 1)) (b [x] (conj (a x) 2))] (a [])))
(overflows ((reduce comp (repeat deep-enough inc)) 1))
(overflows (first (reduce (fn [s _] (map inc s)) (range 10) (range 1000000))))
(overflows (let [a (atom 0)] (add-watch a :k (fn [_ _ _ _] (swap! a inc))) (swap! a inc)))
(dotimes [_ 30] (overflows (down 1)))
(dotimes [_ 3] (assert (= :done @(future (dotimes [_ 5] (overflows (down 1))) :done))))
(let [seen (atom 0)
      threads (mapv (fn [_] (Thread/startVirtualThread (fn [] (dotimes [_ 2] (overflows (down 1)) (swap! seen inc))))) (range 4))]
  (run! (fn [^Thread t] (.join t)) threads)
  (assert (= 8 @seen)))
;; A finally clause still runs, and the stack is whole again after it.
(let [cleaned (atom 0)]
  (overflows (try (down 1) (finally (swap! cleaned inc))))
  (assert (= 1 @cleaned))
  (assert (= 5000 ((fn deep [n] (if (zero? n) 0 (inc (deep (dec n))))) 5000))))
(println "Overflow OK")
