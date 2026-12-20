;; Functions whose code becomes part of the code that calls them. Each test
;; runs a call often enough for that, waits, and then changes what it does.
(ns inlined (:require [clojure.string :as str]))
(def N 6000)
(defmacro hot [& body] `(do (dotimes [_# N] ~@body) (Thread/sleep 30) (dotimes [_# N] ~@body) (Thread/sleep 5) (dotimes [_# 10] ~@body)))

;; A new function in the Var, for good and for a while, and no function.
(defn leaf [x] (str/join "," [x x]))
(defn middle [x] (str "<" (leaf x) ">"))
(defn outer [x] (str (middle x) "!"))
(hot (assert (= "<1,1>!" (outer 1))))
(with-redefs [leaf (fn [x] (str "new " x))] (assert (= "<new 2>!" (outer 2))))
(assert (= "<2,2>!" (outer 2)))
(with-redefs [middle {3 "from a map"}] (assert (= "from a map!" (outer 3))))
(with-redefs [middle :key] (assert (= "v!" (outer {:key "v"}))))
(alter-var-root #'leaf (fn [f] (fn [x] (str (f x) ";"))))
(assert (= "<4,4;>!" (outer 4)))
(hot (assert (= "<4,4;>!" (outer 4))))
(def ^:dynamic *shown* (fn [x] (str "shown " x)))
(defn show [x] (str (*shown* x) "."))
(hot (assert (= "shown 1." (show 1))))
(binding [*shown* (fn [x] (str "bound " x))] (assert (= "bound 1." (show 1))))
(assert (= "shown 1." (show 1)))

;; A function that is called with too many arguments still says so.
(defn one ([x] (str x)) ([x y & more] (apply str x y more)))
(defn ones [f & args] (apply f args))
(defn direct [f x] (str (f x) "-"))
(hot (assert (= "5-" (direct one 5))))
(assert (= "n" (try (direct (fn []) 5) (catch clojure.lang.ArityException e "n"))))
(assert (= "no" (try (direct 12 5) (catch ClassCastException e "no"))))
(assert (= "no" (try (direct nil 5) (catch NullPointerException e "no"))))
(assert (= "v-" (direct {5 "v"} 5) (direct #(when (= 5 %) "v") 5)))
(assert (= "123" (ones one 1 2 3)))

;; Closures have the same code and their own values.
(defn adder [k] (fn [x] (str (+ x k))))
(def adders (mapv adder (range 20)))
(defn add [i x] (str "=" ((nth adders i) x)))
(hot (doseq [i [0 7]] (assert (= (str "=" (+ i 3)) (add i 3)))))
(assert (= (mapv #(str "=" (+ % 9)) (range 20)) (mapv #(add % 9) (range 20))))

;; Protocols: two classes, then others, a late extension, and nil.
(defprotocol Shape (area [s]) (named [s prefix]))
(defrecord Square [a] Shape (area [_] (str (* a a))) (named [s p] (str p "square " (area s))))
(deftype Rect [a b] Shape (area [_] (str (* a b))) (named [s p] (str p "rect " (area s))))
(deftype Boxed [inner] Shape (area [_] (area inner)) (named [_ p] (named inner (str p "boxed "))))
(defn describe [s] (str (named s "a ") "."))
(def square (->Square 3)) (def rect (Rect. 2 5)) (def boxed (Boxed. (Boxed. rect)))
(hot (assert (= "a square 9." (describe square))) (assert (= "a rect 10." (describe rect))))
(assert (= "a boxed boxed rect 10." (describe boxed)))
(hot (assert (= "a boxed boxed rect 10." (describe boxed))))
(extend-protocol Shape String (area [s] s) (named [s p] (str p "string " (area s))) nil (area [_] "0") (named [_ p] (str p "nil")))
(assert (= ["a string x." "a nil." "a square 9." "a boxed boxed rect 10."] (map describe ["x" nil square boxed])))
(hot (assert (= "a string x." (describe "x"))) (assert (= "a nil." (describe nil))) (assert (= "a square 9." (describe square))))
(extend-type Long Shape (area [n] (str n)) (named [n p] (str p "long " n)))
(assert (= "a long 5." (describe 5)))
(assert (= "none" (try (describe 1.5) (catch IllegalArgumentException e "none"))))
(extend-protocol Shape String (area [s] (str/upper-case s)) (named [s p] (str p "text " (area s))))
(assert (= ["a text X." "a square 9."] (map describe ["x" square])))
(defn made [k] (reify Shape (area [_] (str k)) (named [s p] (str p "made " (area s)))))
(def some-made (mapv made (range 5)))
(hot (doseq [m (subvec some-made 0 2)] (assert (str/starts-with? (describe m) "a made "))))
(assert (= (map #(str "a made " % ".") (range 5)) (map describe some-made)))
;; Primitive hints and a field that changes.
(defprotocol Counter (bump [c]) (total [c]))
(deftype Count [^:unsynchronized-mutable ^long n] Counter (bump [_] (set! n (inc n)) nil) (total [_] n))
(let [c (Count. 0)] (hot (bump c)) (assert (= (+ N N 10) (total c))))

;; Code that has guessed for one class, and then sees others for a long time, is
;; made again, more than once.
(defprotocol Reads (one-more [r]) (so-far [r]))
(deftype Plain [^:unsynchronized-mutable ^long n] Reads (one-more [_] (set! n (inc n)) n) (so-far [_] (str "plain " n)))
(deftype Other [^:unsynchronized-mutable ^long n] Reads (one-more [_] (set! n (+ n 2)) n) (so-far [_] (str "other " n)))
(deftype Third [^:unsynchronized-mutable n] Reads (one-more [_] (set! n (str (count n) "+" (subs n 0 1))) n) (so-far [_] (str "third " n)))
(deftype Around [r] Reads (one-more [_] (one-more r)) (so-far [_] (str "around " (so-far r))))
(defn reads [r] (one-more r) (so-far r))
(defn use-reader [r k] (let [f (fn [] (str (reads r) k))] (dotimes [_ N] (f)) (Thread/sleep 10) (dotimes [_ N] (f)) (f)))
(dotimes [i 3]
  (assert (= (str "around plain " (+ N N 1) i) (use-reader (Around. (Plain. 0)) i)))
  (assert (= (str "around other " (* 2 (+ N N 1)) i) (use-reader (Around. (Other. 0)) i)))
  (assert (= (str "around third 3+3" i) (use-reader (Around. (Third. "a")) i)))
  (assert (= (str "around around plain " (+ N N 1) i) (use-reader (Around. (Around. (Plain. 0))) i)))
  (extend-protocol Reads Long (one-more [n] n) (so-far [n] (str "long " n)))
  (assert (= (str "around long 8" i) (use-reader (Around. 8) i))))
(def kept-adders (mapv (fn [k] (fn [r] (str (reads r) k))) (range 4)))
(dotimes [_ N] ((nth kept-adders 0) 1))
(Thread/sleep 20)
(dotimes [_ (* 4 N)] ((nth kept-adders 1) (Around. 3)))
(Thread/sleep 20)
(assert (= ["long 50" "long 51" "long 52" "long 53"] (map #(% 5) kept-adders)))
;; An object that asks another of its class, as readers in readers do, with one
;; of another class at the end; and functions that call themselves.
(defprotocol Source (take-one [s]) (position [s]))
(deftype Text [^String s ^:unsynchronized-mutable i]
  Source (take-one [_] (if (< i (.length s)) (let [c (.charAt s i)] (set! i (inc i)) c) (throw (IllegalStateException. "end"))))
  (position [_] i))
(deftype Through [inner ^:unsynchronized-mutable n]
  Source (take-one [_] (let [c (take-one inner)] (set! n (inc n)) c))
  (position [_] (+ n (* 1000 (position inner)))))
(defn nested [k s] (nth (iterate #(Through. % 0) (Text. s 0)) k))
(defn drain [s n] (loop [i 0 cs []] (if (< i n) (recur (inc i) (conj cs (take-one s))) (apply str cs))))
(doseq [k [0 1 2 3 5]]
  (hot (assert (= "abc" (drain (nested k "abc") 3))))
  (let [s (nested k "abc")]
    (drain s 3)
    (assert (= (reduce (fn [p _] (+ 3 (* 1000 p))) 3 (range k)) (position s)))
    (assert (= "end" (try (take-one s) (catch IllegalStateException e (.getMessage e)))))))
(defn down [n] (if (zero? n) [] (conj (down (dec n)) n)))
(hot (assert (= [1 2 3 4 5 6 7] (down 7))))
(assert (= 3000 (count (down 3000))))
(defn bottom [n] (if (zero? n) (throw (ex-info "bottom" {})) (inc (bottom (dec n)))))
(hot (try (bottom 5) (catch clojure.lang.ExceptionInfo _ 0)))
(assert (= 6 (count (filter #(and (re-find #"bottom" (.getClassName ^StackTraceElement %)) (= "invoke" (.getMethodName ^StackTraceElement %))) (.getStackTrace ^Throwable (try (bottom 5) (catch Throwable e e)))))))

;; Many functions that are made again at once, and then one of them alone.
(defmacro several [& ks] `(do ~@(for [k ks] `(defn ~(symbol (str "with" k)) [r#] (one-more r#) (str (so-far r#) ~k)))))
(several 0 1 2 3 4 5 6 7)
(defn all-of [r] [(with0 r) (with1 r) (with2 r) (with3 r) (with4 r) (with5 r) (with6 r) (with7 r)])
(hot (all-of 1))
(let [o (Other. 0)] (hot (with0 o)) (assert (= (str "other " (+ 2 (* 2 (+ N N 10))) 0) (with0 o))))
(hot (with0 (Around. 1)))
(hot (with3 (Around. 1)) (with1 (Around. 2)))
(assert (= (map #(str "long 7" %) (range 8)) (all-of 7)))

;; The functions on the stack, with their lines.
(defn inner-fails [x] (let [y (* x 2)] (when (> y 100)
  (throw (ex-info "large" {:y y}))) (str y)))
(defn passes-on [x] (let [r (inner-fails x)]
  (str r "?")))
(defn starts [x]
  (str "r" (passes-on x)))
(defn frames [e] (vec (keep #(let [c (.getClassName ^StackTraceElement %)] (when-let [[_ n] (re-find #"inlined\$(\w+)" c)] (when (#{"inner_fails" "passes_on" "starts"} n) [n (.getLineNumber ^StackTraceElement %)]))) (.getStackTrace ^Throwable e))))
(defn trace [x] (try (starts x) (catch clojure.lang.ExceptionInfo e (assert (= {:y (* 2 x)} (ex-data e))) (distinct (frames e)))))
(def cold (trace 51))
(assert (= ["inner_fails" "passes_on" "starts"] (distinct (map first cold))))
(hot (assert (= "r4?" (starts 2))))
(assert (= cold (trace 51) (trace 60)))

;; Exceptions that one of the functions in the code catches, and finally.
(def closed (atom 0))
(defn risky [x] (if (odd? x) (throw (IllegalStateException. (str x))) (str x)))
(defn guarded [x] (try (risky x) (catch IllegalStateException e (str "caught " (.getMessage e))) (finally (swap! closed inc))))
(defn uses [x] (str (guarded x) (guarded (inc x))))
(hot (assert (= "2caught 3" (uses 2))))
(assert (= "caught 78" (uses 7)))
(assert (zero? (rem @closed 2)))

;; Functions that call each other and themselves.
(declare odd-one?)
(defn even-one? [n] (if (zero? n) "even" (odd-one? (dec n))))
(defn odd-one? [n] (if (zero? n) "odd" (even-one? (dec n))))
(defn tree [n] (if (zero? n) 1 (+ (tree (dec n)) (tree (dec n)))))
(hot (assert (= "even" (even-one? 4))))
(assert (= ["even" "odd" 1024] [(even-one? 1000) (even-one? 1001) (tree 10)]))

;; A redefinition while other threads run the code.
(defn part [x] (str x))
(defn whole [x] (str "[" (part x) "]"))
(hot (whole 1))
(let [stop (atom false)
      all (mapv (fn [_] (future (loop [n 0] (if @stop n (let [r (whole 1)] (assert (contains? #{"[1]" "[one]"} r)) (recur (inc n))))))) (range 4))]
  (dotimes [_ 20] (with-redefs [part (fn [x] "one")] (Thread/sleep 1)) (Thread/sleep 1))
  (reset! stop true)
  (assert (every? pos? (map deref all))))
(assert (= "[1]" (whole 1)))
(shutdown-agents)
(println "Inlined OK")
