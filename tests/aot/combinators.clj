;; Closures that live long and call what they have captured. Each gets code of
;; its own after some calls, with the captured values as constants in it. Each
;; test runs closures of the same functions in turn, waits, and runs them again.
(ns combinators (:require [clojure.string :as str]) (:import [java.lang.ref WeakReference]))
(def N 6000)
(defmacro hot [& body] `(do (dotimes [_# N] ~@body) (Thread/sleep 60) (dotimes [_# N] ~@body) (Thread/sleep 30) (dotimes [_# 100] ~@body)))

;; One body, many closures: each calls its own functions, and things that are
;; called like functions.
(defn both [f g] (fn [x] [(f x) (g x)]))
(defn chain [& fs] (reduce (fn [f g] (fn [x] (g (f x)))) identity fs))
(defn plus [k] (fn [x] (+ x k)))
(def table {1 "one" 2 "two"})
(def alls [(both (plus 1) (plus 2)) (both (plus 3) table) (both table #{1 2}) (both (both (plus 4) str) (chain (plus 5) (plus 6) str))
           (both #'table (fn [_] nil)) (both (constantly false) {1 nil})])
(defn every-one [x] (mapv #(% x) alls))
(def expected [[2 3] [4 "one"] ["one" 1] [[5 "1"] "12"] ["one" nil] [false nil]])
(hot (assert (= expected (every-one 1))))
(assert (= [[3 4] [5 "two"] ["two" 2] [[6 "2"] "13"] ["two" nil] [false nil]] (every-one 2)))
(assert (= [[10 11] [12 nil] [nil nil] [[13 "9"] "20"] [nil nil] [false nil]] (every-one 9)))
(def getters [(both :a :b) (both :b 'c) (both 'c :a)])
(hot (assert (= [[1 2] [2 3] [3 1]] (mapv #(% {:a 1 :b 2 'c 3}) getters))))
(assert (= [nil nil] ((getters 0) 7)))

;; Captured numbers, and more values than fit in an object.
(defn line [^long a ^double b] (fn [x] (+ (* a (long x)) b)))
(defn wide [a b c d e f] (fn ([] (str a b c)) ([x] (str a b c d e (f x))) ([x y & more] [(f x) (f y) (count more) a e])))
(def lines [(line 2 0.5) (line 3 0.25)])
(def wides [(wide 1 2 3 4 5 inc) (wide :a nil "c" \d 1.5 (wide 6 7 8 9 10 dec))])
(hot (assert (= [4.5 6.25] (mapv #(% 2) lines)))
     (assert (= ["123" "123458" [8 9 2 1 5]] [((wides 0)) ((wides 0) 7) ((wides 0) 7 8 9 10)]))
     (assert (= [":ac" ":acd1.56789106" ["6789106" "6789107" 0 :a 1.5]] [((wides 1)) ((wides 1) 7) ((wides 1) 7 8)])))

;; What is captured can change inside.
(defn counter [step] (let [n (volatile! 0) xs (long-array 2)] (fn [] (aset xs 1 (inc (aget xs 1))) [(vswap! n step) (aget xs 1)])))
(defn tally [step] (let [n (atom 0)] (fn [] (swap! n step))))
(def tallies [(tally inc) (tally dec) (tally #(+ 2 %))])
(def counters [(counter inc) (counter dec)])
(hot (run! #(%) tallies) (run! #(%) counters))
(let [runs (+ (* 2 N) 100)] (assert (= [(inc runs) (- (inc runs)) (* 2 (inc runs))] (mapv #(%) tallies)))
  (assert (= [[(inc runs) (inc runs)] [(- (inc runs)) (inc runs)]] (mapv #(%) counters))))

;; Functions that get the closures made for them, and closures that get out.
(defn with-all [f xs] (let [out (java.util.ArrayList.)] (run! (fn [x] (.add out (f x))) xs) (vec out)))
(defn mapper [f] (fn [xs] (with-all (fn [x] (f x)) xs)))
(defn later [f] (fn [x] (fn [] (f x))))
(def mappers [(mapper inc) (mapper (mapper str)) (mapper (later inc))])
(hot (assert (= [2 3] ((mappers 0) [1 2]))) (assert (= [["1"] ["2" "3"]] ((mappers 1) [[1] [2 3]])))
     (assert (= [2 3] (mapv #(%) ((mappers 2) [1 2])))))

;; Closures that call themselves, each other, and themselves through a place
;; that is filled later, as recursive schemas do.
(defn summer [leaf] (fn sum [t] (if (vector? t) (reduce + (map sum t)) (leaf t))))
(defn turns [a b] (letfn [(x [n] (if (pos? n) (cons a (y (dec n))) ())) (y [n] (if (pos? n) (cons b (x (dec n))) ()))] x))
(defn knot [leaf] (let [p (promise) f (fn [t] (if (vector? t) (mapv #(@p %) t) (leaf t)))] (deliver p f) f))
(def summers [(summer inc) (summer count)]) (def turners [(turns :a :b) (turns 1 2)]) (def knots [(knot inc) (knot str)])
(hot (assert (= [9 3] [((summers 0) [1 [2 [3]]]) ((summers 1) ["a" ["bc"]])]))
     (assert (= [[:a :b :a] [1 2]] [((turners 0) 3) ((turners 1) 2)]))
     (assert (= [[2 [3 [4]]] ["1" ["2"]]] [((knots 0) [1 [2 [3]]]) ((knots 1) [1 [2]])])))

;; A wrong number of arguments and calls of what is no function.
(defn message [f & args] (try (apply f args) (catch clojure.lang.ArityException e [:arity (parse-long (second (re-find #"\((\d+)\)" (.getMessage e))))]) (catch ClassCastException e :class) (catch NullPointerException e :null)))
(def wrongs [(both inc (fn [])) (both inc 5) (both inc nil)])
(hot (assert (= [[:arity 1] :class :null] (mapv #(message % 1) wrongs))))
(assert (= [:arity 2] (message (alls 0) 1 2)))

;; Exceptions go through, finally runs, and the trace has the functions.
(def ended (atom 0))
(defn checked [f] (fn guards [x] (try (f x) (catch IllegalStateException e (str "caught " (.getMessage e))) (finally (swap! ended inc)))))
(defn fails [limit] (fn failing [x] (if (> x limit) (throw (ex-info "over" {:x x})) (if (= x limit) (throw (IllegalStateException. "at")) x))))
(def guards [(checked (fails 5)) (checked (checked (fails 1)))])
(hot (assert (= [1 "caught at"] (mapv #(% 1) guards))))
(assert (= (* 3 (+ (* 2 N) 100)) @ended))
(let [e (try ((guards 0) 8) (catch clojure.lang.ExceptionInfo e e)) names (map #(.getClassName ^StackTraceElement %) (.getStackTrace ^Throwable e))]
  (assert (= {:x 8} (ex-data e)))
  (assert (= ["failing" "guards"] (dedupe (keep #(second (re-find #"combinators\$\w+\$(failing|guards)" %)) names)))))

;; The function in a Var that such code calls, with a new one and for a while.
(defn named [x] (str "old " x))
(defn calls [f] (fn [x] (f (named x))))
(def callers [(calls str/upper-case) (calls count)])
(hot (assert (= ["OLD 1" 5] (mapv #(% 1) callers))))
(with-redefs [named (fn [x] "a")] (assert (= ["A" 1] (mapv #(% 1) callers))))
(assert (= ["OLD 2" 5] (mapv #(% 2) callers)))
(alter-var-root #'named (fn [f] (fn [x] (str (f x) "er"))))
(hot (assert (= ["OLD 1ER" 7] (mapv #(% 1) callers))))

;; Closures that are called a few times each, and made all the time.
(hot (let [f (both (plus 1) (plus 2))] (assert (= [[2 3] [3 4]] [(f 1) (f 2)]))))

;; A closure with its own code goes when nothing refers to it any more.
(defn make-refs [n] (mapv (fn [i] (let [big (vec (range i (+ i 100))) f (both big (plus i))] (hot (assert (= [(+ i 3) (+ i 3)] (f 3)))) (WeakReference. f))) (range n)))
(def refs (make-refs 12))
(defn overwrite [n] (if (pos? n) (+ 1 (overwrite (dec n))) 0))
(overwrite 500)
(dotimes [_ 5] (System/gc))
(let [left (count (filter #(.get ^WeakReference %) refs))] (assert (<= left 4) (str left " closures are left")))

;; A copy with metadata has the code too, and lives on without the closure.
(defn more-than [f x] (inc (f x)))
(defn depth [leaf] (fn deep [t] (if (vector? t) (more-than deep (first t)) (leaf t))))
(defn copies [n]
  (let [big (vec (range 50)) fs (mapv (fn [i] (depth (fn [x] (+ i (count big))))) (range n))]
    (hot (assert (= [52 53 54 55 56 57] (mapv #(% [[1]]) fs))))
    (vec (map-indexed (fn [i f] (with-meta f {:i i})) fs))))
(def copied-all (copies 6))
(overwrite 500)
(dotimes [_ 3] (System/gc))
(def others (mapv (fn [i] (fn [t] [:wrong i])) (range 300000)))
(dotimes [_ 3] (assert (= [52 53 54 55 56 57] (mapv #(% [[1]]) copied-all))))
(assert (= (range 6) (map (comp :i meta) copied-all)))
(assert (= [:wrong 299999] ((peek others) 1)))

;; Functions that such code makes, which capture each other.
(defn parity [f] (fn [n] (letfn [(e [n] (if (zero? n) (f :even) (o (dec n)))) (o [n] (if (zero? n) (f :odd) (e (dec n))))] (e n))))
(def parities [(parity name) (parity str)])
(hot (assert (= ["even" ":odd"] [((parities 0) 4) ((parities 1) 3)])))

;; Threads that run such closures while the code is made.
(defn pairs [n] (vec (for [i (range n)] [i (both (plus i) (both (plus (* 2 i)) str))])))
(let [fs (pairs 20)
      all (mapv (fn [t] (future (dotimes [k 3000] (doseq [[i f] fs] (assert (= [(+ k i) [(+ k (* 2 i)) (str k)]] (f k))))) t)) (range 4))]
  (assert (= [0 1 2 3] (mapv deref all))))
(shutdown-agents)
(println "Combinators OK")
