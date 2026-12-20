;; Functions that are copied into their callers: definline, functions of
;; clojure.core held by a local, and casts to narrow integers.
(ns inline.library (:import (java.util ArrayList)))
(defn same [& xs] (assert (apply = xs) (pr-str xs)))
(definline twice "Adds a number to itself." [x] `(+ ~x ~x))
(definline ^:private hidden [a b] `(let [c# ~a] (if (neg? c#) ~b c#)))
(definline fill [n] `(let [l# (ArrayList.)] (dotimes [i# ~n] (.add l# i#)) (vec l#)))
(defn over [a b] [(hidden a b) (hidden b a)])
(def ^{:inline (fn [x] `(inc ~x))} marked (fn counting [x] (if (> x 5) (counting (- x 5)) (inc x))))

(ns inline (:require [inline.library :as l :refer [same twice]]))
(set! *warn-on-reflection* false)
(same 42 (twice 21) (apply twice [21]) ((fn [x] (twice x)) 21))
(same [2 4 6] (map twice [1 2 3]))
(same [[2 2] [1 2]] [(l/over -1 2) (l/over 1 2)])
(same [0 1 2] (l/fill 3) ((fn [n] (l/fill n)) 3))
(same ["Adds a number to itself." true '([x])] ((juxt :doc (comp fn? :inline) :arglists) (meta #'twice)))
(same '(clojure.core/+ a a) ((:inline (meta #'twice)) 'a))
(def calls (atom 0))
(defn counted [x] (twice (do (swap! calls inc) x)))
(defn nested [x] (twice (twice (twice x))))
(same [6 8] [(counted 3) (nested 1)])
;; The call was expanded when counted was compiled. Other uses see the Var.
(same [6 6 [:other]] [(with-redefs [twice (fn [_] :other)] (counted 3)) (counted 3) (with-redefs [twice (fn [_] :other)] (mapv twice [3]))])
(defn step [x] (l/marked x))
(same [3 5] [(step 2) ((fn [x] (l/marked x)) 4)])
(same ClassCastException (try (twice :a) (catch Throwable e (class e))))

(defn matching [c] (condp == c 1 :one 2 :two 3.0 :three 1/2 :half :none))
(same [:one :two :three :half :none] (mapv matching [1 2.0 3 1/2 -1]))
(same ClassCastException (try (matching "x") (catch Throwable e (class e))))
(defn held [x y] (let [f + g f h get k =] [(f x y) (g x 1) (h {:a x} :a) (h [x] 0 :d) (k x y) ((fn [z] (g z x)) y)]))
(same [3 2 1 1 false 3] (held 1 2))
(same [3.5 2.5 1.5 1.5 false 3.5] (held 1.5 2))
(same [9223372036854775808N 2N 1N 1N false 9223372036854775808N] (held 1N Long/MAX_VALUE))
(let [plus +]
  (same [12 1] (with-redefs [+ (fn [a b] (plus 10 a b))] (let [f +] [(f 1 1) (with-redefs [+ plus] (- (f 1 1) 11))])))
  (same [2 12] (let [f +] [(with-redefs [+ (fn [a b] (plus 10 a b))] (f 1 1)) (with-redefs [+ (fn [a b] (plus 10 a b))] (+ 1 1))])))
(defn shadowed [f] (let [= f g =] (g 1 1)))
(same :mine (shadowed (fn [_ _] :mine)))
(same [[true false] [1 3] [-1 2] [3 -3]]
  ((fn [a b] [[(apply < [a b]) (apply >= [a b])] [(reduce min [b a]) (reduce max [a b])] [(reduce - [1 2]) (reduce + [1 1])] [(reduce + [b 0]) (reduce - [0 b])]]) 1 3))
(same [4611686018427387904 -4611686018427387905] [(reduce + [4611686018427387903 1]) (reduce - [-4611686018427387904 1])])

(defn narrow [x] [(unchecked-byte x) (unchecked-short x) (unchecked-int x) (unchecked-long x)])
(same [[0 0 0 0] [127 127 127 127] [-128 128 128 128] [-1 -1 -1 -1] [0 -32768 32768 32768] [-1 -1 -1 4294967295]
       [0 0 -2147483648 2147483648] [2 2 2 2] [-1 -1 -1 Long/MAX_VALUE]]
  (mapv narrow [0 127 128 -1 32768 4294967295 2147483648 2.7 Long/MAX_VALUE]))
(defn checked [f] (fn [x] (try (f x) (catch IllegalArgumentException e (.getMessage e)))))
(same [127 -128 "Value out of range for byte: 128" "Value out of range for byte: -129" 3]
  (mapv (checked (fn [x] (byte x))) [127 -128 128 -129 3.9]))
(same [32767 "Value out of range for short: 32768"] (mapv (checked (fn [x] (short x))) [32767 32768]))
(same [-56 -55 200 true] ((fn [^long x] (let [b (unchecked-byte x)] [b (+ b 1) (bit-and b 255) (neg? (unchecked-byte (+ x 0)))])) 200))
(same :byte (with-redefs [unchecked-byte (fn [_] :byte)] ((fn [x] (unchecked-byte x)) 1)))

(defn put [a i x] (aset a i x))
(let [objects (object-array 3) strings (make-array String 2) longs (long-array 2) grid (make-array Object 2 2) copy (aclone objects)]
  (same [:a 1 nil] [(put objects 0 :a) (put objects 1 1) (put objects 2 nil)])
  (same [[:a 1 nil] [nil nil nil]] [(vec objects) (vec copy)])
  (same ["s" 7] [(put strings 0 "s") (put longs 1 7)])
  (same [["s" nil] [0 7]] [(vec strings) (vec longs)])
  (put grid 0 (object-array [1 2])) (same [1 2] (vec (aget ^objects grid 0)))
  (same [ArrayIndexOutOfBoundsException ArrayIndexOutOfBoundsException]
    (mapv (fn [i] (try (put objects i 0) (catch Throwable e (class e)))) [3 -1]))
  (same true (try (put strings 0 5) false (catch ArrayStoreException e true)))
  (same :set (with-redefs [aset (fn [& _] :set)] (put objects 0 1))))
(defn at [f i] (f i))
(same [:b 2 nil :x] [(at [:a :b] 1) (at {:k 2} :k) (at #{1} 2) (at (subvec [0 :x] 1) 0)])
(same [1000 :e] [(at (vec (range 2000)) 1000) (at (first {:e 1}) 0)])
(same (repeat 4 IndexOutOfBoundsException) (mapv (fn [i] (try (at [1] i) (catch IndexOutOfBoundsException e IndexOutOfBoundsException))) [1 -1 5 Integer/MAX_VALUE]))
(same IllegalArgumentException (try (at [1] :a) (catch Throwable e (class e))))
(println "Inline OK")
