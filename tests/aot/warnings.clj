;; What *warn-on-reflection* and *unchecked-math* :warn-on-boxed print is what
;; the JVM prints, at the same places. This file passes there too.
(ns warnings
  (:require [clojure.string :as str]))

(def failures (atom 0))
(defmacro check [expected form]
  `(let [e# ~expected a# ~form]
     (when (not= e# a#) (swap! failures inc) (println "FAIL" '~form "\n  expected" (pr-str e#) "\n  actual  " (pr-str a#)))))

(defn warnings-of
  "What the compiler says about the code in TEXT, from the line on."
  [text]
  (let [out (java.io.StringWriter.)]
    (binding [*err* (java.io.PrintWriter. out) *warn-on-reflection* true *unchecked-math* :warn-on-boxed
              *ns* (create-ns 'warnings.code)]
      (clojure.core/refer-clojure)
      (load-string text))
    (->> (str/split-lines (str out)) (remove str/blank?) (map #(str/replace % #"^(\w+)[^,]*, .*?:(?=\d+:\d+)" "$1 ")) distinct vec)))

;; Hints: of a parameter, a local, a return, a var, a constant and a function that calls itself.
(check [] (warnings-of "(defn a [^String s] (.length s))"))
(check ["Reflection 1:13 - reference to field length can't be resolved."] (warnings-of "(defn a [s] (.length s))"))
(check ["Reflection 1:13 - call to method charAt can't be resolved (target class is unknown)."] (warnings-of "(defn a [s] (.charAt s 1))"))
(check ["Reflection 1:21 - reference to field nothing on java.lang.String can't be resolved."]
       (warnings-of "(defn a [^String s] (.nothing s))"))
(check [] (warnings-of "(defn b ^String [x] x) (defn c [] (.length (b 1)))"))
(check [] (warnings-of "(defn b ^String [x & more] x) (defn c [] (.length (b 1 2 3)))"))
(check [] (warnings-of "(def ^:const k \"abc\") (defn d [] (.length k))"))
(check [] (warnings-of "(definterface INode (^int height []))
                        (defn ins ^INode [^INode n k] (if (nil? n) nil (let [c (ins n k)] (.height c) c)))"))
(check ["Reflection 1:19 - reference to field length can't be resolved."]
       (warnings-of "(defn ins [ins k] (.. ins length))"))
(check [] (warnings-of "(defn e [x] (.getName (class x)) (.length (subs \"abc\" 1)) (.isFile (clojure.java.io/file \"x\")))"))
(check [] (warnings-of "(defprotocol P (p [x])) (extend-type String P (p [s] (.length s)))
                        (extend-protocol P Long (p [n] (.longValue n)))"))
(check ["Reflection 1:53 - reference to field foo on java.lang.Object can't be resolved."]
       (warnings-of "(deftype M [a b] Object (hashCode [_] (.hashCode b) (.foo b) 1))"))
(check [] (warnings-of "(defn f [^java.text.SimpleDateFormat f ^java.util.Date d] (.format f d))"))

;; Arithmetic on objects.
(check ["Boxed 1:13 - call: public static java.lang.Number clojure.lang.Numbers.unchecked_inc(java.lang.Object)."]
       (warnings-of "(defn g [x] (inc x))"))
(check [] (warnings-of "(defn g [^long x ^double y] (* y (+ x 1)))"))
(check [] (warnings-of "(def ^:const h (/ 1.0 3)) (defn i [^long x] (* h x))"))
(check ["Boxed 1:13 - call: public static java.lang.Number clojure.lang.Numbers.multiplyP(java.lang.Object,java.lang.Object)."]
       (warnings-of "(defn j [n] (*' (Long/valueOf 1) n))"))
(check ["Boxed 1:58 - call: public static java.lang.Number clojure.lang.Numbers.unchecked_inc(java.lang.Object)."]
       (warnings-of "(deftype T [a ^long b] Object (hashCode [_] (inc b) (int (inc a))))" ))
;; The body of #() is at its parenthesis.
(check ["Boxed 2:4 - call: public static java.lang.Number clojure.lang.Numbers.unchecked_inc(java.lang.Object)."]
       (warnings-of "(defn l [xs] (map\n  #(inc %) xs))"))

;; Backquote keeps the metadata of what it quotes, without its position.
(set! *print-meta* true)
(check "^:a [1 ^:b warnings/c]" (str/replace (pr-str `^:a [1 ^:b c]) #"\{(:\w) true\}" "$1"))
(check {:tag 'java.lang.String} (meta (second `(f ^String x#))))
(set! *print-meta* false)
(defmacro defhidden [n] `(def ~'hidden ~n))
(defmacro defprivate [n] `(def ^:private ^{:doc ~(str "is " n)} private-one ~n))
(defhidden 1) (defprivate 2)
(check [nil true "is 2"] [(:private (meta #'hidden)) (:private (meta #'private-one)) (:doc (meta #'private-one))])

;; The name of a protocol in a backquote is that of its var.
(defprotocol Named (named [x]))
(check 'warnings/Named `Named)

;; What the macros of clojure.core call is theirs, whatever the namespace has
;; under that name.
(check '(clojure.core/long clojure.core/double java.lang.String) `(long double String))
(ns warnings.own (:refer-clojure :exclude [long double count]))
(defn long [] :mine) (defn double [] :mine) (defn count [] :mine)
(def total (atom 0))
(dotimes [i 3] (swap! total + i))
(with-out-str (time 1))
(in-ns 'warnings)
(check 3 @warnings.own/total)

;; The hint of an arity names its class, wherever the reader of it is.
(defn dated ^java.util.Date [x] x) (defn text ^String [x] x)
(check ['java.util.Date 'java.lang.String] (mapv #(:tag (meta (first (:arglists (meta %))))) [#'dated #'text]))

;; The functions on ints check that their arguments are ints, and wrap.
(check [-2147483648 2147483647 -2] [(unchecked-inc-int 2147483647) (unchecked-dec-int -2147483648) (unchecked-multiply-int 2147483647 2)])
(check :refused (try (unchecked-add-int 1 4294967296) (catch ArithmeticException _ :refused)))
(set! *unchecked-math* true)
(defn wrapped [^long a] (unchecked-add-int a 1))
(set! *unchecked-math* false)
(check -2147483648 (wrapped 2147483647))

;; Libraries in the host's language are documented too.
(require 'clojure.math 'clojure.java.io)
(check [true '([a]) true] [(string? (:doc (meta #'clojure.math/sqrt))) (:arglists (meta #'clojure.math/sqrt)) (string? (:doc (meta #'clojure.java.io/copy)))])
(check java.io.File (:tag (meta #'clojure.java.io/file)))

(println (if (zero? @failures) "Warnings OK" (str @failures " failures")))
