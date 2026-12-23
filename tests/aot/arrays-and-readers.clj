;; Numbers that do not fit an array, and small parts of the Java API.
(ns arrays-and-readers (:require [clojure.main :as main]) (:import [clojure.lang LineNumberingPushbackReader] [java.io StringReader] [java.time Instant ZoneOffset]))
(defmacro check [label expected form] `(let [v# ~form] (when-not (= ~expected v#) (throw (ex-info (str ~label " " (pr-str v#)) {})))))
(defn message [f] (try (f) (catch Throwable e [(class e) (ex-message e)])))
(check "byte" [IllegalArgumentException "Value out of range for byte: 100000000000000"] (message #(into-array Byte/TYPE [100000000000000])))
(check "short" [IllegalArgumentException "Value out of range for short: 70000"] (message #(into-array Short/TYPE [70000])))
(check "int" [ArithmeticException "integer overflow"] (message #(into-array Integer/TYPE [3000000000])))
(check "long" [IllegalArgumentException "argument type mismatch"] (message #(into-array Long/TYPE [1.5])))
(check "float" [IllegalArgumentException "Value out of range for float: 1.0E300"] (message #(into-array Float/TYPE [1.5 1e300])))
(check "in range" [[-128 127] [1 2] [1.0 2.5]] [(vec (into-array Byte/TYPE [-128 127])) (vec (into-array Integer/TYPE [1 2])) (vec (into-array Double/TYPE [1 2.5]))])
(check "aset" [[ArithmeticException "integer overflow"] [0]]
       (let [a (int-array 1)] [(message #(aset a 0 3000000000)) (vec a)]))
(check "index" [[99 97 9 8] [0 1 1]]
       (let [v (vec (range 100))]
         [(map #(.index %) [(rseq v) (nnext (rseq v)) (rseq (subvec v 10 20)) (next (rseq (subvec v 10 20)))])
          (map #(.index %) [(seq "abc") (next (seq "abc")) (next (seq (int-array 3)))])]))
(check "renumbering-read" {:line 100 :column 1}
       (meta (main/renumbering-read nil (LineNumberingPushbackReader. (StringReader. "(let [x 1] x)")) 100)))
(let [t (.atOffset (Instant/parse "2024-02-29T23:30:00.5Z") (ZoneOffset/ofHours 2))]
  (check "atOffset" ["2024-03-01T01:30:00.500+02:00" 2024 3 1 61 1 30 0]
         [(str t) (.getYear t) (.getMonthValue t) (.getDayOfMonth t) (.getDayOfYear t) (.getHour t) (.getMinute t) (.getSecond t)]))
(println "Arrays OK")
