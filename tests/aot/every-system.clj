;; What must not depend on the system, its C library or its processor.
(ns every-system (:require [clojure.math :as m]) (:import [java.io Writer IOException]))

(defn power [^double a ^double b] (Math/pow a b))
(defn square [^double a] (Math/pow a 2))
(defn root [^double a] (Math/cbrt a))

(defn quiet-nan? [x] (= 0x7ff8000000000000 (Double/doubleToRawLongBits x)))
(assert (every? quiet-nan? [##NaN Double/NaN (Double/parseDouble "NaN") (Math/pow 1.0 ##NaN)]))
(assert (= 0x7fc00000 (Float/floatToRawIntBits Float/NaN) (Float/floatToIntBits (float (- ##Inf ##Inf)))))
(assert (= [false true true true false] (map zero? [##NaN 0.0 -0.0 0 1])))

(doseq [f [power m/pow #(Math/pow %1 %2)]]
  (assert (every? NaN? [(f 1.0 ##NaN) (f -1.0 ##Inf) (f 1.0 ##-Inf)]))
  (assert (= [1.0 1024.0 0.01 ##-Inf] [(f ##NaN 0.0) (f 2.0 10.0) (f 10.0 -2.0) (f -0.0 -3.0)]))
  (assert (= 1.8486657979922504E10 (f -135965.65000000002 2.0) (square -135965.65000000002))))
(doseq [f [root m/cbrt #(Math/cbrt %)]]
  (assert (= [1.3572088082974532 1.4422495703074083 -2.0 1.0E-100 1.7031839360032603E-108 1.0E100 0.1 ##Inf]
             (map f [2.5 3.0 -8.0 1.0E-300 4.9E-324 1.0E300 0.001 ##Inf])))
  (assert (= "-0.0" (str (f -0.0)))))

;; A long value is written as it is made, so one without an end shows too.
(defn first-parts [print]
  (let [parts (atom [])
        w (proxy [Writer] []
            (write ([x] (when (= 3 (count (swap! parts conj (str x)))) (throw (IOException. "enough"))))
                   ([x from n] (.write ^Writer this (subs (str x) from (+ from n)))))
            (flush []) (close []))]
    (assert (= "enough" (try (print w) (catch IOException e (ex-message e)))))
    (apply str @parts)))
(doseq [[start print] {"(0 1 2 3 " #(binding [*out* %] (pr (range)))
                       "[(1 2 3 " #(print-method [(iterate inc 1)] %)
                       "{:a (0 1 " #(binding [*out* %] (println {:a (range)}))}]
  (assert (.startsWith ^String (first-parts print) start)))
(assert (= (str "(" (apply str (interpose " " (range 20000))) ")") (with-out-str (pr (range 20000)))))

;; Writing to a program that has ended is an exception and not the end.
(let [p (.start (ProcessBuilder. ["true"]))]
  (.waitFor p)
  (assert (= :closed (try (let [o (.getOutputStream p)] (dotimes [_ 50] (.write o (byte-array 100000)) (.flush o)))
                          (catch IOException _ :closed)))))
(println "Every system OK")
