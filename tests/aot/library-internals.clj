;; What libraries use of clojure.lang directly, and collections that they bring.
(ns library-internals
  (:require [clojure.core.rrb-vector :as r])
  (:import (clojure.lang RT Util Box Sorted)))
(defn message [f] (try (f) (catch Throwable e [(class e) (ex-message e)])))

(assert (= [2 3 4 nil] [(RT/second [1 2]) (RT/third [1 2 3]) (RT/fourth [1 2 3 4]) (RT/third nil)]))
(assert (= "[1 \"b\" \\c]" (RT/printString [1 "b" \c])))
(assert (= '(a b) (RT/readString "(a b) c")))
(assert (= [1 2 nil 10] (vec (RT/seqToPassedArray (seq [1 2]) (object-array [7 8 9 10])))))
(let [^objects a (RT/seqToPassedArray (seq ["a" "b"]) (make-array String 1))]
  (assert (= [String "a" "b"] (cons (.getComponentType (class a)) a))))
(assert (= '(1 2 3) (RT/listStar 1 2 (seq [3]))))
(assert (= [#'map 5 :a/b :b] [(RT/var "clojure.core" "map") @(RT/var "internals.x" "q" 5) (RT/keyword "a" "b") (RT/keyword nil "b")]))
(assert (= [#'*out* #'*ns* true] [RT/OUT RT/CURRENT_NS RT/T]))
(assert (neg? (.compare RT/DEFAULT_COMPARATOR 1 2)))
(assert (= [true false nil Long] [(Util/identical :a :a) (Util/isPrimitive String) (Util/classOf nil) (Util/classOf 1)]))
(assert (= [java.io.IOException "io"] (message #(throw (Util/sneakyThrow (java.io.IOException. "io"))))))
(let [^Box b (Box. false)] (set! (.-val b) 2) (assert (= [2 "clojure.lang.Box"] [(.-val b) (.getName (class b))])))

(assert (= [RuntimeException "EOF while reading"] (message #(read-string ""))  (message #(read-string "; a"))))
(assert (= 1 (read-string {:eof 1} " ")))
(assert (= [RuntimeException "Unable to convert: class java.lang.Long to Object[]"] (message #(to-array 5))))
(assert (= [7] (vec (to-array (reify java.util.Collection (toArray [_] (object-array [7])))))))

;; subseq asks a collection that is not Clojure's own.
(let [inner (sorted-set 1 3 5)
      s (reify Sorted
          (comparator [_] compare)
          (entryKey [_ e] e)
          (seq [_ up] (if up (seq inner) (rseq inner)))
          (seqFrom [_ k up] (if up (subseq inner >= k) (rsubseq inner <= k))))]
  (assert (= '[(3 5) (1 3) (3) (5 3) (3 1) (3)]
             [(subseq s > 1) (subseq s < 5) (subseq s > 1 < 5) (rsubseq s > 1) (rsubseq s < 5) (rsubseq s > 1 < 5)])))

;; Joins and cuts at random against vectors that are built anew.
(let [rnd (java.util.Random. 7) n (fn [k] (.nextInt rnd (int k)))]
  (dotimes [round 100]
    (loop [i 0 v (vec (range (n 2000))) m v]
      (assert (= m v) [round i])
      (when (< i 10)
        (case (int (n 4))
          0 (let [w (vec (range (n 3000)))] (recur (inc i) (r/catvec v w) (into (vec (seq m)) (seq w))))
          1 (let [a (n (inc (count v))) b (+ a (n (inc (- (count v) a))))]
              (recur (inc i) (r/subvec v a b) (vec (take (- b a) (drop a m)))))
          2 (recur (inc i) (r/catvec v v) (into (vec (seq m)) (seq m)))
          3 (recur (inc i) (conj v i) (conj m i)))))))
(let [longs (r/vector-of :long 1 2)]
  (assert (= [1 2 1 2 7] (r/catvec longs longs [7])))
  (assert (= ClassCastException (first (message #(conj (r/catvec longs [3]) "a"))) (first (message #(conj (r/subvec longs 1) "a")))))
  (assert (= [IllegalArgumentException "Value out of range for byte: 1000"] (message #(r/vector-of :byte 1000)))))
(assert (= [{:a 1} {:b 1} {:a 1}] (map meta [(r/catvec ^{:a 1} [1] ^{:b 1} [2]) (r/catvec ^{:a 1} [] ^{:b 1} [2]) (r/subvec ^{:a 1} [1 2] 1)])))
(assert (= IllegalArgumentException (first (message #(r/catvec [1] '(2))))))
(println "Library internals OK")
