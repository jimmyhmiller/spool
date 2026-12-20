;; Copies of arrays and of parts of them. The answers are those of the JVM.
(ns array-copies (:import [java.util Arrays]))
(defn thrown [f] (try (f) :none (catch Throwable e (.getName (class e)))))
(defn copy [^objects a n] (Arrays/copyOf a (int n)))
(defn part [^objects a i j] (Arrays/copyOfRange a (int i) (int j)))
(doseq [n [0 1 2 11 12 13 33 200]]
  (let [v (vec (range n)) a (object-array v)]
    (doseq [m [0 1 5 12 13 40 250]] (assert (= (take m (concat v (repeat nil))) (vec (copy a m))) [n m]))
    (doseq [i (distinct [0 (quot n 2) n]) m [0 1 12 13 60]]
      (assert (= (take m (concat (drop i v) (repeat nil))) (vec (part a i (+ i m)))) [n i m]))
    (let [c (copy a n)] (when (pos? n) (aset ^objects c 0 :x) (assert (= 0 (aget a 0)))))))
(assert (= [[1 2 0 0] [2 3 0]] [(vec (Arrays/copyOf (int-array [1 2]) 4)) (vec (Arrays/copyOfRange (int-array [1 2 3]) 1 4))]))
(assert (= [[1.5 0.0] [2.5]] [(vec (Arrays/copyOf (double-array [1.5]) 2)) (vec (Arrays/copyOfRange (double-array [1.5 2.5]) 1 2))]))
(assert (= [[true false false] [\a \u0000] [1 0]] [(vec (Arrays/copyOf (boolean-array [true]) 3)) (vec (Arrays/copyOf (char-array "a") 2)) (vec (Arrays/copyOf (byte-array [1]) 2))]))
(let [s (into-array String ["a" "b"]) c (Arrays/copyOf ^"[Ljava.lang.String;" s 3)]
  (assert (= (class s) (class c))) (assert (= ["a" "b" nil] (vec c))))
(assert (= (repeat 4 "java.lang.IllegalArgumentException")
           (map thrown [#(part (object-array 3) 2 1) #(part (object-array 3) 5 1) #(part (object-array 0) 1 0) #(part (object-array 9) 9 8)])
           (repeat 4 "java.lang.IllegalArgumentException")))
(assert (= ["java.lang.ArrayIndexOutOfBoundsException" "java.lang.ArrayIndexOutOfBoundsException" "java.lang.NegativeArraySizeException" "java.lang.NullPointerException"]
           (map thrown [#(part (object-array 3) 4 5) #(part (object-array 3) -1 2) #(copy (object-array 3) -1) #(copy nil 1)])))
(let [ts (repeatedly 2000 #(System/nanoTime))] (assert (apply <= ts)) (assert (some #(pos? (mod % 1000)) ts)))
(println "Array copies OK")
