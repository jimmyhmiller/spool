(require '[spool.ide.layout :refer [layout]] '[clojure.string :as str])
(defrecord Point [x y])
(def samples
  [(range 60) (vec (range 60)) (zipmap (range 20) (repeat "abcdef")) {:a {:b (vec (range 40)) :c {:deep (range 30)}} 'k "text"}
   (map #(array-map :id % :name (str "name" %)) (range 6)) #{1 2 3} (set (range 50)) [] {} nil "long text that is longer than the width of the line"
   {[1 2 3 4 5 6 7 8 9 10 11 12 13] {:x 1}} '(quote x) {:ns/a (range 20) :ns/b 2} (list (list (list (range 30)))) [\a \newline 1.5 2N 1/2 :a/b]])
(doseq [x samples width [12 40 80] :let [s (layout x 0 width)]]
  (assert (= x (read-string s)) s)
  (when (and (= 40 width) (not (string? x))) (assert (every? #(<= (count %) 52) (str/split-lines s)) s)))
(assert (= "[1 2 3]" (layout [1 2 3] 0 80)))
(assert (= "(0 1 2 3 4\n 5 6 7 8 9)" (layout (range 10) 0 12)))
(assert (= "{:a 1,\n :b \"xxxxxxxxxx\"}" (layout (array-map :a 1 :b "xxxxxxxxxx") 0 18)))
(let [s (layout (->Point (range 20) 2) 0 30)]
  (assert (str/starts-with? s "#user.Point{:x (0 1") s))
(binding [*print-length* 30]
  (assert (str/ends-with? (layout (range) 0 20) "29 ...)"))
  (assert (= (layout (range 30) 0 20) (binding [*print-length* nil] (layout (range 30) 0 20)))))
(binding [*print-level* 2] (assert (str/includes? (layout {:a {:b {:c (range 9)}} :d (range 20)} 0 20) "#")))
(println "Layout OK")
