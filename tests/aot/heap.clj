;; A root in the installed image can be rebound to a closure capturing
;; ordinary application data. Both redefinition and restoration of the
;; original root must survive collection.
(defn change [previous]
  (let [captured (vec (map #(str "captured-" %) (range 300)))]
    (fn [n] (if (= n :probe) (peek captured) (previous n)))))
(defn churn []
  (dotimes [i 4]
    (vec (range 4000))
    (System/gc)))
(with-redefs [name (change name)]
  (churn)
  (assert (= "captured-299" (name :probe)))
  (assert (= "ok" (name :ok))))
(churn)
(assert (= "probe" (name :probe)))
(defn new-keys []
  (dotimes [k 3000] (keyword "heap-test" (str "entry-" k))))
(new-keys)
(churn)
(assert (identical? (keyword "heap-test" "entry-87") (keyword "heap-test" "entry-87")))
(println "Heap OK")
