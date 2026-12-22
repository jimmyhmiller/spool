(require '[spool.line-editor :as e])
(doseq [[before pasted expected]
        [["(reduce-kv" " + 0 [1 2])" "(reduce-kv + 0 [1 2])"] ["(f [a" " b])" "(f [a b])"] ["(f" " (g) 1)" "(f (g) 1)"]
         ["(f" " \")\"" "(f \")\")"] ["(f" " x" "(f x)"] ["" "(a b)" "(a b)"]]]
  (let [st (reduce #(e/edit %1 [:char %2]) (e/initial-state) before)
        st (e/edit st [:paste pasted])]
    (assert (= expected (:text st)) [before pasted (:text st)])
    (when (.endsWith pasted ")") (assert (e/submit? (:text st) (:cursor st)) st))))
(println "Line editor OK")
