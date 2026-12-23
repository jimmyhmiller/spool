;; What cljfmt 0.16.6 makes of the same text, case by case, but for the last ones.
(require '[spool.ide.format :refer [format-string]])
(doseq [[in out]
        [["(defn f\n[x]\n(+ x\n1))" "(defn f\n  [x]\n  (+ x\n     1))"]
         ["(let [a 1\nb 2]\na)" "(let [a 1\n      b 2]\n  a)"]
         ["(foo\nbar\nbaz)" "(foo\n bar\n baz)"] ["(if a\nb\nc)" "(if a\n  b\n  c)"] ["(if a b\nc)" "(if a b\n    c)"]
         ["(cond a b\nc d)" "(cond a b\n      c d)"] ["(cond\na b)" "(cond\n  a b)"]
         ["(letfn [(f [x]\nx)]\n(f 1))" "(letfn [(f [x]\n          x)]\n  (f 1))"]
         ["(defrecord R [a]\nP\n(m [_]\n1))" "(defrecord R [a]\n  P\n  (m [_]\n    1))"]
         ["(reify P\n(m [_]\n1))" "(reify P\n  (m [_]\n    1))"]
         ["#(do\na)" "#(do\n   a)"] ["{:a 1\n:b 2}" "{:a 1\n :b 2}"] ["#{1\n2}" "#{1\n  2}"]
         ["#?(:clj 1\n:cljs 2)" "#?(:clj 1\n   :cljs 2)"] ["(  a  b  )" "(a  b)"] ["(a[b]{c d})" "(a [b] {c d})"]
         ["a\n\n\n\nb" "a\n\nb"] ["(a) ; x\n\n\n\n(b)" "(a) ; x\n\n(b)"] ["(a  \nb)" "(a\n b)"]
         ["(a ; why\n)" "(a ; why\n )"] ["(def s \"a\n  b\nc\")" "(def s \"a\n  b\nc\")"]
         ["(s/fdef f\n:args a)" "(s/fdef f\n  :args a)"] ["(with-thing x\ny)" "(with-thing x\n  y)"] ["(default x\ny)" "(default x\n         y)"]
         ["(defn ^:a f [\\( \\space #\"[(]\" 'x' ##Inf #inst \"2020\"]\n1)" "(defn ^:a f [\\( \\space #\"[(]\" 'x' ##Inf #inst \"2020\"]\n  1)"]
         ["(a\r\nb)" "(a\r\n b)"] ["#:a {:b 1\n:c 2}" "#:a {:b 1\n     :c 2}"] ["" ""] ["; only" "; only"]
         ;; cljfmt leaves what is before the first form as it is.
         ["  (a)" "  (a)"] ["; x\n   (a)" "; x\n(a)"]]]
  (let [made (format-string in)]
    (assert (= out made) (pr-str in made))
    (assert (= made (format-string made)) "it is stable")))
(assert (= "(when-it a\n  b)" (format-string "(when-it a\nb)" {:extra-indents '{when-it [[:block 1]]}})))
(doseq [bad ["(a" "a)" "(a]" "\"a" "'" "#"]]
  (assert (= :no (try (format-string bad) (catch clojure.lang.ExceptionInfo _ :no))) bad))
(println "Format OK")
