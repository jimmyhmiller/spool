;; Characters appended in compiled code, to private and shared buffers.
(defn check [what expected actual] (when-not (= expected actual) (throw (ex-info (str what) {:expected expected :actual actual}))))
(defn fill [^Appendable out n] (dotimes [i n] (.append out (char (+ 97 (rem i 26))))) (.append out \é) (.append out \z) (str out))
(let [expected (str (apply str (take 100 (cycle (map char (range 97 123))))) "éz")]
  (check "append" [expected expected expected] [(fill (StringBuilder.) 100) (fill (StringBuffer.) 100) (fill (java.io.StringWriter.) 100)]))
(check "shared" [80001 80001]
  (for [out [(StringBuffer.) (java.io.StringWriter.)]]
    (do (run! deref (doall (for [_ (range 8)] (future (dotimes [_ 10000] (.append ^Appendable out \a))))))
        (.append ^Appendable out \b) (count (str out)))))
(check "captured" "abc1" (with-out-str (.append ^java.io.Writer *out* \a) (.append ^java.io.Writer *out* "b") (.write ^java.io.Writer *out* "c") (print 1)))
(let [w (java.io.StringWriter.)] (.append w \a) (.close w) (.append w \b) (check "closed" "ab" (str w)))
(let [w (java.io.StringWriter.) s (do (.append w \a) (str w))] (.append w \b) (check "cached" ["a" "ab" "ab"] [s (str w) (str (.getBuffer w))]))
(println "Append OK")
(shutdown-agents)
