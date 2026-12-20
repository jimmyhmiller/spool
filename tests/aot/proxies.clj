(ns proxies)
; The mappings of a proxy can be read and replaced. The JVM gives the same results.
(defn check [what expected actual] (when-not (= expected actual) (println "FAIL" what "expected" (pr-str expected) "got" (pr-str actual))))
(defn fresh [] (proxy [Object] [] (toString [] "one") (equals [other] (= other 1))))
(let [p (fresh)]
  (check "mappings" #{"toString" "equals"} (set (keys (proxy-mappings p))))
  (check "a mapping" "one" ((get (proxy-mappings p) "toString") p))
  (check "update gives the proxy" true (identical? p (update-proxy p {"toString" (fn [this] "two")})))
  (check "replaced" "two" (str p))
  (check "kept" true (.equals p 1))
  (update-proxy p {"equals" nil})
  (check "back to the superclass" [false true] [(.equals p 1) (.equals p p)])
  (check "without one" "three" (proxy-call-with-super (fn [] (if (= "two" (str p)) "mapped" "three")) p "toString"))
  (check "restored" "two" (str p))
  (check "restored after an exception" ["bad" "two"]
         [(try (proxy-call-with-super (fn [] (throw (ex-info "bad" {}))) p "toString") (catch Exception e (ex-message e))) (str p)])
  (init-proxy p {"toString" (fn [this] "four")})
  (check "init" ["four" ["toString"]] [(str p) (vec (keys (proxy-mappings p)))]))
(let [a (fresh) b (fresh)]
  (update-proxy a {"toString" (fn [_] "a")})
  (check "only one instance" ["a" "one"] [(str a) (str b)]))
(check "uri?" [true false false] [(uri? (java.net.URI. "http://a/b")) (uri? "http://a/b") (uri? nil)])
(println "Proxies OK")
