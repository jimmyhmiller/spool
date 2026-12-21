;; Values from outside must have their declared types, as compiled code
;; does not test those again. The JVM gives the same results.
(import '(fixture HostCalls HostCalls$Source HostCalls$Exact HostCalls$More))
(defn check [what expected actual]
  (when-not (= expected actual) (println "FAIL" what "expected" (pr-str expected) "got" (pr-str actual))))
(defn source [text exact]
  (reify HostCalls$Source (text [_] text) (exact [_] exact)))
(defn outcome [f] (try (f) (catch ClassCastException _ "cast") (catch IllegalArgumentException _ "argument")))
(check "warm" "4:2" (HostCalls/warm (source "four" (HostCalls$Exact. 2)) 20000))
(check "subclass" "2:3" (HostCalls/warm (source "ab" (HostCalls$More. 2)) 20000))
(check "not a string" "cast" (outcome #(HostCalls/use (source 12 (HostCalls$Exact. 2)))))
(check "a symbol" "cast" (outcome #(HostCalls/use (source 'abc (HostCalls$Exact. 2)))))
(check "a builder" "cast" (outcome #(HostCalls/use (source (StringBuilder. "x") (HostCalls$Exact. 2)))))
(check "not an instance" "cast" (outcome #(HostCalls/use (source "a" "b"))))
(check "another class" "cast" (outcome #(HostCalls/use (source "a" (java.util.ArrayList.)))))
(check "null" ["null" "null"] [(HostCalls/use (source nil (HostCalls$Exact. 2))) (HostCalls/use (source "a" nil))])
(let [e (HostCalls$Exact. 1) f (.getField HostCalls$Exact "label")]
  (dotimes [_ 20000] (HostCalls/label e))
  (check "field" "5" (HostCalls/label e))
  (check "set by reflection" "3" (do (.set f e "abc") (HostCalls/label e)))
  (check "wrong type by reflection" "argument" (outcome #(do (.set f e 5) (HostCalls/label e))))
  (check "wrong type by set!" true (contains? #{"cast" "argument"} (outcome #(do (set! (.label ^HostCalls$Exact e) (identity 5)) (HostCalls/label e)))))
  (check "wrong argument" true (contains? #{"cast" "argument"} (outcome #(HostCalls/label (identity "no")))))
  (check "still" "3" (HostCalls/label e)))
(println "Host calls OK")
