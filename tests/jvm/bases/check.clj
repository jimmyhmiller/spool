;; Classes of a library that extend abstract classes of Java and Clojure (Bases.java).
(import '(fixture Bases$Add Bases$Less Bases$Rest Bases$Count Bases$LateEntry Bases$Pipe Bases$Loud Bases$Doubling Bases$Event Bases$Names Bases$Direct Bases$Upto Bases$Sum Bases$Tick Bases$Brackets Bases$Cells Bases$Overloads Bases$More))
(defmacro said [form] `(try ~form (catch Throwable e# [(class e#) (ex-message e#)])))
(let [add (Bases$Add. 10)]
  (assert (= [11 13 [11 12] 15 true false] [(add 1) (add 1 2) (mapv add [1 2]) (apply add [2 3]) (ifn? add) (fn? add)]))
  (assert (= [clojure.lang.ArityException "Wrong number of args (0) passed to: fixture.Bases/Add"] (said (add))))
  (assert (= [clojure.lang.ArityException "Wrong number of args (3) passed to: fixture.Bases/Add"] (said (add 1 2 3)))))
(let [less (Bases$Less.)]
  (assert (= [[1 2 3] true -1 {:a 1} true] [(sort less [3 1 2]) (fn? less) (.compare ^java.util.Comparator less 1 2) (meta (with-meta less {:a 1})) ((with-meta less {:a 1}) 1 2)])))
(let [rest (Bases$Rest.)]
  (assert (= [[1 nil] [1 [2]] [1 [2 3]]] [(rest 1) (rest 1 2) (apply rest [1 2 3])]))
  (assert (= clojure.lang.ArityException (first (said (rest))))))
(let [s (Bases$Count. 3)]
  (assert (= [3 [3 2 1] 3 true true (hash [3 2 1]) "(3 2 1)" [2 1] [0 3 2 1] 6 2]
             [(count s) (vec s) (first s) (= s [3 2 1]) (= [3 2 1] s) (hash s) (pr-str s) (rest s) (cons 0 s) (reduce + s) (second s)])))
(let [e (Bases$LateEntry. :k)]
  (assert (= [:k "late :k" [:k "late :k"] true {:k "late :k"} 2 true] [(key e) (val e) (vec e) (= e [:k "late :k"]) (into {} [e]) (count e) (map-entry? e)])))
(let [q (Bases$Pipe.)]
  (assert (= [true true true [1 2 3] 1 1 2 "[2, 3]" true] [(.add q 1) (.addAll q [2 3]) (.contains q 2) (vec q) (.element q) (.remove q) (.peek q) (str q) (.offer q 4)]))
  (assert (= [IllegalStateException "Queue full"] (said (.add q 5))))
  (.clear q)
  (assert (= [true java.util.NoSuchElementException java.util.NoSuchElementException] [(.isEmpty q) (first (said (.remove q))) (first (said (.element q)))])))
(assert (= ["ABC" 97] [(slurp (Bases$Loud. (java.io.StringReader. "abc"))) (.read (Bases$Loud. (java.io.StringReader. "abc")))]))
(assert (= "aabbXcd" (let [w (java.io.StringWriter.) d (Bases$Doubling. w)] (.write d (int \a)) (.write d (int \b)) (.write d "Xcd" 0 3) (.flush d) (str w))))
(let [e (Bases$Event. :here "it")]
  (assert (= [:here :here "it" "fixture.Bases$Event[source=:here]"] [(.getSource e) (.origin e) (.what e) (str e)]))
  (assert (= [IllegalArgumentException "null source"] (said (Bases$Event. nil "it")))))
(let [n (Bases$Names.)]
  (assert (= ["String" "String" 1 nil "String" 2] [(.get n String) (.get n String) (.computed n) (.remove n String) (.get n String) (.computed n)])))
(let [d (Bases$Direct.)]
  (assert (= [5 [1 2] 7 true] [(.get (.submit d ^Callable (fn [] 5))) (mapv (fn [^java.util.concurrent.Future f] (.get f)) (.invokeAll d [(fn [] 1) (fn [] 2)]))
                          (.invokeAny d [(fn [] 7)]) (do (.close d) (.isShutdown d))])))
(assert (= [[0 1 2] 3 true] [(vec (iterator-seq (java.util.Spliterators/iterator (Bases$Upto. 3)))) (.estimateSize (Bases$Upto. 3)) (.hasCharacteristics (Bases$Upto. 3) 16)]))
(assert (= [499500 499500] [(.invoke (java.util.concurrent.ForkJoinPool. 3) (Bases$Sum. 0 1000)) (.invoke (Bases$Sum. 0 1000))]))
(let [t (java.util.Timer. true) task (Bases$Tick.)]
  (.schedule t task 1 1)
  (assert (.await (.latch task) 10 java.util.concurrent.TimeUnit/SECONDS))
  (assert (= [true false] [(.cancel task) (.cancel task)])))
(let [f (Bases$Brackets.)]
  (assert (= ["<5>" "a"] [(.format f 5) (.parseObject f "<a>")]))
  (assert (= [java.text.ParseException "Format.parseObject(String) failed"] (said (.parseObject f "a")))))
(let [c (Bases$Cells.)]
  (assert (= [6 6 16 true -2147483648 7 18 18 18 true true false true "c" "c!"] (vec (.run c))))
  (assert (= 40000 (.race c 4 10000)))
  (assert (= [RuntimeException IllegalArgumentException IllegalArgumentException] (mapv #(first (said (Bases$Cells/wrong %))) ["none" "plain" "j"]))))
;; A hint says which overload a null is for.
(defn string [^String s] (Bases$Overloads/of s))
(defn object [^Object s] (Bases$Overloads/of s))
(defn on [^Bases$Overloads x ^Number n ^String s] (.on x n s))
(let [calls (atom 0)
      once (fn [x] (swap! calls inc) x)]
  (assert (= ["String null" "String a" "Object null" "Object a"] [(string nil) (string "a") (object nil) (object "a")]))
  (assert (= ["Class null" "Class null"] [(Bases$Overloads/of ^Class (once nil)) (Bases$Overloads/of ^Class (cast Class nil))]))
  (assert (= 1 @calls))
  (assert (= ["Number, String" "Number, String" "More: Number, String"] [(on (Bases$Overloads. "") 1 nil) (on (Bases$Overloads. "") nil nil) (on (Bases$More.) 1 nil)]))
  (assert (= NullPointerException (first (said (on nil 1 nil)))))
  (assert (= "Number, Class" (.on (Bases$More.) ^Number (identity 1) ^Class (identity nil))))
  (assert (= ["String null" "Integer null" "Object, Integer"]
             [(.made (Bases$Overloads. ^String (identity nil))) (.made (Bases$Overloads. ^Integer (identity nil))) (.made (Bases$Overloads. (Object.) ^Integer (identity nil)))]))
  (assert (= ["Class null" "Object null"] [(^[Class] Bases$Overloads/of nil) (^[Object] Bases$Overloads/of nil)]))
  (assert (= [["String null"] ["Class null"]] [(mapv ^[String] Bases$Overloads/of [nil]) (mapv ^[Class] Bases$Overloads/of [nil])]) "param tags of a value"))
(println "Java base class checks passed")
