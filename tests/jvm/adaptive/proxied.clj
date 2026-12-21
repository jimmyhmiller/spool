;; Proxies of linked Java classes. The JVM gives the same results.
(import '(fixture Proxied Proxied$Shape Proxied$Square Proxied$Closed))
(defn check [what expected actual]
  (when-not (= expected actual) (println "FAIL" what "expected" (pr-str expected) "got" (pr-str actual))))
(defn shape [side & more]
  (if-let [scale (first more)]
    (proxy [Proxied$Shape] [(int side) (long scale)] (corners [] 7))
    (proxy [Proxied$Shape] [(int side)]
      (corners [] 3)
      (area [] (+ 1000 side))
      (label [] "mine")
      (toString [] (str "<" side ">")))))
(def warm (Proxied/shapes 3))
(def before (Proxied/sum warm 60000))
(let [a (shape 5) b (shape 6 10) s (Proxied$Square. 9)]
  (check "constructed" [5 6 9] [(Proxied/side a) (Proxied/side b) (Proxied/side s)])
  (check "no overrides in the constructor" ["shape" "shape"] [(.last ^Proxied$Shape a) (.last ^Proxied$Shape b)])
  (check "virtual calls in the superclass" [2010 360] [(.twice ^Proxied$Shape a) (.twice ^Proxied$Shape b)])
  (check "by name" [3 1005 7 36] [(.corners a) (.area a) (.corners b) (.area b)])
  (check "default method" ["named mine" "named shape"] [(Proxied/describe a) (Proxied/describe b)])
  (check "protected" "hidden 5" (.reveal ^Proxied$Shape a))
  (check "public field" 0.5 (.weight ^Proxied$Shape a))
  (check "text" "<5>" (str a))
  (check "text of the superclass" true (.startsWith (str b) "user.proxy$fixture.Proxied$Shape$"))
  (check "identity" [true false true false] [(Proxied/same a a) (Proxied/same a b) (= a a) (= a b)])
  (check "a key" [:a :b nil] (let [m {a :a b :b}] [(m a) (m b) (m s)]))
  (check "class" [true true true false] [(instance? Proxied$Shape a) (instance? fixture.Proxied$Named a)
                                         (instance? clojure.lang.IProxy a) (instance? Proxied$Square a)])
  ; The same compiled code now meets proxies.
  (let [xs (into-array Proxied$Shape [(Proxied$Square. 1) a (Proxied$Square. 2) b])
        one (fn [side scale area corners] (+ side (* scale 3) area corners (* scale area)))
        expected (loop [i 0 sum 0 sides [1 5 2 6]]
                   (if (= i 60000) sum
                     (let [k (mod i 4) side (sides k)
                           r (case k 1 (one side 2 1005 3) 3 (one side 10 (* side side) 7) (one side 2 (* side side) 4))]
                       (recur (inc i) (unchecked-add (unchecked-multiply sum 31) r) (update sides k bit-xor 1)))))]
    (check "hot fields and calls" expected (Proxied/sum xs 60000)))
  (update-proxy a {"area" (fn [this] 1) "corners" (fn [this] (proxy-super area))})
  (check "changed" [1 2] [(.area a) (.twice ^Proxied$Shape a)])
  (update-proxy a {"area" nil})
  (check "back to the superclass" [25 50] [(.area a) (.twice ^Proxied$Shape a)])
  (check "abstract" :unsupported
         (try (.corners ^Proxied$Shape (proxy [Proxied$Shape] [(int 1)])) (catch UnsupportedOperationException _ :unsupported)))
  (check "super" 49 (.area ^Proxied$Shape (proxy [Proxied$Shape] [(int 7)] (area [] (let [^Proxied$Shape this this] (proxy-super area))))))
  (check "with an interface" ["shape" 1]
         (let [p (proxy [Proxied$Square Comparable] [(int 4)] (compareTo [other] 1))] [(.label p) (compare p 3)]))
  (check "final" :final (try (eval '(proxy [fixture.Proxied$Closed] [])) (catch Throwable _ :final))))
(check "unchanged" before (Proxied/sum (Proxied/shapes 3) 60000))
(println "Proxied OK")
