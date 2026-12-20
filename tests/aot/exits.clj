;; Loops that the numeric kernel leaves in the middle.
(defn check [what expected actual] (when-not (= expected actual) (throw (ex-info (str what) {:expected expected :actual actual}))))
(defn scan [^String s]
  (let [n (.length s) out (StringBuilder.)]
    (loop [i 0 found 0]
      (if (= i n) (do (.append out "end") [(str out) i found])
        (let [c (int (.charAt s i))]
          (if (= c 32) (do (.append out "space") [(str out) i found])
            (recur (unchecked-inc i) (+ found (if (even? c) 1 0)))))))))
(check "scan" [["end" 6 3] ["space" 3 1] ["end" 0 0] ["space" 2 1]] (map scan ["abcdef" "abc def" "" "éb c"]))
(defn chars-until [^chars cs]
  (let [end (alength cs)]
    (loop [i (int 0)]
      (if (= i end) (str "none" i)
        (case (aget cs i) \" (str "quote" (String. cs 0 i)) \\ (str "slash" i) (recur (unchecked-inc-int i)))))))
(check "chars" ["none3" "quoteab" "slash1" "quote\u1234"] (map #(chars-until (char-array %)) ["abc" "ab\"c" "a\\" "\u1234\""]))
(defn untyped [xs]
  (loop [i 0 s 0]
    (if (= i (alength xs)) [:sum s]
      (let [x (aget xs i)] (if (zero? x) [:zero i s (vec (take 2 (seq xs)))] (recur (inc i) (+ s x)))))))
(check "untyped" [[:sum 6] [:zero 1 1 [1 0]] [:sum 6.5] [:sum 6] [:sum 7] [:zero 2 5 [2 3]] [:sum 3N]]
  (map untyped [(long-array [1 2 3]) (int-array [1 0 3]) (double-array [1.5 2 3]) (byte-array [1 2 3]) (short-array [3 4])
                (object-array [2 3 0]) (object-array [1N 2N])]))
;; Continues in the general loop after it left the specialized one.
(defn mixed [n]
  (let [log (atom [])]
    (loop [i 0 s 0]
      (cond (>= i n) [@log i s]
            (= 0 (rem (+ i 1) 7)) (do (swap! log conj [i s]) (recur (+ i 1) (* s 2)))
            :else (recur (inc i) (+ s i))))))
(defn mixed-model [n]
  (reduce (fn [[l i s] j] (if (= 0 (rem (+ j 1) 7)) [(conj l [j s]) (+ j 1) (* s 2)] [l (inc j) (+ s j)])) [[] 0 0] (range n)))
(check "mixed" (map mixed-model [0 5 7 8 40]) (map mixed [0 5 7 8 40]))
;; Overflows inside the loop, with values too large for a tagged integer.
(defn big [n] (loop [i 0 x 1 d 0.5] (if (= i n) (str x " " d) (recur (inc i) (*' x 3) (+ d 1)))))
(check "big" ["1 0.5" "4052555153018976267 39.5" "12157665459056928801 40.5" "36472996377170786403 41.5"] (map big [0 39 40 41]))
(defn large [n] (loop [i 0 x 4611686018427387900] (if (= i n) (str x) (recur (inc i) (+ x 1)))))
(check "large" ["4611686018427387900" "4611686018427387910"] (map large [0 10]))
(defn doubles [n] (loop [i 0 d 1.0] (if (< d n) (recur (inc i) (* d 1.5)) (vector i d))))
(check "doubles" [0 1.0] (doubles 1))
(check "doubles 2" [6 11.390625] (doubles 10))
;; A loop that collects into a vector or a map before it leaves.
(defn collect [n stop] (loop [i 0 v []] (cond (= i n) v (= i stop) (str "stop " v) :else (recur (inc i) (conj v i)))))
(check "collect" [[0 1 2] "stop [0 1]" [] "stop []"] [(collect 3 9) (collect 9 2) (collect 0 1) (collect 1 0)])
(defn table [n stop] (loop [i 0 m {}] (cond (= i n) m (= i stop) (pr-str m) :else (recur (inc i) (assoc m i (* i i))))))
(check "table" [{0 0 1 1 2 4} "{0 0, 1 1}"] [(table 3 9) (table 9 2)])
;; Errors come from the iteration that has them.
(defn past [^String s] (loop [i 0] (if (= (.charAt s i) \x) (str "x" i) (recur (inc i)))))
(check "past" ["x2" :bounds] [(past "abx") (try (past "ab") (catch StringIndexOutOfBoundsException e :bounds))])
(defn past-array [a] (loop [i 0] (if (= 9 (aget a i)) (str "nine" i) (recur (inc i)))))
(check "past array" ["nine1" :bounds] [(past-array (int-array [1 9])) (try (past-array (long-array [1])) (catch ArrayIndexOutOfBoundsException e :bounds))])
;; Redefinition during the loop is seen by the general part.
(defn narrow [n] (loop [i (int 0)] (if (= i n) (str i) (recur (unchecked-add-int i 3)))))
(check "narrow" ["0" "9"] (map narrow [0 9]))
(defn wrap [] (loop [i (int 2147483640) k 0] (if (neg? i) (str i " " k) (recur (unchecked-add-int i 3) (inc k)))))
(check "wrap" "-2147483647 3" (wrap))
;; Nested loops, and captured variables.
(defn nested [^String s n]
  (let [f (fn [k] (loop [i 0 c 0] (if (= i (.length s)) (str c) (recur (inc i) (if (= (int (.charAt s i)) k) (inc c) c)))))]
    (loop [j 0 acc 0]
      (if (= j n) [(f 97) acc]
        (let [m (loop [i 0 c 0] (if (= i (.length s)) c (recur (inc i) (+ c (int (.charAt s i))))))]
          (if (> acc 100000) (throw (ex-info "large" {:j j :acc acc})) (recur (inc j) (+ acc m))))))))
(check "nested" ["2" 1170] (nested "abab" 3 ) )
(check "nested throw" {:j 257 :acc 100230} (try (nested "abab" 1000) (catch Exception e (ex-data e))))
(defn booleans [^String s] (loop [i 0 seen false] (if (= i (.length s)) (if seen (str "seen" i) (str "not" i)) (recur (inc i) (or seen (= \z (.charAt s i)))))))
(check "booleans" ["seen3" "not2" "not0"] (map booleans ["azb" "ab" ""]))
; Elements of collections whose kind only shows at run time, with values that
; the function has captured.
(defn matcher [part next] (let [size (count part)]
  (fn [i end s] (when-not (< end (+ i size)) (loop [j 0] (if (= j size) (next (+ i size)) (when (= (nth s (+ i j)) (nth part j)) (recur (inc j)))))))))
(let [on (fn [i] [:at i])]
  (check "matchers" [[:at 4] nil nil [:at 4] [:at 3] [:at 3] nil [:at 0]]
         [((matcher "abc" on) 1 4 "xabc") ((matcher "abd" on) 1 4 "xabc") ((matcher "abc" on) 1 3 "xab") ((matcher [1 2 3] on) 1 4 [0 1 2 3])
          ((matcher "\u00e91" on) 1 3 "x\u00e91") ((matcher ["a" nil] on) 1 3 [0 "a" nil]) ((matcher [1 2] on) 0 2 [1 3]) ((matcher "" on) 0 0 "")])
  (check "outside" :bounds (try ((matcher "abc" on) 1 4 "xab") (catch StringIndexOutOfBoundsException e :bounds)))
  (check "outside vector" :bounds (try ((matcher [1 2 3] on) 1 4 [0 1 2]) (catch IndexOutOfBoundsException e :bounds))))
(defn stop-at [end] (fn [s i n] (loop [seen? false j i] (if (= j n) [:end seen?] (let [c (nth s j)] (cond (= c end) [j seen?] (= c \%) (recur true (inc j)) :else (recur seen? (inc j))))))))
(check "stops" [[4 true] [:end true] [:end true] [1 false] [:end false]]
       [((stop-at \/) "ab%c/d" 0 6) ((stop-at nil) "ab%c/d" 0 6) ((stop-at \z) "ab%c/d" 0 6) ((stop-at 2) [1 2] 0 2) ((stop-at \z) "" 0 0)])
(println "Exits OK")
