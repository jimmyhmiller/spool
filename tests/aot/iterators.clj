;; Iterators of vectors, used directly and by library code.
(defn check [what expected actual]
  (when-not (= expected actual) (throw (ex-info (str what) {:expected expected :actual actual}))))
(defn drain [^Iterable c] (let [it (.iterator c)] (loop [out []] (if (.hasNext it) (recur (conj out (.next it))) out))))
(doseq [n [0 1 31 32 33 1023 1024 1025 1056 1057 1100 33000]]
  (let [v (vec (range n))]
    (check (str "size " n) v (drain v))
    (check (str "subvec " n) (vec (range (quot n 3) (quot n 2))) (drain (subvec v (quot n 3) (quot n 2))))
    (check (str "joined " n) (into v v) (drain (into v v)))))
(check "values" [nil false :a [1]] (drain [nil false :a [1]]))
(check "class" "clojure.lang.PersistentVector$2" (.getName (class (.iterator [1]))))
(check "is an Iterator" true (instance? java.util.Iterator (.iterator [1])))
(defn failure [f] (try (f) :none (catch Exception e (.getName (class e)))))
(let [^java.util.Iterator it (.iterator [1 2])]
  (check "repeated hasNext" [true true 1 true 2 false false]
         [(.hasNext it) (.hasNext it) (.next it) (.hasNext it) (.next it) (.hasNext it) (.hasNext it)])
  (check "end" ["java.util.NoSuchElementException" "java.util.NoSuchElementException"] [(failure #(.next it)) (failure #(.next it))])
  (check "remove" "java.lang.UnsupportedOperationException" (failure #(.remove it))))
(let [^java.util.Iterator it (.iterator [1 2 3 4]) seen (atom [])]
  (.next it)
  (.forEachRemaining it (reify java.util.function.Consumer (accept [_ x] (swap! seen conj x))))
  (check "forEachRemaining" [[2 3 4] false] [@seen (.hasNext it)]))
(let [^java.util.Iterator it (.iterator [1 2 3]) seen (atom [])]
  (check "failure in the middle" "java.lang.IllegalStateException"
         (failure #(.forEachRemaining it (reify java.util.function.Consumer (accept [_ x] (swap! seen conj x) (when (= x 2) (throw (IllegalStateException.))))))))
  (check "position after a failure" [[1 2] 3] [@seen (.next it)]))
(check "independent" [1 1 2] (let [v [1 2] a (.iterator v) b (.iterator v)] [(.next a) (.next b) (.next a)]))
(check "iterator-seq" [1 2 3] (iterator-seq (.iterator [1 2 3])))
(check "untyped" [1 2] (let [it (.iterator [1 2])] [(.next it) (.next it)]))
(check "a source that changes type" [[1] [2] [[:a 1]] [3]] (mapv drain [[1] (list 2) {:a 1} (java.util.ArrayList. [3])]))
;; Lists that change
(doseq [make [#(java.util.ArrayList. ^java.util.Collection %) #(java.util.LinkedList. ^java.util.Collection %) #(java.util.Vector. ^java.util.Collection %)]]
  (let [^java.util.List l (make [1 2 3 4])]
    (check "list" [1 2 3 4] (drain l))
    (let [it (.iterator l)]
      (while (.hasNext it) (when (even? (.next it)) (.remove it)))
      (check "remove while iterating" [[1 3] "java.lang.IllegalStateException"] [(vec l) (failure #(.remove it))]))
    (let [it (.iterator l)]
      (.next it) (.add l 9)
      (check "changed meanwhile" [true "java.util.ConcurrentModificationException"] [(.hasNext it) (failure #(.next it))]))
    (let [it (.iterator l)]
      (dotimes [_ 3] (.next it))
      (check "end of a list" [false "java.util.NoSuchElementException"] [(.hasNext it) (failure #(.next it))])
      (.remove l (int 0)) (.remove l (int 0))
      (check "shorter than the position" (not (instance? java.util.LinkedList l)) (.hasNext it)))
    (check "sublist" [2 3] (drain (.subList ^java.util.List (make [1 2 3 4]) 1 3)))
    (let [it (.listIterator ^java.util.List (make [1 2 3]))]
      (check "both ways" [1 2 2 1 false] [(.next it) (.next it) (.previous it) (.previous it) (.hasPrevious it)]))))
(check "unmodifiable" [[1 2] "java.lang.UnsupportedOperationException"]
  (let [l (java.util.Collections/unmodifiableList (java.util.ArrayList. [1 2])) it (.iterator l)] [(drain l) (do (.next it) (failure #(.remove it)))]))
(check "deque" [[1 2 3] [3 2 1]] (let [d (java.util.ArrayDeque. [1 2 3]) it (.descendingIterator d)] [(drain d) [(.next it) (.next it) (.next it)]]))
;; A seq of a list takes its items in chunks of 32
(doseq [make [#(java.util.ArrayList. ^java.util.Collection %) #(java.util.LinkedList. ^java.util.Collection %) #(java.util.Vector. ^java.util.Collection %)]
        n [0 1 31 32 33 64 65 100]]
  (let [^java.util.List l (make (range n)) s (seq l)]
    (check "seq" [(seq (range n)) n (reduce + (range n))] [s (count s) (reduce + 0 s)])
    (when (< 0 n 33)
      (let [s (seq l)] (first s) (.add l :more) (.set l 0 :other) (check "items taken before" (range n) s)))
    (when (> n 32)
      (let [s (seq l)] (first s) (.add l :more)
        (check "changed before the rest" [31 "java.util.ConcurrentModificationException"] [(nth s 31) (failure #(dorun s))])))))
(check "seqs of views" [[2 3] [3 2 1] nil] [(seq (.subList (java.util.ArrayList. [1 2 3 4]) 1 3)) (seq (java.util.ArrayDeque. [3 2 1])) (seq (java.util.ArrayList.))])
;; New lists, and a class of the program with the same short name
(deftype ArrayList [n])
(dotimes [_ 3]
  (check "new lists" [[] [] [1 2] "java.lang.IllegalArgumentException"]
    [(vec (java.util.ArrayList.)) (vec (java.util.ArrayList. 5)) (vec (java.util.ArrayList. ^java.util.Collection (list 1 2))) (failure #(java.util.ArrayList. -1))])
  (check "own class" 7 (.-n (ArrayList. 7)))
  (let [l (java.util.ArrayList. 0)]
    (dotimes [i 50] (.add l i))
    (check "grown" [(range 50) java.util.ArrayList] [l (class l)])))
(check "a child of ArrayList" [2 [1 :two]] (let [l (proxy [java.util.ArrayList] [] (size [] 2))] (.add ^java.util.ArrayList l 1) (.add ^java.util.ArrayList l :two) [(.size ^java.util.ArrayList l) [(.get ^java.util.ArrayList l 0) (.get ^java.util.ArrayList l 1)]]))
;; Many threads that add under a lock of their own, while others make lists
(let [l (java.util.ArrayList.) parts (doall (for [t (range 4)] (future (dotimes [i 2000] (locking l (.add l i)) (count (seq (doto (java.util.ArrayList.) (.add i))))))))]
  (run! deref parts)
  (check "added by threads" [8000 (* 4 (reduce + (range 2000)))] [(.size l) (reduce + (seq l))]))
;; nth of text
(defn letter [s i] (nth s i))
(dotimes [_ 3]
  (check "nth of a string" [\a \c \b :none] [(letter "abc" 0) (letter "abc" 2) (letter "a\u00e9b" 2) (nth "abc" 3 :none)])
  (check "outside of a string" (repeat 3 "java.lang.StringIndexOutOfBoundsException") [(failure #(letter "abc" 3)) (failure #(letter "abc" -1)) (failure #(letter "" 0))]))
;; Threads can share one: no item is lost and nothing breaks
(let [v (vec (range 20000)) it (.iterator v)
      seen (mapv deref (doall (for [_ (range 4)] (future (loop [out #{}] (let [x (try (.next ^java.util.Iterator it) (catch java.util.NoSuchElementException e ::end))] (if (= x ::end) out (recur (conj out x)))))))))]
  (check "shared" true (every? #(every? (set v) %) seen)))
;; interleave of collections of all kinds, and what it takes from lazy ones
(let [m (zipmap (map #(str "k" %) (range 7)) (range 7)) big (zipmap (range 60) (range 60)) v (vec (range 40))]
  (check "interleave" [(mapcat identity m) (mapcat identity big) [0 :a 1 :b] [:a 0 :b 1] nil nil [0 0 1 1 2 2] [\a 1 \b 2] [1 4 2 5] [3 7]]
    [(interleave (keys m) (vals m)) (interleave (keys big) (vals big)) (interleave v [:a :b]) (interleave [:a :b] v)
     (seq (interleave [] [1])) (seq (interleave nil nil)) (interleave (range 3) (map identity (range 3))) (interleave "ab" [1 2])
     (interleave (list 1 2) (object-array [4 5])) (interleave (subvec [1 2 3] 2) (rest [6 7]))])
  (check "interleave long" (mapcat #(list % (- %)) (range 1000)) (interleave (range 1000) (map - (range))))
  (check "interleave more" [1 4 7 2 5 8] (interleave [1 2 3] [4 5 6] [7 8]))
  (check "interleave parts" [true [] 0 [1 2 3] 14] [(= (interleave (vals m) (keys m)) (interleave (vals m) (keys m))) (interleave) (count (interleave {} {})) (next (interleave [0 2] [1 3 4])) (count (interleave (keys m) (vals m)))])
  (let [log (atom []) note (fn [x] (swap! log conj x) x) step (fn step [n] (lazy-seq (note n) (cons n (step (inc n)))))
        s (interleave (step 0) (step 100))]
    (check "interleave is lazy" [[] 0 [0 100] 1 [0 100 1 101]] [@log (first s) @log (nth s 2) @log]))
  (let [xs (interleave [1 nil 3] [:a false :c])]
    (check "walk" [[1 :a nil false 3 :c] 1 [:a nil false 3 :c] [:a nil false 3 :c] 6 nil false] [(vec xs) (first xs) (rest xs) (next xs) (count xs) (nth xs 2) (chunked-seq? (seq xs))])))
;; Iterators of sequences that are places in a vector.
(defn drain [^Iterable xs] (let [it (.iterator xs)] (loop [out []] (if (.hasNext it) (recur (conj out (.next it))) out))))
(assert (= [[2 3] [1 2 3] (vec (range 1 70)) [[:a 1] [:b 2]] [] [1 nil false]]
           [(drain (next [1 2 3])) (drain (seq [1 2 3])) (drain (rest (vec (range 70)))) (drain (sort-by key {:b 2 :a 1})) (drain (rest [1])) (drain (seq [1 nil false]))]))
(let [it (.iterator ^Iterable (next [1 2 3])) seen (atom [])]
  (.next it) (.forEachRemaining it (reify java.util.function.Consumer (accept [_ x] (swap! seen conj x))))
  (assert (= [[3] false :end] [@seen (.hasNext it) (try (.next it) (catch java.util.NoSuchElementException _ :end))])))
(assert (= [[[:a 1] [:b 2]] [[:b 1] [:a 1]] [:b :a] [1 -1]]
           [(sort-by key {:b 2 :a 1}) (sort-by val {:b 1 :a 1}) (sort-by {:a 2 :b 1} [:a :b]) (sort-by - [-1 1])]))
(assert (= :bad (try (sort-by #(throw (ex-info (str %) {})) [1 2]) (catch Exception _ :bad))))
(println "Iterators OK")
(shutdown-agents)
