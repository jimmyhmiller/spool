; An ArrayList starts in one block with its first storage, and grows out of it.
(import '[java.util ArrayList Iterator ConcurrentModificationException] '[java.lang.ref WeakReference])
(defn check [label expected actual]
  (assert (= expected actual) (str label ": expected " (pr-str expected) ", got " (pr-str actual))))
(defn filled [n] (let [l (ArrayList.)] (dotimes [i n] (.add l i)) l))
(doseq [n [0 1 3 4 5 9 10 11 16 40 1000]]
  (check (str "items " n) (range n) (vec (.toArray (filled n))))
  (check (str "sized " n) (range 20) (let [l (ArrayList. (int (max n 0)))] (dotimes [i 20] (.add l i)) (vec l))))
(let [^ArrayList l (filled 4)]
  (.add l 0 :first) (.add l :last)
  (check "insert at growth" [:first 0 1 2 3 :last] (vec l))
  (.remove l (int 0)) (.set l 1 :x)
  (check "edits" [0 :x 2 3 :last] (vec l))
  (check "sublist" [:x 2] (vec (.subList l 1 3)))
  (.trimToSize l) (.ensureCapacity l 100) (.add l 9)
  (check "capacity" [0 :x 2 3 :last 9] (vec l)))
(let [lists (doall (for [i (range 3000)] (doto (ArrayList.) (.add (str i)))))]
  (dotimes [_ 30] (reduce conj [] (range 20000)))
  (doseq [^ArrayList l lists] (dotimes [j 6] (.add l (str j))))
  (dotimes [_ 30] (reduce conj [] (range 20000)))
  (check "after collections" (for [i (range 3000)] (into [(str i)] (map str (range 6)))) (map vec lists)))
(let [l (filled 3) it (.iterator l)]
  (check "iterator" [true 0] [(.hasNext it) (.next it)])
  (.add l 7)
  (check "comodification" :cme (try (.next it) (catch ConcurrentModificationException _ :cme))))
; The iterators of views, and one that is made while the list is locked.
(defn walk [^Iterable c] (let [it (.iterator c)] (loop [v []] (if (.hasNext it) (recur (conj v (.next it))) v))))
(let [^ArrayList l (filled 6) seen (atom [])]
  (dotimes [_ 3] (check "walk" [[0 1 2 3 4 5] [2 3] []] [(walk l) (walk (.subList l 2 4)) (walk (ArrayList.))]))
  (check "unmodifiable" [0 1 2 3 4 5] (walk (java.util.Collections/unmodifiableList l)))
  (.forEach l (reify java.util.function.Consumer (accept [_ x] (swap! seen conj (count (walk l))))))
  (check "within an operation" [6 6 6 6 6 6] @seen)
  (check "end" :none (let [it (.iterator (ArrayList.))] (try (.next it) (catch java.util.NoSuchElementException _ :none))))
  (let [it (.iterator l)] (.next it) (.remove it) (check "remove" [1 2 3 4 5] (vec l))))
; Functions with no, few and many captured values.
(let [fs (fn [a b c d e] [(fn [] 0) (fn [] a) (fn [] [a b]) (fn [] [a b c]) (fn [] [a b c d]) (fn [] [a b c d e])])]
  (check "captured" [0 1 [1 2] [1 2 3] [1 2 3 4] [1 2 3 4 5]] (mapv #(%) (fs 1 2 3 4 5))))
; Methods of records, deftypes and values of the runtime at one call site.
(defprotocol Sized (size-of [x]))
(defrecord R [a] java.util.function.Supplier (get [_] a))
(deftype T [a] java.util.function.Supplier (get [_] a))
(defn supply [^java.util.function.Supplier s] (.get s))
(extend-protocol Sized nil (size-of [_] 0) Long (size-of [x] x) String (size-of [s] (count s)) R (size-of [r] (:a r)) T (size-of [t] (supply t)))
(dotimes [_ 3]
  (check "suppliers" [1 2 3 4] (mapv supply [(R. 1) (T. 2) (reify java.util.function.Supplier (get [_] 3)) (R. 4)]))
  (check "protocols" [0 7 3 1 2] (mapv size-of [nil 7 "abc" (R. 1) (T. 2)]))
  (check "no receiver" :npe (try (supply nil) (catch NullPointerException _ :npe))))
(check "truth" [:no :no :yes :yes :yes] (mapv (fn [x] (if x :yes :no)) [nil false true 0 ""]))
; Items that a list has no more do not stay alive with it.
(let [l (ArrayList.) refs (doall (for [i (range 4)] (let [o (Object.)] (.add l o) (WeakReference. o))))]
  (dotimes [i 8] (.add l i))
  (.clear l)
  (loop [n 0] (System/gc) (when (and (< n 50) (some #(.get ^WeakReference %) refs)) (reduce conj [] (range 20000)) (recur (inc n))))
  (check "items that were cleared" true (<= (count (filter #(.get ^WeakReference %) refs)) 1))
  (check "still a list" 0 (.size l)))
; Calls of objects with two arguments and of maps with a default.
(let [f (reify clojure.lang.IFn (invoke [_ a] [a]) (invoke [_ a b] [a b]) (invoke [_ a b c] [a b c]))]
  (check "reify calls" [[1] [1 2] [1 2 3]] [(f 1) (f 1 2) (f 1 2 3)])
  (check "reduce with it" [[0 1] 2] (reduce f [0 1 2])))
(check "map with default" [1 :no] [({:a 1} :a :no) ({:a 1} :b :no)])
;;; The methods that loops call, with and without hints, on lists and
;;; iterators of every kind. Each list is made twice, for the two ways.
(defmacro answer [x] `(try (let [r# ~x] (if (instance? java.util.Iterator r#) :iterator r#)) (catch Throwable e# [:throws (class e#)])))
(defn walk [^java.util.Iterator it] (loop [out []] (if (.hasNext it) (recur (conj out (.next it))) [out (.hasNext it) (boolean (.hasNext it)) (if (not (.hasNext it)) :end :more) (answer (.next it))])))
(defn walk-slow [it] (loop [out []] (if (apply (fn [x] (.hasNext x)) [it]) (recur (conj out (. it next))) [out (.hasNext it) (.hasNext it) (if (.hasNext it) :more :end) (answer (. it next))])))
(defn grow [^java.util.Collection l x] (let [a (answer (.add l x))] (.add l nil) (when-not (.add l 1.5) (throw (Error. "add"))) [a (.size l)]))
(def makers
  [#(java.util.ArrayList.) #(java.util.ArrayList. 1) #(java.util.ArrayList. ^java.util.Collection (range 40)) #(java.util.LinkedList. [1 2 3]) #(java.util.Vector. [1 2]) #(java.util.HashSet. [:a])
   #(java.util.ArrayDeque. [1 2]) #(java.util.Collections/synchronizedList (java.util.ArrayList. [1 2])) #(.subList (java.util.ArrayList. [1 2 3 4]) 1 3)
   #(java.util.concurrent.CopyOnWriteArrayList. [1 2]) #(java.util.TreeSet. [3 1 2])])
(doseq [[i make] (map-indexed vector makers)]
  (check ["walk" i] (walk-slow (.iterator (make))) (walk (.iterator (make))))
  (when-not (#{5 6 10} i)
    (let [l (make) n (.size l)] (check ["grow" i] [true (+ n 3)] (grow l :x)) (check ["grown" i] (concat (make) [:x nil 1.5]) (seq l)) (check ["walk again" i] (vec l) (first (walk (.iterator l)))))))
(check "maps" [[[1 2]] false false :end [:throws java.util.NoSuchElementException]] (walk (.iterator {1 2})))
(check "no list" [:throws java.lang.UnsupportedOperationException] (answer (.add ^java.util.List [1] 2)))
(check "no change" [:throws java.lang.UnsupportedOperationException] (answer (.add (java.util.Collections/unmodifiableList (java.util.ArrayList. [1])) 2)))
(defn tell [^java.util.Iterator x] [(if (.hasNext x) :yes :no) (.next x)])
(check "own iterator" [:yes 7] (tell (reify java.util.Iterator (hasNext [_] true) (next [_] 7))))
(check "own collection" [:throws java.lang.IllegalStateException] (answer (.add ^java.util.Collection (proxy [java.util.AbstractList] [] (size [] 0) (get [i] 0) (add [x] (throw (IllegalStateException.)))) 1)))
(check "nil" [[:throws NullPointerException] [:throws NullPointerException]] [(answer (tell nil)) (answer (let [^java.util.List l nil] (.add l 1)))])
(let [l (java.util.ArrayList. [1 2 3]) it (.iterator l)]
  (check "first" 1 (.next it)) (.add l 4)
  (check "changed" [true [:throws java.util.ConcurrentModificationException]] [(.hasNext it) (answer (.next it))]))
(let [l (java.util.ArrayList. [1 2 3]) it (.iterator l)]
  (check "remove" [1 2] [(.next it) (.next it)]) (.remove it) (check "removed" [[1 3] 3 false] [(vec l) (.next it) (.hasNext it)])
  (.clear l) (check "cleared" [true 0] [(.hasNext it) (.size l)]))
(let [l (java.util.ArrayList. [1 2 3]) back (.listIterator l 3)]
  (check "backwards" [false 3 true] [(.hasNext back) (.previous back) (.hasNext back)]))
(let [l (java.util.ArrayList.)]
  (locking l (dotimes [i 100] (.add l (str i))) (check "locked" 4950 (let [it (.iterator l)] (loop [s 0] (if (.hasNext it) (recur (+ s (parse-long (.next it)))) s))))))
; Old lists keep the new items alive.
(let [l (java.util.ArrayList.)] (dotimes [i 200000] (.add l (str "item" i)) (when (zero? (rem i 50000)) (System/gc)))
  (check "kept" true (every? true? (map #(= %1 (str "item" %2)) l (range)))) (check "kept all" 200000 (.size l)))
(let [l (java.util.Collections/synchronizedList (java.util.ArrayList.)) plain (java.util.ArrayList.)
      threads (mapv (fn [t] (Thread. (fn [] (dotimes [i 5000] (.add l [t i]) (locking plain (.add plain (str t "-" i))))))) (range 4))]
  (run! #(.start ^Thread %) threads) (run! #(.join ^Thread %) threads)
  (check "threads" [20000 20000 20000] [(.size l) (.size plain) (count (set (first (walk (.iterator plain)))))]))
(println "ArrayList OK")
