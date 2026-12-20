(ns keyword-symbols)
; Symbols of keywords, and lookups by keys that are equal without being the same object.
(defn check [what expected actual]
  (when-not (= expected actual) (throw (ex-info (str what ": expected " (pr-str expected) ", got " (pr-str actual)) {}))))
(defn sym [k] (.sym ^clojure.lang.Keyword k))
(defn fresh [& parts] (apply str parts))
(defrecord Pair [l r])
(deftype Same [n] Object (hashCode [_] 7) (equals [_ o] (and (instance? Same o) (= n (.-n ^Same o))))
  clojure.lang.IHashEq (hasheq [_] 7))
(defn names []
  (doseq [k [:a :b/c :long-name/with.dots :a]]
    (check "sym" (symbol (namespace k) (name k)) (sym k))
    (check "one symbol" true (identical? (sym k) (sym k)))
    (check "symbol of a keyword" true (identical? (sym k) (symbol k)))
    (check "hash of a symbol" (hash (symbol (namespace k) (name k))) (hash (sym k)))
    (check "hash of a keyword" (hash k) (hash (keyword (namespace k) (name k))))
    (check "a name is no keyword" false (= k (sym k))))
  (let [s (with-meta (sym :a) {:x 1})]
    (check "meta of a copy" {:x 1} (meta s)) (check "no meta" nil (meta (sym :a))) (check "equal" s (sym :a)))
  (check "in threads" 1 (count (into #{} (map #(System/identityHashCode @%)) (mapv (fn [_] (future (sym :in-threads))) (range 16))))))
(defn lookups [m]
  (let [n (count m)]
    (doseq [[k v] m]
      (check "get" v (get m k)) (check "get with default" v (get m k ::none)) (check "call" v (m k))
      (check "find" [k v] (find m k)) (check "transient" v (get (transient m) k)) (check "transient default" v (get (transient m) k ::none))
      (when (string? k) (check "equal text" v (get m (fresh (subs k 0 1) (subs k 1)))))
      (when (symbol? k) (check "equal symbol" v (get m (symbol (namespace k) (name k)))) (check "not the keyword" nil (get m (keyword k)))))
    (doseq [k [nil -1 99999 1.5 "none" 'none :none \z [1 2 3] (Same. -5) 100000000000000000000N]]
      (check "absent" nil (get m k)) (check "default" ::none (get m k ::none)) (check "absent, transient" nil (get (transient m) k))
      (check "no pair" nil (find m k)) (check "absent default, transient" ::none (get (transient m) k ::none)))
    (check "count" n (count m))))
(defn mixed [n]
  (into {} (mapcat (fn [i] [[i (- i)] [(str "k" i) i] [(symbol (str "s" i)) (str i)] [(symbol "n" (str "s" i)) i] [(keyword (str "k" i)) i]
                            [[i i] i] [(Same. i) i] [(+ i 0.25) i] [(Pair. i 1) i]])) (range n)))
(defn after []
  (let [t (transient {:a 1 "b" 2}) _ (persistent! t)]
    (check "used transient" :thrown (try (get t :a) (catch IllegalAccessError _ :thrown))))
  (check "integers of all kinds" :x (get (zipmap (range 100) (repeat :x)) 5N))
  (check "bytes" :x (get (zipmap (range 100) (repeat :x)) (byte 5)))
  (check "set" 5 (get (transient (set (range 100))) 5)) (check "vector" 5 (get (transient (vec (range 100))) 5))
  (check "nil value" nil (get (assoc (zipmap (range 100) (range)) :n nil) :n ::none)))
(dotimes [_ 20] (names) (lookups (mixed 1)) (lookups (mixed 20)) (lookups {"x" 1 :a 2}) (after))
(println "Keyword symbols OK")
