(ns letfn)
(def failures (atom 0))
(defmacro is= [want form]
  `(let [want# ~want got# (try ~form (catch Throwable e# [:threw (class e#)]))]
     (when-not (= want# got#) (swap! failures inc) (println "FAIL" '~form "want" want# "got" got#))))

;; Functions that are only called in tail position.
(defn states [x]
  (let [r (letfn [(a [] (if (= x 1) :one (b 10)))
                  (b [k] (cond (= x 2) [k :two] (= x 3) (c (inc k) :three) :else (d)))
                  (c [k v] (let [z (* 2 k)] [z v]))
                  (d [] (do (swap! (atom 0) inc) :none))]
            (a))]
    [r x]))
(is= [[:one 1] [[10 :two] 2] [[22 :three] 3] [:none 4]] (mapv states [1 2 3 4]))

;; Cycles, with and without recur. They take no stack.
(defn parity [n]
  (letfn [(ev [n] (if (zero? n) :even (od (dec n))))
          (od [n] (if (zero? n) :odd (ev (dec n))))]
    (ev n)))
(is= [:even :odd :even :odd] (mapv parity [0 1 1000000 1000001]))
(defn total [xs]
  (letfn [(go [acc xs] (if (seq xs) (recur (+ acc (first xs)) (rest xs)) (done acc)))
          (done [acc] (if (> acc 100) (go (- acc 100) nil) acc))]
    (go 0 xs)))
(is= [0 6 45 50] (mapv total [nil [1 2 3] (range 10) [75 75]]))

;; Parameters all get their values at once.
(is= [2 1] (letfn [(f [a b n] (if (pos? n) (f b a (dec n)) [a b]))] (f 1 2 3)))

;; A nested form goes on with a function of the outer one, or around a loop.
(defn nested [x]
  (loop [i 0 seen []]
    (letfn [(outer [] (letfn [(p [] (if (= x i) (q) (next-one :p)))
                              (q [] (if (even? i) [:found i seen] (next-one :q)))]
                        (if (< i 5) (p) (next-one :r))))
            (next-one [why] (if (> i 6) [:end seen] (recur-with why)))
            (recur-with [why] [:step why])]
      (let [r (outer)]
        (if (and (= :step (first r)) (< i 8)) (recur (inc i) (conj seen (second r))) r)))))
(is= [[:found 2 [:p :p]] [:end [:p :p :p :q :p :r :r]]] (mapv nested [2 3]))
(is= [3 [0 1 2]] (loop [i 0 acc []] (letfn [(f [] (g)) (g [] [i acc])] (if (= i 3) (f) (recur (inc i) (conj acc i))))))

;; Functions that are values, or whose result is used, are closures as ever.
(is= [1 2 3] (letfn [(f [x] (inc x))] (mapv f [0 1 2])))
(is= 120 (letfn [(fact [n] (if (< n 2) 1 (* n (fact (dec n)))))] (fact 5)))
(is= [5 6] (let [f (letfn [(g [x] (if (> x 4) x (h x))) (h [x] (g (inc x)))] (fn [x] [(g x) (h (g x))]))] (f 2)))
(is= 7 ((letfn [(f [] (g)) (g [] (fn [] 7))] (f))))
(is= [:a :b] (letfn [(f ([] (f :a)) ([x] (g x :b))) (g [x & ys] (into [x] ys))] (f)))
(is= [0 1 2] (letfn [(f [n] (lazy-seq (when (< n 3) (cons n (f (inc n))))))] (vec (f 0))))
(is= [9 8] (let [fs (atom [])] (letfn [(f [n] (swap! fs conj (fn [] n)) (if (> n 8) (f (dec n)) @fs))] (mapv #(%) (f 9)))))

;; Wrong numbers of arguments, exceptions and locals of the same name.
(is= [:threw clojure.lang.ArityException] (letfn [(f [x] x) (g [] (f))] (g)))
(is= :caught (letfn [(f [] (g)) (g [] (throw (ex-info "x" {})))] (try (f) (catch Exception _ :caught))))
(is= [:in 1] (letfn [(f [x] (try (g x) (catch Exception _ [:in x]))) (g [x] (throw (ex-info "x" {})))] (f 1)))
(is= 3 (letfn [(f [g] (g 1)) (g [x] x)] (f (fn [x] (+ x 2)))))
(is= 4 (letfn [(f [] (let [g (fn [] 4)] (g))) (g [] 5)] (f)))
(is= 6 (letfn [(^long f [^long x] (g (inc x))) (g [x] (* 2 x))] (f 2)))
(is= 11 (letfn [(f [x] (letfn [(f [y] (+ x y))] (f 1)))] (f 10)))

;; A case with many characters or integers is a table.
(defn letter [c]
  (case c (\a \e \i \o \u) :vowel (\b \c \d \f \g \h \j \k) :early (\l \m \n \p \q \r \s \t \v \w \x \y \z) :late \~ :far :other))
(is= [:vowel :early :late :far :other :other :other :other :other]
     (mapv letter [\a \k \z \~ \A \} \é nil 97]))
(defn digit [n] (case n (-3 -2 -1) :neg 0 :zero (1 2 3 4 5 6 7 8 9) :small (10 11 12 13 14 15 16 17) :big 500 :far))
(is= [:neg :zero :small :big :far :small :zero] (mapv digit [-3 0 9 17 500 (Integer. 3) (byte 0)]))
(is= [:big :small] (mapv digit [10N (Long. 5)]))
(is= [:threw IllegalArgumentException] (digit 18))
(is= [:threw IllegalArgumentException] (digit 10.0))
(is= [:threw IllegalArgumentException] (digit nil))
(is= [:threw IllegalArgumentException] (digit \a))
(is= [2 0 4] (mapv #(get '{1 2 3 4} % 0) [1 2 3]))
(is= [:c :b :a] (let [xs '(a b c)] (mapv #(keyword (name (nth xs %))) [2 1 0])))
(is= [[:threw IndexOutOfBoundsException] [:threw IndexOutOfBoundsException] :d]
     [(try (nth '(a b c) 3) (catch IndexOutOfBoundsException e [:threw (class e)]))
      (try (nth '(a b c) -1) (catch IndexOutOfBoundsException e [:threw (class e)])) (nth '(a b c) 3 :d)])
(is= [true false false false true false false false]
     (let [a 'a b 'x/a s "a" k :a n 1 c \a]
       [(= a (symbol "a")) (= a b) (= a s) (= a k) (= k (keyword s)) (= a n) (= c s) (= n k)]))

;; A local function that is only called becomes part of the code around it.
(defn cut [s]
  (loop [out [] start 0 at 0]
    (let [add (fn [end] (if (> end start) (conj out (subs s start end)) out))]
      (cond (= at (count s)) (add at)
            (= \space (nth s at)) (recur (add at) (inc at) (inc at))
            :else (recur out start (inc at))))))
(is= [["a" "bc" "d"] [] ["x"]] (mapv cut ["a bc  d" "" " x "]))
(is= [3 5 2] (let [x 1 f (fn [y] (+ x y)) g (let [x 2] (f x))] [g (let [x 4] (f x)) (let [y 1 f2 f] (f2 y))]))
(is= [3 5] (let [x 1 f (fn [y] (+ x y))] [(let [x 2] (f x)) (let [x 4] (f x))]))
(is= [[2 1] [1 2]] (let [f (fn [a b] [b a])] (let [a 1 b 2] [(f a b) (f b a)])))
(is= 55 (let [f (fn [n acc] (if (zero? n) acc (recur (dec n) (+ acc n))))] (f 10 0)))
(is= [10 :c] (let [f (fn [n] (if (neg? n) (throw (ex-info "n" {})) (* 2 n)))] [(f 5) (try (f -1) (catch Exception _ :c))]))
(is= [:threw clojure.lang.ArityException] (let [f (fn [a] a)] (f)))
(is= 6 (let [f (fn [^long a] (* 2 a))] (f 3)))
(is= [:threw ClassCastException] (let [f (fn [^long a] (* 2 a))] (f "a")))
(is= [1 [2 3]] (let [f (fn [a & b] [a b])] (f 1 2 3)))
(is= [0 1 2] (let [n (atom -1) f (fn [] (swap! n inc))] [(f) (f) (f)]))
(is= [4 5] (let [a 4 f (fn [] a) g (fn [] (inc (f)))] [(f) (g)]))
(is= 7 (let [f (fn f [x] (if (> x 6) x (f (inc x))))] (f 1)))
(is= [2 [3 4]] (let [f (fn [x] (letfn [(g [] (h)) (h [] (inc x))] (g)))] [(f 1) (mapv #(inc %) [(f 1) (f 2)])]))
(is= [true true false true false] [(= 1 1) (= [1] '(1)) (= 1 [1]) (not= \a "a") (= nil false)])

;; What belongs to a place in the source is the same for all calls.
(is= [true true true true] (let [f (fn [] (fn [] 1)) r (fn [] (reify Runnable (run [_]))) p (fn [] #"a") v (fn [] [1 2])]
                             [(= (class (f)) (class (f))) (= (class (r)) (class (r))) (identical? (p) (p)) (identical? (v) (v))]))
(def runs (atom 0))
(is= [:caught [nil nil]]
     (let [s (let [v (str "x")] (lazy-seq (let [f (fn [] v) w v] (when (= 1 (swap! runs inc)) (throw (ex-info "q" {}))) (list (f) w))))]
       [(try (seq s) (catch Exception _ :caught)) (seq s)]))

(println (if (zero? @failures) "letfn OK" (str @failures " failures")))
