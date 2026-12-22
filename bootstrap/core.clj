;; These operations are part of Spool's host contract. Their state lives in
;; ordinary compiled Clojure closures. The primitive collection operations
;; they use are supplied by the Spool runtime.


(defn concat
  ([] (lazy-seq nil))
  ([xs] (lazy-seq xs))
  ([xs ys]
   (lazy-seq
     (if-let [s (seq xs)]
       (if (chunked-seq? s)
         (chunk-cons (chunk-first s) (concat (chunk-rest s) ys))
         (cons (first s) (concat (rest s) ys)))
       ys)))
  ([xs ys & more]
   (let [step (fn step [cur tail]
                (lazy-seq
                  (if-let [s (seq cur)]
                    (if (chunked-seq? s)
                      (chunk-cons (chunk-first s) (step (chunk-rest s) tail))
                      (cons (first s) (step (rest s) tail)))
                    (when tail (step (first tail) (next tail))))))]
     (step (concat xs ys) more))))

(defn map
  ([f]
   (fn [rf]
     (fn ([] (rf)) ([r] (rf r))
       ([r x] (rf r (f x)))
       ([r x & xs] (rf r (apply f x xs))))))
  ([f xs]
   (lazy-seq
     (when-let [s (seq xs)]
       (if (chunked-seq? s)
         (let [c (chunk-first s) n (count c) b (chunk-buffer n)]
           (dotimes [i n] (chunk-append b (f (nth c i))))
           (chunk-cons (chunk b) (map f (chunk-rest s))))
         (cons (f (first s)) (map f (rest s)))))))
  ([f xs ys]
   (lazy-seq
     (let [x (seq xs) y (seq ys)]
       (when (and x y)
         (cons (f (first x) (first y)) (map f (rest x) (rest y)))))))
  ([f xs ys & more]
   (lazy-seq
     (let [seqs (map seq (cons xs (cons ys more)))]
       (when (every? identity seqs)
         (cons (apply f (map first seqs)) (apply map f (map rest seqs))))))))

(defn cat [rf]
  (let [step (fn [r x] (let [v (rf r x)] (if (reduced? v) (reduced v) v)))]
    (fn ([] (rf)) ([r] (rf r)) ([r xs] (reduce step r xs)))))

(defn mapcat
  ([f] (comp (map f) cat))
  ([f & colls] (apply concat (apply map f colls))))

(defn filter
  ([pred]
   (fn [rf]
     (fn ([] (rf)) ([r] (rf r)) ([r x] (if (pred x) (rf r x) r)))))
  ([pred xs]
   (lazy-seq
     (when-let [s (seq xs)]
       (if (chunked-seq? s)
         (let [c (chunk-first s) n (count c) b (chunk-buffer n)]
           (dotimes [i n] (let [x (nth c i)] (when (pred x) (chunk-append b x))))
           (chunk-cons (chunk b) (filter pred (chunk-rest s))))
         (if (pred (first s))
           (cons (first s) (filter pred (rest s)))
           (filter pred (rest s))))))))

(defn remove
  ([pred] (filter (complement pred)))
  ([pred xs] (filter (complement pred) xs)))

(defn take
  ([n]
   (fn [rf]
     (let [remaining (volatile! n)]
       (fn ([] (rf)) ([r] (rf r))
         ([r x]
          (let [k @remaining m (vreset! remaining (dec k))
                y (if (pos? k) (rf r x) r)]
            (if (pos? m) y (ensure-reduced y))))))))
  ([n xs]
   (lazy-seq
     (when (pos? n)
       (when-let [s (seq xs)] (cons (first s) (take (dec n) (rest s))))))))

(defn nthrest [xs n]
  (loop [xs xs n n]
    (if (pos? n)
      (if-let [s (seq xs)] (recur (rest s) (dec n)) ())
      xs)))

(defn drop
  ([n]
   (fn [rf]
     (let [remaining (volatile! n)]
       (fn ([] (rf)) ([r] (rf r))
         ([r x]
          (if (pos? @remaining)
            (do (vreset! remaining (dec @remaining)) r)
            (rf r x)))))))
  ([n xs] (lazy-seq (seq (nthrest xs n)))))

(defn take-while
  ([pred]
   (fn [rf]
     (fn ([] (rf)) ([r] (rf r)) ([r x] (if (pred x) (rf r x) (reduced r))))))
  ([pred xs]
   (lazy-seq
     (when-let [s (seq xs)]
       (when (pred (first s)) (cons (first s) (take-while pred (rest s))))))))

(defn drop-while
  ([pred]
   (fn [rf]
     (let [dropping (volatile! true)]
       (fn ([] (rf)) ([r] (rf r))
         ([r x] (if (and @dropping (pred x)) r
                  (do (vreset! dropping false) (rf r x))))))))
  ([pred xs]
   (lazy-seq
     (loop [s (seq xs)]
       (if (and s (pred (first s))) (recur (next s)) s)))))

(defn partition
  ([n coll] (partition n n coll))
  ([n step coll]
   (lazy-seq
     (when-let [s (seq coll)]
       (let [p (take n s)]
         (when (= n (count p)) (cons p (partition n step (nthrest s step))))))))
  ([n step pad coll]
   (lazy-seq
     (when-let [s (seq coll)]
       (let [p (take n s)]
         (if (= n (count p))
           (cons p (partition n step pad (nthrest s step)))
           (list (take n (concat p pad)))))))))

(defn zipmap [ks vs]
  (loop [ks (seq ks) vs (seq vs) m {}]
    (if (and ks vs)
      (recur (next ks) (next vs) (assoc m (first ks) (first vs)))
      m)))

(defn sequence
  ([xs] (if (seq? xs) xs (or (seq xs) ())))
  ([xf xs]
   (let [step (xf (fn ([] []) ([r] r) ([r x] (conj r x))))
         go (fn go [coll]
              (lazy-seq
                (loop [s (seq coll)]
                  (if s
                    (let [out (step [] (first s))]
                      (cond
                        (reduced? out) (step @out)
                        (seq out) (concat out (go (rest s)))
                        :else (recur (next s))))
                    (step [])))))]
     (or (seq (go xs)) ())))
  ([xf xs & more]
   (sequence (fn [rf]
               (let [step (xf rf)]
                 (fn ([] (step)) ([r] (step r))
                   ([r tup] (apply step r tup)))))
             (apply map vector xs more))))
