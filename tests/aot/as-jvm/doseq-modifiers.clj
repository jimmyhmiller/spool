;; doseq can begin with a modifier.
(doseq [:let [a 1 b 2] x [a b]] (println x))
(doseq [:let [a 1 b 2] :when a] (println a b))
(doseq [:when false x (println :never)] (println x))
(doseq [:while true :let [n 2] x (range 5) :when (even? x) :while (< x 3)] (println x n))
(println (doseq [:let [a 1]] a) (doseq [:when nil] 1) (doseq [:let [a [1]] x a] x))
