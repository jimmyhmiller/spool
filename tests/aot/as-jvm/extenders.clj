;; extenders and extends? as classes.
(defprotocol P (f [t x])) (defrecord R [a]) (defrecord I [a] P (f [_ _] 1)) (deftype N [])
(extend java.util.Date P {:f (fn [t x] 1)}) (extend R P {:f (fn [t x] 2)}) (extend-protocol P nil (f [_ _] 1) String (f [_ _] 2))
(extend (Class/forName "[B") P {:f (fn [_ _] :bytes)}) (extend-type Object P (f [_ _] :any))
(println (sort-by str (extenders P)) (map #(if % (class? %) %) (sort-by str (extenders P))))
(println (for [c [R I N nil String java.sql.Date java.util.Date Object Long (Class/forName "[B")]] (extends? P c)))
(println (f (byte-array 1) 1) (f (java.sql.Date. 0) 1) (f 5 1) (f nil 1) (satisfies? P 5))
