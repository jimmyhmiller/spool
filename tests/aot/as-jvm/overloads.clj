;; Methods of one name and number of parameters that differ in their types.
(ns overloads)
(definterface Sized (hinted [^long i]) (hinted [^String s]) (hinted [^java.util.List l]) (hinted [^Object o]) (two [^long a ^String b]) (two [^String a ^String b]) (loud [^double d]) (loud [^long i]))
(deftype T [k ^:unsynchronized-mutable n] Sized
  (hinted [_ ^Object o] [:object k o])
  (hinted [this ^long i] (set! n (+ n i)) [:long n (class this)])
  (hinted [_ ^String s] (if (< (count s) 4) (recur (str s s)) [:string k (.toUpperCase s)]))
  (hinted [_ ^java.util.List l] [:list (.size l)])
  (two [_ ^long k ^String b] [:long k b])
  (two [_ ^String a ^String b] [:string k a b])
  (loud [_ ^double d] [:double d])
  (loud [_ ^long i] [:long i]))
(let [t (T. :key 1)]
  (println (.hinted t 5) (.hinted t "ab") (.hinted t [1 2]) (.hinted t :k))
  (println (.two t 1 "b") (.two t "a" "b") (.loud t 1.5) (.loud t 2)))
(let [r (reify Sized (hinted [_ ^long i] [:long i]) (hinted [_ ^String s] [:string s]) (hinted [_ ^Object o] [:object o]))]
  (println (.hinted r 5) (.hinted r "ab") (.hinted r 'x)))
