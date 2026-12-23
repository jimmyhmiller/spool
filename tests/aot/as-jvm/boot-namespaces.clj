;; Clojure has these loaded when a program starts.
(println (clojure.core.protocols/coll-reduce [1 2] +) (clojure.instant/read-instant-date "2020")
         (some? clojure.core.server/repl) (#'clojure.uuid/default-uuid-reader "00000000-0000-0001-0000-000000000002")
         (clojure.edn/read-string "[1]") (clojure.string/upper-case "a") (clojure.spec.alpha/valid? int? 1)
         (some? (find-ns 'clojure.spec.gen.alpha)) (find-ns 'clojure.zip))
(defrecord Counter [n])
(extend-protocol clojure.core.protocols/CollReduce Counter (coll-reduce ([c f] [:two (:n c)]) ([c f init] [:three (:n c) init])))
(println (reduce + (->Counter 1)) (reduce + 0 (->Counter 1)))
(println (class (^[float] Math/abs 1.5)) (^[long] Math/abs 1.7) (^[int] Math/abs -1) (^[String] String/.concat "a" "b"))
