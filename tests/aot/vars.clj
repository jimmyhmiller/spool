(def ^:dynamic *subject* :outer)
(let [v (var *subject*)]
  (assert (.isDynamic v))
  (binding [*subject* 3]
    (let [b (.getThreadBinding v)]
      (set! *subject* 4)
      (assert (identical? b (.getThreadBinding v)))
      (binding [*subject* 5] (assert (not (identical? b (.getThreadBinding v)))))
      (assert (= 4 (.get v)))))
  (assert (nil? (.getThreadBinding v)))
  (assert (= :outer (.get v))))
(let [v (with-local-vars [x nil] (assert (bound? x)) (var-set x 2) x)]
  (assert (not (bound? v)))
  (.bindRoot v 4)
  (assert (= 5 (.alterRoot v + (list 1))))
  (assert (= [5 6 5] [@v (with-bindings {v 6} @v) @v])))
(assert (= java.util.Map$Entry (Class/forName "java.util.Map$Entry")))
(assert (= "java.util.Map.Entry" (.getCanonicalName java.util.Map$Entry)))
(assert (= "core$inc" (.getSimpleName (class inc))))
(assert (class? (get (ns-imports 'user) 'String)))
(println "Vars OK")
