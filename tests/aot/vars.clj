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

;; Exercise nil shadowing, both representations of binding frames, and
;; lookup through successive frames while printing.
(binding [*subject* nil]
  (binding [*print-level* 1 *print-length* 2 *print-meta* false *print-dup* false
            *print-readably* true *flush-on-newline* false *warn-on-reflection* false
            *file* "bindings" *assert* true]
    (assert (nil? *subject*))
    (assert (= "[# 2 ...]" (pr-str [[1] 2 3])))
    (assert (= ["\"x\"" "x" "\\z" "\\tab" "\\λ"]
               [(pr-str "x") (binding [*print-readably* false] (pr-str "x"))
                (pr-str \z) (pr-str \tab) (pr-str \λ)]))
    (set! *subject* :nested)
    (assert (= :nested *subject*)))
  (assert (= :nested *subject*)))
(assert (= :outer *subject*))
(assert (= "^{:private true} sym" (binding [*print-meta* true] (pr-str (with-meta 'sym {:private true})))))
(println "Vars OK")
