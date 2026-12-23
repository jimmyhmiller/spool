;; deftype* is a special form that deftype expands to and that macros of
;; libraries write themselves.
(ns deftype-star.names-of (:require [clojure.walk :as walk]))

(definterface Sized (^long size_of []))
(defprotocol P (p [this] [this x]))

(println (some (fn [x] (when (and (seq? x) (= 'deftype* (first x))) x))
               (macroexpand '(deftype A [x ^long y] P (p [_] x) Object (toString [_] "a"))))
         (special-symbol? 'deftype*))

(deftype* deftype-star.names-of/B deftype_star.names_of.B
  [x ^:volatile-mutable n __meta __extmap ^:unsynchronized-mutable ^int __hash ^:unsynchronized-mutable ^int __hasheq]
  :implements [deftype_star.names_of.P clojure.lang.IMeta clojure.lang.IObj deftype_star.names_of.Sized clojure.lang.IDeref]
  (p [_] [:p x])
  (p [this y] (set! n (+ n y)) (.deref this))
  (meta [_] __meta)
  (withMeta [_ m] (new B x n m nil 0 0))
  (size_of [_] 7)
  (deref [_] n)
  (toString [_] (str "B " x " " __hash " " __extmap)))
(import deftype_star.names_of.B)
(let [b (new B 1 10) c (with-meta b {:a 1})]
  (println (p b) (p b 5) (.size_of b) @b (str b) (class b) (satisfies? P b) (instance? deftype_star.names_of.P b))
  (println (meta b) (meta c) @c (str (B. 1 2 {:m 1} nil)) (meta (B. 1 2 {:m 1} nil)))
  (println (try (eval '(new deftype_star.names_of.B 1)) (catch Throwable e :refused))))

;; Rewriting what deftype expands to.
(defmacro deftype-twice [& body]
  (walk/postwalk
    (fn [form]
      (if (and (seq? form) (= 'deftype* (first form)))
        (concat form '((toString [this] "added")))
        form))
    (macroexpand-1 (cons 'deftype body))))
(deftype-twice C [a] P (p [_] a))
(println (p (->C 3)) (str (C. 4)))
(let [z 1] (deftype D [q] P (p [_] q)) (println (p (->D 9))))
(println (:arglists (meta #'->C)) (:doc (meta #'->C)))

;; A local can have the name of a special form.
(println (let [[deftype* & r] '(deftype* 1)] [deftype* r]))
(println (coll? (reify clojure.lang.Sequential clojure.lang.Seqable (seq [_] '(1 2))))
         (try (count (reify clojure.lang.Seqable (seq [_] '(1 2)))) (catch UnsupportedOperationException e :unsupported)))
;; A type that names what is no protocol expands, and only then fails to compile.
(def not-a-protocol '(deftype Abstract []))
(println (some #(when (and (seq? %) (= 'deftype* (first %))) (nth % 5))
               (tree-seq seq? seq (macroexpand-1 '(deftype Named [] not-a-protocol (m [_] 1) java.lang.Runnable (run [_] 2))))))
(println (try (eval '(deftype Named [] not-a-protocol (m [_] 1))) (catch Throwable _ :refused)))
