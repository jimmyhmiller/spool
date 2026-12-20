(ns demo.compiler-inputs
  (:require [cljs.externs :as ext]
            [cljs.js-deps :as deps])
  (:import [com.google.javascript.jscomp SourceFile]))

;; Map equality ignores key metadata. The analyzer depends on the types
;; and source locations attached to symbols throughout this tree.
(defn annotated [tree]
  (into {} (map (fn [[sym children]]
                  [sym [(meta sym) (annotated children)]])
             tree)))

(let [defaults (ext/externs-map nil)
      fresh (ext/externs-map* nil)
      custom [(SourceFile/fromCode "custom.js" "/** @type {number} */ var sample;")]]
  (assert (seq defaults))
  (assert (= (annotated fresh) (annotated defaults)))
  (assert (= defaults (ext/externs-map)))
  (assert (= (deps/goog-dependencies*) (deps/goog-dependencies)))
  (assert (contains? (ext/externs-map custom) 'sample))
  (assert (not (contains? defaults 'sample)))
  (assert (= #{'provided 'sample} (set (keys (ext/externs-map custom {'provided {}}))))))
