(ns spool.cljs
  "Native entry point for the bundled ClojureScript compiler."
  (:require [cljs.externs :as externs]
            [cljs.js-deps :as deps]
            [cljs.main :as main]))

;; These two indexes are memoized by ClojureScript. Their default inputs
;; come entirely from the compiler JARs, which are embedded in this same
;; executable and take precedence over the project's classpath. Compute
;; them when compiling this namespace, before a project is available.
(defmacro ^:private compiler-indexes []
  (list 'quote {:externs (externs/externs-map nil)
                :goog (deps/goog-dependencies)}))

(def ^:private indexes (compiler-indexes))

(defn- externs-reader [parse]
  (fn
    ([] (:externs indexes))
    ([sources] (if (nil? sources) (:externs indexes) (parse sources)))
    ([sources defaults] (parse sources defaults))))

(defn -main [& args]
  (with-redefs [externs/externs-map (externs-reader externs/externs-map)
                deps/goog-dependencies (fn [] (:goog indexes))]
    (apply main/-main args)))
