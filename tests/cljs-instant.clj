;; Integration test using the published compiler and its real dependencies.
;; With ClojureScript 1.11.132 and its dependencies in the local Maven cache,
;; run from the repository root with either CLI.
;;   deps='{:deps {org.clojure/clojurescript {:mvn/version "1.11.132"}}}'
;;   clojure -Srepro -Sdeps "$deps" -M tests/cljs-instant.clj
;;   build/spool -Sdeps "$deps" tests/cljs-instant.clj
(ns cljs-instant
  (:require [cljs.js-deps]
            [cljs.tagged-literals :as tags]
            [cljs.vendor.clojure.data.json :as json])
  (:import [java.time Instant]
           [java.util Date]))

(defn check [expected actual]
  (when-not (= expected actual)
    (throw (ex-info "ClojureScript timestamp mismatch" {:expected expected :actual actual}))))

(check "\"1969-12-31T23:59:59.999Z\"" (json/write-str (Date. -1)))
(doseq [[s iso printed]
        [["1970" "1970-01-01T00:00:00Z" "1970-01-01T00:00:00.000000000-00:00"]
         ["2024-02-29T14:25:30.123456789+05:30" "2024-02-29T08:55:30.123456789Z" "2024-02-29T08:55:30.123456789-00:00"]
         ["1969-12-31T13:15:00.000000001-10:45" "1970-01-01T00:00:00.000000001Z" "1970-01-01T00:00:00.000000001-00:00"]
         ["2026-01-01T00:00:00-00:30" "2026-01-01T00:30:00Z" "2026-01-01T00:30:00.000000000-00:00"]]]
  (let [value (tags/read-inst s)]
    (check (Instant/parse iso) value)
    (check (str "#inst \"" printed "\"") (pr-str value))
    (check [iso] (json/read-str (json/write-str [value])))))
(println "ClojureScript instant OK")
