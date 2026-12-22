(ns spool.time-test-runner
  "Run tick's suite plus the migrated spool java.time cases and exit non-zero on
  any failure, error, or namespace that fails to load. spool.time is required first
  so the java.time host shim is installed before tick loads."
  (:require [clojure.test :as test]
            [spool.time]))

(def suites
  '[spool.time.impl-test spool.time.enums-test spool.time.local-test spool.time.amount-test
    spool.time.year-test spool.time.temporal-test spool.time.instant-test spool.time.zones-test
    spool.time.zoned-test spool.time.fmt-test spool.time.date-format-test
    spool.time.corpus-test
    tick.api-test tick.internals-test tick.addon-libs-test tick.alpha.interval-test])

(defn -main [& _]
  (let [loaded (reduce (fn [acc ns-sym]
                         (try (require ns-sym) (conj acc ns-sym)
                              (catch Throwable e
                                (println "LOAD FAIL" ns-sym "—" (ex-message e))
                                acc)))
                       [] suites)
        r (if (seq loaded) (apply test/run-tests loaded) {:test 0 :pass 0 :fail 0 :error 0})
        bad (- (count suites) (count loaded))]
    (println "\n=== time gate:" (:test r) "tests,"
             (:pass r) "pass," (:fail r) "fail," (:error r) "error,"
             bad "suites failed to load ===")
    (flush)
    (System/exit (if (and (zero? (:fail r 0)) (zero? (:error r 0)) (zero? bad)) 0 1))))
