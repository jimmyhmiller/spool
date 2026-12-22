(ns spool.time.stage-test
  "Runs the per-stage unit gates for the java.time port. Run under
  SPOOL_NO_JAVA_TIME=1 so the library is the sole java.time provider."
  (:require [clojure.test :as test]
            [spool.time.impl-test]
            [spool.time.enums-test]
            [spool.time.local-test]
            [spool.time.amount-test]
            [spool.time.year-test]
            [spool.time.temporal-test]
            [spool.time.instant-test]
            [spool.time.zones-test]
            [spool.time.zoned-test]
            [spool.time.fmt-test]))

(def suites
  '[spool.time.impl-test
    spool.time.enums-test
    spool.time.local-test
    spool.time.amount-test
    spool.time.year-test
    spool.time.temporal-test
    spool.time.instant-test
    spool.time.zones-test
    spool.time.zoned-test
    spool.time.fmt-test])

(defn -main [& _]
  (let [r (apply test/run-tests suites)]
    (System/exit (if (and (zero? (:fail r)) (zero? (:error r))) 0 1))))
