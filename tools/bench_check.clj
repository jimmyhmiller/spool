;; Independent return-value checks for the portable suite's timing-only
;; rows. Run in a separate process so these calls cannot warm the timings.
(ns bench-check
  (:require [byte-arrays] [transients] [keyed-lookup] [hash-eq] [literals]
            [string-build] [string-ops] [string-ops-unhinted] [char-scan]
            [char-scan-unhinted] [host-io] [string-scan] [coll-dispatch]
            [metadata] [parallel-colls]))

(defn check-host-io [n]
  ;; The harness gives all three implementations a private temp directory.
  (let [src "check-source.clj"
        paths (mapv #(str "check-" % ".txt") (range 24))]
    (spit @#'host-io/tmp-path @#'host-io/payload)
    (spit src @#'host-io/source-text)
    (doseq [p paths] (spit p @#'host-io/one-form))
    (host-io/run n src paths)))

(defn check-record-hashes [n]
  ;; The record type symbol contributes to each hash. Check that the
  ;; entire difference, if any, is accounted for by the class spelling.
  (let [raw (hash-eq/run n)
        fields (mapv #(hash (into {} %)) hash-eq/records)
        expected (fn [sym] (mapv #(bit-xor (hash sym) %) fields))
        actual (mapv hash hash-eq/records)]
    (when-not (or (= actual (expected 'hash_eq.Point))
                  (= actual (expected 'hash-eq.Point)))
      (throw (Exception. "Unexpected Point hash")))
    (println "check hash-eq-rest" (- raw (* n (reduce + actual))))
    raw))

(defn -main [& args]
  (doseq [[k arg] (partition 2 args)]
    (let [n (Long/parseLong arg)
          result (case k
                   "byte-arrays" (byte-arrays/run n)
                   "transients" (transients/run n)
                   "keyed-lookup" (keyed-lookup/run n)
                   "hash-eq" (check-record-hashes n)
                   "literals" (literals/run n)
                   "string-build" (string-build/run n)
                   "string-ops" (string-ops/run n)
                   "string-ops-unhinted" (string-ops-unhinted/run n)
                   "char-scan" (char-scan/run n)
                   "char-scan-unhinted" (char-scan-unhinted/run n)
                   "host-io" (check-host-io n)
                   "string-scan" (string-scan/run n)
                   "coll-dispatch" (coll-dispatch/run n)
                   "metadata" (metadata/run n)
                   "parallel-colls" (parallel-colls/run-threads parallel-colls/threads n))]
      (println "check" k result)))
  (shutdown-agents))
