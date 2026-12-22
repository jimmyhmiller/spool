(ns spool.cljs-bench
  "Time clean builds inside one process. Both runtimes run this namespace."
  (:require [cljs.cli :as cli]
            [cljs.repl.browser :as browser]
            [clojure.java.io :as io]))

(defn- archive! [i]
  (let [dir (io/file "runs" (str i))]
    (when-not (.mkdirs dir)
      (throw (ex-info "Cannot create output directory" {:iteration i})))
    (doseq [name ["demo.js" "out"]]
      (when-not (.renameTo (io/file name) (io/file dir name))
        (throw (ex-info "Missing or unmovable build output" {:iteration i :file name}))))))

(defn -main [warmup samples & args]
  ;; cljs.main/-main shuts down the agent pools on return. Enter the
  ;; compiler CLI directly so that the pools live for the whole loop.
  (try
    (let [skip (Long/parseLong warmup) n (Long/parseLong samples)]
      (dotimes [i (+ skip n)]
        (when (or (.exists (io/file "out")) (.exists (io/file "demo.js")))
          (throw (ex-info "Expected a clean output directory" {:iteration i})))
        (let [start (System/nanoTime)
              _ (apply cli/main browser/repl-env args)
              nanos (- (System/nanoTime) start)]
          (archive! i)
          (println (if (< i skip) "warmup" "sample") i nanos)
          (flush))))
    (finally (shutdown-agents))))
