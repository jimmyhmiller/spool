(ns spool.ide.runner
  "spool test: finds the tests of a project, runs them and shows what failed."
  (:require [clojure.data :as data]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [spool.ide.errors :as errors]
            [spool.ide.layout :as layout]
            [spool.ide.testing :as testing]
            [spool.terminal :as terminal]))

(defn- namespace-of
  "The namespace that a source file declares, or nil."
  [file]
  (with-open [r (java.io.PushbackReader. (io/reader file))]
    (binding [*read-eval* false]
      (loop []
        (let [form (try (read {:read-cond :allow :eof ::end} r) (catch Exception _ ::end))]
          (cond (= ::end form) nil
                (and (seq? form) (= 'ns (first form)) (symbol? (second form))) (second form)
                :else (recur)))))))

(defn namespaces-in [dirs]
  (sort (distinct (for [d dirs f (file-seq (io/file d))
                        :when (and (.isFile ^java.io.File f) (re-find #"\.cljc?$" (str f)))
                        :let [n (namespace-of f)] :when n] n))))

(def ^:private red #(terminal/styled :red %))
(def ^:private green #(terminal/styled :green %))
(def ^:private gray #(terminal/styled :gray %))
(defn- width [] (max 40 (min 120 (second (terminal/size)))))
(defn- shown [label style x]
  (println (str "  " (gray (format "%-9s" label)) (style (layout/layout x 11 (width))))))

(defn- show-failure [{:keys [type ns var context message expected actual error file line raw]}]
  (println)
  (println (str (red (if (= :fail type) "FAIL" "ERROR")) " " (terminal/styled :bold (str ns "/" var)) "  "
                (gray (str file (when line (str ":" line))))))
  (when (seq context) (println (str "  " context)))
  (when (seq message) (println (str "  " message)))
  (if error
    (doseq [{:keys [class message stacktrace data]} (errors/causes error)]
      (println (str "  " (red class) ": " message (when data (str " " (gray data)))))
      (doseq [{:keys [name file line]} (take 6 (remove (fn [f] (some #{"tooling" "dup"} (:flags f))) stacktrace))]
        (println (gray (str "    " (str/replace name #"/invoke$" "") " (" file ":" line ")")))))
    (let [{form :expected value :actual} raw
          equal? (and (seq? form) (= '= (first form)) (= 3 (count form)) (seq? value) (= 'not (first value)))
          [_ wanted got] (when equal? (second value))]
      (shown "expected" green (if equal? wanted form))
      (shown "actual" red (if equal? got value))
      (when (and equal? (coll? wanted) (coll? got))
        (let [[missing extra] (data/diff wanted got)]
          (when (some? missing) (shown "missing" green missing))
          (when (some? extra) (shown "extra" red extra)))))))

(defn- load! [nss]
  (doall (for [n nss
               :let [problem (try (require n) nil (catch Throwable e e))]
               :when problem]
           (do (println (str "\n" (red "Could not load ") n))
               (println (str "  " (str/trim (clojure.main/err->msg problem))))
               n))))

(defn run
  "Run the tests of some namespaces and print the outcome. The result is
  whether all passed."
  [nss {:keys [fail-fast? select]}]
  (let [broken (load! nss)
        vars (for [n nss :when (find-ns n) v (vals (ns-interns n)) :when (and (:test (meta v)) (or (nil? select) (select v)))] v)
        {:keys [summary results elapsed-time]} (testing/run vars {:fail-fast? fail-fast?})
        {:keys [ns var test fail error]} summary]
    (doseq [[_ tests] results [_ rs] tests r rs :when (not= :pass (:type r))] (show-failure r))
    (println (str "\n" var " tests, " test " assertions in " ns " namespaces: "
                  (if (and (zero? (+ fail error)) (empty? broken)) (green "all passed")
                      (red (str fail " failed, " error " errors" (when (seq broken) (str ", " (count broken) " did not load")))))
                  (gray (str "  " (:ms elapsed-time) " ms"))))
    (and (zero? (+ fail error)) (empty? broken))))

(defn watch
  "Run the tests, and again whenever a source file changes: those of the
  namespaces that changed or use one that did."
  [nss options]
  (let [reload (requiring-resolve 'spool.reload/reload)]
    (run nss options)
    (println (gray "Watching for changes, ^C leaves"))
    (loop []
      (Thread/sleep 150)
      (let [{:keys [loaded exception failed]} (reload {:throw false :log-fn (fn [& _])})]
        (cond exception (do (println (str "\n" (red "Could not load ") failed "\n  " (str/trim (clojure.main/err->msg exception))))
                            ;; Until the file changes again it would fail the same way.
                            (let [before (System/currentTimeMillis)]
                              (while (not (some #(< before (.lastModified ^java.io.File %))
                                                (mapcat #(file-seq (io/file %)) (spool.host/source-roots))))
                                (Thread/sleep 150))))
              (seq loaded) (let [again (filter (set loaded) nss)]
                             (when (seq again) (run again options)))))
      (recur))))
