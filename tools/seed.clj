;; seed.clj OUT: write the compiler seed from the sources of Spool, with Spool.
;;
;; The seed (bootstrap/README.md) is clojure.core, the libraries that are part
;; of every program and the compiler, analyzed and not yet compiled. This
;; reads core/ and stdlib/ and analyzes each top-level form with the analyzer
;; and the macros of the Spool that runs it. Nothing is evaluated apart from
;; ns forms and flags, except for a new macro, which later forms can need.
;; A change to a macro or to the analyzer itself therefore takes two rounds.
(ns seed
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [spool.analyzer :as analyzer]))

(def files
  "Namespaces and their sources in the order in which they load."
  (concat
   (for [part ["00-syntax" "00-kernel" "10-seq" "20-coll" "21-coll" "22-coll" "25-sorted" "30-macros"
               "40-lazy" "native" "50-io" "60-gvec" "65-proxies"]]
     ["clojure.core" "core/" (str "clojure/core/" part ".clj")])
   (for [lib ["string" "walk" "template" "edn" "set" "pprint" "repl" "main"]]
     [(str "clojure." lib) "stdlib/" (str "clojure/" lib ".clj")])
   (for [part ["90-docs" "91-docs" "92-docs" "93-docs"]]
     ["clojure.core" "core/" (str "clojure/core/" part ".clj")])
   (for [lib ["op-registry" "ir" "analyzer.diagnostics" "analyzer.hints" "analyzer.warnings" "analyzer.tree" "analyzer.ffi"
              "analyzer.interop" "analyzer.native" "analyzer.load-eval" "analyzer" "passes.facts" "passes.fold"
              "passes.numeric" "passes.transducers" "passes.inline" "passes.loop-maps" "passes.edit-chains"
              "passes.types.lattice" "passes.types.check" "passes.types.records" "passes.types.narrow"
              "passes.types" "passes"]]
     [(str "spool." lib) "core/" (str "spool/" (-> lib (str/replace "-" "_") (str/replace "." "/")) ".clj")])))

;; -- the wire format, as read by src/compiler/wire.coil ------------------------

(def ^java.io.ByteArrayOutputStream out (java.io.ByteArrayOutputStream. 5000000))
(def strings (java.util.HashMap.))

(defn unsigned! [n]
  (loop [n n]
    (if (neg? n)
      (throw (ex-info "A length cannot be negative" {:n n}))
      (if (< n 128)
        (.write out (int n))
        (do (.write out (int (bit-or 128 (bit-and n 127)))) (recur (bit-shift-right n 7)))))))

(defn text! [s]
  (if-let [k (.get strings s)]
    (unsigned! k)
    (let [bytes (.getBytes ^String s "UTF-8")]
      (.put strings s (inc (.size strings)))
      (unsigned! 0) (unsigned! (alength bytes)) (.write out bytes 0 (alength bytes)))))

(defn named! [tag x] (unsigned! tag) (text! (or (namespace x) "")) (text! (name x)))

(defn encode! [x]
  (when (or (symbol? x) (map? x) (vector? x) (set? x) (seq? x))
    (when-let [m (meta x)] (unsigned! 13) (encode! m)))
  (cond
    (nil? x) (unsigned! 0)
    (false? x) (unsigned! 1)
    (true? x) (unsigned! 2)
    (int? x) (do (unsigned! 3)
                 ;; zigzag; the extremes of a long do not fit in its double
                 (if (<= -4611686018427387904 x 4611686018427387903)
                   (unsigned! (if (neg? x) (- (* -2 x) 1) (* 2 x)))
                   (let [z (if (neg? x) (- (*' -2 x) 1) (*' 2 x))]
                     (loop [z (biginteger z)]
                       (if (< z 128) (.write out (int z))
                         (do (.write out (int (bit-or 128 (long (rem z 128))))) (recur (quot z 128))))))))
    (integer? x) (do (unsigned! 14) (text! (str x)))
    (double? x) (let [bits (Double/doubleToRawLongBits x)]
                  (unsigned! 4)
                  (dotimes [i 8] (.write out (int (bit-and 255 (unsigned-bit-shift-right bits (* 8 i)))))))
    (string? x) (do (unsigned! 5) (text! x))
    (keyword? x) (named! 6 x)
    (symbol? x) (named! 7 x)
    (char? x) (do (unsigned! 8) (unsigned! (long (int x))))
    (instance? java.util.regex.Pattern x) (do (unsigned! 15) (text! (str x)))
    (vector? x) (do (unsigned! 9) (unsigned! (count x)) (run! encode! x))
    (map? x) (do (unsigned! 10) (unsigned! (count x)) (doseq [[k v] x] (encode! k) (encode! v)))
    (set? x) (do (unsigned! 11) (unsigned! (count x)) (run! encode! x))
    (seq? x) (do (unsigned! 12) (unsigned! (count x)) (run! encode! x))
    :else (throw (ex-info (str "A seed cannot hold " (pr-str x)) {:class (class x)}))))

;; -- syntax quote ----------------------------------------------------------------

(defn call? [form names]
  (and (seq? form) (symbol? (first form)) (= "clojure.core" (namespace (first form))) (contains? names (name (first form)))))

(declare built)

(defn parts
  "The arguments of an eager builder for what the reader made of a syntax
  quote, (seq (concat (list x) xs ...)), or nil for any other form."
  [form]
  (when (and (call? form #{"seq"}) (= 2 (count form)) (call? (second form) #{"concat"}))
    (for [part (rest (second form))]
      (if (call? part #{"list"}) (list 'clojure.core/__sq1 (built (second part))) (built part)))))

(defn built
  "FORM with the lists, vectors and sets of its syntax quotes built at once
  instead of as lazy sequences. Macros of clojure.core run all the time, and
  destructure looks for lists."
  [form]
  (let [m (meta form)
        new (cond
              (parts form) (list* 'clojure.core/__sqcat (parts form))
              (and (seq? form) (= 'clojure.core/apply (first form)) (= 3 (count form)) (parts (nth form 2))
                   (contains? '#{clojure.core/vector clojure.core/hash-set} (second form)))
              (list* (if (= 'clojure.core/vector (second form)) 'clojure.core/__sqvec 'clojure.core/__sqset) (parts (nth form 2)))
              (and (seq? form) (= 'clojure.core/apply (first form)) (= 3 (count form)) (parts (nth form 2))
                   (= 'clojure.core/hash-map (second form)))
              (list* 'clojure.core/__sqmap (map second (parts (nth form 2))))
              (seq? form) (apply list (map built form))
              (vector? form) (mapv built form)
              (record? form) form
              (map? form) (into (empty form) (map (fn [[k v]] [(built k) (built v)])) form)
              (set? form) (into (empty form) (map built) form)
              :else form)]
    (if (and m (instance? clojure.lang.IObj new)) (with-meta new (merge m (meta new))) new)))

;; -- the forms ------------------------------------------------------------------

(def written (atom 0))

(defn head? [form names] (and (seq? form) (symbol? (first form)) (contains? names (name (first form)))))

(defn unit! [space path form]
  (let [node (analyzer/analyze space form)]
    (unsigned! 1) (text! space) (text! path) (encode! node)
    (swap! written inc)))

;; A later ns form can refer to what was private in the Spool that runs this.
;; A def without a value keeps the one that the Var has.
(defn published! [home form]
  (when (and (head? form #{"def" "defn"}) (symbol? (second form)) (not (:private (meta (second form))))
             (:private (meta (get (ns-interns home) (second form)))))
    (eval (list 'def (second form)))))

(defn file! [[space root path]]
  (let [reader (clojure.lang.LineNumberingPushbackReader. (io/reader (str root path)))
        home (create-ns (symbol space))]
    (binding [*ns* home *file* path *source-path* (.getName (io/file path)) *unchecked-math* *unchecked-math*]
      (loop []
        (let [form (read {:eof out :read-cond :allow :features #{:clj :spool}} reader)]
          (when-not (identical? form out)
            (try
              (cond
                (head? form #{"ns"})
                ;; The docstring and the metadata are all that a program needs.
                (do (eval form)
                    (when-let [m (not-empty (dissoc (meta (find-ns (symbol space))) :line :column :file :end-line :end-column))]
                      (unit! space path (list 'clojure.core/reset-meta! (list 'clojure.core/create-ns (list 'quote (symbol space)))
                                              (list 'quote m)))))
                (and (head? form #{"set!"}) (head? (list (second form)) #{"*unchecked-math*" "*warn-on-reflection*"})) (eval form)
                :else (do (published! home form)
                          (when (and (head? form #{"defmacro"}) (not (ns-resolve home (second form)))) (eval form))
                          (unit! space path (built form))))
              (catch Throwable t
                (throw (ex-info (str path ":" (:line (meta form)) ": " (ex-message t)) {:form form} t))))
            (recur)))))))

(let [[target] *command-line-args*]
  (.write out (.getBytes "CCIR1"))
  (run! file! files)
  (unsigned! 0)
  (with-open [stream (io/output-stream target)] (.writeTo out stream))
  (println "Wrote" @written "forms to" target))
