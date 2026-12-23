(ns spool.uncaught
  "What the command line says about an exception that ends a program."
  (:require [clojure.main :as main]
            [clojure.string :as str]))

(def ^:private most-frames 40)

(defn- frames
  "The functions of a stack trace with their places, without repetitions."
  [trace]
  (->> trace
       (map (fn [[class method file line]]
              [(let [s (str (clojure.lang.Compiler/demunge (str class)))]
                 (if (str/includes? s "/") s (str class "." method)))
               (if (and line (pos? (long line))) (str file ":" line) (str file))]))
       dedupe))

(defn- table [rows]
  (let [width (transduce (map (comp count first)) max 0 rows)]
    (map (fn [[f place]] (str/trimr (str "  " f (apply str (repeat (- (long width) (count f)) \space)) "  " place))) rows)))

(defn text
  "The message of clojure.main, and what it leaves to a file: the data of the
  exception, its causes, and the stack. A syntax error has just the message."
  [e]
  (let [{:keys [via trace]} (Throwable->map e)
        message (str/trimr (main/err->msg e))]
    (if (instance? clojure.lang.Compiler$CompilerException e)
      message
      (let [data (keep :data via) all (frames trace) shown (take most-frames all) more (- (count all) (count shown))]
        (str/join "\n"
          (concat [message]
                  (when (seq data) (cons "" (map #(str "Data: " (binding [*print-length* 50 *print-level* 8] (pr-str %))) data)))
                  (when (next via)
                    (list* "" "Exceptions, the outermost first:" (map #(str "  " (:type %) (when-let [m (:message %)] (str ": " m))) via)))
                  (when (seq shown) (list* "" "Stack:" (table shown)))
                  (when (pos? more) [(str "  … " more " more")])))))))
