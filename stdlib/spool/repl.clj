(ns spool.repl
  "The REPL in a terminal: entries of several lines with completion, history and
  documentation, values laid out for the width of the window, and ^C to stop an
  evaluation without leaving. Input that isn't from a terminal gets the plain
  REPL of clojure.main."
  (:require [clojure.main :as main]
            [clojure.string :as str]
            [spool.ide.layout :as layout]
            [spool.ide.symbols :as symbols]
            [spool.line-editor :as editor]
            [spool.terminal :as terminal]))

;; -- ^C -------------------------------------------------------------------------

(defn- on-interrupt!
  "Call F on a thread of its own at each SIGINT, which has no other effect."
  [f]
  (spool.host/take-interrupts!)
  (doto (Thread. (fn [] (loop [] (spool.host/next-interrupt) (f) (recur))) "interrupts")
    (.setDaemon true) (.start)))

;; -- printing ---------------------------------------------------------------------

(def ^:private token
  #"(\"(?:[^\"\\]|\\.)*\")|(::?[^\s,()\[\]{}\"]+)|(\\\S+)|((?<![\w.*+!?<>=/-])[-+]?\d[\w./]*)|((?<![\w.*+!?<>=/-])(?:nil|true|false)(?![\w.*+!?<>=/-]))")

(defn colored
  "Printed data with colors, if the terminal has them."
  [s]
  (if-not @terminal/colors? s
          (str/replace s token
                       (fn [[all string keyword character number]]
                         (terminal/styled (cond string :green keyword :magenta character :green number :cyan :else :yellow) all)))))

(defn- show [x] (colored (layout/layout x 0 (second (terminal/size)))))

;; -- the loop ---------------------------------------------------------------------

(defn- read-all [text]
  (let [r (clojure.lang.LineNumberingPushbackReader. (java.io.StringReader. text)) end (Object.)]
    (loop [out []]
      (let [form (try (read {:read-cond :allow :eof end} r)
                      (catch Throwable e
                        (throw (ex-info nil {:clojure.error/phase :read-source :clojure.error/source "REPL"
                                             :clojure.error/line (.getLineNumber r)} e))))]
        (if (identical? form end) out (recur (conj out form)))))))

(defn- report! [e]
  (set! *e e)
  (binding [*out* *err*] (println (terminal/styled :red (str/trimr (main/err->msg e)))) (flush)))

(defn- evaluate! [text]
  (doseq [form (read-all text)]
    (let [value (eval form)]
      (set! *3 *2) (set! *2 *1) (set! *1 value)
      (flush)
      (println (show value)))))

(defn- candidates [text]
  (map :candidate (symbols/complete (ns-name *ns*) text {})))

(defn- interactive [ed]
  (let [me (Thread/currentThread)
        busy (atom false)]
    (on-interrupt! #(when (compare-and-set! busy true false) (.stop me)))
    (println (str "Spool, Clojure " (clojure-version) (terminal/styled :gray "   Tab completes, Alt-D documents, ^C stops, ^D leaves")))
    (loop []
      (when-let [text (editor/read-entry ed (str (ns-name *ns*) "=> "))]
        (when-not (str/blank? text)
          (try
            (reset! busy true)
            (evaluate! text)
            (reset! busy false)
            (catch ThreadDeath _ (flush) (println (terminal/styled :yellow "Interrupted")))
            (catch Throwable e (reset! busy false) (flush) (report! e))))
        (recur)))))

(defn start
  "Read, evaluate and print until the input ends."
  []
  (if-let [ed (editor/editor {:complete-fn candidates})]
    (main/with-bindings
      (in-ns 'user)
      (apply require main/repl-requires)
      ;; A sequence without end shouldn't be printed until someone stops it.
      (set! *print-length* 200)
      (interactive ed))
    (main/repl :init #(apply require main/repl-requires))))
