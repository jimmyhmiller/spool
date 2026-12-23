(ns spool.java.console
  "java.io.Console: lines and passwords from the terminal. System/console
  answers with it if input and output are both a terminal."
  (:require [spool.java :refer [defclass!]]
            [spool.terminal :as terminal]))

(defn- line [] (read-line))
(defn- prompt! [template args]
  (when template
    (.append ^java.lang.Appendable *out* ^CharSequence (String/format template args))
    (.flush *out*)))

(defclass! "java.io.Console" ["java.io.Flushable"]
  (fn []
    (proxy [Object] []
      (readLine ([] (line)) ([template args] (prompt! template args) (line)))
      (readPassword ([] (some-> ^String (terminal/without-echo line) .toCharArray))
        ([template args] (prompt! template args) (some-> ^String (terminal/without-echo line) .toCharArray)))
      (printf [template args] (prompt! template args) this)
      (format [template args] (prompt! template args) this)
      (writer [] (java.io.PrintWriter. ^java.io.Writer *out* true))
      (reader [] *in*)
      (flush [] (.flush *out*))
      (isTerminal [] true))))

(def ^:private the-console (delay (java.io.Console.)))
(defn console "The console of the process." [] @the-console)
