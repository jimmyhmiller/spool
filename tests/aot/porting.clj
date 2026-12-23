;; Which uses of Java in a source have nothing behind them.
(require '[spool.ide.porting :as p])
(defn problems [& texts]
  (mapv (juxt :problem :line :what) (mapcat :problems (p/check (map-indexed (fn [i t] [(str "f" i ".clj") t]) texts)))))
(defn check [expected actual] (assert (= expected actual) (pr-str actual)))

(check [] (problems "(ns a.b (:import (java.util ArrayList) java.io.File))\n(defn f [^File x] (.add (ArrayList. 1) (.getName x)) (Math/abs -1) (System/nanoTime))"))
(check [[:named 1 "import java.awt.Frame"] [:class 2 "Frame."] [:class 3 "java.awt.Toolkit/getDefaultToolkit"]]
       (problems "(ns a.b (:import java.awt.Frame))\n(defn f [] (Frame.))\n(def g #(java.awt.Toolkit/getDefaultToolkit))"))
(check [[:member 1 ".nonsense of java.lang.String"] [:member 1 "Math/nonsense"]] (problems "(fn [^String x] (Math/nonsense 1) (.nonsense ^String x))"))
(check [[:unknown-method 1 ".nonsense"]] (problems "(fn [x] (-> x (.nonsense \"a\") .toString))"))
(check [[:unknown-method 1 ".nonsense"]] (problems "(.. x toString (nonsense 1))"))
(check [[:unchecked 1 "clojure.lang.Compiler/nonsense"]] (problems "(clojure.lang.Compiler/nonsense)"))
(check [] (problems "(.valAt {} 1) (.kvreduce {} f 0) '(java.awt.Frame.) (. x -field) (.-field x)"))
;; Classes, methods and fields of the library itself, from another file and by a macro too.
(check [] (problems "(ns a.types) (defprotocol P (go-on [x])) (deftype T [part] P (go-on [_] 1)) (deftype+ U [] P (sink [_] 1))"
                    "(ns a.user (:require a.types [clojure.string :as Str]) (:import (a.types T)))\n(T. 1) (.part x) (.sink x) (.go_on x) (Str/join 1)"))
;; An interface that is missing can be implemented.
(check [[:named 1 "implements java.awt.event.ActionListener"]] (problems "(reify java.awt.event.ActionListener (actionPerformed [_ e] 1))"))
;; Only the branch for Spool counts.
(check [] (problems "#?(:spool 1 :clj (java.awt.Frame.))"))
(check [[:class 1 "java.awt.Frame."]] (problems "#?(:clj (java.awt.Frame.))"))
(check [] (problems "(ns a.b (:require [c.d :as d]))\n::d/key ::own #js [1] #=(foo)"))
(assert (:unreadable (first (p/check [["x.clj" "(a"]]))))
(println "Porting OK")
