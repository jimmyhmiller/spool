(ns spool.java.swing-models
  "The interfaces and the abstract class of javax.swing with which
  clojure.inspector describes data. Nothing here draws."
  (:require [spool.java :refer [defclass!]]))

(defclass! "javax.swing.tree.TreeModel" ["java.lang.Object"])
(defclass! "javax.swing.table.TableModel" ["java.lang.Object"])

;; A, B, ... Z, AA, AB, ... as a spreadsheet names its columns.
(defn- column-name [index]
  (loop [i (long index) s ""]
    (if (neg? i) s
      (recur (dec (quot i 26)) (str (char (+ 65 (rem i 26))) s)))))

(defclass! "javax.swing.table.AbstractTableModel" ["javax.swing.table.TableModel"]
  (fn []
    (let [listeners (atom [])]
      (proxy [Object] []
        (getColumnName [column] (column-name column))
        (getColumnClass [column] Object)
        (isCellEditable [row column] false)
        (setValueAt [value row column])
        (addTableModelListener [listener] (swap! listeners conj listener))
        (removeTableModelListener [listener] (swap! listeners (fn [all] (vec (remove #(identical? listener %) all)))))))))
