(ns spool.java.unsafe
  "sun.misc.Unsafe: src/jvm/unsafe.coil does the work. A library gets at it by
  reflection on its field theUnsafe."
  (:require [spool.java :refer [defclass! defstatics!]]))

(defclass! "sun.misc.Unsafe" ["java.lang.Object"])

(def ^:private the-unsafe (spool.host/unsafe))
(def ^:private scales
  {"BOOLEAN" 8 "BYTE" 1 "SHORT" 2 "CHAR" 2 "INT" 4 "LONG" 8 "FLOAT" 4 "DOUBLE" 8 "OBJECT" 8})

(defstatics! "sun.misc.Unsafe"
  (into {"theUnsafe" the-unsafe
         "getUnsafe" (fn [] the-unsafe)
         "INVALID_FIELD_OFFSET" -1
         "ADDRESS_SIZE" 8}
        (mapcat (fn [[type scale]]
                  [[(str "ARRAY_" type "_BASE_OFFSET") 16] [(str "ARRAY_" type "_INDEX_SCALE") scale]]))
        scales))
