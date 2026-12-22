(ns spool.java.cider
  "The Java classes of Orchard and cider-nrepl."
  (:require [spool.java :refer [defclass! defstatics!]])
  (:import (java.io StringWriter)
           (java.util LinkedHashMap Map)))

(defclass! "mx.cider.orchard.TruncatingStringWriter$TotalLimitExceeded" ["java.lang.Error"])

(defn- part ^String [x off n]
  (if (string? x) (subs x off (+ off n)) (String. ^chars x (int off) (int n))))

(defclass! "mx.cider.orchard.TruncatingStringWriter" ["java.io.StringWriter"]
  (fn [single-limit total-limit]
    (when (< single-limit 5) (throw (IllegalArgumentException. (str "Bad singleWriteLimit: " single-limit))))
    (when (< total-limit 10) (throw (IllegalArgumentException. (str "Bad totalLimit: " total-limit))))
    (let [out (StringWriter.)
          left (volatile! total-limit)
          ellipsis (fn [] (.write out "...") (vswap! left - 3))
          exceeded (fn [] (throw (mx.cider.orchard.TruncatingStringWriter$TotalLimitExceeded.)))
          put (fn [x off len]
                (let [n (min len single-limit)]
                  (if (<= n @left)
                    (do (.write out (part x off n))
                        (vswap! left - n)
                        (when (> len single-limit) (ellipsis)))
                    (do (when (>= @left 0)
                          (.write out (part x off @left))
                          (vreset! left 0)
                          (ellipsis))
                        (exceeded)))
                  nil))]
      (proxy [StringWriter] []
        (write
          ([x] (cond (string? x) (put x 0 (count x))
                     (not (integer? x)) (put x 0 (alength ^chars x))
                     (pos? @left) (do (.write out (int x)) (vswap! left dec) nil)
                     (zero? @left) (do (ellipsis) (exceeded))))
          ([x off len] (put x off len)))
        (append
          ([x] (let [s (if (nil? x) "null" (str x))] (put s 0 (count s)) this))
          ([x start end] (let [s (subs (if (nil? x) "null" (str x)) start end)] (put s 0 (count s)) this)))
        (getBuffer [] (.getBuffer out))
        (flush [])
        (close [])
        (toString [] (.toString out))))))

;; A map that forgets the entries which were not used for the longest time.
(defclass! "mx.cider.orchard.LruMap" ["java.lang.Object" "java.util.Map"]
  (fn [size]
    (let [m (LinkedHashMap. 16 0.75 true)
          lock (Object.)
          put (fn [k v]
                (let [old (.put m k v)]
                  (when (> (.size m) size)
                    (let [it (.iterator (.keySet m))] (.next it) (.remove it)))
                  old))]
      (proxy [Map] []
        (size [] (locking lock (.size m)))
        (isEmpty [] (locking lock (.isEmpty m)))
        (containsKey [k] (locking lock (.containsKey m k)))
        (containsValue [v] (locking lock (.containsValue m v)))
        (get [k] (locking lock (.get m k)))
        (put [k v] (locking lock (put k v)))
        (remove [k] (locking lock (.remove m k)))
        (putAll [other] (locking lock (doseq [[k v] other] (put k v)) nil))
        (clear [] (locking lock (.clear m)))
        (keySet [] (locking lock (.keySet m)))
        (values [] (locking lock (.values m)))
        (entrySet [] (locking lock (.entrySet m)))
        (equals [other] (locking lock (.equals m other)))
        (hashCode [] (locking lock (.hashCode m)))))))

(defstatics! "cider.nrepl.middleware.DebugSupport"
  {"doBreak" (fn [coor val locals state]
               ((resolve 'cider.nrepl.middleware.debug/break) coor val locals state))
   "assoc" (fn [locals k v] (assoc locals (symbol nil k) v))})
