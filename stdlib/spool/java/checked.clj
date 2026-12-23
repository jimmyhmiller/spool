(ns spool.java.checked
  "java.util.zip's streams that keep a checksum of what goes through them."
  (:require [spool.java :refer [defclass!]])
  (:import (java.io FilterInputStream FilterOutputStream InputStream OutputStream)
           (java.util.zip Checksum)))

(definterface Checked (getChecksum []))

(defclass! "java.util.zip.CheckedOutputStream" ["java.io.FilterOutputStream"]
  (fn [^OutputStream out ^Checksum sum]
    (proxy [FilterOutputStream Checked] [out]
      (write
        ([x]
         (if (bytes? x)
           (.write ^OutputStream this ^bytes x 0 (alength ^bytes x))
           (do (.write out (int x)) (.update sum (int x)))))
        ([b off len] (.write out ^bytes b (int off) (int len)) (.update sum ^bytes b (int off) (int len))))
      (getChecksum [] sum))))

(defclass! "java.util.zip.CheckedInputStream" ["java.io.FilterInputStream"]
  (fn [^InputStream in ^Checksum sum]
    (proxy [FilterInputStream Checked] [in]
      (read
        ([] (let [b (.read in)] (when-not (neg? b) (.update sum (int b))) b))
        ([b] (.read ^InputStream this ^bytes b 0 (alength ^bytes b)))
        ([b off len]
         (let [n (.read in ^bytes b (int off) (int len))]
           (when (pos? n) (.update sum ^bytes b (int off) (int n)))
           n)))
      ;; what is skipped counts too, so it is read
      (skip [n]
        (let [buffer (byte-array 512)]
          (loop [total 0]
            (if (< total n)
              (let [got (.read ^InputStream this buffer 0 (int (min 512 (- n total))))]
                (if (neg? got) total (recur (+ total got))))
              total))))
      (getChecksum [] sum))))
