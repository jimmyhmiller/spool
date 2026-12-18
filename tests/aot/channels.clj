(let [file (java.io.File/createTempFile "test-channel" ".tmp")
      path (.toPath file) options (into-array java.nio.file.OpenOption
                                     [java.nio.file.StandardOpenOption/READ java.nio.file.StandardOpenOption/WRITE])]
  (try
    (let [view
          (with-open [ch (java.nio.channels.FileChannel/open path options)]
            (assert (= 6 (.write ch (java.nio.ByteBuffer/wrap (byte-array [42 1 2 3 4 5])))))
            (assert (= 6 (.position ch)))
            (let [b (java.nio.ByteBuffer/allocateDirect 4)]
              (assert (= 4 (.read ch b 1)))
              (assert (= 16909060 (.getInt b 0)))
              (assert (= 6 (.position ch))))
            (let [lk (.tryLock ch 1 1 false)]
              (assert (.isValid lk))
              (assert (try (.tryLock ch 1 3 false) false
                           (catch java.nio.channels.OverlappingFileLockException _ true)))
              (.release lk)
              (assert (not (.isValid lk))))
            (let [window (.map ch java.nio.channels.FileChannel$MapMode/READ_WRITE 1 4)]
              (assert (= 16909060 (.getInt window)))
              (.slice (.rewind window) 1 2)))]
      (assert (instance? java.nio.MappedByteBuffer view))
      (System/gc)
      (.putShort view (short 1800))
      (.force view)
      (assert (= [42 1 7 8 4 5] (vec (java.nio.file.Files/readAllBytes path)))))
    (finally (.delete file))))
(println "Channels OK")
