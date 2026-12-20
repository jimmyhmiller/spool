(import '[java.io File FileOutputStream FileNotFoundException]
        '[java.nio.file Files]
        '[java.nio.file.attribute FileAttribute])

(let [file (java.io.File/createTempFile "spit-utf8" ".txt")
      text (apply str (repeat 5000 "a\u0000€😀\n"))]
  (try
    (assert (nil? (spit file text)))
    (assert (= text (slurp file)))
    (spit (.getPath file) "ok")
    (assert (= "ok" (slurp file)))
    (spit file "!" :append true)
    (assert (= "ok!" (slurp file)))
    (spit file "")
    (assert (= "" (slurp file)))
    (spit file "東京" :encoding "UTF-16")
    (assert (= "東京" (slurp file :encoding "UTF-16")))
    (finally (.delete file))))

;; Preserve the inode through repeated writes. Only the complete string
;; path knows its byte count. An ordinary file stream must truncate on
;; opening, before the caller has written a single byte.
(let [dir (Files/createTempDirectory "coil-spit" (make-array FileAttribute 0))
      p (.resolve dir "contents") symlink (.resolve dir "sym") hardlink (.resolve dir "hard")
      f (.toFile p)]
  (try
    (spit f "abcdef")
    (Files/createSymbolicLink symlink p (make-array FileAttribute 0))
    (Files/createLink hardlink p)
    (doseq [text ["uvwxyz" "αβγ" "abc" "😀😀" "cc" "a" "" "more"]]
      (spit (.toFile symlink) text)
      (assert (Files/isSymbolicLink symlink))
      (assert (Files/isSameFile hardlink p))
      (assert (= text (slurp f) (slurp (.toFile hardlink)))))
    (with-open [out (FileOutputStream. f)]
      (assert (zero? (.length f)))
      (.write out 97))
    (assert (= "a" (slurp f)))
    (assert (= :failed (try (spit (.toFile dir) "no")
                            (catch FileNotFoundException _ :failed))))
    (assert (= :failed (try (spit (str (.getPath f) "\u0000more") "no")
                            (catch FileNotFoundException _ :failed))))
    (assert (= "a" (slurp f)))
    (finally
      (doseq [path [symlink hardlink p dir]] (Files/deleteIfExists path)))))
(println "File writes OK")
