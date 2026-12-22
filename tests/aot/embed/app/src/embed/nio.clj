(ns embed.nio
  (:require [clojure.java.io :as io])
  (:import [java.net URI]
           [java.nio.file FileSystems Files Path Paths CopyOption LinkOption OpenOption StandardCopyOption]
           [java.nio.file.attribute FileAttribute]))

(defmacro same [want x] `(let [got# ~x] (when-not (= ~want got#) (throw (ex-info (str '~x) {:want ~want :got got#})))))
(defmacro thrown [x] `(try ~x :nothing (catch Throwable t# (symbol (.getSimpleName (class t#))))))

(def none (make-array String 0))
(def follow (make-array LinkOption 0))
(def options (make-array OpenOption 0))
(def copying (make-array CopyOption 0))
(def attributes (make-array FileAttribute 0))

(defn check-paths [fs]
  (let [file (.getPath fs "/dirlib/pixel.png" none)
        local (Paths/get "/dirlib/pixel.png" none)]
    (same "/dirlib/pixel.png" (str file))
    (same "/dirlib/pixel.png" (str (.getPath fs "/dirlib" (into-array String ["pixel.png"]))))
    (same fs (.getFileSystem file))
    (same fs (.getFileSystem (.getParent file)))
    (same false (= file local))
    (same 1 (count (set [file (.resolve (.getParent file) "pixel.png")])))
    (same 2 (count (set [file local])))
    (same "dirlib/pixel.png" (str (.relativize (.getPath fs "/" none) file)))
    (same file (.toAbsolutePath (.getPath fs "dirlib/pixel.png" none)))
    (same file (.toRealPath (.getPath fs "dirlib/../dirlib/pixel.png" none) follow))
    (same "jar:file:spool-embedded-resources.jar!/dirlib/pixel.png" (str (.toUri file)))
    (same file (Paths/get (.toUri file)))
    (same file (Paths/get (.toURI (io/resource "dirlib/pixel.png"))))
    (same 'ProviderMismatchException (thrown (.resolve file local)))
    (same 'UnsupportedOperationException (thrown (.toFile file)))))

(defn check-reading [fs]
  (let [file (.getPath fs "/dirlib/pixel.png" none)
        lines (.getPath fs "/lines.txt" none)
        missing (.getPath fs "/missing" none)
        copy (Files/createTempFile "embed" ".png" attributes)]
    (same [-119 80 78 71 13 10 26 10 -1 0 -2] (vec (Files/readAllBytes file)))
    (same ["first" "second"] (vec (Files/readAllLines lines)))
    (same "first\nsecond\n" (slurp lines))
    (same "first\nsecond\n" (with-open [in (Files/newInputStream lines options)] (slurp in)))
    (same 11 (Files/size file))
    (same [true true false] (mapv #(Files/exists % follow) [file (.getParent file) missing]))
    (same [false true] (mapv #(Files/isDirectory % follow) [file (.getParent file)]))
    (same false (Files/isWritable file))
    (same ["/own/at-load.txt"]
          (with-open [names (Files/newDirectoryStream (.getPath fs "/own" none))] (mapv str names)))
    (same true (contains? (set (map str (iterator-seq (.iterator (Files/walk (.getPath fs "/" none)
                                                                            (make-array java.nio.file.FileVisitOption 0))))))
                          "/own/at-load.txt"))
    (Files/copy file copy (into-array CopyOption [StandardCopyOption/REPLACE_EXISTING]))
    (same (vec (Files/readAllBytes file)) (vec (Files/readAllBytes copy)))
    (same -1 (Files/mismatch file copy))
    (with-open [channel (Files/newByteChannel file options)]
      (let [buffer (java.nio.ByteBuffer/allocate 4)]
        (.position channel 1)
        (same 4 (.read channel buffer))
        (same [80 78 71 13] (vec (.array buffer)))))
    (same ["/missing" "/missing" nil nil]
          (try (Files/readAllBytes missing)
               (catch java.nio.file.NoSuchFileException e
                 [(.getMessage e) (.getFile e) (.getOtherFile e) (.getReason e)])))
    (doseq [change [#(Files/delete file) #(Files/write file (byte-array 1) options) #(spit file "x")
                    #(Files/createDirectory missing attributes) #(Files/copy copy missing copying)
                    #(Files/move file copy copying)]]
      (same 'ReadOnlyFileSystemException (thrown (change))))
    (Files/delete copy)))

(defn check []
  (let [uri (URI. "jar:file:spool-embedded-resources.jar")]
    (same 'FileSystemNotFoundException (thrown (FileSystems/getFileSystem uri)))
    (let [fs (FileSystems/newFileSystem uri {})
          file (.getPath fs "/lines.txt" none)]
      (same [true true] [(.isOpen fs) (.isReadOnly fs)])
      (same fs (FileSystems/getFileSystem uri))
      (same 'FileSystemAlreadyExistsException (thrown (FileSystems/newFileSystem uri {})))
      (check-paths fs)
      (check-reading fs)
      (.close fs)
      (.close fs)
      (same false (.isOpen fs))
      (same 'ClosedFileSystemException (thrown (Files/readAllBytes file)))
      (same 'FileSystemNotFoundException (thrown (FileSystems/getFileSystem uri)))
      (with-open [again (FileSystems/newFileSystem uri {})] (same true (.isOpen again))))))
