(defmacro t [x] `(println '~x (try (let [r# ~x] (if (nil? r#) "nil" r#)) (catch Throwable e# (str (class e#) " " (ex-message e#))))))
(defn in [] (java.io.ByteArrayInputStream. (.getBytes "abc")))
(t (let [b (java.io.ByteArrayOutputStream.) o (proxy [java.io.FilterOutputStream] [b])] (.write o 65) (.write o (.getBytes "abc")) (.flush o) (.close o) (str b)))
(t (let [b (java.io.ByteArrayOutputStream.) o (proxy [java.io.FilterOutputStream] [b] (write ([x] (proxy-super write (inc x))) ([b o l] (proxy-super write b o l))))] (.write o 65) (.write o (.getBytes "abc") 0 2) (.flush o) (.close o) (str b)))
(t (let [o (java.io.FilterOutputStream. (java.io.ByteArrayOutputStream.))] (.write o 1) (.flush o) (str (class o))))
(t (slurp (proxy [java.io.FilterInputStream] [(in)])))
(t (let [o (proxy [java.io.FilterInputStream] [(in)])] [(.available o) (.read o) (.markSupported o) (.skip o 1)]))
(t (slurp (proxy [java.io.FilterInputStream] [(in)] (read ([] (proxy-super read)) ([b o l] (proxy-super read b o l))))))
(let [b (java.io.ByteArrayOutputStream.) o (java.util.zip.CheckedOutputStream. b (java.util.zip.CRC32.))]
  (.write o 65) (.write o (.getBytes "hello")) (.write o (.getBytes "abcdef") 1 2) (.flush o)
  (println (.getValue (.getChecksum o)) (str b) (instance? java.io.FilterOutputStream o))
  (let [i (java.util.zip.CheckedInputStream. (java.io.ByteArrayInputStream. (.toByteArray b)) (java.util.zip.Adler32.))]
    (println (.read i) (.skip i 2) (.getValue (.getChecksum i)) (slurp i) (.getValue (.getChecksum i)))))
(println (= (RuntimePermission. "a") (RuntimePermission. "a")) (= (RuntimePermission. "a") (RuntimePermission. "b")) (str (RuntimePermission. "a")) (.getName (RuntimePermission. "a")))
