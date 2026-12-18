(import '[java.io ByteArrayInputStream ByteArrayOutputStream FileOutputStream]
        '[java.util Base64]
        '[java.util.zip ZipEntry GZIPOutputStream GZIPInputStream]
        '[java.util.jar JarFile JarInputStream JarOutputStream Manifest])

(let [archive "roundtrip.jar"
      m (Manifest.)
      data (.getBytes (apply str (repeat 100 "こんにちは, Coil!\n")) "UTF-8")]
  (.putValue (.getMainAttributes m) "Manifest-Version" "1.0")
  (.putValue (.getMainAttributes m) "Multi-Release" "true")
  (with-open [out (JarOutputStream. (FileOutputStream. archive) m)]
    (doseq [[name text] [["hello" "base"] ["META-INF/versions/11/hello" "release"]]]
      (.putNextEntry out (ZipEntry. name))
      (.write out (.getBytes text "UTF-8")))
    (.putNextEntry out (ZipEntry. "text.b64"))
    (.write out (.encode (Base64/getEncoder) data)))
  (with-open [file (JarFile. (java.io.File. archive) true 1 (Runtime/version))]
    (assert (.isMultiRelease file))
    (let [e (.getJarEntry file "hello")]
      (assert (= "META-INF/versions/11/hello" (.getRealName e)))
      (with-open [stream (.getInputStream file e)]
        (assert (= "release" (slurp stream))))))
  (with-open [input (JarInputStream. (java.io.FileInputStream. archive))]
    (assert (= "1.0" (.getValue (.getMainAttributes (.getManifest input)) "manifest-version")))
    (.getNextEntry input)
    (.getNextEntry input)
    (assert (= "text.b64" (.getName (.getNextEntry input))))
    (assert (= (seq data) (seq (.readAllBytes (.wrap (Base64/getDecoder) input))))))
  (let [buf (ByteArrayOutputStream.)]
    (with-open [encoded (.wrap (.withoutPadding (Base64/getUrlEncoder)) buf)
                zip (GZIPOutputStream. encoded 13)]
      (.write zip data))
    (with-open [zip (GZIPInputStream. (.wrap (Base64/getUrlDecoder) (ByteArrayInputStream. (.toByteArray buf))) 11)]
      (assert (= (seq data) (seq (.readAllBytes zip)))))))
(println "Archives OK")
