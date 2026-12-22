(ns embed.core
  (:require [clojure.java.io :as io] [dirlib.core :as d] [jarlib.core :as j] [embed.nio :as nio])
  (:import [java.util.jar JarFile]))

(defmacro same [want x] `(let [got# ~x] (when-not (= ~want got#) (throw (ex-info (str '~x) {:want ~want :got got#})))))

(def at-load (slurp (io/resource "own/at-load.txt")))
(def loader (.getContextClassLoader (Thread/currentThread)))
(def pixel [-119 80 78 71 13 10 26 10 -1 0 -2])

(defn bytes-of [in]
  (let [out (java.io.ByteArrayOutputStream.)]
    (with-open [in in] (io/copy in out))
    (vec (.toByteArray out))))

(defn check-libraries []
  (same "dir template" d/template)
  (same "jar template" j/template)
  (same "from a (load)ed file" d/loaded)
  (same "from the project" (slurp (io/resource "shared.txt")))
  (same nil (io/resource "dirlib/core.clj"))
  (same nil (io/resource "dirlib/core.cljs"))
  (same nil (io/resource "jarlib/Some.class"))
  (same nil (io/resource "externs/dirlib.ext.js"))
  (same "only named at run time" @(requiring-resolve 'dirlib.late/text))
  (same :included @(requiring-resolve 'dirlib.included/here)))

(defn check-reading [url]
  (same "jar:file:spool-embedded-resources.jar!/dirlib/pixel.png" (str url))
  (same "jar" (.getProtocol url))
  (same pixel (bytes-of (io/input-stream url)))
  (same pixel (bytes-of (io/input-stream (str url))))
  (same pixel (bytes-of (.openStream url)))
  (same pixel (bytes-of (.getResourceAsStream loader "dirlib/pixel.png")))
  (same pixel (bytes-of (.getResourceAsStream String "/dirlib/pixel.png")))
  (same url (.getResource loader "dirlib/pixel.png"))
  (same [url] (enumeration-seq (.getResources loader "dirlib/pixel.png")))
  (same url (io/resource "dirlib/pixel.png" loader))
  (same ["first" "second"] (with-open [r (io/reader (io/resource "lines.txt"))] (vec (line-seq r))))
  (let [file (java.io.File/createTempFile "embed" ".png")]
    (with-open [in (io/input-stream url)] (io/copy in file))
    (same pixel (bytes-of (io/input-stream file)))
    (io/delete-file file))
  (same "jar:file:spool-embedded-resources.jar!/a%20b%25%5b1%5d.txt" (str (io/resource "a b%[1].txt")))
  (same "odd name" (slurp (io/resource "a b%[1].txt")))
  (let [c (.openConnection url)]
    (same "image/png" (.getContentType c))
    (same 11 (.getContentLength c))
    (same 0 (.getLastModified c))
    (same "dirlib/pixel.png" (.getEntryName c))
    (same pixel (bytes-of (.getInputStream c)))
    (same "spool-embedded-resources.jar" (.getName (.getJarFile c))))
  (let [a (.openConnection url)
        b (.openConnection url)]
    (.setUseCaches a false)
    (.setUseCaches b false)
    (with-open [first (.getJarFile a)]
      (.putValue (.getMainAttributes (.getManifest first)) "Changed" "yes")
      (.putValue (.getAttributes (.getManifest first) "jarlib.txt") "Sample" "changed"))
    (with-open [other (.getJarFile b)]
      (same nil (.getValue (.getMainAttributes (.getManifest other)) "Changed"))
      (same "original" (.getValue (.getAttributes (.getManifest other) "jarlib.txt") "Sample"))
      (same pixel (bytes-of (.getInputStream b)))))
  (same :missing (try (.getInputStream (.openConnection (java.net.URL. "jar:file:spool-embedded-resources.jar!/no"))) 
                      (catch java.io.FileNotFoundException _ :missing))))

(defn check-archive []
  (same "jar:file:spool-embedded-resources.jar!/dirlib" (str (io/resource "dirlib")))
  (same nil (io/resource "dirli"))
  (same nil (io/resource "/shared.txt"))
  (same :null (try (io/resource nil) (catch NullPointerException _ :null)))
  (same true (spool.host/embedded-resource? "lines.txt"))
  (same false (spool.host/embedded-resource? "dirlib/"))
  (with-open [jar (JarFile. "spool-embedded-resources.jar")]
    (let [names (mapv #(.getName %) (enumeration-seq (.entries jar)))]
      (same names (vec (sort names)))
      (same (spool.host/embedded-resource-names) (filterv #(not (.endsWith % "/")) names))
      (same true (.isDirectory (.getEntry jar "dirlib/")))
      (same "first\nsecond\n" (slurp (.getInputStream jar (.getEntry jar "lines.txt")))))))

(defn -main [& _]
  (same "read while loading" at-load)
  (check-libraries)
  (check-reading (io/resource "dirlib/pixel.png"))
  (check-archive)
  (nio/check)
  ;; What is not embedded is found where the program runs.
  (println "Embedded resources OK," (if-let [r (io/resource "beside.txt")] (slurp r) "alone")))
