(ns spool.main.resources
  "The resources that `spool build` puts into an executable: the files of every
  dependency, as an uberjar has them, and the directories that the project names
  in deps.edn under :spool/build {:embed [dirs]}. They become an archive, so that
  they can be read and listed like those of a JAR file."
  (:require [clojure.string :as str])
  (:import [java.io File FileInputStream FileOutputStream]
           [java.util.zip CRC32 ZipEntry ZipFile ZipOutputStream]))

(defn- as-vector [x]
  (cond (nil? x) [] (or (sequential? x) (set? x)) (vec x) :else [x]))

(defn- read-all [open]
  (with-open [in (open)] (.readAllBytes in)))

;; What a root contains, as pairs of a name and a function that answers the
;; bytes. The names are sorted: the order that a file system has is different
;; on another machine, and the executable would be, too.
(defn- walk [^File dir prefix]
  (mapcat (fn [^File f]
            (let [path (str prefix (.getName f))]
              (if (.isDirectory f)
                (walk f (str path "/"))
                [[path #(read-all (fn [] (FileInputStream. f)))]])))
          (sort-by #(.getName ^File %) (.listFiles dir))))

(defn- archive? [^File f]
  (and (.isFile f) (boolean (re-find #"(?i)\.(jar|zip)$" (.getName f)))))

;; OPENED has the archives that are open, by root, until all is written.
(defn- archive [opened root]
  (or (get @opened root)
      (let [jar (ZipFile. (File. (str root)))] (vswap! opened assoc root jar) jar)))

(defn- entries [^ZipFile jar]
  (for [^ZipEntry e (enumeration-seq (.entries jar)) :when (not (.isDirectory e))]
    [(.getName e) #(read-all (fn [] (.getInputStream jar e)))]))

(defn- root-files [opened root]
  (let [f (File. (str root))]
    (cond (.isDirectory f) (walk f "")
          (archive? f) (entries (archive opened root))
          :else [])))

(defn- root-has? [opened root name]
  (let [f (File. (str root))]
    (if (archive? f)
      (some? (.getEntry ^ZipFile (archive opened root) ^String name))
      (.exists (File. f ^String name)))))

(defn- glob-pattern
  "`*` is any run within one segment of a path, `**` any run across segments, so
  that `**/` is also no directory at all, and `?` one character but a slash. A
  pattern that ends in a slash is everything below that directory."
  [glob]
  (let [glob (if (str/ends-with? glob "/") (str glob "**") glob)]
    (loop [s glob out (StringBuilder.)]
      (cond
        (= s "") (re-pattern (str "(?s)" out))
        (str/starts-with? s "**/") (recur (subs s 3) (.append out "(?:.*/)?"))
        (str/starts-with? s "**") (recur (subs s 2) (.append out ".*"))
        (str/starts-with? s "*") (recur (subs s 1) (.append out "[^/]*"))
        (str/starts-with? s "?") (recur (subs s 1) (.append out "[^/]"))
        :else (recur (subs s 1) (.append out (java.util.regex.Pattern/quote (subs s 0 1))))))))

(defn- excluded-by [globs]
  (doseq [g globs]
    (when-not (and (string? g) (not (str/blank? g)))
      (throw (ex-info (str ":exclude-resources takes glob strings (got " (pr-str g) ")") {:exclude-resources g}))))
  (let [patterns (mapv glob-pattern (distinct globs))]
    (fn [name] (boolean (some #(re-matches % name) patterns)))))

(defn- source-of? [compiled name]
  (some #(and (str/ends-with? name %) (contains? compiled (subs name 0 (- (count name) (count %)))))
        [".clj" ".cljc" ".spool"]))

;; A map from names to what reads them. The first root that has a name wins, as
;; on a class path, and those of the project come before all others. Java
;; classes go in the native image. A program hosting the ClojureScript
;; compiler also reads library .cljs files as inputs. The second map keeps
;; track of paths deliberately left out of the resource archive.
;;
;; A source that the installation supplies, whatever a root has, stays there.
(defn- choose [opened {:keys [roots project-roots embed-dirs exclude]} compiled]
  (let [compiled (set compiled)
        cljs? (contains? compiled "cljs/compiler")
        excluded? (excluded-by exclude)
        project? (fn [name] (some #(root-has? opened % name) project-roots))
        own (into {} (mapcat #(root-files opened %)) embed-dirs)]
    (loop [files (mapcat #(root-files opened %) roots) in own out {}]
      (if-let [[[name open] & more] (seq files)]
        (cond
          (or (contains? in name) (contains? out name)) (recur more in out)
          (or (str/ends-with? name ".class") (and (not cljs?) (str/ends-with? name ".cljs")) (excluded? name)
              (source-of? compiled name) (spool.host/installed-source? name) (project? name))
          (recur more in (assoc out name true))
          :else (recur more (assoc in name open) out))
        [in out]))))

(defn- directories [names]
  (into #{} (mapcat (fn [name]
                      (let [parts (str/split name #"/")]
                        (map #(str (str/join "/" (take % parts)) "/") (range 1 (count parts))))))
        names))

;; The files are stored as they are, because they are read where the system
;; has mapped the executable. They have no time of their own.
(defn- write! [files path]
  (with-open [out (ZipOutputStream. (FileOutputStream. (str path)))]
    (.setMethod out ZipOutputStream/STORED)
    (doseq [name (sort (concat (keys files) (directories (keys files))))]
      (let [open (get files name)
            data (if open (open) (byte-array 0))
            crc (doto (CRC32.) (.update data 0 (alength data)))]
        (.putNextEntry out (doto (ZipEntry. ^String name)
                             (.setTime 0)
                             (.setSize (alength data))
                             (.setCompressedSize (alength data))
                             (.setCrc (.getValue crc))))
        (.write out data 0 (alength data))
        (.closeEntry out)))))

(defn pack
  "What the build calls when the program is compiled, with the paths of its
  namespaces and the file that becomes the archive."
  [{:keys [roots project-roots embed-dirs build]}]
  (let [own (set (concat project-roots embed-dirs))
        project {:roots (remove own roots) :project-roots project-roots :embed-dirs embed-dirs
                 :exclude (as-vector (:exclude-resources build))}]
    (fn [compiled path]
      (let [opened (volatile! {})]
        (try
          (let [[files left-out] (choose opened project compiled)]
            (if (empty? files) (.close (FileOutputStream. (str path))) (write! files path))
            (into left-out (map (fn [name] [name true])) (keys files)))
          (finally (run! #(.close ^ZipFile %) (vals @opened))))))))

(defn included
  "The namespaces that the project wants in the executable though nothing names
  them before it runs."
  [build]
  (into [] (comp (map str) (remove str/blank?) (distinct)) (as-vector (:include build))))
