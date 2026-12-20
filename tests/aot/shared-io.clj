;; Streams, readers and writers that several threads use at the same time.
(require '[clojure.java.io :as io] '[clojure.string :as str])
(import '[java.io BufferedReader InputStreamReader ByteArrayInputStream ByteArrayOutputStream BufferedInputStream PushbackInputStream PipedInputStream PipedOutputStream StringReader PushbackReader PrintWriter BufferedWriter OutputStreamWriter StringWriter File FileInputStream FileOutputStream DataInputStream DataOutputStream LineNumberReader SequenceInputStream RandomAccessFile]
        '[java.util.zip GZIPInputStream GZIPOutputStream ZipOutputStream ZipEntry ZipInputStream ZipFile])
(defn ok [nm x] (when-not x (throw (ex-info (str "Failed: " nm) {}))))
(defn par [n f] (let [gate (promise) fs (mapv (fn [i] (future @gate (f i))) (range n))] (deliver gate 1) (mapv deref fs)))
(def tmp (File/createTempFile "iotest" ".txt"))
(def path (.getPath tmp))
(def text (apply str (map #(str "line " % " é𝄞" (when (odd? (quot % 7)) "\r") "\n") (range 5000))))
(spit tmp text)
(def lines (str/split text #"\r?\n"))
(ok "slurp" (every? #(= text %) (par 8 (fn [_] (slurp path)))))
(ok "line-seq" (every? #(= lines %) (par 8 (fn [_] (with-open [r (io/reader path)] (doall (line-seq r)))))))
(ok "spit" (every? true? (par 8 (fn [i] (dotimes [k 50] (spit (str path "." i) (str i "-" k)) (assert (= (str i "-" k) (slurp (str path "." i))))) (io/delete-file (str path "." i))))))
;; One reader shared by all threads: every line once.
(with-open [r (BufferedReader. (InputStreamReader. (FileInputStream. path)) 64)]
  (let [got (apply concat (par 8 (fn [_] (loop [acc []] (if-let [l (.readLine r)] (recur (conj acc l)) acc)))))]
    (ok "shared readLine" (= (frequencies lines) (frequencies got)))))
(with-open [r (BufferedReader. (StringReader. text))]
  (let [got (apply concat (par 8 (fn [_] (loop [acc []] (if-let [l (.readLine r)] (recur (conj acc l)) acc)))))]
    (ok "shared string reader" (= (frequencies lines) (frequencies got)))))
(let [data (byte-array (map unchecked-byte (range 100000)))]
  (doseq [[nm mk] [["bytes" #(ByteArrayInputStream. data)] ["buffered" #(BufferedInputStream. (ByteArrayInputStream. data) 37)]
                   ["pushback" #(PushbackInputStream. (BufferedInputStream. (ByteArrayInputStream. data)))]]]
    (let [in (mk) sums (par 8 (fn [_] (loop [n 0 s 0] (let [b (.read ^java.io.InputStream in)] (if (neg? b) [n s] (recur (inc n) (+ s b)))))))]
      (ok (str "shared read " nm) (= [100000 (reduce + (map #(bit-and % 255) data))] (reduce (fn [[a b] [c d]] [(+ a c) (+ b d)]) sums))))))
(let [o (ByteArrayOutputStream.) b (java.io.BufferedOutputStream. o 13) f (byte-array [1 2 3 4])]
  (par 8 (fn [_] (dotimes [i 5000] (.write b f 0 4))))
  (.flush b)
  (ok "shared write" (and (= 160000 (.size o)) (= #{[1 2 3 4]} (set (map vec (partition 4 (.toByteArray o))))))))
(let [o (ByteArrayOutputStream.)]
  (par 8 (fn [i] (dotimes [k 10000] (.write o (int i)))))
  (ok "shared write byte" (= {0 10000 1 10000 2 10000 3 10000 4 10000 5 10000 6 10000 7 10000} (frequencies (.toByteArray o)))))
(let [w (StringWriter.) p (PrintWriter. (BufferedWriter. w))]
  (par 8 (fn [i] (dotimes [k 2000] (.println p (str i ":" k)))))
  (.flush p)
  (ok "shared println" (= (set (for [i (range 8) k (range 2000)] (str i ":" k))) (set (str/split-lines (str w))))))
(let [f (str path ".w") w (io/writer f)]
  (par 8 (fn [i] (dotimes [k 2000] (.write w (str i ":" k "é\n")))))
  (.close w)
  (ok "shared file writer" (= (set (for [i (range 8) k (range 2000)] (str i ":" k "é"))) (set (str/split-lines (slurp f)))))
  (io/delete-file f))
;; close while others are reading
(ok "close while reading"
  (every? true? (for [k (range 200)]
    (let [in (FileInputStream. path) fs (mapv (fn [_] (future (let [b (byte-array 100)] (try (loop [] (if (pos? (.read in b)) (recur) true)) (catch java.io.IOException e true))))) (range 4))]
      (.close in) (every? true? (map deref fs))))))
(let [in (PipedInputStream.) out (PipedOutputStream. in) f (future (slurp in))]
  (dotimes [i 1000] (.write out (.getBytes (str i "\n")))) (.close out)
  (ok "pipe" (= (apply str (map #(str % "\n") (range 1000))) @f)))
;; a blocked reader must not keep others from running, nor the collector
(let [in (PipedInputStream.) out (PipedOutputStream. in) r (io/reader in) f (future (.readLine r))]
  (Thread/sleep 20)
  (par 8 (fn [_] (dotimes [i 200] (slurp path))))
  (System/gc)
  (ok "blocked readLine" (not (realized? f)))
  (.write out (.getBytes "hello\n")) (.flush out)
  (ok "woken readLine" (= "hello" (deref f 2000 :late)))
  (.close out))
(let [gz (fn [^String s] (let [o (ByteArrayOutputStream.)] (with-open [g (GZIPOutputStream. o)] (.write g (.getBytes s))) (.toByteArray o)))]
  (ok "gzip" (every? true? (par 8 (fn [_] (every? #(= text %) (repeatedly 20 #(slurp (GZIPInputStream. (ByteArrayInputStream. (gz text)))))))))))
(let [f (str path ".zip")]
  (with-open [z (ZipOutputStream. (FileOutputStream. f))]
    (dotimes [i 50] (.putNextEntry z (ZipEntry. (str "e" i))) (.write z (.getBytes (str i text))) (.closeEntry z)))
  (with-open [z (ZipFile. f)]
    (ok "zip file" (every? true? (par 8 (fn [_] (every? (fn [i] (= (str i text) (slurp (.getInputStream z (.getEntry z (str "e" i)))))) (range 50)))))))
  (ok "zip input" (every? #{50} (par 8 (fn [_] (with-open [z (ZipInputStream. (io/input-stream f))] (loop [n 0] (if-let [e (.getNextEntry z)] (do (assert (= (str n text) (String. (.readAllBytes z) "UTF-8")) ) (recur (inc n))) n)))))))
  (io/delete-file f))
(let [o (ByteArrayOutputStream.) d (DataOutputStream. o)]
  (par 8 (fn [i] (dotimes [k 1000] (.writeLong d (+ k (* i 1000))))))
  (let [in (DataInputStream. (ByteArrayInputStream. (.toByteArray o)))]
    (ok "data streams" (= (range 8000) (sort (repeatedly 8000 #(.readLong in)))))))
(let [r (LineNumberReader. (StringReader. text))]
  (ok "line numbers" (= 5000 (do (while (.readLine r)) (.getLineNumber r)))))
(let [r (BufferedReader. (StringReader. "ab\r\ncd\n\nx") 3)]
  (ok "mixed" (= ["ab" 99 "d" "" "x" nil] [(.readLine r) (.read r) (.readLine r) (.readLine r) (.readLine r) (.readLine r)])))
(let [r (BufferedReader. (InputStreamReader. (ByteArrayInputStream. (.getBytes "abc\ndef"))))]
  (.mark r 100) (ok "mark" (= ["abc" "abc" "def" -1] [(.readLine r) (do (.reset r) (.readLine r)) (.readLine r) (.read r)])))
(let [r (PushbackReader. (StringReader. (apply str (map #(str "{:a " % "} ") (range 4000)))))
      got (apply concat (par 8 (fn [_] (loop [a []] (let [x (read {:eof nil} r)] (if x (recur (conj a x)) a))))))]
  (ok "shared read" (= (set (map #(hash-map :a %) (range 4000))) (set got))))
(ok "seq in" (= "abcd" (slurp (SequenceInputStream. (ByteArrayInputStream. (.getBytes "ab")) (ByteArrayInputStream. (.getBytes "cd"))))))
(io/delete-file tmp)
(println "Shared I/O OK")
(shutdown-agents)
