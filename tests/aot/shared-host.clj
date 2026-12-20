;; Other host objects, Vars, namespaces, multimethods and proxies between threads.
(ns shared-host
  (:require [clojure.edn :as edn] [clojure.string :as str])
  (:import [java.nio ByteBuffer] [java.nio.channels FileChannel] [java.nio.file Files Paths Path OpenOption StandardOpenOption]
           [java.io File RandomAccessFile PushbackReader StringReader] [java.util Scanner Random]
           [java.util.concurrent CountDownLatch]
           [java.util.regex Pattern] [java.util.zip ZipOutputStream ZipEntry ZipFile]))
(def T 8)
(defn all [f] (let [gate (CountDownLatch. 1)
                    fs (mapv (fn [t] (future (.await gate) (f t))) (range T))]
                (.countDown gate) (mapv deref fs)))
(defmacro check [nm expr]
  `(when-not (true? ~expr) (throw (ex-info (str "Failed: " ~nm) {}))))
(def want (vec (range 8000)))
;; objects shared between threads
(check "stream source" (= want (vec (sort (.toArray (.parallel (java.util.stream.Stream/of (to-array want))))))))
(check "streams" (every? #(= 31996000 %) (all (fn [_] (.reduce (java.util.Arrays/stream (to-array want)) 0 (reify java.util.function.BinaryOperator (apply [_ a b] (+ a b))))))))
(check "buffers" (every? true? (all (fn [t] (every? true? (for [i (range 500)]
   (let [b (ByteBuffer/allocate 32)] (.putInt b (int i)) (.putLong b (long t)) (.putDouble b 1.5) (.flip b)
     (and (= i (.getInt b)) (= t (.getLong b)) (= 1.5 (.getDouble b)) (= 0 (.remaining b))))))))))
(check "scanner" (every? #(= 4950 %) (all (fn [_] (let [s (Scanner. (str/join " " (range 100)))] (loop [a 0] (if (.hasNextInt s) (recur (+ a (.nextInt s))) a)))))))
(def rf (File/createTempFile "coilhost" ".bin"))
(.deleteOnExit rf)
(check "random access"
  (with-open [r (RandomAccessFile. rf "rw")]
    (.setLength r 0)
    (all (fn [t] (dotimes [i 200] (locking r (.seek r (* 8 (+ i (* t 200)))) (.writeLong r (+ i (* t 200)))))))
    (and (= (* 8 1600) (.length r))
         (every? true? (all (fn [t] (let [rnd (Random. t)] (every? true? (for [_ (range 300)] (let [i (.nextInt rnd 1600)] (= i (locking r (.seek r (* 8 i)) (.readLong r))))))))))
         (do (.seek r 0) (= (range 1600) (sort (apply concat (all (fn [_] (vec (repeatedly 200 #(locking r (.readLong r)))))))))))))
(check "channel"
  (with-open [c (FileChannel/open (.toPath rf) (into-array OpenOption [StandardOpenOption/READ StandardOpenOption/WRITE]))]
    (all (fn [t] (dotimes [i 200] (let [b (ByteBuffer/allocate 8)] (.putLong b (* 3 (+ i (* t 200)))) (.flip b) (.write c b (* 8 (+ i (* t 200))))))))
    (and (= 12800 (.size c))
         (every? true? (all (fn [t] (every? true? (for [i (range 200)] (let [b (ByteBuffer/allocate 8)] (.read c b (* 8 i)) (.flip b) (= (* 3 i) (.getLong b)))))))))))
(check "channel lock"
  (with-open [c (FileChannel/open (.toPath rf) (into-array OpenOption [StandardOpenOption/READ StandardOpenOption/WRITE]))]
    (let [n (atom 0)]
      (all (fn [t] (dotimes [i 50] (let [l (try (.lock c 0 10 false) (catch java.nio.channels.OverlappingFileLockException _ nil))]
                                     (when l (when (not= 1 (swap! n inc)) (throw (Exception. "two locks"))) (swap! n dec) (.release l))))))
      (= 0 @n))))
(check "proxy" (every? true? (all (fn [t] (every? true? (for [i (range 500)]
    (let [p (proxy [java.util.AbstractList] [] (get [j] (* j i)) (size [] 5))
          q (proxy [Object Comparable] [] (toString [] (str t "-" i)) (compareTo [o] i))]
      (and (= [0 i (* 2 i) (* 3 i) (* 4 i)] (vec p)) (= (str t "-" i) (str q)) (= i (.compareTo ^Comparable q nil)) (instance? Comparable q)
           (instance? java.util.List p)))))))))
(def a (atom 0))
(check "watches" (do (all (fn [t] (dotimes [i 300] (add-watch a [t i] (fn [_ _ _ _])) (when (odd? i) (remove-watch a [t i])))))
                     (= (* T 150) (count (.getWatches ^clojure.lang.IRef a)))))
(def v 0)
(check "var watches" (do (all (fn [t] (dotimes [i 100] (add-watch #'v [t i] (fn [_ _ _ _])))))
                     (= (* T 100) (count (.getWatches #'v)))))
(doseq [t (range T) i (range 100)] (remove-watch #'v [t i]))
(check "alter-var-root" (do (all (fn [_] (dotimes [_ 2000] (alter-var-root #'v inc)))) (= 16000 v)))
(check "alter-meta" (do (all (fn [_] (dotimes [_ 1000] (alter-meta! #'v update :n (fnil inc 0))))) (= 8000 (:n (meta #'v)))))
(defmulti mm identity)
(check "multimethods" (do (all (fn [t] (dotimes [i 200] (.addMethod ^clojure.lang.MultiFn mm [t i] (fn [_] (+ t i))))))
                          (and (= 1600 (count (methods mm))) (= 12 (mm [5 7]))
                               (every? true? (all (fn [t] (every? #(= (+ t %) (mm [t %])) (range 200))))))))
(check "patterns" (every? true? (all (fn [t] (every? true? (for [i (range 300)] (= (str i) (re-find (Pattern/compile (str "[" (first (str i)) "]\\d*")) (str "x" i)))))))))
(check "intern" (do (all (fn [t] (dotimes [i 300] (intern 'shared-host (symbol (str "g" i)) i))))
                    (every? #(= % @(ns-resolve 'shared-host (symbol (str "g" %)))) (range 300))))
(check "intern identity" (apply = (all (fn [t] (mapv #(System/identityHashCode (intern 'shared-host (symbol (str "h" %)))) (range 300))))))
(check "ns-publics" (do (all (fn [t] (if (even? t) (dotimes [i 300] (intern 'shared-host (symbol (str "k" t "-" i)) i)) (dotimes [_ 20] (assert (contains? (ns-publics 'shared-host) 'want))))))
                        (= 1200 (count (filter #(str/starts-with? (name %) "k") (keys (ns-publics 'shared-host)))))))
(check "create-ns" (apply = (all (fn [t] (mapv #(System/identityHashCode (create-ns (symbol (str "some.ns" %)))) (range 200))))))
(check "macroexpand" (every? true? (all (fn [t] (every? true? (for [i (range 100)] (= 'if (first (macroexpand `(when ~i ~t))))))))))
(check "eval" (every? true? (all (fn [t] (every? true? (for [i (range 30)] (= (+ t i) (eval `(let [x# ~t] (+ x# ~i))))))))))
(check "edn" (every? true? (all (fn [t] (every? true? (for [i (range 300)] (= {:a [i t] :b #{i}} (edn/read-string (pr-str {:a [i t] :b #{i}})))))))))
(check "shared edn reader" (let [r (PushbackReader. (StringReader. (str/join " " (map #(str "{:n " % "}") want))))]
  (= want (sort (map :n (apply concat (all (fn [_] (loop [out []] (let [x (locking r (edn/read {:eof nil} r))] (if x (recur (conj out x)) out)))))))))))
(check "suppressed" (let [e (Exception. "x")] (all (fn [_] (dotimes [_ 200] (.addSuppressed e (Exception. "y")) (when (zero? (rem (hash _) 7)) (.getSuppressed e)))))
                      (= 1600 (count (.getSuppressed e)))))
(check "init cause" (let [e (Exception. "x")] (= 1 (count (filter true? (all (fn [_] (try (.initCause e (Exception. "c")) true (catch IllegalStateException _ false)))))))))
(check "properties" (do (all (fn [t] (dotimes [i 200] (System/setProperty (str "coil." t "." i) (str i)))))
                        (every? true? (for [t (range T) i (range 200)] (= (str i) (System/getProperty (str "coil." t "." i)))))))
(check "classes" (every? true? (all (fn [t] (every? true? (for [i (range 1000)] (and (= "java.lang.String" (.getName (class "x"))) (= "String" (.getSimpleName String)) (contains? (supers (class [])) java.util.List))))))))
(check "files" (every? true? (all (fn [t] (every? true? (for [i (range 100)]
   (let [f (File/createTempFile "coilhost" (str "." t))] (spit f (str t i)) (let [r (= (str t i) (slurp f))] (and r (.exists f) (= (str "." t) (subs (.getName f) (str/last-index-of (.getName f) "."))) (.delete f) (not (.exists f)))))))))))
(def zf (File/createTempFile "coilhost" ".zip"))
(check "zip" (do (with-open [z (ZipOutputStream. (java.io.FileOutputStream. zf))]
                   (dotimes [i 50] (.putNextEntry z (ZipEntry. (str "e" i))) (.write z (.getBytes (apply str (repeat 1000 i)))) (.closeEntry z)))
                 (with-open [z (ZipFile. zf)]
                   (every? true? (all (fn [t] (every? true? (for [i (range 50)] (= (apply str (repeat 1000 i)) (slurp (.getInputStream z (.getEntry z (str "e" i)))))))))))))
(.delete zf)
(check "process" (every? true? (all (fn [t] (every? true? (for [i (range 5)]
   (let [p (.start (ProcessBuilder. ["/bin/echo" (str t "." i)]))] (and (= (str t "." i "\n") (slurp (.getInputStream p))) (= 0 (.waitFor p)) (identical? p (.get (.onExit p)))))))))) )
(check "redefs" (do (dotimes [_ 50] (with-redefs [v 5] (assert (= 5 v)))) (= 16000 v)))
(check "thread-names" (apply distinct? (apply concat (all (fn [_] (mapv (fn [_] (.getName (Thread. (fn [])))) (range 100)))))))
(check "thread local" (let [tl (proxy [ThreadLocal] [] (initialValue [] (Object.)))] (apply distinct? (all (fn [_] (System/identityHashCode (.get tl)))))))
(println "Shared host OK")
(shutdown-agents)
