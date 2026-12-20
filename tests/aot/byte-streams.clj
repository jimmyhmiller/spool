;; The methods of byte streams that compiled code does in place, with every
;; kind of stream, at their ends, and with other receivers.
(import '(java.io ByteArrayInputStream ByteArrayOutputStream PushbackInputStream BufferedInputStream
                  BufferedOutputStream DataInputStream InputStream OutputStream StringReader PushbackReader
                  SequenceInputStream IOException))
(defn check [what expected actual]
  (when-not (= expected actual) (throw (ex-info (str "Wrong " what) {:expected expected :actual actual}))))
(defn failure [f] (try (f) (catch Throwable e [(.getSimpleName (class e)) (.getMessage e)])))
(defn source ^InputStream [& xs] (ByteArrayInputStream. (byte-array (map unchecked-byte xs))))

(defn next-byte [^InputStream in] (.read in))
(defn next-long ^long [^InputStream in] (let [b (.read in)] (if (neg? b) -100 (* 2 b))))
(defn read-all [in] (loop [out []] (let [b (next-byte in)] (if (neg? b) out (recur (conj out b))))))
(check "bytes" [0 127 128 255] (read-all (source 0 127 128 255)))
(check "long" [2 510 -100 -100] (let [in (source 1 255)] [(next-long in) (next-long in) (next-long in) (next-long in)]))
(doseq [wrap [identity #(PushbackInputStream. %) #(BufferedInputStream. %) #(BufferedInputStream. % 2) #(DataInputStream. %)
              #(PushbackInputStream. (BufferedInputStream. %)) #(PushbackInputStream. (PushbackInputStream. %))
              #(SequenceInputStream. % (source))]]
  (check "wrapped" [1 200 3 4 5] (read-all (wrap (source 1 200 3 4 5)))))
(check "untyped" [7 -1] (let [in (source 7) f (fn [x] (.read x))] [(f in) (f in)]))
(check "part of an array" [2 3] (read-all (ByteArrayInputStream. (byte-array [1 2 3 4]) 1 2)))

(defn unread! [^PushbackInputStream in b] (.unread in (int b)))
(let [in (PushbackInputStream. (source 1 2 3) 2)]
  (check "unread" [1 nil 1 2 nil nil 9 8 3 -1]
         [(next-byte in) (unread! in 1) (next-byte in) (next-byte in) (unread! in 8) (unread! in 265)
          (next-byte in) (next-byte in) (next-byte in) (next-byte in)]))
(let [in (PushbackInputStream. (source 1))]
  (unread! in 5)
  (check "full" ["IOException" "Push back buffer is full"] (failure #(unread! in 6)))
  (check "after that" [5 1 -1] [(next-byte in) (next-byte in) (next-byte in)])
  (unread! in -1)
  (check "after the end" [255 -1] [(next-byte in) (next-byte in)])
  (.close in)
  (check "closed" ["IOException" "Stream closed"] (failure #(next-byte in)))
  (check "closed for unread" ["IOException" "Stream closed"] (failure #(unread! in 1))))
(let [in (BufferedInputStream. (source 1 2 3))]
  (next-byte in) (.mark in 10) (next-byte in) (next-byte in) (.reset in)
  (check "mark and reset" [2 3 -1] [(next-byte in) (next-byte in) (next-byte in)])
  (.close in)
  (check "closed buffer" ["IOException" "Stream closed"] (failure #(next-byte in))))
(let [in (source 1 2)] (.close in) (check "closed array" [1 2] (read-all in)))

(defn fill! [^InputStream in ^bytes a off n] (.read in a (int off) (int n)))
(let [a (byte-array 6) in (PushbackInputStream. (source 1 2 3 4 5 6 7) 2)]
  (check "ranges" [2 0 3 [0 1 2 3 4 5]] [(fill! in a 1 2) (fill! in a 6 0) (fill! in a 3 3) (vec a)])
  (unread! in 99)
  (check "pushed back first" [3 [99 6 7 3 4 5]] [(fill! in a 0 4) (vec a)])
  (check "end" -1 (fill! in a 0 1))
  (doseq [[off n] [[-1 1] [0 -1] [5 2] [7 0]]]
    (check "range" "IndexOutOfBoundsException" (first (failure #(fill! in a off n)))))
  (check "no array" "NullPointerException" (first (failure #(fill! in nil 0 1)))))
(let [a (byte-array [1 2 3 4 5]) in (ByteArrayInputStream. a)]
  (check "its own array" [4 [1 1 2 3 4]] [(fill! in a 1 4) (vec a)]))

(defn put! [^OutputStream out b] (.write out (unchecked-int b)))
(let [out (ByteArrayOutputStream. 2)]
  (doseq [b [1 200 256 -1 65 66 67]] (put! out b))
  (check "written" [7 [1 -56 0 -1 65 66 67]] [(.size out) (vec (.toByteArray out))])
  (.reset out) (put! out 5)
  (check "after reset" [1 [5]] [(.size out) (vec (.toByteArray out))]))
(let [out (ByteArrayOutputStream.) b (BufferedOutputStream. out 3)]
  (doseq [x (range 8)] (put! b x))
  (check "buffered" 6 (.size out)) (.flush b)
  (check "flushed" (range 8) (vec (.toByteArray out))))

(check "readers" [97 98 97 -1]
       (let [r (PushbackReader. (StringReader. "ab")) next #(.read ^PushbackReader r)]
         [(next) (next) (do (.unread ^PushbackReader r (int \a)) (next)) (next)]))
(check "nil" "NullPointerException" (first (failure #(next-byte nil))))
(def log (atom []))
(check "streams of the program" [7 7 [[1 4]]]
       (let [in (proxy [InputStream] [] (read ([] 7) ([a off n] (swap! log conj [off n]) n)))
             out (proxy [OutputStream] [] (write ([b] (swap! log conj b))))]
         [(next-byte in) (quot (next-long in) 2) (do (fill! in (byte-array 9) 1 4) @log)]))

;; Threads that share a stream get every byte once.
(let [n 40000 in (PushbackInputStream. (ByteArrayInputStream. (byte-array n (unchecked-byte 1))))
      workers (mapv (fn [_] (future (loop [k 0] (if (neg? (long (next-byte in))) k (recur (inc k)))))) (range 4))]
  (check "shared input" n (reduce + (map deref workers))))
(let [out (ByteArrayOutputStream. 1)
      workers (mapv (fn [i] (future (dotimes [_ 10000] (put! out i)))) (range 4))]
  (run! deref workers)
  (check "shared output" {0 10000 1 10000 2 10000 3 10000} (frequencies (.toByteArray out))))
(println "Byte streams OK")
(shutdown-agents)
