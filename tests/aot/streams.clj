(ns streams
  (:import [java.io BufferedInputStream BufferedReader BufferedWriter ByteArrayInputStream ByteArrayOutputStream
            DataInputStream InputStream PushbackInputStream PushbackReader Reader StringReader StringWriter]
           [java.nio.charset StandardCharsets]
           [java.util.concurrent TimeUnit]))

(defmacro outcome [& body]
  `(try (do ~@body) (catch Throwable e# [(.getName (class e#)) (.getMessage e#)])))

;;; Byte streams
(defn input ^InputStream [& bytes] (ByteArrayInputStream. (byte-array (map unchecked-byte bytes))))
(defn drain [^InputStream in] (loop [r []] (let [b (.read in)] (if (neg? b) (conj r b) (recur (conj r b))))))

(defn byte-reads []
  (prn :all (drain (input 0 1 127 128 255 10)) (drain (input)))
  (prn :pushed
       (let [in (PushbackInputStream. (input 1 2 3))]
         [(.read in) (do (.unread in 200) (.read in)) (.read in)
          (do (.unread in -1) (.read in)) (.read in) (.read in) (do (.unread in 9) (.read in)) (.read in)]))
  (prn :full (let [in (PushbackInputStream. (input 1 2 3))]
               (.unread in 7) [(outcome (.unread in 8)) (drain in)]))
  (prn :deep (let [in (PushbackInputStream. (input 1 2 3) 3)]
               (.unread in 7) (.unread in 8) (.read in) (.unread in 9) (.unread in 10)
               [(outcome (.unread in 11)) (.available in) (drain in)]))
  (prn :closed (let [in (PushbackInputStream. (input 1 2))]
                 (.close in) [(outcome (.read in)) (outcome (.unread in 1))]))
  (prn :buffered (drain (BufferedInputStream. (input 1 2 3 4 5) 2)) (drain (DataInputStream. (input 1 2 250)))))

(defn byte-arrays []
  (let [b (byte-array 6)]
    (prn :part
         (let [in (PushbackInputStream. (input 1 2 3 4 5 6 7) 2)]
           (.unread in 99)
           [(.read in b 1 3) (vec b) (.read in b 0 6) (vec b) (.read in b 0 6) (.read in b 0 0)]))
    (prn :bounds
         (outcome (.read (input 1 2) b 4 3)) (outcome (.read (input 1 2) b -1 1)) (outcome (.read (input 1) b 0 -1))
         (outcome (.read (input 1 2) nil 0 1)))
    (prn :buffered (let [in (BufferedInputStream. (input 1 2 3 4 5 6 7 8) 3)]
                     [(.read in) (.read in b 0 6) (vec b) (.read in b 0 6) (vec b)]))
    (prn :own (let [arr (byte-array [1 2 3 4 5]) in (ByteArrayInputStream. arr)] [(.read in arr 1 4) (vec arr)]))))

(defn byte-writes []
  (let [out (ByteArrayOutputStream.) b (byte-array [1 2 3 -4 5])]
    (.write out 65) (.write out 300) (.write out -1) (.write out b) (.write out b 1 3) (.write out b 5 0)
    (prn :written (vec (.toByteArray out)) (.size out))
    (aset-byte b 0 77)
    (prn :copied (vec (.toByteArray out)))
    (prn :bounds (outcome (.write out b 3 3)) (outcome (.write out b -1 1)) (.size out))
    (let [a (.toByteArray out)] (aset-byte a 0 1) (prn :fresh (first (.toByteArray out))))))

;;; Streams of the program behind the same calls
(defn own-streams []
  (let [log (atom []) left (atom [5 6 7])
        in (proxy [InputStream] []
             (read ([] (let [x (or (first @left) -1)] (swap! left rest) x))
               ([b off n] (swap! log conj [(alength ^bytes b) off n]) (aset-byte b off 42) 1)))
        out (proxy [java.io.OutputStream] []
              (write ([x] (swap! log conj (if (bytes? x) (vec x) x)))
                ([b off n] (swap! log conj [(vec b) off n]))))]
    (prn :read (.read ^InputStream in) (.read (PushbackInputStream. in)) (drain in))
    (prn :part (let [b (byte-array 3)] [(.read ^InputStream in b 1 2) (vec b)]))
    (doto ^java.io.OutputStream out (.write 7) (.write (byte-array [1 2])) (.write (byte-array [1 2 3]) 1 2))
    (prn :log @log)))

;;; Readers
(defn chars-of [^Reader r] (loop [s []] (let [c (.read r)] (if (neg? c) s (recur (conj s (char c)))))))
(defn readers []
  (prn :text (chars-of (StringReader. "a\r\néz")) (chars-of (BufferedReader. (StringReader. "xyz") 2)))
  (prn :pushed
       (let [r (PushbackReader. (StringReader. "ab\ncd"))]
         [(.read r) (do (.unread r (int \Z)) (.read r)) (.read r) (.read r)
          (do (.unread r 10) (outcome (.unread r 11))) (.read r) (.read r) (.read r) (.read r) (.read r)]))
  (prn :part (let [r (PushbackReader. (StringReader. "abcdef") 2) cs (char-array 4 \.)]
               (.unread r (int \-))
               [(.read r cs 1 3) (vec cs) (.read r cs 0 4) (vec cs) (.read r cs 0 4)]))
  (prn :closed (let [s (StringReader. "ab") r (PushbackReader. s)] (.close s) [(outcome (.read r)) (outcome (.read s))]))
  (prn :marked (let [r (StringReader. "abcd")] (.read r) (.mark r 5) [(.read r) (.read r) (do (.reset r) (.read r))]))
  (prn :crlf (let [r (BufferedReader. (StringReader. "a\r\nb\nc"))] [(.readLine r) (.read r) (.readLine r) (.readLine r) (.readLine r)]))
  (prn :lines (let [r (clojure.lang.LineNumberingPushbackReader. (StringReader. "a\r\nb"))]
                [(.read r) (.getLineNumber r) (.read r) (.getLineNumber r) (.getColumnNumber r) (.read r) (.getColumnNumber r)]))
  (prn :forms (let [r (PushbackReader. (StringReader. "(a b) 12 x"))] [(read r) (.read r) (read r) (read r) (read r false :eof)])))

;;; Writers
(defn writers []
  (let [w (StringWriter.) b (BufferedWriter. w 4)]
    (.write b "ab") (.write b 99) (let [early (str w)] (.write b "defgh") (.write b 233) (.flush b) (prn :buffered early (str w)))
    (.close b) (prn :closed (outcome (.write b "x")) (outcome (.write b 120))))
  (prn :hook (with-out-str (.write ^java.io.Writer *out* "text") (.write ^java.io.Writer *out* 33))))

;;; Text as bytes, and constant fields
(defn latin ^bytes [^String s] (.getBytes s StandardCharsets/ISO_8859_1))
(defn utf ^bytes [^String s] (.getBytes s StandardCharsets/UTF_8))
(defn text [^bytes b] (String. b StandardCharsets/UTF_8))
(defn texts []
  (prn :bytes (vec (utf "aé\uD83D\uDE00")) (vec (latin "aé")) (vec (.getBytes "aé")) (vec (.getBytes "aé" "UTF-8")) (count (utf "")))
  (prn :text (text (utf "aé\uD83D\uDE00")) (text (byte-array 0)) (text (byte-array [97 -1 98])) (String. (byte-array [72 105]))
       (String. (byte-array [72 -23]) StandardCharsets/ISO_8859_1) (String. (byte-array [72 105]) "UTF-8"))
  (prn :nil (first (outcome (utf nil))))
  (prn :charset (outcome (.getBytes "a" "no-such-charset")))
  (prn :same (let [f (fn [] StandardCharsets/UTF_8)] [(identical? (f) (f)) (identical? (f) StandardCharsets/UTF_8) (str (f))]))
  (prn :unit (let [f (fn [] TimeUnit/SECONDS)] [(identical? (f) (TimeUnit/valueOf "SECONDS")) (str (f)) (.toMillis ^TimeUnit (f) 2)])
       (count (TimeUnit/values))))

;;; Threads that share a stream lose nothing
(defn shared []
  (let [out (ByteArrayOutputStream.) in (PushbackInputStream. (ByteArrayInputStream. (byte-array 40000 (byte 1)))) sum (atom 0)
        run (fn [f] (let [ts (mapv (fn [_] (Thread. ^Runnable f)) (range 4))] (run! #(.start ^Thread %) ts) (run! #(.join ^Thread %) ts)))]
    (run #(dotimes [_ 5000] (.write out 1)))
    (run #(loop [n 0] (let [b (.read in)] (if (neg? b) (swap! sum + n) (recur (+ n b))))))
    (prn :shared (.size out) @sum)))

;;; What the JVM prints
(def expected
  [":push 1 9 [\"java.io.IOException\" \"Push back buffer is full\"] 4 [7 8 2 3 0 0] 0 1 2 2 [5 6 2 3 0 0] -1 -1 44 [\"java.lang.IndexOutOfBoundsException\" \"Range [3, 3 + 9) out of bounds for length 6\"]"
   ":shut [\"java.io.IOException\" \"Stream closed\"] [\"java.io.IOException\" \"Stream closed\"] [\"java.io.IOException\" \"Stream closed\"]"
   ":same 2 [2 3 3 4] -1"
   ":all [0 1 127 128 255 10 -1] [-1]"
   ":pushed [1 200 2 255 3 -1 9 -1]"
   ":full [[\"java.io.IOException\" \"Push back buffer is full\"] [7 1 2 3 -1]]"
   ":deep [[\"java.io.IOException\" \"Push back buffer is full\"] 6 [10 9 7 1 2 3 -1]]"
   ":closed [[\"java.io.IOException\" \"Stream closed\"] [\"java.io.IOException\" \"Stream closed\"]]"
   ":buffered [1 2 3 4 5 -1] [1 2 250 -1]"
   ":part [3 [0 99 1 2 0 0] 5 [3 4 5 6 7 0] -1 0]"
   ":bounds [\"java.lang.IndexOutOfBoundsException\" \"Range [4, 4 + 3) out of bounds for length 6\"] [\"java.lang.IndexOutOfBoundsException\" \"Range [-1, -1 + 1) out of bounds for length 6\"] [\"java.lang.IndexOutOfBoundsException\" \"Range [0, 0 + -1) out of bounds for length 6\"] [\"java.lang.NullPointerException\" \"Cannot read the array length because \\\"b\\\" is null\"]"
   ":buffered [1 6 [2 3 4 5 6 7] 1 [8 3 4 5 6 7]]"
   ":own [4 [1 1 2 3 4]]"
   ":written [65 44 -1 1 2 3 -4 5 2 3 -4] 11"
   ":copied [65 44 -1 1 2 3 -4 5 2 3 -4]"
   ":bounds [\"java.lang.IndexOutOfBoundsException\" \"Range [3, 3 + 3) out of bounds for length 5\"] [\"java.lang.IndexOutOfBoundsException\" \"Range [-1, -1 + 1) out of bounds for length 5\"] 11"
   ":fresh 65"
   ":read 5 6 [7 -1]"
   ":part [1 [0 42 0]]"
   ":log [[3 1 2] 7 [1 2] [[1 2 3] 1 2]]"
   ":text [\\a \\return \\newline \\é \\z] [\\x \\y \\z]"
   ":pushed [97 90 98 10 [\"java.io.IOException\" \"Pushback buffer overflow\"] 10 99 100 -1 -1]"
   ":part [3 [\\. \\- \\a \\b] 4 [\\c \\d \\e \\f] -1]"
   ":closed [[\"java.io.IOException\" \"Stream closed\"] [\"java.io.IOException\" \"Stream closed\"]]"
   ":marked [98 99 98]"
   ":crlf [\"a\" 98 \"\" \"c\" nil]"
   ":lines [97 1 10 2 1 98 2]"
   ":forms [(a b) 32 12 x :eof]"
   ":buffered \"\" \"abcdefghé\""
   ":closed [\"java.io.IOException\" \"Stream closed\"] [\"java.io.IOException\" \"Stream closed\"]"
   ":hook \"text!\""
   ":bytes [97 -61 -87 -16 -97 -104 -128] [97 -23] [97 -61 -87] [97 -61 -87] 0"
   ":text \"aé😀\" \"\" \"a�b\" \"Hi\" \"Hé\" \"Hi\""
   ":nil \"java.lang.NullPointerException\""
   ":charset [\"java.io.UnsupportedEncodingException\" \"no-such-charset\"]"
   ":same [true true \"UTF-8\"]"
   ":unit [true \"SECONDS\" 2000] 7"
   ":shared 20000 40000"])

(defn push-back []
  (let [tried (fn [f] (try (f) (catch Throwable e [(.getName (class e)) (.getMessage e)])))
        src (ByteArrayInputStream. (byte-array [1 2 3 4 5 6])) in (PushbackInputStream. src 2) arr (byte-array 6)]
    (prn :push (.read in) (do (.unread in 9) (.read in)) (do (.unread in 8) (.unread in 7) (tried #(.unread in 6))) (.read in arr 0 4) (vec arr) (.read in arr 1 0) (.read in arr 0 1) (.available in)
         (.read in arr 0 6) (vec arr) (.read in arr 0 6) (.read in) (do (.unread in 300) (.read in))
         (tried #(.read in arr 3 9)))
    (.close in)
    (prn :shut (tried #(.read in)) (tried #(.unread in 1)) (tried #(.read in arr 0 1))))
  (let [arr (byte-array [1 2 3 4]) in (PushbackInputStream. (ByteArrayInputStream. arr 1 2))]
    (prn :same (.read in arr 0 4) (vec arr) (.read in arr 0 1))))

(let [lines (vec (.split (with-out-str (push-back) (byte-reads) (byte-arrays) (byte-writes) (own-streams) (readers) (writers) (texts) (shared)) "\n"))]
  (doseq [[want got] (map vector expected lines)]
    (when (not= want got) (throw (ex-info "Different" {:want want :got got}))))
  (when (not= (count expected) (count lines)) (throw (ex-info "Lines missing" {:lines lines})))
  ;; arrays of bytes next to the sizes where their storage changes
(doseq [n [0 1 7 8 9 15 16 31 32 33 55 56 62 63 64 65 200]]
  (let [s (apply str (take n (cycle "abcdefghij"))) b (.getBytes ^String s "UTF-8") o (java.io.ByteArrayOutputStream.)]
    (assert (= n (alength b) (count (seq b)))) (assert (= s (String. b "UTF-8")))
    (dotimes [_ 3] (.write o b) (.write o 300) (.write o b 0 (quot n 2)))
    (assert (= (apply str (repeat 3 (str s "," (subs s 0 (quot n 2))))) (.toString o "UTF-8")))))
(println "Streams OK"))
