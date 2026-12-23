(ns spool.terminal
  "The terminal of the process: size, raw input a key at a time, and the few
  movements that a line editor needs, through the C library."
  (:require [clojure.string :as str]
            [spool.ffi :as ffi]))

(ffi/defcfn ^:private c-isatty "isatty" [:int] :int)
(ffi/defcfn ^:private c-tcgetattr "tcgetattr" [:int :pointer] :int)
(ffi/defcfn ^:private c-tcsetattr "tcsetattr" [:int :int :pointer] :int)
(ffi/defcfn ^:private c-tcdrain "tcdrain" [:int] :int :blocking)
(ffi/defcfn ^:private c-cfmakeraw "cfmakeraw" [:pointer] :void)
(ffi/defcfn ^:private c-ioctl "ioctl" [:int :ulong :varargs :pointer] :int)
(ffi/defcfn ^:private c-poll "poll" [:pointer :uint :int] :int :blocking)
(ffi/defcfn ^:private c-read "read" [:int :pointer :size_t] :ssize_t :blocking)
(ffi/defcfn ^:private c-raise "raise" [:int] :int)

(def ^:private linux? (= "Linux" (System/getProperty "os.name")))
(def ^:private termios-size (if linux? 60 72))
(def ^:private oflag-offset (if linux? 4 8))
(def ^:private lflag-offset (if linux? 12 24))
(def ^:private ECHO 8)
(def ^:private OPOST 1)
(def ^:private ONLCR (if linux? 4 2))
(def ^:private TCSANOW 0)
(def ^:private TCSADRAIN 1)
(def ^:private TIOCGWINSZ (if linux? 0x5413 0x40087468))
(def ^:private POLLIN 1)
(def ^:private SIGTSTP (if linux? 20 18))

(defn interactive?
  "Whether both input and output are a terminal that understands more than text."
  []
  (and (= 1 (c-isatty 0)) (= 1 (c-isatty 1))
       (not (contains? #{nil "" "dumb"} (System/getenv "TERM")))))

(defn size
  "[rows columns] of the terminal, [24 80] if it doesn't say."
  []
  (ffi/with-alloc [w 8]
    (if (zero? (c-ioctl 1 TIOCGWINSZ w))
      (let [rows (ffi/read w :uint16 0) cols (ffi/read w :uint16 2)]
        [(if (pos? rows) rows 24) (if (pos? cols) cols 80)])
      [24 80])))

;; The settings to return to, in memory that lives as long as the process.
(defonce ^:private saved (atom nil))

(defn- restore! []
  (when-let [p @saved] (c-tcsetattr 0 TCSADRAIN p)))

;; -- input ----------------------------------------------------------------------

(def ^:private pending (atom []))

(defn- ready? [ms]
  (ffi/with-alloc [p 8]
    (ffi/write p :int 0 0) (ffi/write p :short POLLIN 4) (ffi/write p :short 0 6)
    (pos? (c-poll p 1 (int ms)))))

(defn- fill! [key-of]
  (ffi/with-alloc [buf 4096]
    (let [n (c-read 0 buf 4096)]
      (when (pos? n) (swap! pending into (map key-of) (ffi/read-array buf n)))
      (pos? n))))

(defn- sequence-length [b]
  (let [b (bit-and b 255)]
    (cond (< b 0x80) 1 (< b 0xe0) 2 (< b 0xf0) 3 :else 4)))

(defn- take-text!
  "The next character as a string of one or two chars, or nil if its bytes are not all here."
  []
  (when-let [b (first @pending)]
    (let [n (sequence-length b)]
      (when (<= n (count @pending))
        (let [bytes (byte-array (take n @pending))]
          (swap! pending #(vec (drop n %)))
          (String. bytes "UTF-8"))))))

(def ^:private halves (atom nil))

(defn read-char
  "The next char that is typed. nil at the end of the input, :resize when the
  size of the window has changed. With false, false if nothing is waiting."
  [block?]
  (if-let [c @halves]
    (do (reset! halves nil) c)
    (loop [shown (when block? (size))]
      (if-let [s (take-text!)]
        (do (when (< 1 (count s)) (reset! halves (nth s 1))) (nth s 0))
        (cond
          (ready? (if block? 250 0)) (if (fill! identity) (recur shown) nil)
          (not block?) false
          (not= shown (size)) :resize
          :else (recur shown))))))

(defn raw!
  "Deliver keys as they are typed, without echo. Output still turns a newline
  into a new line. The old settings come back when the process ends, too."
  []
  (when-not @saved
    (let [p (ffi/alloc termios-size)]
      (c-tcgetattr 0 p)
      (reset! saved p)
      (.addShutdownHook (Runtime/getRuntime) (Thread. restore!))))
  (ffi/with-alloc [p termios-size]
    (c-tcgetattr 0 p)
    (c-cfmakeraw p)
    (ffi/write p :uint64 (bit-or (ffi/read p :uint64 oflag-offset) OPOST ONLCR) oflag-offset)
    ;; In the old mode the key Enter arrives as a newline, which is another key in
    ;; the new one. Take those that wait: before the change, as it could drop them,
    ;; and after it, for one that came just between.
    (let [waiting! #(while (and (ready? 0) (fill! (fn [b] (if (= 10 b) 13 b)))))]
      (c-tcdrain 1)
      (waiting!)
      (c-tcsetattr 0 TCSANOW p)
      (waiting!)))
  nil)

(defn cooked! "Return to the settings from before `raw!`." [] (restore!) nil)

(defn without-echo
  "The value of (f), while the terminal does not show what is typed. The new line that
  ends the input isn't shown either, so one is written."
  [f]
  (ffi/with-alloc [old termios-size]
    (if-not (zero? (c-tcgetattr 0 old)) (f)
      (ffi/with-alloc [p termios-size]
        (c-tcgetattr 0 p)
        (ffi/write p (if linux? :uint32 :uint64) (bit-and-not (ffi/read p (if linux? :uint32 :uint64) lflag-offset) ECHO) lflag-offset)
        (c-tcsetattr 0 TCSADRAIN p)
        (try (f)
             (finally (c-tcsetattr 0 TCSADRAIN old)
                      (.append ^java.lang.Appendable *out* "\n") (.flush *out*)))))))

(defn pause! "Stop the process as ^Z does, until the shell continues it." [] (c-raise SIGTSTP) nil)

;; -- output ---------------------------------------------------------------------

(defn write! [s] (.append ^java.lang.Appendable *out* (str s)) nil)
(defn flush! [] (.flush *out*) nil)
(defn cr! [] (write! "\r"))
(defn lf! [] (write! "\n"))
(defn bell! [] (write! "\u0007"))

(defn move! [direction n]
  (when (pos? n)
    (write! (str "\u001b[" n (case direction :up "A" :down "B" :right "C" :left "D")))))

(defn clear! [what]
  (write! (case what :screen "\u001b[2J\u001b[H" :eos "\u001b[J" :eol "\u001b[K")))

(def ^:private styles
  {:bold "1" :dim "2" :underline "4" :red "31" :green "32" :yellow "33" :blue "34" :magenta "35" :cyan "36"
   :gray "90" :match "1;4" :error "1;31"})

(def colors?
  "Whether output should have colors: a terminal, and NO_COLOR is not set."
  (delay (and (= 1 (c-isatty 1)) (nil? (System/getenv "NO_COLOR")) (not= "dumb" (System/getenv "TERM")))))

(defn styled
  "S with an escape sequence for STYLE around it, or S itself without colors."
  [style s]
  (if-let [code (and @colors? (styles style))] (str "\u001b[" code "m" s "\u001b[0m") s))

(defn char-width
  "How many columns a char takes: 0 for one that combines, 2 for a wide one.
  The first half of a surrogate pair counts for the whole."
  [c]
  (let [n (int c)]
    (cond
      (< n 0x300) 1
      (or (<= 0x300 n 0x36f) (<= 0x200b n 0x200f) (<= 0xfe00 n 0xfe0f) (<= 0xdc00 n 0xdfff)) 0
      (or (<= 0xd800 n 0xdbff) (<= 0x1100 n 0x115f) (<= 0x2e80 n 0xa4cf) (<= 0xac00 n 0xd7a3)
          (<= 0xf900 n 0xfaff) (<= 0xfe30 n 0xfe6f) (<= 0xff00 n 0xff60)) 2
      :else 1)))

(defn strip
  "S without escape sequences."
  [s]
  (str/replace s #"\u001b\[[0-9;]*[A-Za-z]" ""))
