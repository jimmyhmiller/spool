(ns spool.json.diagnosis
  "Why a JSON text cannot be read, in the words of Jackson. The parsers of
  Spool only say that a text is wrong. This reads one again that they refused,
  and is written to be exact, not to be fast. It gives the place of what is
  wrong with a number, where Jackson can give one near its start.")

(def ^:private value-kinds "(JSON String, Number, Array, Object or token 'null', 'true' or 'false')")

(defn- refuse [text at kind message]
  (let [before (subs text 0 (min at (count text)))
        ;; A line ends with \n, \r or both.
        starts (loop [i 0, line 1, start 0]
                 (if (< i (count before))
                   (let [c (.charAt ^String before i)]
                     (if (or (= c \newline) (and (= c \return) (not (and (< (inc i) (count text)) (= \newline (.charAt ^String text (inc i)))))))
                       (recur (inc i) (inc line) (inc i))
                       (recur (inc i) line start)))
                   [line start]))]
    (throw (ex-info message {::kind kind, :line (first starts), :column (inc (- at (second starts)))}))))

(defn- shown [c]
  (let [n (int c)]
    (cond (Character/isISOControl (char n)) (str "(CTRL-CHAR, code " n ")")
          (> n 255) (str "'" (char n) "' (code " n " / 0x" (Integer/toHexString n) ")")
          :else (str "'" (char n) "' (code " n ")"))))

(defn- unexpected [text at message]
  (refuse text at :parse (str "Unexpected character (" (shown (.charAt ^String text at)) ")" message)))

(defn- blank-end "The index of the next character that is no white space." [^String text at]
  (loop [i at]
    (if (< i (count text))
      (let [c (.charAt text i)]
        (cond (or (= c \space) (= c \newline) (= c \return) (= c \tab)) (recur (inc i))
              (< (int c) 32) (refuse text i :parse (str "Illegal character (" (shown c) "): only regular white space (\\r, \\n, \\t) is allowed between tokens"))
              :else i))
      i)))

(defn- comment? [^String text at] (= \/ (.charAt text at)))
(defn- not-comment [text at]
  (unexpected text at ": maybe a (non-standard) comment? (not recognized as one since Feature 'ALLOW_COMMENTS' not enabled for parser)"))

(defn- string-end [^String text at strict what]
  (loop [i (inc at)]
    (if (>= i (count text))
      (refuse text i :eof (str "Unexpected end-of-input" what))
      (let [c (.charAt text i)]
        (cond (= c \") (inc i)
              (= c \\)
              (let [i (inc i)]
                (when (>= i (count text)) (refuse text i :eof "Unexpected end-of-input in character escape sequence"))
                (let [e (.charAt text i)]
                  (cond (= e \u)
                        (recur (long (loop [k 1]
                                       (let [at (+ i k)]
                                         (cond (> k 4) at
                                               (>= at (count text)) (refuse text at :eof "Unexpected end-of-input in character escape sequence")
                                               (neg? (.indexOf "0123456789abcdefABCDEF" (int (.charAt text at))))
                                               (unexpected text at ": expected a hex-digit for character escape sequence")
                                               :else (recur (inc k)))))))
                        (neg? (.indexOf "\"\\/bfnrt" (int e))) (refuse text i :parse (str "Unrecognized character escape " (shown e)))
                        :else (recur (inc i)))))
              (and strict (< (int c) 32))
              (refuse text i :parse (str "Illegal unquoted character (" (shown c) "): has to be escaped using backslash to be included in "
                                         (if (= what " in field name") "name" "string value")))
              :else (recur (inc i)))))))

(defn- word-end [^String text at]
  (loop [i at] (if (and (< i (count text)) (Character/isJavaIdentifierPart (.charAt text i))) (recur (inc i)) i)))
(defn- unknown-word [^String text at]
  (let [end (long (word-end text at)) most 256 word (subs text at (min end (+ at most)))]
    (refuse text (min end (+ at most)) :parse
            (str "Unrecognized token '" word (when (> (- end at) most) "...") "': was expecting " value-kinds))))

(defn- digits-end [^String text at]
  (loop [i at] (if (and (< i (count text)) (<= 48 (int (.charAt text i)) 57)) (recur (inc i)) i)))
(defn- number-end [^String text at root]
  (let [size (count text) minus (= \- (.charAt text at)) from (if minus (inc at) at)
        numeric (fn [i message] (refuse text i :parse (str "Unexpected character (" (shown (.charAt text i)) ") in numeric value: " message)))
        whole (long (digits-end text from))]
    (cond (= from size) (refuse text size :eof "Unexpected end-of-inputNo digit following sign")
          (and (= whole from) (= \. (.charAt text from))) (unexpected text from (str ": expected a valid value " value-kinds))
          (= whole from) (numeric from "expected digit (0-9) to follow minus sign, for valid numeric value")
          (and (= \0 (.charAt text from)) (> whole (inc from))) (refuse text (inc from) :parse "Invalid numeric value: Leading zeroes not allowed"))
    (let [part (fn [at message ended]
                 (let [end (long (digits-end text at))]
                   (cond (> end at) end
                         (= at size) (ended)
                         :else (numeric at message))))
          dot (long (if (and (< whole size) (= \. (.charAt text whole))) (part (inc whole) "Decimal point not followed by a digit"
                                                                                       #(numeric whole "Decimal point not followed by a digit")) whole))
          end (long (if (and (< dot size) (#{\e \E} (.charAt text dot)))
                      (part (if (and (< (inc dot) size) (#{\+ \-} (.charAt text (inc dot)))) (+ dot 2) (inc dot)) "Exponent indicator not followed by a digit"
                            #(refuse text size :eof "Unexpected end-of-inputexpected a digit for number exponent"))
                      dot))]
      (when (and root (< end size) (not (#{\space \tab \newline \return} (.charAt text end))))
        (unexpected text end ": Expected space separating root-level values"))
      end)))

(declare value-end)
(defn- closed-by [text at start what]
  (refuse text at :eof (str "Unexpected end-of-input: expected close marker for " what " (start marker at " start ")")))
(defn- entries-end [^String text at strict depth where]
  (let [object (= \{ (.charAt text at)) what (if object "Object" "Array") close (if object \} \])
        size (count text)
        other (fn [i] (refuse text i :parse (str "Unexpected close marker '" (.charAt text i) "': expected '" close "' (for " what " starting at " (where text at true) ")")))]
    (loop [i (long (blank-end text (inc at))), first true]
      (if (>= i size) (closed-by text i (where text at true) what)
        (let [c (.charAt text i)]
          (cond
            (= c close) (inc i)
            (or (= c \}) (= c \])) (other i)
            (and (not first) (not= c \,)) (if (comment? text i) (not-comment text i) (unexpected text i (str ": was expecting comma to separate " what " entries")))
            :else
            (let [i (long (if first i (blank-end text (inc i))))
                  within (fn [i kind] (refuse text i kind (str "Unexpected end-of-input within/between " what " entries")))]
              (when (>= i size) (within i (if first :eof :parse)))
              (when (and (not object) (not first) (= \} (.charAt text i))) (unexpected text i ": expected a value"))
              (let [i (long (if-not object i
                              (do
                                (when (comment? text i) (not-comment text i))
                                (when (not= \" (.charAt text i)) (unexpected text i ": was expecting double-quote to start field name"))
                                (let [i (long (blank-end text (string-end text i strict " in field name")))]
                                  (when (>= i size) (within i :eof))
                                  (when (comment? text i) (not-comment text i))
                                  (when (not= \: (.charAt text i)) (unexpected text i ": was expecting a colon to separate field name and value"))
                                  (let [i (long (blank-end text (inc i)))]
                                    (when (>= i size) (within i :eof))
                                    (when (= \} (.charAt text i)) (unexpected text i ": expected a value"))
                                    i)))))]
                (recur (long (blank-end text (value-end text i strict (inc depth) where))) false)))))))))

(defn- value-end [^String text at strict depth where]
  (let [c (.charAt text at)]
    (cond (= c \") (string-end text at strict ": was expecting closing quote for a string value")
          (or (= c \{) (= c \[)) (entries-end text at strict depth where)
          (or (= c \-) (<= 48 (int c) 57)) (number-end text at (= 0 depth))
          (comment? text at) (not-comment text at)
          (and (= 0 depth) (or (= c \]) (= c \})))
          (refuse text at :parse (str "Unexpected close marker '" c "': expected '" (if (= c \]) \} \]) "' (for root starting at " (where text at false) ")"))
          (Character/isJavaIdentifierStart c)
          (let [end (word-end text at) word (subs text at end)
                known (some #(when (.startsWith text ^String % (int at)) (+ at (count %))) ["true" "false" "null"])]
            (cond (and known (or (= known (count text)) (< (int (.charAt text known)) 48) (not (Character/isJavaIdentifierPart (.charAt text known))))) known
                  (#{"NaN" "Infinity"} word) (refuse text end :parse (str "Non-standard token '" word "': enable `JsonReadFeature.ALLOW_NON_NUMERIC_NUMBERS` to allow"))
                  :else (unknown-word text at)))
          (and (= c \+) (= (inc at) (count text))) (refuse text (inc at) :eof "Unexpected end-of-input in a Number value")
          (= c \+) (refuse text at :parse (str "Unexpected character ('+' (code 43)) in numeric value: JSON spec does not allow numbers to have plus signs: enable `JsonReadFeature.ALLOW_LEADING_PLUS_SIGN_FOR_NUMBERS` to allow"))
          :else (unexpected text at (str ": expected a valid value " value-kinds)))))

(defn source
  "A place in a text as JsonLocation shows it."
  [line column]
  (str "[Source: REDACTED (`StreamReadFeature.INCLUDE_SOURCE_IN_LOCATION` disabled); line: " line (when column (str ", column: " column)) "]"))

(defn- place [^String text at column]
  (let [d (try (refuse text at nil "") (catch clojure.lang.ExceptionInfo e (ex-data e)))]
    (source (:line d) (when column (:column d)))))

(defn diagnosis
  "What is wrong with the first JSON value of text: a map of :kind, which is
  :parse, :eof or :empty, and :message, :line and :column. Nil if nothing is.
  Control characters within strings are wrong if strict."
  [^String text strict]
  (try
    (let [at (long (blank-end text 0))]
      (if (= at (count text)) (refuse text at :empty "No content to map due to end-of-input")
        (do (value-end text at strict 0 place) nil)))
    (catch clojure.lang.ExceptionInfo e
      (if-let [kind (::kind (ex-data e))]
        (assoc (select-keys (ex-data e) [:line :column]) :kind kind :message (ex-message e))
        (throw e)))))
