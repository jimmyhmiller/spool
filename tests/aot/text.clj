;; Exercise compact builders, UTF-16 access and transitions between
;; them. Snapshots must remain immutable when the backing store changes.
(doseq [b [(StringBuilder. 0) (StringBuffer. 0)]]
  (assert (= 0 (.length b) (.capacity b)))
  (.append b "abc")
  (let [s (.toString b)]
    (assert (= "abc" s))
    (.setCharAt b 1 \Z)
    (.append b \!)
    (assert (= "aZc!" (.toString b)))
    (.trimToSize b)
    (assert (= 4 (.length b) (.capacity b)))
    (.ensureCapacity b 40)
    (assert (= 40 (.capacity b)))
    (.setLength b 2)
    (.setLength b 5)
    (assert (= "aZ\u0000\u0000\u0000" (.toString b)))
    (.setCharAt b 3 \π)
    (assert (= "aZ\u0000π\u0000" (.toString b)))
    (.setLength b 4)
    (.append b "🍃!")
    (assert (= 7 (.length b)))
    (assert (= 40 (.capacity b)))
    (assert (= [97 90 0 960 55356 57155 33] (mapv #(int (.charAt b %)) (range 7))))
    (.reverse b)
    (assert (= "!🍃π\u0000Za" (.toString b)))
    (.setLength b 3)
    (.setLength b 6)
    (assert (= "!🍃\u0000\u0000\u0000" (.toString b)))
    (assert (= "abc" s))))

(doseq [size [0 1 2 3 4 7 8 9 15 16 17 31 32 33 63 64 65 1023 1024 1025]]
  (let [prefix (apply str (repeat size "a"))
        b (StringBuilder. size)]
    (.append b prefix)
    (.insert b 0 "β😀")
    (assert (= (+ size 3) (.length b)))
    (assert (= (str "β😀" prefix) (.toString b)))
    (.replace b 0 3 "123")
    (.delete b 1 3)
    (.trimToSize b)
    (assert (= (inc size) (.length b) (.capacity b)))
    (assert (= (str "1" prefix) (.toString b)))))

(defn append-all [b xs]
  (reduce (fn [^StringBuilder b x] (.append b x)) b xs))
(let [xs (mapv str (range 90))
      parts (subvec (into (subvec xs 15 65) (subvec xs 7 83)) 5 97)
      b (StringBuilder.)]
  (assert (= (apply str (concat (subvec xs 20 65) (subvec xs 7 54)))
             (.toString (append-all b parts)))))
(let [b (StringBuilder. "θ")
      words (subvec (vec (repeat 70 "x\u0000")) 5 69)
      _ (append-all b words)
      before (.toString b)]
  (System/gc)
  (assert (= (str "θ" (apply str words)) before))
  (.append b b)
  (assert (= (str before before) (.toString b))))
(let [w (java.io.StringWriter.)
      b (.getBuffer w)]
  (.write w "old")
  (let [old (.toString w)]
    (.append b "😀")
    (.write w "!")
    (assert (= "old" old))
    (assert (= "old😀!" (.toString w)))
    (assert (identical? b (.getBuffer w)))))
;;; str/escape asks a map once for each ASCII character and copies the rest
(require (quote [clojure.string :as str]))
(assert (= ["plain" "" "a&amp;b&lt;c&gt;&amp;" "\"\"q\"\"" "tail x" "1[2]:k" "111" "zyx"]
           [(str/escape "plain" {\x "y"}) (str/escape "" {\a "b"}) (str/escape "a&b<c>&" {\& "&amp;" \< "&lt;" \> "&gt;"})
            (str/escape "\"q\"" {\" "\"\""}) (str/escape "tail x" {\x false \t nil}) (str/escape "abc" {\a 1 \b [2] \c :k})
            (str/escape "aaa" (sorted-map \a "1")) (str/escape "xyz" {\x \z \z \x})]))
(assert (= ["\u00fc\u00e9E\u65e5" "-\u00fc-" "ab"] [(str/escape "a\u00e9e\u65e5" {\a \u00fc \e \E}) (str/escape "X\u00fcX" (fn [c] (when (= c \X) "-"))) (str/escape "ab" {})]))
(assert (= 3 (let [n (atom 0)] (str/escape "aaa" (fn [c] (swap! n inc) nil)) @n)))
(assert (= :cast (try (str/escape "ab" (sorted-map 1 2)) (catch ClassCastException e :cast))))
;; A builder that only one expression sees.
(defn built [a b c] (let [w (StringBuilder.)] (.append w "<") (.append w a) (.append w (or b "")) (.append w c) (.append w \>) (.toString w)))
(assert (= ["<xyz>" "<nullz>" "<12.5:k>" "<[1 2]b/d>" "<\u00e9\ud83d\ude00!>"]
           [(built "x" "y" "z") (built nil nil "z") (built 1 2.5 :k) (built [1 2] "" 'b/d) (built "\u00e9" "\ud83d\ude00" "!")]
           [(built "x" "y" "z") (built nil nil "z") (built 1 2.5 :k) (built [1 2] 'b "/d") (built "\u00e9" "\ud83d\ude00" \!)]))
(let [x (java.util.ArrayList. [1])]
  (assert (= "[1][1, 2]" (let [w (StringBuilder.)] (.append w x) (.append w (do (.add x 2) x)) (.toString w)))))
(assert (= "ab" (let [w (StringBuilder.)] (.append w (let [w "a"] w)) (.append w "b") (.toString w))))
(assert (= "a1" (let [w (StringBuilder.)] (.append w "a") (.append w (.length w)) (.toString w))))
(assert (= ["no" 1] (let [n (atom 0)] [(try (let [w (StringBuilder.)] (.append w (reify Object (toString [_] (throw (ex-info "no" {}))))) (.append w (swap! n inc)) (.toString w))
                                          (catch Exception e (swap! n inc) (ex-message e))) @n])))
;; The capacity of a builder that grows.
(assert (= [16 16 34 70 70 142 286 5] (let [w (StringBuilder.) at #(do (.append w (apply str (repeat % "x"))) (.capacity w))]
                                        [(.capacity w) (at 16) (at 1) (at 18) (at 1) (at 60) (at 104) (do (.setLength w 5) (.trimToSize w) (.capacity w))])))
(assert (= (apply str (concat (repeat 40 "ab") ["\u00e9"] (repeat 40 "cd")))
           (let [w (StringBuilder.)] (dotimes [_ 40] (.append w "ab")) (.append w "\u00e9") (dotimes [_ 40] (.append w "cd")) (str w))))
(assert (= ["a&amp;b&lt;c" "x" "xx" "" "-0123456789-0123456789-0123456789-0123456789-0123456789-0123456789+"]
           [(-> "a&b<c" (.replace "&" "&amp;") (.replace "<" "&lt;")) (.replace "x" "y" "z") (.replace "yy" "y" "x") (.replace "" "y" "z")
            (.replace "-0123456789-0123456789-0123456789-0123456789-0123456789-0123456789." "." "+")]))
(assert (= [0 7 8 -1 -1 65] (mapv #(.indexOf ^String % "#") ["#" "1234567#" "12345678#" "" "1234567" (str (apply str (repeat 65 "a")) "#")])))
;; A chain of constant replacements.
(defn escaped [^String s] (.. s (replace "&" "&amp;") (replace "<" "&lt;") (replace "ab" "a") (replace "a" "")))
(defn guessed [s] (.. s (replace "&" "&amp;") (replace "<" "&lt;")))
(let [s "plain text"]
  (assert (= [true "&mp;&lt;" "" "é&lt;" "&lt;b&mp;" ] [(= "plin text" (escaped s)) (escaped "&<") (escaped "ab") (escaped "é<") (escaped "<b&")]))
  (assert (= [true "&amp;&lt;" "x&amp;" :npe] [(identical? s (guessed s)) (guessed "&<") (guessed "x&") (try (guessed nil) (catch NullPointerException _ :npe))])))
(println "Text OK")
