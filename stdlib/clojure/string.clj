;;   Portions of this file are from Clojure's src/clj/clojure/string.clj,
;;   Copyright (c) Rich Hickey. All rights reserved.
;;   The use and distribution terms for that software are covered by the
;;   Eclipse Public License 1.0 (licenses/EPL-1.0.txt).

; Spool Standard Library: clojure.string
; String manipulation functions using Spool core string interop.

(ns clojure.string
  (:refer-clojure :exclude [replace reverse]))

;; As in the reference, nil is a NullPointerException, but for blank?. The case
;; fns and the searches take any Object s through its toString ((upper-case :kw)
;; is ":KW", (capitalize 1) is "1"), and the others only a CharSequence.
;; A string is already its own toString, and it is what essentially every caller
;; passes, so nothing looks up the method for it.
(defn- not-a [x type]
  (throw (if (nil? x)
           (NullPointerException. (str "nil is not a " type))
           (ClassCastException. (str "class " (.getName (class x)) " cannot be cast to class " type)))))

(defn- to-str [s]
  (cond
    (string? s) s
    (nil? s) (not-a s "java.lang.Object")
    :else (.toString s)))

(defn- chars [s]
  (cond
    (string? s) s
    (instance? CharSequence s) (.toString s)
    :else (not-a s "java.lang.CharSequence")))

(defn- string [s]
  (if (string? s) s (not-a s "java.lang.String")))

(defn ^{:added "1.2"} blank?
  [s]
  (if s (= "" (str-trim (chars s))) true))

(defn ^{:added "1.2"} capitalize
  [s]
  (let [s (to-str s)]
    (if (< 1 (count s))
      (str (str-upper (subs s 0 1))
           (str-lower (subs s 1)))
      (str-upper s))))

(defn ^{:added "1.2"} lower-case
  [s]
  (str-lower (to-str s)))

(defn ^{:added "1.2"} upper-case
  [s]
  (str-upper (to-str s)))

(defn ^{:added "1.8"} includes?
  [s substr]
  (let [s (to-str s)]
    (not (nil? (str-find (chars substr) s)))))

(defn ^{:added "1.2"} join
  ([coll] (str-join coll))
  ([separator coll] (str-join coll separator)))

;; The reference dispatches on the match's type: a char, a CharSequence or a
;; Pattern, anything else "Invalid match arg". A char goes with a char and a
;; CharSequence with a CharSequence. What replaces a match of a Pattern is a
;; string or a function, and only looked at when something matches.
(defn ^{:added "1.2"} replace
  [s match replacement]
  (let [s (to-str s)]
    (cond
      (string? match) (str-replace-all match (chars replacement) s)
      (char? match) (if (char? replacement)
                      (str-replace-all match (str replacement) s)
                      (not-a replacement "java.lang.Character"))
      (instance? java.util.regex.Pattern match) (str-replace-all match replacement s)
      (instance? CharSequence match) (str-replace-all (.toString match) (chars replacement) s)
      :else (throw (IllegalArgumentException. (str "Invalid match arg: " match))))))

(defn ^{:added "1.2"} replace-first
  [s match replacement]
  (let [s (to-str s)]
    (cond
      (string? match) (str-replace match (to-str replacement) s)
      (char? match) (str-replace match (str replacement) s)
      (instance? java.util.regex.Pattern match) (str-replace match replacement s)
      (instance? CharSequence match) (str-replace (.toString match) (to-str replacement) s)
      :else (throw (IllegalArgumentException. (str "Invalid match arg: " match))))))

(defn ^{:added "1.2"} reverse
  [s]
  (str-reverse-b (chars s)))

;; Java Pattern.split semantics: limit > 0 caps the parts (trailing empties
;; kept); limit < 0 splits fully and keeps trailing empties; limit 0 (the
;; default) splits fully then drops trailing empty strings — but a no-match
;; result ([input], the only 1-element case) is returned as-is. The limit is
;; an int parameter, so every limit goes through RT.intCast first: 0.5 is 0,
;; and a long past the int range is "integer overflow" whatever its sign.
(defn ^{:added "1.2"} split
  ([s re] (split s re 0))
  ([s re limit]
   (let [s (chars s)
         limit (int limit)
         _ (when-not (instance? java.util.regex.Pattern re) (not-a re "java.util.regex.Pattern"))
         parts (vec (str-split re s (if (pos? limit) limit nil)))]
     (if (and (zero? limit) (> (count parts) 1))
       (loop [v parts] (if (and (seq v) (= "" (peek v))) (recur (pop v)) v))
       parts))))

(defn ^{:added "1.2"} split-lines
  "Split s on \\n or \\r\\n, returning a vector of lines."
  [s]
  ;; through split, not the raw native, for the limit-0 semantics: trailing
  ;; empty strings drop, like the reference (split-lines "a\nb\n") => ["a" "b"].
  (split s #"\r?\n"))

(defn ^{:added "1.8"} starts-with?
  [s substr]
  (let [s (to-str s) substr (string substr)
        slen (count s) slen2 (count substr)]
    (and (>= slen slen2)
         (= (subs s 0 slen2) substr))))

(defn ^{:added "1.8"} ends-with?
  [s substr]
  (let [s (to-str s) substr (string substr)
        slen (count s) slen2 (count substr)]
    (and (>= slen slen2)
         (= (subs s (- slen slen2)) substr))))

(defn ^String ^{:added "1.2"} trim
  [s]
  (str-trim (chars s)))

(defn ^{:added "1.2"} triml
  [s]
  (str-triml (chars s)))

(defn ^{:added "1.2"} trimr
  [s]
  (str-trimr (chars s)))

(defn ^{:added "1.2"} escape
  [s cmap]
  (__str-escape-by (chars s) cmap))

(defn ^{:added "1.8"} index-of
  "0-based index of the first occurrence of value in s, or nil."
  ([s value]
   (let [s (to-str s)]
     (str-find (if (char? value) value (string value)) s)))
  ;; JVM String.indexOf clamps: negative from -> 0, from past the end -> nil.
  ;; str-find's third argument is the start index, so the tail is scanned in
  ;; place rather than copied out first.
  ([s value from]
   (let [s (to-str s)
         from (min (max 0 (unchecked-int from)) (count s))]
     (str-find (if (char? value) value (string value)) s from))))

(defn ^{:added "1.8"} last-index-of
  "Return last index of value (string or char) in s, optionally
  searching backward from from-index. Return nil if value not found."
  ;; String.lastIndexOf: a backward scan (str-last-find). The
  ;; from arity answers the largest k <= from where the match STARTS (the match
  ;; may extend past from); a negative from is nil, one past the end clamps.
  ([s value]
   (let [s (to-str s)]
     (str-last-find (if (char? value) value (string value)) s (count s))))
  ([s value from]
   (let [s (to-str s)]
     (str-last-find (if (char? value) value (string value)) s (unchecked-int from)))))

(defn ^{:added "1.5"} re-quote-replacement
  "Escape special characters (backslash and dollar) in a regex replacement
  string so it is used literally rather than interpreted."
  [replacement]
  ;; str first: the JVM takes any CharSequence-able value — a regex passed as
  ;; the replacement quotes its pattern source (yamlscript's re templates).
  (let [replacement (to-str replacement)]
    (apply str
      (map (fn [ch]
             (let [c (str ch)]
               (if (or (= c "\\") (= c "$")) (str "\\" c) c)))
           (seq replacement)))))

;; Ported from clojure.string/trim-newline (CharSequence interop replaced with
;; portable count/subs). Removes all trailing \n or \r characters.
(defn ^{:added "1.2"} trim-newline
  "Removes all trailing newline \\n or return \\r characters from
  string.  Similar to Perl's chomp."
  [s]
  (let [s (chars s)]
    (loop [index (count s)]
      (if (zero? index)
        ""
        (let [c (subs s (dec index) index)]
          (if (or (= c "\n") (= c "\r"))
            (recur (dec index))
            (subs s 0 index)))))))
