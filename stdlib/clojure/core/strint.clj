(ns clojure.core.strint
  "String interpolation: `<<` concatenates a string literal with the expressions
  written inside it.

  The `~{}` / `~()` grammar and the `<<` name are `clojure.core.strint` from
  core.incubator, so code written against it runs unchanged.

      (let [v 30.5]
        (<< \"This trial required ~{v}ml of solution.\"))
      ;=> \"This trial required 30.5ml of solution.\"

      (let [m {:a [1 2 3]}]
        (<< \"The total for your order is ~(->> m :a (apply +)).\"))
      ;=> \"The total for your order is 6.\""
  (:require [clojure.string :as str])
  (:import (java.io PushbackReader StringReader)))

(defn- parts
  "The literal texts of S and the forms between them, in order."
  [s]
  (loop [out [] s s from 0]
    (let [i (str/index-of s "~" from) c (when (and i (< (inc i) (count s))) (.charAt ^String s (inc i)))]
      (cond
        (nil? i) (cond-> out (seq s) (conj s))
        (contains? #{\{ \(} c)
        (let [rdr (PushbackReader. (StringReader. (subs s (if (= c \{) (+ i 2) (inc i)))))
              form (read rdr)
              after (slurp rdr)
              after (if (= c \() after
                        (let [after (str/triml after)]
                          (when-not (str/starts-with? after "}")
                            (throw (IllegalArgumentException. (str "~{ takes one form and its }, in " (pr-str s)))))
                          (subs after 1)))]
          (recur (cond-> out (pos? i) (conj (subs s 0 i)) true (conj form)) after 0))
        :else (recur out s (inc i))))))

(defmacro <<
  "Concatenate STRINGS, evaluating the expressions embedded in them.

  `~{form}` and `~(form ...)` both splice the value of the form; the braces are
  there so a bare name needs no parens. A `~` not followed by `{` or `(` is
  literal, so a literal `~{` is written `~{\"~{\"}`. Quotes inside an embedded
  form must be escaped, since the whole thing is one string literal.

  The arguments are split at macroexpansion, so they must be string literals."
  [& strings]
  (doseq [s strings]
    (when-not (string? s)
      (throw (IllegalArgumentException.
              (str "<< takes string literals, got " (pr-str s))))))
  `(str ~@(mapcat parts strings)))
