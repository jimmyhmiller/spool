;; A matcher that only the code after a successful match sees.
(ns matchers)
(defn same [a b] (assert (= a b) (str (pr-str a) " is not " (pr-str b))))
(defn whole [re s] (let [m (re-matcher re s)] (if (.matches m) [(.group m) (.start m) (.end m) (.groupCount m) (.hitEnd m)] :no)))
(defn front [re s] (let [^java.util.regex.Matcher m (re-matcher re s)] (when (.lookingAt m) [(.group m 0) (.end m) (.find m) (.hitEnd m)])))
(same [:no ["/users/42" 0 9 1 true] :no :no ["" 0 0 0 false]]
      [(whole #"/about" "/users/42") (whole #"/users/([^/]+)" "/users/42") (whole #"/users" "/users/42") (whole #"a" "") (whole #"" "")])
(same [nil ["12" 2 true true] nil ["" 0 true true]] [(front #"[0-9]+" "x12") (front #"[0-9]+" "12 34") (front #"ab" "a") (front #"x*" "ax")])
; Texts and patterns that need the general path.
(same [["é" 0 1 0 false] :no ["ab" 0 2 0 false] ["aa" 0 2 1 false]]
      (mapv #(if (vector? %) (assoc % 4 false) %) [(whole #"\p{L}" "é") (whole #"a" "é") (whole #"ab" (StringBuilder. "ab")) (whole #"(a)\1" "aa")]))
(same [NullPointerException NullPointerException] (map (fn [[re s]] (try (whole re s) (catch NullPointerException e (class e)))) [[#"a" nil] [nil "a"]]))
; The groups stay available, also to code that runs later.
(defn groups [re s] (let [m (re-matcher re s)] (when (.matches m) (for [i (range (.groupCount m))] (.group m (int (inc i)))))))
(same [["42" "7"] nil [nil "b"]] [(groups #"/(\d+)/(\d+)" "/42/7") (groups #"/(\d+)/(\d+)" "/42/x") (groups #"(a)?(b)" "b")])
; The matcher is one that goes on, and shows what the last match looked at.
(same ["1" "22" "333" false] (let [m (re-matcher #"\d+" "1 22 333")] (if (.lookingAt m) [(.group m) (do (.find m) (.group m)) (do (.find m) (.group m)) (.find m)] :no)))
; Other uses of the name, and a local of the same name outside.
(defn outer [m s] (let [k (count s) m (re-matcher m s)] (if (.matches m) (+ k (.end m)) k)))
(same [4 3] [(outer #"a+" "aa") (outer #"a+" "aba")])
(defn otherwise [re s] (let [m (re-matcher re s)] (if (.matches m) :yes (.hitEnd m))))
(same [:yes true false] [(otherwise #"abc" "abc") (otherwise #"abc" "ab") (otherwise #"abc" "x")])
(same [:yes 3] (loop [xs ["b" "b" "a"] n 1] (let [m (re-matcher #"a" (first xs))] (if (.matches m) [:yes n] (recur (rest xs) (inc n))))))
(same [["x" 0 1 0 false] :no] (with-redefs [re-matcher (let [f re-matcher] (fn [_ s] (f #"x" s)))] (mapv #(if (vector? %) (assoc % 4 false) %) [(whole #"y" "x") (whole #"y" "y")])))
(same ["y" 0 1 0 false] (assoc (whole #"y" "y") 4 false))
(dotimes [_ 5000] (whole #"/about" "/users/42") (groups #"/(\d+)/(\d+)" "/42/7"))
(same [:no ["42" "7"]] [(whole #"/about" "/users/42") (groups #"/(\d+)/(\d+)" "/42/7")])
(println "Matchers OK")
