(ns spool.ide.format
  "Lays out source code by the conventions of the Clojure style guide, with the
  rules and defaults of cljfmt. Nothing but white space changes.

  The text becomes a tree of nodes. White space is set right in the tree, and
  indentation while the tree is written, when the columns of what comes before
  are known."
  (:require [clojure.edn :as edn]
            [clojure.string :as str])
  (:import (java.io File)))

(def ^:private block-forms
  '{0 [alt! alt!! comment cond delay do finally future go thread try with-out-str]
    1 [binding case cond-> cond->> defstruct doseq dotimes doto extend for go-loop if if-let if-not if-some let let*
       locking loop match ns struct-map testing when when-first when-let when-not when-some while let-routes with-local-vars
       with-open with-precision with-redefs]
    2 [are as-> catch condp]})

(def default-indents
  "Name, or pattern of names, to its rules. [:inner DEPTH] indents by two in the
  form, or in the forms so deep within it; [:block N] does so after N arguments."
  (merge
   (into {} (for [[n names] block-forms s names] [s [[:block n]]]))
   (into {} (for [s '[bound-fn def defmacro defmethod defmulti defn defn- defonce deftest fdef fn use-fixtures
                      ANY DELETE GET HEAD OPTIONS PATCH POST PUT context defroutes rfn]] [s [[:inner 0]]]))
   '{defprotocol [[:block 1] [:inner 1]] defrecord [[:block 2] [:inner 1]] deftype [[:block 2] [:inner 1]]
     extend-protocol [[:block 1] [:inner 1]] extend-type [[:block 1] [:inner 1]] letfn [[:block 1] [:inner 2 0]]
     proxy [[:block 2] [:inner 1]] reify [[:inner 0] [:inner 1]]}
   {#"^def(?!ault)(?!late)(?!er)" [[:inner 0]] #"^with-" [[:inner 0]]}))

(def default-options
  {:indentation? true :insert-missing-whitespace? true :remove-consecutive-blank-lines? true
   :remove-surrounding-whitespace? true :remove-trailing-whitespace? true
   :indents default-indents :extra-indents {} :alias-map {}})

;; -- reading ----------------------------------------------------------------------
;; A node is {:tag :text} or {:tag :open :close :children}. The tags :space,
;; :comma, :newline and :comment are white space; a comment has its newline.

(defn- space-char? [c] (or (= c \space) (= c \tab) (= c \return) (= c \formfeed) (and (not= c \newline) (not= c \,) (Character/isWhitespace ^char c))))
(defn- ends-token? [c] (or (space-char? c) (= c \newline) (= c \,) (contains? #{\( \) \[ \] \{ \} \" \; \@ \^ \` \~ \\} c)))

(defn- fail! [^String s i message]
  (let [before (subs s 0 (min i (count s)))]
    (throw (ex-info (str message " at line " (inc (count (filter #{\newline} before)))) {:index i}))))

(defn- end-of [^String s i p] (let [n (count s)] (loop [i i] (if (and (< i n) (p (.charAt s i))) (recur (inc i)) i))))

(defn- string-end [^String s start]
  (loop [i (inc start)]
    (cond (<= (count s) i) (fail! s start "A string without an end")
          (= \\ (.charAt s i)) (recur (+ i 2))
          (= \" (.charAt s i)) (inc i)
          :else (recur (inc i)))))

(declare read-node)

(defn- read-until
  "The nodes up to a closing character, or the end of the text for nil."
  [^String s start i close]
  (loop [i i out []]
    (cond
      (<= (count s) i) (if close (fail! s start (str "A form without its " close)) [out i])
      (contains? #{\) \] \}} (.charAt s i))
      (if (= close (.charAt s i)) [out (inc i)] (fail! s i (str "An unexpected " (.charAt s i))))
      :else (let [[node i] (read-node s i)] (recur i (conj out node))))))

(defn- collection [s i tag open close]
  (let [[children end] (read-until s i (+ i (count open)) close)]
    [{:tag tag :open open :close (str close) :children children} end]))

(defn- white? [node] (contains? #{:space :comma :newline :comment} (:tag node)))

(defn- prefixed
  "A node for a prefix and the N forms that belong to it."
  [^String s start i tag open n]
  (loop [i i out [] n n]
    (cond (zero? n) [{:tag tag :open open :close "" :children out} i]
          (or (<= (count s) i) (contains? #{\) \] \}} (.charAt s i))) (fail! s start (str "Nothing after " open))
          :else (let [[node i] (read-node s i)]
                  (recur i (conj out node) (if (or (white? node) (= :uneval (:tag node))) n (dec n)))))))

(defn- token [^String s i]
  (let [end (end-of s (inc i) #(not (ends-token? %)))] [{:tag :token :text (subs s i end)} end]))

(defn- read-dispatch [^String s i]
  (let [at #(when (< (+ i %) (count s)) (.charAt s (+ i %)))
        c (at 1)]
    (case c
      \( (collection s i :fn "#(" \))
      \{ (collection s i :set "#{" \})
      \" (let [end (string-end s (inc i))] [{:tag :token :text (subs s i end)} end])
      \' (prefixed s i (+ i 2) :var "#'" 1)
      \_ (prefixed s i (+ i 2) :uneval "#_" 1)
      \= (prefixed s i (+ i 2) :eval "#=" 1)
      \^ (prefixed s i (+ i 2) :meta "#^" 2)
      \! (let [end (min (count s) (inc (end-of s i #(not= % \newline))))] [{:tag :comment :text (subs s i end)} end])
      \# (token s i)
      \? (let [n (if (= \@ (at 2)) 3 2) [node end] (prefixed s i (+ i n) :conditional (subs s i (+ i n)) 1)] [node end])
      \: (let [end (end-of s (+ i 2) #(not (ends-token? %)))
               [node end'] (prefixed s i end :namespaced-map (subs s i end) 1)] [node end'])
      nil (fail! s i "Nothing after #")
      (prefixed s i (inc i) :tagged "#" 2))))

(defn- read-node [^String s i]
  (let [c (.charAt s i)]
    (case c
      \( (collection s i :list "(" \))
      \[ (collection s i :vector "[" \])
      \{ (collection s i :map "{" \})
      \" (let [end (string-end s i)] [{:tag :token :text (subs s i end)} end])
      \; (let [end (min (count s) (inc (end-of s i #(not= % \newline))))] [{:tag :comment :text (subs s i end)} end])
      \newline [{:tag :newline :text "\n"} (inc i)]
      \, [{:tag :comma :text ","} (inc i)]
      \' (prefixed s i (inc i) :quote "'" 1)
      \` (prefixed s i (inc i) :syntax-quote "`" 1)
      \@ (prefixed s i (inc i) :deref "@" 1)
      \^ (prefixed s i (inc i) :meta "^" 2)
      \~ (if (and (< (inc i) (count s)) (= \@ (.charAt s (inc i))))
           (prefixed s i (+ i 2) :unquote-splicing "~@" 1)
           (prefixed s i (inc i) :unquote "~" 1))
      \\ (let [end (end-of s (min (count s) (+ i 2)) #(not (ends-token? %)))] [{:tag :token :text (subs s i end)} end])
      \# (read-dispatch s i)
      (if (space-char? c) (let [end (end-of s i space-char?)] [{:tag :space :text (subs s i end)} end]) (token s i)))))

;; -- white space --------------------------------------------------------------------

(def ^:private blank-tags #{:space :comma :newline})
(defn- blank? [node] (contains? blank-tags (:tag node)))
(defn- newline? [node] (= :newline (:tag node)))

(defn- trim [children tag]
  (let [front (drop-while blank? children)
        ;; Space before a comment stays, and ~ @ is not ~@.
        front (if (or (= :comment (:tag (first front))) (and (= :unquote tag) (= :deref (:tag (first front))))) children front)
        back (count (take-while blank? (reverse front)))]
    (drop-last back front)))

(defn- limit-blank-lines [children]
  (loop [[node & more :as nodes] (seq children) out [] after-comment? false]
    (cond
      (nil? nodes) out
      (newline? node)
      (let [run (take-while blank? nodes)
            more (drop (count run) nodes)
            lines (+ (count (filter newline? run)) (if after-comment? 1 0))]
        (if (and (< 2 lines) (seq more))
          (recur (seq more) (into out (repeat (if after-comment? 1 2) {:tag :newline :text "\n"})) false)
          (recur (seq more) (into out run) false)))
      (and (blank? node) (newline? (first (drop-while #(contains? #{:space :comma} (:tag %)) nodes)))
           (not-any? #(= :comma (:tag %)) (take-while #(not (newline? %)) nodes)))
      (recur (seq more) (conj out node) after-comment?)
      :else (recur (seq more) (conj out node) (= :comment (:tag node))))))

(defn- separate [children]
  (reduce (fn [out node] (if (and (seq out) (not (white? node)) (not (white? (peek out)))) (conj out {:tag :space :text " "} node) (conj out node)))
          [] children))

(defn- tidy [node options top?]
  (if-not (:children node) node
          (let [{:keys [tag]} node]
            (assoc node :children
                   (cond->> (:children node)
                     (and (:remove-surrounding-whitespace? options) (not top?) (not= :namespaced-map tag)) (#(trim % tag))
                     (:remove-consecutive-blank-lines? options) limit-blank-lines
                     (and (:insert-missing-whitespace? options) (not (#{:tagged :conditional :namespaced-map} tag))) separate
                     true (mapv #(tidy % options false)))))))

;; -- indentation --------------------------------------------------------------------

(defn- without-meta [node]
  (if (= :meta (:tag node)) (recur (second (remove white? (:children node)))) node))

(defn- symbol-of [node]
  (let [node (without-meta node)]
    (when (and (= :token (:tag node)) (re-find #"^[^\d:\"\\#+-]|^[+-](?!\d)" (:text node))) (symbol (:text node)))))

(defn- head-symbol
  "The symbol that a form begins with, given its nodes."
  [children]
  (let [head (first (remove white? children))]
    (or (symbol-of head)
        (when (= :conditional (:tag head))
          (let [parts (remove white? (:children (first (remove white? (:children head)))))]
            (symbol-of (second (drop-while #(not (and (= :token (:tag %)) (str/starts-with? (:text %) ":"))) parts))))))))

(defn- rule-order [[k specs]]
  [(- (reduce max 0 (map (fn [[type depth]] (if (= :inner type) depth 0)) specs)))
   (cond (qualified-symbol? k) 0 (symbol? k) 1 :else 2) (str k)])

(defn- qualified [sym {:keys [aliases namespace-name]}]
  (cond (namespace sym) (symbol (get aliases (namespace sym) (namespace sym)) (name sym))
        namespace-name (symbol (str namespace-name) (name sym))
        :else sym))

(defn- rule-matches? [k sym context]
  (cond (nil? sym) false
        (qualified-symbol? k) (= k (qualified sym context))
        (symbol? k) (= (name k) (name sym))
        :else (boolean (re-find k (name sym)))))

;; While it is written, each open form is a frame: its :tag and :column, the
;; columns of its :first and :second child, the number of forms before :index,
;; its :symbol, and which of its arguments begin a line.

(defn- list-indent [{:keys [index first second]}] (if (< 1 index) second first))

(defn- starts-line?
  "Does the argument with a number, from 1, begin a line, or is there none?"
  [frame n]
  (let [children (:children frame)
        at (loop [i 0 seen 0]
             (cond (= i (count children)) nil
                   (white? (nth children i)) (recur (inc i) seen)
                   (= seen n) i
                   :else (recur (inc i) (inc seen))))]
    (or (nil? at)
        (loop [i (dec at)]
          (cond (neg? i) true
                (= :space (:tag (nth children i))) (recur (dec i))
                :else (contains? #{:newline :comment} (:tag (nth children i))))))))

(defn- by-rule [frames [type a b] k context]
  (let [frame (peek frames)
        width (if (= :fn (:tag frame)) 3 2)
        above (fn [depth] (let [i (- (count frames) 1 depth)] (when-not (neg? i) (nth frames i))))
        matches? (fn [frame] (and frame (rule-matches? k (:symbol frame) context)))]
    (case type
      :inner (when (and (:any? frame) (matches? (above a)) (or (nil? b) (and (pos? a) (= (inc b) (:index (above a))))))
               (+ (:column frame) width))
      :block (when (matches? frame)
               (if (and (starts-line? frame (inc a)) (< a (:index frame)))
                 (if (:any? frame) (+ (:column frame) width) (:first frame))
                 (list-indent frame)))
      :default (when (matches? frame) (list-indent frame)))))

(defn- indentation [frames {:keys [rules] :as context}]
  (let [{:keys [tag] :as frame} (peek frames)]
    (cond
      (= :conditional (:tag (when (< 1 (count frames)) (peek (pop frames))))) (:first frame)
      (#{:list :fn} tag)
      (let [symbols (mapv :symbol (take-last 4 frames))
            relevant (or (get @(:memo context) symbols)
                         (let [found (filterv (fn [[k _]] (some #(rule-matches? k % context) symbols)) rules)]
                           (swap! (:memo context) assoc symbols found)
                           found))]
        (or (some (fn [[k specs]] (some #(by-rule frames % k context) specs)) relevant) (list-indent frame)))
      (and (= :meta tag) (< 1 (count frames))) (recur (pop frames) context)
      :else (:first frame))))

(defn- write-out [root options context]
  (let [out (StringBuilder.)
        column (volatile! 0)
        put! (fn [^String s]
               (.append out s)
               (let [i (.lastIndexOf s "\n")] (vreset! column (if (neg? i) (+ @column (count s)) (- (count s) i 1)))))
        trim! (fn [] (when (:remove-trailing-whitespace? options)
                       (let [end (loop [n (.length out)] (if (and (pos? n) (space-char? (.charAt out (dec n)))) (recur (dec n)) n))]
                         (.setLength out end))))
        next-solid (fn [children i] (loop [i i] (if (= :space (:tag (nth children i nil))) (recur (inc i)) (nth children i nil))))
        write (fn write [node frames]
                (if-let [children (:children node)]
                  (let [start @column
                        _ (put! (:open node))
                        frame {:tag (:tag node) :column start :first @column :second @column :index 0 :any? false
                               :symbol (when (#{:list :fn} (:tag node)) (head-symbol children)) :children children}]
                    (loop [i 0 frame frame line-start? false]
                      (when (< i (count children))
                        (let [child (nth children i) tag (:tag child)]
                          (cond
                            (and line-start? (= :space tag) (:indentation? options) (not= :comment (:tag (next-solid children i))))
                            (recur (inc i) frame true)
                            (contains? #{:space :comma} tag) (do (put! (:text child)) (recur (inc i) frame false))
                            (contains? #{:newline :comment} tag)
                            (do (when (= :newline tag) (trim!))
                                (put! (:text child))
                                ;; What comes next on the new line gets its place now.
                                (let [following (next-solid children (inc i))]
                                  (when (and (:indentation? options) (not (contains? #{:newline :comment} (:tag following)))
                                             (or following (seq frames)) (str/ends-with? (:text child) "\n"))
                                    (put! (str/join (repeat (indentation (conj frames frame) context) " ")))))
                                (recur (inc i) frame true))
                            :else
                            (let [frame (if (and (:any? frame) (not (:second? frame))) (assoc frame :second @column :second? true) frame)]
                              (write child (conj frames frame))
                              (recur (inc i)
                                     (cond-> (assoc frame :any? true)
                                       (not= :uneval tag) (update :index inc))
                                     false))))))
                    (put! (:close node)))
                  (put! (:text node))))]
    (write root [])
    (trim!)
    (str out)))

(defn- namespace-parts
  "The name and the aliases that the ns form of a file gives."
  [children]
  (let [form (first (filter #(and (= :list (:tag %)) (= 'ns (head-symbol (:children %)))) children))
        solid (fn [node] (remove white? (:children node)))]
    {:namespace-name (some-> form solid second symbol-of)
     :aliases (into {} (for [clause (solid form) :when (and (= :list (:tag clause)) (= ":require" (:text (first (solid clause)))))
                             lib (rest (solid clause)) :when (= :vector (:tag lib))
                             :let [[n & more] (solid lib) alias (second (drop-while #(not= ":as" (:text %)) more))]
                             :when alias] [(:text alias) (:text n)]))}))

(defn format-string
  "Source code with its white space set right."
  ([s] (format-string s nil))
  ([s options]
   (let [options (merge default-options options)
         windows? (str/includes? s "\r\n")
         s (if windows? (str/replace s "\r\n" "\n") s)
         [children _] (read-until s 0 0 nil)
         root (tidy {:tag :root :open "" :close "" :children children} options true)
         context (-> (namespace-parts children)
                     (update :aliases merge (:alias-map options))
                     (assoc :rules (sort-by rule-order (merge (:indents options) (:extra-indents options))) :memo (atom {})))
         out (write-out root options context)]
     (if windows? (str/replace out "\n" "\r\n") out))))

;; -- the options of a project ---------------------------------------------------------

(def ^:private unsupported
  "Options of cljfmt that change more than the defaults do."
  #{:align-binding-columns? :align-map-columns? :align-single-column-lines? :indent-line-comments? :normalize-newlines-at-file-end?
    :remove-blank-lines-in-forms? :remove-multiple-non-indenting-spaces? :sort-ns-references? :split-keypairs-over-multiple-lines?})

(defn project-options
  "What the .cljfmt.edn or cljfmt.edn beside DIR, or above it, says, or nil."
  [dir]
  (when-let [^File f (some (fn [^File d] (some #(let [f (File. d ^String %)] (when (.isFile f) f)) [".cljfmt.edn" "cljfmt.edn"]))
                           (take-while some? (iterate #(.getParentFile ^File %) (.getAbsoluteFile (File. ^String dir)))))]
    (let [options (edn/read-string {:readers {'re re-pattern}} (slurp f))
          bad (concat (filter #(true? (get options %)) unsupported)
                      (when-not (contains? #{nil :community} (:function-arguments-indentation options)) [:function-arguments-indentation]))]
      (when (seq bad)
        (throw (ex-info (str f ": spool fmt does not support " (str/join ", " bad)) {:options bad})))
      options)))
