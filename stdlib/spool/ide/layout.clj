(ns spool.ide.layout
  "Prints data within a width. What fits is on one line; the entries of a map
  are on a line each; a sequence of short things fills its lines."
  (:require [clojure.string :as str]))

(declare layout)

(defn- limited
  "The items to show, and whether there are more."
  [xs]
  (if-let [n *print-length*] [(take n xs) (boolean (seq (drop n xs)))] [xs false]))

(defn- last-line [s] (if-let [i (str/last-index-of s "\n")] (subs s (inc i)) s))

(defn- entry [[k v] indent width]
  (let [k (layout k indent width)
        used (count (last-line k)) at (if (str/includes? k "\n") (inc used) (+ indent used 1))
        flat (binding [*print-readably* *print-readably*] (pr-str v))]
    ;; A value that would be squeezed beside its key goes below it.
    (if (or (<= (+ at (count flat)) width) (< (- at indent) (quot (- width indent) 2)))
      (str k " " (layout v at width))
      (str k "\n" (str/join (repeat (inc indent) " ")) (layout v (inc indent) width)))))

(defn- filled [texts indent width]
  (let [gap (str "\n" (str/join (repeat indent " "))) out (StringBuilder.)]
    (reduce (fn [column ^String t]
              (cond (neg? column) (do (.append out t) (+ indent (count t)))
                    (<= (+ column 1 (count t)) width) (do (.append out " ") (.append out t) (+ column 1 (count t)))
                    :else (do (.append out ^String gap) (.append out t) (+ indent (count t)))))
            -1 texts)
    (str out)))

(defn- wrapped [open xs close indent width]
  (let [[shown more?] (limited xs) at (+ indent (count open))]
    (binding [*print-level* (some-> *print-level* dec)]
      (let [atoms? (every? #(not (coll? %)) shown)
            texts (concat (map #(layout % at (dec width)) shown) (when more? ["..."]))]
        (str open
             (if (and atoms? (every? #(not (str/includes? % "\n")) texts))
               (filled texts at (dec width))
               (str/join (str "\n" (str/join (repeat at " "))) texts))
             close)))))

(defn- entries [open m close indent width]
  (let [[shown more?] (limited m) at (+ indent (count open))]
    (binding [*print-level* (some-> *print-level* dec)]
      (str open
           (str/join (str (when-not (= open "#{") ",") "\n" (str/join (repeat at " ")))
                     (concat (map #(entry % at (dec width)) shown) (when more? ["..."])))
           close))))

(defn- plain?
  "Is it printed as an ordinary collection, not in a way of its own?"
  [x]
  (and (coll? x) (seq x) (not (record? x)) (not (and *print-meta* (meta x)))
       (not (and (:type (meta x)) (get (methods print-method) (:type (meta x)))))))

(defn layout
  "X as text for lines of WIDTH, of which the first begins at column INDENT."
  [x indent width]
  (let [flat (pr-str x)]
    (cond
      (<= (+ indent (count flat)) width) flat
      (and *print-level* (not (pos? *print-level*))) flat
      (and (record? x) (seq x)) (entries (subs flat 0 (inc (str/index-of flat "{"))) x "}" indent width)
      (not (plain? x)) flat
      (map? x) (if *print-namespace-maps*
                 (let [open (subs flat 0 (inc (str/index-of flat "{")))
                       space (when-not (= "{" open) (subs open 2 (dec (count open))))]
                   (entries open (if space (map (fn [[k v]] [(keyword (name k)) v]) x) x) "}" indent width))
                 (entries "{" x "}" indent width))
      (vector? x) (wrapped "[" x "]" indent width)
      (set? x) (wrapped "#{" x "}" indent width)
      (sequential? x) (wrapped "(" x ")" indent width)
      :else flat)))
