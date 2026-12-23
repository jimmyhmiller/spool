(ns spool.ide.inspect
  "Looks into a value a page at a time, and goes into its parts and back.

  An inspector is a map. Each step gives a new one, whose :rendered is a list of
  strings, (:newline) and (:value text index); `down` goes to the part with an
  index. Editors know this form."
  (:require [clojure.string :as str]))

(def ^:private defaults
  {:page-size 32 :max-atom-length 150 :max-value-length 10000 :max-coll-size 5 :max-nested-depth 5
   :pretty-print false :sort-maps false})

(defn- limited [s n] (if (< n (count s)) (str (subs s 0 n) "...") s))

(defn- text [{:keys [max-atom-length max-value-length max-coll-size max-nested-depth pretty-print]} x]
  (try
    (binding [*print-length* max-coll-size *print-level* max-nested-depth]
      (cond (string? x) (pr-str (limited x max-atom-length))
            (instance? clojure.lang.IDeref x)
            (limited (str "#" (.getSimpleName (class x))
                          (if (and (instance? clojure.lang.IPending x) (not (realized? x))) "[...]" (str "[" (pr-str @x) "]")))
                     max-value-length)
            (not (coll? x)) (limited (pr-str x) (max max-atom-length 150))
            pretty-print (str/trimr (limited (with-out-str ((requiring-resolve 'clojure.pprint/pprint) x)) max-value-length))
            :else (limited (pr-str x) max-value-length)))
    ;; Printing runs code of the value.
    (catch Exception e (str "#<" (.getName (class x)) ", which threw " (.getName (class e)) " when printed>"))))

;; -- rendering ------------------------------------------------------------------

(defn- put [i & xs] (update i :rendered into xs))
(defn- line [i & xs] (apply put i (concat xs ['(:newline)])))
(defn- value
  ([i x] (value i x nil nil))
  ([i x step shown]
   (-> i (put (list :value (or shown (text i x)) (count (:index i)))) (update :index conj {:value x :step step}))))
(defn- labeled [i label x] (-> i (put (str label ": ")) (value x) (line)))
(defn- section [i title] (line i '(:newline) (str "--- " title ":")))

(defn- array? [x] (and (some? x) (.isArray (class x))))
(defn- items? [x] (or (and (coll? x) (not (record? x))) (record? x) (array? x)
                      (instance? java.util.Collection x) (instance? java.util.Map x)))
(defn- mapping? [x] (or (map? x) (instance? java.util.Map x)))
(defn- size-of [i x]
  (cond (or (counted? x) (array? x)) (count x)
        (or (instance? java.util.Collection x) (instance? java.util.Map x))
        (if (seq? x) (let [n (bounded-count (inc (:page-size i)) x)] (when (<= n (:page-size i)) n)) (count x))))

(defn- page-of [{:keys [page page-size sort-maps]} x]
  (let [all (if (and sort-maps (mapping? x)) (try (sort-by key x) (catch Exception _ (seq x))) (seq x))
        more (vec (take (inc page-size) (drop (* page page-size) all)))]
    {:shown (vec (take page-size more)) :more? (< page-size (count more))}))

(defn- pairs [i entries]
  (reduce (fn [i [k v]]
            (-> i (put "  ") (value k) (put " = ") (value v (if (keyword? k) k (list 'get k)) nil) (line))) i entries))

(defn- numbered [i xs start step?]
  (let [width (count (str (+ start (count xs) -1)))]
    (reduce (fn [i [n x]]
              (-> i (put (str "  " (str/join (repeat (- width (count (str n))) " ")) n ". "))
                  (value x (when step? (list 'nth n)) nil) (line)))
            i (map vector (iterate inc start) xs))))

(defn- table? [x]
  (let [head (when (and (sequential? x) (seq x)) (first x))]
    (and head (or (map? head) (vector? head)) (every? #(if (map? head) (map? %) (vector? %)) (take 50 x)))))

(defn- table [i rows start]
  (let [head (first rows)
        columns (if (map? head) (vec (distinct (mapcat keys rows))) (vec (range (apply max (map count rows)))))
        cell (fn [x] [x (limited (text i x) 40)])
        lines (into [(into [["#" "#"]] (map cell) columns)]
                    (map-indexed (fn [n row] (into [[row (str (+ start n))]] (map #(cell (get row %))) columns))) rows)
        widths (apply mapv (fn [& cells] (apply max (map (comp count second) cells))) lines)
        row (fn [i cells]
              (line (reduce (fn [i [[x shown] w]]
                              (-> i (put (str/join (repeat (- w (count shown)) " "))) (value x nil shown) (put " | ")))
                            (put i "  | ") (map vector cells widths))))]
    (as-> (row i (first lines)) i
      (line i (str "  |-" (str/join "-+-" (map #(str/join (repeat % "-")) widths)) "-|"))
      (reduce row i (rest lines)))))

(defn- contents [{:keys [page page-size view-mode] :as i} x]
  (let [{:keys [shown more?]} (page-of i x) start (* page page-size)
        n (size-of i x) paged? (or more? (pos? page))]
    (as-> i i
      (assoc i :last-page? (not more?))
      (if (pos? page) (line i "  ...") i)
      (cond (mapping? x) (pairs i shown)
            (and (= :table view-mode) (table? x)) (table i shown start)
            :else (numbered i shown start (not (set? x))))
      (if more? (line i "  ...") i)
      (if-not paged? i
              (-> i (section "Page Info")
                  (line (str "  Page size: " page-size ", showing page: " (inc page) " of "
                             (if n (inc (quot (dec n) page-size)) "?"))))))))

;; Of a long or endless sequence only the first elements count.
(def ^:private counted-elements 100000)
(defn- share [n total] (str n " (" (format "%.1f" (* 100.0 (/ n total))) "%)"))
(defn- statistics
  "Lines about some values: their classes, and the range of numbers or the sizes of strings and collections."
  [xs]
  (let [n (count xs) of (fn [f title] (let [ys (filterv f xs)] (when (seq ys) [title ys])))
        spread (fn [what ns] (str what ": from " (reduce min ns) " to " (reduce max ns) ", " (format "%.2f" (double (/ (reduce + 0.0 ns) (count ns)))) " on average"))]
    (concat
      (for [[c k] (sort-by (comp - val) (frequencies (map class xs)))] (str (if c (.getName ^Class c) "nil") ": " (share k n)))
      (when-let [[_ ys] (of #(and (number? %) (not (Double/isNaN (double %)))) nil)] [(spread "numbers" ys)])
      (when-let [[_ ys] (of string? nil)] [(spread "length of strings" (map count ys)) (str "blank strings: " (share (count (filter str/blank? ys)) (count ys)))])
      (when-let [[_ ys] (of #(and (coll? %) (counted? %)) nil)] [(spread "size of collections" (map count ys))])
      (when (> n 1) [(str "distinct values: " (count (set xs)))]))))
(defn- analytics [i x]
  (let [xs (into [] (take counted-elements) (seq x)) lines (fn [i title xs] (reduce #(line %1 (str "    " %2)) (line i (str "  " title ":")) (statistics xs)))]
    (as-> (section i "Analytics") i
      (line i (str "  Elements: " (count xs) (when (= (count xs) counted-elements) ", the first ones")))
      (cond (empty? xs) i
            (mapping? x) (-> i (lines "Keys" (mapv key xs)) (lines "Values" (mapv val xs)))
            (every? map? xs) (reduce (fn [i k] (lines i (pr-str k) (into [] (keep #(when-let [e (find % k)] (val e))) xs))) i (take 30 (distinct (mapcat keys (take 100 xs)))))
            :else (lines i "Values" xs)))))

(defn- small [i x]
  (if (and (items? x) (some-> (size-of i x) (<= (:page-size i))))
    (if (mapping? x) (pairs i x) (numbered i x 0 false))
    (line (value (put i "  ") x))))

(defn- throwable [i ^Throwable e]
  (as-> (labeled i "Class" (class e)) i
    (section i "Causes")
    (reduce (fn [i ^Throwable c]
              (cond-> (-> i (put "  ") (value c nil (str (.getName (class c)) ": " (.getMessage c))) (line))
                (ex-data c) (-> (put "  Data: ") (value (ex-data c)) (line))))
            i (take-while some? (iterate #(.getCause ^Throwable %) e)))
    (section i "Trace")
    (reduce (fn [i f] (-> i (put "  ") (value f nil (str f)) (line))) i (take 100 (.getStackTrace e)))))

(defn- members [i ^Class c]
  (let [part (fn [i title xs]
               (if (empty? xs) i
                   (reduce (fn [i x] (-> i (put "  ") (value x nil (str x)) (line))) (section i title) (sort-by str xs))))]
    (-> i (labeled "Name" (symbol (.getName c)))
        (part "Superclasses and interfaces" (supers c))
        (part "Constructors" (.getConstructors c)) (part "Fields" (.getFields c)) (part "Methods" (.getMethods c)))))

(defn- body [i x]
  (cond
    (nil? x) (line i "nil")
    (instance? Throwable x) (throwable i x)
    (class? x) (members i x)
    (var? x) (-> (labeled i "Class" (class x)) (put "Value: ") (value (if (bound? x) @x x) 'deref nil) (line))
    (instance? clojure.lang.Namespace x)
    (let [part (fn [i title m] (pairs (section i title) (sort-by (comp str key) m)))]
      (-> (labeled i "Class" (class x)) (labeled "Count" (count (ns-map x)))
          (part "Interns" (ns-interns x)) (part "Aliases" (ns-aliases x))))
    (string? x) (-> (labeled i "Class" (class x)) (labeled "Count" (count x)) (section "Print")
                    (as-> i (reduce #(line %1 (str "  " %2)) i (take 200 (str/split-lines x)))))
    (items? x) (as-> (labeled i "Class" (class x)) i
                 (if-let [n (size-of i x)] (line i (str "Count: " n)) i)
                 (contents (section i "Contents") x))
    (instance? clojure.lang.IDeref x)
    (as-> (labeled i "Class" (class x)) i
      (if (and (instance? clojure.lang.IPending x) (not (realized? x))) (line i "Not realized")
          (let [v @x]
            (if (items? v) (contents (section i "Deref") v) (-> (section i "Deref") (put "  ") (value v 'deref nil) (line))))))
    :else (-> (labeled i "Class" (class x)) (put "Value: ") (put (text i x)) (line))))

(defn- render [{:keys [subject path] :as i}]
  (let [i (body (assoc i :rendered [] :index [] :last-page? true) subject)
        i (if (and (:analytics i) (items? subject)) (analytics i subject) i)
        i (if (seq (meta subject)) (small (section i "Meta Information") (meta subject)) i)
        i (if (and (seq path) (every? some? path)) (line (section i "Path") (str "  " (str/join " " (map pr-str path)))) i)]
    (if (table? subject)
      (line (section i "View mode") (if (= :table (:view-mode i)) "  normal ●table" "  ●normal table"))
      i)))

;; -- steps ----------------------------------------------------------------------

(defn start
  ([x] (start x nil))
  ([x options] (render (merge defaults options {:subject x :page 0 :view-mode :normal :stack [] :path []}))))
(defn refresh [i options] (render (cond-> (merge i options) (:page-size options) (assoc :page 0))))
(defn- enter [i x step]
  (render (-> i (update :stack conj (select-keys i [:subject :page :view-mode :path]))
              (assoc :subject x :page 0 :view-mode :normal) (update :path conj step))))
(defn down [i index] (if-let [{:keys [value step]} (get (:index i) index)] (enter i value step) i))
(defn up [{:keys [stack] :as i}] (if (empty? stack) i (render (merge i (peek stack) {:stack (pop stack)}))))
(defn next-page [i] (if (:last-page? i) i (render (update i :page inc))))
(defn previous-page [i] (if (zero? (:page i)) i (render (update i :page dec))))
(defn toggle-view [i] (render (update i :view-mode #(if (= :table %) :normal :table))))
(defn toggle-analytics
  "Show statistics of what is in the collection, or leave them out again."
  [i] (render (update i :analytics not)))
(defn sibling
  "The value beside this one in the sequence that it is in."
  [i offset]
  (let [step (peek (:path i)) n (when (and (seq? step) (= 'nth (first step))) (+ offset (second step)))
        parent (:subject (peek (:stack i)))
        x (if (and n (<= 0 n)) (nth (if (set? parent) (seq parent) parent) n ::none) ::none)]
    (if (= ::none x) i (enter (assoc (up i) :page (quot n (:page-size i))) x (list 'nth n)))))
