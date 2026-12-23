(ns spool.nrepl.browse
  "Ops of the nREPL server for looking around in a program: references, specs, resources,
  names that are missing, times of functions, and output that no evaluation made."
  (:require [clojure.java.io :as io]
            [clojure.pprint :as pprint]
            [clojure.string :as str]
            [clojure.walk :as walk]
            [spool.ide.references :as references]
            [spool.ide.runner :as runner]
            [spool.ide.symbols :as symbols]
            [spool.nrepl :as nrepl :refer [reply! enqueue!]]
            [spool.nrepl.tools :as tools :refer [defop]])
  (:import (java.io File Writer)))

(defn- named-var [{:keys [ns sym symbol var]}]
  (let [s (clojure.core/symbol (str (or sym symbol var))) v (try (ns-resolve (symbols/the-namespace (or ns "user")) s) (catch Exception _ nil))]
    (when (var? v) v)))

;; -- references -------------------------------------------------------------------

(defop "fn-refs" "Where a var is used." [msg] {:fn-refs (vec (some-> (named-var msg) references/references))})
(defop "fn-deps" "What the definition of a var uses." [msg] {:fn-deps (vec (some-> (named-var msg) references/dependencies))})
(nrepl/defop "cider/who-implements" "The implementations of a protocol, or the methods of a multimethod." [msg]
  {:who-implements (if-let [v (named-var msg)] (references/implementations v) {:kind "other"})})
(nrepl/defop "cider/type-protocols" "The protocols that a type implements." [{:keys [ns sym] :as msg}]
  (let [x (try (ns-resolve (symbols/the-namespace (or ns "user")) (symbol sym)) (catch Exception _ nil))
        c (cond (class? x) x (and (var? x) (class? @x)) @x (var? x) (class @x))]
    {:type-protocols (if c (vec (references/protocols :class c)) [])}))
(nrepl/defop "cider/protocols-with-method" "The protocols that have a method." [{:keys [method]}]
  {:protocols-with-method (vec (references/protocols :method method))})

;; -- specs --------------------------------------------------------------------------

(defn- spec-fn [n] @(requiring-resolve (symbol "clojure.spec.alpha" n)))
(defn- registry [] (if (find-ns 'clojure.spec.alpha) ((spec-fn "registry")) {}))

(defn- spec-key
  "The key of a spec that a client names, which may use an alias of the namespace."
  [ns s]
  (cond (str/starts-with? s "::")
        (let [[a n] (str/split (subs s 2) #"/" 2)]
          (if n (keyword (str (or (some-> (get (ns-aliases (symbols/the-namespace ns)) (symbol a)) ns-name) a)) n) (keyword (str ns) a)))
        (str/starts-with? s ":") (keyword (subs s 1))
        :else (symbol s)))

(defn- readable
  "The form of a spec without the names that the compiler gave to %."
  [form]
  (walk/postwalk (fn [x]
                   (if (and (seq? x) (= 'fn* (first x)) (vector? (second x)) (= 1 (count (second x))))
                     (let [[_ [arg] & body] x] (list* 'clojure.core/fn '[%] (walk/postwalk #(if (= arg %) '% %) body)))
                     x))
                 form))
(defn- as-strings [x] (cond (nil? x) "nil" (map? x) (mapv as-strings (mapcat identity x)) (coll? x) (mapv as-strings x) :else (pr-str x)))

(defop "spec-list" "The names of specs, those that match a pattern." [{:keys [filter-regex ns]}]
  (let [aliases (into {} (map (fn [[a n]] [(str (ns-name n)) (str a)])) (when ns (ns-aliases (symbols/the-namespace ns))))
        all (sort (mapcat (fn [k] (let [space (namespace k)]
                                    (cond-> [(str k)]
                                      (and (keyword? k) (= space (str ns))) (conj (str "::" (name k)))
                                      (and (keyword? k) (aliases space)) (conj (str "::" (aliases space) "/" (name k))))))
                          (keys (registry))))]
    {:spec-list (vec (if (seq filter-regex) (filter #(re-find (re-pattern filter-regex) (str/replace % #"^:" "")) all) all))}))

(defop "spec-form" "What a spec says." [{:keys [spec-name ns]}]
  (if-let [s (get (registry) (spec-key (or ns "user") spec-name))]
    {:spec-form (as-strings (readable (if (ident? s) s ((spec-fn "form") s))))}
    {}))

(defop "spec-example" "A value that a spec allows." [{:keys [spec-name ns] :as msg}]
  (enqueue! msg
            (fn []
              (reply! msg {:spec-example
                           (try (let [k (spec-key (or ns "user") spec-name) generator ((spec-fn "gen") k)
                                      generate @(requiring-resolve 'clojure.spec.gen.alpha/generate)]
                                  (with-out-str (pprint/pprint (generate generator))))
                                (catch java.io.FileNotFoundException e
                                  (if (str/includes? (str (ex-message e)) "clojure/test/check")
                                    "Examples are made by org.clojure/test.check, which is not a dependency of this project."
                                    (ex-message e)))
                                (catch Exception e (or (ex-message e) (str e))))}))))

;; -- resources ------------------------------------------------------------------------

(defn- project-roots "The source folders that are the project's own." []
  (for [root (map str (spool.host/source-roots)) :let [dir (.getAbsoluteFile (File. ^String root))]
        :when (and (.isDirectory dir) (symbols/project-file? (str (.toURI dir))))]
    dir))

(defop "resource" "Where a resource is." [{:keys [name]}]
  (if-let [url (io/resource name)] {:resource-path (if (= "file" (.getProtocol url)) (.getPath url) (str url))} {}))

(defop "resources-list" "The files in the source folders of the project." [_]
  {:resources-list
   (vec (for [dir (project-roots)
              ^File f (file-seq dir)
              :when (and (.isFile f) (not (re-find #"/\.[^/]" (str f))) (not (re-find #"\.(clj[cs]?|class)$" (str f))))]
          {:relpath (subs (str f) (inc (count (str dir)))) :file (str f) :url (str (.toURI f))}))})

(def ^:private image-types {"png" "image/png" "jpg" "image/jpeg" "jpeg" "image/jpeg" "gif" "image/gif" "svg" "image/svg+xml" "webp" "image/webp"})
(def ^:private text-types #{"clj" "cljc" "cljs" "edn" "txt" "md" "html" "css" "js" "json" "xml" "csv" "log" "yml" "yaml" "sh" "c" "h" "coil" "py" "java"})
(def ^:private most-bytes (* 4 1024 1024))

(defop "slurp" "The contents of a file that a URL names." [{:keys [url]}]
  (let [text (fn [s] {:content-type ["text/plain" {}] :body s})]
    (if-not (and url (str/starts-with? url "file:"))
      (text (str "Only files can be read, not " url))
      (let [f (File. (.getPath (java.net.URI. url))) kind (some-> (re-find #"\.(\w+)$" (.getName f)) second str/lower-case)]
        (cond
          (not (.isFile f)) (text (str "There is no file " f))
          (< most-bytes (.length f)) {:content-type ["application/octet-stream" {}] :body (str "#binary[location=" f ",size=" (.length f) "]")}
          (image-types kind) {:content-type [(image-types kind) {}] :content-transfer-encoding "base64"
                              :body (.encodeToString (java.util.Base64/getEncoder) (java.nio.file.Files/readAllBytes (.toPath f)))}
          (text-types kind) (text (slurp f))
          :else {:content-type ["application/octet-stream" {}] :body (str "#binary[location=" f ",size=" (.length f) "]")})))))

;; -- names that are missing ------------------------------------------------------------------

(nrepl/defop "cider/resolve-missing" "What could give a name a meaning." [{:keys [ns] s :symbol}]
  (let [sym (symbol s) here (symbols/the-namespace (or ns "user")) n (name sym) qualifier (namespace sym)
        last-part #(last (str/split (str %) #"\."))
        spaces (for [space (all-ns) :let [v (get (ns-publics space) (symbol n))]
                     :when (and v (not= space here) (not (symbols/inlined? (ns-name space)))
                                (or (nil? qualifier) (= qualifier (last-part (ns-name space)))
                                    (some (fn [other] (= space (get (ns-aliases other) (symbol qualifier)))) (all-ns))))]
                 {:name (str (ns-name space)) :type (if (:macro (meta v)) "macro" "ns")})
        wanted (str/replace (or qualifier n) #"\.$" "")
        classes (for [c (map str (spool.host/known-classes)) :when (= wanted (last-part c))] {:name c :type "class"})
        types (for [space (all-ns) :let [c (get (ns-imports space) (symbol wanted))]
                    :when (and c (str/starts-with? (.getName ^Class c) (str (munge (str (ns-name space))) ".")))]
                {:name (.getName ^Class c) :type "type" :ns (str (ns-name space))})]
    {:candidates (vec (distinct (sort-by :name (concat spaces classes types))))}))

(def ^:private usual-aliases
  '{str clojure.string set clojure.set io clojure.java.io edn clojure.edn walk clojure.walk pp clojure.pprint s clojure.spec.alpha
    a clojure.core.async async clojure.core.async json clojure.data.json t clojure.test zip clojure.zip gen clojure.spec.gen.alpha
    fs babashka.fs p babashka.process ffi spool.ffi})

(nrepl/defop "cider/resolve-alias" "The namespaces that an alias may stand for." [{:keys [ns preferred] a :alias}]
  (let [a (symbol a)
        used (frequencies (for [n (all-ns) :when (and (not= (str ns) (str (ns-name n))) (symbols/project-namespace? n))
                                :let [target (get (ns-aliases n) a)] :when target] (str (ns-name target))))]
    {:candidates
     (cond (seq used) (mapv (fn [[n k]] {:ns n :source "project" :count k}) (sort-by (comp - val) used))
           (seq preferred) (mapv (fn [n] {:ns n :source "preferred"}) preferred)
           (usual-aliases a) [{:ns (str (usual-aliases a)) :source "suggested"}]
           :else [])}))

(defop "ns-load-all" "Load all namespaces of the project." [msg]
  (enqueue! msg
            (fn []
              (reply! msg {:loaded-ns
                           (vec (for [n (runner/namespaces-in (project-roots)) :when (try (require n) true (catch Exception e (.write ^Writer *err* (str "Could not load " n ": " (ex-message e) "\n")) false))]
                                  (str n)))}))))

;; -- times of functions -----------------------------------------------------------------------

(defonce ^:private timed (atom {}))
(defonce ^:private times (atom {}))

(defn- timing [n f]
  (fn [& args]
    (let [t (System/nanoTime)]
      (try (apply f args)
           (finally (let [d (- (System/nanoTime) t)] (swap! times update n #(vec (take-last 100000 (conj (or % []) d))))))))))

(defn- time! [v on?]
  (let [{:keys [original wrapped]} (get @timed v)]
    (if on?
      (let [f @v w (timing (symbol v) f)] (swap! timed assoc v {:original f :wrapped w}) (alter-var-root v (constantly w)))
      (do (swap! timed dissoc v) (when (identical? wrapped @v) (alter-var-root v (constantly original)))))))

(defn- timed? [v] (let [t (get @timed v)] (and (some? t) (identical? (:wrapped t) @v))))
(defn- a-function? [v] (and (bound? v) (fn? @v) (not (:macro (meta v)))))

(defop "profile-toggle-var" "Begin or end to take the times of a function." [msg]
  (let [v (named-var msg)]
    (cond (nil? v) {:status ["profile-no-such-var"] :value "profile-no-such-var"}
          (not (a-function? v)) {:status ["profile-invalid-var"] :value "profile-invalid-var"}
          :else (let [on? (not (timed? v))] (time! v on?) {:value (if on? "profiled" "unprofiled")}))))
(defop "profile-toggle-ns" "Begin or end to take the times of all functions of a namespace." [{:keys [ns]}]
  (let [vs (filter a-function? (vals (ns-interns (symbols/the-namespace ns)))) on? (not-any? timed? vs)]
    (doseq [v vs :when (not= on? (timed? v))] (time! v on?))
    {:value (if on? "profiled" "unprofiled")}))
(defn- summary []
  (vec (for [[n ds] (sort-by (fn [[_ ds]] (- (reduce + ds))) @times)
             :let [sorted (vec (sort ds)) k (count sorted) ms #(/ (Math/round (/ % 1e3)) 1e3) at #(ms (sorted (min (dec k) (long (* k %)))))]]
         (array-map :name n :calls k :total-ms (ms (reduce + sorted)) :mean-ms (ms (/ (reduce + sorted) k)) :median-ms (at 0.5) :p95-ms (at 0.95) :max-ms (ms (peek sorted))))))
(defop "profile-summary" "The times of functions, as a value to inspect." [msg] (tools/inspect! msg (summary)))
(defop "profile-clear" "Forget the times." [_] (reset! times {}) {:value "profile-cleared"})

;; -- output that no evaluation made ----------------------------------------------------------------

(defonce ^:private listeners (atom {}))
(defonce ^:private roots (atom nil))

(defn- both
  "A writer to W and, as replies with the key K, to those that listen."
  [^Writer w k]
  (proxy [Writer] []
    (write
      ([x] (let [s (cond (string? x) x (integer? x) (str (char x)) :else (String. ^chars x))]
             (.write w ^String s)
             (doseq [msg (vals @listeners)] (reply! msg {k s}))))
      ([x from n] (let [s (if (string? x) (subs x from (+ from n)) (String. ^chars x (int from) (int n)))]
                    (.write w ^String s)
                    (doseq [msg (vals @listeners)] (reply! msg {k s})))))
    (flush [] (.flush w))
    (close [] (.flush w))))

(defn- listen! [msg]
  (when (compare-and-set! roots nil [])
    (let [out (.getRawRoot #'*out*) err (.getRawRoot #'*err*)]
      (reset! roots [out err])
      (alter-var-root #'*out* (constantly (both out :out)))
      (alter-var-root #'*err* (constantly (both err :err)))))
  (swap! listeners assoc (:session-id msg) msg))

(nrepl/on-disconnect! ::output (fn [send!] (swap! listeners #(into {} (remove (fn [[_ m]] (identical? send! (:send! m)))) %))))

(defop "out-subscribe" "Get what threads print that evaluate nothing for a client." [msg]
  (listen! msg) {:out-subscribe (:session-id msg)})
(defop "out-unsubscribe" "Get that no longer." [msg]
  (swap! listeners dissoc (:session-id msg)) {:out-unsubscribe (:session-id msg)})
