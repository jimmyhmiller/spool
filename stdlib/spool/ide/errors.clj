(ns spool.ide.errors
  "An exception as the causes and frames that an editor shows."
  (:require [clojure.repl :as repl]
            [clojure.string :as str]
            [spool.ide.symbols :as symbols]))

(def ^:private tooling
  #"^(spool\.(nrepl|ide|command|host)|nrepl\.|cider\.|clojure\.main/repl|clojure\.test[$/]|clojure\.core/(eval|apply|with-bindings)|clojure\.lang\.|java\.lang\.Thread|java\.util\.concurrent)")

(defn- frame [[class method file line]]
  (let [class (str class) method (str method)
        clojure? (and (str/includes? class "$") (#{"invoke" "invokeStatic" "doInvoke" "invokePrim"} method))
        shown (if clojure? (repl/demunge class) (str class "/" method))
        url (symbols/file-url
              (if clojure?
                (let [space (symbol (Compiler/demunge (first (str/split class #"\$"))))]
                  (or (when-let [n (find-ns space)]
                        (some #(let [f (:file (meta %))] (when (and f (str/ends-with? f (str file))) f)) (vals (ns-interns n))))
                      file))
                file))
        [space & fns] (when clojure? (str/split shown #"/" 2))
        repl? (contains? #{nil "NO_SOURCE_FILE" "REPL" "NO_SOURCE_PATH"} file)]
    (cond-> {:class class :method method :file (str file) :line (or line 0)
             :type (if clojure? "clj" "java")
             :name (str class "/" method)
             :flags (cond-> [(if clojure? "clj" "java")]
                      repl? (conj "repl")
                      (re-find tooling shown) (conj "tooling")
                      (and url (str/includes? url (System/getProperty "user.dir"))) (conj "project")
                      (and url (not (str/includes? url (System/getProperty "user.dir")))) (conj "dependency"))}
      clojure? (assoc :ns space :fn (first fns) :var (str space "/" (some-> (first fns) (str/split #"/") first)))
      url (assoc :file-url url))))

(defn- mark-duplicates [frames]
  (into (vec (take 1 frames))
        (map (fn [[a b]] (if (or (= (:name a) (:name b)) (and (:fn a) (= [(:file a) (:line a) (:fn a)] [(:file b) (:line b) (:fn b)])))
                           (update b :flags conj "dup") b)))
        (partition 2 1 frames)))

(defn causes
  "The causes of an exception from the outermost on, each a map that can be sent."
  [^Throwable e]
  (for [^Throwable c (take-while some? (iterate #(.getCause ^Throwable %) e))
        :let [data (ex-data c) {:clojure.error/keys [source line column phase]} data
              trace (map (fn [^StackTraceElement f] [(.getClassName f) (.getMethodName f) (.getFileName f) (.getLineNumber f)])
                         (.getStackTrace c))]]
    (cond-> {:class (.getName (class c)) :message (or (.getMessage c) "") :stacktrace (mark-duplicates (map frame trace))}
      data (assoc :data (binding [*print-length* 50 *print-level* 8] (pr-str data)))
      phase (assoc :phase (name phase))
      source (assoc :file source :path source)
      (and source (symbols/file-url source)) (assoc :file-url (symbols/file-url source))
      line (assoc :line line) column (assoc :column column))))
