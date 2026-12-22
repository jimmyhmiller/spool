(ns spool.launch
  "What the command line does before it runs a program: resolve the project's
  deps.edn with the selected aliases, as Spool and the Clojure CLI do, and make
  its source roots, host class providers and native libraries available.

  -main answers the rest of the command, which the launcher then runs. After
  -M it starts with \"-M\" and the :main-opts of the aliases, which come before
  the arguments that were given."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [spool.deps :as deps]
            [spool.main.natives :as natives]
            [spool.main.resources :as resources]))

(defn- parse-aliases [arg]                ; "-M:a:b" -> [:a :b]
  (->> (str/split (subs arg 2) #":") (remove str/blank?) (mapv keyword)))

(def ^:private no-options
  {:aliases [] :extra nil :repro? false :cp nil :report nil :main? false})

(defn- unsupported! [what]
  (throw (ex-info (str what " is not supported by this runtime") {:option what})))

(defn- parse
  "The options before the command, and [the options, the command]."
  [args]
  (loop [args (seq args) opts no-options]
    (let [[arg value] args
          needs (fn [] (when-not (next args) (throw (ex-info (str arg " needs an argument") {:option arg}))) value)]
      (cond
        (nil? arg) [opts nil]
        (= "-Sdeps" arg) (recur (nnext args) (assoc opts :extra (edn/read-string (needs))))
        (= "-Srepro" arg) (recur (next args) (assoc opts :repro? true))
        (= "-Scp" arg) (recur (nnext args) (assoc opts :cp (str/split (needs) #":")))
        (= "-Spath" arg) (recur (next args) (assoc opts :report :path))
        (= "-Stree" arg) (recur (next args) (assoc opts :report :tree))
        (= "-P" arg) (recur (next args) (assoc opts :report :prepare))
        (str/starts-with? arg "-A") (recur (next args) (update opts :aliases into (parse-aliases arg)))
        (str/starts-with? arg "-M") [(-> opts (update :aliases into (parse-aliases arg)) (assoc :main? true)) (next args)]
        (or (str/starts-with? arg "-X") (str/starts-with? arg "-T") (str/starts-with? arg "-S")) (unsupported! arg)
        :else [opts args]))))

(defn- plain-paths
  "A resolved project whose source roots are named as in its deps.edn, without
  the ./ of its folder. The roots that a dependency's native libraries belong to
  are the same ones."
  [resolved]
  (let [plain (fn [paths] (mapv #(str/replace % #"^\./(?=.)" "") paths))]
    (-> resolved
        (update :roots plain)
        (update :immutable-roots plain)
        (update :project-roots plain)
        (update :natives (fn [specs] (mapv #(cond-> % (:spool.deps/paths %) (update :spool.deps/paths plain)) specs))))))

(defn- apply-project!
  "Make a resolved project available. The order is Spool's: the providers have to
  be known before the first reference to a class."
  [{:keys [roots immutable-roots natives provides replaces features project-dir]}]
  (when (seq features) (unsupported! ":spool/features"))
  (run! spool.host/replace-builtin-ns! replaces)
  (spool.host/add-immutable-roots! immutable-roots)
  ;; A project has no other roots than its own, but for the installation's.
  (spool.host/set-source-roots!
    (vec (distinct (concat roots
                           (remove #{"." "src"} (spool.host/source-roots))))))
  (deps/install-class-providers! provides)
  (natives/load-project-natives! natives true project-dir))

(defn -main [& args]
  (let [[{:keys [aliases extra repro? cp report main?]} command] (parse args)
        resolved (plain-paths (deps/resolve-project "." aliases extra {:repro? repro? :cp cp :trace? (= :tree report)}))]
    (case report
      :path (println (str/join ":" (:roots resolved)))
      :tree (run! println (deps/dep-tree-lines (:trace resolved)))
      :prepare nil
      (do (apply-project! resolved)
          (when (= "build" (first command))
            (spool.host/bundle-natives! (natives/bundle (:natives resolved) (:project-dir resolved)))
            (spool.host/bundle-project! (:project-paths resolved) (resources/included (:build resolved))
                                       (resources/pack resolved)))
          (vec (if main? (concat ["-M"] (:main-opts resolved) command) command))))))
