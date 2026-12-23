(ns spool.tools
  "The tool named tools: `spool -Ttools install LIB COORD :as NAME`, after which
  `spool -TNAME FUNCTION` runs a function of it. The functions, their arguments
  and the files they write are those of clojure.tools.tools.api, so Spool and the
  Clojure CLI share their tools."
  (:refer-clojure :exclude [list remove])
  (:require [clojure.pprint :as pprint]
            [clojure.string :as str]
            [grenadine.version :as version]
            [spool.deps :as deps]
            [spool.deps.git :as git]))

(defn- install! [lib coord as & more]
  (deps/tool-usage (deps/user-edn) lib coord)
  (deps/save-tool! as lib coord)
  (apply println (str as ":") "Installed" (deps/coord-summary lib coord) more))

(defn install
  "Install a library as a tool.

    spool -Ttools install io.github.clojure/tools.deps.graph '{:git/tag \"v1.0.63\"}' :as graph

  Coordinates are those of deps.edn. A tag needs no :git/sha here."
  [{:keys [as] :as args}]
  (let [lib (first (filter qualified-symbol? (keys args)))
        coord (get args lib)]
    (when-not (and lib (map? coord) as)
      (throw (ex-info "Missing required args, syntax: spool -Ttools install lib-name coord :as tool-name" (or args {}))))
    (install! lib (deps/located lib coord) as)))

(defn- newest
  "The coordinate of the newest release of LIB: a tag of its repository, if its
  name tells where that is, else the one of a Maven repository."
  [lib]
  (or (when-let [url (git/infer-git-url lib)]
        (when-let [[tag sha] (last (sort-by #(str/replace (first %) #"^v" "") version/compare-versions (git/release-tags url)))]
          {:git/tag tag :git/sha sha}))
      (deps/latest-coord (deps/user-edn) lib)))

(defn- install-newest! [lib as]
  (if-let [coord (newest lib)]
    (let [current (:coord (deps/installed-tool as))
          pinned (fn [c] (or (:git/sha c) (:mvn/version c)))]
      (if (and current (= (pinned current) (pinned coord)))
        (println (str as ":") "Skipping, newest installed" (deps/coord-summary lib coord))
        (install! lib coord as (binding [*print-namespace-maps* false] (pr-str coord)))))
    (println (str as ":") "Did not find versions for" lib)))

(defn install-latest
  "Install the newest release of a library as a tool, or of an installed tool, or
  of all of them.

    spool -Ttools install-latest :lib io.github.clojure/tools.deps.graph :as graph
    spool -Ttools install-latest :tool graph
    spool -Ttools install-latest"
  [{:keys [lib tool as] :as args}]
  (cond
    (and lib as) (install-newest! lib as)
    tool (if-let [{:keys [lib]} (deps/installed-tool tool)]
           (install-newest! lib tool)
           (throw (ex-info (str "Tool not found: " tool) {:tool tool})))
    (empty? args) (doseq [tool (deps/installed-tools)]
                    (try (install-newest! (:lib (deps/installed-tool tool)) tool)
                         (catch Exception e (println (str tool ":") "Failed:" (ex-message e)))))
    :else (throw (ex-info "Missing required args, install-latest requires either :tool or both :lib and :as" args))))

(defn list
  "Print the installed tools."
  [_]
  (let [rows (cons ["TOOL" "LIB" "TYPE" "VERSION"]
                   (for [tool (deps/installed-tools)
                         :let [{:keys [lib coord]} (deps/installed-tool tool)
                               {:keys [mvn/version git/tag git/sha local/root]} coord]]
                     [tool (str lib)
                      (cond version ":mvn" root ":local" :else ":git")
                      (or version tag (some-> sha (subs 0 7)) root)]))
        widths (for [i (range 3)] (+ 2 (apply max (map #(count (nth % i)) rows))))]
    (doseq [row rows]
      (println (str (apply str (map #(format (str "%-" %2 "s") %1) row widths)) (last row))))))

(defn show
  "Print what is known of an installed tool.

    spool -Ttools show :tool graph"
  [{:keys [tool] :as args}]
  (when (nil? tool) (throw (ex-info "Missing required arg :tool" (or args {}))))
  (if-let [{:keys [lib coord] :as info} (deps/installed-tool tool)]
    (let [{:keys [ns-default ns-aliases]} (deps/tool-usage (deps/user-edn) lib coord)]
      (binding [*print-namespace-maps* false] (pprint/pprint info))
      (println "Default namespace: " ns-default)
      (doseq [[a _] ns-aliases] (println "Namespace alias: " a)))
    (println (str "Tool not found: " tool))))

(defn remove
  "Remove an installed tool.

    spool -Ttools remove :tool graph"
  [{:keys [tool] :as args}]
  (when (nil? tool) (throw (ex-info "Missing required arg :tool" (or args {}))))
  (println (if (deps/forget-tool! tool) "Tool removed" "Tool not found or could not be removed")))
