(ns spool.deps.api
  "What `spool -X:deps FUNCTION` runs. The functions and their arguments are those of
  the Clojure CLI's clojure.tools.deps.cli.api; of those, prep, mvn-pom and
  mvn-install are not here."
  (:refer-clojure :exclude [list])
  (:require [clojure.string :as str]
            [spool.deps :as deps]))

(defn- project [aliases] (deps/resolve-project "." (vec aliases) nil {:trace? true}))

(defn tree
  "Print what needs what, as -Stree does.

    spool -X:deps tree :aliases '[:test]'"
  [{:keys [aliases]}]
  (run! println (deps/dep-tree-lines (:trace (project aliases)))))

(defn list
  "Print the libraries of the project with their versions.

    spool -X:deps list :aliases '[:test]'"
  [{:keys [aliases]}]
  (doseq [[lib coord] (sort-by (comp str key) (:libs (project aliases)))]
    (println (deps/coord-summary lib coord))))

(defn aliases
  "Print the aliases that can be used here, and which deps.edn files have them."
  [_]
  (doseq [[alias sources] (sort-by (fn [[alias sources]] [(.indexOf [:root :user :project] (first sources)) (str alias)]) (deps/alias-sources "."))]
    (println alias (str "(" (str/join ", " (map name sources)) ")"))))

(defn find-versions
  "Print the newest versions of a library, or of that of an installed tool, the
  newest last. :n is how many, 8 if it is left out, or :all.

    spool -X:deps find-versions :lib org.clojure/data.csv :n 3"
  [{:keys [lib tool n] :or {n 8} :as args}]
  (let [lib (or lib
                (when tool (or (:lib (deps/installed-tool tool)) (throw (ex-info (str "Tool not found: " tool) {:tool tool}))))
                (throw (ex-info "Either :lib or :tool must be provided" (or args {}))))
        found (deps/versions-of (deps/project-edn ".") lib)]
    (binding [*print-namespace-maps* false]
      (run! prn (if (= :all n) found (take-last n found))))))

(defn git-resolve-tags
  "Print the :git/sha of each git library of ./deps.edn that has only a :git/tag."
  [_]
  (let [open (filter (fn [[_ coord]] (and (:git/tag coord) (not (:git/sha coord)))) (:deps (deps/project-edn ".")))]
    (if (empty? open)
      (println "No unresolved tags found.")
      (binding [*print-namespace-maps* false]
        (doseq [[lib coord] open]
          (println lib (pr-str (deps/located lib coord))))))))
