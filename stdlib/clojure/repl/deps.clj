;   Copyright (c) Rich Hickey. All rights reserved.
;   The use and distribution terms for this software are covered by the
;   Eclipse Public License 1.0 (http://opensource.org/licenses/eclipse-1.0.php)
;   which can be found in the file epl-v10.html at the root of this distribution.
;   By using this software in any fashion, you are agreeing to be bound by
;   the terms of this license.
;   You must not remove this notice, or any other, from this software.

; Changed for Spool: its own resolver finds and downloads the libraries, and not
; the Clojure CLI in a process of its own. The interface is that of Clojure.

(ns clojure.repl.deps
  "clojure.repl.deps provides facilities for dynamically modifying the available
  libraries in the runtime when running at the REPL, without restarting"
  (:require
   [clojure.java.basis :as basis]
   [clojure.java.basis.impl :as basis-impl]))

(defn- deps
  "The function NAME of the resolver, which loads only when it is needed."
  [name]
  (requiring-resolve (symbol "spool.deps" name)))

(defn- reload-data-readers! []
  (spool.host/add-data-readers!)
  (when (thread-bound? #'*data-readers*)
    (set! *data-readers* (merge (.getRawRoot #'*data-readers*) *data-readers*))))

(defn add-libs
  "Given lib-coords, a map of lib to coord, will resolve all transitive deps for the libs
  together and add them to the repl classpath, unlike separate calls to add-lib."
  {:added "1.12"}
  [lib-coords]
  (when-not *repl* (throw (RuntimeException. "add-libs is only available at the REPL")))
  (let [{:keys [libs] :as current} (basis/current-basis)
        lib-coords (into {} (remove #(contains? libs (key %))) lib-coords)]
    (when-not (empty? lib-coords)
      (let [added ((deps "add-libs") current lib-coords)]
        (basis-impl/update-basis! update :libs merge added)
        (reload-data-readers!)
        (not-empty (vec (sort (keys added))))))))

(defn add-lib
  "Given a lib that is not yet on the repl classpath, make it available by
  downloading the library if necessary and adding it to the classloader.
  Libs already on the classpath are not updated.

   lib - symbol identifying a library, for Maven: groupId/artifactId
   coord - optional map of location information specific to the procurer,
           or latest if not supplied

  Returns coll of libs loaded, including transitive (or nil if none).

  For info on libs, coords, and versions, see:
   https://clojure.org/reference/deps_and_cli"
  {:added "1.12"}
  ([lib coord]
   (add-libs {lib coord}))
  ([lib]
   (if-let [coord ((deps "latest-coord") (basis/current-basis) lib)]
     (add-libs {lib coord})
     (throw (ex-info (str "No version found for lib " lib) {})))))

(defn sync-deps
  "Calls add-libs with any libs present in deps.edn but not yet present on the classpath.

    :aliases - coll of alias keywords to use during the sync"
  {:added "1.12"}
  [& {:as opts}]
  (add-libs ((deps "project-libs") (basis/current-basis) (:aliases opts))))
