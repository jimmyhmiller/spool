(ns grenadine.repo
  "The newest release of a Maven library, looked up through a host function map."
  (:require [clojure.string :as str]
            [grenadine.version :as version]
            [grenadine.xml :as xml]))

(defn- require-host
  [host keys]
  (doseq [key keys]
    (when-not (fn? (get host key))
      (throw (ex-info (str "Host is missing " key)
                      {:type :grenadine.repo/incomplete-host
                       :key key}))))
  host)

(defn- trim-trailing-slashes
  [value]
  (loop [value value]
    (if (and (seq value) (= \/ (nth value (dec (count value)))))
      (recur (subs value 0 (dec (count value))))
      value)))

(defn- remote-url
  [repo path]
  (str (trim-trailing-slashes
        (if (map? repo) (:url repo) repo))
       "/" path))

(defn- child-elements
  [node tag]
  (filter #(and (map? %) (= tag (:tag %))) (:content node)))

(defn- child-element
  [node tag]
  (first (child-elements node tag)))

(defn- element-text
  [node]
  (when node
    (let [value (str/trim (apply str (filter string? (:content node))))]
      (when (seq value) value))))

(defn- metadata-data
  [source]
  (let [metadata (xml/parse source)
        versioning (child-element metadata :versioning)
        release (element-text (child-element versioning :release))
        latest (element-text (child-element versioning :latest))
        versions-node (child-element versioning :versions)
        versions
        (->> (child-elements versions-node :version)
             (keep element-text)
             vec)]
    {:release release :latest latest :versions versions}))

(defn- metadata-version
  [source]
  (let [{:keys [release latest versions]} (metadata-data source)]
    (or release
        latest
        (reduce
         (fn [selected candidate]
           (if (or (nil? selected) (version/newer? candidate selected))
             candidate
             selected))
         nil
         (remove #(str/ends-with? (str/upper-case %) "-SNAPSHOT")
                 versions)))))

(defn latest-version
  "Return the latest Maven release for a group/artifact coordinate.

  Repositories are tried in order. Metadata `release` wins, followed by
  `latest`, then the highest listed non-SNAPSHOT version."
  [{:keys [group artifact] :as coords} {:keys [host repos]}]
  (require-host host [:http-get :bytes->utf8])
  (let [path (str (str/replace group "." "/")
                  "/" artifact "/maven-metadata.xml")]
    (loop [remaining repos]
      (if-let [repository (first remaining)]
        (let [url (remote-url repository path)
              response ((:http-get host) url)]
          (if (= 200 (:status response))
            (let [candidate
                  (try
                    (metadata-version ((:bytes->utf8 host) (:body response)))
                    (catch Exception error
                      (throw
                       (ex-info (str "Invalid Maven metadata for "
                                     group "/" artifact)
                                {:type :grenadine.repo/invalid-metadata
                                 :coords coords
                                 :url url}
                                error))))]
              (if candidate
                candidate
                (recur (next remaining))))
            (recur (next remaining))))
        (throw
         (ex-info (str "No Maven release found for " group "/" artifact)
                  {:type :grenadine.repo/version-not-found
                   :coords coords}))))))
