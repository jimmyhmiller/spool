(ns spool.ide.clojuredocs
  "The examples, notes and related vars of ClojureDocs. They are downloaded when
  they are first asked for, and kept in the user's cache directory."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str])
  (:import (java.io File)
           (java.net HttpURLConnection URL)))

(def default-url
  "The whole of ClojureDocs, which the project clojuredocs-export-edn updates."
  "https://github.com/clojure-emacs/clojuredocs-export-edn/raw/master/exports/export.compact.edn")

(defn- ^File cache-file []
  (io/file (or (not-empty (System/getenv "XDG_CACHE_HOME")) (io/file (System/getProperty "user.home") ".cache")) "spool" "clojuredocs.edn"))

(defn- download ^String [url]
  (if-not (re-find #"^https?:" url) (slurp url)
    (let [^HttpURLConnection c (.openConnection (URL. url))]
      (.setConnectTimeout c 5000) (.setReadTimeout c 20000)
      (when-not (= 200 (.getResponseCode c)) (throw (ex-info (str "ClojureDocs: the answer of " url " was " (.getResponseCode c)) {:url url})))
      (slurp (.getInputStream c)))))

(def ^:private docs (atom nil))
(defn update!
  "Download the docs, and use them from now on."
  ([] (update! default-url))
  ([url]
   (let [text (download url) read-docs (edn/read-string text) file (cache-file)]
     (when-not (map? read-docs) (throw (ex-info (str "ClojureDocs: " url " has no map of vars") {:url url})))
     (.mkdirs (.getParentFile file))
     ;; Another process never sees half of the file.
     (let [part (File/createTempFile "clojuredocs" ".edn" (.getParentFile file))]
       (spit part text)
       (.renameTo part file))
     (reset! docs read-docs)
     nil)))
(defn- all-docs []
  (or @docs
      (locking docs
        (or @docs
            (let [file (cache-file)]
              (if (.isFile file) (reset! docs (edn/read-string (slurp file))) (do (update!) @docs)))))))

(defn lookup
  "What ClojureDocs has about a symbol as it is seen in a namespace, or nil: a map with
  :doc, :arglists, :examples, :notes, :see-alsos and others."
  [ns sym]
  (let [sym (symbol sym)
        full (if (special-symbol? sym) (str "clojure.core/" sym)
               (when-let [v (try (ns-resolve (or (find-ns (symbol ns)) 'user) sym) (catch Exception _ nil))]
                 (when (var? v) (subs (str v) 2))))]
    (when full (get (all-docs) (keyword full)))))

(defn examples
  "Print the examples for a symbol: (examples 'reduce)"
  [sym]
  (if-let [{:keys [examples see-alsos]} (lookup (ns-name *ns*) sym)]
    (do (doseq [[n e] (map-indexed vector examples)]
          (println (str ";; " (inc n) " of " (count examples))) (println (str/trim (str (if (map? e) (:body e) e)))) (newline))
        (when (seq see-alsos) (println ";; See also:" (str/join " " (map #(subs (str %) 1) see-alsos)))))
    (println "ClojureDocs has nothing about" (str sym))))
