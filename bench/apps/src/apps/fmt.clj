;; standard-clojure-style formatting real source files from disk.
(ns apps.fmt
  (:require [apps.harness :as h]
            [clojure.string :as str]
            [standard-clojure-style.core :as style]))

(defn -main [& [corpus warm secs]]
  (let [files (str/split-lines (str/trim (slurp corpus)))
        texts (mapv slurp files)
        fmt (fn [text]
              (let [r (style/format text)]
                (if (= "success" (:status r)) (:out r) (str "error: " (:reason r)))))
        outs (mapv fmt texts)]
    (println "input:" (count texts) "files" (reduce + (map count texts)) "chars"
             (count (filter #(str/starts-with? % "error: ") outs)) "errors")
    (doseq [[f o] (map vector files outs)]
      (println "file:" (last (str/split f #"/")) (pr-str (h/checksum o))))
    (h/run "format" (if warm (Double/parseDouble warm) 20) (if secs (Double/parseDouble secs) 10)
           #(reduce (fn [n t] (+ n (count (fmt t)))) 0 texts))))
