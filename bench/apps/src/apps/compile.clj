;; Compile and load HoneySQL's main namespace from source with the
;; runtime's own compiler. This is each runtime's own compiler: Clojure's is
;; Java, so the same program cannot run on all three.
(ns apps.compile
  (:require [apps.harness :as h]
            [honey.sql :as sql]))

(defn -main [& [file warm secs]]
  (h/run "compile" (if warm (Double/parseDouble warm) 20) (if secs (Double/parseDouble secs) 10)
         (fn []
           (load-file file)
           ((resolve 'honey.sql/format) {:select [:a] :from [:t] :where [:= :id 7]}))))
