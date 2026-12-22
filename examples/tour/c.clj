;; C from Clojure, without a wrapper library or a build step.
;;
;; SQLite is part of macOS, and of most Linux systems. These few declarations are all it takes to use it.
;;
;;     bin/spool examples/tour/c.clj
(ns c
  (:require [spool.ffi :as ffi]))

(ffi/load-library {:darwin "libsqlite3.dylib" :linux "libsqlite3.so.0"})
(ffi/defcfn open* "sqlite3_open" [:string :pointer] :int)
(ffi/defcfn close* "sqlite3_close" [:pointer] :int)
(ffi/defcfn prepare* "sqlite3_prepare_v2" [:pointer :string :int :pointer :pointer] :int)
(ffi/defcfn step* "sqlite3_step" [:pointer] :int)
(ffi/defcfn finalize* "sqlite3_finalize" [:pointer] :int)
(ffi/defcfn column-count "sqlite3_column_count" [:pointer] :int)
(ffi/defcfn column-name "sqlite3_column_name" [:pointer :int] :string)
(ffi/defcfn column-text "sqlite3_column_text" [:pointer :int] :string)
(ffi/defcfn message "sqlite3_errmsg" [:pointer] :string)

(defn- check [db code]
  (when-not (zero? code) (throw (ex-info (message db) {:code code}))))

(defn query "The rows that a statement gives, as maps." [db sql]
  (with-open [arena (ffi/confined-arena)]
    (let [out (ffi/alloc arena :pointer)
          _ (check db (prepare* db sql -1 out ffi/null))
          statement (ffi/read out :pointer)]
      (try
        (let [columns (mapv #(keyword (column-name statement %)) (range (column-count statement)))]
          (loop [rows []]
            (case (long (step* statement))
              100 (recur (conj rows (zipmap columns (map #(column-text statement %) (range)))))
              101 rows
              (throw (ex-info (message db) {:sql sql})))))
        (finally (finalize* statement))))))

(defn open [path]
  (with-open [arena (ffi/confined-arena)]
    (let [out (ffi/alloc arena :pointer) code (open* path out) db (ffi/read out :pointer)]
      (check db code)
      db)))

(let [db (open ":memory:")]
  (try
    (query db "create table planets (name text, moons integer)")
    (query db "insert into planets values ('Earth', 1), ('Mars', 2), ('Jupiter', 95)")
    (run! println (query db "select name, moons from planets where moons > 1 order by moons desc"))
    (println (try (query db "select * from stars") (catch Exception e (ex-message e))))
    (finally (close* db))))
