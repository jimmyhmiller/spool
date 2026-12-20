;; HoneySQL 2.7.1437. The queries are the ones in Jolt's
;; ci/pgo-workloads/honeysql, with varying parameters instead of rand-int.
(ns apps.honeysql
  (:refer-clojure :exclude [group-by])
  (:require [apps.harness :as h]
            [honey.sql :as sql]
            [honey.sql.helpers
             :refer [select-distinct from join left-join right-join where
                     group-by having order-by limit offset]]))

(def big
  (-> (select-distinct :f.* :b.baz :c.quux [:b.bla "bla-bla"]
                       [[:now]] [[:raw "@x := 10"]])
      (from [:foo :f] [:baz :b])
      (join :draq [:= :f.b :draq.x]
            :eldr [:= :f.e :eldr.t])
      (left-join [:clod :c] [:= :f.a :c.d])
      (right-join :bock [:= :bock.z :c.e])
      (where [:or
              [:and [:= :f.a "bort"] [:not= :b.baz [:param :param1]]]
              [:and [:< 1 2] [:< 2 3]]
              [:in :f.e [1 [:param :param2] 3]]
              [:between :f.e 10 20]])
      (group-by :f.a :c.e)
      (having [:< 0 :f.e])
      (order-by [:b.baz :desc] :c.quux [:f.a :nulls-first])
      (limit 50)
      (offset 10)))

(defn queries [n]
  (loop [i 0 size 0]
    (if (< i n)
      (let [a (sql/format {:select [:*] :from [:table] :where [:= :id (rem i 10)]})
            b (sql/format big {:params {:param1 "gabba" :param2 (rem i 10)}})]
        (recur (inc i) (+ size (count (first a)) (count (first b)) (count a) (count b)
                          (peek a))))
      size)))

(defn -main [& args]
  (println "sql:" (pr-str (sql/format big {:params {:param1 "gabba" :param2 2}})))
  (h/run "honeysql" (h/secs args 0 20) (h/secs args 1 10) #(queries 500)))
