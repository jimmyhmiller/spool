(defn parse [s] (Long/parseLong s))
(println (reduce + (map parse *command-line-args*)))
