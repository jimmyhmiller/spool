(ns spool.java.difflib
  "difflib.DiffUtils of java-diff-utils 1.3, as far as cljfmt uses it. Tools
  carry copies of it in packages of their own."
  (:require [spool.java :refer [defstatics!]]))

;; A node is the place [i j] up to which a path has come, with the one before.
;; The nodes after a snake, a run of equal lines, have :snake true.
(defn- previous-snake [node]
  (cond (nil? node) nil
        (or (neg? (:i node)) (neg? (:j node))) nil
        (and (not (:snake node)) (:prev node)) (recur (:prev node))
        :else node))

(defn- path
  "The shortest edit path between two vectors, after Myers."
  [a b]
  (let [n (count a) m (count b) limit (+ n m 1)]
    (loop [d 0 diagonals {1 {:i 0 :j -1 :snake true}}]
      (let [r (loop [k (- d) ds diagonals]
                (if (> k d) ds
                  (let [lower (ds (dec k)) upper (ds (inc k))
                        down (or (= k (- d)) (and (not= k d) (< (:i lower) (:i upper))))
                        prev (if down upper lower)
                        i (if down (:i prev) (inc (:i prev))) j (- i k)
                        end (loop [i i] (if (and (< i n) (< (- i k) m) (= (nth a i) (nth b (- i k)))) (recur (inc i)) i))
                        node {:i i :j j :prev (previous-snake prev)}
                        node (if (> end i) {:i end :j (- end k) :snake true :prev node} node)]
                    (if (and (>= end n) (>= (- end k) m)) (reduced node)
                      (recur (+ k 2) (assoc ds k node))))))]
        (cond (reduced? r) @r
              (< (inc d) limit) (recur (inc d) r)
              :else (throw (IllegalStateException. "could not find a diff path")))))))

(defn- deltas [a b]
  (loop [node (path a b) found ()]
    (let [node (if (:snake node) (:prev node) node) prev (:prev node)]
      (if (and prev (>= (:j prev) 0))
        (recur prev (cons {:at (:i prev) :to (:j prev) :old (subvec a (:i prev) (:i node)) :new (subvec b (:j prev) (:j node))} found))
        (vec found)))))

(defn- hunk [lines ds context]
  (let [same (fn [from to] (map #(str " " (nth lines %)) (range from to)))
        end #(+ (:at %) (count (:old %)))
        text #(concat (map (partial str "-") (:old %)) (map (partial str "+") (:new %)))
        body (vec (concat (same (max 0 (- (:at (first ds)) context)) (:at (first ds)))
                          (mapcat (fn [d next] (concat (text d) (when next (same (end d) (:at next))))) ds (concat (rest ds) [nil]))
                          (same (end (peek ds)) (min (count lines) (+ (end (peek ds)) context)))))
        size (fn [sign] (count (remove #(= sign (first %)) body)))]
    (cons (str "@@ -" (max 1 (- (inc (:at (first ds))) context)) "," (size \+)
               " +" (max 1 (- (inc (:to (first ds))) context)) "," (size \-) " @@")
          body)))

(defn- unified [from to lines patch context]
  (java.util.ArrayList.
    (if (empty? patch) []
      (let [near? (fn [a b] (>= (+ (:at a) (count (:old a)) context) (- (:at b) context)))
            groups (reduce (fn [gs d] (if (and (seq gs) (near? (peek (peek gs)) d)) (conj (pop gs) (conj (peek gs) d)) (conj gs [d]))) [] patch)]
        (into [(str "--- " from) (str "+++ " to)] (mapcat #(hunk (vec lines) % context)) groups)))))

(defstatics! "DiffUtils"
  {"diff" (fn [a b] (deltas (vec a) (vec b)))
   "generateUnifiedDiff" unified})
