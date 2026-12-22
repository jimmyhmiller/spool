(ns shapes.install
  "Provides org.shapes.Point and org.shapes.Side, as an add-on library of Jolt
  provides Java classes."
  (:require [spool.host :as host]
            [shapes.util :as u]))

(defn point [x y]
  (-> (host/tagged-table :shapes/point) (host/ref-put! :x x) (host/ref-put! :y y)))
(defn point? [p] (and (host/table? p) (= :shapes/point (host/ref-get p :spool/type))))
(defn- x [p] (host/ref-get p :x))
(defn- y [p] (host/ref-get p :y))

(doseq [n ["Point" "org.shapes.Point"]]
  (__register-class-ctor! n (fn ([] (point 0 0)) ([x y] (point x y))))
  (__register-class-statics! n {"ORIGIN" (point 0 0) "of" point "parse" (fn [s] (apply point (u/numbers s)))}))
(__register-class-methods! :shapes/point
  {"getX" x "getY" y
   "plus" (fn [a b] (point (+ (x a) (x b)) (+ (y a) (y b))))
   "toString" (fn [p] (str "(" (x p) "," (y p) ")"))
   "move" (fn [p dx] (host/ref-put! p :x (+ (x p) dx)))})
(__register-class! point? (fn [_] "org.shapes.Point") (fn [_] ["org.shapes.Point" "java.lang.Comparable" "java.lang.Object"]))
(__register-eq! (fn [a b] (or (point? a) (point? b)))
                (fn [a b] (and (point? a) (point? b) (= [(x a) (y a)] [(x b) (y b)]))))
(__register-hash! point? (fn [p] (hash [(x p) (y p)])))
(__register-compare! (fn [a b] (and (point? a) (point? b))) (fn [a b] (compare [(x a) (y a)] [(x b) (y b)])))

(def sides (vec (for [n ["LEFT" "RIGHT"]] (host/ref-put! (host/tagged-table :shapes/side) :name n))))
(defn side? [s] (and (host/table? s) (= :shapes/side (host/ref-get s :spool/type))))
(__register-class! side? (fn [_] "org.shapes.Side") (fn [_] ["org.shapes.Side" "java.lang.Enum" "java.lang.Object"]))
(host/register-enum! "org.shapes.Side" (map (fn [s] [(host/ref-get s :name) s]) sides))

(host/extend-class! "java.util.Random" {:methods {"nextPoint" (fn [r] (point 1 2))}})
