; Java classes that a library provides in Clojure. Nothing requires the
; namespaces that install them: the first reference to a class does.
(ns host-classes
  (:require [spool.host :as host])
  (:import (org.shapes Point Side)
           (java.time LocalDate Month Instant Duration)))

(defmacro thrown [kind form]
  `(try ~form (throw (ex-info "Nothing thrown" {:form '~form}))
     (catch ~kind e# (ex-message e#))))
(defn check [expected actual]
  (when-not (= expected actual) (throw (ex-info "Mismatch" {:expected expected :actual actual}))))
(defmacro origin [] (str (Point/parse "5,6")))

; members, constructors and fields
(check "(5,6)" (origin))
(check "(1,2)" (str (Point/of 1 2)))
(check "(3,4)" (str (Point. 3 4)))
(check "(0,0)" (str (new org.shapes.Point)))
(check "(0,0)" (str Point/ORIGIN))
(check [1 2] (let [p (Point/parse "1,2")] [(.getX p) (.getY p)]))
(check "(4,6)" (str (.plus (Point. 1 2) (Point. 3 4))))
(check "(9,2)" (let [p (Point. 1 2)] (.move p 8) (.toString p)))
(check "Unknown static member org.shapes.Point.nope" (thrown UnsupportedOperationException (eval '(org.shapes.Point/nope 1))))
(check "No matching method nope found taking 1 args for class org.shapes.Point" (thrown IllegalArgumentException (.nope (Point.) 1)))

; class, equality, hashing and order
(check "org.shapes.Point" (.getName (class (Point.))))
(check [true true true false false]
       [(instance? Point (Point.)) (instance? Comparable (Point.)) (instance? Object (Point.))
        (instance? Number (Point.)) (instance? Point 1)])
(check true (= (Point. 1 2) (Point. 1 2)))
(check false (= (Point. 1 2) (Point. 2 1)))
(check false (= (Point. 1 2) [1 2]))
(check :found (get {(Point. 1 2) :found} (Point. 1 2)))
(check 2 (count (hash-set (Point. 1 2) (Point. 1 2) (Point. 3 4))))
(check ["(1,2)" "(1,3)" "(2,0)"] (mapv str (sort [(Point. 2 0) (Point. 1 3) (Point. 1 2)])))
(check [1 2 :default] (mapv (fn [x] (cond (instance? Point x) (.getX x) (number? x) x :else :default)) [(Point. 1 5) 2 "s"]))
(defprotocol Area (area [x]))
(extend-protocol Area Point (area [p] (* (.getX p) (.getY p))) Object (area [_] :none))
(check [12 :none] [(area (Point. 3 4)) (area "x")])

; enums
(check ["LEFT" 1 true] [(.name Side/LEFT) (.ordinal Side/RIGHT) (identical? Side/LEFT (Side/valueOf "LEFT"))])
(check ["LEFT" "RIGHT"] (mapv str (Side/values)))
(check -1 (compare Side/LEFT Side/RIGHT))
(check "No enum constant org.shapes.Side.UP" (thrown IllegalArgumentException (Side/valueOf "UP")))

; a method that a class of the runtime lacks
(check "(1,2)" (str (.nextPoint (java.util.Random.))))

; A library that fails to load says so, and why. An executable contains the
; libraries that it refers to, and not this one.
(when (.exists (java.io.File. "lib/shapes/broken.clj"))
  (check "cannot install" (thrown Exception (eval (read-string "(org.shapes.Broken/x)"))))
  (check true (boolean (re-find #"failed to load .*cannot install" (thrown UnsupportedOperationException (eval (read-string "(org.shapes.Broken/x)")))))))
(check true (boolean (re-find #"neither this runtime nor a dependency provides it" (thrown UnsupportedOperationException (eval '(org.shapes.Missing/x))))))

; The runtime's own values never ask the functions of a library.
(check true (boolean (re-find #"matches a value of the runtime" (thrown IllegalArgumentException (__register-hash! number? hash)))))

; extension points
(host/register-extension-point! ::units {:key :string :root "" :fields {:name :string :scale :double} :default {:name "none" :scale 1.0}
                                         :fallback :strict :parent "-" :hint "See shapes."})
(host/register-extension! ::units "m" {:name "metre"})
(check {:name "metre" :scale 1.0} (host/extension-value ::units "m"))
(check {:name "metre" :scale 1.0} (host/extension-value ::units "m-x-y"))
(check {:name "none" :scale 1.0} (host/extension-value ::units ""))
(check [true false] [(host/extension-has? ::units "m-x") (host/extension-has? ::units "k")])
(check true (boolean (re-find #"provider for key \"k\"" (thrown IllegalArgumentException (host/extension-value ::units "k")))))
(check true (boolean (re-find #"has unknown field :size" (thrown IllegalArgumentException (host/register-extension! ::units "k" {:size 1})))))

; java.time is such a library, which comes with the runtime
(check "2024-03-01" (str (.plusDays (LocalDate/of 2024 2 28) 2)))
(check [true -1] [(= (LocalDate/parse "2024-01-02") (LocalDate/of 2024 1 2)) (compare (LocalDate/of 2024 1 2) (LocalDate/of 2024 1 3))])
(check ["MARCH" 2] [(.name Month/MARCH) (.ordinal Month/MARCH)])
(check "PT1H30M" (str (Duration/ofMinutes 90)))
(check [5 true "1970-01-01T00:00:00.005Z"] [(inst-ms (Instant/ofEpochMilli 5)) (inst? (Instant/now)) (str (.toInstant (java.util.Date. 5)))])
(check [-18000 -14400 32400 0 nil] [(host/tz-offset-seconds "America/New_York" 1700000000) (host/tz-offset-seconds "America/New_York" 4115000000)
                                    (host/tz-offset-seconds "Asia/Tokyo" 1700000000) (host/tz-offset-seconds "UTC" 0) (host/tz-offset-seconds "No/Zone" 0)])

; A call site remembers a static method until it is registered again.
(defn twice [n] (org.shapes.Sizes/twice n))
(__register-class-statics! "org.shapes.Sizes" {"twice" (fn [n] (+ n n)) "UNIT" 1})
(defn again [n] (org.shapes.Sizes/twice n))
(defn unit [] org.shapes.Sizes/UNIT)
(check [[2 4 6] [2 4 6] 1 1] [(mapv twice [1 2 3]) (mapv again [1 2 3]) (unit) (unit)])
(__register-class-statics! "org.shapes.Sizes" {"twice" (fn [n] (if (neg? n) (throw (ex-info "negative" {:n n})) (* 20 n))) "UNIT" 2})
(check [[20 40] [20 40] 2] [(mapv twice [1 2]) (mapv again [1 2]) (unit)])
(check ["negative" "negative"] [(thrown Exception (again -1)) (thrown Exception (again -1))])
(check true (= :arity (try (apply (fn [f] (f)) [(fn [] (org.shapes.Sizes/twice))]) (catch clojure.lang.ArityException e :arity))))

; Many threads can be the first to refer to a class.
(check #{"(1,1)"} (set (map deref (mapv (fn [_] (future (str (.plus (Point/of 1 0) (Point/of 0 1))))) (range 32)))))
(println "Host classes OK")
