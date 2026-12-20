(ns host.check
  (:require [app.math :as math]
            [host.fixtures :as native]
            [host.managed :as managed]
            [clj.jvm :as jvm]
            [compat.objects]
            [compat.point])
  (:import [app.geometry Point]
           [host.fixtures Holder]
           [host Tools]
           [example Numbers Pair Chosen]
           [java.util Objects]))

(defprotocol Measure (measure [p]))
(extend-type Point Measure (measure [p] (.length p)))

(defn- thrown [f]
  (try (f) nil (catch Throwable e (class e))))

(defn check-functions []
  (assert (= 42 (native/answer)))
  (assert (nil? (ns-resolve 'host.fixtures 'helper)))
  (assert (= '([xs]) (:arglists (meta #'math/sum))))
  (assert (= "app/math.coil" (:file (meta #'math/sum))))
  (assert (= 7 (:line (meta #'math/sum))))
  (assert (= [0 1 1 2 3 5 8 13] (map math/fib (range 8))))
  (assert (= [Long/MIN_VALUE Long/MAX_VALUE] (map native/roundtrip [Long/MIN_VALUE Long/MAX_VALUE])))
  (assert (= [-128 127] (map native/narrow [-128 127])))
  (assert (= ArithmeticException (thrown #(native/narrow -129))))
  (assert (= ArithmeticException (thrown #(native/narrow 128))))
  (assert (= (float 3.25) (native/single 3.25)))
  (assert (= \Ω (native/code-unit \Ω)))
  (let [calls (atom 0)]
    (assert (nil? (native/effect #(swap! calls inc))))
    (assert (= 1 @calls)))
  (assert (= 4.0 (native/real 4)))
  (assert (= false (native/negate true)))
  (assert (= "α\u0000🙂" (native/echo "α\u0000🙂") (native/string-value "α\u0000🙂")))
  (assert (= :test/id (native/key :test/id)))
  (assert (= 7 (native/lookup-id {:test/id 7})))
  (assert (= [1 2 :three] (native/append [1 2] :three)))
  (assert (= 10 (math/sum [1 2 3 4])))
  (assert (= 42 (native/callback + 21)))
  (assert (= ClassCastException (thrown #(math/sum :invalid))))
  (assert (= ClassCastException (thrown #(native/relabel nil "bad"))))
  (assert (= ClassCastException (thrown #(math/sum [1 "bad" 2]))))
  (assert (= ClassCastException (thrown #(native/negate 0))))
  (assert (= IndexOutOfBoundsException (thrown #(native/head []))))
  (assert (= clojure.lang.ArityException (thrown #(math/fib))))
  (assert (= IllegalStateException (thrown native/fail)))
  (assert (= {:where :callback}
             (try (math/frequencies-by (fn [_] (throw (ex-info "boom" {:where :callback}))) [1 2])
                  (catch Exception e (ex-data e)))))
  (assert (= {true 2 false 1} (math/frequencies-by even? [1 2 4]))))

(defn check-classes []
  (let [p (Point. 3.0 4.0)
        ctor (.getConstructor Point (into-array Class [Double/TYPE Double/TYPE]))
        len-method (.getMethod Point "length" (make-array Class 0))
        scaled (.scale p 2.0)]
    (assert (instance? Point p))
    (assert (identical? Point/ORIGIN (.get (.getField Point "ORIGIN") nil)))
    (assert (= 0.0 (.length Point/ORIGIN)))
    (assert (= 3.0 (.-x p)))
    (assert (= Double/TYPE (.getType (.getField Point "x"))))
    (assert (= 5.0 (.length p) (measure p)))
    (assert (= 10.0 (.length scaled) (.length (.newInstance ctor (object-array [6.0 8.0])))))
    (assert (= Double/TYPE (.getReturnType len-method)))
    (assert (= 5.0 (.invoke len-method p (object-array 0))))
    (assert (= NoSuchMethodException (thrown #(.getMethod Point "scale" (into-array Class [String])))))
    (assert (= 4.0 (.getY (java.awt.Point. 3 4))))
    (assert (= 0.0 (.getX (java.awt.Point.)))))
  (let [h (Holder/of {:v [1 2 3]}) other (native/relabel h "next")]
    (System/gc)
    (assert (= {:v [1 2 3]} @h @other))
    (assert (= "data" (str h)))
    (assert (= "next" (.-label other)))
    (assert (= :ok (get {h :ok} h))))
  (assert (= 42 (.sum (Pair. 20 22))))
  (assert (= 0 @managed/initialized))
  (assert (= 0 (.sum Pair/EMPTY)))
  (assert (identical? Pair/EMPTY Pair/EMPTY))
  (assert (= 1 @managed/initialized))
  (assert (= "int" (.-label (Chosen. (int 1)))))
  (assert (= "long" (.-label (Chosen. (long 1)))))
  (assert (= "long" (.-label (Chosen. 1))))
  (assert (= "int" (.pick (Pair.) (int 1))))
  (assert (= "long" (.pick (Pair.) (long 1))))
  (assert (= "long" (.pick (Pair.) 1)))
  (let [m (.getMethod Pair "pick" (into-array Class [Integer/TYPE]))]
    (assert (= "int" (.invoke m (Pair.) (object-array [1])))))
  (assert (= 0 (.sum (Pair/zero))))
  (assert (= 20 (.-x (Pair. 20 22)))))

(defn check-jvm []
  (assert (= -1 (Long/compare Long/MIN_VALUE Long/MAX_VALUE)))
  (assert (= 255 (Byte/compare 127 -128)))
  (assert (some #(and (= "compare" (:name %)) (= "(JJ)I" (:descriptor %))) (jvm/members Long)))
  (assert (Objects/isNull nil))
  (assert (not (Objects/isNull false)))
  (assert (= 2 (Objects/checkFromToIndex (int 2) (int 4) (int 6))))
  (assert (= 3000000000 (Objects/checkFromToIndex 3000000000 3000000000 3000000000)))
  (assert (= IndexOutOfBoundsException (thrown #(Objects/checkFromToIndex 0 5 4))))
  (assert (= "other" Numbers/NAME))
  (assert (= 42 Tools/LIMIT (Numbers/twice 21)))
  (assert (= "tools" Tools/LABEL))
  (assert (= 42 (.get (.getField Tools "LIMIT") nil)))
  (assert (= CharSequence (.getType (.getField Tools "LABEL"))))
  (assert (some #(and (= "x" (:name %)) (= :instance-field (:kind %)) (= "D" (:descriptor %))) (jvm/members Point)))
  (assert (= "25" (Long/toString 25)))
  (assert (= "19" (Long/toString 25 16)))
  (assert (= "123" (Long/toString 1 2 3)))
  (assert (= "bc" (.substring "abc" 1)))
  (assert (= "abc123" (.substring "abc" 1 2 3)))
  (assert (= "hihi" (Numbers/twice "hi")))
  (assert (= "xx" (.twice "x")))
  (assert (= 2 (.nativeSize "é")))
  (assert (= "long" (Tools/pick 8)))
  (assert (= "double" (Tools/pick 1.0)))
  (assert (= "string" (Tools/pick "s")))
  (assert (= ["string" "long" "double"] (map #(Tools/pick %) ["s" 1 1.0])))
  (assert (= "hello" (Tools/identity "hello")))
  (assert (nil? (Tools/identity nil)))
  (let [m (.getMethod Tools "pick" (into-array Class [Long/TYPE]))]
    (assert (= String (.getReturnType m)))
    (assert (= "long" (.invoke m nil (object-array [23]))))))

(defn check-threads []
  (let [xs (vec (range 1000)) expected (frequencies (map #(mod % 31) xs))
        fs (doall (for [_ (range 4)]
                    (future (dotimes [_ 8]
                              (System/gc)
                              (assert (= expected (math/frequencies-by #(mod % 31) xs))))
                            :ok)))]
    (assert (every? #(= :ok @%) fs))))

(defn -main [& _]
  (check-functions)
  (check-classes)
  (check-jvm)
  (check-threads)
  (shutdown-agents)
  (println "Coil host OK"))
