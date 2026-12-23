;; Interfaces that a program makes, with the types in their signatures.
(ns definterface (:import [java.util UUID]))
(defmacro check [label expected form] `(let [v# ~form] (when-not (= ~expected v#) (throw (ex-info (str ~label " " (pr-str v#)) {})))))
(defn message [f] (try (f) :nothing (catch Throwable e [(class e) (ex-message e)])))
(defn listed [^Class c names] (sort (filter #(re-find (re-pattern (str "\\.(" names ")\\(")) %) (map str (.getMethods c)))))

(def made (definterface Going
            (^long go [^String s])
            (^UUID/1 ids [^bytes b ^int/2 grid])
            (^void stopNow [])
            (stay [x])
            (stay [x ^int n])))
(check "class" [true Going "definterface.Going"] [(.isInterface Going) made (.getName Going)])
(check "signatures"
       ["public abstract java.lang.Object definterface.Going.stay(java.lang.Object)"
        "public abstract java.lang.Object definterface.Going.stay(java.lang.Object,int)"
        "public abstract java.util.UUID[] definterface.Going.ids(byte[],int[][])"
        "public abstract long definterface.Going.go(java.lang.String)"
        "public abstract void definterface.Going.stopNow()"]
       (listed Going "go|ids|stopNow|stay"))
(let [m (first (filter #(= "go" (.getName %)) (.getMethods Going)))]
  (check "types" [Long/TYPE [String]] [(.getReturnType m) (vec (.getParameterTypes m))]))

(check "a class of Java" "public java.lang.String[] java.lang.String.split(java.lang.String)"
       (first (filter #(re-find #"split\(java.lang.String\)" %) (map #(.replace (str %) "public final" "public") (.getMethods String)))))

(deftype Walker [] Going (go [_ s] (count s)) (stay [_ x] x))
(check "implemented" [3 :x] [(.go (Walker.) "abc") (.stay (Walker.) :x)])
(check "its methods" ["public java.lang.Object definterface.Walker.stay(java.lang.Object)" "public long definterface.Walker.go(java.lang.String)"]
       (filter #(re-find #"Walker" %) (listed Walker "go|stay")))
(check "abstract" [AbstractMethodError
                   "Receiver class definterface.Walker does not define or inherit an implementation of the resolved method 'abstract void stopNow()' of interface definterface.Going."]
       (message #(.stopNow ^Going (Walker.))))
(check "unknown method" "Can't define method not in interfaces: fly"
       (try (eval '(deftype definterface-Bird [] definterface.Going (fly [_] 1))) :nothing
            (catch Throwable e (ex-message (or (ex-cause e) e)))))

(gen-interface :name definterface.made.Named :methods [[label [] String] [rename [String longs] "[I"]])
(gen-interface :name definterface.made.Both :extends [definterface.made.Named java.lang.Runnable] :methods [[both [] void]])
(import '[definterface.made Named Both])
(check "gen-interface" ["public abstract int[] definterface.made.Named.rename(java.lang.String,long[])"
                        "public abstract java.lang.String definterface.made.Named.label()"]
       (listed Named "label|rename"))
(check "extends" [true true #{Named Runnable}] [(isa? Both Named) (isa? Both Runnable) (set (.getInterfaces Both))])
(check "inherits" ["public abstract java.lang.String definterface.made.Named.label()" "public abstract void definterface.made.Both.both()"
                   "public abstract void java.lang.Runnable.run()"]
       (listed Both "label|both|run"))
(let [b (reify Both (label [_] "b") (run [_] nil) (both [_] nil))]
  (check "reified" ["b" true true] [(.label ^Named b) (instance? Named b) (instance? Runnable b)]))
(check "dash" "Interface methods must not contain '-'"
       (try (macroexpand-1 '(gen-interface :name definterface.made.Dash :methods [[a-b [] void]])) :nothing
            (catch Throwable e (ex-message (or (ex-cause e) e)))))
(println "Definterface OK")
