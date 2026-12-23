;; What the abstract collections of clojure.lang give a proxy of them, and bean, which is
;; such a proxy. A method that needs the whole collection asks one of ours with the same
;; elements, so that equality, hashes and order are the same as everywhere.

(defn- refuse-change [& _] (throw (UnsupportedOperationException.)))

(def ^:private function-methods
  {"applyTo" (fn [f args] (clojure.lang.Reflector/invokeInstanceMethod f "invoke" (to-array args)))
   "call" (fn [f] (f))
   "run" (fn [f] (f) nil)})

(defn- arity-error [f n]
  (throw (clojure.lang.ArityException. n (.getName (class f)))))

(defn- delegates
  "Methods by these names that call the one of what (convert this) is."
  [convert names]
  (into {} (map (fn [n] [n (fn [this & args] (clojure.lang.Reflector/invokeInstanceMethod (convert this) n (to-array args)))])) names))

(defn- common [convert]
  (merge function-methods
         {"equiv" (fn [this x] (= (convert this) x))
          "equals" (fn [this x] (or (identical? this x) (.equals ^Object (convert this) x)))
          "hasheq" (fn [this] (hash (convert this)))
          "hashCode" (fn [this] (.hashCode ^Object (convert this)))
          "toString" (fn [this] (str (convert this)))
          "size" (fn [this] (count this))
          "isEmpty" (fn [this] (nil? (seq this)))}
         (into {} (map (fn [n] [n refuse-change])) ["add" "addAll" "clear" "put" "putAll" "remove" "removeAll" "retainAll" "set"])))

(let [entries (fn [this] (into {} (seq this)))]
  (spool.host/base-methods! "clojure.lang.APersistentMap"
    (merge (common entries)
           (delegates entries ["entrySet" "keySet" "values" "containsValue" "forEach"])
           {"cons" (fn [this x]
                     (cond (map-entry? x) (assoc this (key x) (val x))
                           (vector? x) (if (= 2 (count x)) (assoc this (nth x 0) (nth x 1))
                                           (throw (IllegalArgumentException. "Vector arg to map conj must be a pair")))
                           :else (reduce (fn [m e] (assoc m (key e) (val e))) this x)))
            "get" (fn [this k] (get this k))
            "getOrDefault" (fn [this k default] (get this k default))
            "invoke" (fn ([this] (arity-error this 0))
                         ([this k] (get this k))
                         ([this k default] (get this k default))
                         ([this _ _ & more] (arity-error this (+ 2 (count more)))))})))

;; For the maps that libraries define, which call these from their own methods.
(__register-class-statics! "clojure.lang.APersistentMap"
  {"mapEquals" (fn [m x]
                 (or (identical? m x)
                     (and (instance? java.util.Map x)
                          (= (.size ^java.util.Map x) (count m))
                          (every? (fn [e] (and (.containsKey ^java.util.Map x (key e))
                                               (clojure.lang.Util/equals (val e) (.get ^java.util.Map x (key e)))))
                                  m))))
   "mapHash" (fn [m]
               (unchecked-int (reduce (fn [h e] (unchecked-add (long h) (long (bit-xor (clojure.lang.Util/hash (key e)) (clojure.lang.Util/hash (val e))))))
                                      0 m)))
   "mapHasheq" (fn [m] (hash-unordered-coll m))})

(let [items (fn [this] (into [] (map #(nth this %)) (range (count this))))
      of-vectors
    (merge (common items)
           (delegates items ["seq" "rseq" "iterator" "listIterator" "subList" "toArray" "contains" "containsAll" "indexOf"
                             "lastIndexOf" "compareTo" "forEach"])
           {"length" (fn [this] (count this))
            "get" (fn [this i] (nth this i))
            "nth" (fn [this i default] (if (< -1 i (count this)) (nth this i) default))
            "peek" (fn [this] (let [n (count this)] (when (pos? n) (nth this (dec n)))))
            "containsKey" (fn [this k] (and (integer? k) (< -1 k (count this))))
            "entryAt" (fn [this k] (when (and (integer? k) (< -1 k (count this))) (clojure.lang.MapEntry/create k (nth this k))))
            "assoc" (fn [this k v]
                      (if (integer? k) (.assocN ^clojure.lang.IPersistentVector this (int k) v)
                          (throw (IllegalArgumentException. "Key must be integer"))))
            "valAt" (fn ([this k] (when (and (integer? k) (< -1 k (count this))) (nth this k)))
                        ([this k default] (if (and (integer? k) (< -1 k (count this))) (nth this k) default)))
            "invoke" (fn ([this] (arity-error this 0))
                         ([this k] (if (integer? k) (nth this k) (throw (IllegalArgumentException. "Key must be integer"))))
                         ([this _ & more] (arity-error this (inc (count more)))))})]
  (spool.host/base-methods! "clojure.lang.APersistentVector" of-vectors)
  ;; Libraries extend it to find out the value when it is asked for.
  (spool.host/base-methods! "clojure.lang.MapEntry"
    (let [state (fn [e] (spool.host/proxy-arguments e))
          entry (fn [^clojure.lang.IMapEntry e] [(.key e) (.val e)])]
      (assoc of-vectors
        "<init>" (fn [_ _ _])
        "key" (fn [e] (nth (state e) 0)) "val" (fn [e] (nth (state e) 1))
        "getKey" (fn [^clojure.lang.IMapEntry e] (.key e)) "getValue" (fn [^clojure.lang.IMapEntry e] (.val e))
        "setValue" refuse-change
        "count" (fn [_] 2)
        "nth" (fn ([e i] (nth (entry e) i)) ([e i default] (nth (entry e) i default)))
        "cons" (fn [e x] (conj (entry e) x)) "assocN" (fn [e i x] (assoc (entry e) i x))
        "pop" (fn [e] (pop (entry e))) "empty" (fn [_] nil)))))

(let [items (fn [this] (lazy-seq (cons (.first ^clojure.lang.ISeq this) (.next ^clojure.lang.ISeq this))))]
  (spool.host/base-methods! "clojure.lang.ASeq"
    (merge (apply dissoc (common items) (keys function-methods))
           (delegates items ["iterator" "listIterator" "subList" "toArray" "contains" "containsAll" "indexOf" "lastIndexOf" "get" "forEach"])
           {"seq" (fn [this] this)
            "more" (fn [this] (or (.next ^clojure.lang.ISeq this) ()))
            "cons" (fn [this x] (clojure.lang.Cons. x this))
            "count" (fn [this] (loop [n 1 s (.next ^clojure.lang.ISeq this)] (if s (recur (inc n) (next s)) n)))
            "empty" (fn [_] ())
            "meta" (fn [_] nil)
            "isEmpty" (fn [_] false)})))

(let [refuse (fn [f & args] (arity-error f (count args)))]
  (spool.host/base-methods! "clojure.lang.AFn" (assoc function-methods "invoke" refuse "throwArity" arity-error))
  (let [of-functions (assoc function-methods
                       "invoke" refuse "throwArity" arity-error
                       "meta" (fn [_] nil)
                       "withMeta" (fn [f m] (with-meta (fn [& args] (apply f args)) m))
                       "compare" (fn [f a b]
                                   (let [r (f a b)]
                                     (cond (not (boolean? r)) (.intValue ^Number r) r -1 (f b a) 1 :else 0))))]
    (spool.host/base-methods! "clojure.lang.AFunction" of-functions)
    ;; The arguments from the required number on are one, a seq.
    (let [invoke (fn [f & args]
                   (let [n (int (.getRequiredArity ^clojure.lang.RestFn f)) [fixed more] (split-at n args)]
                     (if (< (count fixed) n) (arity-error f (count args))
                         (apply spool.host/call-implementation f "doInvoke" (concat fixed [(seq more)])))))]
      (spool.host/base-methods! "clojure.lang.RestFn"
        (assoc of-functions "invoke" invoke "applyTo" (fn [f args] (apply invoke f args)))))))

(defn- bean-properties
  "The properties of a class of JavaBeans, each with the method that reads it."
  [^Class c]
  (into {}
        (for [^java.lang.reflect.Method m (.getMethods c)
              :let [n (.getName m)
                    from (cond (.startsWith n "get") 3
                               (and (.startsWith n "is") (= Boolean/TYPE (.getReturnType m))) 2
                               :else 0)]
              :when (and (< 0 from (count n)) (zero? (alength (.getParameterTypes m))) (not= Void/TYPE (.getReturnType m))
                         (not (java.lang.reflect.Modifier/isStatic (.getModifiers m))))]
          [(let [p (subs n from)]
             (keyword (if (and (< 1 (count p)) (Character/isUpperCase (.charAt p 0)) (Character/isUpperCase (.charAt p 1)))
                        p
                        (str (Character/toLowerCase (.charAt p 0)) (subs p 1)))))
           m])))

(defn bean [^Object x]
  (let [properties (bean-properties (.getClass x))
        v (fn [k] (.invoke ^java.lang.reflect.Method (properties k) x (object-array 0)))
        snapshot (fn [] (into {} (map (fn [k] [k (v k)])) (keys properties)))
        entries (fn entries [ks]
                  (lazy-seq (when-let [ks (seq ks)] (cons (clojure.lang.MapEntry/create (first ks) (v (first ks))) (entries (rest ks))))))]
    (proxy [clojure.lang.APersistentMap] []
      (iterator [] (clojure.lang.SeqIterator. (entries (keys properties))))
      (containsKey [k] (contains? properties k))
      (entryAt [k] (when (contains? properties k) (clojure.lang.MapEntry/create k (v k))))
      (valAt ([k] (when (contains? properties k) (v k)))
             ([k default] (if (contains? properties k) (v k) default)))
      (cons [m] (conj (snapshot) m))
      (count [] (count properties))
      (assoc [k value] (assoc (snapshot) k value))
      (without [k] (dissoc (snapshot) k))
      (seq [] (seq (entries (keys properties)))))))
