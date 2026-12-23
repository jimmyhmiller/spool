(ns spool.gen-class
  "What gen-class does here. The class exists as soon as the form is read, and its
  methods are the functions of the namespace, looked up at each call. No class
  file is written.")

(defn- base-class
  "The class by a symbol as gen-class takes them, or nil if nothing provides it."
  [x]
  (let [n (str (if (class? x) (.getName ^Class x) x))]
    (try (Class/forName (if (re-find #"\." n) n (str "java.lang." n))) (catch ClassNotFoundException _ nil))))

(defn- function [impl prefix name] (find-var (symbol impl (str prefix name))))
(defn- defined [impl prefix name]
  (when-let [v (function impl prefix name)] (when (bound? v) v)))
(defn- call [impl prefix name args]
  (if-let [v (defined impl prefix name)] (apply v args)
          (throw (UnsupportedOperationException. (str name " (" impl "/" prefix name " not defined?)")))))

(defn- super-call [name]
  (fn [this & args]
    (proxy-call-with-super #(clojure.lang.Reflector/invokeInstanceMethod this name (to-array args)) this name)))

(defn- methods-of
  "The functions for the methods of an instance: what the namespace has with the prefix, and the declared ones."
  [{:keys [impl prefix init post-init methods exposes-methods state]} value]
  (let [own (for [s (keys (ns-interns (symbol impl))) :when (.startsWith (str s) prefix)] (subs (str s) (count prefix)))
        hidden (set (map str (remove nil? [init post-init "main"])))]
    (merge
      (into {} (for [n (concat own (map first methods)) :when (and (seq n) (not (hidden n)))]
                 [(munge n) (fn [& args] (call impl prefix n args))]))
      (into {} (for [[super-name local] exposes-methods] [(str local) (super-call (str super-name))]))
      (when state {(str state) (fn [_] value)}))))

(defn- constructor [{:keys [impl prefix init post-init constructors name] :as options} class bases]
  (let [proxied (apply get-proxy-class bases)]
    (fn [& args]
      (when-not (or (nil? constructors) (some #{(count args)} constructors))
        (throw (IllegalArgumentException. (str "No matching ctor found for class " name))))
      (let [[super-args value] (if init (call impl prefix init args) [args nil])
            x (apply construct-proxy proxied super-args)]
        (init-proxy x (methods-of options value))
        (let [x (spool.host/classify-proxy! class x)]
          (when post-init (call impl prefix post-init (cons x args)))
          x)))))

(defn define!
  "Define the class that OPTIONS, the data of a gen-class form, describe. Nothing
  happens if its superclass or an interface is none that Spool has; what then uses
  the class says that it is missing."
  [{:keys [name impl prefix extends implements statics factory main] :as options}]
  (let [super (base-class (or extends 'java.lang.Object)) faces (map base-class implements)]
    (when (and super (every? some? faces))
      (let [bases (cons super faces)
            class (spool.host/declare-class! name (mapv #(.getName ^Class %) bases))
            make (constructor options class bases)]
        (__register-class-ctor! name make)
        (__register-class-statics! name
          (merge (into {} (for [n statics] [n (fn [& args] (call impl prefix n args))]))
                 (when factory {(str factory) make})
                 (when main {"main" (fn [args] (call impl prefix "main" (seq args)))})))
        nil))))

(defn options
  "The data of the options of a gen-class form, or nil if there are none that need more
  than the functions that the namespace has anyway."
  [current {:keys [name impl-ns prefix extends implements init constructors post-init methods main factory state exposes exposes-methods]
            :or {prefix "-" main true}}]
  (when exposes (throw (UnsupportedOperationException. "gen-class: :exposes, for protected fields, is not implemented")))
  (when (or extends implements init constructors post-init methods factory state exposes-methods)
    (let [static? #(:static (meta %)) text (fn [x] (when x (str x)))]
      {:name (munge (str (or name current))) :impl (str (or impl-ns current)) :prefix (str prefix) :main (boolean main)
       :extends (if (class? extends) (.getName ^Class extends) (text extends)) :implements (mapv str implements)
       :init (text init) :post-init (text post-init) :state (text state) :factory (text factory)
       :constructors (when constructors (mapv count (keys constructors)))
       :methods (mapv (fn [[n params]] [(str n) (count params)]) (remove static? methods))
       :statics (mapv (comp str first) (filter static? methods))
       :exposes-methods (into {} (map (fn [[a b]] [(str a) (str b)])) exposes-methods)})))
