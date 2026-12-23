(ns spool.java
  "Java classes in Clojure, for the ones that libraries ship as class files. A
  namespace that defines some is declared as their provider in
  src/compiler/namespace.coil and is loaded when a program refers to one.")

(defn defclass!
  "Define a class by its name and the names of its superclass and interfaces.
  make takes the arguments of the constructor and answers a proxy of these,
  which becomes an instance of the class. Without make, the class can't be
  instantiated, unless it is a Throwable, which needs none."
  ([name bases] (spool.host/declare-class! name bases) nil)
  ([name bases make]
   (let [class (spool.host/declare-class! name bases)]
     (__register-class-ctor! name (fn [& args] (spool.host/classify-proxy! class (apply make args)))))))

(defn defstatics! [name members] (__register-class-statics! name members))

(defn- method-name [prefix property] (str prefix (Character/toUpperCase (.charAt ^String property 0)) (subs property 1)))
(defn- reader [[property type]] (method-name (if (= 'boolean type) "is" "get") (str property)))

(defmacro defproperties
  "Define NAME, an interface with the getters and setters of PROPERTIES, each a name
  and a type, and answer these. A class with the interface as a base has the properties
  for java.beans, and property-methods has their functions."
  [name properties]
  `(do (definterface ~name
     ~@(mapcat (fn [[property type :as p]]
                 [(list (with-meta (symbol (reader p)) {:tag type}) [])
                  (list (with-meta (symbol (method-name "set" (str property))) {:tag 'void}) [(with-meta 'x {:tag type})])])
               properties))
     '~properties))

(defn property-methods
  "The methods for update-proxy that read and change properties in the map of the
  atom STATE, by the keyword of their names."
  [state properties]
  (into {} (mapcat (fn [[property _ :as p]]
                     (let [k (keyword property)]
                       [[(reader p) (fn [_] (get @state k))]
                        [(method-name "set" (str property)) (fn [_ x] (swap! state assoc k x) nil)]])))
        properties))
