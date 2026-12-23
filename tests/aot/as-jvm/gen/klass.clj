(ns gen.klass
  "Classes of gen-class. The JVM makes them when it compiles this file."
  (:gen-class :implements [java.lang.Runnable java.util.concurrent.Callable] :init init :state state
              :constructors {[String] [] [String Long] []} :factory create :prefix "k-"
              :methods [[hello [String] String] [missing [] Object] ^{:static true} [make [Object] Object]]))
(defn k-init ([s] [[] (atom [s])]) ([s n] [[] (atom [s n])]))
(defn k-hello [this x] (str @(.state this) x))
(defn k-make [x] [:made x])
(defn k-run [this] (println "run" @(.state this)))
(defn k-call [this] (swap! (.state this) conj :called))
(defn k-toString [this] (str "K" @(.state this)))
(defn k-main [& args] (println "main" args))

(gen-class :name gen.Failure :extends Exception :init init :state data :prefix "e-" :impl-ns gen.klass
           :constructors {[Object] [String]} :exposes-methods {getMessage superMessage})
(defn e-init [x] [[(str "message " x)] x])
(defn e-getMessage [this] (str "<" (.superMessage this) ">"))

(gen-class :name gen.Items :extends java.util.AbstractList :init init :post-init after :state items :prefix "l-" :impl-ns gen.klass
           :constructors {[Object Object] []})
(defn l-init [a b] [[] [a b]])
(defn l-after [this a b] (println "after" a b))
(defn l-get [this i] (nth (.items this) i))
(defn l-size [this] (count (.items this)))
