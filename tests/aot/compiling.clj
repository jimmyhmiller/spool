;; The compiler as tools see it: errors with places, readers, class names,
;; the environment of a macro and the sources of functions.
(ns compiling (:require [clojure.repl :as repl] [clojure.string :as str]))
(defn failure [text]
  (try (load-string text) :none
       (catch clojure.lang.Compiler$CompilerException e
         [(:clojure.error/phase (ex-data e)) (:clojure.error/line (ex-data e)) (:clojure.error/column (ex-data e))
          (first (str/split (ex-message (ex-cause e)) #" \(did"))])))
(assert (= [:compile-syntax-check 2 2 "Unable to resolve symbol: nope in this context"] (failure "\n (nope 1)")))
(assert (= :none (try (failure "(+ 1 2)") :none (catch Throwable _ :threw))))
(assert (= :reader-exception (try (load-string "(foo") (catch Throwable _ :reader-exception))))
(assert (nil? (resolve 'no-such-name)))
;; Readers, which can be macros of the tool.
(defn tagged [form] (list 'do form))
(assert (= 3 (binding [*data-readers* (assoc *data-readers* 'tool/tag #'tagged)] (load-string "#tool/tag (+ 1 2)"))))
(assert (= [:unknown 'x/y 1] (binding [*default-data-reader-fn* (fn [tag v] [:unknown tag v])] (read-string "#x/y 1"))))
;; A call whose head is the Var of a macro expands it.
(defmacro twice [x] `(+ ~x ~x))
(assert (= 4 (eval (list #'twice 2))))
(defmacro names [] (mapv name (sort (keys &env))))
(assert (= ["a" "b"] (let [a 1 b 2] (names))))
(defmacro binding-class [x] (.getName (class (get &env x))))
(assert (= "clojure.lang.Compiler$LocalBinding" (let [a 1] (binding-class a))))
;; A function may stand in a form as a value.
(assert (= 3 (eval (list (fn [x] (inc x)) 2))))
;; A name that was unmapped can be referred again.
(def spare 1)
(ns-unmap *ns* 'spare)
(assert (nil? (ns-resolve 'compiling 'spare)))
(assert (str/starts-with? (last (failure "(in-ns 'compiling) spare")) "Unable to resolve symbol: spare in this context"))
;; The same for classes, until something defines or imports the name again.
(deftype Spare [])
(ns-unmap 'compiling 'Spare)
(ns-unmap 'compiling 'Integer)
(assert (= [nil nil] [(ns-resolve 'compiling 'Spare) (ns-resolve 'compiling 'Integer)]))
(deftype Spare [])
(import 'java.lang.Integer)
(assert (= [Spare java.lang.Integer] [(ns-resolve 'compiling 'Spare) (ns-resolve 'compiling 'Integer)]))
(intern 'compiling 'spare 2)
(assert (= 2 @(ns-resolve 'compiling 'spare)))
(println "Compiling OK")
