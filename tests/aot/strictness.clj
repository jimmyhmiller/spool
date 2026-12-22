;; What Clojure refuses, and what it takes that looks wrong.
(require (quote clojure.set) (quote clojure.string))
(defmacro check [expected form]
  `(let [result# (try ~form (catch Throwable e# (symbol (.getSimpleName (class e#)))))]
     (when-not (= ~expected result#) (throw (ex-info "Wrong result" {:form '~form :result result#})))))
(defn nan-equal? [x] (= x ##NaN))
(defn same-double? [^double x] (= x x))
(check [false false false] [(= ##NaN ##NaN) (nan-equal? ##NaN) (same-double? ##NaN)])
(check false (= [1 ##NaN] [1 ##NaN]))
(check ["" "hi" "/hi" false] [(namespace (symbol "" "hi")) (name (symbol "" "hi")) (str (symbol "" "hi")) (= 'hi (symbol "" "hi"))])
(check 'ClassCastException (keyword 1 "a"))
(check 'ClassCastException (disj {:a 1} :a))
(check 'ClassCastException (dissoc #{:a} :a))
(check 'IllegalArgumentException (contains? '(1 2) 1))
(check 'NumberFormatException (quot 1 ##NaN))
(check -4.0 (quot -9 2.0))
(check "a" (clojure.string/trim "\u2003a\u2003"))
(check 'NullPointerException (clojure.string/upper-case nil))
(check [nil #{[1 2]}] [(meta (first (clojure.set/union #{[1 2]} #{(with-meta [1 2] {:m 1})}))) (clojure.set/union #{[1 2]} #{(with-meta [1 2] {:m 1})})])
(check 1 (read-string {:read-cond :allow} "#?(:clj 1 :unknown #unknown/tag {:a 1} 5 :x)"))
(check 'RuntimeException (read-string {:read-cond :allow} "#?(:else 1)"))
(defmulti documented "What it does" {:added "1"} identity)
(check ["What it does" "1"] ((juxt :doc :added) (meta #'documented)))
(defmacro shadowed? [sym] (nil? (resolve &env sym)))
(check [true false] (let [map 1] [(shadowed? map) (shadowed? filter)]))
; The names of core functions that take a fixed number of arguments
(defmacro message [form] `(try ~form (catch Throwable e# (.getMessage e#))))
(check ["Wrong number of args (2) passed to: clojure.core/seq" "Wrong number of args (3) passed to: :a"
        "Wrong number of args (0) passed to: clojure.lang.PersistentVector"]
       [(message (apply seq [1 2])) (message (apply :a [1 2 3])) (message (apply [1] []))])
(check [6 "abc" 10] [(apply + 1 [2 3]) (apply str "a" ["b" "c"]) (apply reduce + [[1 2 3 4]])])
(check [nil :known-keyword] [(find-keyword "no-such-keyword-here") (find-keyword "known-keyword")])
(check '[IllegalArgumentException IllegalArgumentException]
       (mapv (fn [form] (try (macroexpand form) (catch Throwable e (symbol (.getSimpleName (class (or (ex-cause e) e)))))))
             '[(with-open [a]) (dotimes [i 1 j 2] i)]))
(let [w (java.io.StringWriter.)
      p (proxy [java.io.Writer] [] (write ([x] (.write w (str x))) ([x off len] (.write w (subs (String. ^chars x) off (+ off len))))) (flush []) (close []))]
  (binding [*out* p] (pr {:a [1 "b"]}))
  (check "{:a [1 \"b\"]}" (str w)))
(defprotocol Named (label [x]))
(extend-protocol Named String (label [s] s))
(check ["a" nil] [((find-protocol-method Named :label "a") "a") (find-protocol-method Named :label 1)])
(check "[1 2]" (with-out-str (binding [clojure.core/pr (fn [x] (print x))] (pr [1 2]))))
(println "Strictness OK")
