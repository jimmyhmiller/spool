;; The optional spool.scheme API uses our own compiler. Datums which do
;; not share a representation with Clojure retain their own identity here.
(ns spool.interaction)

(deftype Pair [head tail])
(deftype DatumVector [items])
(deftype EmptyList [])
(deftype Stats [allocated])
(def empty-list (EmptyList.))
(defn pair? [p] (instance? Pair p))
(defn null? [p] (identical? p empty-list))
(defn pair [a b] (Pair. (volatile! a) (volatile! b)))
(defn car [p]
  (if (pair? p) @(.-head p) (throw (IllegalArgumentException. "car expected a pair"))))
(defn cdr [p]
  (if (pair? p) @(.-tail p) (throw (IllegalArgumentException. "cdr expected a pair"))))
(defn chain [xs tail] (reduce (fn [p x] (pair x p)) tail (reverse xs)))
(defn proper [xs] (chain xs empty-list))
(defn proper? [p]
  (loop [p p slow p half false]
    (cond (null? p) true
          (not (pair? p)) false
          (identical? slow (cdr p)) false
          :else (recur (cdr p) (if half (cdr slow) slow) (not half)))))
(defn elements [p]
  (when-not (proper? p) (throw (IllegalArgumentException. "expected a proper list")))
  (loop [p p xs []]
    (if (null? p) xs (recur (cdr p) (conj xs (car p))))))
(defn datum-vector [xs] (DatumVector. (object-array xs)))
(defn items [v]
  (if (instance? DatumVector v) (.-items v)
    (throw (IllegalArgumentException. "expected a Scheme vector"))))
(defn same? [x y]
  (cond (identical? x y) true
        (pair? x) (and (pair? y) (same? (car x) (car y)) (same? (cdr x) (cdr y)))
        (instance? DatumVector x) (and (instance? DatumVector y)
                                      (= (alength (items x)) (alength (items y)))
                                      (every? true? (map same? (items x) (items y))))
        :else (= x y)))

(defn power [x n]
  (if (and (integer? n) (or (integer? x) (ratio? x)))
    (loop [a 1 x x i (abs n)]
      (if (zero? i) (if (neg? n) (/ 1 a) a)
        (recur (if (odd? i) (*' a x) a) (*' x x) (quot i 2))))
    (Math/pow (double x) (double n))))
(defn write-datum [x]
  (cond (true? x) "#t" (false? x) "#f" (nil? x) "spool-nil" (null? x) "()"
        (pair? x) (str "(" (apply str (interpose " " (map write-datum (elements x)))) ")")
        (instance? DatumVector x)
        (str "#(" (apply str (interpose " " (map write-datum (items x)))) ")")
        (char? x) (str "#" (pr-str x))
        :else (pr-str x)))
(defn scheme-format [spec & args]
  (loop [cs (seq spec) xs args out (StringBuilder.)]
    (if (empty? cs) (str out)
      (if (= \~ (first cs))
        (let [op (second cs)]
          (.append out (case op \s (write-datum (first xs)) \a (str (first xs))
                            \% "\n" \~ "~" (throw (IllegalArgumentException. "Unknown format directive"))))
          (recur (nnext cs) (if (#{\s \a} op) (next xs) xs) out))
        (do (.append out (first cs)) (recur (next cs) xs out))))))
(defn total [] (+ (spool.host/bytes-allocated) (spool.host/bytes-deallocated)))

(def globals
  (atom
   {"spool-nil" nil "+" +' "-" -' "*" *' "/" / "=" == "<" < ">" > "<=" <= ">=" >=
    "fx+" + "fx-" - "fx*" * "fx=" == "fx<" < "fx>" > "fx<=" <= "fx>=" >=
    "fl+" + "fl-" - "fl*" * "fl/" / "add1" inc' "sub1" dec' "abs" abs
    "max" max "min" min "modulo" mod "quotient" quot "remainder" rem "expt" power
    "zero?" zero? "even?" even? "odd?" odd? "positive?" pos? "negative?" neg?
    "number?" number? "integer?" integer? "fixnum?" int? "flonum?" double?
    "exact?" #(or (integer? %) (ratio? %)) "inexact?" double? "inexact" double
    "sqrt" #(Math/sqrt (double %)) "exp" #(Math/exp (double %)) "log" #(Math/log (double %))
    "sin" #(Math/sin (double %)) "cos" #(Math/cos (double %)) "tan" #(Math/tan (double %))
    "floor" #(Math/floor (double %)) "ceiling" #(Math/ceil (double %))
    "bitwise-and" bit-and "bitwise-ior" bit-or "bitwise-xor" bit-xor "bitwise-not" bit-not
    "arithmetic-shift" #(if (neg? %2) (bit-shift-right %1 (- %2)) (bit-shift-left %1 %2))
    "boolean?" boolean? "not" false? "eq?" identical? "eqv?" = "equal?" same?
    "symbol?" symbol? "symbol->string" str "string->symbol" symbol "number->string" str
    "string?" string? "string" str "string-length" count "string-ref" nth "substring" subs
    "string=?" = "string-append" str "string->list" proper "list->string" #(apply str (elements %))
    "char?" char? "char=?" = "char->integer" int "integer->char" char
    "char-upcase" #(Character/toUpperCase ^char %) "char-downcase" #(Character/toLowerCase ^char %)
    "cons" pair "pair?" pair? "car" car "cdr" cdr
    "caar" (comp car car) "cadr" (comp car cdr) "cdar" (comp cdr car) "cddr" (comp cdr cdr)
    "caddr" (comp car cdr cdr) "cadddr" (comp car cdr cdr cdr)
    "set-car!" #(vreset! (.-head %1) %2) "set-cdr!" #(vreset! (.-tail %1) %2)
    "null?" null? "list?" proper? "list" (fn [& xs] (proper xs))
    "length" #(count (elements %)) "list-ref" #(nth (elements %1) %2)
    "reverse" #(proper (reverse (elements %)))
    "append" (fn [& xs] (if (seq xs) (chain (mapcat elements (butlast xs)) (last xs)) empty-list))
    "map" (fn [f & xs] (proper (apply map f (map elements xs))))
    "for-each" (fn [f & xs] (dorun (apply map f (map elements xs))))
    "filter" #(proper (filter %1 (elements %2))) "fold-left" #(reduce %1 %2 (elements %3))
    "apply" (fn [f & args] (apply f (concat (butlast args) (elements (last args)))))
    "procedure?" fn? "vector?" #(instance? DatumVector %)
    "vector" (fn [& xs] (datum-vector xs)) "make-vector" (fn [n & [x]] (datum-vector (repeat n x)))
    "vector-length" #(alength (items %)) "vector-ref" #(aget (items %1) %2)
    "vector-set!" #(aset (items %1) %2 %3) "vector->list" #(proper (items %))
    "list->vector" #(datum-vector (elements %))
    "display" print "write" #(print (write-datum %)) "newline" newline "format" scheme-format
    "error" (fn [& xs] (throw (IllegalArgumentException. (apply str (interpose " " xs)))))
    "putenv" spool.host/putenv "getenv" #(or (System/getenv %) false)
    "load-shared-object" spool.host/load-shared-object
    "collect" spool.host/collect "bytes-allocated" spool.host/bytes-allocated
    "bytes-deallocated" spool.host/bytes-deallocated "statistics" #(Stats. (total))
    "sstats-bytes" #(.-allocated %)}))

(defn scheme-proc [id]
  (if (contains? @globals id) (get @globals id)
    (throw (IllegalArgumentException. (str "no top-level Scheme binding for " id)))))
(defn bind-global [id x] (swap! globals assoc id x) x)

;; Only #f is false. All Scheme locals are locations so that set! is
;; visible through a closure even after its enclosing call has returned.
(declare lower)
(defn- begin [env forms] (cons 'do (mapv #(lower env %) forms)))
(defn- test-form [x] (list 'clojure.core/not (list 'clojure.core/false? x)))
(defn- datum [env x level]
  (cond
    (symbol? x) (list 'quote x)
    (vector? x) (list 'spool.interaction/datum-vector (mapv #(datum env % level) x))
    (not (seq? x)) x
    (and (= level 1) (= 'unquote (first x))) (lower env (second x))
    :else
    (let [[xs tail] (split-with #(not= '. %) x)
          depth (cond (zero? level) 0 (= 'quasiquote (first x)) (inc level)
                      (#{'unquote 'unquote-splicing} (first x)) (dec level) :else level)]
      (when (and (seq tail) (not= 2 (count tail)))
        (throw (IllegalArgumentException. "Malformed dotted pair")))
      (reduce (fn [p form]
                (if (and (= depth 1) (seq? form) (= 'unquote-splicing (first form)))
                  (list 'spool.interaction/chain (list 'spool.interaction/elements (lower env (second form))) p)
                  (list 'spool.interaction/pair (datum env form depth) p)))
              (if (seq tail) (datum env (second tail) depth) 'spool.interaction/empty-list)
              (reverse xs)))))

(defn- fresh [env names]
  (reduce (fn [e id] (assoc e id (gensym "location"))) env names))
(defn- lambda-form [env params body]
  (let [[fixed tail] (if (symbol? params) [[] ['. params]] (split-with #(not= '. %) params))
        names (cond-> (vec fixed) (seq tail) (conj (second tail)))
        args (mapv (fn [_] (gensym "argument")) names)
        e (fresh env names)
        argv (if (seq tail) (into (pop args) ['& (peek args)]) args)]
    (when (or (and (seq tail) (not= 2 (count tail))) (not-every? symbol? names)
              (not= (count names) (count (set names))))
      (throw (IllegalArgumentException. "Invalid lambda parameter list")))
    (list 'fn* argv
          (list 'let* (vec (mapcat (fn [name arg]
                                     [(get e name) (list 'clojure.core/volatile!
                                                      (if (= name (second tail))
                                                        (list 'spool.interaction/proper arg) arg))])
                                   names args))
                (begin e body)))))

(defn- let-form [env mode bindings body]
  (doseq [b bindings]
    (when-not (and (seq? b) (= 2 (count b)) (symbol? (first b)))
      (throw (IllegalArgumentException. "Invalid Scheme binding"))))
  (cond
    (empty? bindings) (begin env body)
    (= mode "let*") (let-form env "let" [(first bindings)] [(list* 'let* (rest bindings) body)])
    :else
    (let [ids (mapv first bindings) e (fresh env ids) rec? (#{"letrec" "letrec*"} mode)]
      (list 'let*
            (vec (mapcat (fn [[id val]]
                           [(get e id) (list 'clojure.core/volatile! (when-not rec? (lower env val)))])
                         bindings))
            (if rec?
              (cons 'do (conj (mapv (fn [[id val]] (list 'clojure.core/vreset! (get e id) (lower e val)))
                                    bindings)
                              (begin e body)))
              (begin e body))))))
(defn- boolean-form [env forms and?]
  (if-not (seq forms) and?
    (if-not (next forms) (lower env (first forms))
      (let [g (gensym "condition") more (boolean-form env (rest forms) and?)]
        (list 'let* [g (lower env (first forms))]
              (list 'if (test-form g) (if and? more g) (if and? g more)))))))
(defn- cond-form [env clauses]
  (when (seq clauses)
    (let [[pred & body] (first clauses) g (gensym "predicate")]
      (if (= pred 'else) (begin env body)
        (list 'let* [g (lower env pred)]
              (list 'if (test-form g)
                    (cond (empty? body) g
                          (= '=> (first body)) (list (lower env (second body)) g)
                          :else (begin env body))
                    (cond-form env (rest clauses))))))))
(defn lower [env form]
  (cond
    (symbol? form) (if-let [var (get env form)] (list 'clojure.core/deref var)
                      (list 'spool.interaction/scheme-proc (str form)))
    (vector? form) (datum env form 0)
    (not (seq? form)) form
    (empty? form) (throw (IllegalArgumentException. "An empty application is invalid"))
    :else
    (let [[head a b c] form op (when (and (symbol? head) (not (contains? env head))) (str head))
          body (nnext form)]
      (case op
        "quote" (datum env a 0)
        "quasiquote" (datum env a 1)
        "begin" (begin env (rest form))
        "lambda" (lambda-form env a body)
        "define" (let [[name v] (if (seq? a) [(first a) (lambda-form env (rest a) body)]
                                    [a (lower env b)])]
                   (list 'spool.interaction/bind-global (str name) v))
        "set!" (if-let [var (get env a)] (list 'clojure.core/vreset! var (lower env b))
                 (list 'do (lower env a) (list 'spool.interaction/bind-global (str a) (lower env b))))
        "if" (list 'if (test-form (lower env a)) (lower env b) (lower env c))
        "when" (list 'if (test-form (lower env a)) (begin env body) nil)
        "unless" (list 'if (test-form (lower env a)) nil (begin env body))
        "and" (boolean-form env (rest form) true)
        "or" (boolean-form env (rest form) false)
        "cond" (cond-form env (rest form))
        ("let" "let*" "letrec" "letrec*")
        (if (and (= "let" op) (symbol? a))
          (let [params (mapv first b) args (mapv second b)]
            (lower env (cons (list 'letrec (list (list a (list* 'lambda (seq params) (rest body)))) a) args)))
          (let-form env op a body))
        (apply list (mapv #(lower env %) form))))))

(defn scheme-eval-string [s]
  (when-not (string? s) (throw (IllegalArgumentException. "Expected Scheme text")))
  (eval (begin {} (spool.host/scheme-read-all s))))
