(ns spool.ide.debug
  "Stops programs between their steps, and shows values where they are made.

  A reader tag marks a form, and INSTRUMENT rewrites the form that has it. Every
  step gets a call of BREAK!, with the place of the step in the source, its value
  and the locals there. One walk expands macros and rewrites, so it knows the
  locals at each place and whether a recur leaves a form, which then can't be
  wrapped. Methods of deftype, reify and proxy are functions here and can be
  stepped through as well.

  What happens at a step is up to the handler. An editor asks its user."
  (:require [clojure.string :as str]
            [spool.ide.format :as formatter]
            [spool.ide.symbols :as symbols])
  (:import (java.io File)))

;; -- marks --------------------------------------------------------------------------

(def ^:private own-keys [::at ::kind ::tag])
(defn- object? [x] (instance? clojure.lang.IObj x))
(defn- mark [x m] (if (object? x) (vary-meta x merge m) x))

(def tags
  "Reader tags for a form: dbg stops at each step within it, break only at the
  form itself, and dbgexn and exn do so when a step throws."
  (into {} (for [[names kind] {[:dbg :dbg!] :step [:break :break!] :break [:dbgexn] :step-throw [:exn] :throw [:light] :light} n names]
             [(symbol (name n)) (fn [form] (mark form {::tag kind}))])))

(defn tagged? "Is there a tag in the form?" [form]
  (or (some? (::tag (meta form)))
      (and (coll? form) (boolean (some tagged? form)))))

(defn- unmark
  "The form without marks, for what is data to the program."
  [form]
  (let [plain (cond (record? form) form
                    (map-entry? form) form
                    (seq? form) (apply list (map unmark form))
                    (vector? form) (mapv unmark form)
                    (set? form) (into (empty form) (map unmark) form)
                    (map? form) (into (empty form) (map (fn [[k v]] [(unmark k) (unmark v)])) form)
                    :else form)]
    (if (object? form) (with-meta plain (not-empty (apply dissoc (meta form) own-keys))) plain)))

(defn- locate
  "Gives the forms their coordinates: the ways into each from the outermost one.
  A number is an index, and in a map keys and values take turns. The order of a
  large map is not known, so there a text names the key."
  [form at inherited]
  (let [own (::tag (meta form))
        kind (or own inherited)
        below (when (contains? #{:step :step-throw :light} kind) kind)
        inside (cond
                 (or (record? form) (set? form)) form
                 (map? form) (if (instance? clojure.lang.PersistentArrayMap form)
                               (apply array-map (map-indexed (fn [i x] (locate x (conj at i) below)) (mapcat identity form)))
                               (into (empty form) (map (fn [[k v]] [k (locate v (conj at (pr-str k)) below)])) form))
                 (seq? form) (apply list (map-indexed (fn [i x] (locate x (conj at i) below)) form))
                 (vector? form) (into [] (map-indexed (fn [i x] (locate x (conj at i) below))) form)
                 :else form)]
    (if (object? form)
      (with-meta inside (cond-> (meta form) kind (assoc ::at at ::kind kind)))
      inside)))

;; -- the walk ------------------------------------------------------------------------
;; WALK gives [code recurs?]. ENV has :locals, a map from each symbol in scope,
;; :frame, the symbol of the frame of the call, or nil outside of a function, and
;; :id, the number of the instrumented form, whose first tag is :kind.

(declare walk)

(defn- in-scope [env names] (update env :locals into (map (fn [n] [(with-meta n nil) nil])) names))
(defn- shown-locals [env]
  (into {} (for [[n what] (:locals env) :when (not (or (= ::function what) (re-find #"__|^&|^_p\d+$" (name n))))] [(list 'quote n) n])))

(defn- walk-all [env forms]
  (let [parts (map #(walk env %) forms)] [(map first parts) (boolean (some second parts))]))

(defn- in-frame
  "Code that has a frame, made by BODY from the environment in it."
  [env body]
  (if (:frame env) (body env)
      (let [frame (gensym "frame__")]
        (let [[code recurs?] (body (assoc env :frame frame))] [(list `let* [frame (list `enter! (:id env))] code) recurs?]))))

(defn- walk-method
  "([params] body...), whose frame is new unless the function is in another one."
  [env [params & body]]
  (let [names (remove #{'&} params)
        [code] (in-frame (in-scope env names)
                         (fn [env] (let [[body recurs?] (walk-all env body)] [(cons 'do body) recurs?])))]
    (list (unmark params) code)))

(defn- walk-function [env [head & more :as form]]
  (let [n (when (symbol? (first more)) (first more))
        env (cond-> env n (assoc-in [:locals (with-meta n nil)] ::function))
        methods (if n (rest more) more)
        methods (if (vector? (first methods)) (list methods) methods)]
    [(with-meta (concat [head] (when n [(unmark n)]) (doall (map #(walk-method env %) methods)))
       (meta (unmark (with-meta '() (meta form)))))
     false]))

(defn- walk-bindings [env bindings]
  (reduce (fn [[env out] [n init]]
            [(in-scope env [n]) (conj out (unmark n) (first (walk env init)))])
          [env []] (partition 2 bindings)))

(defn- walk-special
  "The parts of a special form, or nil for one that is left as it is."
  [env [head & args :as form]]
  (case (name head)
    ("if" "do" "throw" "monitor-enter" "monitor-exit") (let [[xs r?] (walk-all env args)] [(cons head xs) r?])
    "recur" [(cons head (first (walk-all env args))) true]
    "def" (let [[n & more] args
                test (:test (meta n))
                n (cond-> (unmark (vary-meta n dissoc :test)) test (vary-meta assoc :test (first (walk env test))))
                n (vary-meta n assoc :cider/instrumented (name (:kind env)))]
            [(list* head n (first (walk-all env more))) false])
    "fn*" (walk-function env form)
    ("let*" "loop*") (let [[inner bindings] (walk-bindings env (first args))
                           [body r?] (walk-all inner (rest args))]
                       [(list* head bindings body) (and r? (= "let*" (name head)))])
    "letfn*" (let [pairs (partition 2 (first args)) inner (in-scope env (map first pairs))
                   [body r?] (walk-all inner (rest args))]
               [(list* head (vec (mapcat (fn [[n f]] [(unmark n) (first (walk inner f))]) pairs)) body) r?])
    "try" [(cons head
                 (doall (for [x args]
                          (case (when (and (seq? x) (symbol? (first x))) (name (first x)))
                            "catch" (let [[c class n & body] x]
                                      (list* c (unmark class) (unmark n) (first (walk-all (in-scope env [n]) body))))
                            "finally" (cons (first x) (first (walk-all env (rest x))))
                            (first (walk env x))))))
           false]
    "set!" [(list* head (unmark (first args)) (first (walk-all env (rest args)))) false]
    "new" [(list* head (unmark (first args)) (first (walk-all env (rest args)))) false]
    "." (let [[target member & more] args
              target (if (symbol? target) (unmark target) (first (walk env target)))]
          [(list* head target
                  (if (seq? member) (cons (unmark (first member)) (first (walk-all env (rest member)))) (unmark member))
                  (first (walk-all env more)))
           false])
    nil))

(defn- special-head? [env head]
  (and (symbol? head) (not (contains? (:locals env) head))
       (or (special-symbol? head) (= "spool.host" (namespace head))
           (and (= "clojure.core" (namespace head)) (special-symbol? (symbol (name head)))))))

(defn- var-of [env sym]
  (when-not (and (nil? (namespace sym)) (contains? (:locals env) sym))
    (let [v (try (resolve sym) (catch Exception _ nil))] (when (var? v) v))))

(defn- steppable?
  "Could a call of this var be gone into?"
  [v]
  (and v (not= 'clojure.core (ns-name (:ns (meta v)))) (not (:macro (meta v)))))

(defn- step-code
  "The code of a form with a break after it. ORIGINAL is the form as written."
  [env original code recurs?]
  (let [{at ::at kind ::kind tag :tag condition :break/when} (meta original)
        at (when (seq at) (list 'quote at))
        locals (shown-locals env)
        wrapped
        (cond
          (or recurs? (nil? kind) (nil? at)) code
          (contains? #{:step :break} kind) (list `break! (:frame env) at code locals)
          (= :light kind) (list `light! (:frame env) at code)
          :else (let [e (gensym "e__")]
                  (list 'try code (list 'catch 'java.lang.Throwable e (list `thrown! (:frame env) at e locals)))))
        code (if (and (some? condition) (not (identical? wrapped code)))
               (list 'if condition wrapped (unmark original))
               wrapped)]
    (if (and tag (object? code) (not (identical? code original))) (vary-meta code assoc :tag tag) code)))

(def ^:private quiet '#{def fn* quote var monitor-enter monitor-exit deftype* reify*})

(defn- walk-seq [env form]
  (let [head (first form)
        v (when (symbol? head) (var-of env head))]
    (cond
      (and (special-head? env head) (not (:macro (meta v))))
      (let [[code recurs?] (or (walk-special env form) [(unmark form) false])]
        [(if (quiet (symbol (name head))) code (step-code env form code recurs?)) recurs?])
      (:macro (meta v))
      (let [made (apply @v form (:locals env) (rest form))
            ;; What the macro makes stands where the macro was, unless it is a form of the program.
            place (or (some #(when (::at (meta %)) %) [made (when (seq? made) (first made))]) form)
            place (if (and (symbol? place) (seq? made))
                    (vary-meta place update ::at #(if (= 0 (peek %)) (pop %) %)) place)
            m (select-keys (meta place) [::at ::kind])
            m (cond-> m (:break/when (meta form)) (assoc :break/when (:break/when (meta form))))]
        (walk env (if (object? made) (vary-meta made merge m) made)))
      :else
      (let [[args] (walk-all env (rest form))
            code (cond
                   (and (steppable? v) (contains? #{:step} (::kind (meta form))))
                   (list `call! (:frame env) (list 'quote (::at (meta form))) (list 'var (symbol v)) (vec args))
                   (symbol? head) (cons (unmark head) args)
                   :else (cons (first (walk env head)) args))]
        [(step-code env form code false) false]))))

(defn- walk
  "FORM with its breaks, and whether a recur in it goes to something around it."
  [env form]
  (cond
    (and (seq? form) (seq form)) (walk-seq env form)
    (symbol? form) (let [v (var-of env form)]
                     [(if (or (contains? (:locals env) form) (and v (not= 'clojure.core (ns-name (:ns (meta v))))))
                        (step-code env form (unmark form) false)
                        (unmark form))
                      false])
    (or (record? form) (set? form)) [(unmark form) false]
    (map? form) (let [code (into (empty form) (map (fn [[k v]] [(first (walk env k)) (first (walk env v))])) form)
                      code (with-meta code (meta (unmark form)))]
                  [(if (= :break (::tag (meta form))) (step-code env form code false) code) false])
    (vector? form) (let [code (with-meta (vec (first (walk-all env form))) (meta (unmark form)))]
                     [(if (= :break (::tag (meta form))) (step-code env form code false) code) false])
    :else [form false]))

;; -- running ---------------------------------------------------------------------------

(defonce ^{:doc "Number to what is known of an instrumented form: :code :file :line :column :ns and more."} forms (atom {}))
(defonce ^:private numbers (atom 0))

(def ^:dynamic *mode*
  "An atom with what is skipped: nil for nothing, {:mode :all}, {:mode :trace},
  or {:mode :deeper | :before, :at :id :force?}. It lasts for an evaluation."
  (atom nil))
(def ^:dynamic *step-in* "An atom: is the next call to be gone into?" (atom false))

(defonce ^{:doc "What to do at a step: a function of {:form :at :value :locals :thrown}, which returns
  [action value & more] with an action of `act`."} handler (atom nil))
(defonce ^{:doc "Gets {:form :at} and :value or :entered for each value with the tag light."} light-handler (atom nil))
(defonce ^:private asking (Object.))

(def ^:private ^:dynamic *showing* "Is this thread showing a value? That may call what has breaks." false)
(defn- lit! [m] (when-let [f @light-handler] (when-not *showing* (binding [*showing* true] (f m)))))

(defn enter! "The frame of a call that begins." [id]
  (when (= :light (:kind (get @forms id))) (lit! {:form (get @forms id) :at [] :entered true}))
  (when (and (= id (:id @*mode*)) (not *showing*)) (reset! *mode* nil))
  {:id id :skip (atom false)})

(defn- before?
  "Is a place evaluated before another one?"
  [x y]
  (cond (empty? x) false
        (empty? y) true
        (= (first x) (first y)) (recur (rest x) (rest y))
        (and (number? (first x)) (number? (first y))) (< (first x) (first y))
        :else false))

(defn- skipped? [{:keys [id skip]} at]
  (or *showing* @skip
      (when-let [{:keys [mode force?] other :id stop :at} @*mode*]
        (case mode
          :all true
          :trace false
          :deeper (if (= id other) (and (< (count stop) (count at)) (= stop (vec (take (count stop) at)))) (boolean force?))
          :before (if (= id other) (before? at stop) (boolean force?))))))

(defn- short-text [x] (binding [*print-length* 10 *print-level* 4 *showing* true] (try (pr-str x) (catch Exception _ (str "#<" (class x) ">")))))

(defn- act
  "Does what the handler said, and gives the value to go on with."
  [{:keys [id skip]} at value [action x force?]]
  (case action
    :next value
    :in (do (reset! *step-in* true) value)
    :inject x
    :continue (do (reset! skip true) value)
    :continue-all (do (reset! *mode* {:mode :all}) value)
    :trace (do (reset! *mode* {:mode :trace}) value)
    :out (do (reset! *mode* {:mode :deeper :at (vec (butlast at)) :id id :force? force?}) value)
    :here (do (reset! *mode* {:mode :before :at (vec x) :id id :force? force?}) value)
    :quit (throw (ThreadDeath.))))

(defn- ask [{:keys [id] :as frame} at value locals extra]
  (reset! *step-in* false)
  (if-let [f @handler]
    ;; One at a time, when several threads get to a step.
    (act frame at value (locking asking (binding [*showing* true] (f (merge {:form (get @forms id) :at at :value value :locals locals} extra)))))
    (throw (IllegalStateException. "The program got to a breakpoint, but no editor has started the debugger"))))

(defn break! "The end of a step." [frame at value locals]
  (cond (skipped? frame at) value
        (= :trace (:mode @*mode*))
        (do (println (str (str/join (repeat (dec (count at)) "| ")) (short-text (get-in (:places (get @forms (:id frame))) [at])) " => " (short-text value)))
            value)
        :else (ask frame at value locals nil)))

(defn thrown! "A step has thrown." [frame at ^Throwable e locals]
  (when (or (instance? ThreadDeath e) (skipped? frame at)) (throw e))
  (let [r (ask frame at e locals {:thrown e})]
    (if (identical? r e) (throw e) r)))

(defn light! [frame at value]
  (lit! {:form (get @forms (:id frame)) :at at :value value})
  value)

;; -- instrumenting -------------------------------------------------------------------------

(defn- places [form]
  (into {} (keep (fn [x] (when-let [at (::at (meta x))] [at (unmark x)]))) (tree-seq coll? seq form)))

(defn instrument
  "Code for FORM with a break at each step that its tags ask for. WHERE says what
  the handler is to know of it, such as :code :file :line :column."
  [form where]
  (let [id (swap! numbers inc)
        located (locate form [] nil)]
    (swap! forms assoc id (assoc where :ns (ns-name *ns*) :kind (::tag (meta form)) :places (places located)))
    (let [definition? (and (seq? form) (symbol? (first form)) (re-find #"^def" (name (first form))))
          env {:locals {} :id id :frame nil :kind (some #(::tag (meta %)) (tree-seq coll? seq form))}]
      (first (if definition? (walk env located) (in-frame env #(walk % located)))))))

(defn text-at
  "The text of the form that begins at a line and a column of a text, from 1."
  [^String text line column]
  (let [start (loop [i 0 line line] (if (= 1 line) (+ i (dec column)) (when-let [end (str/index-of text "\n" i)] (recur (inc end) (dec line)))))]
    (when (and start (< start (count text)))
      (subs text start (second (#'formatter/read-node text start))))))

(defonce ^:private stepped (atom {}))

(defn- instrumented-function
  "The function of a var with breaks at its steps, made from its source."
  [v]
  (let [f @v [known made] (get @stepped v)]
    (if (identical? known f) made
        (let [{:keys [line column ns name file]} (meta v)
              url (:file (symbols/place v))
              no! #(throw (ex-info (str "Can't step into " (symbol v) ": " %) {}))
              text (if url (slurp url) (no! "its source is not known"))
              code (or (text-at text line (or column 1)) (no! "its source has changed"))]
          (binding [*ns* ns]
            (let [form (read-string {:read-cond :allow} code)
                  _ (when-not (and (seq? form) (= (str name) (str (second form)))) (no! "its source has changed"))
                  path (if (str/starts-with? url "file:") (.getPath (java.net.URI. url)) url)
                  code (instrument (mark form {::tag :step}) {:code code :file path :line line :column (or column 1)})
                  init (when (= 'def (first code)) (last code))]
              (when-not (and (seq? init) (= 'fn* (first init))) (no! "it is not made by a form like defn"))
              (let [made (eval init)]
                (swap! stepped assoc v [f made])
                made)))))))

(defonce ^{:doc "Gets the message when a function can't be stepped into."} notify (atom nil))

(defn call! "Calls the function of a var, or goes into it." [frame at v args]
  (let [in? (and @*step-in* (not (skipped? frame at)) (fn? @v))
        f (when in?
            (reset! *step-in* false)
            (try (instrumented-function v)
                 (catch Exception e (when-let [f @notify] (f (ex-message e))) nil)))]
    (apply (or f @v) args)))

(defn evaluate-with-locals
  "The value of a form where a step is. Breaks in what it calls are skipped."
  [form locals ns]
  (binding [*ns* (the-ns ns) *showing* true]
    (let [names (vec (keys locals))]
      (apply (eval (list `fn* (vec (map #(with-meta % nil) names)) form)) (map locals names)))))

(defn instrumented-vars "The vars whose functions have breaks." []
  (for [n (all-ns) [_ v] (ns-interns n) :when (:cider/instrumented (meta v))] v))
