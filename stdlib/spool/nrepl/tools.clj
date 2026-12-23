(ns spool.nrepl.tools
  "The ops that editors use beside evaluation, under the names of cider-nrepl.
  What they do is in spool.ide, for all who want it without nREPL."
  (:require [clojure.edn]
            [clojure.repl]
            [clojure.string :as str]
            [clojure.walk :as walk]
            [spool.ide.clojuredocs :as clojuredocs]
            [spool.ide.errors :as errors]
            [spool.ide.format :as formatter]
            [spool.ide.inspect :as inspect]
            [spool.ide.layout :as layout]
            [spool.ide.macros :as macros]
            [spool.ide.symbols :as symbols]
            [spool.ide.testing :as testing]
            [spool.ide.trace :as trace]
            [spool.nrepl :as nrepl :refer [done! enqueue! reply!]]))

(defn sendable
  "X with everything that bencode has no form for as text. Nil in a map is left out."
  [x]
  (cond (map? x) (into {} (for [[k v] x :when (some? v)] [(if (ident? k) k (str k)) (sendable v)]))
        (or (string? x) (integer? x) (ident? x)) x
        (coll? x) (mapv sendable x)
        (nil? x) []
        :else (str x)))

(defn- as-text
  "Data of ClojureDocs with its keywords as strings, without the colon."
  [x]
  (cond (map? x) (into {} (for [[k v] x :when (some? v)] [k (as-text v)])) (coll? x) (mapv as-text x) (keyword? x) (subs (str x) 1) (nil? x) [] :else x))

(defmacro defop
  "An op under its name with cider/ in front, and under the older one without."
  [op doc args & body]
  `(nrepl/defop ~[(str "cider/" op) op] ~doc ~args ~@body))

(defn- sym-of [{:keys [sym symbol]}] (or (not-empty sym) (not-empty symbol)))
(defn- keyed [m] (walk/keywordize-keys m))

(defn- client [msg] (or (:client-name msg) (:client @(:state (:session msg)))))
(defn- middleware-version
  "CIDER warns unless this is the version that it was made for. The ops are here
  under the names of all versions. CIDER 2 says who it is, CIDER 1 does not."
  [msg]
  (let [minor (if (client msg) 66 30)]
    {:major 0 :minor minor :incremental 0 :version-string (str "0." minor ".0")}))
(nrepl/defop "cider-version" "The version of cider-nrepl whose ops these are." [msg] {:cider-version (middleware-version msg)})
(swap! nrepl/aux assoc :cider-version middleware-version)

;; -- names ----------------------------------------------------------------------

(defn- info-response [{:keys [arglists forms ns] :as info}]
  (when info
    (sendable
     (cond-> (dissoc info :arglists :forms :inline :inline-arities :kind)
       ns (assoc :ns (str ns))
       arglists (assoc :arglists-str (str/join "\n" (map pr-str arglists)))
       forms (assoc :forms-str (str/join "\n" (map pr-str forms)))
       (:file info) (assoc :resource (last (str/split (:file info) #"/(?:src|stdlib)/")))))))

(defn- member-request [{:keys [class member] :as msg}]
  (if (and (seq class) (or (seq member) (sym-of msg))) (str class "/" (or (not-empty member) (sym-of msg))) (sym-of msg)))

(defop "info" "Documentation of a name, and where it is defined." [{:keys [ns] :as msg}]
  (or (when-let [s (member-request msg)] (info-response (symbols/info ns s))) {:status ["no-info"]}))

(nrepl/defop "lookup" "As `info`, in the form of nREPL." [{:keys [ns] :as msg}]
  (if-let [i (when-let [s (sym-of msg)] (symbols/info ns s))]
    {:info (assoc (info-response i) :arglists-str (str (or (:arglists i) "")))}
    {:status ["lookup-error"]}))

(defop "eldoc" "The arguments of a name." [{:keys [ns] :as msg}]
  (or (when-let [s (member-request msg)] (sendable (symbols/eldoc ns s))) {:status ["no-eldoc"]}))

(defop "complete" "Names that begin with a prefix." [{:keys [ns prefix symbol context extra-metadata]}]
  (let [extra (map keyword extra-metadata)]
    {:completions (for [c (symbols/complete ns (str (or prefix symbol)) {:context context})]
                    (sendable (select-keys c (into [:candidate :type :ns] extra))))}))

(nrepl/defop "completions" "As `complete`, in the form of nREPL." [{:keys [ns prefix options]}]
  {:completions (for [c (symbols/complete ns (str prefix) {})]
                  (sendable (select-keys c (into [:candidate :type] (map keyword (:extra-metadata options))))))})

(defop "complete-doc" "The documentation of a candidate." [{:keys [ns] :as msg}]
  {:completion-doc (let [{:keys [ns name arglists doc]} (symbols/info ns (sym-of msg))]
                     (if name (str ns "/" name "\n" (or arglists "") "\n  " doc) ""))})
(defop "complete-flush-caches" "Nothing is cached, so there is nothing to do." [_] {})

(defop "classify-symbols" "Which of these are macros, functions or special forms." [{:keys [ns symbols]}]
  {:classification (into {} (for [s symbols
                                  :let [i (try (symbols/eldoc ns s) (catch Exception _ nil))
                                        v (when i (ns-resolve (symbols/the-namespace ns) (symbol s)))]
                                  :when i]
                              [s (cond (special-symbol? (symbol s)) "special" (and (var? v) (:macro (meta v))) "macro"
                                       (and (var? v) (:inline (meta v))) "inline" :else "function")]))})

(defop "apropos" "The vars whose names, or documentation, match."
  [{:keys [query case-sensitive? docs? privates? exclude-regexps filter-regexps var-query full-doc?]}]
  (let [search (or (:search var-query) query)]
    {:apropos-matches
     (sendable (symbols/apropos
                (merge (keyed var-query)
                       {:search (when search (if case-sensitive? search (str "(?i:" search ")")))
                        :private? (or privates? (:private? var-query))}
                       (when docs? {:search-property "doc"})
                       (when-let [x (seq (concat exclude-regexps filter-regexps))] {:ns-query {:exclude-regexps x}}))
                (or docs? full-doc?)))}))

(defop "undef" "Take a name out of a namespace." [{:keys [ns] :as msg}]
  (symbols/undef! ns (sym-of msg)) {:undef (sym-of msg)})
(defop "undef-all" "Take every name out of a namespace, except imported classes." [{:keys [ns]}]
  (let [n (symbols/the-namespace ns)]
    (doseq [[s x] (ns-map n) :when (var? x)] (ns-unmap n s))
    (doseq [[s _] (ns-aliases n)] (ns-unalias n s))
    {:undef-all ns}))

;; -- namespaces -----------------------------------------------------------------

(defn- shown-meta [v]
  (let [m (select-keys (meta v) [:arglists :doc :macro :deprecated :indent :style/indent :test :added :private])]
    (into {} (for [[k x] m :when x] [k (pr-str x)]))))

(defop "ns-list" "The loaded namespaces." [{:keys [exclude-regexps filter-regexps]}]
  {:ns-list (symbols/namespaces (concat exclude-regexps filter-regexps))})
(defn- ns-query-vars [{:keys [ns var-query]}] (symbols/vars (merge {:ns-query {:exactly [ns]}} (keyed var-query))))
(defop "ns-vars" "The names of the vars of a namespace." [msg]
  {:ns-vars (sort (map (comp str :name meta) (ns-query-vars msg)))})
(defop "ns-vars-with-meta" "The vars of a namespace with their metadata." [msg]
  {:ns-vars-with-meta (into {} (map (juxt (comp str :name meta) shown-meta)) (ns-query-vars msg))})
(defop "ns-list-vars-by-name" "All vars with a name, in any namespace." [{:keys [name]}]
  (let [vs (keep #(get (ns-interns %) (symbol name)) (all-ns))]
    {:vars (sort (map #(subs (str %) 2) vs)) :var-list (pr-str vs)}))
(defop "ns-path" "Where the source of a namespace is." [{:keys [ns]}]
  (if-let [p (symbols/namespace-file ns)] {:path p :url p} {}))
(defop "ns-aliases" "The aliases of a namespace." [{:keys [ns]}]
  {:ns-aliases (update-vals (update-keys (ns-aliases (symbols/the-namespace ns)) str) (comp str ns-name))})
(defop "classpath" "Where sources are looked for." [_]
  {:classpath (map #(.getAbsolutePath (java.io.File. (str %))) (spool.host/source-roots))})

(defop "macroexpand" "The expansion of a form." [{:keys [code expander ns display-namespaces print-meta] :as msg}]
  (enqueue! msg
            (fn []
              (binding [*ns* (symbols/the-namespace (or ns (ns-name *ns*)))]
                (reply! msg {:expansion (macros/expand (read-string {:read-cond :allow} code) (or expander "macroexpand")
                                                       display-namespaces (= "true" (str print-meta)))})))))

;; -- errors ---------------------------------------------------------------------

(defn exception-replies
  "The causes of an exception as replies."
  [e] (mapv sendable (errors/causes e)))

(defn- send-causes! [msg e]
  (swap! (:state (:session msg)) assoc :analyzed e)
  (doseq [c (errors/causes e)] (reply! msg (sendable c))))

(defn- last-error [msg]
  (enqueue! msg (fn [] (if *e (send-causes! msg *e) (reply! msg {:status ["no-error"]})))))
(defop "analyze-last-stacktrace" "The causes of the last exception, a reply for each." [msg] (last-error msg))
(defop "stacktrace" "An older name of analyze-last-stacktrace." [msg] (last-error msg))

;; -- tests ----------------------------------------------------------------------

(defonce ^:private last-tests (atom {}))

(defn- run-tests! [msg vars-of]
  (enqueue! msg
            (fn []
              (try
                (let [r (testing/run (vars-of) {:fail-fast? (= "true" (:fail-fast msg))})]
                  (reset! last-tests (:results r))
                  (reply! msg (sendable (update r :results update-vals (fn [tests] (update-vals tests (fn [rs] (map #(dissoc % :raw) rs))))))))
                (catch clojure.lang.ExceptionInfo e
                  (if (= :namespace-not-found (:spool.ide/problem (ex-data e)))
                    (reply! msg {:status ["namespace-not-found"]})
                    (throw e)))))))

(defop "test-var-query" "Run the tests that a query describes." [{:keys [var-query] :as msg}]
  (run-tests! msg #(filter (comp :test meta) (symbols/vars (assoc (keyed var-query) :test? true)))))
(defop "test" "Run the tests of a namespace, or those of them that are named."
  [{:keys [ns tests include exclude var-query] :as msg}]
  (run-tests! msg
              #(symbols/vars
                (assoc (or (keyed var-query)
                           (if ns
                             (cond-> {:ns-query {:exactly [ns]}} (seq tests) (assoc :exactly (map (fn [t] (str ns "/" t)) tests)))
                             {:ns-query {:project? true}}))
                       :test? true :include-meta-key include :exclude-meta-key exclude))))
(defop "test-all" "Run the tests of the project." [{:keys [include exclude] :as msg}]
  (run-tests! msg #(symbols/vars {:ns-query {:project? true} :test? true :include-meta-key include :exclude-meta-key exclude})))
(defop "retest" "Run the tests again that did not pass." [msg]
  (run-tests! msg
              #(for [[ns tests] @last-tests [t results] tests
                     :when (some (comp #{:fail :error} :type) results)
                     :let [v (ns-resolve ns t)] :when v] v)))
(defop "test-stacktrace" "The causes of the exception in a test result." [{:keys [ns var index] :as msg}]
  (if-let [e (get-in @last-tests [(symbol ns) (symbol var) index :error])]
    (do (send-causes! msg e) {})
    {:status ["no-error"]}))

;; -- the state of the project -----------------------------------------------------

(defn- var-state [v]
  (let [m (meta v)]
    (cond-> (into {} (for [k [:deprecated :macro :test :indent :style/indent :private] :let [x (k m)] :when x] [k (pr-str x)]))
      (and (not (:macro m)) (or (:arglists m) (and (bound? v) (fn? @v)))) (assoc :fn "true"))))

(defn- state-of [ns core?]
  (let [core (the-ns 'clojure.core)]
    {:aliases (update-vals (update-keys (ns-aliases ns) str) (comp str ns-name))
     :interns (into {} (for [[s v] (ns-map ns) :when (and (var? v) (or core? (not (identical? core (:ns (meta v))))))]
                         [(str s) (var-state v)]))}))

(def ^:private core-state (delay (state-of (the-ns 'clojure.core) true)))

(defn- changed-state!
  "The state of the namespaces that changed since the session was told."
  [{:keys [session]}]
  (let [before (:project @(:state session))
        wanted (let [own (remove symbols/inlined? (all-ns))
                     project (filter #(or (= 'user (ns-name %)) (symbols/project-namespace? %)
                                          (not (symbols/namespace-file (ns-name %)))) own)]
                 (distinct (concat project (mapcat #(vals (ns-aliases %)) project))))
        now (assoc (into {} (for [n wanted :when (not= 'clojure.core (ns-name n))] [(str (ns-name n)) (state-of n false)]))
                   "clojure.core" @core-state)]
    (swap! (:state session) assoc :project now)
    {:repl-type "clj" :status ["state"]
     :changed-namespaces (into {} (remove (fn [[k v]] (= v (get before k)))) now)}))

(nrepl/defop "cider/get-state" "Which names there are, for colors and indentation." [msg] (changed-state! msg))

;; CIDER 1.x and 2.x color and indent by this message, which follows each evaluation.
(nrepl/after-evaluation! ::state
                         (fn [msg] (when (and (:session-id msg) (contains? #{nil "CIDER"} (client msg))) (reply! msg (changed-state! msg)))))

;; -- layout -----------------------------------------------------------------------

(defop "format-code" "Set the white space of code right." [{:keys [code options]}]
  (let [rules (update-vals (update-keys (:indents options) #(symbol (subs (str %) 1)))
                           #(mapv (fn [[type & more]] (into [(keyword type)] more)) %))
        aliases (update-keys (:alias-map options) name)]
    {:formatted-code
     (formatter/format-string code (-> (or (formatter/project-options ".") {})
                                       (update :extra-indents merge rules)
                                       (update :alias-map merge aliases)))}))

(defop "format-edn" "Lay out data." [{:keys [edn options right-margin]}]
  (let [r (java.io.PushbackReader. (java.io.StringReader. edn)) width (or right-margin (:right-margin options) 72)]
    {:formatted-edn
     (str/join "\n" (for [x (take-while #(not= ::end %)
                                        (repeatedly #(clojure.edn/read {:eof ::end :default tagged-literal} r)))]
                      (layout/layout x 0 width)))}))

;; -- ClojureDocs ------------------------------------------------------------------

(defop "clojuredocs-lookup" "The examples and notes of a symbol. The first time downloads them." [{:keys [ns] :as msg}]
  (if-let [doc (clojuredocs/lookup (or ns "user") (sym-of msg))] {:clojuredocs (as-text doc)} {:status ["no-doc"]}))
(defop "clojuredocs-refresh-cache" "Download what ClojureDocs has now." [{:keys [export-edn-url]}]
  (clojuredocs/update! (or export-edn-url clojuredocs/default-url)) {:status ["ok"]})

;; -- the inspector ----------------------------------------------------------------

(defn- inspector-options [msg]
  (into {} (for [[k v] (select-keys msg [:page-size :max-atom-length :max-coll-size :max-value-length :max-nested-depth
                                         :pretty-print :sort-maps])]
             [k (if (#{:pretty-print :sort-maps} k) (= "true" (str v)) v)])))
(defn- inspected [i] {:value (pr-str (seq (:rendered i))) :path (pr-str (seq (:path i)))})
(defn- step! [{:keys [session]} f & args]
  (inspected (:inspector (swap! (:state session) update :inspector #(apply f (or % (inspect/start nil)) args)))))
(defn inspect! [msg x] (step! msg (fn [_] (inspect/start x (inspector-options msg)))))

(swap! nrepl/value-replies assoc ::inspect (fn [msg value] (when (:inspect msg) (inspect! msg value))))

(defop "inspect-push" "Go into the part with an index." [{:keys [idx] :as msg}] (step! msg inspect/down idx))
(defop "inspect-pop" "Go back." [msg] (step! msg inspect/up))
(defop "inspect-next-page" "" [msg] (step! msg inspect/next-page))
(defop "inspect-prev-page" "" [msg] (step! msg inspect/previous-page))
(defop "inspect-next-sibling" "" [msg] (step! msg inspect/sibling 1))
(defop "inspect-previous-sibling" "" [msg] (step! msg inspect/sibling -1))
(defop "inspect-toggle-view-mode" "Show as a table, or not." [msg] (step! msg inspect/toggle-view))
(defop "inspect-toggle-pretty-print" "" [msg] (step! msg #(inspect/refresh % {:pretty-print (not (:pretty-print %))})))
(defop "inspect-clear" "" [msg] (inspect! msg nil))
(nrepl/defop ["cider/inspect-refresh" "inspect-refresh" "inspect-set-page-size" "inspect-set-max-atom-length"
              "inspect-set-max-coll-size" "inspect-set-max-nested-depth"]
  "Show with other limits." [msg] (step! msg inspect/refresh (inspector-options msg)))
(defop "inspect-display-analytics" "Show statistics of what is in a collection, or no longer." [msg] (step! msg inspect/toggle-analytics))
(defop "inspect-print-current-value" "Reply with the value itself." [msg]
  (nrepl/print-value! msg (:subject (:inspector @(:state (:session msg))))) {})
(defop "inspect-def-current-value" "Give the value a name." [{:keys [ns var-name] :as msg}]
  (step! msg (fn [i] (intern (symbols/the-namespace ns) (symbol var-name) (:subject i)) i)))
(defop "inspect-tap-current-value" "" [msg] (step! msg (fn [i] (tap> (:subject i)) i)))
(defop "inspect-tap-indexed" "" [{:keys [idx] :as msg}] (step! msg (fn [i] (tap> (:value (get (:index i) idx))) i)))
(defop "inspect-last-exception" "Inspect a cause of the exception that was last shown." [{:keys [index ex-data] :as msg}]
  (let [causes (take-while some? (iterate #(some-> ^Throwable % .getCause) (:analyzed @(:state (:session msg)))))
        c (nth causes (or index 0) nil)
        x (if (= "true" (str ex-data)) (clojure.core/ex-data c) c)]
    (if x (inspect! msg x) {:status ["no-error"]})))

;; -- subscriptions ------------------------------------------------------------------
;; The request stays open for what comes, and is done when it is unsubscribed.

(defonce ^:private subscribers (atom {}))
(defn- subscribe! [kind msg key]
  (let [id (str (random-uuid))] (swap! subscribers assoc-in [kind id] msg) (reply! msg {key id}) id))
(defn- unsubscribe! [kind id]
  (when-let [msg (get-in @subscribers [kind id])] (swap! subscribers update kind dissoc id) (done! msg)))
(defn- publish! [kind response] (doseq [msg (vals (get @subscribers kind))] (reply! msg response)))

(defonce ^:private tapped (atom {:next 0 :values {}}))
(defn- on-tap [x]
  (let [n (dec (:next (swap! tapped (fn [{:keys [next values]}]
                                      {:next (inc next) :values (dissoc (assoc values next x) (- next 100))}))))
        s (binding [*print-length* 8 *print-level* 4] (try (pr-str x) (catch Exception _ (str "#<" (class x) ">"))))]
    (publish! :tap {:status ["cider/tap-value"]
                    :cider/tap-value (cond-> {:idx n :summary (if (< 200 (count s)) (str (subs s 0 200) " …") s)
                                              :type (if (nil? x) "nil" (.getName (class x)))}
                                       (counted? x) (assoc :count (count x)))})))
(nrepl/defop "cider/tap-subscribe" "Be told of each value given to tap>." [msg]
  (add-tap on-tap) (subscribe! :tap msg :cider/tap-subscribe) nil)
(nrepl/defop "cider/tap-unsubscribe" "" [msg]
  (unsubscribe! :tap (or (:cider/tap-subscription msg) (:subscription msg)))
  (when (empty? (:tap @subscribers)) (remove-tap on-tap) (swap! tapped assoc :values {}))
  {})
(nrepl/defop "cider/tap-inspect" "Inspect a value that was tapped." [{:keys [idx] :as msg}]
  (let [vs (:values @tapped)] (if (contains? vs idx) (inspect! msg (get vs idx)) {:status ["no-tap-value"]})))

(defn- traced-reply [v] {:var-name (str v) :var-status (if (trace/traced? v) "traced" "untraced")})
(defop "toggle-trace-var" "Show the calls of a function, or stop." [{:keys [ns] :as msg}]
  (let [v (ns-resolve (symbols/the-namespace ns) (symbol (sym-of msg)))]
    (cond (not (var? v)) {:status ["toggle-trace-error"] :var-status "not-found"}
          (trace/traced? v) (do (trace/untrace! v) (traced-reply v))
          (trace/traceable? v) (do (trace/trace! v) (traced-reply v))
          :else {:var-name (str v) :var-status "not-traceable"})))
(defop "toggle-trace-ns" "Show the calls of all functions of a namespace, or stop." [{:keys [ns]}]
  (if-let [n (find-ns (symbol ns))]
    (let [vs (filter trace/traceable? (vals (ns-interns n)))]
      (cond (some trace/traced? vs) (do (run! trace/untrace! vs) {:ns-status "untraced"})
            (seq vs) (do (run! trace/trace! vs) {:ns-status "traced"})
            :else {:ns-status "not-traceable"}))
    {:ns-status "not-found"}))
(nrepl/defop "cider/list-traced" "" [_]
  {:traced-vars (map str (trace/traced-vars)) :traced-nses (distinct (map #(str (:ns (meta %))) (trace/traced-vars)))})
(nrepl/defop "cider/untrace-all" "" [_] (let [vs (vec (trace/traced-vars))] (run! trace/untrace! vs) {:untraced-count (count vs)}))
(nrepl/defop "cider/trace-subscribe" "Be told of calls, instead of having them printed." [msg]
  (subscribe! :trace msg :cider/trace-subscribe)
  (swap! trace/listeners assoc ::nrepl #(publish! :trace {:status ["cider/trace-event"] :cider/trace-event (sendable %)}))
  nil)
(nrepl/defop "cider/trace-unsubscribe" "" [msg]
  (unsubscribe! :trace (or (:cider/trace-subscription msg) (:subscription msg)))
  (when (empty? (:trace @subscribers)) (swap! trace/listeners dissoc ::nrepl))
  {})

;; -- reloading ----------------------------------------------------------------------

(defn- call-named! [msg k n]
  (when n
    (reply! msg {:status [(str "invoking-" k)] (keyword k) n})
    (let [v (requiring-resolve (symbol n))]
      (when v (v))
      (reply! msg {:status [(if v (str "invoked-" k) "invoked-not-resolved")] (keyword k) n}))))

(def ^:private started (System/currentTimeMillis))
(def ^:private reloader
  ;; It takes note of changes from when it is loaded, which is at the first
  ;; reload. What was edited since the server started has changed as well.
  (delay (let [run (requiring-resolve 'spool.reload/reload)]
           (swap! @(resolve 'spool.reload/*state) update :since #(min (or % started) started))
           run)))

(defn- reload! [msg only]
  (enqueue! msg
            (fn []
              (call-named! msg "before" (:before msg))
              (let [run @reloader
                    {:keys [unloaded loaded failed exception]}
                    (run (cond-> {:throw false :log-fn (fn [& xs] (reply! msg {:progress (str/join " " xs)}))} only (assoc :only only)))]
                (reply! msg {:reloading (map str loaded) :unloaded (map str unloaded) :loaded (map str loaded)})
                (if exception
                  (do (swap! (:state (:session msg)) assoc :analyzed exception)
                      (reply! msg (cond-> {:status ["error"] :error (sendable (errors/causes exception))} failed (assoc :error-ns (str failed)))))
                  (do (reply! msg {:status ["ok"]})
                      (call-named! msg "after" (:after msg))))))))
(nrepl/defop ["cider/refresh" "refresh" "cider/reload" "cider.clj-reload/reload"]
  "Load the namespaces again whose files changed, and those that use them." [msg]
  (reload! msg (cond (= "true" (str (:all msg))) :all (= "true" (str (:clear msg))) :loaded)))
(nrepl/defop ["cider/refresh-all" "refresh-all" "cider.clj-reload/reload-all"] "Load all namespaces of the project." [msg] (reload! msg :all))
(nrepl/defop ["cider/refresh-clear" "refresh-clear" "cider.clj-reload/reload-clear"]
  "Nothing is remembered between reloads that would need clearing." [_] {})
