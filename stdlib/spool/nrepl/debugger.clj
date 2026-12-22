(ns spool.nrepl.debugger
  "Debugging through an editor: code with the tags #dbg, #break, #dbgexn, #exn and
  #light is instrumented when it is evaluated, and a step of it asks the client
  that sent init-debugger. Each connection has its own."
  (:require [clojure.string :as str]
            [spool.ide.debug :as debug]
            [spool.nrepl :as nrepl :refer [reply! done!]]
            [spool.nrepl.tools :as tools :refer [defop]]))

(defonce ^{:private true :doc "The init-debugger messages, the latest last, one for each connection."} clients (atom []))
(defonce ^:private waiting (atom {}))
(def ^:private ^:dynamic *evaluating* "The message that this thread evaluates." nil)

(defn- without [send!] (fn [msgs] (vec (remove #(identical? send! (:send! %)) msgs))))
(defn- client
  "Who is asked: the editor whose code runs, or for other code the latest one."
  []
  (let [msgs @clients] (or (some #(when (identical? (:send! *evaluating*) (:send! %)) %) msgs) (peek msgs))))

(defn- shown [x]
  (let [s (binding [*print-length* 50 *print-level* 6] (try (pr-str x) (catch Exception e (str "#<" (class x) " that can't be printed: " (ex-message e) ">"))))]
    (if (< 2000 (count s)) (str (subs s 0 2000) "...") s)))

(defn- place [{:keys [code file line column ns original-id]} at]
  (into {:coor at :original-ns (str ns)}
        (filter (comp some? val)) {:code code :file file :line line :column column :original-id original-id}))

(defn- read-answer
  "Asks the client, and waits for what it says."
  [request]
  (let [key (str (random-uuid)) answer (promise)
        msg (or (client) (throw (IllegalStateException. "The program got to a breakpoint, but no editor has started the debugger")))]
    (swap! waiting assoc key {:answer answer :send! (:send! msg)})
    (try
      (reply! msg (assoc request :status ["need-debug-input"] :key key))
      (let [x @answer]
        (when (= ::gone x) (throw (IllegalStateException. "The editor that was debugging has gone")))
        (read-string x))
      (finally (swap! waiting dissoc key)))))

(nrepl/on-disconnect! ::debugger
                      (fn [send!]
                        (swap! clients (without send!))
                        (doseq [{:keys [answer] s :send!} (vals @waiting) :when (identical? s send!)] (deliver answer ::gone))))

(defn- causes [e] (tools/exception-replies e))

(def ^:private commands
  ["next" "in" "out" "here" "continue" "continue-all" "eval" "inject" "inspect" "inspect-prompt" "locals" "stacktrace" "trace"])

(defn- at-step
  "What the client wants to be done at a step. Questions about it come first."
  [{:keys [form at value locals thrown]}]
  (let [here (assoc (place form at)
                    :locals (mapv (fn [[n x]] [(str n) (shown x)]) locals)
                    :input-type (cond-> commands *evaluating* (conj "quit")))
        here (cond-> here thrown (assoc :caught-msg (or (ex-message thrown) (str (class thrown)))))
        evaluated (fn [prompt code]
                    (try
                      (let [form' (if (some? code) code
                                      (read-answer (assoc here :input-type "expression" :prompt prompt)))]
                        [(debug/evaluate-with-locals form' locals (:ns form))])
                      (catch ThreadDeath e (throw e))
                      (catch Throwable e
                        (reply! (client) {:status ["eval-error"] :causes (vec (take-last 1 (causes e))) :caught-msg (or (ex-message e) (str e))})
                        nil)))
        inspected (fn [x] {:inspect (:value (tools/inspect! (client) x))})]
    (loop [extra nil debug-value (shown value)]
      (let [answer (read-answer (merge here {:debug-value debug-value} extra))
            {:keys [response code coord force?]} (if (map? answer) answer {:response answer})]
        (case response
          (:next :in :continue :continue-all :trace :quit) [response]
          :out [:out nil force?]
          :here [:here coord force?]
          :inject (if-let [[x] (evaluated "Expression to inject: " code)] [:inject x] (recur nil debug-value))
          :eval (recur nil (if-let [[x] (evaluated "Expression to evaluate: " code)] (shown x) debug-value))
          :inspect (recur (inspected value) debug-value)
          :inspect-prompt (recur (when-let [[x] (evaluated "Inspect value: " code)] (inspected x)) debug-value)
          :locals (recur (inspected (into {} (map (fn [[n x]] [(symbol n) x])) locals)) debug-value)
          :stacktrace (do (reply! (client) {:status ["stack"] :causes (causes (if (instance? Throwable value) value (Exception. "The calls that led here")))})
                          (recur nil debug-value))
          (do (reply! (client) {:status ["eval-error"] :caught-msg (str "The debugger has no command " (pr-str response))})
              (recur nil debug-value)))))))

(defn- light! [{:keys [form at value entered]}]
  (when-let [msg (client)]
    (reply! msg (merge (place (dissoc form :code) at) {:status ["enlighten"]}
                       (if entered {:erase-previous "true"}
                           {:debug-value (let [s (shown value)] (if (< 80 (count s)) (str (subs s 0 80) "...") s))})))))

(reset! debug/handler at-step)
(reset! debug/light-handler light!)
(reset! debug/notify (fn [text] (when-let [msg (client)] (reply! msg {:status ["notification"] :msg text :type "error"}))))

;; -- evaluation ---------------------------------------------------------------------------

(defn- evaluator
  "Evaluates forms of a text, instrumented when they have tags."
  [msg text path light?]
  (let [first-line (if (integer? (:line msg)) (:line msg) 1)
        shift (if (integer? (:column msg)) (dec (max 1 (:column msg))) 0)
        mode (atom nil) step-in (atom false)]
    (fn [form]
      (let [form (if (and light? (instance? clojure.lang.IObj form)) ((get debug/tags 'light) form) form)]
        (binding [*evaluating* msg debug/*mode* mode debug/*step-in* step-in]
          (if-not (debug/tagged? form) (eval form)
                  (let [{:keys [line column]} (meta form)
                        in-text (when line (inc (- line first-line)))
                        code (when line (debug/text-at text in-text column))]
                    (eval (debug/instrument form (into {:original-id (:id msg)}
                                                       (filter (comp some? val))
                                                       {:code code :file path :line line
                                                        :column (when column (if (= 1 in-text) (+ column shift) column))}))))))))))

(defn- evaluation [{:keys [code file file-path enlighten] :as msg}]
  (let [text (or code file) light? (and (some? enlighten) (not= "false" enlighten))]
    (when text
      ;; Also for code without tags: it may call functions that were instrumented before.
      (let [load? (nil? code) evaluate (evaluator (cond-> msg load? (dissoc :line :column)) text (if load? file-path file) light?)]
        (cond-> {:readers debug/tags :evaluate evaluate}
          load?
          (assoc :load
                 (when (re-find #"#(dbg|break|exn|light)" text)
                   (fn [reader path source-name]
                     (binding [*file* path *source-path* source-name *ns* *ns*
                               *data-readers* (merge *data-readers* debug/tags)]
                       (let [rdr (clojure.lang.LineNumberingPushbackReader. reader)]
                         (loop [value nil]
                           (let [form (nrepl/read-form rdr ::end)]
                             (if (= ::end form) value (recur (evaluate form)))))))))))))))

(reset! nrepl/evaluation evaluation)

;; -- ops ------------------------------------------------------------------------------------

(defop "init-debugger" "Have this client asked at each step that a tag stops at." [msg]
  (let [[before] (swap-vals! clients #(conj ((without (:send! msg)) %) msg))]
    (doseq [m before :when (identical? (:send! m) (:send! msg))] (done! m {}))
    ;; It is answered as long as the client is there.
    nil))

(defop "debug-input" "Say what is to be done at a step." [{:keys [key input]}]
  (if-let [{:keys [answer]} (get @waiting key)]
    (do (deliver answer input) {})
    {:status ["error" "no-such-step"]}))

(defop "debug-instrumented-defs" "The functions that have breaks." [_]
  {:list (vec (for [[n vs] (group-by #(str (ns-name (:ns (meta %)))) (debug/instrumented-vars))]
                (into [n] (map #(str (:name (meta %)))) vs)))})
