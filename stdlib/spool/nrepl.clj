(ns spool.nrepl
  "The nREPL server of Spool. Each session evaluates on a thread of its own,
  with bindings that last from one message to the next.

  An op is a function of the message, registered with `defop`. It replies with
  `reply!` as often as it likes, the last time with :done in the status."
  (:require [clojure.main :as main]
            [clojure.pprint :as pprint]
            [clojure.string :as str]
            [spool.ide.layout :as layout]
            [spool.nrepl.bencode :as bencode])
  (:import (java.io BufferedInputStream File Reader StringReader Writer)
           (java.net InetAddress ServerSocket Socket)
           (java.util.concurrent LinkedBlockingQueue)))

(defonce ^{:doc "Op name to {:run f :doc string :eval boolean}."} ops (atom (sorted-map)))
(defonce ^:private sessions (atom {}))

(defn reply!
  "Send a response to a message."
  [{:keys [id session-id send!]} response]
  (send! (cond-> response id (assoc :id id) session-id (assoc :session session-id)))
  nil)

(defn done!
  ([msg] (done! msg {}))
  ([msg response]
   (reply! msg (update response :status #(conj (vec (if (or (nil? %) (coll? %)) % [%])) "done")))))

(defmacro defop
  "Define an op under one name or several. BODY sends its own replies, unless it
  returns a map: that is the reply, and it is the last one."
  [names doc [msg] & body]
  `(let [op# {:doc ~doc :run (fn [~msg] ~@body)}]
     (doseq [n# ~(if (string? names) [names] names)] (swap! ops assoc n# op#))))

(defonce ^{:doc "Name to a function of the message, for more in the :aux of `describe`."} aux (atom {}))
(defonce ^{:doc "Functions of a message and a value. The first that returns a map has it sent instead of the printed value."}
  value-replies (atom {}))
(defonce ^:private afterwards (atom {}))
(defonce ^{:doc "Functions of the function that sent replies over a connection which has ended."} disconnected (atom {}))
(defn on-disconnect! "Has a function called when a connection ends." [k f] (swap! disconnected assoc k f))
(defonce ^{:doc "Gives {:readers {TAG FUNCTION} :evaluate (fn [form]) :load (fn [reader path name])} for a
  message that is not to be evaluated as usual, or nil."} evaluation (atom nil))
(defn after-evaluation!
  "Have F called with each message that evaluated something, once it is done."
  [k f]
  (swap! afterwards assoc k f))

;; -- sessions -------------------------------------------------------------------

(defn- writer [channel current]
  (let [buffer (StringBuilder.)
        lock (Object.)
        flush! (fn []
                 (let [s (locking lock (let [s (str buffer)] (.setLength buffer 0) s))]
                   (when (and (seq s) @current) (reply! @current {channel s}))))
        put! (fn [s]
               (when (< 1024 (locking lock (.append buffer ^String s) (.length buffer))) (flush!)))]
    (proxy [Writer] []
      (write ([x] (put! (cond (string? x) x (integer? x) (str (char x)) :else (String. ^chars x))))
        ([x off n] (put! (if (string? x) (subs x off (+ off n)) (String. ^chars x (int off) (int n))))))
      (append ([x] (put! (str x)) this)
        ([x start end] (put! (subs (str x) start end)) this))
      (flush [] (flush!))
      (close [] (flush!)))))

(defn- stdin-reader [current ^LinkedBlockingQueue input]
  (let [text (atom "")
        fill! (fn []
                (when (empty? @text)
                  (when-not (.peek input) (reply! @current {:status ["need-input"]}))
                  (reset! text (.take input))))]
    (clojure.lang.LineNumberingPushbackReader.
     (proxy [Reader] []
       (read ([] (fill!) (if (empty? @text) -1 (let [c (int (first @text))] (swap! text subs 1) c)))
         ([buf] (.read ^Reader this buf 0 (alength ^chars buf)))
         ([buf off n]
          (fill!)
          (let [s @text k (min n (count s))]
            (if (zero? k) -1
                (do (dotimes [i k] (aset ^chars buf (+ off i) (.charAt ^String s i)))
                    (swap! text subs k)
                    k)))))
       (ready [] (or (boolean (seq @text)) (some? (.peek input))))
       (close [])))))

(defn- initial-bindings [current input]
  (let [out (writer :out current)]
    (merge
     (main/with-bindings
       (get-thread-bindings))
     {#'*out* out #'*err* (java.io.PrintWriter. ^Writer (writer :err current) true)
      #'*in* (stdin-reader current input) #'*ns* (the-ns 'user) #'*repl* true
      #'*1 nil #'*2 nil #'*3 nil #'*e nil})))

(defn- start-worker! [{:keys [^LinkedBlockingQueue jobs running] :as session}]
  (let [me (atom nil)
        run (fn []
              (loop []
                (let [{:keys [msg task]} (.take jobs)]
                  (when-not (= task :stop)
                    (reset! running {:msg msg :thread (Thread/currentThread)})
                    (try (task)
                         (catch ThreadDeath _ nil)
                         (finally
                           (swap! running #(when-not (identical? (:thread %) (Thread/currentThread)) %))))
                    (when (identical? @(:worker session) @me) (recur))))))
        t (Thread. ^Runnable run (str "nREPL session " (:id session)))]
    (reset! me t)
    (reset! (:worker session) t)
    (.setDaemon t true)
    (.start t)))

(defn- new-session [parent]
  (let [current (atom nil) input (LinkedBlockingQueue.)
        own (initial-bindings current input)
        bindings (if parent
                   (merge @(:bindings parent) (select-keys own [#'*out* #'*err* #'*in*]))
                   own)
        session {:id (str (random-uuid)) :current current :input input :bindings (atom bindings)
                 :jobs (LinkedBlockingQueue.) :running (atom nil) :worker (atom nil) :state (atom {})}]
    (start-worker! session)
    session))

(defn- close-session! [{:keys [id ^LinkedBlockingQueue jobs]}]
  (swap! sessions dissoc id)
  (.put jobs {:task :stop}))

(defn enqueue!
  "Run a function on the thread of the message's session, with its bindings.
  What the function leaves in them stays."
  [{:keys [session] :as msg} f]
  (let [{:keys [^LinkedBlockingQueue jobs current bindings]} session]
    (.put jobs
          {:msg msg
           :task (fn []
                   (reset! current msg)
                   (let [replied (atom false)]
                     (try
                       (with-bindings @bindings
                         (try (f)
                              (finally
                                (.flush ^Writer *out*) (.flush ^Writer *err*)
                                (reset! bindings (get-thread-bindings)))))
                       (reset! replied true)
                       (done! msg)
                       (doseq [f (vals @afterwards)] (f msg))
                       (catch ThreadDeath e
                         (when-not @replied (done! msg {:status ["interrupted"]}))
                         (throw e))
                       (catch Throwable e
                         (when-not @replied
                           (reply! msg {:err (str "Internal error: " e "\n")})
                           (done! msg {:status ["error"]}))))))})))

;; -- printing -------------------------------------------------------------------

(def ^:private print-ns "nrepl.middleware.print")
(defn- print-option [msg k] (get msg (keyword print-ns k)))

(defn- number-of [x] (cond (number? x) x (string? x) (parse-long x)))
(defn- option [options ks] (some #(number-of (get options %)) ks))

(def ^:private spent "Thrown to end the printing of a value that is longer than its quota."
  (Error. "The quota of the printer is used up"))

(defn- limited-writer
  "Calls EMIT with the printed text, N characters at a time, and throws SPENT after QUOTA of them."
  ^Writer [emit n quota]
  (let [buffer (StringBuilder.)
        left (volatile! quota)
        flush! (fn [] (when (pos? (.length buffer)) (let [s (str buffer)] (.setLength buffer 0) (emit s))))
        parts! (fn []
                 (let [s (str buffer) size (count s)]
                   (.setLength buffer 0)
                   (loop [from 0]
                     (if (<= n (- size from))
                       (do (emit (subs s from (+ from n))) (recur (+ from (long n))))
                       (.append buffer (subs s from))))))
        put! (fn [^String s]
               (let [more @left s (if (and more (< more (count s))) (subs s 0 more) s)]
                 (.append buffer s)
                 (when more (vreset! left (- more (count s))))
                 (when (<= n (.length buffer)) (parts!))))
        write! (fn [^String s]
                 (let [over? (and @left (< @left (count s)))] (put! s) (when over? (throw spent))))]
    (proxy [Writer] []
      (write ([x] (write! (cond (string? x) x (integer? x) (str (char x)) :else (String. ^chars x))))
        ([x off n] (write! (if (string? x) (subs x off (+ off n)) (String. ^chars x (int off) (int n))))))
      (append ([x] (write! (str x)) this)
        ([x start end] (write! (subs (str x) start end)) this))
      ;; Printers flush whenever they like. What is left goes out at the end.
      (flush [])
      (close [] (flush!)))))

(defn- within?
  "Does printing X take no more than N characters?"
  [x n]
  (try (with-open [w (limited-writer (fn [_]) 1024 n)] (print-method x w)) true
       (catch Error e (if (identical? spent e) false (throw e)))))

(def ^:private most-laid-out "A longer value is written while it is laid out, not after." 200000)

(defn- laid-out
  "The printer for data: lines as wide as the client wants."
  [value ^Writer w options]
  (let [width (or (option options [:right-margin :width :max-width]) 72)]
    (binding [*print-length* (or (option options [:length :print-length :max-length :seq-limit]) *print-length*)
              *print-level* (or (option options [:level :print-level :max-depth :print-depth]) *print-level*)
              *print-meta* (if (contains? options :print-meta) (contains? #{"true" "1" 1 true} (:print-meta options)) *print-meta*)]
      (if (within? value most-laid-out)
        (.write w ^String (layout/layout value 0 width))
        (binding [pprint/*print-right-margin* width] (pprint/pprint value w))))))

(defn- flat [value w options]
  (binding [*print-meta* (contains? #{"true" "1" 1 true} (:print-meta options))] (print-method value w)))

(def ^:private printers
  "The names of printers that editors ask for. The libraries which have them on the
  JVM need not be there."
  (assoc (into {} (map (fn [n] [(str "cider.nrepl.pprint/" n) laid-out]))
               ["pprint" "clojure-pprint" "orchard-pprint" "fipp-pprint" "puget-pprint" "zprint-pprint"])
         "cider.nrepl.pprint/pr" flat "nrepl.util.print/pr" flat))

(defn- printer [msg]
  (when-let [p (print-option msg "print")]
    (or (printers p)
        (some-> (try (requiring-resolve (symbol p)) (catch Exception _ nil)) deref)
        (do (reply! msg {:status ["nrepl.middleware.print/error"]
                         :nrepl.middleware.print/error (str "Couldn't resolve var " p)})
            nil))))

(defn- print-to
  "Prints VALUE for the message through EMIT, and says whether its quota was too small."
  [msg f value n emit]
  (let [w (limited-writer emit n (option msg [(keyword print-ns "quota")]))
        options (into {} (map (fn [[k v]] [(keyword k) v])) (print-option msg "options"))]
    (try (if f (f value w options) (print-method value w))
         false
         (catch Error e (if (identical? spent e) true (throw e)))
         (finally (.close w)))))

;; -- evaluation -----------------------------------------------------------------

(defn- print-reply! [msg f value]
  (if (contains? #{"1" 1 "true"} (print-option msg "stream?"))
    (let [emit (fn [s] (.flush ^Writer *out*) (reply! msg {:value s}))]
      (when (print-to msg f value (or (option msg [(keyword print-ns "buffer-size")]) 1024) emit)
        (reply! msg {:status ["nrepl.middleware.print/truncated"]}))
      (reply! msg {:ns (str (ns-name *ns*))}))
    (let [text (StringBuilder.)
          cut (print-to msg f value 1024 (fn [s] (.append text ^String s)))]
      (.flush ^Writer *out*)
      (reply! msg (cond-> {:value (str text) :ns (str (ns-name *ns*))}
                    cut (assoc :status ["nrepl.middleware.print/truncated"] :nrepl.middleware.print/truncated-keys ["value"]))))))

(defn print-value!
  "Reply with a value as the message asks for it to be printed, laid out if it asks for nothing."
  [msg value] (print-reply! msg (or (printer msg) laid-out) value))

(defn- send-value! [msg f value]
  (if-let [other (some #(% msg value) (vals @value-replies))]
    (do (.flush ^Writer *out*) (reply! msg other))
    (print-reply! msg f value)))

(defn- report! [msg ^Throwable e]
  (set! *e e)
  (.flush ^Writer *out*)
  (reply! msg {:err (main/err->msg e)})
  (reply! msg {:status ["eval-error"] :ex (str (class e)) :root-ex (str (class (main/root-cause e)))}))

(defn read-form "The next form, or END." [rdr end]
  (try (read {:read-cond :allow :eof end} rdr)
       (catch ThreadDeath e (throw e))
       ;; As clojure.main does, so that it is reported as an error of the source.
       (catch Throwable e
         (throw (ex-info nil {:clojure.error/phase :read-source :clojure.error/source *source-path*
                              :clojure.error/line (.getLineNumber ^clojure.lang.LineNumberingPushbackReader rdr)}
                         e)))))

(defn- evaluate-all! [msg ^Reader reader path]
  (let [f (printer msg)
        {:keys [readers evaluate]} (when-let [f @evaluation] (f msg))
        evaluate (or evaluate eval)
        rdr (clojure.lang.LineNumberingPushbackReader. reader)
        end (Object.)]
    (when-let [line (:line msg)] (when (integer? line) (.setLineNumber rdr (int line))))
    (binding [*data-readers* (merge *data-readers* readers)
              *file* (or path "NO_SOURCE_PATH")
              *source-path* (if path (.getName (File. ^String path)) "NO_SOURCE_FILE")]
      (try
        (loop []
          (let [form (read-form rdr end)]
            (when-not (identical? form end)
              (let [value (evaluate form)]
                (set! *3 *2) (set! *2 *1) (set! *1 value)
                (send-value! msg f value))
              (recur))))
        (catch ThreadDeath e (throw e))
        (catch Throwable e (report! msg e))))))

(defop "eval" "Evaluate the forms in `code`, in the namespace `ns` if there is one."
  [{:keys [code ns session] :as msg}]
  (cond
    (nil? code) {:status ["error" "no-code"]}
    (and ns (nil? (find-ns (symbol ns)))) {:status ["error" "namespace-not-found"] :ns ns}
    :else
    (enqueue! msg
              (fn []
                (let [before *ns*]
                  (when ns (set! *ns* (find-ns (symbol ns))))
                  (let [asked *ns*]
                    (evaluate-all! msg (StringReader. code) (:file msg))
            ;; The namespace of the message is for this message only, unless the
            ;; code went to another.
                    (when (and ns (identical? *ns* asked)) (set! *ns* before))))))))

(defn- load-as-usual [reader path file-name] (clojure.lang.Compiler/load reader path file-name))

(defop "load-file" "Evaluate the contents of a whole file, `file`."
  [{:keys [file file-path file-name] :as msg}]
  (if (nil? file) {:status ["error" "no-file"]}
      (enqueue! msg
                (fn []
                  (let [before *ns*]
                    (try
                      (let [value ((or (when-let [f @evaluation] (:load (f msg))) load-as-usual) (StringReader. file) (or file-path "NO_SOURCE_PATH")
                                                                                                 (or file-name "NO_SOURCE_FILE"))]
                        (set! *ns* before)
                        (send-value! msg (printer msg) value))
                      (catch ThreadDeath e (throw e))
                      (catch Throwable e (report! msg e))
                      (finally (set! *ns* before))))))))

(defop "interrupt" "Stop what the session evaluates."
  [{:keys [interrupt-id session] :as msg}]
  (let [{running :msg ^Thread thread :thread} @(:running session)]
    (cond
      (nil? running) {:status ["session-idle"]}
      (and interrupt-id (not= interrupt-id (:id running))) {:status ["error" "interrupt-id-mismatch"]}
      :else
      (do (.stop thread)
          (.join thread 1000)
          ;; A thread that can't be stopped is left alone, and the session goes
          ;; on without it.
          (when (identical? thread @(:worker session)) (start-worker! session))
          {}))))

(defop "stdin" "Give the session input." [{:keys [stdin session]}]
  (.put ^LinkedBlockingQueue (:input session) (or stdin ""))
  {})

(defop "clone" "Make a session, with the state of the message's own." [{:keys [session-id session] :as msg}]
  (let [made (new-session (when session-id session))]
    (swap! sessions assoc (:id made) made)
    (reset! (:state made)
            (cond-> (if session-id (dissoc @(:state session) :project) {})
              (:client-name msg) (assoc :client (:client-name msg))))
    {:new-session (:id made)}))

(defop "close" "End the session." [{:keys [session]}]
  (when-let [thread (:thread @(:running session))] (.stop ^Thread thread))
  (close-session! session)
  {:status ["session-closed"]})

(defop "ls-sessions" "The ids of all sessions." [_] {:sessions (vec (keys @sessions))})

(defn- version-map [s]
  (let [[major minor incremental] (map parse-long (re-seq #"\d+" s))]
    {:major (or major 0) :minor (or minor 0) :incremental (or incremental 0) :version-string s}))

(defop "describe" "What this server is, and the ops that it has." [{:keys [verbose?] :as msg}]
  {:ops (into {} (map (fn [[n {:keys [doc]}]] [n (if verbose? {:doc doc} {})])) @ops)
   :versions {:clojure (assoc *clojure-version* :version-string (clojure-version))
              :nrepl (version-map "1.7.0")
              :java (version-map (System/getProperty "java.version"))}
   :aux (into {:current-ns "user"} (map (fn [[k f]] [k (f msg)])) @aux)})

;; -- connections ----------------------------------------------------------------

(defn handle [{:keys [op session] :as msg} send!]
  (let [known (when session (get @sessions session))
        ;; The nil of Emacs Lisp arrives as an empty list, and means that there is nothing.
        msg (into {:send! send! :session-id session} (remove (fn [[_ v]] (= [] v))) msg)]
    (cond
      (and session (nil? known)) (done! msg {:status ["error" "unknown-session"]})
      (nil? (get @ops op)) (done! msg {:status ["error" "unknown-op"] :op (str op)})
      :else
      (let [own (or known (new-session nil))
            msg (assoc msg :session own)]
        (try
          (let [r ((:run (get @ops op)) msg)]
            (when (map? r) (done! msg r)))
          (catch Throwable e
            (done! msg {:status ["error" (str op "-error")] :ex (str (class e)) :err (str e)}))
          (finally
            ;; A message without a session has one for itself.
            (when-not known (.put ^LinkedBlockingQueue (:jobs own) {:task :stop}))))))))

(defn- serve [^Socket socket]
  (with-open [socket socket]
    (let [in (BufferedInputStream. (.getInputStream socket))
          out (.getOutputStream socket)
          lock (Object.)
          send! (fn [m] (try (let [b (bencode/encode m)] (locking lock (.write out b) (.flush out)))
                             (catch java.io.IOException _ nil)))]
      (loop []
        (when-let [msg (try (bencode/read-message in) (catch java.io.IOException _ nil))]
          (handle msg send!)
          (recur)))
      (doseq [f (vals @disconnected)] (f send!)))))

(defn- daemon! [thread-name f]
  (doto (Thread. ^Runnable f ^String thread-name) (.setDaemon true) (.start)))

(defn start-server
  "Listen on a port, by default a free one of this machine only. Returns
  {:port :host :stop}, where :stop is a function."
  [& {:keys [port host] :or {port 0 host "127.0.0.1"}}]
  (let [server (ServerSocket. (int port) 50 (InetAddress/getByName host))
        open (atom #{})]
    (daemon! "nREPL server"
             (fn []
               (loop []
                 (when-let [s (try (.accept server) (catch java.io.IOException _ nil))]
                   (swap! open conj s)
                   (daemon! "nREPL connection" (fn [] (try (serve s) (finally (swap! open disj s)))))
                   (recur)))))
    {:port (.getLocalPort server) :host host
     :stop (fn [] (.close server) (run! #(.close ^Socket %) @open))}))
