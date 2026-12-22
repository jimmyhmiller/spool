;; spool.continuations: one-shot escape continuations.
;;
;;   (call-cc (fn [escape] ...))   ;; (escape v) makes call-cc answer v
;;   (letcc [escape] ...)          ;; the same, macro-shaped
;;
;; An escape is the `return` that a Clojure program otherwise writes with
;; reduced or an exception. It leaves from any depth, including out of a
;; callback that a library invoked. A `finally` in between runs, and a
;; `binding` is restored. Resuming a computation that has finished is not
;; supported: every misuse raises an IllegalStateException that says so.
(ns spool.continuations)

(deftype ^:private Escape [thread state jump]
  clojure.lang.IFn
  (invoke [this] (this nil))
  (invoke [_ v]
    (when-not (identical? thread (Thread/currentThread))
      (throw (IllegalStateException. "This escape was captured on another thread or fiber")))
    (case @state
      :live (do (reset! state :used) (throw (jump v)))
      :used (throw (IllegalStateException. "This escape has already been invoked"))
      (throw (IllegalStateException. "This escape is no longer live: its call-cc has returned")))))

(defn call-cc
  "Call f with an escape continuation and return f's value, or the value the
  escape was given.

  (call-cc (fn [escape] body...)) runs body. If body calls (escape v), call-cc
  answers v immediately, unwinding out of body, running any `finally` in
  between and restoring any `binding`. (escape) with no argument answers nil.
  If body returns normally instead, call-cc answers what body returned.

  The escape is ONE-SHOT and scoped to this call: valid at most once, and only
  while this call-cc is still running, only on the thread and fiber that
  captured it. Every other use raises IllegalStateException. It travels as an
  Error, so a (catch Throwable ...) in between stops it."
  [f]
  (let [state (atom :live) result (volatile! nil) thrown (volatile! nil)
        jump (fn [v] (vreset! result v) (vreset! thrown (proxy [Error] ["escape"])))]
    (try (f (Escape. (Thread/currentThread) state jump))
         (catch Error e (if (and (some? @thrown) (identical? e @thrown)) @result (throw e)))
         (finally (reset! state :over)))))

(defmacro letcc
  "(letcc [escape] body...) is call-cc with the escape bound by name.

  Equivalent to (call-cc (fn [escape] body...)); body's last form is the value
  when nothing escapes.

      (letcc [return]
        (doseq [x xs]
          (when (pred x) (return x)))
        nil)"
  [binding & body]
  (when-not (and (vector? binding) (= 1 (count binding)) (symbol? (first binding)))
    (throw (ex-info "spool.continuations/letcc requires a [escape] binding of one symbol"
                    {:binding binding})))
  `(call-cc (fn ~binding ~@body)))

(defn escape-fn?
  "True when x is an escape continuation handed out by call-cc or letcc."
  [x]
  (instance? Escape x))
