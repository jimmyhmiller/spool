;;   Portions of this file are from core.async's src/main/clojure/clojure/core/async.clj,
;;   Copyright (c) Rich Hickey and contributors. All rights reserved.
;;   The use and distribution terms for that software are covered by the
;;   Eclipse Public License 1.0 (licenses/EPL-1.0.txt).

;; The channels, buffers and timers and what runs go blocks are native, in
;; src/rt/ports.coil, async.coil and fibers.coil. The native operations are vars
;; of this namespace from the start. Here are the go macro and what core.async
;; builds from channels, which follows upstream's file.

(ns clojure.core.async
  "Facilities for async programming and communication.

A go block has a fiber of its own, and so has the body of io-thread. It
parks wherever it waits: <!, >!, alts! and alt! can be anywhere in what
it calls, such as in a function that is passed to map, in the body of
for, or in finally, and take nothing from other blocks while they wait.
So do the blocking operations, deref and Thread/sleep, so that nothing
is wrong with <!! in a go block. The property
`clojure.core.async.go-checking` therefore has no effect. Outside of go
blocks <! and >! block, too.

Use the Java system property `clojure.core.async.executor-factory`
to specify a function that will provide an Executor instance for
application-wide use by core.async in lieu of its defaults. The
property value should name a fully qualified var. The function
will be passed a keyword indicating the context of use of the
executor, and should return either an Executor, or nil to
use the default. Results per keyword will be cached and used for
the remainder of the application. Possible context arguments are:

:io - used in async/io-thread and for :io workloads in flow/process

:mixed - used by async/thread and for :mixed workloads in
flow/process

:compute - used for :compute workloads in flow/process

:core-async-dispatch - used for completion fn handling (e.g. in put!
and take!). If not supplied, the Executor for :mixed will be
used instead.

The set of contexts may grow in the future so the function should
return nil for unexpected contexts."
  (:refer-clojure :exclude [reduce transduce into merge map take partition partition-by bounded-count])
  (:require [clojure.core.async.impl.protocols :as impl]
            [clojure.core.async.impl.channels :as channels]
            [clojure.core.async.impl.dispatch :as dispatch]
            [clojure.core.async.impl.mutex :as mutex])
  (:import [java.util.concurrent.atomic AtomicLong]
           [java.util.concurrent.locks Lock]
           [java.util Arrays]))

;; --- the native operations ----------------------------------------------------

(defn- document! [v arglists doc]
  (alter-meta! v assoc :arglists arglists :doc doc))

(document! #'buffer '([n])
  "Returns a fixed buffer of size n. When full, puts will block/park.")
(document! #'dropping-buffer '([n])
  "Returns a buffer of size n. When full, puts will complete but
  val will be dropped (no transfer).")
(document! #'sliding-buffer '([n])
  "Returns a buffer of size n. When full, puts will complete, and be
  buffered, but oldest elements in buffer will be dropped (not
  transferred).")
(document! #'chan '([] [buf-or-n] [buf-or-n xform] [buf-or-n xform ex-handler])
  "Creates a channel with an optional buffer, an optional transducer
  (like (map f), (filter p) etc or a composition thereof), and an
  optional exception-handler.  If buf-or-n is a number, will create
  and use a fixed buffer of that size. If a transducer is supplied a
  buffer must be specified. ex-handler must be a fn of one argument -
  if an exception occurs during transformation it will be called with
  the Throwable as an argument, and any non-nil return value will be
  placed in the channel. Channels implement Datafiable; use datafy
  to obtain the state of the channel and its buffer.")
(document! #'promise-chan '([] [xform] [xform ex-handler])
  "Creates a promise channel with an optional transducer, and an optional
  exception-handler. A promise channel can take exactly one value that consumers
  will receive. Once full, puts complete but val is dropped (no transfer).
  Consumers will block until either a value is placed in the channel or the
  channel is closed, then return the value (or nil) forever. See chan for the
  semantics of xform and ex-handler.")
(document! #'timeout '([msecs])
  "Returns a channel that will close after msecs")
(document! #'take! '([port fn1] [port fn1 on-caller?])
  "Asynchronously takes a val from port, passing to fn1. Will pass nil
   if closed. If on-caller? (default true) is true, and value is
   immediately available, will call fn1 on calling thread.

   fn1 may be run in a fixed-size dispatch thread pool and should not
   perform blocking IO, including core.async blocking ops (those that
   end in !!).

   Returns nil.")
(document! #'put! '([port val] [port val fn1] [port val fn1 on-caller?])
  "Asynchronously puts a val into port, calling fn1 (if supplied) when
   complete, passing false iff port is already closed. nil values are
   not allowed. If on-caller? (default true) is true, and the put is
   immediately accepted, will call fn1 on calling thread.

   fn1 may be run in a fixed-size dispatch thread pool and should not
   perform blocking IO, including core.async blocking ops (those that
   end in !!).

   Returns true unless port is already closed.")
(document! #'close! '([chan])
  "Closes a channel. The channel will no longer accept any puts (they
  will be ignored). Data in the channel remains available for taking, until
  exhausted, after which takes will return nil. If there are any
  pending takes, they will be dispatched with nil. Closing a closed
  channel is a no-op. Returns nil.

  Logically closing happens after all puts have been delivered. Therefore, any
  blocked or parked puts will remain blocked/parked until a taker releases them.")
(document! #'offer! '([port val])
  "Puts a val into port if it's possible to do so immediately.
   nil values are not allowed. Never blocks. Returns true if offer succeeds.")
(document! #'<!! '([port])
  "takes a val from port. Will return nil if closed. Will block
  if nothing is available. An interrupt of the thread ends the wait.")
(document! #'<! '([port])
  "takes a val from port. Will return nil if closed. Will park if
  nothing is available.")
(document! #'>!! '([port val])
  "puts a val into port. nil values are not allowed. Will block if no
  buffer space is available. Returns true unless port is already closed.
  An interrupt of the thread ends the wait.")
(document! #'>! '([port val])
  "puts a val into port. nil values are not allowed. Will park if no
  buffer space is available. Returns true unless port is already closed.")
(document! #'thread '([& body])
  "Executes the body in another thread, returning immediately to the
  calling thread. Returns a channel which will receive the result of
  the body when completed, then close.")
(document! #'go-monitor '([ch])
  "Returns a channel for how the go block or thread with the result
  channel ch ends: it gets the throwable if the body throws, and closes.")

(defn unblocking-buffer?
  "Returns true if a channel created with buff will never block. That is to say,
   puts into this buffer will never cause the buffer to be full. "
  [buff]
  (or (clojure.core.async/__unblocking-buffer? buff)
      (extends? impl/UnblockingBuffer (class buff))))

;; --- go, and the cheap park -------------------------------------------------
;; go spawns its body on the backend *go-backend* names, read at spawn time.
;;
;; A fiber parks by capturing a continuation, and Chez represents that as a stack
;; segment that stays live for as long as the process is parked. A park the pass
;; below can SEE does not need one: it rewrites the rest of the body into a
;; closure, and __sm-take / __sm-put store the closure and switch to the
;; scheduler without capturing anything (host/chez/java/sm.ss).
;;
;; The choice is per PARK SITE, not per body. A park the pass cannot see or cannot
;; rewrite — inside a called function, inside a try, inside a nested fn, reached
;; through eval — is left exactly as it is and parks by capturing, which is what
;; every park does today. So the pass is opportunistic: it can cost a park its
;; cheap representation, never its correctness. When it has nothing to gain it
;; returns nil and go expands the way it always has.
;;
;; Not covered: alts! / alt! (threading a continuation through the waiter
;; registration in __do-alts is its own round — the macros below are over those
;; fns, so they exist and park by capturing), and any park inside a try (the
;; rewrite would have to carry the exception frame explicitly).

;; The park ops, by identity. Resolving the caller's symbol and comparing the VAR
;; is the only sound test: a user function named <! must be left alone. A macro
;; that expands to a park is invisible to the pre-scan, which costs it the cheap
;; park and nothing else.
;;
;; <!! and >!! are park ops too, but of their OWN kind: a Thread.interrupt throws
;; out of them and not out of <! / >! (async.ss ac-intr-wait!), so they rewrite to
;; __sm-take!! / __sm-put!!, whose cheap park carries the interrupt arm
;; (sm.ss spool-sm-commit!/intr), and <! / >! keep the arm-less one.
(def ^:private sm-take-var #'clojure.core.async/<!)
(def ^:private sm-take!!-var #'clojure.core.async/<!!)
(def ^:private sm-put-var #'clojure.core.async/>!)
(def ^:private sm-put!!-var #'clojure.core.async/>!!)

;; park kind -> the op the pass emits for it
(def ^:private sm-park-ops
  {:take 'clojure.core.async/__sm-take
   :take!! 'clojure.core.async/__sm-take!!
   :put 'clojure.core.async/__sm-put
   :put!! 'clojure.core.async/__sm-put!!})

;; Forms the pass does not look inside. A park in one of them stays where it is;
;; a park-free one is emitted whole.
;;
;; This is clojure.core/special-syms minus the five heads the pass DOES rewrite
;; (do let* if loop* recur), plus defmacro, import* and syntax-quote. Listing the
;; rest exhaustively is the point: a special form that falls through to sm-cps's
;; :else arm is rebuilt as an ordinary application, which evaluates its subforms
;; as expressions — a silent miscompile. case* / deftype* / reify* are
;; unreachable today (spool's `case` expands to let* + if, `reify` to a
;; (make-reified {...} "iface") call), so they are here to make the fallback true
;; by construction rather than by accident of how those macros expand.
;;
;; syntax-quote is the one head special-syms does not name and spool still lowers
;; as a special form, because spool's reader leaves a backtick as
;; (syntax-quote datum) for the analyzer while the JVM's reader expands it during
;; read. So the set to complement is spool's analyzer `handled`, not the portable
;; special-syms, and dropping the difference cost `(go (list `(<! ch) :done))` its
;; meaning: the datum is data, but the :else arm rebuilt it as an application,
;; CPS'd the (<! ch) inside it into a real take, and syntax-quoted the resulting
;; gensym — so the channel was drained and the value came back (user/a__257 :done).
;;
;; spool.host/load-time-value is listed QUALIFIED, the only spelling the analyzer
;; dispatches (a bare load-time-value is a program's own name, and a park in its
;; arguments must still be rewritten). sm-sf-head leaves a spool.host head as is.
(def ^:private sm-opaque
  '#{quote syntax-quote try catch finally fn* letfn* set! def defmacro throw var
     monitor-enter monitor-exit new . & case* deftype* reify* import*
     spool.host/load-time-value})

;; recur inside one of these targets it, not an enclosing loop.
(def ^:private sm-recur-barrier '#{fn* loop* letfn*})

;; The two heads whose subforms are DATA. sm-children stops at both, so the
;; walkers never descend into a template.
(def ^:private sm-quoting '#{quote syntax-quote})

(defn- sm-bail []
  (throw (ex-info "sm/bail" {::bail true})))

(defn- sm-bail? [e] (boolean (::bail (ex-data e))))

(defn- sm-head [form] (when (seq? form) (first form)))

;; A head as the ANALYZER will read it. A special-form head may arrive
;; clojure.core-QUALIFIED and still dispatch to the special form: analyze-list*
;; builds its sf-name from either spelling, because syntax-quote qualifies a
;; macro like `letfn` whose expansion the analyzer lowers as a special form. So
;; (clojure.core/let* …) and (let* …) are the same form to the compiler, and this
;; pass has to agree — matching only the unqualified spelling drops a qualified
;; let* / try / quote / fn* / recur through to sm-cps's :else arm, where it is
;; rebuilt as an ordinary application and its subforms are evaluated as
;; expressions. That evaluates a binding vector, a catch clause, or a quoted
;; datum, and hoists a park out of a fn body — silently.
(defn- sm-sf-head
  [form]
  (let [h (sm-head form)]
    (if (and (symbol? h) (= "clojure.core" (namespace h))) (symbol (name h)) h)))

(defn- sm-children
  "Subforms to walk for a tree predicate. A quoted form has none, and neither
  does a syntax-quoted one: its subforms are DATA, and the walkers below
  macroexpand what they descend into, so walking a template ran the expander of
  every macro named inside a backtick — code the analyzer never expands and the
  compiler never sees. The predicates would only ever be conservative about it
  (sm-cps emits a syntax-quote whole through the sm-opaque arm either way), so
  nothing is lost by stopping, and an expander that throws or has side effects
  no longer gets to run on a quoted template."
  [form]
  (cond
    (contains? sm-quoting (sm-sf-head form)) nil
    (seq? form) (seq form)
    (vector? form) (seq form)
    (set? form) (seq form)
    (map? form) (concat (keys form) (vals form))
    :else nil))

(defn- sm-tree-any? [pred form]
  (or (pred form)
      (boolean (some (fn [c] (sm-tree-any? pred c)) (sm-children form)))))

;; :env IS the &env map — local symbol to nil, the shape analyzer.clj's
;; amp-env-map builds and the one both `resolve` and a macro expect. It is the
;; pass's only record of what is in scope: sm-bind extends it as continuation
;; parameters and let* bindings come into scope, so it stays true as the pass
;; descends, and sm-expand hands it to the expander so a macro sees the scope the
;; analyzer would have shown it.
(defn- sm-park-kind
  "nil, :take, :take!!, :put or :put!! — and only when sym resolves to the exact
  var. A local of the same name shadows it."
  [ctx sym]
  (when (and (symbol? sym) (not (contains? (:env ctx) sym)))
    (let [v (resolve (:env ctx) sym)]
      (cond
        (nil? v) nil
        (identical? v sm-take-var) :take
        (identical? v sm-take!!-var) :take!!
        (identical? v sm-put-var) :put
        (identical? v sm-put!!-var) :put!!
        :else nil))))

(defn- sm-parks? [ctx form]
  (sm-tree-any? (fn [f] (some? (sm-park-kind ctx (sm-head f)))) form))

;; UNDER THE LOCALS AS &env, which is not a nicety. sm-cps does not merely
;; classify with the expansion, it REBUILDS the body out of it — every one of the
;; do / let* / if / loop* / :else arms emits from `ex`. The one-argument
;; macroexpand has no env and binds &env to {}, so a macro that reads &env
;; expands one way here and another way when the analyzer reaches it, and the
;; program that gets compiled inside a park-bearing go body is not the one the
;; same source compiles to anywhere else. clojure.core/__macroexpand-env
;; (natives-reader.ss) is the seam that passes it; :env below is that map, kept
;; current by sm-bind as the pass introduces continuation parameters, so a macro
;; asking "is this name a local" gets the same answer the analyzer would give.
;;
;; A head that names a local is not expanded at all, whatever it resolves to.
(defn- sm-expand
  "One macroexpansion step chain, skipping a head that names a local."
  [ctx form]
  (if (and (seq? form)
           (symbol? (sm-head form))
           (not (contains? (:env ctx) (sm-head form)))
           (not (contains? sm-opaque (sm-sf-head form))))
    (clojure.core/__macroexpand-env form (:env ctx))
    form))

(defn- sm-targets-recur?
  "A recur that would rebind the loop this pass is rewriting. Expands as it walks:
  the barrier names are the SPECIAL forms (fn*/loop*/letfn*), so testing them
  against unexpanded source would miss `loop` and `fn` and mistake an inner loop's
  recur for this one's — which is a miscompile in either direction."
  [ctx form]
  (let [ex (sm-expand ctx form)
        h (sm-sf-head ex)]
    (cond
      (= h 'quote) false
      (= h 'recur) true
      (contains? sm-recur-barrier h) false
      :else (boolean (some (fn [c] (sm-targets-recur? ctx c)) (sm-children ex))))))

;; A form may be emitted whole only if it neither parks NOR carries a recur this
;; pass owns. The recur half is the trap: in
;;
;;   (loop [] (do (<! ch) (if p (recur) :done)))
;;
;; the tail is park-free, so emitting it whole looks right — but it would land
;; inside a continuation closure, where recur targets THAT fn instead of the loop.
;; Keeping such a form on the spine costs a couple of closures and reaches the
;; recur.
(defn- sm-inline-ok? [ctx form]
  (and (not (sm-parks? ctx form))
       (or (nil? (:rec ctx)) (not (sm-targets-recur? ctx form)))))

;; nil is the &env value for a local, matching analyzer.clj's amp-env-map — the
;; JVM maps a local to a compiler binding object, and the consumers that read
;; &env at all only look at its keys.
(defn- sm-bind [ctx sym] (update ctx :env assoc sym nil))

(defn- sm-bind* [ctx syms]
  (loop [c ctx s (seq syms)]
    (if s (recur (sm-bind c (first s)) (next s)) c)))

(declare sm-cps)

(defn- sm-kont
  "Bind (fn* [p] <body>) to a fresh name and hand that name to f. A continuation
  is always a symbol, so both arms of an if can mention it without duplicating
  its body."
  [ctx p bodyf f]
  (let [ks (gensym "k__")]
    (list 'let* [ks (list 'fn* [p] (bodyf (sm-bind (sm-bind ctx ks) p)))]
          (f (sm-bind ctx ks) ks))))

(defn- sm-cps-body
  "CPS a form sequence as an implicit do."
  [ctx forms k]
  (cond
    (empty? forms) (list k nil)
    (empty? (rest forms)) (sm-cps ctx (first forms) k)
    (sm-inline-ok? ctx (first forms))
    (list 'do (first forms) (sm-cps-body ctx (rest forms) k))
    :else
    (sm-kont ctx (gensym "v__")
             (fn [c] (sm-cps-body c (rest forms) k))
             (fn [c ks] (sm-cps c (first forms) ks)))))

(defn- sm-cps-seq
  "Evaluate forms left to right, binding each result to a symbol, then hand the
  symbols to f. Source order is preserved: a park-free form to the left of a
  parking one is bound BEFORE the park, not after it."
  [ctx forms f]
  (letfn [(step [c done todo]
            (if (empty? todo)
              (f c done)
              (let [a (first todo)
                    s (gensym "a__")]
                (if (sm-inline-ok? c a)
                  (list 'let* [s a] (step (sm-bind c s) (conj done s) (rest todo)))
                  (sm-kont c s
                           (fn [c2] (step c2 (conj done s) (rest todo)))
                           (fn [c2 ks] (sm-cps c2 a ks)))))))]
    (if (every? (fn [a] (sm-inline-ok? ctx a)) forms)
      (f ctx (vec forms))
      (step ctx [] forms))))

(defn- sm-cps-let
  "let* — a park-free init stays a binding; a parking one becomes a continuation
  parameter, which keeps the shadowing the source had."
  [ctx pairs body k]
  (if (empty? pairs)
    (sm-cps-body ctx body k)
    (let [b (first pairs)
          init (second pairs)
          more (drop 2 pairs)]
      (if (sm-inline-ok? ctx init)
        (list 'let* [b init] (sm-cps-let (sm-bind ctx b) more body k))
        (sm-kont ctx b
                 (fn [c] (sm-cps-let c more body k))
                 (fn [c ks] (sm-cps c init ks)))))))

(defn- sm-cps-loop
  "loop* becomes a letfn* function called in tail position, so a recur chain is a
  tail call and does not grow the stack across parks.

  The inits bind SEQUENTIALLY under the loop's own names, exactly as sm-cps-let
  does and as the analyzer reads loop* — analyze-bindings threads each binding
  into the env the next one is analyzed in, so (loop [a 1 b (inc a)] …) is legal
  and b's init means the a above it. Evaluating them as a flat argument list
  instead put every init in the scope OUTSIDE the loop, where that `a` is
  whatever `a` the enclosing scope happens to have: a compile error if there is
  none, and silently the wrong value if there is one.

  :rec carries the loop's TAIL continuation as well as its name and arity. A
  recur compiles to a bare call to lp, which throws away whatever continuation
  sm-cps was handed, and that is only the same thing as a recur where the
  continuation in hand IS this one — see the recur arm in sm-cps."
  [ctx bindings body k]
  (let [names (vec (take-nth 2 bindings))
        lp (gensym "lp__")]
    (letfn [(enter [c]
              (let [c' (assoc (sm-bind* (sm-bind c lp) names)
                              :rec {:name lp :n (count names) :k k})]
                (list 'letfn* [lp (list 'fn* names (sm-cps-body c' body k))]
                      ;; the names are the let*/continuation bindings built above;
                      ;; the fn's params shadow them inside the body
                      (apply list lp names))))
            (step [c pairs]
              (if (empty? pairs)
                (enter c)
                (let [b (first pairs)
                      init (second pairs)
                      more (drop 2 pairs)]
                  (if (sm-inline-ok? c init)
                    (list 'let* [b init] (step (sm-bind c b) more))
                    (sm-kont c b
                             (fn [c2] (step c2 more))
                             (fn [c2 ks] (sm-cps c2 init ks)))))))]
      (step ctx (seq bindings)))))

;; A test that PARKS becomes a continuation parameter; one that does not goes
;; straight into the if. Routing it through a continuation either way was correct
;; and cost a closure per if — and since when / cond / case / and / or / if-let
;; all lower to if, an if-heavy body paid it at every one. Nothing is duplicated
;; by inlining it: both arms name k, they do not carry it, so each is emitted
;; once whichever shape the test takes.
(defn- sm-cps-if
  [ctx form k]
  (let [t (second form)
        arms (drop 2 form)
        arm (fn [c ts]
              (list 'if ts
                    (sm-cps c (first arms) k)
                    (if (> (count arms) 1)
                      (sm-cps c (second arms) k)
                      (list k nil))))]
    (if (sm-inline-ok? ctx t)
      (arm ctx t)
      (let [ts (gensym "t__")]
        (sm-kont ctx ts
                 (fn [c] (arm c ts))
                 (fn [c ks] (sm-cps c t ks)))))))

(defn- sm-cps
  "Rewrite form so that its value is passed to the continuation named by k."
  [ctx form k]
  (if (sm-inline-ok? ctx form)
    (list k form)
    (if-not (seq? form)
      ;; A collection literal holding a park: left whole, parks the old way. Same
      ;; recur guard as the opaque arm below, and for the same reason — emitted
      ;; whole, a recur this pass owns lands inside a continuation fn* and targets
      ;; THAT fn instead of the loop. Only reachable from source the JVM rejects (a
      ;; recur outside tail position), which is exactly why it is a check and not a
      ;; comment: the pass may cost a park its cheap representation, never its
      ;; meaning, and that should hold by construction.
      (if (and (:rec ctx) (sm-targets-recur? ctx form)) (sm-bail) (list k form))
      ;; h is the head as WRITTEN (what a park test and a rebuilt application need)
      ;; and sf is the same head as the analyzer reads it — the two differ only for
      ;; a clojure.core-qualified special form, and every dispatch below turns on
      ;; sf so that spelling cannot slip past into the :else arm.
      (let [ex (sm-expand ctx form)
            h (sm-head ex)
            sf (sm-sf-head ex)
            pk (sm-park-kind ctx h)]
        (cond
          pk
          (sm-cps-seq ctx (vec (rest ex))
                      (fn [_ args]
                        (apply list
                               (sm-park-ops pk)
                               (concat args [k]))))

          (= sf 'do) (sm-cps-body ctx (rest ex) k)
          (= sf 'let*) (sm-cps-let ctx (vec (second ex)) (drop 2 ex) k)
          (= sf 'if) (sm-cps-if ctx ex k)
          (= sf 'loop*) (sm-cps-loop ctx (vec (second ex)) (drop 2 ex) k)

          ;; recur is a bare call to the loop fn, which DISCARDS k. That is the
          ;; right thing only where k is the loop's own tail continuation, and
          ;; every arm that CPSes a subform hands down a fresh one instead: an
          ;; application argument, a let* init, a non-final do statement, an if
          ;; test. Reached through any of those, discarding k threw the rest of
          ;; the computation away — (loop [i 0] (if (< i 2) (inc (recur (inc i)))
          ;; (<! ch))) answered the take where the ordinary expansion answers it
          ;; plus two. Only source the JVM rejects (a recur outside tail
          ;; position) gets here, which is why nothing caught it; spool accepts
          ;; that source, so the two expansions have to agree on what it means.
          ;; Bail, the same as the collection-literal and opaque arms do for the
          ;; same reason.
          (= sf 'recur)
          (let [rec (:rec ctx)]
            (when (or (nil? rec)
                      (not= (count (rest ex)) (:n rec))
                      (not= k (:k rec)))
              (sm-bail))
            (sm-cps-seq ctx (vec (rest ex))
                        (fn [_ args] (apply list (:name rec) args))))

          ;; Member and constructor calls. macroexpand hands (.m x a) and (C. a)
          ;; back as (. x m a) and (new C a), as Compiler.macroexpand1 does, so
          ;; these are where the sugared spellings land too. Their operands are
          ;; CPS'd like an application's and the member and class names stay as
          ;; written. A symbol target stays in place: (. Math abs a) names a
          ;; static only while its target is that symbol, and a symbol never parks.
          (and (= sf 'new) (symbol? (second ex)))
          (sm-cps-seq ctx (vec (drop 2 ex))
                      (fn [_ args]
                        (list k (with-meta (apply list h (second ex) args) (meta ex)))))

          (and (= sf '.) (>= (count ex) 3) (symbol? (nth ex 2)))
          (let [t (second ex)
                m (nth ex 2)
                rebuild (fn [t args] (list k (with-meta (apply list h t m args) (meta ex))))]
            (if (symbol? t)
              (sm-cps-seq ctx (vec (drop 3 ex)) (fn [_ args] (rebuild t args)))
              (sm-cps-seq ctx (vec (cons t (drop 3 ex)))
                          (fn [_ args] (rebuild (first args) (rest args))))))

          ;; A form this pass does not rewrite. Emitting it whole is correct: a
          ;; park inside it captures a continuation, and that capture includes the
          ;; pending (k _) frame, so the resume carries on properly.
          (or (contains? sm-opaque sf) (not (symbol? h)))
          (if (and (:rec ctx) (sm-targets-recur? ctx ex)) (sm-bail) (list k form))

          :else
          (sm-cps-seq ctx (vec (rest ex))
                      (fn [_ args] (list k (apply list h args)))))))))

(defn- sm-cps-go-body
  "The go body rewritten as (fn* [k] ...), or nil to compile it the way it always
  was. nil means: nothing here parks where the pass can see it, or the body did
  something the pass will not guess at."
  [env body]
  ;; The scope starts from the ENCLOSING one, not empty, and it is the go macro's
  ;; own &env — so a `go` written inside a scope whose local shares a name with a
  ;; macro does not have that local's call expanded as the macro, and a macro the
  ;; pass expands sees the same locals the analyzer would have shown it.
  ;; (or env {}) because a top-level go gets nil, and spool-resolve treats a
  ;; non-map env as "no locals" — the same answer, said once here instead of at
  ;; every use.
  (let [ctx {:env (or env {}) :rec nil}
        form (if (= 1 (count body)) (first body) (cons 'do body))]
    (when (and (sm-parks? ctx form)
               ;; a recur in the body targets the body fn itself, whose arity this
               ;; pass changes
               (not (sm-targets-recur? ctx form)))
      (try
        (let [k (gensym "k__")]
          (list 'fn* [k] (sm-cps (sm-bind ctx k) form k)))
        (catch Throwable e
          (when-not (sm-bail? e) (throw e))
          nil)))))

(defmacro go
  "Asynchronously executes the body, returning immediately to the
  calling thread. Any channel operation within the body, or in what it
  calls, will block (if necessary) by 'parking' the go block rather than
  tying up an OS thread. Upon completion of the operation, the body will
  be resumed.

  Returns a channel which will receive the result of the body when
  completed.

  The resources associated with a go block may be reclaimed, and the block
  never resumed, when the channels with which it interacts are no longer
  referenced (outside of the go block)."
  [& body]
  (if-let [f (sm-cps-go-body &env body)]
    (list 'clojure.core.async/__sm-spawn f)
    (list 'clojure.core.async/go-spawn (list* 'fn* [] body))))

(defmacro go-loop
  "Like (go (loop ...))"
  [bindings & body]
  (list 'clojure.core.async/go (list* 'clojure.core/loop bindings body)))

;; --- alts -------------------------------------------------------------------
;; do-alts uses a per-call handler registered on each channel (no poll loop).
;; The __do-alts host primitive handles the fast pass, registration, wait, and
;; unregistration atomically under per-channel locks.

;; alts over ports that are not all native channels, as upstream. One flag,
;; shared by a Handler for each operation, is offered to the ports in turn. The
;; first one that can do it at once answers, or else the first that commits the
;; flag later does. A native channel claims the Handler under its own lock, so
;; that a port of your own which passes it on to a channel takes part like the
;; channel itself.
(defonce ^:private ^AtomicLong id-gen (AtomicLong.))

(defn- alt-flag []
  (let [^Lock m (mutex/mutex)
        flag (atom true)
        id (.incrementAndGet id-gen)]
    (reify
      Lock
      (lock [_] (.lock m))
      (unlock [_] (.unlock m))

      impl/Handler
      (active? [_] @flag)
      (blockable? [_] true)
      (lock-id [_] id)
      (commit [_]
        (reset! flag nil)
        true))))

(defn- alt-handler [^Lock flag cb]
  (reify
    Lock
    (lock [_] (.lock flag))
    (unlock [_] (.unlock flag))

    impl/Handler
    (active? [_] (impl/active? flag))
    (blockable? [_] true)
    (lock-id [_] (impl/lock-id flag))
    (commit [_]
      (impl/commit flag)
      cb)))

(defn do-alts
  "returns derefable [val port] if immediate, nil if enqueued"
  [fret ports opts]
  (assert (pos? (count ports)) "alts must have at least one channel operation")
  (let [flag (alt-flag)
        ports (vec ports)
        n (count ports)
        _ (doseq [port ports]
            (when (vector? port)
              (assert (some? (port 1)) "can't put nil on channel")))
        fret-with (fn [port] (with-meta #(fret [% port]) (meta fret)))
        ret (loop [order (seq (if (:priority opts) (range n) (shuffle (range n))))]
              (when order
                (let [port (nth ports (first order))
                      wport (when (vector? port) (port 0))
                      vbox (if wport
                             (impl/put! wport (port 1) (alt-handler flag (fret-with wport)))
                             (impl/take! port (alt-handler flag (fret-with port))))]
                  (if vbox
                    (channels/box [@vbox (or wport port)])
                    (recur (next order))))))]
    (or
     ret
     (when (contains? opts :default)
       (.lock ^Lock flag)
       (let [got (and (impl/active? flag) (impl/commit flag))]
         (.unlock ^Lock flag)
         (when got
           (channels/box [(:default opts) :default])))))))

(defn- do-alts-custom [ports opts]
  (let [p (promise)
        ret (do-alts (with-meta (fn [v] (deliver p v)) {:on-caller? true}) ports opts)]
    (if ret @ret (deref p))))

(defn- do-alts*
  [ports opts blocking?]
  (assert (pos? (count ports)) "alts must have at least one channel operation")
  (let [ports (vec ports)
        n (count ports)
        has-default (contains? opts :default)
        ;; Validate every put before the readiness scan can mutate any channel.
        native? (loop [i 0 native? true]
                  (if (< i n)
                    (let [port (nth ports i)]
                      (when (vector? port)
                        (assert (some? (nth port 1)) "can't put nil on channel"))
                      (recur (inc i)
                             (and native?
                                  (clojure.core.async/chan? (if (vector? port) (nth port 0) port)))))
                    native?))]
    (if-not native?
      (do-alts-custom ports opts)
    ;; :default rides on the same scan, in the same order: nothing ready
    ;; answers nil there instead of registering
    (or (clojure.core.async/__do-alts ports (boolean (:priority opts)) blocking? has-default)
        [(:default opts) :default]))))

;; alts!! is the blocking one, and the only one a Thread.interrupt reaches: it
;; throws InterruptedException out of the wait with no op completed, as the JVM's
;; promise deref does. alts! parks, and a parked go block holds no thread.
(defn alts!!
  "Like alts!, except takes will be made as if by <!!, and puts will
  be made as if by >!!, will block until completed, and an interrupt of
  the thread ends it."
  [ports & {:as opts}]
  (do-alts* ports opts true))

(defn alts!
  "Completes at most one of several channel operations. ports is a vector of channel endpoints,
  which can be either a channel to take from or a vector of
  [channel-to-put-to val-to-put], in any combination. Takes will be
  made as if by <!, and puts will be made as if by >!. Unless
  the :priority option is true, if more than one port operation is
  ready a non-deterministic choice will be made. If no operation is
  ready and a :default value is supplied, [default-val :default] will
  be returned, otherwise alts! will park until the first operation to
  become ready completes. Returns [val port] of the completed
  operation, where val is the value taken for takes, and a
  boolean (true unless already closed, as per put!) for puts.

  opts are passed as :key val ... Supported options:

  :default val - the value to use if none of the operations are immediately ready
  :priority true - (default nil) when true, the operations will be tried in order.

  Note: there is no guarantee that the port exps or val exprs will be
  used, nor in what order should they be, so they should not be
  depended upon for side effects."

  [ports & {:as opts}]
  (do-alts* ports opts false))

;; --- alt! / alt!! -----------------------------------------------------------
;; Upstream's expansion for the two macros, over the alts! above. The pass that
;; gives a park its cheap representation does not thread a continuation through
;; __do-alts, so an alt! parks by capturing — correct, just not cheap, the same
;; fallback every park the pass cannot see takes.
;;
;; The clojure.core/ prefixes are load-bearing, not style: this namespace
;; :refer-clojure :excludes reduce, map and partition, so a bare `reduce` here is
;; clojure.core.async/reduce, over channels. Upstream's file carries the same
;; exclusions and spells them the same way. Nothing else do-alt calls is shadowed.
(defn do-alt [alts clauses]
  (assert (even? (count clauses)) "unbalanced clauses")
  (let [clauses (clojure.core/partition 2 clauses)
        opt? #(keyword? (first %))
        opts (filter opt? clauses)
        clauses (remove opt? clauses)
        [clauses bindings]
        (clojure.core/reduce
         (fn [[clauses bindings] [ports expr]]
           (let [ports (if (vector? ports) ports [ports])
                 [ports bindings]
                 (clojure.core/reduce
                  (fn [[ports bindings] port]
                    (if (vector? port)
                      (let [[port val] port
                            gp (gensym)
                            gv (gensym)]
                        [(conj ports [gp gv]) (conj bindings [gp port] [gv val])])
                      (let [gp (gensym)]
                        [(conj ports gp) (conj bindings [gp port])])))
                  [[] bindings] ports)]
             [(conj clauses [ports expr]) bindings]))
         [[] []] clauses)
        gch (gensym "ch")
        gret (gensym "ret")]
    `(let [~@(mapcat identity bindings)
           [val# ~gch :as ~gret] (~alts [~@(apply concat (clojure.core/map first clauses))]
                                        ~@(apply concat opts))]
       (cond
         ~@(mapcat (fn [[ports expr]]
                     [`(or ~@(clojure.core/map (fn [port]
                                                 `(= ~gch ~(if (vector? port) (first port) port)))
                                               ports))
                      (if (and (seq? expr) (vector? (first expr)))
                        `(let [~(first expr) ~gret] ~@(rest expr))
                        expr)])
                   clauses)
         (= ~gch :default) val#))))

(defmacro alt!!
  "Like alt!, except as if by alts!!, will block until completed, and
  not intended for use in (go ...) blocks."

  [& clauses]
  (do-alt `alts!! clauses))

(defmacro alt!
  "Makes a single choice between one of several channel operations,
  as if by alts!, returning the value of the result expr corresponding
  to the operation completed. Must be called inside a (go ...) block.

  Each clause takes the form of:

  channel-op[s] result-expr

  where channel-ops is one of:

  take-port - a single port to take
  [take-port | [put-port put-val] ...] - a vector of ports as per alts!
  :default | :priority - an option for alts!

  and result-expr is either a list beginning with a vector, whereupon that
  vector will be treated as a binding for the [val port] return of the
  operation, else any other expression.

  (alt!
    [c t] ([val ch] (foo ch val))
    x ([v] v)
    [[out val]] :wrote
    :default 42)

  Each option may appear at most once. The choice and parking
  characteristics are those of alts!."

  [& clauses]
  (do-alt `alts! clauses))

(defn poll!
  "Takes a val from port if it's possible to do so immediately.
   Never blocks. Returns value if successful, nil otherwise."
  [port]
  (clojure.core.async/__poll! port))

;; --- thread variants --------------------------------------------------------

;; The kind of work decides what runs it. An :io body has a fiber, so that there
;; can be thousands, and a wait lets go of the carrier. A body that blocks where
;; the runtime cannot see it, as in a foreign call, keeps the carrier. The other
;; two kinds have a thread. That is on purpose for :compute, too: there are only
;; as many carriers as processors, and long computations would keep all of them.
(defn thread-call
  "Executes f in another thread, returning immediately to the calling
  thread. Returns a channel which will receive the result of calling
  f when completed, then close. workload is a keyword that describes
  the work performed by f, where:

  :io - may do blocking I/O but must not do extended computation
  :compute - must not ever block
  :mixed - anything else (default)

  when workload not supplied, defaults to :mixed"
  ([f] (thread-call f :mixed))
  ([f workload]
   (case workload
     ;; :io is a fiber unless clojure.core.async.executor-factory names an
     ;; Executor for it, which then runs f as upstream's dispatch/exec would
     :io (if (clojure.core.async/__factory-executor :io)
           (clojure.core.async/thread-spawn f :io)
           (clojure.core.async/fiber-spawn f))
     (:mixed :compute) (clojure.core.async/thread-spawn f workload)
     (throw (IllegalArgumentException.
              (str "Invalid workload " (pr-str workload)
                   " — expected :io, :compute or :mixed"))))))

(defn fn-handler
  ([f] (fn-handler f true))
  ([f blockable] (impl/->FnHandler f blockable)))

;; upstream's put!/take!: the callback runs on the caller when the op completes
;; at once and on-caller? holds, else on the :mixed pool. A pending one carries
;; :on-caller? meta, so that a native channel runs it on the thread that
;; completes the operation.
(defn- port-callback! [cb value on-caller?]
  (if on-caller? (cb value) (clojure.core.async/__mixed-execute #(cb value))))

(defn- on-caller [cb on-caller?]
  (if on-caller? (with-meta cb {:on-caller? true}) cb))

(defn ^:no-doc __custom-put!
  ([port v] (__custom-put! port v (fn [_]) true))
  ([port v cb] (__custom-put! port v cb true))
  ([port v cb on-caller?]
   (if-let [box (impl/put! port v (fn-handler (on-caller cb on-caller?)))]
     (let [ok @box] (port-callback! cb ok on-caller?) ok)
     true)))

(defn ^:no-doc __custom-take!
  ([port cb] (__custom-take! port cb true))
  ([port cb on-caller?]
   (when-let [box (impl/take! port (fn-handler (on-caller cb on-caller?)))]
     (port-callback! cb @box on-caller?))
   nil))

;; <!! and >!! on a port that is not a native channel, as upstream writes both:
;; the port's own take!/put! with a handler that delivers a promise, read
;; straight from the box the port answers when it completes at once.
(defn ^:no-doc __custom-take!! [port]
  (let [p (promise)
        box (impl/take! port (fn-handler (on-caller (fn [v] (deliver p v)) true)))]
    (if box @box (deref p))))

(defn ^:no-doc __custom-offer! [port v]
  (when-let [box (impl/put! port v (fn-handler (on-caller (fn [_]) true) false))] @box))

(defn ^:no-doc __custom-poll! [port]
  (when-let [box (impl/take! port (fn-handler (on-caller (fn [_]) true) false))] @box))

(defn ^:no-doc __custom-put!! [port v]
  (let [p (promise)
        box (impl/put! port v (fn-handler (on-caller (fn [open?] (deliver p open?)) true)))]
    (if box @box (deref p))))

(defmacro io-thread
  "Executes the body on a fiber, returning immediately to the calling
  thread. The body may do blocking I/O but should not do extended
  computation. Returns a channel which will receive the result of the
  body when completed, then close.

  Waiting for a channel, a promise, a socket, a pipe or a sleep parks the
  fiber, so that thousands of them are cheap. Use 'thread' for a body that
  blocks in a foreign call, which would keep other fibers waiting."
  [& body]
  `(thread-call (fn [] ~@body) :io))

;; --- pipe / pipeline --------------------------------------------------------

(defn pipe
  "Takes elements from the from channel and supplies them to the to
  channel. By default, the to channel will be closed when the from
  channel closes, but can be determined by the close?  parameter. Will
  stop consuming the from channel if the to channel closes"
  ([from to] (pipe from to true))
  ([from to close?]
   (go-loop []
     (let [v (<! from)]
       (if (nil? v)
         (when close? (close! to))
         (when (>! to v)
           (recur)))))
   to))

(defn- pipeline*
  [n to xf from close? ex-handler type]
  (assert (pos? n))
  (let [jobs (chan n)
        results (chan n)
        process (fn [job]
                  (if (nil? job)
                    (do (close! results) nil)
                    (let [v (nth job 0) p (nth job 1)
                          res (chan 1 xf ex-handler)]
                      (>!! res v)
                      (close! res)
                      (put! p res)
                      true)))
        afn (fn [job]
              (if (nil? job)
                (do (close! results) nil)
                (let [v (nth job 0) p (nth job 1)
                      res (chan 1)]
                  (xf v res)
                  (put! p res)
                  true)))]
    (dotimes [_ n]
      (case type
        (:blocking :compute) (thread
                               (loop []
                                 (let [job (<!! jobs)]
                                   (when (process job)
                                     (recur)))))
        :async (go-loop []
                 (let [job (<! jobs)]
                   (when (afn job)
                     (recur))))))
    (go-loop []
      (let [v (<! from)]
        (if (nil? v)
          (close! jobs)
          (let [p (chan 1)]
            (>! jobs [v p])
            (>! results p)
            (recur)))))
    (go-loop []
      (let [p (<! results)]
        (if (nil? p)
          (when close? (close! to))
          (let [res (<! p)]
            (loop []
              (let [v (<! res)]
                (when (and (not (nil? v)) (>! to v))
                  (recur))))
            (recur)))))))

(defn pipeline
  "Takes elements from the from channel and supplies them to the to
  channel, subject to the transducer xf, with parallelism n. Because
  it is parallel, the transducer will be applied independently to each
  element, not across elements, and may produce zero or more outputs
  per input.  Outputs will be returned in order relative to the
  inputs. By default, the to channel will be closed when the from
  channel closes, but can be determined by the close?  parameter. Will
  stop consuming the from channel if the to channel closes. Note this
  should be used for computational parallelism. If you have multiple
  blocking operations to put in flight, use pipeline-blocking instead,
  If you have multiple asynchronous operations to put in flight, use
  pipeline-async instead. See chan for semantics of ex-handler."
  ([n to xf from] (pipeline n to xf from true))
  ([n to xf from close?] (pipeline n to xf from close? nil))
  ([n to xf from close? ex-handler] (pipeline* n to xf from close? ex-handler :compute)))

(defn pipeline-blocking
  "Like pipeline, for blocking operations."
  ([n to xf from] (pipeline-blocking n to xf from true))
  ([n to xf from close?] (pipeline-blocking n to xf from close? nil))
  ([n to xf from close? ex-handler] (pipeline* n to xf from close? ex-handler :blocking)))

(defn pipeline-async
  "Takes elements from the from channel and supplies them to the to
  channel, subject to the async function af, with parallelism n. af
  must be a function of two arguments, the first an input value and
  the second a channel on which to place the result(s). The
  presumption is that af will return immediately, having launched some
  asynchronous operation whose completion/callback will put results on
  the channel, then close! it. Outputs will be returned in order
  relative to the inputs. By default, the to channel will be closed
  when the from channel closes, but can be determined by the close?
  parameter. Will stop consuming the from channel if the to channel
  closes. See also pipeline, pipeline-blocking."
  ([n to af from] (pipeline-async n to af from true))
  ([n to af from close?] (pipeline* n to af from close? nil :async)))

(defn split
  "Takes a predicate and a source channel and returns a vector of two
  channels, the first of which will contain the values for which the
  predicate returned true, the second those for which it returned
  false.

  The out channels will be unbuffered by default, or two buf-or-ns can
  be supplied. The channels will close after the source channel has
  closed."
  ([p ch] (split p ch nil nil))
  ([p ch t-buf-or-n f-buf-or-n]
   (let [tc (chan t-buf-or-n)
         fc (chan f-buf-or-n)]
     (go-loop []
       (let [v (<! ch)]
         (if (nil? v)
           (do (close! tc) (close! fc))
           (when (>! (if (p v) tc fc) v)
             (recur)))))
     [tc fc])))

;; --- reduce / transduce / collection sinks ----------------------------------

(defn reduce
  "f should be a function of 2 arguments. Returns a channel containing
  the single result of applying f to init and the first item from the
  channel, then applying f to that result and the 2nd item, etc. If
  the channel closes without yielding items, returns init and f is not
  called. ch must close before reduce produces a result."
  [f init ch]
  (go-loop [ret init]
    (let [v (<! ch)]
      (if (nil? v)
        ret
        (let [ret' (f ret v)]
          (if (reduced? ret')
            @ret'
            (recur ret')))))))

(defn transduce
  "async/reduces a channel with a transformation (xform f).
  Returns a channel containing the result.  ch must close before
  transduce produces a result."
  [xform f init ch]
  (let [f (xform f)]
    (go
      (let [ret (<! (reduce f init ch))]
        (f ret)))))

(defn- bounded-count [n coll]
  (if (counted? coll)
    (min n (count coll))
    (loop [i 0 s (seq coll)]
      (if (and s (< i n))
        (recur (inc i) (next s))
        i))))

(defn onto-chan!
  "Puts the contents of coll into the supplied channel.

  By default the channel will be closed after the items are copied,
  but can be determined by the close? parameter.

  Returns a channel which will close after the items are copied.

  If accessing coll might block, use onto-chan!! instead"
  ([ch coll] (onto-chan! ch coll true))
  ([ch coll close?]
   (go-loop [vs (seq coll)]
     (if (and vs (>! ch (first vs)))
       (recur (next vs))
       (when close?
         (close! ch))))))

(defn to-chan!
  "Creates and returns a channel which contains the contents of coll,
  closing when exhausted.

  If accessing coll might block, use to-chan!! instead"
  [coll]
  (let [c (bounded-count 100 coll)]
    (if (pos? c)
      (let [ch (chan c)]
        (onto-chan! ch coll)
        ch)
      (let [ch (chan)]
        (close! ch)
        ch))))

(defn onto-chan!!
  "Like onto-chan! for use when accessing coll might block,
  e.g. a lazy seq of blocking operations"
  ([ch coll] (onto-chan!! ch coll true))
  ([ch coll close?]
   (thread
     (loop [vs (seq coll)]
       (if (and vs (>!! ch (first vs)))
         (recur (next vs))
         (when close?
           (close! ch)))))))

(defn to-chan!!
  "Like to-chan! for use when accessing coll might block,
  e.g. a lazy seq of blocking operations"
  [coll]
  (let [c (bounded-count 100 coll)]
    (if (pos? c)
      (let [ch (chan c)]
        (onto-chan!! ch coll)
        ch)
      (let [ch (chan)]
        (close! ch)
        ch))))

(defn onto-chan
  "Deprecated - use onto-chan! or onto-chan!!"
  {:deprecated "1.2"}
  ([ch coll] (onto-chan! ch coll true))
  ([ch coll close?] (onto-chan! ch coll close?)))

(defn to-chan
  "Deprecated - use to-chan! or to-chan!!"
  {:deprecated "1.2"}
  [coll]
  (to-chan! coll))

(defn into
  "Returns a channel containing the single (collection) result of the
  items taken from the channel conjoined to the supplied
  collection. ch must close before into produces a result."
  [coll ch]
  (reduce conj coll ch))

(defn take
  "Returns a channel that will return, at most, n items from ch. After n items
   have been returned, or ch has been closed, the return channel will close.

  The output channel is unbuffered by default, unless buf-or-n is given."
  ([n ch] (take n ch nil))
  ([n ch buf-or-n]
   (let [out (chan buf-or-n)]
     (go (loop [x 0]
           (when (< x n)
             (let [v (<! ch)]
               (when (not (nil? v))
                 (>! out v)
                 (recur (inc x))))))
         (close! out))
     out)))

;; --- mult / tap -------------------------------------------------------------

(defprotocol Mux
  (muxch* [_]))

(defprotocol Mult
  (tap* [m ch close?])
  (untap* [m ch])
  (untap-all* [m]))

(defn mult
  "Creates and returns a mult(iple) of the supplied channel. Channels
  containing copies of the channel can be created with 'tap', and
  detached with 'untap'.

  Each item is distributed to all taps in parallel and synchronously,
  i.e. each tap must accept before the next item is distributed. Use
  buffering/windowing to prevent slow taps from holding up the mult.

  Items received when there are no taps get dropped.

  If a tap puts to a closed channel, it will be removed from the mult."
  [ch]
  (let [cs (atom {})
        m (reify
            Mux
            (muxch* [_] ch)
            Mult
            (tap* [_ ch close?] (swap! cs assoc ch close?) nil)
            (untap* [_ ch] (swap! cs dissoc ch) nil)
            (untap-all* [_] (reset! cs {}) nil))
        dchan (chan 1)
        dctr (atom nil)
        done (fn [_] (when (zero? (swap! dctr dec))
                       (put! dchan true)))]
    (go-loop []
      (let [val (<! ch)]
        (if (nil? val)
          (doseq [[c close?] @cs]
            (when close? (close! c)))
          (let [chs (keys @cs)]
            (reset! dctr (count chs))
            (doseq [c chs]
              (when-not (put! c val done)
                (untap* m c)))
            (when (seq chs)
              (<! dchan))
            (recur)))))
    m))

(defn tap
  "Copies the mult source onto the supplied channel.

  By default the channel will be closed when the source closes,
  but can be determined by the close? parameter."
  ([mult ch] (tap mult ch true))
  ([mult ch close?] (tap* mult ch close?) ch))

(defn untap
  "Disconnects a target channel from a mult"
  [mult ch]
  (untap* mult ch))

(defn untap-all
  "Disconnects all target channels from a mult"
  [mult]
  (untap-all* mult))

;; --- mix --------------------------------------------------------------------

(defprotocol Mix
  (admix* [m ch])
  (unmix* [m ch])
  (unmix-all* [m])
  (toggle* [m state-map])
  (solo-mode* [m mode]))

(defn mix
  "Creates and returns a mix of one or more input channels which will
  be put on the supplied out channel. Input sources can be added to
  the mix with 'admix', and removed with 'unmix'. A mix supports
  soloing, muting and pausing multiple inputs atomically using
  'toggle', and can solo using either muting or pausing as determined
  by 'solo-mode'.

  Each channel can have zero or more boolean modes set via 'toggle':

  :solo - when true, only this (ond other soloed) channel(s) will appear
          in the mix output channel. :mute and :pause states of soloed
          channels are ignored. If solo-mode is :mute, non-soloed
          channels are muted, if :pause, non-soloed channels are
          paused.

  :mute - muted channels will have their contents consumed but not included in the mix
  :pause - paused channels will not have their contents consumed (and thus also not included in the mix)
"
  [out]
  (let [cs (atom {})
        solo-modes #{:mute :pause}
        solo-mode (atom :mute)
        change (chan (sliding-buffer 1))
        changed #(put! change true)
        pick (fn [attr chs]
               (reduce-kv
                (fn [ret c v]
                  (if (attr v) (conj ret c) ret))
                #{} chs))
        calc-state (fn []
                     (let [chs @cs
                           mode @solo-mode
                           solos (pick :solo chs)
                           pauses (pick :pause chs)]
                       {:solos solos
                        :mutes (pick :mute chs)
                        :reads (conj
                                (if (and (= mode :pause) (seq solos))
                                  (vec solos)
                                  (vec (remove pauses (keys chs))))
                                change)}))
        m (reify
            Mux
            (muxch* [_] out)
            Mix
            (admix* [_ ch] (swap! cs assoc ch {}) (changed))
            (unmix* [_ ch] (swap! cs dissoc ch) (changed))
            (unmix-all* [_] (reset! cs {}) (changed))
            (toggle* [_ state-map] (swap! cs (partial merge-with clojure.core/merge) state-map) (changed))
            (solo-mode* [_ mode]
              (assert (solo-modes mode) (str "mode must be one of: " solo-modes))
              (reset! solo-mode mode)
              (changed)))]
    (go-loop [state (calc-state)]
      (let [{:keys [solos mutes reads]} state
            [v c] (alts! reads)]
        (if (or (nil? v) (= c change))
          (do (when (nil? v)
                (swap! cs dissoc c))
              (recur (calc-state)))
          (if (or (solos c)
                  (and (empty? solos) (not (mutes c))))
            (when (>! out v)
              (recur state))
            (recur state)))))
    m))

(defn admix
  "Adds ch as an input to the mix"
  [mix ch]
  (admix* mix ch))

(defn unmix
  "Removes ch as an input to the mix"
  [mix ch]
  (unmix* mix ch))

(defn unmix-all
  "removes all inputs from the mix"
  [mix]
  (unmix-all* mix))

(defn toggle
  "Atomically sets the state(s) of one or more channels in a mix. The
  state map is a map of channels -> channel-state-map. A
  channel-state-map is a map of attrs -> boolean, where attr is one or
  more of :mute, :pause or :solo. Any states supplied are merged with
  the current state.

  Note that channels can be added to a mix via toggle, which can be
  used to add channels in a particular (e.g. paused) state."
  [mix state-map]
  (toggle* mix state-map))

(defn solo-mode
  "Sets the solo mode of the mix. mode must be one of :mute or :pause"
  [mix mode]
  (solo-mode* mix mode))

;; --- pub / sub --------------------------------------------------------------

(defprotocol Pub
  (sub* [p v ch close?])
  (unsub* [p v ch])
  (unsub-all* [p] [p v]))

(defn pub
  "Creates and returns a pub(lication) of the supplied channel,
  partitioned into topics by the topic-fn. topic-fn will be applied to
  each value on the channel and the result will determine the 'topic'
  on which that value will be put. Channels can be subscribed to
  receive copies of topics using 'sub', and unsubscribed using
  'unsub'. Each topic will be handled by an internal mult on a
  dedicated channel. By default these internal channels are
  unbuffered, but a buf-fn can be supplied which, given a topic,
  creates a buffer with desired properties.

  Each item is distributed to all subs in parallel and synchronously,
  i.e. each sub must accept before the next item is distributed. Use
  buffering/windowing to prevent slow subs from holding up the pub.

  Items received when there are no matching subs get dropped.

  Note that if buf-fns are used then each topic is handled
  asynchronously, i.e. if a channel is subscribed to more than one
  topic it should not expect them to be interleaved identically with
  the source."
  ([ch topic-fn] (pub ch topic-fn (constantly nil)))
  ([ch topic-fn buf-fn]
   (let [mults (atom {})
         ensure-mult (fn [topic]
                       (or (get @mults topic)
                           (get (swap! mults
                                       #(if (% topic) % (assoc % topic (mult (chan (buf-fn topic))))))
                                topic)))
         p (reify
             Mux
             (muxch* [_] ch)
             Pub
             (sub* [_p topic ch close?]
               (let [m (ensure-mult topic)]
                 (tap m ch close?)))
             (unsub* [_p topic ch]
               (when-let [m (get @mults topic)]
                 (untap m ch)))
             (unsub-all* [_] (reset! mults {}))
             (unsub-all* [_ topic] (swap! mults dissoc topic)))]
     (go-loop []
       (let [val (<! ch)]
         (if (nil? val)
           (doseq [m (vals @mults)]
             (close! (muxch* m)))
           (let [topic (topic-fn val)
                 m (get @mults topic)]
             (when m
               (when-not (>! (muxch* m) val)
                 (swap! mults dissoc topic)))
             (recur)))))
     p)))

(defn sub
  "Subscribes a channel to a topic of a pub.

  By default the channel will be closed when the source closes,
  but can be determined by the close? parameter."
  ([p topic ch] (sub p topic ch true))
  ([p topic ch close?] (sub* p topic ch close?)))

(defn unsub
  "Unsubscribes a channel from a topic of a pub"
  [p topic ch]
  (unsub* p topic ch))

(defn unsub-all
  "Unsubscribes all channels from a pub, or a topic of a pub"
  ([p] (unsub-all* p))
  ([p topic] (unsub-all* p topic)))

;; --- map / merge ------------------------------------------------------------

(defn map
  "Takes a function and a collection of source channels, and returns a
  channel which contains the values produced by applying f to the set
  of first items taken from each source channel, followed by applying
  f to the set of second items from each channel, until any one of the
  channels is closed, at which point the output channel will be
  closed. The returned channel will be unbuffered by default, or a
  buf-or-n can be supplied"
  ([f chs] (map f chs nil))
  ([f chs buf-or-n]
   (let [chs (vec chs)
         out (chan buf-or-n)
         cnt (count chs)
         rets (object-array cnt)
         dchan (chan 1)
         dctr (atom nil)
         done (mapv (fn [i]
                      (fn [ret]
                        (aset rets i ret)
                        (when (zero? (swap! dctr dec))
                          (put! dchan (Arrays/copyOf rets cnt)))))
                    (range cnt))]
     (if (zero? cnt)
       (close! out)
       (go-loop []
         (reset! dctr cnt)
         (dotimes [i cnt]
           (try
             (take! (nth chs i) (nth done i))
             (catch Exception _
               (swap! dctr dec))))
         (let [rets (<! dchan)]
           (if (some nil? rets)
             (close! out)
             (do (>! out (apply f rets))
                 (recur))))))
     out)))

(defn merge
  "Takes a collection of source channels and returns a channel which
  contains all values taken from them. The returned channel will be
  unbuffered by default, or a buf-or-n can be supplied. The channel
  will close after all the source channels have closed."
  ([chs] (merge chs nil))
  ([chs buf-or-n]
   (let [out (chan buf-or-n)]
     (go-loop [cs (vec chs)]
       (if (pos? (count cs))
         (let [[v c] (alts! cs)]
           (if (nil? v)
             (recur (filterv #(not= c %) cs))
             (do (>! out v)
                 (recur cs))))
         (close! out)))
     out)))

;; --- deprecated channel ops -------------------------

(defn map<
  "Deprecated - this function will be removed. Use transducer instead"
  {:deprecated "0.1.319.0-6b1aca-alpha", :skip-wiki true}
  [f ch]
  (reify
   impl/Channel
   (close! [_] (impl/close! ch))
   (closed? [_] (impl/closed? ch))

   impl/ReadPort
   (take! [_ fn1]
     (let [ret
       (impl/take! ch
         (reify
          Lock
          (lock [_] (.lock ^Lock fn1))
          (unlock [_] (.unlock ^Lock fn1))

          impl/Handler
          (active? [_] (impl/active? fn1))
          (blockable? [_] true)
          (lock-id [_] (impl/lock-id fn1))
          (commit [_]
           (let [f1 (impl/commit fn1)]
             #(f1 (if (nil? %) nil (f %)))))))]
       (if (and ret (not (nil? @ret)))
         (channels/box (f @ret))
         ret)))

   impl/WritePort
   (put! [_ val fn1] (impl/put! ch val fn1))))

(defn map>
  "Deprecated - this function will be removed. Use transducer instead"
  {:deprecated "0.1.319.0-6b1aca-alpha", :skip-wiki true}
  [f ch]
  (reify
   impl/Channel
   (close! [_] (impl/close! ch))
   (closed? [_] (impl/closed? ch))

   impl/ReadPort
   (take! [_ fn1] (impl/take! ch fn1))

   impl/WritePort
   (put! [_ val fn1]
    (impl/put! ch (f val) fn1))))

(defn filter<
  "Deprecated - this function will be removed. Use transducer instead"
  {:deprecated "0.1.319.0-6b1aca-alpha", :skip-wiki true}
  ([p ch] (filter< p ch nil))
  ([p ch buf-or-n]
   (let [out (chan buf-or-n)]
     (go-loop []
       (let [val (<! ch)]
         (if (nil? val)
           (close! out)
           (do (when (p val) (>! out val))
               (recur)))))
     out)))

(defn remove<
  "Deprecated - this function will be removed. Use transducer instead"
  {:deprecated "0.1.319.0-6b1aca-alpha", :skip-wiki true}
  ([p ch] (remove< p ch nil))
  ([p ch buf-or-n] (filter< (complement p) ch buf-or-n)))

(defn filter>
  "Deprecated - this function will be removed. Use transducer instead"
  {:deprecated "0.1.319.0-6b1aca-alpha", :skip-wiki true}
  [p ch]
  (reify
   impl/Channel
   (close! [_] (impl/close! ch))
   (closed? [_] (impl/closed? ch))

   impl/ReadPort
   (take! [_ fn1] (impl/take! ch fn1))

   impl/WritePort
   (put! [_ val fn1]
    (if (p val)
      (impl/put! ch val fn1)
      (channels/box (not (impl/closed? ch)))))))

(defn remove>
  "Deprecated - this function will be removed. Use transducer instead"
  {:deprecated "0.1.319.0-6b1aca-alpha", :skip-wiki true}
  [p ch]
  (filter> (complement p) ch))

(defn- mapcat* [f in out]
  (go-loop []
    (let [val (<! in)]
      (if (nil? val)
        (close! out)
        (do (doseq [v (f val)]
              (>! out v))
            (when-not (impl/closed? out)
              (recur)))))))

(defn mapcat<
  "Deprecated - this function will be removed. Use transducer instead"
  {:deprecated "0.1.319.0-6b1aca-alpha", :skip-wiki true}
  ([f in] (mapcat< f in nil))
  ([f in buf-or-n]
   (let [out (chan buf-or-n)]
     (mapcat* f in out)
     out)))

(defn mapcat>
  "Deprecated - this function will be removed. Use transducer instead"
  {:deprecated "0.1.319.0-6b1aca-alpha", :skip-wiki true}
  ([f out] (mapcat> f out nil))
  ([f out buf-or-n]
   (let [in (chan buf-or-n)]
     (mapcat* f in out)
     in)))

(defn unique
  "Deprecated - this function will be removed. Use transducer instead"
  {:deprecated "0.1.319.0-6b1aca-alpha", :skip-wiki true}
  ([ch] (unique ch nil))
  ([ch buf-or-n]
   (let [out (chan buf-or-n)]
     (go (loop [last nil]
           (let [v (<! ch)]
             (when (not (nil? v))
               (if (= v last)
                 (recur last)
                 (do (>! out v)
                     (recur v))))))
         (close! out))
     out)))

(defn partition
  "Deprecated - this function will be removed. Use transducer instead"
  {:deprecated "0.1.319.0-6b1aca-alpha", :skip-wiki true}
  ([n ch] (partition n ch nil))
  ([n ch buf-or-n]
   (let [out (chan buf-or-n)]
     (go-loop [arr [] idx 0]
       (let [v (<! ch)]
         (if (not (nil? v))
           (let [arr (conj arr v) new-idx (inc idx)]
             (if (< new-idx n)
               (recur arr new-idx)
               (do (>! out arr) (recur [] 0))))
           (do (when (> idx 0) (>! out arr))
               (close! out)))))
     out)))

(defn partition-by
  "Deprecated - this function will be removed. Use transducer instead"
  {:deprecated "0.1.319.0-6b1aca-alpha", :skip-wiki true}
  ([f ch] (partition-by f ch nil))
  ([f ch buf-or-n]
   (let [out (chan buf-or-n)]
     (go-loop [lst [] last ::nothing]
       (let [v (<! ch)]
         (if (not (nil? v))
           (let [new-itm (f v)]
             (if (or (= new-itm last) (identical? last ::nothing))
               (recur (conj lst v) new-itm)
               (do (>! out lst) (recur [v] new-itm))))
           (do (when (> (count lst) 0) (>! out lst))
               (close! out)))))
     out)))
