;;   Copyright (c) Rich Hickey and contributors. All rights reserved.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (http://opensource.org/licenses/eclipse-1.0.php)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns ^{:skip-wiki true}
  clojure.core.async.impl.protocols
  "What a library implements to supply a port, a handler or a buffer of its own.
  The channels and buffers of this runtime are native. They take part in these
  protocols, and accept any other implementation of Handler and Buffer."
  (:refer-clojure :exclude [take!])
  (:require [spool.host :as host]))

;; This does not require clojure.core.async, which requires it. The operations
;; that are named in full below exist since the start of the program.

(def ^:const ^{:tag 'int} MAX-QUEUE-SIZE 1024)

(defprotocol ReadPort
  (take! [port fn1-handler] "derefable val if taken, nil if take was enqueued"))

(defprotocol WritePort
  (put! [port val fn1-handler] "derefable boolean (false iff already closed) if handled, nil if put was enqueued. Must throw on nil val."))

(defprotocol Channel
  (close! [chan])
  (closed? [chan]))

(defprotocol Handler
  (active? [h] "returns true if has callback. Must work w/o lock")
  (blockable? [h] "returns true if this handler may be blocked, otherwise it must not block")
  (lock-id [h] "a unique id for lock acquisition order, 0 if no lock")
  (commit [h] "commit to fulfilling its end of the transfer, returns cb. Must be called within lock"))

(defprotocol Buffer
  (full? [b] "returns true if buffer cannot accept put")
  (remove! [b] "remove and return next item from buffer, called under chan mutex")
  (add!* [b itm] "if room, add item to the buffer, returns b, called under chan mutex")
  (close-buf! [b] "called on chan closed under chan mutex, return ignored"))

(defprotocol Capacity
  (capacity [b] "The max capacity of the buffer, nil if unknown"))

(defn add!
  ([b] b)
  ([b itm]
   (assert (not (nil? itm)))
   (add!* b itm)))

(defprotocol Executor
  (exec [e runnable] "execute runnable asynchronously"))

;; Defines a buffer that will never block (return true to full?)
(defprotocol UnblockingBuffer)

(deftype ^:no-doc FnHandler [f blockable]
  java.util.concurrent.locks.Lock
  (lock [_])
  (unlock [_])
  Handler
  (active? [_] true)
  (blockable? [_] blockable)
  (lock-id [_] 0)
  (commit [_] f))

;; A blockable FnHandler can never be withdrawn, so a native channel takes its
;; callback as it is. Any other Handler registers with the channel itself, which
;; claims it as upstream's ManyToManyChannel does: lock it, ask active?, commit.
(defn- fn-callback [h]
  (when (and (instance? FnHandler h) (blockable? h))
    (commit h)))

(defn- lock! [h] (when (instance? java.util.concurrent.locks.Lock h) (.lock ^java.util.concurrent.locks.Lock h)))
(defn- unlock! [h] (when (instance? java.util.concurrent.locks.Lock h) (.unlock ^java.util.concurrent.locks.Lock h)))

;; The committed callback, or nil if h was no longer active.
(defn ^:no-doc __claim-handler [h]
  (lock! h)
  (try
    (when (active? h) (commit h))
    (finally (unlock! h))))

;; Two handlers committed together, either of them nil for a native side that
;; needs no commit: [putter-cb taker-cb], or :putter / :taker naming the side
;; that was no longer active, nothing committed. Locked in lock-id order, once
;; if the two share a lock.
(defn ^:no-doc __claim-handler-pair [p t]
  (let [hs (->> [p t] (remove nil?) (sort-by lock-id))
        hs (if (and (= 2 (count hs)) (= (lock-id (first hs)) (lock-id (second hs))))
             [(first hs)] hs)]
    (doseq [h hs] (lock! h))
    (try
      (cond
        (and p (not (active? p))) :putter
        (and t (not (active? t))) :taker
        :else [(when p (commit p)) (when t (commit t))])
      (finally (doseq [h (reverse hs)] (unlock! h))))))

(defn ^:no-doc __same-handler-lock? [a b]
  (= (lock-id a) (lock-id b)))

;; The native classes have no entry in the table of classes, by which protocols
;; are dispatched, so give each one that names no superclass.
(doseq [c ["channels.ManyToManyChannel" "buffers.FixedBuffer" "buffers.DroppingBuffer"
           "buffers.SlidingBuffer" "buffers.PromiseBuffer"]]
  (host/register-class-supers! (str "clojure.core.async.impl." c) []))

;; instance? with the interface of a protocol does not consult that table. This
;; answers nil, not false, for what it does not know, so that others are asked.
(let [prefix "clojure.core.async.impl.protocols"
      named (fn [names] (set (for [n names sep ["." "/"]] (str prefix sep n))))
      channel (named ["ReadPort" "WritePort" "Channel"])
      buffer (named ["Buffer" "Capacity"])
      unblocking (named ["UnblockingBuffer"])]
  (clojure.core/__register-instance-check!
   (fn [class-name val]
     (cond
       (contains? channel class-name) (when (clojure.core.async/chan? val) true)
       (contains? buffer class-name) (when (clojure.core.async/__buffer? val) true)
       (contains? unblocking class-name) (when (clojure.core.async/__unblocking-buffer? val) true)))))

(extend-type clojure.core.async.impl.channels.ManyToManyChannel
  ReadPort
  (take! [port handler]
    (if-let [cb (fn-callback handler)]
      (clojure.core.async/__port-take! port cb)
      (clojure.core.async/__port-take-handler! port handler)))
  WritePort
  (put! [port val handler]
    (if-let [cb (fn-callback handler)]
      (clojure.core.async/__port-put! port val cb)
      (clojure.core.async/__port-put-handler! port val handler)))
  Channel
  (close! [port] (clojure.core.async/close! port))
  (closed? [port] (nth (clojure.core.async/__inspect port) 2)))

(def ^:private native-buffer
  {:full? (fn [b] (clojure.core.async/__buffer-full? b))
   :remove! (fn [b] (clojure.core.async/__buffer-remove! b))
   :add!* (fn [b itm] (clojure.core.async/__buffer-add! b itm))
   :close-buf! (fn [b] (clojure.core.async/__buffer-close! b))})
(def ^:private native-capacity {:capacity (fn [b] (clojure.core.async/__buffer-capacity b))})

(extend clojure.core.async.impl.buffers.FixedBuffer Buffer native-buffer Capacity native-capacity)
(extend clojure.core.async.impl.buffers.DroppingBuffer Buffer native-buffer Capacity native-capacity UnblockingBuffer {})
(extend clojure.core.async.impl.buffers.SlidingBuffer Buffer native-buffer Capacity native-capacity UnblockingBuffer {})
(extend clojure.core.async.impl.buffers.PromiseBuffer Buffer native-buffer Capacity native-capacity UnblockingBuffer {})
