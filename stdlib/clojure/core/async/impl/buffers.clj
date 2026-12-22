;;   Copyright (c) Rich Hickey and contributors. All rights reserved.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (http://opensource.org/licenses/eclipse-1.0.php)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns ^{:skip-wiki true}
  clojure.core.async.impl.buffers
  "Constructors for the buffers of this runtime, which are native."
  (:require [clojure.core.async.impl.protocols :as impl]))

(defn fixed-buffer [n] (clojure.core.async/buffer n))
(defn dropping-buffer [n] (clojure.core.async/dropping-buffer n))
(defn sliding-buffer [n] (clojure.core.async/sliding-buffer n))
(defn promise-buffer [] (clojure.core.async/__promise-buffer))

(defn datafy-buffer [buffer]
  {:type (-> buffer class .getSimpleName symbol)
   :count (count buffer)
   :capacity (impl/capacity buffer)})

(extend-protocol clojure.core.protocols/Datafiable
  clojure.core.async.impl.buffers.FixedBuffer
  (datafy [b] (datafy-buffer b))
  clojure.core.async.impl.buffers.DroppingBuffer
  (datafy [b] (datafy-buffer b))
  clojure.core.async.impl.buffers.SlidingBuffer
  (datafy [b] (datafy-buffer b))
  clojure.core.async.impl.buffers.PromiseBuffer
  (datafy [b] (datafy-buffer b)))
