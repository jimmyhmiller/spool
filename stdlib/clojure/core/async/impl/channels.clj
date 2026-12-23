;;   Copyright (c) Rich Hickey and contributors. All rights reserved.
;;   The use and distribution terms for this software are covered by the
;;   Eclipse Public License 1.0 (http://opensource.org/licenses/eclipse-1.0.php)
;;   which can be found in the file epl-v10.html at the root of this distribution.
;;   By using this software in any fashion, you are agreeing to be bound by
;;   the terms of this license.
;;   You must not remove this notice, or any other, from this software.

(ns ^{:skip-wiki true}
  clojure.core.async.impl.channels
  "The parts of upstream's namespace that libraries use. The channel itself is
  native."
  (:require [clojure.datafy :as datafy]
            [clojure.core.async.impl.buffers])
  (:import [clojure.lang IDeref]))

(defn box [val]
  (reify IDeref
    (deref [_] val)))

(defn appm
  "returns closure that applies f to arg and has the metadata of f"
  [f arg]
  (with-meta #(f arg) (meta f)))

(defn chan
  ([buf] (chan buf nil))
  ([buf xform] (chan buf xform nil))
  ([buf xform exh] (clojure.core.async/chan buf xform exh)))

(extend-protocol clojure.core.protocols/Datafiable
  clojure.core.async.impl.channels.ManyToManyChannel
  (datafy [c]
    (let [[puts takes closed b] (clojure.core.async/__inspect c)]
      (with-meta
        (cond-> {:put-count puts :take-count takes :closed? closed}
          b (assoc :buffer (datafy/datafy b)))
        {::datafy/obj c}))))
