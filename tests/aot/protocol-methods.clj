(defn check [label expected actual]
  (when-not (= expected actual)
    (throw (AssertionError. (str label ": expected " (pr-str expected) ", got " (pr-str actual))))))
;; A type that names a protocol has to have the method itself.
(defprotocol Node (value [n env]) (other [n]))
(deftype Half [] Node (value [_ e] e))
(defrecord HalfRecord [] Node (value [_ e] e))
(defn missing [x] (try (other x) (catch AbstractMethodError e :abstract) (catch IllegalArgumentException e :none)))
(defn halves [] [(Half.) (HalfRecord.) (reify Node (value [_ e] e)) 1])
(check "a method left out" [:abstract :abstract :abstract :none] (mapv missing (halves)))
(extend-type Object Node (other [_] :object))
(check "an extension does not replace it" [:abstract :abstract :abstract :object] (mapv missing (halves)))
(println "Protocol methods OK")
(shutdown-agents)
