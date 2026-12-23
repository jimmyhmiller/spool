(require '[spool.nrepl.bencode :as b])
(let [[port low] *command-line-args*
      s (doto (java.net.Socket. "127.0.0.1" (Integer/parseInt port)) (.setSoTimeout 15000))
      in (java.io.BufferedInputStream. (.getInputStream s)) n (atom 0)
      ask (fn [m] (let [id (str (swap! n inc))]
                    (b/write-message (.getOutputStream s) (assoc m :id id))
                    (loop [out []] (let [r (b/read-message in) out (if (= id (:id r)) (conj out r) out)]
                                     (if (and (= id (:id r)) (some #{"done"} (:status r))) out (recur out))))))
      session (:new-session (first (ask {:op "clone"})))
      value (fn [code] (last (keep :value (ask {:op "eval" :session session :code code}))))
      refresh (fn [& more] (let [r (ask (merge {:op "cider/refresh" :session session} (apply hash-map more)))]
                             [(set (mapcat :loaded r)) (set (mapcat :status r)) (some :error-ns r)]))
      edit (fn [text] (Thread/sleep 20) (spit low text))]
  (assert (= "1" (value "(require 'app.high) app.high/seen")))
  ;; Before the first reload.
  (edit "(ns app.low) (defn value [] 2)")
  (let [[loaded status] (refresh)]
    (assert (= #{"app.low" "app.high"} loaded) loaded)
    (assert (status "ok")))
  (assert (= "2" (value "app.high/seen")) "what uses it was loaded again, too")
  (assert (= #{} (first (refresh))) "nothing changed")
  ;; A mistake is reported, and mending it is enough.
  (edit "(ns app.low) (defn value [] (nope))")
  (let [[_ status where] (refresh)] (assert (and (status "error") (= "app.low" where)) [status where]))
  (edit "(ns app.low) (defn value [] 3) (def ready (atom false)) (defn go [] (reset! ready true))")
  (assert ((second (refresh :after "app.low/go")) "invoked-after"))
  (assert (= "[3 true]" (value "[app.high/seen @app.low/ready]")))
  (println "nREPL reload OK")
  (System/exit 0))
