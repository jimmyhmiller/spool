;; The native nREPL server, asked over a socket. Replies are matched by id.
(require '[spool.nrepl :as n] '[spool.nrepl.bencode :as b])
(import '(java.net Socket) '(java.io BufferedInputStream ByteArrayInputStream))

(doseq [x [0 -17 "" "hé😀" [1 ["a"] {}] {:a {:b "c"} :n/k 1} 123456789012345678901234567890]]
  (assert (= x (b/read-message (ByteArrayInputStream. (b/encode x)))) (pr-str x)))
(assert (= "d1:ai1e1:bi2ee" (String. (b/encode {:b 2 :a 1}) "UTF-8")))
(assert (nil? (b/read-message (ByteArrayInputStream. (byte-array 0)))))

(def server (n/start-server))
(def socket (doto (Socket. "127.0.0.1" (int (:port server))) (.setSoTimeout 15000)))
(def in (BufferedInputStream. (.getInputStream socket)))
(def ids (atom 0))
(def early (atom []))
(defn send! [m]
  (let [id (str (swap! ids inc))] (b/write-message (.getOutputStream socket) (assoc m :id id)) id))
(defn next-for [id]
  (if-let [r (first (filter #(= id (:id %)) @early))]
    (do (swap! early (fn [all] (vec (remove #(identical? r %) all)))) r)
    (let [r (b/read-message in)]
      (assert r "the server closed the connection")
      (if (= id (:id r)) r (do (swap! early conj r) (recur id))))))
(defn await-status [id status]
  (loop [out []]
    (let [r (next-for id) out (conj out r)] (if (some #{status} (:status r)) out (recur out)))))
(defn ask [m] (await-status (send! m) "done"))
(defn all [k rs] (keep k rs))
(defn text [k rs] (apply str (all k rs)))
(defn statuses [rs] (set (mapcat :status rs)))

(def session (:new-session (first (ask {:op "clone"}))))
(defn ev [code & {:as more}] (ask (merge {:op "eval" :session session :code code} more)))
(defmacro check [expected actual] `(let [e# ~expected a# ~actual] (assert (= e# a#) (str '~actual "\n  gave " (pr-str a#)))))

;; Values, output and the bindings of a session.
(check ["3" "nil" "4"] (all :value (ev "(+ 1 2) (println \"hé😀\") (+ 1 *2)")))
(check "hé😀\n" (text :out (ev "(println \"hé😀\")")))
(check "e\n" (text :err (ev "(binding [*out* *err*] (println \"e\"))")))
(check 5000 (count (text :out (ev "(print (apply str (repeat 5000 \\x)))"))))
(check ["#'foo.bar/x" "1"] (rest (all :value (ev "(ns foo.bar) (def x 1) x"))))
(check ["1"] (all :value (ev "x")))
(check ["user"] (all :ns (ev "1" :ns "user")))
(check ["1"] (all :value (ev "x")))
(ev "(set! *print-length* 2)")
(check ["(0 1 ...)"] (all :value (ev "(range 9)")))
(ev "(set! *print-length* nil)")
;; Errors.
(let [r (ev "(/ 1 0)")]
  (assert (contains? (statuses r) "eval-error"))
  (check ["class java.lang.ArithmeticException"] (all :root-ex r)))
(check ["java.lang.ArithmeticException"] (all :value (ev "(class *e)")))
(assert (.startsWith ^String (text :err (ev "(foo")) "Syntax error reading source"))
(assert (contains? (statuses (ev "1" :ns "nope")) "namespace-not-found"))
(assert (contains? (statuses (ask {:op "zip"})) "unknown-op"))
(assert (contains? (statuses (ask {:op "eval" :session "none" :code "1"})) "unknown-session"))
;; A file, with its own name and lines.
(check ["#'lf/f"] (all :value (ask {:op "load-file" :session session :file "(ns lf)\n(defn f [] 1)" :file-path "/a/lf.clj" :file-name "lf.clj"})))
(check ["[\"/a/lf.clj\" 2 foo.bar]"] (all :value (ev "[(:file (meta #'lf/f)) (:line (meta #'lf/f)) (ns-name *ns*)]")))
;; A loop without end, and a sleep, are stopped; the session keeps its state.
(doseq [code ["(loop [] (recur))" "(Thread/sleep 60000)"]]
  (let [id (send! {:op "eval" :session session :code (str "(println :go) (def kept 9)" code)})]
    (loop [] (when-not (:value (next-for id)) (recur)))
    (next-for id)
    (ask {:op "interrupt" :session session :interrupt-id id})
    (assert (contains? (statuses (await-status id "done")) "interrupted"))
    (check ["9"] (all :value (ev "kept")))))
(assert (contains? (statuses (ask {:op "interrupt" :session session})) "session-idle"))
;; Input.
(let [id (send! {:op "eval" :session session :code "[(read-line) (read-line)]"})]
  (await-status id "need-input")
  (ask {:op "stdin" :session session :stdin "one\ntwo\n"})
  (check ["[\"one\" \"two\"]"] (all :value (await-status id "done"))))
;; The quota of the printer.
(let [r (ev "(range 100)" :nrepl.middleware.print/quota 10)]
  (check ["(0 1 2 3 4"] (all :value r))
  (assert (contains? (statuses r) "nrepl.middleware.print/truncated")))
;; Sessions are apart from each other, and a clone begins with the state of its origin.
(let [other (:new-session (first (ask {:op "clone" :session session})))
      fresh (:new-session (first (ask {:op "clone"})))]
  (check ["foo.bar"] (all :value (ask {:op "eval" :session other :code "(ns-name *ns*)"})))
  (check ["user"] (all :value (ask {:op "eval" :session fresh :code "(ns-name *ns*)"})))
  (let [slow (send! {:op "eval" :session other :code "(do (Thread/sleep 400) :slow)"})]
    (check [":quick"] (all :value (ask {:op "eval" :session fresh :code ":quick"})))
    (assert (empty? (filter #(= slow (:id %)) @early)) "one session waited for another")
    (check [":slow"] (all :value (await-status slow "done"))))
  (ask {:op "close" :session other})
  (assert (not (some #{other} (:sessions (first (ask {:op "ls-sessions"})))))))
(let [{:keys [ops versions]} (first (ask {:op "describe"}))]
  (assert (every? ops [:eval :load-file :clone :close :interrupt :stdin :describe :ls-sessions]))
  (assert (and (:nrepl versions) (:clojure versions))))
((:stop server))
(println "nREPL server OK")
(System/exit 0)
