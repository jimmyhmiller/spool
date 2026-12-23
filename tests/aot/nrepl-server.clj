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
;; It ends the printing of what has no end, with every printer, and when it is sent in parts.
(doseq [printer [nil "cider.nrepl.pprint/pprint" "nrepl.util.print/pr"]]
  (let [r (ask (cond-> {:op "eval" :session session :code "(range)" :nrepl.middleware.print/quota 50} printer (assoc :nrepl.middleware.print/print printer)))]
    (check [50] (map count (all :value r)))
    (assert (contains? (statuses r) "nrepl.middleware.print/truncated"))))
(let [r (ev "(range)" :nrepl.middleware.print/quota 50 :nrepl.middleware.print/stream? "1" :nrepl.middleware.print/buffer-size 20)]
  (check 50 (count (apply str (all :value r)))) (assert (< 2 (count (all :value r))))
  (assert (contains? (statuses r) "nrepl.middleware.print/truncated")))
;; No part ends within a character.
(let [r (ev "(apply str (repeat 9 \"\\ud83d\\ude00\"))" :nrepl.middleware.print/stream? 1 :nrepl.middleware.print/buffer-size 4)]
  (check (pr-str (apply str (repeat 9 "\ud83d\ude00"))) (apply str (all :value r))) (assert (= 3 (count (all :value r)))))
(check "(0 1 2 3 4 5 6 7 8 9)" (apply str (all :value (ev "(range 10)" :nrepl.middleware.print/stream? 1 :nrepl.middleware.print/buffer-size 5))))
;; What editors call the printers, and the options of each.
(let [code "(array-map :first {:a [1 2 3] :b \"text\"} :second {:a [1 2 3] :b \"text\"})"
      wide "{:first {:a [1 2 3], :b \"text\"}, :second {:a [1 2 3], :b \"text\"}}"
      narrow "{:first {:a [1 2 3], :b \"text\"},\n :second {:a [1 2 3], :b \"text\"}}"
      printed (fn [printer options] (let [r (ev code :nrepl.middleware.print/print (str "cider.nrepl.pprint/" printer) :nrepl.middleware.print/options options)]
                                      (assert (not (contains? (statuses r) "nrepl.middleware.print/error"))) (first (all :value r))))]
  (doseq [[printer width] {"pprint" "right-margin" "clojure-pprint" "right-margin" "orchard-pprint" "max-width" "fipp-pprint" "width" "puget-pprint" "width" "zprint-pprint" "width"}]
    (check wide (printed printer {width 80}))
    (check narrow (printed printer {width 40})))
  (check wide (printed "pr" {"width" 40}))
  (check "{:first {:a #, :b \"text\"}, :second {:a #, :b \"text\"}}" (printed "pprint" {"level" 2 "right-margin" 80})))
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
;; The ops of the editors.
(require 'spool.nrepl.tools)
(ask {:op "load-file" :session session :file-path "tools_demo.clj" :file-name "tools_demo.clj"
      :file "(ns tools-demo (:require [clojure.test :refer [deftest is]] [clojure.string :as str]))\n(defn shout \"Louder.\" [s] (str s \"!\"))\n(deftest good (is true))\n(deftest bad (is (= 1 2)))\n(deftest worse (is (/ 1 0)))"})
(defn tool [op & {:as m}] (first (ask (merge {:op op :session session :ns "tools-demo"} m))))
(defn candidates [prefix & more] (map :candidate (:completions (apply tool "complete" :prefix prefix more))))
(assert (some #{"shout"} (candidates "sho" :context [])) "an empty list is Emacs Lisp's nil")
(check ["str/join"] (candidates "str/jo"))
(assert (some #{"java.util.ArrayList"} (candidates "java.util.ArrayL")))
(check "album" (first (candidates "alb" :context "(defn f [{:keys [album]}] __prefix__)")))
(check ["Louder." "shout" "tools-demo" "[s]"] ((juxt :doc :name :ns :arglists-str) (tool "info" :sym "shout")))
(let [{:keys [file line]} (tool "cider/info" :sym "reduce-kv")
      text (nth (line-seq (clojure.java.io/reader (java.net.URL. file))) (dec line))]
  (assert (.contains ^String text "reduce-kv") "a definition in clojure.core is found where it is"))
(check [["s"]] (:eldoc (tool "eldoc" :sym "shout")))
(assert (contains? (set (:status (tool "info" :sym "nothing-of-this-name"))) "no-info"))
(check "(if a (do b))" (:expansion (tool "macroexpand" :code "(when a b)" :expander "macroexpand-1" :display-namespaces "tidy")))
(check ["bad" "good" "shout" "worse"] (:ns-vars (tool "ns-vars")))
(check {:ns 1 :var 3 :test 3 :pass 1 :fail 1 :error 1} (:summary (tool "test")))
(check {:ns 1 :var 2 :test 2 :pass 0 :fail 1 :error 1} (:summary (tool "retest")))
(check "java.lang.ArithmeticException" (:class (tool "test-stacktrace" :var "worse" :index 0)))
(ev "(/ 1 0)")
(check ["Divide by zero"] (all :message (ask {:op "analyze-last-stacktrace" :session session})))
(check "(defn f [x]\n  (let [y 1]\n    y))" (:formatted-code (tool "format-code" :code "(defn f [x]\n(let [y 1]\n  y)  )")))
(check "(custom a\n  b)" (:formatted-code (tool "format-code" :code "(custom a\nb)" :options {:indents {:custom [["inner" 0]]}})))
(check "{:a 1}\n#thing [1]" (:formatted-edn (tool "format-edn" :edn "{:a    1} #thing [1]")))
;; The inspector.
(defn inspected [r] (read-string (:value r)))
(defn shown [r] (apply str (map #(cond (string? %) % (= :newline (first %)) "\n" :else (second %)) (inspected r))))
(let [r (first (ev "{:a {:b (range 100)}}" :inspect "true"))]
  (assert (.contains (shown r) ":a = {:b (0 1 2 3 4 ...)}") (shown r))
  (let [index (fn [r text] (some #(when (and (seq? %) (= text (second %))) (nth % 2)) (inspected r)))
        r (tool "inspect-push" :idx (index r "{:b (0 1 2 3 4 ...)}"))
        r (tool "inspect-push" :idx (index r "(0 1 2 3 4 ...)"))]
    (check "(:a :b)" (:path r))
    (assert (.contains (shown r) "showing page: 1 of 4") (shown r))
    (assert (.contains (shown (tool "inspect-next-page")) " 32. 32"))
    (check "(:a :b (nth 33))" (:path (tool "inspect-push" :idx (index (tool "cider/inspect-refresh") "33")))))
  (assert (.contains (shown (tool "inspect-next-sibling")) "Value: 34"))
  (assert (.contains (shown (tool "inspect-pop")) "showing page: 2 of 4")))
(assert (.contains (shown (first (ev "[{:x 1 :y 2} {:x 3}]" :inspect "true"))) "●normal table"))
(assert (.contains (shown (tool "inspect-toggle-view-mode")) "| # | :x |  :y |"))
(assert (.contains (shown (first (ev "[1 2 6 \"\"]" :inspect "true"))) "Contents"))
(let [t (shown (tool "inspect-display-analytics"))]
  (assert (.contains t "java.lang.Long: 3 (75.0%)")) (assert (.contains t "numbers: from 1 to 6, 3.00 on average")))
(assert (not (.contains (shown (tool "inspect-display-analytics")) "Analytics")))
(check "[1 2 6 \"\"]" (:value (tool "inspect-print-current-value")))

;; ClojureDocs, from a file: nothing is downloaded.
(let [cache (java.nio.file.Files/createTempDirectory "spool-docs" (make-array java.nio.file.attribute.FileAttribute 0))
      docs (str cache "/docs.edn")]
  (spit docs "{:clojure.core/reduce {:name \"reduce\" :examples [\"(reduce + [1])\"] :notes nil :see-alsos [:clojure.core/reductions]}}")
  (alter-var-root (requiring-resolve 'spool.ide.clojuredocs/cache-file) (fn [_] (fn [] (java.io.File. (str cache "/cache.edn")))))
  (check ["ok" "done"] (vec (:status (tool "clojuredocs-refresh-cache" :export-edn-url docs))))
  (check {:name "reduce" :examples ["(reduce + [1])"] :see-alsos ["clojure.core/reductions"]} (:clojuredocs (tool "clojuredocs-lookup" :sym "reduce")))
  (assert (contains? (set (:status (tool "clojuredocs-lookup" :sym "shout"))) "no-doc")))

;; Where things are, in Clojure or in Coil.
(doseq [[sym file] '{clojure.core/map ".clj" clojure.core/inc "numbers.coil" clojure.core/cons "core.coil" clojure.java.io/copy "java-io.coil" clojure.set/union "set.clj"}
        :let [_ (requiring-resolve sym) i (tool "info" :sym (str sym) :ns "user")]]
  (assert (.endsWith (str (:file i)) file) [sym i])
  (assert (.startsWith ^String ((requiring-resolve 'clojure.repl/source-fn) sym) "(def") sym))
(doseq [code ["nil" "\"text\"" "(atom {:a 1})" "#'str" "*ns*" "String" "(ex-info \"no\" {:a 1})" "(int-array 3)" "#{1 2}" "(iterate inc 1)" "(promise)" "1/2" "(java.util.ArrayList. [1 2])"]]
  (assert (seq (inspected (first (ev code :inspect "true")))) code))
;; Tracing.
(check "traced" (:var-status (tool "toggle-trace-var" :sym "shout")))
(check "(tools-demo/shout \"a\")\n└─→ \"a!\"\n" (text :out (ev "(tools-demo/shout \"a\")")))
(check "untraced" (:var-status (tool "toggle-trace-var" :sym "shout")))
(check "" (text :out (ev "(tools-demo/shout \"a\")")))
;; Taps come on the request that subscribed.
(let [id (send! {:op "cider/tap-subscribe" :session session})
      subscription (:cider/tap-subscribe (next-for id))]
  (ev "(tap> {:tapped 1})")
  (let [{:keys [idx summary]} (:cider/tap-value (next-for id))]
    (check "{:tapped 1}" summary)
    (assert (.contains (shown (tool "cider/tap-inspect" :idx idx)) ":tapped = 1")))
  (tool "cider/tap-unsubscribe" :subscription subscription)
  (await-status id "done"))
(tool "undef" :sym "shout")
(assert (not (some #{"shout"} (candidates "sho"))))
((:stop server))
(println "nREPL server OK")
(System/exit 0)
