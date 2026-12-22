;; Debugging over a socket, as an editor does: tags, steps, every command, and a
;; client that goes away. Replies are matched by id.
(require '[spool.nrepl :as n] '[spool.nrepl.bencode :as b] '[spool.nrepl.debugger])
(import '(java.net Socket) '(java.io BufferedInputStream))
(def server (n/start-server))
(defn connect []
  (let [s (doto (Socket. "127.0.0.1" (int (:port server))) (.setSoTimeout 15000))]
    {:socket s :in (BufferedInputStream. (.getInputStream s)) :early (atom [])}))
(def ^:dynamic *c* (connect))
(def ids (atom 0))
(defn send! [m] (let [id (str (swap! ids inc))] (b/write-message (.getOutputStream ^Socket (:socket *c*)) (assoc m :id id)) id))
(defn next-for [id]
  (if-let [r (first (filter #(= id (:id %)) @(:early *c*)))]
    (do (swap! (:early *c*) (fn [all] (vec (remove #(identical? r %) all)))) r)
    (let [r (b/read-message (:in *c*))]
      (assert r "the server closed the connection")
      (if (= id (:id r)) r (do (swap! (:early *c*) conj r) (recur id))))))
(defn await-done [id] (loop [out []] (let [r (next-for id) out (conj out r)] (if (some #{"done"} (:status r)) out (recur out)))))
(defn ask [m] (await-done (send! m)))
(defn all [k rs] (keep k rs))
(defmacro check [expected actual] `(let [e# ~expected a# ~actual] (assert (= e# a#) (str '~actual "\n  gave " (pr-str a#)))))
(defn start [] {:session (:new-session (first (ask {:op "clone"}))) })
(def session (:session (start)))
(defn ev [code & {:as more}] (ask (merge {:op "eval" :session session :code code} more)))
(def debugger (send! {:op "init-debugger" :session session}))
(defn step "The next thing that the debugger says." [] (next-for debugger))
(defn answer [s x] (check #{"done"} (set (mapcat :status (ask {:op "debug-input" :key (:key s) :input (if (string? x) x (pr-str x))})))))
(defn steps
  "Evaluates CODE, answers each step in turn, the last answer again and again, and gives [steps replies]."
  [code & answers]
  (let [seen (atom [])
        run (send! {:op "eval" :session session :code code :file "/x/a.clj" :line 10 :column 3})]
    (loop [answers answers]
      (let [r (or (first (filter #(= run (:id %)) @(:early *c*)))
                  (first (filter #(= debugger (:id %)) @(:early *c*)))
                  (let [r (b/read-message (:in *c*))] (swap! (:early *c*) conj r) r))]
        (cond (= debugger (:id r)) (do (step) (swap! seen conj r)
                                       (if (:key r) (do (answer r (first answers)) (recur (if (next answers) (next answers) answers))) (recur answers)))
              (= run (:id r)) [@seen (await-done run)]
              :else (recur answers))))))
(defn at [ss] (map (juxt :coor :debug-value) ss))

(ev "#dbg\n(defn f [x]\n  (let [y (inc x)]\n    (* x y)))" :file "/x/a.clj" :line 10 :column 1)
(let [[ss rs] (steps "(f 2)" :next)]
  (check [[[3 1 1 1] "2"] [[3 1 1] "3"] [[3 2 1] "2"] [[3 2 2] "3"] [[3 2] "6"] [[3] "6"]] (at ss))
  (check ["6"] (all :value rs))
  (let [s (nth ss 2)]
    (check #{["x" "2"] ["y" "3"]} (set (:locals s)))
    (check ["/x/a.clj" 11 1 "user"] ((juxt :file :line :column :original-ns) s))
    (check "(defn f [x]\n  (let [y (inc x)]\n    (* x y)))" (:code s))
    (assert (some #{"next"} (:input-type s))) (assert (some #{"quit"} (:input-type s)))))
;; Going on, leaving, and going to a place.
(check 1 (count (first (steps "(f 2)" :continue))))
(check 2 (count (first (steps "[(f 2) (f 3)]" :continue))))
(check 1 (count (first (steps "[(f 2) (f 3)]" :continue-all))))
(check [[[3 1 1 1] "2"] [[3 1 1] "3"]] (take 2 (at (first (steps "(f 2)" :out)))))
(check [[[3 1 1 1] "2"] [[3 2] "6"]] (at (first (steps "(f 2)" {:response :here :coord [3 2]} :continue))))
(check ["16"] (all :value (second (steps "(f 2)" {:response :inject :code 3} :next :next {:response :inject :code '(* x 4)} :continue))))
(let [[ss rs] (steps "(f 2)" :trace)]
  (check 1 (count ss))
  (check "| | (inc x) => 3\n" (subs (apply str (all :out rs)) 0 17)))
;; Quitting ends the evaluation, and the session goes on.
(let [[ss rs] (steps "(f 2)" :quit)] (check 1 (count ss)) (check [] (all :value rs)) (assert (some #{"interrupted"} (mapcat :status rs))))
(check ["3"] (all :value (ev "(+ 1 2)")))
;; Questions at a step do not end it.
(let [[ss] (steps "(f 2)" :next {:response :eval :code '(+ x 100)} :inspect :locals {:response :eval :code '(nonsense)} :stacktrace :continue)]
  (check [[3 1 1 1] [3 1 1] [3 1 1] [3 1 1] [3 1 1] nil [3 1 1] nil [3 1 1]] (map :coor ss))
  (check "102" (:debug-value (nth ss 2)))
  (assert (re-find #"Long" (:inspect (nth ss 3)))) (assert (re-find #"x" (:inspect (nth ss 4))))
  (check ["eval-error"] (:status (nth ss 5))) (check ["stack"] (:status (nth ss 7))))
(let [[ss] (steps "(f 2)" :eval "(+ x 5)" :continue)]
  (check "expression" (:input-type (second ss))) (check "7" (:debug-value (nth ss 2))))
;; Breaks at one form, with a condition, and when something is thrown.
(ev "(defn g [n] #break ^{:break/when (= n 2)} (+ 1 n))")
(check [[[3] "3"]] (at (first (steps "(map g [1 2 3])" :next))))
(ev "(defn h [n] #dbgexn (inc (/ 1 n)))")
(let [[ss rs] (steps "[(h 1) (h 0)]" {:response :inject :code 41})]
  (check [["Divide by zero" [3 1]]] (map (juxt :caught-msg :coor) ss)) (check ["[2 42]"] (all :value rs)))
;; Methods, threads and functions called by others.
(ev "#dbg (deftype T [a] Object (toString [_] (str a (inc a))))")
(check ["\"12\""] (all :value (second (steps "(str (T. 1))" :next))))
(check ["[6 12]"] (all :value (second (steps "(mapv deref [(future (f 2)) (future (f 3))])" :next))))
;; Going into a function that has no breaks, by its source.
(let [file (java.io.File/createTempFile "stepped" ".clj")]
  (spit file "(ns stepped)\n\n(defn inner [a]\n  (* a a))\n(defn outer [b]\n  (inc (inner b)))\n")
  (ask {:op "load-file" :session session :file (slurp file) :file-path (str file) :file-name (.getName file)})
  (ev "(ns user)")
  (ev "#dbg (defn k [n] (stepped/inner (dec n)))")
  (let [[ss rs] (steps "(k 4)" :next :in :next)]
    (check [[[3 1 1] "4"] [[3 1] "3"] [[3 1] "3"] [[3 2] "3"] [[3] "9"] [[3] "9"]] (at ss))
    (check [(str file) 3 "stepped"] ((juxt :file :line :original-ns) (nth ss 2))) (check ["9"] (all :value rs)))
  (check ["16"] (all :value (ev "(stepped/inner 4)")))
  ;; A file with a tag in it.
  (spit file "(ns stepped)\n(def z 1)\n(defn inner [a]\n  #break (* a a))\n")
  (ask {:op "load-file" :session session :file (slurp file) :file-path (str file) :file-name (.getName file)})
  (let [[ss] (steps "(stepped/inner 3)" :next)] (check [[[3] "9"]] (at ss)) (check 3 (:line (first ss))))
  (.delete file))
(assert (some #(= "stepped" (first %)) (:list (first (ask {:op "debug-instrumented-defs"})))))
;; Values shown in the source.
(ev "(defn lit [x] (let [y (* 2 x)] y))" :enlighten "true" :file "/x/a.clj" :line 1 :column 1)
(let [[ss] (steps "(lit 4)")]
  (assert (every? #(= ["enlighten"] (:status %)) ss)) (check "true" (:erase-previous (first ss)))
  (check [[[3 1 1 2] "4"] [[3 1 1] "8"] [[3 2] "8"] [[3] "8"]] (rest (at ss))))
;; When the client goes away the program gets an error, and does not wait for ever.
(def other (binding [*c* (connect)]
             (let [s (:session (start)) d (send! {:op "init-debugger" :session s})]
               (send! {:op "eval" :session s :code "(def ended (try (f 2) (catch Exception e (ex-message e))))"})
               (next-for d) (.close ^Socket (:socket *c*)))))
(loop [n 0] (when-not (= ["\"The editor that was debugging has gone\""] (all :value (ev "ended"))) (assert (< n 100)) (Thread/sleep 20) (recur (inc n))))
((:stop server))
(println "Debugger OK")
(System/exit 0)
