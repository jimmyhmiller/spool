;; Looking around in a program over nREPL: references, specs, resources, missing
;; names, times, and output that no evaluation made.
(require '[spool.nrepl :as n] '[spool.nrepl.bencode :as b] '[spool.nrepl.browse] '[clojure.string :as str] 'shapes)
(import '(java.net Socket) '(java.io BufferedInputStream))
(def server (n/start-server))
(def socket (doto (Socket. "127.0.0.1" (int (:port server))) (.setSoTimeout 15000)))
(def in (BufferedInputStream. (.getInputStream socket)))
(def ids (atom 0))
(defn send! [m] (let [id (str (swap! ids inc))] (b/write-message (.getOutputStream socket) (assoc m :id id)) id))
(defn await-done [id] (loop [out []] (let [r (b/read-message in)] (assert r "closed") (let [out (cond-> out (= id (:id r)) (conj r))] (if (and (= id (:id r)) (some #{"done"} (:status r))) out (recur out))))))
(defn ask [m] (apply merge (await-done (send! m))))
(defmacro check [expected actual] `(let [e# ~expected a# ~actual] (assert (= e# a#) (str '~actual "\n  gave " (pr-str a#)))))
(def session (:new-session (ask {:op "clone"})))
(defn op [o & {:as m}] (ask (merge {:op o :session session :ns "shapes"} m)))
(defn places [k r] (mapv (juxt :name :line) (k r)))

;; A parameter with the name of a var is no use of it.
(check [["shapes/total" 19]] (places :fn-refs (op "cider/fn-refs" :sym "area")))
(check [["shapes/double-up" 16]] (places :fn-refs (op "fn-refs" :sym "grow")))
(assert (str/ends-with? (:file-url (first (:fn-refs (op "cider/fn-refs" :sym "grow")))) "src/shapes.clj"))
(check ["shapes/grow"] (mapv :name (:fn-deps (op "cider/fn-deps" :sym "double-up"))))
(check ["clojure.string/upper-case"] (mapv :name (:fn-deps (op "cider/fn-deps" :sym "shout"))))
(check [] (:fn-refs (op "cider/fn-refs" :sym "no-such")))

(let [r (:who-implements (op "cider/who-implements" :sym "Shape"))]
  (check "protocol" (:kind r))
  (check [["shapes.Square" 4] ["String" 8] ["nil" 8]] (places :impls r)))
(let [r (:who-implements (op "cider/who-implements" :sym "grow"))]
  (check "multimethod" (:kind r)) (check 2 (count (:dispatch-values r)))
  (check [["Square" 14] [":default" 15]] (places :impls r)))
(check "other" (:kind (:who-implements (op "cider/who-implements" :sym "total"))))
(check ["shapes/Shape"] (mapv :name (:type-protocols (op "cider/type-protocols" :sym "Square"))))
(check ["shapes/Shape"] (mapv :name (:protocols-with-method (op "cider/protocols-with-method" :method "label"))))

;; Specs
(op "eval" :code "(require '[clojure.spec.alpha :as s]) (s/def ::side (s/and int? #(< 0 % 10))) (s/def ::shape (s/keys :req-un [::side]))")
(check ["::shape" ":shapes/shape" ":shapes/side"] (:spec-list (op "cider/spec-list" :filter-regex "shape")))
(check ["clojure.spec.alpha/keys" ":req-un" [":shapes/side"]] (:spec-form (op "cider/spec-form" :spec-name "::shape")))
(check ["clojure.spec.alpha/and" "clojure.core/int?" ["clojure.core/fn" ["%"] ["clojure.core/<" "0" "%" "10"]]] (:spec-form (op "spec-form" :spec-name ":shapes/side")))
(let [s (:spec-example (op "cider/spec-example" :spec-name ":shapes/shape"))]
  (if (clojure.java.io/resource "clojure/test/check/generators.cljc")
    (assert (< 0 (:side (read-string s)) 10) s)
    (assert (str/starts-with? s "Examples are made by org.clojure/test.check") s)))

;; Files
(let [f (java.io.File/createTempFile "slurp" ".txt") u (str (.toURI f))]
  (spit f "héllo")
  (check ["héllo" "text/plain"] ((juxt :body (comp first :content-type)) (op "cider/slurp" :url u)))
  (.delete f)
  (assert (str/starts-with? (:body (op "cider/slurp" :url u)) "There is no file")))
(assert (str/starts-with? (:body (op "cider/slurp" :url "http://127.0.0.1/")) "Only files"))
(assert (str/ends-with? (:resource-path (op "cider/resource" :name "shapes.clj")) "src/shapes.clj"))
(assert (vector? (:resources-list (op "cider/resources-list"))))

;; Missing names
(assert (some #{{:name "clojure.string" :type "ns"}} (:candidates (op "cider/resolve-missing" :symbol "str/upper-case"))))
(assert (some #{{:name "clojure.string" :type "ns"}} (:candidates (op "cider/resolve-missing" :symbol "upper-case"))))
(assert (some #{{:name "java.util.ArrayList" :type "class"}} (:candidates (op "cider/resolve-missing" :symbol "ArrayList."))))
(assert (some #{{:name "shapes.Square" :type "type" :ns "shapes"}} (:candidates (op "cider/resolve-missing" :symbol "Square" :ns "user"))))
(check [{:ns "clojure.set" :source "suggested"}] (:candidates (op "cider/resolve-alias" :alias "set" :ns "shapes")))
(check [{:ns "my.set" :source "preferred"}] (:candidates (op "cider/resolve-alias" :alias "set" :ns "shapes" :preferred ["my.set"])))

;; Times
(check "profiled" (:value (op "cider/profile-toggle-var" :sym "slow")))
(op "eval" :code "(dotimes [_ 3] (slow 5))")
(let [s (str (:value (op "cider/profile-summary")))] (assert (str/includes? s "shapes/slow") s))
(check "unprofiled" (:value (op "cider/profile-toggle-var" :sym "slow")))
(check "profile-invalid-var" (:value (op "cider/profile-toggle-var" :sym "Shape")))
(check "profile-no-such-var" (:value (op "cider/profile-toggle-var" :sym "nothing")))
(let [f shapes/total] (check "profiled" (:value (op "cider/profile-toggle-ns"))) (check "unprofiled" (:value (op "cider/profile-toggle-ns"))) (assert (identical? f shapes/total)))
(check "profile-cleared" (:value (op "cider/profile-clear")))

;; What a thread prints that has the root bindings
(let [id (send! {:op "cider/out-subscribe" :session session})]
  (await-done id)
  (.start (Thread. (fn [] (println "from a thread"))))
  (check "from a thread" (str/trim (loop [s ""] (if (str/includes? s "\n") s (let [r (b/read-message in)] (recur (str s (when (= id (:id r)) (:out r)))))))))
  (check session (:out-unsubscribe (op "cider/out-unsubscribe"))))
((:stop server))
(println "Browsing OK")
(System/exit 0)
