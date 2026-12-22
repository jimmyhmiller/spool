;; Tasks that cannot leak.
;;
;; When with-scope, race or with-timeout returns, all that it started has ended,
;; and what the losers had open is closed.
;;
;;     bin/spool examples/tour/scopes.clj
(ns scopes
  (:require [spool.scope :refer [with-scope fork race with-timeout]]))

(def open (atom #{}))

(defn fetch "Reads from a mirror, which takes ms milliseconds." [mirror ms]
  (swap! open conj mirror)
  (try
    (Thread/sleep (long ms))
    (str "data from " mirror)
    (finally (swap! open disj mirror))))

;; The first answer wins. The others are cancelled, and their finally blocks have run.
(println (race [#(fetch "Oslo" 300) #(fetch "Lima" 20) #(fetch "Pune" 500)]))
(println "still open:" @open)

;; One failure ends its siblings, and is what you see.
(println (try
           (with-scope [s]
             (let [slow (fork s (fetch "Oslo" 5000))
                   bad (fork s (throw (ex-info "The disk is full" {:free 0})))]
               [@slow @bad]))
           (catch Exception e (str (ex-message e) " " (ex-data e)))))
(println "still open:" @open)

;; A limit on time holds for everything inside.
(println (try (with-timeout 50 (fetch "Oslo" 5000))
              (catch java.util.concurrent.TimeoutException _ "too slow")))
(println "still open:" @open)
