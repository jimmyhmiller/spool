(ns spool.java.nrepl
  "The Java classes of nREPL."
  (:require [spool.java :refer [defclass! defstatics!]])
  (:import (java.io ByteArrayOutputStream OutputStream Reader Writer)
           (java.util.concurrent LinkedBlockingQueue ThreadFactory)
           (java.util.concurrent.atomic AtomicLong)))

;; nREPL 1.0 has the exception in another package, and as a Throwable.
(defclass! "nrepl.QuotaExceeded" ["java.lang.Throwable"])
(defclass! "nrepl.out.QuotaExceeded" ["java.lang.Error"])

(defclass! "nrepl.DaemonThreadFactory" ["java.lang.Object" "java.util.concurrent.ThreadFactory"]
  (fn [^String name-format loader]
    (let [counter (AtomicLong.)]
      (proxy [ThreadFactory] []
        (newThread [^Runnable r]
          (doto (Thread. r)
            (.setName (format name-format (.getAndIncrement counter)))
            (.setContextClassLoader loader)
            (.setDaemon true)))))))

(defclass! "nrepl.SessionThread" ["java.lang.Thread"]
  (fn [run-fn ^String name loader]
    (doto (proxy [Thread] [] (run [] (run-fn) nil))
      (.setName name)
      (.setContextClassLoader loader)
      (.setDaemon true))))

(defstatics! "nrepl.JvmtiAgent"
  {"stopThread" (fn ([thread] (spool.host/stop-thread! thread (ThreadDeath.)) nil)
                  ([thread throwable] (spool.host/stop-thread! thread throwable) nil))})

(defclass! "nrepl.out.QuotaBoundWriter" ["java.io.Writer"]
  (fn [^Writer writer quota]
    (when-not (pos? quota) (throw (IllegalArgumentException. (str "Invalid quota: " quota))))
    (let [remaining (volatile! quota)
          lock (Object.)
          put (fn [size write]
                (locking lock
                  (let [left @remaining n (min size left)]
                    (when (pos? n) (write n) (vreset! remaining (- left n)))
                    (when (> size left) (throw (nrepl.out.QuotaExceeded.))))
                  nil))]
      (proxy [Writer] []
        (write
          ([x] (cond (string? x) (put (count x) (fn [n] (.write writer ^String x 0 (int n))))
                     (integer? x) (put 1 (fn [_] (.write writer (int x))))
                     :else (put (alength ^chars x) (fn [n] (.write writer ^chars x 0 (int n))))))
          ([x off len] (put len (fn [n] (if (string? x) (.write writer ^String x (int off) (int n))
                                          (.write writer ^chars x (int off) (int n)))))))
        (flush [] (.flush writer))
        (close [] (.close writer))
        (toString [] (.toString writer))))))

(defclass! "nrepl.out.TeeOutputStream" ["java.io.OutputStream"]
  (fn [^OutputStream out1 ^OutputStream out2]
    (let [flushing (volatile! false)]
      (proxy [OutputStream] []
        (write
          ([b] (if (bytes? b)
                 (do (.write out1 ^bytes b) (.write out2 ^bytes b))
                 (do (.write out1 (int b)) (.write out2 (int b)))))
          ([b off len] (.write out1 ^bytes b (int off) (int len)) (.write out2 ^bytes b (int off) (int len))))
        ;; One of the streams can lead back here.
        (flush []
          (when-not @flushing
            (vreset! flushing true)
            (try (.flush out1) (.flush out2) (finally (vreset! flushing false)))))
        (close [] (try (.close out1) (finally (.close out2))))))))

(defn- single? [b] (zero? (bit-and (int b) 0x80)))
(defn- starting? [b] (or (single? b) (= 0xC0 (bit-and (int b) 0xC0))))

(defclass! "nrepl.out.CallbackBufferedOutputStream" ["java.io.OutputStream"]
  (fn [callback size]
    (let [buffer (ByteArrayOutputStream.)
          lock (Object.)
          pass (fn [force]
                 (when (pos? (.size buffer))
                   (let [content (.toString buffer "UTF-8")
                         n (if (or force (>= (.size buffer) size)) (count content) (inc (.lastIndexOf content "\n")))]
                     (when (pos? n)
                       (callback (subs content 0 n))
                       (.reset buffer)
                       (when (< n (count content))
                         (let [rest (.getBytes (subs content n) "UTF-8")] (.write buffer rest 0 (alength rest))))))))
          write-all (fn [^bytes b off len]
                      (loop [off off len len]
                        (when (pos? len)
                          ;; At least one byte: characters of several bytes can
                          ;; have filled the buffer beyond its size.
                          (let [n (min (max (- size (.size buffer)) 1) len)
                                [n whole] (if (single? (aget b (+ off n -1))) [n true]
                                            ;; Don't part the bytes of a character.
                                            (loop [n n]
                                              (cond (>= (inc n) len) [n false]
                                                    (starting? (aget b (+ off n))) [n true]
                                                    :else (recur (inc n)))))]
                            (.write buffer b (int off) (int n))
                            (when whole (pass false))
                            (recur (+ off n) (- len n))))))]
      (proxy [OutputStream] []
        (write
          ([b] (locking lock
                 (cond (bytes? b) (write-all b 0 (alength ^bytes b))
                       (single? b) (do (.write buffer (int b))
                                       (when (or (= 10 (int b)) (>= (.size buffer) size)) (pass false)))
                       :else (do (when (and (>= (.size buffer) size) (starting? b)) (pass false))
                                 (.write buffer (int b))))
                 nil))
          ([b off len] (locking lock (write-all b off len) nil)))
        (flush [] (locking lock (pass true) nil))
        (close [] (locking lock (pass true) nil))))))

(defclass! "nrepl.in.QueuePollingReader" ["java.io.Reader"]
  (fn [^LinkedBlockingQueue queue request-input]
    (proxy [Reader] []
      (close [] (.clear queue))
      (read
        ([] (let [c (request-input)] (if (or (nil? c) (= c -1)) -1 (int c))))
        ([^chars buf] (.read ^Reader this buf 0 (alength buf)))
        ([^chars buf off len]
         (if (zero? len) 0
           ;; Only the first character asks the client for input. The rest is
           ;; what is in the queue already.
           (let [c (request-input)]
             (if (or (nil? c) (= c -1)) -1
               (do (aset buf off (char c))
                   (loop [i 1]
                     (if-let [c (when (< i len) (.poll queue))]
                       (do (aset buf (+ off i) (char c)) (recur (inc i)))
                       i)))))))))))
