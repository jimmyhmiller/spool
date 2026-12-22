;; Darwin BSD sockets. Blocking calls release the runtime while they wait.
(ns apps.net
  (:require [spool.ffi :as ffi]))

(ffi/defcfn c-socket "socket" [:int :int :int] :int)
(ffi/defcfn c-setsockopt "setsockopt" [:int :int :int :pointer :int] :int)
(ffi/defcfn c-bind "bind" [:int :pointer :int] :int)
(ffi/defcfn c-listen "listen" [:int :int] :int)
(ffi/defcfn c-accept "accept" [:int :pointer :pointer] :int :blocking)
(ffi/defcfn c-recv "recv" [:int :pointer :size_t :int] :ssize_t :blocking)
(ffi/defcfn c-send "send" [:int :pointer :size_t :int] :ssize_t :blocking)
(ffi/defcfn c-close "close" [:int] :int)

(defn- check [n what] (if (neg? n) (throw (ex-info (str what " failed") {})) n))

(defn- enable! [fd level option]
  (ffi/with-alloc [one 4]
    (ffi/write one :int32 1)
    (check (c-setsockopt fd level option one 4) "setsockopt")))

(defn listen [port]
  (let [fd (check (c-socket 2 1 0) "socket")]
    (enable! fd 0xffff 4)                                 ; SOL_SOCKET SO_REUSEADDR
    (ffi/with-alloc [addr 16]
      ;; sockaddr_in: length, family, port and address in network order.
      (ffi/write-bytes addr (byte-array (map unchecked-byte
                                             (concat [16 2 (quot port 256) (rem port 256) 127 0 0 1]
                                                     (repeat 8 0)))))
      (check (c-bind fd addr 16) "bind"))
    (check (c-listen fd 128) "listen")
    fd))

(defn accept [fd]
  (let [conn (check (c-accept fd ffi/null ffi/null) "accept")]
    (enable! conn 6 1)                                    ; IPPROTO_TCP TCP_NODELAY
    (enable! conn 0xffff 0x1022)                          ; SOL_SOCKET SO_NOSIGPIPE
    {:fd conn :buffer (ffi/alloc 8192)}))

(defn receive! [{:keys [fd buffer]}]
  (let [n (c-recv fd buffer 8192 0)]
    (when (pos? n) (ffi/read-bytes buffer n))))

(defn send! [{:keys [fd]} ^bytes data]
  (let [size (alength data)]
    (ffi/with-alloc [p size]
      (ffi/write-bytes p data)
      (loop [sent 0]
        (when (< sent size)
          (recur (+ sent (check (c-send fd (ffi/slice p sent) (- size sent) 0) "send"))))))))

(defn close! [{:keys [fd buffer]}] (ffi/free buffer) (c-close fd))
