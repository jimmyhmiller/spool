(ns spool.java.net
  "The classes of java.net and java.nio.channels: spool.socket implements them,
  and this says what they extend."
  (:require [spool.java :refer [defclass!]]))

(doseq [[name & bases]
        [["java.net.SocketAddress" "java.lang.Object" "java.io.Serializable"]
         ["java.net.InetSocketAddress" "java.net.SocketAddress"]
         ["java.net.UnixDomainSocketAddress" "java.net.SocketAddress"]
         ["java.net.InetAddress" "java.lang.Object" "java.io.Serializable"]
         ["java.net.Inet4Address" "java.net.InetAddress"]
         ["java.net.Inet6Address" "java.net.InetAddress"]
         ["java.net.Socket" "java.lang.Object" "java.io.Closeable"]
         ["java.net.ServerSocket" "java.lang.Object" "java.io.Closeable"]
         ["java.net.SocketInputStream" "java.io.InputStream"]
         ["java.net.SocketOutputStream" "java.io.OutputStream"]
         ["java.net.StandardSocketOptions$StdSocketOption" "java.lang.Object" "java.net.SocketOption"]
         ["sun.nio.ch.ChannelInputStream" "java.io.InputStream"]
         ["java.nio.channels.Channels$1" "java.io.OutputStream"]
         ["java.nio.channels.SocketChannel" "java.lang.Object" "java.nio.channels.ByteChannel" "java.nio.channels.GatheringByteChannel"
          "java.nio.channels.ScatteringByteChannel" "java.nio.channels.NetworkChannel"]
         ["java.nio.channels.ServerSocketChannel" "java.lang.Object" "java.nio.channels.NetworkChannel"]
         ["sun.nio.ch.SocketChannelImpl" "java.nio.channels.SocketChannel"]
         ["sun.nio.ch.ServerSocketChannelImpl" "java.nio.channels.ServerSocketChannel"]]]
  (defclass! name bases))

(require 'spool.socket)
