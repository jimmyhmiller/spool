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
         ["java.nio.channels.SelectableChannel" "java.lang.Object" "java.nio.channels.Channel"]
         ["java.nio.channels.spi.AbstractSelectableChannel" "java.nio.channels.SelectableChannel"]
         ["java.nio.channels.Selector" "java.lang.Object" "java.io.Closeable"]
         ["java.nio.channels.SelectionKey" "java.lang.Object"]
         ["sun.nio.ch.KQueueSelectorImpl" "java.nio.channels.Selector"]
         ["sun.nio.ch.EPollSelectorImpl" "java.nio.channels.Selector"]
         ["sun.nio.ch.SelectionKeyImpl" "java.nio.channels.SelectionKey"]
         ["sun.nio.ch.SocketAdaptor" "java.net.Socket"]
         ["sun.nio.ch.ServerSocketAdaptor" "java.net.ServerSocket"]
         ["java.nio.channels.SocketChannel" "java.nio.channels.spi.AbstractSelectableChannel" "java.nio.channels.ByteChannel" "java.nio.channels.GatheringByteChannel"
          "java.nio.channels.ScatteringByteChannel" "java.nio.channels.NetworkChannel"]
         ["java.nio.channels.ServerSocketChannel" "java.nio.channels.spi.AbstractSelectableChannel" "java.nio.channels.NetworkChannel"]
         ["sun.nio.ch.SocketChannelImpl" "java.nio.channels.SocketChannel"]
         ["sun.nio.ch.ServerSocketChannelImpl" "java.nio.channels.ServerSocketChannel"]]]
  (defclass! name bases))

(require 'spool.socket)
