-- | This module provides extensible APIs for socket addresses.
module Network.Socket.Address (
    -- * Socket address
    SocketAddress (..),
    getPeerName,
    getSocketName,

    -- * Socket operations
    connect,
    connectWith,
    bind,
    accept,
    acceptWith,

    -- * ByteString-based sending and receiving
    sendTo,
    sendAllTo,
    sendToWith,
    recvFrom,
    recvWith,
    recvFromWith,

    -- * Buffer-based sending and receiving

    -- ** Basic
    sendBufTo,
    sendBufToWith,
    recvBufFrom,
    recvBufFromWith,

    -- ** Advanced
    sendBufMsg,
    sendBufMsgWith,
    recvBufMsg,
    recvBufMsgWith,
) where

import Network.Socket.Buffer
import Network.Socket.ByteString.IO
import Network.Socket.Name
import Network.Socket.Syscall
import Network.Socket.Types
import Network.Socket.Wait
