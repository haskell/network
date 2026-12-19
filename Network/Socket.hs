{-# LANGUAGE CPP #-}

-----------------------------------------------------------------------------

-- |
-- Module      :  Network.Socket
-- Copyright   :  (c) The University of Glasgow 2001
-- License     :  BSD-style (see the file libraries/network/LICENSE)
--
-- Maintainer  :  libraries@haskell.org
-- Stability   :  provisional
-- Portability :  portable
--
-- This is the main module of the network package supposed to be
-- used with either "Network.Socket.ByteString" or
-- "Network.Socket.ByteString.Lazy" for sending/receiving.
--
-- Here are two minimal example programs using the TCP/IP protocol:
--
-- * a server that echoes all data that it receives back
-- * a client using it
--
-- > -- Echo server program
-- > module Main (main) where
-- >
-- > import Control.Concurrent (forkFinally)
-- > import qualified Control.Exception as E
-- > import Control.Monad (unless, forever, void)
-- > import qualified Data.ByteString as S
-- > import qualified Data.List.NonEmpty as NE
-- > import Network.Socket
-- > import Network.Socket.ByteString (recv, sendAll)
-- >
-- > main :: IO ()
-- > main = runTCPServer Nothing "3000" talk
-- >   where
-- >     talk s = do
-- >         msg <- recv s 1024
-- >         unless (S.null msg) $ do
-- >           sendAll s msg
-- >           talk s
-- >
-- > -- from the "network-run" package.
-- > runTCPServer :: Maybe HostName -> ServiceName -> (Socket -> IO a) -> IO a
-- > runTCPServer mhost port server = do
-- >     addr <- resolve
-- >     E.bracket (open addr) close loop
-- >   where
-- >     resolve = do
-- >         let hints = defaultHints {
-- >                 addrFlags = [AI_PASSIVE]
-- >               , addrSocketType = Stream
-- >               }
-- >         NE.head <$> getAddrInfo (Just hints) mhost (Just port)
-- >     open addr = E.bracketOnError (openSocket addr) close $ \sock -> do
-- >         setSocketOption sock ReuseAddr 1
-- >         withFdSocket sock setCloseOnExecIfNeeded
-- >         bind sock $ addrAddress addr
-- >         listen sock 1024
-- >         return sock
-- >     loop sock = forever $ E.bracketOnError (accept sock) (close . fst)
-- >         $ \(conn, _peer) -> void $
-- >             -- 'forkFinally' alone is unlikely to fail and leak @conn@,
-- >             -- but 'E.bracketOnError' above is needed if your case has
-- >             -- non-atomic setup (e.g. spawning a subprocess to handle
-- >             -- @conn@) before @conn@ is properly cleaned up
-- >             forkFinally (server conn) (const $ gracefulClose conn 5000)
--
-- > {-# LANGUAGE OverloadedStrings #-}
-- > -- Echo client program
-- > module Main (main) where
-- >
-- > import qualified Control.Exception as E
-- > import qualified Data.ByteString.Char8 as C
-- > import qualified Data.List.NonEmpty as NE
-- > import Network.Socket
-- > import Network.Socket.ByteString (recv, sendAll)
-- >
-- > main :: IO ()
-- > main = runTCPClient "127.0.0.1" "3000" $ \s -> do
-- >     sendAll s "Hello, world!"
-- >     msg <- recv s 1024
-- >     putStr "Received: "
-- >     C.putStrLn msg
-- >
-- > -- from the "network-run" package.
-- > runTCPClient :: HostName -> ServiceName -> (Socket -> IO a) -> IO a
-- > runTCPClient host port client = do
-- >     addr <- resolve
-- >     E.bracket (open addr) close client
-- >   where
-- >     resolve = do
-- >         let hints = defaultHints { addrSocketType = Stream }
-- >         NE.head <$> getAddrInfo (Just hints) (Just host) (Just port)
-- >     open addr = E.bracketOnError (openSocket addr) close $ \sock -> do
-- >         connect sock $ addrAddress addr
-- >         return sock
--
-- These examples throw an exception when 'getAddrInfo' cannot resolve
-- a name.  To handle the failure as a value, use 'getaddrinfo' instead.
--
-- A 'Socket' is meant to be used by one thread at a time, with one
-- exception: one thread may only read from it while another only writes
-- to it.  Two threads reading, or two writing, at the same time interleave their
-- data unpredictably, and closing a 'Socket' which another thread still
-- uses can hit a new socket that has been given the same descriptor.
--
-- To stop a thread blocked on a 'Socket' from another thread, for
-- instance the other direction of a proxy when one peer has gone, tell it
-- through an 'Control.Concurrent.STM.STM' action given to 'recvBufWith',
-- 'acceptWith' and the like, described under \"Event polling\" below,
-- rather than closing the 'Socket' under it.
module Network.Socket (
    -- * Address information
    getAddrInfo,
    getaddrinfo,

    -- ** Types
    HostName,
    ServiceName,
    AddrInfo (..),
    defaultHints,

    -- ** Flags
    AddrInfoFlag (..),
    addrInfoFlagImplemented,

    -- * Socket
    Socket,
    socket,
    openSocket,
    labelSocket,
    socketLabel,
    socketToHandle,

    -- ** Socket types
    SocketType (
        GeneralSocketType,
        UnsupportedSocketType,
        NoSocketType,
        Stream,
        Datagram,
        Raw,
        RDM,
        SeqPacket
    ),
    isSupportedSocketType,
    getSocketType,

    -- ** Family
    Family (
        GeneralFamily,
        UnsupportedFamily,
        AF_UNSPEC,
        AF_UNIX,
        AF_INET,
        AF_INET6,
        AF_IMPLINK,
        AF_PUP,
        AF_CHAOS,
        AF_NS,
        AF_NBS,
        AF_ECMA,
        AF_DATAKIT,
        AF_CCITT,
        AF_SNA,
        AF_DECnet,
        AF_DLI,
        AF_LAT,
        AF_HYLINK,
        AF_APPLETALK,
        AF_ROUTE,
        AF_NETBIOS,
        AF_NIT,
        AF_802,
        AF_ISO,
        AF_OSI,
        AF_NETMAN,
        AF_X25,
        AF_AX25,
        AF_OSINET,
        AF_GOSSIP,
        AF_IPX,
        Pseudo_AF_XTP,
        AF_CTF,
        AF_WAN,
        AF_SDL,
        AF_NETWARE,
        AF_NDD,
        AF_INTF,
        AF_COIP,
        AF_CNT,
        Pseudo_AF_RTIP,
        Pseudo_AF_PIP,
        AF_SIP,
        AF_ISDN,
        Pseudo_AF_KEY,
        AF_NATM,
        AF_ARP,
        Pseudo_AF_HDRCMPLT,
        AF_ENCAP,
        AF_LINK,
        AF_RAW,
        AF_RIF,
        AF_NETROM,
        AF_BRIDGE,
        AF_ATMPVC,
        AF_ROSE,
        AF_NETBEUI,
        AF_SECURITY,
        AF_PACKET,
        AF_ASH,
        AF_ECONET,
        AF_ATMSVC,
        AF_IRDA,
        AF_PPPOX,
        AF_WANPIPE,
        AF_BLUETOOTH,
        AF_CAN
    ),
    isSupportedFamily,
    packFamily,
    unpackFamily,

    -- ** Protocol number
    ProtocolNumber,
    defaultProtocol,

    -- * Socket address
    -- $sockaddr
    SockAddr (..),
    isSupportedSockAddr,
    getPeerName,
    getSocketName,

    -- ** IPv4 host address
    HostAddress,
    hostAddressToTuple,
    tupleToHostAddress,

    -- ** IPv6 host address
    HostAddress6,
    hostAddress6ToTuple,
    tupleToHostAddress6,

    -- ** Flow info
    FlowInfo,

    -- ** Scope ID
    ScopeID,
    ifNameToIndex,
    ifIndexToName,

    -- ** Port number
    PortNumber,
    defaultPort,
    socketPortSafe,
    socketPort,

    -- * Socket operations
    connect,
    bind,
    listen,
    accept,

    -- ** Closing
    close,
    close',
    unsafeClose,
    gracefulClose,
    unsafeGracefulClose,
    shutdown,
    ShutdownCmd (..),

    -- * Buffer-based sending and receiving
    -- $buffer

    -- ** Basic
    sendBuf,
    recvBuf,
    recvBufNoWait,
    sendBufTo,
    recvBufFrom,

    -- ** Advanced
    -- $bufferMsg
    sendBufMsg,
    recvBufMsg,
    MsgFlag (
        MSG_OOB,
        MSG_DONTROUTE,
        MSG_PEEK,
        MSG_EOR,
        MSG_TRUNC,
        MSG_CTRUNC,
        MSG_WAITALL
    ),

    -- * Control messages

    -- ** Messages
    Cmsg (..),
    CmsgId (
        CmsgId,
        CmsgIdIPv4TTL,
        CmsgIdIPv6HopLimit,
        CmsgIdIPv4TOS,
        CmsgIdIPv6TClass,
        CmsgIdIPv4PktInfo,
        CmsgIdIPv6PktInfo,
        CmsgIdFds,
        UnsupportedCmsgId
    ),

    -- ** Looking up
    lookupCmsg,
    filterCmsg,

    -- ** Decoding
    ControlMessage (..),
    IPv4TTL (..),
    IPv6HopLimit (..),
    IPv4TOS (..),
    IPv6TClass (..),
    IPv4PktInfo (..),
    IPv6PktInfo (..),

    -- * UNIX-domain socket
    isUnixDomainSocketAvailable,
    socketPair,
    sendFd,
    recvFd,
    getPeerCredential,

    -- * Socket options
    SocketOption (
        SockOpt,
        UnsupportedSocketOption,
        AcceptConn,
        Debug,
        ReuseAddr,
        SoDomain,
        Type,
        SoProtocol,
        SoError,
        DontRoute,
        Broadcast,
        SendBuffer,
        RecvBuffer,
        KeepAlive,
        KeepInit,
        OOBInline,
        TimeToLive,
        MaxSegment,
        NoDelay,
        Cork,
        Linger,
        ReusePort,
        RecvLowWater,
        SendLowWater,
        RecvTimeOut,
        SendTimeOut,
        UseLoopBack,
        UserTimeout,
        IPv6Only,
        RecvIPv4TTL,
        RecvIPv4TOS,
        RecvIPv4PktInfo,
        DontFragment,
        RecvIPv6HopLimit,
        RecvIPv6TClass,
        RecvIPv6PktInfo,
        MulticastIF,
        MulticastTTL,
        MulticastLoop,
        AddMembership,
        DropMembership
    ),
    isSupportedSocketOption,
    whenSupported,
    getSocketOption,
    setSocketOption,

    -- ** General socket options
    StructLinger (..),
    SocketTimeout (..),
    getSockOpt,
    setSockOpt,

    -- ** Integrated socket options
    SockOptValue (..),
    setSockOptValue,

    -- ** File descriptor flags
    setCloseOnExecIfNeeded,
    getCloseOnExec,
    setNonBlockIfNeeded,
    getNonBlock,

    -- * File descriptors
    withFdSocket,
    unsafeFdSocket,
    touchSocket,
    socketToFd,
    mkSocket,

    -- * Event polling
    -- $eventpolling

    -- ** Giving up on a blocked operation
    withReadable,
    withWritable,
    acceptWith,
    connectWith,
    recvBufWith,
    recvBufFromWith,
    sendBufWith,
    sendBufToWith,
    sendBufMsgWith,
    recvBufMsgWith,
    gracefulCloseWith,
    unsafeGracefulCloseWith,
    Drained (..),
    -- $gracefulCloseManager

    -- ** What a given-up operation can fail with
    isClosedSocketError,
    isTransientAcceptError,
    isPortUnreachableError,

    -- ** Waiting for readiness
    waitReadSocketSTM,
    waitAndCancelReadSocketSTM,
    waitWriteSocketSTM,
    waitAndCancelWriteSocketSTM,

    -- * Name information
    getNameInfo,
    getnameinfo,
    NameInfoQuery (..),
    NameInfoFlag (..),

    -- * Errors of getaddrinfo and getnameinfo
    GaiError (
        EAI_ADDRFAMILY,
        EAI_AGAIN,
        EAI_BADFLAGS,
        EAI_FAIL,
        EAI_FAMILY,
        EAI_MEMORY,
        EAI_NODATA,
        EAI_NONAME,
        EAI_OVERFLOW,
        EAI_SERVICE,
        EAI_SOCKTYPE,
        EAI_SYSTEM,
        GaiErrorCode
    ),
    gaiErrorCode,
    gaiErrorString,

    -- * Local host name
    getHostName,

    -- * Multicast group
    MulticastGroup (..),

    -- * Special constants
    maxListenQueue,

    -- * Deprecated
    withSocketsDo,
    fdSocket,
)
where

import Network.Socket.Buffer hiding (
    recvBufFrom,
    recvBufMsg,
    sendBufMsg,
    sendBufTo,
 )
import Network.Socket.Cbits
import Network.Socket.Fcntl
import Network.Socket.Flag
import Network.Socket.Handle
import Network.Socket.If
import Network.Socket.Info
#if !defined(mingw32_HOST_OS)
import Network.Socket.Posix.HostName(getHostName)
#else
import Network.Socket.Win32.HostName(getHostName)
#endif
import Network.Socket.Internal
import Network.Socket.Name hiding (getPeerName, getSocketName)
import Network.Socket.Options
import Network.Socket.STM
import Network.Socket.Shutdown
import Network.Socket.SockAddr
import Network.Socket.Syscall hiding (accept, bind, connect)
import Network.Socket.Types
import Network.Socket.Unix
import Network.Socket.Wait (
    isClosedSocketError,
    isPortUnreachableError,
    isTransientAcceptError,
    recvBufFromWith,
    recvBufWith,
    sendBufWith,
    withReadable,
    withWritable,
 )
#if !defined(mingw32_HOST_OS)
import Network.Socket.Posix.Cmsg
#else
import Network.Socket.Win32.Cmsg
#endif

-- $sockaddr
--
-- For address types of your own, see "Network.Socket.Address".

-- $buffer
--
-- @'Foreign.Ptr.Ptr' 'Data.Word.Word8'@ represents a buffer.  The
-- functions here take a pointer to a buffer and its length.  To allocate
-- a buffer, use 'Foreign.Marshal.Alloc.allocaBytes' or
-- 'Foreign.Marshal.Alloc.mallocBytes' from "Foreign.Marshal.Alloc", or
-- 'Foreign.ForeignPtr.mallocForeignPtrBytes' from "Foreign.ForeignPtr".
--
-- Most programs should use "Network.Socket.ByteString" or
-- "Network.Socket.ByteString.Lazy" instead, which send and receive
-- 'Data.ByteString.ByteString's.

-- $bufferMsg
--
-- These send and receive a message with control messages, and with
-- several buffers at a time.  For 'Data.ByteString.ByteString's, use
-- 'Network.Socket.ByteString.sendMsg' and
-- 'Network.Socket.ByteString.recvMsg' instead.

-- $eventpolling
--
-- A thread blocked on a socket is stopped here by being told, not by
-- having the socket closed under it and not by an asynchronous exception
-- thrown into it.  Each of 'withReadable', 'acceptWith', 'recvBufWith'
-- and 'recvBufFromWith' takes an 'Control.Concurrent.STM.STM' action
-- beside the operation; whichever settles first decides, 'Left' when the
-- caller gave up and 'Right' when the operation completed, and an
-- operation which has completed wins a tie.  They are for one reader at
-- a time, and 'withReadable' says what else they ask of the caller.
-- 'withWritable', 'connectWith', 'sendBufWith' and 'sendBufToWith' do the
-- same for writing, one writer at a time; a stream given up on in the
-- middle of a send is to be closed.
--
-- The other two ways are going away or gone.  A close ends a wait only
-- because the event manager tells the waiter so, which 'GHC.Conc.closeFdWith'
-- is to stop doing, and a descriptor number is reused; an asynchronous
-- exception does not reach a thread blocked in a socket call on Windows
-- at all.
--
-- A server loop which is told to stop, rather than having its listening
-- socket closed under it:
--
-- > stopping <- newTVarIO False
-- > -- the shutdown handler runs: atomically $ writeTVar stopping True
-- > let loop = acceptWith sock (check =<< readTVar stopping) >>= \case
-- >         Left () -> return ()
-- >         Right (conn, _) -> forkIO (serve conn) >> loop
--
-- A receive which gives up on a deadline, where 'System.Timeout.timeout'
-- cannot cut one short:
--
-- > late <- registerDelay (milliseconds * 1000)
-- > r <- recvBufWith s buf size (check =<< readTVar late)
--
-- The 'Control.Concurrent.STM.STM' action is run more than once, so it
-- has to be a test rather than something which takes what it reads.
--
-- On Windows the readiness comes from an AFD poll which completes on the
-- I/O manager's port, so these behave like on POSIX.
-- "Network.Socket.ByteString" has @recvWith@ and @recvFromWith@ for
-- 'Data.ByteString.ByteString'.

-- $gracefulCloseManager
--
-- #gracefulCloseManager#
--
-- A server which ends each connection with 'gracefulClose' keeps a thread
-- and a socket for every close until the peer's FIN arrives or the timeout
-- expires.  Peers which never close hold them for the whole timeout, and
-- enough of them can use up the server's file descriptors.
-- 'gracefulCloseWith' lets the server bound this itself: its give-up is
-- any 'Control.Concurrent.STM.STM' action, so a close can end at a
-- deadline or as soon as the server wants the slot back.
--
-- The manager below keeps at most a given number of pending closes.  Each
-- close has a 'Control.Concurrent.STM.TVar' of its own; when a new close
-- would exceed the limit, the oldest is evicted by writing its
-- 'Control.Concurrent.STM.TVar', and that close ends immediately.
--
-- > data Manager = Manager
-- >     { mgrLimit   :: Int
-- >     , mgrPending :: TVar (Seq (TVar Bool)) -- oldest first
-- >     }
-- >
-- > newManager :: Int -> IO Manager
-- > newManager n = Manager n <$> newTVarIO Seq.empty
-- >
-- > -- | Close gracefully, waiting at most the timeout (in microseconds),
-- > --   or less if newer closes push this one out.
-- > managedClose :: Manager -> Socket -> Int -> IO (Either () Drained)
-- > managedClose Manager{..} s usec = do
-- >     evicted <- newTVarIO False
-- >     late <- registerDelay usec
-- >     atomically $ do
-- >         q <- readTVar mgrPending
-- >         q' <- case Seq.viewl q of
-- >             oldest Seq.:< rest | Seq.length q >= mgrLimit -> do
-- >                 writeTVar oldest True
-- >                 return rest
-- >             _ -> return q
-- >         writeTVar mgrPending (q' Seq.|> evicted)
-- >     let giveUp = (readTVar late >>= check) `orElse` (readTVar evicted >>= check)
-- >     gracefulCloseWith s giveUp
-- >         `finally` atomically (modifyTVar' mgrPending (Seq.filter (/= evicted)))
-- >
-- > -- | Wait until every pending close has finished.  A server calls
-- > --   this when it stops.
-- > waitClosed :: Manager -> IO ()
-- > waitClosed Manager{..} = atomically $ readTVar mgrPending >>= check . Seq.null
-- >
-- > -- A thread per connection: close at its end.
-- > serve :: Manager -> Socket -> IO ()
-- > serve mgr s = do
-- >     talk s
-- >     -- Release anything heavy, such as buffers, here.
-- >     void $ managedClose mgr s 5000000
-- >
-- > -- A worker of a fixed pool: fork the close, and go back to serving.
-- > work :: Manager -> Socket -> IO ()
-- > work mgr s = do
-- >     talk s
-- >     -- Release anything heavy, such as buffers, here.
-- >     void $ forkIO $ void $ managedClose mgr s 5000000
--
-- A few points:
--
-- * @managedClose@ blocks until the close ends, as @serve@ and @work@
--   show.  The waiting thread costs little: it is blocked in
--   'Control.Concurrent.STM.STM', and the sockets, the scarce resource,
--   are what the manager bounds.  Anything it still holds stays alive
--   until then.  The code is the same on POSIX and Windows.
--
-- * 'Left' means the close was given up on, by the deadline or by
--   eviction; a server can count these.  The socket is closed either way,
--   with an RST if the peer's data was left unread.
--
-- * 'Control.Concurrent.STM.registerDelay' needs @-threaded@.
