{-# LANGUAGE CPP #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}

#include "HsNetDef.h"

module Network.Socket.Types (
    -- * Socket type
    Socket,
    CSocket,
    withFdSocket,
    unsafeFdSocket,
    touchSocket,
    fdSocket,
    mkSocket,
    invalidateSocket,
    labelSocket,
    socketLabel,
    close,
    close',
    unsafeClose,
    c_close,

    -- * Types of socket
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
    packSocketType,
    unpackSocketType,

    -- * Family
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

    -- * Socket address typeclass
    SocketAddress (..),
    withSocketAddress,
    withNewSocketAddress,

    -- * Socket address type
    SockAddr (..),
    isSupportedSockAddr,
    HostAddress,
    hostAddressToTuple,
    hostAddressToTuple',
    tupleToHostAddress,
    HostAddress6,
    hostAddress6ToTuple,
    tupleToHostAddress6,
    FlowInfo,
    ScopeID,
    peekSockAddr,
    pokeSockAddr,
    withSockAddr,

    -- * Null socket address type
    NullSockAddr (..),

    -- * Unsorted
    ProtocolNumber,
    defaultProtocol,
    PortNumber,
    defaultPort,

    -- * Low-level helpers
    zeroMemory,
    htonl,
    ntohl,
    In6Addr (..),

    -- * Multicast Group
    MulticastGroup (..),
) where

import Data.IORef (
    IORef,
    atomicModifyIORef',
    mkWeakIORef,
    modifyIORef',
    newIORef,
    readIORef,
 )
import Foreign.C.Error (throwErrno)
import GHC.Conc (closeFdWith)
import GHC.Exts (touch#)
import GHC.IO (IO (..))
import GHC.IORef (IORef (..))
import GHC.STRef (STRef (..))
import System.Posix.Types (Fd)

#if defined(mingw32_HOST_OS)
import Network.Socket.Cbits (c_INVALID_SOCKET)
#endif
import Network.Socket.Imports

import Network.Socket.Types.Family
import Network.Socket.Types.SockAddr

-----------------------------------------------------------------------------

#if defined(mingw32_HOST_OS)
-- | @SOCKET@, a @UINT_PTR@.
type CSocket = CUIntPtr
#else
type CSocket = CInt
#endif

-- | Basic type for a socket.
data Socket
    = Socket
        (IORef CSocket)
        CSocket {- for Show -}
        (IORef String {- for IOException annotation -})

instance Show Socket where
    show (Socket _ ofd _) = "<socket: " ++ show ofd ++ ">"

instance Eq Socket where
    Socket ref1 _ _ == Socket ref2 _ _ = ref1 == ref2

{-# DEPRECATED fdSocket "Use withFdSocket or unsafeFdSocket instead" #-}

-- | Currently, this is an alias of `unsafeFdSocket`.
fdSocket :: Socket -> IO CSocket
fdSocket = unsafeFdSocket

-- | Getting a file descriptor from a socket.
--
--   If a 'Socket' is shared with multiple threads and
--   one uses 'unsafeFdSocket', unexpected issues may happen.
--   Consider the following scenario:
--
--   1) Thread A acquires a 'Fd' from 'Socket' by 'unsafeFdSocket'.
--
--   2) Thread B closes the 'Socket'.
--
--   3) Thread C opens a new 'Socket'. Unfortunately it gets the same 'Fd'
--      number which thread A is holding.
--
--   In this case, it is safer for Thread A to clone 'Fd' by
--   'System.Posix.IO.dup'. But this would still suffer from
--   a race condition between 'unsafeFdSocket' and 'close'.
--
--   If you use this function, you need to guarantee that the 'Socket' does not
--   get garbage-collected until after you finish using the file descriptor.
--   'touchSocket' can be used for this purpose.
--
--   A safer option is to use 'withFdSocket' instead.
unsafeFdSocket :: Socket -> IO CSocket
unsafeFdSocket (Socket ref _ _) = readIORef ref

-- | Ensure that the given 'Socket' stays alive (i.e. not garbage-collected)
--   at the given place in the sequence of IO actions. This function can be
--   used in conjunction with 'unsafeFdSocket' to guarantee that the file
--   descriptor is not prematurely freed.
--
-- > fd <- unsafeFdSocket sock
-- > -- using fd with blocking operations such as accept(2)
-- > touchSocket sock
touchSocket :: Socket -> IO ()
touchSocket (Socket ref _ _) = touch ref

touch :: IORef a -> IO ()
touch (IORef (STRef mutVar)) =
    -- Thanks to a GHC issue, this touch# may not be quite guaranteed
    -- to work. There's talk of replacing the touch# primop with one
    -- that works better with the optimizer. But this seems to be the
    -- "right" way to do it for now.
    IO $ \s -> (# touch# mutVar s, () #)

-- | Get a file descriptor from a 'Socket'. The socket will never
-- be closed automatically before @withFdSocket@ completes, but
-- it may still be closed by an explicit call to 'close' or `close'`,
-- either before or during the call.
--
-- The file descriptor must not be used after @withFdSocket@ returns, because
-- the 'Socket' may have been garbage-collected, invalidating the file
-- descriptor.
--
-- @since 3.1.0.0
withFdSocket :: Socket -> (CSocket -> IO r) -> IO r
withFdSocket (Socket ref _ _) f = do
    fd <- readIORef ref
    -- Should we throw an exception if the socket is already invalid?
    -- That will catch some mistakes but certainly not all.

    r <- f fd

    touch ref
    return r

-- | Creating a socket from a file descriptor.
mkSocket :: CSocket -> IO Socket
mkSocket fd = do
    ref <- newIORef fd
    anno <- newIORef $ "sock " ++ show fd
    let s = Socket ref fd anno
    void $ mkWeakIORef ref $ close s
    return s

invalidSocket :: CSocket
#if defined(mingw32_HOST_OS)
invalidSocket = c_INVALID_SOCKET
#else
invalidSocket = -1
#endif

invalidateSocket
    :: Socket
    -> (CSocket -> IO a)
    -> (CSocket -> IO a)
    -> IO a
invalidateSocket (Socket ref _ _) errorAction normalAction = do
    oldfd <- atomicModifyIORef' ref $ \cur -> (invalidSocket, cur)
    if oldfd == invalidSocket then errorAction oldfd else normalAction oldfd

-- | Labeling a socket. The function in the second argument takes the
-- old label and returns the new label. The initial value of the label
-- is "sock \<CInt\>".
--
-- @since 4.0.0.0
labelSocket :: Socket -> (String -> String) -> IO ()
labelSocket (Socket _ _ ref) = modifyIORef' ref

-- | Read the label of a socket.
--
-- @since 4.0.0.0
socketLabel :: Socket -> IO String
socketLabel (Socket _ _ ref) = readIORef ref

-----------------------------------------------------------------------------

-- | Close the socket. This function does not throw exceptions even if
--   the underlying system call returns errors.
--
--   If multiple threads use the same socket and one uses 'unsafeFdSocket' and
--   the other uses 'close', unexpected behavior may happen.
--   For more information, please refer to the documentation of 'unsafeFdSocket'.
close :: Socket -> IO ()
close s = invalidateSocket s (\_ -> return ()) $ \oldfd -> do
    -- closeFdWith avoids the deadlock of the IO manager.
    closeFdWith closeFd (toFd oldfd)
  where
    toFd :: CSocket -> Fd
    toFd = fromIntegral
    -- closeFd ignores the return value of c_close and
    -- does not throw exceptions
    closeFd :: Fd -> IO ()
    closeFd = void . c_close . fromIntegral

-- | Close the socket. This function throws exceptions if
--   the underlying system call returns errors.
close' :: Socket -> IO ()
close' s = invalidateSocket s (\_ -> return ()) $ \oldfd -> do
    -- closeFdWith avoids the deadlock of the IO manager.
    closeFdWith closeFd (toFd oldfd)
  where
    toFd :: CSocket -> Fd
    toFd = fromIntegral
    closeFd :: Fd -> IO ()
    closeFd fd = do
        ret <- c_close $ fromIntegral fd
        label <- socketLabel s
        when (ret == -1) $ throwErrno $ "Network.Socket.close' <" ++ label ++ ">"

-- | Closing a socket which no thread is waiting on, with @close(2)@
--   itself.  Like 'close', it does not throw exceptions.
--
--   'close' goes through the IO manager so that a thread waiting on the
--   socket is told.  On a threaded POSIX RTS that takes a lock on every
--   capability, and does nothing at all when there is no such thread.
--   This skips it, and is for a caller which knows there is none.  Where
--   one might be, the warning on 'unsafeFdSocket' applies in full.
--
--   There is nothing to skip on Windows, where the IO manager is not in
--   the way of a close, and this is 'close'.
--
--   @since 3.2.11.0
unsafeClose :: Socket -> IO ()
unsafeClose s = invalidateSocket s (\_ -> return ()) $ \oldfd ->
    void $ c_close oldfd

#if defined(mingw32_HOST_OS)
foreign import ccall unsafe "closesocket"
  c_close :: CSocket -> IO CInt
#else
foreign import ccall unsafe "close"
  c_close :: CSocket -> IO CInt
#endif

-----------------------------------------------------------------------------

-- | Protocol number.
type ProtocolNumber = CInt

-- | This is the default protocol for a given service.
--
-- >>> defaultProtocol
-- 0
defaultProtocol :: ProtocolNumber
defaultProtocol = 0
