{-# LANGUAGE CPP #-}
{-# LANGUAGE MagicHash, UnboxedTuples #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}

#include "HsNetDef.h"

module Network.Socket.Types (
    -- * Socket type
      Socket
    , CSocket
    , withFdSocket
    , unsafeFdSocket
    , touchSocket
    , socketToFd
    , fdSocket
    , mkSocket
    , invalidateSocket
    , labelSocket
    , socketLabel
    , close
    , close'
    , unsafeClose
    , c_close
    -- * Types of socket
    , SocketType(GeneralSocketType, UnsupportedSocketType, NoSocketType
                , Stream, Datagram, Raw, RDM, SeqPacket)
    , isSupportedSocketType
    , packSocketType
    , unpackSocketType

    -- * Family
    , Family(GeneralFamily, UnsupportedFamily
            ,AF_UNSPEC,AF_UNIX,AF_INET,AF_INET6,AF_IMPLINK,AF_PUP,AF_CHAOS
            ,AF_NS,AF_NBS,AF_ECMA,AF_DATAKIT,AF_CCITT,AF_SNA,AF_DECnet
            ,AF_DLI,AF_LAT,AF_HYLINK,AF_APPLETALK,AF_ROUTE,AF_NETBIOS
            ,AF_NIT,AF_802,AF_ISO,AF_OSI,AF_NETMAN,AF_X25,AF_AX25,AF_OSINET
            ,AF_GOSSIP,AF_IPX,Pseudo_AF_XTP,AF_CTF,AF_WAN,AF_SDL,AF_NETWARE
            ,AF_NDD,AF_INTF,AF_COIP,AF_CNT,Pseudo_AF_RTIP,Pseudo_AF_PIP
            ,AF_SIP,AF_ISDN,Pseudo_AF_KEY,AF_NATM,AF_ARP,Pseudo_AF_HDRCMPLT
            ,AF_ENCAP,AF_LINK,AF_RAW,AF_RIF,AF_NETROM,AF_BRIDGE,AF_ATMPVC
            ,AF_ROSE,AF_NETBEUI,AF_SECURITY,AF_PACKET,AF_ASH,AF_ECONET
            ,AF_ATMSVC,AF_IRDA,AF_PPPOX,AF_WANPIPE,AF_BLUETOOTH,AF_CAN)
    , isSupportedFamily
    , packFamily
    , unpackFamily

    -- * Socket address typeclass
    , SocketAddress(..)
    , withSocketAddress
    , withNewSocketAddress

    -- * Socket address type
    , SockAddr(..)
    , isSupportedSockAddr
    , HostAddress
    , hostAddressToTuple
    , hostAddressToTuple'
    , tupleToHostAddress
    , HostAddress6
    , hostAddress6ToTuple
    , tupleToHostAddress6
    , FlowInfo
    , ScopeID
    , peekSockAddr
    , pokeSockAddr
    , withSockAddr

    -- * Null socket address type
    , NullSockAddr(..)

    -- * Unsorted
    , ProtocolNumber
    , defaultProtocol
    , PortNumber
    , defaultPort

    -- * Low-level helpers
    , zeroMemory
    , htonl
    , ntohl
    , In6Addr(..)

    -- * Multicast Group
    , MulticastGroup(..)
    ) where

import Data.IORef (IORef, newIORef, readIORef, atomicModifyIORef', mkWeakIORef, modifyIORef')
import Foreign.C.Error (throwErrno)
import Foreign.Marshal.Alloc
import GHC.Conc (closeFdWith)
import System.Posix.Types (Fd)
import Control.DeepSeq (NFData (..))
import GHC.Exts (touch#)
import GHC.IORef (IORef (..))
import GHC.STRef (STRef (..))
import GHC.IO (IO (..))

import qualified Text.Read as P

import Foreign.Marshal.Array

import Network.Socket.Cbits
import Network.Socket.Imports

----- readshow module import
import Network.Socket.ReadShow


-----------------------------------------------------------------------------

#if defined(mingw32_HOST_OS)
-- | @SOCKET@, a @UINT_PTR@.
type CSocket = CUIntPtr
#else
type CSocket = CInt
#endif

-- | Basic type for a socket.
data Socket = Socket
    (IORef CSocket)
    CSocket {- for Show -}
    (IORef String) {- for IOException annotation -}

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
--   2) Thread B close the 'Socket'.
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
-- Since: 3.1.0.0
withFdSocket :: Socket -> (CSocket -> IO r) -> IO r
withFdSocket (Socket ref _ _) f = do
  fd <- readIORef ref
  -- Should we throw an exception if the socket is already invalid?
  -- That will catch some mistakes but certainly not all.

  r <- f fd

  touch ref
  return r

-- | Socket is closed and a duplicated file descriptor is returned.
--   The duplicated descriptor is no longer subject to the possibility
--   of unexpectedly being closed if the socket is finalized. It is
--   now the caller's responsibility to ultimately close the
--   duplicated file descriptor.
socketToFd :: Socket -> IO CSocket
socketToFd s = do
    fd <- unsafeFdSocket s
    -- FIXME: throw error no if -1
    fd2 <- c_dupSocket fd
    close s
    return fd2

#if defined(mingw32_HOST_OS)
foreign import ccall unsafe "wsaDuplicate"
   c_dupSocket :: CSocket -> IO CSocket
#else
foreign import ccall unsafe "dup"
   c_dupSocket :: CSocket -> IO CSocket
#endif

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

invalidateSocket ::
      Socket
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
--   the other use 'close', unexpected behavior may happen.
--   For more information, please refer to the documentation of 'unsafeFdSocket'.
close :: Socket -> IO ()
close s = invalidateSocket s (\_ -> return ()) $ \oldfd -> do
    -- closeFdWith avoids the deadlock of IO manager.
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
    -- closeFdWith avoids the deadlock of IO manager.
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
--   itself.  Exceptions are not thrown, as in 'close'.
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

-----------------------------------------------------------------------------
-- Socket types

-- There are a few possible ways to do this.  The first is convert the
-- structs used in the C library into an equivalent Haskell type. An
-- other possible implementation is to keep all the internals in the C
-- code and use an Int# and a status flag. The second method is used
-- here since a lot of the C structures are not required to be
-- manipulated.

-- Originally the status was non-mutable so we had to return a new
-- socket each time we changed the status.  This version now uses
-- mutable variables to avoid the need to do this.  The result is a
-- cleaner interface and better security since the application
-- programmer now can't circumvent the status information to perform
-- invalid operations on sockets.

-- | Socket Types.
--
-- Some of the defined patterns may be unsupported on some systems:
-- see 'isSupportedSocketType'.
newtype SocketType = SocketType { packSocketType :: CInt }
        deriving (Eq, Ord)

unpackSocketType :: CInt -> SocketType
unpackSocketType = SocketType
{-# INLINE unpackSocketType #-}

-- | Is the @SOCK_xxxxx@ constant corresponding to the given SocketType known
-- on this system?  'GeneralSocketType' values, not equal to any of the named
-- patterns or 'UnsupportedSocketType', will return 'True' even when not
-- known on this system.
isSupportedSocketType :: SocketType -> Bool
isSupportedSocketType = (/= UnsupportedSocketType)

-- | Pattern for a general socket type.
pattern GeneralSocketType    :: CInt -> SocketType
pattern GeneralSocketType n  =  SocketType n
{-# COMPLETE GeneralSocketType #-}
-- The actual constructor is not exported, which keeps the internal
-- representation private, but for all purposes other than 'coerce' the
-- above pattern is just as good.

-- | Unsupported socket type, equal to any other types not supported on this
-- system.
pattern UnsupportedSocketType :: SocketType
pattern UnsupportedSocketType  = SocketType (-1)

-- | Used in getAddrInfo hints, for example.
pattern NoSocketType        :: SocketType
pattern NoSocketType         = SocketType 0

-- | @SOCK_STREAM@: A reliable, connected byte stream, e.g. TCP.
pattern Stream              :: SocketType
pattern Stream               = SocketType C_SOCK_STREAM

-- | @SOCK_DGRAM@: Datagrams, connectionless and unreliable, e.g. UDP.
pattern Datagram            :: SocketType
pattern Datagram             = SocketType C_SOCK_DGRAM

-- | @SOCK_RAW@: Raw access to a network protocol.
pattern Raw                 :: SocketType
pattern Raw                  = SocketType C_SOCK_RAW

-- | @SOCK_RDM@: Reliably delivered messages, in no particular order.
pattern RDM                 :: SocketType
pattern RDM                  = SocketType C_SOCK_RDM

-- | @SOCK_SEQPACKET@: A reliable, connected stream of records.
pattern SeqPacket           :: SocketType
pattern SeqPacket            = SocketType C_SOCK_SEQPACKET

------------------------------------------------------------------------
-- Protocol Families.


-- | Address families.  The @AF_xxxxx@ constants are widely used as synonyms
-- for the corresponding @PF_xxxxx@ protocol family values, to which they are
-- numerically equal in mainstream socket API implementations.
--
-- Strictly correct usage would be to pass the @PF_xxxxx@ constants as the first
-- argument when creating a 'Socket', while the @AF_xxxxx@ constants should be
-- used as @addrFamily@ values with 'getAddrInfo'.  For now only the @AF_xxxxx@
-- constants are provided.
--
-- Some of the defined patterns may be unsupported on some systems:
-- see 'isSupportedFamily'.
newtype Family = Family
    { -- | Convert 'Family' to 'CInt'.
      packFamily :: CInt
    } deriving (Eq, Ord)


-- | Does one of the AF_ constants correspond to a known address family on this
-- system.  'GeneralFamily' values, not equal to any of the named @AF_xxxxx@
-- patterns or 'UnsupportedFamily', will return 'True' even when not known on
-- this system.
isSupportedFamily :: Family -> Bool
isSupportedFamily f = case f of
    UnsupportedFamily -> False
    GeneralFamily _   -> True

-- | Convert 'CInt' to 'Family'.
unpackFamily :: CInt -> Family
unpackFamily = Family
{-# INLINE unpackFamily #-}

-- | Pattern for a general protocol family (a.k.a. address family).
--
-- @since 3.2.0.0
pattern GeneralFamily      :: CInt -> Family
pattern GeneralFamily n     = Family n
{-# COMPLETE GeneralFamily #-}
-- The actual constructor is not exported, which keeps the internal
-- representation private, but for all purposes other than 'coerce' the
-- above pattern is just as good.

-- | Unsupported address family, equal to any other families that are not
-- supported on the system.
--
-- @since 3.2.0.0
pattern UnsupportedFamily  :: Family
pattern UnsupportedFamily   = Family (-1)

-- | unspecified
pattern AF_UNSPEC          :: Family
pattern AF_UNSPEC           = Family C_AF_UNSPEC

-- | UNIX-domain
pattern AF_UNIX            :: Family
pattern AF_UNIX             = Family C_AF_UNIX

-- | Internet Protocol version 4
pattern AF_INET            :: Family
pattern AF_INET             = Family C_AF_INET

-- | Internet Protocol version 6
pattern AF_INET6           :: Family
pattern AF_INET6            = Family C_AF_INET6

-- | Arpanet imp addresses
pattern AF_IMPLINK         :: Family
pattern AF_IMPLINK          = Family C_AF_IMPLINK

-- | pup protocols: e.g. BSP
pattern AF_PUP             :: Family
pattern AF_PUP              = Family C_AF_PUP

-- | mit CHAOS protocols
pattern AF_CHAOS           :: Family
pattern AF_CHAOS            = Family C_AF_CHAOS

-- | XEROX NS protocols
pattern AF_NS              :: Family
pattern AF_NS               = Family C_AF_NS

-- | nbs protocols
pattern AF_NBS             :: Family
pattern AF_NBS              = Family C_AF_NBS

-- | european computer manufacturers
pattern AF_ECMA            :: Family
pattern AF_ECMA             = Family C_AF_ECMA

-- | datakit protocols
pattern AF_DATAKIT         :: Family
pattern AF_DATAKIT          = Family C_AF_DATAKIT

-- | CCITT protocols, X.25 etc
pattern AF_CCITT           :: Family
pattern AF_CCITT            = Family C_AF_CCITT

-- | IBM SNA
pattern AF_SNA             :: Family
pattern AF_SNA              = Family C_AF_SNA

-- | DECnet
pattern AF_DECnet          :: Family
pattern AF_DECnet           = Family C_AF_DECnet

-- | Direct data link interface
pattern AF_DLI             :: Family
pattern AF_DLI              = Family C_AF_DLI

-- | LAT
pattern AF_LAT             :: Family
pattern AF_LAT              = Family C_AF_LAT

-- | NSC Hyperchannel
pattern AF_HYLINK          :: Family
pattern AF_HYLINK           = Family C_AF_HYLINK

-- | Apple Talk
pattern AF_APPLETALK       :: Family
pattern AF_APPLETALK        = Family C_AF_APPLETALK

-- | Internal Routing Protocol (aka AF_NETLINK)
pattern AF_ROUTE           :: Family
pattern AF_ROUTE            = Family C_AF_ROUTE

-- | NetBios-style addresses
pattern AF_NETBIOS         :: Family
pattern AF_NETBIOS          = Family C_AF_NETBIOS

-- | Network Interface Tap
pattern AF_NIT             :: Family
pattern AF_NIT              = Family C_AF_NIT

-- | IEEE 802.2, also ISO 8802
pattern AF_802             :: Family
pattern AF_802              = Family C_AF_802

-- | ISO protocols
pattern AF_ISO             :: Family
pattern AF_ISO              = Family C_AF_ISO

-- | umbrella of all families used by OSI
pattern AF_OSI             :: Family
pattern AF_OSI              = Family C_AF_OSI

-- | DNA Network Management
pattern AF_NETMAN          :: Family
pattern AF_NETMAN           = Family C_AF_NETMAN

-- | CCITT X.25
pattern AF_X25             :: Family
pattern AF_X25              = Family C_AF_X25

-- | AX25
pattern AF_AX25            :: Family
pattern AF_AX25             = Family C_AF_AX25

-- | AFI
pattern AF_OSINET          :: Family
pattern AF_OSINET           = Family C_AF_OSINET

-- | US Government OSI
pattern AF_GOSSIP          :: Family
pattern AF_GOSSIP           = Family C_AF_GOSSIP

-- | Novell Internet Protocol
pattern AF_IPX             :: Family
pattern AF_IPX              = Family C_AF_IPX

-- | eXpress Transfer Protocol (no AF)
pattern Pseudo_AF_XTP      :: Family
pattern Pseudo_AF_XTP       = Family C_Pseudo_AF_XTP

-- | Common Trace Facility
pattern AF_CTF             :: Family
pattern AF_CTF              = Family C_AF_CTF

-- | Wide Area Network protocols
pattern AF_WAN             :: Family
pattern AF_WAN              = Family C_AF_WAN

-- | SGI Data Link for DLPI
pattern AF_SDL             :: Family
pattern AF_SDL              = Family C_AF_SDL

-- | Netware
pattern AF_NETWARE         :: Family
pattern AF_NETWARE          = Family C_AF_NETWARE

-- | NDD
pattern AF_NDD             :: Family
pattern AF_NDD              = Family C_AF_NDD

-- | Debugging use only
pattern AF_INTF            :: Family
pattern AF_INTF             = Family C_AF_INTF

-- | connection-oriented IP, aka ST II
pattern AF_COIP            :: Family
pattern AF_COIP             = Family C_AF_COIP

-- | Computer Network Technology
pattern AF_CNT             :: Family
pattern AF_CNT              = Family C_AF_CNT

-- | Help Identify RTIP packets
pattern Pseudo_AF_RTIP     :: Family
pattern Pseudo_AF_RTIP      = Family C_Pseudo_AF_RTIP

-- | Help Identify PIP packets
pattern Pseudo_AF_PIP      :: Family
pattern Pseudo_AF_PIP       = Family C_Pseudo_AF_PIP

-- | Simple Internet Protocol
pattern AF_SIP             :: Family
pattern AF_SIP              = Family C_AF_SIP

-- | Integrated Services Digital Network
pattern AF_ISDN            :: Family
pattern AF_ISDN             = Family C_AF_ISDN

-- | Internal key-management function
pattern Pseudo_AF_KEY      :: Family
pattern Pseudo_AF_KEY       = Family C_Pseudo_AF_KEY

-- | native ATM access
pattern AF_NATM            :: Family
pattern AF_NATM             = Family C_AF_NATM

-- | ARP (RFC 826)
pattern AF_ARP             :: Family
pattern AF_ARP              = Family C_AF_ARP

-- | Used by BPF to not rewrite hdrs in iface output
pattern Pseudo_AF_HDRCMPLT :: Family
pattern Pseudo_AF_HDRCMPLT  = Family C_Pseudo_AF_HDRCMPLT

-- | ENCAP
pattern AF_ENCAP           :: Family
pattern AF_ENCAP            = Family C_AF_ENCAP

-- | Link layer interface
pattern AF_LINK            :: Family
pattern AF_LINK             = Family C_AF_LINK

-- | Link layer interface
pattern AF_RAW             :: Family
pattern AF_RAW              = Family C_AF_RAW

-- | raw interface
pattern AF_RIF             :: Family
pattern AF_RIF              = Family C_AF_RIF

-- | Amateur radio NetROM
pattern AF_NETROM          :: Family
pattern AF_NETROM           = Family C_AF_NETROM

-- | multiprotocol bridge
pattern AF_BRIDGE          :: Family
pattern AF_BRIDGE           = Family C_AF_BRIDGE

-- | ATM PVCs
pattern AF_ATMPVC          :: Family
pattern AF_ATMPVC           = Family C_AF_ATMPVC

-- | Amateur Radio X.25 PLP
pattern AF_ROSE            :: Family
pattern AF_ROSE             = Family C_AF_ROSE

-- | Netbeui 802.2LLC
pattern AF_NETBEUI         :: Family
pattern AF_NETBEUI          = Family C_AF_NETBEUI

-- | Security callback pseudo AF
pattern AF_SECURITY        :: Family
pattern AF_SECURITY         = Family C_AF_SECURITY

-- | Packet family
pattern AF_PACKET          :: Family
pattern AF_PACKET           = Family C_AF_PACKET

-- | Ash
pattern AF_ASH             :: Family
pattern AF_ASH              = Family C_AF_ASH

-- | Acorn Econet
pattern AF_ECONET          :: Family
pattern AF_ECONET           = Family C_AF_ECONET

-- | ATM SVCs
pattern AF_ATMSVC          :: Family
pattern AF_ATMSVC           = Family C_AF_ATMSVC

-- | IRDA sockets
pattern AF_IRDA            :: Family
pattern AF_IRDA             = Family C_AF_IRDA

-- | PPPoX sockets
pattern AF_PPPOX           :: Family
pattern AF_PPPOX            = Family C_AF_PPPOX

-- | Wanpipe API sockets
pattern AF_WANPIPE         :: Family
pattern AF_WANPIPE          = Family C_AF_WANPIPE

-- | bluetooth sockets
pattern AF_BLUETOOTH       :: Family
pattern AF_BLUETOOTH        = Family C_AF_BLUETOOTH

-- | Controller Area Network
pattern AF_CAN             :: Family
pattern AF_CAN              = Family C_AF_CAN

------------------------------------------------------------------------
-- Port Numbers

-- | Port number.
--   Use the @Num@ instance (i.e. use a literal) to create a
--   @PortNumber@ value.
--
-- >>> 1 :: PortNumber
-- 1
-- >>> read "1" :: PortNumber
-- 1
-- >>> show (12345 :: PortNumber)
-- "12345"
-- >>> 50000 < (51000 :: PortNumber)
-- True
-- >>> 50000 < (52000 :: PortNumber)
-- True
-- >>> 50000 + (10000 :: PortNumber)
-- 60000
newtype PortNumber = PortNum Word16 deriving (Eq, Ord, Num, Enum, Bounded, Real, Integral)

foreign import ccall unsafe "ntohs" ntohs :: Word16 -> Word16
foreign import ccall unsafe "htons" htons :: Word16 -> Word16
-- | Converts the from host byte order to network byte order.
foreign import ccall unsafe "htonl" htonl :: Word32 -> Word32
-- | Converts the from network byte order to host byte order.
foreign import ccall unsafe "ntohl" ntohl :: Word32 -> Word32
{-# DEPRECATED htonl "Use getAddrInfo instead" #-}
{-# DEPRECATED ntohl "Use getAddrInfo instead" #-}

instance Storable PortNumber where
   sizeOf    ~_ = sizeOf    (0 :: Word16)
   alignment ~_ = alignment (0 :: Word16)
   poke p (PortNum po) = poke (castPtr p) (htons po)
   peek p = PortNum . ntohs <$> peek (castPtr p)

-- | Default port number.
--
-- >>> defaultPort
-- 0
defaultPort :: PortNumber
defaultPort = 0

------------------------------------------------------------------------

-- | The core typeclass to unify socket addresses.
class SocketAddress sa where
    sizeOfSocketAddress :: sa -> Int
    peekSocketAddress :: Ptr sa -> IO sa
    pokeSocketAddress  :: Ptr a -> sa -> IO ()
    -- | Reading an address that the kernel has returned with its length.
    --   The default ignores the length.
    --
    --   @since 4.0.0.0
    peekSocketAddressLen :: Ptr sa -> Int -> IO sa
    peekSocketAddressLen p _ = peekSocketAddress p

-- sizeof(struct sockaddr_storage) which has enough space to contain
-- sockaddr_in, sockaddr_in6 and sockaddr_un.
sockaddrStorageLen :: Int
sockaddrStorageLen = 128

{-# NOINLINE withSocketAddress #-}
withSocketAddress :: SocketAddress sa => sa -> (Ptr sa -> Int -> IO a) -> IO a
withSocketAddress addr f = do
    let sz = sizeOfSocketAddress addr
    if sz == 0 then
        f nullPtr 0
      else
        allocaBytes sz $ \p -> pokeSocketAddress p addr >> f (castPtr p) sz

withNewSocketAddress :: SocketAddress sa => (Ptr sa -> Int -> IO a) -> IO a
withNewSocketAddress f = allocaBytes sockaddrStorageLen $ \ptr -> do
    zeroMemory ptr $ fromIntegral sockaddrStorageLen
    f ptr sockaddrStorageLen

------------------------------------------------------------------------

-- | A null 'SocketAddress' for situations where a socket address
--   parameter is optional.
data NullSockAddr = NullSockAddr

instance SocketAddress NullSockAddr where
    sizeOfSocketAddress _ = 0
    peekSocketAddress _   = return NullSockAddr
    pokeSocketAddress _ _ = return ()

------------------------------------------------------------------------
-- Socket addresses

-- The scheme used for addressing sockets is somewhat quirky. The
-- calls in the BSD socket API that need to know the socket address
-- all operate in terms of struct sockaddr, a `virtual' type of
-- socket address.

-- The Internet family of sockets are addressed as struct sockaddr_in,
-- so when calling functions that operate on struct sockaddr, we have
-- to type cast the Internet socket address into a struct sockaddr.
-- Instances of the structure for different families might *not* be
-- the same size. Same casting is required of other families of
-- sockets such as Xerox NS. Similarly for UNIX-domain sockets.

-- To represent these socket addresses in Haskell-land, we do what BSD
-- didn't do, and use a union/algebraic type for the different
-- families. Currently only UNIX-domain sockets and the Internet
-- families are supported.

-- | Flow information.
type FlowInfo = Word32
-- | Scope identifier.
type ScopeID = Word32

-- | Socket addresses.
--  The existence of a constructor does not necessarily imply that
--  that socket address type is supported on your system: see
-- 'isSupportedSockAddr'.
data SockAddr
  = -- | An IPv4 address.
    SockAddrInet
        PortNumber      -- ^ port (sin_port)
        HostAddress     -- ^ address (sin_addr)
  | -- | An IPv6 address.
    SockAddrInet6
        PortNumber      -- ^ port (sin6_port)
        FlowInfo        -- ^ flow information (sin6_flowinfo)
        HostAddress6    -- ^ address (sin6_addr)
        ScopeID         -- ^ scope, e.g. the interface of a link-local address (sin6_scope_id)
  | -- | A UNIX-domain socket address, i.e. a file system path, which is
    --   passed to the OS as it is: an absolute path starts from the root,
    --   and a relative one from the current directory at the time of
    --   'bind' or 'connect'.
    --
    --   Each 'Char' becomes one byte, so a code point of 256 or more is
    --   cut to its low 8 bits: encode a non-ASCII path (e.g. to UTF-8)
    --   first.  The path must be shorter than @sun_path@, which is 104
    --   bytes on macOS and the BSDs, and 108 on Linux and Windows.
    --
    --   An unbound socket is @SockAddrUnix \"\"@.  On Linux, a path starting
    --   with NUL is an abstract name, which ends at its length, not at NUL.
    SockAddrUnix
        String          -- ^ path (sun_path)
  deriving (Eq, Ord)

instance NFData SockAddr where
  rnf (SockAddrInet _ _) = ()
  rnf (SockAddrInet6 _ _ _ _) = ()
  rnf (SockAddrUnix str) = rnf str

-- |
--
-- >>> SockAddrInet6 80 0 (0,0,0xffff,0x01020304) 0
-- [::ffff:1.2.3.4]:80
instance Show SockAddr where
  showsPrec _ (SockAddrUnix str) = showString str
  showsPrec _ (SockAddrInet port ha)
   = showHostAddress ha
   . showString ":"
   . shows port
  showsPrec _ (SockAddrInet6 port _ ha6 _)
   = showChar '['
   . showHostAddress6 ha6
   . showString "]:"
   . shows port


-- Taken from on the implementation of showIPv4 in Data.IP.Addr
showHostAddress :: HostAddress -> ShowS
showHostAddress ip =
  let (u3, u2, u1, u0) = hostAddressToTuple ip in
  foldr1 (.) . intersperse (showChar '.') $ map showInt [u3, u2, u1, u0]

showHostAddress' :: HostAddress -> ShowS
showHostAddress' ip =
  let (u3, u2, u1, u0) = hostAddressToTuple' ip in
  foldr1 (.) . intersperse (showChar '.') $ map showInt [u3, u2, u1, u0]

-- Taken from showIPv6 in Data.IP.Addr.

-- | Show an IPv6 address in the most appropriate notation, based on recommended
-- representation proposed by <http://tools.ietf.org/html/rfc5952 RFC 5952>.
--
-- /The implementation is completely compatible with the current implementation
-- of the `inet_ntop` function in glibc./
showHostAddress6 :: HostAddress6 -> ShowS
showHostAddress6 ha6@(a1, a2, a3, a4)
    -- IPv4-Mapped IPv6 Address
    | a1 == 0 && a2 == 0 && a3 == 0xffff =
      showString "::ffff:" . showHostAddress' a4
    -- IPv4-Compatible IPv6 Address (exclude IPRange ::/112)
    | a1 == 0 && a2 == 0 && a3 == 0 && a4 >= 0x10000 =
        showString "::" . showHostAddress' a4
    -- length of longest run > 1, replace it with "::"
    | end - begin > 1 =
        showFields prefix . showString "::" . showFields suffix
    | otherwise =
        showFields fields
  where
    fields =
        let (u7, u6, u5, u4, u3, u2, u1, u0) = hostAddress6ToTuple ha6 in
        [u7, u6, u5, u4, u3, u2, u1, u0]
    showFields = foldr (.) id . intersperse (showChar ':') . map showHex
    prefix = take begin fields  -- fields before "::"
    suffix = drop end fields    -- fields after "::"
    begin = end + diff          -- the longest run of zeros
    (diff, end) = minimum $
        scanl (\c i -> if i == 0 then c - 1 else 0) 0 fields `zip` [0..]

-- | Is the socket address type supported on this system?
isSupportedSockAddr :: SockAddr -> Bool
isSupportedSockAddr addr = case addr of
  SockAddrInet{}  -> True
  SockAddrInet6{} -> True
  SockAddrUnix{}  -> True

instance SocketAddress SockAddr where
    sizeOfSocketAddress = sizeOfSockAddr
    peekSocketAddress   = peekSockAddr
    pokeSocketAddress   = pokeSockAddr
    peekSocketAddressLen = peekSockAddrLen


-- | Computes the storage requirements (in bytes) of the given
-- 'SockAddr'.  This function differs from 'Foreign.Storable.sizeOf'
-- in that the value of the argument /is/ used.
sizeOfSockAddr :: SockAddr -> Int
# ifdef linux_HOST_OS
-- http://man7.org/linux/man-pages/man7/unix.7.html says:
-- "an abstract socket address is distinguished (from a
-- pathname socket) by the fact that sun_path[0] is a null byte
-- ('\0').  The socket's address in this namespace is given by the
-- additional bytes in sun_path that are covered by the specified
-- length of the address structure.  (Null bytes in the name have no
-- special significance.)  The name has no connection with filesystem
-- pathnames.  When the address of an abstract socket is returned,
-- the returned addrlen is greater than sizeof(sa_family_t) (i.e.,
-- greater than 2), and the name of the socket is contained in the
-- first (addrlen - sizeof(sa_family_t)) bytes of sun_path."
sizeOfSockAddr (SockAddrUnix path) =
    case path of
        '\0':_ -> size_sa_family_t + length path
        _      -> size_sockaddr_un
# else
sizeOfSockAddr SockAddrUnix{}  = size_sockaddr_un
# endif
sizeOfSockAddr SockAddrInet{}  = size_sockaddr_in
sizeOfSockAddr SockAddrInet6{} = size_sockaddr_in6

-- The combination of "-XString" and inlining results in a bug where
-- "sz" is always 0.
{-# NOINLINE withSockAddr #-}
-- | Use a 'SockAddr' with a function requiring a pointer to a
-- 'SockAddr' and the length of that 'SockAddr'.
withSockAddr :: SockAddr -> (Ptr SockAddr -> Int -> IO a) -> IO a
withSockAddr addr f = do
    let sz = sizeOfSockAddr addr
    allocaBytes sz $ \p -> pokeSockAddr p addr >> f (castPtr p) sz

-- We cannot bind sun_paths longer than than the space in the sockaddr_un
-- structure, and attempting to do so could overflow the allocated storage
-- space.  This constant holds the maximum allowable path length.
--

-- We can't write an instance of 'Storable' for 'SockAddr' because
-- @sockaddr@ is a sum type of variable size but
-- 'Foreign.Storable.sizeOf' is required to be constant.

-- Note that on Darwin, the sockaddr structure must be zeroed before
-- use.

-- | Write the given 'SockAddr' to the given memory location.
pokeSockAddr :: Ptr a -> SockAddr -> IO ()
pokeSockAddr p sa@(SockAddrUnix path) = do
    let pathC = map castCharToCChar path
        len = length pathC
    when (len >= unixPathMax) $ error
      $ "pokeSockAddr: path is too long in SockAddrUnix " <> show path
      <> ", length " <> show len <> ", unixPathMax " <> show unixPathMax
    zeroMemory p $ fromIntegral $ sizeOfSockAddr sa
    pokeSunLen p
    pokeByteOff p off_sockaddr_un_family (C_AF_UNIX :: CSaFamily)
    -- the buffer is already filled with nulls.
    pokeArray (p `plusPtr` off_sockaddr_un_path) pathC
pokeSockAddr p (SockAddrInet port addr) = do
    zeroMemory p (fromIntegral size_sockaddr_in)
    pokeSinLen p
    pokeByteOff p off_sockaddr_in_family (C_AF_INET :: CSaFamily)
    pokeByteOff p off_sockaddr_in_port port
    pokeByteOff p off_sockaddr_in_addr addr
pokeSockAddr p (SockAddrInet6 port flow addr scope) = do
    zeroMemory p (fromIntegral size_sockaddr_in6)
    pokeSin6Len p
    pokeByteOff p off_sockaddr_in6_family (C_AF_INET6 :: CSaFamily)
    pokeByteOff p off_sockaddr_in6_port port
    pokeByteOff p off_sockaddr_in6_flowinfo flow
    pokeByteOff p off_sockaddr_in6_addr (In6Addr addr)
    pokeByteOff p off_sockaddr_in6_scope_id scope

-- | Write the length of a sockaddr_un, sockaddr_in or sockaddr_in6 to
--   its length field, which only BSD and macOS have.
pokeSunLen, pokeSinLen, pokeSin6Len :: Ptr a -> IO ()
#if defined(HAVE_STRUCT_SOCKADDR_SA_LEN)
pokeSunLen p = pokeByteOff p off_sockaddr_un_len (fromIntegral size_sockaddr_un :: Word8)
pokeSinLen p = pokeByteOff p off_sockaddr_in_len (fromIntegral size_sockaddr_in :: Word8)
pokeSin6Len p = pokeByteOff p off_sockaddr_in6_len (fromIntegral size_sockaddr_in6 :: Word8)
#else
pokeSunLen _ = return ()
pokeSinLen _ = return ()
pokeSin6Len _ = return ()
#endif

-- | Read a 'SockAddr' from the given memory location.
peekSockAddr :: Ptr SockAddr -> IO SockAddr
peekSockAddr p = do
  family <- peekByteOff p off_sockaddr_sa_family
  case family :: CSaFamily of
    C_AF_UNIX -> do
        str <- peekCAString (p `plusPtr` off_sockaddr_un_path)
        return (SockAddrUnix str)
    C_AF_INET -> do
        addr <- peekByteOff p off_sockaddr_in_addr
        port <- peekByteOff p off_sockaddr_in_port
        return (SockAddrInet port addr)
    C_AF_INET6 -> do
        port <- peekByteOff p off_sockaddr_in6_port
        flow <- peekByteOff p off_sockaddr_in6_flowinfo
        In6Addr addr <- peekByteOff p off_sockaddr_in6_addr
        scope <- peekByteOff p off_sockaddr_in6_scope_id
        return (SockAddrInet6 port flow addr scope)
    _ -> ioError $ userError $
      "Network.Socket.Types.peekSockAddr: address family '" ++
      show family ++ "' not supported."

-- | Read a 'SockAddr' that the kernel has returned with its length.
-- A Unix address with no room for a path, as Linux returns for an
-- unbound socket, is @SockAddrUnix \"\"@.
peekSockAddrLen :: Ptr SockAddr -> Int -> IO SockAddr
peekSockAddrLen p len
  | len < familyEnd = return (SockAddrUnix "")
  | otherwise = do
      family <- peekByteOff p off_sockaddr_sa_family
      case family :: CSaFamily of
        C_AF_UNIX -> SockAddrUnix <$> peekSunPath
            (p `plusPtr` off_sockaddr_un_path)
            (min unixPathMax (len - off_sockaddr_un_path))
        _ -> peekSockAddr p
  where
    familyEnd = off_sockaddr_sa_family + sizeOf (0 :: CSaFamily)

-- A path ends at NUL or at the length.  A Linux abstract address starts
-- with NUL and ends only at the length.
peekSunPath :: Ptr CChar -> Int -> IO String
peekSunPath ptr n = do
    path <- peekCAStringLen (ptr, max 0 n)
    return $ case path of
        '\0' : _ | abstractUnixAddress -> path
        _ -> takeWhile (/= '\0') path

-- | Whether a Unix address which starts with NUL is an abstract one,
--   which only Linux has.
abstractUnixAddress :: Bool
#ifdef linux_HOST_OS
abstractUnixAddress = True
#else
abstractUnixAddress = False
#endif

------------------------------------------------------------------------

-- | The raw network byte order number is read using host byte order.
-- Therefore on little-endian architectures the byte order is swapped. For
-- example @127.0.0.1@ is represented as @0x0100007f@ on little-endian hosts
-- and as @0x7f000001@ on big-endian hosts.
--
-- For direct manipulation prefer 'hostAddressToTuple' and
-- 'tupleToHostAddress'.
type HostAddress = Word32

-- | Converts 'HostAddress' to representation-independent IPv4 quadruple.
-- For example for @127.0.0.1@ the function will return @(0x7f, 0, 0, 1)@
-- regardless of host endianness.
--
{- -- prop> tow == hostAddressToTuple (tupleToHostAddress tow) -}
hostAddressToTuple :: HostAddress -> (Word8, Word8, Word8, Word8)
hostAddressToTuple ha' =
    let ha = htonl ha'
        byte i = fromIntegral (ha `shiftR` i) :: Word8
    in (byte 24, byte 16, byte 8, byte 0)

hostAddressToTuple' :: HostAddress -> (Word8, Word8, Word8, Word8)
hostAddressToTuple' ha =
    let byte i = fromIntegral (ha `shiftR` i) :: Word8
    in (byte 24, byte 16, byte 8, byte 0)

-- | Converts IPv4 quadruple to 'HostAddress'.
tupleToHostAddress :: (Word8, Word8, Word8, Word8) -> HostAddress
tupleToHostAddress (b3, b2, b1, b0) =
    let x `sl` i = fromIntegral x `shiftL` i :: Word32
    in ntohl $ (b3 `sl` 24) .|. (b2 `sl` 16) .|. (b1 `sl` 8) .|. (b0 `sl` 0)

-- | Independent of endianness. For example @::1@ is stored as @(0, 0, 0, 1)@.
--
-- For direct manipulation prefer 'hostAddress6ToTuple' and
-- 'tupleToHostAddress6'.
type HostAddress6 = (Word32, Word32, Word32, Word32)

-- | Converts 'HostAddress6' to representation-independent IPv6 octuple.
--
{- -- prop> (w1,w2,w3,w4,w5,w6,w7,w8) == hostAddress6ToTuple (tupleToHostAddress6 (w1,w2,w3,w4,w5,w6,w7,w8)) -}
hostAddress6ToTuple :: HostAddress6 -> (Word16, Word16, Word16, Word16,
                                        Word16, Word16, Word16, Word16)
hostAddress6ToTuple (w3, w2, w1, w0) =
    let high, low :: Word32 -> Word16
        high w = fromIntegral (w `shiftR` 16)
        low w = fromIntegral w
    in (high w3, low w3, high w2, low w2, high w1, low w1, high w0, low w0)

-- | Converts IPv6 octuple to 'HostAddress6'.
tupleToHostAddress6 :: (Word16, Word16, Word16, Word16,
                        Word16, Word16, Word16, Word16) -> HostAddress6
tupleToHostAddress6 (w7, w6, w5, w4, w3, w2, w1, w0) =
    let add :: Word16 -> Word16 -> Word32
        high `add` low = (fromIntegral high `shiftL` 16) .|. (fromIntegral low)
    in (w7 `add` w6, w5 `add` w4, w3 `add` w2, w1 `add` w0)

-- The peek32 and poke32 functions work around the fact that the RFCs
-- don't require 32-bit-wide address fields to be present.  We can
-- only portably rely on an 8-bit field, s6_addr.

s6_addr_offset :: Int
s6_addr_offset = off_in6_addr_s6_addr

peek32 :: Ptr a -> Int -> IO Word32
peek32 p i0 = do
    let i' = i0 * 4
        peekByte n = peekByteOff p (s6_addr_offset + i' + n) :: IO Word8
        a `sl` i = fromIntegral a `shiftL` i
    a0 <- peekByte 0
    a1 <- peekByte 1
    a2 <- peekByte 2
    a3 <- peekByte 3
    return ((a0 `sl` 24) .|. (a1 `sl` 16) .|. (a2 `sl` 8) .|. (a3 `sl` 0))

poke32 :: Ptr a -> Int -> Word32 -> IO ()
poke32 p i0 a = do
    let i' = i0 * 4
        pokeByte n = pokeByteOff p (s6_addr_offset + i' + n)
        x `sr` i = fromIntegral (x `shiftR` i) :: Word8
    pokeByte 0 (a `sr` 24)
    pokeByte 1 (a `sr` 16)
    pokeByte 2 (a `sr`  8)
    pokeByte 3 (a `sr`  0)

-- | Private newtype proxy for the Storable instance. To avoid orphan instances.
newtype In6Addr = In6Addr HostAddress6

instance Storable In6Addr where
    sizeOf    ~_ = size_in6_addr
    alignment ~_ = align_in6_addr

    peek p = do
        a <- peek32 p 0
        b <- peek32 p 1
        c <- peek32 p 2
        d <- peek32 p 3
        return $ In6Addr (a, b, c, d)

    poke p (In6Addr (a, b, c, d)) = do
        poke32 p 0 a
        poke32 p 1 b
        poke32 p 2 c
        poke32 p 3 d

------------------------------------------------------------------------
-- Read and Show instance for pattern-based integral newtypes

socktypeBijection :: Bijection SocketType String
socktypeBijection =
    [ (UnsupportedSocketType, "UnsupportedSocketType")
    , (Stream, "Stream")
    , (Datagram, "Datagram")
    , (Raw, "Raw")
    , (RDM, "RDM")
    , (SeqPacket, "SeqPacket")
    , (NoSocketType, "NoSocketType")
    ]

instance Show SocketType where
    showsPrec = bijectiveShow socktypeBijection def
      where
        gst = "GeneralSocketType"
        def = defShow gst packSocketType _showInt

instance Read SocketType where
    readPrec = bijectiveRead socktypeBijection def
      where
        gst = "GeneralSocketType"
        def = defRead gst unpackSocketType _readInt

familyBijection :: Bijection Family String
familyBijection =
    [ (UnsupportedFamily, "UnsupportedFamily")
    , (AF_UNSPEC, "AF_UNSPEC")
    , (AF_UNIX, "AF_UNIX")
    , (AF_INET, "AF_INET")
    , (AF_INET6, "AF_INET6")
    , (AF_IMPLINK, "AF_IMPLINK")
    , (AF_PUP, "AF_PUP")
    , (AF_CHAOS, "AF_CHAOS")
    , (AF_NS, "AF_NS")
    , (AF_NBS, "AF_NBS")
    , (AF_ECMA, "AF_ECMA")
    , (AF_DATAKIT, "AF_DATAKIT")
    , (AF_CCITT, "AF_CCITT")
    , (AF_SNA, "AF_SNA")
    , (AF_DECnet, "AF_DECnet")
    , (AF_DLI, "AF_DLI")
    , (AF_LAT, "AF_LAT")
    , (AF_HYLINK, "AF_HYLINK")
    , (AF_APPLETALK, "AF_APPLETALK")
    , (AF_ROUTE, "AF_ROUTE")
    , (AF_NETBIOS, "AF_NETBIOS")
    , (AF_NIT, "AF_NIT")
    , (AF_802, "AF_802")
    , (AF_ISO, "AF_ISO")
    , (AF_OSI, "AF_OSI")
    , (AF_NETMAN, "AF_NETMAN")
    , (AF_X25, "AF_X25")
    , (AF_AX25, "AF_AX25")
    , (AF_OSINET, "AF_OSINET")
    , (AF_GOSSIP, "AF_GOSSIP")
    , (AF_IPX, "AF_IPX")
    , (Pseudo_AF_XTP, "Pseudo_AF_XTP")
    , (AF_CTF, "AF_CTF")
    , (AF_WAN, "AF_WAN")
    , (AF_SDL, "AF_SDL")
    , (AF_NETWARE, "AF_NETWARE")
    , (AF_NDD, "AF_NDD")
    , (AF_INTF, "AF_INTF")
    , (AF_COIP, "AF_COIP")
    , (AF_CNT, "AF_CNT")
    , (Pseudo_AF_RTIP, "Pseudo_AF_RTIP")
    , (Pseudo_AF_PIP, "Pseudo_AF_PIP")
    , (AF_SIP, "AF_SIP")
    , (AF_ISDN, "AF_ISDN")
    , (Pseudo_AF_KEY, "Pseudo_AF_KEY")
    , (AF_NATM, "AF_NATM")
    , (AF_ARP, "AF_ARP")
    , (Pseudo_AF_HDRCMPLT, "Pseudo_AF_HDRCMPLT")
    , (AF_ENCAP, "AF_ENCAP")
    , (AF_LINK, "AF_LINK")
    , (AF_RAW, "AF_RAW")
    , (AF_RIF, "AF_RIF")
    , (AF_NETROM, "AF_NETROM")
    , (AF_BRIDGE, "AF_BRIDGE")
    , (AF_ATMPVC, "AF_ATMPVC")
    , (AF_ROSE, "AF_ROSE")
    , (AF_NETBEUI, "AF_NETBEUI")
    , (AF_SECURITY, "AF_SECURITY")
    , (AF_PACKET, "AF_PACKET")
    , (AF_ASH, "AF_ASH")
    , (AF_ECONET, "AF_ECONET")
    , (AF_ATMSVC, "AF_ATMSVC")
    , (AF_IRDA, "AF_IRDA")
    , (AF_PPPOX, "AF_PPPOX")
    , (AF_WANPIPE, "AF_WANPIPE")
    , (AF_BLUETOOTH, "AF_BLUETOOTH")
    , (AF_CAN, "AF_CAN")
    ]

instance Show Family where
    showsPrec = bijectiveShow familyBijection def
      where
        gf = "GeneralFamily"
        def = defShow gf packFamily _showInt

instance Read Family where
    readPrec = bijectiveRead familyBijection def
      where
        gf = "GeneralFamily"
        def = defRead gf unpackFamily _readInt

-- Print "n" instead of "PortNum n".
instance Show PortNumber where
  showsPrec p (PortNum pn) = showsPrec p pn

-- Read "n" instead of "PortNum n".
instance Read PortNumber where
  readPrec = safeInt

------------------------------------------------------------------------
-- Helper functions

foreign import ccall unsafe "string.h" memset :: Ptr a -> CInt -> CSize -> IO ()

-- | Zero a structure.
zeroMemory :: Ptr a -> CSize -> IO ()
zeroMemory dest nbytes = memset dest 0 (fromIntegral nbytes)


------------------------------------------------------------------------
-- Multicast Group

-- | An IPv4 multicast group to join or leave, with 'AddMembership' or
--   'DropMembership' (@struct ip_mreq@).
--
--   @since 3.2.10.0
data MulticastGroup = MulticastGroup
    { -- | The address of the group.
      groupAddress :: HostAddress
      -- | The address of the local interface to use; 'Nothing' lets the
      --   OS choose one.
    , localAddress :: Maybe HostAddress
    } deriving (Show, Eq)

instance Storable MulticastGroup where
    sizeOf ~_ = size_ip_mreq
    alignment ~_ = align_ip_mreq
    peek p = do
        g <- peekByteOff p off_ip_mreq_multiaddr
        l <- peekByteOff p off_ip_mreq_interface
        pure . MulticastGroup g $ case l of
            0 -> Nothing
            loc -> Just loc
    poke p (MulticastGroup g l) = do
        pokeByteOff p off_ip_mreq_multiaddr g
        pokeByteOff p off_ip_mreq_interface (case l of
            Nothing -> 0
            Just loc -> loc)
