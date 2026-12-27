{-# LANGUAGE PatternSynonyms #-}

module Network.Socket.Cbits where

#include "HsNet.h"

import Network.Socket.Imports
#if defined(mingw32_HOST_OS)
import GHC.IO.Exception (IOErrorType (..))
#endif

-- | This is the value of SOMAXCONN, typically 128.
-- 128 is good enough for normal network servers but
-- is too small for high performance servers.
maxListenQueue :: Int
maxListenQueue = #const SOMAXCONN

#if defined(mingw32_HOST_OS)
wsaNotInitialized :: CInt
wsaNotInitialized = #const WSANOTINITIALISED
wsaEWOULDBLOCK :: CInt
wsaEWOULDBLOCK = #const WSAEWOULDBLOCK
-- | Whether a datagram socket reports an ICMP unreachable which came
--   back from an earlier send.  Winsock turns it on by default.
sioUDPConnReset :: Word32
sioUDPConnReset = #const SIO_UDP_CONNRESET
-- | What closesocket gives a call already blocked on the socket.
wsaEINTR :: CInt
wsaEINTR = #const WSAEINTR
-- | What a socket operation gives once the socket has been closed.
wsaENOTSOCK :: CInt
wsaENOTSOCK = #const WSAENOTSOCK
-- | What accept() gives for a connection the peer gave up on.  Winsock
--   names WSAECONNRESET where accept(2) names ECONNABORTED.
wsaECONNABORTED :: CInt
wsaECONNABORTED = #const WSAECONNABORTED
wsaECONNRESET :: CInt
wsaECONNRESET = #const WSAECONNRESET
wsaENETDOWN :: CInt
wsaENETDOWN = #const WSAENETDOWN
wsaENETRESET :: CInt
wsaENETRESET = #const WSAENETRESET
wsaENETUNREACH :: CInt
wsaENETUNREACH = #const WSAENETUNREACH
wsaEHOSTDOWN :: CInt
wsaEHOSTDOWN = #const WSAEHOSTDOWN
wsaEHOSTUNREACH :: CInt
wsaEHOSTUNREACH = #const WSAEHOSTUNREACH
wsaENOPROTOOPT :: CInt
wsaENOPROTOOPT = #const WSAENOPROTOOPT
-- | The 'IOErrorType' which 'Foreign.C.Error.errnoToIOError' gives the
--   errno of the same name.  WSAEINTR stays 'OtherError': on Windows it
--   is what closesocket gives a blocked call, not an interrupt.
--   WSAECONNABORTED, what a send to a peer which reset the connection
--   gives (EPIPE or ECONNRESET on POSIX), is 'ResourceVanished'.
winsockErrorType :: CInt -> IOErrorType
winsockErrorType rc = case rc of
    #{const WSAEACCES} -> PermissionDenied
    #{const WSAEADDRINUSE} -> ResourceBusy
    #{const WSAEADDRNOTAVAIL} -> UnsupportedOperation
    #{const WSAEAFNOSUPPORT} -> UnsupportedOperation
    #{const WSAEALREADY} -> AlreadyExists
    #{const WSAEBADF} -> InvalidArgument
    #{const WSAECONNABORTED} -> ResourceVanished
    #{const WSAECONNREFUSED} -> NoSuchThing
    #{const WSAECONNRESET} -> ResourceVanished
    #{const WSAEDESTADDRREQ} -> InvalidArgument
    #{const WSAEDQUOT} -> PermissionDenied
    #{const WSAEHOSTDOWN} -> NoSuchThing
    #{const WSAEHOSTUNREACH} -> NoSuchThing
    #{const WSAEINPROGRESS} -> AlreadyExists
    #{const WSAEINVAL} -> InvalidArgument
    #{const WSAEISCONN} -> AlreadyExists
    #{const WSAELOOP} -> InvalidArgument
    #{const WSAEMFILE} -> ResourceExhausted
    #{const WSAEMSGSIZE} -> ResourceExhausted
    #{const WSAENAMETOOLONG} -> InvalidArgument
    #{const WSAENETDOWN} -> ResourceVanished
    #{const WSAENETRESET} -> ResourceVanished
    #{const WSAENETUNREACH} -> NoSuchThing
    #{const WSAENOBUFS} -> ResourceExhausted
    #{const WSAENOPROTOOPT} -> UnsupportedOperation
    #{const WSAENOTCONN} -> InvalidArgument
    #{const WSAENOTEMPTY} -> UnsatisfiedConstraints
    #{const WSAENOTSOCK} -> InvalidArgument
    #{const WSAEOPNOTSUPP} -> UnsupportedOperation
    #{const WSAEPFNOSUPPORT} -> UnsupportedOperation
    #{const WSAEPROCLIM} -> PermissionDenied
    #{const WSAEPROTONOSUPPORT} -> ProtocolError
    #{const WSAEPROTOTYPE} -> ProtocolError
    #{const WSAEREMOTE} -> IllegalOperation
    #{const WSAESHUTDOWN} -> IllegalOperation
    #{const WSAESOCKTNOSUPPORT} -> UnsupportedOperation
    #{const WSAESTALE} -> ResourceVanished
    #{const WSAETIMEDOUT} -> TimeExpired
    #{const WSAETOOMANYREFS} -> ResourceExhausted
    #{const WSAEUSERS} -> ResourceExhausted
    _ -> OtherError
fileSkipCompletionPortOnSuccess :: Word8
fileSkipCompletionPortOnSuccess = #const FILE_SKIP_COMPLETION_PORT_ON_SUCCESS
handleFlagInherit :: Word32
handleFlagInherit = #const HANDLE_FLAG_INHERIT
#else
fGetFd :: CInt
fGetFd = #const F_GETFD
fGetFl :: CInt
fGetFl = #const F_GETFL
fdCloexec :: CInt
fdCloexec = #const FD_CLOEXEC
oNonBlock :: CInt
oNonBlock = #const O_NONBLOCK
-- | MSG_CMSG_CLOEXEC, or 0 where recvmsg has no such flag (e.g. macOS).
msgCmsgCloexec :: CInt
# if defined(MSG_CMSG_CLOEXEC)
msgCmsgCloexec = #const MSG_CMSG_CLOEXEC
# else
msgCmsgCloexec = 0
# endif
# if defined(HAVE_ADVANCED_SOCKET_FLAGS)
sockNonBlock :: CInt
sockNonBlock = #const SOCK_NONBLOCK
sockCloexec :: CInt
sockCloexec = #const SOCK_CLOEXEC
# endif
#endif


-----------------------------------------------------------------------------
-- Consolidated hsc2hs constants, types, sizes, and struct offsets
-----------------------------------------------------------------------------

#ifndef _WIN32
#include <sys/time.h>
#endif

-- | Message flags (Network.Socket.Flag)
pattern C_MSG_OOB :: CInt
#ifdef MSG_OOB
pattern C_MSG_OOB = #const MSG_OOB
#else
pattern C_MSG_OOB = 0
#endif
pattern C_MSG_DONTROUTE :: CInt
#ifdef MSG_DONTROUTE
pattern C_MSG_DONTROUTE = #const MSG_DONTROUTE
#else
pattern C_MSG_DONTROUTE = 0
#endif
pattern C_MSG_PEEK :: CInt
#ifdef MSG_PEEK
pattern C_MSG_PEEK = #const MSG_PEEK
#else
pattern C_MSG_PEEK = 0
#endif
pattern C_MSG_EOR :: CInt
#ifdef MSG_EOR
pattern C_MSG_EOR = #const MSG_EOR
#else
pattern C_MSG_EOR = 0
#endif
pattern C_MSG_TRUNC :: CInt
#ifdef MSG_TRUNC
pattern C_MSG_TRUNC = #const MSG_TRUNC
#else
pattern C_MSG_TRUNC = 0
#endif
pattern C_MSG_CTRUNC :: CInt
#ifdef MSG_CTRUNC
pattern C_MSG_CTRUNC = #const MSG_CTRUNC
#else
pattern C_MSG_CTRUNC = 0
#endif
pattern C_MSG_WAITALL :: CInt
#ifdef MSG_WAITALL
pattern C_MSG_WAITALL = #const MSG_WAITALL
#else
pattern C_MSG_WAITALL = 0
#endif

-- | Socket types (Network.Socket.Types)
pattern C_SOCK_STREAM :: CInt
#ifdef SOCK_STREAM
pattern C_SOCK_STREAM = #const SOCK_STREAM
#else
pattern C_SOCK_STREAM = -1
#endif
pattern C_SOCK_DGRAM :: CInt
#ifdef SOCK_DGRAM
pattern C_SOCK_DGRAM = #const SOCK_DGRAM
#else
pattern C_SOCK_DGRAM = -1
#endif
pattern C_SOCK_RAW :: CInt
#ifdef SOCK_RAW
pattern C_SOCK_RAW = #const SOCK_RAW
#else
pattern C_SOCK_RAW = -1
#endif
pattern C_SOCK_RDM :: CInt
#ifdef SOCK_RDM
pattern C_SOCK_RDM = #const SOCK_RDM
#else
pattern C_SOCK_RDM = -1
#endif
pattern C_SOCK_SEQPACKET :: CInt
#ifdef SOCK_SEQPACKET
pattern C_SOCK_SEQPACKET = #const SOCK_SEQPACKET
#else
pattern C_SOCK_SEQPACKET = -1
#endif

-- | Address families (Network.Socket.Types)
pattern C_AF_UNSPEC :: CInt
pattern C_AF_UNSPEC = #const AF_UNSPEC
pattern C_AF_UNIX :: (Eq a, Num a) => a
#ifdef AF_UNIX
pattern C_AF_UNIX = #const AF_UNIX
#else
pattern C_AF_UNIX = -1
#endif
pattern C_AF_INET :: (Eq a, Num a) => a
#ifdef AF_INET
pattern C_AF_INET = #const AF_INET
#else
pattern C_AF_INET = -1
#endif
pattern C_AF_INET6 :: (Eq a, Num a) => a
#ifdef AF_INET6
pattern C_AF_INET6 = #const AF_INET6
#else
pattern C_AF_INET6 = -1
#endif
pattern C_AF_IMPLINK :: CInt
#ifdef AF_IMPLINK
pattern C_AF_IMPLINK = #const AF_IMPLINK
#else
pattern C_AF_IMPLINK = -1
#endif
pattern C_AF_PUP :: CInt
#ifdef AF_PUP
pattern C_AF_PUP = #const AF_PUP
#else
pattern C_AF_PUP = -1
#endif
pattern C_AF_CHAOS :: CInt
#ifdef AF_CHAOS
pattern C_AF_CHAOS = #const AF_CHAOS
#else
pattern C_AF_CHAOS = -1
#endif
pattern C_AF_NS :: CInt
#ifdef AF_NS
pattern C_AF_NS = #const AF_NS
#else
pattern C_AF_NS = -1
#endif
pattern C_AF_NBS :: CInt
#ifdef AF_NBS
pattern C_AF_NBS = #const AF_NBS
#else
pattern C_AF_NBS = -1
#endif
pattern C_AF_ECMA :: CInt
#ifdef AF_ECMA
pattern C_AF_ECMA = #const AF_ECMA
#else
pattern C_AF_ECMA = -1
#endif
pattern C_AF_DATAKIT :: CInt
#ifdef AF_DATAKIT
pattern C_AF_DATAKIT = #const AF_DATAKIT
#else
pattern C_AF_DATAKIT = -1
#endif
pattern C_AF_CCITT :: CInt
#ifdef AF_CCITT
pattern C_AF_CCITT = #const AF_CCITT
#else
pattern C_AF_CCITT = -1
#endif
pattern C_AF_SNA :: CInt
#ifdef AF_SNA
pattern C_AF_SNA = #const AF_SNA
#else
pattern C_AF_SNA = -1
#endif
pattern C_AF_DECnet :: CInt
#ifdef AF_DECnet
pattern C_AF_DECnet = #const AF_DECnet
#else
pattern C_AF_DECnet = -1
#endif
pattern C_AF_DLI :: CInt
#ifdef AF_DLI
pattern C_AF_DLI = #const AF_DLI
#else
pattern C_AF_DLI = -1
#endif
pattern C_AF_LAT :: CInt
#ifdef AF_LAT
pattern C_AF_LAT = #const AF_LAT
#else
pattern C_AF_LAT = -1
#endif
pattern C_AF_HYLINK :: CInt
#ifdef AF_HYLINK
pattern C_AF_HYLINK = #const AF_HYLINK
#else
pattern C_AF_HYLINK = -1
#endif
pattern C_AF_APPLETALK :: CInt
#ifdef AF_APPLETALK
pattern C_AF_APPLETALK = #const AF_APPLETALK
#else
pattern C_AF_APPLETALK = -1
#endif
pattern C_AF_ROUTE :: CInt
#ifdef AF_ROUTE
pattern C_AF_ROUTE = #const AF_ROUTE
#else
pattern C_AF_ROUTE = -1
#endif
pattern C_AF_NETBIOS :: CInt
#ifdef AF_NETBIOS
pattern C_AF_NETBIOS = #const AF_NETBIOS
#else
pattern C_AF_NETBIOS = -1
#endif
pattern C_AF_NIT :: CInt
#ifdef AF_NIT
pattern C_AF_NIT = #const AF_NIT
#else
pattern C_AF_NIT = -1
#endif
pattern C_AF_802 :: CInt
#ifdef AF_802
pattern C_AF_802 = #const AF_802
#else
pattern C_AF_802 = -1
#endif
pattern C_AF_ISO :: CInt
#ifdef AF_ISO
pattern C_AF_ISO = #const AF_ISO
#else
pattern C_AF_ISO = -1
#endif
pattern C_AF_OSI :: CInt
#ifdef AF_OSI
pattern C_AF_OSI = #const AF_OSI
#else
pattern C_AF_OSI = -1
#endif
pattern C_AF_NETMAN :: CInt
#ifdef AF_NETMAN
pattern C_AF_NETMAN = #const AF_NETMAN
#else
pattern C_AF_NETMAN = -1
#endif
pattern C_AF_X25 :: CInt
#ifdef AF_X25
pattern C_AF_X25 = #const AF_X25
#else
pattern C_AF_X25 = -1
#endif
pattern C_AF_AX25 :: CInt
#ifdef AF_AX25
pattern C_AF_AX25 = #const AF_AX25
#else
pattern C_AF_AX25 = -1
#endif
pattern C_AF_OSINET :: CInt
#ifdef AF_OSINET
pattern C_AF_OSINET = #const AF_OSINET
#else
pattern C_AF_OSINET = -1
#endif
pattern C_AF_GOSSIP :: CInt
#ifdef AF_GOSSIP
pattern C_AF_GOSSIP = #const AF_GOSSIP
#else
pattern C_AF_GOSSIP = -1
#endif
pattern C_AF_IPX :: CInt
#ifdef AF_IPX
pattern C_AF_IPX = #const AF_IPX
#else
pattern C_AF_IPX = -1
#endif
pattern C_Pseudo_AF_XTP :: CInt
#ifdef Pseudo_AF_XTP
pattern C_Pseudo_AF_XTP = #const Pseudo_AF_XTP
#else
pattern C_Pseudo_AF_XTP = -1
#endif
pattern C_AF_CTF :: CInt
#ifdef AF_CTF
pattern C_AF_CTF = #const AF_CTF
#else
pattern C_AF_CTF = -1
#endif
pattern C_AF_WAN :: CInt
#ifdef AF_WAN
pattern C_AF_WAN = #const AF_WAN
#else
pattern C_AF_WAN = -1
#endif
pattern C_AF_SDL :: CInt
#ifdef AF_SDL
pattern C_AF_SDL = #const AF_SDL
#else
pattern C_AF_SDL = -1
#endif
pattern C_AF_NETWARE :: CInt
#ifdef AF_NETWARE
pattern C_AF_NETWARE = #const AF_NETWARE
#else
pattern C_AF_NETWARE = -1
#endif
pattern C_AF_NDD :: CInt
#ifdef AF_NDD
pattern C_AF_NDD = #const AF_NDD
#else
pattern C_AF_NDD = -1
#endif
pattern C_AF_INTF :: CInt
#ifdef AF_INTF
pattern C_AF_INTF = #const AF_INTF
#else
pattern C_AF_INTF = -1
#endif
pattern C_AF_COIP :: CInt
#ifdef AF_COIP
pattern C_AF_COIP = #const AF_COIP
#else
pattern C_AF_COIP = -1
#endif
pattern C_AF_CNT :: CInt
#ifdef AF_CNT
pattern C_AF_CNT = #const AF_CNT
#else
pattern C_AF_CNT = -1
#endif
pattern C_Pseudo_AF_RTIP :: CInt
#ifdef Pseudo_AF_RTIP
pattern C_Pseudo_AF_RTIP = #const Pseudo_AF_RTIP
#else
pattern C_Pseudo_AF_RTIP = -1
#endif
pattern C_Pseudo_AF_PIP :: CInt
#ifdef Pseudo_AF_PIP
pattern C_Pseudo_AF_PIP = #const Pseudo_AF_PIP
#else
pattern C_Pseudo_AF_PIP = -1
#endif
pattern C_AF_SIP :: CInt
#ifdef AF_SIP
pattern C_AF_SIP = #const AF_SIP
#else
pattern C_AF_SIP = -1
#endif
pattern C_AF_ISDN :: CInt
#ifdef AF_ISDN
pattern C_AF_ISDN = #const AF_ISDN
#else
pattern C_AF_ISDN = -1
#endif
pattern C_Pseudo_AF_KEY :: CInt
#ifdef Pseudo_AF_KEY
pattern C_Pseudo_AF_KEY = #const Pseudo_AF_KEY
#else
pattern C_Pseudo_AF_KEY = -1
#endif
pattern C_AF_NATM :: CInt
#ifdef AF_NATM
pattern C_AF_NATM = #const AF_NATM
#else
pattern C_AF_NATM = -1
#endif
pattern C_AF_ARP :: CInt
#ifdef AF_ARP
pattern C_AF_ARP = #const AF_ARP
#else
pattern C_AF_ARP = -1
#endif
pattern C_Pseudo_AF_HDRCMPLT :: CInt
#ifdef Pseudo_AF_HDRCMPLT
pattern C_Pseudo_AF_HDRCMPLT = #const Pseudo_AF_HDRCMPLT
#else
pattern C_Pseudo_AF_HDRCMPLT = -1
#endif
pattern C_AF_ENCAP :: CInt
#ifdef AF_ENCAP
pattern C_AF_ENCAP = #const AF_ENCAP
#else
pattern C_AF_ENCAP = -1
#endif
pattern C_AF_LINK :: CInt
#ifdef AF_LINK
pattern C_AF_LINK = #const AF_LINK
#else
pattern C_AF_LINK = -1
#endif
pattern C_AF_RAW :: CInt
#ifdef AF_RAW
pattern C_AF_RAW = #const AF_RAW
#else
pattern C_AF_RAW = -1
#endif
pattern C_AF_RIF :: CInt
#ifdef AF_RIF
pattern C_AF_RIF = #const AF_RIF
#else
pattern C_AF_RIF = -1
#endif
pattern C_AF_NETROM :: CInt
#ifdef AF_NETROM
pattern C_AF_NETROM = #const AF_NETROM
#else
pattern C_AF_NETROM = -1
#endif
pattern C_AF_BRIDGE :: CInt
#ifdef AF_BRIDGE
pattern C_AF_BRIDGE = #const AF_BRIDGE
#else
pattern C_AF_BRIDGE = -1
#endif
pattern C_AF_ATMPVC :: CInt
#ifdef AF_ATMPVC
pattern C_AF_ATMPVC = #const AF_ATMPVC
#else
pattern C_AF_ATMPVC = -1
#endif
pattern C_AF_ROSE :: CInt
#ifdef AF_ROSE
pattern C_AF_ROSE = #const AF_ROSE
#else
pattern C_AF_ROSE = -1
#endif
pattern C_AF_NETBEUI :: CInt
#ifdef AF_NETBEUI
pattern C_AF_NETBEUI = #const AF_NETBEUI
#else
pattern C_AF_NETBEUI = -1
#endif
pattern C_AF_SECURITY :: CInt
#ifdef AF_SECURITY
pattern C_AF_SECURITY = #const AF_SECURITY
#else
pattern C_AF_SECURITY = -1
#endif
pattern C_AF_PACKET :: CInt
#ifdef AF_PACKET
pattern C_AF_PACKET = #const AF_PACKET
#else
pattern C_AF_PACKET = -1
#endif
pattern C_AF_ASH :: CInt
#ifdef AF_ASH
pattern C_AF_ASH = #const AF_ASH
#else
pattern C_AF_ASH = -1
#endif
pattern C_AF_ECONET :: CInt
#ifdef AF_ECONET
pattern C_AF_ECONET = #const AF_ECONET
#else
pattern C_AF_ECONET = -1
#endif
pattern C_AF_ATMSVC :: CInt
#ifdef AF_ATMSVC
pattern C_AF_ATMSVC = #const AF_ATMSVC
#else
pattern C_AF_ATMSVC = -1
#endif
pattern C_AF_IRDA :: CInt
#ifdef AF_IRDA
pattern C_AF_IRDA = #const AF_IRDA
#else
pattern C_AF_IRDA = -1
#endif
pattern C_AF_PPPOX :: CInt
#ifdef AF_PPPOX
pattern C_AF_PPPOX = #const AF_PPPOX
#else
pattern C_AF_PPPOX = -1
#endif
pattern C_AF_WANPIPE :: CInt
#ifdef AF_WANPIPE
pattern C_AF_WANPIPE = #const AF_WANPIPE
#else
pattern C_AF_WANPIPE = -1
#endif
pattern C_AF_BLUETOOTH :: CInt
#ifdef AF_BLUETOOTH
pattern C_AF_BLUETOOTH = #const AF_BLUETOOTH
#else
pattern C_AF_BLUETOOTH = -1
#endif
pattern C_AF_CAN :: CInt
#ifdef AF_CAN
pattern C_AF_CAN = #const AF_CAN
#else
pattern C_AF_CAN = -1
#endif

-- | SockAddr types, sizes, and offsets (Network.Socket.Types)
#if defined(mingw32_HOST_OS)
type CSaFamily = (#type unsigned short)
c_INVALID_SOCKET :: CUIntPtr
c_INVALID_SOCKET = #const INVALID_SOCKET
#elif defined(darwin_HOST_OS)
type CSaFamily = (#type u_char)
#else
type CSaFamily = (#type sa_family_t)
#endif

#if defined(linux_HOST_OS) || defined(android_HOST_OS)
size_sa_family_t :: Int
size_sa_family_t = #const sizeof(sa_family_t)
#endif
size_sockaddr_un, size_sockaddr_in, size_sockaddr_in6 :: Int
size_sockaddr_un  = #const sizeof(struct sockaddr_un)
size_sockaddr_in  = #const sizeof(struct sockaddr_in)
size_sockaddr_in6 = #const sizeof(struct sockaddr_in6)

unixPathMax :: Int
unixPathMax = #const sizeof(((struct sockaddr_un *)NULL)->sun_path)

off_sockaddr_sa_family :: Int
off_sockaddr_sa_family = #offset struct sockaddr, sa_family

#if defined(HAVE_STRUCT_SOCKADDR_SA_LEN)
off_sockaddr_un_len, off_sockaddr_in_len, off_sockaddr_in6_len :: Int
off_sockaddr_un_len  = #offset struct sockaddr_un, sun_len
off_sockaddr_in_len  = #offset struct sockaddr_in, sin_len
off_sockaddr_in6_len = #offset struct sockaddr_in6, sin6_len
#endif

off_sockaddr_un_family, off_sockaddr_un_path :: Int
off_sockaddr_un_family = #offset struct sockaddr_un, sun_family
off_sockaddr_un_path   = #offset struct sockaddr_un, sun_path

off_sockaddr_in_family, off_sockaddr_in_port, off_sockaddr_in_addr :: Int
off_sockaddr_in_family = #offset struct sockaddr_in, sin_family
off_sockaddr_in_port   = #offset struct sockaddr_in, sin_port
off_sockaddr_in_addr   = #offset struct sockaddr_in, sin_addr

off_sockaddr_in6_family, off_sockaddr_in6_port, off_sockaddr_in6_flowinfo, off_sockaddr_in6_addr, off_sockaddr_in6_scope_id :: Int
off_sockaddr_in6_family   = #offset struct sockaddr_in6, sin6_family
off_sockaddr_in6_port     = #offset struct sockaddr_in6, sin6_port
off_sockaddr_in6_flowinfo = #offset struct sockaddr_in6, sin6_flowinfo
off_sockaddr_in6_addr     = #offset struct sockaddr_in6, sin6_addr
off_sockaddr_in6_scope_id = #offset struct sockaddr_in6, sin6_scope_id

off_in6_addr_s6_addr, size_in6_addr, align_in6_addr :: Int
off_in6_addr_s6_addr = #offset struct in6_addr, s6_addr
size_in6_addr        = #const sizeof(struct in6_addr)
align_in6_addr       = #alignment struct in6_addr

size_ip_mreq, align_ip_mreq, off_ip_mreq_multiaddr, off_ip_mreq_interface :: Int
size_ip_mreq          = #size struct ip_mreq
align_ip_mreq         = #alignment struct ip_mreq
off_ip_mreq_multiaddr = #offset struct ip_mreq, imr_multiaddr
off_ip_mreq_interface = #offset struct ip_mreq, imr_interface

-- | AddrInfo / NameInfo (Network.Socket.Info)
c_AI_ADDRCONFIG, c_AI_ALL, c_AI_CANONNAME, c_AI_NUMERICHOST, c_AI_NUMERICSERV, c_AI_PASSIVE, c_AI_V4MAPPED :: CInt
#ifdef AI_ADDRCONFIG
c_AI_ADDRCONFIG = #const AI_ADDRCONFIG
#else
c_AI_ADDRCONFIG = 0
#endif
#ifdef AI_ALL
c_AI_ALL = #const AI_ALL
#else
c_AI_ALL = 0
#endif
c_AI_CANONNAME = #const AI_CANONNAME
c_AI_NUMERICHOST = #const AI_NUMERICHOST
#ifdef AI_NUMERICSERV
c_AI_NUMERICSERV = #const AI_NUMERICSERV
#else
c_AI_NUMERICSERV = 0
#endif
c_AI_PASSIVE = #const AI_PASSIVE
#ifdef AI_V4MAPPED
c_AI_V4MAPPED = #const AI_V4MAPPED
#else
c_AI_V4MAPPED = 0
#endif

c_NI_DGRAM, c_NI_NAMEREQD, c_NI_NOFQDN, c_NI_NUMERICHOST, c_NI_NUMERICSERV :: CInt
c_NI_DGRAM       = #const NI_DGRAM
c_NI_NAMEREQD    = #const NI_NAMEREQD
c_NI_NOFQDN      = #const NI_NOFQDN
c_NI_NUMERICHOST = #const NI_NUMERICHOST
c_NI_NUMERICSERV = #const NI_NUMERICSERV

c_NI_MAXHOST, c_NI_MAXSERV :: Int
c_NI_MAXHOST = #const NI_MAXHOST
c_NI_MAXSERV = #const NI_MAXSERV

-- | getaddrinfo(3) and getnameinfo(3) codes.  Codes an OS lacks (only
--   Windows lacks any) get values that no OS returns, each its own, so
--   that they match nothing real.
#ifndef EAI_ADDRFAMILY
# define EAI_ADDRFAMILY (-2147483647)
#endif
#ifndef EAI_NODATA
# define EAI_NODATA (-2147483646)
#endif
#ifndef EAI_OVERFLOW
# define EAI_OVERFLOW (-2147483645)
#endif
#ifndef EAI_SYSTEM
# define EAI_SYSTEM (-2147483644)
#endif
pattern C_EAI_ADDRFAMILY, C_EAI_AGAIN, C_EAI_BADFLAGS, C_EAI_FAIL, C_EAI_FAMILY,
        C_EAI_MEMORY, C_EAI_NODATA, C_EAI_NONAME, C_EAI_OVERFLOW, C_EAI_SERVICE,
        C_EAI_SOCKTYPE, C_EAI_SYSTEM :: CInt
pattern C_EAI_ADDRFAMILY = #const EAI_ADDRFAMILY
pattern C_EAI_AGAIN      = #const EAI_AGAIN
pattern C_EAI_BADFLAGS   = #const EAI_BADFLAGS
pattern C_EAI_FAIL       = #const EAI_FAIL
pattern C_EAI_FAMILY     = #const EAI_FAMILY
pattern C_EAI_MEMORY     = #const EAI_MEMORY
pattern C_EAI_NODATA     = #const EAI_NODATA
pattern C_EAI_NONAME     = #const EAI_NONAME
pattern C_EAI_OVERFLOW   = #const EAI_OVERFLOW
pattern C_EAI_SERVICE    = #const EAI_SERVICE
pattern C_EAI_SOCKTYPE   = #const EAI_SOCKTYPE
pattern C_EAI_SYSTEM     = #const EAI_SYSTEM

size_addrinfo, off_addrinfo_flags, off_addrinfo_family, off_addrinfo_socktype, off_addrinfo_protocol, off_addrinfo_addrlen, off_addrinfo_addr, off_addrinfo_canonname, off_addrinfo_next :: Int
size_addrinfo          = #const sizeof(struct addrinfo)
off_addrinfo_flags     = #offset struct addrinfo, ai_flags
off_addrinfo_family    = #offset struct addrinfo, ai_family
off_addrinfo_socktype  = #offset struct addrinfo, ai_socktype
off_addrinfo_protocol  = #offset struct addrinfo, ai_protocol
off_addrinfo_addrlen   = #offset struct addrinfo, ai_addrlen
off_addrinfo_addr      = #offset struct addrinfo, ai_addr
off_addrinfo_canonname = #offset struct addrinfo, ai_canonname
off_addrinfo_next      = #offset struct addrinfo, ai_next

-- | Socket options (Network.Socket.Options)
pattern C_OPT_AcceptConn_LVL, C_OPT_AcceptConn_OPT :: CInt
#if defined(SOL_SOCKET) && defined(SO_ACCEPTCONN) && !defined(__APPLE__)
pattern C_OPT_AcceptConn_LVL = #const SOL_SOCKET
pattern C_OPT_AcceptConn_OPT = #const SO_ACCEPTCONN
#else
pattern C_OPT_AcceptConn_LVL = -1
pattern C_OPT_AcceptConn_OPT = -1
#endif
pattern C_OPT_Debug_LVL, C_OPT_Debug_OPT :: CInt
#if defined(SOL_SOCKET) && defined(SO_DEBUG)
pattern C_OPT_Debug_LVL = #const SOL_SOCKET
pattern C_OPT_Debug_OPT = #const SO_DEBUG
#else
pattern C_OPT_Debug_LVL = -1
pattern C_OPT_Debug_OPT = -1
#endif
pattern C_OPT_ReuseAddr_LVL, C_OPT_ReuseAddr_OPT :: CInt
#if defined(SOL_SOCKET) && defined(SO_REUSEADDR)
pattern C_OPT_ReuseAddr_LVL = #const SOL_SOCKET
pattern C_OPT_ReuseAddr_OPT = #const SO_REUSEADDR
#else
pattern C_OPT_ReuseAddr_LVL = -1
pattern C_OPT_ReuseAddr_OPT = -1
#endif
pattern C_OPT_SoDomain_LVL, C_OPT_SoDomain_OPT :: CInt
#if defined(SOL_SOCKET) && defined(SO_DOMAIN)
pattern C_OPT_SoDomain_LVL = #const SOL_SOCKET
pattern C_OPT_SoDomain_OPT = #const SO_DOMAIN
#else
pattern C_OPT_SoDomain_LVL = -1
pattern C_OPT_SoDomain_OPT = -1
#endif
pattern C_OPT_Type_LVL, C_OPT_Type_OPT :: CInt
#if defined(SOL_SOCKET) && defined(SO_TYPE)
pattern C_OPT_Type_LVL = #const SOL_SOCKET
pattern C_OPT_Type_OPT = #const SO_TYPE
#else
pattern C_OPT_Type_LVL = -1
pattern C_OPT_Type_OPT = -1
#endif
pattern C_OPT_SoProtocol_LVL, C_OPT_SoProtocol_OPT :: CInt
#if defined(SOL_SOCKET) && defined(SO_PROTOCOL)
pattern C_OPT_SoProtocol_LVL = #const SOL_SOCKET
pattern C_OPT_SoProtocol_OPT = #const SO_PROTOCOL
#else
pattern C_OPT_SoProtocol_LVL = -1
pattern C_OPT_SoProtocol_OPT = -1
#endif
pattern C_OPT_SoError_LVL, C_OPT_SoError_OPT :: CInt
#if defined(SOL_SOCKET) && defined(SO_ERROR)
pattern C_OPT_SoError_LVL = #const SOL_SOCKET
pattern C_OPT_SoError_OPT = #const SO_ERROR
#else
pattern C_OPT_SoError_LVL = -1
pattern C_OPT_SoError_OPT = -1
#endif
pattern C_OPT_DontRoute_LVL, C_OPT_DontRoute_OPT :: CInt
#if defined(SOL_SOCKET) && defined(SO_DONTROUTE)
pattern C_OPT_DontRoute_LVL = #const SOL_SOCKET
pattern C_OPT_DontRoute_OPT = #const SO_DONTROUTE
#else
pattern C_OPT_DontRoute_LVL = -1
pattern C_OPT_DontRoute_OPT = -1
#endif
pattern C_OPT_Broadcast_LVL, C_OPT_Broadcast_OPT :: CInt
#if defined(SOL_SOCKET) && defined(SO_BROADCAST)
pattern C_OPT_Broadcast_LVL = #const SOL_SOCKET
pattern C_OPT_Broadcast_OPT = #const SO_BROADCAST
#else
pattern C_OPT_Broadcast_LVL = -1
pattern C_OPT_Broadcast_OPT = -1
#endif
pattern C_OPT_SendBuffer_LVL, C_OPT_SendBuffer_OPT :: CInt
#if defined(SOL_SOCKET) && defined(SO_SNDBUF)
pattern C_OPT_SendBuffer_LVL = #const SOL_SOCKET
pattern C_OPT_SendBuffer_OPT = #const SO_SNDBUF
#else
pattern C_OPT_SendBuffer_LVL = -1
pattern C_OPT_SendBuffer_OPT = -1
#endif
pattern C_OPT_RecvBuffer_LVL, C_OPT_RecvBuffer_OPT :: CInt
#if defined(SOL_SOCKET) && defined(SO_RCVBUF)
pattern C_OPT_RecvBuffer_LVL = #const SOL_SOCKET
pattern C_OPT_RecvBuffer_OPT = #const SO_RCVBUF
#else
pattern C_OPT_RecvBuffer_LVL = -1
pattern C_OPT_RecvBuffer_OPT = -1
#endif
pattern C_OPT_KeepAlive_LVL, C_OPT_KeepAlive_OPT :: CInt
#if defined(SOL_SOCKET) && defined(SO_KEEPALIVE)
pattern C_OPT_KeepAlive_LVL = #const SOL_SOCKET
pattern C_OPT_KeepAlive_OPT = #const SO_KEEPALIVE
#else
pattern C_OPT_KeepAlive_LVL = -1
pattern C_OPT_KeepAlive_OPT = -1
#endif
pattern C_OPT_KeepInit_LVL, C_OPT_KeepInit_OPT :: CInt
#if defined(SOL_SOCKET) && defined(TCP_KEEPINIT)
pattern C_OPT_KeepInit_LVL = #const IPPROTO_TCP
pattern C_OPT_KeepInit_OPT = #const TCP_KEEPINIT
#elif defined(SOL_SOCKET) && defined(TCP_CONNECTIONTIMEOUT)
pattern C_OPT_KeepInit_LVL = #const IPPROTO_TCP
pattern C_OPT_KeepInit_OPT = #const TCP_CONNECTIONTIMEOUT
#else
pattern C_OPT_KeepInit_LVL = -1
pattern C_OPT_KeepInit_OPT = -1
#endif
pattern C_OPT_OOBInline_LVL, C_OPT_OOBInline_OPT :: CInt
#if defined(SOL_SOCKET) && defined(SO_OOBINLINE)
pattern C_OPT_OOBInline_LVL = #const SOL_SOCKET
pattern C_OPT_OOBInline_OPT = #const SO_OOBINLINE
#else
pattern C_OPT_OOBInline_LVL = -1
pattern C_OPT_OOBInline_OPT = -1
#endif
pattern C_OPT_Linger_LVL, C_OPT_Linger_OPT :: CInt
#if defined(SOL_SOCKET) && defined(SO_LINGER)
pattern C_OPT_Linger_LVL = #const SOL_SOCKET
pattern C_OPT_Linger_OPT = #const SO_LINGER
#else
pattern C_OPT_Linger_LVL = -1
pattern C_OPT_Linger_OPT = -1
#endif
pattern C_OPT_ReusePort_LVL, C_OPT_ReusePort_OPT :: CInt
#if defined(SOL_SOCKET) && defined(SO_REUSEPORT)
pattern C_OPT_ReusePort_LVL = #const SOL_SOCKET
pattern C_OPT_ReusePort_OPT = #const SO_REUSEPORT
#else
pattern C_OPT_ReusePort_LVL = -1
pattern C_OPT_ReusePort_OPT = -1
#endif
pattern C_OPT_RecvLowWater_LVL, C_OPT_RecvLowWater_OPT :: CInt
#if defined(SOL_SOCKET) && defined(SO_RCVLOWAT)
pattern C_OPT_RecvLowWater_LVL = #const SOL_SOCKET
pattern C_OPT_RecvLowWater_OPT = #const SO_RCVLOWAT
#else
pattern C_OPT_RecvLowWater_LVL = -1
pattern C_OPT_RecvLowWater_OPT = -1
#endif
pattern C_OPT_SendLowWater_LVL, C_OPT_SendLowWater_OPT :: CInt
#if defined(SOL_SOCKET) && defined(SO_SNDLOWAT)
pattern C_OPT_SendLowWater_LVL = #const SOL_SOCKET
pattern C_OPT_SendLowWater_OPT = #const SO_SNDLOWAT
#else
pattern C_OPT_SendLowWater_LVL = -1
pattern C_OPT_SendLowWater_OPT = -1
#endif
pattern C_OPT_RecvTimeOut_LVL, C_OPT_RecvTimeOut_OPT :: CInt
#if defined(SOL_SOCKET) && defined(SO_RCVTIMEO)
pattern C_OPT_RecvTimeOut_LVL = #const SOL_SOCKET
pattern C_OPT_RecvTimeOut_OPT = #const SO_RCVTIMEO
#else
pattern C_OPT_RecvTimeOut_LVL = -1
pattern C_OPT_RecvTimeOut_OPT = -1
#endif
pattern C_OPT_SendTimeOut_LVL, C_OPT_SendTimeOut_OPT :: CInt
#if defined(SOL_SOCKET) && defined(SO_SNDTIMEO)
pattern C_OPT_SendTimeOut_LVL = #const SOL_SOCKET
pattern C_OPT_SendTimeOut_OPT = #const SO_SNDTIMEO
#else
pattern C_OPT_SendTimeOut_LVL = -1
pattern C_OPT_SendTimeOut_OPT = -1
#endif
pattern C_OPT_UseLoopBack_LVL, C_OPT_UseLoopBack_OPT :: CInt
#if defined(SOL_SOCKET) && defined(SO_USELOOPBACK)
pattern C_OPT_UseLoopBack_LVL = #const SOL_SOCKET
pattern C_OPT_UseLoopBack_OPT = #const SO_USELOOPBACK
#else
pattern C_OPT_UseLoopBack_LVL = -1
pattern C_OPT_UseLoopBack_OPT = -1
#endif
pattern C_OPT_MaxSegment_LVL, C_OPT_MaxSegment_OPT :: CInt
#if defined(TCP_MAXSEG)
pattern C_OPT_MaxSegment_LVL = #const IPPROTO_TCP
pattern C_OPT_MaxSegment_OPT = #const TCP_MAXSEG
#else
pattern C_OPT_MaxSegment_LVL = -1
pattern C_OPT_MaxSegment_OPT = -1
#endif
pattern C_OPT_NoDelay_LVL, C_OPT_NoDelay_OPT :: CInt
#if defined(TCP_NODELAY)
pattern C_OPT_NoDelay_LVL = #const IPPROTO_TCP
pattern C_OPT_NoDelay_OPT = #const TCP_NODELAY
#else
pattern C_OPT_NoDelay_LVL = -1
pattern C_OPT_NoDelay_OPT = -1
#endif
pattern C_OPT_UserTimeout_LVL, C_OPT_UserTimeout_OPT :: CInt
#if defined(TCP_USER_TIMEOUT)
pattern C_OPT_UserTimeout_LVL = #const IPPROTO_TCP
pattern C_OPT_UserTimeout_OPT = #const TCP_USER_TIMEOUT
#elif defined(TCP_MAXRTMS)
pattern C_OPT_UserTimeout_LVL = #const IPPROTO_TCP
pattern C_OPT_UserTimeout_OPT = #const TCP_MAXRTMS
#elif defined(TCP_RXT_CONNDROPTIME)
pattern C_OPT_UserTimeout_LVL = #const IPPROTO_TCP
pattern C_OPT_UserTimeout_OPT = #const TCP_RXT_CONNDROPTIME
#elif defined(TCP_MAXUNACKTIME)
pattern C_OPT_UserTimeout_LVL = #const IPPROTO_TCP
pattern C_OPT_UserTimeout_OPT = #const TCP_MAXUNACKTIME
#else
pattern C_OPT_UserTimeout_LVL = -1
pattern C_OPT_UserTimeout_OPT = -1
#endif
pattern C_OPT_Cork_LVL, C_OPT_Cork_OPT :: CInt
#if defined(TCP_CORK)
pattern C_OPT_Cork_LVL = #const IPPROTO_TCP
pattern C_OPT_Cork_OPT = #const TCP_CORK
#else
pattern C_OPT_Cork_LVL = -1
pattern C_OPT_Cork_OPT = -1
#endif
pattern C_OPT_TimeToLive_LVL, C_OPT_TimeToLive_OPT :: CInt
#if defined(IP_TTL)
pattern C_OPT_TimeToLive_LVL = #const IPPROTO_IP
pattern C_OPT_TimeToLive_OPT = #const IP_TTL
#else
pattern C_OPT_TimeToLive_LVL = -1
pattern C_OPT_TimeToLive_OPT = -1
#endif
pattern C_OPT_RecvIPv4TTL_LVL, C_OPT_RecvIPv4TTL_OPT :: CInt
#if defined(IP_RECVTTL)
pattern C_OPT_RecvIPv4TTL_LVL = #const IPPROTO_IP
pattern C_OPT_RecvIPv4TTL_OPT = #const IP_RECVTTL
#else
pattern C_OPT_RecvIPv4TTL_LVL = -1
pattern C_OPT_RecvIPv4TTL_OPT = -1
#endif
pattern C_OPT_RecvIPv4TOS_LVL, C_OPT_RecvIPv4TOS_OPT :: CInt
#if defined(IP_RECVTOS)
pattern C_OPT_RecvIPv4TOS_LVL = #const IPPROTO_IP
pattern C_OPT_RecvIPv4TOS_OPT = #const IP_RECVTOS
#else
pattern C_OPT_RecvIPv4TOS_LVL = -1
pattern C_OPT_RecvIPv4TOS_OPT = -1
#endif
pattern C_OPT_RecvIPv4PktInfo_LVL, C_OPT_RecvIPv4PktInfo_OPT :: CInt
#if defined(IP_RECVPKTINFO)
pattern C_OPT_RecvIPv4PktInfo_LVL = #const IPPROTO_IP
pattern C_OPT_RecvIPv4PktInfo_OPT = #const IP_RECVPKTINFO
#elif defined(IP_PKTINFO)
pattern C_OPT_RecvIPv4PktInfo_LVL = #const IPPROTO_IP
pattern C_OPT_RecvIPv4PktInfo_OPT = #const IP_PKTINFO
#else
pattern C_OPT_RecvIPv4PktInfo_LVL = -1
pattern C_OPT_RecvIPv4PktInfo_OPT = -1
#endif
pattern C_OPT_DontFragment_LVL, C_OPT_DontFragment_OPT :: CInt
#if defined(IP_DONTFRAG)
pattern C_OPT_DontFragment_LVL = #const IPPROTO_IP
pattern C_OPT_DontFragment_OPT = #const IP_DONTFRAG
#elif defined(IP_MTU_DISCOVER)
pattern C_OPT_DontFragment_LVL = #const IPPROTO_IP
pattern C_OPT_DontFragment_OPT = #const IP_MTU_DISCOVER
#else
pattern C_OPT_DontFragment_LVL = -1
pattern C_OPT_DontFragment_OPT = -1
#endif
pattern C_OPT_IPv6Only_LVL, C_OPT_IPv6Only_OPT :: CInt
#if defined(IPV6_V6ONLY)
pattern C_OPT_IPv6Only_LVL = #const IPPROTO_IPV6
pattern C_OPT_IPv6Only_OPT = #const IPV6_V6ONLY
#else
pattern C_OPT_IPv6Only_LVL = -1
pattern C_OPT_IPv6Only_OPT = -1
#endif
pattern C_OPT_RecvIPv6HopLimit_LVL, C_OPT_RecvIPv6HopLimit_OPT :: CInt
#if defined(IPV6_RECVHOPLIMIT)
pattern C_OPT_RecvIPv6HopLimit_LVL = #const IPPROTO_IPV6
pattern C_OPT_RecvIPv6HopLimit_OPT = #const IPV6_RECVHOPLIMIT
#else
pattern C_OPT_RecvIPv6HopLimit_LVL = -1
pattern C_OPT_RecvIPv6HopLimit_OPT = -1
#endif
pattern C_OPT_RecvIPv6TClass_LVL, C_OPT_RecvIPv6TClass_OPT :: CInt
#if defined(IPV6_RECVTCLASS)
pattern C_OPT_RecvIPv6TClass_LVL = #const IPPROTO_IPV6
pattern C_OPT_RecvIPv6TClass_OPT = #const IPV6_RECVTCLASS
#else
pattern C_OPT_RecvIPv6TClass_LVL = -1
pattern C_OPT_RecvIPv6TClass_OPT = -1
#endif
pattern C_OPT_RecvIPv6PktInfo_LVL, C_OPT_RecvIPv6PktInfo_OPT :: CInt
#if defined(IPV6_RECVPKTINFO)
pattern C_OPT_RecvIPv6PktInfo_LVL = #const IPPROTO_IPV6
pattern C_OPT_RecvIPv6PktInfo_OPT = #const IPV6_RECVPKTINFO
#elif defined(IPV6_PKTINFO)
pattern C_OPT_RecvIPv6PktInfo_LVL = #const IPPROTO_IPV6
pattern C_OPT_RecvIPv6PktInfo_OPT = #const IPV6_PKTINFO
#else
pattern C_OPT_RecvIPv6PktInfo_LVL = -1
pattern C_OPT_RecvIPv6PktInfo_OPT = -1
#endif
pattern C_OPT_MulticastIF_LVL, C_OPT_MulticastIF_OPT :: CInt
#if defined(IP_MULTICAST_IF)
pattern C_OPT_MulticastIF_LVL = #const IPPROTO_IP
pattern C_OPT_MulticastIF_OPT = #const IP_MULTICAST_IF
#else
pattern C_OPT_MulticastIF_LVL = -1
pattern C_OPT_MulticastIF_OPT = -1
#endif
pattern C_OPT_MulticastTTL_LVL, C_OPT_MulticastTTL_OPT :: CInt
#if defined(IP_MULTICAST_TTL)
pattern C_OPT_MulticastTTL_LVL = #const IPPROTO_IP
pattern C_OPT_MulticastTTL_OPT = #const IP_MULTICAST_TTL
#else
pattern C_OPT_MulticastTTL_LVL = -1
pattern C_OPT_MulticastTTL_OPT = -1
#endif
pattern C_OPT_MulticastLoop_LVL, C_OPT_MulticastLoop_OPT :: CInt
#if defined(IP_MULTICAST_LOOP)
pattern C_OPT_MulticastLoop_LVL = #const IPPROTO_IP
pattern C_OPT_MulticastLoop_OPT = #const IP_MULTICAST_LOOP
#else
pattern C_OPT_MulticastLoop_LVL = -1
pattern C_OPT_MulticastLoop_OPT = -1
#endif
pattern C_OPT_AddMembership_LVL, C_OPT_AddMembership_OPT :: CInt
#if defined(IP_ADD_MEMBERSHIP)
pattern C_OPT_AddMembership_LVL = #const IPPROTO_IP
pattern C_OPT_AddMembership_OPT = #const IP_ADD_MEMBERSHIP
#else
pattern C_OPT_AddMembership_LVL = -1
pattern C_OPT_AddMembership_OPT = -1
#endif
pattern C_OPT_DropMembership_LVL, C_OPT_DropMembership_OPT :: CInt
#if defined(IP_DROP_MEMBERSHIP)
pattern C_OPT_DropMembership_LVL = #const IPPROTO_IP
pattern C_OPT_DropMembership_OPT = #const IP_DROP_MEMBERSHIP
#else
pattern C_OPT_DropMembership_LVL = -1
pattern C_OPT_DropMembership_OPT = -1
#endif

userTimeoutInSeconds :: Bool
#if !defined(TCP_USER_TIMEOUT) && !defined(TCP_MAXRTMS) && (defined(TCP_RXT_CONNDROPTIME) || defined(TCP_MAXUNACKTIME))
userTimeoutInSeconds = True
#else
userTimeoutInSeconds = False
#endif

#if defined(mingw32_HOST_OS)
type CLingerField = CUShort
#else
type CLingerField = CInt
#endif

size_linger, align_linger, off_linger_onoff, off_linger_linger :: Int
size_linger       = #size struct linger
align_linger      = #alignment struct linger
off_linger_onoff  = #offset struct linger, l_onoff
off_linger_linger = #offset struct linger, l_linger

#if !defined(mingw32_HOST_OS)
iovMax :: Int
iovMax = #const IOV_MAX

type CTimeValSec = #type time_t
type CTimeValUSec = #type suseconds_t

size_timeval, align_timeval, off_timeval_sec, off_timeval_usec :: Int
size_timeval     = #size struct timeval
align_timeval    = #const offsetof(struct {char x__; struct timeval (y__); }, y__)
off_timeval_sec  = #offset struct timeval, tv_sec
off_timeval_usec = #offset struct timeval, tv_usec

-- | POSIX IOVec / MsgHdr / CmsgHdr / Cmsg / Unix
size_iovec, off_iovec_base, off_iovec_len :: Int
size_iovec     = #const sizeof(struct iovec)
off_iovec_base = #offset struct iovec, iov_base
off_iovec_len  = #offset struct iovec, iov_len

type CSockLen = #type socklen_t
#ifdef __linux__
type CCmsgHdrLen = CSize
type CMsgIovLen  = CSize
type CMsgCtrlLen = CSize
#else
type CCmsgHdrLen = #type socklen_t
type CMsgIovLen  = CInt
type CMsgCtrlLen = #type socklen_t
#endif

size_msghdr, off_msghdr_name, off_msghdr_namelen, off_msghdr_iov, off_msghdr_iovlen, off_msghdr_control, off_msghdr_controllen, off_msghdr_flags :: Int
size_msghdr           = #const sizeof(struct msghdr)
off_msghdr_name       = #offset struct msghdr, msg_name
off_msghdr_namelen    = #offset struct msghdr, msg_namelen
off_msghdr_iov        = #offset struct msghdr, msg_iov
off_msghdr_iovlen     = #offset struct msghdr, msg_iovlen
off_msghdr_control    = #offset struct msghdr, msg_control
off_msghdr_controllen = #offset struct msghdr, msg_controllen
off_msghdr_flags      = #offset struct msghdr, msg_flags

size_cmsghdr, off_cmsghdr_len, off_cmsghdr_level, off_cmsghdr_type :: Int
size_cmsghdr      = #size struct cmsghdr
off_cmsghdr_len   = #offset struct cmsghdr, cmsg_len
off_cmsghdr_level = #offset struct cmsghdr, cmsg_level
off_cmsghdr_type  = #offset struct cmsghdr, cmsg_type

pattern C_CMSG_IPV4_TTL_LVL, C_CMSG_IPV4_TTL_TYP :: CInt
pattern C_CMSG_IPV4_TTL_LVL = #const IPPROTO_IP
#if defined(darwin_HOST_OS) || defined(freebsd_HOST_OS) || defined(openbsd_HOST_OS)
pattern C_CMSG_IPV4_TTL_TYP = #const IP_RECVTTL
#else
pattern C_CMSG_IPV4_TTL_TYP = #const IP_TTL
#endif

pattern C_CMSG_IPV6_HOPLIMIT_LVL, C_CMSG_IPV6_HOPLIMIT_TYP :: CInt
pattern C_CMSG_IPV6_HOPLIMIT_LVL = #const IPPROTO_IPV6
pattern C_CMSG_IPV6_HOPLIMIT_TYP = #const IPV6_HOPLIMIT

pattern C_CMSG_IPV4_TOS_LVL, C_CMSG_IPV4_TOS_TYP :: CInt
pattern C_CMSG_IPV4_TOS_LVL = #const IPPROTO_IP
#if defined(darwin_HOST_OS) || defined(freebsd_HOST_OS)
pattern C_CMSG_IPV4_TOS_TYP = #const IP_RECVTOS
#else
pattern C_CMSG_IPV4_TOS_TYP = #const IP_TOS
#endif

pattern C_CMSG_IPV6_TCLASS_LVL, C_CMSG_IPV6_TCLASS_TYP :: CInt
pattern C_CMSG_IPV6_TCLASS_LVL = #const IPPROTO_IPV6
pattern C_CMSG_IPV6_TCLASS_TYP = #const IPV6_TCLASS

pattern C_CMSG_IPV4_PKTINFO_LVL, C_CMSG_IPV4_PKTINFO_TYP :: CInt
#if defined(IP_PKTINFO)
pattern C_CMSG_IPV4_PKTINFO_LVL = #const IPPROTO_IP
pattern C_CMSG_IPV4_PKTINFO_TYP = #const IP_PKTINFO
haveIPv4PktInfo, haveIPv4PktInfoSpecDst :: Bool
haveIPv4PktInfo = True
haveIPv4PktInfoSpecDst = True
size_in_pktinfo, align_in_pktinfo, off_in_pktinfo_ifindex, off_in_pktinfo_spec_dst, off_in_pktinfo_addr :: Int
size_in_pktinfo         = #size struct in_pktinfo
align_in_pktinfo        = #alignment struct in_pktinfo
off_in_pktinfo_ifindex  = #offset struct in_pktinfo, ipi_ifindex
off_in_pktinfo_spec_dst = #offset struct in_pktinfo, ipi_spec_dst
off_in_pktinfo_addr     = #offset struct in_pktinfo, ipi_addr
#else
pattern C_CMSG_IPV4_PKTINFO_LVL = -1
pattern C_CMSG_IPV4_PKTINFO_TYP = -1
haveIPv4PktInfo, haveIPv4PktInfoSpecDst :: Bool
haveIPv4PktInfo = False
haveIPv4PktInfoSpecDst = False
size_in_pktinfo, align_in_pktinfo, off_in_pktinfo_ifindex, off_in_pktinfo_spec_dst, off_in_pktinfo_addr :: Int
size_in_pktinfo         = 0
align_in_pktinfo        = 1
off_in_pktinfo_ifindex  = 0
off_in_pktinfo_spec_dst = 0
off_in_pktinfo_addr     = 0
#endif

pattern C_CMSG_IPV6_PKTINFO_LVL, C_CMSG_IPV6_PKTINFO_TYP :: CInt
#if defined(IPV6_PKTINFO)
pattern C_CMSG_IPV6_PKTINFO_LVL = #const IPPROTO_IPV6
pattern C_CMSG_IPV6_PKTINFO_TYP = #const IPV6_PKTINFO
haveIPv6PktInfo :: Bool
haveIPv6PktInfo = True
size_in6_pktinfo, align_in6_pktinfo, off_in6_pktinfo_ifindex, off_in6_pktinfo_addr :: Int
size_in6_pktinfo        = #size struct in6_pktinfo
align_in6_pktinfo       = #alignment struct in6_pktinfo
off_in6_pktinfo_ifindex = #offset struct in6_pktinfo, ipi6_ifindex
off_in6_pktinfo_addr    = #offset struct in6_pktinfo, ipi6_addr
#else
pattern C_CMSG_IPV6_PKTINFO_LVL = -1
pattern C_CMSG_IPV6_PKTINFO_TYP = -1
haveIPv6PktInfo :: Bool
haveIPv6PktInfo = False
size_in6_pktinfo, align_in6_pktinfo, off_in6_pktinfo_ifindex, off_in6_pktinfo_addr :: Int
size_in6_pktinfo        = 0
align_in6_pktinfo       = 1
off_in6_pktinfo_ifindex = 0
off_in6_pktinfo_addr    = 0
#endif

pattern C_CMSG_FDS_LVL, C_CMSG_FDS_TYP :: CInt
pattern C_CMSG_FDS_LVL = #const SOL_SOCKET
pattern C_CMSG_FDS_TYP = #const SCM_RIGHTS

#ifdef HAVE_STRUCT_UCRED_SO_PEERCRED
c_SOL_SOCKET, c_SO_PEERCRED :: CInt
c_SOL_SOCKET  = #const SOL_SOCKET
c_SO_PEERCRED = #const SO_PEERCRED
size_ucred, off_ucred_pid, off_ucred_uid, off_ucred_gid :: Int
size_ucred    = #const sizeof(struct ucred)
off_ucred_pid = #offset struct ucred, pid
off_ucred_uid = #offset struct ucred, uid
off_ucred_gid = #offset struct ucred, gid
#endif
#else
-- | Win32 Buffer / WSABuf / MsgHdr / CmsgHdr / Cmsg
wsaEMSGSIZE, wsaESHUTDOWN, wsaEDISCON, wsaEINPROGRESS :: CInt
wsaEMSGSIZE    = #const WSAEMSGSIZE
wsaESHUTDOWN   = #const WSAESHUTDOWN
wsaEDISCON     = #const WSAEDISCON
wsaEINPROGRESS = #const WSAEINPROGRESS

errHANDLE_EOF, errBROKEN_PIPE, errNO_MORE_ITEMS, errOPERATION_ABORTED, errIO_INCOMPLETE :: CInt
errHANDLE_EOF        = #const ERROR_HANDLE_EOF
errBROKEN_PIPE       = #const ERROR_BROKEN_PIPE
errNO_MORE_ITEMS     = #const ERROR_NO_MORE_ITEMS
errOPERATION_ABORTED = #const ERROR_OPERATION_ABORTED
errIO_INCOMPLETE     = #const ERROR_IO_INCOMPLETE

size_wsabuf, align_wsabuf, off_wsabuf_buf, off_wsabuf_len :: Int
size_wsabuf    = #size WSABUF
align_wsabuf   = #alignment WSABUF
off_wsabuf_buf = #offset WSABUF, buf
off_wsabuf_len = #offset WSABUF, len

size_wsamsg, align_wsamsg, off_wsamsg_name, off_wsamsg_namelen, off_wsamsg_lpBuffers, off_wsamsg_dwBufferCount, off_wsamsg_control_buf, off_wsamsg_control_len, off_wsamsg_dwFlags :: Int
size_wsamsg              = #size WSAMSG
align_wsamsg             = #alignment WSAMSG
off_wsamsg_name          = #offset WSAMSG, name
off_wsamsg_namelen       = #offset WSAMSG, namelen
off_wsamsg_lpBuffers     = #offset WSAMSG, lpBuffers
off_wsamsg_dwBufferCount = #offset WSAMSG, dwBufferCount
off_wsamsg_control_buf   = #offset WSAMSG, Control.buf
off_wsamsg_control_len   = #offset WSAMSG, Control.len
off_wsamsg_dwFlags       = #offset WSAMSG, dwFlags

size_wsacmsghdr, align_wsacmsghdr, off_wsacmsghdr_len, off_wsacmsghdr_level, off_wsacmsghdr_type :: Int
size_wsacmsghdr      = #size WSACMSGHDR
align_wsacmsghdr     = #alignment WSACMSGHDR
off_wsacmsghdr_len   = #offset WSACMSGHDR, cmsg_len
off_wsacmsghdr_level = #offset WSACMSGHDR, cmsg_level
off_wsacmsghdr_type  = #offset WSACMSGHDR, cmsg_type

pattern C_CMSG_IPV4_TTL_LVL, C_CMSG_IPV4_TTL_TYP :: CInt
pattern C_CMSG_IPV4_TTL_LVL = #const IPPROTO_IP
pattern C_CMSG_IPV4_TTL_TYP = #const IP_TTL

pattern C_CMSG_IPV6_HOPLIMIT_LVL, C_CMSG_IPV6_HOPLIMIT_TYP :: CInt
pattern C_CMSG_IPV6_HOPLIMIT_LVL = #const IPPROTO_IPV6
pattern C_CMSG_IPV6_HOPLIMIT_TYP = #const IPV6_HOPLIMIT

pattern C_CMSG_IPV4_TOS_LVL, C_CMSG_IPV4_TOS_TYP :: CInt
pattern C_CMSG_IPV4_TOS_LVL = #const IPPROTO_IP
pattern C_CMSG_IPV4_TOS_TYP = #const IP_TOS

pattern C_CMSG_IPV6_TCLASS_LVL, C_CMSG_IPV6_TCLASS_TYP :: CInt
pattern C_CMSG_IPV6_TCLASS_LVL = #const IPPROTO_IPV6
pattern C_CMSG_IPV6_TCLASS_TYP = #const IPV6_TCLASS

pattern C_CMSG_IPV4_PKTINFO_LVL, C_CMSG_IPV4_PKTINFO_TYP :: CInt
pattern C_CMSG_IPV4_PKTINFO_LVL = #const IPPROTO_IP
pattern C_CMSG_IPV4_PKTINFO_TYP = #const IP_PKTINFO

pattern C_CMSG_IPV6_PKTINFO_LVL, C_CMSG_IPV6_PKTINFO_TYP :: CInt
pattern C_CMSG_IPV6_PKTINFO_LVL = #const IPPROTO_IPV6
pattern C_CMSG_IPV6_PKTINFO_TYP = #const IPV6_PKTINFO

-- IN_PKTINFO has no ipi_spec_dst.
haveIPv4PktInfo, haveIPv4PktInfoSpecDst :: Bool
haveIPv4PktInfo = True
haveIPv4PktInfoSpecDst = False
size_in_pktinfo, align_in_pktinfo, off_in_pktinfo_ifindex, off_in_pktinfo_spec_dst, off_in_pktinfo_addr :: Int
size_in_pktinfo         = #size IN_PKTINFO
align_in_pktinfo        = #alignment IN_PKTINFO
off_in_pktinfo_ifindex  = #offset IN_PKTINFO, ipi_ifindex
off_in_pktinfo_spec_dst = 0
off_in_pktinfo_addr     = #offset IN_PKTINFO, ipi_addr

haveIPv6PktInfo :: Bool
haveIPv6PktInfo = True
size_in6_pktinfo, align_in6_pktinfo, off_in6_pktinfo_ifindex, off_in6_pktinfo_addr :: Int
size_in6_pktinfo        = #size IN6_PKTINFO
align_in6_pktinfo       = #alignment IN6_PKTINFO
off_in6_pktinfo_ifindex = #offset IN6_PKTINFO, ipi6_ifindex
off_in6_pktinfo_addr    = #offset IN6_PKTINFO, ipi6_addr

-- Windows cannot pass descriptors.
pattern C_CMSG_FDS_LVL, C_CMSG_FDS_TYP :: CInt
pattern C_CMSG_FDS_LVL = -1
pattern C_CMSG_FDS_TYP = -1
#endif
