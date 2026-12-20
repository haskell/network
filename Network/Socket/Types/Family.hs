{-# LANGUAGE PatternSynonyms #-}

-- | Socket types and address families.
module Network.Socket.Types.Family where

import qualified Text.Read as P

import Network.Socket.Cbits
import Network.Socket.Imports

import Network.Socket.ReadShow

-----------------------------------------------------------------------------

-----------------------------------------------------------------------------
-- Socket types

-- There are a few possible ways to do this.  The first is to convert the
-- structs used in the C library into an equivalent Haskell type. Another
-- possible implementation is to keep all the internals in the C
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
newtype SocketType = SocketType {packSocketType :: CInt}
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
pattern GeneralSocketType :: CInt -> SocketType
pattern GeneralSocketType n = SocketType n

{-# COMPLETE GeneralSocketType #-}

-- The actual constructor is not exported, which keeps the internal
-- representation private, but for all purposes other than 'coerce' the
-- above pattern is just as good.

-- | Unsupported socket type, equal to any other type not supported on this
-- system.
pattern UnsupportedSocketType :: SocketType
pattern UnsupportedSocketType = SocketType (-1)

-- | Used in getAddrInfo hints, for example.
pattern NoSocketType :: SocketType
pattern NoSocketType = SocketType 0

-- | @SOCK_STREAM@: A reliable, connected byte stream, e.g. TCP.
pattern Stream :: SocketType
pattern Stream = SocketType C_SOCK_STREAM

-- | @SOCK_DGRAM@: Datagrams, connectionless and unreliable, e.g. UDP.
pattern Datagram :: SocketType
pattern Datagram = SocketType C_SOCK_DGRAM

-- | @SOCK_RAW@: Raw access to a network protocol.
pattern Raw :: SocketType
pattern Raw = SocketType C_SOCK_RAW

-- | @SOCK_RDM@: Reliably delivered messages, in no particular order.
pattern RDM :: SocketType
pattern RDM = SocketType C_SOCK_RDM

-- | @SOCK_SEQPACKET@: A reliable, connected stream of records.
pattern SeqPacket :: SocketType
pattern SeqPacket = SocketType C_SOCK_SEQPACKET

------------------------------------------------------------------------
-- Protocol Families.

-- | Address families.  The @AF_xxxxx@ constants are widely used as synonyms
-- for the corresponding @PF_xxxxx@ protocol family values, to which they are
-- numerically equal in mainstream socket API implementations.
--
-- Strictly correct usage would be to pass the @PF_xxxxx@ constants as the first
-- argument when creating a 'Network.Socket.Socket', while the @AF_xxxxx@ constants should be
-- used as @addrFamily@ values with 'getAddrInfo'.  For now only the @AF_xxxxx@
-- constants are provided.
--
-- Some of the defined patterns may be unsupported on some systems:
-- see 'isSupportedFamily'.
newtype Family = Family
    { packFamily :: CInt
    -- ^ Convert 'Family' to 'CInt'.
    }
    deriving (Eq, Ord)

-- | Whether one of the AF_ constants corresponds to a known address family on this
-- system.  'GeneralFamily' values, not equal to any of the named @AF_xxxxx@
-- patterns or 'UnsupportedFamily', will return 'True' even when not known on
-- this system.
isSupportedFamily :: Family -> Bool
isSupportedFamily f = case f of
    UnsupportedFamily -> False
    GeneralFamily _ -> True

-- | Convert 'CInt' to 'Family'.
unpackFamily :: CInt -> Family
unpackFamily = Family
{-# INLINE unpackFamily #-}

-- | Pattern for a general protocol family (a.k.a. address family).
--
-- @since 3.2.0.0
pattern GeneralFamily :: CInt -> Family
pattern GeneralFamily n = Family n

{-# COMPLETE GeneralFamily #-}

-- The actual constructor is not exported, which keeps the internal
-- representation private, but for all purposes other than 'coerce' the
-- above pattern is just as good.

-- | Unsupported address family, equal to any other families that are not
-- supported on the system.
--
-- @since 3.2.0.0
pattern UnsupportedFamily :: Family
pattern UnsupportedFamily = Family (-1)

-- | unspecified
pattern AF_UNSPEC :: Family
pattern AF_UNSPEC = Family C_AF_UNSPEC

-- | UNIX-domain
pattern AF_UNIX :: Family
pattern AF_UNIX = Family C_AF_UNIX

-- | Internet Protocol version 4
pattern AF_INET :: Family
pattern AF_INET = Family C_AF_INET

-- | Internet Protocol version 6
pattern AF_INET6 :: Family
pattern AF_INET6 = Family C_AF_INET6

-- | Arpanet imp addresses
pattern AF_IMPLINK :: Family
pattern AF_IMPLINK = Family C_AF_IMPLINK

-- | pup protocols: e.g. BSP
pattern AF_PUP :: Family
pattern AF_PUP = Family C_AF_PUP

-- | mit CHAOS protocols
pattern AF_CHAOS :: Family
pattern AF_CHAOS = Family C_AF_CHAOS

-- | XEROX NS protocols
pattern AF_NS :: Family
pattern AF_NS = Family C_AF_NS

-- | nbs protocols
pattern AF_NBS :: Family
pattern AF_NBS = Family C_AF_NBS

-- | european computer manufacturers
pattern AF_ECMA :: Family
pattern AF_ECMA = Family C_AF_ECMA

-- | datakit protocols
pattern AF_DATAKIT :: Family
pattern AF_DATAKIT = Family C_AF_DATAKIT

-- | CCITT protocols, X.25 etc
pattern AF_CCITT :: Family
pattern AF_CCITT = Family C_AF_CCITT

-- | IBM SNA
pattern AF_SNA :: Family
pattern AF_SNA = Family C_AF_SNA

-- | DECnet
pattern AF_DECnet :: Family
pattern AF_DECnet = Family C_AF_DECnet

-- | Direct data link interface
pattern AF_DLI :: Family
pattern AF_DLI = Family C_AF_DLI

-- | LAT
pattern AF_LAT :: Family
pattern AF_LAT = Family C_AF_LAT

-- | NSC Hyperchannel
pattern AF_HYLINK :: Family
pattern AF_HYLINK = Family C_AF_HYLINK

-- | Apple Talk
pattern AF_APPLETALK :: Family
pattern AF_APPLETALK = Family C_AF_APPLETALK

-- | Internal Routing Protocol (aka AF_NETLINK)
pattern AF_ROUTE :: Family
pattern AF_ROUTE = Family C_AF_ROUTE

-- | NetBios-style addresses
pattern AF_NETBIOS :: Family
pattern AF_NETBIOS = Family C_AF_NETBIOS

-- | Network Interface Tap
pattern AF_NIT :: Family
pattern AF_NIT = Family C_AF_NIT

-- | IEEE 802.2, also ISO 8802
pattern AF_802 :: Family
pattern AF_802 = Family C_AF_802

-- | ISO protocols
pattern AF_ISO :: Family
pattern AF_ISO = Family C_AF_ISO

-- | umbrella of all families used by OSI
pattern AF_OSI :: Family
pattern AF_OSI = Family C_AF_OSI

-- | DNA Network Management
pattern AF_NETMAN :: Family
pattern AF_NETMAN = Family C_AF_NETMAN

-- | CCITT X.25
pattern AF_X25 :: Family
pattern AF_X25 = Family C_AF_X25

-- | AX25
pattern AF_AX25 :: Family
pattern AF_AX25 = Family C_AF_AX25

-- | AFI
pattern AF_OSINET :: Family
pattern AF_OSINET = Family C_AF_OSINET

-- | US Government OSI
pattern AF_GOSSIP :: Family
pattern AF_GOSSIP = Family C_AF_GOSSIP

-- | Novell Internet Protocol
pattern AF_IPX :: Family
pattern AF_IPX = Family C_AF_IPX

-- | eXpress Transfer Protocol (no AF)
pattern Pseudo_AF_XTP :: Family
pattern Pseudo_AF_XTP = Family C_Pseudo_AF_XTP

-- | Common Trace Facility
pattern AF_CTF :: Family
pattern AF_CTF = Family C_AF_CTF

-- | Wide Area Network protocols
pattern AF_WAN :: Family
pattern AF_WAN = Family C_AF_WAN

-- | SGI Data Link for DLPI
pattern AF_SDL :: Family
pattern AF_SDL = Family C_AF_SDL

-- | Netware
pattern AF_NETWARE :: Family
pattern AF_NETWARE = Family C_AF_NETWARE

-- | NDD
pattern AF_NDD :: Family
pattern AF_NDD = Family C_AF_NDD

-- | Debugging use only
pattern AF_INTF :: Family
pattern AF_INTF = Family C_AF_INTF

-- | connection-oriented IP, aka ST II
pattern AF_COIP :: Family
pattern AF_COIP = Family C_AF_COIP

-- | Computer Network Technology
pattern AF_CNT :: Family
pattern AF_CNT = Family C_AF_CNT

-- | Help Identify RTIP packets
pattern Pseudo_AF_RTIP :: Family
pattern Pseudo_AF_RTIP = Family C_Pseudo_AF_RTIP

-- | Help Identify PIP packets
pattern Pseudo_AF_PIP :: Family
pattern Pseudo_AF_PIP = Family C_Pseudo_AF_PIP

-- | Simple Internet Protocol
pattern AF_SIP :: Family
pattern AF_SIP = Family C_AF_SIP

-- | Integrated Services Digital Network
pattern AF_ISDN :: Family
pattern AF_ISDN = Family C_AF_ISDN

-- | Internal key-management function
pattern Pseudo_AF_KEY :: Family
pattern Pseudo_AF_KEY = Family C_Pseudo_AF_KEY

-- | native ATM access
pattern AF_NATM :: Family
pattern AF_NATM = Family C_AF_NATM

-- | ARP (RFC 826)
pattern AF_ARP :: Family
pattern AF_ARP = Family C_AF_ARP

-- | Used by BPF to not rewrite hdrs in iface output
pattern Pseudo_AF_HDRCMPLT :: Family
pattern Pseudo_AF_HDRCMPLT = Family C_Pseudo_AF_HDRCMPLT

-- | ENCAP
pattern AF_ENCAP :: Family
pattern AF_ENCAP = Family C_AF_ENCAP

-- | Link layer interface
pattern AF_LINK :: Family
pattern AF_LINK = Family C_AF_LINK

-- | Link layer interface
pattern AF_RAW :: Family
pattern AF_RAW = Family C_AF_RAW

-- | raw interface
pattern AF_RIF :: Family
pattern AF_RIF = Family C_AF_RIF

-- | Amateur radio NetROM
pattern AF_NETROM :: Family
pattern AF_NETROM = Family C_AF_NETROM

-- | multiprotocol bridge
pattern AF_BRIDGE :: Family
pattern AF_BRIDGE = Family C_AF_BRIDGE

-- | ATM PVCs
pattern AF_ATMPVC :: Family
pattern AF_ATMPVC = Family C_AF_ATMPVC

-- | Amateur Radio X.25 PLP
pattern AF_ROSE :: Family
pattern AF_ROSE = Family C_AF_ROSE

-- | Netbeui 802.2LLC
pattern AF_NETBEUI :: Family
pattern AF_NETBEUI = Family C_AF_NETBEUI

-- | Security callback pseudo AF
pattern AF_SECURITY :: Family
pattern AF_SECURITY = Family C_AF_SECURITY

-- | Packet family
pattern AF_PACKET :: Family
pattern AF_PACKET = Family C_AF_PACKET

-- | Ash
pattern AF_ASH :: Family
pattern AF_ASH = Family C_AF_ASH

-- | Acorn Econet
pattern AF_ECONET :: Family
pattern AF_ECONET = Family C_AF_ECONET

-- | ATM SVCs
pattern AF_ATMSVC :: Family
pattern AF_ATMSVC = Family C_AF_ATMSVC

-- | IRDA sockets
pattern AF_IRDA :: Family
pattern AF_IRDA = Family C_AF_IRDA

-- | PPPoX sockets
pattern AF_PPPOX :: Family
pattern AF_PPPOX = Family C_AF_PPPOX

-- | Wanpipe API sockets
pattern AF_WANPIPE :: Family
pattern AF_WANPIPE = Family C_AF_WANPIPE

-- | bluetooth sockets
pattern AF_BLUETOOTH :: Family
pattern AF_BLUETOOTH = Family C_AF_BLUETOOTH

-- | Controller Area Network
pattern AF_CAN :: Family
pattern AF_CAN = Family C_AF_CAN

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
