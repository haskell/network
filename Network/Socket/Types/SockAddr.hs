{-# LANGUAGE CPP #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}

#include "HsNetDef.h"

-- | Socket addresses, port numbers and multicast groups.
module Network.Socket.Types.SockAddr where

import Control.DeepSeq (NFData (..))
import Foreign.Marshal.Alloc

import qualified Text.Read as P

import Foreign.Marshal.Array

import Network.Socket.Cbits
import Network.Socket.Imports

import Network.Socket.ReadShow

-----------------------------------------------------------------------------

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
newtype PortNumber = PortNum Word16
    deriving (Eq, Ord, Num, Enum, Bounded, Real, Integral)

foreign import ccall unsafe "ntohs" ntohs :: Word16 -> Word16
foreign import ccall unsafe "htons" htons :: Word16 -> Word16

-- | Converts from host byte order to network byte order.
foreign import ccall unsafe "htonl" htonl :: Word32 -> Word32

-- | Converts from network byte order to host byte order.
foreign import ccall unsafe "ntohl" ntohl :: Word32 -> Word32

{-# DEPRECATED htonl "Use getAddrInfo instead" #-}
{-# DEPRECATED ntohl "Use getAddrInfo instead" #-}

instance Storable PortNumber where
    sizeOf ~_ = sizeOf (0 :: Word16)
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
    pokeSocketAddress :: Ptr a -> sa -> IO ()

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
    if sz == 0
        then
            f nullPtr 0
        else allocaBytes sz $ \p -> pokeSocketAddress p addr >> f (castPtr p) sz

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
    peekSocketAddress _ = return NullSockAddr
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
-- the same size. The same casting is required for other families of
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
        PortNumber
        -- ^ port (sin_port)
        HostAddress
        -- ^ address (sin_addr)
    | -- | An IPv6 address.
      SockAddrInet6
        PortNumber
        -- ^ port (sin6_port)
        FlowInfo
        -- ^ flow information (sin6_flowinfo)
        HostAddress6
        -- ^ address (sin6_addr)
        ScopeID
        -- ^ scope, e.g. the interface of a link-local address (sin6_scope_id)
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
        String
        -- ^ path (sun_path)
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
    showsPrec _ (SockAddrInet port ha) =
        showHostAddress ha
            . showString ":"
            . shows port
    showsPrec _ (SockAddrInet6 port _ ha6 _) =
        showChar '['
            . showHostAddress6 ha6
            . showString "]:"
            . shows port

-- Taken from the implementation of showIPv4 in Data.IP.Addr
showHostAddress :: HostAddress -> ShowS
showHostAddress ip =
    let (u3, u2, u1, u0) = hostAddressToTuple ip
     in foldr1 (.) . intersperse (showChar '.') $ map showInt [u3, u2, u1, u0]

showHostAddress' :: HostAddress -> ShowS
showHostAddress' ip =
    let (u3, u2, u1, u0) = hostAddressToTuple' ip
     in foldr1 (.) . intersperse (showChar '.') $ map showInt [u3, u2, u1, u0]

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
        let (u7, u6, u5, u4, u3, u2, u1, u0) = hostAddress6ToTuple ha6
         in [u7, u6, u5, u4, u3, u2, u1, u0]
    showFields = foldr (.) id . intersperse (showChar ':') . map showHex
    prefix = take begin fields -- fields before "::"
    suffix = drop end fields -- fields after "::"
    begin = end + diff -- the longest run of zeros
    (diff, end) =
        minimum $
            scanl (\c i -> if i == 0 then c - 1 else 0) 0 fields `zip` [0 ..]

-- | Is the socket address type supported on this system?
isSupportedSockAddr :: SockAddr -> Bool
isSupportedSockAddr addr = case addr of
    SockAddrInet{} -> True
    SockAddrInet6{} -> True
    SockAddrUnix{} -> True

instance SocketAddress SockAddr where
    sizeOfSocketAddress = sizeOfSockAddr
    peekSocketAddress = peekSockAddr
    pokeSocketAddress = pokeSockAddr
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
sizeOfSockAddr SockAddrInet{} = size_sockaddr_in
sizeOfSockAddr SockAddrInet6{} = size_sockaddr_in6

-- The combination of "-XStrict" and inlining results in a bug where
-- "sz" is always 0.
{-# NOINLINE withSockAddr #-}

-- | Use a 'SockAddr' with a function requiring a pointer to a
-- 'SockAddr' and the length of that 'SockAddr'.
withSockAddr :: SockAddr -> (Ptr SockAddr -> Int -> IO a) -> IO a
withSockAddr addr f = do
    let sz = sizeOfSockAddr addr
    allocaBytes sz $ \p -> pokeSockAddr p addr >> f (castPtr p) sz

-- We cannot bind sun_paths longer than the space in the sockaddr_un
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
    when (len >= unixPathMax) $
        error $
            "pokeSockAddr: path is too long in SockAddrUnix "
                <> show path
                <> ", length "
                <> show len
                <> ", unixPathMax "
                <> show unixPathMax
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
        _ ->
            ioError $
                userError $
                    "Network.Socket.Types.peekSockAddr: address family '"
                        ++ show family
                        ++ "' not supported."

-- | Read a 'SockAddr' that the kernel has returned with its length.
-- A Unix address with no room for a path, as Linux returns for an
-- unbound socket, is @SockAddrUnix \"\"@.
peekSockAddrLen :: Ptr SockAddr -> Int -> IO SockAddr
peekSockAddrLen p len
    | len < familyEnd = return (SockAddrUnix "")
    | otherwise = do
        family <- peekByteOff p off_sockaddr_sa_family
        case family :: CSaFamily of
            C_AF_UNIX ->
                SockAddrUnix
                    <$> peekSunPath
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

{- -- prop> (w1,w2,w3,w4,w5,w6,w7,w8) == hostAddress6ToTuple (tupleToHostAddress6 (w1,w2,w3,w4,w5,w6,w7,w8)) -}
hostAddress6ToTuple
    :: HostAddress6
    -> ( Word16
       , Word16
       , Word16
       , Word16
       , Word16
       , Word16
       , Word16
       , Word16
       )
hostAddress6ToTuple (w3, w2, w1, w0) =
    let high, low :: Word32 -> Word16
        high w = fromIntegral (w `shiftR` 16)
        low w = fromIntegral w
     in (high w3, low w3, high w2, low w2, high w1, low w1, high w0, low w0)

-- | Converts IPv6 octuple to 'HostAddress6'.
tupleToHostAddress6
    :: ( Word16
       , Word16
       , Word16
       , Word16
       , Word16
       , Word16
       , Word16
       , Word16
       )
    -> HostAddress6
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
    pokeByte 2 (a `sr` 8)
    pokeByte 3 (a `sr` 0)

-- | Private newtype proxy for the Storable instance. To avoid orphan instances.
newtype In6Addr = In6Addr HostAddress6

instance Storable In6Addr where
    sizeOf ~_ = size_in6_addr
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
    { groupAddress :: HostAddress
    -- ^ The address of the group.
    , localAddress :: Maybe HostAddress
    -- ^ The address of the local interface to use; 'Nothing' lets the
    --   OS choose one.
    }
    deriving (Show, Eq)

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
        pokeByteOff
            p
            off_ip_mreq_interface
            ( case l of
                Nothing -> 0
                Just loc -> loc
            )
