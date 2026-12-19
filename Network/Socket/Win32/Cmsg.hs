{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Network.Socket.Win32.Cmsg where

import Data.ByteString.Internal
import Foreign.ForeignPtr
import System.IO.Unsafe (unsafeDupablePerformIO)
import System.Posix.Types (Fd (..))

import Network.Socket.Cbits
import Network.Socket.Imports
import Network.Socket.ReadShow
import Network.Socket.Types

import qualified Text.Read as P

type DWORD = Word32
type ULONG = Word32

-- | Control message (ancillary data) including a pair of level and type.
data Cmsg = Cmsg
    { cmsgId :: CmsgId
    -- ^ Which control message this is.
    , cmsgData :: ByteString
    -- ^ Its data, in the layout of the OS.  See 'decodeCmsg'.
    }
    deriving (Eq, Show)

----------------------------------------------------------------

-- | Identifier of control message (ancillary data).
data CmsgId = CmsgId
    { cmsgLevel :: CInt
    , cmsgType :: CInt
    }
    deriving (Eq)

-- | Unsupported identifier
pattern UnsupportedCmsgId :: CmsgId
pattern UnsupportedCmsgId = CmsgId (-1) (-1)

-- | The identifier for 'IPv4TTL'.
pattern CmsgIdIPv4TTL :: CmsgId
pattern CmsgIdIPv4TTL = CmsgId C_CMSG_IPV4_TTL_LVL C_CMSG_IPV4_TTL_TYP

-- | The identifier for 'IPv6HopLimit'.
pattern CmsgIdIPv6HopLimit :: CmsgId
pattern CmsgIdIPv6HopLimit = CmsgId C_CMSG_IPV6_HOPLIMIT_LVL C_CMSG_IPV6_HOPLIMIT_TYP

-- | The identifier for 'IPv4TOS'.
pattern CmsgIdIPv4TOS :: CmsgId
pattern CmsgIdIPv4TOS = CmsgId C_CMSG_IPV4_TOS_LVL C_CMSG_IPV4_TOS_TYP

-- | The identifier for 'IPv6TClass'.
pattern CmsgIdIPv6TClass :: CmsgId
pattern CmsgIdIPv6TClass = CmsgId C_CMSG_IPV6_TCLASS_LVL C_CMSG_IPV6_TCLASS_TYP

-- | The identifier for 'IPv4PktInfo'.
pattern CmsgIdIPv4PktInfo :: CmsgId
pattern CmsgIdIPv4PktInfo = CmsgId C_CMSG_IPV4_PKTINFO_LVL C_CMSG_IPV4_PKTINFO_TYP

-- | The identifier for 'IPv6PktInfo'.
pattern CmsgIdIPv6PktInfo :: CmsgId
pattern CmsgIdIPv6PktInfo = CmsgId C_CMSG_IPV6_PKTINFO_LVL C_CMSG_IPV6_PKTINFO_TYP

-- | Control message ID for POSIX file-descriptor passing.
--
--  Not supported on Windows; use WSADuplicateSocket instead
pattern CmsgIdFds :: CmsgId
pattern CmsgIdFds = CmsgId (-1) (-1)

----------------------------------------------------------------

-- | Looking up control message. The following shows an example usage:
--
-- > (lookupCmsg CmsgIdIPv4TOS cmsgs >>= decodeCmsg) :: Maybe IPv4TOS
lookupCmsg :: CmsgId -> [Cmsg] -> Maybe Cmsg
lookupCmsg _ [] = Nothing
lookupCmsg cid (cmsg : cmsgs)
    | cmsgId cmsg == cid = Just cmsg
    | otherwise = lookupCmsg cid cmsgs

-- | Filtering control message.
filterCmsg :: CmsgId -> [Cmsg] -> [Cmsg]
filterCmsg cid cmsgs = filter (\cmsg -> cmsgId cmsg == cid) cmsgs

----------------------------------------------------------------

-- | A class to encode and decode control message.
class ControlMessage a where
    controlMessageId :: CmsgId
    encodeCmsg :: a -> Cmsg
    decodeCmsg :: Cmsg -> Maybe a

encodeStorableCmsg :: forall a. (ControlMessage a, Storable a) => a -> Cmsg
encodeStorableCmsg x = unsafeDupablePerformIO $ do
    bs <- create siz $ \p0 -> do
        let p = castPtr p0
        poke p x
    let cmsid = controlMessageId @a
    return $ Cmsg cmsid bs
  where
    siz = sizeOf x

decodeStorableCmsg
    :: forall a. (ControlMessage a, Storable a) => Cmsg -> Maybe a
decodeStorableCmsg (Cmsg cmsid (PS fptr off len))
    | cid /= cmsid = Nothing
    | len < siz = Nothing
    | otherwise = unsafeDupablePerformIO $ withForeignPtr fptr $ \p0 -> do
        let p = castPtr (p0 `plusPtr` off)
        Just <$> peek p
  where
    cid = controlMessageId @a
    siz = sizeOf (undefined :: a)

----------------------------------------------------------------

-- | Time to live of IPv4.
newtype IPv4TTL = IPv4TTL DWORD deriving (Eq, Show, Storable)

instance ControlMessage IPv4TTL where
    controlMessageId = CmsgIdIPv4TTL
    decodeCmsg = decodeStorableCmsg
    encodeCmsg = encodeStorableCmsg

----------------------------------------------------------------

-- | Hop limit of IPv6.
newtype IPv6HopLimit = IPv6HopLimit DWORD deriving (Eq, Show, Storable)

instance ControlMessage IPv6HopLimit where
    controlMessageId = CmsgIdIPv6HopLimit
    encodeCmsg = encodeStorableCmsg
    decodeCmsg = decodeStorableCmsg

----------------------------------------------------------------

-- | TOS of IPv4.
newtype IPv4TOS = IPv4TOS DWORD deriving (Eq, Show, Storable)

instance ControlMessage IPv4TOS where
    controlMessageId = CmsgIdIPv4TOS
    encodeCmsg = encodeStorableCmsg
    decodeCmsg = decodeStorableCmsg

----------------------------------------------------------------

-- | Traffic class of IPv6.
newtype IPv6TClass = IPv6TClass DWORD deriving (Eq, Show, Storable)

instance ControlMessage IPv6TClass where
    controlMessageId = CmsgIdIPv6TClass
    encodeCmsg = encodeStorableCmsg
    decodeCmsg = decodeStorableCmsg

----------------------------------------------------------------

-- | Network interface ID and IPv4 addresses (@IN_PKTINFO@).
data IPv4PktInfo
    = IPv4PktInfo
        Int
        -- ^ interface index (ipi_ifindex)
        HostAddress
        -- ^ always 0.0.0.0: only for the same shape as on POSIX
        HostAddress
        -- ^ the destination address in the packet's header (ipi_addr)
    deriving (Eq)

instance Show IPv4PktInfo where
    show (IPv4PktInfo n sa ha) =
        "IPv4PktInfo "
            ++ show n
            ++ " "
            ++ show (hostAddressToTuple sa)
            ++ " "
            ++ show (hostAddressToTuple ha)

instance ControlMessage IPv4PktInfo where
    controlMessageId = CmsgIdIPv4PktInfo
    encodeCmsg = encodeStorableCmsg
    decodeCmsg = decodeStorableCmsg

instance Storable IPv4PktInfo where
    sizeOf ~_ = size_in_pktinfo
    alignment ~_ = align_in_pktinfo
    poke p (IPv4PktInfo n _ ha) = do
        pokeByteOff p off_in_pktinfo_ifindex (fromIntegral n :: CInt)
        pokeByteOff p off_in_pktinfo_addr ha
    peek p = do
        n <- peekByteOff p off_in_pktinfo_ifindex
        ha <- peekByteOff p off_in_pktinfo_addr
        return $ IPv4PktInfo n 0 ha

----------------------------------------------------------------

-- | Network interface ID and IPv6 address (@struct in6_pktinfo@).
data IPv6PktInfo
    = IPv6PktInfo
        Int
        -- ^ interface index (ipi6_ifindex)
        HostAddress6
        -- ^ the destination address of a received packet, or
        --   the source address of one to send (ipi6_addr)
    deriving (Eq)

instance Show IPv6PktInfo where
    show (IPv6PktInfo n ha6) = "IPv6PktInfo " ++ show n ++ " " ++ show (hostAddress6ToTuple ha6)

instance ControlMessage IPv6PktInfo where
    controlMessageId = CmsgIdIPv6PktInfo
    decodeCmsg = decodeStorableCmsg
    encodeCmsg = encodeStorableCmsg

instance Storable IPv6PktInfo where
    sizeOf ~_ = size_in6_pktinfo
    alignment ~_ = align_in6_pktinfo
    poke p (IPv6PktInfo n ha6) = do
        pokeByteOff p off_in6_pktinfo_ifindex (fromIntegral n :: CInt)
        pokeByteOff p off_in6_pktinfo_addr (In6Addr ha6)
    peek p = do
        In6Addr ha6 <- peekByteOff p off_in6_pktinfo_addr
        n :: ULONG <- peekByteOff p off_in6_pktinfo_ifindex
        return $ IPv6PktInfo (fromIntegral n) ha6

----------------------------------------------------------------

instance ControlMessage [Fd] where
    controlMessageId = CmsgIdFds
    encodeCmsg = \_ -> Cmsg CmsgIdFds ""
    decodeCmsg = \_ -> Just []

----------------------------------------------------------------

cmsgIdBijection :: Bijection CmsgId String
cmsgIdBijection =
    [ (UnsupportedCmsgId, "UnsupportedCmsgId")
    , (CmsgIdIPv4TTL, "CmsgIdIPv4TTL")
    , (CmsgIdIPv6HopLimit, "CmsgIdIPv6HopLimit")
    , (CmsgIdIPv4TOS, "CmsgIdIPv4TOS")
    , (CmsgIdIPv6TClass, "CmsgIdIPv6TClass")
    , (CmsgIdIPv4PktInfo, "CmsgIdIPv4PktInfo")
    , (CmsgIdIPv6PktInfo, "CmsgIdIPv6PktInfo")
    , (CmsgIdFds, "CmsgIdFds")
    ]

instance Show CmsgId where
    showsPrec = bijectiveShow cmsgIdBijection def
      where
        defname = "CmsgId"
        unId = \(CmsgId l t) -> (l, t)
        def = defShow defname unId showIntInt

instance Read CmsgId where
    readPrec = bijectiveRead cmsgIdBijection def
      where
        defname = "CmsgId"
        def = defRead defname (uncurry CmsgId) readIntInt
