{-# LANGUAGE CPP #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE ViewPatterns #-}

module Network.Socket.Options (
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
        DropMembership,
        CustomSockOpt
    ),
    isSupportedSocketOption,
    whenSupported,
    getSocketType,
    getSocketOption,
    setSocketOption,
    getSockOpt,
    setSockOpt,
    SockOptValue (..),
    setSockOptValue,
    StructLinger (..),
    SocketTimeout (..),
) where

import qualified Text.Read as P

import Foreign.Marshal.Alloc (alloca)
import Foreign.Marshal.Utils (with)
#if !defined(mingw32_HOST_OS)
import Foreign.Marshal.Utils (fillBytes)
#endif

import Network.Socket.Cbits
import Network.Socket.Imports
import Network.Socket.Internal
import Network.Socket.ReadShow
import Network.Socket.Types

----------------------------------------------------------------
-- Socket Properties

-- | Socket options for use with 'setSocketOption' and 'getSocketOption'.
--
-- The existence of a constructor does not imply that the relevant option
-- is supported on your system: see 'isSupportedSocketOption'
data SocketOption
    = SockOpt
        CInt
        -- ^ Option Level
        CInt
        -- ^ Option Name
    deriving (Eq)

----------------------------------------------------------------

socketOptionBijection :: Bijection SocketOption String
socketOptionBijection =
    [ (UnsupportedSocketOption, "UnsupportedSocketOption")
    , (AcceptConn, "AcceptConn")
    , (Debug, "Debug")
    , (ReuseAddr, "ReuseAddr")
    , (SoDomain, "SoDomain")
    , (Type, "Type")
    , (SoProtocol, "SoProtocol")
    , (SoError, "SoError")
    , (DontRoute, "DontRoute")
    , (Broadcast, "Broadcast")
    , (SendBuffer, "SendBuffer")
    , (RecvBuffer, "RecvBuffer")
    , (KeepAlive, "KeepAlive")
    , (KeepInit, "KeepInit")
    , (OOBInline, "OOBInline")
    , (Linger, "Linger")
    , (ReusePort, "ReusePort")
    , (RecvLowWater, "RecvLowWater")
    , (SendLowWater, "SendLowWater")
    , (RecvTimeOut, "RecvTimeOut")
    , (SendTimeOut, "SendTimeOut")
    , (UseLoopBack, "UseLoopBack")
    , (MaxSegment, "MaxSegment")
    , (NoDelay, "NoDelay")
    , (UserTimeout, "UserTimeout")
    , (Cork, "Cork")
    , (TimeToLive, "TimeToLive")
    , (RecvIPv4TTL, "RecvIPv4TTL")
    , (RecvIPv4TOS, "RecvIPv4TOS")
    , (RecvIPv4PktInfo, "RecvIPv4PktInfo")
    , (DontFragment, "DontFragment")
    , (IPv6Only, "IPv6Only")
    , (RecvIPv6HopLimit, "RecvIPv6HopLimit")
    , (RecvIPv6TClass, "RecvIPv6TClass")
    , (RecvIPv6PktInfo, "RecvIPv6PktInfo")
    ]

instance Show SocketOption where
    showsPrec = bijectiveShow socketOptionBijection def
      where
        defname = "SockOpt"
        unwrap = \(CustomSockOpt nm) -> nm
        def = defShow defname unwrap showIntInt

instance Read SocketOption where
    readPrec = bijectiveRead socketOptionBijection def
      where
        defname = "SockOpt"
        def = defRead defname CustomSockOpt readIntInt

----------------------------------------------------------------

-- | An option this system does not have; every such option equals it.
pattern UnsupportedSocketOption :: SocketOption
pattern UnsupportedSocketOption = SockOpt (-1) (-1)

-- | Does the 'SocketOption' exist on this system?
isSupportedSocketOption :: SocketOption -> Bool
isSupportedSocketOption opt = opt /= SockOpt (-1) (-1)

-- | Execute the given action only when the specified socket option is
--  supported. Any return value is ignored.
whenSupported :: SocketOption -> IO a -> IO ()
whenSupported s action
    | isSupportedSocketOption s = action >> return ()
    | otherwise = return ()

----------------------------------------------------------------

-- | SO_ACCEPTCONN, read-only: 1 if the socket is listening, 0 if not.
--   Unsupported on macOS, whose getsockopt(2) rejects it.
--
-- @since 3.2.16.0
pattern AcceptConn :: SocketOption
pattern AcceptConn = SockOpt C_OPT_AcceptConn_LVL C_OPT_AcceptConn_OPT

-- | SO_DEBUG
pattern Debug :: SocketOption
pattern Debug = SockOpt C_OPT_Debug_LVL C_OPT_Debug_OPT

-- | SO_REUSEADDR
pattern ReuseAddr :: SocketOption
pattern ReuseAddr = SockOpt C_OPT_ReuseAddr_LVL C_OPT_ReuseAddr_OPT

-- | SO_DOMAIN, read-only
pattern SoDomain :: SocketOption
pattern SoDomain = SockOpt C_OPT_SoDomain_LVL C_OPT_SoDomain_OPT

-- | SO_TYPE, read-only
pattern Type :: SocketOption
pattern Type = SockOpt C_OPT_Type_LVL C_OPT_Type_OPT

-- | SO_PROTOCOL, read-only
pattern SoProtocol :: SocketOption
pattern SoProtocol = SockOpt C_OPT_SoProtocol_LVL C_OPT_SoProtocol_OPT

-- | SO_ERROR
pattern SoError :: SocketOption
pattern SoError = SockOpt C_OPT_SoError_LVL C_OPT_SoError_OPT

-- | SO_DONTROUTE
pattern DontRoute :: SocketOption
pattern DontRoute = SockOpt C_OPT_DontRoute_LVL C_OPT_DontRoute_OPT

-- | SO_BROADCAST
pattern Broadcast :: SocketOption
pattern Broadcast = SockOpt C_OPT_Broadcast_LVL C_OPT_Broadcast_OPT

-- | SO_SNDBUF
pattern SendBuffer :: SocketOption
pattern SendBuffer = SockOpt C_OPT_SendBuffer_LVL C_OPT_SendBuffer_OPT

-- | SO_RCVBUF
pattern RecvBuffer :: SocketOption
pattern RecvBuffer = SockOpt C_OPT_RecvBuffer_LVL C_OPT_RecvBuffer_OPT

-- | SO_KEEPALIVE
pattern KeepAlive :: SocketOption
pattern KeepAlive = SockOpt C_OPT_KeepAlive_LVL C_OPT_KeepAlive_OPT

-- | TCP_KEEPINIT
pattern KeepInit :: SocketOption
pattern KeepInit = SockOpt C_OPT_KeepInit_LVL C_OPT_KeepInit_OPT

-- | SO_OOBINLINE
pattern OOBInline :: SocketOption
pattern OOBInline = SockOpt C_OPT_OOBInline_LVL C_OPT_OOBInline_OPT

-- | SO_LINGER: timeout in seconds, 0 means disabling/disabled.
pattern Linger :: SocketOption
pattern Linger = SockOpt C_OPT_Linger_LVL C_OPT_Linger_OPT

-- | SO_REUSEPORT
pattern ReusePort :: SocketOption
pattern ReusePort = SockOpt C_OPT_ReusePort_LVL C_OPT_ReusePort_OPT

-- | SO_RCVLOWAT
pattern RecvLowWater :: SocketOption
pattern RecvLowWater = SockOpt C_OPT_RecvLowWater_LVL C_OPT_RecvLowWater_OPT

-- | SO_SNDLOWAT
pattern SendLowWater :: SocketOption
pattern SendLowWater = SockOpt C_OPT_SendLowWater_LVL C_OPT_SendLowWater_OPT

-- | SO_RCVTIMEO: timeout in microseconds. This option is not useful
-- in the normal case where sockets are non-blocking.
pattern RecvTimeOut :: SocketOption
pattern RecvTimeOut = SockOpt C_OPT_RecvTimeOut_LVL C_OPT_RecvTimeOut_OPT

-- | SO_SNDTIMEO: timeout in microseconds. This option is not useful
-- in the normal case where sockets are non-blocking.
pattern SendTimeOut :: SocketOption
pattern SendTimeOut = SockOpt C_OPT_SendTimeOut_LVL C_OPT_SendTimeOut_OPT

-- | SO_USELOOPBACK
pattern UseLoopBack :: SocketOption
pattern UseLoopBack = SockOpt C_OPT_UseLoopBack_LVL C_OPT_UseLoopBack_OPT

-- | TCP_MAXSEG
pattern MaxSegment :: SocketOption
pattern MaxSegment = SockOpt C_OPT_MaxSegment_LVL C_OPT_MaxSegment_OPT

-- | TCP_NODELAY
pattern NoDelay :: SocketOption
pattern NoDelay = SockOpt C_OPT_NoDelay_LVL C_OPT_NoDelay_OPT

-- | How long sent data may stay unacknowledged before the connection is
--   dropped: TCP_USER_TIMEOUT on Linux, TCP_MAXRTMS on Windows,
--   TCP_RXT_CONNDROPTIME on macOS and TCP_MAXUNACKTIME on FreeBSD.
--   'setSocketOption' and 'getSocketOption' take milliseconds on every OS;
--   the last two count seconds, to which they round up.  'setSockOpt' and
--   'getSockOpt' use the OS unit as it is.
pattern UserTimeout :: SocketOption
pattern UserTimeout = SockOpt C_OPT_UserTimeout_LVL C_OPT_UserTimeout_OPT

-- | TCP_CORK
pattern Cork :: SocketOption
pattern Cork = SockOpt C_OPT_Cork_LVL C_OPT_Cork_OPT

-- | IP_TTL
pattern TimeToLive :: SocketOption
pattern TimeToLive = SockOpt C_OPT_TimeToLive_LVL C_OPT_TimeToLive_OPT

-- | Receiving IPv4 TTL.
pattern RecvIPv4TTL :: SocketOption
pattern RecvIPv4TTL = SockOpt C_OPT_RecvIPv4TTL_LVL C_OPT_RecvIPv4TTL_OPT

-- | Receiving IPv4 TOS.
pattern RecvIPv4TOS :: SocketOption
pattern RecvIPv4TOS = SockOpt C_OPT_RecvIPv4TOS_LVL C_OPT_RecvIPv4TOS_OPT

-- | Receiving IP_PKTINFO (struct in_pktinfo).
pattern RecvIPv4PktInfo :: SocketOption
pattern RecvIPv4PktInfo = SockOpt C_OPT_RecvIPv4PktInfo_LVL C_OPT_RecvIPv4PktInfo_OPT

-- | IP_DONTFRAG
pattern DontFragment :: SocketOption
pattern DontFragment = SockOpt C_OPT_DontFragment_LVL C_OPT_DontFragment_OPT

-- | IPV6_V6ONLY: don't use this on OpenBSD.
pattern IPv6Only :: SocketOption
pattern IPv6Only = SockOpt C_OPT_IPv6Only_LVL C_OPT_IPv6Only_OPT

-- | Receiving IPv6 hop limit.
pattern RecvIPv6HopLimit :: SocketOption
pattern RecvIPv6HopLimit = SockOpt C_OPT_RecvIPv6HopLimit_LVL C_OPT_RecvIPv6HopLimit_OPT

-- | Receiving IPv6 traffic class.
pattern RecvIPv6TClass :: SocketOption
pattern RecvIPv6TClass = SockOpt C_OPT_RecvIPv6TClass_LVL C_OPT_RecvIPv6TClass_OPT

-- | Receiving IPV6_PKTINFO (struct in6_pktinfo).
pattern RecvIPv6PktInfo :: SocketOption
pattern RecvIPv6PktInfo = SockOpt C_OPT_RecvIPv6PktInfo_LVL C_OPT_RecvIPv6PktInfo_OPT

-- | Multicast interface.
pattern MulticastIF :: SocketOption
pattern MulticastIF = SockOpt C_OPT_MulticastIF_LVL C_OPT_MulticastIF_OPT

-- | Multicast TTL.
pattern MulticastTTL :: SocketOption
pattern MulticastTTL = SockOpt C_OPT_MulticastTTL_LVL C_OPT_MulticastTTL_OPT

-- | Multicast loopback.
pattern MulticastLoop :: SocketOption
pattern MulticastLoop = SockOpt C_OPT_MulticastLoop_LVL C_OPT_MulticastLoop_OPT

-- | Add membership.
pattern AddMembership :: SocketOption
pattern AddMembership = SockOpt C_OPT_AddMembership_LVL C_OPT_AddMembership_OPT

-- | Drop membership.
pattern DropMembership :: SocketOption
pattern DropMembership = SockOpt C_OPT_DropMembership_LVL C_OPT_DropMembership_OPT

pattern CustomSockOpt :: (CInt, CInt) -> SocketOption
pattern CustomSockOpt xy <- ((\(SockOpt x y) -> (x, y)) -> xy)
    where
        CustomSockOpt (x, y) = SockOpt x y

----------------------------------------------------------------

-- | Set a socket option that expects an 'Int' value.
setSocketOption
    :: Socket
    -> SocketOption -- Option Name
    -> Int -- Option Value
    -> IO ()
setSocketOption s so@Linger v | isSupportedSocketOption so = do
    let arg = if v == 0 then StructLinger 0 0 else StructLinger 1 (fromIntegral v)
    setSockOpt s so arg
setSocketOption s so@RecvTimeOut v = setSockOpt s so $ SocketTimeout $ fromIntegral v
setSocketOption s so@SendTimeOut v = setSockOpt s so $ SocketTimeout $ fromIntegral v
setSocketOption s so@UserTimeout v
    | userTimeoutInSeconds =
        if v <= 0
            then setSockOpt s so (fromIntegral v :: CInt)
            -- milliseconds to seconds, rounding up
            else setSockOpt s so (fromIntegral ((v + 999) `quot` 1000) :: CInt)
setSocketOption s sa v = setSockOpt s sa (fromIntegral v :: CInt)

-- | Set a socket option.
setSockOpt
    :: Storable a
    => Socket
    -> SocketOption
    -> a
    -> IO ()
setSockOpt s (SockOpt level opt) v = do
    with v $ \ptr -> void $ do
        let sz = fromIntegral $ sizeOf v
        withFdSocket s $ \fd ->
            throwSocketErrorIfMinus1_ "Network.Socket.setSockOpt" $
                c_setsockopt fd level opt ptr sz

-- | Set a socket option value
--
-- The existential 'SockOptValue' enables things like:
--
-- @
-- mapM_ (uncurry $ 'setSockOptValue' sock) [
--       ('NoDelay', 'SockOptValue' @Int 1)
--     , ('Linger', 'SockOptValue' ('StructLinger' 1 0))
--     ]
-- @
setSockOptValue
    :: Socket
    -> SocketOption
    -> SockOptValue
    -> IO ()
setSockOptValue s opt (SockOptValue v) = setSockOpt s opt v

----------------------------------------------------------------

-- | Get a socket option that gives an 'Int' value.
getSocketOption
    :: Socket
    -> SocketOption -- Option Name
    -> IO Int -- Option Value
getSocketOption s so@Linger | isSupportedSocketOption so = do
    StructLinger onoff linger <- getSockOpt s so
    return $ fromIntegral $ if onoff == 0 then 0 else linger
getSocketOption s so@RecvTimeOut = do
    SocketTimeout to <- getSockOpt s so
    return $ fromIntegral to
getSocketOption s so@SendTimeOut = do
    SocketTimeout to <- getSockOpt s so
    return $ fromIntegral to
getSocketOption s so@UserTimeout | userTimeoutInSeconds = do
    n :: CInt <- getSockOpt s so
    -- seconds to milliseconds
    return $ fromIntegral n * 1000
getSocketOption s so = do
    n :: CInt <- getSockOpt s so
    return $ fromIntegral n

-- | Get a socket option.
getSockOpt
    :: forall a
     . Storable a
    => Socket
    -> SocketOption -- Option Name
    -> IO a -- Option Value
getSockOpt s (SockOpt level opt) = do
    alloca $ \ptr -> do
        let sz = fromIntegral $ sizeOf (undefined :: a)
        withFdSocket s $ \fd -> with sz $ \ptr_sz -> do
            throwSocketErrorIfMinus1Retry_ "Network.Socket.getSockOpt" $
                c_getsockopt fd level opt ptr ptr_sz
        peek ptr

----------------------------------------------------------------

-- | Get the 'SocketType' of an active socket.
--
--   @since 3.0.1.0
getSocketType :: Socket -> IO SocketType
getSocketType s = unpackSocketType <$> getSockOpt s Type

----------------------------------------------------------------

{-# COMPLETE CustomSockOpt #-}

-- | Low level @SO_LINGER@ option value, which can be used with 'setSockOpt' or
-- @'setSockOptValue' . 'SockOptValue'@.
data StructLinger = StructLinger
    { sl_onoff :: CInt
    -- ^ Set the linger option on.
    , sl_linger :: CInt
    -- ^ Linger timeout.
    }
    deriving (Eq, Ord, Show)

instance Storable StructLinger where
    sizeOf ~_ = size_linger
    alignment ~_ = align_linger

    peek p = do
        onoff :: CLingerField <- peekByteOff p off_linger_onoff
        linger :: CLingerField <- peekByteOff p off_linger_linger
        return $ StructLinger (fromIntegral onoff) (fromIntegral linger)

    poke p (StructLinger onoff linger) = do
        pokeByteOff p off_linger_onoff (fromIntegral onoff :: CLingerField)
        pokeByteOff p off_linger_linger (fromIntegral linger :: CLingerField)

-- | A type that can hold any 'Storable' socket option value (e.g.
-- 'StructLinger' and 'CInt')
--
-- See 'setSockOptValue'
data SockOptValue where
    SockOptValue :: Storable a => a -> SockOptValue

----------------------------------------------------------------

-- | Timeout in microseconds.
--   This will be converted into struct timeval on Unix and
--   DWORD (as milliseconds) on Windows.
newtype SocketTimeout = SocketTimeout Word32 deriving (Eq, Ord, Show)

#if defined(mingw32_HOST_OS)
instance Storable SocketTimeout where
    sizeOf ~(SocketTimeout to) = sizeOf to -- DWORD as milliseconds
    alignment ~_ = alignment (0 :: Word32)
    peek ptr = do
        to :: Word32 <- peek (castPtr ptr)
        return $ SocketTimeout (to * 1000)
    poke ptr (SocketTimeout to) =
        poke (castPtr ptr :: Ptr Word32) (to `div` 1000)
#else
instance Storable SocketTimeout where
    sizeOf ~_ = size_timeval
    alignment ~_ = align_timeval
    peek ptr = do
        sec :: CTimeValSec <- peekByteOff ptr off_timeval_sec
        usec :: CTimeValUSec <- peekByteOff ptr off_timeval_usec
        return $ SocketTimeout (fromIntegral sec * 1000000 + fromIntegral usec)
    poke ptr (SocketTimeout to) = do
        fillBytes ptr 0 size_timeval
        let (sec, usec) = to `divMod` 1000000
        pokeByteOff ptr off_timeval_sec (fromIntegral sec :: CTimeValSec)
        pokeByteOff ptr off_timeval_usec (fromIntegral usec :: CTimeValUSec)
#endif

----------------------------------------------------------------

foreign import ccall unsafe "getsockopt"
    c_getsockopt :: CSocket -> CInt -> CInt -> Ptr a -> Ptr CInt -> IO CInt
foreign import ccall unsafe "setsockopt"
    c_setsockopt :: CSocket -> CInt -> CInt -> Ptr a -> CInt -> IO CInt
