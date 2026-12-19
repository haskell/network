{-# OPTIONS_GHC -funbox-strict-fields #-}

-- | Support module for the POSIX 'sendmsg' system call.
module Network.Socket.Posix.MsgHdr
    ( MsgHdr(..)
    ) where

import Network.Socket.Cbits
import Network.Socket.Imports
import Network.Socket.Internal (zeroMemory)

import Network.Socket.Posix.IOVec (IOVec)

data MsgHdr sa = MsgHdr
    { msgName    :: Ptr sa
    , msgNameLen :: CSockLen
    , msgIov     :: Ptr IOVec
    , msgIovLen  :: CMsgIovLen
    , msgCtrl    :: Ptr Word8
    , msgCtrlLen :: CMsgCtrlLen
    , msgFlags   :: CInt
    }

instance Storable (MsgHdr sa) where
  sizeOf    ~_ = size_msghdr
  alignment ~_ = alignment (0 :: CInt)

  peek p = do
    name       <- peekByteOff p off_msghdr_name
    nameLen    <- peekByteOff p off_msghdr_namelen
    iov        <- peekByteOff p off_msghdr_iov
    iovLen     <- peekByteOff p off_msghdr_iovlen
    ctrl       <- peekByteOff p off_msghdr_control
    ctrlLen    <- peekByteOff p off_msghdr_controllen
    flags      <- peekByteOff p off_msghdr_flags
    return $ MsgHdr name nameLen iov iovLen ctrl ctrlLen flags

  poke p mh = do
    -- We need to zero the msg_control, msg_controllen, and msg_flags
    -- fields, but they only exist on some platforms (e.g. not on
    -- Solaris).  Instead of using CPP, we zero the entire struct.
    zeroMemory p (fromIntegral size_msghdr)
    pokeByteOff p off_msghdr_name       (msgName       mh)
    pokeByteOff p off_msghdr_namelen    (msgNameLen    mh)
    pokeByteOff p off_msghdr_iov        (msgIov        mh)
    pokeByteOff p off_msghdr_iovlen     (msgIovLen     mh)
    pokeByteOff p off_msghdr_control    (msgCtrl       mh)
    pokeByteOff p off_msghdr_controllen (msgCtrlLen    mh)
    pokeByteOff p off_msghdr_flags      (msgFlags      mh)
