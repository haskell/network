{-# OPTIONS_GHC -funbox-strict-fields #-}

-- | Support module for the Windows 'WSASendMsg' system call.
module Network.Socket.Win32.MsgHdr (
    MsgHdr (..),
) where

import Network.Socket.Cbits (
    align_wsamsg,
    off_wsamsg_control_buf,
    off_wsamsg_control_len,
    off_wsamsg_dwBufferCount,
    off_wsamsg_dwFlags,
    off_wsamsg_lpBuffers,
    off_wsamsg_name,
    off_wsamsg_namelen,
    size_wsamsg,
 )
import Network.Socket.Imports
import Network.Socket.Internal (zeroMemory)
import Network.Socket.Win32.WSABuf

type DWORD = Word32
type ULONG = Word32

-- The size of BufferLen is different on pre-vista compilers.
-- But since those platforms are out of support anyway we ignore that.
data MsgHdr sa = MsgHdr
    { msgName :: Ptr sa
    , msgNameLen :: CInt
    , msgBuffer :: Ptr WSABuf
    , msgBufferLen :: DWORD
    , msgCtrl :: Ptr Word8
    , msgCtrlLen :: ULONG
    , msgFlags :: DWORD
    }
    deriving (Show)

instance Storable (MsgHdr sa) where
    sizeOf ~_ = size_wsamsg
    alignment ~_ = align_wsamsg

    peek p = do
        name <- peekByteOff p off_wsamsg_name
        nameLen <- peekByteOff p off_wsamsg_namelen
        buffer <- peekByteOff p off_wsamsg_lpBuffers
        bufferLen <- peekByteOff p off_wsamsg_dwBufferCount
        ctrl <- peekByteOff p off_wsamsg_control_buf
        ctrlLen <- peekByteOff p off_wsamsg_control_len
        flags <- peekByteOff p off_wsamsg_dwFlags
        return $ MsgHdr name nameLen buffer bufferLen ctrl ctrlLen flags

    poke p mh = do
        -- We need to zero the msg_control, msg_controllen, and msg_flags
        -- fields, but they only exist on some platforms (e.g. not on
        -- Solaris).  Instead of using CPP, we zero the entire struct.
        zeroMemory p (fromIntegral size_wsamsg)
        pokeByteOff p off_wsamsg_name (msgName mh)
        pokeByteOff p off_wsamsg_namelen (msgNameLen mh)
        pokeByteOff p off_wsamsg_lpBuffers (msgBuffer mh)
        pokeByteOff p off_wsamsg_dwBufferCount (msgBufferLen mh)
        pokeByteOff p off_wsamsg_control_buf (msgCtrl mh)
        pokeByteOff p off_wsamsg_control_len (msgCtrlLen mh)
        pokeByteOff p off_wsamsg_dwFlags (msgFlags mh)
