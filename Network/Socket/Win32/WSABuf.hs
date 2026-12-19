{-# OPTIONS_GHC -funbox-strict-fields #-}

-- | Support module for the Windows winsock system calls.
module Network.Socket.Win32.WSABuf (
    WSABuf (..),
    withWSABuf,
) where

import Foreign.Marshal.Array (allocaArray)

import Network.Socket.Cbits (
    align_wsabuf,
    off_wsabuf_buf,
    off_wsabuf_len,
    size_wsabuf,
 )
import Network.Socket.Imports

type ULONG = Word32

data WSABuf = WSABuf
    { wsaBufPtr :: Ptr Word8
    , wsaBufLen :: ULONG
    }

instance Storable WSABuf where
    sizeOf ~_ = size_wsabuf
    alignment ~_ = align_wsabuf

    peek p = do
        base <- peekByteOff p off_wsabuf_buf
        len <- peekByteOff p off_wsabuf_len
        return $ WSABuf base len

    poke p iov = do
        pokeByteOff p off_wsabuf_buf (wsaBufPtr iov)
        pokeByteOff p off_wsabuf_len (wsaBufLen iov)

-- | @withWSABuf cs f@ executes the computation @f@, passing as argument a pair
-- consisting of a pointer to a temporarily allocated array of pointers to
-- WSABBUF made from @cs@ and the number of pointers (@length cs@).
-- /Windows only/.
withWSABuf :: [(Ptr Word8, Int)] -> ((Ptr WSABuf, Int) -> IO a) -> IO a
withWSABuf [] f = f (nullPtr, 0)
withWSABuf cs f =
    allocaArray csLen $ \aPtr -> do
        zipWithM_ pokeWsaBuf (ptrs aPtr) cs
        f (aPtr, csLen)
  where
    csLen = length cs
    ptrs = iterate (`plusPtr` sizeOf (WSABuf nullPtr 0))
    pokeWsaBuf ptr (sPtr, sLen) = poke ptr $ WSABuf sPtr (fromIntegral sLen)
