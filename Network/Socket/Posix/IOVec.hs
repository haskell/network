{-# OPTIONS_GHC -funbox-strict-fields #-}

-- | Support module for the POSIX writev system call.
module Network.Socket.Posix.IOVec (
    IOVec (..),
    withIOVec,
    iovMax,
) where

import Foreign.Marshal.Array (allocaArray)

import Network.Socket.Cbits (iovMax, off_iovec_base, off_iovec_len, size_iovec)
import Network.Socket.Imports

data IOVec = IOVec
    { iovBase :: Ptr Word8
    , iovLen :: CSize
    }

instance Storable IOVec where
    sizeOf ~_ = size_iovec
    alignment ~_ = alignment (0 :: CInt)

    peek p = do
        base <- peekByteOff p off_iovec_base
        len <- peekByteOff p off_iovec_len
        return $ IOVec base len

    poke p iov = do
        pokeByteOff p off_iovec_base (iovBase iov)
        pokeByteOff p off_iovec_len (iovLen iov)

-- | @withIOVec cs f@ executes the computation @f@, passing as argument a pair
-- consisting of a pointer to a temporarily allocated array of pointers to
-- IOVec made from @cs@ and the number of pointers (@length cs@).
-- /Unix only/.
withIOVec :: [(Ptr Word8, Int)] -> ((Ptr IOVec, Int) -> IO a) -> IO a
withIOVec [] f = f (nullPtr, 0)
withIOVec cs f =
    allocaArray csLen $ \aPtr -> do
        zipWithM_ pokeIov (ptrs aPtr) cs
        f (aPtr, csLen)
  where
    csLen = length cs
    ptrs = iterate (`plusPtr` sizeOf (IOVec nullPtr 0))
    pokeIov ptr (sPtr, sLen) = poke ptr $ IOVec sPtr (fromIntegral sLen)
