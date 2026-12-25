{-# LANGUAGE CPP #-}

#include "HsNetDef.h"

module Network.Socket.Syscall where

import Data.Either (isRight)
import Foreign.Marshal.Utils (with)
import qualified Control.Exception as E
import System.IO.Error (catchIOError)

#if defined(mingw32_HOST_OS)
import Control.Exception (bracket)
import Foreign.Marshal.Alloc (alloca)
import GHC.Conc (asyncDoProc)
import Network.Socket.Cbits
import System.Win32.Types (failIfFalse_)
#else
import Foreign.C.Error (getErrno, eAGAIN, eINTR, eINPROGRESS, eWOULDBLOCK)
import GHC.Conc (threadWaitWrite)
#endif

#ifdef HAVE_ADVANCED_SOCKET_FLAGS
import Network.Socket.Cbits
#else
import Network.Socket.Fcntl
#endif

import Network.Socket.Imports
import Network.Socket.Internal
import Network.Socket.Options
import Network.Socket.Types

-- ----------------------------------------------------------------------------
-- On Windows, our sockets are not put in non-blocking mode (non-blocking
-- is not supported for regular file descriptors on Windows, and it would
-- be a pain to support it only for sockets).  So there are two cases:
--
--  - the threaded RTS uses safe calls for socket operations to get
--    non-blocking I/O, just like the rest of the I/O library
--
--  - with the non-threaded RTS, only some operations on sockets will be
--    non-blocking.  Reads and writes go through the normal async I/O
--    system.  accept() uses asyncDoProc so is non-blocking.  A handful
--    of others (recvFrom, sendFd, recvFd) will block all threads - if this
--    is a problem, -threaded is the workaround.
--

-----------------------------------------------------------------------------
-- Connection Functions

-- In the following connection and binding primitives.  The names of
-- the equivalent C functions have been preserved where possible. It
-- should be noted that some of these names used in the C library,
-- \tr{bind} in particular, have a different meaning to many Haskell
-- programmers and have thus been renamed by appending the prefix
-- Socket.

-- | Create a new socket using the given address family, socket type
-- and protocol number.  The address family is usually 'AF_INET',
-- 'AF_INET6', or 'AF_UNIX'.  The socket type is usually 'Stream' or
-- 'Datagram'.  The protocol number is usually 'defaultProtocol'.
-- If 'AF_INET6' is used and the socket type is 'Stream' or 'Datagram',
-- the 'IPv6Only' socket option is set to 0 so that both IPv4 and IPv6
-- can be handled with one socket.
--
-- >>> import Network.Socket
-- >>> import qualified Data.List.NonEmpty as NE
-- >>> let hints = defaultHints { addrFlags = [AI_NUMERICHOST, AI_NUMERICSERV], addrSocketType = Stream }
-- >>> addr <- NE.head <$> getAddrInfo (Just hints) (Just "127.0.0.1") (Just "5000")
-- >>> sock <- socket (addrFamily addr) (addrSocketType addr) (addrProtocol addr)
-- >>> Network.Socket.bind sock (addrAddress addr)
-- >>> getSocketName sock
-- 127.0.0.1:5000
socket :: Family         -- Family Name (usually AF_INET)
       -> SocketType     -- Socket Type (usually Stream)
       -> ProtocolNumber -- Protocol Number (getProtocolByName to find value)
       -> IO Socket      -- Unconnected Socket
socket family stype protocol = E.bracketOnError create c_close $ \fd -> do
    -- Let's ensure that the socket (file descriptor) is closed even on
    -- asynchronous exceptions.
    setNonBlock fd
    s <- mkSocket fd
    -- This socket is not managed by the IO manager yet.
    -- So, we don't have to call "close" which uses "closeFdWith".
    unsetIPv6Only s
    setDontFragment s
    unsetConnReset s
    return s
  where
    create = do
        let c_stype = modifyFlag $ packSocketType stype
        throwSocketErrorIfMinus1Retry "Network.Socket.socket" $
            c_socket (packFamily family) c_stype protocol

#ifdef HAVE_ADVANCED_SOCKET_FLAGS
    modifyFlag c_stype = c_stype .|. sockNonBlock
#else
    modifyFlag c_stype = c_stype
#endif

#ifdef HAVE_ADVANCED_SOCKET_FLAGS
    setNonBlock _ = return ()
#else
    setNonBlock fd = setNonBlockIfNeeded fd
#endif

#if HAVE_DECL_IPV6_V6ONLY
    unsetIPv6Only s = when (family == AF_INET6 && stype `elem` [Stream, Datagram]) $
# if defined(mingw32_HOST_OS)
      -- The IPv6Only option is only supported on Windows Vista and later,
      -- so trying to change it might throw an error.
      setSocketOption s IPv6Only 0 `catchIOError` \_ -> return ()
# elif defined(openbsd_HOST_OS)
      -- don't change IPv6Only
      return ()
# else
      -- The default value of the IPv6Only option is platform specific,
      -- so we explicitly set it to 0 to provide a common default.
      setSocketOption s IPv6Only 0
# endif
#else
    unsetIPv6Only _ = return ()
#endif

    setDontFragment s = when (family == AF_INET) $
#if HAVE_DECL_IP_DONTFRAG || HAVE_DECL_IP_MTU_DISCOVER
      setSocketOption s DontFragment 1 `catchIOError` \_ -> return ()
#else
      -- do nothing
      return ()
#endif

    unsetConnReset s = when (stype == Datagram) $ reportConnReset s False

-- Whether the socket reports the ICMP unreachable an earlier send of its
-- own caused.  Winsock reports it to the next receive even on a socket
-- which was never connected, where POSIX says nothing of it at all: one
-- reply bouncing off a client which has gone ends a server's receive
-- loop.  'socket' therefore turns it off and 'connect' turns it back on,
-- which is the ECONNREFUSED POSIX gives a connected datagram socket.
--
-- It is advice for datagrams alone and does nothing to any other socket,
-- so the result is not worth looking at.
reportConnReset :: Socket -> Bool -> IO ()
#if defined(mingw32_HOST_OS)
reportConnReset s report =
    with (if report then 1 else 0 :: Word32) $ \val ->
    alloca $ \ret ->
      void $ withFdSocket s $ \fd ->
        c_WSAIoctl fd sioUDPConnReset val 4 nullPtr 0 ret nullPtr nullPtr
#else
reportConnReset _ _ = return ()
#endif

-----------------------------------------------------------------------------
-- Binding a socket

-- | Bind the socket to an address. The socket must not already be
-- bound.  The 'Family' passed to @bind@ must be the
-- same as that passed to 'socket'.  If the special port number
-- 'defaultPort' is passed then the system assigns the next available
-- use port.
bind :: SocketAddress sa => Socket -> sa -> IO ()
bind s sa = withSocketAddress sa $ \p_sa siz -> void $ withFdSocket s $ \fd -> do
  let sz = fromIntegral siz
  throwSocketErrorIfMinus1Retry "Network.Socket.bind" $ c_bind fd p_sa sz

-----------------------------------------------------------------------------
-- Connecting a socket

-- | Connect to a remote socket at address.
connect :: SocketAddress sa => Socket -> sa -> IO ()
connect s sa = void (connectWhenWritable s sa waitWrite :: IO (Either () ()))
  where
#if defined(mingw32_HOST_OS)
    waitWrite act = Right <$> act
#else
    waitWrite act = do
        withFdSocket s $ threadWaitWrite . fromIntegral
        Right <$> act
#endif

-- | 'connect' which leaves the wait for a connection in progress to
--   the caller: the argument runs the action once the socket is writable.
connectWhenWritable
    :: SocketAddress sa
    => Socket -> sa -> (IO () -> IO (Either a ())) -> IO (Either a ())
connectWhenWritable s sa whenWritable =
    withSocketsDo $ withSocketAddress sa $ \p_sa sz -> do
        r <- connectLoop s p_sa (fromIntegral sz) whenWritable
        when (isRight r) $ reportConnReset s True
        return r

connectLoop
    :: SocketAddress sa
    => Socket -> Ptr sa -> CInt -> (IO () -> IO (Either a ())) -> IO (Either a ())
#if defined(mingw32_HOST_OS)
connectLoop s p_sa sz _ = withFdSocket s $ \fd -> loop fd
#else
connectLoop s p_sa sz whenWritable = withFdSocket s $ \fd -> loop fd
#endif
  where
    errLoc = "Network.Socket.connect: " ++ show s
    loop fd = do
       r <- c_connect fd p_sa sz
       if r /= -1 then return (Right ()) else do
#if defined(mingw32_HOST_OS)
           throwSocketError errLoc
#else
           err <- getErrno
           case () of
             _ | err == eINTR       -> loop fd
             _ | err == eINPROGRESS -> whenWritable connected
--           _ | err == eAGAIN      -> whenWritable connected
             _otherwise             -> throwSocketError errLoc

    connected = do
       err <- getSocketOption s SoError
       when (err /= 0) $ throwSocketErrorCode errLoc (fromIntegral err)
#endif

-----------------------------------------------------------------------------
-- Listen

-- | Listen for connections made to the socket.  The second argument
-- specifies the maximum number of queued connections and should be at
-- least 1; the maximum value is system-dependent (usually 5).
listen :: Socket -> Int -> IO ()
listen s backlog = withFdSocket s $ \fd -> do
    throwSocketErrorIfMinus1Retry_ "Network.Socket.listen" $
        c_listen fd $ fromIntegral backlog

-----------------------------------------------------------------------------
-- Accept
--
-- A call to `accept' only returns when data is available on the given
-- socket, unless the socket has been set to non-blocking.  It will
-- return a new socket which should be used to read the incoming data and
-- should then be closed. Using the socket returned by `accept' allows
-- incoming requests to be queued on the original socket.

-- | Accept a connection.  The socket must be bound to an address and
-- listening for connections.  The return value is a pair @(conn,
-- address)@ where @conn@ is a new socket object usable to send and
-- receive data on the connection, and @address@ is the address bound
-- to the socket on the other end of the connection.
-- On Unix, FD_CLOEXEC is set to the new 'Socket'.
accept :: SocketAddress sa => Socket -> IO (Socket, sa)
accept listing_sock = withNewSocketAddress $ \new_sa sz ->
    withFdSocket listing_sock $ \listing_fd -> do
 (new_sock, len) <- E.bracketOnError (callAccept listing_fd new_sa sz) (c_close . fst) $ \(fd, len) -> do
     setupAccepted fd
     sock <- mkSocket fd
     return (sock, len)
 new_addr <- peekSocketAddressLen new_sa len
 return (new_sock, new_addr)
  where
#if defined(mingw32_HOST_OS)
     -- Clears HANDLE_FLAG_INHERIT, which is what SOCK_CLOEXEC does on
     -- POSIX: child processes do not inherit the socket.
     setupAccepted fd =
       failIfFalse_ "Network.Socket.accept: SetHandleInformation" $
         c_SetHandleInformation (wordPtrToPtr $ fromIntegral fd) handleFlagInherit 0
     -- With the length of the peer's address, which the non-threaded
     -- path does not learn.
     callAccept fd sa sz
       | threaded  = with (fromIntegral sz) $ \ ptr_len -> do
                       new_fd <- throwSocketErrorIfMinus1Retry "Network.Socket.accept" $
                         c_accept_safe fd sa ptr_len
                       len <- peek ptr_len
                       return (new_fd, fromIntegral len)
       | otherwise = do
             bracket (c_newAcceptParams fd (fromIntegral sz) sa) c_free $ \paramData -> do
                 rc     <- asyncDoProc c_acceptDoProc paramData
                 new_fd <- c_acceptNewSock paramData
                 when (rc /= 0) $
                     throwSocketErrorCode "Network.Socket.accept" (fromIntegral rc)
                 return (new_fd, sz)
#else
     setupAccepted _ = return ()
     callAccept fd sa sz = with (fromIntegral sz) $ \ ptr_len -> do
# ifdef HAVE_ADVANCED_SOCKET_FLAGS
       new_fd <- throwSocketErrorWaitRead listing_sock "Network.Socket.accept"
                        (c_accept4 fd sa ptr_len (sockNonBlock .|. sockCloexec))
# else
       new_fd <- throwSocketErrorWaitRead listing_sock "Network.Socket.accept"
                        (c_accept fd sa ptr_len)
       setNonBlockIfNeeded new_fd
       setCloseOnExecIfNeeded new_fd
# endif /* HAVE_ADVANCED_SOCKET_FLAGS */
       len <- peek ptr_len
       return (new_fd, fromIntegral len)
#endif

#if !defined(mingw32_HOST_OS)
-- | 'accept' which does not wait: 'Nothing' if no connection is queued.
acceptNoWait :: SocketAddress sa => Socket -> IO (Maybe (Socket, sa))
acceptNoWait listing_sock = withNewSocketAddress $ \new_sa sz ->
    withFdSocket listing_sock $ \listing_fd -> do
 with (fromIntegral sz) $ \ptr_len -> do
  r <- E.bracketOnError (tryAccept listing_fd new_sa ptr_len)
                        (mapM_ c_close) $ mapM $ \new_fd -> do
# ifndef HAVE_ADVANCED_SOCKET_FLAGS
      setNonBlockIfNeeded new_fd
      setCloseOnExecIfNeeded new_fd
# endif
      mkSocket new_fd
  forM r $ \new_sock -> do
      len <- peek ptr_len
      (,) new_sock <$> peekSocketAddressLen new_sa (fromIntegral len)
  where
    tryAccept fd sa ptr_len = do
# ifdef HAVE_ADVANCED_SOCKET_FLAGS
      new_fd <- c_accept4 fd sa ptr_len (sockNonBlock .|. sockCloexec)
# else
      new_fd <- c_accept fd sa ptr_len
# endif
      if new_fd /= -1 then return (Just new_fd) else do
        err <- getErrno
        if err == eINTR then tryAccept fd sa ptr_len
        else if err == eAGAIN || err == eWOULDBLOCK then return Nothing
        else throwSocketError "Network.Socket.accept"
#endif

foreign import CALLCONV unsafe "socket"
  c_socket :: CInt -> CInt -> CInt -> IO CInt
foreign import CALLCONV unsafe "bind"
  c_bind :: CInt -> Ptr sa -> CInt{-CSockLen???-} -> IO CInt
foreign import CALLCONV SAFE_ON_WIN "connect"
  c_connect :: CInt -> Ptr sa -> CInt{-CSockLen???-} -> IO CInt
foreign import CALLCONV unsafe "listen"
  c_listen :: CInt -> CInt -> IO CInt

#ifdef HAVE_ADVANCED_SOCKET_FLAGS
foreign import CALLCONV unsafe "accept4"
  c_accept4 :: CInt -> Ptr sa -> Ptr CInt{-CSockLen???-} -> CInt -> IO CInt
#else
foreign import CALLCONV unsafe "accept"
  c_accept :: CInt -> Ptr sa -> Ptr CInt{-CSockLen???-} -> IO CInt
#endif

#if defined(mingw32_HOST_OS)
-- int WSAIoctl(SOCKET, DWORD, LPVOID, DWORD, LPVOID, DWORD, LPDWORD,
--              LPWSAOVERLAPPED, LPWSAOVERLAPPED_COMPLETION_ROUTINE)
foreign import CALLCONV unsafe "WSAIoctl"
  c_WSAIoctl :: CInt -> Word32 -> Ptr Word32 -> Word32 -> Ptr () -> Word32
             -> Ptr Word32 -> Ptr () -> Ptr () -> IO CInt
foreign import CALLCONV safe "accept"
  c_accept_safe :: CInt -> Ptr sa -> Ptr CInt{-CSockLen???-} -> IO CInt
foreign import ccall unsafe "rtsSupportsBoundThreads"
  threaded :: Bool
foreign import ccall unsafe "HsNet.h acceptNewSock"
  c_acceptNewSock :: Ptr () -> IO CInt
foreign import ccall unsafe "HsNet.h newAcceptParams"
  c_newAcceptParams :: CInt -> CInt -> Ptr a -> IO (Ptr ())
foreign import ccall unsafe "windows.h SetHandleInformation"
  c_SetHandleInformation :: Ptr () -> Word32 -> Word32 -> IO Bool
foreign import ccall unsafe "HsNet.h &acceptDoProc"
  c_acceptDoProc :: FunPtr (Ptr () -> IO Int)
foreign import ccall unsafe "free"
  c_free:: Ptr a -> IO ()
#endif

-- | Socket is closed and a duplicated file descriptor is returned.
--   The duplicated descriptor is no longer subject to the possibility
--   of unexpectedly being closed if the socket is finalized. It is
--   now the caller's responsibility to ultimately close the
--   duplicated file descriptor.  If the duplication fails, an error is
--   thrown and the socket is left open.
socketToFd :: Socket -> IO CInt
socketToFd s = do
    fd <- unsafeFdSocket s
    fd2 <- throwSocketErrorIfMinus1Retry "Network.Socket.socketToFd" $
        c_dupSocket fd
    close s
    return fd2

#if defined(mingw32_HOST_OS)
foreign import ccall unsafe "wsaDuplicate"
   c_dupSocket :: CInt -> IO CInt
#else
foreign import ccall unsafe "dup"
   c_dupSocket :: CInt -> IO CInt
#endif
