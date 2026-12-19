{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}

-- | Blocking socket operations which a caller can give up on.
--
--   Each takes an 'STM' action beside the operation.  Whichever
--   settles first decides the result: 'Left' when the caller gave up,
--   'Right' when the operation completed.  Nothing has to be closed or
--   interrupted to make the thread return, so neither the delivery of
--   @evtClose@ by @closeFdWith@ nor an asynchronous exception reaching
--   a blocking call is relied upon.  On Windows the wait for readiness
--   is an AFD poll.
module Network.Socket.Wait (
    withReadable,
    withWritable,
    acceptWith,
    recvBufWith,
    recvBufFromWith,
    sendBufWith,
    sendBufToWith,
    recvBufMsgWith,
    sendBufMsgWith,
    connectWith,
    isClosedSocketError,
    isTransientAcceptError,
    isPortUnreachableError,
) where

import Control.Concurrent.STM
import qualified Control.Exception as E
import Foreign.C.Error (
    Errno (..),
    eCONNABORTED,
    eHOSTDOWN,
    eHOSTUNREACH,
    eNETDOWN,
    eNETUNREACH,
    eNONET,
    eNOPROTOOPT,
    ePROTO,
 )
#if !defined(mingw32_HOST_OS)
import Foreign.C.Error (eCONNREFUSED)
#endif
import GHC.IO.Exception (IOErrorType (..), ioe_errno)
import System.IO.Error (ioeGetErrorType)

import Network.Socket.Buffer
#if defined(mingw32_HOST_OS)
import Network.Socket.Cbits
#endif
import Network.Socket.Flag
import Network.Socket.Imports
import Network.Socket.STM
import Network.Socket.Syscall
import Network.Socket.Types
#if !defined(mingw32_HOST_OS)
import Network.Socket.Posix.Cmsg
#else
import Network.Socket.Win32.Cmsg
#endif

-- | Running an action once the socket is readable, unless the 'STM'
--   action fires first.  The 'STM' action is also looked at before
--   anything else, so a caller which has already given up never waits.
--   An operation which has completed wins a tie, so nothing it has
--   already received is thrown away.
--
--   __The action must be an operation on this socket which returns
--   without blocking once the socket is readable.__  The type does not
--   say so and nothing checks it.  The action runs on the calling thread
--   after readiness and nothing interrupts it there: the give-up ends the
--   wait, not the action.
--
--   __One reader at a time__ is what keeps that condition.  A second
--   thread taking the data between the readiness and the action leaves
--   the action blocking on the socket, with the give-up no longer in
--   play.
--
--   __The 'STM' action is run more than once__, so it has to be a test
--   and not something which takes what it reads: it is looked at before
--   the wait and again as part of it, and 'Network.Socket.ByteString.recvWith'
--   looks at it once more before a read which would not block.  Reading
--   a 'TVar' is what it is for.
withReadable :: Socket -> STM a -> IO b -> IO (Either a b)
withReadable = withReady Read

-- | 'withReadable' for writing: running an action once the socket is
--   writable, unless the 'STM' action fires first.  The same conditions
--   hold, with one writer at a time in place of one reader.
--
--   @since 3.2.12.0
withWritable :: Socket -> STM a -> IO b -> IO (Either a b)
withWritable = withReady Write

data Ready = Read | Write

withReady :: Ready -> Socket -> STM a -> IO b -> IO (Either a b)
withReady ready s giveUp act = do
    -- Looking at the give-up first keeps a caller which has given up off
    -- a descriptor close may have freed.
    gaveUp <- atomically $ (Just <$> giveUp) `orElse` return Nothing
    case gaveUp of
        Just a -> return $ Left a
        Nothing -> wait
  where
    -- A socket which is ready already skips the IO manager, whose round
    -- trip costs several times the operation: a send usually finds room.
    wait = do
        now <- withFdSocket s $ \fd ->
            c_ready_now fd $ case ready of
                Read -> 0
                Write -> 1
        if now /= 0 then Right <$> act else waitIO

    waitIO = do
        (isReady, cancelWait) <- case ready of
            Read -> waitAndCancelReadSocketSTM s
            Write -> waitAndCancelWriteSocketSTM s
        ev <-
            atomically ((Left <$> giveUp) `orElse` (Right <$> isReady))
                `E.finally` (cancelWait `E.catch` gone)
        either (return . Left) (const $ Right <$> act) ev

    -- The cancel can throw, and from a finally that would replace the
    -- exception which ended the wait -- the timeout the caller is waiting
    -- to see, say.  What it reports is a registration which has already
    -- gone, and there is nothing to do about that.
    gone :: E.IOException -> IO ()
    gone _ = return ()

foreign import ccall unsafe "hsnet_ready_now"
    c_ready_now :: CSocket -> CInt -> IO CInt

-- | 'accept' which the caller can give up on.
--
--   @since 3.2.10.0
acceptWith :: SocketAddress sa => Socket -> STM a -> IO (Either a (Socket, sa))
acceptWith s giveUp = loop
  where
    -- Another waiter may take the connection first: then wait again,
    -- still under the give-up, rather than block in accept.
    loop =
        withReadable s giveUp (acceptNoWait s) >>= \case
            Left a -> return $ Left a
            Right (Just r) -> return $ Right r
            Right Nothing -> loop

-- | 'recvBuf' which the caller can give up on.
--
--   @since 3.2.10.0
recvBufWith :: Socket -> Ptr Word8 -> Int -> STM a -> IO (Either a Int)
recvBufWith s ptr nbytes giveUp =
    withReadable s giveUp $ recvBuf s ptr nbytes

-- | 'recvBufFrom' which the caller can give up on.
--
--   @since 3.2.10.0
recvBufFromWith
    :: SocketAddress sa
    => Socket -> Ptr a -> Int -> STM b -> IO (Either b (Int, sa))
recvBufFromWith s ptr nbytes giveUp =
    withReadable s giveUp $ recvBufFrom s ptr nbytes

-- | 'sendBuf' which the caller can give up on.  See 'withWritable' for
--   what is left of the stream after giving up.
--
--   @since 3.2.12.0
sendBufWith :: Socket -> Ptr Word8 -> Int -> STM a -> IO (Either a Int)
sendBufWith s ptr nbytes giveUp =
    withWritable s giveUp $ sendBuf s ptr nbytes

-- | 'sendBufTo' which the caller can give up on.
--
--   @since 3.2.12.0
sendBufToWith
    :: SocketAddress sa
    => Socket -> Ptr a -> Int -> sa -> STM b -> IO (Either b Int)
sendBufToWith s ptr nbytes sa giveUp =
    withWritable s giveUp $ sendBufTo s ptr nbytes sa

-- | 'recvBufMsg' which the caller can give up on.
--
--   @since 3.2.12.0
recvBufMsgWith
    :: SocketAddress sa
    => Socket
    -> [(Ptr Word8, Int)]
    -> Int
    -> MsgFlag
    -> STM a
    -> IO (Either a (sa, Int, [Cmsg], MsgFlag))
recvBufMsgWith s bufsizs clen flags giveUp =
    withReadable s giveUp $ recvBufMsg s bufsizs clen flags

-- | 'sendBufMsg' which the caller can give up on.
--
--   @since 3.2.12.0
sendBufMsgWith
    :: SocketAddress sa
    => Socket
    -> sa
    -> [(Ptr Word8, Int)]
    -> [Cmsg]
    -> MsgFlag
    -> STM a
    -> IO (Either a Int)
sendBufMsgWith s sa bufsizs cmsgs flags giveUp =
    withWritable s giveUp $ sendBufMsg s sa bufsizs cmsgs flags

-- | 'connect' which the caller can give up on.  A socket given up on
--   may still be connecting, so it is to be closed.
--
--   @since 3.2.12.0
connectWith :: SocketAddress sa => Socket -> sa -> STM a -> IO (Either a ())
connectWith s sa giveUp = do
    gaveUp <- atomically $ (Just <$> giveUp) `orElse` return Nothing
    case gaveUp of
        Just a -> return $ Left a
        Nothing -> connectWhenWritable s sa $ withWritable s giveUp

-- | Whether this is the error a socket operation gives once the socket has
--   been closed under it.
--
--   A caller which stops when it is told also stops when the socket it was
--   waiting on goes away, and this is how that arrives.  It is not an
--   error to report: closing the socket is how a server was stopped
--   before there was anything to tell it, and callers which do that are
--   still out there.
--
--   @since 3.2.10.0
isClosedSocketError :: E.IOException -> Bool
isClosedSocketError e =
    ioeGetErrorType e == InvalidArgument || isClosedWinsockError e

-- | Whether Winsock says the socket was closed under the call.
isClosedWinsockError :: E.IOException -> Bool
#if defined(mingw32_HOST_OS)
-- closesocket gives WSAEINTR to a call already blocked on the socket
-- and WSAENOTSOCK to one which starts afterwards.
isClosedWinsockError x = ioe_errno x `elem` map Just [wsaEINTR, wsaENOTSOCK]
#else
isClosedWinsockError _ = False
#endif

-- | Whether an exception from 'accept' is about the connection it was
--   accepting rather than about the listening socket.
--
--   The peer may reset the connection before it is accepted
--   (@ECONNABORTED@), and Linux reports a new socket's already-pending
--   network errors through @accept()@ as well; accept(2) asks for all of
--   these to be retried, like @EAGAIN@.  The connection has left the queue
--   by then, so a retry blocks for a new one rather than spinning on the
--   same failure.
--
--   Two which are not here:
--
--   * Running out of descriptors (@EMFILE@, @ENFILE@) is about the process,
--     not about one connection, and retrying immediately spins, because the
--     listening socket stays readable.  'System.IO.Error.isFullError' names it, and a
--     caller which retries it should wait first.
--
--   * @EOPNOTSUPP@ is on accept(2)'s list and is left off this one on
--     purpose: it is also what a listening socket which is not
--     'Network.Socket.Stream' answers, which is permanent, and a retry
--     would spin on it forever.
--
--   Winsock numbers its errors apart from @errno@, so on Windows a list
--   of its own is read as well.  @WSAEINTR@ is not on it: there it is
--   what @closesocket@ gives a blocked call, which 'isClosedSocketError'
--   takes.  @WSAENOBUFS@ is left off for the reason @EMFILE@ is.
--
--   @since 3.2.10.0
isTransientAcceptError :: E.IOException -> Bool
isTransientAcceptError e =
    ioeGetErrorType e == Interrupted || any is errnos || isTransientWinsockError e
  where
    -- An errno the platform does not have is Errno (-1), which would
    -- otherwise match every error carrying that.
    is (Errno n) = n /= -1 && ioe_errno e == Just n
    errnos =
        [ eCONNABORTED
        , eHOSTDOWN
        , eHOSTUNREACH
        , eNETDOWN
        , eNETUNREACH
        , eNONET
        , eNOPROTOOPT
        , ePROTO
        ]

-- | The Winsock side of 'isTransientAcceptError'.
isTransientWinsockError :: E.IOException -> Bool
#if defined(mingw32_HOST_OS)
isTransientWinsockError x = ioe_errno x `elem` map Just codes
  where
    codes =
        [ wsaECONNABORTED
        , wsaECONNRESET
        , wsaEHOSTDOWN
        , wsaEHOSTUNREACH
        , wsaENETDOWN
        , wsaENETRESET
        , wsaENETUNREACH
        , wsaENOPROTOOPT
        ]
#else
isTransientWinsockError _ = False
#endif

-- | Whether a receive on a connected datagram socket failed because an
--   earlier send of its own came back as an ICMP port unreachable.
--
--   POSIX gives it as @ECONNREFUSED@ and Winsock as @WSAECONNRESET@, so
--   the error type differs (@NoSuchThing@ and @ResourceVanished@); this
--   reads the code instead.  Only a connected socket hears it on any
--   platform.
--
--   @since 3.2.12.0
isPortUnreachableError :: E.IOException -> Bool
isPortUnreachableError e = ioe_errno e == Just portUnreachableCode

-- | What a receive gives for an ICMP port unreachable.
portUnreachableCode :: CInt
#if defined(mingw32_HOST_OS)
portUnreachableCode = wsaECONNRESET
#else
portUnreachableCode = let Errno code = eCONNREFUSED in code
#endif
