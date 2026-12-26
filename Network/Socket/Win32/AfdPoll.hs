{-# LANGUAGE RankNTypes #-}

-- | Waiting for a socket to become ready on Windows, through
--   @IOCTL_AFD_POLL@ on the AFD driver beneath Winsock, like libuv,
--   wepoll and mio.  It completes on the I/O manager's port like any
--   overlapped operation on the socket.
module Network.Socket.Win32.AfdPoll (
    afdRead,
    afdWrite,
    afdWaitBound,
    afdWaitSTM,
) where

import Control.Concurrent (ThreadId, forkIOWithUnmask, throwTo)
import Control.Concurrent.MVar (MVar, modifyMVar, newMVar)
import Control.Concurrent.STM (
    STM,
    TMVar,
    TVar,
    atomically,
    modifyTVar',
    newEmptyTMVarIO,
    newTVarIO,
    readTMVar,
    readTVar,
    readTVarIO,
    throwSTM,
    tryPutTMVar,
    writeTVar,
 )
import qualified Control.Exception as E
import Control.Monad (forM_, void, when)
import Data.Bits ((.&.), (.|.))
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.IntMap.Strict (IntMap)
import qualified Data.IntMap.Strict as IM
import Foreign.C.Types (CInt (..), CUIntPtr (..), CULong (..))
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Ptr (Ptr, castPtr, wordPtrToPtr)
import GHC.Conc (labelThread)
import qualified GHC.Event.Windows as Mgr
import System.IO.Unsafe (unsafePerformIO)

import Network.Socket.Types

-- | RECEIVE, DISCONNECT, ACCEPT, ABORT and LOCAL_CLOSE: whatever a read
--   would not block on, as POSIX readiness reports it.
afdRead :: CULong
afdRead = 0x0001 + 0x0008 + 0x0080 + 0x0010 + 0x0020

-- | SEND, CONNECT_FAIL, ABORT and LOCAL_CLOSE.
afdWrite :: CULong
afdWrite = 0x0004 + 0x0100 + 0x0010 + 0x0020

----------------------------------------------------------------

-- AFD merges the polls one thread makes on one socket: the events of a
-- later poll go to the earlier one, and the later one never completes
-- (#688).  So a socket has at most one poll at a time, made by a poller
-- thread of its own for all the threads waiting on the socket.

data Waiter = Waiter CULong (TMVar (Either E.IOException ()))

data Poller = Poller
    { pollerWaiters :: TVar (IntMap Waiter)
    , pollerIssued :: TVar CULong
    -- ^ The events of the poll in flight, 0 when there is none.
    , pollerThread :: ThreadId
    }

-- | Thrown to a poller when its poll no longer asks for the right events.
data Reissue = Reissue deriving (Show)

instance E.Exception Reissue

{-# NOINLINE pollers #-}
pollers :: MVar (IntMap Poller)
pollers = unsafePerformIO $ newMVar IM.empty

{-# NOINLINE waiterIds #-}
waiterIds :: IORef Int
waiterIds = unsafePerformIO $ newIORef 0

-- | Waiting for one of the events on the socket, as an STM action, and
--   an action giving up on the wait.
afdWaitSTM :: String -> CULong -> Socket -> IO (STM (), IO ())
afdWaitSTM name events s = withFdSocket s $ \fd -> do
    var <- newEmptyTMVarIO
    wid <- atomicModifyIORef' waiterIds $ \n -> (n + 1, n)
    let key = fromIntegral fd
        waiter = Waiter events var
    (p, reissue) <- E.mask_ $ modifyMVar pollers $ \m -> case IM.lookup key m of
        Just p -> do
            reissue <- atomically $ do
                modifyTVar' (pollerWaiters p) $ IM.insert wid waiter
                issued <- readTVar $ pollerIssued p
                return $ issued /= 0 && issued .&. events /= events
            return (m, (p, reissue))
        Nothing -> do
            ws <- newTVarIO $ IM.singleton wid waiter
            issued <- newTVarIO 0
            tid <- forkIOWithUnmask $ \unmask -> poller unmask name key fd ws issued
            labelThread tid "AFD poller"
            let p = Poller ws issued tid
            return (IM.insert key p m, (p, False))
    when reissue $ throwTo (pollerThread p) Reissue
    return (readTMVar var >>= either throwSTM return, giveUp p wid)

giveUp :: Poller -> Int -> IO ()
giveUp p wid = do
    alone <- atomically $ do
        ws <- readTVar $ pollerWaiters p
        writeTVar (pollerWaiters p) $ IM.delete wid ws
        return $ IM.member wid ws && IM.size ws == 1
    -- The last waiter has given up: stop the poll.
    when alone $ throwTo (pollerThread p) Reissue

-- | Making one poll after another for the waiters on a socket until
--   none is left.  Runs masked but for the poll itself, so that a
--   'Reissue' arrives while the poll is waited for.
poller
    :: (forall a. IO a -> IO a)
    -> String
    -> Int
    -> CSocket
    -> TVar (IntMap Waiter)
    -> TVar CULong
    -> IO ()
poller unmask name key fd ws issued = loop
  where
    loop = do
        r <- E.try step
        case r of
            Left Reissue -> loop
            Right True -> loop
            Right False -> return ()
    step = do
        mask <- atomically $ do
            m <- foldr (\(Waiter e _) acc -> e .|. acc) 0 <$> readTVar ws
            writeTVar issued m
            return m
        if mask == 0
            then modifyMVar pollers $ \m -> do
                none <- IM.null <$> readTVarIO ws
                return $ if none then (IM.delete key m, False) else (m, True)
            else do
                r <- E.try $ unmask $ pollOnce name fd mask
                atomically $ do
                    writeTVar issued 0
                    waiting <- readTVar ws
                    let wake (Waiter e v) = case r of
                            Left err -> void $ tryPutTMVar v (Left err)
                            Right got
                                | got .&. e /= 0 -> void $ tryPutTMVar v (Right ())
                                | otherwise -> return ()
                        woken (Waiter e _) = case r of
                            Left _ -> True
                            Right got -> got .&. e /= 0
                    forM_ waiting wake
                    writeTVar ws $ IM.filter (not . woken) waiting
                return True

-- | One poll for the events, answering the events reported.  An
--   asynchronous exception cancels it ('Mgr.withOverlapped').
pollOnce :: String -> CSocket -> CULong -> IO CULong
pollOnce name fd events = do
    size <- c_afd_poll_info_size
    allocaBytes (fromIntegral size) $ \info -> do
        _ <-
            Mgr.withException name $
                Mgr.withOverlapped
                    name
                    (wordPtrToPtr $ fromIntegral fd)
                    0
                    ( \ov -> do
                        rc <- c_afd_poll fd events info (castPtr ov)
                        return $
                            if rc == 0 || rc == errorIoPending
                                then Mgr.CbPending
                                else Mgr.CbError (fromIntegral rc)
                    )
                    ( \err _ ->
                        if err == 0 then Mgr.ioSuccess 0 else Mgr.ioFailed err
                    )
        c_afd_poll_events info
  where
    errorIoPending = 997

-- | Waiting for one of the events on the socket.
afdWaitBound :: String -> CULong -> Socket -> IO ()
afdWaitBound name events s = E.mask $ \restore -> do
    (wait, cancel) <- afdWaitSTM name events s
    restore (atomically wait) `E.onException` cancel

foreign import ccall unsafe "hsnet_afd_poll_info_size"
    c_afd_poll_info_size :: IO CInt
foreign import ccall unsafe "hsnet_afd_poll"
    c_afd_poll :: CSocket -> CULong -> Ptr () -> Ptr () -> IO CInt
foreign import ccall unsafe "hsnet_afd_poll_events"
    c_afd_poll_events :: Ptr () -> IO CULong
