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

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (MVar, modifyMVar, modifyMVar_, newMVar)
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
import Foreign.Ptr (Ptr, castPtr, nullPtr, wordPtrToPtr)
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
    , pollerCancel :: MVar Cancel
    }

-- | Whether the poll is to be cancelled, and its OVERLAPPED while it is
--   in flight.  The poller cancels with @CancelIoEx@ itself: GHC's
--   cancelling waits on the socket handle and can hang there.
data Cancel = Cancel Bool (Ptr ())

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
            cv <- newMVar $ Cancel False nullPtr
            let p = Poller ws issued cv
            -- No one else knows this thread: nothing throws to it.
            tid <- forkIO $ poller name key fd p
            labelThread tid "AFD poller"
            return (IM.insert key p m, (p, False))
    when reissue $ cancelPoll fd p
    return (readTMVar var >>= either throwSTM return, giveUp fd p wid)

-- | Making the poll in flight, or the next one, stop.
cancelPoll :: CSocket -> Poller -> IO ()
cancelPoll fd p = modifyMVar_ (pollerCancel p) $ \(Cancel _ ov) -> do
    when (ov /= nullPtr) $ void $ c_CancelIoEx (wordPtrToPtr $ fromIntegral fd) ov
    return $ Cancel True ov

giveUp :: CSocket -> Poller -> Int -> IO ()
giveUp fd p wid = do
    alone <- atomically $ do
        ws <- readTVar $ pollerWaiters p
        writeTVar (pollerWaiters p) $ IM.delete wid ws
        return $ IM.member wid ws && IM.size ws == 1
    -- The last waiter has given up: stop the poll.
    when alone $ cancelPoll fd p

-- | Making one poll after another for the waiters on a socket until
--   none is left.
poller :: String -> Int -> CSocket -> Poller -> IO ()
poller name key fd (Poller ws issued cv) = loop `E.onException` cleanup
  where
    -- Killed after all: wake the waiters with an error and leave the
    -- table, so that the next waiter starts a new poller.
    cleanup = modifyMVar_ pollers $ \m -> do
        atomically $ do
            waiting <- readTVar ws
            forM_ waiting $ \(Waiter _ v) -> void $ tryPutTMVar v (Left stopped)
            writeTVar ws IM.empty
            writeTVar issued 0
        return $ case IM.lookup key m of
            Just q | pollerWaiters q == ws -> IM.delete key m
            _ -> m
    stopped = userError $ name ++ ": the AFD poller stopped"
    loop = do
        again <- step
        when again loop
    step = do
        modifyMVar_ cv $ \_ -> return $ Cancel False nullPtr
        mask <- atomically $ do
            m <- foldr (\(Waiter e _) acc -> e .|. acc) 0 <$> readTVar ws
            writeTVar issued m
            return m
        if mask == 0
            then modifyMVar pollers $ \m -> do
                none <- IM.null <$> readTVarIO ws
                return $ if none then (IM.delete key m, False) else (m, True)
            else do
                r <- E.try $ pollOnce name fd mask cv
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

-- | One poll for the events, answering the events reported, or 0 when
--   it is cancelled.
pollOnce :: String -> CSocket -> CULong -> MVar Cancel -> IO CULong
pollOnce name fd events cv = do
    size <- c_afd_poll_info_size
    allocaBytes (fromIntegral size) $ \info -> do
        n <-
            Mgr.withException name $
                Mgr.withOverlapped
                    name
                    (wordPtrToPtr $ fromIntegral fd)
                    0
                    ( \ov -> do
                        rc <- c_afd_poll fd events info (castPtr ov)
                        when (rc == errorIoPending) $
                            modifyMVar_ cv $ \(Cancel wanted _) -> do
                                when wanted $ void $ c_CancelIoEx h (castPtr ov)
                                return $ Cancel wanted (castPtr ov)
                        return $
                            if rc == 0 || rc == errorIoPending
                                then Mgr.CbPending
                                else Mgr.CbError (fromIntegral rc)
                    )
                    -- Cancelled: ERROR_OPERATION_ABORTED (GHC 9.14.2 and
                    -- later) or STATUS_CANCELLED (GHC 9.12).
                    ( \err _ -> case err of
                        0 -> Mgr.ioSuccess 1
                        995 -> Mgr.ioSuccess 0
                        0xC0000120 -> Mgr.ioSuccess 0
                        _ -> Mgr.ioFailed err
                    )
                    `E.finally` modifyMVar_ cv (\(Cancel w _) -> return $ Cancel w nullPtr)
        if n == 0 then return 0 else c_afd_poll_events info
  where
    h = wordPtrToPtr $ fromIntegral fd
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
foreign import ccall unsafe "windows.h CancelIoEx"
    c_CancelIoEx :: Ptr () -> Ptr () -> IO Bool
foreign import ccall unsafe "hsnet_afd_poll_events"
    c_afd_poll_events :: Ptr () -> IO CULong
