{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE PatternSynonyms #-}

module Network.Socket.Flag where

import qualified Data.Semigroup as Sem

import Network.Socket.Cbits
import Network.Socket.Imports

{-
import Network.Socket.ReadShow

import qualified Text.Read as P
-}

-- | Message flags. To combine flags, use '(<>)'.
newtype MsgFlag = MsgFlag { fromMsgFlag :: CInt }
                deriving (Show, Eq, Ord, Num, Bits)

instance Sem.Semigroup MsgFlag where
    (<>) = (.|.)

instance Monoid MsgFlag where
    mempty = MsgFlag 0

-- | Send or receive OOB(out-of-bound) data.
pattern MSG_OOB :: MsgFlag
pattern MSG_OOB = MsgFlag C_MSG_OOB

-- | Bypass routing table lookup.
pattern MSG_DONTROUTE :: MsgFlag
pattern MSG_DONTROUTE = MsgFlag C_MSG_DONTROUTE

-- | Peek at incoming message without removing it from the queue.
pattern MSG_PEEK :: MsgFlag
pattern MSG_PEEK = MsgFlag C_MSG_PEEK

-- | End of record.
pattern MSG_EOR :: MsgFlag
pattern MSG_EOR = MsgFlag C_MSG_EOR

-- | Received data is truncated. More data exist.
pattern MSG_TRUNC :: MsgFlag
pattern MSG_TRUNC = MsgFlag C_MSG_TRUNC

-- | Received control message is truncated. More control message exist.
pattern MSG_CTRUNC :: MsgFlag
pattern MSG_CTRUNC = MsgFlag C_MSG_CTRUNC

-- | Wait until the requested number of bytes have been read.
pattern MSG_WAITALL :: MsgFlag
pattern MSG_WAITALL = MsgFlag C_MSG_WAITALL

{-
msgFlagPairs :: [Pair MsgFlag String]
msgFlagPairs =
    [ (MSG_OOB, "MSG_OOB")
    , (MSG_DONTROUTE, "MSG_DONTROUTE")
    , (MSG_PEEK, "MSG_PEEK")
    , (MSG_EOR, "MSG_EOR")
    , (MSG_TRUNC, "MSG_TRUNC")
    , (MSG_CTRUNC, "MSG_CTRUNC")
    , (MSG_WAITALL, "MSG_WAITALL")
    ]
-}
