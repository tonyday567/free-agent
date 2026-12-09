-- | Effectful following of a shared committed log. File notifications are only
-- wake-ups for external writers; the shared stamper owns decoding and history.
module FreeAgent.Protocol.BusFile
  ( Flow (..),
    tailLog,
  )
where

import Circuit.Category (K)
import Circuit.Post (nextStamp)
import Circuit.Post.Bus (BPost')
import Control.Applicative ((<|>))
import Control.Concurrent.STM
  ( atomically,
    newEmptyTMVarIO,
    takeTMVar,
    tryPutTMVar,
  )
import Data.Text (Text)
import FreeAgent.Agent (Agent, runAgent)
import FreeAgent.Protocol.Bus (readSince, stamperGraph, stamperPosts)
import FreeAgent.Protocol.BusLog (SharedLog, logChanged, sharedPath, sharedSnapshot, syncShared)
import Numeric.Natural (Natural)
import System.FSNotify (Event (..), watchDir, withManager)
import System.FilePath (takeDirectory, takeFileName)
import System.Timeout (timeout)

data Flow = Continue | Halt
  deriving (Eq, Show)

tailLog ::
  SharedLog ->
  [Text] ->
  Natural ->
  Agent (K IO) s [BPost'] Flow ->
  s ->
  IO s
tailLog shared names startCursor agent initial = do
  let path = sharedPath shared
      logName = takeFileName path
      dir = takeDirectory path
  withManager $ \mgr -> do
    signal <- newEmptyTMVarIO
    _ <- watchDir mgr dir (\ev -> takeFileName (eventPath ev) == logName) $ \_ -> do
      _ <- atomically (tryPutTMVar signal ())
      pure ()
    follow startCursor initial signal
  where
    follow cursor state signal = do
      (stamper, version) <- sharedSnapshot shared
      let tip = nextStamp (stamperGraph stamper)
      if tip > cursor
        then do
          let posts = readSince (stamperPosts stamper) names cursor
          (next, halted) <- deliver state posts
          if halted
            then pure next
            else follow tip next signal
        else do
          _ <-
            timeout 1_000_000 $
              atomically (logChanged shared version <|> takeTMVar signal)
          syncShared shared
          follow cursor state signal

    deliver state [] = pure (state, False)
    deliver state posts = do
      (next, flow) <- runAgent agent (state, posts)
      pure (next, flow == Halt)
