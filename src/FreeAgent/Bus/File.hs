-- | Effectful following of an explicit committed log. File notifications are
-- wake-ups for external writers; the 'Stamper' owns decoding and history.
module FreeAgent.Bus.File
  ( Flow (..),
    tailLog,
  )
where

import Circuit.Category (K)
import Circuit.Post (nextStamp)
import Control.Applicative ((<|>))
import Control.Concurrent.STM
  ( atomically,
    newEmptyTMVarIO,
    takeTMVar,
    tryPutTMVar,
  )
import Data.Text (Text)
import Data.Time (UTCTime)
import FreeAgent.Agent (Agent, runAgent)
import FreeAgent.Bus (BPost', Stamper, readSince, stamperGraph)
import FreeAgent.Bus.Log (logPath, syncLog)
import Numeric.Natural (Natural)
import System.FSNotify (Event (..), watchDir, withManager)
import System.FilePath (takeDirectory, takeFileName)
import System.Timeout (timeout)

data Flow = Continue | Halt
  deriving (Eq, Show)

tailLog ::
  FilePath ->
  [Text] ->
  Natural ->
  Agent (K IO) (s, Stamper UTCTime) [BPost'] Flow ->
  (s, Stamper UTCTime) ->
  IO (s, Stamper UTCTime)
tailLog root names startCursor agent initial = do
  let path = logPath root
      logName = takeFileName path
      dir = takeDirectory path
  withManager $ \mgr -> do
    signal <- newEmptyTMVarIO
    _ <- watchDir mgr dir (\ev -> takeFileName (eventPath ev) == logName) $ \_ -> do
      _ <- atomically (tryPutTMVar signal ())
      pure ()
    follow startCursor initial signal
  where
    follow cursor state@(_, stamper) signal = do
      let tip = nextStamp (stamperGraph stamper)
      if tip > cursor
        then do
          let posts = readSince stamper names cursor
          (next, halted) <- deliver state posts
          if halted
            then pure next
            else follow tip next signal
        else do
          _ <- timeout 1_000_000 (atomically (takeTMVar signal <|> pure ()))
          synced <- syncLog root stamper
          follow cursor (fst state, synced) signal

    deliver state [] = pure (state, False)
    deliver state posts = do
      (next, flow) <- runAgent agent (state, posts)
      pure (next, flow == Halt)
