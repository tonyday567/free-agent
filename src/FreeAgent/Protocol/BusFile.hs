{-# LANGUAGE OverloadedStrings #-}

-- | An fsnotify-based tail loop for the shared JSONL log. One drain recursion
-- owns file offsets and the supplied Agent channel.
module FreeAgent.Protocol.BusFile
  ( Flow (..),
    drainLog,
    tailLog,
  )
where

import Circuit.Category (K)
import Circuit.Parser.Framing (RowError)
import Circuit.Post (Post)
import Control.Concurrent.STM
  ( atomically,
    newEmptyTMVarIO,
    takeTMVar,
    tryPutTMVar,
  )
import Control.Monad (unless)
import Data.ByteString qualified as BS
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (UTCTime)
import FreeAgent.Agent (Agent, runAgent)
import FreeAgent.Protocol.Bus (decodeLogStrict, readSince)
import FreeAgent.Protocol.BusLog (touchLog, withLogRead)
import Numeric.Natural (Natural)
import System.Directory (doesFileExist)
import System.FSNotify (Event (..), watchDir, withManager)
import System.FilePath (takeDirectory, takeFileName)
import System.IO
  ( SeekMode (AbsoluteSeek),
    hSeek,
  )
import System.Timeout (timeout)

-- | Flow emitted by a 'tailLog' Agent: keep listening, or halt after the
-- complete drained batch has been committed.
data Flow = Continue | Halt
  deriving (Eq, Show)

-- | Decode complete JSONL lines from a byte suffix, select addressed posts at
-- or after a cursor, and return the offset after the last complete line. A
-- partial trailing line is left for a later drain.
drainLog :: Integer -> [Text] -> Natural -> BS.ByteString -> Either RowError ([(UTCTime, Post Natural [] Text Text)], Integer)
drainLog off names since bs = do
  let (ls, off') = completeLines off bs
  posts <- decodeLogStrict (T.unlines ls)
  pure (readSince posts names since, off')

completeLines :: Integer -> BS.ByteString -> ([Text], Integer)
completeLines off bs =
  case BS.elemIndexEnd 0x0A bs of
    Nothing -> ([], off)
    Just i ->
      ( T.lines (TE.decodeUtf8 (BS.take (i + 1) bs)),
        off + fromIntegral i + 1
      )

-- | Event-tail a log file and commit each drained batch of stored posts to the
-- supplied Agent, emitting its 'Flow'. The runner threads the Agent channel
-- and returns its final value on halt; the usage site chooses what that channel
-- and its effects mean.
--
-- On startup the file is scanned from the beginning; addressed posts with
-- 'stamp' greater than or equal to the supplied cursor are committed together,
-- oldest first. After catch-up, every fsnotify or poll drain likewise presents
-- its complete addressed batch in one commit. A live singleton is therefore a
-- batch of one, not a separate delivery path.
--
-- Only the poll loop drains. The fsnotify watcher merely signals, so offset and
-- Agent state advance in one thread without a separate lock or mutable cell.
-- Each drain closes the read handle before committing the Agent, whose effects
-- may append to the same log. A partial trailing line waits for the next drain.
tailLog ::
  -- | Path to @log.jsonl@.
  FilePath ->
  -- | Subscribed names.
  [Text] ->
  -- | Starting cursor.
  Natural ->
  -- | Agent committed for one drained batch; emitting 'Halt' stops the runner.
  Agent (K IO) s [(UTCTime, Post Natural [] Text Text)] Flow ->
  -- | Initial Agent channel.
  s ->
  IO s
tailLog path names startCursor agent initial = do
  exists <- doesFileExist path
  unless exists $ touchLog path
  (off0, state0, halted0) <- drainFrom 0 initial startCursor
  if halted0
    then pure state0
    else do
      let logName = takeFileName path
          dir = takeDirectory path
      withManager $ \mgr -> do
        signal <- newEmptyTMVarIO
        _ <- watchDir mgr dir (\ev -> takeFileName (eventPath ev) == logName) $ \_ -> do
          _ <- atomically (tryPutTMVar signal ())
          pure ()
        -- Close the registration gap by offset; the watcher only signals.
        (off1, state1, halted1) <- drainFrom off0 state0 0
        pollLoop off1 state1 halted1 signal
  where
    -- FSEvents on macOS does not reliably fire on append, so the timeout
    -- fallback ensures delivery within ~1 s.
    pollLoop off state halted signal =
      if halted
        then pure state
        else do
          _ <- timeout 1_000_000 (atomically (takeTMVar signal))
          (off', state', halted') <- drainFrom off state 0
          pollLoop off' state' halted' signal

    drainFrom off state since = do
      bs <- readSuffix off
      (posts, off') <-
        either
          (ioError . userError . malformedSuffix off)
          pure
          (drainLog off names since bs)
      (next, halted) <- deliver state posts
      pure (off', next, halted)

    malformedSuffix off errors =
      "FreeAgent.Protocol.BusFile: "
        <> path
        <> ": malformed appended JSONL row(s) "
        <> show errors
        <> "; row/character offsets are relative to the suffix beginning at byte "
        <> show off

    -- Present each complete drained batch oldest first. An empty drain does
    -- not commit the Agent.
    deliver state [] = pure (state, False)
    deliver state ps = do
      (next, flow) <- runAgent agent (state, ps)
      pure (next, flow == Halt)

    readSuffix off = withLogRead path $ \h -> do
      hSeek h AbsoluteSeek off
      BS.hGetContents h
