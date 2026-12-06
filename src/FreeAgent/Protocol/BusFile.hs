{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

-- | Out-of-process bus helpers: file cursors and an fsnotify-based tail
-- loop. Used by the long-running agent executables that watch the JSONL log
-- directly; this module owns file waiting and incremental reads.
module FreeAgent.Protocol.BusFile
  ( -- * Cursor and transaction files
    cursorPath,
    readCursor,
    readCursorAll,
    writeCursor,
    transactionPath,
    readTransaction,
    writeTransaction,
    recoverTransaction,

    -- * Attached-human markers
    Human (..),
    humanPath,
    readHuman,
    writeHuman,
    attachHuman,
    removeHuman,
    humanNames,

    -- * Event-tail loop
    Flow (..),
    tailLog,
  )
where

import Circuit.Category (K)
import Circuit.Parser.Json (Json (..), decodeJson, encodeJson)
import Circuit.Post (Post, stamp)
import Control.Concurrent.STM
  ( atomically,
    newEmptyTMVarIO,
    takeTMVar,
    tryPutTMVar,
  )
import Control.Monad (unless)
import Data.ByteString qualified as BS
import Data.List (isPrefixOf, sort)
import Data.Scientific (floatingOrInteger)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.IO qualified as TIO
import Data.Time (UTCTime, getCurrentTime)
import Data.Time.Format.ISO8601 (iso8601ParseM, iso8601Show)
import FreeAgent.Agent (Agent, runAgent)
import FreeAgent.Protocol.Bus (decodeLogStrict, readFileStrict, readLogStrict, readSince, touchLog, withLogRead)
import Numeric.Natural (Natural)
import System.Directory (doesFileExist, listDirectory, removeFile)
import System.FSNotify (Event (..), watchDir, withManager)
import System.FilePath (takeDirectory, takeFileName, (</>))
import System.IO
  ( SeekMode (AbsoluteSeek),
    hSeek,
  )
import System.Timeout (timeout)
import Text.Read (readMaybe)

-- | Flow emitted by a 'tailLog' Agent: keep listening, or halt after the
-- complete drained batch has been committed.
data Flow = Continue | Halt
  deriving (Eq, Show)

-- | Path to the cursor file for an agent.
--
-- The cursor stores the next 'postId' the agent should process, so restarts
-- catch up without re-reading the whole log. Two readings of a missing
-- cursor exist, both honest:
--
--   * the mail view ('readCursorAll') — the name has seen nothing, so
--     everything addressed to it is unread;
--   * the cold-boot view ('readCursor') — a seat starts at the log tip and
--     does not answer the past.
cursorPath :: FilePath -> Text -> FilePath
cursorPath root name = root </> (".cursor-" <> T.unpack name)

-- | Read the cursor for an agent. If no cursor file exists, defaults to the
-- latest post id + 1 in the bus log so the agent skips history on cold boot.
-- Returns 0 only when the log itself is absent or empty.
readCursor :: FilePath -> Text -> IO Natural
readCursor root name = do
  let path = cursorPath root name
  exists <- doesFileExist path
  if not exists
    then latestStamp root
    else readCursorAll root name

-- | The mail view of 'readCursor': a missing cursor means the name has seen
-- nothing, so everything addressed to it is unread. Inbox and read use this;
-- seats use 'readCursor', whose cold-boot default skips history.
readCursorAll :: FilePath -> Text -> IO Natural
readCursorAll root name = do
  let path = cursorPath root name
  exists <- doesFileExist path
  if not exists
    then pure 0
    else do
      txt <- readFileStrict path
      pure $ maybe 0 fromIntegral (readMaybe @Integer (T.unpack (T.strip txt)))

-- | Return the id that would follow the last post in the log (i.e. the
-- post count), or 0 if the log doesn't exist or is empty. Used as the
-- default cursor on cold boot so the agent only processes new posts.
latestStamp :: FilePath -> IO Natural
latestStamp root = do
  let logPath = root </> "log.jsonl"
  logExists <- doesFileExist logPath
  if not logExists
    then pure 0
    else do
      posts <- readLogStrict logPath
      pure $ case posts of
        [] -> 0
        _ -> stamp (snd (last posts)) + 1

-- | Persist the cursor for an agent. Writes @stamp + 1@ so the next wake
-- starts after the post just processed.
writeCursor :: FilePath -> Text -> Natural -> IO ()
writeCursor root name pid =
  TIO.writeFile (cursorPath root name) (T.pack (show pid))

-- | Path to a seat's completed-turn marker. Its value is the cursor that the
-- completed batch authorises. It is recovery evidence, not a decision ledger.
transactionPath :: FilePath -> Text -> FilePath
transactionPath root name = root </> (".transaction-" <> T.unpack name)

-- | Read the cursor authorised by the last completed agent turn.
readTransaction :: FilePath -> Text -> IO (Maybe Natural)
readTransaction root name = do
  let path = transactionPath root name
  exists <- doesFileExist path
  if not exists
    then pure Nothing
    else do
      txt <- readFileStrict path
      pure $ fromIntegral <$> readMaybe @Integer (T.unpack (T.strip txt))

-- | Mark a batch complete before advancing its cursor. The marker remains as
-- the last completed-turn boundary; a later batch overwrites it on completion.
writeTransaction :: FilePath -> Text -> Natural -> IO ()
writeTransaction root name pid =
  TIO.writeFile (transactionPath root name) (T.pack (show pid))

-- | Finish the cursor half of a completed transaction after a crash. A marker
-- ahead of the cursor proves the turn completed, so recovery advances without
-- invoking the agent again. A missing or older marker authorises no skip. The
-- caller owns file reads and the optional write.
recoverTransaction :: Maybe Natural -> Maybe Natural -> Maybe Natural
recoverTransaction completed current = do
  pid <- completed
  case current of
    Nothing -> Just pid
    Just cursor
      | pid > cursor -> Just pid
      | otherwise -> Nothing

-- ---------------------------------------------------------------------------
-- Attached-human markers
-- ---------------------------------------------------------------------------

-- | The record that 'humanName' is the human attached to 'humanRoot': one
-- per-root marker file, @.human-NAME@.
--
-- It is evidence and never authority. Delivery and status never read it, so a
-- marker cannot change what either does;
-- it exists so a reader can tell a person's name from a seat's. It owns no
-- state the cursor does not already own: 'humanCursor' is the value read
-- from @.cursor-NAME@ when the marker was written, never a second cursor.
data Human = Human
  { humanRoot :: FilePath,
    humanName :: Text,
    humanAttachedAt :: UTCTime,
    humanCursor :: Natural
  }
  deriving (Eq, Show)

-- | Path to the attached-human marker for a name.
humanPath :: FilePath -> Text -> FilePath
humanPath root name = root </> (".human-" <> T.unpack name)

-- | The marker as one line of JSON: @root@, @name@, @attached_at@, @cursor@.
encodeHuman :: Human -> Text
encodeHuman h =
  TE.decodeUtf8 . encodeJson $
    JObject
      [ ("root", JString (T.pack (humanRoot h))),
        ("name", JString (humanName h)),
        ("attached_at", JString (T.pack (iso8601Show (humanAttachedAt h)))),
        ("cursor", JNumber (fromIntegral (humanCursor h)))
      ]

-- | Parse a marker written by 'writeHuman'. A hand-edited or truncated
-- marker is 'Nothing' rather than a partial record.
decodeHuman :: Text -> Maybe Human
decodeHuman txt = case decodeJson (TE.encodeUtf8 txt) of
  Right (JObject ps) -> do
    root <- strField "root" ps
    name <- strField "name" ps
    at <- strField "attached_at" ps >>= iso8601ParseM . T.unpack
    cursor <- numField "cursor" ps
    pure (Human (T.unpack root) name at cursor)
  _ -> Nothing
  where
    strField k ps = case [v | (k', JString v) <- ps, k' == k] of
      (v : _) -> Just v
      [] -> Nothing
    numField k ps = case [v | (k', JNumber v) <- ps, k' == k] of
      (v : _) -> either (const Nothing) (Just . fromIntegral) (floatingOrInteger @Double @Integer v)
      [] -> Nothing

-- | Read the attached-human marker for a name, if there is one.
readHuman :: FilePath -> Text -> IO (Maybe Human)
readHuman root name = do
  let path = humanPath root name
  exists <- doesFileExist path
  if not exists then pure Nothing else decodeHuman <$> readFileStrict path

-- | Write the attached-human marker.
writeHuman :: Human -> IO ()
writeHuman h =
  TIO.writeFile (humanPath (humanRoot h) (humanName h)) (encodeHuman h <> "\n")

-- | Remove the attached-human marker; 'True' when there was one to remove.
removeHuman :: FilePath -> Text -> IO Bool
removeHuman root name = do
  let path = humanPath root name
  exists <- doesFileExist path
  if exists then removeFile path >> pure True else pure False

-- | Every name attached to this root, sorted. A directory scan, so it is
-- evidence of what is on disk right now, not of what was attached earlier.
humanNames :: FilePath -> IO [Text]
humanNames root = do
  entries <- listDirectory root
  pure (sort [T.pack (drop (length humanPrefix) e) | e <- entries, humanPrefix `isPrefixOf` e])
  where
    humanPrefix = ".human-"

-- | Stamp the marker for a name now, reading the cursor it records from the
-- name's own cursor file.
attachHuman :: FilePath -> Text -> IO Human
attachHuman root name = do
  cursor <- readCursor root name
  at <- getCurrentTime
  let h = Human {humanRoot = root, humanName = name, humanAttachedAt = at, humanCursor = cursor}
  writeHuman h
  pure h

-- | Event-tail a log file and commit each drained batch of stored posts to the
-- supplied Agent, emitting its 'Flow'. The runner threads the Agent channel;
-- the usage site chooses what that channel and its effects mean.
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
  IO ()
tailLog path names startCursor agent initial = do
  exists <- doesFileExist path
  unless exists $ touchLog path
  (off0, state0, halted0) <- drainFrom 0 initial startCursor
  if halted0
    then pure ()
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
        then pure ()
        else do
          _ <- timeout 1_000_000 (atomically (takeTMVar signal))
          (off', state', halted') <- drainFrom off state 0
          pollLoop off' state' halted' signal

    drainFrom off state since = do
      (ls, off') <- readCompleteLines off
      posts <-
        either
          (ioError . userError . malformedSuffix off)
          pure
          (decodeLogStrict (T.unlines ls))
      (next, halted) <- deliver state (readSince posts names since)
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

    readCompleteLines off = withLogRead path $ \h -> do
      hSeek h AbsoluteSeek off
      bs <- BS.hGetContents h
      pure (completeLines off bs)

    -- Lines up to the last newline are complete; the byte offset advances
    -- past it. Anything after the last newline is a writer mid-append and
    -- waits for the next drain.
    completeLines off bs =
      case BS.elemIndexEnd 0x0A bs of
        Nothing -> ([], off)
        Just i ->
          ( T.lines (TE.decodeUtf8 (BS.take (i + 1) bs)),
            off + fromIntegral i + 1
          )
