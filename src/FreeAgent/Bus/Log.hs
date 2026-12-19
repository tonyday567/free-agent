{-# LANGUAGE OverloadedStrings #-}

-- | JSONL effects for explicit committed-log state. A cold runner loads the
-- log once; commits and followers carry the resulting 'Stamper' and read only
-- external bytes after its recorded offset.
module FreeAgent.Bus.Log
  ( loadLog,
    commitPost,
    commitPosts,
    syncLog,
    syncLogPoll,
    logPath,
    withBusLock,
    LogLockTimeout (..),
    readLogStrict,
    readFileStrict,
  )
where

import Circuit.Category (K (..))
import Circuit.Channel (Step (..))
import Control.Concurrent (threadDelay)
import Control.Exception (Exception, displayException, throwIO, try)
import Control.Monad (foldM, unless, when)
import Data.ByteString qualified as BS
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (UTCTime (..), getCurrentTime)
import FreeAgent.Bus
import GHC.Clock (getMonotonicTimeNSec)
import System.Directory (createDirectoryIfMissing, doesFileExist, getFileSize)
import System.FileLock (SharedExclusive (Exclusive), withTryFileLock)
import System.FilePath ((<.>), (</>))
import System.IO (IOMode (AppendMode, ReadMode), SeekMode (AbsoluteSeek), hFileSize, hSeek, withFile)

loadLog :: FilePath -> IO (Stamper UTCTime)
loadLog root = withStamperLock root $ \path -> do
  bytes <- BS.readFile path
  either (stamperError path) pure (loadStamper bytes)

commitPost :: FilePath -> Step (,) (,) (Stamper UTCTime) (Stamper UTCTime) (K IO) OBusPost BPost'
commitPost root = Step $ K $ commitFile root

commitPosts :: FilePath -> Step (,) (,) (Stamper UTCTime) (Stamper UTCTime) (K IO) [OBusPost] ()
commitPosts root = Step $ K $ \(state, posts) ->
  (,()) <$> foldM (\current open -> fst <$> commitFile root (current, open)) state posts

-- | Incremental sync for followers. An unchanged log needs no lock at all;
-- when bytes have appeared the log lock is taken as usual. A poll that
-- cannot get the lock keeps its prior view and retries on the next poll
-- instead of killing the seat.
syncLogPoll :: FilePath -> Stamper UTCTime -> IO (Stamper UTCTime)
syncLogPoll root state = do
  changed <- logChanged (logPath root) state
  if not changed
    then pure state
    else do
      settled <- tryJustLockTimeout (withStamperLock root (\path -> syncLocked path state))
      case settled of
        Just next -> pure next
        Nothing -> pure state

syncLog :: FilePath -> Stamper UTCTime -> IO (Stamper UTCTime)
syncLog root state = do
  changed <- logChanged (logPath root) state
  if changed
    then withStamperLock root (\path -> syncLocked path state)
    else pure state

-- | Has the committed log grown past the recorded offset? Reading the file
-- size needs no lock; only an actual append goes through the exclusive lock.
logChanged :: FilePath -> Stamper UTCTime -> IO Bool
logChanged path state = do
  exists <- doesFileExist path
  if not exists
    then pure True
    else do
      size <- getFileSize path
      pure (fromIntegral size /= stamperOffset state)

logPath :: FilePath -> FilePath
logPath root = root </> "log.jsonl"

withBusLock :: FilePath -> IO a -> IO a
withBusLock root = withLogLock (logPath root <.> "lock")

commitFile :: FilePath -> (Stamper UTCTime, OBusPost) -> IO (Stamper UTCTime, BPost')
commitFile root (state, open) = withStamperLock root $ \path -> do
  synced <- syncLocked path state
  now <- getCurrentTime
  let ts = UTCTime (utctDay now) (fromIntegral (floor (utctDayTime now) :: Integer))
  case commitStamper ts (synced, open) of
    Left err -> stamperError path err
    Right (next, stored) -> do
      let bytes = TE.encodeUtf8 (encodeRow stored <> "\n")
          committed = next {stamperOffset = stamperOffset next + fromIntegral (BS.length bytes)}
      withFile path AppendMode $ \h -> BS.hPut h bytes
      pure (committed, stored)

syncLocked :: FilePath -> Stamper UTCTime -> IO (Stamper UTCTime)
syncLocked path state = do
  bytes <- readTail path (stamperOffset state)
  either (stamperError path) pure (syncStamper bytes state)

withStamperLock :: FilePath -> (FilePath -> IO a) -> IO a
withStamperLock root action = do
  createDirectoryIfMissing True root
  let path = logPath root
  withLogLock (path <.> "lock") $ do
    exists <- doesFileExist path
    unless exists $ withFile path AppendMode (\_ -> pure ())
    action path

readTail :: FilePath -> Integer -> IO BS.ByteString
readTail path offset = withFile path ReadMode $ \h -> do
  size <- hFileSize h
  when (size < offset) $
    ioError (userError ("FreeAgent.Bus.Log: log shrank from " <> show offset <> " to " <> show size <> " bytes"))
  hSeek h AbsoluteSeek offset
  let remaining = size - offset
  bytes <- BS.hGet h (fromIntegral remaining)
  when (fromIntegral (BS.length bytes) /= remaining) $
    ioError (userError "FreeAgent.Bus.Log: short incremental read")
  pure bytes

stamperError :: FilePath -> StamperError -> IO a
stamperError path = ioError . userError . render
  where
    render = \case
      BadLog err -> formatDecodeErrors path err
      DuplicateStamp identity -> "FreeAgent.Bus.Log: duplicate post stamp " <> show identity <> " in " <> path
      InvalidCommit _ -> "FreeAgent.Bus.Log: invalid forward provenance"

newtype LogLockTimeout = LogLockTimeout FilePath
  deriving (Show)

instance Exception LogLockTimeout where
  displayException (LogLockTimeout lockPath) =
    "FreeAgent.Bus.Log: could not acquire "
      <> lockPath
      <> " within 10s; lock holder stuck?"

lockTimeoutMicros :: Word
lockTimeoutMicros = 10_000_000

tryJustLockTimeout :: IO a -> IO (Maybe a)
tryJustLockTimeout action = do
  outcome <- try @LogLockTimeout action
  pure (either (const Nothing) Just outcome)

withLogLock :: FilePath -> IO a -> IO a
withLogLock lockPath act = do
  start <- getMonotonicTimeNSec
  loop start 1_000
  where
    loop start delay = do
      m <- withTryFileLock lockPath Exclusive (\_lock -> act)
      case m of
        Just r -> pure r
        Nothing -> do
          now <- getMonotonicTimeNSec
          let elapsedMicros = fromIntegral ((now - start) `div` 1_000) :: Word
          if elapsedMicros >= lockTimeoutMicros
            then throwIO (LogLockTimeout lockPath)
            else do
              let waitMicros = min delay (lockTimeoutMicros - elapsedMicros)
              threadDelay (fromIntegral waitMicros)
              loop start (min 50_000 (delay * 2))

readFileStrict :: FilePath -> IO Text
readFileStrict path = TE.decodeUtf8 <$> BS.readFile path

readLogStrict :: FilePath -> IO [BPost']
readLogStrict path = do
  content <- readFileStrict path
  either (ioError . userError . formatDecodeErrors path) pure (decodeLogStrict content)

formatDecodeErrors :: FilePath -> RowError -> String
formatDecodeErrors path (RowError row offset reason) =
  "FreeAgent.Bus.Log: "
    <> path
    <> ": malformed JSONL row; decode failed at row "
    <> show row
    <> ", character offset "
    <> show offset
    <> ": "
    <> T.unpack reason
