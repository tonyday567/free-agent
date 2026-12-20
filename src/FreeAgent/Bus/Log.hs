{-# LANGUAGE OverloadedStrings #-}

-- | JSONL effects for explicit committed-log state. A cold runner loads the
-- log once; commits and followers carry the resulting 'Stamper' and read only
-- external bytes after its recorded offset.
--
-- The pure 'Stamper' transitions live in "FreeAgent.Bus"; this module keeps the
-- storage kernel: a pure commit/offset plan, a pure lock-retry decision, and
-- explicit legs for lock acquire/release, clock, file read/touch/append and
-- waiting. The lock handle lifecycle is visible as
-- @Nothing -> Just handle -> Nothing@ through 'LogLockChannel'.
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
    LogLegs (..),
    ioLogLegs,
    LogLockChannel (..),
    logLockClosed,
    acquireLogLock,
    releaseLogLock,
    LogLockDecision (..),
    logLockDecision,
    LogCommit (..),
    planLogCommit,
    acquireLogLockLegs,
    releaseLogLockLegs,
    withLogLockLegs,
    withStamperLockLegs,
    loadLogWith,
    commitFileWith,
    syncLogWith,
    logChangedWith,
    logLockTimeoutMicros,
  )
where

import Circuit.Category (K (..))
import Circuit.Channel (Step (..))
import Control.Concurrent (threadDelay)
import Control.Exception (Exception, bracket, displayException, throwIO, try)
import Control.Monad (foldM, unless, when)
import Data.ByteString qualified as BS
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (UTCTime (..), getCurrentTime)
import Data.Word (Word64)
import FreeAgent.Bus
import GHC.Clock (getMonotonicTimeNSec)
import System.Directory (createDirectoryIfMissing, doesFileExist, getFileSize)
import System.FileLock (FileLock, SharedExclusive (Exclusive), tryLockFile, unlockFile)
import System.FilePath ((<.>), (</>))
import System.IO (IOMode (AppendMode, ReadMode), SeekMode (AbsoluteSeek), hFileSize, hSeek, withFile)

-- ---------------------------------------------------------------------------
-- Pure lock-retry decision and visible lock-handle lifecycle
-- ---------------------------------------------------------------------------

-- | Retry decision after one failed lock attempt. The delay grows from 1 ms to
-- 50 ms and is clipped to the remaining 10 s budget from a monotonic start.
data LogLockDecision
  = LogWait Word Word
  | LogTimedOut
  deriving (Eq, Show)

logLockTimeoutMicros :: Word
logLockTimeoutMicros = 10_000_000

logLockDecision :: Word64 -> Word -> Word64 -> LogLockDecision
logLockDecision startNs delay nowNs =
  let elapsedMicros = fromIntegral ((nowNs - startNs) `div` 1_000) :: Word
   in if elapsedMicros >= logLockTimeoutMicros
        then LogTimedOut
        else LogWait (min delay (logLockTimeoutMicros - elapsedMicros)) (min 50_000 (delay * 2))

-- | Visible lock-handle lifecycle state.
newtype LogLockChannel h = LogLockChannel
  { logLockHandle :: Maybe h
  }
  deriving (Eq, Show)

logLockClosed :: LogLockChannel h
logLockClosed = LogLockChannel Nothing

acquireLogLock :: h -> LogLockChannel h -> LogLockChannel h
acquireLogLock handle channel = channel {logLockHandle = Just handle}

-- | Clear the visible handle before the runner release effect runs.
releaseLogLock :: LogLockChannel h -> (Maybe h, LogLockChannel h)
releaseLogLock channel = (logLockHandle channel, channel {logLockHandle = Nothing})

-- ---------------------------------------------------------------------------
-- Explicit effect legs
-- ---------------------------------------------------------------------------

-- | Storage-kernel effect seams. Production supplies 'ioLogLegs'; pure
-- witnesses substitute scripted legs over an in-memory file, clock and lock.
data LogLegs m h = LogLegs
  { logCreateDirectory :: FilePath -> m (),
    logTryLock :: FilePath -> m (Maybe h),
    logUnlock :: h -> m (),
    logMonotonicNanos :: m Word64,
    logDelayMicros :: Word -> m (),
    logClock :: m UTCTime,
    logFileExists :: FilePath -> m Bool,
    logFileSize :: FilePath -> m Integer,
    logReadFile :: FilePath -> m BS.ByteString,
    logReadFrom :: FilePath -> Integer -> m BS.ByteString,
    logTouchFile :: FilePath -> m (),
    logAppendFile :: FilePath -> BS.ByteString -> m ()
  }

ioLogLegs :: LogLegs IO FileLock
ioLogLegs =
  LogLegs
    { logCreateDirectory = createDirectoryIfMissing True,
      logTryLock = \path -> tryLockFile path Exclusive,
      logUnlock = unlockFile,
      logMonotonicNanos = getMonotonicTimeNSec,
      logDelayMicros = threadDelay . fromIntegral,
      logClock = getCurrentTime,
      logFileExists = doesFileExist,
      logFileSize = getFileSize,
      logReadFile = BS.readFile,
      logReadFrom = readTail,
      logTouchFile = \path -> withFile path AppendMode (\_ -> pure ()),
      logAppendFile = \path bytes -> withFile path AppendMode (\h -> BS.hPut h bytes)
    }

-- ---------------------------------------------------------------------------
-- Pure commit plan
-- ---------------------------------------------------------------------------

-- | Pure result of one locked commit step: the synced/committed stamper with
-- its offset advanced by the exact encoded row bytes, the stored post, and the
-- append bytes.
data LogCommit = LogCommit
  { logCommittedStamper :: Stamper UTCTime,
    logCommittedPost :: BPost',
    logCommittedBytes :: BS.ByteString
  }
  deriving (Eq, Show)

planLogCommit :: UTCTime -> Stamper UTCTime -> BS.ByteString -> OBusPost -> Either StamperError LogCommit
planLogCommit now state tailBytes open = do
  synced <- syncStamper tailBytes state
  let ts = UTCTime (utctDay now) (fromIntegral (floor (utctDayTime now) :: Integer))
  (next, stored) <- commitStamper ts (synced, open)
  let bytes = TE.encodeUtf8 (encodeRow stored <> "\n")
      committed = next {stamperOffset = stamperOffset next + fromIntegral (BS.length bytes)}
  pure (LogCommit committed stored bytes)

-- ---------------------------------------------------------------------------
-- Lock and file runners
-- ---------------------------------------------------------------------------

acquireLogLockLegs :: (Monad m) => LogLegs m h -> FilePath -> m (Either LogLockTimeout (LogLockChannel h))
acquireLogLockLegs legs lockPath = do
  start <- logMonotonicNanos legs
  loop start 1_000
  where
    loop start delay = do
      mhandle <- logTryLock legs lockPath
      case mhandle of
        Just handle -> pure (Right (acquireLogLock handle logLockClosed))
        Nothing -> do
          now <- logMonotonicNanos legs
          case logLockDecision start delay now of
            LogWait waitMicros nextDelay -> do
              logDelayMicros legs waitMicros
              loop start nextDelay
            LogTimedOut -> pure (Left (LogLockTimeout lockPath))

releaseLogLockLegs :: (Monad m) => LogLegs m h -> LogLockChannel h -> m (LogLockChannel h)
releaseLogLockLegs legs channel = case releaseLogLock channel of
  (Nothing, closed) -> pure closed
  (Just handle, closed) -> logUnlock legs handle >> pure closed

-- | Generic lock runner: acquire through the retry transition, expose the
-- open handle to the action, then release. Production wrappers add exception
-- 'bracket' around the same acquire/release legs.
withLogLockLegs :: (Monad m) => LogLegs m h -> FilePath -> (LogLockChannel h -> m a) -> m (Either LogLockTimeout a)
withLogLockLegs legs lockPath action = do
  opened <- acquireLogLockLegs legs lockPath
  case opened of
    Left timeout -> pure (Left timeout)
    Right channel -> do
      value <- action channel
      _ <- releaseLogLockLegs legs channel
      pure (Right value)

withLogLockAny :: FilePath -> (LogLockChannel FileLock -> IO a) -> IO a
withLogLockAny lockPath act = do
  opened <- acquireLogLockLegs ioLogLegs lockPath
  case opened of
    Left timeout -> throwIO timeout
    Right channel -> bracket (pure channel) (releaseLogLockLegs ioLogLegs) act

withLogLock :: FilePath -> IO a -> IO a
withLogLock lockPath act = withLogLockAny lockPath (const act)

ensureLogFileLegs :: (Monad m) => LogLegs m h -> FilePath -> m ()
ensureLogFileLegs legs path = do
  exists <- logFileExists legs path
  unless exists (logTouchFile legs path)

withStamperLockLegs :: (Monad m) => LogLegs m h -> FilePath -> (LogLockChannel h -> FilePath -> m a) -> m (Either LogLockTimeout a)
withStamperLockLegs legs root action = do
  logCreateDirectory legs root
  let path = logPath root
  withLogLockLegs legs (path <.> "lock") $ \channel -> do
    ensureLogFileLegs legs path
    action channel path

withStamperLock :: FilePath -> (FilePath -> IO a) -> IO a
withStamperLock root action = do
  logCreateDirectory ioLogLegs root
  let path = logPath root
  withLogLockAny (path <.> "lock") $ \_channel -> do
    ensureLogFileLegs ioLogLegs path
    action path

loadLockedWith :: (Monad m) => LogLegs m h -> FilePath -> m (Either StamperError (Stamper UTCTime))
loadLockedWith legs path = do
  bytes <- logReadFile legs path
  pure (loadStamper bytes)

loadLogWith :: (Monad m) => LogLegs m h -> FilePath -> m (Either LogLockTimeout (Either StamperError (Stamper UTCTime)))
loadLogWith legs root = withStamperLockLegs legs root $ \_channel path -> loadLockedWith legs path

loadLog :: FilePath -> IO (Stamper UTCTime)
loadLog root = do
  outcome <- loadLogWith ioLogLegs root
  case outcome of
    Left timeout -> throwIO timeout
    Right (Left err) -> stamperError (logPath root) err
    Right (Right state) -> pure state

commitLockedWith :: (Monad m) => LogLegs m h -> FilePath -> (Stamper UTCTime, OBusPost) -> m (Either StamperError (Stamper UTCTime, BPost'))
commitLockedWith legs path (state, open) = do
  tailBytes <- logReadFrom legs path (stamperOffset state)
  now <- logClock legs
  case planLogCommit now state tailBytes open of
    Left err -> pure (Left err)
    Right plan -> do
      logAppendFile legs path (logCommittedBytes plan)
      pure (Right (logCommittedStamper plan, logCommittedPost plan))

commitFileWith :: (Monad m) => LogLegs m h -> FilePath -> (Stamper UTCTime, OBusPost) -> m (Either LogLockTimeout (Either StamperError (Stamper UTCTime, BPost')))
commitFileWith legs root pair = withStamperLockLegs legs root $ \_channel path -> commitLockedWith legs path pair

commitFile :: FilePath -> (Stamper UTCTime, OBusPost) -> IO (Stamper UTCTime, BPost')
commitFile root (state, open) = withStamperLock root $ \path -> do
  outcome <- commitLockedWith ioLogLegs path (state, open)
  either (stamperError path) pure outcome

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
  outcome <- syncLogWith ioLogLegs root state
  case outcome of
    Left _timeout -> pure state
    Right (Left err) -> stamperError (logPath root) err
    Right (Right next) -> pure next

syncLog :: FilePath -> Stamper UTCTime -> IO (Stamper UTCTime)
syncLog root state = do
  outcome <- syncLogWith ioLogLegs root state
  case outcome of
    Left timeout -> throwIO timeout
    Right (Left err) -> stamperError (logPath root) err
    Right (Right next) -> pure next

-- | Has the committed log grown past the recorded offset? Reading the file
-- size needs no lock; only an actual append goes through the exclusive lock.
logChangedWith :: (Monad m) => LogLegs m h -> FilePath -> Stamper UTCTime -> m Bool
logChangedWith legs path state = do
  exists <- logFileExists legs path
  if not exists
    then pure True
    else do
      size <- logFileSize legs path
      pure (fromIntegral size /= stamperOffset state)

syncLockedWith :: (Monad m) => LogLegs m h -> FilePath -> Stamper UTCTime -> m (Either StamperError (Stamper UTCTime))
syncLockedWith legs path state = do
  bytes <- logReadFrom legs path (stamperOffset state)
  pure (syncStamper bytes state)

syncLogWith :: (Monad m) => LogLegs m h -> FilePath -> Stamper UTCTime -> m (Either LogLockTimeout (Either StamperError (Stamper UTCTime)))
syncLogWith legs root state = do
  changed <- logChangedWith legs (logPath root) state
  if not changed
    then pure (Right (Right state))
    else withStamperLockLegs legs root $ \_channel path -> syncLockedWith legs path state

logPath :: FilePath -> FilePath
logPath root = root </> "log.jsonl"

withBusLock :: FilePath -> IO a -> IO a
withBusLock root = withLogLock (logPath root <.> "lock")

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
