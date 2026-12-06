{-# LANGUAGE OverloadedStrings #-}

-- | A small JSONL file log with locked, file-truth appends.
--
-- 'postLocal' constructs a post with the file-positional stamp and assigns
-- its timestamp while holding the cross-process lock, then appends and closes
-- the log. Closing the handle is
-- not an fsync or durability claim. Reads are strict and decoding reports
-- malformed rows instead of dropping them. Selection is pure; waiting lives
-- in the file watcher in "FreeAgent.Protocol.BusFile".
module FreeAgent.Protocol.Bus
  ( -- * Append
    postLocal,

    -- * Incremental stamper
    Stamper (..),
    WireGraph,
    initialiseStamper,
    commitStamper,
    stamperBody,

    -- * Decode and selection
    readLogStrict,
    decodeLogStrict,
    readSince,

    -- * Same-process file-handle exclusion
    readFileStrict,
    withBusFiles,
    withLogRead,
    touchLog,
  )
where

import Circuit.Category (K (..))
import Circuit.Channel (Body, Channel (..))
import Circuit.Parser.Framing (RowError (..), decodeLog, encodeRow)
import Circuit.Post (PendingPost, Post (..), deliversTo)
import Circuit.Post.Graph (PostGraph, fromPosts, insertPost, nextStamp)
import Control.Concurrent (threadDelay)
import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import Control.Monad (foldM, unless, when)
import Data.ByteString qualified as BS
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (UTCTime (..), getCurrentTime)
import FreeAgent.Protocol (Name)
import Numeric.Natural (Natural)
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.FileLock (SharedExclusive (Exclusive), withTryFileLock)
import System.FilePath ((<.>), (</>))
import System.IO (Handle, IOMode (AppendMode, ReadMode), SeekMode (AbsoluteSeek), hFileSize, hSeek, withFile)
import System.IO.Unsafe (unsafePerformIO)

-- | Append one post through a one-shot incremental channel. Long-lived runners
-- should initialise once and use 'commitStamper' or 'stamperBody' instead.
postLocal :: FilePath -> PendingPost Natural [] Text Text -> IO (UTCTime, Post Natural [] Text Text)
postLocal root make = do
  state <- initialiseStamper root
  snd <$> commitStamper root (state, make)

-- | The JSONL wire graph: payload and timestamp indexed by post identity.
type WireGraph = PostGraph Text (UTCTime, Text)

-- | Incremental file truth: the graph and byte offset.
data Stamper = Stamper
  { stamperGraph :: WireGraph,
    stamperOffset :: Integer
  }
  deriving (Eq, Show)

-- | Read the complete log once to initialise an incremental channel.
initialiseStamper :: FilePath -> IO Stamper
initialiseStamper root = withStamperLock root $ \path -> do
  bytes <- BS.readFile path
  stored <- decodeBytes path bytes
  graph <- either (duplicateStamp path) pure (fromPosts [fmap (ts,) p | (ts, p) <- stored])
  pure (Stamper graph (fromIntegral (BS.length bytes)))

-- | Independent refresh and commit services over one incremental channel.
stamperBody :: FilePath -> Body (,) (,) Stamper Stamper (K IO) (PendingPost Natural [] Text Text) WireGraph
stamperBody root = Channel (K (fmap fst . commitStamper root)) (K (refreshStamper root))

refreshStamper :: FilePath -> Stamper -> IO (Stamper, WireGraph)
refreshStamper root state = withStamperLock root $ \path -> do
  refreshed <- syncLocked path state
  pure (refreshed, stamperGraph refreshed)

commitStamper :: FilePath -> (Stamper, PendingPost Natural [] Text Text) -> IO (Stamper, (UTCTime, Post Natural [] Text Text))
commitStamper root (state, make) = withStamperLock root $ \path -> do
  synced <- syncLocked path state
  now <- getCurrentTime
  let ts = UTCTime (utctDay now) (fromIntegral (floor (utctDayTime now) :: Integer))
      identity = nextStamp (stamperGraph synced)
      p = make identity
      stored = (ts, p)
  unless (stamp p == identity && all (< identity) (edge p)) $
    ioError (userError "FreeAgent.Protocol.Bus: invalid commit stamp or forward provenance")
  graph <- either (duplicateStamp path) pure (insertPost (fmap (ts,) p) (stamperGraph synced))
  let bytes = TE.encodeUtf8 (encodeRow stored <> "\n")
  withFile path AppendMode $ \h -> BS.hPut h bytes
  pure (Stamper graph (stamperOffset synced + fromIntegral (BS.length bytes)), stored)

withStamperLock :: FilePath -> (FilePath -> IO a) -> IO a
withStamperLock root action = do
  createDirectoryIfMissing True root
  let path = root </> "log.jsonl"
  withLogLock (path <.> "lock") $ do
    exists <- doesFileExist path
    unless exists $ withFile path AppendMode (\_ -> pure ())
    action path

syncLocked :: FilePath -> Stamper -> IO Stamper
syncLocked path state = do
  bytes <- readTail path (stamperOffset state)
  stored <- decodeBytes path bytes
  graph <- either (duplicateStamp path) pure (foldM (\current (ts, p) -> insertPost (fmap (ts,) p) current) (stamperGraph state) stored)
  pure
    Stamper
      { stamperGraph = graph,
        stamperOffset = stamperOffset state + fromIntegral (BS.length bytes)
      }

readTail :: FilePath -> Integer -> IO BS.ByteString
readTail path offset = withFile path ReadMode $ \h -> do
  size <- hFileSize h
  when (size < offset) $
    ioError (userError ("FreeAgent.Protocol.Bus: log shrank from " <> show offset <> " to " <> show size <> " bytes"))
  hSeek h AbsoluteSeek offset
  let remaining = size - offset
  bytes <- BS.hGet h (fromIntegral remaining)
  when (fromIntegral (BS.length bytes) /= remaining) $
    ioError (userError "FreeAgent.Protocol.Bus: short incremental read")
  pure bytes

decodeBytes :: FilePath -> BS.ByteString -> IO [(UTCTime, Post Natural [] Text Text)]
decodeBytes path =
  either (ioError . userError . formatDecodeErrors path) pure . decodeLogStrict . TE.decodeUtf8

duplicateStamp :: FilePath -> Natural -> IO a
duplicateStamp path identity = ioError (userError ("FreeAgent.Protocol.Bus: duplicate post stamp " <> show identity <> " in " <> path))

-- | Acquire the log's exclusive lock without blocking the runtime in flock.
--
-- Same-process handle exclusion is taken first, so lock order is always
-- mutex-then-flock. A busy lock is retried with a short sleep; failure after
-- about ten seconds is explicit rather than an unbounded wait.
withLogLock :: FilePath -> IO a -> IO a
withLogLock lockPath act = withBusFiles (go (20_000 :: Int))
  where
    go 0 =
      ioError
        ( userError
            ("FreeAgent.Protocol.Bus: could not acquire " <> lockPath <> " within 10s; lock holder stuck?")
        )
    go n = do
      m <- withTryFileLock lockPath Exclusive (\_lock -> act)
      case m of
        Just r -> pure r
        Nothing -> threadDelay 500 >> go (n - 1)

-- | Process-wide mutex over bus-path handle lifetimes.
--
-- GHC's RTS locks files in-process per (dev,ino), and conflicting read/append
-- opens fail with @resource busy (file is locked)@. The cross-process flock
-- does not own that hazard; this mutex does.
logWriteMutex :: MVar ()
logWriteMutex = unsafePerformIO (newMVar ())
{-# NOINLINE logWriteMutex #-}

-- | Serialize a bus-path open/act/close window against other bus-path file
-- operations in this process. Callers must not take this mutex recursively.
withBusFiles :: IO a -> IO a
withBusFiles act = withMVar logWriteMutex (\_ -> act)

-- | Open a bus path for reading under same-process handle exclusion.
withLogRead :: FilePath -> (Handle -> IO a) -> IO a
withLogRead path act = withBusFiles $ withFile path ReadMode act

-- | Create a log if absent, closing the append handle before returning.
touchLog :: FilePath -> IO ()
touchLog path = withBusFiles $ withFile path AppendMode (\_ -> pure ())

-- | Strict, bracketed whole-file read under same-process handle exclusion.
readFileStrict :: FilePath -> IO Text
readFileStrict path = withBusFiles (TE.decodeUtf8 <$> BS.readFile path)

-- | Strictly read and decode a stored log. Any malformed nonblank row fails
-- the whole read and names its row, character offset and parser reason.
readLogStrict :: FilePath -> IO [(UTCTime, Post Natural [] Text Text)]
readLogStrict path = do
  content <- readFileStrict path
  either (ioError . userError . formatDecodeErrors path) pure (decodeLogStrict content)

-- | Decode a complete JSONL log through the canonical row codec.
decodeLogStrict :: Text -> Either RowError [(UTCTime, Post Natural [] Text Text)]
decodeLogStrict = decodeLog

formatDecodeErrors :: FilePath -> RowError -> String
formatDecodeErrors path (RowError row offset reason) =
  "FreeAgent.Protocol.Bus: "
    <> path
    <> ": malformed JSONL row; decode failed at row "
    <> show row
    <> ", character offset "
    <> show offset
    <> ": "
    <> T.unpack reason

-- | Select addressed posts with ids at or after the cursor. The cursor is the
-- next unprocessed id. This is pure; file waiting and incremental reads belong
-- to the watcher.
readSince :: [(UTCTime, Post Natural [] Text Text)] -> [Name] -> Natural -> [(UTCTime, Post Natural [] Text Text)]
readSince posts names since =
  [ stored
  | stored <- posts,
    stamp (snd stored) >= since,
    deliversTo (snd stored) names
  ]
