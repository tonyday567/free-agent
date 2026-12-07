{-# LANGUAGE OverloadedStrings #-}

-- | Concrete JSONL file runner for pure post computations. Appends hold the
-- cross-process lock while reconciling bytes, assigning time and stamps, and
-- writing the encoded row. Closing a handle is not an fsync or durability claim.
module FreeAgent.Protocol.BusLog
  ( postLocal,
    initialiseStamper,
    stamperBody,
    readLogStrict,
    readFileStrict,
    withBusFiles,
    withLogRead,
    touchLog,
  )
where

import Circuit.Category (K (..))
import Circuit.Channel (Body, Channel (..))
import Circuit.Parser.Framing (RowError (..))
import Circuit.Post (PendingPost)
import Control.Concurrent (threadDelay)
import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import Control.Monad (unless, when)
import Data.ByteString qualified as BS
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (UTCTime (..), getCurrentTime)
import FreeAgent.Protocol.Bus
import Numeric.Natural (Natural)
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.FileLock (SharedExclusive (Exclusive), withTryFileLock)
import System.FilePath ((<.>), (</>))
import System.IO (Handle, IOMode (AppendMode, ReadMode), SeekMode (AbsoluteSeek), hFileSize, hSeek, withFile)
import System.IO.Unsafe (unsafePerformIO)

postLocal :: FilePath -> PendingPost Natural [] Text Text -> IO StoredPost
postLocal root make = do
  state <- initialiseStamper root
  snd <$> commitFile root (state, make)

initialiseStamper :: FilePath -> IO Stamper
initialiseStamper root = withStamperLock root $ \path -> do
  bytes <- BS.readFile path
  either (stamperError path) pure (loadStamper bytes)

stamperBody :: FilePath -> Body (,) (,) Stamper Stamper (K IO) (PendingPost Natural [] Text Text) WireGraph
stamperBody root = Channel (K (fmap fst . commitFile root)) (K (refreshStamper root))

refreshStamper :: FilePath -> Stamper -> IO (Stamper, WireGraph)
refreshStamper root state = withStamperLock root $ \path -> do
  refreshed <- syncLocked path state
  pure (refreshed, stamperGraph refreshed)

commitFile :: FilePath -> (Stamper, PendingPost Natural [] Text Text) -> IO (Stamper, StoredPost)
commitFile root (state, make) = withStamperLock root $ \path -> do
  synced <- syncLocked path state
  now <- getCurrentTime
  let ts = UTCTime (utctDay now) (fromIntegral (floor (utctDayTime now) :: Integer))
  case commitStamper ts (synced, make) of
    Left err -> stamperError path err
    Right (next, stored, bytes) -> do
      withFile path AppendMode $ \h -> BS.hPut h bytes
      pure (next, stored)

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
  either (stamperError path) pure (syncStamper bytes state)

readTail :: FilePath -> Integer -> IO BS.ByteString
readTail path offset = withFile path ReadMode $ \h -> do
  size <- hFileSize h
  when (size < offset) $
    ioError (userError ("FreeAgent.Protocol.BusLog: log shrank from " <> show offset <> " to " <> show size <> " bytes"))
  hSeek h AbsoluteSeek offset
  let remaining = size - offset
  bytes <- BS.hGet h (fromIntegral remaining)
  when (fromIntegral (BS.length bytes) /= remaining) $
    ioError (userError "FreeAgent.Protocol.BusLog: short incremental read")
  pure bytes

stamperError :: FilePath -> StamperError -> IO a
stamperError path = ioError . userError . render
  where
    render = \case
      BadLog err -> formatDecodeErrors path err
      DuplicateStamp identity -> "FreeAgent.Protocol.BusLog: duplicate post stamp " <> show identity <> " in " <> path
      InvalidCommit _ -> "FreeAgent.Protocol.BusLog: invalid commit stamp or forward provenance"

withLogLock :: FilePath -> IO a -> IO a
withLogLock lockPath act = withBusFiles (go (20_000 :: Int))
  where
    go 0 =
      ioError
        ( userError
            ("FreeAgent.Protocol.BusLog: could not acquire " <> lockPath <> " within 10s; lock holder stuck?")
        )
    go n = do
      m <- withTryFileLock lockPath Exclusive (\_lock -> act)
      case m of
        Just r -> pure r
        Nothing -> threadDelay 500 >> go (n - 1)

logWriteMutex :: MVar ()
logWriteMutex = unsafePerformIO (newMVar ())
{-# NOINLINE logWriteMutex #-}

withBusFiles :: IO a -> IO a
withBusFiles act = withMVar logWriteMutex (\_ -> act)

withLogRead :: FilePath -> (Handle -> IO a) -> IO a
withLogRead path act = withBusFiles $ withFile path ReadMode act

touchLog :: FilePath -> IO ()
touchLog path = withBusFiles $ withFile path AppendMode (\_ -> pure ())

readFileStrict :: FilePath -> IO Text
readFileStrict path = withBusFiles (TE.decodeUtf8 <$> BS.readFile path)

readLogStrict :: FilePath -> IO [StoredPost]
readLogStrict path = do
  content <- readFileStrict path
  either (ioError . userError . formatDecodeErrors path) pure (decodeLogStrict content)

formatDecodeErrors :: FilePath -> RowError -> String
formatDecodeErrors path (RowError row offset reason) =
  "FreeAgent.Protocol.BusLog: "
    <> path
    <> ": malformed JSONL row; decode failed at row "
    <> show row
    <> ", character offset "
    <> show offset
    <> ": "
    <> T.unpack reason
