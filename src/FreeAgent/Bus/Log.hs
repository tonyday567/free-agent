{-# LANGUAGE OverloadedStrings #-}

-- | JSONL effects for explicit committed-log state. A cold runner loads the
-- log once; commits and followers carry the resulting 'Stamper' and read only
-- external bytes after its recorded offset.
module FreeAgent.Bus.Log
  ( loadLog,
    commitPost,
    commitPosts,
    syncLog,
    logPath,
    withBusLock,
    readLogStrict,
    readFileStrict,
  )
where

import Circuit.Category (K (..))
import Circuit.Channel (Step (..))
import Control.Concurrent (threadDelay)
import Control.Monad (foldM, unless, when)
import Data.ByteString qualified as BS
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (UTCTime (..), getCurrentTime)
import FreeAgent.Bus
import System.Directory (createDirectoryIfMissing, doesFileExist)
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

syncLog :: FilePath -> Stamper UTCTime -> IO (Stamper UTCTime)
syncLog root state = withStamperLock root $ \path -> syncLocked path state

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

withLogLock :: FilePath -> IO a -> IO a
withLogLock lockPath act = go (20_000 :: Int)
  where
    go 0 =
      ioError
        ( userError
            ("FreeAgent.Bus.Log: could not acquire " <> lockPath <> " within 10s; lock holder stuck?")
        )
    go n = do
      m <- withTryFileLock lockPath Exclusive (\_lock -> act)
      case m of
        Just r -> pure r
        Nothing -> threadDelay 500 >> go (n - 1)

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
