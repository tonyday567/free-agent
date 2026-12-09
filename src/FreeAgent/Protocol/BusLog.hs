{-# LANGUAGE OverloadedStrings #-}

-- | Shared committed-log state and its JSONL effect. One stamping transition
-- closes open posts for pure and file-backed arrangements. Followers observe
-- the committed entries and have read pointers independent of the append offset.
module FreeAgent.Protocol.BusLog
  ( SharedLog,
    postLocal,
    initialiseStamper,
    initialiseSharedLog,
    commitShared,
    syncShared,
    readSharedLog,
    sharedTip,
    sharedPath,
    sharedSnapshot,
    logChanged,
    readLogStrict,
    readFileStrict,
    withBusFiles,
  )
where

import Circuit.Parser.Framing (RowError (..), encodeRow)
import Circuit.Post (nextStamp)
import Circuit.Post.Bus (BPost', OBusPost)
import Control.Concurrent (threadDelay)
import Control.Concurrent.MVar (MVar, modifyMVar, modifyMVar_, newMVar, readMVar, withMVar)
import Control.Concurrent.STM (STM, TVar, atomically, check, newTVarIO, readTVar, readTVarIO, writeTVar)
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
import System.IO (IOMode (AppendMode, ReadMode), SeekMode (AbsoluteSeek), hFileSize, hSeek, withFile)
import System.IO.Unsafe (unsafePerformIO)

data SharedLog = SharedLog
  { sharedRoot :: FilePath,
    sharedState :: MVar (Stamper UTCTime),
    sharedVersion :: TVar Natural
  }

postLocal :: FilePath -> OBusPost -> IO BPost'
postLocal root open = do
  shared <- initialiseSharedLog root
  commitShared shared open

initialiseStamper :: FilePath -> IO (Stamper UTCTime)
initialiseStamper root = withStamperLock root $ \path -> do
  bytes <- BS.readFile path
  either (stamperError path) pure (loadStamper bytes)

initialiseSharedLog :: FilePath -> IO SharedLog
initialiseSharedLog root = do
  state <- initialiseStamper root
  stateVar <- newMVar state
  version <- newTVarIO 0
  pure (SharedLog root stateVar version)

commitShared :: SharedLog -> OBusPost -> IO BPost'
commitShared shared open =
  modifyMVar (sharedState shared) $ \state -> do
    (next, stored) <- commitFile (sharedRoot shared) (state, open)
    bumpVersion shared
    pure (next, stored)

syncShared :: SharedLog -> IO ()
syncShared shared =
  modifyMVar_ (sharedState shared) $ \state -> do
    next <- syncLocked (sharedRoot shared </> "log.jsonl") state
    when (stamperOffset next /= stamperOffset state) (bumpVersion shared)
    pure next

readSharedLog :: SharedLog -> IO [BPost']
readSharedLog shared = stamperPosts <$> readMVar (sharedState shared)

sharedTip :: SharedLog -> IO Natural
sharedTip shared = nextStamp . stamperGraph <$> readMVar (sharedState shared)

sharedPath :: SharedLog -> FilePath
sharedPath shared = sharedRoot shared </> "log.jsonl"

sharedSnapshot :: SharedLog -> IO (Stamper UTCTime, Natural)
sharedSnapshot shared =
  withMVar (sharedState shared) $ \state -> do
    version <- readTVarIO (sharedVersion shared)
    pure (state, version)

logChanged :: SharedLog -> Natural -> STM ()
logChanged shared version = do
  current <- readTVar (sharedVersion shared)
  check (current /= version)

bumpVersion :: SharedLog -> IO ()
bumpVersion shared = atomically $ do
  version <- readTVar (sharedVersion shared)
  writeTVar (sharedVersion shared) (succ version)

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
  let path = root </> "log.jsonl"
  withLogLock (path <.> "lock") $ do
    exists <- doesFileExist path
    unless exists $ withFile path AppendMode (\_ -> pure ())
    action path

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
      InvalidCommit _ -> "FreeAgent.Protocol.BusLog: invalid forward provenance"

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

readFileStrict :: FilePath -> IO Text
readFileStrict path = withBusFiles (TE.decodeUtf8 <$> BS.readFile path)

readLogStrict :: FilePath -> IO [BPost']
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
