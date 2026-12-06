{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

-- | Live seat presence over a pid held in bus state.
--
-- A seat records its pid once in @.pid-NAME@. A heartbeat is not persisted:
-- 'readHeartbeat' obtains a fresh process-liveness observation. Retirement is
-- independent operator evidence in @.retired-NAME@ and never alters the pid or
-- signals its process.
module FreeAgent.Protocol.Heartbeat
  ( Heartbeat (..),
    pidPath,
    writePid,
    readHeartbeat,
    readRetirement,
    writeRetirement,
    clearRetirement,
  )
where

import Control.Exception (IOException, try)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import FreeAgent.Protocol.Bus (readFileStrict)
import System.Directory (doesFileExist, removeFile)
import System.FilePath ((</>))
import System.IO.Error (isDoesNotExistError, isPermissionError)
import System.Posix.Process (getProcessID)
import System.Posix.Signals (nullSignal, signalProcess)
import System.Posix.Types (CPid)
import Text.Read (readMaybe)

-- | A fresh observation of the pid in bus state. 'Nothing' means the process
-- query was inconclusive. A permission refusal still proves that the pid exists.
data Heartbeat = Heartbeat
  { heartbeatPid :: CPid,
    heartbeatAlive :: Maybe Bool
  }
  deriving (Eq, Show)

pidPath :: FilePath -> Text -> FilePath
pidPath root name = root </> (".pid-" <> T.unpack name)

-- | Record the current process as a seat. The pid remains after exit as
-- evidence; retirement is recorded separately.
writePid :: FilePath -> Text -> IO ()
writePid root name = do
  pid <- getProcessID
  TIO.writeFile (pidPath root name) (T.pack (show pid))

-- | Probe the pid currently held in bus state. No heartbeat is written.
readHeartbeat :: FilePath -> Text -> IO (Maybe Heartbeat)
readHeartbeat root name = do
  let path = pidPath root name
  exists <- doesFileExist path
  if not exists
    then pure Nothing
    else do
      content <- readFileStrict path
      case readMaybe (T.unpack (T.strip content)) of
        Nothing -> pure Nothing
        Just pid -> Just . Heartbeat pid <$> pidAlive pid

pidAlive :: CPid -> IO (Maybe Bool)
pidAlive pid = do
  result <- try @IOException (signalProcess nullSignal pid)
  pure $ case result of
    Right () -> Just True
    Left e
      | isDoesNotExistError e -> Just False
      | isPermissionError e -> Just True
      | otherwise -> Nothing

retirementPath :: FilePath -> Text -> FilePath
retirementPath root name = root </> (".retired-" <> T.unpack name)

readRetirement :: FilePath -> Text -> IO Bool
readRetirement root name = doesFileExist (retirementPath root name)

writeRetirement :: FilePath -> Text -> IO ()
writeRetirement root name = writeFile (retirementPath root name) ""

clearRetirement :: FilePath -> Text -> IO ()
clearRetirement root name = do
  let path = retirementPath root name
  exists <- doesFileExist path
  if exists then removeFile path else pure ()
