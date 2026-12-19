{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

-- | Fresh process-liveness observations over pids held in pure 'BusState'.
-- Only the operating-system probe is effectful.
module FreeAgent.Protocol.Heartbeat
  ( Heartbeat (..),
    recordPid,
    readHeartbeat,
    probePid,
    readRetirement,
    writeRetirement,
    clearRetirement,
  )
where

import Control.Exception (IOException, try)
import Data.Map qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import FreeAgent.Bus.State (BusState, busPids, busRetirements)
import System.Exit (ExitCode (ExitSuccess))
import System.IO.Error (isDoesNotExistError, isPermissionError)
import System.Posix.Signals (nullSignal, signalProcess)
import System.Posix.Types (CPid)
import System.Process (readProcessWithExitCode)

data Heartbeat = Heartbeat
  { heartbeatPid :: CPid,
    heartbeatAlive :: Maybe Bool
  }
  deriving (Eq, Show)

recordPid :: Text -> CPid -> BusState -> BusState
recordPid name pid state = state {busPids = Map.insert name pid (busPids state)}

readHeartbeat :: BusState -> Text -> IO (Maybe Heartbeat)
readHeartbeat state name = traverse (\pid -> Heartbeat pid <$> probePid pid) (Map.lookup name (busPids state))

-- | Signal-0 liveness with a zombie-state check: an unreaped zombie is not a
-- live seat, so an immediate relaunch after stop is not refused while the old
-- process awaits reap. A recycled PID is still indistinguishable from the
-- original because the state records only the PID, not a start identity.
probePid :: CPid -> IO (Maybe Bool)
probePid pid = do
  result <- try @IOException (signalProcess nullSignal pid)
  case result of
    Right () -> do
      zombie <- isZombie pid
      pure (if zombie then Just False else Just True)
    Left e
      | isDoesNotExistError e -> pure (Just False)
      | isPermissionError e -> pure (Just True)
      | otherwise -> pure Nothing

isZombie :: CPid -> IO Bool
isZombie pid = do
  outcome <- try @IOException (readProcessWithExitCode "ps" ["-o", "stat=", "-p", show pid] "")
  pure $ case outcome of
    Right (ExitSuccess, out, _) -> "Z" `T.isPrefixOf` T.strip (T.pack out)
    Right _ -> False
    Left _ -> False

readRetirement :: BusState -> Text -> Bool
readRetirement state name = Set.member name (busRetirements state)

writeRetirement :: Text -> BusState -> BusState
writeRetirement name state = state {busRetirements = Set.insert name (busRetirements state)}

clearRetirement :: Text -> BusState -> BusState
clearRetirement name state = state {busRetirements = Set.delete name (busRetirements state)}
