{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

-- | Fresh process-liveness observations over pids held in pure 'BusState'.
-- The OS probe and zombie lookup are named legs; 'heartbeatProbeTransition'
-- is the pure observation transition shared by scripted witnesses and the
-- production 'probePid'. Retirement remains separate pure state.
module FreeAgent.Protocol.Heartbeat
  ( Heartbeat (..),
    SignalProbe (..),
    HeartbeatLegs (..),
    ioHeartbeatLegs,
    heartbeatProbeTransition,
    probePidWith,
    readHeartbeatWith,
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

-- | Pure classification of the signal-0 probe outcome.
data SignalProbe
  = SignalPresent
  | SignalMissing
  | SignalPermissionDenied
  | SignalFailed
  deriving (Eq, Show)

-- | Named effect legs for a liveness probe: signal-0 plus the zombie lookup
-- that is consulted only when the signal succeeded.
data HeartbeatLegs m = HeartbeatLegs
  { heartbeatSignalProbe :: CPid -> m SignalProbe,
    heartbeatZombieProbe :: CPid -> m Bool
  }

ioHeartbeatLegs :: HeartbeatLegs IO
ioHeartbeatLegs =
  HeartbeatLegs
    { heartbeatSignalProbe = \pid -> do
        result <- try @IOException (signalProcess nullSignal pid)
        pure $ case result of
          Right () -> SignalPresent
          Left e
            | isDoesNotExistError e -> SignalMissing
            | isPermissionError e -> SignalPermissionDenied
            | otherwise -> SignalFailed,
      heartbeatZombieProbe = isZombie
    }

-- | Pure observation transition: a signalled zombie is dead so an immediate
-- relaunch is not refused; missing is dead, denied is live, other errors are
-- unknown.
heartbeatProbeTransition :: SignalProbe -> Bool -> Maybe Bool
heartbeatProbeTransition SignalPresent zombie = Just (not zombie)
heartbeatProbeTransition SignalMissing _ = Just False
heartbeatProbeTransition SignalPermissionDenied _ = Just True
heartbeatProbeTransition SignalFailed _ = Nothing

probePidWith :: (Monad m) => HeartbeatLegs m -> CPid -> m (Maybe Bool)
probePidWith legs pid = do
  signal <- heartbeatSignalProbe legs pid
  zombie <- case signal of
    SignalPresent -> heartbeatZombieProbe legs pid
    _ -> pure False
  pure (heartbeatProbeTransition signal zombie)

-- | Signal-0 liveness with a zombie-state check: an unreaped zombie is not a
-- live seat, so an immediate relaunch after stop is not refused while the old
-- process awaits reap. A recycled PID is still indistinguishable from the
-- original because the state records only the PID, not a start identity.
probePid :: CPid -> IO (Maybe Bool)
probePid = probePidWith ioHeartbeatLegs

recordPid :: Text -> CPid -> BusState -> BusState
recordPid name pid state = state {busPids = Map.insert name pid (busPids state)}

readHeartbeatWith :: (Monad m) => HeartbeatLegs m -> BusState -> Text -> m (Maybe Heartbeat)
readHeartbeatWith legs state name =
  traverse (\pid -> Heartbeat pid <$> probePidWith legs pid) (Map.lookup name (busPids state))

readHeartbeat :: BusState -> Text -> IO (Maybe Heartbeat)
readHeartbeat = readHeartbeatWith ioHeartbeatLegs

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
