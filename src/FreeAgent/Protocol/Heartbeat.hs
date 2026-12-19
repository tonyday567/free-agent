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
import FreeAgent.Bus.State (BusState, busPids, busRetirements)
import System.IO.Error (isDoesNotExistError, isPermissionError)
import System.Posix.Signals (nullSignal, signalProcess)
import System.Posix.Types (CPid)

data Heartbeat = Heartbeat
  { heartbeatPid :: CPid,
    heartbeatAlive :: Maybe Bool
  }
  deriving (Eq, Show)

recordPid :: Text -> CPid -> BusState -> BusState
recordPid name pid state = state {busPids = Map.insert name pid (busPids state)}

readHeartbeat :: BusState -> Text -> IO (Maybe Heartbeat)
readHeartbeat state name = traverse (\pid -> Heartbeat pid <$> probePid pid) (Map.lookup name (busPids state))

probePid :: CPid -> IO (Maybe Bool)
probePid pid = do
  result <- try @IOException (signalProcess nullSignal pid)
  pure $ case result of
    Right () -> Just True
    Left e
      | isDoesNotExistError e -> Just False
      | isPermissionError e -> Just True
      | otherwise -> Nothing

readRetirement :: BusState -> Text -> Bool
readRetirement state name = Set.member name (busRetirements state)

writeRetirement :: Text -> BusState -> BusState
writeRetirement name state = state {busRetirements = Set.insert name (busRetirements state)}

clearRetirement :: Text -> BusState -> BusState
clearRetirement name state = state {busRetirements = Set.delete name (busRetirements state)}
