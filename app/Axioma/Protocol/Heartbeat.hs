{-# LANGUAGE OverloadedStrings #-}

-- | Pid-backed heartbeat and retirement witnesses.
module Axioma.Protocol.Heartbeat
  ( heartbeatTopic,
  )
where

import Axioma.Test (tempRoot)
import Circuit.Axioma.Test (Verbosity (..), checkV)
import Control.Monad (when)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import FreeAgent.Protocol.Heartbeat (Heartbeat (..), clearRetirement, pidPath, readHeartbeat, readRetirement, writePid, writeRetirement)
import System.Directory (doesFileExist, removePathForcibly)
import System.FilePath ((</>))
import System.Posix.Process (getProcessID)
import System.Process (createProcess, getPid, proc, waitForProcess)

heartbeatTopic :: Verbosity -> IO [Bool]
heartbeatTopic verbosity = do
  when (verbosity == Axioms) $ putStrLn "pid-backed heartbeats"
  root <- tempRoot "free-agent-heartbeat"
  pid <- getProcessID
  writePid root "live"
  current <- readHeartbeat root "live"
  oldHeartbeatExists <- doesFileExist (root </> ".hb-live")
  writerCheck <-
    checkV verbosity "a pid record yields a live heartbeat without saving heartbeat state" $
      current == Just (Heartbeat pid (Just True)) && not oldHeartbeatExists
  missing <- readHeartbeat root "missing"
  missingCheck <- checkV verbosity "a missing pid has no heartbeat" (missing == Nothing)

  (_, _, _, ph) <- createProcess (proc "sleep" ["0.01"])
  mpid <- getPid ph
  _ <- waitForProcess ph
  deadCheck <- case mpid of
    Nothing -> checkV verbosity "dead-pid oracle acquired a child pid" False
    Just deadPid -> do
      TIO.writeFile (pidPath root "gone") (T.pack (show deadPid))
      gone <- readHeartbeat root "gone"
      checkV verbosity "a dead pid yields a crashed observation" (gone == Just (Heartbeat deadPid (Just False)))

  writeRetirement root "live"
  retired <- readRetirement root "live"
  stillLive <- readHeartbeat root "live"
  clearRetirement root "live"
  cleared <- readRetirement root "live"
  retirementCheck <-
    checkV verbosity "retirement is separate evidence and does not change process liveness" $
      retired && not cleared && stillLive == Just (Heartbeat pid (Just True))

  removePathForcibly root
  pure [writerCheck, missingCheck, deadCheck, retirementCheck]
