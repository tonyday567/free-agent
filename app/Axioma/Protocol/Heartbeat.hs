{-# LANGUAGE OverloadedStrings #-}

-- | Heartbeat file witnesses.
module Axioma.Protocol.Heartbeat
  ( heartbeatTopic,
  )
where

import Axioma.Test (tempRoot)
import Circuit.Axioma.Test (Verbosity (..), checkV)
import Control.Monad (when)
import FreeAgent.Protocol.Heartbeat (HbState (..), parseHb, readHeartbeat, writeHeartbeat)
import System.Directory (removePathForcibly)
import System.Posix.Process (getProcessID)

heartbeatTopic :: Verbosity -> IO [Bool]
heartbeatTopic verbosity = do
  when (verbosity == Axioms) $ putStrLn "heartbeat files"
  root <- tempRoot "free-agent-heartbeat"
  pid <- getProcessID
  writeHeartbeat root "live" Idle
  current <- readHeartbeat root "live"
  writerCheck <- checkV verbosity "heartbeat writer records the seat pid" $
    case current of
      Just (Idle, _, Just writtenPid) -> writtenPid == pid
      _ -> False
  legacyCheck <- checkV verbosity "legacy heartbeat files still parse without a pid" $
    case parseHb "idle 2026-10-28T00:00:00Z" of
      Just (Idle, _, Nothing) -> True
      _ -> False
  removePathForcibly root
  pure [writerCheck, legacyCheck]
