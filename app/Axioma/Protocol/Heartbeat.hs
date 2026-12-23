{-# LANGUAGE OverloadedStrings #-}

-- | Pid-backed heartbeat and retirement witnesses.
module Axioma.Protocol.Heartbeat
  ( heartbeatTopic,
  )
where

import Axioma.Run (check)
import Axioma.Test (tempRoot)
import Control.Concurrent (threadDelay)
import Data.Functor.Identity (Identity, runIdentity)
import Data.Text qualified as T
import FreeAgent.Protocol.Heartbeat
import FreeAgent.SeatState (defaultSeatState)
import System.Directory (removePathForcibly)
import System.Posix.Process (getProcessID)
import System.Process (createProcess, getPid, proc, readProcessWithExitCode, waitForProcess)

heartbeatProbeWitness :: (SignalProbe -> Bool -> Maybe Bool) -> Bool
heartbeatProbeWitness transition =
  transition SignalPresent False == Just True
    && transition SignalPresent True == Just False
    && transition SignalMissing False == Just False
    && transition SignalMissing True == Just False
    && transition SignalPermissionDenied False == Just True
    && transition SignalPermissionDenied True == Just True
    && transition SignalFailed False == Nothing
    && transition SignalFailed True == Nothing

mutantZombieReadLive :: SignalProbe -> Bool -> Maybe Bool
mutantZombieReadLive SignalPresent _ = Just True
mutantZombieReadLive SignalMissing _ = Just False
mutantZombieReadLive SignalPermissionDenied _ = Just True
mutantZombieReadLive SignalFailed _ = Nothing

scriptedHeartbeatLegs :: SignalProbe -> Bool -> HeartbeatLegs Identity
scriptedHeartbeatLegs signal zombie =
  HeartbeatLegs
    { heartbeatSignalProbe = const (pure signal),
      heartbeatZombieProbe = const (pure zombie)
    }

scriptedProbe :: SignalProbe -> Bool -> Maybe Bool
scriptedProbe signal zombie =
  runIdentity (probePidWith (scriptedHeartbeatLegs signal zombie) 4242)

heartbeatTopic :: IO [Bool]
heartbeatTopic = do
  putStrLn "pid-backed heartbeats"
  root <- tempRoot "free-agent-heartbeat"
  pid <- getProcessID
  let liveState = recordPid "live" pid defaultSeatState
  current <- readHeartbeat liveState "live"
  writerCheck <-
    check "a pid in pure bus state yields a live heartbeat" $
      current == Just (Heartbeat pid (Just True))
  missing <- readHeartbeat defaultSeatState "missing"
  missingCheck <- check "a missing pid has no heartbeat" (missing == Nothing)

  (_, _, _, ph) <- createProcess (proc "sleep" ["0.01"])
  mpid <- getPid ph
  _ <- waitForProcess ph
  deadCheck <- case mpid of
    Nothing -> check "dead-pid oracle acquired a child pid" False
    Just deadPid -> do
      gone <- readHeartbeat (recordPid "gone" deadPid liveState) "gone"
      check "a dead pid yields a crashed observation" (gone == Just (Heartbeat deadPid (Just False)))

  zombieCheck <- do
    (_, _, _, zh) <- createProcess (proc "/bin/sh" ["-c", "exit 0"])
    mzpid <- getPid zh
    case mzpid of
      Nothing -> check "zombie-pid oracle acquired a child pid" False
      Just zpid -> do
        threadDelay 300_000
        (_, statText, _) <- readProcessWithExitCode "ps" ["-o", "stat=", "-p", show zpid] ""
        let isZombieStat = "Z" `T.isPrefixOf` T.strip (T.pack statText)
        zombieHeartbeat <- readHeartbeat (recordPid "zombie" zpid liveState) "zombie"
        _ <- waitForProcess zh
        reapedHeartbeat <- readHeartbeat (recordPid "reaped" zpid liveState) "reaped"
        check "an unreaped zombie child reads as dead so immediate relaunch is not refused" $
          isZombieStat
            && zombieHeartbeat == Just (Heartbeat zpid (Just False))
            && reapedHeartbeat == Just (Heartbeat zpid (Just False))

  let retiredState = writeRetirement "live" liveState
      retired = readRetirement retiredState "live"
      cleared = readRetirement (clearRetirement "live" retiredState) "live"
  stillLive <- readHeartbeat retiredState "live"
  retirementCheck <-
    check "retirement is separate pure state and does not change process liveness" $
      retired && not cleared && stillLive == Just (Heartbeat pid (Just True))

  putStrLn "heartbeat probe transition and scripted legs"
  probeChecks <-
    sequence
      [ check "pure heartbeat transition treats zombies as dead and maps missing/denied/failed" (heartbeatProbeWitness heartbeatProbeTransition),
        check "scripted heartbeat legs run the same pure probe transition" $
          scriptedProbe SignalPresent False == Just True
            && scriptedProbe SignalPresent True == Just False
            && scriptedProbe SignalMissing True == Just False
            && scriptedProbe SignalPermissionDenied True == Just True
            && scriptedProbe SignalFailed True == Nothing,
        check "named mutation: zombie read live fails the heartbeat probe witness" $
          heartbeatProbeWitness heartbeatProbeTransition && not (heartbeatProbeWitness mutantZombieReadLive)
      ]
  removePathForcibly root
  pure ([writerCheck, missingCheck, deadCheck, zombieCheck, retirementCheck] <> probeChecks)
