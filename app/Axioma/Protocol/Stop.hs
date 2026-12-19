{-# LANGUAGE OverloadedStrings #-}

-- | Red stop button, stop marker, and single-live-seat witnesses.
module Axioma.Protocol.Stop
  ( stopTopic,
  )
where

import Axioma.Test (tempRoot)
import Circuit.Axioma.Test (Verbosity (..), checkV)
import Circuit.Category (K (..))
import Circuit.Channel (Channel (..), Step (..))
import Circuit.Post (OPost (..), Post (..), edge, from, node, post, to)
import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (forConcurrently)
import Control.Exception (IOException, try)
import Control.Monad (when)
import Data.Map qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Time (UTCTime)
import FreeAgent.Backend (commandBackend)
import FreeAgent.Bus (BPost', BusPost, OBusPost, Stamper, stamperPosts)
import FreeAgent.Bus.Log (commitPost, loadLog, readLogStrict)
import FreeAgent.Bus.State (BusState (..), acquireSeat, defaultBusState, loadBusState, readCursorAll, readTransaction, releaseSeat, saveBusState)
import FreeAgent.Cli.Stop (StopReport (..), resumeBus, stopBus, stopMarkerPath)
import FreeAgent.Protocol.Heartbeat (recordPid, writeRetirement)
import FreeAgent.Protocol.Runtime (AfterTurn (..), RuntimeAgents (..), RuntimeError (..), Seat (..), runSeat)
import System.Directory (doesFileExist, removePathForcibly)
import System.FilePath ((</>))
import System.Posix.Signals (nullSignal, signalProcess)
import System.Posix.Types (CPid)
import System.Process (ProcessHandle, createProcess, proc, terminateProcess, waitForProcess)
import System.Process qualified as Process
import System.Timeout (timeout)

stopTopic :: Verbosity -> IO [Bool]
stopTopic verbosity = do
  when (verbosity == Axioms) $ putStrLn "red stop button and single live seat"
  root <- tempRoot "free-agent-stop"
  TIO.writeFile (root </> "log.jsonl") ""
  initial <- loadLog root
  (committed, (_, input)) <- commitOne root initial (OPost ["probe"] ["seat"] [] "question")
  let sessionFile = root </> "seat.sid"
      cardFile = root </> "card.md"
  TIO.writeFile sessionFile "session-1\n"
  TIO.writeFile cardFile "card\n"
  (handle, pid, childPid) <- spawnSleeping (root </> "pid") (root </> "childpid")
  let bus = recordPid "seat" pid defaultBusState {busCursors = Map.singleton "seat" 0}
  _ <- saveBusState root bus
  stopped <- stopBus root Nothing
  _ <- timeout 2_000_000 (waitForProcess handle)
  stoppedAt <- loadBusState root
  stored <- readLogStrict (root </> "log.jsonl")
  alive <- pidAlive pid
  childAlive <- pidAlive childPid
  markerExists <- doesFileExist (stopMarkerPath root)
  sessionsSaved <- doesFileExist sessionFile
  cardSaved <- doesFileExist cardFile
  first <- loadLog root
  threadDelay 300_000
  second <- loadLog root
  let stable = length (stamperPosts first) == length (stamperPosts second)
  let cancelled = [p | p <- map snd stored, to p == ["cancelled"]]
      reportOk = case stopped of
        Right report ->
          stoppedSeats report == ["seat"]
            && length (cancelledPosts report) == 1
        Left _ -> False
      stateOk = case stoppedAt of
        Right state ->
          readCursorAll state "seat" >= 1
            && readTransaction state "seat" == Just (readCursorAll state "seat")
            && Set.member "seat" (busRetirements state)
        Left _ -> False
      evidenceOk = case cancelled of
        [p] -> from p == ["seat"] && edge p == [node input]
        _ -> False
  stopCheck <-
    checkV verbosity "stop kills the seat process group, cancels its batch, writes the marker and advances the cursor" $
      reportOk
        && stateOk
        && evidenceOk
        && markerExists
        && sessionsSaved
        && cardSaved
        && stable
        && not alive
        && not childAlive
        && length (stamperPosts committed) == 1

  let blockedBackend = commandBackend "/bin/sh" ["-c", "printf invoked > '" <> root </> "invoked'"]
  blocked <- timeout 5_000_000 (runSeat (runtimeAgents root) (Right bus) (Seat "seat" ["seat"] root) blockedBackend unitPromptAgent)
  invoked <- doesFileExist (root </> "invoked")
  markerBlockCheck <-
    checkV verbosity "the stop marker blocks seat startup before any backend invocation" $
      case blocked of
        Just (Left (RuntimeStopped _)) -> not invoked
        _ -> False
  resumed <- resumeBus root
  markerGone <- doesFileExist (stopMarkerPath root)
  resumedCheck <-
    checkV verbosity "stop --resume clears the marker" $
      resumed == Right () && not markerGone
  committedAfter <- loadLog root
  _ <- commitOne root committedAfter (OPost ["probe"] ["other"] [] "peer backlog")
  let restartBackend = commandBackend "/bin/sh" ["-c", "printf invoked > '" <> root </> "restart-invoked'"]
  restarted <- timeout 800_000 (runSeat (runtimeAgents root) stoppedAt (Seat "seat" ["seat"] root) restartBackend unitPromptAgent)
  restartInvoked <- doesFileExist (root </> "restart-invoked")
  restartCheck <-
    checkV verbosity "restart after stop does not replay peer-only backlog into a model turn" $
      restarted == Nothing && not restartInvoked
  removePathForcibly root

  liveRoot <- tempRoot "free-agent-single-live-seat"
  TIO.writeFile (liveRoot </> "log.jsonl") ""
  (liveHandle, livePid, _liveChild) <- spawnSleeping (liveRoot </> "pid") (liveRoot </> "childpid")
  let liveState = recordPid "seat" livePid defaultBusState
  _ <- saveBusState liveRoot liveState
  let liveBackend = commandBackend "/bin/sh" ["-c", "printf invoked > '" <> liveRoot </> "invoked'"]
  liveRefused <- timeout 5_000_000 (runSeat (runtimeAgents liveRoot) (Right liveState) (Seat "seat" ["seat"] liveRoot) liveBackend unitPromptAgent)
  liveInvoked <- doesFileExist (liveRoot </> "invoked")
  liveStateAfter <- loadBusState liveRoot
  singleLiveCheck <-
    checkV verbosity "a second start with a live pid refuses without invoking the backend or writing state" $
      case liveRefused of
        Just (Left (RuntimeSeatLive "seat" _)) ->
          not liveInvoked && liveStateAfter == Right liveState
        _ -> False
  _ <- try @IOException (terminateProcess liveHandle)
  _ <- waitForProcess liveHandle
  removePathForcibly liveRoot

  raceRoot <- tempRoot "free-agent-seat-acquisition-race"
  raceResults <- forConcurrently [1, 2] $ \candidatePid ->
    acquireSeat raceRoot defaultBusState "seat" candidatePid (const (pure True))
  acquisitionRaceCheck <-
    checkV verbosity "simultaneous seat acquisition has exactly one winner" $
      length [() | Right (Right _) <- raceResults] == 1
        && length [() | Right (Left _) <- raceResults] == 1
  removePathForcibly raceRoot

  let pidA = 4242 :: CPid
      pidB = 4243 :: CPid
      acquiredState = recordPid "seat" pidA defaultBusState
  releaseChecks <-
    sequence
      [ checkV verbosity "releaseSeat removes the caller's own recorded pid" $
          Map.lookup "seat" (busPids (releaseSeat "seat" pidA acquiredState)) == Nothing,
        checkV verbosity "releaseSeat leaves a pid re-acquired by another process alone" $
          Map.lookup "seat" (busPids (releaseSeat "seat" pidB acquiredState)) == Just pidA
      ]

  settledRoot <- tempRoot "free-agent-stop-settled"
  TIO.writeFile (settledRoot </> "log.jsonl") ""
  settledLog <- loadLog settledRoot
  _ <- commitOne settledRoot settledLog (OPost ["probe"] ["seat"] [] "question")
  (settledHandle, settledPid, _) <- spawnSleeping (settledRoot </> "pid") (settledRoot </> "childpid")
  let settledState =
        (recordPid "seat" settledPid defaultBusState)
          { busCursors = Map.singleton "seat" 1,
            busTransactions = Map.singleton "seat" 1
          }
  _ <- saveBusState settledRoot settledState
  settledStop <- stopBus settledRoot Nothing
  _ <- timeout 2_000_000 (waitForProcess settledHandle)
  settledAfter <- loadBusState settledRoot
  settledStored <- readLogStrict (settledRoot </> "log.jsonl")
  settledCheck <-
    checkV verbosity "stop with no in-flight batch leaves cursor, transaction and log untouched" $
      case (settledStop, settledAfter) of
        (Right report, Right current) ->
          null (cancelledPosts report)
            && readCursorAll current "seat" == 1
            && readTransaction current "seat" == Just 1
            && length settledStored == 1
        _ -> False
  removePathForcibly settledRoot

  retiredRoot <- tempRoot "free-agent-stop-retired"
  TIO.writeFile (retiredRoot </> "log.jsonl") ""
  (retiredHandle, retiredPid, _) <- spawnSleeping (retiredRoot </> "pid") (retiredRoot </> "childpid")
  let retiredState = writeRetirement "seat" (recordPid "seat" retiredPid defaultBusState)
  _ <- saveBusState retiredRoot retiredState
  retiredStop <- stopBus retiredRoot Nothing
  retiredAlive <- pidAlive retiredPid
  retiredCheck <-
    checkV verbosity "stop leaves a retired seat's live PID untouched" $
      case retiredStop of
        Right report -> null (stoppedSeats report) && null (cancelledPosts report) && retiredAlive
        Left _ -> False
  _ <- try @IOException (terminateProcess retiredHandle)
  _ <- waitForProcess retiredHandle
  removePathForcibly retiredRoot
  pure ([stopCheck, markerBlockCheck, resumedCheck, restartCheck, singleLiveCheck, acquisitionRaceCheck] <> releaseChecks <> [settledCheck, retiredCheck])

spawnSleeping :: FilePath -> FilePath -> IO (ProcessHandle, CPid, CPid)
spawnSleeping pidFile childPidFile = do
  (_, _, _, handle) <-
    createProcess
      (proc "/bin/sh" ["-c", "echo $$ > '" <> pidFile <> "'; sleep 30 & echo $! > '" <> childPidFile <> "'; wait"])
        { Process.create_group = True
        }
  threadDelay 150_000
  raw <- T.strip <$> TIO.readFile pidFile
  rawChild <- T.strip <$> TIO.readFile childPidFile
  pure
    ( handle,
      fromIntegral (read (T.unpack raw) :: Integer),
      fromIntegral (read (T.unpack rawChild) :: Integer)
    )

pidAlive :: CPid -> IO Bool
pidAlive pid = do
  result <- try @IOException (signalProcess nullSignal pid)
  pure $ case result of
    Right () -> True
    Left _ -> False

commitOne :: FilePath -> Stamper UTCTime -> OBusPost -> IO (Stamper UTCTime, BPost')
commitOne root state open = runK (step (commitPost root)) (state, open)

runtimeAgents :: FilePath -> RuntimeAgents
runtimeAgents root =
  RuntimeAgents
    { runtimeCheckpoint = Step (K (\((), bus) -> ((),) <$> saveBusState root bus)),
      runtimeReport =
        Channel
          (K (\((), _) -> pure ()))
          (K (\() -> pure ((), ())))
    }

unitPromptAgent :: Channel (,) (,) () T.Text () AfterTurn (K IO) [BusPost] [OBusPost]
unitPromptAgent =
  Channel
    (K (\(_, posts) -> pure (T.intercalate "\n" (map post posts))))
    (K (\() -> pure (CarryOn, [])))
