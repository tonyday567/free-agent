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
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Time (UTCTime (..))
import Data.Time.Calendar (fromGregorian)
import FreeAgent.Backend (commandBackend)
import FreeAgent.Bus (BPost', BusPost, OBusPost, Stamper, commitStamper, fromCommitted, stamperPosts)
import FreeAgent.Bus.Log (commitPost, loadLog, readLogStrict)
import FreeAgent.Bus.State (BusState (..), acquireSeat, defaultBusState, loadBusState, readCursorAll, readTransaction, releaseSeat, saveBusState)
import FreeAgent.Cli.Stop
import FreeAgent.Protocol.Heartbeat
import FreeAgent.Protocol.Runtime (AfterTurn (..), RuntimeAgents (..), RuntimeError (..), Seat (..), runSeat)
import System.Directory (doesFileExist, removePathForcibly)
import System.FilePath ((</>))
import System.Posix.Signals (nullSignal, signalProcess)
import System.Posix.Types (CPid)
import System.Process (ProcessHandle, createProcess, proc, terminateProcess, waitForProcess)
import System.Process qualified as Process
import System.Timeout (timeout)

newtype Script s a = Script {runScript :: s -> (a, s)}

instance Functor (Script s) where
  fmap f (Script g) = Script $ \s -> let (a, s') = g s in (f a, s')

instance Applicative (Script s) where
  pure a = Script $ \s -> (a, s)
  Script f <*> Script x =
    Script $ \s ->
      let (g, s1) = f s
          (a, s2) = x s1
       in (g a, s2)

instance Monad (Script s) where
  Script x >>= f =
    Script $ \s ->
      let (a, s1) = x s
       in runScript (f a) s1

scriptModify :: (s -> s) -> Script s ()
scriptModify f = Script $ \s -> ((), f s)

fixedStopClock :: UTCTime
fixedStopClock = UTCTime (fromGregorian 2026 12 20) 0

stopTestPosts :: [BusPost]
stopTestPosts =
  [ Post ["probe"] ["active"] 0 [] "in-flight",
    Post ["other"] ["other"] 1 [] "peer",
    Post ["active"] ["active"] 2 [] "self"
  ]

stopTestBus :: BusState
stopTestBus =
  defaultBusState
    { busPids =
        Map.fromList
          [ ("active", 1001 :: CPid),
            ("dead", 1004 :: CPid),
            ("idle", 1002 :: CPid),
            ("retired", 1003 :: CPid),
            ("zombie", 1005 :: CPid)
          ],
      busCursors = Map.fromList [("active", 0), ("dead", 0), ("idle", 0), ("retired", 0), ("zombie", 0)],
      busRetirements = Set.singleton "retired"
    }

stopTestHeartbeats :: Map Text (Maybe Heartbeat)
stopTestHeartbeats =
  Map.fromList
    [ ("active", Just (Heartbeat 1001 (Just True))),
      ("dead", Just (Heartbeat 1004 (Just False))),
      ("idle", Just (Heartbeat 1002 (Just True))),
      ("retired", Just (Heartbeat 1003 (Just True))),
      ("zombie", Just (Heartbeat 1005 (Just False)))
    ]

data StopTestWorld = StopTestWorld
  { swBus :: BusState,
    swMarkerText :: Maybe Text,
    swMarkerFail :: Maybe Text,
    swHeartbeats :: Map Text (Maybe Heartbeat),
    swAliveAfterTerm :: Map CPid Bool,
    swLog :: Stamper UTCTime,
    swCommitted :: [BPost'],
    swOps :: [String],
    swSignals :: [(StopSignal, CPid)],
    swDelays :: [Int],
    swTimeout :: Bool,
    swUpdateFail :: Maybe Text,
    swUpdatedBus :: Maybe BusState
  }

stopTestLegs :: StopLegs (Script StopTestWorld)
stopTestLegs =
  StopLegs
    { stopClock = Script $ \w -> (fixedStopClock, w),
      stopWriteMarker = \path content -> Script $ \w ->
        case swMarkerFail w of
          Just err -> (Left err, w {swOps = ("markerFail:" <> path) : swOps w})
          Nothing -> (Right (), w {swMarkerText = Just content, swOps = ("marker:" <> path) : swOps w}),
      stopReadStateNoLock = \_root -> Script $ \w -> (Right (swBus w), w {swOps = "readStateNoLock" : swOps w}),
      stopProbe = \_bus name ->
        Script $ \w ->
          (Map.findWithDefault Nothing name (swHeartbeats w), w {swOps = ("probe:" <> T.unpack name) : swOps w}),
      stopDelay = \micros ->
        scriptModify $ \w ->
          w
            { swDelays = micros : swDelays w,
              swOps = ("delay:" <> show micros) : swOps w
            },
      stopSendSignal = \sig pid ->
        scriptModify $ \w ->
          w
            { swSignals = (sig, pid) : swSignals w,
              swOps = ("signal:" <> show sig <> ":" <> show pid) : swOps w
            },
      stopPidAlive = \pid ->
        Script $ \w ->
          (Map.findWithDefault False pid (swAliveAfterTerm w), w {swOps = ("alive:" <> show pid) : swOps w}),
      stopLoadLog = \_root -> Script $ \w -> (swLog w, w {swOps = "loadLog" : swOps w}),
      stopCommit = \_root st open -> Script $ \w ->
        case commitStamper fixedStopClock (st, open) of
          Right (next, stored) ->
            ( (next, stored),
              w
                { swCommitted = stored : swCommitted w,
                  swOps = "commit" : swOps w
                }
            )
          Left _ -> ((st, (fixedStopClock, Post [] [] 0 [] "invalid")), w),
      stopUpdateState = \_root transition -> Script $ \w ->
        case swUpdateFail w of
          Just err -> (Left err, w {swOps = "updateFail" : swOps w})
          Nothing ->
            let next = transition (swBus w)
             in ( Right (),
                  w
                    { swBus = next,
                      swUpdatedBus = Just next,
                      swOps = "updateState" : swOps w
                    }
                ),
      stopTimeout = \_micros action -> Script $ \w ->
        if swTimeout w
          then (Nothing, w {swOps = "timeout" : swOps w})
          else
            let (a, w') = runScript action w
             in (Just a, w')
    }

stopPlanWitness :: (BusState -> StopPlan -> Map Text (Maybe Heartbeat) -> [Text]) -> Bool
stopPlanWitness effective =
  let plan = planStop Nothing stopTestBus
      targeted = planStop (Just "active") stopTestBus
      stopped = effective stopTestBus plan stopTestHeartbeats
   in stopCandidates plan == ["active", "dead", "idle", "retired", "zombie"]
        && stopProbeSeats plan == ["active", "dead", "idle", "zombie"]
        && stopCandidates targeted == ["active"]
        && stopProbeSeats targeted == ["active"]
        && stopped == ["active", "idle"]
        && "retired" `notElem` stopped

mutantRetireLiveSeat :: BusState -> StopPlan -> Map Text (Maybe Heartbeat) -> [Text]
mutantRetireLiveSeat _ plan probes =
  [ name
  | name <- stopCandidates plan,
    case Map.lookup name probes of
      Just (Just hb) | heartbeatAlive hb == Just True -> True
      _ -> False
  ]

stopTransitionWitness :: (BusState -> [Text] -> [BusPost] -> StopTransition) -> Bool
stopTransitionWitness planTransition =
  let stopped = ["active", "idle"]
      transition = planTransition stopTestBus stopped stopTestPosts
      advanced = Map.keysSet (stopNextCursors transition)
      evidenced = Set.fromList (map fst (stopCancelEvidence transition))
   in stopStoppedSeats transition == stopped
        && stopInFlights transition == Map.fromList [("active", [0]), ("idle", [])]
        && stopCancelEvidence transition == [("active", OPost ["active"] ["cancelled"] [0] "")]
        && stopNextCursors transition == Map.fromList [("active", 1)]
        && stopRetireSeats transition == stopped
        && advanced == evidenced

mutantMissInFlight :: BusState -> [Text] -> [BusPost] -> StopTransition
mutantMissInFlight bus stopped _posts = planStopTransition bus stopped []

mutantAdvanceCursorWithoutEvidence :: BusState -> [Text] -> [BusPost] -> StopTransition
mutantAdvanceCursorWithoutEvidence bus stopped posts =
  let transition = planStopTransition bus stopped posts
   in transition {stopCancelEvidence = []}

stopApplyWitness :: (BusState -> StopTransition -> BusState) -> Bool
stopApplyWitness apply =
  let transition = planStopTransition stopTestBus ["active", "idle"] stopTestPosts
      bus = apply stopTestBus transition
   in readCursorAll bus "active" == 1
        && readTransaction bus "active" == Just 1
        && readCursorAll bus "idle" == 0
        && readTransaction bus "idle" == Nothing
        && Set.member "active" (busRetirements bus)
        && Set.member "idle" (busRetirements bus)
        && Set.member "retired" (busRetirements bus)
        && not (Set.member "dead" (busRetirements bus))
        && Map.lookup "active" (busPids bus) == Just 1001

stopSignalWitness :: (CPid -> [CPid]) -> Bool
stopSignalWitness targets =
  let pid = 4242 :: CPid
      got = targets pid
   in got == [negatePid pid, pid]
        && negatePid pid < 0
        && negatePid pid /= pid

mutantWrongProcessGroup :: CPid -> [CPid]
mutantWrongProcessGroup pid = [pid]

stopLifecycleWitness :: Bool
stopLifecycleWitness =
  let state0 = stopBegin Nothing stopTestBus
      state1 = stopRecordProbes stopTestHeartbeats state0
      stopped = stopEffectiveSeats stopTestBus (stopPlan state1) (stopProbes state1)
      state2 = stopMarkTerminated state1
      transition = planStopTransition stopTestBus stopped stopTestPosts
      state3 = stopRecordTransition transition state2
      state4 = stopRecordEvidence [3] state3
      state5 = stopMarkSaved state4
   in stopPhase state0 == StopSelected
        && stopPhase state1 == StopProbed
        && stopPhase state2 == StopTerminated
        && stopPhase state4 == StopEvidenceCommitted
        && stopPhase state5 == StopStateSaved
        && stopTransitionPlan state5 == Just transition
        && stopEvidenceIds state5 == [3]

stopScriptedWitness :: Bool
stopScriptedWitness =
  case fromCommitted [(fixedStopClock, p) | p <- stopTestPosts] of
    Left _ -> False
    Right stamper ->
      let world =
            StopTestWorld
              { swBus = stopTestBus,
                swMarkerText = Nothing,
                swMarkerFail = Nothing,
                swHeartbeats = stopTestHeartbeats,
                swAliveAfterTerm = Map.fromList [(1001, False), (1002, True)],
                swLog = stamper,
                swCommitted = [],
                swOps = [],
                swSignals = [],
                swDelays = [],
                swTimeout = False,
                swUpdateFail = Nothing,
                swUpdatedBus = Nothing
              }
          (result, final) = runScript (stopMarkedWith stopTestLegs "/script-stop" Nothing) world
          ops = reverse (swOps final)
          signals = reverse (swSignals final)
          expectedSignals =
            [ (StopTERM, negatePid 1001),
              (StopTERM, 1001),
              (StopTERM, negatePid 1002),
              (StopTERM, 1002),
              (StopKILL, negatePid 1002),
              (StopKILL, 1002)
            ]
          evidenceOk = case swCommitted final of
            [stored] ->
              node (snd stored) == 3
                && from (snd stored) == ["active"]
                && to (snd stored) == ["cancelled"]
                && edge (snd stored) == [0]
            _ -> False
          reportOk = case result of
            Right report ->
              stoppedSeats report == ["active", "idle"]
                && cancelledPosts report == [3]
                && stopMarker report == stopMarkerPath "/script-stop"
            Left _ -> False
          stateOk = case swUpdatedBus final of
            Nothing -> False
            Just bus ->
              readCursorAll bus "active" == 1
                && readTransaction bus "active" == Just 1
                && readCursorAll bus "idle" == 0
                && readTransaction bus "idle" == Nothing
                && Set.member "active" (busRetirements bus)
                && Set.member "idle" (busRetirements bus)
                && not (Set.member "dead" (busRetirements bus))
                && not (Set.member "zombie" (busRetirements bus))
       in reportOk
            && evidenceOk
            && stateOk
            && signals == expectedSignals
            && reverse (swDelays final) == [200_000, 200_000]
            && "probe:retired" `notElem` ops
            && "probe:active" `elem` ops
            && "probe:dead" `elem` ops
            && "loadLog" `elem` ops
            && "updateState" `elem` ops
            && not (swTimeout final)

stopScriptedTimeoutWitness :: Bool
stopScriptedTimeoutWitness =
  case fromCommitted [(fixedStopClock, p) | p <- stopTestPosts] of
    Left _ -> False
    Right stamper ->
      let world =
            StopTestWorld
              { swBus = stopTestBus,
                swMarkerText = Nothing,
                swMarkerFail = Nothing,
                swHeartbeats = stopTestHeartbeats,
                swAliveAfterTerm = Map.fromList [(1001, False), (1002, False)],
                swLog = stamper,
                swCommitted = [],
                swOps = [],
                swSignals = [],
                swDelays = [],
                swTimeout = True,
                swUpdateFail = Nothing,
                swUpdatedBus = Nothing
              }
          (result, final) = runScript (stopMarkedWith stopTestLegs "/script-stop" Nothing) world
       in case result of
            Left why ->
              why == "stop: seats killed and marker written, but state update timed out on the state lock"
                && swUpdatedBus final == Nothing
                && "timeout" `elem` swOps final
            Right _ -> False

stopScriptedMarkerWitness :: Bool
stopScriptedMarkerWitness =
  case fromCommitted [(fixedStopClock, p) | p <- stopTestPosts] of
    Left _ -> False
    Right stamper ->
      let baseWorld =
            StopTestWorld
              { swBus = stopTestBus,
                swMarkerText = Nothing,
                swMarkerFail = Nothing,
                swHeartbeats = stopTestHeartbeats,
                swAliveAfterTerm = Map.empty,
                swLog = stamper,
                swCommitted = [],
                swOps = [],
                swSignals = [],
                swDelays = [],
                swTimeout = False,
                swUpdateFail = Nothing,
                swUpdatedBus = Nothing
              }
          (okResult, okWorld) = runScript (stopMarkStopWith stopTestLegs "/script-stop") baseWorld
          failWorld = baseWorld {swMarkerFail = Just "disk full"}
          (failResult, _) = runScript (stopMarkStopWith stopTestLegs "/script-stop") failWorld
       in okResult == Right ()
            && swMarkerText okWorld == Just (stopMarkerText fixedStopClock)
            && failResult == Left "disk full"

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
  when (verbosity == Axioms) $ putStrLn "stop policy transitions and scripted legs"
  policyChecks <-
    sequence
      [ checkV verbosity "pure stop plan selects candidates and non-retired probe seats" (stopPlanWitness stopEffectiveSeats),
        checkV verbosity "named mutation: ignoring retirement treats a retired live seat as live and fails the retirement skip witness" $
          stopPlanWitness stopEffectiveSeats && not (stopPlanWitness mutantRetireLiveSeat),
        checkV verbosity "pure transition derives in-flight ids, cancel evidence, cursor advances and retire set" (stopTransitionWitness planStopTransition),
        checkV verbosity "named mutation: missing in-flight ids fails the stop transition witness" $
          stopTransitionWitness planStopTransition && not (stopTransitionWitness mutantMissInFlight),
        checkV verbosity "named mutation: advancing cursor without cancelled evidence fails the stop transition witness" $
          stopTransitionWitness planStopTransition && not (stopTransitionWitness mutantAdvanceCursorWithoutEvidence),
        checkV verbosity "process-group signal targets are negate pid then pid" (stopSignalWitness stopSignalTargets),
        checkV verbosity "named mutation: wrong process group (pid only) fails the signal target witness" $
          stopSignalWitness stopSignalTargets && not (stopSignalWitness mutantWrongProcessGroup),
        checkV verbosity "stop transition advances cursor/transaction only for in-flight seats and retires stopped seats" (stopApplyWitness applyStopTransition),
        checkV verbosity "explicit StopState phase lifecycle tracks selected/probed/terminated/evidence/saved" stopLifecycleWitness,
        checkV verbosity "scripted stop runner signals groups, skips retired seats, commits evidence and updates state" stopScriptedWitness,
        checkV verbosity "scripted stop state-update timeout returns the timeout error and leaves state unsaved" stopScriptedTimeoutWitness,
        checkV verbosity "scripted marker leg preserves marker text and failure propagation" stopScriptedMarkerWitness
      ]
  pure ([stopCheck, markerBlockCheck, resumedCheck, restartCheck, singleLiveCheck, acquisitionRaceCheck] <> releaseChecks <> [settledCheck, retiredCheck] <> policyChecks)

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
