{-# LANGUAGE OverloadedStrings #-}

-- | Red stop button, stop marker, and single-live-seat witnesses.
module Axioma.Protocol.Stop
  ( stopTopic,
  )
where

import Axioma.Run (check)
import Axioma.Test (tempRoot)
import Bus.Log (BPost', BusPost, OBusPost, Stamper, commitStamper, fromCommitted, loadLog, readLogStrict, stamperPosts)
import Bus.Post (Post (..), unStamped)
import Bus.State (BoardState (..), defaultBoardState, loadBoardState, readCursorAll, readTransaction, saveBoardState)
import Circuit.Category (K (..))
import Circuit.Channel (Channel (..), Step (..))
import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (forConcurrently)
import Control.Exception (IOException, try)
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Time (UTCTime (..))
import Data.Time.Calendar (fromGregorian)
import FreeAgent.Backend (commandBackend)
import FreeAgent.Bus.Log (commitPost)
import FreeAgent.Cli.Stop
import FreeAgent.Protocol.Heartbeat
import FreeAgent.Protocol.Runtime (AfterTurn (..), RuntimeAgents (..), RuntimeError (..), Seat (..), runSeat)
import FreeAgent.SeatState (SeatState (..), acquireSeat, defaultSeatState, loadSeatState, releaseSeat, saveSeatState)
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
  [ Post ["probe"] ["active"] (Just 0) [] "in-flight",
    Post ["other"] ["other"] (Just 1) [] "peer",
    Post ["active"] ["active"] (Just 2) [] "self"
  ]

stopTestBoard :: BoardState
stopTestBoard =
  defaultBoardState
    { boardCursors = Map.fromList [("active", 0), ("dead", 0), ("idle", 0), ("retired", 0), ("zombie", 0)]
    }

stopTestSeats :: SeatState
stopTestSeats =
  defaultSeatState
    { seatPids =
        Map.fromList
          [ ("active", 1001 :: CPid),
            ("dead", 1004 :: CPid),
            ("idle", 1002 :: CPid),
            ("retired", 1003 :: CPid),
            ("zombie", 1005 :: CPid)
          ],
      seatRetirements = Set.singleton "retired"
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
  { swBus :: BoardState,
    swSeats :: SeatState,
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
    swUpdatedBus :: Maybe BoardState,
    swUpdatedSeats :: Maybe SeatState
  }

stopTestLegs :: StopLegs (Script StopTestWorld)
stopTestLegs =
  StopLegs
    { stopClock = Script $ \w -> (fixedStopClock, w),
      stopWriteMarker = \path content -> Script $ \w ->
        case swMarkerFail w of
          Just err -> (Left err, w {swOps = ("markerFail:" <> path) : swOps w})
          Nothing -> (Right (), w {swMarkerText = Just content, swOps = ("marker:" <> path) : swOps w}),
      stopReadStateNoLock = \_boardRoot _seatRoot -> Script $ \w ->
        (Right (swBus w, swSeats w), w {swOps = "readStateNoLock" : swOps w}),
      stopProbe = \_seats name ->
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
          Left _ -> ((st, (fixedStopClock, Post [] [] (Just 0) [] "invalid")), w),
      stopUpdateBoardState = \_root transition -> Script $ \w ->
        case swUpdateFail w of
          Just err -> (Left err, w {swOps = "updateBoardFail" : swOps w})
          Nothing ->
            let next = transition (swBus w)
             in ( Right (),
                  w
                    { swBus = next,
                      swUpdatedBus = Just next,
                      swOps = "updateBoardState" : swOps w
                    }
                ),
      stopUpdateSeatState = \_root transition -> Script $ \w ->
        case swUpdateFail w of
          Just err -> (Left err, w {swOps = "updateSeatFail" : swOps w})
          Nothing ->
            let next = transition (swSeats w)
             in ( Right (),
                  w
                    { swSeats = next,
                      swUpdatedSeats = Just next,
                      swOps = "updateSeatState" : swOps w
                    }
                ),
      stopTimeout = \_micros action -> Script $ \w ->
        if swTimeout w
          then (Nothing, w {swOps = "timeout" : swOps w})
          else
            let (a, w') = runScript action w
             in (Just a, w')
    }

stopPlanWitness :: (SeatState -> StopPlan -> Map Text (Maybe Heartbeat) -> [Text]) -> Bool
stopPlanWitness effective =
  let plan = planStop Nothing stopTestSeats
      targeted = planStop (Just "active") stopTestSeats
      stopped = effective stopTestSeats plan stopTestHeartbeats
   in stopCandidates plan == ["active", "dead", "idle", "retired", "zombie"]
        && stopProbeSeats plan == ["active", "dead", "idle", "zombie"]
        && stopCandidates targeted == ["active"]
        && stopProbeSeats targeted == ["active"]
        && stopped == ["active", "idle"]
        && "retired" `notElem` stopped

mutantRetireLiveSeat :: SeatState -> StopPlan -> Map Text (Maybe Heartbeat) -> [Text]
mutantRetireLiveSeat _ plan probes =
  [ name
  | name <- stopCandidates plan,
    case Map.lookup name probes of
      Just (Just hb) | heartbeatAlive hb == Just True -> True
      _ -> False
  ]

stopTransitionWitness :: (BoardState -> [Text] -> [BusPost] -> StopTransition) -> Bool
stopTransitionWitness planTransition =
  let stopped = ["active", "idle"]
      transition = planTransition stopTestBoard stopped stopTestPosts
      advanced = Map.keysSet (stopNextCursors transition)
      evidenced = Set.fromList (map fst (stopCancelEvidence transition))
   in stopStoppedSeats transition == stopped
        && stopInFlights transition == Map.fromList [("active", [0]), ("idle", [])]
        && stopCancelEvidence transition == [("active", unStamped ["active"] ["cancelled"] [0] "")]
        && stopNextCursors transition == Map.fromList [("active", 1)]
        && stopRetireSeats transition == stopped
        && advanced == evidenced

mutantMissInFlight :: BoardState -> [Text] -> [BusPost] -> StopTransition
mutantMissInFlight bus stopped _posts = planStopTransition bus stopped []

mutantAdvanceCursorWithoutEvidence :: BoardState -> [Text] -> [BusPost] -> StopTransition
mutantAdvanceCursorWithoutEvidence bus stopped posts =
  let transition = planStopTransition bus stopped posts
   in transition {stopCancelEvidence = []}

stopApplyWitness :: ((BoardState, SeatState) -> StopTransition -> (BoardState, SeatState)) -> Bool
stopApplyWitness apply =
  let transition = planStopTransition stopTestBoard ["active", "idle"] stopTestPosts
      (board, seats) = apply (stopTestBoard, stopTestSeats) transition
   in readCursorAll board "active" == 1
        && readTransaction board "active" == Just 1
        && readCursorAll board "idle" == 0
        && readTransaction board "idle" == Nothing
        && Set.member "active" (seatRetirements seats)
        && Set.member "idle" (seatRetirements seats)
        && Set.member "retired" (seatRetirements seats)
        && not (Set.member "dead" (seatRetirements seats))
        && Map.lookup "active" (seatPids seats) == Just 1001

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
  let state0 = stopBegin Nothing stopTestBoard stopTestSeats
      state1 = stopRecordProbes stopTestHeartbeats state0
      stopped = stopEffectiveSeats stopTestSeats (stopPlan state1) (stopProbes state1)
      state2 = stopMarkTerminated state1
      transition = planStopTransition stopTestBoard stopped stopTestPosts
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
              { swBus = stopTestBoard,
                swSeats = stopTestSeats,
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
                swUpdatedBus = Nothing,
                swUpdatedSeats = Nothing
              }
          (result, final) = runScript (stopMarkedWith stopTestLegs "/script-stop" "/script-seats" Nothing) world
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
              node (snd stored) == Just 3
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
          stateOk = case (swUpdatedBus final, swUpdatedSeats final) of
            (Just board, Just seats) ->
              readCursorAll board "active" == 1
                && readTransaction board "active" == Just 1
                && readCursorAll board "idle" == 0
                && readTransaction board "idle" == Nothing
                && Set.member "active" (seatRetirements seats)
                && Set.member "idle" (seatRetirements seats)
                && not (Set.member "dead" (seatRetirements seats))
                && not (Set.member "zombie" (seatRetirements seats))
            _ -> False
       in reportOk
            && evidenceOk
            && stateOk
            && signals == expectedSignals
            && reverse (swDelays final) == [200_000, 200_000]
            && "probe:retired" `notElem` ops
            && "probe:active" `elem` ops
            && "probe:dead" `elem` ops
            && "loadLog" `elem` ops
            && take 2 (dropWhile (/= "updateBoardState") ops) == ["updateBoardState", "updateSeatState"]
            && not (swTimeout final)

stopScriptedTimeoutWitness :: Bool
stopScriptedTimeoutWitness =
  case fromCommitted [(fixedStopClock, p) | p <- stopTestPosts] of
    Left _ -> False
    Right stamper ->
      let world =
            StopTestWorld
              { swBus = stopTestBoard,
                swSeats = stopTestSeats,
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
                swUpdatedBus = Nothing,
                swUpdatedSeats = Nothing
              }
          (result, final) = runScript (stopMarkedWith stopTestLegs "/script-stop" "/script-seats" Nothing) world
       in case result of
            Left why ->
              why == "stop: seats killed and marker written, but board settlement timed out on the state lock"
                && swUpdatedBus final == Nothing
                && swUpdatedSeats final == Nothing
                && "timeout" `elem` swOps final
            Right _ -> False

stopScriptedMarkerWitness :: Bool
stopScriptedMarkerWitness =
  case fromCommitted [(fixedStopClock, p) | p <- stopTestPosts] of
    Left _ -> False
    Right stamper ->
      let baseWorld =
            StopTestWorld
              { swBus = stopTestBoard,
                swSeats = stopTestSeats,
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
                swUpdatedBus = Nothing,
                swUpdatedSeats = Nothing
              }
          (okResult, okWorld) = runScript (stopMarkStopWith stopTestLegs "/script-stop") baseWorld
          failWorld = baseWorld {swMarkerFail = Just "disk full"}
          (failResult, _) = runScript (stopMarkStopWith stopTestLegs "/script-stop") failWorld
       in okResult == Right ()
            && swMarkerText okWorld == Just (stopMarkerText fixedStopClock)
            && failResult == Left "disk full"

stopTopic :: IO [Bool]
stopTopic = do
  putStrLn "red stop button and single live seat"
  root <- tempRoot "free-agent-stop"
  TIO.writeFile (root </> "log.jsonl") ""
  initial <- loadLog root
  (committed, (_, input)) <- commitOne root initial (unStamped ["probe"] ["seat"] [] "question")
  let sessionFile = root </> "seat.sid"
      cardFile = root </> "card.md"
  TIO.writeFile sessionFile "session-1\n"
  TIO.writeFile cardFile "card\n"
  (handle, pid, childPid) <- spawnSleeping (root </> "pid") (root </> "childpid")
  let board = defaultBoardState {boardCursors = Map.singleton "seat" 0}
      seats = recordPid "seat" pid defaultSeatState
  _ <- saveBoardState root board
  _ <- saveSeatState root seats
  stopped <- stopBus root root Nothing
  _ <- timeout 2_000_000 (waitForProcess handle)
  stoppedBoard <- loadBoardState root
  stoppedSeatsState <- loadSeatState root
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
      stateOk = case (stoppedBoard, stoppedSeatsState) of
        (Right state, Right seatState) ->
          readCursorAll state "seat" >= 1
            && readTransaction state "seat" == Just (readCursorAll state "seat")
            && Set.member "seat" (seatRetirements seatState)
        _ -> False
      evidenceOk = case cancelled of
        [p] -> from p == ["seat"] && edge p == maybe [] pure (node input)
        _ -> False
  stopCheck <-
    check "stop kills the seat process group, cancels its batch, writes the marker and advances the cursor" $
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
  blocked <- timeout 5_000_000 (runSeat (runtimeAgents root) (Right (board, seats)) (Seat "seat" ["seat"] root root) blockedBackend unitPromptAgent)
  invoked <- doesFileExist (root </> "invoked")
  markerBlockCheck <-
    check "the stop marker blocks seat startup before any backend invocation" $
      case blocked of
        Just (Left (RuntimeStopped _)) -> not invoked
        _ -> False
  resumed <- resumeBus root
  markerGone <- doesFileExist (stopMarkerPath root)
  resumedCheck <-
    check "stop --resume clears the marker" $
      resumed == Right () && not markerGone
  committedAfter <- loadLog root
  _ <- commitOne root committedAfter (unStamped ["probe"] ["other"] [] "peer backlog")
  let restartBackend = commandBackend "/bin/sh" ["-c", "printf invoked > '" <> root </> "restart-invoked'"]
  restarted <- timeout 800_000 (runSeat (runtimeAgents root) ((,) <$> stoppedBoard <*> stoppedSeatsState) (Seat "seat" ["seat"] root root) restartBackend unitPromptAgent)
  restartInvoked <- doesFileExist (root </> "restart-invoked")
  restartCheck <-
    check "restart after stop does not replay peer-only backlog into a model turn" $
      restarted == Nothing && not restartInvoked
  removePathForcibly root

  liveRoot <- tempRoot "free-agent-single-live-seat"
  TIO.writeFile (liveRoot </> "log.jsonl") ""
  (liveHandle, livePid, _liveChild) <- spawnSleeping (liveRoot </> "pid") (liveRoot </> "childpid")
  let liveState = recordPid "seat" livePid defaultSeatState
  _ <- saveSeatState liveRoot liveState
  let liveBackend = commandBackend "/bin/sh" ["-c", "printf invoked > '" <> liveRoot </> "invoked'"]
  liveRefused <- timeout 5_000_000 (runSeat (runtimeAgents liveRoot) (Right (defaultBoardState, liveState)) (Seat "seat" ["seat"] liveRoot liveRoot) liveBackend unitPromptAgent)
  liveInvoked <- doesFileExist (liveRoot </> "invoked")
  liveStateAfter <- loadSeatState liveRoot
  singleLiveCheck <-
    check "a second start with a live pid refuses without invoking the backend or writing state" $
      case liveRefused of
        Just (Left (RuntimeSeatLive "seat" _)) ->
          not liveInvoked && liveStateAfter == Right liveState
        _ -> False
  _ <- try @IOException (terminateProcess liveHandle)
  _ <- waitForProcess liveHandle
  removePathForcibly liveRoot

  raceRoot <- tempRoot "free-agent-seat-acquisition-race"
  raceResults <- forConcurrently [1, 2] $ \candidatePid ->
    acquireSeat raceRoot defaultSeatState "seat" candidatePid (const (pure True))
  acquisitionRaceCheck <-
    check "simultaneous seat acquisition has exactly one winner" $
      length [() | Right (Right _) <- raceResults] == 1
        && length [() | Right (Left _) <- raceResults] == 1
  removePathForcibly raceRoot

  let pidA = 4242 :: CPid
      pidB = 4243 :: CPid
      acquiredState = recordPid "seat" pidA defaultSeatState
  releaseChecks <-
    sequence
      [ check "releaseSeat removes the caller's own recorded pid" $
          Map.lookup "seat" (seatPids (releaseSeat "seat" pidA acquiredState)) == Nothing,
        check "releaseSeat leaves a pid re-acquired by another process alone" $
          Map.lookup "seat" (seatPids (releaseSeat "seat" pidB acquiredState)) == Just pidA
      ]

  settledRoot <- tempRoot "free-agent-stop-settled"
  TIO.writeFile (settledRoot </> "log.jsonl") ""
  settledLog <- loadLog settledRoot
  _ <- commitOne settledRoot settledLog (unStamped ["probe"] ["seat"] [] "question")
  (settledHandle, settledPid, _) <- spawnSleeping (settledRoot </> "pid") (settledRoot </> "childpid")
  let settledBoard =
        defaultBoardState
          { boardCursors = Map.singleton "seat" 1,
            boardTransactions = Map.singleton "seat" 1
          }
      settledSeats = recordPid "seat" settledPid defaultSeatState
  _ <- saveBoardState settledRoot settledBoard
  _ <- saveSeatState settledRoot settledSeats
  settledStop <- stopBus settledRoot settledRoot Nothing
  _ <- timeout 2_000_000 (waitForProcess settledHandle)
  settledAfter <- loadBoardState settledRoot
  settledStored <- readLogStrict (settledRoot </> "log.jsonl")
  settledCheck <-
    check "stop with no in-flight batch leaves cursor, transaction and log untouched" $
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
  let retiredState = writeRetirement "seat" (recordPid "seat" retiredPid defaultSeatState)
  _ <- saveSeatState retiredRoot retiredState
  retiredStop <- stopBus retiredRoot retiredRoot Nothing
  retiredAlive <- pidAlive retiredPid
  retiredCheck <-
    check "stop leaves a retired seat's live PID untouched" $
      case retiredStop of
        Right report -> null (stoppedSeats report) && null (cancelledPosts report) && retiredAlive
        Left _ -> False
  _ <- try @IOException (terminateProcess retiredHandle)
  _ <- waitForProcess retiredHandle
  removePathForcibly retiredRoot
  putStrLn "stop policy transitions and scripted legs"
  policyChecks <-
    sequence
      [ check "pure stop plan selects candidates and non-retired probe seats" (stopPlanWitness stopEffectiveSeats),
        check "named mutation: ignoring retirement treats a retired live seat as live and fails the retirement skip witness" $
          stopPlanWitness stopEffectiveSeats && not (stopPlanWitness mutantRetireLiveSeat),
        check "pure transition derives in-flight ids, cancel evidence, cursor advances and retire set" (stopTransitionWitness planStopTransition),
        check "named mutation: missing in-flight ids fails the stop transition witness" $
          stopTransitionWitness planStopTransition && not (stopTransitionWitness mutantMissInFlight),
        check "named mutation: advancing cursor without cancelled evidence fails the stop transition witness" $
          stopTransitionWitness planStopTransition && not (stopTransitionWitness mutantAdvanceCursorWithoutEvidence),
        check "process-group signal targets are negate pid then pid" (stopSignalWitness stopSignalTargets),
        check "named mutation: wrong process group (pid only) fails the signal target witness" $
          stopSignalWitness stopSignalTargets && not (stopSignalWitness mutantWrongProcessGroup),
        check "stop transition advances cursor/transaction only for in-flight seats and retires stopped seats" (stopApplyWitness applyStopTransition),
        check "explicit StopState phase lifecycle tracks selected/probed/terminated/evidence/saved" stopLifecycleWitness,
        check "scripted stop runner signals groups, skips retired seats, commits evidence and updates state" stopScriptedWitness,
        check "scripted stop state-update timeout returns the timeout error and leaves state unsaved" stopScriptedTimeoutWitness,
        check "scripted marker leg preserves marker text and failure propagation" stopScriptedMarkerWitness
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
    { runtimeCheckpoint = Step (K (\((), bus) -> ((),) <$> saveBoardState root bus)),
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
