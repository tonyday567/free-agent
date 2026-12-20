{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}

-- | The red stop button: stop every live seat under a bus root, cancel its
-- in-flight batch, and leave a marker that blocks relaunch until cleared.
--
-- Pure 'StopPlan'/'StopTransition' transitions own candidates, in-flight ids,
-- cancelled evidence, cursor/transaction advances and retirement. The stop
-- lifecycle is explicit in 'StopState'/'StopPhase'; named 'StopLegs' supply
-- only marker, clock, probe, signal, log/commit, state-update and timeout
-- effects. Production uses 'ioStopLegs' and scripted witnesses substitute legs
-- without rewriting callers.
module FreeAgent.Cli.Stop
  ( StopReport (..),
    stopMarkerPath,
    stopBus,
    stopMarkedBus,
    resumeBus,
    StopPlan (..),
    StopTransition (..),
    StopPhase (..),
    StopState (..),
    StopSignal (..),
    StopLegs (..),
    ioStopLegs,
    stopMarkerText,
    stopMarkStopWith,
    stopMarkedWith,
    planStop,
    stopInFlightIds,
    stopEffectiveSeats,
    planStopTransition,
    applyStopTransition,
    stopSignalTargets,
    negatePid,
    stopBegin,
    stopRecordProbes,
    stopMarkTerminated,
    stopRecordTransition,
    stopRecordEvidence,
    stopMarkSaved,
  )
where

import Circuit.Category (K (..))
import Circuit.Channel (Step (..))
import Circuit.Post (OPost (..), Post (..), from, node, to)
import Control.Concurrent (threadDelay)
import Control.Exception (IOException, try)
import Control.Monad (mapM_)
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Time.Clock (UTCTime, getCurrentTime)
import FreeAgent.Bus (BPost', BusPost, OBusPost, Stamper, stamperPosts)
import FreeAgent.Bus.Log (commitPost, loadLog)
import FreeAgent.Bus.State
  ( BusState (..),
    decodeBusState,
    defaultBusState,
    modifyBusState,
    readCursorAll,
    writeCursor,
    writeTransaction,
  )
import FreeAgent.Protocol.Heartbeat (Heartbeat (..), readHeartbeat, readRetirement, writeRetirement)
import Numeric.Natural (Natural)
import System.Directory (doesFileExist, makeAbsolute, removeFile)
import System.FilePath ((</>))
import System.IO.Error (isDoesNotExistError, isPermissionError)
import System.Posix.Signals (Signal, nullSignal, sigKILL, sigTERM, signalProcess)
import System.Posix.Types (CPid)
import System.Timeout (timeout)

data StopReport = StopReport
  { stoppedSeats :: [Text],
    cancelledPosts :: [Natural],
    stopMarker :: FilePath
  }
  deriving (Eq, Show)

stopMarkerPath :: FilePath -> FilePath
stopMarkerPath root = root </> "stopped"

-- | Pure candidate and probe selection from the unlocked state snapshot.
data StopPlan = StopPlan
  { stopCandidates :: [Text],
    stopProbeSeats :: [Text]
  }
  deriving (Eq, Show)

-- | Pure evidence/cursor/retirement plan. 'stopCancelEvidence' pairs each
-- cancelled seat with the evidence row to append; 'stopNextCursors' only
-- contains seats with a non-empty in-flight batch.
data StopTransition = StopTransition
  { stopStoppedSeats :: [Text],
    stopInFlights :: Map Text [Natural],
    stopCancelEvidence :: [(Text, OBusPost)],
    stopNextCursors :: Map Text Natural,
    stopRetireSeats :: [Text]
  }
  deriving (Eq, Show)

data StopPhase
  = StopSelected
  | StopProbed
  | StopTerminated
  | StopEvidenceCommitted
  | StopStateSaved
  deriving (Eq, Show)

-- | Explicit stop lifecycle state threaded by the runner and pure witnesses.
data StopState = StopState
  { stopPhase :: StopPhase,
    stopTarget :: Maybe Text,
    stopBusState :: BusState,
    stopPlan :: StopPlan,
    stopProbes :: Map Text (Maybe Heartbeat),
    stopTransitionPlan :: Maybe StopTransition,
    stopEvidenceIds :: [Natural]
  }
  deriving (Eq, Show)

data StopSignal = StopTERM | StopKILL
  deriving (Eq, Show)

-- | Named effect legs for stop/heartbeat operations.
data StopLegs m = StopLegs
  { stopClock :: m UTCTime,
    stopWriteMarker :: FilePath -> Text -> m (Either Text ()),
    stopReadStateNoLock :: FilePath -> m (Either Text BusState),
    stopProbe :: BusState -> Text -> m (Maybe Heartbeat),
    stopDelay :: Int -> m (),
    stopSendSignal :: StopSignal -> CPid -> m (),
    stopPidAlive :: CPid -> m Bool,
    stopLoadLog :: FilePath -> m (Stamper UTCTime),
    stopCommit :: FilePath -> Stamper UTCTime -> OBusPost -> m (Stamper UTCTime, BPost'),
    stopUpdateState :: FilePath -> (BusState -> BusState) -> m (Either Text ()),
    stopTimeout :: forall a. Int -> m a -> m (Maybe a)
  }

ioStopLegs :: StopLegs IO
ioStopLegs =
  StopLegs
    { stopClock = getCurrentTime,
      stopWriteMarker = \path content -> do
        result <- try @IOException (TIO.writeFile path content)
        pure $ case result of
          Left err -> Left ("could not write " <> T.pack path <> ": " <> T.pack (show err))
          Right () -> Right (),
      stopReadStateNoLock = readStateNoLock,
      stopProbe = readHeartbeat,
      stopDelay = threadDelay,
      stopSendSignal = \sig pid -> do
        _ <- try @IOException (signalProcess (signalCode sig) pid)
        pure (),
      stopPidAlive = pidAlive,
      stopLoadLog = loadLog,
      stopCommit = \root state open -> runK (step (commitPost root)) (state, open),
      stopUpdateState = modifyBusState,
      stopTimeout = timeout
    }

-- ---------------------------------------------------------------------------
-- Pure stop planning and transitions
-- ---------------------------------------------------------------------------

planStop :: Maybe Text -> BusState -> StopPlan
planStop target bus =
  let candidates = case target of
        Just name -> [name]
        Nothing -> Map.keys (busPids bus)
      probes =
        [ name
        | name <- candidates,
          not (readRetirement bus name),
          Map.member name (busPids bus)
        ]
   in StopPlan candidates probes

stopInFlightIds :: BusState -> [BusPost] -> Text -> [Natural]
stopInFlightIds bus posts name =
  [ node p
  | p <- posts,
    node p >= cursor,
    name `notElem` from p,
    any (`elem` Set.toList subscriptions) (to p)
  ]
  where
    cursor = readCursorAll bus name
    subscriptions = Map.findWithDefault (Set.singleton name) name (busAgents bus)

stopEffectiveSeats :: BusState -> StopPlan -> Map Text (Maybe Heartbeat) -> [Text]
stopEffectiveSeats bus plan probes =
  [ name
  | name <- stopCandidates plan,
    not (readRetirement bus name),
    case Map.lookup name probes of
      Just (Just hb) | heartbeatAlive hb == Just True -> True
      _ -> False
  ]

planStopTransition :: BusState -> [Text] -> [BusPost] -> StopTransition
planStopTransition bus stopped posts =
  StopTransition
    { stopStoppedSeats = stopped,
      stopInFlights = inFlights,
      stopCancelEvidence = evidence,
      stopNextCursors = nextCursors,
      stopRetireSeats = stopped
    }
  where
    inFlights = Map.fromList [(name, stopInFlightIds bus posts name) | name <- stopped]
    evidence =
      [ (name, OPost [name] ["cancelled"] (dedupe ids) "")
      | name <- stopped,
        let ids = Map.findWithDefault [] name inFlights,
        not (null ids)
      ]
    nextCursors =
      Map.fromList
        [ (name, maximum ids + 1)
        | (name, ids) <- Map.toList inFlights,
          not (null ids)
        ]

applyStopTransition :: BusState -> StopTransition -> BusState
applyStopTransition bus transition = foldr step bus (stopRetireSeats transition)
  where
    step name state =
      writeRetirement name $
        case Map.lookup name (stopNextCursors transition) of
          Nothing -> state
          Just cursor -> writeTransaction name cursor (writeCursor name cursor state)

stopSignalTargets :: CPid -> [CPid]
stopSignalTargets pid = [negatePid pid, pid]

negatePid :: CPid -> CPid
negatePid pid = fromIntegral (negate (fromIntegral pid :: Integer))

-- ---------------------------------------------------------------------------
-- Explicit stop lifecycle transitions
-- ---------------------------------------------------------------------------

stopBegin :: Maybe Text -> BusState -> StopState
stopBegin target bus =
  StopState
    { stopPhase = StopSelected,
      stopTarget = target,
      stopBusState = bus,
      stopPlan = planStop target bus,
      stopProbes = Map.empty,
      stopTransitionPlan = Nothing,
      stopEvidenceIds = []
    }

stopRecordProbes :: Map Text (Maybe Heartbeat) -> StopState -> StopState
stopRecordProbes probes state =
  state {stopPhase = StopProbed, stopProbes = probes}

stopMarkTerminated :: StopState -> StopState
stopMarkTerminated state = state {stopPhase = StopTerminated}

stopRecordTransition :: StopTransition -> StopState -> StopState
stopRecordTransition transition state = state {stopTransitionPlan = Just transition}

stopRecordEvidence :: [Natural] -> StopState -> StopState
stopRecordEvidence ids state =
  state {stopPhase = StopEvidenceCommitted, stopEvidenceIds = ids}

stopMarkSaved :: StopState -> StopState
stopMarkSaved state = state {stopPhase = StopStateSaved}

-- ---------------------------------------------------------------------------
-- Generic runners over the stop legs
-- ---------------------------------------------------------------------------

stopMarkerText :: UTCTime -> Text
stopMarkerText now = "stopped at " <> T.pack (show now) <> "\n"

stopMarkStopWith :: (Monad m) => StopLegs m -> FilePath -> m (Either Text ())
stopMarkStopWith legs root = do
  now <- stopClock legs
  stopWriteMarker legs (stopMarkerPath root) (stopMarkerText now)

probeStopSeats :: (Monad m) => StopLegs m -> BusState -> [Text] -> m (Map Text (Maybe Heartbeat))
probeStopSeats legs bus names =
  Map.fromList <$> traverse (\name -> (,) name <$> stopProbe legs bus name) names

terminateSeatWith :: (Monad m) => StopLegs m -> BusState -> Text -> m ()
terminateSeatWith legs bus name = case Map.lookup name (busPids bus) of
  Nothing -> pure ()
  Just pid -> do
    signal StopTERM pid
    stopDelay legs 200_000
    alive <- stopPidAlive legs pid
    if alive then signal StopKILL pid else pure ()
  where
    signal kind pid = mapM_ (stopSendSignal legs kind) (stopSignalTargets pid)

commitStopEvidence ::
  (Monad m) =>
  StopLegs m ->
  FilePath ->
  Stamper UTCTime ->
  [(Text, OBusPost)] ->
  m (Stamper UTCTime, [Natural])
commitStopEvidence _ _ logState [] = pure (logState, [])
commitStopEvidence legs root logState ((_, open) : rest) = do
  (next, stored) <- stopCommit legs root logState open
  (final, ids) <- commitStopEvidence legs root next rest
  pure (final, node (snd stored) : ids)

-- | Write the marker, terminate the selected seats and their process groups
-- (TERM then KILL), publish a cancelled event for each in-flight batch, advance
-- the stopped seats past it, and retire them. The initial state read takes no
-- lock so a stuck state lock cannot block the button.
stopBus :: FilePath -> Maybe Text -> IO (Either Text StopReport)
stopBus root mname = do
  rootAbs <- makeAbsolute root
  marked <- stopMarkStopWith ioStopLegs rootAbs
  case marked of
    Left why -> pure (Left why)
    Right () -> stopMarkedBus rootAbs mname

stopMarkedBus :: FilePath -> Maybe Text -> IO (Either Text StopReport)
stopMarkedBus rootAbs mname = stopMarkedWith ioStopLegs rootAbs mname

stopMarkedWith :: (Monad m) => StopLegs m -> FilePath -> Maybe Text -> m (Either Text StopReport)
stopMarkedWith legs root mname = do
  busResult <- stopReadStateNoLock legs root
  case busResult of
    Left why -> pure (Left why)
    Right bus -> do
      let state0 = stopBegin mname bus
      probes <- probeStopSeats legs bus (stopProbeSeats (stopPlan state0))
      let state1 = stopRecordProbes probes state0
          stopped = stopEffectiveSeats bus (stopPlan state1) probes
      mapM_ (terminateSeatWith legs bus) stopped
      let state2 = stopMarkTerminated state1
      committed <- stopLoadLog legs root
      let posts = map snd (stamperPosts committed)
          transition = planStopTransition bus stopped posts
          state3 = stopRecordTransition transition state2
      (_, evidenceIds) <- commitStopEvidence legs root committed (stopCancelEvidence transition)
      let state4 = stopRecordEvidence evidenceIds state3
      saved <- stopTimeout legs 5_000_000 (stopUpdateState legs root (\current -> applyStopTransition current transition))
      pure $ case saved of
        Nothing -> Left "stop: seats killed and marker written, but state update timed out on the state lock"
        Just (Left why) -> Left ("stop: seats killed and marker written, but state update failed: " <> why)
        Just (Right ()) ->
          let state5 = stopMarkSaved state4
           in Right
                StopReport
                  { stoppedSeats = stopStoppedSeats transition,
                    cancelledPosts = stopEvidenceIds state5,
                    stopMarker = stopMarkerPath root
                  }

-- | Clear the stop marker. A later explicit launch resumes the bus.
resumeBus :: FilePath -> IO (Either Text ())
resumeBus root = do
  rootAbs <- makeAbsolute root
  let marker = stopMarkerPath rootAbs
  exists <- doesFileExist marker
  if not exists
    then pure (Right ())
    else do
      removed <- try @IOException (removeFile marker)
      pure $ case removed of
        Left err -> Left ("could not remove " <> T.pack marker <> ": " <> T.pack (show err))
        Right () -> Right ()

dedupe :: [Natural] -> [Natural]
dedupe = foldr (\x acc -> if x `elem` acc then acc else x : acc) []

readStateNoLock :: FilePath -> IO (Either Text BusState)
readStateNoLock root = do
  let path = root </> "state.json"
  exists <- doesFileExist path
  if not exists
    then pure (Right defaultBusState)
    else do
      content <- try @IOException (TIO.readFile path)
      pure $ case content of
        Left err -> Left ("could not read " <> T.pack path <> ": " <> T.pack (show err))
        Right raw -> decodeBusState raw

signalCode :: StopSignal -> Signal
signalCode StopTERM = sigTERM
signalCode StopKILL = sigKILL

pidAlive :: CPid -> IO Bool
pidAlive pid = do
  result <- try @IOException (signalProcess nullSignal pid)
  pure $ case result of
    Right () -> True
    Left err
      | isDoesNotExistError err -> False
      | isPermissionError err -> True
      | otherwise -> False
