{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}

-- | The red stop button. The stopped marker and log evidence belong to the
-- board root; pids and retirement belong to the independent seat-state root.
-- Board cursor/transaction settlement is saved before seat retirement.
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
    applyBoardStopTransition,
    applySeatStopTransition,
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

import Bus.Log (BPost', BusPost, OBusPost, Stamper, loadLog, stamperPosts)
import Bus.Post (Post (..), unStamped)
import Bus.State
  ( BoardState (..),
    loadBoardState,
    modifyBoardState,
    readCursorAll,
    writeCursor,
    writeTransaction,
  )
import Circuit.Category (K (..))
import Circuit.Channel (Step (..))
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
import FreeAgent.Bus.Log (commitPost)
import FreeAgent.Protocol.Heartbeat (Heartbeat (..), readHeartbeat, readRetirement, writeRetirement)
import FreeAgent.SeatState (SeatState (..), defaultSeatState, modifySeatState, readSeatState)
import System.Directory (doesFileExist, makeAbsolute, removeFile)
import System.FilePath ((</>))
import System.IO.Error (isDoesNotExistError, isPermissionError)
import System.Posix.Signals (Signal, nullSignal, sigKILL, sigTERM, signalProcess)
import System.Posix.Types (CPid)
import System.Timeout (timeout)

data StopReport = StopReport
  { stoppedSeats :: [Text],
    cancelledPosts :: [Int],
    stopMarker :: FilePath
  }
  deriving (Eq, Show)

stopMarkerPath :: FilePath -> FilePath
stopMarkerPath root = root </> "stopped"

data StopPlan = StopPlan
  { stopCandidates :: [Text],
    stopProbeSeats :: [Text]
  }
  deriving (Eq, Show)

data StopTransition = StopTransition
  { stopStoppedSeats :: [Text],
    stopInFlights :: Map Text [Int],
    stopCancelEvidence :: [(Text, OBusPost)],
    stopNextCursors :: Map Text Int,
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

data StopState = StopState
  { stopPhase :: StopPhase,
    stopTarget :: Maybe Text,
    stopBoardState :: BoardState,
    stopSeatState :: SeatState,
    stopPlan :: StopPlan,
    stopProbes :: Map Text (Maybe Heartbeat),
    stopTransitionPlan :: Maybe StopTransition,
    stopEvidenceIds :: [Int]
  }
  deriving (Eq, Show)

data StopSignal = StopTERM | StopKILL
  deriving (Eq, Show)

data StopLegs m = StopLegs
  { stopClock :: m UTCTime,
    stopWriteMarker :: FilePath -> Text -> m (Either Text ()),
    stopReadStateNoLock :: FilePath -> FilePath -> m (Either Text (BoardState, SeatState)),
    stopProbe :: SeatState -> Text -> m (Maybe Heartbeat),
    stopDelay :: Int -> m (),
    stopSendSignal :: StopSignal -> CPid -> m (),
    stopPidAlive :: CPid -> m Bool,
    stopLoadLog :: FilePath -> m (Stamper UTCTime),
    stopCommit :: FilePath -> Stamper UTCTime -> OBusPost -> m (Stamper UTCTime, BPost'),
    stopUpdateBoardState :: FilePath -> (BoardState -> BoardState) -> m (Either Text ()),
    stopUpdateSeatState :: FilePath -> (SeatState -> SeatState) -> m (Either Text ()),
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
      stopReadStateNoLock = readStatesNoLock,
      stopProbe = readHeartbeat,
      stopDelay = threadDelay,
      stopSendSignal = \sig pid -> do
        _ <- try @IOException (signalProcess (signalCode sig) pid)
        pure (),
      stopPidAlive = pidAlive,
      stopLoadLog = loadLog,
      stopCommit = \root state open -> runK (step (commitPost root)) (state, open),
      stopUpdateBoardState = modifyBoardState,
      stopUpdateSeatState = modifySeatState,
      stopTimeout = timeout
    }

planStop :: Maybe Text -> SeatState -> StopPlan
planStop target seats =
  let candidates = case target of
        Just name -> [name]
        Nothing -> Map.keys (seatPids seats)
      probes =
        [ name
        | name <- candidates,
          not (readRetirement seats name),
          Map.member name (seatPids seats)
        ]
   in StopPlan candidates probes

stopInFlightIds :: BoardState -> [BusPost] -> Text -> [Int]
stopInFlightIds board posts name =
  [ cursor'
  | p <- posts,
    Just cursor' <- [node p],
    cursor' >= cursor,
    name `notElem` from p,
    any (`elem` Set.toList subscriptions) (to p)
  ]
  where
    cursor = readCursorAll board name
    subscriptions = Map.findWithDefault (Set.singleton name) name (boardAgents board)

stopEffectiveSeats :: SeatState -> StopPlan -> Map Text (Maybe Heartbeat) -> [Text]
stopEffectiveSeats seats plan probes =
  [ name
  | name <- stopCandidates plan,
    not (readRetirement seats name),
    case Map.lookup name probes of
      Just (Just hb) | heartbeatAlive hb == Just True -> True
      _ -> False
  ]

planStopTransition :: BoardState -> [Text] -> [BusPost] -> StopTransition
planStopTransition board stopped posts =
  StopTransition
    { stopStoppedSeats = stopped,
      stopInFlights = inFlights,
      stopCancelEvidence = evidence,
      stopNextCursors = nextCursors,
      stopRetireSeats = stopped
    }
  where
    inFlights = Map.fromList [(name, stopInFlightIds board posts name) | name <- stopped]
    evidence =
      [ (name, unStamped [name] ["cancelled"] (dedupe ids) "")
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

applyBoardStopTransition :: StopTransition -> BoardState -> BoardState
applyBoardStopTransition transition board =
  foldr settle board (Map.toList (stopNextCursors transition))
  where
    settle (name, cursor) = writeTransaction name cursor . writeCursor name cursor

applySeatStopTransition :: StopTransition -> SeatState -> SeatState
applySeatStopTransition transition seats =
  foldr writeRetirement seats (stopRetireSeats transition)

applyStopTransition :: (BoardState, SeatState) -> StopTransition -> (BoardState, SeatState)
applyStopTransition (board, seats) transition =
  (applyBoardStopTransition transition board, applySeatStopTransition transition seats)

stopSignalTargets :: CPid -> [CPid]
stopSignalTargets pid = [negatePid pid, pid]

negatePid :: CPid -> CPid
negatePid pid = fromIntegral (negate (fromIntegral pid :: Integer))

stopBegin :: Maybe Text -> BoardState -> SeatState -> StopState
stopBegin target board seats =
  StopState
    { stopPhase = StopSelected,
      stopTarget = target,
      stopBoardState = board,
      stopSeatState = seats,
      stopPlan = planStop target seats,
      stopProbes = Map.empty,
      stopTransitionPlan = Nothing,
      stopEvidenceIds = []
    }

stopRecordProbes :: Map Text (Maybe Heartbeat) -> StopState -> StopState
stopRecordProbes probes state = state {stopPhase = StopProbed, stopProbes = probes}

stopMarkTerminated :: StopState -> StopState
stopMarkTerminated state = state {stopPhase = StopTerminated}

stopRecordTransition :: StopTransition -> StopState -> StopState
stopRecordTransition transition state = state {stopTransitionPlan = Just transition}

stopRecordEvidence :: [Int] -> StopState -> StopState
stopRecordEvidence ids state = state {stopPhase = StopEvidenceCommitted, stopEvidenceIds = ids}

stopMarkSaved :: StopState -> StopState
stopMarkSaved state = state {stopPhase = StopStateSaved}

stopMarkerText :: UTCTime -> Text
stopMarkerText now = "stopped at " <> T.pack (show now) <> "\n"

stopMarkStopWith :: (Monad m) => StopLegs m -> FilePath -> m (Either Text ())
stopMarkStopWith legs root = do
  now <- stopClock legs
  stopWriteMarker legs (stopMarkerPath root) (stopMarkerText now)

probeStopSeats :: (Monad m) => StopLegs m -> SeatState -> [Text] -> m (Map Text (Maybe Heartbeat))
probeStopSeats legs seats names =
  Map.fromList <$> traverse (\name -> (,) name <$> stopProbe legs seats name) names

terminateSeatWith :: (Monad m) => StopLegs m -> SeatState -> Text -> m ()
terminateSeatWith legs seats name = case Map.lookup name (seatPids seats) of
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
  m (Stamper UTCTime, [Int])
commitStopEvidence _ _ logState [] = pure (logState, [])
commitStopEvidence legs root logState ((_, open) : rest) = do
  (next, stored) <- stopCommit legs root logState open
  (final, ids) <- commitStopEvidence legs root next rest
  pure (final, maybe ids (: ids) (node (snd stored)))

stopBus :: FilePath -> FilePath -> Maybe Text -> IO (Either Text StopReport)
stopBus boardRoot seatRoot mname = do
  boardAbs <- makeAbsolute boardRoot
  seatAbs <- makeAbsolute seatRoot
  marked <- stopMarkStopWith ioStopLegs boardAbs
  case marked of
    Left why -> pure (Left why)
    Right () -> stopMarkedBus boardAbs seatAbs mname

stopMarkedBus :: FilePath -> FilePath -> Maybe Text -> IO (Either Text StopReport)
stopMarkedBus boardRoot seatRoot mname = stopMarkedWith ioStopLegs boardRoot seatRoot mname

stopMarkedWith :: (Monad m) => StopLegs m -> FilePath -> FilePath -> Maybe Text -> m (Either Text StopReport)
stopMarkedWith legs boardRoot seatRoot mname = do
  stateResult <- stopReadStateNoLock legs boardRoot seatRoot
  case stateResult of
    Left why -> pure (Left why)
    Right (board, seats) -> do
      let state0 = stopBegin mname board seats
      probes <- probeStopSeats legs seats (stopProbeSeats (stopPlan state0))
      let state1 = stopRecordProbes probes state0
          stopped = stopEffectiveSeats seats (stopPlan state1) probes
      mapM_ (terminateSeatWith legs seats) stopped
      let state2 = stopMarkTerminated state1
      committed <- stopLoadLog legs boardRoot
      let posts = map snd (stamperPosts committed)
          transition = planStopTransition board stopped posts
          state3 = stopRecordTransition transition state2
      (_, evidenceIds) <- commitStopEvidence legs boardRoot committed (stopCancelEvidence transition)
      let state4 = stopRecordEvidence evidenceIds state3
      boardSaved <- stopTimeout legs 5_000_000 (stopUpdateBoardState legs boardRoot (applyBoardStopTransition transition))
      case boardSaved of
        Nothing -> pure (Left "stop: seats killed and marker written, but board settlement timed out on the state lock")
        Just (Left why) -> pure (Left ("stop: seats killed and marker written, but board settlement failed: " <> why))
        Just (Right ()) -> do
          seatsSaved <- stopTimeout legs 5_000_000 (stopUpdateSeatState legs seatRoot (applySeatStopTransition transition))
          pure $ case seatsSaved of
            Nothing -> Left "stop: board settled and seats killed, but seat-state update timed out on the state lock"
            Just (Left why) -> Left ("stop: board settled and seats killed, but seat-state update failed: " <> why)
            Just (Right ()) ->
              let state5 = stopMarkSaved state4
               in Right
                    StopReport
                      { stoppedSeats = stopStoppedSeats transition,
                        cancelledPosts = stopEvidenceIds state5,
                        stopMarker = stopMarkerPath boardRoot
                      }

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

dedupe :: [Int] -> [Int]
dedupe = foldr (\x acc -> if x `elem` acc then acc else x : acc) []

readStatesNoLock :: FilePath -> FilePath -> IO (Either Text (BoardState, SeatState))
readStatesNoLock boardRoot seatRoot = do
  board <- loadBoardState boardRoot
  case board of
    Left why -> pure (Left why)
    Right boardState -> do
      seats <- readSeatState seatRoot
      pure $ case seats of
        Left why -> Left why
        Right seatState -> Right (boardState, seatState)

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
