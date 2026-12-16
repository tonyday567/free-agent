{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The live seat runtime over one Backend session, decomposed into protocol
-- machines and the runners that supply their effects.
--
-- @RuntimeState@ combines the canonical @Pipeline@ of durable @BusState@,
-- explicit committed-log state, and open backend session with optional
-- @RefreshState@ and delivery and reboot control. @RuntimeContext@ is immutable
-- runner environment: seat configuration, caller agents, the postal channel,
-- and the refresh machine.
--
-- Pure @Step@s perform startup and after-turn control. The shared @runTurn@
-- claims batches, converts and publishes backend events, classifies outcomes,
-- and settles completed and terminal batches. @TurnAgents@ supplies explicit
-- publication, observation, and finishing agents; production steps publish open
-- posts through @commitPost@, deliver notices, and compose after-turn
-- completion with refresh. @batchAgent@ remains a @Body@ because its @Flow@
-- observes the fresh runtime channel. @SeatAgent@ has independent prompt and
-- completion legs; addressed posts commit to a backend prompt, and its emit
-- returns @AfterTurn@ with open posts. Refresh supervision publishes its
-- handoff as an addressed open post for ordinary delivery to the fresh session.
--
-- 'runSeat' and 'runRefreshedSeat' are effectful runners. They acquire process
-- and log state, open and close the backend, drain backend events, watch the
-- log, and supervise refresh. Callers supply an already
-- loaded snapshot and 'RuntimeAgents': checkpoint persistence is a fused @Step@,
-- while reporting is an @Agent@. The executable chooses snapshot files and
-- terminal rendering; fatal failures remain typed 'RuntimeError' values.
--
-- An ordinary session runs startup, checkpoint, addressed batches, retirement,
-- and a final checkpoint. A delivered batch commits its prompt and active claim,
-- stores attempt-start and native event posts, adds derived replies, completes
-- and settles the turn, and checkpoints the resulting channel. Refresh supervision
-- carries the resulting bus and refresh state into the next session.
module FreeAgent.Protocol.Runtime
  ( Seat (..),
    SeatAgent,
    AfterTurn (..),
    RebootConfig (..),
    RuntimeAgents (..),
    RuntimeEvent (..),
    RuntimeError (..),
    renderRuntimeError,
    runSeat,
    runRefreshedSeat,
  )
where

import Circuit.Category (K (..))
import Circuit.Channel (Channel (Channel, commit, emit), Step (..))
import Circuit.Post (OPost (..), Post (..), nextStamp)
import Control.Exception (bracket)
import Control.Monad (void)
import Data.Foldable (traverse_)
import Data.List (nub)
import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Clock (UTCTime, getCurrentTime)
import FreeAgent.Agent (Agent, actionAgent, runAgent)
import FreeAgent.Backend
import FreeAgent.Backend.Usage (readHermesUsage)
import FreeAgent.Bus (BPost', BusPost, OBusPost, Stamper, stamperGraph, stamperPosts)
import FreeAgent.Bus.File (Flow (..), tailLog)
import FreeAgent.Bus.Log (commitPost, commitPosts, loadLog)
import FreeAgent.Bus.State
  ( BusState,
    readActiveBatch,
    readCursor,
    readCursorMaybe,
    readRefreshPolicy,
    readTransaction,
    recoverCommittedActive,
    recoverTransaction,
    registerAgent,
    writeCursor,
  )
import FreeAgent.Protocol.Conversion (AttemptStatus (..), attemptStarted, attemptStatus, convertEvent, entryPosts, replyAudience)
import FreeAgent.Protocol.Heartbeat (clearRetirement, recordPid, writeRetirement)
import FreeAgent.Protocol.Pipeline
  ( Batch (..),
    BatchSelection (..),
    Pipeline (..),
    Settlement (..),
    TurnAgents (..),
    TurnError (..),
    TurnInput (..),
    TurnResult (..),
    runTurn,
    selectBatch,
  )
import FreeAgent.Protocol.Refresh
  ( RefreshObservation (..),
    RefreshPolicy (..),
    RefreshRequest (..),
    RefreshState (..),
    initialRefreshState,
    preserveForRefresh,
    rebootHandoff,
    refresh,
  )
import GHC.Generics (Generic)
import Numeric.Natural (Natural)
import System.Directory (makeAbsolute)
import System.Environment (setEnv)
import System.Posix.Process (getProcessID)
import System.Posix.Types (CPid)

type SeatAgent = Channel (,) (,) () Text () AfterTurn (K IO) [BusPost] [OBusPost]

data Seat = Seat
  { seatName :: Text,
    seatNames :: [Text],
    seatRoot :: FilePath
  }
  deriving (Eq, Show, Generic)

data AfterTurn
  = CarryOn
  | StopAfter RefreshRequest
  deriving (Eq, Show, Generic)

type CompletedTurn = (AfterTurn, [OBusPost])

newtype RebootConfig = RebootConfig
  { rebootSessionFile :: FilePath
  }
  deriving (Eq, Show, Generic)

data RuntimeAgents = RuntimeAgents
  { runtimeCheckpoint :: Step (,) (,) () () (K IO) BusState (Either Text ()),
    runtimeReport :: Agent (K IO) () RuntimeEvent ()
  }
  deriving (Generic)

data RuntimeEvent = RuntimeInfo Text | RuntimeWarning Text
  deriving (Eq, Show, Generic)

data RuntimeError
  = RuntimeLoadError Text
  | RuntimeCheckpointError Text
  | RuntimeBackendStartup BackendOutcome
  | RuntimeBackendUnavailable Text
  | RuntimeBackendFailed Text
  deriving (Eq, Show, Generic)

renderRuntimeError :: RuntimeError -> Text
renderRuntimeError = \case
  RuntimeLoadError why -> "bus state load failed: " <> why
  RuntimeCheckpointError why -> "bus state checkpoint failed: " <> why
  RuntimeBackendStartup outcome -> "backend startup failed: " <> T.pack (show outcome)
  RuntimeBackendUnavailable why -> "backend unavailable: " <> why <> "; input left unsettled"
  RuntimeBackendFailed why -> "backend failed: " <> why <> "; input left unsettled"

data BatchFootprint = BatchFootprint
  { footprintPublished :: [Natural],
    footprintActive :: Bool
  }
  deriving (Eq, Show, Generic)

type RefreshMachine =
  ( Step (,) (,) RefreshState RefreshState (K IO) (UTCTime, Maybe RefreshPolicy, ()) (CompletedTurn, RefreshObservation),
    RefreshState
  )

data RuntimeState = RuntimeState
  { runtimePipeline :: Pipeline (Stamper UTCTime) Session,
    runtimeRequested :: Maybe RefreshRequest,
    runtimeNote :: Maybe Text,
    runtimeFlow :: Flow,
    runtimeError :: Maybe RuntimeError,
    runtimeRefresh :: Maybe RefreshState
  }
  deriving (Generic)

data StartupInput = StartupInput
  { startupSeat :: Seat,
    startupRoot :: FilePath,
    startupPid :: CPid,
    startupLog :: Stamper UTCTime,
    startupTip :: Natural,
    startupSession :: Session,
    startupRefreshState :: Maybe RefreshState
  }
  deriving (Generic)

data SeatResult = SeatResult (Maybe RefreshRequest) (Maybe Text) BusState (Maybe RefreshState)
  deriving (Generic)

data RuntimeContext = RuntimeContext
  { contextAgents :: RuntimeAgents,
    contextRoot :: FilePath,
    contextSeat :: Seat,
    contextSeatAgent :: SeatAgent,
    contextRefreshMachine :: Maybe RefreshMachine
  }
  deriving (Generic)

runSeat :: RuntimeAgents -> Either Text BusState -> Seat -> Backend -> SeatAgent -> IO (Either RuntimeError ())
runSeat agents loaded seat backend agent = do
  root <- makeAbsolute (seatRoot seat)
  case loaded of
    Left why -> pure (Left (RuntimeLoadError why))
    Right initial -> void <$> runSeatResult agents root seat backend agent initial Nothing

runSeatResult :: RuntimeAgents -> FilePath -> Seat -> Backend -> SeatAgent -> BusState -> Maybe RefreshMachine -> IO (Either RuntimeError SeatResult)
runSeatResult agents root seat backend agent initialBus refreshMachine = do
  setEnv "FREE_AGENT_BUS_ROOT" root
  bracket (openBackend backend) closeSession $ \session ->
    case sessionStartupFailure session of
      Just outcome -> pure (Left (RuntimeBackendStartup outcome))
      Nothing -> runSession (RuntimeContext agents root seat agent refreshMachine) session initialBus

runSession :: RuntimeContext -> Session -> BusState -> IO (Either RuntimeError SeatResult)
runSession context session initialBus = do
  (cursor, initial) <- initialiseRuntime context session initialBus
  (checked, ()) <- runK (step (checkpoint (contextAgents context))) (initial, ())
  case runtimeError checked of
    Just err -> pure (Left err)
    Nothing -> do
      (final, _) <- tailLog (contextRoot context) (seatNames (contextSeat context)) cursor (batchAgent context) (checked, runtimeLog checked)
      (retired, ()) <- runK (step (checkpoint (contextAgents context))) (retireRuntime (contextSeat context) final, ())
      pure (seatResult retired)

initialiseRuntime :: RuntimeContext -> Session -> BusState -> IO (Natural, RuntimeState)
initialiseRuntime context session initialBus = do
  pid <- getProcessID
  committed <- loadLog (contextRoot context)
  let tip = nextStamp (stamperGraph committed)
      input =
        StartupInput
          { startupSeat = contextSeat context,
            startupRoot = contextRoot context,
            startupPid = pid,
            startupLog = committed,
            startupTip = tip,
            startupSession = session,
            startupRefreshState = fmap snd (contextRefreshMachine context)
          }
      (initial, (cursor, events)) = step startup (initialBus, input)
  traverse_ (report context) events
  pure (cursor, initial)

startup :: Step (,) (,) BusState RuntimeState (->) StartupInput (Natural, [RuntimeEvent])
startup = Step $ \(initialBus, input) ->
  let seat = startupSeat input
      agentName = seatName seat
      recovered = recoverBus agentName initialBus
      cursor = readCursor (startupTip input) recovered agentName
      bus = startupBus agentName (seatNames seat) (startupPid input) cursor recovered
      state = initialRuntimeState (startupRefreshState input) bus (startupLog input) (startupSession input)
   in (state, (cursor, startupEvents (startupRoot input) (seatNames seat) (startupPid input) cursor))

recoverBus :: Text -> BusState -> BusState
recoverBus agentName initialBus =
  recoverCommittedActive agentName $
    maybe initialBus (\recoveredCursor -> writeCursor agentName recoveredCursor initialBus) $
      recoverTransaction (readTransaction initialBus agentName) (readCursorMaybe initialBus agentName)

startupBus :: Text -> [Text] -> CPid -> Natural -> BusState -> BusState
startupBus agentName names pid cursor =
  clearRetirement agentName
    . recordPid agentName pid
    . writeCursor agentName cursor
    . registerAgent agentName (Set.fromList names)

initialRuntimeState :: Maybe RefreshState -> BusState -> Stamper UTCTime -> Session -> RuntimeState
initialRuntimeState refreshState bus shared session =
  RuntimeState
    { runtimePipeline = Pipeline shared bus session,
      runtimeRequested = Nothing,
      runtimeNote = Nothing,
      runtimeFlow = Continue,
      runtimeError = Nothing,
      runtimeRefresh = refreshState
    }

runtimeBus :: RuntimeState -> BusState
runtimeBus = pipelineBus . runtimePipeline

runtimeLog :: RuntimeState -> Stamper UTCTime
runtimeLog = pipelineLog . runtimePipeline

setRuntimeLog :: Stamper UTCTime -> RuntimeState -> RuntimeState
setRuntimeLog committed state =
  state {runtimePipeline = (runtimePipeline state) {pipelineLog = committed}}

runtimeSession :: RuntimeState -> Session
runtimeSession = pipelineSession . runtimePipeline

overRuntimeBus :: (BusState -> BusState) -> RuntimeState -> RuntimeState
overRuntimeBus f current =
  current {runtimePipeline = (runtimePipeline current) {pipelineBus = f (runtimeBus current)}}

setRuntimeSession :: Session -> RuntimeState -> RuntimeState
setRuntimeSession session current =
  current {runtimePipeline = (runtimePipeline current) {pipelineSession = session}}

startupEvents :: FilePath -> [Text] -> CPid -> Natural -> [RuntimeEvent]
startupEvents root names pid cursor =
  [ RuntimeInfo $ "🟢 free-agent seat starting: " <> T.intercalate "," names <> " (pid=" <> T.pack (show pid) <> ")",
    RuntimeInfo ("   root: " <> T.pack root),
    RuntimeInfo ("   cursor: " <> T.pack (show cursor))
  ]

retireRuntime :: Seat -> RuntimeState -> RuntimeState
retireRuntime seat final =
  overRuntimeBus (writeRetirement (seatName seat)) final

seatResult :: RuntimeState -> Either RuntimeError SeatResult
seatResult retired = case runtimeError retired of
  Just err -> Left err
  Nothing -> Right (SeatResult (runtimeRequested retired) (runtimeNote retired) (runtimeBus retired) (runtimeRefresh retired))

checkpoint :: RuntimeAgents -> Step (,) (,) RuntimeState RuntimeState (K IO) () ()
checkpoint agents = Step $ K $ \(state, ()) -> do
  saved <- runK (step (runtimeCheckpoint agents)) ((), runtimeBus state)
  pure (checkpointResult state (snd saved), ())

report :: RuntimeContext -> RuntimeEvent -> IO ()
report context event = void (runAgent (runtimeReport (contextAgents context)) ((), event))

checkpointResult :: RuntimeState -> Either Text () -> RuntimeState
checkpointResult state saved = case (runtimeError state, saved) of
  (Just err, _) -> state {runtimeError = Just err}
  (Nothing, Left why) -> state {runtimeFlow = Halt, runtimeError = Just (RuntimeCheckpointError why)}
  (Nothing, Right ()) -> state

batchAgent :: RuntimeContext -> Agent (K IO) (RuntimeState, Stamper UTCTime) [BPost'] Flow
batchAgent context =
  Channel
    ( K $ \((state, committed), posts) -> do
        (next, ()) <- runK (step (runBatch context)) (setRuntimeLog committed state, posts)
        (checked, ()) <- runK (step (checkpoint (contextAgents context))) (next, ())
        pure (checked, runtimeLog checked)
    )
    (K (\(state, committed) -> pure ((state, committed), runtimeFlow state)))

appendPost :: RuntimeContext -> Step (,) (,) RuntimeState RuntimeState (K IO) OBusPost ()
appendPost context = Step $ K $ \(state, open) -> do
  (committed, _) <- runK (step (commitPost (contextRoot context))) (runtimeLog state, open)
  pure (setRuntimeLog committed state, ())

publish :: RuntimeContext -> Step (,) (,) RuntimeState RuntimeState (K IO) [OBusPost] ()
publish context = Step $ K $ \(state, posts) -> do
  (committed, ()) <- runK (step (commitPosts (contextRoot context))) (runtimeLog state, posts)
  pure (setRuntimeLog committed state, ())

runBatch :: RuntimeContext -> Step (,) (,) RuntimeState RuntimeState (K IO) [BPost'] ()
runBatch context = Step $ K $ \(state, posts) ->
  case posts of
    [] -> pure (state {runtimeFlow = Continue}, ())
    ordinary -> do
      let agentName = seatName (contextSeat context)
          (selectedBus, selection) = step (selectBatch agentName) (runtimeBus state, ordinary)
      next <- case selection of
        SkipBatch cursor -> pure $ overRuntimeBus (const (writeCursor agentName cursor selectedBus)) state {runtimeFlow = Continue}
        DeliverBatch batch -> fst <$> runK (step (deliverBatch context)) (state, batch)
      pure (next, ())

deliverBatch :: RuntimeContext -> Step (,) (,) RuntimeState RuntimeState (K IO) (Batch meta) ()
deliverBatch context = Step $ K $ \(state, batch) -> do
  let agentName = seatName (contextSeat context)
  let prior = readBatchFootprint (runtimeLog state) (runtimeBus state) agentName (batchIds batch)
      stored = stamperPosts (runtimeLog state)
  case attemptStatus agentName (batchIds batch) (map snd stored) of
    AttemptTerminal {} -> runK (step (ambiguousBatch context batch)) (state, ())
    AttemptActive _ -> runK (step (ambiguousBatch context batch)) (state, ())
    AttemptUnstarted
      | footprintAmbiguous prior -> runK (step (ambiguousBatch context batch)) (state, ())
      | otherwise -> runK (step (attemptDelivery context)) (state, (batch, AutomaticSession))

batchIds :: Batch meta -> [Natural]
batchIds = map (node . snd) . batchPosts

batchIdText :: Batch meta -> Text
batchIdText = T.intercalate "," . map (T.pack . show) . batchIds

batchAudience :: Text -> Batch meta -> [Text]
batchAudience agentName = replyAudience agentName . entryPosts . batchPosts

batchSenderNote :: Text -> Batch meta -> Text
batchSenderNote agentName batch
  | null senders = ""
  | otherwise = "; sender " <> T.intercalate "," senders
  where
    senders = nub [sender | p <- map snd (batchPosts batch), sender <- from p, sender /= agentName]

notice :: RuntimeContext -> Batch meta -> Step (,) (,) RuntimeState RuntimeState (K IO) Text ()
notice context batch = Step $ K $ \(current, line) -> do
  let agentName = seatName (contextSeat context)
      footprint = readBatchFootprint (runtimeLog current) (runtimeBus current) agentName (batchIds batch)
      open =
        OPost [agentName] [] [] $
          line
            <> batchSenderNote agentName batch
            <> "; "
            <> renderFootprint footprint
            <> "; unaddressed on purpose — answering this would spend a turn on it"
  (next, ()) <- runK (step (appendPost context)) (current, open)
  pure (next, ())

ambiguousBatch :: RuntimeContext -> Batch meta -> Step (,) (,) RuntimeState RuntimeState (K IO) () ()
ambiguousBatch context batch = Step $ K $ \(current, ()) -> do
  let agentName = seatName (contextSeat context)
  report context . RuntimeWarning $
    "🟡 " <> agentName <> " prior backend activity on posts " <> batchIdText batch <> "; client not re-invoked"
  (next, ()) <-
    runK
      (step (notice context batch))
      ( current,
        "🔴 prior backend activity on posts; automatic replay or settlement is refused; reconcile the batch explicitly"
      )
  pure (next {runtimeFlow = Halt}, ())

completedAfter :: RuntimeContext -> Step (,) (,) RuntimeState RuntimeState (K IO) UTCTime CompletedTurn
completedAfter context = Step $ K $ \(current, ended) -> case (contextRefreshMachine context, runtimeRefresh current) of
  (Just (machine, _), Just machineState) -> do
    (next, (completed, observation)) <- runK (step machine) (machineState, (ended, readRefreshPolicy (seatName (contextSeat context)) (runtimeBus current), ()))
    let (completed', events) = applyRefreshObservation (seatName (contextSeat context)) completed observation
    traverse_ (report context) events
    pure (current {runtimeRefresh = Just next}, completed')
  _ -> do
    completed <- runK (emit (contextSeatAgent context)) ()
    pure (current {runtimeRefresh = Nothing}, completed)

applyRefreshObservation :: Text -> CompletedTurn -> RefreshObservation -> (CompletedTurn, [RuntimeEvent])
applyRefreshObservation agentName completed@(after, posts) = \case
  RefreshDisabled -> (completed, [])
  RefreshUsageUnavailable err -> (completed, [RuntimeWarning ("refresh usage unavailable: " <> err)])
  RefreshObserved _ -> (completed, [])
  RefreshRequested request ->
    ( case after of
        CarryOn -> (StopAfter request, posts <> [refreshNotice])
        StopAfter {} -> completed,
      []
    )
    where
      refreshNotice =
        OPost [agentName] [] [] $
          "🔵 automatic refresh at " <> T.pack (show (requestTokens request)) <> " prompt tokens"

data RuntimeCompletion = RuntimeCompletion AfterTurn (Maybe RefreshState)

attemptDelivery :: RuntimeContext -> Step (,) (,) RuntimeState RuntimeState (K IO) (Batch meta, BackendSession) ()
attemptDelivery context = Step $ K $ \(current, (batch, sessionChoice)) -> do
  prompt <-
    runK
      (commit (contextSeatAgent context))
      ((), entryPosts (batchPosts batch))
  let agentName = seatName (contextSeat context)
      input = TurnInput agentName (batchIds batch) (batchAudience agentName batch) (batchCursor batch) prompt sessionChoice
      turnAgents = deliveryAgents context batch current sessionChoice
  (pipeline, result) <- runTurn input turnAgents (runtimePipeline current)
  let next = current {runtimePipeline = pipeline}
  final <- case result of
    Left TurnAmbiguous -> fst <$> runK (step (ambiguousBatch context batch)) (next, ())
    Left (TurnRefused err) -> fst <$> runK (step (environmentFailed context batch)) (next, "send refused: " <> T.pack (show err))
    Right (TurnResult _ settlement completed) -> case settlement of
      SettlementCompleted -> case completed of
        Just completion -> fst <$> runK (step (completeDelivery context)) (next, (batch, completion))
        Nothing -> fst <$> runK (step (failedBatch context batch)) (next, "completed turn missing completion policy")
      SettlementCancelled -> pure next {runtimeFlow = Halt}
      SettlementRetry why -> do
        report context . RuntimeWarning $
          "🟡 " <> agentName <> " stale session on posts " <> batchIdText batch <> "; one explicit fresh attempt: " <> T.take 200 why
        fst <$> runK (step (attemptDelivery context)) (next, (batch, FreshSession))
      SettlementFailed why -> fst <$> runK (step (failedBatch context batch)) (next, why)
      SettlementTerminal {} -> pure next {runtimeFlow = Continue}
      SettlementInterrupted why -> fst <$> runK (step (interruptedBatch context batch)) (next, why)
      SettlementUnavailable why -> fst <$> runK (step (environmentFailed context batch)) (next, why)
  pure (final, ())

deliveryAgents :: RuntimeContext -> Batch meta -> RuntimeState -> BackendSession -> TurnAgents IO (Stamper UTCTime) Session RuntimeCompletion
deliveryAgents context batch current sessionChoice =
  TurnAgents
    { turnBackend = backendAgent sessionChoice,
      turnPublish = publishLog (contextRoot context),
      turnObserve = observeDelivery,
      turnFinish = finishDelivery context batch current
    }

publishLog :: FilePath -> Step (,) (,) (Stamper UTCTime) (Stamper UTCTime) (K IO) [OBusPost] ()
publishLog = commitPosts

observeDelivery :: Step (,) (,) () () (K IO) BackendOutcome ()
observeDelivery = Step $ K $ \((), _) -> pure ((), ())

finishDelivery :: RuntimeContext -> Batch meta -> RuntimeState -> Step (,) (,) (Pipeline (Stamper UTCTime) Session) (Pipeline (Stamper UTCTime) Session) (K IO) (BackendOutcome, Settlement) (Maybe RuntimeCompletion, [OBusPost])
finishDelivery context batch current = Step $ K $ \(pipeline, (_, settlement)) ->
  let next = current {runtimePipeline = pipeline}
   in case settlement of
        SettlementCompleted -> do
          ended <- getCurrentTime
          (completedState, (after, extra)) <- runK (step (completedAfter context)) (next, ended)
          pure (runtimePipeline completedState, (Just (RuntimeCompletion after (runtimeRefresh completedState)), extra))
        SettlementTerminal kind why -> do
          (noticed, ()) <- runK (step (terminalNotice context batch)) (next, (kind, why))
          pure (runtimePipeline noticed, (Nothing, []))
        _ -> pure (pipeline, (Nothing, []))

appendEvent :: RuntimeContext -> Batch meta -> Step (,) (,) RuntimeState RuntimeState (K IO) BackendEvent ()
appendEvent context batch = Step $ K $ \(current, event) ->
  let agentName = seatName (contextSeat context)
   in runK (step (publish context)) (current, convertEvent agentName (batchIds batch) event)

completeDelivery :: RuntimeContext -> Step (,) (,) RuntimeState RuntimeState (K IO) (Batch meta, RuntimeCompletion) ()
completeDelivery context = Step $ K $ \(current, (batch, RuntimeCompletion after refreshState)) -> do
  let (completed, stopRequest) = step settleCompleted (current {runtimeRefresh = refreshState}, after)
  next <- case stopRequest >>= policyPreReboot . requestPolicy of
    Nothing -> pure completed
    Just prompt -> fst <$> runK (step (preRebootNote context batch)) (completed, prompt)
  pure (next, ())

settleCompleted :: Step (,) (,) RuntimeState RuntimeState (->) AfterTurn (Maybe RefreshRequest)
settleCompleted = Step $ \(current, after) ->
  let (stopRequest, verdict) = case after of
        CarryOn -> (Nothing, Continue)
        StopAfter request -> (Just request, Halt)
      completed = current {runtimeRequested = stopRequest, runtimeFlow = verdict}
   in (completed, stopRequest)

preRebootNote :: RuntimeContext -> Batch meta -> Step (,) (,) RuntimeState RuntimeState (K IO) Text ()
preRebootNote context batch = Step $ K $ \(published, prompt) -> do
  (next, note) <- runK (step (leaveNote context batch)) (published, prompt)
  pure (next {runtimeNote = note}, ())

leaveNote :: RuntimeContext -> Batch meta -> Step (,) (,) RuntimeState RuntimeState (K IO) Text (Maybe Text)
leaveNote context batch = Step $ K $ \(current, prompt) -> do
  accepted <- runK (commit (backendAgent AutomaticSession)) (runtimeSession current, prompt)
  case accepted of
    Left err -> do
      report context . RuntimeWarning . T.pack $
        "pre-reboot prompt refused: " <> show err <> "; restarting without a note"
      pure (current, Nothing)
    Right session -> do
      let sessionState = setRuntimeSession session current
          agentName = seatName (contextSeat context)
      (noted, ()) <- runK (step (publish context)) (sessionState, [attemptStarted agentName (batchIds batch)])
      runK (step (drainNote context batch)) (noted, [])

drainNote :: RuntimeContext -> Batch meta -> Step (,) (,) RuntimeState RuntimeState (K IO) [Text] (Maybe Text)
drainNote context batch = Step $ K $ \(noteState, chunks) -> do
  (session, event) <- runK (emit (backendAgent AutomaticSession)) (runtimeSession noteState)
  let eventState = setRuntimeSession session noteState
  case event of
    Output output -> do
      next <- fst <$> runK (step (appendEvent context batch)) (eventState, Output output)
      let chunks' = case outputChannel output of
            ReplyOutput -> outputText output : chunks
            _ -> chunks
      runK (step (drainNote context batch)) (next, chunks')
    Settled outcome -> do
      next <- fst <$> runK (step (appendEvent context batch)) (eventState, Settled outcome)
      case outcome of
        Completed _ -> pure (next, Just (T.intercalate "\n" (reverse chunks)))
        _ -> do
          report context . RuntimeWarning . T.pack $
            "pre-reboot prompt did not complete: " <> take 200 (show outcome) <> "; restarting without a note"
          pure (next, Nothing)

environmentFailed :: RuntimeContext -> Batch meta -> Step (,) (,) RuntimeState RuntimeState (K IO) Text ()
environmentFailed context batch = Step $ K $ \(current, why) -> do
  (next, ()) <- runK (step (notice context batch)) (current, "🔴 backend unavailable on posts " <> batchIdText batch <> "; no turn started and the cursor is unmoved")
  pure (next {runtimeFlow = Halt, runtimeError = Just (RuntimeBackendUnavailable why)}, ())

failedBatch :: RuntimeContext -> Batch meta -> Step (,) (,) RuntimeState RuntimeState (K IO) Text ()
failedBatch context batch = Step $ K $ \(current, why) -> do
  (next, ()) <- runK (step (notice context batch)) (current, "🔴 backend failed on posts " <> batchIdText batch <> "; no automatic retry or skip; reconcile before restart")
  pure (next {runtimeFlow = Halt, runtimeError = Just (RuntimeBackendFailed why)}, ())

interruptedBatch :: RuntimeContext -> Batch meta -> Step (,) (,) RuntimeState RuntimeState (K IO) Text ()
interruptedBatch context batch = Step $ K $ \(current, why) -> do
  let agentName = seatName (contextSeat context)
  report context . RuntimeWarning $
    "🔴 " <> agentName <> " interrupted on posts " <> batchIdText batch <> "; input left unsettled: " <> T.take 400 why
  (next, ()) <- runK (step (notice context batch)) (current, "🔴 interrupted on posts " <> batchIdText batch <> "; no automatic replay and the cursor is unmoved")
  pure (next {runtimeFlow = Halt}, ())

terminalNotice :: RuntimeContext -> Batch meta -> Step (,) (,) RuntimeState RuntimeState (K IO) (Text, Text) ()
terminalNotice context batch = Step $ K $ \(current, (kind, why)) -> do
  let agentName = seatName (contextSeat context)
  report context . RuntimeWarning $
    "🔴 " <> agentName <> " " <> kind <> " on posts " <> batchIdText batch <> "; committed without replay: " <> T.take 400 why
  runK (step (notice context batch)) (current, "🔴 " <> kind <> " on posts " <> batchIdText batch <> "; batch closed as a terminal decision without replay")

runRefreshedSeat :: RuntimeAgents -> Either Text BusState -> RebootConfig -> Seat -> Backend -> SeatAgent -> IO (Either RuntimeError ())
runRefreshedSeat agents loaded rebootConfig seat backend agent = do
  root <- makeAbsolute (seatRoot seat)
  case loaded of
    Left why -> pure (Left (RuntimeLoadError why))
    Right initial -> supervise root initial initialRefreshState
  where
    measure = actionAgent (const (fmap snd <$> readHermesUsage (rebootSessionFile rebootConfig)))
    mainAgent :: Agent (K IO) () () CompletedTurn
    mainAgent = actionAgent (const (runK (emit agent) ()))
    refreshAgent = refresh measure mainAgent

    supervise root bus initial = do
      result <- runSeatResult agents root seat backend agent bus (Just (refreshAgent, initial))
      case result of
        Left err -> pure (Left err)
        Right (SeatResult Nothing _ _ _) -> pure (Right ())
        Right (SeatResult (Just request) note nextBus nextState) -> do
          let next = fromMaybe initial nextState
          archive <- preserveForRefresh nextBus (seatName seat) (rebootSessionFile rebootConfig) request
          committed <- loadLog root
          _ <- runK (step (commitPosts root)) (committed, rebootHandoff (seatName seat) (policyPostReboot (requestPolicy request)) note archive)
          supervise root nextBus next {refreshPending = Nothing}

footprintAmbiguous :: BatchFootprint -> Bool
footprintAmbiguous = footprintActive

renderFootprint :: BatchFootprint -> Text
renderFootprint footprint =
  "evidence published " <> published <> "; active " <> if footprintActive footprint then "yes" else "no"
  where
    published = case footprintPublished footprint of
      [] -> "none"
      ids -> T.intercalate "," (map (T.pack . show) ids)

readBatchFootprint :: Stamper UTCTime -> BusState -> Text -> [Natural] -> BatchFootprint
readBatchFootprint committed bus agentName ids =
  BatchFootprint published active
  where
    active = maybe False (any (`elem` ids)) (readActiveBatch bus agentName)
    published =
      [ node (snd stored)
      | stored <- stamperPosts committed,
        let post = snd stored,
        agentName `elem` from post,
        any (`elem` ids) (edge post)
      ]
