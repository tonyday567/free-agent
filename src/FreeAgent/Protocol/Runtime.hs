{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The live seat runtime over one Backend session, decomposed into protocol
-- machines and the runners that supply their effects.
--
-- @RuntimeState@ combines the canonical @Pipeline@ of durable @BusState@,
-- incremental @Stamper@ storage, and open backend session with optional
-- @RefreshState@ and delivery and reboot control. @RuntimeContext@ is immutable
-- runner environment: seat configuration, caller agents, the postal channel,
-- and the refresh machine.
--
-- Pure @Step@s perform startup and after-turn control. The shared @runTurn@
-- claims batches, converts and publishes backend events, classifies outcomes,
-- and settles completed and terminal batches. Effectful adapters publish open
-- posts through @stamperBody@, record transcripts, and compose after-turn
-- completion with refresh. @batchAgent@ remains a @Body@ because its @Flow@
-- observes the fresh runtime channel. @SeatAgent@ has independent prompt and
-- completion legs; addressed posts commit to a backend prompt, and its emit
-- returns @AfterTurn@ with open posts. Refresh supervision publishes its
-- handoff as an addressed open post for ordinary delivery to the fresh session.
--
-- 'runSeat' and 'runRefreshedSeat' are effectful runners. They acquire process
-- and log state, open and close the backend, drain backend events, watch the
-- log, write transcripts, and supervise refresh. Callers supply an already
-- loaded snapshot and 'RuntimeAgents': checkpoint persistence is a fused @Step@,
-- while reporting is an @Agent@. The executable chooses snapshot files and
-- terminal rendering; fatal failures remain typed 'RuntimeError' values.
--
-- An ordinary session runs startup, checkpoint, addressed batches, retirement,
-- and a final checkpoint. A delivered batch commits its prompt and active claim,
-- streams output through the stamper, completes and settles the turn, publishes
-- open posts, and checkpoints the resulting channel. Refresh supervision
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
import Circuit.Post.Bus (BPost, BPost', BusPost, OBusPost)
import Control.Exception (bracket)
import Control.Monad (foldM, void)
import Data.Foldable (traverse_)
import Data.List (nub)
import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Time.Clock (UTCTime, diffUTCTime, getCurrentTime)
import FreeAgent.Agent (Agent, actionAgent, runAgent)
import FreeAgent.Backend
import FreeAgent.Backend.Cli (TranscriptOutcome (..), TranscriptRecord (..), encodeTranscriptLine)
import FreeAgent.Backend.Usage (readHermesUsage)
import FreeAgent.Protocol.Bus (Stamper, stamperGraph)
import FreeAgent.Protocol.BusFile (Flow (..), tailLog)
import FreeAgent.Protocol.BusLog (initialiseStamper, postLocal, readFileStrict, readLogStrict, stamperBody)
import FreeAgent.Protocol.BusState
  ( BusState,
    readActiveBatch,
    readCursor,
    readCursorAll,
    readCursorMaybe,
    readRefreshPolicy,
    readTransaction,
    recoverCommittedActive,
    recoverTransaction,
    registerAgent,
    writeCursor,
  )
import FreeAgent.Protocol.Conversion (convertOutput, entryPosts)
import FreeAgent.Protocol.Heartbeat (clearRetirement, recordPid, writeRetirement)
import FreeAgent.Protocol.Pipeline
  ( Batch (..),
    Pipeline (..),
    Settlement (..),
    TurnAdapter (..),
    TurnError (..),
    TurnResult (..),
    runTurn,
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
import System.Directory (createDirectoryIfMissing, doesFileExist, makeAbsolute)
import System.Environment (setEnv)
import System.FilePath (takeDirectory, (</>))
import System.Posix.Process (getProcessID)
import System.Posix.Types (CPid)
import Text.Read (readMaybe)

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
    footprintTranscript :: [(Natural, Text)],
    footprintActive :: Bool
  }
  deriving (Eq, Show, Generic)

type RefreshMachine =
  ( Step (,) (,) RefreshState RefreshState (K IO) (UTCTime, Maybe RefreshPolicy, ()) (CompletedTurn, RefreshObservation),
    RefreshState
  )

data RuntimeState = RuntimeState
  { runtimePipeline :: Pipeline Stamper Session,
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
    startupStamper :: Stamper,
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

data BatchSelection meta = SkipBatch Natural | DeliverBatch (Batch meta)
  deriving (Eq, Show, Generic)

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
  checked <- checkpoint (contextAgents context) initial
  case runtimeError checked of
    Just err -> pure (Left err)
    Nothing -> do
      final <- tailLog (contextRoot context </> "log.jsonl") (seatNames (contextSeat context)) cursor (batchAgent context) checked
      retired <- checkpoint (contextAgents context) (retireRuntime (contextSeat context) final)
      pure (seatResult retired)

initialiseRuntime :: RuntimeContext -> Session -> BusState -> IO (Natural, RuntimeState)
initialiseRuntime context session initialBus = do
  pid <- getProcessID
  stamper <- initialiseStamper (contextRoot context)
  let input =
        StartupInput
          { startupSeat = contextSeat context,
            startupRoot = contextRoot context,
            startupPid = pid,
            startupStamper = stamper,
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
      stamper = startupStamper input
      recovered = recoverBus agentName initialBus
      cursor = readCursor (nextStamp (stamperGraph stamper)) recovered agentName
      bus = startupBus agentName (seatNames seat) (startupPid input) cursor recovered
      state = initialRuntimeState (startupRefreshState input) bus stamper (startupSession input)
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

initialRuntimeState :: Maybe RefreshState -> BusState -> Stamper -> Session -> RuntimeState
initialRuntimeState refreshState bus stamper session =
  RuntimeState
    { runtimePipeline = Pipeline stamper bus session,
      runtimeRequested = Nothing,
      runtimeNote = Nothing,
      runtimeFlow = Continue,
      runtimeError = Nothing,
      runtimeRefresh = refreshState
    }

runtimeBus :: RuntimeState -> BusState
runtimeBus = pipelineBus . runtimePipeline

runtimeStamper :: RuntimeState -> Stamper
runtimeStamper = pipelineLog . runtimePipeline

runtimeSession :: RuntimeState -> Session
runtimeSession = pipelineSession . runtimePipeline

overRuntimeBus :: (BusState -> BusState) -> RuntimeState -> RuntimeState
overRuntimeBus f current =
  current {runtimePipeline = (runtimePipeline current) {pipelineBus = f (runtimeBus current)}}

setRuntimeStamper :: Stamper -> RuntimeState -> RuntimeState
setRuntimeStamper stamper current =
  current {runtimePipeline = (runtimePipeline current) {pipelineLog = stamper}}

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

checkpoint :: RuntimeAgents -> RuntimeState -> IO RuntimeState
checkpoint agents state = checkpointResult state . snd <$> runK (step (runtimeCheckpoint agents)) ((), runtimeBus state)

report :: RuntimeContext -> RuntimeEvent -> IO ()
report context event = void (runAgent (runtimeReport (contextAgents context)) ((), event))

checkpointResult :: RuntimeState -> Either Text () -> RuntimeState
checkpointResult state saved = case (runtimeError state, saved) of
  (Just err, _) -> state {runtimeError = Just err}
  (Nothing, Left why) -> state {runtimeFlow = Halt, runtimeError = Just (RuntimeCheckpointError why)}
  (Nothing, Right ()) -> state

batchAgent :: RuntimeContext -> Agent (K IO) RuntimeState [BPost'] Flow
batchAgent context =
  Channel
    (K (\(state, posts) -> runBatch context state posts >>= checkpoint (contextAgents context)))
    (K (\state -> pure (state, runtimeFlow state)))

appendPost :: FilePath -> Step (,) (,) RuntimeState RuntimeState (K IO) OBusPost ()
appendPost root = Step $ K $ \(state, open) -> do
  newStamper <- runK (commit (stamperBody root)) (runtimeStamper state, open)
  pure (setRuntimeStamper newStamper state, ())

publish :: FilePath -> Step (,) (,) RuntimeState RuntimeState (K IO) [OBusPost] ()
publish root = Step $ K $ \(state, posts) -> do
  stamper <- publishLog root (runtimeStamper state, posts)
  pure (setRuntimeStamper stamper state, ())

runBatch :: RuntimeContext -> RuntimeState -> [BPost'] -> IO RuntimeState
runBatch _ state [] = pure state {runtimeFlow = Continue}
runBatch context state ordinary = case selectBatch agentName (runtimeBus state) ordinary of
  SkipBatch cursor -> pure $ overRuntimeBus (writeCursor agentName cursor) state {runtimeFlow = Continue}
  DeliverBatch batch -> deliverBatch context batch state
  where
    agentName = seatName (contextSeat context)

selectBatch :: Text -> BusState -> [BPost meta] -> BatchSelection meta
selectBatch agentName bus ordinary =
  let deliverable = filter (notElem agentName . from . snd) ordinary
      cursor = max (readCursorAll bus agentName) (node (snd (last ordinary)) + 1)
   in if null deliverable then SkipBatch cursor else DeliverBatch (Batch deliverable cursor)

deliverBatch :: RuntimeContext -> Batch meta -> RuntimeState -> IO RuntimeState
deliverBatch context batch state = do
  let agentName = seatName (contextSeat context)
  prior <- readBatchFootprint (contextRoot context) (runtimeBus state) agentName (batchIds batch)
  if footprintAmbiguous prior
    then ambiguousBatch context batch state
    else attemptDelivery context batch state 1 AutomaticSession

batchIds :: Batch meta -> [Natural]
batchIds = map (node . snd) . batchPosts

batchIdText :: Batch meta -> Text
batchIdText = T.intercalate "," . map (T.pack . show) . batchIds

batchSenderNote :: Text -> Batch meta -> Text
batchSenderNote agentName batch
  | null senders = ""
  | otherwise = "; sender " <> T.intercalate "," senders
  where
    senders = nub [sender | p <- map snd (batchPosts batch), sender <- from p, sender /= agentName]

notice :: RuntimeContext -> Batch meta -> Text -> RuntimeState -> IO RuntimeState
notice context batch line current = do
  let agentName = seatName (contextSeat context)
  footprint <- readBatchFootprint (contextRoot context) (runtimeBus current) agentName (batchIds batch)
  let open =
        OPost [agentName] [] [] $
          line
            <> batchSenderNote agentName batch
            <> "; "
            <> renderFootprint footprint
            <> "; unaddressed on purpose — answering this would spend a turn on it"
  fst <$> runK (step (appendPost (contextRoot context))) (current, open)

ambiguousBatch :: RuntimeContext -> Batch meta -> RuntimeState -> IO RuntimeState
ambiguousBatch context batch current = do
  let agentName = seatName (contextSeat context)
  report context . RuntimeWarning $
    "🟡 " <> agentName <> " ambiguous recovery on posts " <> batchIdText batch <> "; client not re-invoked"
  next <-
    notice
      context
      batch
      "🔴 ambiguous recovery on posts; prior output or turn evidence exists, so automatic replay is refused; reconcile the batch explicitly"
      current
  pure next {runtimeFlow = Halt}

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

attemptDelivery :: RuntimeContext -> Batch meta -> RuntimeState -> Int -> BackendSession -> IO RuntimeState
attemptDelivery context batch current n sessionChoice = do
  prompt <-
    runK
      (commit (contextSeatAgent context))
      ((), entryPosts (batchPosts batch))
  started <- getCurrentTime
  let agentName = seatName (contextSeat context)
      adapter = deliveryAdapter context batch current n started sessionChoice
  (pipeline, result) <- runTurn agentName sessionChoice batch prompt adapter (runtimePipeline current)
  let next = current {runtimePipeline = pipeline}
  case result of
    Left TurnAmbiguous -> ambiguousBatch context batch next
    Left (TurnRefused err) -> environmentFailed context batch next ("send refused: " <> T.pack (show err))
    Right (TurnResult _ settlement completed) -> case settlement of
      SettlementCompleted -> case completed of
        Just completion -> completeDelivery context batch next completion
        Nothing -> failedBatch context batch next "completed turn missing completion policy"
      SettlementCancelled -> pure next {runtimeFlow = Halt}
      SettlementRetry why -> do
        report context . RuntimeWarning $
          "🟡 " <> agentName <> " stale session on posts " <> batchIdText batch <> "; one explicit fresh attempt: " <> T.take 200 why
        attemptDelivery context batch next (n + 1) FreshSession
      SettlementFailed why -> failedBatch context batch next why
      SettlementTerminal {} -> pure next {runtimeFlow = Continue}
      SettlementInterrupted why -> interruptedBatch context batch next why
      SettlementUnavailable why -> environmentFailed context batch next why

deliveryAdapter :: RuntimeContext -> Batch meta -> RuntimeState -> Int -> UTCTime -> BackendSession -> TurnAdapter IO Stamper Session RuntimeCompletion
deliveryAdapter context batch current n started sessionChoice =
  TurnAdapter
    { turnBackend = backendAgent sessionChoice,
      turnPublish = publishLog (contextRoot context),
      turnObserve = observeDelivery context batch n started,
      turnFinish = finishDelivery context batch current n started
    }

publishLog :: FilePath -> (Stamper, [OBusPost]) -> IO Stamper
publishLog root (stamper, posts) =
  foldM (curry (runK (commit (stamperBody root)))) stamper posts

observeDelivery :: RuntimeContext -> Batch meta -> Int -> UTCTime -> BackendOutcome -> IO ()
observeDelivery context batch n started outcome = case outcome of
  Completed {} -> pure ()
  Ceiling {} -> pure ()
  Exhausted {} -> pure ()
  Unavailable _ -> pure ()
  _ -> do
    ended <- getCurrentTime
    recordTranscript context batch n outcome started ended

finishDelivery :: RuntimeContext -> Batch meta -> RuntimeState -> Int -> UTCTime -> BackendOutcome -> Settlement -> Pipeline Stamper Session -> IO (Pipeline Stamper Session, Maybe RuntimeCompletion, [OBusPost])
finishDelivery context batch current n started outcome settlement pipeline =
  let next = current {runtimePipeline = pipeline}
   in case settlement of
        SettlementCompleted -> do
          ended <- getCurrentTime
          recordTranscript context batch n outcome started ended
          (completedState, (after, extra)) <- runK (step (completedAfter context)) (next, ended)
          pure (runtimePipeline completedState, Just (RuntimeCompletion after (runtimeRefresh completedState)), extra)
        SettlementTerminal kind why -> do
          ended <- getCurrentTime
          recordTranscript context batch n outcome started ended
          noticed <- terminalNotice context batch next kind why
          pure (runtimePipeline noticed, Nothing, [])
        _ -> pure (pipeline, Nothing, [])

appendOutput :: RuntimeContext -> Step (,) (,) RuntimeState RuntimeState (K IO) BackendOutput ()
appendOutput context = Step $ K $ \(current, output) ->
  let agentName = seatName (contextSeat context)
   in runK (step (publish (contextRoot context))) (current, convertOutput agentName output)

recordTranscript :: RuntimeContext -> Batch meta -> Int -> BackendOutcome -> UTCTime -> UTCTime -> IO ()
recordTranscript context batch n outcome started ended =
  appendBackendTranscript transcript (node (snd (last (batchPosts batch)))) started ended (Just n) outcome
  where
    root = contextRoot context
    agentName = seatName (contextSeat context)
    transcript = root </> ".transcripts" </> T.unpack agentName <> ".jsonl"

completeDelivery :: RuntimeContext -> Batch meta -> RuntimeState -> RuntimeCompletion -> IO RuntimeState
completeDelivery context batch current (RuntimeCompletion after refreshState) = do
  let (completed, stopRequest) = step settleCompleted (current {runtimeRefresh = refreshState}, after)
  case stopRequest >>= policyPreReboot . requestPolicy of
    Nothing -> pure completed
    Just prompt -> preRebootNote context batch completed prompt

settleCompleted :: Step (,) (,) RuntimeState RuntimeState (->) AfterTurn (Maybe RefreshRequest)
settleCompleted = Step $ \(current, after) ->
  let (stopRequest, verdict) = case after of
        CarryOn -> (Nothing, Continue)
        StopAfter request -> (Just request, Halt)
      completed = current {runtimeRequested = stopRequest, runtimeFlow = verdict}
   in (completed, stopRequest)

preRebootNote :: RuntimeContext -> Batch meta -> RuntimeState -> Text -> IO RuntimeState
preRebootNote context batch published prompt = do
  (next, note) <- leaveNote context batch published prompt
  pure next {runtimeNote = note}

leaveNote :: RuntimeContext -> Batch meta -> RuntimeState -> Text -> IO (RuntimeState, Maybe Text)
leaveNote context batch current prompt = do
  started <- getCurrentTime
  accepted <- runK (commit (backendAgent AutomaticSession)) (runtimeSession current, prompt)
  case accepted of
    Left err -> do
      report context . RuntimeWarning . T.pack $
        "pre-reboot prompt refused: " <> show err <> "; restarting without a note"
      pure (current, Nothing)
    Right session -> drainNote context batch (setRuntimeSession session current) started []

drainNote :: RuntimeContext -> Batch meta -> RuntimeState -> UTCTime -> [Text] -> IO (RuntimeState, Maybe Text)
drainNote context batch noteState started chunks = do
  (session, event) <- runK (emit (backendAgent AutomaticSession)) (runtimeSession noteState)
  let eventState = setRuntimeSession session noteState
  case event of
    Output output -> do
      next <- fst <$> runK (step (appendOutput context)) (eventState, output)
      let chunks' = case outputChannel output of
            ReplyOutput -> outputText output : chunks
            _ -> chunks
      drainNote context batch next started chunks'
    Settled outcome -> do
      ended <- getCurrentTime
      recordTranscript context batch 1 outcome started ended
      case outcome of
        Completed _ -> pure (eventState, Just (T.intercalate "\n" (reverse chunks)))
        _ -> do
          report context . RuntimeWarning . T.pack $
            "pre-reboot prompt did not complete: " <> take 200 (show outcome) <> "; restarting without a note"
          pure (eventState, Nothing)

environmentFailed :: RuntimeContext -> Batch meta -> RuntimeState -> Text -> IO RuntimeState
environmentFailed context batch current why = do
  next <- notice context batch ("🔴 backend unavailable on posts " <> batchIdText batch <> "; no turn started and the cursor is unmoved") current
  pure next {runtimeFlow = Halt, runtimeError = Just (RuntimeBackendUnavailable why)}

failedBatch :: RuntimeContext -> Batch meta -> RuntimeState -> Text -> IO RuntimeState
failedBatch context batch current why = do
  next <- notice context batch ("🔴 backend failed on posts " <> batchIdText batch <> "; no automatic retry or skip; reconcile before restart") current
  pure next {runtimeFlow = Halt, runtimeError = Just (RuntimeBackendFailed why)}

interruptedBatch :: RuntimeContext -> Batch meta -> RuntimeState -> Text -> IO RuntimeState
interruptedBatch context batch current why = do
  let agentName = seatName (contextSeat context)
  report context . RuntimeWarning $
    "🔴 " <> agentName <> " interrupted on posts " <> batchIdText batch <> "; input left unsettled: " <> T.take 400 why
  next <- notice context batch ("🔴 interrupted on posts " <> batchIdText batch <> "; no automatic replay and the cursor is unmoved") current
  pure next {runtimeFlow = Halt}

terminalNotice :: RuntimeContext -> Batch meta -> RuntimeState -> Text -> Text -> IO RuntimeState
terminalNotice context batch current kind why = do
  let agentName = seatName (contextSeat context)
  report context . RuntimeWarning $
    "🔴 " <> agentName <> " " <> kind <> " on posts " <> batchIdText batch <> "; committed without replay: " <> T.take 400 why
  notice context batch ("🔴 " <> kind <> " on posts " <> batchIdText batch <> "; batch closed as a terminal decision without replay") current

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
          traverse_ (postLocal root) (rebootHandoff (seatName seat) (policyPostReboot (requestPolicy request)) note archive)
          supervise root nextBus next {refreshPending = Nothing}

appendBackendTranscript :: FilePath -> Natural -> UTCTime -> UTCTime -> Maybe Int -> BackendOutcome -> IO ()
appendBackendTranscript path postId started ended attempt outcome = do
  createDirectoryIfMissing True (takeDirectory path)
  TIO.appendFile path (encodeTranscriptLine record <> "\n")
  where
    evidence = case outcome of
      Completed value -> Just value
      Cancelled value -> Just value
      Failed _ _ value -> Just value
      Stale _ value -> Just value
      Exhausted _ value -> Just value
      Interrupted _ value -> Just value
      Ceiling _ value -> Just value
      Unavailable _ -> Nothing
    transcriptOutcome = case outcome of
      Completed _ -> TranscriptSettled
      Cancelled _ -> TranscriptCancelled
      Interrupted _ _ -> TranscriptCancelled
      _ -> TranscriptFailed
    fallbackExit = case outcome of
      Completed _ -> 0
      Cancelled _ -> 130
      Interrupted _ _ -> 130
      _ -> 1
    record =
      TranscriptRecord
        { trStamp = fromIntegral postId,
          trTimestamp = started,
          trExitCode = fromMaybe fallbackExit (evidence >>= evidenceExitCode),
          trElapsedMs = floor (realToFrac (diffUTCTime ended started) * (1000 :: Double)),
          trOutcome = transcriptOutcome,
          trAttempt = attempt,
          trSessionId = evidence >>= evidenceSessionId,
          trRaw = T.intercalate "\n" (filter (not . T.null) [maybe "" evidenceRawOutput evidence, fromMaybe "" (evidence >>= evidenceUsage)])
        }

footprintAmbiguous :: BatchFootprint -> Bool
footprintAmbiguous footprint =
  footprintActive footprint || any ((== "settled") . snd) (footprintTranscript footprint)

renderFootprint :: BatchFootprint -> Text
renderFootprint footprint =
  "evidence published " <> published <> "; transcript " <> rows <> "; active " <> if footprintActive footprint then "yes" else "no"
  where
    published = case footprintPublished footprint of
      [] -> "none"
      ids -> T.intercalate "," (map (T.pack . show) ids)
    rows = case footprintTranscript footprint of
      [] -> "none"
      values ->
        T.pack (show (length values))
          <> " rows ("
          <> T.intercalate "," [T.pack (show pid) <> ":" <> outcome | (pid, outcome) <- values]
          <> ")"

readBatchFootprint :: FilePath -> BusState -> Text -> [Natural] -> IO BatchFootprint
readBatchFootprint root bus agentName ids = do
  published <- readPublished
  transcript <- readTranscript
  let active = maybe False (any (`elem` ids)) (readActiveBatch bus agentName)
  pure (BatchFootprint published transcript active)
  where
    readPublished = do
      let path = root </> "log.jsonl"
      exists <- doesFileExist path
      if not exists
        then pure []
        else do
          posts <- readLogStrict path
          pure
            [ node (snd stored)
            | stored <- posts,
              let post = snd stored,
              agentName `elem` from post,
              any (`elem` ids) (edge post)
            ]
    readTranscript = do
      let path = root </> ".transcripts" </> T.unpack agentName <> ".jsonl"
      exists <- doesFileExist path
      if not exists
        then pure []
        else do
          content <- readFileStrict path
          pure
            [ (pid, outcome)
            | line <- T.lines content,
              Just pid <- [rowPost line],
              pid `elem` ids,
              Just outcome <- [rowOutcome line]
            ]
    rowPost line = readMaybe . T.unpack . T.takeWhile (/= ',') =<< T.stripPrefix "{\"post_id\":" line
    rowOutcome line = case T.breakOn "\"outcome\":\"" line of
      (_, rest)
        | T.null rest -> Nothing
        | otherwise -> Just (T.takeWhile (/= '"') (T.drop (T.length "\"outcome\":\"") rest))
