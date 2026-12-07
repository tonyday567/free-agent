{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The live seat runtime over one Backend session, decomposed into protocol
-- machines and the runners that supply their effects.
--
-- @RuntimeState@ is the explicit product of durable @BusState@, the incremental
-- log-image @Stamper@, optional @RefreshState@, and delivery and reboot control.
-- @RuntimeContext@ is immutable runner environment: seat configuration, caller
-- agents, the postal channel, an open backend session, and the refresh machine.
-- The one-shot handoff is startup input, not another bus channel.
--
-- Pure @Step@s perform startup and completed settlement. Effectful @Step@s
-- publish pending posts through @stamperBody@, append backend output, and compose
-- after-turn completion with refresh. @batchAgent@ remains a @Body@ because its
-- @Flow@ observes the fresh runtime channel. @SeatAgent@ has independent prompt
-- and completion legs; its optional handoff and addressed posts commit to a
-- backend prompt, and its emit returns @AfterTurn@ with pending posts.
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
-- pending posts, and checkpoints the resulting channel. Refresh supervision
-- carries the resulting bus and refresh state into the next session.
module FreeAgent.Protocol.Runtime
  ( Seat (..),
    StoredPost,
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
import Circuit.Post (PendingPost, Post (..), pendingPost)
import Circuit.Post.Graph (nextStamp)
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
import FreeAgent.Protocol.BusLog (initialiseStamper, readFileStrict, readLogStrict, stamperBody)
import FreeAgent.Protocol.BusState
  ( BusState,
    claimActiveBatch,
    clearActiveBatch,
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
    writeTransaction,
  )
import FreeAgent.Protocol.Heartbeat (clearRetirement, recordPid, writeRetirement)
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

maxConsecutiveSkips :: Int
maxConsecutiveSkips = 3

type StoredPost = (UTCTime, Post Natural [] Text Text)

type SeatAgent = Channel (,) (,) (Maybe Text) Text () AfterTurn (K IO) [Post Natural [] Text Text] [PendingPost Natural [] Text Text]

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

type CompletedTurn = (AfterTurn, [PendingPost Natural [] Text Text])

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
  { runtimeBus :: BusState,
    runtimeStamper :: Stamper,
    runtimeSkips :: Int,
    runtimeRequested :: Maybe RefreshRequest,
    runtimeNote :: Maybe Text,
    runtimeFlow :: Flow,
    runtimeError :: Maybe RuntimeError,
    runtimeHandoff :: Maybe Text,
    runtimeFirstDelivery :: Bool,
    runtimeRefresh :: Maybe RefreshState
  }
  deriving (Generic)

data StartupInput = StartupInput
  { startupSeat :: Seat,
    startupRoot :: FilePath,
    startupPid :: CPid,
    startupStamper :: Stamper,
    startupHandoff :: Maybe Text,
    startupRefreshState :: Maybe RefreshState
  }
  deriving (Eq, Show, Generic)

data SeatResult = SeatResult (Maybe RefreshRequest) (Maybe Text) BusState (Maybe RefreshState)
  deriving (Generic)

data RuntimeContext = RuntimeContext
  { contextAgents :: RuntimeAgents,
    contextRoot :: FilePath,
    contextSeat :: Seat,
    contextSeatAgent :: SeatAgent,
    contextSession :: Session,
    contextRefreshMachine :: Maybe RefreshMachine
  }
  deriving (Generic)

data Batch = Batch
  { batchPosts :: [StoredPost],
    batchCursor :: Natural
  }
  deriving (Eq, Show, Generic)

data BatchSelection = SkipBatch Natural | DeliverBatch Batch
  deriving (Eq, Show, Generic)

data Settlement
  = SettlementCompleted
  | SettlementCancelled
  | SettlementRetry Text
  | SettlementFailed Text
  | SettlementTerminal Text Text
  | SettlementInterrupted Text
  | SettlementUnavailable Text
  deriving (Eq, Show, Generic)

runSeat :: RuntimeAgents -> Either Text BusState -> Seat -> Backend -> SeatAgent -> IO (Either RuntimeError ())
runSeat agents loaded seat backend agent = do
  root <- makeAbsolute (seatRoot seat)
  case loaded of
    Left why -> pure (Left (RuntimeLoadError why))
    Right initial -> void <$> runSeatResult agents root seat backend agent Nothing initial Nothing

runSeatResult :: RuntimeAgents -> FilePath -> Seat -> Backend -> SeatAgent -> Maybe Text -> BusState -> Maybe RefreshMachine -> IO (Either RuntimeError SeatResult)
runSeatResult agents root seat backend agent handoff initialBus refreshMachine = do
  setEnv "FREE_AGENT_BUS_ROOT" root
  bracket (openBackend backend) closeSession $ \session ->
    case sessionStartupFailure session of
      Just outcome -> pure (Left (RuntimeBackendStartup outcome))
      Nothing -> runSession (RuntimeContext agents root seat agent session refreshMachine) handoff initialBus

runSession :: RuntimeContext -> Maybe Text -> BusState -> IO (Either RuntimeError SeatResult)
runSession context handoff initialBus = do
  (cursor, initial) <- initialiseRuntime context handoff initialBus
  checked <- checkpoint (contextAgents context) initial
  case runtimeError checked of
    Just err -> pure (Left err)
    Nothing -> do
      final <- tailLog (contextRoot context </> "log.jsonl") (seatNames (contextSeat context)) cursor (batchAgent context) checked
      retired <- checkpoint (contextAgents context) (retireRuntime (contextSeat context) final)
      pure (seatResult retired)

initialiseRuntime :: RuntimeContext -> Maybe Text -> BusState -> IO (Natural, RuntimeState)
initialiseRuntime context handoff initialBus = do
  pid <- getProcessID
  stamper <- initialiseStamper (contextRoot context)
  let input =
        StartupInput
          { startupSeat = contextSeat context,
            startupRoot = contextRoot context,
            startupPid = pid,
            startupStamper = stamper,
            startupHandoff = handoff,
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
      state = initialRuntimeState (startupHandoff input) (startupRefreshState input) bus stamper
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

initialRuntimeState :: Maybe Text -> Maybe RefreshState -> BusState -> Stamper -> RuntimeState
initialRuntimeState handoff refreshState bus stamper =
  RuntimeState
    { runtimeBus = bus,
      runtimeStamper = stamper,
      runtimeSkips = 0,
      runtimeRequested = Nothing,
      runtimeNote = Nothing,
      runtimeFlow = Continue,
      runtimeError = Nothing,
      runtimeHandoff = handoff,
      runtimeFirstDelivery = True,
      runtimeRefresh = refreshState
    }

startupEvents :: FilePath -> [Text] -> CPid -> Natural -> [RuntimeEvent]
startupEvents root names pid cursor =
  [ RuntimeInfo $ "🟢 free-agent seat starting: " <> T.intercalate "," names <> " (pid=" <> T.pack (show pid) <> ")",
    RuntimeInfo ("   root: " <> T.pack root),
    RuntimeInfo ("   cursor: " <> T.pack (show cursor))
  ]

retireRuntime :: Seat -> RuntimeState -> RuntimeState
retireRuntime seat final =
  final {runtimeBus = writeRetirement (seatName seat) (runtimeBus final)}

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

batchAgent :: RuntimeContext -> Agent (K IO) RuntimeState [StoredPost] Flow
batchAgent context =
  Channel
    (K (\(state, posts) -> runBatch context state posts >>= checkpoint (contextAgents context)))
    (K (\state -> pure (state, runtimeFlow state)))

appendPost :: FilePath -> Step (,) (,) RuntimeState RuntimeState (K IO) (PendingPost Natural [] Text Text) ()
appendPost root = Step $ K $ \(state, pending) -> do
  newStamper <- runK (commit (stamperBody root)) (runtimeStamper state, pending)
  pure (state {runtimeStamper = newStamper}, ())

publish :: FilePath -> Step (,) (,) RuntimeState RuntimeState (K IO) [PendingPost Natural [] Text Text] ()
publish root = Step $ K $ \(state, posts) -> do
  next <- foldM (\current pending -> fst <$> runK (step (appendPost root)) (current, pending)) state posts
  pure (next, ())

runBatch :: RuntimeContext -> RuntimeState -> [StoredPost] -> IO RuntimeState
runBatch _ state [] = pure state {runtimeFlow = Continue}
runBatch context state ordinary = case selectBatch agentName (runtimeBus state) ordinary of
  SkipBatch cursor -> pure state {runtimeBus = writeCursor agentName cursor (runtimeBus state), runtimeFlow = Continue}
  DeliverBatch batch -> deliverBatch context batch state
  where
    agentName = seatName (contextSeat context)

selectBatch :: Text -> BusState -> [StoredPost] -> BatchSelection
selectBatch agentName bus ordinary =
  let deliverable = filter (notElem agentName . from . snd) ordinary
      cursor = max (readCursorAll bus agentName) (stamp (snd (last ordinary)) + 1)
   in if null deliverable then SkipBatch cursor else DeliverBatch (Batch deliverable cursor)

deliverBatch :: RuntimeContext -> Batch -> RuntimeState -> IO RuntimeState
deliverBatch context batch state = do
  let agentName = seatName (contextSeat context)
  prior <- readBatchFootprint (contextRoot context) (runtimeBus state) agentName (batchIds batch)
  if footprintAmbiguous prior
    then ambiguousBatch context batch state
    else attemptDelivery context batch state 1 AutomaticSession

batchIds :: Batch -> [Natural]
batchIds = map (stamp . snd) . batchPosts

batchIdText :: Batch -> Text
batchIdText = T.intercalate "," . map (T.pack . show) . batchIds

batchSenderNote :: Text -> Batch -> Text
batchSenderNote agentName batch
  | null senders = ""
  | otherwise = "; sender " <> T.intercalate "," senders
  where
    senders = nub [sender | p <- map snd (batchPosts batch), sender <- from p, sender /= agentName]

notice :: RuntimeContext -> Batch -> Text -> RuntimeState -> IO RuntimeState
notice context batch line current = do
  let agentName = seatName (contextSeat context)
  footprint <- readBatchFootprint (contextRoot context) (runtimeBus current) agentName (batchIds batch)
  let pending =
        pendingPost [agentName] [] $
          line
            <> batchSenderNote agentName batch
            <> "; "
            <> renderFootprint footprint
            <> "; unaddressed on purpose — answering this would spend a turn on it"
  fst <$> runK (step (appendPost (contextRoot context))) (current, pending)

ambiguousBatch :: RuntimeContext -> Batch -> RuntimeState -> IO RuntimeState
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
        pendingPost [agentName] [] $
          "🔵 automatic refresh at " <> T.pack (show (requestTokens request)) <> " prompt tokens"

claimDelivery :: RuntimeContext -> Batch -> RuntimeState -> (Bool, RuntimeState)
claimDelivery context batch current =
  let agentName = seatName (contextSeat context)
      (claimed, claimedBus) = claimActiveBatch agentName (batchIds batch) (runtimeBus current)
   in (claimed, current {runtimeBus = claimedBus, runtimeFirstDelivery = False})

classifySettlement :: BackendSession -> BackendOutcome -> Settlement
classifySettlement sessionChoice = \case
  Completed _ -> SettlementCompleted
  Cancelled _ -> SettlementCancelled
  Stale why _
    | sessionChoice == AutomaticSession -> SettlementRetry why
    | otherwise -> SettlementFailed ("stale fresh session: " <> why)
  Failed kind why _ -> SettlementFailed (outcomeDetail kind why)
  Ceiling why _ -> SettlementTerminal "tool-iteration ceiling" why
  Exhausted why _ -> SettlementTerminal "context exhaustion" why
  Interrupted why _ -> SettlementInterrupted why
  Unavailable why -> SettlementUnavailable why

attemptDelivery :: RuntimeContext -> Batch -> RuntimeState -> Int -> BackendSession -> IO RuntimeState
attemptDelivery context batch current n sessionChoice = do
  prompt <-
    runK
      (commit (contextSeatAgent context))
      (if runtimeFirstDelivery current then runtimeHandoff current else Nothing, fmap snd (batchPosts batch))
  started <- getCurrentTime
  let (claimed, claimedState) = claimDelivery context batch current
  if not claimed
    then ambiguousBatch context batch current
    else do
      accepted <- sendSession (contextSession context) (BackendRequest prompt sessionChoice)
      case accepted of
        Left err -> environmentFailed context batch (clearActive context claimedState) ("send refused: " <> T.pack (show err))
        Right () -> drainDelivery context batch claimedState n sessionChoice started

drainDelivery :: RuntimeContext -> Batch -> RuntimeState -> Int -> BackendSession -> UTCTime -> IO RuntimeState
drainDelivery context batch current n sessionChoice started = do
  event <- nextEvent (contextSession context)
  case event of
    Output output -> do
      next <- fst <$> runK (step (appendOutput context)) (current, output)
      drainDelivery context batch next n sessionChoice started
    Settled (Unavailable why) -> environmentFailed context batch (clearActive context current) why
    Settled outcome -> settleDelivery context batch current n sessionChoice started outcome

appendOutput :: RuntimeContext -> Step (,) (,) RuntimeState RuntimeState (K IO) BackendOutput ()
appendOutput context = Step $ K $ \(current, output) ->
  let agentName = seatName (contextSeat context)
   in runK (step (appendPost (contextRoot context))) (current, pendingPost [agentName] [] (outputText output))

settleDelivery :: RuntimeContext -> Batch -> RuntimeState -> Int -> BackendSession -> UTCTime -> BackendOutcome -> IO RuntimeState
settleDelivery context batch current n sessionChoice started outcome = do
  ended <- getCurrentTime
  recordTranscript context batch n outcome started ended
  let agentName = seatName (contextSeat context)
      cleared = clearAfterOutcome context outcome current
  case classifySettlement sessionChoice outcome of
    SettlementCompleted -> completeDelivery context batch cleared ended
    SettlementCancelled -> pure cleared {runtimeFlow = Halt}
    SettlementRetry why -> do
      report context . RuntimeWarning $
        "🟡 " <> agentName <> " stale session on posts " <> batchIdText batch <> "; one explicit fresh attempt: " <> T.take 200 why
      attemptDelivery context batch cleared (n + 1) FreshSession
    SettlementFailed why -> failedBatch context batch cleared why
    SettlementTerminal kind why -> terminalBatch context batch cleared kind why
    SettlementInterrupted why -> interruptedBatch context batch cleared why
    SettlementUnavailable why -> environmentFailed context batch cleared why

recordTranscript :: RuntimeContext -> Batch -> Int -> BackendOutcome -> UTCTime -> UTCTime -> IO ()
recordTranscript context batch n outcome started ended =
  appendBackendTranscript transcript (stamp (snd (last (batchPosts batch)))) started ended (Just n) outcome
  where
    root = contextRoot context
    agentName = seatName (contextSeat context)
    transcript = root </> ".transcripts" </> T.unpack agentName <> ".jsonl"

clearActive :: RuntimeContext -> RuntimeState -> RuntimeState
clearActive context current =
  current {runtimeBus = clearActiveBatch (seatName (contextSeat context)) (runtimeBus current)}

clearAfterOutcome :: RuntimeContext -> BackendOutcome -> RuntimeState -> RuntimeState
clearAfterOutcome context outcome current = case outcome of
  Ceiling {} -> current
  Exhausted {} -> current
  _ -> clearActive context current

completeDelivery :: RuntimeContext -> Batch -> RuntimeState -> UTCTime -> IO RuntimeState
completeDelivery context batch current ended = do
  (completedState, (after, extra)) <- runK (step (completedAfter context)) (current, ended)
  let (settled, stopRequest) = step (settleCompleted (seatName (contextSeat context)) batch) (completedState, after)
  (published, ()) <- runK (step (publish (contextRoot context))) (settled, extra)
  case stopRequest >>= policyPreReboot . requestPolicy of
    Nothing -> pure published
    Just prompt -> preRebootNote context batch published prompt

settleCompleted :: Text -> Batch -> Step (,) (,) RuntimeState RuntimeState (->) AfterTurn (Maybe RefreshRequest)
settleCompleted agentName batch = Step $ \(current, after) ->
  let (stopRequest, verdict) = case after of
        CarryOn -> (Nothing, Continue)
        StopAfter request -> (Just request, Halt)
      settled =
        current
          { runtimeBus = writeCursor agentName (batchCursor batch) . writeTransaction agentName (batchCursor batch) $ runtimeBus current,
            runtimeSkips = 0,
            runtimeRequested = stopRequest,
            runtimeFlow = verdict
          }
   in (settled, stopRequest)

preRebootNote :: RuntimeContext -> Batch -> RuntimeState -> Text -> IO RuntimeState
preRebootNote context batch published prompt = do
  (next, note) <- leaveNote context batch published prompt
  pure next {runtimeNote = note}

leaveNote :: RuntimeContext -> Batch -> RuntimeState -> Text -> IO (RuntimeState, Maybe Text)
leaveNote context batch current prompt = do
  started <- getCurrentTime
  accepted <- sendSession (contextSession context) (BackendRequest prompt AutomaticSession)
  case accepted of
    Left err -> do
      report context . RuntimeWarning . T.pack $
        "pre-reboot prompt refused: " <> show err <> "; restarting without a note"
      pure (current, Nothing)
    Right () -> drainNote context batch current started []

drainNote :: RuntimeContext -> Batch -> RuntimeState -> UTCTime -> [Text] -> IO (RuntimeState, Maybe Text)
drainNote context batch noteState started chunks = do
  event <- nextEvent (contextSession context)
  case event of
    Output output -> do
      next <- fst <$> runK (step (appendOutput context)) (noteState, output)
      let chunks' = case outputChannel output of
            ReplyOutput -> outputText output : chunks
            _ -> chunks
      drainNote context batch next started chunks'
    Settled outcome -> do
      ended <- getCurrentTime
      recordTranscript context batch 1 outcome started ended
      case outcome of
        Completed _ -> pure (noteState, Just (T.intercalate "\n" (reverse chunks)))
        _ -> do
          report context . RuntimeWarning . T.pack $
            "pre-reboot prompt did not complete: " <> take 200 (show outcome) <> "; restarting without a note"
          pure (noteState, Nothing)

environmentFailed :: RuntimeContext -> Batch -> RuntimeState -> Text -> IO RuntimeState
environmentFailed context batch current why = do
  next <- notice context batch ("🔴 backend unavailable on posts " <> batchIdText batch <> "; no turn started and the cursor is unmoved") current
  pure next {runtimeFlow = Halt, runtimeError = Just (RuntimeBackendUnavailable why)}

failedBatch :: RuntimeContext -> Batch -> RuntimeState -> Text -> IO RuntimeState
failedBatch context batch current why = do
  next <- notice context batch ("🔴 backend failed on posts " <> batchIdText batch <> "; no automatic retry or skip; reconcile before restart") current
  pure next {runtimeFlow = Halt, runtimeError = Just (RuntimeBackendFailed why)}

interruptedBatch :: RuntimeContext -> Batch -> RuntimeState -> Text -> IO RuntimeState
interruptedBatch context batch current why = do
  let agentName = seatName (contextSeat context)
  report context . RuntimeWarning $
    "🔴 " <> agentName <> " interrupted on posts " <> batchIdText batch <> "; input left unsettled: " <> T.take 400 why
  next <- notice context batch ("🔴 interrupted on posts " <> batchIdText batch <> "; no automatic replay and the cursor is unmoved") current
  pure next {runtimeFlow = Halt}

terminalBatch :: RuntimeContext -> Batch -> RuntimeState -> Text -> Text -> IO RuntimeState
terminalBatch context batch current kind why = do
  let agentName = seatName (contextSeat context)
  report context . RuntimeWarning $
    "🔴 " <> agentName <> " " <> kind <> " on posts " <> batchIdText batch <> "; committed without replay: " <> T.take 400 why
  next <- notice context batch ("🔴 " <> kind <> " on posts " <> batchIdText batch <> "; batch closed as a terminal decision without replay") current
  pure (settleTerminal agentName batch next)

settleTerminal :: Text -> Batch -> RuntimeState -> RuntimeState
settleTerminal agentName batch current =
  let seen = runtimeSkips current + 1
   in current
        { runtimeBus = clearActiveBatch agentName . writeCursor agentName (batchCursor batch) . writeTransaction agentName (batchCursor batch) $ runtimeBus current,
          runtimeSkips = seen,
          runtimeFlow = if seen >= maxConsecutiveSkips then Halt else Continue
        }

runRefreshedSeat :: RuntimeAgents -> Either Text BusState -> RebootConfig -> Seat -> Backend -> SeatAgent -> IO (Either RuntimeError ())
runRefreshedSeat agents loaded rebootConfig seat backend agent = do
  root <- makeAbsolute (seatRoot seat)
  case loaded of
    Left why -> pure (Left (RuntimeLoadError why))
    Right initial -> supervise root initial Nothing initialRefreshState
  where
    measure = actionAgent (const (fmap snd <$> readHermesUsage (rebootSessionFile rebootConfig)))
    mainAgent :: Agent (K IO) () () CompletedTurn
    mainAgent = actionAgent (const (runK (emit agent) ()))
    refreshAgent = refresh measure mainAgent

    supervise root bus handoff initial = do
      result <- runSeatResult agents root seat backend agent handoff bus (Just (refreshAgent, initial))
      case result of
        Left err -> pure (Left err)
        Right (SeatResult Nothing _ _ _) -> pure (Right ())
        Right (SeatResult (Just request) note nextBus nextState) -> do
          let next = fromMaybe initial nextState
          archive <- preserveForRefresh nextBus (seatName seat) (rebootSessionFile rebootConfig) request
          supervise
            root
            nextBus
            (rebootHandoff (policyPostReboot (requestPolicy request)) note archive)
            next {refreshPending = Nothing}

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

outcomeDetail :: FailureKind -> Text -> Text
outcomeDetail kind why = T.pack (show kind) <> ": " <> why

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
            [ stamp (snd stored)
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
