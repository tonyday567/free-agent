{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The live seat runtime over one Backend session, decomposed into protocol
-- machines and the runners that supply their effects.
--
-- @RuntimeState@ combines the canonical @Pipeline@ of durable @BoardState@,
-- explicit committed-log state, and open backend session with optional
-- @RefreshState@ and delivery and reboot control. @RuntimeContext@ is immutable
-- runner environment: seat configuration, caller agents, the postal channel,
-- and the refresh machine.
--
-- Pure @Step@s perform startup and after-turn control. The shared @runTurn@
-- converts and publishes backend events, classifies outcomes, and settles every
-- observed outcome. @TurnAgents@ supplies explicit publication, observation,
-- and finishing agents; production steps publish open posts through
-- @commitPost@, deliver notices, and compose after-turn completion with
-- refresh. @batchAgent@ remains a @Body@ because its @Flow@ observes the fresh
-- runtime channel. @SeatAgent@ has independent prompt and completion legs;
-- addressed posts commit to a backend prompt, and its emit returns @AfterTurn@
-- with open posts. Refresh supervision publishes its handoff as an addressed
-- open post for ordinary delivery to the fresh session.
--
-- 'runSeat' and 'runRefreshedSeat' are effectful runners. They acquire process
-- and log state, open and close the backend, drain backend events, watch the
-- log, and supervise refresh. Callers supply an already
-- loaded snapshot and 'RuntimeAgents': checkpoint persistence is a fused @Step@,
-- while reporting is an @Agent@. The executable chooses snapshot files and
-- terminal rendering; fatal failures remain typed 'RuntimeError' values.
--
-- An ordinary session acquires its seat, runs startup and checkpoint, processes
-- addressed batches, retires, and writes a final checkpoint. A delivered batch
-- commits its prompt, stores attempt-start and native event posts, adds derived
-- replies, completes and settles the turn, and checkpoints the resulting
-- channel. Refresh supervision carries the resulting bus and refresh state into
-- the next session.
module FreeAgent.Protocol.Runtime
  ( Seat (..),
    SeatAgent,
    AfterTurn (..),
    RebootConfig (..),
    RuntimeAgents (..),
    RuntimeEvent (..),
    RuntimeError (..),
    RuntimeState (..),
    renderRuntimeError,
    SeatChannel (..),
    seatChannelClosed,
    openSeatChannel,
    closeSeatChannel,
    RuntimeLegs (..),
    ioRuntimeLegs,
    ioRuntimeLegsWithMeter,
    acquireSeatResource,
    releaseSeatResource,
    RefreshHandoffPlan (..),
    RefreshDecision (..),
    refreshDecision,
    applyRefreshHandoff,
    initialRuntimeState,
    checkpointResult,
    retireRuntime,
    runSeat,
    runRefreshedSeat,
    runRefreshedSeatWithMeter,
  )
where

import Bus.Log (BPost', BusPost, OBusPost, Stamper, commitStamper, loadLog, stamperGraph, stamperPosts)
import Bus.Post (Post (..), nextStamp, unStamped)
import Bus.State
  ( BoardState,
    readCursor,
    readCursorMaybe,
    readTransaction,
    recoverTransaction,
    registerAgent,
    writeCursor,
    writeTransaction,
  )
import Circuit.Category (K (..))
import Circuit.Channel (Channel (Channel, commit, emit), Step (..))
import Control.Exception (bracket)
import Control.Monad (void)
import Data.Foldable (traverse_)
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Clock (UTCTime, getCurrentTime)
import FreeAgent.Agent (Agent, actionAgent, runAgent)
import FreeAgent.Backend
import FreeAgent.Backend.Usage (readHermesUsage)
import FreeAgent.Bus.File (Flow (..), tailLog)
import FreeAgent.Bus.Log (commitPosts)
import FreeAgent.Protocol.Conversion (attemptStarted, convertEvent, entryPosts)
import FreeAgent.Protocol.Heartbeat (clearRetirement, probePid, writeRetirement)
import FreeAgent.Protocol.Pipeline
  ( Batch (..),
    BatchSelection (..),
    Pipeline (..),
    Settlement (..),
    TurnAgents (..),
    TurnError (..),
    TurnInput (..),
    TurnResult (..),
    recoverTurn,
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
import FreeAgent.SeatState
  ( SeatState,
    acquireSeat,
    modifySeatState,
    readRefreshPolicy,
    releaseSeat,
    saveSeatState,
  )
import GHC.Generics (Generic)
import System.Directory (doesFileExist, makeAbsolute)
import System.Environment (setEnv)
import System.FilePath ((</>))
import System.Posix.Process (getProcessID)
import System.Posix.Types (CPid)

type SeatAgent = Channel (,) (,) () Text () AfterTurn (K IO) [BusPost] [OBusPost]

data Seat = Seat
  { seatName :: Text,
    seatNames :: [Text],
    seatRoot :: FilePath,
    seatAgentRoot :: FilePath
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

-- | Visible seat/refresh resource handle lifecycle. The opened backend/session
-- handle moves @Nothing -> Just handle -> Nothing@ through
-- 'openSeatChannel'/'closeSeatChannel'; marker, pid, meter, archive, handoff
-- and checkpoint effects are named legs in 'RuntimeLegs'.
newtype SeatChannel h = SeatChannel
  { seatChannelHandle :: Maybe h
  }
  deriving (Eq, Show)

seatChannelClosed :: SeatChannel h
seatChannelClosed = SeatChannel Nothing

openSeatChannel :: h -> SeatChannel h -> SeatChannel h
openSeatChannel handle channel = channel {seatChannelHandle = Just handle}

closeSeatChannel :: SeatChannel h -> (Maybe h, SeatChannel h)
closeSeatChannel channel = (seatChannelHandle channel, channel {seatChannelHandle = Nothing})

-- | Named effect legs for seat and refresh resource lifecycle. Production
-- supplies 'ioRuntimeLegs'/'ioRuntimeLegsWithMeter'; scripted witnesses
-- substitute deterministic legs around the same pure transitions.
data RuntimeLegs m h = RuntimeLegs
  { runtimeLegMarker :: FilePath -> m Bool,
    runtimeLegPid :: m CPid,
    runtimeLegAcquireSeat :: FilePath -> SeatState -> Text -> CPid -> m (Either Text (Either CPid SeatState)),
    runtimeLegReleaseSeat :: FilePath -> Text -> CPid -> m (Either Text ()),
    runtimeLegSetBusRoot :: FilePath -> FilePath -> m (),
    runtimeLegOpenSession :: Backend -> m h,
    runtimeLegCloseSession :: h -> m (),
    runtimeLegLoadLog :: FilePath -> m (Stamper UTCTime),
    runtimeLegCheckpoint :: BoardState -> m (Either Text ()),
    runtimeLegSeatCheckpoint :: FilePath -> SeatState -> m (Either Text ()),
    runtimeLegMeter :: m (Either Text Int),
    runtimeLegArchive :: BoardState -> Text -> FilePath -> RefreshRequest -> m Text,
    runtimeLegHandoff :: FilePath -> Stamper UTCTime -> [OBusPost] -> m (Stamper UTCTime)
  }

data RuntimeAgents = RuntimeAgents
  { runtimeCheckpoint :: Step (,) (,) () () (K IO) BoardState (Either Text ()),
    runtimeReport :: Agent (K IO) () RuntimeEvent ()
  }
  deriving (Generic)

data RuntimeEvent = RuntimeInfo Text | RuntimeWarning Text
  deriving (Eq, Show, Generic)

data RuntimeError
  = RuntimeLoadError Text
  | RuntimeCheckpointError Text
  | RuntimeBackendStartup BackendOutcome
  | RuntimeStopped FilePath
  | RuntimeSeatLive Text CPid
  deriving (Eq, Show, Generic)

renderRuntimeError :: RuntimeError -> Text
renderRuntimeError = \case
  RuntimeLoadError why -> "bus state load failed: " <> why
  RuntimeCheckpointError why -> "bus state checkpoint failed: " <> why
  RuntimeBackendStartup outcome -> "backend startup failed: " <> T.pack (show outcome)
  RuntimeStopped marker -> "bus is stopped (" <> T.pack marker <> "); clear it with `free-agent stop --resume --root ...`"
  RuntimeSeatLive name pid -> "seat " <> name <> " is already live (pid " <> T.pack (show pid) <> "); refusing a second writer"

type RefreshMachine =
  ( Step (,) (,) RefreshState RefreshState (K IO) (UTCTime, Maybe RefreshPolicy, ()) (CompletedTurn, RefreshObservation),
    RefreshState
  )

data RuntimeState = RuntimeState
  { runtimePipeline :: Pipeline (Stamper UTCTime) Session,
    runtimeSeatState :: SeatState,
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
    startupTip :: Int,
    startupSession :: Session,
    startupSeatState :: SeatState,
    startupRefreshState :: Maybe RefreshState
  }
  deriving (Generic)

data SeatResult = SeatResult (Maybe RefreshRequest) (Maybe Text) BoardState SeatState (Maybe RefreshState)
  deriving (Generic)

data RuntimeContext = RuntimeContext
  { contextAgents :: RuntimeAgents,
    contextRoot :: FilePath,
    contextSeat :: Seat,
    contextSeatAgent :: SeatAgent,
    contextRefreshMachine :: Maybe RefreshMachine,
    contextLegs :: RuntimeLegs IO Session
  }
  deriving (Generic)

-- | Open the seat/refresh resource channel through the open-session leg.
acquireSeatResource :: (Monad m) => RuntimeLegs m h -> Backend -> m (SeatChannel h)
acquireSeatResource legs backend = do
  handle <- runtimeLegOpenSession legs backend
  pure (openSeatChannel handle seatChannelClosed)

-- | Release the visible seat/refresh handle and run the close leg. Releasing a
-- closed channel is a no-op.
releaseSeatResource :: (Monad m) => RuntimeLegs m h -> SeatChannel h -> m (SeatChannel h)
releaseSeatResource legs channel = case closeSeatChannel channel of
  (Nothing, closed) -> pure closed
  (Just handle, closed) -> runtimeLegCloseSession legs handle >> pure closed

-- | Pure accepted-refresh supervision result. Only an accepted request produces
-- a handoff plan; the next refresh state clears the accepted pending request.
data RefreshHandoffPlan = RefreshHandoffPlan
  { refreshHandoffRequest :: RefreshRequest,
    refreshHandoffNote :: Maybe Text,
    refreshHandoffBus :: BoardState,
    refreshHandoffState :: RefreshState
  }
  deriving (Eq, Show)

data RefreshDecision
  = RefreshComplete
  | RefreshHandoff RefreshHandoffPlan
  deriving (Eq, Show)

refreshDecision :: RefreshState -> Maybe RefreshRequest -> Maybe Text -> BoardState -> Maybe RefreshState -> RefreshDecision
refreshDecision _ Nothing _ _ _ = RefreshComplete
refreshDecision fallback (Just request) note nextBus nextState =
  RefreshHandoff
    RefreshHandoffPlan
      { refreshHandoffRequest = request,
        refreshHandoffNote = note,
        refreshHandoffBus = nextBus,
        refreshHandoffState = (fromMaybe fallback nextState) {refreshPending = Nothing}
      }

-- | Canonical accepted-refresh handoff transition: archive the accepted old
-- session, reload the committed log, and publish the addressed handoff post.
applyRefreshHandoff ::
  (Monad m) =>
  RuntimeLegs m h ->
  FilePath ->
  Text ->
  FilePath ->
  RefreshHandoffPlan ->
  m RefreshHandoffPlan
applyRefreshHandoff legs root seatName sessionFile plan = do
  archive <- runtimeLegArchive legs (refreshHandoffBus plan) seatName sessionFile (refreshHandoffRequest plan)
  committed <- runtimeLegLoadLog legs root
  _ <-
    runtimeLegHandoff legs root committed $
      rebootHandoff
        seatName
        (policyPostReboot (requestPolicy (refreshHandoffRequest plan)))
        (refreshHandoffNote plan)
        archive
  pure plan

-- | Production named effect legs. These supply only filesystem/process
-- primitives; marker/pid/open/close/checkpoint/meter/archive/handoff policy
-- remains in the pure transitions and runners.
ioRuntimeLegsWithMeter :: RuntimeAgents -> IO (Either Text Int) -> RuntimeLegs IO Session
ioRuntimeLegsWithMeter agents meter =
  RuntimeLegs
    { runtimeLegMarker = doesFileExist,
      runtimeLegPid = getProcessID,
      runtimeLegAcquireSeat = \root initial name self ->
        acquireSeat root initial name self (fmap (== Just True) . probePid),
      runtimeLegReleaseSeat = \root name self ->
        modifySeatState root (releaseSeat name self),
      runtimeLegSetBusRoot = \boardRoot agentRoot -> do
        setEnv "BUS_PATH" boardRoot
        setEnv "FREE_AGENT_PATH" agentRoot
        setEnv "FREE_AGENT_BUS_ROOT" boardRoot,
      runtimeLegOpenSession = openBackend,
      runtimeLegCloseSession = closeSession,
      runtimeLegLoadLog = loadLog,
      runtimeLegCheckpoint = \bus -> snd <$> runK (step (runtimeCheckpoint agents)) ((), bus),
      runtimeLegSeatCheckpoint = saveSeatState,
      runtimeLegMeter = meter,
      runtimeLegArchive = preserveForRefresh,
      runtimeLegHandoff = \root committed posts ->
        fst <$> runK (step (commitPosts root)) (committed, posts)
    }

ioRuntimeLegs :: RuntimeAgents -> RuntimeLegs IO Session
ioRuntimeLegs agents = ioRuntimeLegsWithMeter agents (pure (Left "refresh meter not configured"))

runSeat :: RuntimeAgents -> Either Text (BoardState, SeatState) -> Seat -> Backend -> SeatAgent -> IO (Either RuntimeError ())
runSeat agents loaded seat backend agent = do
  root <- makeAbsolute (seatRoot seat)
  case loaded of
    Left why -> pure (Left (RuntimeLoadError why))
    Right (initialBoard, initialSeat) -> void <$> runSeatResult agents root seat backend agent initialBoard initialSeat Nothing

runSeatResult :: RuntimeAgents -> FilePath -> Seat -> Backend -> SeatAgent -> BoardState -> SeatState -> Maybe RefreshMachine -> IO (Either RuntimeError SeatResult)
runSeatResult agents =
  runSeatResultWith (ioRuntimeLegs agents) agents

runSeatResultWith :: RuntimeLegs IO Session -> RuntimeAgents -> FilePath -> Seat -> Backend -> SeatAgent -> BoardState -> SeatState -> Maybe RefreshMachine -> IO (Either RuntimeError SeatResult)
runSeatResultWith legs agents root seat backend agent initialBus initialSeat refreshMachine = do
  let marker = root </> "stopped"
      agentRoot = seatAgentRoot seat
  stopped <- runtimeLegMarker legs marker
  if stopped
    then pure (Left (RuntimeStopped marker))
    else do
      self <- runtimeLegPid legs
      acquired <- runtimeLegAcquireSeat legs agentRoot initialSeat (seatName seat) self
      case acquired of
        Left why -> pure (Left (RuntimeCheckpointError why))
        Right (Left pid) -> pure (Left (RuntimeSeatLive (seatName seat) pid))
        Right (Right currentSeat) -> do
          stoppedAfterAcquire <- runtimeLegMarker legs marker
          if stoppedAfterAcquire
            then do
              -- A stop that landed after acquireSeat wrote our PID must not
              -- leave that stale PID behind; release only our own entry.
              _ <- runtimeLegReleaseSeat legs agentRoot (seatName seat) self
              pure (Left (RuntimeStopped marker))
            else do
              runtimeLegSetBusRoot legs root agentRoot
              bracket
                (acquireSeatResource legs backend)
                (releaseSeatResource legs)
                $ \channel -> case seatChannelHandle channel of
                  Nothing -> pure (Left (RuntimeLoadError "seat resource unavailable"))
                  Just session -> case sessionStartupFailure session of
                    Just outcome -> pure (Left (RuntimeBackendStartup outcome))
                    Nothing ->
                      runSession (RuntimeContext agents root seat agent refreshMachine legs) session initialBus currentSeat

runSession :: RuntimeContext -> Session -> BoardState -> SeatState -> IO (Either RuntimeError SeatResult)
runSession context session initialBus initialSeat = do
  (cursor, initial) <- initialiseRuntime context session initialBus initialSeat
  (checked, ()) <- runK (step (checkpoint (contextLegs context))) (initial, ())
  (seatChecked, ()) <- runK (step (checkpointSeats context)) (checked, ())
  case runtimeError seatChecked of
    Just err -> pure (Left err)
    Nothing -> do
      (final, _) <- tailLog (contextRoot context) (seatNames (contextSeat context)) cursor (batchAgent context) (seatChecked, runtimeLog seatChecked)
      (retired, ()) <- runK (step (checkpoint (contextLegs context))) (retireRuntime (contextSeat context) final, ())
      (seatRetired, ()) <- runK (step (checkpointSeats context)) (retired, ())
      pure (seatResult seatRetired)

initialiseRuntime :: RuntimeContext -> Session -> BoardState -> SeatState -> IO (Int, RuntimeState)
initialiseRuntime context session initialBus initialSeat = do
  let legs = contextLegs context
  pid <- runtimeLegPid legs
  committed <- runtimeLegLoadLog legs (contextRoot context)
  let tip = nextStamp (stamperGraph committed)
      input =
        StartupInput
          { startupSeat = contextSeat context,
            startupRoot = contextRoot context,
            startupPid = pid,
            startupLog = committed,
            startupTip = tip,
            startupSession = session,
            startupSeatState = initialSeat,
            startupRefreshState = fmap snd (contextRefreshMachine context)
          }
      (initial, (cursor, events)) = step startup (initialBus, input)
  traverse_ (report context) events
  pure (cursor, initial)

startup :: Step (,) (,) BoardState RuntimeState (->) StartupInput (Int, [RuntimeEvent])
startup = Step $ \(initialBus, input) ->
  let seat = startupSeat input
      agentName = seatName seat
      recovered = recoverBus agentName initialBus
      cursor = readCursor (startupTip input) recovered agentName
      bus = startupBoard agentName (seatNames seat) cursor recovered
      seats = clearRetirement agentName (startupSeatState input)
      state = initialRuntimeState (startupRefreshState input) bus seats (startupLog input) (startupSession input)
   in (state, (cursor, startupEvents (startupRoot input) (seatNames seat) (startupPid input) cursor))

recoverBus :: Text -> BoardState -> BoardState
recoverBus agentName initialBus =
  maybe initialBus (\recoveredCursor -> writeCursor agentName recoveredCursor initialBus) $
    recoverTransaction (readTransaction initialBus agentName) (readCursorMaybe initialBus agentName)

startupBoard :: Text -> [Text] -> Int -> BoardState -> BoardState
startupBoard agentName names cursor =
  writeCursor agentName cursor
    . registerAgent agentName (Set.fromList names)

initialRuntimeState :: Maybe RefreshState -> BoardState -> SeatState -> Stamper UTCTime -> Session -> RuntimeState
initialRuntimeState refreshState bus seats shared session =
  RuntimeState
    { runtimePipeline = Pipeline shared bus session,
      runtimeSeatState = seats,
      runtimeRequested = Nothing,
      runtimeNote = Nothing,
      runtimeFlow = Continue,
      runtimeError = Nothing,
      runtimeRefresh = refreshState
    }

runtimeBus :: RuntimeState -> BoardState
runtimeBus = pipelineBus . runtimePipeline

runtimeLog :: RuntimeState -> Stamper UTCTime
runtimeLog = pipelineLog . runtimePipeline

setRuntimeLog :: Stamper UTCTime -> RuntimeState -> RuntimeState
setRuntimeLog committed state =
  state {runtimePipeline = (runtimePipeline state) {pipelineLog = committed}}

runtimeSession :: RuntimeState -> Session
runtimeSession = pipelineSession . runtimePipeline

overRuntimeBus :: (BoardState -> BoardState) -> RuntimeState -> RuntimeState
overRuntimeBus f current =
  current {runtimePipeline = (runtimePipeline current) {pipelineBus = f (runtimeBus current)}}

setRuntimeSession :: Session -> RuntimeState -> RuntimeState
setRuntimeSession session current =
  current {runtimePipeline = (runtimePipeline current) {pipelineSession = session}}

startupEvents :: FilePath -> [Text] -> CPid -> Int -> [RuntimeEvent]
startupEvents root names pid cursor =
  [ RuntimeInfo $ "🟢 free-agent seat starting: " <> T.intercalate "," names <> " (pid=" <> T.pack (show pid) <> ")",
    RuntimeInfo ("   root: " <> T.pack root),
    RuntimeInfo ("   cursor: " <> T.pack (show cursor))
  ]

retireRuntime :: Seat -> RuntimeState -> RuntimeState
retireRuntime seat final =
  final {runtimeSeatState = writeRetirement (seatName seat) (runtimeSeatState final)}

seatResult :: RuntimeState -> Either RuntimeError SeatResult
seatResult retired = case runtimeError retired of
  Just err -> Left err
  Nothing -> Right (SeatResult (runtimeRequested retired) (runtimeNote retired) (runtimeBus retired) (runtimeSeatState retired) (runtimeRefresh retired))

checkpoint :: RuntimeLegs IO Session -> Step (,) (,) RuntimeState RuntimeState (K IO) () ()
checkpoint legs = Step $ K $ \(state, ()) -> do
  saved <- runtimeLegCheckpoint legs (runtimeBus state)
  pure (checkpointResult state saved, ())

checkpointSeats :: RuntimeContext -> Step (,) (,) RuntimeState RuntimeState (K IO) () ()
checkpointSeats context = Step $ K $ \(state, ()) -> do
  saved <- runtimeLegSeatCheckpoint (contextLegs context) (seatAgentRoot (contextSeat context)) (runtimeSeatState state)
  pure (checkpointResult state saved, ())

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
    ( K $ \(state, posts) -> do
        (next, ()) <- runK (step (runBatch context)) (state, posts)
        (checked, ()) <- runK (step (checkpoint (contextLegs context))) (next, ())
        pure checked
    )
    (K (\state -> pure (state, runtimeFlow state)))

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
deliverBatch context = Step $ K $ \(state, batch) ->
  runK (step (attemptDelivery context)) (state, (batch, AutomaticSession, True))

batchIds :: Batch meta -> [Int]
batchIds = mapMaybe (node . snd) . batchPosts

batchIdText :: Batch meta -> Text
batchIdText = T.intercalate "," . map (T.pack . show) . batchIds

completedAfter :: RuntimeContext -> Step (,) (,) RuntimeState RuntimeState (K IO) UTCTime CompletedTurn
completedAfter context = Step $ K $ \(current, ended) -> case (contextRefreshMachine context, runtimeRefresh current) of
  (Just (machine, _), Just machineState) -> do
    (next, (completed, observation)) <- runK (step machine) (machineState, (ended, readRefreshPolicy (seatName (contextSeat context)) (runtimeSeatState current), ()))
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
        unStamped [agentName] [] [] $
          "🔵 automatic refresh at " <> T.pack (show (requestTokens request)) <> " prompt tokens"

data RuntimeCompletion = RuntimeCompletion AfterTurn (Maybe RefreshState)

recoveryNote :: Text
recoveryNote =
  "(Recovery round: a previous round for these posts may have completed. "
    <> "Check what already exists; finish or report; do not redo completed work.)\n\n"

attemptDelivery :: RuntimeContext -> Step (,) (,) RuntimeState RuntimeState (K IO) (Batch meta, BackendSession, Bool) ()
attemptDelivery context = Step $ K $ \(current, (batch, sessionChoice, allowContinuation)) -> do
  rendered <-
    runK
      (commit (contextSeatAgent context))
      ((), entryPosts (batchPosts batch))
  let agentName = seatName (contextSeat context)
      prior = readBatchFootprint (runtimeLog current) agentName (batchIds batch)
      prompt =
        if sessionChoice == AutomaticSession && not (null prior)
          then recoveryNote <> rendered
          else rendered
      input = TurnInput agentName (batchIds batch) (batchCursor batch) prompt sessionChoice
      turnAgents = deliveryAgents context batch current sessionChoice
  (pipeline, result) <- runTurn input turnAgents (runtimePipeline current)
  let next = current {runtimePipeline = pipeline}
  final <- case result of
    Left (TurnRefused err) -> do
      report context . RuntimeWarning $
        "🟡 " <> agentName <> " send refused on posts " <> batchIdText batch <> ": " <> T.pack (show err) <> "; batch settled"
      pure (settleRuntimeBatch agentName (batchCursor batch) next)
    Right (TurnResult _ settlement completed) -> case settlement of
      SettlementCompleted -> case completed of
        Just completion -> fst <$> runK (step (completeDelivery context)) (next, (batch, completion))
        Nothing -> pure next {runtimeFlow = Continue}
      SettlementDetached _why -> do
        (recovered, needsContinuation) <- runK (step (recoverDelivery context batch)) (next, ())
        if needsContinuation && allowContinuation
          then
            fst
              <$> runK
                (step (attemptDelivery context))
                (recovered, (batch, AutomaticSession, False))
          else
            if needsContinuation
              then pure recovered {runtimeFlow = Continue}
              else pure recovered
      SettlementRetry why -> do
        report context . RuntimeWarning $
          "🟡 " <> agentName <> " stale session on posts " <> batchIdText batch <> "; one fresh attempt: " <> T.take 200 why
        fst <$> runK (step (attemptDelivery context)) (next, (batch, FreshSession, allowContinuation))
      SettlementCancelled -> pure next {runtimeFlow = Continue}
      SettlementFailed _ -> pure next {runtimeFlow = Continue}
      SettlementTerminal {} -> pure next {runtimeFlow = Continue}
      SettlementInterrupted _ -> pure next {runtimeFlow = Continue}
      SettlementUnavailable _ -> pure next {runtimeFlow = Continue}
  pure (final, ())

settleRuntimeBatch :: Text -> Int -> RuntimeState -> RuntimeState
settleRuntimeBatch agentName cursor =
  overRuntimeBus (writeTransaction agentName cursor . writeCursor agentName cursor)

-- | Reattach through the backend no-prompt recovery leg. Returns whether a
-- continuation round is needed because the backend exposes no recovery recipe.
recoverDelivery :: RuntimeContext -> Batch meta -> Step (,) (,) RuntimeState RuntimeState (K IO) () Bool
recoverDelivery context batch = Step $ K $ \(current, ()) -> do
  let agentName = seatName (contextSeat context)
      input = TurnInput agentName (batchIds batch) (batchCursor batch) "" AutomaticSession
      turnAgents = (deliveryAgents context batch current AutomaticSession) {turnBackend = recoveryAgent}
  (pipeline, result) <- recoverTurn input turnAgents (runtimePipeline current)
  let next = current {runtimePipeline = pipeline}
  case result of
    Left (TurnRefused err) -> do
      report context . RuntimeWarning $
        "🟡 " <> agentName <> " reattach unavailable on posts " <> batchIdText batch <> " (" <> T.pack (show err) <> "); continuing in a new round"
      pure (next, True)
    Right (TurnResult _ settlement completed) -> case settlement of
      SettlementCompleted -> case completed of
        Just completion -> do
          final <- fst <$> runK (step (completeDelivery context)) (next, (batch, completion))
          pure (final, False)
        Nothing -> pure (continue next, False)
      SettlementDetached why -> do
        report context . RuntimeWarning $
          "🟡 " <> agentName <> " still detached on posts " <> batchIdText batch <> ": " <> T.take 200 why
        pure (continue next, False)
      SettlementRetry _ -> pure (continue next, False)
      SettlementFailed _ -> pure (continue next, False)
      SettlementTerminal {} -> pure (continue next, False)
      SettlementCancelled -> pure (continue next, False)
      SettlementInterrupted _ -> pure (continue next, False)
      SettlementUnavailable _ -> pure (continue next, False)
  where
    continue state = state {runtimeFlow = Continue}

recoveryAgent :: BackendAgent (K IO) Session
recoveryAgent =
  Channel
    (K (\(session, _) -> fmap (session <$) (recoverSession session)))
    (K (\session -> (session,) <$> nextEvent session))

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
finishDelivery context _batch current = Step $ K $ \(pipeline, (_, settlement)) ->
  let next = current {runtimePipeline = pipeline}
   in case settlement of
        SettlementCompleted -> do
          ended <- getCurrentTime
          (completedState, (after, extra)) <- runK (step (completedAfter context)) (next, ended)
          pure (runtimePipeline completedState, (Just (RuntimeCompletion after (runtimeRefresh completedState)), extra))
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

runRefreshedSeat :: RuntimeAgents -> Either Text (BoardState, SeatState) -> RebootConfig -> Seat -> Backend -> SeatAgent -> IO (Either RuntimeError ())
runRefreshedSeat agents loaded rebootConfig seat backend agent =
  runRefreshedSeatWithMeter
    (fmap snd <$> readHermesUsage (rebootSessionFile rebootConfig))
    agents
    loaded
    rebootConfig
    seat
    backend
    agent

-- | Refreshed seat with an explicit exact-token meter. The meter is the
-- refresh token source; backend occupancy evidence is never substituted.
runRefreshedSeatWithMeter :: IO (Either Text Int) -> RuntimeAgents -> Either Text (BoardState, SeatState) -> RebootConfig -> Seat -> Backend -> SeatAgent -> IO (Either RuntimeError ())
runRefreshedSeatWithMeter meter agents loaded rebootConfig seat backend agent = do
  root <- makeAbsolute (seatRoot seat)
  case loaded of
    Left why -> pure (Left (RuntimeLoadError why))
    Right (initialBoard, initialSeat) -> supervise root initialBoard initialSeat initialRefreshState
  where
    legs = ioRuntimeLegsWithMeter agents meter
    measure = actionAgent (const (runtimeLegMeter legs))
    mainAgent :: Agent (K IO) () () CompletedTurn
    mainAgent = actionAgent (const (runK (emit agent) ()))
    refreshAgent = refresh measure mainAgent

    supervise root bus seats initial = do
      result <- runSeatResultWith legs agents root seat backend agent bus seats (Just (refreshAgent, initial))
      case result of
        Left err -> pure (Left err)
        Right (SeatResult request note nextBus nextSeats nextState) ->
          case refreshDecision initial request note nextBus nextState of
            RefreshComplete -> pure (Right ())
            RefreshHandoff plan -> do
              _ <- applyRefreshHandoff legs root (seatName seat) (rebootSessionFile rebootConfig) plan
              supervise root (refreshHandoffBus plan) nextSeats (refreshHandoffState plan)

readBatchFootprint :: Stamper UTCTime -> Text -> [Int] -> [Int]
readBatchFootprint committed agentName ids =
  [ identity
  | stored <- stamperPosts committed,
    let post = snd stored,
    agentName `elem` from post,
    any (`elem` ids) (edge post),
    Just identity <- [node (snd stored)]
  ]
