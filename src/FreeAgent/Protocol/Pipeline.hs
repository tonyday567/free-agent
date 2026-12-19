{-# LANGUAGE OverloadedStrings #-}

-- | Canonical postal/backend turns over explicit log, bus, and session state.
module FreeAgent.Protocol.Pipeline
  ( Pipeline (..),
    PurePipeline,
    Batch (..),
    BatchSelection (..),
    Settlement (..),
    TurnError (..),
    TurnInput (..),
    TurnResult (..),
    TurnAgents (..),
    turnChannel,
    runTurn,
    recoverTurn,
    runPureTurn,
    pureAgents,
    selectBatch,
  )
where

import Circuit.Category (K (..))
import Circuit.Channel (Channel (..), Step (..), bodyAsStep, emit)
import Circuit.Post (Post (..))
import Control.Monad (foldM)
import Data.Text (Text)
import Data.Text qualified as T
import FreeAgent.Backend (BackendAgent, BackendOutcome (..), BackendSession (..), FailureKind, SendError)
import FreeAgent.Bus (BPost, OBusPost, Stamper, StamperError, commitStamper)
import FreeAgent.Bus.State (BusState, readCursorAll, writeCursor, writeTransaction)
import FreeAgent.Protocol.Conversion (attemptStarted, busConversion, derivedReplies)
import Numeric.Natural (Natural)

-- | Storage, durable bus state, and the backend session used to interpret them.
data Pipeline log session = Pipeline
  { pipelineLog :: log,
    pipelineBus :: BusState,
    pipelineSession :: session
  }
  deriving (Eq, Show)

type PurePipeline meta session = Pipeline (Stamper meta) session

data Batch meta = Batch
  { batchPosts :: [BPost meta],
    batchCursor :: Natural
  }
  deriving (Eq, Show)

data BatchSelection meta = SkipBatch Natural | DeliverBatch (Batch meta)
  deriving (Eq, Show)

selectBatch :: Text -> Step (,) (,) BusState BusState (->) [BPost meta] (BatchSelection meta)
selectBatch agentName = Step $ \(bus, ordinary) ->
  let deliverable = filter (notElem agentName . from . snd) ordinary
      cursor = max (readCursorAll bus agentName) (node (snd (last ordinary)) + 1)
      selection = if null deliverable then SkipBatch cursor else DeliverBatch (Batch deliverable cursor)
   in (bus, selection)

data TurnInput = TurnInput
  { inputName :: Text,
    inputClaim :: [Natural],
    inputAudience :: [Text],
    inputCursor :: Natural,
    inputPrompt :: Text,
    inputSession :: BackendSession
  }
  deriving (Eq, Show)

data Settlement
  = SettlementCompleted
  | SettlementDetached Text
  | SettlementCancelled
  | SettlementRetry Text
  | SettlementFailed Text
  | SettlementTerminal Text Text
  | SettlementInterrupted Text
  | SettlementUnavailable Text
  deriving (Eq, Show)

newtype TurnError = TurnRefused SendError
  deriving (Eq, Show)

data TurnResult completed = TurnResult
  { turnOutcome :: BackendOutcome,
    turnSettlement :: Settlement,
    turnCompleted :: Maybe completed
  }
  deriving (Eq, Show)

-- | Agent edges around the canonical turn. Attempt-start and native event
-- publication is ordered and immediate; derived replies follow terminal events;
-- outcome observation precedes completion; finishing and settlement happen for
-- every observed outcome.
data TurnAgents m log session completed = TurnAgents
  { turnBackend :: BackendAgent (K m) session,
    turnPublish :: Step (,) (,) log log (K m) [OBusPost] (),
    turnObserve :: Step (,) (,) () () (K m) BackendOutcome (),
    turnFinish :: Step (,) (,) (Pipeline log session) (Pipeline log session) (K m) (BackendOutcome, Settlement) (Maybe completed, [OBusPost])
  }

-- | Run one turn through its diagonal commit/emit body.
runTurn ::
  (Monad m) =>
  TurnInput ->
  TurnAgents m log session completed ->
  Pipeline log session ->
  m (Pipeline log session, Either TurnError (TurnResult completed))
runTurn input agents initial = do
  ((final, _), result) <- runK (step (bodyAsStep (turnChannel agents))) (initial, input)
  pure (final, result)

-- | Drain an existing detached attempt through a no-prompt recovery commit.
-- This path neither publishes attempt-start evidence nor claims the batch.
recoverTurn ::
  (Monad m) =>
  TurnInput ->
  TurnAgents m log session completed ->
  Pipeline log session ->
  m (Pipeline log session, Either TurnError (TurnResult completed))
recoverTurn input agents initial = do
  ((final, _), result) <- runK (step (bodyAsStep (turnChannelFor RecoverAttempt agents))) (initial, input)
  pure (final, result)

data AttemptMode = NewAttempt | RecoverAttempt

turnChannel ::
  (Monad m) =>
  TurnAgents m log session completed ->
  Channel
    (,)
    (,)
    (Pipeline log session)
    (Pipeline log session, Either TurnError TurnInput)
    (Pipeline log session, Either TurnError TurnInput)
    (Pipeline log session, Either TurnError TurnInput)
    (K m)
    TurnInput
    (Either TurnError (TurnResult completed))
turnChannel = turnChannelFor NewAttempt

turnChannelFor ::
  (Monad m) =>
  AttemptMode ->
  TurnAgents m log session completed ->
  Channel
    (,)
    (,)
    (Pipeline log session)
    (Pipeline log session, Either TurnError TurnInput)
    (Pipeline log session, Either TurnError TurnInput)
    (Pipeline log session, Either TurnError TurnInput)
    (K m)
    TurnInput
    (Either TurnError (TurnResult completed))
turnChannelFor mode agents = Channel (K start) (K emitTurn)
  where
    start (initial, input) = case mode of
      NewAttempt -> do
        accepted <- runK (commit (turnBackend agents)) (pipelineSession initial, inputPrompt input)
        case accepted of
          Left err -> pure (initial, Left (TurnRefused err))
          Right session -> do
            (stored, ()) <-
              runK
                (step (turnPublish agents))
                (pipelineLog initial, [attemptStarted (inputName input) (inputClaim input)])
            pure (initial {pipelineLog = stored, pipelineSession = session}, Right input)
      RecoverAttempt -> do
        accepted <- runK (commit (turnBackend agents)) (pipelineSession initial, inputPrompt input)
        case accepted of
          Left err -> pure (initial, Left (TurnRefused err))
          Right session -> pure (initial {pipelineSession = session}, Right input)

    emitTurn (state, Left err) = pure ((state, Left err), Left err)
    emitTurn (state, Right input) = do
      (final, result) <- drain state input []
      pure ((final, Right input), Right result)

    drain state input native = do
      (session, event) <- runK (emit (turnBackend agents)) (pipelineSession state)
      let (outcome, open) = emit (busConversion (inputName input) (inputClaim input)) event
      (stored, ()) <- runK (step (turnPublish agents)) (pipelineLog state, open)
      let next = state {pipelineLog = stored, pipelineSession = session}
          events = native <> open
      case outcome of
        Nothing -> drain next input events
        Just result -> do
          (projected, ()) <- runK (step (turnPublish agents)) (pipelineLog next, derivedReplies (inputAudience input) events)
          settle next {pipelineLog = projected} input result

    settle state input outcome = do
      _ <- runK (step (turnObserve agents)) ((), outcome)
      let settlement = classifySettlement (inputSession input) outcome
      (finished, (completed, extra)) <- runK (step (turnFinish agents)) (state, (outcome, settlement))
      let settled = finished {pipelineBus = settleBatch (inputName input) (inputCursor input) (pipelineBus finished)}
      (stored, ()) <- runK (step (turnPublish agents)) (pipelineLog settled, extra)
      pure (settled {pipelineLog = stored}, TurnResult outcome settlement completed)

-- | Every observed outcome settles the batch's cursor and transaction. There
-- is no retained claim or manual reconciliation state.
settleBatch :: Text -> Natural -> BusState -> BusState
settleBatch agentName cursor =
  writeTransaction agentName cursor
    . writeCursor agentName cursor

classifySettlement :: BackendSession -> BackendOutcome -> Settlement
classifySettlement sessionChoice = \case
  Completed _ -> SettlementCompleted
  Detached why _ -> SettlementDetached why
  Cancelled _ -> SettlementCancelled
  Stale why _
    | sessionChoice == AutomaticSession -> SettlementRetry why
    | otherwise -> SettlementFailed ("stale fresh session: " <> why)
  Failed kind why _ -> SettlementFailed (outcomeDetail kind why)
  Ceiling why _ -> SettlementTerminal "tool-iteration ceiling" why
  Exhausted why _ -> SettlementTerminal "context exhaustion" why
  Interrupted why _ -> SettlementInterrupted why
  Unavailable why -> SettlementUnavailable why

outcomeDetail :: FailureKind -> Text -> Text
outcomeDetail kind why = T.pack (show kind) <> ": " <> why

-- | Specialise the canonical turn to pure stamping.
runPureTurn ::
  TurnInput ->
  TurnAgents (Either StamperError) (Stamper meta) session completed ->
  PurePipeline meta session ->
  Either StamperError (PurePipeline meta session, Either TurnError (TurnResult completed))
runPureTurn = runTurn

pureAgents ::
  meta ->
  BackendAgent (->) session ->
  TurnAgents (Either StamperError) (Stamper meta) session ()
pureAgents metadata backend =
  TurnAgents
    { turnBackend = liftBackend backend,
      turnPublish = publishPure metadata,
      turnObserve = Step $ K $ \((), _) -> pure ((), ()),
      turnFinish = Step $ K $ \(state, (_, settlement)) ->
        pure (state, (if settlement == SettlementCompleted then Just () else Nothing, []))
    }

liftBackend :: (Monad m) => BackendAgent (->) session -> BackendAgent (K m) session
liftBackend (Channel commitBackend emitBackend) =
  Channel
    (K (pure . commitBackend))
    (K (pure . emitBackend))

publishPure :: meta -> Step (,) (,) (Stamper meta) (Stamper meta) (K (Either StamperError)) [OBusPost] ()
publishPure metadata = Step $ K $ \(state, open) ->
  (,()) <$> foldM (\current post -> fst <$> commitStamper metadata (current, post)) state open
