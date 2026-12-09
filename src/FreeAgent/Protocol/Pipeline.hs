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
    TurnAdapter (..),
    turnChannel,
    runTurn,
    runPureTurn,
    pureAdapter,
    selectBatch,
  )
where

import Circuit.Category (K (..))
import Circuit.Channel (Channel (..), Step (..), bodyAsStep, emit)
import Circuit.Post (Post (..))
import Circuit.Post.Bus (BPost, OBusPost)
import Control.Monad (foldM)
import Data.Text (Text)
import Data.Text qualified as T
import FreeAgent.Backend (BackendAgent, BackendOutcome (..), BackendSession (..), FailureKind, SendError)
import FreeAgent.Protocol.Bus (Stamper, StamperError, commitStamper)
import FreeAgent.Protocol.BusState (BusState, claimActiveBatch, clearActiveBatch, readCursorAll, writeCursor, writeTransaction)
import FreeAgent.Protocol.Conversion (busConversion)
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
    inputCursor :: Natural,
    inputPrompt :: Text,
    inputSession :: BackendSession
  }
  deriving (Eq, Show)

data Settlement
  = SettlementCompleted
  | SettlementCancelled
  | SettlementRetry Text
  | SettlementFailed Text
  | SettlementTerminal Text Text
  | SettlementInterrupted Text
  | SettlementUnavailable Text
  deriving (Eq, Show)

data TurnError = TurnRefused SendError | TurnAmbiguous
  deriving (Eq, Show)

data TurnResult completed = TurnResult
  { turnOutcome :: BackendOutcome,
    turnSettlement :: Settlement,
    turnCompleted :: Maybe completed
  }
  deriving (Eq, Show)

-- | Effectful edges around the canonical turn. Publication is ordered and
-- immediate; outcome observation precedes completion; finishing runs before
-- completed or terminal settlement and can supply posts to publish afterwards.
data TurnAdapter m log session completed = TurnAdapter
  { turnBackend :: BackendAgent (K m) session,
    turnPublish :: Step (,) (,) log log (K m) [OBusPost] (),
    turnObserve :: BackendOutcome -> m (),
    turnFinish :: BackendOutcome -> Settlement -> Pipeline log session -> m (Pipeline log session, Maybe completed, [OBusPost])
  }

-- | Run one turn through its diagonal commit/emit body.
runTurn ::
  (Monad m) =>
  TurnInput ->
  TurnAdapter m log session completed ->
  Pipeline log session ->
  m (Pipeline log session, Either TurnError (TurnResult completed))
runTurn input adapter initial = do
  ((final, _), result) <- runK (step (bodyAsStep (turnChannel adapter))) (initial, input)
  pure (final, result)

turnChannel ::
  (Monad m) =>
  TurnAdapter m log session completed ->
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
turnChannel adapter = Channel (K start) (K emitTurn)
  where
    start (initial, input) =
      let agentName = inputName input
          (claimed, bus) = claimActiveBatch agentName (inputClaim input) (pipelineBus initial)
          claimedState = initial {pipelineBus = bus}
       in if not claimed
            then pure (initial, Left TurnAmbiguous)
            else do
              accepted <- runK (commit (turnBackend adapter)) (pipelineSession claimedState, inputPrompt input)
              case accepted of
                Left err ->
                  pure
                    ( claimedState {pipelineBus = clearActiveBatch agentName bus},
                      Left (TurnRefused err)
                    )
                Right session -> pure (claimedState {pipelineSession = session}, Right input)

    emitTurn (state, Left err) = pure ((state, Left err), Left err)
    emitTurn (state, Right input) = do
      (final, result) <- drain state input
      pure ((final, Right input), Right result)

    drain state input = do
      (session, event) <- runK (emit (turnBackend adapter)) (pipelineSession state)
      let (outcome, open) = emit (busConversion (inputName input)) event
      (stored, ()) <- runK (step (turnPublish adapter)) (pipelineLog state, open)
      let next = state {pipelineLog = stored, pipelineSession = session}
      case outcome of
        Nothing -> drain next input
        Just result -> settle next input result

    settle state input outcome = do
      turnObserve adapter outcome
      let agentName = inputName input
          settlement = classifySettlement (inputSession input) outcome
          cleared = state {pipelineBus = clearAfterOutcome agentName outcome (pipelineBus state)}
      case settlement of
        SettlementCompleted -> finish cleared input settlement outcome
        SettlementTerminal {} -> finish cleared input settlement outcome
        _ -> pure (cleared, TurnResult outcome settlement Nothing)

    finish state input settlement outcome = do
      (finished, completed, extra) <- turnFinish adapter outcome settlement state
      let settled = finished {pipelineBus = settleBatch (inputName input) (inputCursor input) (pipelineBus finished)}
      (stored, ()) <- runK (step (turnPublish adapter)) (pipelineLog settled, extra)
      pure (settled {pipelineLog = stored}, TurnResult outcome settlement completed)

settleBatch :: Text -> Natural -> BusState -> BusState
settleBatch agentName cursor =
  clearActiveBatch agentName
    . writeCursor agentName cursor
    . writeTransaction agentName cursor

clearAfterOutcome :: Text -> BackendOutcome -> BusState -> BusState
clearAfterOutcome agentName outcome bus = case outcome of
  Ceiling {} -> bus
  Exhausted {} -> bus
  _ -> clearActiveBatch agentName bus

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

outcomeDetail :: FailureKind -> Text -> Text
outcomeDetail kind why = T.pack (show kind) <> ": " <> why

-- | Specialise the canonical turn to pure stamping.
runPureTurn ::
  TurnInput ->
  TurnAdapter (Either StamperError) (Stamper meta) session completed ->
  PurePipeline meta session ->
  Either StamperError (PurePipeline meta session, Either TurnError (TurnResult completed))
runPureTurn = runTurn

pureAdapter ::
  meta ->
  BackendAgent (->) session ->
  TurnAdapter (Either StamperError) (Stamper meta) session ()
pureAdapter metadata backend =
  TurnAdapter
    { turnBackend = liftBackend backend,
      turnPublish = publishPure metadata,
      turnObserve = const (pure ()),
      turnFinish = \_ settlement state ->
        pure (state, if settlement == SettlementCompleted then Just () else Nothing, [])
    }

liftBackend :: (Monad m) => BackendAgent (->) session -> BackendAgent (K m) session
liftBackend (Channel commitBackend emitBackend) =
  Channel
    (K (pure . commitBackend))
    (K (pure . emitBackend))

publishPure :: meta -> Step (,) (,) (Stamper meta) (Stamper meta) (K (Either StamperError)) [OBusPost] ()
publishPure metadata = Step $ K $ \(state, open) ->
  (,()) <$> foldM (\current post -> fst <$> commitStamper metadata (current, post)) state open
