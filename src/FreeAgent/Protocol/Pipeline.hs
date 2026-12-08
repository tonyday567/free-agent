{-# LANGUAGE OverloadedStrings #-}

-- | Canonical postal/backend turns over explicit log, bus, and session state.
module FreeAgent.Protocol.Pipeline
  ( Pipeline (..),
    PurePipeline,
    Batch (..),
    Settlement (..),
    TurnError (..),
    TurnResult (..),
    TurnAdapter (..),
    runTurn,
    runPureTurn,
  )
where

import Circuit.Category (K (..))
import Circuit.Channel (Channel (..), emit)
import Circuit.Post (closePost, node)
import Circuit.Post.Bus (BPost, OBusPost)
import Data.Functor.Identity (Identity, runIdentity)
import Data.Text (Text)
import Data.Text qualified as T
import FreeAgent.Backend (BackendAgent, BackendOutcome (..), BackendSession (..), FailureKind, SendError)
import FreeAgent.Protocol.BusState (BusState, claimActiveBatch, clearActiveBatch, readCursorAll, writeCursor, writeTransaction)
import FreeAgent.Protocol.Conversion (busConversion, entryPosts)
import Numeric.Natural (Natural)

-- | Storage, durable bus state, and the backend session used to interpret them.
data Pipeline log session = Pipeline
  { pipelineLog :: log,
    pipelineBus :: BusState,
    pipelineSession :: session
  }
  deriving (Eq, Show)

type PurePipeline meta session = Pipeline [BPost meta] session

data Batch meta = Batch
  { batchPosts :: [BPost meta],
    batchCursor :: Natural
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
    turnPublish :: (log, [OBusPost]) -> m log,
    turnObserve :: BackendOutcome -> m (),
    turnFinish :: BackendOutcome -> Settlement -> Pipeline log session -> m (Pipeline log session, Maybe completed, [OBusPost])
  }

-- | Claim and run one batch. Both storage backends and both session morphisms
-- consume this same conversion, event routing, and settlement implementation.
runTurn ::
  (Monad m) =>
  Text ->
  BackendSession ->
  Batch meta ->
  Text ->
  TurnAdapter m log session completed ->
  Pipeline log session ->
  m (Pipeline log session, Either TurnError (TurnResult completed))
runTurn agentName sessionChoice batch prompt adapter initial =
  let (claimed, bus) = claimActiveBatch agentName (map (node . snd) (batchPosts batch)) (pipelineBus initial)
      claimedState = initial {pipelineBus = bus}
   in if not claimed
        then pure (initial, Left TurnAmbiguous)
        else do
          accepted <- runK (commit (turnBackend adapter)) (pipelineSession claimedState, prompt)
          case accepted of
            Left err ->
              pure
                ( claimedState {pipelineBus = clearActiveBatch agentName bus},
                  Left (TurnRefused err)
                )
            Right session -> drain claimedState {pipelineSession = session}
  where
    conversion = busConversion agentName

    drain state = do
      (session, event) <- runK (emit (turnBackend adapter)) (pipelineSession state)
      let (outcome, open) = emit conversion event
      stored <- turnPublish adapter (pipelineLog state, open)
      let next = state {pipelineLog = stored, pipelineSession = session}
      case outcome of
        Nothing -> drain next
        Just result -> settle next result

    settle state outcome = do
      turnObserve adapter outcome
      let settlement = classifySettlement sessionChoice outcome
          cleared = state {pipelineBus = clearAfterOutcome agentName outcome (pipelineBus state)}
      case settlement of
        SettlementCompleted -> finish cleared settlement outcome
        SettlementTerminal {} -> finish cleared settlement outcome
        _ -> pure (cleared, Right (TurnResult outcome settlement Nothing))

    finish state settlement outcome = do
      (finished, completed, extra) <- turnFinish adapter outcome settlement state
      let settled = finished {pipelineBus = settleBatch agentName batch (pipelineBus finished)}
      stored <- turnPublish adapter (pipelineLog settled, extra)
      pure (settled {pipelineLog = stored}, Right (TurnResult outcome settlement completed))

settleBatch :: Text -> Batch meta -> BusState -> BusState
settleBatch agentName batch =
  clearActiveBatch agentName
    . writeCursor agentName (batchCursor batch)
    . writeTransaction agentName (batchCursor batch)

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

-- | Run the canonical turn with pure list storage and a scripted backend.
runPureTurn ::
  Text ->
  meta ->
  BackendAgent (->) session ->
  PurePipeline meta session ->
  [BPost meta] ->
  (PurePipeline meta session, Either TurnError (TurnResult ()))
runPureTurn agentName metadata backend initial inputs =
  runIdentity (runTurn agentName AutomaticSession batch prompt adapter initial)
  where
    batch =
      Batch
        inputs
        ( max
            (readCursorAll (pipelineBus initial) agentName)
            (maximum (0 : map (succ . node . snd) inputs))
        )
    prompt = commit (busConversion agentName) ((), entryPosts inputs)
    adapter =
      TurnAdapter
        { turnBackend = liftBackend backend,
          turnPublish = pure . appendOutput metadata,
          turnObserve = const (pure ()),
          turnFinish = \_ settlement state ->
            pure (state, if settlement == SettlementCompleted then Just () else Nothing, [])
        }

liftBackend :: BackendAgent (->) session -> BackendAgent (K Identity) session
liftBackend (Channel commitBackend emitBackend) =
  Channel
    (K (pure . commitBackend))
    (K (pure . emitBackend))

appendOutput :: meta -> ([BPost meta], [OBusPost]) -> [BPost meta]
appendOutput metadata (entries, open) =
  entries <> zipWith close [nextNode ..] open
  where
    nextNode = case map (node . snd) entries of
      [] -> 0
      identities -> succ (maximum identities)
    close identity = (metadata,) . closePost identity
