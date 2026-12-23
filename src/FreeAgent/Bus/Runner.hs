{-# LANGUAGE TypeApplications #-}

-- | Runner-facing notifications over the committed bus tail. A callback
-- acknowledgement advances only the runner observation cursor. Failure and
-- interruption retain the exact unacknowledged notification for at-least-once
-- resumption; no seat cursor, postal transaction, or sender delivery is
-- settled here.
module FreeAgent.Bus.Runner
  ( RunnerStart (..),
    RunnerNotification (..),
    CallbackResult (..),
    RunnerStop (..),
    RunnerTail (..),
    initialRunnerTail,
    runnerTailAgent,
    runRunnerTail,
  )
where

import Circuit.Category (K (..))
import Circuit.Channel (Channel (..))
import Control.Exception (SomeAsyncException, SomeException, displayException, fromException, throwIO, try)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime)
import FreeAgent.Agent (Agent)
import FreeAgent.Bus (BPost', Stamper, stamperGraph)
import FreeAgent.Bus.File (Flow (..), tailLog)
import Bus.Post (Post (..), nextStamp)

-- | The first observation is the supplied committed tip unless replay is
-- explicitly requested from a next-post cursor.
data RunnerStart = RunnerTip | ReplayFrom Int
  deriving (Eq, Show)

-- | The complete committed entry, retaining identity, ancestry, sender,
-- recipients, payload, and storage metadata.
newtype RunnerNotification = RunnerNotification
  { notificationEntry :: BPost'
  }
  deriving (Eq, Show)

-- | Acceptance acknowledges one notification. 'Halt' accepts it and shuts
-- down normally; failure and interruption leave it unacknowledged.
data CallbackResult
  = CallbackAccepted Flow
  | CallbackFailure Text
  | CallbackInterrupted Text
  deriving (Eq, Show)

data RunnerStop
  = RunnerShutdown
  | RunnerFailed Text
  | RunnerInterrupted Text
  deriving (Eq, Show)

-- | Independent runner observation state. A pending value is the first
-- selected post that must be offered again after an unacknowledged stop.
data RunnerTail = RunnerTail
  { runnerCursor :: Int,
    runnerPending :: Maybe RunnerNotification,
    runnerStop :: Maybe RunnerStop
  }
  deriving (Eq, Show)

initialRunnerTail :: RunnerStart -> Stamper meta -> RunnerTail
initialRunnerTail start committed =
  RunnerTail
    { runnerCursor = case start of
        RunnerTip -> nextStamp (stamperGraph committed)
        ReplayFrom cursor -> cursor,
      runnerPending = Nothing,
      runnerStop = Nothing
    }

-- | Compose callback delivery with 'tailLog'. The log state passes through
-- unchanged; each selected batch is offered sequentially in committed order.
runnerTailAgent ::
  (RunnerNotification -> IO CallbackResult) ->
  Agent (K IO) (RunnerTail, Stamper UTCTime) [BPost'] Flow
runnerTailAgent = observedRunnerTailAgent (const (pure ()))

observedRunnerTailAgent ::
  (RunnerTail -> IO ()) ->
  (RunnerNotification -> IO CallbackResult) ->
  Agent (K IO) (RunnerTail, Stamper UTCTime) [BPost'] Flow
observedRunnerTailAgent observe callback =
  Channel
    ( K $ \((current, committed), batch) -> do
        next <- deliver observe callback current batch
        pure (next, committed)
    )
    ( K $ \state@(current, _) ->
        pure (state, maybe Continue (const Halt) (runnerStop current))
    )

-- | Follow a supplied committed snapshot. Asynchronous interruption becomes
-- typed runner state; synchronous log and watcher failures remain exceptions.
runRunnerTail ::
  FilePath ->
  [Text] ->
  RunnerStart ->
  Stamper UTCTime ->
  (RunnerNotification -> IO CallbackResult) ->
  IO RunnerTail
runRunnerTail root names start committed callback = do
  let initial = initialRunnerTail start committed
  observed <- newIORef initial
  outcome <-
    try @SomeException $
      tailLog
        root
        names
        (runnerCursor initial)
        (observedRunnerTailAgent (writeIORef observed) callback)
        (initial, committed)
  case outcome of
    Right (final, _) -> pure final
    Left err -> case fromException err of
      Just (_ :: SomeAsyncException) -> do
        final <- readIORef observed
        pure final {runnerStop = Just (RunnerInterrupted (T.pack (displayException err)))}
      Nothing -> throwIO err

deliver ::
  (RunnerTail -> IO ()) ->
  (RunnerNotification -> IO CallbackResult) ->
  RunnerTail ->
  [BPost'] ->
  IO RunnerTail
deliver _ _ current [] = pure current
deliver observe callback current (entry : rest) = do
  let notification = RunnerNotification entry
      attempted =
        current
          { runnerCursor = maybe (runnerCursor current) id (node (snd entry)),
            runnerPending = Just notification
          }
  observe attempted
  verdict <- callCallback callback notification
  next <- case verdict of
    CallbackAccepted flow ->
      pure
        attempted
          { runnerCursor = maybe (runnerCursor current) succ (node (snd entry)),
            runnerPending = Nothing,
            runnerStop = case flow of
              Continue -> Nothing
              Halt -> Just RunnerShutdown
          }
    CallbackFailure why -> pure attempted {runnerStop = Just (RunnerFailed why)}
    CallbackInterrupted why -> pure attempted {runnerStop = Just (RunnerInterrupted why)}
  observe next
  case verdict of
    CallbackAccepted Continue -> deliver observe callback next rest
    _ -> pure next

callCallback ::
  (RunnerNotification -> IO CallbackResult) ->
  RunnerNotification ->
  IO CallbackResult
callCallback callback notification = do
  outcome <- try @SomeException (callback notification)
  case outcome of
    Right verdict -> pure verdict
    Left err -> case fromException err of
      Just async -> throwIO (async :: SomeAsyncException)
      Nothing -> pure (CallbackFailure (T.pack (displayException err)))
