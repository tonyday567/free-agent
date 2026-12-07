{-# LANGUAGE OverloadedStrings #-}

-- | Refresh observations around an ordinary Agent and session preservation
-- for the protocol that accepts a refresh request.
module FreeAgent.Protocol.Refresh
  ( RefreshPolicy (..),
    RefreshRequest (..),
    RefreshState (..),
    RefreshObservation (..),
    initialRefreshState,
    refresh,
    rebootHandoff,
    preserveForRefresh,
    standardCodePolicy,
  )
where

import Circuit.Category (K (..))
import Circuit.Channel (Channel (Channel))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Time (UTCTime, defaultTimeLocale, formatTime)
import FreeAgent.Agent (Agent, runAgent)
import FreeAgent.Protocol.BusState (BusState, RefreshPolicy (..), readCursorAll)
import System.Directory (renameFile)

data RefreshRequest = RefreshRequest
  { requestedAt :: UTCTime,
    requestTokens :: Int,
    requestPolicy :: RefreshPolicy
  }
  deriving (Eq, Show)

data RefreshObservation
  = RefreshDisabled
  | RefreshUsageUnavailable Text
  | RefreshObserved Int
  | RefreshRequested RefreshRequest
  deriving (Eq, Show)

data RefreshState o = RefreshState
  { refreshUsage :: Maybe (Either Text Int),
    refreshPending :: Maybe RefreshRequest,
    refreshOutput :: Maybe o,
    refreshObservation :: Maybe RefreshObservation
  }
  deriving (Eq, Show)

initialRefreshState :: RefreshState o
initialRefreshState = RefreshState Nothing Nothing Nothing Nothing

-- | Run a unit-state Agent with its selected policy after each step. A due
-- threshold creates a pending request carrying that policy; it does not
-- stop, restart, or write files. The accepting protocol clears 'refreshPending'
-- after accepting the request.
refresh ::
  Agent (K IO) () () (Either Text Int) ->
  Agent (K IO) () i o ->
  Agent (K IO) (RefreshState o) (UTCTime, Maybe RefreshPolicy, i) (o, RefreshObservation)
refresh measure mainAgent =
  Channel
    ( K $ \(state, (at, selected, input)) -> do
        (_, output) <- runAgent mainAgent ((), input)
        (usage, pending, observation) <- case refreshPending state of
          Just request -> pure (refreshUsage state, Just request, RefreshRequested request)
          Nothing -> case selected of
            Nothing -> pure (refreshUsage state, Nothing, RefreshDisabled)
            Just policy -> do
              measured <- snd <$> runAgent measure ((), ())
              case measured of
                Left err -> pure (Just (Left err), Nothing, RefreshUsageUnavailable err)
                Right tokens
                  | policyTokens policy <= tokens -> do
                      let request = RefreshRequest at tokens policy
                      pure (Just (Right tokens), Just request, RefreshRequested request)
                  | otherwise -> pure (Just (Right tokens), Nothing, RefreshObserved tokens)
        pure
          state
            { refreshUsage = usage,
              refreshPending = pending,
              refreshOutput = Just output,
              refreshObservation = Just observation
            }
    )
    ( K $ \state ->
        case (refreshOutput state, refreshObservation state) of
          (Just output, Just observation) -> pure (state, (output, observation))
          _ -> error "FreeAgent.Protocol.Refresh.refresh: emit before commit"
    )

-- | Compose only the fresh-session content the operator and previous session
-- actually supplied. Archive facts accompany a note; they are not an implicit
-- prompt when both optional prompts are absent.
rebootHandoff :: Maybe Text -> Maybe Text -> Text -> Maybe Text
rebootHandoff postPrompt note archive = case (postPrompt, note) of
  (Nothing, Nothing) -> Nothing
  (Just prompt, Nothing) -> Just prompt
  (Nothing, Just value) -> Just (withNote value)
  (Just prompt, Just value) -> Just (prompt <> "\n\n" <> withNote value)
  where
    withNote value = archive <> "\n# note from the previous session\n" <> value

-- | Archive the current session after the protocol has accepted a request.
-- The handoff note is returned to the supervising protocol, not written as a
-- second control channel. The same bus state continues into the fresh session.
preserveForRefresh :: BusState -> Text -> FilePath -> RefreshRequest -> IO Text
preserveForRefresh bus name sessionFile request = do
  sid <- T.strip <$> TIO.readFile sessionFile
  let cursor = readCursorAll bus name
  let stamp = formatTime defaultTimeLocale "%Y%m%d-%H%M%S%Q" (requestedAt request)
      archive = sessionFile <> ".pre-refresh-" <> stamp
  renameFile sessionFile archive
  pure $
    T.unlines
      [ "# seat reboot",
        "previous session: " <> sid,
        "archived sid: " <> T.pack archive,
        "refresh prompt tokens: " <> T.pack (show (requestTokens request)),
        "bus cursor preserved at: " <> T.pack (show cursor),
        "The initial prompt is unchanged. Resume from current bus posts and cards."
      ]

standardCodePolicy :: Int -> RefreshPolicy
standardCodePolicy tokens =
  RefreshPolicy
    { policyTokens = tokens,
      policyPreReboot =
        Just "Leave yourself a concise note for your fresh session: current intent, state, and next action. We are rebooting.",
      policyPostReboot =
        Just "Read and follow readme.md. You left yourself a reboot note below; use it with the current bus posts and cards."
    }
