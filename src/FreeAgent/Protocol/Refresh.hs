{-# LANGUAGE OverloadedStrings #-}

-- | Refresh observations around an ordinary Agent and session preservation
-- for the protocol that accepts a refresh request.
module FreeAgent.Protocol.Refresh
  ( RefreshPolicy (..),
    RefreshRequest (..),
    RefreshState (..),
    RefreshObservation (..),
    RefreshLegs (..),
    ioRefreshLegs,
    initialRefreshState,
    refresh,
    rebootHandoff,
    preserveForRefresh,
    preserveForRefreshWith,
    standardDshPolicy,
    standardCodePolicy,
    standardCodePolicyWith,
    defaultRefreshSoftTokens,
    defaultRefreshAllowedTokens,
  )
where

import Bus.Log (OBusPost)
import Bus.Post (unStamped)
import Bus.State (BoardState, readCursorAll)
import Circuit.Category (K (..))
import Circuit.Channel (Step (..))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Time (UTCTime, defaultTimeLocale, formatTime)
import FreeAgent.Agent (Agent, runAgent)
import FreeAgent.SeatState (RefreshPolicy (..))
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

data RefreshState = RefreshState
  { refreshUsage :: Maybe (Either Text Int),
    refreshPending :: Maybe RefreshRequest
  }
  deriving (Eq, Show)

initialRefreshState :: RefreshState
initialRefreshState = RefreshState Nothing Nothing

-- | Run a unit-state Agent with its selected policy in one fused transition.
-- A due threshold creates a pending request carrying that policy; it does not
-- stop, restart, or write files. The accepting protocol clears 'refreshPending'
-- after accepting the request.
refresh ::
  Agent (K IO) () () (Either Text Int) ->
  Agent (K IO) () i o ->
  Step (,) (,) RefreshState RefreshState (K IO) (UTCTime, Maybe RefreshPolicy, i) (o, RefreshObservation)
refresh measure mainAgent =
  Step $ K $ \(state, (at, selected, input)) -> do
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
              | policyAllowedTokens policy < policyTokens policy ->
                  let err =
                        "refresh policy allowed_tokens "
                          <> T.pack (show (policyAllowedTokens policy))
                          <> " is below soft tokens "
                          <> T.pack (show (policyTokens policy))
                   in pure (Just (Left err), Nothing, RefreshUsageUnavailable err)
              | policyTokens policy <= tokens -> do
                  let request = RefreshRequest at tokens policy
                  pure (Just (Right tokens), Just request, RefreshRequested request)
              | otherwise -> pure (Just (Right tokens), Nothing, RefreshObserved tokens)
    pure
      ( state
          { refreshUsage = usage,
            refreshPending = pending
          },
        (output, observation)
      )

-- | Compose an addressed open post from the fresh-session content the operator
-- and previous session actually supplied. Ordinary log delivery carries the
-- committed post into the fresh session. Archive facts accompany a note; they
-- are not an implicit prompt when both optional prompts are absent.
rebootHandoff :: Text -> Maybe Text -> Maybe Text -> Text -> [OBusPost]
rebootHandoff name postPrompt note archive =
  [unStamped ["refresh"] [name] [] body | Just body <- [content]]
  where
    content = case (postPrompt, note) of
      (Nothing, Nothing) -> Nothing
      (Just prompt, Nothing) -> Just prompt
      (Nothing, Just value) -> Just (withNote value)
      (Just prompt, Just value) -> Just (prompt <> "\n\n" <> withNote value)
    withNote value = archive <> "\n# note from the previous session\n" <> value

-- | Named archive effects for one accepted refresh. Reading the old sid and
-- renaming it to the timestamped archive are separate legs so scripted
-- interpretations can supply pure effects around the same transition.
data RefreshLegs m = RefreshLegs
  { refreshReadSessionFile :: FilePath -> m Text,
    refreshRenameSessionFile :: FilePath -> FilePath -> m ()
  }

ioRefreshLegs :: RefreshLegs IO
ioRefreshLegs =
  RefreshLegs
    { refreshReadSessionFile = TIO.readFile,
      refreshRenameSessionFile = renameFile
    }

-- | Canonical accepted-refresh archive transition. Only the archive effect
-- path is effectful; timestamp, cursor facts and archive content are pure.
preserveForRefreshWith :: (Monad m) => RefreshLegs m -> BoardState -> Text -> FilePath -> RefreshRequest -> m Text
preserveForRefreshWith legs bus name sessionFile request = do
  sid <- T.strip <$> refreshReadSessionFile legs sessionFile
  let cursor = readCursorAll bus name
  let stamp = formatTime defaultTimeLocale "%Y%m%d-%H%M%S%Q" (requestedAt request)
      archive = sessionFile <> ".pre-refresh-" <> stamp
  refreshRenameSessionFile legs sessionFile archive
  pure $
    T.unlines
      [ "# seat reboot",
        "previous session: " <> sid,
        "archived sid: " <> T.pack archive,
        "refresh prompt tokens: " <> T.pack (show (requestTokens request)),
        "bus cursor preserved at: " <> T.pack (show cursor),
        "The initial prompt is unchanged. Resume from current bus posts and cards."
      ]

-- | Archive the current session after the protocol has accepted a request.
-- The archive facts are returned for the supervising protocol's addressed
-- handoff post. The same bus state continues into the fresh session.
preserveForRefresh :: BoardState -> Text -> FilePath -> RefreshRequest -> IO Text
preserveForRefresh = preserveForRefreshWith ioRefreshLegs

-- | Working groove (soft) and allowed ceiling for refresh policies.
defaultRefreshSoftTokens :: Int
defaultRefreshSoftTokens = 250000

defaultRefreshAllowedTokens :: Int
defaultRefreshAllowedTokens = 400000

-- | Standard code-refresh policy for a soft threshold, allowing a successful
-- session up to the card's 400k ceiling unless the soft threshold is larger.
standardCodePolicy :: Int -> RefreshPolicy
standardCodePolicy tokens = standardCodePolicyWith tokens (max tokens defaultRefreshAllowedTokens)

-- | Explicit soft and allowed thresholds with the standard reboot prompts.
standardCodePolicyWith :: Int -> Int -> RefreshPolicy
standardCodePolicyWith tokens allowed =
  RefreshPolicy
    { policyTokens = tokens,
      policyAllowedTokens = allowed,
      policyPreReboot =
        Just "Leave yourself a concise note for your fresh session: current intent, state, and next action. We are rebooting.",
      policyPostReboot =
        Just "Read and follow readme.md. You left yourself a reboot note below; use it with the current bus posts and cards."
    }

-- | Card decision defaults: 250k working groove, 400k allowed.
standardDshPolicy :: RefreshPolicy
standardDshPolicy = standardCodePolicyWith defaultRefreshSoftTokens defaultRefreshAllowedTokens
