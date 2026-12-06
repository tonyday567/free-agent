{-# LANGUAGE OverloadedStrings #-}

-- | Refresh observations around an ordinary Agent, JSON protocol state, and
-- session preservation for the protocol that accepts a refresh request.
module FreeAgent.Protocol.Refresh
  ( RefreshAgents (..),
    RefreshPolicy (..),
    RefreshRequest (..),
    RefreshState (..),
    RefreshObservation (..),
    initialRefreshState,
    refresh,
    refreshDue,
    refreshCadence,
    rebootHandoff,
    preserveForRefresh,
    refreshPolicyPath,
    readRefreshPolicy,
    decodeRefreshPolicy,
    standardCodePolicy,
  )
where

import Circuit.Category (K (..))
import Circuit.Channel (Channel (Channel))
import Circuit.Parser.Json (Json (..), decodeJson)
import Control.Exception (IOException, try)
import Data.Scientific (toBoundedInteger)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (encodeUtf8)
import Data.Text.IO qualified as TIO
import Data.Time (UTCTime, addUTCTime, defaultTimeLocale, formatTime)
import FreeAgent.Agent (Agent, runAgent)
import FreeAgent.Protocol.BusState (BusState, readCursorAll)
import System.Directory (doesFileExist, renameFile)
import System.FilePath ((</>))

data RefreshPolicy = RefreshPolicy
  { policyTokens :: Int,
    policyPreReboot :: Maybe Text,
    policyPostReboot :: Maybe Text
  }
  deriving (Eq, Show)

data RefreshAgents = RefreshAgents
  { refreshPolicy :: Agent (K IO) () () (Either Text (Maybe RefreshPolicy)),
    refreshMeasure :: Agent (K IO) () () (Either Text Int)
  }

data RefreshRequest = RefreshRequest
  { requestedAt :: UTCTime,
    requestTokens :: Int,
    requestPolicy :: RefreshPolicy
  }
  deriving (Eq, Show)

data RefreshObservation
  = RefreshDisabled
  | RefreshPolicyUnavailable Text
  | RefreshUsageUnavailable Text
  | RefreshObserved Int
  | RefreshRequested RefreshRequest
  deriving (Eq, Show)

data RefreshState s o = RefreshState
  { refreshMainState :: s,
    refreshUsage :: Maybe (Either Text Int),
    refreshHistory :: [UTCTime],
    refreshPending :: Maybe RefreshRequest,
    refreshOutput :: Maybe o,
    refreshObservation :: Maybe RefreshObservation
  }
  deriving (Eq, Show)

initialRefreshState :: s -> RefreshState s o
initialRefreshState state = RefreshState state Nothing [] Nothing Nothing Nothing

-- | Run an ordinary Agent and reread its resolved policy after each step. A
-- due threshold creates a pending request carrying that policy; it does not
-- stop, restart, write files, or apply restart cadence. The accepting protocol
-- acknowledges the request into 'refreshHistory' and clears 'refreshPending'.
refresh ::
  RefreshAgents ->
  Agent (K IO) s i o ->
  Agent (K IO) (RefreshState s o) (UTCTime, i) (o, RefreshObservation)
refresh agents mainAgent =
  Channel
    ( K $ \(state, (at, input)) -> do
        (mainState', output) <- runAgent mainAgent (refreshMainState state, input)
        (usage, pending, observation) <- case refreshPending state of
          Just request -> pure (refreshUsage state, Just request, RefreshRequested request)
          Nothing -> do
            selected <- snd <$> runAgent (refreshPolicy agents) ((), ())
            case selected of
              Left err -> pure (refreshUsage state, Nothing, RefreshPolicyUnavailable err)
              Right Nothing -> pure (refreshUsage state, Nothing, RefreshDisabled)
              Right (Just policy) -> do
                measured <- snd <$> runAgent (refreshMeasure agents) ((), ())
                case measured of
                  Left err -> pure (Just (Left err), Nothing, RefreshUsageUnavailable err)
                  Right tokens
                    | refreshDue (policyTokens policy) tokens -> do
                        let request = RefreshRequest at tokens policy
                        pure (Just (Right tokens), Just request, RefreshRequested request)
                    | otherwise -> pure (Just (Right tokens), Nothing, RefreshObserved tokens)
        pure
          state
            { refreshMainState = mainState',
              refreshUsage = usage,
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

-- | A refresh is due at or above the configured latest-prompt token count.
--
-- >>> refreshDue 150000 149999
-- False
-- >>> refreshDue 150000 150000
-- True
refreshDue :: Int -> Int -> Bool
refreshDue threshold tokens = tokens >= threshold

-- | Add one accepted refresh to the newest-first history, retaining only the
-- last 60 seconds. The boolean is true when this refresh is the eleventh inside
-- that window and the protocol must stop rather than restart again.
refreshCadence :: UTCTime -> [UTCTime] -> ([UTCTime], Bool)
refreshCadence now recent =
  let current = now : filter (addUTCTime (-60) now <) recent
   in (current, length current > 10)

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

refreshPolicyPath :: FilePath -> FilePath
refreshPolicyPath root = root </> "refresh.json"

readRefreshPolicy :: FilePath -> Text -> IO (Either Text (Maybe RefreshPolicy))
readRefreshPolicy path agent = do
  exists <- doesFileExist path
  if not exists
    then pure (Right Nothing)
    else do
      content <- try (TIO.readFile path) :: IO (Either IOException Text)
      pure $ case content of
        Left err -> Left ("Could not read refresh policy " <> T.pack path <> ": " <> T.pack (show err))
        Right raw -> decodeRefreshPolicy agent raw

-- | Resolve one agent against the live JSON policy. Top-level tokens and
-- prompts are defaults; an agent object overrides either. A null agent token
-- limit disables refresh. Prompts are inherited as one selection.
decodeRefreshPolicy :: Text -> Text -> Either Text (Maybe RefreshPolicy)
decodeRefreshPolicy agent raw = do
  json <- either (Left . T.pack) Right (decodeJson (encodeUtf8 raw))
  case json of
    JObject fields -> resolve fields
    _ -> Left "refresh policy must be a JSON object"
  where
    resolve fields = do
      defaultTokens <- tokenFields fields
      defaultPrompts <- promptsFields fields
      agents <- case lookup "agents" fields of
        Nothing -> Right []
        Just (JObject entries) -> Right entries
        Just _ -> Left "refresh policy agents must be an object"
      case lookup agent agents of
        Just JNull -> Right Nothing
        Just value -> do
          selected <- object "agent refresh policy" value
          tokens <- overrideTokens defaultTokens selected
          prompts <- overridePrompts defaultPrompts selected
          pure (makePolicy tokens prompts)
        Nothing -> pure (makePolicy defaultTokens defaultPrompts)

    makePolicy Nothing _ = Nothing
    makePolicy (Just tokens) (pre, post) = Just (RefreshPolicy tokens pre post)

    overrideTokens fallback fields = case lookup "tokens" fields of
      Nothing -> Right fallback
      Just JNull -> Right Nothing
      Just value -> Just <$> tokenCount value

    overridePrompts fallback fields = case lookup "prompts" fields of
      Nothing -> Right fallback
      Just value -> promptSelection value

    tokenFields fields = case lookup "tokens" fields of
      Nothing -> Right Nothing
      Just JNull -> Right Nothing
      Just value -> Just <$> tokenCount value

    promptsFields fields = case lookup "prompts" fields of
      Nothing -> Right (Nothing, Nothing)
      Just value -> promptSelection value

    tokenCount (JNumber n) = case toBoundedInteger n of
      Just value
        | value >= 0 -> Right value
        | otherwise -> Left "refresh tokens must be non-negative"
      _ -> Left "refresh tokens must be an integer"
    tokenCount _ = Left "refresh tokens must be an integer or null"

    promptSelection (JString "code") = Right (policyPreReboot codePolicy, policyPostReboot codePolicy)
      where
        codePolicy = standardCodePolicy 0
    promptSelection (JString "none") = Right (Nothing, Nothing)
    promptSelection JNull = Right (Nothing, Nothing)
    promptSelection (JObject fields) = do
      pre <- optionalPrompt "pre_reboot" fields
      post <- optionalPrompt "post_reboot" fields
      Right (pre, post)
    promptSelection _ = Left "refresh prompts must be code, none, null, or an object"

    optionalPrompt key fields = case lookup key fields of
      Nothing -> Right Nothing
      Just JNull -> Right Nothing
      Just (JString value) -> Right (Just value)
      Just _ -> Left ("refresh " <> key <> " must be a string or null")

    object _ (JObject fields) = Right fields
    object label _ = Left (label <> " must be an object")

standardCodePolicy :: Int -> RefreshPolicy
standardCodePolicy tokens =
  RefreshPolicy
    { policyTokens = tokens,
      policyPreReboot =
        Just "Leave yourself a concise note for your fresh session: current intent, state, and next action. We are rebooting.",
      policyPostReboot =
        Just "Read and follow readme.md. You left yourself a reboot note below; use it with the current bus posts and cards."
    }
