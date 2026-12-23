{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

-- | Harness-owned seat state: process ids, retirement and refresh policy.
-- Board addresses, subscriptions, cursors and completion positions live in
-- 'Bus.State'. The two files deliberately have independent codecs; the board
-- checkpoint remains the single settlement point for a consumed batch.
module FreeAgent.SeatState
  ( RefreshPolicy (..),
    SeatState (..),
    defaultSeatState,
    writeRefreshPolicy,
    writeRefreshOverride,
    clearRefreshOverride,
    readRefreshPolicy,
    seatStatePath,
    legacySeatStatePath,
    encodeSeatState,
    decodeSeatState,
    loadSeatState,
    readSeatState,
    saveSeatState,
    modifySeatState,
    updateSeatState,
    SeatAcquireDecision (..),
    seatAcquireDecision,
    acquireSeat,
    releaseSeat,
    readSeatStateWith,
    writeSeatStateWith,
    updateSeatStateWith,
    loadSeatStateWith,
  )
where

import Bus.State
  ( StateKernelError (..),
    StateLegs (..),
    StateLockChannel,
    StateLockDecision (..),
    acquireStateLock,
    ioStateLegs,
    releaseStateLockLegs,
    stateLockClosed,
    stateLockDecision,
    stateLockMaxAttempts,
    stateLockRetryMicros,
  )
import Circuit.Parser.Json (Json (..), decodeJson, encodeJson)
import Control.Exception (IOException, bracket, try)
import Control.Monad (void)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Scientific (floatingOrInteger)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.IO qualified as TIO
import Data.Vector qualified as V
import System.FileLock (SharedExclusive (..))
import System.FilePath ((<.>), (</>))
import System.Posix.Types (CPid)

-- | A seat's optional refresh policy. The default applies unless a named
-- override supplies a policy or explicitly disables refresh.
data RefreshPolicy = RefreshPolicy
  { policyTokens :: Int,
    policyAllowedTokens :: Int,
    policyPreReboot :: Maybe Text,
    policyPostReboot :: Maybe Text
  }
  deriving (Eq, Show)

data SeatState = SeatState
  { seatPids :: Map Text CPid,
    seatRetirements :: Set Text,
    seatRefreshDefault :: Maybe RefreshPolicy,
    seatRefreshOverrides :: Map Text (Maybe RefreshPolicy)
  }
  deriving (Eq, Show)

defaultSeatState :: SeatState
defaultSeatState = SeatState Map.empty Set.empty Nothing Map.empty

writeRefreshPolicy :: Maybe RefreshPolicy -> SeatState -> SeatState
writeRefreshPolicy policy state = state {seatRefreshDefault = policy}

-- | A missing override means inherit. @Just Nothing@ disables one seat.
writeRefreshOverride :: Text -> Maybe RefreshPolicy -> SeatState -> SeatState
writeRefreshOverride name policy state =
  state {seatRefreshOverrides = Map.insert name policy (seatRefreshOverrides state)}

clearRefreshOverride :: Text -> SeatState -> SeatState
clearRefreshOverride name state =
  state {seatRefreshOverrides = Map.delete name (seatRefreshOverrides state)}

readRefreshPolicy :: Text -> SeatState -> Maybe RefreshPolicy
readRefreshPolicy name state =
  fromMaybe (seatRefreshDefault state) (Map.lookup name (seatRefreshOverrides state))

-- | The harness file is distinct even when FREE_AGENT_PATH and BUS_PATH are
-- the same compatibility root. The board continues to own @state.json@.
seatStatePath :: FilePath -> FilePath
seatStatePath root = root </> "seat-state.json"

stateLockTimeoutMessage :: FilePath -> Text
stateLockTimeoutMessage path =
  "could not acquire state lock "
    <> T.pack path
    <> " within "
    <> T.pack (show stateLockMaxAttempts)
    <> " attempts (retry "
    <> T.pack (show stateLockRetryMicros)
    <> " microseconds)"

seatStateLockPath :: FilePath -> FilePath
seatStateLockPath root = seatStatePath root <.> "lock"

-- | Reuse Bus.State's lock transition and StateLegs at the seat file's own
-- lock path. Passing the root to acquireStateLockLegs would incorrectly lock
-- state.json.lock and couple board and seat writers.
acquireSeatStateLock :: (Monad m) => StateLegs m h -> FilePath -> SharedExclusive -> m (Either FilePath (StateLockChannel h))
acquireSeatStateLock legs root mode = loop stateLockMaxAttempts
  where
    lockPath = seatStateLockPath root
    loop remaining
      | remaining <= 0 = pure (Left lockPath)
      | otherwise = do
          result <- stateTryLock legs lockPath mode
          case result of
            Just handle -> pure (Right (acquireStateLock handle stateLockClosed))
            Nothing -> case stateLockDecision remaining of
              StateTimedOut -> pure (Left lockPath)
              StateWait next delay -> do
                stateDelayMicros legs delay
                loop next

withSeatStateLockLegs :: (Monad m) => StateLegs m h -> FilePath -> SharedExclusive -> (StateLockChannel h -> m a) -> m (Either FilePath a)
withSeatStateLockLegs legs root mode action = do
  stateCreateDirectory legs root
  opened <- acquireSeatStateLock legs root mode
  case opened of
    Left lockPath -> pure (Left lockPath)
    Right channel -> do
      value <- action channel
      _ <- releaseStateLockLegs legs channel
      pure (Right value)

-- | One-generation migration source: the old combined snapshot.
legacySeatStatePath :: FilePath -> FilePath
legacySeatStatePath root = root </> "state.json"

-- | Lock and file effects are 'Bus.State' legs. Its lock machinery supplies
-- the retry lifecycle; this module supplies only the harness path and codec.
readSeatStateWith :: (Monad m) => StateLegs m h -> FilePath -> m (Either Text SeatState)
readSeatStateWith legs root = do
  let path = seatStatePath root
  exists <- stateFileExists legs path
  if exists
    then decodeAt path
    else do
      legacyExists <- stateFileExists legs (legacySeatStatePath root)
      if legacyExists then decodeAt (legacySeatStatePath root) else pure (Right defaultSeatState)
  where
    decodeAt path = do
      raw <- stateReadFile legs path
      pure $ case decodeSeatState raw of
        Left why -> Left ("Could not decode seat state " <> T.pack path <> ": " <> why)
        Right state -> Right state

writeSeatStateWith :: (Monad m) => StateLegs m h -> FilePath -> SeatState -> m ()
writeSeatStateWith legs root state =
  stateWriteFile legs (seatStatePath root) (encodeSeatState state <> "\n")

updateSeatStateLockedWith :: (Monad m) => StateLegs m h -> FilePath -> (SeatState -> SeatState) -> m (Either Text SeatState)
updateSeatStateLockedWith legs root transition = do
  loaded <- readSeatStateWith legs root
  case loaded of
    Left why -> pure (Left why)
    Right current -> do
      let next = transition current
      writeSeatStateWith legs root next
      pure (Right next)

updateSeatStateWith :: (Monad m) => StateLegs m h -> FilePath -> (SeatState -> SeatState) -> m (Either StateKernelError SeatState)
updateSeatStateWith legs root transition = do
  outcome <- withSeatStateLockLegs legs root Exclusive $ \_channel -> updateSeatStateLockedWith legs root transition
  pure $ case outcome of
    Left lockPath -> Left (StateLockTimedOut lockPath)
    Right (Left why) -> Left (StateUpdateFailed why)
    Right (Right next) -> Right next

loadSeatStateWith :: (Monad m) => StateLegs m h -> FilePath -> m (Either StateKernelError SeatState)
loadSeatStateWith legs root = do
  currentExists <- stateFileExists legs (seatStatePath root)
  legacyExists <- stateFileExists legs (legacySeatStatePath root)
  if not (currentExists || legacyExists)
    then pure (Right defaultSeatState)
    else do
      outcome <- withSeatStateLockLegs legs root Shared $ \_channel -> readSeatStateWith legs root
      pure $ case outcome of
        Left lockPath -> Left (StateLockTimedOut lockPath)
        Right (Left why) -> Left (StateUpdateFailed why)
        Right (Right loaded) -> Right loaded

loadSeatState :: FilePath -> IO (Either Text SeatState)
loadSeatState root = do
  currentExists <- stateFileExists ioStateLegs (seatStatePath root)
  legacyExists <- stateFileExists ioStateLegs (legacySeatStatePath root)
  if not (currentExists || legacyExists)
    then pure (Right defaultSeatState)
    else do
      result <- try @IOException $ withSeatStateLock root Shared $ readSeatState root
      pure $ case result of
        Left err -> Left (readError root err)
        Right loaded -> loaded

readSeatState :: FilePath -> IO (Either Text SeatState)
readSeatState root = do
  content <- try @IOException (readSeatStateWith ioStateLegs root)
  pure $ case content of
    Left err -> Left (readError root err)
    Right loaded -> loaded

readError :: FilePath -> IOException -> Text
readError root err =
  "Could not read seat state " <> T.pack (seatStatePath root) <> ": " <> T.pack (show err)

modifySeatState :: FilePath -> (SeatState -> SeatState) -> IO (Either Text ())
modifySeatState root transition = void <$> updateSeatState root transition

updateSeatState :: FilePath -> (SeatState -> SeatState) -> IO (Either Text SeatState)
updateSeatState root transition = do
  result <- try @IOException $ withSeatStateLock root Exclusive $ updateSeatStateLockedWith ioStateLegs root transition
  pure $ case result of
    Left err -> Left (saveError root err)
    Right updated -> updated

saveSeatState :: FilePath -> SeatState -> IO (Either Text ())
saveSeatState root state = do
  result <- try @IOException $ withSeatStateLock root Exclusive $ writeSeatStateWith ioStateLegs root state
  pure $ case result of
    Left err -> Left (saveError root err)
    Right () -> Right ()

saveError :: FilePath -> IOException -> Text
saveError root err =
  "Could not save seat state " <> T.pack (seatStatePath root) <> ": " <> T.pack (show err)

withSeatStateLock :: FilePath -> SharedExclusive -> IO a -> IO a
withSeatStateLock root mode action = do
  stateCreateDirectory ioStateLegs root
  opened <- acquireSeatStateLock ioStateLegs root mode
  case opened of
    Left lockPath -> ioError (userError (T.unpack (stateLockTimeoutMessage lockPath)))
    Right channel -> bracket (pure channel) (releaseStateLockLegs ioStateLegs) (const action)

encodeSeatState :: SeatState -> Text
encodeSeatState state =
  TE.decodeUtf8 . encodeJson $
    JObject
      [ ("pids", JObject [(name, JNumber (fromIntegral pid)) | (name, pid) <- Map.toList (seatPids state)]),
        ("retired", encodeTexts (Set.toList (seatRetirements state))),
        ( "refresh",
          JObject
            [ ("default", maybe JNull encodeRefreshPolicy (seatRefreshDefault state)),
              ( "agents",
                JObject
                  [ (name, maybe JNull encodeRefreshPolicy policy)
                  | (name, policy) <- Map.toList (seatRefreshOverrides state)
                  ]
              )
            ]
        )
      ]

encodeTexts :: [Text] -> Json
encodeTexts values = JArray (V.fromList (JString <$> values))

encodeRefreshPolicy :: RefreshPolicy -> Json
encodeRefreshPolicy policy =
  JObject
    [ ("tokens", JNumber (fromIntegral (policyTokens policy))),
      ("allowed_tokens", JNumber (fromIntegral (policyAllowedTokens policy))),
      ("pre_reboot", encodeNullableText (policyPreReboot policy)),
      ("post_reboot", encodeNullableText (policyPostReboot policy))
    ]

encodeNullableText :: Maybe Text -> Json
encodeNullableText = maybe JNull JString

decodeSeatState :: Text -> Either Text SeatState
decodeSeatState raw = do
  json <- either (Left . T.pack) Right (decodeJson (TE.encodeUtf8 raw))
  fields <- object "seat state" json
  pidFields <- optionalField "pids" fields (object "pids") []
  pids <- Map.fromList <$> traverse decodePid pidFields
  retired <- maybe (Right Set.empty) (fmap Set.fromList . texts "retired") (lookup "retired" fields)
  (refreshDefault, refreshOverrides) <- decodeRefreshPolicies (lookup "refresh" fields)
  pure (SeatState pids retired refreshDefault refreshOverrides)
  where
    decodePid (name, json) = (,) name . fromIntegral <$> natural json

optionalField :: Text -> [(Text, Json)] -> (Json -> Either Text a) -> a -> Either Text a
optionalField name fields decode missing = maybe (Right missing) decode (lookup name fields)

decodeRefreshPolicies :: Maybe Json -> Either Text (Maybe RefreshPolicy, Map Text (Maybe RefreshPolicy))
decodeRefreshPolicies Nothing = Right (Nothing, Map.empty)
decodeRefreshPolicies (Just json) = do
  fields <- object "refresh policies" json
  defaultPolicy <- required "default" fields >>= decodeNullablePolicy
  agentFields <- required "agents" fields >>= object "refresh policy agents"
  overrides <- Map.fromList <$> traverse (\(name, value) -> (,) name <$> decodeNullablePolicy value) agentFields
  pure (defaultPolicy, overrides)

decodeNullablePolicy :: Json -> Either Text (Maybe RefreshPolicy)
decodeNullablePolicy JNull = Right Nothing
decodeNullablePolicy value = Just <$> refreshPolicy value

refreshPolicy :: Json -> Either Text RefreshPolicy
refreshPolicy json = do
  fields <- object "refresh policy" json
  tokens <- required "tokens" fields >>= natural
  allowed <- maybe (Right tokens) natural (lookup "allowed_tokens" fields)
  pre <- required "pre_reboot" fields >>= decodeNullableText
  post <- required "post_reboot" fields >>= decodeNullableText
  pure (RefreshPolicy tokens allowed pre post)

decodeNullableText :: Json -> Either Text (Maybe Text)
decodeNullableText JNull = Right Nothing
decodeNullableText value = Just <$> textValue value

natural :: Json -> Either Text Int
natural (JNumber value) = case floatingOrInteger @Double @Integer value of
  Right integer | integer >= 0 -> Right (fromIntegral integer)
  _ -> Left "expected a non-negative integer"
natural _ = Left "expected a non-negative integer"

optionalText :: Text -> Json -> Either Text (Maybe Text)
optionalText _ JNull = Right Nothing
optionalText _ (JString value) = Right (Just value)
optionalText label _ = Left (label <> " must be null or a string")

object :: Text -> Json -> Either Text [(Text, Json)]
object _ (JObject fields) = Right fields
object label _ = Left (label <> " must be an object")

array :: Text -> Json -> Either Text [Json]
array _ (JArray values) = Right (V.toList values)
array label _ = Left (label <> " must be an array")

texts :: Text -> Json -> Either Text [Text]
texts label json = array label json >>= traverse textValue

textValue :: Json -> Either Text Text
textValue (JString value) = Right value
textValue _ = Left "expected a string"

required :: Text -> [(Text, Json)] -> Either Text Json
required name = maybe (Left ("missing " <> name)) Right . lookup name

-- ---------------------------------------------------------------------------
-- Exclusive seat acquisition and release
-- ---------------------------------------------------------------------------

data SeatAcquireDecision
  = SeatBlocked CPid
  | SeatInstall SeatState
  deriving (Eq, Show)

seatProbePid :: Text -> CPid -> SeatState -> Maybe CPid
seatProbePid name self state = case Map.lookup name (seatPids state) of
  Just pid | pid /= self -> Just pid
  _ -> Nothing

seatAcquireDecision :: Text -> CPid -> Maybe Bool -> SeatState -> SeatAcquireDecision
seatAcquireDecision name self probe state =
  case seatProbePid name self state of
    Just pid
      | probe == Just True -> SeatBlocked pid
    _ -> SeatInstall (install state)
  where
    install current = current {seatPids = Map.insert name self (seatPids current)}

-- | Acquire one name while holding the seat-state lock. The liveness probe is
-- inside the lock and uses the latest snapshot, never the caller's stale one.
acquireSeat :: FilePath -> SeatState -> Text -> CPid -> (CPid -> IO Bool) -> IO (Either Text (Either CPid SeatState))
acquireSeat root initial name self alive = do
  result <- try @IOException $ withSeatStateLock root Exclusive $ do
    currentExists <- stateFileExists ioStateLegs (seatStatePath root)
    legacyExists <- stateFileExists ioStateLegs (legacySeatStatePath root)
    loaded <- if currentExists || legacyExists then readSeatState root else pure (Right initial)
    case loaded of
      Left why -> pure (Left why)
      Right current -> case seatProbePid name self current of
        Just pid -> do
          live <- alive pid
          applyDecision (seatAcquireDecision name self (Just live) current)
        Nothing -> applyDecision (seatAcquireDecision name self Nothing current)
  pure $ case result of
    Left err -> Left (saveError root err)
    Right acquired -> acquired
  where
    applyDecision decision = case decision of
      SeatBlocked holder -> pure (Right (Left holder))
      SeatInstall next -> do
        writeSeatStateWith ioStateLegs root next
        pure (Right (Right next))

-- | Release only the caller's own recorded pid.
releaseSeat :: Text -> CPid -> SeatState -> SeatState
releaseSeat name self state =
  case Map.lookup name (seatPids state) of
    Just pid | pid == self -> state {seatPids = Map.delete name (seatPids state)}
    _ -> state
