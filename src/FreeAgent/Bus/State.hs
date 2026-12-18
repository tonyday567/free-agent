{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

-- | Bus and harness state as a snapshot value. Names are addresses, including
-- topics; agents are identities with subscriptions. The canonical JSON codec,
-- locked whole-snapshot operations, and owned checkpoint merge live beside the
-- value and its transitions.
module FreeAgent.Bus.State
  ( BusState (..),
    RefreshPolicy (..),
    defaultBusState,
    registerNames,
    registerAgent,
    readRefreshPolicy,
    writeRefreshPolicy,
    writeRefreshOverride,
    clearRefreshOverride,
    readCursor,
    readCursorAll,
    readCursorMaybe,
    writeCursor,
    readTransaction,
    writeTransaction,
    recoverTransaction,
    readActiveBatch,
    claimActiveBatch,
    clearActiveBatch,
    recoverCommittedActive,
    busStatePath,
    encodeBusState,
    decodeBusState,
    loadBusState,
    modifyBusState,
    saveBusState,
    checkpointBusState,
  )
where

import Circuit.Parser.Json (Json (..), decodeJson, encodeJson)
import Control.Concurrent (threadDelay)
import Control.Exception (IOException, try)
import Control.Monad (void)
import Data.Foldable (toList)
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Maybe (fromMaybe)
import Data.Scientific (floatingOrInteger, toBoundedInteger)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.IO qualified as TIO
import Data.Vector qualified as V
import Numeric.Natural (Natural)
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.FileLock (SharedExclusive (Exclusive, Shared), withTryFileLock)
import System.FilePath ((<.>), (</>))
import System.Posix.Types (CPid)

data RefreshPolicy = RefreshPolicy
  { policyTokens :: Int,
    policyPreReboot :: Maybe Text,
    policyPostReboot :: Maybe Text
  }
  deriving (Eq, Show)

data BusState = BusState
  { busNames :: Set Text,
    busAgents :: Map Text (Set Text),
    busCursors :: Map Text Natural,
    busTransactions :: Map Text Natural,
    busPids :: Map Text CPid,
    busRetirements :: Set Text,
    busActiveBatches :: Map Text [Natural],
    busRefreshDefault :: Maybe RefreshPolicy,
    busRefreshOverrides :: Map Text (Maybe RefreshPolicy)
  }
  deriving (Eq, Show)

defaultBusState :: BusState
defaultBusState = BusState Set.empty Map.empty Map.empty Map.empty Map.empty Set.empty Map.empty Nothing Map.empty

registerNames :: (Foldable f) => f Text -> BusState -> BusState
registerNames names state = state {busNames = Set.union (busNames state) (Set.fromList (toList names))}

registerAgent :: Text -> Set Text -> BusState -> BusState
registerAgent agent subscriptions state =
  (registerNames subscriptions state)
    { busAgents = Map.insert agent subscriptions (busAgents state)
    }

readRefreshPolicy :: Text -> BusState -> Maybe RefreshPolicy
readRefreshPolicy name state = fromMaybe (busRefreshDefault state) (Map.lookup name (busRefreshOverrides state))

writeRefreshPolicy :: Maybe RefreshPolicy -> BusState -> BusState
writeRefreshPolicy policy state = state {busRefreshDefault = policy}

writeRefreshOverride :: Text -> Maybe RefreshPolicy -> BusState -> BusState
writeRefreshOverride name policy state = state {busRefreshOverrides = Map.insert name policy (busRefreshOverrides state)}

clearRefreshOverride :: Text -> BusState -> BusState
clearRefreshOverride name state = state {busRefreshOverrides = Map.delete name (busRefreshOverrides state)}

readCursor :: Natural -> BusState -> Text -> Natural
readCursor tip state name = fromMaybe tip (readCursorMaybe state name)

readCursorAll :: BusState -> Text -> Natural
readCursorAll state = fromMaybe 0 . readCursorMaybe state

readCursorMaybe :: BusState -> Text -> Maybe Natural
readCursorMaybe state name = Map.lookup name (busCursors state)

writeCursor :: Text -> Natural -> BusState -> BusState
writeCursor name pid state = state {busCursors = Map.insert name pid (busCursors state)}

readTransaction :: BusState -> Text -> Maybe Natural
readTransaction state name = Map.lookup name (busTransactions state)

writeTransaction :: Text -> Natural -> BusState -> BusState
writeTransaction name pid state = state {busTransactions = Map.insert name pid (busTransactions state)}

recoverTransaction :: Maybe Natural -> Maybe Natural -> Maybe Natural
recoverTransaction completed current = do
  pid <- completed
  case current of
    Nothing -> Just pid
    Just cursor
      | pid > cursor -> Just pid
      | otherwise -> Nothing

readActiveBatch :: BusState -> Text -> Maybe [Natural]
readActiveBatch state name = Map.lookup name (busActiveBatches state)

claimActiveBatch :: Text -> [Natural] -> BusState -> (Bool, BusState)
claimActiveBatch name batchIds state
  | Map.member name (busActiveBatches state) = (False, state)
  | otherwise = (True, state {busActiveBatches = Map.insert name batchIds (busActiveBatches state)})

clearActiveBatch :: Text -> BusState -> BusState
clearActiveBatch name state = state {busActiveBatches = Map.delete name (busActiveBatches state)}

recoverCommittedActive :: Text -> BusState -> BusState
recoverCommittedActive name state =
  case (readTransaction state name, readActiveBatch state name) of
    (Just nextCursor, Just activeIds)
      | all (< nextCursor) activeIds -> clearActiveBatch name state
    _ -> state

busStatePath :: FilePath -> FilePath
busStatePath root = root </> "state.json"

loadBusState :: FilePath -> IO (Either Text BusState)
loadBusState root = do
  exists <- doesFileExist (busStatePath root)
  if not exists
    then pure (Right defaultBusState)
    else do
      result <- try @IOException $ withBusStateLock root Shared $ readBusState root
      pure $ case result of
        Left err -> Left (readError root err)
        Right loaded -> loaded

readBusState :: FilePath -> IO (Either Text BusState)
readBusState root = do
  let path = busStatePath root
  exists <- doesFileExist path
  if not exists
    then pure (Right defaultBusState)
    else do
      content <- try @IOException (TIO.readFile path)
      pure $ case content of
        Left err -> Left (readError root err)
        Right raw -> decodeBusState raw

readError :: FilePath -> IOException -> Text
readError root err =
  "Could not read bus state " <> T.pack (busStatePath root) <> ": " <> T.pack (show err)

-- | Apply one pure transition to the latest snapshot while holding the
-- exclusive state lock. The lock covers the complete read-modify-write, not
-- merely the final write.
modifyBusState :: FilePath -> (BusState -> BusState) -> IO (Either Text ())
modifyBusState root transition = void <$> updateBusState root transition

-- | Checkpoint one runner's owned rows onto the latest snapshot. Other seats
-- and the global refresh default survive; names are append-only. An absent
-- owned row clears that row, which is required for active-batch settlement.
checkpointBusState :: FilePath -> Text -> BusState -> IO (Either Text ())
checkpointBusState root name local =
  void <$> updateBusState root (mergeCheckpoint name local)

mergeCheckpoint :: Text -> BusState -> BusState -> BusState
mergeCheckpoint name local current =
  current
    { busNames = Set.union (busNames current) (busNames local),
      busAgents = own (busAgents local) (busAgents current),
      busCursors = own (busCursors local) (busCursors current),
      busTransactions = own (busTransactions local) (busTransactions current),
      busPids = own (busPids local) (busPids current),
      busRetirements = retire (busRetirements current),
      busActiveBatches = own (busActiveBatches local) (busActiveBatches current),
      busRefreshOverrides = own (busRefreshOverrides local) (busRefreshOverrides current)
    }
  where
    own :: Map Text a -> Map Text a -> Map Text a
    own localValues currentValues =
      Map.alter (const (Map.lookup name localValues)) name currentValues
    retire
      | Set.member name (busRetirements local) = Set.insert name
      | otherwise = Set.delete name

updateBusState :: FilePath -> (BusState -> BusState) -> IO (Either Text BusState)
updateBusState root transition = do
  result <- try @IOException $ withBusStateLock root Exclusive $ do
    loaded <- readBusState root
    case loaded of
      Left why -> pure (Left why)
      Right current -> do
        let next = transition current
        writeBusState root next
        pure (Right next)
  pure $ case result of
    Left err -> Left (saveError root err)
    Right updated -> updated

-- | Replace a snapshot explicitly. Production mutations use 'modifyBusState'
-- or 'checkpointBusState'; this whole-snapshot operation remains useful for
-- fixtures and initialisation and is serialized against their lock.
saveBusState :: FilePath -> BusState -> IO (Either Text ())
saveBusState root state = do
  result <- try @IOException $ withBusStateLock root Exclusive $ writeBusState root state
  pure $ case result of
    Left err -> Left (saveError root err)
    Right () -> Right ()

writeBusState :: FilePath -> BusState -> IO ()
writeBusState root state =
  TIO.writeFile (busStatePath root) (encodeBusState state <> "\n")

saveError :: FilePath -> IOException -> Text
saveError root err =
  "Could not save bus state " <> T.pack (busStatePath root) <> ": " <> T.pack (show err)

withBusStateLock :: FilePath -> SharedExclusive -> IO a -> IO a
withBusStateLock root mode action = do
  createDirectoryIfMissing True root
  go (20_000 :: Int)
  where
    lockPath = busStatePath root <.> "lock"
    go 0 =
      ioError
        ( userError
            ("FreeAgent.Bus.State: could not acquire " <> lockPath <> " within 10s; lock holder stuck?")
        )
    go n = do
      result <- withTryFileLock lockPath mode (\_lock -> action)
      case result of
        Just value -> pure value
        Nothing -> threadDelay 500 >> go (n - 1)

encodeBusState :: BusState -> Text
encodeBusState state =
  TE.decodeUtf8 . encodeJson $
    JObject
      [ ("names", encodeTexts (Set.toList (busNames state))),
        ( "agents",
          JObject
            [ (agent, encodeTexts (Set.toList subscriptions))
            | (agent, subscriptions) <- Map.toList (busAgents state)
            ]
        ),
        ("cursors", encodeNaturals (busCursors state)),
        ("transactions", encodeNaturals (busTransactions state)),
        ("pids", JObject [(name, JNumber (fromIntegral pid)) | (name, pid) <- Map.toList (busPids state)]),
        ("retired", encodeTexts (Set.toList (busRetirements state))),
        ( "active",
          JObject
            [ (name, JArray (V.fromList (JNumber . fromIntegral <$> ids)))
            | (name, ids) <- Map.toList (busActiveBatches state)
            ]
        ),
        ("refresh", encodeRefreshPolicies state)
      ]

encodeRefreshPolicies :: BusState -> Json
encodeRefreshPolicies state =
  JObject
    [ ("default", maybe JNull encodeRefreshPolicy (busRefreshDefault state)),
      ( "agents",
        JObject
          [ (name, maybe JNull encodeRefreshPolicy policy)
          | (name, policy) <- Map.toList (busRefreshOverrides state)
          ]
      )
    ]

encodeRefreshPolicy :: RefreshPolicy -> Json
encodeRefreshPolicy policy =
  JObject
    [ ("tokens", JNumber (fromIntegral (policyTokens policy))),
      ("pre_reboot", encodeNullableText (policyPreReboot policy)),
      ("post_reboot", encodeNullableText (policyPostReboot policy))
    ]

encodeNullableText :: Maybe Text -> Json
encodeNullableText = maybe JNull JString

encodeTexts :: [Text] -> Json
encodeTexts values = JArray (V.fromList (JString <$> values))

encodeNaturals :: Map Text Natural -> Json
encodeNaturals values = JObject [(name, JNumber (fromIntegral value)) | (name, value) <- Map.toList values]

decodeBusState :: Text -> Either Text BusState
decodeBusState raw = do
  json <- either (Left . T.pack) Right (decodeJson (TE.encodeUtf8 raw))
  fields <- object "bus state" json
  names <- field "names" fields >>= texts "names"
  agentFields <- field "agents" fields >>= object "agents"
  agents <- Map.fromList <$> traverse decodeAgent agentFields
  cursors <- field "cursors" fields >>= decodeNaturals
  transactions <- field "transactions" fields >>= decodeNaturals
  pidFields <- field "pids" fields >>= object "pids"
  pids <- Map.fromList <$> traverse decodePid pidFields
  retired <- field "retired" fields >>= texts "retired"
  activeFields <- field "active" fields >>= object "active"
  active <- Map.fromList <$> traverse decodeActive activeFields
  (refreshDefault, refreshOverrides) <- decodeRefreshPolicies (lookup "refresh" fields)
  pure (BusState (Set.fromList names) agents cursors transactions pids (Set.fromList retired) active refreshDefault refreshOverrides)
  where
    decodeAgent (agent, json) = (,) agent . Set.fromList <$> texts "agent subscriptions" json
    decodePid (name, json) = (,) name . fromIntegral <$> natural json
    decodeActive (name, json) = do
      values <- array "active batch" json
      ids <- traverse natural values
      pure (name, ids)

decodeRefreshPolicies :: Maybe Json -> Either Text (Maybe RefreshPolicy, Map Text (Maybe RefreshPolicy))
decodeRefreshPolicies Nothing = Right (Nothing, Map.empty)
decodeRefreshPolicies (Just json) = do
  fields <- object "refresh policies" json
  defaultPolicy <- field "default" fields >>= decodeNullablePolicy
  agentFields <- field "agents" fields >>= object "refresh policy agents"
  overrides <- Map.fromList <$> traverse (\(name, value) -> (,) name <$> decodeNullablePolicy value) agentFields
  pure (defaultPolicy, overrides)

decodeNullablePolicy :: Json -> Either Text (Maybe RefreshPolicy)
decodeNullablePolicy JNull = Right Nothing
decodeNullablePolicy value = Just <$> decodeRefreshPolicy value

decodeRefreshPolicy :: Json -> Either Text RefreshPolicy
decodeRefreshPolicy json = do
  fields <- object "refresh policy" json
  tokens <- field "tokens" fields >>= refreshTokens
  pre <- field "pre_reboot" fields >>= decodeNullableText
  post <- field "post_reboot" fields >>= decodeNullableText
  pure (RefreshPolicy tokens pre post)

refreshTokens :: Json -> Either Text Int
refreshTokens (JNumber value) = case toBoundedInteger value of
  Just tokens | tokens >= 0 -> Right tokens
  _ -> Left "refresh tokens must be a non-negative integer"
refreshTokens _ = Left "refresh tokens must be a non-negative integer"

decodeNullableText :: Json -> Either Text (Maybe Text)
decodeNullableText JNull = Right Nothing
decodeNullableText value = Just <$> textValue value

decodeNaturals :: Json -> Either Text (Map Text Natural)
decodeNaturals json = do
  fields <- object "natural map" json
  Map.fromList <$> traverse (\(name, value) -> (,) name <$> natural value) fields

natural :: Json -> Either Text Natural
natural (JNumber value) = case floatingOrInteger @Double @Integer value of
  Right integer | integer >= 0 -> Right (fromIntegral integer)
  _ -> Left "expected a non-negative integer"
natural _ = Left "expected a non-negative integer"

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

field :: Text -> [(Text, Json)] -> Either Text Json
field name = maybe (Left ("missing " <> name)) Right . lookup name
