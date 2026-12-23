{-# LANGUAGE OverloadedStrings #-}

-- | Token usage for Hermes sessions and one-shot usage files.
--
-- Pure meter/sample calculations are separated from effect loader legs:
-- session id reads, native DSH log discovery/reads, and Hermes session export
-- are named legs in 'UsageLegs'; 'dshSessionMeter', 'hermesSessionMeter' and
-- 'usageIdentityMeter' are canonical transitions shared by scripted pure
-- interpretations and the production 'ioUsageLegs'. ACP @usage_update@ frames
-- are occupancy only and are never interpreted as the exact refresh meter;
-- missing native evidence fails closed.
module FreeAgent.Backend.Usage
  ( promptTokensFromExport,
    readHermesUsage,
    UsageIdentity (..),
    UsageTotal (..),
    MeterSample (..),
    UsageLegs (..),
    ioUsageLegs,
    hermesExportSample,
    dshLogSample,
    dshSessionMeter,
    hermesSessionMeter,
    usageIdentityMeter,
    usageIdentityFromFile,
    usageShares,
    renderUsageIdentity,
    readUsageIdentity,
    DshAttemptUsage (..),
    parseDshSessionLog,
    latestDshPromptTokens,
    findDshSessionLog,
    readDshSessionLog,
    readDshSessionUsage,
  )
where

import Circuit.Parser.Json (Json (..), decodeJson)
import Control.Applicative ((<|>))
import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar)
import Control.Exception (IOException, try)
import Data.ByteString qualified as BS
import Data.Kind (Type)
import Data.List (find, isSuffixOf, sort)
import Data.Maybe (fromMaybe, isJust)
import Data.Scientific (toBoundedInteger)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (encodeUtf8, decodeUtf8With)
import Data.Text.Encoding.Error (lenientDecode)
import Data.Vector qualified as V
import System.Directory (doesDirectoryExist, doesFileExist, listDirectory)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Process (proc, createProcess, CreateProcess (..), StdStream (CreatePipe, NoStream), waitForProcess)
import Text.Printf (printf)

-- | One meter sample: the session identity carried by the source plus the
-- exact latest-prompt token count. The sample is the explicit state handed
-- across pure and production meter transitions.
data MeterSample = MeterSample
  { meterSession :: !Text,
    meterPromptTokens :: !Int
  }
  deriving (Eq, Show)

-- | Named effect legs for usage loaders. The transitions own validation,
-- ordering, parsing and fail-closed policy; implementations supply only the
-- filesystem or process operations.
data UsageLegs (m :: Type -> Type) = UsageLegs
  { meterReadSessionFile :: Text -> FilePath -> m (Either Text Text),
    meterListDshLogs :: FilePath -> Text -> m (Either Text [FilePath]),
    meterReadDshLog :: FilePath -> m (Either Text Text),
    meterRunHermesExport :: Text -> m (Either Text Text),
    meterReadUsageReport :: FilePath -> m (Either Text Text)
  }

-- | Extract the latest prompt size, never cumulative session input.
--
-- >>> promptTokensFromExport "{\"model_config\":{\"_usage_anchor\":{\"prompt_tokens\":24111}},\"input_tokens\":18735}"
-- Right 24111
-- >>> promptTokensFromExport "{\"model_config\":\"{\\\"_usage_anchor\\\":{\\\"prompt_tokens\\\":24111}}\"}"
-- Right 24111
-- >>> promptTokensFromExport "{\"input_tokens\":18735}"
-- Left "Hermes export has no integral model_config._usage_anchor.prompt_tokens"
promptTokensFromExport :: Text -> Either Text Int
promptTokensFromExport raw = do
  line <- maybe (Left "Hermes session export was empty") Right (find (not . T.null . T.strip) (T.lines raw))
  doc <- either (Left . T.pack) Right (decodeJson (encodeUtf8 line))
  config <- nested "model_config" doc
  anchor <- nested "_usage_anchor" config
  case field "prompt_tokens" anchor of
    Just (JNumber n) -> maybe (Left invalid) Right (toBoundedInteger n)
    _ -> Left invalid
  where
    invalid = "Hermes export has no integral model_config._usage_anchor.prompt_tokens"
    nested key doc = case field key doc of
      Just obj@(JObject _) -> Right obj
      Just (JString encoded) -> either (Left . T.pack) Right (decodeJson (encodeUtf8 encoded))
      _ -> Left invalid

-- | Pure Hermes export sample: trimmed session identity plus the exact anchor.
hermesExportSample :: Text -> Text -> Either Text MeterSample
hermesExportSample session raw = MeterSample session <$> promptTokensFromExport raw

-- | One exact model-attempt usage sampled from a DSH native session log.
-- Counts are disjoint: prompt tokens are uncached input plus cache read/write.
data DshAttemptUsage = DshAttemptUsage
  { dshAttemptSeq :: Maybe Int,
    dshAttemptTurn :: Maybe Int,
    dshAttemptStep :: Maybe Int,
    dshAttemptPromptTokens :: Int,
    dshAttemptInputTokens :: Int,
    dshAttemptCacheReadTokens :: Int,
    dshAttemptCacheWriteTokens :: Int,
    dshAttemptOutputTokens :: Int,
    dshAttemptReasoningTokens :: Maybe Int
  }
  deriving (Eq, Show)

-- | Parse DSH native session JSONL events into exact per-attempt usage.
-- Mirrors DSH token-meter semantics: an @assistant/message@ sample replaces
-- its stream usage; otherwise the last @usage@ stream chunk is used.
-- Malformed events or usage fail closed.
parseDshSessionLog :: Text -> Either Text [DshAttemptUsage]
parseDshSessionLog raw = concat <$> traverse parseLine (zip [1 ..] (T.lines raw))
  where
    parseLine (lineNo, line)
      | T.null (T.strip line) = Right []
      | otherwise = do
          json <- either (Left . (\e -> "DSH session log line " <> tshow lineNo <> ": " <> T.pack e)) Right (decodeJson (encodeUtf8 line))
          eventUsage lineNo json

eventUsage :: Int -> Json -> Either Text [DshAttemptUsage]
eventUsage lineNo (JObject fields) = case lookup "type" fields of
  Just (JString eventType)
    | eventType == "assistant/message" || eventType == "assistant/attempt" -> do
        dataFields <- case lookup "data" fields of
          Just (JObject value) -> Right value
          _ -> Left ("DSH session log line " <> tshow lineNo <> ": missing event data")
        mUsage <-
          if eventType == "assistant/message" && isJust (lookup "usage" dataFields)
            then Right (lookup "usage" dataFields)
            else do
              stream <- maybe (Right (JArray V.empty)) Right (lookup "stream" dataFields)
              streamUsage lineNo stream
        case mUsage of
          Nothing -> Right []
          Just usageJson -> do
            usage <- parseAttemptUsage lineNo usageJson
            pure [usage {dshAttemptSeq = jsonIntMaybe "seq" fields, dshAttemptTurn = jsonIntMaybe "turn" dataFields, dshAttemptStep = jsonIntMaybe "step" dataFields}]
  _ -> Right []
eventUsage _ _ = Right []

streamUsage :: Int -> Json -> Either Text (Maybe Json)
streamUsage lineNo (JArray items) = lastUsage (V.toList items) Nothing
  where
    lastUsage [] acc = Right acc
    lastUsage (record : rest) acc = do
      mUsage <- itemUsage record
      lastUsage rest (mUsage <|> acc)
    itemUsage (JObject fields) = case lookup "chunk" fields of
      Just (JObject chunkFields) | lookup "type" chunkFields == Just (JString "usage") ->
        case lookup "usage" chunkFields of
          Just usage -> Right (Just usage)
          Nothing -> Left ("DSH session log line " <> tshow lineNo <> ": usage chunk lacks usage")
      _ -> case (lookup "type" fields, lookup "usage" fields) of
        (Just (JString "usage"), Just usage) -> Right (Just usage)
        _ -> Right Nothing
    itemUsage _ = Right Nothing
streamUsage lineNo _ = Left ("DSH session log line " <> tshow lineNo <> ": stream is not an array")

parseAttemptUsage :: Int -> Json -> Either Text DshAttemptUsage
parseAttemptUsage lineNo (JObject fields) = do
  input <- reqCount "inputTokens" fields
  output <- reqCount "outputTokens" fields
  cacheRead <- optCount "cacheReadTokens" fields
  cacheWrite <- optCount "cacheWriteTokens" fields
  reasoning <- optMaybeCount "reasoningTokens" fields
  let prompt = input + cacheRead + cacheWrite
  pure
    DshAttemptUsage
      { dshAttemptSeq = Nothing,
        dshAttemptTurn = Nothing,
        dshAttemptStep = Nothing,
        dshAttemptPromptTokens = prompt,
        dshAttemptInputTokens = input,
        dshAttemptCacheReadTokens = cacheRead,
        dshAttemptCacheWriteTokens = cacheWrite,
        dshAttemptOutputTokens = output,
        dshAttemptReasoningTokens = reasoning
      }
  where
    reqCount key source = case lookup key source of
      Just value -> countAt key value
      Nothing -> Left (prefix <> "usage lacks " <> key)
    optCount key source = fromMaybe 0 <$> optMaybeCount key source
    optMaybeCount key source = case lookup key source of
      Nothing -> Right Nothing
      Just value -> Just <$> countAt key value
    countAt key (JNumber n) = case toBoundedInteger n of
      Just value | value >= 0 -> Right value
      _ -> Left (prefix <> "usage field " <> key <> " is not a non-negative integer")
    countAt key _ = Left (prefix <> "usage field " <> key <> " is not a non-negative integer")
    prefix = "DSH session log line " <> tshow lineNo <> ": "
parseAttemptUsage lineNo _ = Left ("DSH session log line " <> tshow lineNo <> ": usage is not an object")

jsonIntMaybe :: Text -> [(Text, Json)] -> Maybe Int
jsonIntMaybe key fields = case lookup key fields of
  Just (JNumber n) -> toBoundedInteger n
  _ -> Nothing

-- | The latest exact prompt size from parsed DSH attempts; prompt side is
-- uncached input plus cache read/write, never output or occupancy.
latestDshPromptTokens :: [DshAttemptUsage] -> Maybe Int
latestDshPromptTokens attempts = dshAttemptPromptTokens <$> lastMaybe attempts
  where
    lastMaybe [] = Nothing
    lastMaybe xs = Just (last xs)

-- | Pure DSH log sample: parse attempts, take the latest exact prompt count,
-- and fail closed when a log has no assistant usage evidence.
dshLogSample :: Text -> FilePath -> Text -> Either Text MeterSample
dshLogSample session path raw = do
  attempts <- parseDshSessionLog raw
  tokens <-
    maybe
      (Left ("DSH session log has no exact assistant usage: " <> T.pack path))
      Right
      (latestDshPromptTokens attempts)
  pure (MeterSample session tokens)

-- | Select the first located native log in sorted-workspace order, or fail
-- closed with the missing-evidence diagnostic.
selectDshLog :: FilePath -> Text -> [FilePath] -> Either Text FilePath
selectDshLog dshHome session candidates =
  case candidates of
    [] -> Left ("No native DSH session log for session " <> session <> " under " <> T.pack dshHome)
    (path : _) -> Right path

-- | Canonical scripted/production DSH meter transition.
dshSessionMeter ::
  (Monad m) =>
  UsageLegs m ->
  FilePath ->
  FilePath ->
  m (Either Text MeterSample)
dshSessionMeter legs dshHome sessionFile = do
  rawSid <- meterReadSessionFile legs "DSH session" sessionFile
  case rawSid of
    Left err -> pure (Left err)
    Right raw ->
      let session = T.strip raw
       in if T.null session
            then pure (Left ("DSH session file is empty: " <> T.pack sessionFile))
            else do
              located <- meterListDshLogs legs dshHome session
              case located >>= selectDshLog dshHome session of
                Left err -> pure (Left err)
                Right path -> do
                  content <- meterReadDshLog legs path
                  pure (content >>= dshLogSample session path)

-- | Canonical scripted/production Hermes meter transition.
hermesSessionMeter ::
  (Monad m) =>
  UsageLegs m ->
  FilePath ->
  m (Either Text MeterSample)
hermesSessionMeter legs sessionFile = do
  rawSid <- meterReadSessionFile legs "Hermes session" sessionFile
  case rawSid of
    Left err -> pure (Left err)
    Right raw ->
      let session = T.strip raw
       in if T.null session
            then pure (Left ("Hermes session file is empty: " <> T.pack sessionFile))
            else do
              exported <- meterRunHermesExport legs session
              pure (exported >>= hermesExportSample session)

-- | Locate the native session log for a session under @DSH_HOME@.
findDshSessionLog :: FilePath -> Text -> IO (Either Text FilePath)
findDshSessionLog dshHome session = do
  located <- meterListDshLogs ioUsageLegs dshHome session
  pure (located >>= selectDshLog dshHome session)

-- | Read a DSH native session log, decompressing @.zstd@ with the local codec.
readDshSessionLog :: FilePath -> IO (Either Text Text)
readDshSessionLog = meterReadDshLog ioUsageLegs

-- | Read exact latest-prompt tokens for a DSH session id file under @DSH_HOME@.
readDshSessionUsage :: FilePath -> FilePath -> IO (Either Text (Text, Int))
readDshSessionUsage dshHome sessionFile = do
  sample <- dshSessionMeter ioUsageLegs dshHome sessionFile
  pure (samplePair <$> sample)

-- | Read a Hermes session id file and measure its latest prompt tokens.
readHermesUsage :: FilePath -> IO (Either Text (Text, Int))
readHermesUsage sessionFile = do
  sample <- hermesSessionMeter ioUsageLegs sessionFile
  pure (samplePair <$> sample)

samplePair :: MeterSample -> (Text, Int)
samplePair (MeterSample session tokens) = (session, tokens)

-- | Production effect legs. These contain only filesystem/process primitives
-- and their I/O error wording; validation, selection and fail-closed policy
-- live in the transitions above.
ioUsageLegs :: UsageLegs IO
ioUsageLegs =
  UsageLegs
    { meterReadSessionFile = readSessionFileIO,
      meterListDshLogs = listDshLogsIO,
      meterReadDshLog = readDshLogIO,
      meterRunHermesExport = runHermesExportIO,
      meterReadUsageReport = readUsageReportIO
    }

readSessionFileIO :: Text -> FilePath -> IO (Either Text Text)
readSessionFileIO label path = do
  result <- try (readFileUtf8 path) :: IO (Either IOException Text)
  pure $
    case result of
      Left err -> Left ("Could not read " <> label <> " file " <> T.pack path <> ": " <> T.pack (show err))
      Right raw -> Right raw

listDshLogsIO :: FilePath -> Text -> IO (Either Text [FilePath])
listDshLogsIO dshHome session = do
  let sessionsDir = dshHome </> "sessions"
  exists <- doesDirectoryExist sessionsDir
  if not exists
    then pure (Left ("DSH sessions directory not found: " <> T.pack sessionsDir))
    else do
      listed <- try @IOException (listDirectory sessionsDir)
      case listed of
        Left err -> pure (Left ("Could not list DSH sessions directory " <> T.pack sessionsDir <> ": " <> T.pack (show err)))
        Right workspaces -> search (sort workspaces) []
  where
    search [] found = pure (Right found)
    search (workspace : rest) found = do
      isDir <- doesDirectoryExist (dshHome </> "sessions" </> workspace)
      if not isDir
        then search rest found
        else do
          let sidDir = dshHome </> "sessions" </> workspace </> T.unpack session
          zstd <- doesFileExist (sidDir </> "session.v4.jsonl.zstd")
          plain <- doesFileExist (sidDir </> "session.v4.jsonl")
          let nextFound
                | zstd = found <> [sidDir </> "session.v4.jsonl.zstd"]
                | plain = found <> [sidDir </> "session.v4.jsonl"]
                | otherwise = found
          search rest nextFound

readDshLogIO :: FilePath -> IO (Either Text Text)
readDshLogIO path
  | ".zstd" `isSuffixOf` path = do
      result <- readProcessText (proc "zstd" ["-dc", path])
      pure $ case result of
        Left err -> Left ("Could not decompress DSH session log " <> T.pack path <> ": " <> T.pack (show err))
        Right (ExitFailure code, out, err) ->
          Left ("zstd exited " <> T.pack (show code) <> " for " <> T.pack path <> ": " <> T.takeEnd 200 (out <> err))
        Right (ExitSuccess, out, _) -> Right out
  | otherwise = do
      result <- try @IOException (readFileUtf8 path)
      pure $ case result of
        Left err -> Left ("Could not read DSH session log " <> T.pack path <> ": " <> T.pack (show err))
        Right text -> Right text

-- | Run a child and decode both pipes as UTF-8, whatever the process locale is.
--
-- The locale-aware readers (@readCreateProcessWithExitCode@ and friends) decode
-- a child's output with the process's encoding. On a build box started from a
-- shell without a UTF-8 locale that is ASCII, so a Hermes session export — JSONL
-- full of prose — fails to decode on its first non-ASCII byte and the meter
-- reports "refresh usage unavailable" instead of a token count. Decode the bytes
-- here and the seat's locale stops mattering. Both pipes are drained
-- concurrently so a child that fills its error buffer cannot deadlock us.
-- | Read a whole file as UTF-8, whatever the process locale is. The same reason
-- as 'readProcessText': these files carry prose, and a locale-aware read on an
-- ASCII box turns a valid row into a decode error.
readFileUtf8 :: FilePath -> IO Text
readFileUtf8 path = decodeUtf8With lenientDecode <$> BS.readFile path

readProcessText :: CreateProcess -> IO (Either IOException (ExitCode, Text, Text))
readProcessText cp = try @IOException $ do
  (_, mout, merr, ph) <-
    createProcess cp {std_in = NoStream, std_out = CreatePipe, std_err = CreatePipe}
  let drain mh = maybe (pure BS.empty) BS.hGetContents mh
  errVar <- newEmptyMVar
  _ <- forkIO $ do
    e <- try @IOException (drain merr)
    putMVar errVar (either (const BS.empty) id e)
  out <- drain mout
  err <- takeMVar errVar
  code <- waitForProcess ph
  pure (code, decodeUtf8With lenientDecode out, decodeUtf8With lenientDecode err)

runHermesExportIO :: Text -> IO (Either Text Text)
runHermesExportIO session = do
  result <-
    readProcessText (proc "hermes" ["sessions", "export", "--session-id", T.unpack session, "--format", "jsonl", "-"])
  pure $ case result of
    Left err -> Left ("Could not run Hermes session export: " <> T.pack (show err))
    Right (ExitFailure code, out, err) ->
      Left ("Hermes session export exited " <> T.pack (show code) <> ": " <> T.takeEnd 200 (out <> err))
    Right (ExitSuccess, out, _) -> Right out

readUsageReportIO :: FilePath -> IO (Either Text Text)
readUsageReportIO path = do
  result <- try (readFileUtf8 path) :: IO (Either IOException Text)
  pure $ case result of
    Left err -> Left ("Could not read Hermes usage file " <> T.pack path <> ": " <> T.pack (show err))
    Right raw -> Right raw

-- | A request/token total from a Hermes usage report.
data UsageTotal = UsageTotal
  { utRequests :: !Int,
    utTokens :: !Int
  }
  deriving (Eq, Show)

-- | The main-loop cost identity in a completed Hermes one-shot report.
-- C is cache-read traffic, F is fresh input plus cache creation, and O is
-- output. Auxiliary and grand totals remain separate from the main identity.
data UsageIdentity = UsageIdentity
  { uiSession :: !Text,
    uiModel :: !Text,
    uiProvider :: !Text,
    uiRequests :: !Int,
    uiC :: !Int,
    uiF :: !Int,
    uiO :: !Int,
    uiMass :: !Int,
    uiAuxiliary :: !(Maybe UsageTotal),
    uiIncluding :: !(Maybe UsageTotal)
  }
  deriving (Eq, Show)

-- | Decode a completed Hermes @-z --usage-file@ report. The report's
-- @input_tokens@ is total prompt traffic on this path, so F is input minus
-- cache reads and includes cache creation. The @total_tokens@ equality
-- rejects a different accounting dialect rather than guessing at it.
usageIdentityFromFile :: Text -> Either Text UsageIdentity
usageIdentityFromFile raw = do
  doc <- either (Left . T.pack) Right (decodeJson (encodeUtf8 raw))
  failed <- optionalBool "failed" doc
  if failed
    then Left ("Hermes usage file records a failed run" <> maybe "" (" · " <>) (textField "failure" doc))
    else pure ()
  completed <- requiredBool "completed" doc
  if completed then pure () else Left "Hermes usage file records an incomplete run"
  session <- requiredText "session_id" doc
  model <- requiredText "model" doc
  requests <- requiredCount "api_calls" doc
  input <- requiredCount "input_tokens" doc
  output <- requiredCount "output_tokens" doc
  cacheRead <- requiredCount "cache_read_tokens" doc
  cacheWrite <- requiredCount "cache_write_tokens" doc
  total <- requiredCount "total_tokens" doc
  if input < cacheRead + cacheWrite
    then Left "Hermes usage file has cache traffic larger than total input"
    else pure ()
  if total /= input + output
    then Left "Hermes usage file is not total-prompt accounting: total_tokens /= input_tokens + output_tokens"
    else pure ()
  auxiliary <- optionalTotal "auxiliary" doc
  including <- optionalTotal "total_including_auxiliary" doc
  pure
    UsageIdentity
      { uiSession = session,
        uiModel = model,
        uiProvider = fromMaybe "unknown" (textField "provider" doc),
        uiRequests = requests,
        uiC = cacheRead,
        uiF = input - cacheRead,
        uiO = output,
        uiMass = total,
        uiAuxiliary = auxiliary,
        uiIncluding = including
      }

-- | C, F, and O percentages of main-loop mass.
usageShares :: UsageIdentity -> (Double, Double, Double)
usageShares u = (share (uiC u), share (uiF u), share (uiO u))
  where
    share n
      | uiMass u == 0 = 0
      | otherwise = 100 * fromIntegral n / fromIntegral (uiMass u)

-- | Render the proven aggregate and name the context history the source does
-- not carry. A yellow verdict marks a complete cost read with those history
-- fields unavailable.
renderUsageIdentity :: UsageIdentity -> Text
renderUsageIdentity u =
  T.unlines
    ( [ "🟡 session=" <> uiSession u <> " model=" <> uiModel u <> " provider=" <> uiProvider u,
        "main requests=" <> tshow (uiRequests u) <> " C=" <> tshow (uiC u) <> " F=" <> tshow (uiF u) <> " O=" <> tshow (uiO u) <> " mass=" <> tshow (uiMass u),
        "shares C=" <> pct c <> " F=" <> pct f <> " O=" <> pct o,
        "ctx0=unavailable · recent carried injections=unavailable · compaction segments=unavailable — usage-file has run totals, no per-request context series"
      ]
        <> maybe [] (pure . renderTotal "auxiliary") (uiAuxiliary u)
        <> maybe [] (pure . renderTotal "including auxiliary") (uiIncluding u)
    )
  where
    (c, f, o) = usageShares u
    pct = T.pack . printf "%.2f%%"
    renderTotal label t = label <> " requests=" <> tshow (utRequests t) <> " tokens=" <> tshow (utTokens t)

-- | Canonical scripted/production Hermes usage report transition.
usageIdentityMeter ::
  (Monad m) =>
  UsageLegs m ->
  FilePath ->
  m (Either Text UsageIdentity)
usageIdentityMeter legs path = do
  report <- meterReadUsageReport legs path
  pure (report >>= usageIdentityFromFile)

-- | Read a Hermes one-shot usage report from disk.
readUsageIdentity :: FilePath -> IO (Either Text UsageIdentity)
readUsageIdentity = usageIdentityMeter ioUsageLegs

field :: Text -> Json -> Maybe Json
field key (JObject fields) = lookup key fields
field _ _ = Nothing

textField :: Text -> Json -> Maybe Text
textField key doc = case field key doc of
  Just (JString value) -> Just value
  _ -> Nothing

requiredText :: Text -> Json -> Either Text Text
requiredText key doc = maybe (Left ("Hermes usage file lacks text field " <> key)) Right (textField key doc)

requiredCount :: Text -> Json -> Either Text Int
requiredCount key doc = case field key doc of
  Just (JNumber n) -> case toBoundedInteger n of
    Just value
      | value >= 0 -> Right value
      | otherwise -> Left ("Hermes usage file has negative count " <> key)
    Nothing -> Left ("Hermes usage file lacks integral count " <> key)
  _ -> Left ("Hermes usage file lacks integral count " <> key)

requiredBool :: Text -> Json -> Either Text Bool
requiredBool key doc = case field key doc of
  Just (JBool value) -> Right value
  _ -> Left ("Hermes usage file lacks boolean field " <> key)

optionalBool :: Text -> Json -> Either Text Bool
optionalBool key doc = case field key doc of
  Nothing -> Right False
  Just (JBool value) -> Right value
  _ -> Left ("Hermes usage file has non-boolean field " <> key)

optionalTotal :: Text -> Json -> Either Text (Maybe UsageTotal)
optionalTotal key doc = case field key doc of
  Nothing -> Right Nothing
  Just obj -> Just <$> (UsageTotal <$> requiredCount "api_calls" obj <*> requiredCount "total_tokens" obj)

tshow :: (Show a) => a -> Text
tshow = T.pack . show
