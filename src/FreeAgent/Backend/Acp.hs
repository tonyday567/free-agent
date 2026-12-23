{-# LANGUAGE OverloadedStrings #-}

-- | ACP (Agent Client Protocol) JSON-RPC 2.0 NDJSON client over
-- 'FreeAgent.Backend.StdPorts' ends.
--
-- The wire: one JSON object per line on the child's stdout (no
-- Content-Length headers); stdin takes the same framing; stderr is
-- diagnostics, not protocol.  Requests are id-correlated; notifications
-- carry no id; kimi also issues reverse-RPC requests (with an id) that the
-- client must answer.
--
-- Ground truth is the leg-1 probe (@~\/lab\/acp-probe\/report.md@,
-- kimi acp v0.33.0):
--
--   * @session\/set_mode@ hangs — mode is switched with
--     @session\/set_config_option {configId: "mode", value: "auto"}@.
--   * @session\/request_permission@ responses are broken in kimi 0.33.0;
--     in @auto@ mode file I\/O arrives as @fs\/*@ reverse-RPCs instead.
--   * @fs\/*@ params carry @uri@ (with a @file:\/\/\/\/@ prefix), not the
--     spec's @path@ — both are accepted here.
--
-- Requests travel through the shared stdin 'commit' port of
-- 'FreeAgent.Backend.StdPorts'; replies are line-framed blocking reads from the
-- stdout queue.
module FreeAgent.Backend.Acp
  ( -- * Configuration and backend profile
    AcpConfig (..),
    defaultAcpConfig,
    AcpProfile (..),
    AcpSettlement (..),
    AcpTurnPolicy (..),
    kimiAcpProfile,
    dshAcpProfile,
    AcpSelection (..),
    emptyAcpSelection,
    AcpRoute (..),
    acpRouteValue,
    acpAdvertisedRoute,
    AcpSelectionStep (..),
    acpSelectionSteps,
    acpCheckSelectionOption,
    acpVerifySelectionResponse,
    AcpSelectionLegs (..),
    acpApplySelectionWith,

    -- * Client
    AcpClient (..),
    openAcp,
    closeAcp,

    -- * Session configuration
    AcpConfigOption (..),
    AcpSessionInfo (..),
    parseAcpConfigOptions,
    acpConfigOptionsFromResponse,
    acpApplySelection,

    -- * Wire frames
    Frame (..),
    classifyFrame,
    jsonToInt,
    acpRequestJson,
    acpResultJson,
    acpErrorJson,
    acpCancelJson,
    AcpReversePlan (..),
    acpReversePlan,

    -- * Session updates
    Update (..),
    parseUpdate,
    frameUpdate,

    -- * Client request exchange
    AcpExchangeLegs (..),
    AcpRequestState (..),
    AcpFrameResult (..),
    acpRequestDeadline,
    acpRequestFrame,
    acpRequestOnSendWith,
    acpRequestOnSendUsing,

    -- * Requests
    acpSendValue,
    acpReadFrame,
    acpRequest,
    acpInitialize,
    acpNewSession,
    acpNewSessionInfo,
    acpResumeSession,
    acpResumeSessionInfo,
    acpCloseSession,
    acpSetConfigOption,
    acpCancel,
    acpPrompt,
    acpPromptWithResponse,
    acpPromptWithResponseOnSend,
    PromptResult (..),
    promptResult,

    -- * Prompt body
    SessionId,
    DshBody,
    DshBodyTyped (..),
    dshBodyTyped,
    DshAct (..),
    DshChannel (..),
    AcpPhase (..),
    AcpEmission (..),
    AcpProtocolError (..),
    renderAcpProtocolError,
    AcpClientLease (..),
    DshLegs (..),
    dshPromptLegs,
    dshLiveChannel,
    acquireDshHandle,
    releaseDshHandle,
    openDshChannel,
    closeDshChannel,
    dshResponseMatches,
    dshReverseRequest,
    dshCommit,
    dshEmit,
    dshBody,
    acpPromptWithResponseOnSendTyped,
  )
where

import Circuit.Category (K (..))
import Circuit.Channel (Body, Channel (Channel), commit, emit)
import Circuit.Parser.Json (Json (..), decodeJson, encodeJson)
import Circuit.Syntax (eval)
import Circuit.Tensor (Const (..))
import Control.Exception (SomeException, bracket, try)
import Control.Monad (forM_, void, (>=>))
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.List (find)
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Scientific (toBoundedInteger)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import Data.Text.IO qualified as TIO
import Data.Time (UTCTime, addUTCTime, diffUTCTime, getCurrentTime)
import Data.Vector qualified as V
import FreeAgent.Backend.StdPorts
  ( ProcConfig (..),
    StdPorts (..),
    lineMarks,
    openStdPorts,
  )
import FreeAgent.Backend.StdPorts qualified as Ports
import System.Directory (createDirectoryIfMissing)
import System.Environment (getEnvironment)
import System.FilePath (takeDirectory)
import System.IO (IOMode (AppendMode, WriteMode), hSetEncoding, utf8, withFile)
import System.Timeout (timeout)
import Prelude hiding (read)

-- ---------------------------------------------------------------------------
-- Configuration
-- ---------------------------------------------------------------------------

-- | How a backend profile settles a prompt after the correlated response.
data AcpSettlement
  = -- | DSH settles on the correlated response after ordered updates.
    AcpOrdered
  | -- | Kimi keeps draining trailing updates for the given microseconds.
    AcpDrain Int
  deriving (Eq, Show)

-- | Pure prompt-turn policy: prompt deadline window and post-response
-- settlement. One owner for policy; 'DshLegs' carries only effect actions.
data AcpTurnPolicy = AcpTurnPolicy
  { -- | Prompt response deadline in microseconds.
    acpTurnMicros :: Int,
    -- | Post-response update settlement.
    acpTurnSettlement :: AcpSettlement
  }
  deriving (Eq, Show)

-- | Small backend-profile record separating ACP protocol core from quirks.
data AcpProfile = AcpProfile
  { -- | Profile name for diagnostics.
    acpProfileName :: Text,
    -- | Answer @fs/read_text_file@ and @fs/write_text_file@ reverse RPCs.
    acpProfileReverseFs :: Bool,
    -- | Answer @session/request_permission@ with the Kimi workaround shape.
    acpProfilePermissionFallback :: Bool,
    -- | Post-response update settlement policy.
    acpProfileSettlement :: AcpSettlement,
    -- | Explicitly close the server session before closing the child.
    acpProfileCloseSession :: Bool,
    -- | Stream incremental Backend events and support cancellation.
    acpProfileIncremental :: Bool
  }
  deriving (Eq, Show)

-- | Kimi ACP compatibility quirks: reverse filesystem, permission fallback,
-- and the 500 ms post-response drain for trailing updates.
kimiAcpProfile :: AcpProfile
kimiAcpProfile =
  AcpProfile
    { acpProfileName = "kimi",
      acpProfileReverseFs = True,
      acpProfilePermissionFallback = True,
      acpProfileSettlement = AcpDrain 500_000,
      acpProfileCloseSession = False,
      acpProfileIncremental = False
    }

-- | DSH ACP profile: ordered settlement without a post-response drain, no
-- Kimi reverse-filesystem or permission quirks, explicit session close, and
-- incremental cancellable delivery.
dshAcpProfile :: AcpProfile
dshAcpProfile =
  AcpProfile
    { acpProfileName = "dsh",
      acpProfileReverseFs = False,
      acpProfilePermissionFallback = False,
      acpProfileSettlement = AcpOrdered,
      acpProfileCloseSession = True,
      acpProfileIncremental = True
    }

-- | Explicit per-session route/model and reasoning selection. An explicit
-- provider/model pair must be complete; mismatches are rejected before prompt.
data AcpSelection = AcpSelection
  { acpSelectedProvider :: Maybe Text,
    acpSelectedModel :: Maybe Text,
    acpSelectedReasoningEffort :: Maybe Text
  }
  deriving (Eq, Show)

emptyAcpSelection :: AcpSelection
emptyAcpSelection = AcpSelection Nothing Nothing Nothing

-- | Opaque provider\/model route carried by the DSH @model@ config option.
data AcpRoute = AcpRoute
  { acpRouteProvider :: Text,
    acpRouteModel :: Text
  }
  deriving (Eq, Show)

-- | The DSH @model@ selector value: a JSON array encoded as a JSON string.
acpRouteValue :: AcpRoute -> Text
acpRouteValue route =
  decodeUtf8 (encodeJson (JArray (V.fromList [JString (acpRouteProvider route), JString (acpRouteModel route)])))

-- | What to spawn and where the plumbing lives.
data AcpConfig = AcpConfig
  { -- | The executable (default @"kimi"@).
    acpCommand :: FilePath,
    -- | argv (default @["acp"]@).
    acpArgs :: [String],
    -- | The child's working directory.  The ACP session cwd is pinned
    -- separately via @session/new@.
    acpWorkDir :: FilePath,
    -- | Environment overrides for the child, merged over the inherited
    -- environment so PATH and credentials remain available.
    acpEnv :: [(String, String)],
    -- | Optional raw-frame transcript (NDJSON, one @{ts,dir,raw}@ per line,
    -- @dir@ ∈ send\/recv), mirroring the python probe's transcript.
    acpTranscript :: Maybe FilePath,
    -- | Backend compatibility profile.
    acpProfile :: AcpProfile,
    -- | Explicit route/model and reasoning selection.
    acpSelection :: AcpSelection
  }
  deriving (Show, Eq)

-- | @kimi acp@ with the child working directory at @\/tmp\/free-agent-acp@.
defaultAcpConfig :: AcpConfig
defaultAcpConfig =
  AcpConfig
    { acpCommand = "kimi",
      acpArgs = ["acp"],
      acpWorkDir = "/tmp/free-agent-acp",
      acpEnv = [],
      acpTranscript = Nothing,
      acpProfile = kimiAcpProfile,
      acpSelection = emptyAcpSelection
    }

-- ---------------------------------------------------------------------------
-- Session configuration options
-- ---------------------------------------------------------------------------

-- | One advertised ACP session configuration option, retaining the opaque
-- current value and the flattened advertised option values.
data AcpConfigOption = AcpConfigOption
  { acpOptionId :: Text,
    acpOptionName :: Maybe Text,
    acpOptionCategory :: Maybe Text,
    acpOptionCurrent :: Maybe Json,
    acpOptionValues :: [Json]
  }
  deriving (Eq, Show)

-- | Advertised session identity and configuration options.
data AcpSessionInfo = AcpSessionInfo
  { acpSessionInfoId :: SessionId,
    acpSessionInfoConfig :: [AcpConfigOption]
  }
  deriving (Eq, Show)

-- | Parse a @configOptions@ JSON array.
parseAcpConfigOptions :: Json -> [AcpConfigOption]
parseAcpConfigOptions (JArray items) = mapMaybe parseOption (V.toList items)
  where
    parseOption (JObject fields) = do
      cid <- lookup "id" fields >>= jsonTextValue
      pure
        AcpConfigOption
          { acpOptionId = cid,
            acpOptionName = lookup "name" fields >>= jsonTextValue,
            acpOptionCategory = lookup "category" fields >>= jsonTextValue,
            acpOptionCurrent = lookup "currentValue" fields,
            acpOptionValues = maybe [] collectValues (lookup "options" fields)
          }
    parseOption _ = Nothing
    collectValues (JArray values) = concatMap collectValues (V.toList values)
    collectValues (JObject fields) =
      maybe [] pure (lookup "value" fields) <> maybe [] collectValues (lookup "options" fields)
    collectValues _ = []
parseAcpConfigOptions _ = []

jsonTextValue :: Json -> Maybe Text
jsonTextValue (JString text) = Just text
jsonTextValue _ = Nothing

-- | Extract advertised configuration options from a successful response.
acpConfigOptionsFromResponse :: Json -> [AcpConfigOption]
acpConfigOptionsFromResponse response =
  maybe [] parseAcpConfigOptions (resultOf response >>= objLookup "configOptions")

-- | The advertised provider\/model route from a @model@ option current value.
acpAdvertisedRoute :: [AcpConfigOption] -> Maybe AcpRoute
acpAdvertisedRoute options = do
  option <- find ((== "model") . acpOptionId) options
  current <- acpOptionCurrent option >>= jsonTextValue
  decoded <- either (const Nothing) Just (decodeJson (encodeUtf8 current))
  case decoded of
    JArray items -> case V.toList items of
      [JString provider, JString model] -> Just (AcpRoute provider model)
      _ -> Nothing
    _ -> Nothing

-- | One ordered configuration selection mutation.
data AcpSelectionStep = AcpSelectionStep
  { acpSelectionConfigId :: Text,
    acpSelectionValue :: Text
  }
  deriving (Eq, Show)

-- | Pure selection plan: validate completeness and order model then reasoning.
acpSelectionSteps :: AcpSelection -> Either Text [AcpSelectionStep]
acpSelectionSteps selection =
  case (acpSelectedProvider selection, acpSelectedModel selection) of
    (Nothing, Nothing) -> Right (reasoningSteps selection)
    (Just provider, Just model) ->
      Right (AcpSelectionStep "model" (acpRouteValue (AcpRoute provider model)) : reasoningSteps selection)
    _ -> Left "explicit route selection requires both provider and model"
  where
    reasoningSteps sel =
      maybe [] (\effort -> [AcpSelectionStep "reasoning_effort" effort]) (acpSelectedReasoningEffort sel)

-- | Pure pre-send advertisement check for one selection step.
acpCheckSelectionOption :: AcpSelectionStep -> [AcpConfigOption] -> Either Text ()
acpCheckSelectionOption (AcpSelectionStep configId wanted) currentOptions =
  case find ((== configId) . acpOptionId) currentOptions of
    Nothing -> Left ("ACP session did not advertise config option " <> configId)
    Just option
      | wanted `notElem` mapMaybe jsonTextValue (acpOptionValues option) ->
          Left
            ( "ACP selection mismatch: requested "
                <> configId
                <> " "
                <> wanted
                <> " is not advertised ("
                <> T.intercalate ", " (mapMaybe jsonTextValue (acpOptionValues option))
                <> ")"
            )
      | otherwise -> Right ()

-- | Pure post-response verification: the server must accept the option and
-- report the requested value as current.
acpVerifySelectionResponse :: AcpSelectionStep -> Maybe Json -> Either Text [AcpConfigOption]
acpVerifySelectionResponse (AcpSelectionStep configId wanted) response =
  case response >>= resultOf of
    Nothing ->
      Left
        ( "ACP selection mismatch: session/set_config_option "
            <> configId
            <> " was refused"
        )
    Just result -> case objLookup "configOptions" result of
      Nothing ->
        Left ("ACP selection mismatch: " <> configId <> " response carried no configOptions")
      Just optionsJson ->
        let nextOptions = parseAcpConfigOptions optionsJson
         in case find ((== configId) . acpOptionId) nextOptions >>= acpOptionCurrent of
              Just current
                | jsonTextValue current == Just wanted -> Right nextOptions
              _ ->
                Left
                  ( "ACP selection mismatch: session reported "
                      <> configId
                      <> " currentValue different from requested "
                      <> wanted
                  )

-- | Named selection effect leg: send one session/set_config_option and return
-- its response JSON.
newtype AcpSelectionLegs m = AcpSelectionLegs
  { acpSelectionSetOption :: SessionId -> Text -> Text -> m (Maybe Json)
  }

-- | Canonical selection runner: pure plan/check/verify transitions with one
-- send leg; stops before any prompt or later step on a mismatch.
acpApplySelectionWith ::
  (Monad m) =>
  AcpSelectionLegs m ->
  AcpSelection ->
  SessionId ->
  [AcpConfigOption] ->
  m (Either Text [AcpConfigOption])
acpApplySelectionWith legs selection sid options =
  case acpSelectionSteps selection of
    Left why -> pure (Left why)
    Right steps -> go options steps
  where
    go current [] = pure (Right current)
    go current (step : rest) = case acpCheckSelectionOption step current of
      Left why -> pure (Left why)
      Right () -> do
        response <- acpSelectionSetOption legs sid (acpSelectionConfigId step) (acpSelectionValue step)
        case acpVerifySelectionResponse step response of
          Left why -> pure (Left why)
          Right nextOptions -> go nextOptions rest

-- | Apply an explicit selection to advertised session options, rejecting
-- incomplete selections and mismatches before any prompt is sent.
acpApplySelection :: AcpClient -> Int -> SessionId -> [AcpConfigOption] -> IO (Either Text [AcpConfigOption])
acpApplySelection client micros sid options =
  acpApplySelectionWith
    ( AcpSelectionLegs
        { acpSelectionSetOption = \session configId wanted ->
            fst <$> acpSetConfigOption client micros session configId wanted
        }
    )
    (acpSelection (acpConfig client))
    sid
    options

-- ---------------------------------------------------------------------------
-- Client
-- ---------------------------------------------------------------------------

-- | A live ACP child process plus client-side protocol state.
data AcpClient = AcpClient
  { acpPorts :: StdPorts Text Text Text,
    acpConfig :: AcpConfig,
    -- | Next JSON-RPC request id (monotonic from 1).
    acpNextId :: IORef Int
  }

-- | Spawn the ACP child and open the protocol state.  Pipes all the way
-- down: no FIFO, no log files — stdout frames arrive line by line on the
-- blocking emit end.
openAcp :: AcpConfig -> IO AcpClient
openAcp cfg = do
  let wd = acpWorkDir cfg
  createDirectoryIfMissing True wd
  forM_ (acpTranscript cfg) $ createDirectoryIfMissing True . takeDirectory
  inherited <- getEnvironment
  let overridden = map fst (acpEnv cfg)
      childEnv =
        if null (acpEnv cfg)
          then Nothing
          else Just (acpEnv cfg <> filter ((`notElem` overridden) . fst) inherited)
      replCfg =
        ProcConfig
          { procCommand = acpCommand cfg,
            procArgs = acpArgs cfg,
            procWorkingDir = wd,
            procEnv = childEnv,
            procMarks = lineMarks,
            procMergeStderr = False
          }
  pp <- runK (eval (openStdPorts encodeUtf8 decodeUtf8 replCfg)) ()
  nref <- newIORef 1
  pure
    AcpClient
      { acpPorts = pp,
        acpConfig = cfg,
        acpNextId = nref
      }

-- | Terminate the child (kills the pumps, closes the pipes).
closeAcp :: AcpClient -> IO ()
closeAcp c = stdClose (acpPorts c)

-- ---------------------------------------------------------------------------
-- Transcript
-- ---------------------------------------------------------------------------

logFrame :: AcpClient -> Text -> Text -> IO ()
logFrame c dir raw =
  forM_ (acpTranscript (acpConfig c)) $ \fp -> do
    now <- getCurrentTime
    let line = decodeUtf8 (encodeJson (JObject [("ts", JString (T.pack (show now))), ("dir", JString dir), ("raw", JString raw)]))
    -- The transcript is a wire like the seat's own stdout: UTF-8, whatever
    -- locale the shell inherited. A locale-default handle turns any non-ASCII
    -- byte in a raw frame — a circle, an arrow, an em dash — into an
    -- IOException that kills the seat mid-turn.
    withFile fp AppendMode $ \h -> do
      hSetEncoding h utf8
      TIO.hPutStr h (line <> "\n")

-- ---------------------------------------------------------------------------
-- JSON plumbing
-- ---------------------------------------------------------------------------

-- | Look up a key in a JSON object.
objLookup :: Text -> Json -> Maybe Json
objLookup k (JObject ps) = lookup k ps
objLookup _ _ = Nothing

-- | Extract a text value from a JSON object field.
textAt :: Text -> Json -> Maybe Text
textAt k j = case objLookup k j of
  Just (JString t) -> Just t
  _ -> Nothing

resultOf :: Json -> Maybe Json
resultOf = objLookup "result"

jsonToInt :: Json -> Maybe Int
jsonToInt (JNumber n) = toBoundedInteger n
jsonToInt _ = Nothing

-- | Encode one JSON-RPC request frame.
acpRequestJson :: Int -> Text -> Json -> Json
acpRequestJson rid method params =
  JObject
    [ ("jsonrpc", JString ("2.0" :: Text)),
      ("id", JNumber (fromIntegral rid)),
      ("method", JString method),
      ("params", params)
    ]

-- | Encode one JSON-RPC success response frame.
acpResultJson :: Int -> Json -> Json
acpResultJson rid result =
  JObject
    [ ("jsonrpc", JString ("2.0" :: Text)),
      ("id", JNumber (fromIntegral rid)),
      ("result", result)
    ]

-- | Encode one JSON-RPC error response frame.
acpErrorJson :: Int -> Int -> Text -> Json
acpErrorJson rid code msg =
  JObject
    [ ("jsonrpc", JString ("2.0" :: Text)),
      ("id", JNumber (fromIntegral rid)),
      ("error", JObject [("code", JNumber (fromIntegral code)), ("message", JString msg)])
    ]

-- | Encode one session/cancel notification frame.
acpCancelJson :: SessionId -> Json
acpCancelJson sid =
  JObject
    [ ("jsonrpc", JString ("2.0" :: Text)),
      ("method", JString "session/cancel"),
      ("params", JObject [("sessionId", JString sid)])
    ]

-- | A classified incoming frame.
data Frame
  = -- | Response to one of our requests: id and the whole message
    -- (@result@ or @error@ lives inside).
    Response Int Json
  | -- | Reverse-RPC: kimi requests something from the client.
    AgentRequest Int Text Json
  | -- | Notification (no id): method and params.
    Notification Text Json
  deriving (Show)

-- | Classify a decoded message.  Note ids are 'Int's and may be 0 (kimi
-- sends @id: 0@ on @session\/request_permission@).
classifyFrame :: Json -> Maybe Frame
classifyFrame j = case (objLookup "id" j, objLookup "method" j) of
  (Just idV, Just (JString m))
    | Just i <- jsonToInt idV ->
        Just (AgentRequest i m (fromMaybe JNull (objLookup "params" j)))
  (Just idV, _)
    | Just i <- jsonToInt idV -> Just (Response i j)
  (_, Just (JString m)) ->
    Just (Notification m (fromMaybe JNull (objLookup "params" j)))
  _ -> Nothing

-- ---------------------------------------------------------------------------
-- Session updates
-- ---------------------------------------------------------------------------

-- | Parsed @session\/update@ notification payload (@params.update@).
data Update
  = AgentMessageChunk Text
  | AgentThoughtChunk Text
  | ToolCall Json
  | ToolCallUpdate Json
  | AvailableCommandsUpdate Json
  | SessionInfoUpdate Json
  | ConfigOptionUpdate Json
  | UsageUpdate Json
  | UnknownUpdate Text Json
  deriving (Eq, Show)

-- | Parse the @params@ of a @session\/update@ notification.  'Nothing' if
-- the @update@ object or its @sessionUpdate@ tag is missing.
parseUpdate :: Json -> Maybe Update
parseUpdate params = do
  upd <- objLookup "update" params
  tag <- textAt "sessionUpdate" upd
  pure $ case tag of
    "agent_message_chunk" -> AgentMessageChunk (contentText upd)
    "agent_thought_chunk" -> AgentThoughtChunk (contentText upd)
    "tool_call" -> ToolCall upd
    "tool_call_update" -> ToolCallUpdate upd
    "available_commands_update" -> AvailableCommandsUpdate upd
    "session_info_update" -> SessionInfoUpdate upd
    "config_option_update" -> ConfigOptionUpdate upd
    "usage_update" -> UsageUpdate upd
    other -> UnknownUpdate other upd
  where
    contentText upd =
      fromMaybe "" (objLookup "content" upd >>= textAt "text")

-- | Project one raw frame into a session update. Other frame classes and
-- non-update notifications remain protocol evidence rather than model output.
frameUpdate :: Json -> Maybe Update
frameUpdate raw = case classifyFrame raw of
  Just (Notification "session/update" params) -> parseUpdate params
  _ -> Nothing

-- ---------------------------------------------------------------------------
-- Send / receive
-- ---------------------------------------------------------------------------

-- | Encode and commit one JSON-RPC message line, logging through an explicit
-- transcript leg.
acpSendValueWithLog :: (Text -> Text -> IO ()) -> AcpClient -> Json -> IO ()
acpSendValueWithLog logLine c v = do
  let line = decodeUtf8 (encodeJson v)
  logLine "send" line
  runK (commit (stdIn (acpPorts c))) (Const line)

-- | Encode and commit one JSON-RPC message line, logging the raw frame.
acpSendValue :: AcpClient -> Json -> IO ()
acpSendValue c = acpSendValueWithLog (logFrame c) c

-- | Read the next stdout line, logging raw frames through an explicit
-- transcript leg. The child's death is an 'IOException' — the stream ended
-- before the next payload.
acpReadLineWithLog :: (Text -> Text -> IO ()) -> AcpClient -> IO Text
acpReadLineWithLog logLine c = do
  f <- payload <$> runK (emit (stdOut (acpPorts c))) ()
  case f of
    Ports.Payload t -> do
      logLine "recv" t
      pure t
    Ports.Exited code -> ioError (userError ("acp: process exited " ++ show code))

-- | Read the next decodable JSON message with an explicit transcript leg.
acpReadFrameWithLog :: (Text -> Text -> IO ()) -> AcpClient -> Int -> IO (Maybe Json)
acpReadFrameWithLog logLine c micros = timeout micros go
  where
    go = do
      t <- acpReadLineWithLog logLine c
      if T.null t
        then go
        else case decodeJson (encodeUtf8 t) of
          Right v -> pure v
          Left _ -> go

-- | Read the next decodable JSON message, blocking on the stdout queue
-- until one arrives or the timeout (microseconds) expires.  Lines that fail
-- to parse are skipped (they stay in the transcript).
acpReadFrame :: AcpClient -> Int -> IO (Maybe Json)
acpReadFrame c micros = acpReadFrameWithLog (logFrame c) c micros

-- ---------------------------------------------------------------------------
-- Reverse-RPC
-- ---------------------------------------------------------------------------

-- | kimi sends @uri@ with a @file:\/\/\/\/@ prefix where the ACP schema says
-- @path@; accept both.
uriPath :: Json -> Maybe FilePath
uriPath params = case textAt "uri" params of
  Just u -> Just (T.unpack (fromMaybe u (T.stripPrefix "file://" u)))
  Nothing -> T.unpack <$> textAt "path" params

sendResultWithLog :: (Text -> Text -> IO ()) -> AcpClient -> Int -> Json -> IO ()
sendResultWithLog logLine c rid r =
  acpSendValueWithLog logLine c (acpResultJson rid r)

sendErrorWithLog :: (Text -> Text -> IO ()) -> AcpClient -> Int -> Int -> Text -> IO ()
sendErrorWithLog logLine c rid code msg =
  acpSendValueWithLog logLine c (acpErrorJson rid code msg)

-- | Pure reverse-RPC decision: what answer a classified agent request needs
-- under the backend profile.
data AcpReversePlan
  = AcpReverseReadFile FilePath
  | AcpReverseWriteFile FilePath Text
  | AcpReverseResult Json
  | AcpReverseError Int Text
  deriving (Eq, Show)

acpReversePlan :: AcpProfile -> Text -> Json -> AcpReversePlan
acpReversePlan profile method params = case method of
  "fs/read_text_file"
    | acpProfileReverseFs profile -> case uriPath params of
        Nothing -> AcpReverseError (-32602) "fs/read_text_file: missing uri/path"
        Just p -> AcpReverseReadFile p
    | otherwise -> unsupported
  "fs/write_text_file"
    | acpProfileReverseFs profile -> case uriPath params of
        Nothing -> AcpReverseError (-32602) "fs/write_text_file: missing uri/path"
        Just p -> AcpReverseWriteFile p (fromMaybe "" (textAt "content" params))
    | otherwise -> unsupported
  "session/request_permission"
    | acpProfilePermissionFallback profile ->
        AcpReverseResult
          ( JObject
              [ ( "outcome",
                  JObject
                    [ ("outcome", JString ("selected" :: Text)),
                      ("optionId", JString firstOption)
                    ]
                )
              ]
          )
    | otherwise -> unsupported
  _ -> unsupported
  where
    unsupported = AcpReverseError (-32601) ("method not found: " <> method)
    firstOption = case objLookup "options" params of
      Just (JArray os) ->
        fromMaybe "approve_once" (listToMaybe (mapMaybe (textAt "optionId") (foldr (:) [] os)))
      _ -> "approve_once"

-- | Answer a reverse-RPC from the agent through an explicit transcript leg.
-- @fs/*@ are the auto-mode file channel (answered for real);
-- @session/request_permission@ gets a best-effort schema-shaped approval
-- (kimi 0.33.0 mishandles every known response shape — switch to @auto@
-- mode instead); anything else gets @-32601@.
acpAnswerWithLog :: (Text -> Text -> IO ()) -> AcpClient -> Int -> Text -> Json -> IO ()
acpAnswerWithLog logLine c rid method params =
  case acpReversePlan profile method params of
    AcpReverseReadFile p -> do
      r <- try @SomeException (TIO.readFile p)
      case r of
        Right content -> sendResultWithLog logLine c rid (JObject [("content", JString content)])
        Left e -> sendErrorWithLog logLine c rid (-32000) (T.pack (show e))
    AcpReverseWriteFile p content -> do
      r <-
        try @SomeException
          ( do
              createDirectoryIfMissing True (takeDirectory p)
              withFile p WriteMode $ \h -> do
                hSetEncoding h utf8
                TIO.hPutStr h content
          )
      case r of
        Right () -> sendResultWithLog logLine c rid (JObject [])
        Left e -> sendErrorWithLog logLine c rid (-32000) (T.pack (show e))
    AcpReverseResult result -> sendResultWithLog logLine c rid result
    AcpReverseError code msg -> sendErrorWithLog logLine c rid code msg
  where
    profile = acpProfile (acpConfig c)

-- | Answer a reverse-RPC from the agent.
acpAnswer :: AcpClient -> Int -> Text -> Json -> IO ()
acpAnswer c = acpAnswerWithLog (logFrame c) c

-- ---------------------------------------------------------------------------
-- Requests
-- ---------------------------------------------------------------------------

-- | Send a request and block until its response arrives or the timeout
-- (microseconds) expires. Interleaved reverse-RPCs are answered (see
-- 'acpAnswer'); every frame seen (including the response) is returned in
-- arrival order alongside the response.
acpRequest :: AcpClient -> Int -> Text -> Json -> IO (Maybe Json, [Json])
acpRequest = acpRequestOnSend (pure ())

-- | Allocate and send one correlated request. Reading its response is a
-- separate leg so prompt runners can choose collection or incrementality.
acpSendRequestWithLog :: (Text -> Text -> IO ()) -> AcpClient -> Text -> Json -> IO Int
acpSendRequestWithLog logLine c method params = do
  rid <- atomicModifyIORef' (acpNextId c) (\i -> (i + 1, i))
  acpSendValueWithLog logLine c (acpRequestJson rid method params)
  pure rid

acpSendRequest :: AcpClient -> Text -> Json -> IO Int
acpSendRequest c = acpSendRequestWithLog (logFrame c) c

-- | Named client-exchange effect legs: send allocates/writes a request,
-- receive reads one frame within the supplied budget, clock supplies the
-- current time, and answer services a reverse-RPC request.
data AcpExchangeLegs m h = AcpExchangeLegs
  { acpExchangeSend :: h -> Text -> Json -> m Int,
    acpExchangeRead :: h -> Int -> m (Maybe Json),
    acpExchangeClock :: m UTCTime,
    acpExchangeAnswer :: h -> Int -> Text -> Json -> m ()
  }

-- | Pure state of one pending client request: request id, started time and
-- window, and seen frames in reverse arrival order.
data AcpRequestState = AcpRequestState
  { acpRequestId :: Int,
    acpRequestStarted :: UTCTime,
    acpRequestMicros :: Int,
    acpRequestSeen :: [Json]
  }
  deriving (Eq, Show)

-- | Pure absolute deadline derived from the supplied start time and window.
acpRequestDeadline :: AcpRequestState -> UTCTime
acpRequestDeadline state =
  addUTCTime (fromIntegral (acpRequestMicros state) / 1_000_000) (acpRequestStarted state)

-- | Pure result of one read-frame decision: optional reverse-RPC to answer,
-- optional settled outcome (response, messages), and next request state.
data AcpFrameResult = AcpFrameResult
  { acpFrameReverse :: Maybe (Int, Text, Json),
    acpFrameSettled :: Maybe (Maybe Json, [Json]),
    acpFrameNext :: AcpRequestState
  }
  deriving (Eq, Show)

-- | Pure correlation/reverse-RPC decision for one read frame. A response
-- settles only when its id matches the pending request; EOF/timeout settles
-- with the frames seen so far; every frame is retained in arrival order.
acpRequestFrame :: AcpRequestState -> Maybe Json -> AcpFrameResult
acpRequestFrame state mraw = case mraw of
  Nothing ->
    AcpFrameResult
      { acpFrameReverse = Nothing,
        acpFrameSettled = Just (Nothing, reverse (acpRequestSeen state)),
        acpFrameNext = state
      }
  Just raw ->
    let frame = classifyFrame raw
        reverseReq = dshReverseRequest frame
        seen' = raw : acpRequestSeen state
        state' = state {acpRequestSeen = seen'}
     in if dshResponseMatches (acpRequestId state) frame
          then
            AcpFrameResult
              { acpFrameReverse = reverseReq,
                acpFrameSettled = Just (Just raw, reverse seen'),
                acpFrameNext = state'
              }
          else
            AcpFrameResult
              { acpFrameReverse = reverseReq,
                acpFrameSettled = Nothing,
                acpFrameNext = state'
              }

-- | Canonical client request runner parameterised by the pure frame decision:
-- send once, run the after-send hook, anchor the deadline at the supplied
-- clock, then read/answer/check until settlement or timeout.
acpRequestOnSendUsing ::
  (Monad m) =>
  (AcpRequestState -> Maybe Json -> AcpFrameResult) ->
  AcpExchangeLegs m h ->
  m () ->
  h ->
  Int ->
  Text ->
  Json ->
  m (Maybe Json, [Json])
acpRequestOnSendUsing stepFrame legs afterSend handle micros method params = do
  rid <- acpExchangeSend legs handle method params
  afterSend
  sentAt <- acpExchangeClock legs
  let state = AcpRequestState rid sentAt micros []
  loop state
  where
    loop state = do
      now <- acpExchangeClock legs
      let left = budgetLeft (acpRequestMicros state) (acpRequestStarted state) now
      if left <= 0
        then pure (Nothing, reverse (acpRequestSeen state))
        else do
          mraw <- acpExchangeRead legs handle left
          let result = stepFrame state mraw
          forM_ (acpFrameReverse result) $ \(rrid, rmethod, rparams) ->
            acpExchangeAnswer legs handle rrid rmethod rparams
          case acpFrameSettled result of
            Just settled -> pure settled
            Nothing -> loop (acpFrameNext result)

-- | Canonical client request runner over the pure frame transition.
acpRequestOnSendWith ::
  (Monad m) =>
  AcpExchangeLegs m h ->
  m () ->
  h ->
  Int ->
  Text ->
  Json ->
  m (Maybe Json, [Json])
acpRequestOnSendWith = acpRequestOnSendUsing acpRequestFrame

-- | Production exchange legs over one ACP client.
acpClientExchangeLegs :: AcpExchangeLegs IO AcpClient
acpClientExchangeLegs =
  AcpExchangeLegs
    { acpExchangeSend = \c method params -> acpSendRequest c method params,
      acpExchangeRead = \c micros -> acpReadFrame c micros,
      acpExchangeClock = getCurrentTime,
      acpExchangeAnswer = \c rid method params -> acpAnswer c rid method params
    }

-- | Send one request, run @onSend@ after its correlated id is on the wire,
-- then read until that response arrives or the timeout expires. The hook is
-- where a caller installs cancellation without a pre-prompt race.
acpRequestOnSend :: IO () -> AcpClient -> Int -> Text -> Json -> IO (Maybe Json, [Json])
acpRequestOnSend onSend c micros method params =
  acpRequestOnSendWith acpClientExchangeLegs onSend c micros method params

-- | @initialize@ handshake: protocolVersion 1; client filesystem capabilities
-- follow the backend profile, terminal off.
acpInitialize :: AcpClient -> Int -> IO (Maybe Json, [Json])
acpInitialize c micros =
  acpRequest
    c
    micros
    "initialize"
    ( JObject
        [ ("protocolVersion", JNumber 1),
          ( "clientInfo",
            JObject
              [("name", JString ("free-agent-acp" :: Text)), ("version", JString ("0.1.0" :: Text))]
          ),
          ( "clientCapabilities",
            JObject
              [ ( "fs",
                  JObject
                    [ ("readTextFile", JBool reverseFs),
                      ("writeTextFile", JBool reverseFs)
                    ]
                ),
                ("terminal", JBool False)
              ]
          )
        ]
    )
  where
    reverseFs = acpProfileReverseFs (acpProfile (acpConfig c))

-- | @session/new@ with the session cwd pinned.  Returns the sessionId on
-- success.
acpNewSession :: AcpClient -> Int -> FilePath -> IO (Maybe SessionId, [Json])
acpNewSession c micros cwd = do
  (info, messages) <- acpNewSessionInfo c micros cwd
  pure (acpSessionInfoId <$> info, messages)

-- | @session/new@ retaining advertised configuration options beside the id.
acpNewSessionInfo :: AcpClient -> Int -> FilePath -> IO (Maybe AcpSessionInfo, [Json])
acpNewSessionInfo c micros cwd = do
  (mresp, msgs) <-
    acpRequest
      c
      micros
      "session/new"
      (JObject [("cwd", JString (T.pack cwd)), ("mcpServers", JArray V.empty)])
  pure
    ( do
        response <- mresp
        sid <- resultOf response >>= textAt "sessionId"
        pure (AcpSessionInfo sid (acpConfigOptionsFromResponse response)),
      msgs
    )

-- | @session/resume@ for a persisted session at the same absolute cwd.
-- dsh returns configOptions rather than echoing the session id, so the raw
-- response is retained and the caller keeps the requested id as evidence.
acpResumeSession :: AcpClient -> Int -> SessionId -> FilePath -> IO (Maybe Json, [Json])
acpResumeSession c micros sid cwd =
  acpRequest
    c
    micros
    "session/resume"
    (JObject [("sessionId", JString sid), ("cwd", JString (T.pack cwd))])

-- | @session/resume@ retaining advertised configuration options beside the
-- caller-supplied session id.
acpResumeSessionInfo :: AcpClient -> Int -> SessionId -> FilePath -> IO (Maybe AcpSessionInfo, [Json])
acpResumeSessionInfo c micros sid cwd = do
  (mresp, msgs) <- acpResumeSession c micros sid cwd
  pure
    ( do
        response <- mresp
        _ <- resultOf response
        pure (AcpSessionInfo sid (acpConfigOptionsFromResponse response)),
      msgs
    )

-- | @session/close@ for one live server session.
acpCloseSession :: AcpClient -> Int -> SessionId -> IO (Maybe Json, [Json])
acpCloseSession c micros sid =
  acpRequest
    c
    micros
    "session/close"
    (JObject [("sessionId", JString sid)])

-- | @session/set_config_option@ — returns the full configOptions array.
acpSetConfigOption ::
  AcpClient -> Int -> SessionId -> Text -> Text -> IO (Maybe Json, [Json])
acpSetConfigOption c micros sid configId value =
  acpRequest
    c
    micros
    "session/set_config_option"
    ( JObject
        [ ("sessionId", JString sid),
          ("configId", JString configId),
          ("value", JString value)
        ]
    )

-- | @session/cancel@ notification for the live session through an explicit
-- transcript leg.
acpCancelWithLog :: (Text -> Text -> IO ()) -> AcpClient -> SessionId -> IO ()
acpCancelWithLog logLine client sid =
  acpSendValueWithLog logLine client (acpCancelJson sid)

-- | @session/cancel@ notification for the live session.
acpCancel :: AcpClient -> SessionId -> IO ()
acpCancel client = acpCancelWithLog (logFrame client) client

-- | The result of one prompt turn.
data PromptResult = PromptResult
  { -- | Assembled @agent_message_chunk@ text (the reply).
    prReply :: Text,
    -- | Assembled @agent_thought_chunk@ text (interiority).
    prThoughts :: Text,
    -- | @stopReason@ from the @session\/prompt@ response.
    prStopReason :: Maybe Text,
    -- | All parsed session updates, in arrival order.
    prUpdates :: [Update],
    -- | Every raw frame seen during the turn.
    prMessages :: [Json]
  }
  deriving (Show)

-- | ACP server session identity.
type SessionId = Text

-- | One ordinary dsh act. First-input seeding does not give either constructor
-- a separate protocol path.
data DshAct
  = Prompt Text
  | Cancel
  deriving (Eq, Show)

-- | Prompt-turn phase. The 'UTCTime' in 'AcpAwaiting' and 'AcpDraining' is a
-- deadline supplied by the runner, not a clock read inside the machine. A
-- timed-out channel is poisoned so no later turn can consume its late response.
data AcpPhase
  = AcpAwaiting Int UTCTime
  | AcpDraining Json UTCTime
  | AcpDone
  | AcpPoisoned
  deriving (Eq, Show)

-- | Typed prompt-turn failures. Pure transitions return these instead of
-- raising IO errors; the compatibility body boundary renders them.
data AcpProtocolError
  = AcpNoHandle
  | AcpHandleAlreadyOpen
  | AcpPromptAlreadyActive
  | AcpPromptPoisoned
  | AcpEmitAfterSettlement
  | AcpEmitPoisoned
  deriving (Eq, Show)

renderAcpProtocolError :: AcpProtocolError -> Text
renderAcpProtocolError = \case
  AcpNoHandle -> "acp: no live session handle"
  AcpHandleAlreadyOpen -> "acp: session handle already open"
  AcpPromptAlreadyActive -> "acp: prompt active on this channel"
  AcpPromptPoisoned -> "acp: prompt on a timed-out channel"
  AcpEmitAfterSettlement -> "acp: emit after prompt settlement"
  AcpEmitPoisoned -> "acp: emit after prompt timeout"

-- | Lease payload carried by a 'DshChannel' while its 'dshHandle' is 'Just'.
-- The session id lives only in 'dshSession'; the production runner acquires
-- this lease through the acquire/release effect legs and pure interpretations
-- use an opaque token.
newtype AcpClientLease = AcpClientLease {acpLeaseClient :: AcpClient}

-- | Pure dsh prompt-turn protocol state with the resource lifecycle visible:
-- @dshHandle@ moves @Nothing -> Just handle -> Nothing@ under acquire/release.
-- Raw frames are reversed internally and restored to arrival order at the
-- terminal emission; no folded 'DshAct' is retained.
data DshChannel h = DshChannel
  { dshHandle :: Maybe h,
    dshSession :: SessionId,
    dshPhase :: AcpPhase,
    dshMessages :: [Json]
  }
  deriving (Eq, Show)

-- | One raw protocol frame or the terminal raw-frame boundary. Correlation,
-- reverse-RPC servicing, and the bounded drain belong to the pure machine;
-- text, activity, and collected results are runner projections of these frames.
data AcpEmission
  = AcpProtocol Json
  | AcpPromptDone (Maybe Json) [Json]
  deriving (Eq, Show)

-- | Named effect legs of one prompt turn. Production supplies IO legs; pure
-- witnesses supply scripted legs in a deterministic state monad. Policy
-- (prompt window and settlement) lives in 'AcpTurnPolicy'; clocks and
-- deadlines are supplied through 'dshClock' at event time.
data DshLegs m h = DshLegs
  { dshAcquire :: m h,
    dshRelease :: h -> m (),
    dshSendRequest :: h -> Text -> Json -> m Int,
    dshSendCancel :: h -> SessionId -> m (),
    dshReadFrame :: h -> Int -> m (Maybe Json),
    dshClock :: m UTCTime,
    dshAnswerReverse :: h -> Int -> Text -> Json -> m (),
    dshAfterSend :: m ()
  }

-- | Production prompt-turn legs over one ACP client. The caller owns the
-- process/session close across turns ('openAcpBackend'/'closeSession' in
-- "FreeAgent.Backend" are the outer client/native-session owners);
-- 'dshRelease' is the explicit default lease drop, and an owning runner can
-- fill 'dshRelease' in its own 'DshLegs' record when it owns the resource
-- close. Open/close in this module move the visible channel handle state;
-- acquire/release move the lease on the outer client.
dshPromptLegs :: AcpClient -> IO () -> DshLegs IO AcpClientLease
dshPromptLegs client afterPrompt =
  DshLegs
    { dshAcquire = pure (AcpClientLease client),
      dshRelease = \_ -> pure (),
      dshSendRequest = \handle method params ->
        acpSendRequestWithLog logger (acpLeaseClient handle) method params,
      dshSendCancel = \handle session ->
        acpCancelWithLog logger (acpLeaseClient handle) session,
      dshReadFrame = \handle micros ->
        acpReadFrameWithLog logger (acpLeaseClient handle) micros,
      dshClock = getCurrentTime,
      dshAnswerReverse = \handle rid method params ->
        acpAnswerWithLog logger (acpLeaseClient handle) rid method params,
      dshAfterSend = afterPrompt
    }
  where
    logger = logFrame client

-- | A live prompt-channel state holding a lease on the given client. Session
-- identity is carried only by the channel.
dshLiveChannel :: AcpClient -> SessionId -> DshChannel AcpClientLease
dshLiveChannel client sid = DshChannel (Just (AcpClientLease client)) sid AcpDone []

-- | Acquire the live handle into a closed channel state.
acquireDshHandle :: h -> DshChannel h -> Either AcpProtocolError (DshChannel h)
acquireDshHandle handle channel = case dshHandle channel of
  Nothing -> Right channel {dshHandle = Just handle}
  Just _ -> Left AcpHandleAlreadyOpen

-- | Release the live handle from the visible lifecycle channel. The handle is
-- cleared before any runner release effect runs, so a throwing release cannot
-- be retried through this closed channel.
releaseDshHandle :: DshChannel h -> (Maybe h, DshChannel h)
releaseDshHandle channel = (dshHandle channel, channel {dshHandle = Nothing})

-- | Acquire a live handle through the runner's acquire leg and expose it in
-- the channel lifecycle.
openDshChannel :: (Monad m) => DshLegs m h -> SessionId -> m (Either AcpProtocolError (DshChannel h))
openDshChannel legs sid = do
  handle <- dshAcquire legs
  pure (acquireDshHandle handle (DshChannel Nothing sid AcpDone []))

-- | Release a live handle through the runner's release leg, leaving the
-- visible lifecycle at 'Nothing'. Releasing an already-closed channel is a
-- no-op.
closeDshChannel :: (Monad m) => DshLegs m h -> DshChannel h -> m (DshChannel h)
closeDshChannel legs channel = case releaseDshHandle channel of
  (Nothing, closed) -> pure closed
  (Just handle, closed) -> dshRelease legs handle >> pure closed

-- | Pure correlation decision: a response matches only when its id equals the
-- request id of the active prompt.
dshResponseMatches :: Int -> Maybe Frame -> Bool
dshResponseMatches rid (Just (Response i _)) = i == rid
dshResponseMatches _ _ = False

-- | Pure reverse-RPC dispatch decision: an agent request needs an answer; all
-- other classified frames do not.
dshReverseRequest :: Maybe Frame -> Maybe (Int, Text, Json)
dshReverseRequest (Just (AgentRequest rid method params)) = Just (rid, method, params)
dshReverseRequest _ = Nothing

dshPromptParams :: SessionId -> Text -> Json
dshPromptParams sid promptText =
  JObject
    [ ("sessionId", JString sid),
      ( "prompt",
        JArray (V.fromList [JObject [("type", JString ("text" :: Text)), ("text", JString promptText)]])
      )
    ]

-- | Pure commit transition for one act. The prompt deadline is anchored at
-- the event time sampled through 'dshClock' after the send and after-send
-- effects; its window comes from 'acpTurnMicros' in the supplied
-- 'AcpTurnPolicy'.
dshCommit ::
  (Monad m) =>
  DshLegs m h ->
  AcpTurnPolicy ->
  DshAct ->
  DshChannel h ->
  m (Either AcpProtocolError (DshChannel h))
dshCommit legs policy act channel = case dshHandle channel of
  Nothing -> pure (Left AcpNoHandle)
  Just handle -> case act of
    Cancel -> do
      dshSendCancel legs handle (dshSession channel)
      pure (Right channel)
    Prompt promptText -> case dshPhase channel of
      AcpDone -> do
        rid <- dshSendRequest legs handle "session/prompt" (dshPromptParams (dshSession channel) promptText)
        dshAfterSend legs
        sentAt <- dshClock legs
        let deadline = addUTCTime (fromIntegral (acpTurnMicros policy) / 1_000_000) sentAt
        pure (Right channel {dshPhase = AcpAwaiting rid deadline, dshMessages = []})
      AcpPoisoned -> pure (Left AcpPromptPoisoned)
      _ -> pure (Left AcpPromptAlreadyActive)

-- | Pure emit transition for one read event. The transition samples
-- 'dshClock' for the expiry guard and read budget before reading, and samples
-- it again after a correlated response arrives under 'AcpDrain' so the drain
-- window is anchored at response time rather than before the blocking read.
-- Settlement policy is owned once by the supplied 'AcpTurnPolicy'. Frame
-- classification, request correlation, reverse-RPC dispatch, ordered versus
-- drained settlement, drain window, timeout poison, and terminal emission are
-- all decided here.
dshEmit ::
  (Monad m) =>
  DshLegs m h ->
  AcpTurnPolicy ->
  DshChannel h ->
  m (Either AcpProtocolError (DshChannel h, AcpEmission))
dshEmit legs policy channel = case dshHandle channel of
  Nothing -> pure (Left AcpNoHandle)
  Just handle -> case dshPhase channel of
    AcpDone -> pure (Left AcpEmitAfterSettlement)
    AcpPoisoned -> pure (Left AcpEmitPoisoned)
    AcpAwaiting rid deadline -> do
      now <- dshClock legs
      if now >= deadline
        then pure (Right (settleDshChannel channel Nothing AcpPoisoned))
        else do
          mraw <- dshReadFrame legs handle (dshRemaining deadline now)
          case mraw of
            Nothing -> pure (Right (settleDshChannel channel Nothing AcpPoisoned))
            Just raw -> do
              let frame = classifyFrame raw
                  updated = channel {dshMessages = raw : dshMessages channel}
              serviceReverse legs handle frame
              if dshResponseMatches rid frame
                then case acpTurnSettlement policy of
                  AcpOrdered -> pure (Right (settleDshChannel updated (Just raw) AcpDone))
                  AcpDrain drainMicros -> do
                    respondedAt <- dshClock legs
                    let deadline' = addUTCTime (fromIntegral drainMicros / 1_000_000) respondedAt
                    pure (Right (updated {dshPhase = AcpDraining raw deadline'}, AcpProtocol raw))
                else pure (Right (updated, AcpProtocol raw))
    AcpDraining response deadline -> do
      now <- dshClock legs
      if now >= deadline
        then pure (Right (settleDshChannel channel (Just response) AcpDone))
        else do
          mraw <- dshReadFrame legs handle (dshRemaining deadline now)
          case mraw of
            Nothing -> pure (Right (settleDshChannel channel (Just response) AcpDone))
            Just raw -> do
              let frame = classifyFrame raw
                  updated = channel {dshMessages = raw : dshMessages channel}
              serviceReverse legs handle frame
              pure (Right (updated {dshPhase = AcpDraining response deadline}, AcpProtocol raw))
  where
    serviceReverse effects handle frame = case dshReverseRequest frame of
      Nothing -> pure ()
      Just (rid, method, params) -> dshAnswerReverse effects handle rid method params

dshRemaining :: UTCTime -> UTCTime -> Int
dshRemaining deadline now =
  max 0 (round (realToFrac (deadline `diffUTCTime` now) * 1e6 :: Double))

settleDshChannel :: DshChannel h -> Maybe Json -> AcpPhase -> (DshChannel h, AcpEmission)
settleDshChannel channel response phase =
  ( channel {dshPhase = phase},
    AcpPromptDone response (reverse (dshMessages channel))
  )

-- | Typed prompt-turn body: forced protocol errors are values returned from
-- the legs rather than IO exceptions. The compatibility 'dshBody' wrapper
-- still maps them to 'ioError' at the old IO edge.
data DshBodyTyped m h = DshBodyTyped
  { dshBodyInitial :: DshAct -> m (Either AcpProtocolError (DshChannel h)),
    dshBodyCommit :: DshChannel h -> DshAct -> m (Either AcpProtocolError (DshChannel h)),
    dshBodyEmit :: DshChannel h -> m (Either AcpProtocolError (DshChannel h, AcpEmission))
  }

-- | The decomposed dsh ACP machine. Its first component acquires a visible
-- handle when the initial channel is closed, then commits the first act; the
-- body commit and emit transitions take the same pure 'AcpTurnPolicy' and
-- runner legs. The supplied post-prompt action is runner-local.
type DshBody h = (K IO DshAct (DshChannel h), Body (,) (,) (DshChannel h) (DshChannel h) (K IO) DshAct AcpEmission)

-- | Canonical typed dsh body shared by pure and production runners.
dshBodyTyped :: (Monad m) => DshLegs m h -> AcpTurnPolicy -> DshChannel h -> DshBodyTyped m h
dshBodyTyped legs policy initial =
  DshBodyTyped
    { dshBodyInitial = \act -> do
        opened <- case dshHandle initial of
          Just _ -> pure (Right initial)
          Nothing -> openDshChannel legs (dshSession initial)
        case opened of
          Left err -> pure (Left err)
          Right channel -> dshCommit legs policy act channel,
      dshBodyCommit = \channel act -> dshCommit legs policy act channel,
      dshBodyEmit = \channel -> dshEmit legs policy channel
    }

dshBody :: DshLegs IO h -> AcpTurnPolicy -> DshChannel h -> DshBody h
dshBody legs policy initial =
  ( K (dshBodyInitial typed >=> raise),
    Channel
      (K $ \(channel, act) -> dshBodyCommit typed channel act >>= raise)
      (K (dshBodyEmit typed >=> raise))
  )
  where
    typed = dshBodyTyped legs policy initial
    raise = either (ioError . userError . T.unpack . renderAcpProtocolError) pure

-- | Pure remaining microsecond budget from a supplied clock reading; never
-- reads the clock itself.
budgetLeft :: Int -> UTCTime -> UTCTime -> Int
budgetLeft micros started now =
  micros - round (realToFrac (diffUTCTime now started) * 1e6 :: Double)

-- | Collect raw prompt frames into the compatibility result.
promptResult :: Maybe Json -> [Json] -> PromptResult
promptResult response messages =
  PromptResult
    { prReply = T.concat [text | AgentMessageChunk text <- updates],
      prThoughts = T.concat [text | AgentThoughtChunk text <- updates],
      prStopReason = response >>= resultOf >>= textAt "stopReason",
      prUpdates = updates,
      prMessages = messages
    }
  where
    updates = mapMaybe frameUpdate messages

-- | @session/prompt@ with a single text block. This compatibility runner
-- collects the Body's emissions until its one terminal projection.
acpPrompt :: AcpClient -> Int -> SessionId -> Text -> IO PromptResult
acpPrompt client micros sid promptText = snd <$> acpPromptWithResponse client micros sid promptText

-- | Prompt with the exact correlated response exposed beside collected
-- updates. A timed-out request is not drained: its late response must stay
-- distinguishable from the next turn's response.
acpPromptWithResponse :: AcpClient -> Int -> SessionId -> Text -> IO (Maybe Json, PromptResult)
acpPromptWithResponse = acpPromptWithResponseOnSend (pure ())

-- | Prompt with an action run after the request is on the wire. This keeps
-- cancellation installation ordered after prompt submission.
acpPromptWithResponseOnSend :: IO () -> AcpClient -> Int -> SessionId -> Text -> IO (Maybe Json, PromptResult)
acpPromptWithResponseOnSend onSend client micros sid promptText = do
  result <- acpPromptWithResponseOnSendTyped onSend client micros sid promptText
  case result of
    Left err -> ioError (userError (T.unpack (renderAcpProtocolError err)))
    Right value -> pure value

-- | Typed prompt runner: protocol errors are returned as 'AcpProtocolError'
-- instead of raised through the compatibility 'ioError' edge.
acpPromptWithResponseOnSendTyped :: IO () -> AcpClient -> Int -> SessionId -> Text -> IO (Either AcpProtocolError (Maybe Json, PromptResult))
acpPromptWithResponseOnSendTyped onSend client micros sid promptText = do
  let legs = dshPromptLegs client onSend
      policy = AcpTurnPolicy micros (acpProfileSettlement (acpProfile (acpConfig client)))
  bracket
    (openDshChannel legs sid)
    ( \openedResult -> case openedResult of
        Right opened -> void (closeDshChannel legs opened)
        Left _ -> pure ()
    )
    ( \openedResult -> case openedResult of
        Left err -> pure (Left err)
        Right opened -> do
          let typed = dshBodyTyped legs policy opened
          initial <- dshBodyInitial typed (Prompt promptText)
          case initial of
            Left err -> pure (Left err)
            Right channel -> collect typed channel
    )
  where
    collect typed channel = do
      result <- dshBodyEmit typed channel
      case result of
        Left err -> pure (Left err)
        Right (next, emission) -> case emission of
          AcpProtocol _ -> collect typed next
          AcpPromptDone response messages -> pure (Right (response, promptResult response messages))
