{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Explicit backend sessions, separate from mailbox and publication policy.
--
-- A 'Session' has independent input and output legs. Process recipes run one
-- attempt and report detached, stale, failure, interruption, exhaustion, and
-- ceiling outcomes without replay. Detached sessions may expose a separate
-- no-prompt recovery leg. HTTP and protocol backends report outcomes from
-- status and frames rather than response prose. Capabilities state which
-- backends can resume, emit incrementally, or cancel a turn.
module FreeAgent.Backend
  ( Backend,
    BackendKind (..),
    BackendCapabilities (..),
    SessionSupport (..),
    EventDelivery (..),
    BackendRequest (..),
    BackendSession (..),
    BackendAgent,
    backendAgent,
    defaultRequest,
    SendError (..),
    SessionPhase (..),
    SessionEnvelope (..),
    SessionRequest (..),
    SessionLegs (..),
    SessionStepError (..),
    SessionClosePlan (..),
    sessionIdleEnvelope,
    sessionStartTransition,
    sessionOutput,
    sessionSettle,
    sessionCancelTransition,
    sessionClosePlan,
    sessionCloseEffects,
    sessionCloseFinalize,
    sessionCloseTransition,
    Session,
    sessionCapabilities,
    sessionStartupFailure,
    BackendEvent (..),
    BackendOutput (..),
    OutputChannel (..),
    BackendOutcome (..),
    FailureKind (..),
    BackendEvidence (..),
    BackendContextUsage (..),
    BareConfig (..),
    defaultBareConfig,
    hermesBackend,
    kimiBackend,
    dshBackend,
    dshAcpBackend,
    dshAcpBackendWith,
    dshAcpBackendFromConfig,
    commandBackend,
    processBackend,
    directHttpBackend,
    gatewayBackend,
    acpBackend,
    openBackend,
    sendSession,
    nextEvent,
    recoverSession,
    cancelSession,
    closeSession,
    CliRun (..),
    RunInput (..),
    RunResult (..),
    RunReport (..),
    CliLegs (..),
    decodeRunReport,
    runCliResult,
    applyCliPersistence,
    cliPreSpawn,
    runCliWith,
    GatewayTurn (..),
    gatewayTurnStart,
    gatewayTurnEvent,
    gatewayTurnEvents,
    gatewayDone,
    gatewayEofOutcome,
    GatewayStream (..),
    GatewayRead (..),
    GatewayOpenError (..),
    GatewayLegs (..),
    gatewayOpenOutcome,
    runGatewayWith,
    HttpClassified (..),
    classifyHttpResponse,
    httpFailure,
    httpTransportFailure,
    httpRequestFor,
    HttpLegs (..),
    runHttpWith,
    AcpAdapterError (..),
    acpAdapterFailure,
    acpPromptOutcome,
    acpEvidence,
    acpInitializeOutcome,
    acpNewSessionResult,
    acpResumeSessionResult,
    AcpCloseDecision (..),
    acpCloseDecision,
    AcpAdapterLegs (..),
    acpApplyClose,
    acpUpdateOutput,
    acpAdapterProtocolOutput,
    acpPromptOutputs,
    driveAcpBody,
    runAcpPromptBody,
  )
where

import Circuit.Category (K (..))
import Circuit.Channel (Channel (..), Moore)
import Circuit.Parser.Json (Json (..), decodeJson, encodeJson)
import Control.Applicative ((<|>))
import Control.Concurrent (Chan, MVar, forkIO, modifyMVar, modifyMVar_, newChan, newEmptyMVar, newMVar, putMVar, readChan, readMVar, threadDelay, writeChan)
import Control.Exception (AsyncException, IOException, SomeException, bracket, catch, displayException, finally, fromException, onException, throwIO, try)
import Control.Monad (forM_, unless, void, when)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC8
import Data.ByteString.Lazy qualified as BL
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Maybe (fromMaybe, isJust, listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.IO qualified as TIO
import Data.Vector qualified as V
import FreeAgent.Backend.Acp (AcpClient, AcpConfig (..), AcpConfigOption (..), AcpEmission (..), AcpProfile (..), AcpProtocolError, AcpSelection (..), AcpSessionInfo (..), AcpTurnPolicy (..), DshAct (..), DshBodyTyped (..), DshChannel (..), Frame (..), PromptResult, SessionId, Update (..), acpApplySelection, acpCancel, acpCloseSession, acpConfig, acpConfigOptionsFromResponse, acpInitialize, acpNewSessionInfo, acpResumeSession, classifyFrame, closeAcp, closeDshChannel, defaultAcpConfig, dshAcpProfile, dshBodyTyped, dshPromptLegs, emptyAcpSelection, frameUpdate, jsonToInt, openAcp, openDshChannel, prMessages, prReply, prStopReason, prThoughts, prUpdates, promptResult, renderAcpProtocolError)
import FreeAgent.Backend.Cli (Cli (..), StderrPolicy (..), cliCeiling, cliDetached, cliExhausted, cliInterrupted, cliScrub, cliStale, dshCli, hermesCli, kimiCli, routeStderr)
import FreeAgent.Backend.Gateway (GatewayClient (..), GatewayConfig (..), SseEvent (..), SseFold (..), appendSseRaw, emptySseFold, foldSseEvent, openGateway, parseSseFrame)
import FreeAgent.Backend.StdPorts (frameAgent, sseMarks)
import Network.HTTP.Client hiding (defaultRequest)
import Network.HTTP.Client.TLS (tlsManagerSettings)
import Network.HTTP.Types.Status (statusCode)
import System.Directory (createDirectoryIfMissing, doesFileExist, makeAbsolute, removeFile)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, (-<.>))
import System.IO (Handle, hClose, hPutStr)
import System.Posix.Signals (Signal, nullSignal, sigKILL, sigTERM, signalProcessGroup)
import System.Posix.Types (ProcessGroupID)
import System.Process (CreateProcess (..), ProcessHandle, StdStream (CreatePipe), createProcess, getPid, getProcessExitCode, proc, terminateProcess, waitForProcess)
import System.Process qualified as Process

-- | Backend implementation selected by a constructor.
data BackendKind
  = HermesBackend
  | KimiBackend
  | DshBackend
  | CommandBackend
  | CustomProcessBackend
  | DirectHttpBackend
  | GatewayBackend
  | AcpBackend
  | DshAcpBackend
  deriving (Eq, Show)

-- | Session continuity actually supported by the backend.
data SessionSupport = NoSessions | FileSessions | ServerSessions
  deriving (Eq, Show)

-- | How output events become observable.
data EventDelivery = OneShot | CollectedEvents | IncrementalEvents
  deriving (Eq, Show)

-- | Observable capabilities; no streaming or cancellation is inferred from I/O.
data BackendCapabilities = BackendCapabilities
  { backendKind :: BackendKind,
    backendSessions :: SessionSupport,
    backendDelivery :: EventDelivery,
    backendCancellation :: Bool
  }
  deriving (Eq, Show)

-- | Session choice for one process invocation.
data BackendSession
  = -- | Read the configured session file when the backend has one.
    AutomaticSession
  | -- | Do not present a stored session id.
    FreshSession
  | -- | Present this session id without reading the session file.
    ResumeSession Text
  deriving (Eq, Show)

-- | One input and its session choice.
data BackendRequest = BackendRequest
  { requestText :: Text,
    requestSession :: BackendSession
  }
  deriving (Eq, Show)

-- | Automatic stored-session behaviour where supported, no session otherwise.
defaultRequest :: Text -> BackendRequest
defaultRequest text = BackendRequest text AutomaticSession

-- | Why an input was not started.
data SendError = SendActive | SendClosed | SendUnsupportedSession | SendUnsupportedRecovery
  deriving (Eq, Show)

-- | Output is content; it is not a terminal outcome.
data BackendOutput = BackendOutput
  { outputChannel :: OutputChannel,
    outputText :: Text
  }
  deriving (Eq, Show)

data OutputChannel
  = ReplyOutput
  | ThoughtOutput
  | ToolOutput
  | DeltaOutput
  | UsageOutput
  | StdoutOutput
  | StderrOutput
  | RawOutput
  deriving (Eq, Show)

-- | Latest context occupancy supplied by an ACP @usage_update@. This is a
-- refresh/compaction signal, not a C/F/O cost identity; dsh's session events
-- retain the per-request token split when the ACP wire supplies only occupancy.
data BackendContextUsage = BackendContextUsage
  { contextUsedTokens :: Int,
    contextSizeTokens :: Maybe Int
  }
  deriving (Eq, Show)

-- | Evidence retained at settlement. Fields not supplied by a backend stay empty.
data BackendEvidence = BackendEvidence
  { evidenceExitCode :: Maybe Int,
    evidenceSessionId :: Maybe Text,
    evidenceRawOutput :: Text,
    evidenceStopReason :: Maybe Text,
    evidenceUsage :: Maybe Text,
    evidenceContextUsage :: Maybe BackendContextUsage
  }
  deriving (Eq, Show)

-- | Failure mechanism, distinct from stale/interrupted/exhausted/ceiling outcomes.
data FailureKind
  = SpawnFailure
  | ProcessFailure
  | HttpFailure Int
  | DecodeFailure
  | ProtocolFailure
  | TimeoutFailure
  | EmptyReply
  deriving (Eq, Show)

-- | Observed outcome for one input. 'Detached' ends the local observation,
-- not the accepted backend turn; its result remains unknown.
data BackendOutcome
  = Completed BackendEvidence
  | -- | The accepted turn may still be running; its result is unknown.
    Detached Text BackendEvidence
  | Cancelled BackendEvidence
  | Failed FailureKind Text BackendEvidence
  | Stale Text BackendEvidence
  | Exhausted Text BackendEvidence
  | Interrupted Text BackendEvidence
  | Ceiling Text BackendEvidence
  | Unavailable Text
  deriving (Eq, Show)

-- | Zero or more outputs precede one terminal outcome for each accepted input.
data BackendEvent
  = Output BackendOutput
  | Settled BackendOutcome
  deriving (Eq, Show)

-- | Connection configuration for a direct API backend.
data BareConfig = BareConfig
  { agentName :: Text,
    baseUrl :: Text,
    model :: Text,
    key :: Text
  }
  deriving (Show, Eq)

-- | Defaults for an OpenAI-compatible DeepSeek backend.
defaultBareConfig :: BareConfig
defaultBareConfig =
  BareConfig
    { agentName = "agent",
      baseUrl = "https://api.deepseek.com/v1",
      model = "deepseek-v4-pro",
      key = ""
    }

-- | Constructor configuration, before resources are opened.
data Backend
  = ProcessBackend BackendKind Cli
  | DirectHttp BareConfig Text
  | Gateway GatewayConfig Text
  | Acp AcpConfig Int Text
  | DshAcp AcpConfig Int Text FilePath

hermesBackend :: Maybe Text -> Maybe Text -> Maybe Text -> Bool -> FilePath -> Backend
hermesBackend model provider reasoning yolo sessionFile =
  ProcessBackend HermesBackend (hermesCli model provider reasoning yolo sessionFile)

kimiBackend :: Maybe Text -> Maybe Text -> FilePath -> Backend
kimiBackend model provider sessionFile =
  ProcessBackend KimiBackend (kimiCli model provider sessionFile)

dshBackend :: Maybe Text -> FilePath -> Maybe FilePath -> FilePath -> Backend
dshBackend card basePatch modelPatch sessionFile =
  ProcessBackend DshBackend (dshCli card basePatch modelPatch sessionFile)

-- | Persistent dsh through ACP, with its workspace, session store, raw-frame
-- transcript, and patch route pinned independently of the bus root and
-- launcher's environment. The card is presented on a newly created session,
-- not replayed on resume.
dshAcpBackend :: Maybe Text -> FilePath -> Maybe FilePath -> FilePath -> FilePath -> FilePath -> Backend
dshAcpBackend card basePatch modelPatch workspace dshHome sessionFile =
  dshAcpBackendWith emptyAcpSelection card basePatch modelPatch workspace dshHome sessionFile

-- | Persistent dsh ACP with explicit per-session route\/model and reasoning
-- selection applied and verified before any prompt is sent.
dshAcpBackendWith :: AcpSelection -> Maybe Text -> FilePath -> Maybe FilePath -> FilePath -> FilePath -> FilePath -> Backend
dshAcpBackendWith selection card basePatch modelPatch workspace dshHome sessionFile =
  DshAcp config 600_000_000 (fromMaybe "" card) sessionFile
  where
    config =
      defaultAcpConfig
        { acpCommand = "dsh",
          acpArgs =
            ["acp", "--patch", basePatch]
              <> maybe [] (\path -> ["--patch", path]) modelPatch,
          acpWorkDir = workspace,
          acpEnv = [("DSH_HOME", dshHome)],
          acpTranscript = Just (sessionFile -<.> "acp.jsonl"),
          acpProfile = dshAcpProfile,
          acpSelection = selection
        }

-- | Persistent ACP session backend from an explicit configuration.
dshAcpBackendFromConfig :: AcpConfig -> Int -> Text -> FilePath -> Backend
dshAcpBackendFromConfig = DshAcp

-- | A generic process recipe, kept separate from the named backend constructors.
processBackend :: Cli -> Backend
processBackend = ProcessBackend CustomProcessBackend

-- | An external command receives fixed argv followed by the whole input.
commandBackend :: FilePath -> [String] -> Backend
commandBackend command args =
  ProcessBackend CommandBackend $
    Cli
      { cliCommand = command,
        cliArgv = \prompt _ -> args <> [T.unpack prompt],
        cliStdin = const "",
        cliSessionFile = "",
        cliSessionId = const Nothing,
        cliStale = \_ _ -> False,
        cliExhausted = \_ _ -> False,
        cliScrub = T.strip,
        cliStderr = StderrMerge,
        cliStderrTee = Nothing,
        cliSessionReport = Nothing,
        cliRecoveryArgv = Nothing
      }

directHttpBackend :: BareConfig -> Text -> Backend
directHttpBackend = DirectHttp

gatewayBackend :: GatewayConfig -> Text -> Backend
gatewayBackend = Gateway

acpBackend :: AcpConfig -> Int -> Text -> Backend
acpBackend = Acp

-- | An open backend session. Use 'sendSession' and 'nextEvent' for its two legs.
data Session = Session
  { sessionCapabilities :: BackendCapabilities,
    sessionStartupFailure :: Maybe BackendOutcome,
    sessionSend :: BackendRequest -> IO (Either SendError ()),
    sessionNext :: IO BackendEvent,
    sessionRecover :: IO (Either SendError ()),
    sessionCancel :: IO Bool,
    sessionClose :: IO ()
  }

-- | Visible session lifecycle. 'SessionClosed' may still carry an active
-- handle until that worker settles (non-cancellable close or an ACP error
-- path that closes the session while the turn is finishing); send never
-- reopens it, and the handle moves to 'Nothing' at settlement.
data SessionPhase
  = SessionIdle
  | SessionActive
  | SessionClosed
  deriving (Eq, Show)

-- | Pure session envelope: phase plus the active turn handle. Resource-like
-- handle lifecycle is @Nothing -> Just handle -> Nothing@.
data SessionEnvelope h = SessionEnvelope
  { sessionPhase :: SessionPhase,
    sessionHandle :: Maybe h
  }
  deriving (Eq, Show)

-- | One request entering the session envelope: a user send or a no-prompt
-- recovery attempt.
data SessionRequest
  = SessionSend BackendRequest
  | SessionRecover
  deriving (Eq, Show)

-- | Named effect legs of a session envelope. Spawn starts a worker for one
-- accepted request, emit publishes an event, stop/cancel signals the active
-- turn, wait done waits and returns its outcome, close resource releases the
-- outer resource, and onError maps a worker exception to a backend outcome.
data SessionLegs m h = SessionLegs
  { sessionSpawn :: SessionRequest -> h -> m (),
    sessionEmit :: BackendEvent -> m (),
    sessionStop :: h -> m (),
    sessionWaitDone :: h -> m BackendOutcome,
    sessionCloseResource :: m (),
    sessionOnError :: SessionRequest -> Text -> BackendOutcome
  }

-- | Rejected envelope move (output or settlement without an active handle).
data SessionStepError
  = SessionNotActive
  deriving (Eq, Show)

-- | Pure close plan: prepared visible state, optional cancel handle, and
-- whether this close owns the close-resource effect.
data SessionClosePlan h = SessionClosePlan
  { sessionClosePrepared :: SessionEnvelope h,
    sessionCloseCancel :: Maybe h,
    sessionCloseResourceNow :: Bool
  }
  deriving (Eq, Show)

-- | An open, idle session envelope.
sessionIdleEnvelope :: SessionEnvelope h
sessionIdleEnvelope = SessionEnvelope SessionIdle Nothing

-- | Canonical send/recover start transition. Session-choice/recovery support
-- is checked before phase, matching the public backend contract; accepted
-- starts spawn a worker and move the envelope to an active handle.
sessionStartTransition ::
  (Monad m) =>
  SessionLegs m h ->
  BackendCapabilities ->
  Bool ->
  h ->
  SessionEnvelope h ->
  SessionRequest ->
  m (Either SendError (SessionEnvelope h))
sessionStartTransition legs caps recoveryAvailable handle envelope request =
  case decision of
    Left err -> pure (Left err)
    Right () -> do
      sessionSpawn legs request handle
      pure (Right envelope {sessionPhase = SessionActive, sessionHandle = Just handle})
  where
    allowed = case sessionHandle envelope of
      Just _ -> Left SendActive
      Nothing -> case sessionPhase envelope of
        SessionClosed -> Left SendClosed
        SessionIdle -> Right ()
        SessionActive -> Left SendActive
    decision = case request of
      SessionSend backendRequest
        | not (sessionChoiceSupported (backendSessions caps) (requestSession backendRequest)) ->
            Left SendUnsupportedSession
        | otherwise -> allowed
      SessionRecover
        | not recoveryAvailable -> Left SendUnsupportedRecovery
        | otherwise -> allowed

-- | Canonical output transition: outputs are only emitted while a turn handle
-- is active, before settlement.
sessionOutput ::
  (Monad m) =>
  SessionLegs m h ->
  SessionEnvelope h ->
  BackendOutput ->
  m (Either SessionStepError (SessionEnvelope h))
sessionOutput legs envelope output = case sessionHandle envelope of
  Nothing -> pure (Left SessionNotActive)
  Just _ -> do
    sessionEmit legs (Output output)
    pure (Right envelope)

-- | Canonical settlement transition: emits one terminal event after prior
-- outputs, clears the active handle, and leaves a closed envelope closed.
-- A second settlement or an output after settlement finds no active handle.
sessionSettle ::
  (Monad m) =>
  SessionLegs m h ->
  SessionEnvelope h ->
  BackendOutcome ->
  m (Either SessionStepError (SessionEnvelope h))
sessionSettle legs envelope outcome = case sessionHandle envelope of
  Nothing -> pure (Left SessionNotActive)
  Just _ -> do
    sessionEmit legs (Settled outcome)
    let nextPhase = case sessionPhase envelope of
          SessionClosed -> SessionClosed
          _ -> SessionIdle
    pure (Right envelope {sessionPhase = nextPhase, sessionHandle = Nothing})

-- | Canonical cancel transition: cancel is permitted by capabilities, acts
-- only on a visible active handle, and returns True only for a Cancelled
-- outcome observed after waiting for done.
sessionCancelTransition ::
  (Monad m) =>
  SessionLegs m h ->
  BackendCapabilities ->
  SessionEnvelope h ->
  m Bool
sessionCancelTransition legs caps envelope
  | not (backendCancellation caps) = pure False
  | otherwise = case sessionHandle envelope of
      Nothing -> pure False
      Just handle -> do
        sessionStop legs handle
        outcome <- sessionWaitDone legs handle
        pure $ case outcome of
          Cancelled _ -> True
          _ -> False

-- | Pure close plan: closed idle sessions are terminal; active sessions mark
-- the envelope closed while retaining the handle until settlement, and a
-- cancellable active session plans cancel before resource close.
sessionClosePlan :: BackendCapabilities -> SessionEnvelope h -> SessionClosePlan h
sessionClosePlan caps envelope = case sessionHandle envelope of
  Nothing ->
    if sessionPhase envelope == SessionClosed
      then SessionClosePlan envelope Nothing False
      else SessionClosePlan envelope {sessionPhase = SessionClosed} Nothing True
  Just handle ->
    SessionClosePlan
      envelope {sessionPhase = SessionClosed}
      (if backendCancellation caps then Just handle else Nothing)
      (sessionPhase envelope /= SessionClosed)

-- | Execute a close plan's effect legs in order: cancel (if planned), then
-- close resource (if planned).
sessionCloseEffects ::
  (Monad m) =>
  SessionLegs m h ->
  BackendCapabilities ->
  SessionClosePlan h ->
  m ()
sessionCloseEffects legs caps plan = do
  forM_ (sessionCloseCancel plan) $ \_ ->
    void (sessionCancelTransition legs caps (sessionClosePrepared plan))
  when (sessionCloseResourceNow plan) (sessionCloseResource legs)

-- | Finish a close plan against the current envelope without regressing a
-- concurrent worker settlement (a cancelled close forces the terminal state;
-- a non-cancellable close preserves the handle until its worker settles).
sessionCloseFinalize :: SessionClosePlan h -> SessionEnvelope h -> SessionEnvelope h
sessionCloseFinalize plan current = case sessionCloseCancel plan of
  Just _ -> current {sessionPhase = SessionClosed, sessionHandle = Nothing}
  Nothing -> current {sessionPhase = SessionClosed}

-- | Shared close transition for a pure/scripted interpretation.
sessionCloseTransition ::
  (Monad m) =>
  SessionLegs m h ->
  BackendCapabilities ->
  SessionEnvelope h ->
  m (SessionEnvelope h)
sessionCloseTransition legs caps envelope = do
  let plan = sessionClosePlan caps envelope
  sessionCloseEffects legs caps plan
  pure (sessionCloseFinalize plan (sessionClosePrepared plan))

-- | Mark a session closed while preserving any active handle for settlement
-- (the ACP runner closes its outer client on protocol error/timeout).
sessionMarkClosed :: SessionEnvelope h -> SessionEnvelope h
sessionMarkClosed envelope = envelope {sessionPhase = SessionClosed}

data Active = Active
  { activeCancelled :: IORef Bool,
    activeKilled :: IORef Bool,
    activeProcess :: IORef (Maybe ProcessHandle),
    activeGroup :: IORef (Maybe ProcessGroupID),
    activeCancel :: IORef (IO ()),
    activeDone :: MVar (),
    activeOutcome :: MVar BackendOutcome
  }

data SessionState = SessionState
  { stateCapabilities :: BackendCapabilities,
    stateEnvelope :: MVar (SessionEnvelope Active),
    stateRun :: SessionState -> Active -> BackendRequest -> IO BackendOutcome,
    stateRecoveryRun :: Maybe (SessionState -> Active -> IO BackendOutcome),
    stateLegs :: SessionLegs IO Active
  }

sendSession :: Session -> BackendRequest -> IO (Either SendError ())
sendSession = sessionSend

nextEvent :: Session -> IO BackendEvent
nextEvent = sessionNext

-- | Reattach to the stored session without submitting user text. Unsupported
-- backends refuse before creating an active worker.
recoverSession :: Session -> IO (Either SendError ())
recoverSession = sessionRecover

-- | A raw backend channel with a typed send result and independent event leg.
type BackendAgent arr session =
  Channel (,) (,) session (Either SendError session) session session arr Text BackendEvent

-- | Expose one session-choice policy through the raw backend channel.
backendAgent :: BackendSession -> BackendAgent (K IO) Session
backendAgent sessionChoice =
  Channel
    (K (\(session, prompt) -> fmap (session <$) (sendSession session (BackendRequest prompt sessionChoice))))
    (K (\session -> (session,) <$> nextEvent session))

-- | Cancel the active process and wait for its terminal evidence.
-- Returns true only when the recorded outcome is 'Cancelled'.
cancelSession :: Session -> IO Bool
cancelSession = sessionCancel

-- | Close local/session resources. This does not claim per-turn cancellation
-- for backends whose capabilities say they have none. For ACP/DSH it is the
-- outer client/native-session close owner paired with 'openAcpBackend'; the
-- prompt-turn 'dshRelease' leg only drops the lease on that outer client.
closeSession :: Session -> IO ()
closeSession = sessionClose

newActive :: IO Active
newActive =
  Active
    <$> newIORef False
    <*> newIORef False
    <*> newIORef Nothing
    <*> newIORef Nothing
    <*> newIORef (pure ())
    <*> newEmptyMVar
    <*> newEmptyMVar

emptyEvidence :: BackendEvidence
emptyEvidence = BackendEvidence Nothing Nothing "" Nothing Nothing Nothing

capabilitiesFor :: Backend -> BackendCapabilities
capabilitiesFor backend = case backend of
  ProcessBackend kind _ ->
    BackendCapabilities
      { backendKind = kind,
        backendSessions = if kind == CommandBackend then NoSessions else FileSessions,
        backendDelivery = OneShot,
        backendCancellation = True
      }
  DirectHttp {} -> BackendCapabilities DirectHttpBackend NoSessions OneShot False
  Gateway {} -> BackendCapabilities GatewayBackend ServerSessions IncrementalEvents False
  Acp cfg _ _ ->
    if acpProfileIncremental (acpProfile cfg)
      then BackendCapabilities DshAcpBackend ServerSessions IncrementalEvents True
      else BackendCapabilities AcpBackend ServerSessions CollectedEvents False
  DshAcp cfg _ _ _ ->
    if acpProfileIncremental (acpProfile cfg)
      then BackendCapabilities DshAcpBackend ServerSessions IncrementalEvents True
      else BackendCapabilities DshAcpBackend ServerSessions CollectedEvents False

-- | Open configured resources. Open failures become a closed session with one
-- terminal event, so environment failure is observable through the same leg.
openBackend :: Backend -> IO Session
openBackend backend = case backend of
  ProcessBackend _ cli ->
    newSession
      (capabilitiesFor backend)
      (pure ())
      (runProcess cli)
      (if isJust (cliRecoveryArgv cli) then Just (runRecovery cli) else Nothing)
  DirectHttp cfg systemPrompt -> do
    opened <- trySync $ do
      manager <- newManager tlsManagerSettings
      request <- parseRequest (T.unpack (baseUrl cfg <> "/chat/completions"))
      pure (manager, request)
    case opened of
      Left err -> failedSession (capabilitiesFor backend) (Unavailable err)
      Right (manager, request) ->
        newSession (capabilitiesFor backend) (pure ()) (runHttp cfg systemPrompt manager request) Nothing
  Gateway cfg systemPrompt -> do
    opened <- trySync (openGateway cfg)
    case opened of
      Left err -> failedSession (capabilitiesFor backend) (Unavailable err)
      Right client ->
        newSession (capabilitiesFor backend) (pure ()) (runGateway systemPrompt client) Nothing
  Acp cfg micros systemPrompt ->
    openAcpBackend backend cfg micros systemPrompt Nothing (acpProfileIncremental (acpProfile cfg))
  DshAcp cfg micros systemPrompt sessionFile ->
    openAcpBackend backend cfg micros systemPrompt (Just sessionFile) (acpProfileIncremental (acpProfile cfg))

-- | Open the outer ACP client process and native session (fresh or stored
-- resume), apply selection, persist the session id, and return a Session whose
-- 'closeSession' owns native-session/process close across turns. The
-- prompt-turn acquire/release legs in "FreeAgent.Backend.Acp" are only a lease
-- on this outer client; open/close there move visible channel handle state.
openAcpBackend :: Backend -> AcpConfig -> Int -> Text -> Maybe FilePath -> Bool -> IO Session
openAcpBackend backend cfg micros systemPrompt sessionFile cancellable = do
  workspace <- makeAbsolute (acpWorkDir cfg)
  let config = cfg {acpWorkDir = workspace}
  stored <- maybe (pure Nothing) readWirePostSession sessionFile
  opened <- trySync (openAcp config)
  case opened of
    Left err -> failedSession (capabilitiesFor backend) (Unavailable err)
    Right client -> do
      initial <- trySync (startAcpSession client micros workspace stored)
      case initial of
        Left err -> do
          closeAcp client
          failedSession (capabilitiesFor backend) (Failed ProtocolFailure err emptyEvidence)
        Right (Left outcome) -> do
          closeAcp client
          failedSession (capabilitiesFor backend) outcome
        Right (Right ((sid, configOptions), fresh)) -> do
          let profile = acpProfile config
              closeAcpSession =
                do
                  when (acpProfileCloseSession profile) $
                    void (try @SomeException (acpCloseSession client (min micros 5_000_000) sid))
                  catch (closeAcp client) (\(_ :: IOException) -> pure ())
          selected <- trySync (acpApplySelection client micros sid configOptions)
          let selectionFailed err = do
                closeAcpSession
                failedSession
                  (capabilitiesFor backend)
                  ( Failed
                      ProtocolFailure
                      ("ACP configuration selection failed: " <> err)
                      emptyEvidence {evidenceSessionId = Just sid}
                  )
          case selected of
            Left err -> selectionFailed err
            Right (Left err) -> selectionFailed err
            Right (Right _) -> do
              persisted <-
                case sessionFile of
                  Just path -> trySync (writeWirePostSession path sid)
                  Nothing -> pure (Right ())
              case persisted of
                Left err -> do
                  closeAcpSession
                  failedSession (capabilitiesFor backend) (Unavailable err)
                Right () -> do
                  cardState <-
                    if cancellable
                      then Just <$> newIORef fresh
                      else pure Nothing
                  newSession
                    (capabilitiesFor backend)
                    closeAcpSession
                    (runAcp micros systemPrompt client sid cancellable cardState)
                    Nothing

failedSession :: BackendCapabilities -> BackendOutcome -> IO Session
failedSession caps outcome = do
  events <- newChan
  writeChan events (Settled outcome)
  closed <- newIORef True
  pure
    Session
      { sessionCapabilities = caps,
        sessionStartupFailure = Just outcome,
        sessionSend = \_ -> pure (Left SendClosed),
        sessionNext = readChan events,
        sessionRecover = pure (Left SendUnsupportedRecovery),
        sessionCancel = pure False,
        sessionClose = writeIORef closed True
      }

newSession ::
  BackendCapabilities ->
  IO () ->
  (SessionState -> Active -> BackendRequest -> IO BackendOutcome) ->
  Maybe (SessionState -> Active -> IO BackendOutcome) ->
  IO Session
newSession caps closeResource run recoveryRun = do
  events <- newChan
  envelope <- newMVar sessionIdleEnvelope
  let legs =
        SessionLegs
          { sessionSpawn = spawn,
            sessionEmit = writeChan events,
            sessionStop = stopActive,
            sessionWaitDone = waitActive,
            sessionCloseResource = closeResource,
            sessionOnError = onError
          }
      state =
        SessionState
          { stateCapabilities = caps,
            stateEnvelope = envelope,
            stateRun = run,
            stateRecoveryRun = recoveryRun,
            stateLegs = legs
          }
      spawn request turn = void (forkIO (worker state turn request))
      stopActive turn = do
        writeIORef (activeCancelled turn) True
        process <- readIORef (activeProcess turn)
        group <- readIORef (activeGroup turn)
        forM_ process $ \handle ->
          void (terminateCliProcessGroup (activeKilled turn) group handle)
        cancelAction <- readIORef (activeCancel turn)
        catch cancelAction (\(_ :: IOException) -> pure ())
      waitActive turn = do
        readMVar (activeDone turn)
        readMVar (activeOutcome turn)
      onError request err = case request of
        SessionSend _ -> Failed ProcessFailure err emptyEvidence
        SessionRecover -> Detached ("reattachment exception: " <> err) emptyEvidence
      start request =
        modifyMVar envelope $ \current -> do
          turn <- newActive
          result <-
            sessionStartTransition
              legs
              caps
              (isJust recoveryRun)
              turn
              current
              request
          pure $ case result of
            Left err -> (current, Left err)
            Right next -> (next, Right ())
      send request = start (SessionSend request)
      recover = start SessionRecover
      cancel = do
        current <- readMVar envelope
        sessionCancelTransition legs caps current
      close = do
        plan <-
          modifyMVar envelope $ \current ->
            let prepared = sessionClosePlan caps current
             in pure (sessionClosePrepared prepared, prepared)
        sessionCloseEffects legs caps plan
        modifyMVar_ envelope $ \current ->
          pure (sessionCloseFinalize plan current)
  pure (Session caps Nothing send (readChan events) recover cancel close)

worker :: SessionState -> Active -> SessionRequest -> IO ()
worker state turn request = do
  let legs = stateLegs state
      action = case request of
        SessionSend backendRequest -> stateRun state state turn backendRequest
        SessionRecover -> case stateRecoveryRun state of
          Just recoveryRun -> recoveryRun state turn
          Nothing -> pure (Detached "no recovery recipe" emptyEvidence)
  result <- trySync action
  let outcome = case result of
        Left err -> sessionOnError legs request err
        Right value -> value
  modifyMVar_ (stateEnvelope state) $ \current -> do
    settled <- sessionSettle legs current outcome
    pure $ case settled of
      Right next -> next
      Left _ -> current
  putMVar (activeOutcome turn) outcome
  putMVar (activeDone turn) ()

sessionChoiceSupported :: SessionSupport -> BackendSession -> Bool
sessionChoiceSupported support choice = case (support, choice) of
  (NoSessions, ResumeSession _) -> False
  (NoSessions, _) -> True
  (FileSessions, _) -> True
  -- ServerSessions binds the session when the backend is opened (stored
  -- session file or fresh); switching or naming a session per turn would
  -- require a multi-session connection envelope. Keep explicit FreshSession /
  -- ResumeSession as a named capability boundary for now; native resume is
  -- exercised through the stored session file at open time.
  (ServerSessions, AutomaticSession) -> True
  (ServerSessions, _) -> False

trySync :: IO a -> IO (Either Text a)
trySync action = do
  result <- try @SomeException action
  case result of
    Right value -> pure (Right value)
    Left err
      | isJust (fromException err :: Maybe AsyncException) -> throwIO err
      | otherwise -> pure (Left (T.pack (displayException err)))

-- Process execution ---------------------------------------------------------

data RunReport = RunReport
  { reportSession :: Maybe Text,
    reportPartial :: Bool,
    reportInterrupted :: Bool,
    reportExitReason :: Maybe Text
  }
  deriving (Eq, Show)

decodeRunReport :: BS.ByteString -> Maybe RunReport
decodeRunReport bytes = case decodeJson bytes of
  Right (JObject fields) ->
    Just
      ( RunReport
          (reportText "session_id" fields)
          (fromMaybe False (reportBool "partial" fields))
          (fromMaybe False (reportBool "interrupted" fields))
          (reportText "turn_exit_reason" fields)
      )
  _ -> Nothing
  where
    reportText key fields = case lookup key fields of
      Just (JString value) -> Just value
      _ -> Nothing
    reportBool key fields = case lookup key fields of
      Just (JBool value) -> Just value
      _ -> Nothing

-- | Pure description of one CLI invocation before the process is spawned:
-- recipe, resolved argv/stdin, stored session id and recovery flag.
data CliRun = CliRun
  { cliRunRecipe :: Cli,
    cliRunArgv :: [String],
    cliRunStdin :: String,
    cliRunStored :: Maybe Text,
    cliRunRecovering :: Bool
  }

-- | Observed result of one spawned CLI process plus the cancellation flag
-- sampled after it exits.
data RunInput = RunInput
  { runExit :: ExitCode,
    runStdout :: Text,
    runStderr :: Text,
    runReportRaw :: Maybe Text,
    runReport :: Maybe RunReport,
    runCancelled :: Bool,
    runKilled :: Bool
  }
  deriving (Eq, Show)

-- | Pure result of one CLI run: terminal outcome, routed output emissions,
-- evidence, session-write decision, and stderr-tee decision.
data RunResult = RunResult
  { runResultOutcome :: BackendOutcome,
    runResultOutputs :: [BackendOutput],
    runResultEvidence :: BackendEvidence,
    runResultSessionWrite :: Maybe Text,
    runResultTee :: Maybe (FilePath, Text),
    runResultReply :: Text,
    runResultStdout :: Text,
    runResultStderr :: Text
  }
  deriving (Eq, Show)

-- | Pure CLI run transition shared by pure and production interpretations.
-- Routes stderr, builds evidence, chooses the precedence-ordered outcome,
-- selects emitted outputs, and decides session persistence and stderr tee.
runCliResult :: CliRun -> RunInput -> RunResult
runCliResult run input =
  let cli = cliRunRecipe run
      out = runStdout input
      err = runStderr input
      raw = out <> err
      routed = routeStderr (cliStderr cli) err
      reply = cliScrub cli (out <> routed)
      sid = (runReport input >>= reportSession) <|> cliSessionId cli raw
      code = runExit input
      exit = case code of ExitSuccess -> 0; ExitFailure n -> n
      evidence =
        BackendEvidence
          (Just exit)
          sid
          raw
          (runReport input >>= reportExitReason)
          (runReportRaw input)
          Nothing
      ceilingByReport = code == ExitFailure 2 && maybe False reportPartial (runReport input)
      interruptedByReport = maybe False reportInterrupted (runReport input)
      staleResponse = not (cliRunRecovering run) && isJust (cliRunStored run) && cliStale cli code raw
      finishedNormally =
        code == ExitSuccess
          && not interruptedByReport
          && not ceilingByReport
          && not (cliReportCancelled (runReport input))
          && not (cliInterrupted code raw)
          && not staleResponse
          && not (cliCeiling code raw)
          && not (cliExhausted cli code raw)
          && not (cliDetached code raw)
      abortedByCancellation = runCancelled input && runKilled input && not finishedNormally
      outcome
        | abortedByCancellation = Cancelled evidence
        | staleResponse = Stale raw evidence
        | cliCeiling code raw || ceilingByReport = Ceiling raw evidence
        | cliInterrupted code raw || interruptedByReport = Interrupted raw evidence
        | cliExhausted cli code raw = Exhausted raw evidence
        | cliDetached code raw = Detached raw evidence
        | code /= ExitSuccess =
            Failed ProcessFailure ("process exited " <> T.pack (show exit)) evidence
        | otherwise = Completed evidence
   in RunResult
        { runResultOutcome = outcome,
          runResultOutputs = cliOutputs outcome reply out err,
          runResultEvidence = evidence,
          runResultSessionWrite = sid,
          runResultTee = fmap (\path -> (path, err)) (cliStderrTee cli),
          runResultReply = reply,
          runResultStdout = out,
          runResultStderr = err
        }

cliOutputs :: BackendOutcome -> Text -> Text -> Text -> [BackendOutput]
cliOutputs outcome reply out err = case outcome of
  Completed _ -> [BackendOutput ReplyOutput reply | not (T.null reply)]
  _ ->
    [BackendOutput StdoutOutput out | not (T.null out)]
      <> [BackendOutput StderrOutput err | not (T.null err)]

-- | Fold the session-persistence effect result into a run result. A write
-- failure qualifies a Detached outcome and converts every other outcome into
-- a ProcessFailure, re-routing outputs for the changed outcome.
applyCliPersistence :: RunResult -> Either Text () -> RunResult
applyCliPersistence result persisted = case persisted of
  Right () -> result
  Left err ->
    let outcome = case runResultOutcome result of
          Detached why evidence ->
            Detached (why <> "; session persistence failed: " <> err) evidence
          _ -> Failed ProcessFailure err (runResultEvidence result)
     in result
          { runResultOutcome = outcome,
            runResultOutputs =
              cliOutputs outcome (runResultReply result) (runResultStdout result) (runResultStderr result)
          }

-- | Pure pre-spawn cancellation decision: a cancelled turn settles without
-- spawning, reading, persisting, or emitting.
cliPreSpawn :: Bool -> Maybe BackendOutcome
cliPreSpawn cancelled
  | cancelled = Just (Cancelled emptyEvidence)
  | otherwise = Nothing

-- | Named effect legs of one CLI process run. Spawn acquires the process and
-- its pipe pumps, write feeds stdin, read joins drained stdout/stderr, wait
-- reaps the exit code, terminate signals it, tee appends the raw stderr log,
-- persist writes the session id, and emit routes one output event. The
-- report/cancellation legs expose the remaining primitives the runner needs
-- without owning outcome or persistence policy.
data CliLegs m h = CliLegs
  { cliSpawn :: FilePath -> [String] -> m (Either Text h),
    cliWrite :: h -> String -> m (),
    cliRead :: h -> m (Text, Text),
    cliWait :: h -> m ExitCode,
    cliTerminate :: h -> m (),
    cliCleanup :: h -> m (),
    cliTee :: FilePath -> Text -> m (),
    cliPersist :: FilePath -> Text -> m (Either Text ()),
    cliEmit :: BackendOutput -> m (),
    cliCancelled :: m Bool,
    cliKilled :: m Bool,
    cliClearReport :: Maybe FilePath -> m (),
    cliReadReport :: Maybe FilePath -> m (Maybe Text, Maybe RunReport)
  }

-- | Drive one CLI run over named legs. The runner sequences effect
-- primitives and delegates outcome, routing, evidence, session-write and tee
-- decisions to 'runCliResult' and 'applyCliPersistence'.
runCliWith :: (Monad m) => CliLegs m h -> CliRun -> m BackendOutcome
runCliWith legs run0 = do
  cancelledFirst <- cliCancelled legs
  case cliPreSpawn cancelledFirst of
    Just outcome -> pure outcome
    Nothing -> do
      cliClearReport legs (cliSessionReport (cliRunRecipe run0))
      spawned <- cliSpawn legs (cliCommand (cliRunRecipe run0)) (cliRunArgv run0)
      case spawned of
        Left err -> pure (Unavailable err)
        Right handle -> runCliHandle legs run0 handle

runCliHandle :: (Monad m) => CliLegs m h -> CliRun -> h -> m BackendOutcome
runCliHandle legs run0 handle = do
  cancelledNow <- cliCancelled legs
  when cancelledNow (cliTerminate legs handle)
  cliWrite legs handle (cliRunStdin run0)
  code <- cliWait legs handle
  (out, err) <- cliRead legs handle
  let recipe = cliRunRecipe run0
  (reportRaw, report) <- cliReadReport legs (cliSessionReport recipe)
  wasCancelled <- cliCancelled legs
  killedByCancel <- cliKilled legs
  let result = runCliResult run0 (RunInput code out err reportRaw report wasCancelled killedByCancel)
  forM_ (runResultTee result) $ \(path, errText) -> cliTee legs path errText
  persisted <- case runResultSessionWrite result of
    Nothing -> pure (Right ())
    Just sid -> cliPersist legs (cliSessionFile recipe) sid
  let finalResult = applyCliPersistence result persisted
  mapM_ (cliEmit legs) (runResultOutputs finalResult)
  pure (runResultOutcome finalResult)

runProcess :: Cli -> SessionState -> Active -> BackendRequest -> IO BackendOutcome
runProcess cli state turn request = do
  stored <- case requestSession request of
    AutomaticSession
      | backendSessions (stateCapabilities state) == FileSessions ->
          readWirePostSession (cliSessionFile cli)
    ResumeSession sid -> pure (Just sid)
    _ -> pure Nothing
  let run0 =
        CliRun
          { cliRunRecipe = cli,
            cliRunArgv = cliArgv cli (requestText request) stored,
            cliRunStdin = cliStdin cli (requestText request),
            cliRunStored = stored,
            cliRunRecovering = False
          }
  runCliIO (ioCliLegs state turn) run0

-- | Reattach through a recipe that accepts only a session id. No prompt is
-- passed on argv or stdin; a missing recipe or id leaves the outcome detached.
runRecovery :: Cli -> SessionState -> Active -> IO BackendOutcome
runRecovery cli state turn = do
  stored <- readWirePostSession (cliSessionFile cli)
  outcome <- case (stored, cliRecoveryArgv cli) of
    (Just sid, Just recoveryArgv) ->
      let run0 =
            CliRun
              { cliRunRecipe = cli,
                cliRunArgv = recoveryArgv sid,
                cliRunStdin = "",
                cliRunStored = stored,
                cliRunRecovering = True
              }
       in runCliIO (ioCliLegs state turn) run0
    _ -> pure (Detached "no stored session or no-prompt recovery recipe" emptyEvidence)
  pure $ case outcome of
    Failed kind why evidence -> Detached ("reattachment " <> T.pack (show kind) <> ": " <> why) evidence
    Stale why evidence -> Detached ("reattachment stale session: " <> why) evidence
    Unavailable why -> Detached ("reattachment unavailable: " <> why) emptyEvidence
    _ -> outcome

-- | The spawned CLI process group id (with @create_group = True@ the child
-- leads its own group so tool descendants share the group).
cliProcessGroupId :: ProcessHandle -> IO (Maybe ProcessGroupID)
cliProcessGroupId handle = fmap fromIntegral <$> getPid handle

signalCliGroup :: Signal -> ProcessGroupID -> IO Bool
signalCliGroup signal group =
  catch
    (signalProcessGroup signal group >> pure True)
    (\(_ :: IOException) -> pure False)

cliGroupAlive :: ProcessGroupID -> IO Bool
cliGroupAlive = signalCliGroup nullSignal

waitCliGroupGone :: ProcessGroupID -> Int -> IO Bool
waitCliGroupGone group attempts = do
  alive <- cliGroupAlive group
  if not alive
    then pure False
    else
      if attempts <= 0
        then pure True
        else threadDelay 20_000 >> waitCliGroupGone group (attempts - 1)

-- | Terminate a CLI process and its whole process group with a bounded TERM
-- grace period followed by KILL fallback. The killed flag is set before
-- signalling a live group so cancellation cannot lose the race against the
-- worker's classification (normal-completion evidence still takes precedence).
terminateCliProcessGroup :: IORef Bool -> Maybe ProcessGroupID -> ProcessHandle -> IO Bool
terminateCliProcessGroup killedFlag mgroup handle = do
  exitCode <- getProcessExitCode handle
  let markKilled = writeIORef killedFlag True
      fallback = case exitCode of
        Just _ -> pure False
        Nothing -> do
          markKilled
          catch (terminateProcess handle) (\(_ :: IOException) -> pure ())
          pure True
  case mgroup of
    Nothing -> fallback
    Just group -> do
      alive <- cliGroupAlive group
      if not alive
        then fallback
        else do
          markKilled
          void (signalCliGroup sigTERM group)
          stillAlive <- waitCliGroupGone group 10
          when stillAlive $ do
            void (signalCliGroup sigKILL group)
            void (waitCliGroupGone group 10)
          pure True

cleanupCliProcess :: Active -> Maybe ProcessGroupID -> ProcessHandle -> IO ()
cleanupCliProcess turn group handle = do
  void (terminateCliProcessGroup (activeKilled turn) group handle)
  catch (void (waitForProcess handle)) (\(_ :: IOException) -> pure ())
  writeIORef (activeProcess turn) Nothing
  writeIORef (activeGroup turn) Nothing

cliReportCancelled :: Maybe RunReport -> Bool
cliReportCancelled report =
  maybe
    False
    ( \run ->
        reportInterrupted run
          || maybe
            False
            ( \reason ->
                let lower = T.toLower reason
                 in lower == "cancelled"
                      || lower == "canceled"
                      || lower == "interrupted"
                      || lower == "aborted"
            )
            (reportExitReason run)
    )
    report

runCliIO :: CliLegs IO h -> CliRun -> IO BackendOutcome
runCliIO legs run0 = do
  cancelledFirst <- cliCancelled legs
  case cliPreSpawn cancelledFirst of
    Just outcome -> pure outcome
    Nothing -> do
      cliClearReport legs (cliSessionReport (cliRunRecipe run0))
      spawned <- cliSpawn legs (cliCommand (cliRunRecipe run0)) (cliRunArgv run0)
      case spawned of
        Left err -> pure (Unavailable err)
        Right handle ->
          runCliHandle legs run0 handle
            `onException` cliCleanup legs handle

data CliProcess = CliProcess
  { cliProcessHandle :: ProcessHandle,
    cliProcessStdin :: Handle,
    cliProcessOut :: MVar BS.ByteString,
    cliProcessErr :: MVar BS.ByteString
  }

ioCliLegs :: SessionState -> Active -> CliLegs IO CliProcess
ioCliLegs state turn =
  CliLegs
    { cliSpawn = spawn,
      cliWrite = write,
      cliRead = readPipes,
      cliWait = wait,
      cliTerminate = terminate,
      cliCleanup = cleanup,
      cliTee = tee,
      cliPersist = persist,
      cliEmit = \output -> emitText state (outputChannel output) (outputText output),
      cliCancelled = readIORef (activeCancelled turn),
      cliKilled = readIORef (activeKilled turn),
      cliClearReport = \mPath ->
        forM_ mPath $ \path ->
          catch (removeFile path) (\(_ :: IOException) -> pure ()),
      cliReadReport = \mPath -> maybe (pure (Nothing, Nothing)) readRunReport mPath
    }
  where
    spawn command argv = do
      created <-
        try @IOException $
          createProcess
            (proc command argv)
              { Process.std_in = CreatePipe,
                Process.std_out = CreatePipe,
                Process.std_err = CreatePipe,
                create_group = True
              }
      case created of
        Left err -> pure (Left (T.pack (displayException err)))
        Right (Just stdinH, Just stdoutH, Just stderrH, handle) -> do
          group <- cliProcessGroupId handle
          writeIORef (activeGroup turn) group
          writeIORef (activeProcess turn) (Just handle)
          outVar <- newEmptyMVar
          errVar <- newEmptyMVar
          _ <- forkIO (BS.hGetContents stdoutH >>= putMVar outVar)
          _ <- forkIO (BS.hGetContents stderrH >>= putMVar errVar)
          pure (Right (CliProcess handle stdinH outVar errVar))
        Right _ -> pure (Left "createProcess did not return all requested pipes")
    write process input =
      if null input
        then hClose (cliProcessStdin process)
        else
          void $
            forkIO $
              catch
                (hPutStr (cliProcessStdin process) input >> hClose (cliProcessStdin process))
                (\(_ :: IOException) -> pure ())
    readPipes process = do
      out <- TE.decodeUtf8 <$> readMVar (cliProcessOut process)
      err <- TE.decodeUtf8 <$> readMVar (cliProcessErr process)
      writeIORef (activeProcess turn) Nothing
      writeIORef (activeGroup turn) Nothing
      pure (out, err)
    wait process = waitForProcess (cliProcessHandle process)
    terminate process = do
      group <- readIORef (activeGroup turn)
      void (terminateCliProcessGroup (activeKilled turn) group (cliProcessHandle process))
    cleanup process = do
      group <- readIORef (activeGroup turn)
      cleanupCliProcess turn group (cliProcessHandle process)
    tee path err =
      catch
        (createDirectoryIfMissing True (takeDirectory path) >> TIO.appendFile path err)
        (\(_ :: IOException) -> pure ())
    persist path sid = do
      written <- try @IOException (writeWirePostSession path sid)
      pure $ case written of
        Right () -> Right ()
        Left err -> Left (T.pack (displayException err))

readWirePostSession :: FilePath -> IO (Maybe Text)
readWirePostSession path = do
  exists <- doesFileExist path
  if not exists
    then pure Nothing
    else do
      result <- try @SomeException (TIO.readFile path)
      pure $ case result of
        Left _ -> Nothing
        Right text -> let sid = T.strip text in if T.null sid then Nothing else Just sid

writeWirePostSession :: FilePath -> Text -> IO ()
writeWirePostSession path sid = do
  createDirectoryIfMissing True (takeDirectory path)
  TIO.writeFile path sid

readRunReport :: FilePath -> IO (Maybe Text, Maybe RunReport)
readRunReport path = do
  result <- try @IOException (BS.readFile path)
  pure $ case result of
    Left _ -> (Nothing, Nothing)
    Right bytes -> (Just (TE.decodeUtf8 bytes), decodeRunReport bytes)

emitText :: SessionState -> OutputChannel -> Text -> IO ()
emitText state channel text =
  unless (T.null text) $ do
    let output = BackendOutput channel text
    modifyMVar_ (stateEnvelope state) $ \current -> do
      result <- sessionOutput (stateLegs state) current output
      pure $ case result of
        Right next -> next
        Left _ -> current

markSessionClosed :: SessionState -> IO ()
markSessionClosed state =
  modifyMVar_ (stateEnvelope state) $ \current ->
    pure (sessionMarkClosed current)

-- Direct HTTP ---------------------------------------------------------------

runHttp :: BareConfig -> Text -> Manager -> Request -> SessionState -> Active -> BackendRequest -> IO BackendOutcome
runHttp cfg systemPrompt manager initial state _ request =
  runHttpWith (ioHttpLegs manager state (httpRequestFor cfg systemPrompt request initial))

-- | Pure HTTP response classification result: terminal outcome, routed
-- output emissions, and retained evidence.
data HttpClassified = HttpClassified
  { httpOutcome :: BackendOutcome,
    httpOutputs :: [BackendOutput],
    httpEvidence :: BackendEvidence
  }
  deriving (Eq, Show)

-- | Pure HTTP response classification/evidence shared by direct HTTP and
-- gateway non-2xx handling: raw evidence plus status failure and RawOutput.
httpFailure :: Int -> BS.ByteString -> HttpClassified
httpFailure status body =
  let raw = TE.decodeUtf8 body
      evidence = emptyEvidence {evidenceRawOutput = raw}
      outcome = Failed (HttpFailure status) ("HTTP " <> T.pack (show status)) evidence
   in HttpClassified
        { httpOutcome = outcome,
          httpOutputs = [BackendOutput RawOutput raw | not (T.null raw)],
          httpEvidence = evidence
        }

-- | Pure transport-failure outcome for HTTP/stream effect errors.
httpTransportFailure :: Text -> BackendOutcome
httpTransportFailure err = Failed ProcessFailure err emptyEvidence

-- | Pure direct HTTP response classification: status, JSON decode, chat
-- content, evidence, and routed output emissions.
classifyHttpResponse :: Int -> BS.ByteString -> HttpClassified
classifyHttpResponse status body
  | status < 200 || status >= 300 = httpFailure status body
  | otherwise =
      let raw = TE.decodeUtf8 body
          evidence = emptyEvidence {evidenceRawOutput = raw}
       in case decodeJson body of
            Left err ->
              HttpClassified (Failed DecodeFailure (T.pack err) evidence) [] evidence
            Right json -> case chatContent json of
              Nothing ->
                HttpClassified (Failed DecodeFailure "missing choices[0].message.content" evidence) [] evidence
              Just reply ->
                HttpClassified
                  (Completed evidence)
                  [BackendOutput ReplyOutput reply | not (T.null reply)]
                  evidence

-- | Pure direct HTTP request construction from the backend recipe.
httpRequestFor :: BareConfig -> Text -> BackendRequest -> Request -> Request
httpRequestFor cfg systemPrompt request initial =
  initial
    { method = "POST",
      requestHeaders = [("Content-Type", "application/json"), ("Authorization", "Bearer " <> BC8.pack (T.unpack (key cfg)))],
      requestBody = RequestBodyLBS body
    }
  where
    body =
      BL.fromStrict $
        encodeJson $
          JObject
            [ ("model", JString (model cfg)),
              ( "messages",
                JArray
                  ( V.fromList
                      [ JObject [("role", JString "system"), ("content", JString systemPrompt)],
                        JObject [("role", JString "user"), ("content", JString (requestText request))]
                      ]
                  )
              ),
              ("max_tokens", JNumber 4096)
            ]

-- | Named HTTP effect legs: the send primitive returns status/body for the
-- already-built request and emit publishes routed outputs; all classification
-- lives in 'classifyHttpResponse'.
data HttpLegs m = HttpLegs
  { httpSend :: m (Either Text (Int, BS.ByteString)),
    httpEmit :: BackendOutput -> m ()
  }

-- | Thin HTTP runner: run the send leg, apply the pure classifier, emit its
-- routed outputs, and return its outcome.
runHttpWith :: (Monad m) => HttpLegs m -> m BackendOutcome
runHttpWith legs = do
  sent <- httpSend legs
  case sent of
    Left err -> pure (httpTransportFailure err)
    Right (status, body) -> do
      let classified = classifyHttpResponse status body
      mapM_ (httpEmit legs) (httpOutputs classified)
      pure (httpOutcome classified)

ioHttpLegs :: Manager -> SessionState -> Request -> HttpLegs IO
ioHttpLegs manager state httpRequest =
  HttpLegs
    { httpSend = do
        response <- try @HttpException (httpLbs httpRequest manager)
        pure $ case response of
          Left err -> Left (T.pack (displayException err))
          Right value ->
            Right (statusCode (responseStatus value), BL.toStrict (responseBody value)),
      httpEmit = \output -> emitText state (outputChannel output) (outputText output)
    }

chatContent :: Json -> Maybe Text
chatContent json = do
  JArray choices <- jsonField "choices" json
  first <- listToMaybe (V.toList choices)
  message <- jsonField "message" first
  JString content <- jsonField "content" message
  pure content

jsonField :: Text -> Json -> Maybe Json
jsonField name (JObject fields) = lookup name fields
jsonField _ _ = Nothing

-- Gateway SSE ---------------------------------------------------------------

-- | Pure gateway turn: the SSE fold plus a terminal outcome latched by
-- run.failed or a done/EOF transition.
data GatewayTurn = GatewayTurn
  { gatewayFold :: SseFold,
    gatewayTerminal :: Maybe BackendOutcome
  }
  deriving (Eq, Show)

runCell :: Moore (,) s (->) a b -> s -> a -> (b, s)
runCell (Channel step output) state input =
  let next = step (state, input) in (snd (output next), next)

gatewayTurnStart :: GatewayTurn
gatewayTurnStart = GatewayTurn emptySseFold Nothing

-- | Pure fold of one decoded SSE event into a gateway turn. A latched terminal
-- only extends raw evidence; delta/completed events emit and advance the fold;
-- run.failed latches the protocol failure using the fold up to that event.
gatewayTurnEvent :: GatewayTurn -> (Text, Json) -> (GatewayTurn, [BackendOutput])
gatewayTurnEvent turn event = case gatewayTerminal turn of
  Just _ -> (turn {gatewayFold = appendSseRaw (gatewayFold turn) event}, [])
  Nothing ->
    let (fold', action) = foldSseEvent (gatewayFold turn) event
        next = turn {gatewayFold = fold'}
     in case action of
          SseDelta delta -> (next, [BackendOutput DeltaOutput delta | not (T.null delta)])
          SseCompleted reply -> (next, [BackendOutput ReplyOutput reply | not (T.null reply)])
          SseRunFailed message ->
            ( next
                { gatewayTerminal =
                    Just
                      ( Failed
                          ProtocolFailure
                          ("run.failed: " <> message)
                          (gatewayEvidence (sseDeltas fold') (sseRawEvents fold'))
                      )
                },
              []
            )
          SseDone -> (next, [])
          SseOther -> (next, [])

-- | Pure fold of an event chunk in stream order.
gatewayTurnEvents :: GatewayTurn -> [(Text, Json)] -> (GatewayTurn, [BackendOutput])
gatewayTurnEvents turn0 events = go turn0 [] events
  where
    go turn acc [] = (turn, acc)
    go turn acc (event : rest) =
      let (next, emits) = gatewayTurnEvent turn event
       in go next (acc <> emits) rest

-- | Pure done-marker transition: completed reply wins over concatenated
-- deltas, an empty reply is EmptyReply, and the fallback delta reply is
-- emitted only when no completed event supplied one.
gatewayDone :: GatewayTurn -> (GatewayTurn, [BackendOutput])
gatewayDone turn = case gatewayTerminal turn of
  Just _ -> (turn, [])
  Nothing ->
    let fold0 = gatewayFold turn
        reply = fromMaybe (sseDeltas fold0) (sseCompleted fold0)
        evidence = gatewayEvidence reply (sseRawEvents fold0)
        emptyReply = T.null (T.strip reply)
        outcome
          | emptyReply = Failed EmptyReply "empty reply stream" evidence
          | otherwise = Completed evidence
        emits
          | emptyReply = []
          | isJust (sseCompleted fold0) = []
          | otherwise = [BackendOutput ReplyOutput reply | not (T.null reply)]
     in (turn {gatewayTerminal = Just outcome}, emits)

-- | Pure EOF transition: a stream that ends before done is a ProtocolFailure
-- retaining the fold's deltas and raw events.
gatewayEofOutcome :: GatewayTurn -> BackendOutcome
gatewayEofOutcome turn =
  let fold0 = gatewayFold turn
   in Failed ProtocolFailure "stream ended before done" (gatewayEvidence (sseDeltas fold0) (sseRawEvents fold0))

data GatewayRead = GatewayReadChunk | GatewayReadErrorBody Int
  deriving (Eq, Show)

data GatewayStream h = GatewayStream
  { gatewayStreamStatus :: Int,
    gatewayStreamBody :: h
  }
  deriving (Eq, Show)

data GatewayOpenError
  = GatewayRequestError Text
  | GatewayResponseError Text
  deriving (Eq, Show)

gatewayOpenOutcome :: GatewayOpenError -> BackendOutcome
gatewayOpenOutcome (GatewayRequestError err) = Unavailable err
gatewayOpenOutcome (GatewayResponseError err) = httpTransportFailure err

-- | Named gateway stream legs: emit routed outputs, open the HTTP stream,
-- read one chunk/error-body slice, and close the response resource.
data GatewayLegs m h = GatewayLegs
  { gatewayEmit :: BackendOutput -> m (),
    gatewayOpen :: m (Either GatewayOpenError (GatewayStream h)),
    gatewayRead :: h -> GatewayRead -> m (Either Text BS.ByteString),
    gatewayClose :: h -> m ()
  }

-- | Thin gateway runner: open, run the canonical stream loop over the
-- read/emit legs, then close the response.
runGatewayWith :: (Monad m) => GatewayLegs m h -> m BackendOutcome
runGatewayWith legs = do
  opened <- gatewayOpen legs
  case opened of
    Left err -> pure (gatewayOpenOutcome err)
    Right stream -> do
      outcome <- runGatewayStream legs stream
      gatewayClose legs (gatewayStreamBody stream)
      pure outcome

runGatewayIO :: GatewayLegs IO h -> IO BackendOutcome
runGatewayIO legs = do
  opened <- gatewayOpen legs
  case opened of
    Left err -> pure (gatewayOpenOutcome err)
    Right stream ->
      runGatewayStream legs stream
        `finally` gatewayClose legs (gatewayStreamBody stream)

runGatewayStream :: (Monad m) => GatewayLegs m h -> GatewayStream h -> m BackendOutcome
runGatewayStream legs stream
  | status < 200 || status >= 300 = do
      bytesResult <- gatewayRead legs body (GatewayReadErrorBody 4096)
      case bytesResult of
        Left err -> pure (httpTransportFailure err)
        Right bytes -> do
          let classified = httpFailure status bytes
          mapM_ (gatewayEmit legs) (httpOutputs classified)
          pure (httpOutcome classified)
  | otherwise = loop (BS.empty, []) gatewayTurnStart
  where
    status = gatewayStreamStatus stream
    body = gatewayStreamBody stream
    framing = frameAgent sseMarks id
    loop framingState turn = do
      chunkResult <- gatewayRead legs body GatewayReadChunk
      case chunkResult of
        Left err -> pure (httpTransportFailure err)
        Right chunk -> do
          let input = if BS.null chunk then Nothing else Just chunk
              (frames, nextState) = runCell framing framingState input
              events = mapMaybe parseSseFrame frames
          if BS.null chunk
            then pure (gatewayEofOutcome turn)
            else do
              let (folded, emits) = gatewayTurnEvents turn events
              mapM_ (gatewayEmit legs) emits
              case gatewayTerminal folded of
                Just outcome -> pure outcome
                Nothing
                  | any ((== "done") . fst) events -> do
                      let (doneTurn, doneEmits) = gatewayDone folded
                      mapM_ (gatewayEmit legs) doneEmits
                      pure (fromMaybe (gatewayEofOutcome doneTurn) (gatewayTerminal doneTurn))
                  | otherwise -> loop nextState folded

gatewayEvidence :: Text -> [Text] -> BackendEvidence
gatewayEvidence reply rawEvents = emptyEvidence {evidenceRawOutput = T.unlines rawEvents, evidenceStopReason = if T.null reply then Nothing else Just "done"}

ioGatewayLegs :: Text -> GatewayClient -> SessionState -> BackendRequest -> GatewayLegs IO (Response BodyReader)
ioGatewayLegs systemPrompt client state request =
  GatewayLegs
    { gatewayEmit = \output -> emitText state (outputChannel output) (outputText output),
      gatewayOpen = open,
      gatewayRead = readChunk,
      gatewayClose = responseClose
    }
  where
    open = do
      created <- try @HttpException $ do
        initial <- parseRequest (T.unpack (gwBaseUrl (gcConfig client)) <> "/api/sessions/" <> T.unpack (gcSessionId client) <> "/chat/stream")
        pure $
          initial
            { method = "POST",
              requestHeaders = [("Authorization", "Bearer " <> gcKey client), ("Content-Type", "application/json")],
              requestBody = RequestBodyLBS (BL.fromStrict (encodeJson (JObject [("message", JString (systemPrompt <> "\n\nUser messages:\n" <> requestText request))])))
            }
      case created of
        Left err -> pure (Left (GatewayRequestError (T.pack (displayException err))))
        Right httpRequest -> do
          response <- try @HttpException (responseOpen httpRequest (gcManager client))
          pure $ case response of
            Left err -> Left (GatewayResponseError (T.pack (displayException err)))
            Right value -> Right (GatewayStream (statusCode (responseStatus value)) value)
    readChunk response mode = do
      result <- try @HttpException $ case mode of
        GatewayReadChunk -> brRead (responseBody response)
        GatewayReadErrorBody n -> BL.toStrict <$> brReadSome (responseBody response) n
      pure $ case result of
        Left err -> Left (T.pack (displayException err))
        Right bytes -> Right bytes

runGateway :: Text -> GatewayClient -> SessionState -> Active -> BackendRequest -> IO BackendOutcome
runGateway systemPrompt client state _ request =
  runGatewayIO (ioGatewayLegs systemPrompt client state request)

-- ACP -----------------------------------------------------------------------

-- | A stale stored-session resume error is the narrow case that may fall back
-- to a fresh session. Initialize, transport, timeout, selection and unrelated
-- protocol failures stay startup failures.
acpStaleResumeOutcome :: BackendOutcome -> Bool
acpStaleResumeOutcome outcome = case outcome of
  Failed ProtocolFailure why _ ->
    let lower = T.toLower why
     in any
          (`T.isInfixOf` lower)
          [ "session not found",
            "no session found",
            "unknown session",
            "session does not exist",
            "no such session"
          ]
  _ -> False

-- | Pure ACP startup classification: initialize timeout/error before any
-- session request, with the raw-message evidence built in one place.
acpInitializeOutcome :: Maybe Json -> [Json] -> Either BackendOutcome Json
acpInitializeOutcome response messages = case response of
  Nothing ->
    Left (Failed TimeoutFailure "ACP initialize timed out" (acpEvidence Nothing messages Nothing []))
  Just value
    | Just err <- jsonField "error" value ->
        Left (Failed ProtocolFailure (TE.decodeUtf8 (encodeJson err)) (acpEvidence Nothing messages Nothing []))
    | otherwise -> Right value

-- | Pure session/new result/error classification with full startup evidence.
acpNewSessionResult :: [Json] -> [Json] -> Maybe AcpSessionInfo -> Either BackendOutcome (SessionId, [AcpConfigOption])
acpNewSessionResult allMessages newMessages info = case info of
  Just sessionInfo -> Right (acpSessionInfoId sessionInfo, acpSessionInfoConfig sessionInfo)
  Nothing
    | not (any (isResponse . classifyFrame) newMessages) ->
        Left (Failed TimeoutFailure "ACP session/new timed out" (acpEvidence Nothing allMessages Nothing []))
    | otherwise ->
        Left (Failed ProtocolFailure "ACP session/new returned no session id" (acpEvidence Nothing allMessages Nothing []))
  where
    isResponse (Just (Response _ _)) = True
    isResponse _ = False

initializeAcpSession :: AcpClient -> Int -> IO (Either BackendOutcome [Json])
initializeAcpSession client micros = do
  (response, messages) <- acpInitialize client micros
  pure $ case acpInitializeOutcome response messages of
    Left outcome -> Left outcome
    Right _ -> Right messages

newAcpSessionAfterInitialize ::
  AcpClient -> Int -> FilePath -> [Json] -> IO (Either BackendOutcome (SessionId, [AcpConfigOption]))
newAcpSessionAfterInitialize client micros cwd priorMessages = do
  (info, newMessages) <- acpNewSessionInfo client micros cwd
  pure (acpNewSessionResult (priorMessages <> newMessages) newMessages info)

-- | Resume a stored session after initialize, classifying through the pure
-- result transition.
resumeAcpSessionAfterInitialize ::
  AcpClient -> Int -> FilePath -> SessionId -> [Json] -> IO (Either BackendOutcome (SessionId, [AcpConfigOption]))
resumeAcpSessionAfterInitialize client micros cwd sid priorMessages = do
  (resumed, resumeMessages) <- acpResumeSession client micros sid cwd
  pure (acpResumeSessionResult sid priorMessages resumeMessages resumed)

startAcpSession ::
  AcpClient ->
  Int ->
  FilePath ->
  Maybe SessionId ->
  IO (Either BackendOutcome ((SessionId, [AcpConfigOption]), Bool))
startAcpSession client micros cwd stored = do
  initialized <- initializeAcpSession client micros
  case initialized of
    Left outcome -> pure (Left outcome)
    Right initMessages -> case stored of
      Nothing -> fmap (,True) <$> newAcpSessionAfterInitialize client micros cwd initMessages
      Just sid -> do
        resumed <- resumeAcpSessionAfterInitialize client micros cwd sid initMessages
        case resumed of
          Right value -> pure (Right (value, False))
          Left outcome
            | acpStaleResumeOutcome outcome -> do
                fresh <- newAcpSessionAfterInitialize client micros cwd initMessages
                pure (fmap (,True) fresh)
            | otherwise -> pure (Left outcome)

-- | Pure session/resume result/error classification retaining the requested
-- session id as evidence.
acpResumeSessionResult :: SessionId -> [Json] -> [Json] -> Maybe Json -> Either BackendOutcome (SessionId, [AcpConfigOption])
acpResumeSessionResult sid initializeMessages resumeMessages resumed =
  let allMessages = initializeMessages <> resumeMessages
      evidence = acpEvidence (Just sid) allMessages Nothing []
   in case resumed of
        Nothing -> Left (Failed TimeoutFailure "ACP session/resume timed out" evidence)
        Just value
          | Just err <- jsonField "error" value ->
              Left (Failed ProtocolFailure (TE.decodeUtf8 (encodeJson err)) evidence)
          | otherwise -> Right (sid, acpConfigOptionsFromResponse value)

openAcpSession :: AcpClient -> Int -> FilePath -> IO (Either BackendOutcome (SessionId, [AcpConfigOption]))
openAcpSession client micros cwd = do
  (response, messages) <- acpInitialize client micros
  case acpInitializeOutcome response messages of
    Left outcome -> pure (Left outcome)
    Right _ -> do
      (info, newMessages) <- acpNewSessionInfo client micros cwd
      pure (acpNewSessionResult (messages <> newMessages) newMessages info)

resumeAcpSession :: AcpClient -> Int -> FilePath -> SessionId -> IO (Either BackendOutcome (SessionId, [AcpConfigOption]))
resumeAcpSession client micros cwd sid = do
  (response, messages) <- acpInitialize client micros
  case acpInitializeOutcome response messages of
    Left outcome -> pure (Left outcome)
    Right _ -> do
      (resumed, resumeMessages) <- acpResumeSession client micros sid cwd
      pure (acpResumeSessionResult sid messages resumeMessages resumed)

-- | Typed adapter failure: a protocol error surfaced by the driven body or a
-- real IO exception from the effect legs.
data AcpAdapterError
  = AcpAdapterProtocol AcpProtocolError
  | AcpAdapterTransport Text
  deriving (Eq, Show)

acpAdapterFailure :: SessionId -> AcpAdapterError -> BackendOutcome
acpAdapterFailure sid err =
  let why = case err of
        AcpAdapterProtocol proto ->
          T.pack (displayException (userError (T.unpack (renderAcpProtocolError proto))))
        AcpAdapterTransport text -> text
   in Failed ProcessFailure why emptyEvidence {evidenceSessionId = Just sid}

-- | Pure prompt adapter outcome mapping from response, cancellation flag, and
-- collected prompt result; owns exact evidence construction.
acpPromptOutcome :: SessionId -> Bool -> Maybe Json -> PromptResult -> BackendOutcome
acpPromptOutcome sid wasCancelled response collected =
  let messages = prMessages collected
      reply = prReply collected
      stop = prStopReason collected
      usage = [json | UsageUpdate json <- prUpdates collected]
      evidence = acpEvidence (Just sid) messages stop usage
   in case response of
        Nothing -> Failed TimeoutFailure "ACP prompt timed out; session closed against late responses" evidence
        Just value
          | Just err <- jsonField "error" value -> Failed ProtocolFailure (TE.decodeUtf8 (encodeJson err)) evidence
          | wasCancelled -> Cancelled evidence
          | otherwise -> case stop of
              Just "cancelled" -> Cancelled evidence
              Just "max_tokens" -> Exhausted "ACP stop reason max_tokens" evidence
              Just "max_turn_requests" -> Ceiling "ACP stop reason max_turn_requests" evidence
              Just "end_turn"
                | T.null (T.strip reply) -> Failed EmptyReply "ACP end_turn with an empty reply" evidence
                | otherwise -> Completed evidence
              Nothing -> Failed ProtocolFailure "ACP prompt response has no stopReason" evidence
              Just other -> Failed ProtocolFailure ("unsupported ACP stop reason: " <> other) evidence

-- | Pure close decision for an adapter outcome: timeouts close and cancel
-- (when cancellable), error-path ProcessFailure closes without cancel, and
-- every ordinary outcome leaves the outer resource open.
data AcpCloseDecision = AcpCloseDecision
  { acpCloseMarkClosed :: Bool,
    acpCloseCancel :: Bool,
    acpCloseCloseClient :: Bool
  }
  deriving (Eq, Show)

acpCloseDecision :: BackendOutcome -> AcpCloseDecision
acpCloseDecision outcome = case outcome of
  Failed TimeoutFailure _ _ -> AcpCloseDecision True True True
  Failed ProcessFailure _ _ -> AcpCloseDecision True False True
  _ -> AcpCloseDecision False False False

-- | Named adapter effect legs: routed output emission and close/mark/cancel
-- primitives. Outcome, evidence, output selection, and close policy are pure.
data AcpAdapterLegs m = AcpAdapterLegs
  { acpAdapterEmit :: BackendOutput -> m (),
    acpAdapterMarkClosed :: m (),
    acpAdapterCancelPrompt :: m (),
    acpAdapterCloseClient :: m ()
  }

-- | Apply the pure close decision through the adapter legs.
acpApplyClose :: (Monad m) => AcpAdapterLegs m -> Bool -> BackendOutcome -> m ()
acpApplyClose legs cancellable outcome = do
  let decision = acpCloseDecision outcome
  when (acpCloseMarkClosed decision) (acpAdapterMarkClosed legs)
  when (acpCloseCancel decision && cancellable) (acpAdapterCancelPrompt legs)
  when (acpCloseCloseClient decision) (acpAdapterCloseClient legs)

-- | Pure output projection for one cancellable protocol update.
acpUpdateOutput :: Update -> Maybe BackendOutput
acpUpdateOutput update = case update of
  AgentMessageChunk text
    | not (T.null text) -> Just (BackendOutput ReplyOutput text)
  AgentThoughtChunk text
    | not (T.null text) -> Just (BackendOutput ThoughtOutput text)
  ToolCall json -> Just (BackendOutput ToolOutput (TE.decodeUtf8 (encodeJson json)))
  ToolCallUpdate json -> Just (BackendOutput ToolOutput (TE.decodeUtf8 (encodeJson json)))
  UsageUpdate json -> Just (BackendOutput UsageOutput (TE.decodeUtf8 (encodeJson json)))
  _ -> Nothing

acpAdapterProtocolOutput :: Bool -> Json -> Maybe BackendOutput
acpAdapterProtocolOutput cancellable raw
  | not cancellable = Nothing
  | otherwise = frameUpdate raw >>= acpUpdateOutput

-- | Pure terminal output projection for non-incremental collection.
acpPromptOutputs :: Bool -> PromptResult -> [BackendOutput]
acpPromptOutputs cancellable collected
  | cancellable = []
  | otherwise =
      [BackendOutput ReplyOutput (prReply collected) | not (T.null (prReply collected))]
        <> [BackendOutput ThoughtOutput (prThoughts collected) | not (T.null (prThoughts collected))]
        <> [ BackendOutput ToolOutput (TE.decodeUtf8 (encodeJson json))
           | json <- toolJsons
           ]
        <> [ BackendOutput UsageOutput (TE.decodeUtf8 (encodeJson json))
           | UsageUpdate json <- prUpdates collected
           ]
  where
    toolJsons =
      [ json
      | update <- prUpdates collected,
        json <- case update of
          ToolCall value -> [value]
          ToolCallUpdate value -> [value]
          _ -> []
      ]

-- | Canonical adapter body driver over typed protocol body and emit leg.
driveAcpBody ::
  (Monad m) =>
  AcpAdapterLegs m ->
  Bool ->
  DshBodyTyped m h ->
  DshChannel h ->
  m (Either AcpProtocolError (Maybe Json, PromptResult))
driveAcpBody legs cancellable body channel = do
  result <- dshBodyEmit body channel
  case result of
    Left err -> pure (Left err)
    Right (next, emission) -> case emission of
      AcpProtocol raw -> do
        forM_ (acpAdapterProtocolOutput cancellable raw) (acpAdapterEmit legs)
        driveAcpBody legs cancellable body next
      AcpPromptDone response messages -> do
        let collected = promptResult response messages
        forM_ (acpPromptOutputs cancellable collected) (acpAdapterEmit legs)
        pure (Right (response, collected))

runAcpPromptBody ::
  (Monad m) =>
  AcpAdapterLegs m ->
  Bool ->
  DshBodyTyped m h ->
  Text ->
  m (Either AcpProtocolError (Maybe Json, PromptResult))
runAcpPromptBody legs cancellable body promptText = do
  initial <- dshBodyInitial body (Prompt promptText)
  case initial of
    Left err -> pure (Left err)
    Right channel -> driveAcpBody legs cancellable body channel

ioAcpAdapterLegs :: SessionState -> AcpClient -> IO () -> AcpAdapterLegs IO
ioAcpAdapterLegs state client cancelPrompt =
  AcpAdapterLegs
    { acpAdapterEmit = \output -> emitText state (outputChannel output) (outputText output),
      acpAdapterMarkClosed = markSessionClosed state,
      acpAdapterCancelPrompt = catch cancelPrompt (\(_ :: IOException) -> pure ()),
      acpAdapterCloseClient = catch (closeAcp client) (\(_ :: IOException) -> pure ())
    }

runAcp :: Int -> Text -> AcpClient -> SessionId -> Bool -> Maybe (IORef Bool) -> SessionState -> Active -> BackendRequest -> IO BackendOutcome
runAcp micros systemPrompt client sid cancellable cardState state turn request = do
  cancelled <- readIORef (activeCancelled turn)
  if cancelled
    then pure (Cancelled emptyEvidence {evidenceSessionId = Just sid})
    else do
      includeCard <- maybe (pure True) readIORef cardState
      let prompt =
            (if includeCard && not (T.null systemPrompt) then systemPrompt <> "\n\n" else "")
              <> "User messages:\n"
              <> requestText request
          cancelPrompt = acpCancel client sid
          installCancel =
            when cancellable $ do
              writeIORef (activeCancel turn) cancelPrompt
              cancelledNow <- readIORef (activeCancelled turn)
              when cancelledNow cancelPrompt
          legs = dshPromptLegs client installCancel
          policy = AcpTurnPolicy micros (acpProfileSettlement (acpProfile (acpConfig client)))
          adapterLegs = ioAcpAdapterLegs state client cancelPrompt
      result <-
        try @IOException $
          bracket
            (openDshChannel legs sid)
            ( \openedResult -> case openedResult of
                Right opened -> void (closeDshChannel legs opened)
                Left _ -> pure ()
            )
            ( \openedResult -> case openedResult of
                Left err -> pure (Left err)
                Right opened ->
                  runAcpPromptBody
                    adapterLegs
                    cancellable
                    (dshBodyTyped legs policy opened)
                    prompt
            )
      writeIORef (activeCancel turn) (pure ())
      forM_ cardState $ \fresh -> writeIORef fresh False
      case result of
        Left err -> do
          let outcome = acpAdapterFailure sid (AcpAdapterTransport (T.pack (displayException err)))
          acpApplyClose adapterLegs cancellable outcome
          pure outcome
        Right (Left protoErr) -> do
          let outcome = acpAdapterFailure sid (AcpAdapterProtocol protoErr)
          acpApplyClose adapterLegs cancellable outcome
          pure outcome
        Right (Right (response, collected)) -> do
          wasCancelled <- readIORef (activeCancelled turn)
          let outcome = acpPromptOutcome sid wasCancelled response collected
          acpApplyClose adapterLegs cancellable outcome
          pure outcome

acpEvidence :: Maybe Text -> [Json] -> Maybe Text -> [Json] -> BackendEvidence
acpEvidence sid messages stop usage =
  BackendEvidence
    { evidenceExitCode = Nothing,
      evidenceSessionId = sid,
      evidenceRawOutput = T.unlines (map (TE.decodeUtf8 . encodeJson) messages),
      evidenceStopReason = stop,
      evidenceUsage = if null usage then Nothing else Just (T.unlines (map (TE.decodeUtf8 . encodeJson) usage)),
      evidenceContextUsage = listToMaybe (reverse (mapMaybe contextUsage usage))
    }
  where
    contextUsage json = do
      used <- jsonField "used" json >>= jsonToInt
      let size = jsonField "size" json >>= jsonToInt
      pure (BackendContextUsage used size)
