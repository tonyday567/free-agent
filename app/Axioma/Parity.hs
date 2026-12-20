{-# LANGUAGE OverloadedStrings #-}

-- | Scripted Hermes/DSH differential parity matrix.
--
-- The same bounded scenarios run through the public Backend boundary against a
-- scripted Hermes CLI double and a scripted DSH ACP server double. Comparisons
-- cover shared protocol outcomes, session continuity, bus publication order,
-- ancestry, cursors, transactions, exact-token refresh, idle behaviour and
-- clean shutdown; model prose is fixed fixtures, never an oracle.
module Axioma.Parity
  ( parityTopic,
  )
where

import Axioma.Test (tempRoot)
import Circuit.Axioma.Test (Verbosity (..), checkV)
import Circuit.Category (K (..))
import Circuit.Channel (Channel (..), Step (..))
import Circuit.Parser.Json (Json (..), decodeJson)
import Circuit.Post (OPost (..), Post (..), edge, from, post, to)
import Control.Concurrent (threadDelay)
import Control.Exception (IOException, SomeException, bracket, finally, try)
import Control.Monad (when)
import Data.IORef (atomicModifyIORef', newIORef)
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (encodeUtf8)
import Data.Text.IO qualified as TIO
import Data.Time (UTCTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import FreeAgent.Agent (actionAgent)
import FreeAgent.Backend
import FreeAgent.Backend.Acp (AcpConfig (..), defaultAcpConfig, dshAcpProfile)
import FreeAgent.Backend.Usage (readDshSessionUsage, readHermesUsage)
import FreeAgent.Bus (BPost', OBusPost, Stamper)
import FreeAgent.Bus.Log (commitPost, loadLog, readLogStrict)
import FreeAgent.Bus.State
  ( BusState,
    RefreshPolicy (..),
    defaultBusState,
    loadBusState,
    readCursorAll,
    readTransaction,
    saveBusState,
    writeCursor,
    writeRefreshPolicy,
  )
import FreeAgent.Protocol.Refresh (RefreshObservation (..), RefreshRequest (..), initialRefreshState, refresh)
import FreeAgent.Protocol.Runtime
  ( AfterTurn (..),
    RebootConfig (..),
    RuntimeAgents (..),
    RuntimeError (..),
    Seat (..),
    SeatAgent,
    runRefreshedSeatWithMeter,
    runSeat,
  )
import Numeric.Natural (Natural)
import System.Directory (createDirectoryIfMissing, doesFileExist, removePathForcibly)
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.FilePath ((</>))
import System.Posix.Files (setFileMode)
import System.Posix.Signals (nullSignal, signalProcess, signalProcessGroup)
import System.Posix.Types (CPid)
import System.Timeout (timeout)
import Text.Read (readMaybe)
import Prelude

-- ---------------------------------------------------------------------------
-- Scripted doubles
-- ---------------------------------------------------------------------------

data ParityEnv = ParityEnv
  { peRoot :: FilePath,
    peBin :: FilePath,
    peDshScript :: FilePath,
    peDshHome :: FilePath,
    peHermesSession :: FilePath,
    peDshSession :: FilePath
  }

newParityEnv :: String -> IO ParityEnv
newParityEnv tag = do
  root <- tempRoot ("free-agent-parity-" <> tag)
  let bin = root </> "hermes-bin"
      dshHome = root </> "dsh-home"
      dshScript = root </> "fake_dsh.py"
      hermesScript = bin </> "hermes"
  createDirectoryIfMissing True bin
  createDirectoryIfMissing True dshHome
  TIO.writeFile hermesScript fakeHermesScript
  setFileMode hermesScript 0o755
  TIO.writeFile dshScript fakeDshScript
  pure
    ParityEnv
      { peRoot = root,
        peBin = bin,
        peDshScript = dshScript,
        peDshHome = dshHome,
        peHermesSession = root </> "seat.sid",
        peDshSession = root </> "seat-dsh.sid"
      }

withHermesPath :: ParityEnv -> IO a -> IO a
withHermesPath env action = do
  old <- lookupEnv "PATH"
  setEnv "PATH" (peBin env <> maybe "" (':' :) old)
  action `finally` restore old
  where
    restore Nothing = unsetEnv "PATH"
    restore (Just value) = setEnv "PATH" value

hermesAt :: ParityEnv -> Backend
hermesAt env = hermesBackend Nothing Nothing Nothing False (peHermesSession env)

dshAt :: ParityEnv -> FilePath -> Backend
dshAt env transcript =
  dshAcpBackendFromConfig
    defaultAcpConfig
      { acpCommand = "python3",
        acpArgs = ["-u", peDshScript env],
        acpWorkDir = peRoot env,
        acpEnv = [("DSH_HOME", peDshHome env)],
        acpTranscript = Just transcript,
        acpProfile = dshAcpProfile
      }
    3_000_000
    "seat frame"
    (peDshSession env)

fakeHermesScript :: Text
fakeHermesScript =
  T.unlines
    [ "#!/usr/bin/env python3",
      "import sys, os, json, time, re, pathlib, subprocess",
      "base = pathlib.Path(__file__).resolve().parent.parent",
      "args = sys.argv[1:]",
      "def opt(flag):",
      "    for i, a in enumerate(args):",
      "        if a == flag and i + 1 < len(args):",
      "            return args[i + 1]",
      "    return None",
      "def log(line):",
      "    with open(base / 'hermes-calls.log', 'a') as f:",
      "        f.write(line + chr(10))",
      "def next_sid():",
      "    p = base / 'hermes-session-counter'",
      "    n = int(p.read_text().strip()) + 1 if p.exists() else 1",
      "    p.write_text(str(n))",
      "    return 'hermes-session-%d' % n",
      "def write_usage(sid, reason, failed=False):",
      "    path = opt('--usage-file')",
      "    if not path:",
      "        return",
      "    obj = {'session_id': sid, 'turn_exit_reason': reason, 'partial': False, 'interrupted': False, 'failed': failed, 'completed': not failed}",
      "    p = pathlib.Path(path)",
      "    p.parent.mkdir(parents=True, exist_ok=True)",
      "    p.write_text(json.dumps(obj, separators=(',', ':')) + chr(10))",
      "def set_tokens(sid, tokens):",
      "    p = base / 'hermes-usage.json'",
      "    data = {}",
      "    if p.exists():",
      "        try:",
      "            data = json.loads(p.read_text())",
      "        except Exception:",
      "            data = {}",
      "    data[sid] = int(tokens)",
      "    p.write_text(json.dumps(data, separators=(',', ':')))",
      "if len(args) >= 2 and args[0] == 'sessions' and args[1] == 'export':",
      "    sid = opt('--session-id') or ''",
      "    p = base / 'hermes-usage.json'",
      "    data = {}",
      "    if p.exists():",
      "        try:",
      "            data = json.loads(p.read_text())",
      "        except Exception:",
      "            data = {}",
      "    tokens = int(data.get(sid, data.get('default', 0)))",
      "    print(json.dumps({'model_config': {'_usage_anchor': {'prompt_tokens': tokens}}}, separators=(',', ':')))",
      "    sys.exit(0)",
      "prompt = opt('-z') or ''",
      "resume = opt('--resume')",
      "if resume is not None and (resume == 'stale-sid' or 'PARITY_STALE' in prompt):",
      "    log('stale:' + resume)",
      "    print(\"No session found matching 'stale-sid'\")",
      "    sys.exit(0)",
      "cancel = re.search(r'PARITY_CANCEL=([^\\s]+)', prompt)",
      "if cancel:",
      "    sid = resume if resume is not None else next_sid()",
      "    write_usage(sid, 'cancelled')",
      "    log('cancel:' + sid)",
      "    marker = pathlib.Path(cancel.group(1))",
      "    child = subprocess.Popen(['sleep', '30'])",
      "    marker.write_text('started' + chr(10))",
      "    pathlib.Path(str(marker) + '.parent').write_text(str(os.getpid()))",
      "    pathlib.Path(str(marker) + '.child').write_text(str(child.pid))",
      "    child.wait()",
      "    sys.exit(0)",
      "race = re.search(r'PARITY_RACE=([^\\s]+)', prompt)",
      "if race:",
      "    sid = resume if resume is not None else next_sid()",
      "    write_usage(sid, 'end_turn')",
      "    log('race:' + sid)",
      "    marker = pathlib.Path(race.group(1))",
      "    child = subprocess.Popen(['sleep', '30'])",
      "    pathlib.Path(str(marker) + '.parent').write_text(str(os.getpid()))",
      "    pathlib.Path(str(marker) + '.child').write_text(str(child.pid))",
      "    marker.write_text('started' + chr(10))",
      "    print('race reply', flush=True)",
      "    sys.exit(0)",
      "if 'PARITY_FAIL' in prompt:",
      "    sid = resume if resume is not None else next_sid()",
      "    write_usage(sid, 'failed', failed=True)",
      "    log('fail:' + sid)",
      "    sys.stderr.write('parity failure detail' + chr(10))",
      "    sys.stderr.flush()",
      "    sys.exit(7)",
      "sid = resume if resume is not None else next_sid()",
      "tokens = re.search(r'PARITY_TOKENS=([0-9]+)', prompt)",
      "if tokens:",
      "    set_tokens(sid, int(tokens.group(1)))",
      "reply_match = re.search(r'PARITY_REPLY=([A-Za-z0-9_.-]+)', prompt)",
      "reply = reply_match.group(1) if reply_match else 'parity answer'",
      "write_usage(sid, 'end_turn')",
      "log(('resume:' if resume is not None else 'fresh:') + sid + ':' + reply)",
      "print(reply)",
      "sys.exit(0)"
    ]

fakeDshScript :: Text
fakeDshScript =
  T.unlines
    [ "#!/usr/bin/env python3",
      "import sys, os, json, time, re, pathlib",
      "base = pathlib.Path(__file__).resolve().parent",
      "dsh_home = pathlib.Path(os.environ.get('DSH_HOME', str(base / 'dsh-home')))",
      "def send(obj):",
      "    sys.stdout.write(json.dumps(obj, separators=(',', ':')) + chr(10))",
      "    sys.stdout.flush()",
      "def log(line):",
      "    with open(base / 'dsh-calls.log', 'a') as f:",
      "        f.write(line + chr(10))",
      "def next_sid():",
      "    p = dsh_home / 'session-counter'",
      "    n = int(p.read_text().strip()) + 1 if p.exists() else 1",
      "    p.write_text(str(n))",
      "    return 'dsh-session-%d' % n",
      "def update(sid, body):",
      "    send({'jsonrpc': '2.0', 'method': 'session/update', 'params': {'sessionId': sid, 'update': body}})",
      "def chunk(kind, text):",
      "    return {'sessionUpdate': kind, 'content': {'type': 'text', 'text': text}}",
      "def write_native(sid, tokens):",
      "    d = dsh_home / 'sessions' / 'parity' / sid",
      "    d.mkdir(parents=True, exist_ok=True)",
      "    lines = [",
      "        json.dumps({'type': 'session', 'version': 4, 'id': sid, 'createdAt': 1, 'isSeeded': False}, separators=(',', ':')),",
      "        json.dumps({'type': 'assistant/message', 'seq': 1, 'data': {'turn': 1, 'step': 1, 'usage': {'inputTokens': int(tokens), 'outputTokens': 1, 'cacheReadTokens': 0, 'cacheWriteTokens': 0, 'reasoningTokens': 0}}}, separators=(',', ':'))",
      "    ]",
      "    (d / 'session.v4.jsonl').write_text(chr(10).join(lines) + chr(10))",
      "session = None",
      "while True:",
      "    line = sys.stdin.readline()",
      "    if not line:",
      "        break",
      "    try:",
      "        msg = json.loads(line)",
      "    except Exception:",
      "        continue",
      "    method = msg.get('method')",
      "    rid = msg.get('id')",
      "    params = msg.get('params') or {}",
      "    if method == 'initialize':",
      "        send({'jsonrpc': '2.0', 'id': rid, 'result': {'protocolVersion': 1, 'agentCapabilities': {'sessionCapabilities': {'close': {}, 'list': {}, 'resume': {}}}, 'agentInfo': {'name': 'parity-dsh', 'version': '0'}}})",
      "    elif method == 'session/new':",
      "        session = next_sid()",
      "        log('new:' + session)",
      "        send({'jsonrpc': '2.0', 'id': rid, 'result': {'sessionId': session, 'configOptions': []}})",
      "    elif method == 'session/resume':",
      "        sid = params.get('sessionId', '')",
      "        if sid == 'stale-sid':",
      "            log('stale:' + sid)",
      "            send({'jsonrpc': '2.0', 'id': rid, 'error': {'code': -32000, 'message': 'session not found'}})",
      "        elif sid == 'broken-sid':",
      "            log('broken:' + sid)",
      "            send({'jsonrpc': '2.0', 'id': rid, 'error': {'code': -32001, 'message': 'resume refused'}})",
      "        else:",
      "            session = sid",
      "            log('resume:' + sid)",
      "            send({'jsonrpc': '2.0', 'id': rid, 'result': {'configOptions': []}})",
      "    elif method == 'session/set_config_option':",
      "        send({'jsonrpc': '2.0', 'id': rid, 'result': {'configOptions': []}})",
      "    elif method == 'session/close':",
      "        sid = params.get('sessionId', '')",
      "        log('close:' + sid)",
      "        send({'jsonrpc': '2.0', 'id': rid, 'result': {}})",
      "    elif method == 'session/prompt':",
      "        sid = params.get('sessionId', '')",
      "        prompt = ''.join(p.get('text', '') for p in params.get('prompt', []) if isinstance(p, dict) and p.get('type') == 'text')",
      "        log('prompt:' + sid)",
      "        reply_match = re.search(r'PARITY_REPLY=([A-Za-z0-9_.-]+)', prompt)",
      "        reply = reply_match.group(1) if reply_match else 'parity answer'",
      "        tokens = re.search(r'PARITY_TOKENS=([0-9]+)', prompt)",
      "        if tokens:",
      "            write_native(sid, tokens.group(1))",
      "        if 'PARITY_ORDERED' in prompt:",
      "            update(sid, chunk('agent_thought_chunk', 'ordered thought'))",
      "            update(sid, {'sessionUpdate': 'tool_call', 'toolCallId': 'call-1', 'title': 'bash', 'kind': 'other', 'status': 'in_progress', 'rawInput': {'command': 'pwd'}})",
      "            update(sid, chunk('agent_message_chunk', reply))",
      "            update(sid, {'sessionUpdate': 'tool_call_update', 'toolCallId': 'call-1', 'status': 'completed', 'content': [{'type': 'content', 'content': {'type': 'text', 'text': '/tmp'}}]})",
      "            update(sid, {'sessionUpdate': 'usage_update', 'used': 999999, 'size': 1000000})",
      "            send({'jsonrpc': '2.0', 'id': rid, 'result': {'stopReason': 'end_turn'}})",
      "        elif 'PARITY_OCCUPANCY' in prompt:",
      "            update(sid, chunk('agent_message_chunk', reply))",
      "            update(sid, {'sessionUpdate': 'usage_update', 'used': 999999, 'size': 1000000})",
      "            send({'jsonrpc': '2.0', 'id': rid, 'result': {'stopReason': 'end_turn'}})",
      "        elif 'PARITY_CANCEL' in prompt:",
      "            update(sid, chunk('agent_thought_chunk', 'before cancel'))",
      "            while True:",
      "                line2 = sys.stdin.readline()",
      "                if not line2:",
      "                    sys.exit(0)",
      "                try:",
      "                    msg2 = json.loads(line2)",
      "                except Exception:",
      "                    continue",
      "                if msg2.get('method') == 'session/cancel':",
      "                    log('cancel:' + sid)",
      "                    send({'jsonrpc': '2.0', 'id': rid, 'result': {'stopReason': 'cancelled'}})",
      "                    break",
      "        elif 'PARITY_FAIL' in prompt:",
      "            send({'jsonrpc': '2.0', 'id': rid, 'error': {'code': -32000, 'message': 'parity failure'}})",
      "        elif 'PARITY_EMPTY' in prompt:",
      "            send({'jsonrpc': '2.0', 'id': rid, 'result': {'stopReason': 'end_turn'}})",
      "        else:",
      "            update(sid, chunk('agent_message_chunk', reply))",
      "            send({'jsonrpc': '2.0', 'id': rid, 'result': {'stopReason': 'end_turn'}})",
      "    elif method == 'session/cancel':",
      "        pass"
    ]

-- ---------------------------------------------------------------------------
-- Shared observation helpers
-- ---------------------------------------------------------------------------

data TurnSummary = TurnSummary
  { tsKind :: Text,
    tsStop :: Maybe Text,
    tsSession :: Maybe Text,
    tsReply :: Text,
    tsOutputs :: [(Text, Text)],
    tsFailure :: Maybe Text,
    tsContextUsage :: Maybe BackendContextUsage
  }
  deriving (Eq, Show)

channelName :: OutputChannel -> Text
channelName = \case
  ReplyOutput -> "reply"
  ThoughtOutput -> "thought"
  ToolOutput -> "tool"
  DeltaOutput -> "delta"
  UsageOutput -> "usage"
  StdoutOutput -> "stdout"
  StderrOutput -> "stderr"
  RawOutput -> "raw"

outcomeKind :: BackendOutcome -> Text
outcomeKind = \case
  Completed _ -> "completed"
  Detached _ _ -> "detached"
  Cancelled _ -> "cancelled"
  Failed {} -> "failed"
  Stale _ _ -> "stale"
  Exhausted _ _ -> "exhausted"
  Interrupted _ _ -> "interrupted"
  Ceiling _ _ -> "ceiling"
  Unavailable _ -> "unavailable"

evidenceOf :: BackendOutcome -> Maybe BackendEvidence
evidenceOf = \case
  Completed evidence -> Just evidence
  Detached _ evidence -> Just evidence
  Cancelled evidence -> Just evidence
  Failed _ _ evidence -> Just evidence
  Stale _ evidence -> Just evidence
  Exhausted _ evidence -> Just evidence
  Interrupted _ evidence -> Just evidence
  Ceiling _ evidence -> Just evidence
  Unavailable _ -> Nothing

failureOf :: BackendOutcome -> Maybe Text
failureOf = \case
  Failed kind _ _ -> Just (T.pack (show kind))
  _ -> Nothing

summarizeEvents :: [BackendEvent] -> Maybe TurnSummary
summarizeEvents events = do
  outcome <- lastOutcome events
  let evidence = evidenceOf outcome
      outputs = [(channelName (outputChannel output), outputText output) | Output output <- events]
  pure
    TurnSummary
      { tsKind = outcomeKind outcome,
        tsStop = evidence >>= evidenceStopReason,
        tsSession = evidence >>= evidenceSessionId,
        tsReply = T.concat [text | (channel, text) <- outputs, channel == "reply"],
        tsOutputs = outputs,
        tsFailure = failureOf outcome,
        tsContextUsage = evidence >>= evidenceContextUsage
      }
  where
    lastOutcome [] = Nothing
    lastOutcome (Settled outcome : rest) = case lastOutcome rest of
      Just later -> Just later
      Nothing -> Just outcome
    lastOutcome (_ : rest) = lastOutcome rest

sharedTurnAgree :: TurnSummary -> TurnSummary -> Bool
sharedTurnAgree left right =
  tsKind left == tsKind right
    && tsStop left == tsStop right
    && tsReply left == tsReply right

nonEmptySid :: TurnSummary -> Bool
nonEmptySid summary = maybe False (not . T.null) (tsSession summary)

drainEvents :: Session -> IO [BackendEvent]
drainEvents session = do
  result <- timeout 10_000_000 (go [])
  pure $ fromMaybe [Settled (Failed TimeoutFailure "parity witness deadline" (BackendEvidence Nothing Nothing "" Nothing Nothing Nothing))] result
  where
    go acc = do
      event <- nextEvent session
      case event of
        Output _ -> go (event : acc)
        Settled _ -> pure (reverse (event : acc))

nextSettled :: Session -> IO (Maybe [BackendEvent])
nextSettled session = timeout 5_000_000 (go [])
  where
    go acc = do
      event <- nextEvent session
      case event of
        Output _ -> go (event : acc)
        Settled _ -> pure (reverse (event : acc))

runTurns :: Backend -> [BackendRequest] -> IO (BackendCapabilities, Maybe BackendOutcome, [([BackendEvent], Either SendError ())])
runTurns backend requests =
  bracket (openBackend backend) closeSession $ \session -> do
    let caps = sessionCapabilities session
        startup = sessionStartupFailure session
    turns <- mapM (turn session) requests
    pure (caps, startup, turns)
  where
    turn session request = do
      accepted <- sendSession session request
      case accepted of
        Left err -> pure ([], Left err)
        Right () -> do
          events <- drainEvents session
          pure (events, Right ())

readTextMaybe :: FilePath -> IO Text
readTextMaybe path = do
  exists <- doesFileExist path
  if exists then TIO.readFile path else pure ""

readTranscriptFrames :: FilePath -> IO [Text]
readTranscriptFrames path = do
  content <- readTextMaybe path
  pure
    [ raw
    | line <- T.lines content,
      Right (JObject fields) <- [decodeJson (encodeUtf8 line)],
      Just (JString raw) <- [lookup "raw" fields]
    ]

readSidMaybe :: FilePath -> IO (Maybe Text)
readSidMaybe path = do
  raw <- readTextMaybe path
  let sid = T.strip raw
  pure (if T.null sid then Nothing else Just sid)

commitOne :: FilePath -> Stamper UTCTime -> OBusPost -> IO (Stamper UTCTime, BPost')
commitOne root state open = runK (step (commitPost root)) (state, open)

-- ---------------------------------------------------------------------------
-- Bus/seat helpers
-- ---------------------------------------------------------------------------

parityRuntimeAgents :: FilePath -> RuntimeAgents
parityRuntimeAgents root =
  RuntimeAgents
    { runtimeCheckpoint = Step (K (\((), bus) -> ((),) <$> saveBusState root bus)),
      runtimeReport =
        Channel
          (K (\((), _) -> pure ()))
          (K (\() -> pure ((), ())))
    }

parityStopAgent :: SeatAgent
parityStopAgent =
  Channel
    (K (\(_, posts) -> pure (T.intercalate "\n" (map post posts))))
    ( K $ \() ->
        pure
          ( StopAfter (RefreshRequest (posixSecondsToUTCTime 1_800_000_000) 0 (RefreshPolicy 0 0 Nothing Nothing)),
            []
          )
    )

parityRunAgent :: SeatAgent
parityRunAgent =
  Channel
    (K (\(_, posts) -> pure (T.intercalate "\n" (map post posts))))
    (K (\() -> pure (CarryOn, [])))

prepareSeatRoot :: FilePath -> Text -> IO BusState
prepareSeatRoot root promptText = do
  TIO.writeFile (root </> "log.jsonl") ""
  initial <- loadLog root
  _ <- commitOne root initial (OPost ["probe"] ["seat"] [] promptText)
  pure (writeCursor "seat" 0 defaultBusState)

runSeatOnce :: FilePath -> Backend -> Text -> IO (Either RuntimeError (), [BPost'], Either Text BusState)
runSeatOnce root backend promptText = do
  initialBus <- prepareSeatRoot root promptText
  result <- runSeat (parityRuntimeAgents root) (Right initialBus) (Seat "seat" ["seat"] root) backend parityStopAgent
  posts <- readLogStrict (root </> "log.jsonl")
  state <- loadBusState root
  pure (result, posts, state)

-- ---------------------------------------------------------------------------
-- Scenario 1: fresh session and second turn
-- ---------------------------------------------------------------------------

freshTurnsAgree :: TurnSummary -> TurnSummary -> TurnSummary -> TurnSummary -> Bool
freshTurnsAgree h1 h2 d1 d2 =
  sharedTurnAgree h1 d1
    && sharedTurnAgree h2 d2
    && tsKind h1 == "completed"
    && tsKind h2 == "completed"
    && nonEmptySid h1
    && tsSession h1 == tsSession h2
    && nonEmptySid d1
    && tsSession d1 == tsSession d2

scenarioFreshSecond :: Verbosity -> IO [Bool]
scenarioFreshSecond verbosity = do
  envH <- newParityEnv "h-fresh"
  envD <- newParityEnv "d-fresh"
  let requestOne = defaultRequest "probe PARITY_REPLY=agreed"
      requestTwo = defaultRequest "probe second PARITY_REPLY=agreed"
  (hCaps, hStartup, hTurns) <-
    withHermesPath envH $ runTurns (hermesAt envH) [requestOne, requestTwo]
  hSid <- readSidMaybe (peHermesSession envH)
  hCalls <- readTextMaybe (peRoot envH </> "hermes-calls.log")
  let dTranscript = peRoot envD </> "fresh.jsonl"
  (dCaps, dStartup, dTurns) <- runTurns (dshAt envD dTranscript) [requestOne, requestTwo]
  dSid <- readSidMaybe (peDshSession envD)
  dFrames <- readTranscriptFrames dTranscript
  let h1 = summarizeEvents (fst (hTurns !! 0))
      h2 = summarizeEvents (fst (hTurns !! 1))
      d1 = summarizeEvents (fst (dTurns !! 0))
      d2 = summarizeEvents (fst (dTurns !! 1))
      bothCompleted = all (maybe False ((== "completed") . tsKind)) [h1, h2, d1, d2]
      sidAgree =
        isJust hSid
          && hSid == tsSession (fromMaybe emptySummary h1)
          && hSid == tsSession (fromMaybe emptySummary h2)
          && isJust dSid
          && dSid == tsSession (fromMaybe emptySummary d1)
          && dSid == tsSession (fromMaybe emptySummary d2)
      callsAgree = "fresh:" `T.isInfixOf` hCalls && "resume:" `T.isInfixOf` hCalls
      framesAgree =
        length [frame | frame <- dFrames, "session/new" `T.isInfixOf` frame] == 1
          && length [frame | frame <- dFrames, "session/prompt" `T.isInfixOf` frame] >= 2
      capsRecorded =
        hCaps == BackendCapabilities HermesBackend FileSessions OneShot True
          && dCaps == BackendCapabilities DshAcpBackend ServerSessions IncrementalEvents True
      agrees = case (h1, h2, d1, d2) of
        (Just a, Just b, Just c, Just d) -> freshTurnsAgree a b c d
        _ -> False
      mutationRejected = case (h1, h2, d1, d2) of
        (Just a, Just b, Just c, Just d) -> not (freshTurnsAgree a b c (d {tsSession = Just "mutated-session"}))
        _ -> False
  checks <-
    sequence
      [ checkV verbosity "scenario 1 fresh session and second turn: Hermes and DSH agree on reply, settlement, and continued session identity" $
          hStartup == Nothing && dStartup == Nothing && bothCompleted && agrees && sidAgree && callsAgree && framesAgree,
        checkV verbosity "scenario 1 capability boundary: Hermes file/one-shot and DSH server/incremental are recorded, not flattened" capsRecorded,
        checkV verbosity "mutation: changed second-turn session identity fails the fresh/second comparison" mutationRejected
      ]
  removePathForcibly (peRoot envH)
  removePathForcibly (peRoot envD)
  pure checks

emptySummary :: TurnSummary
emptySummary = TurnSummary "empty" Nothing Nothing "" [] Nothing Nothing

-- ---------------------------------------------------------------------------
-- Scenario 2: process restart and native resume
-- ---------------------------------------------------------------------------

resumeTranscriptAgree :: [Text] -> Bool
resumeTranscriptAgree frames =
  any ("session/resume" `T.isInfixOf`) frames
    && not (any ("session/new" `T.isInfixOf`) frames)

scenarioRestartResume :: Verbosity -> IO [Bool]
scenarioRestartResume verbosity = do
  envH <- newParityEnv "h-resume"
  envD <- newParityEnv "d-resume"
  let r1 = defaultRequest "probe PARITY_REPLY=resumed-one"
      r2 = defaultRequest "probe PARITY_REPLY=resumed-two"
  (_, hStartup1, hTurns1) <- withHermesPath envH $ runTurns (hermesAt envH) [r1]
  hSid1 <- readSidMaybe (peHermesSession envH)
  (_, hStartup2, hTurns2) <- withHermesPath envH $ runTurns (hermesAt envH) [r2]
  hSid2 <- readSidMaybe (peHermesSession envH)
  hCalls <- readTextMaybe (peRoot envH </> "hermes-calls.log")
  let dT1 = peRoot envD </> "resume-1.jsonl"
      dT2 = peRoot envD </> "resume-2.jsonl"
  (_, dStartup1, dTurns1) <- runTurns (dshAt envD dT1) [r1]
  dSid1 <- readSidMaybe (peDshSession envD)
  (_, dStartup2, dTurns2) <- runTurns (dshAt envD dT2) [r2]
  dSid2 <- readSidMaybe (peDshSession envD)
  dFrames1 <- readTranscriptFrames dT1
  dFrames2 <- readTranscriptFrames dT2
  let h1 = summarizeEvents (fst (hTurns1 !! 0))
      h2 = summarizeEvents (fst (hTurns2 !! 0))
      d1 = summarizeEvents (fst (dTurns1 !! 0))
      d2 = summarizeEvents (fst (dTurns2 !! 0))
      turnsAgree = case (h1, h2, d1, d2) of
        (Just a, Just b, Just c, Just d) -> sharedTurnAgree a c && sharedTurnAgree b d && tsKind a == "completed" && tsKind b == "completed"
        _ -> False
      sidStable = isJust hSid1 && hSid1 == hSid2 && isJust dSid1 && dSid1 == dSid2 && hSid1 /= dSid1
      hermesResumed = maybe False (\sid -> ("resume:" <> sid) `T.isInfixOf` hCalls) hSid1
      dshResumed = resumeTranscriptAgree dFrames2
      dshFirstFresh = any ("session/new" `T.isInfixOf`) dFrames1
      dshClosed = any ("session/close" `T.isInfixOf`) dFrames1 && any ("session/close" `T.isInfixOf`) dFrames2
      mutationRejected =
        resumeTranscriptAgree dFrames2
          && not (resumeTranscriptAgree (dFrames2 <> ["{\"method\":\"session/new\"}"]))
  -- explicit session-choice capability difference
  let explicitSid = fromMaybe "hermes-session-1" hSid2
  (_, _, hExplicitTurns) <-
    withHermesPath envH $
      runTurns (hermesAt envH) [BackendRequest "probe PARITY_REPLY=explicit" (ResumeSession explicitSid)]
  let hExplicitOk = case hExplicitTurns of
        [(events, Right ())] -> maybe False ((== "completed") . tsKind) (summarizeEvents events)
        _ -> False
  let dExplicitTranscript = peRoot envD </> "explicit.jsonl"
  (_, _, dExplicitTurns) <-
    runTurns
      (dshAt envD dExplicitTranscript)
      [BackendRequest "probe PARITY_REPLY=explicit" (ResumeSession (fromMaybe "dsh-session-1" dSid2))]
  dExplicitFrames <- readTranscriptFrames dExplicitTranscript
  dExplicitSidAfter <- readSidMaybe (peDshSession envD)
  let dExplicitRefused = case dExplicitTurns of
        [(_, Left SendUnsupportedSession)] -> True
        _ -> False
      dExplicitNoPrompt = not (any ("session/prompt" `T.isInfixOf`) dExplicitFrames)
      dExplicitSidUnchanged = dExplicitSidAfter == dSid2
  checks <-
    sequence
      [ checkV verbosity "scenario 2 process restart and native resume: both retain stored session id and complete a resumed turn" $
          hStartup1 == Nothing
            && hStartup2 == Nothing
            && dStartup1 == Nothing
            && dStartup2 == Nothing
            && turnsAgree
            && sidStable
            && hermesResumed
            && dshResumed
            && dshFirstFresh
            && dshClosed,
        checkV verbosity "mutation: a second-turn session/new transcript fails the native-resume comparison" mutationRejected,
        checkV verbosity "scenario 2 capability boundary: explicit ResumeSession is accepted by Hermes FileSessions; DSH ServerSessions (session bound at open) refuses SendUnsupportedSession without prompting or changing the stored id" $
          hExplicitOk && dExplicitRefused && dExplicitNoPrompt && dExplicitSidUnchanged
      ]
  removePathForcibly (peRoot envH)
  removePathForcibly (peRoot envD)
  pure checks

-- ---------------------------------------------------------------------------
-- Scenario 3: ordered reply/thought/tool/usage events
-- ---------------------------------------------------------------------------

orderedDshTopics :: [Text]
orderedDshTopics = ["thought", "tool", "reply", "tool", "usage"]

scenarioOrderedEvents :: Verbosity -> IO [Bool]
scenarioOrderedEvents verbosity = do
  envH <- newParityEnv "h-ordered"
  envD <- newParityEnv "d-ordered"
  let request = defaultRequest "PARITY_ORDERED PARITY_REPLY=ordered"
  (_, hStartup, hTurns) <- withHermesPath envH $ runTurns (hermesAt envH) [request]
  let dTranscript = peRoot envD </> "ordered.jsonl"
  (_, dStartup, dTurns) <- runTurns (dshAt envD dTranscript) [request]
  let hSum = summarizeEvents (fst (hTurns !! 0))
      dSum = summarizeEvents (fst (dTurns !! 0))
      hTopics = maybe [] (map fst . tsOutputs) hSum
      dTopics = maybe [] (map fst . tsOutputs) dSum
      sharedAgree = case (hSum, dSum) of
        (Just h, Just d) -> sharedTurnAgree h d && tsKind h == "completed" && tsKind d == "completed"
        _ -> False
      dshOrdered = dTopics == orderedDshTopics
      hermesOneShot = hTopics == ["reply"]
      dshContext = dSum >>= tsContextUsage
      orderedAgree = sharedAgree && dshOrdered && hermesOneShot
      swapped = case dTopics of
        (a : b : rest) -> [b, a] <> rest
        _ -> dTopics
      mutationOrdered = sharedAgree && dshOrdered && swapped /= orderedDshTopics
  checks <-
    sequence
      [ checkV verbosity "scenario 3 ordered events: shared reply/settlement agree; Hermes is one-shot reply only and DSH carries native ordered thought/tool/usage extension" $
          hStartup == Nothing && dStartup == Nothing && orderedAgree && dshContext == Just (BackendContextUsage 999999 (Just 1000000)),
        checkV verbosity "mutation: swapping ordered DSH event order fails the ordered-event comparison" mutationOrdered,
        checkV verbosity "mutation: divergent reply text fails the shared-turn comparison" $
          case (hSum, dSum) of
            (Just h, Just d) -> sharedAgree && not (sharedTurnAgree h (d {tsReply = "different"}))
            _ -> False
      ]
  removePathForcibly (peRoot envH)
  removePathForcibly (peRoot envD)
  pure checks

-- ---------------------------------------------------------------------------
-- Scenario 4: cancellation, stale sessions, failures, explicit close
-- ---------------------------------------------------------------------------

waitUntil :: IO Bool -> Int -> IO Bool
waitUntil action attempts = do
  ok <- action
  if ok
    then pure True
    else
      if attempts <= 0
        then pure False
        else threadDelay 20_000 >> waitUntil action (attempts - 1)

readPidFile :: FilePath -> IO (Maybe Int)
readPidFile path = do
  raw <- readTextMaybe path
  pure (readMaybe (T.unpack (T.strip raw)))

processAlive :: Int -> IO Bool
processAlive pid = do
  result <- try @IOException (signalProcess nullSignal (fromIntegral pid :: CPid))
  pure $ case result of
    Right () -> True
    Left _ -> False

groupAlive :: Int -> IO Bool
groupAlive pgid = do
  result <- try @IOException (signalProcessGroup nullSignal (fromIntegral pgid :: CPid))
  pure $ case result of
    Right () -> True
    Left _ -> False

waitProcessDead :: Int -> IO Bool
waitProcessDead pid = waitUntil (fmap not (processAlive pid)) 100

waitGroupDead :: Int -> IO Bool
waitGroupDead pgid = waitUntil (fmap not (groupAlive pgid)) 100

closeAgree :: Either SendError () -> Either SendError () -> [Text] -> Bool
closeAgree hermesSend dshSend frames =
  hermesSend == Left SendClosed
    && dshSend == Left SendClosed
    && any ("session/close" `T.isInfixOf`) frames

scenarioLifecycle :: Verbosity -> IO [Bool]
scenarioLifecycle verbosity = do
  -- cancellation
  envHC <- newParityEnv "h-cancel"
  envDC <- newParityEnv "d-cancel"
  envHR <- newParityEnv "h-race"
  let marker = peRoot envHC </> "hermes-started"
      parentMarker = marker <> ".parent"
      childMarker = marker <> ".child"
  (hCancelResult, hCancelSummary, hCancelEvidence, hCancelPrompt, hCancelChildDead, hCancelGroupDead, hCancelPostClose) <-
    withHermesPath envHC $ do
      session <- openBackend (hermesAt envHC)
      accepted <- sendSession session (defaultRequest ("PARITY_CANCEL=" <> T.pack marker <> " PARITY_REPLY=cancel"))
      let readyMarker = do
            m <- doesFileExist marker
            p <- doesFileExist parentMarker
            c <- doesFileExist childMarker
            pure (m && p && c)
      started <- waitUntil readyMarker 100
      parentPid <- readPidFile parentMarker
      childPid <- readPidFile childMarker
      childAliveBefore <- maybe (pure False) processAlive childPid
      cancelled <- timeout 2_000_000 (cancelSession session)
      terminal <- nextSettled session
      closeSession session
      postClose <- sendSession session (defaultRequest "after close")
      childDead <- maybe (pure False) waitProcessDead childPid
      parentDead <- maybe (pure False) waitProcessDead parentPid
      groupDead <- maybe (pure False) waitGroupDead parentPid
      let evidenceOk = case terminal of
            Just [Settled (Cancelled ev)] -> maybe False (/= 0) (evidenceExitCode ev)
            _ -> False
      pure
        ( accepted == Right () && started && childAliveBefore && cancelled == Just True,
          terminal >>= summarizeEvents,
          evidenceOk,
          cancelled == Just True,
          childDead && parentDead,
          groupDead,
          postClose
        )
  (dCancelResult, dCancelSummary, dCancelFrames) <-
    do
      let transcript = peRoot envDC </> "cancel.jsonl"
      session <- openBackend (dshAt envDC transcript)
      accepted <- sendSession session (defaultRequest "PARITY_CANCEL=1 PARITY_REPLY=cancel")
      first <- timeout 3_000_000 (nextEvent session)
      cancelled <- cancelSession session
      terminal <- nextSettled session
      closeSession session
      frames <- readTextMaybe transcript
      let firstOk = case first of
            Just (Output output) -> outputChannel output == ThoughtOutput && outputText output == "before cancel"
            _ -> False
      pure (accepted == Right () && firstOk && cancelled, terminal >>= summarizeEvents, frames)
  let cancelOrdered = "session/prompt" `T.isInfixOf` dCancelFrames && "session/cancel" `T.isInfixOf` dCancelFrames
      cancelAgree = case (hCancelSummary, dCancelSummary) of
        (Just h, Just d) -> sharedTurnAgree h d && tsKind h == "cancelled" && tsKind d == "cancelled" && tsStop h == Just "cancelled" && tsStop d == Just "cancelled"
        _ -> False
      cancelCheck =
        hCancelResult && dCancelResult && cancelAgree && cancelOrdered
      cancelMutation =
        case (hCancelSummary, dCancelSummary) of
          (Just h, Just d) -> cancelAgree && not (sharedTurnAgree h (d {tsKind = "completed"}))
          _ -> False
      cancelLifecycleCheck =
        hCancelPrompt
          && hCancelEvidence
          && hCancelChildDead
          && hCancelGroupDead
          && hCancelPostClose == Left SendClosed
          && maybe False ((== "cancelled") . tsKind) hCancelSummary
  cancelVerdict <- checkV verbosity "scenario 4a cancellation: both terminate Cancelled and cancelSession observes the terminal outcome" cancelCheck
  cancelMutationVerdict <- checkV verbosity "mutation: a completed outcome fails the cancellation comparison" cancelMutation
  cancelLifecycleVerdict <-
    checkV verbosity "scenario 4a CLI/Hermes cancellation: prompt cancel, process group and child dead, non-zero Cancelled evidence, post-close SendClosed" cancelLifecycleCheck

  -- normal completion racing a late cancel: must stay Completed, not masked
  let raceMarker = peRoot envHR </> "hermes-race"
      raceParent = raceMarker <> ".parent"
      raceChild = raceMarker <> ".child"
  (raceCancelResult, raceSummary, raceChildDead, raceGroupDead, racePostClose) <-
    withHermesPath envHR $ do
      session <- openBackend (hermesAt envHR)
      accepted <- sendSession session (defaultRequest ("PARITY_RACE=" <> T.pack raceMarker <> " PARITY_REPLY=race"))
      let readyRace = do
            m <- doesFileExist raceMarker
            p <- doesFileExist raceParent
            c <- doesFileExist raceChild
            pure (m && p && c)
      started <- waitUntil readyRace 100
      parentPid <- readPidFile raceParent
      childPid <- readPidFile raceChild
      parentDeadBefore <- maybe (pure False) waitProcessDead parentPid
      childAliveBefore <- maybe (pure False) processAlive childPid
      raceCancel <- timeout 2_000_000 (cancelSession session)
      terminal <- nextSettled session
      closeSession session
      postClose <- sendSession session (defaultRequest "after close")
      childDead <- maybe (pure False) waitProcessDead childPid
      groupDead <- maybe (pure False) waitGroupDead parentPid
      pure
        ( if accepted == Right () && started && parentDeadBefore && childAliveBefore then raceCancel else Just True,
          terminal >>= summarizeEvents,
          childDead && parentDeadBefore,
          groupDead,
          postClose
        )
  let raceSummaryMasked = fmap (\summary -> summary {tsKind = "cancelled"}) raceSummary
      raceCompletedWitness summary = case summary of
        Just value -> tsKind value == "completed" && tsReply value == "race reply" && tsStop value == Just "end_turn"
        Nothing -> False
      raceCompleted = raceCancelResult == Just False && raceCompletedWitness raceSummary
      raceMutationRejected = raceCompleted && not (raceCompletedWitness raceSummaryMasked)
      raceLifecycle = raceCompleted && raceChildDead && raceGroupDead && racePostClose == Left SendClosed
  raceVerdict <-
    checkV verbosity "scenario 4a normal completion racing a late cancel remains Completed and is not masked as Cancelled" raceCompleted
  raceMutationVerdict <-
    checkV verbosity "mutation: masking a completed race outcome as Cancelled fails the normal-completion witness" raceMutationRejected
  raceLifecycleVerdict <-
    checkV verbosity "scenario 4a race cleanup: late-cancel child/group dead and post-close send SendClosed" raceLifecycle

  -- failure
  envHF <- newParityEnv "h-fail"
  envDF <- newParityEnv "d-fail"
  (_, hFailStartup, hFailTurns) <- withHermesPath envHF $ runTurns (hermesAt envHF) [defaultRequest "PARITY_FAIL"]
  (_, dFailStartup, dFailTurns) <- runTurns (dshAt envDF (peRoot envDF </> "fail.jsonl")) [defaultRequest "PARITY_FAIL"]
  let hFail = summarizeEvents (fst (hFailTurns !! 0))
      dFail = summarizeEvents (fst (dFailTurns !! 0))
      failAgree = case (hFail, dFail) of
        (Just h, Just d) ->
          tsKind h == "failed"
            && tsKind d == "failed"
            && tsReply h == ""
            && tsReply d == ""
            && tsFailure h == Just "ProcessFailure"
            && tsFailure d == Just "ProtocolFailure"
        _ -> False
      failMutation = case (hFail, dFail) of
        (Just h, Just d) -> failAgree && not (tsKind h == "completed" || tsKind d == "completed")
        _ -> False
  failVerdict <-
    checkV verbosity "scenario 4b failures: both settle Failed with empty reply; Hermes ProcessFailure and DSH ProtocolFailure remain backend-native" $
      hFailStartup == Nothing && dFailStartup == Nothing && failAgree
  failMutationVerdict <- checkV verbosity "mutation: treating a failed turn as completed fails the failure comparison" failMutation

  -- explicit close
  envHX <- newParityEnv "h-close"
  envDX <- newParityEnv "d-close"
  hCloseSend <-
    withHermesPath envHX $ do
      session <- openBackend (hermesAt envHX)
      closeSession session
      sendSession session (defaultRequest "after close")
  let dCloseTranscript = peRoot envDX </> "close.jsonl"
  (dCloseSend, dCloseFrames) <-
    do
      session <- openBackend (dshAt envDX dCloseTranscript)
      closeSession session
      leftover <- sendSession session (defaultRequest "after close")
      frames <- readTranscriptFrames dCloseTranscript
      pure (leftover, frames)
  let closeCheck = closeAgree hCloseSend dCloseSend dCloseFrames
      closeMutation = closeCheck && not (closeAgree hCloseSend dCloseSend (filter (not . T.isInfixOf "session/close") dCloseFrames))
  closeVerdict <- checkV verbosity "scenario 4c explicit close: both reject later sends with SendClosed; DSH sends session/close before closing its process" closeCheck
  closeMutationVerdict <- checkV verbosity "mutation: missing session/close frame fails the clean-close comparison" closeMutation

  -- stale resume: both recover with a fresh retry after a stale stored session
  envHS <- newParityEnv "h-stale"
  envDS <- newParityEnv "d-stale"
  TIO.writeFile (peHermesSession envHS) "stale-sid\n"
  let hStalePrompt = "probe PARITY_REPLY=recovered"
  (hStaleResult, hStalePosts, _) <-
    withHermesPath envHS $ runSeatOnce (peRoot envHS) (hermesAt envHS) hStalePrompt
  hCalls <- readTextMaybe (peRoot envHS </> "hermes-calls.log")
  TIO.writeFile (peDshSession envDS) "stale-sid\n"
  let dStaleTranscript = peRoot envDS </> "stale.jsonl"
  (dStaleResult, dStalePosts, _) <-
    runSeatOnce (peRoot envDS) (dshAt envDS dStaleTranscript) hStalePrompt
  dStaleFrames <- readTranscriptFrames dStaleTranscript
  dStaleCalls <- readTextMaybe (peRoot envDS </> "dsh-calls.log")
  dStaleSid <- readSidMaybe (peDshSession envDS)
  let hermesRecovered =
        hStaleResult == Right ()
          && any (\p -> to (snd p) == ["completed"]) hStalePosts
          && "stale:stale-sid" `T.isInfixOf` hCalls
          && "fresh:" `T.isInfixOf` hCalls
      dshRecovered =
        dStaleResult == Right ()
          && any (\p -> to (snd p) == ["completed"]) dStalePosts
          && not (any (\p -> to (snd p) == ["failed"]) dStalePosts)
          && "stale:stale-sid" `T.isInfixOf` dStaleCalls
          && "new:" `T.isInfixOf` dStaleCalls
          && "prompt:" `T.isInfixOf` dStaleCalls
          && isJust dStaleSid
          && dStaleSid /= Just "stale-sid"
          && any ("session/resume" `T.isInfixOf`) dStaleFrames
          && any ("session/new" `T.isInfixOf`) dStaleFrames
          && any ("session/prompt" `T.isInfixOf`) dStaleFrames
          && any ("session/close" `T.isInfixOf`) dStaleFrames
          && "session not found" `T.isInfixOf` T.concat dStaleFrames
      staleRecoveryAgrees hermes dsh = hermes && dsh
      staleAgree = staleRecoveryAgrees hermesRecovered dshRecovered
      -- Named asymmetric-recovery mutant: DSH stale recovery is dropped while
      -- Hermes remains recovered; the agreement witness must fail.
      staleMutation = staleAgree && not (staleRecoveryAgrees hermesRecovered False)
  staleVerdict <- checkV verbosity "scenario 4d stale session recovery: both Hermes and DSH retry fresh after a stale stored session and complete the seat with a new session id" staleAgree
  staleMutationVerdict <-
    checkV verbosity "mutation: asymmetric stale recovery (DSH missing fresh retry) fails the stale-recovery agreement" staleMutation

  -- unrelated resume failure remains a startup failure, not stale recovery
  envDB <- newParityEnv "d-broken"
  TIO.writeFile (peDshSession envDB) "broken-sid\n"
  let dBrokenTranscript = peRoot envDB </> "broken.jsonl"
  (_, dBrokenStartup, dBrokenTurns) <-
    runTurns (dshAt envDB dBrokenTranscript) [defaultRequest "probe PARITY_REPLY=never"]
  dBrokenFrames <- readTranscriptFrames dBrokenTranscript
  let dBrokenFailure = case dBrokenStartup of
        Just (Failed ProtocolFailure why _) -> "resume refused" `T.isInfixOf` why
        _ -> False
      dBrokenNoFallback =
        not (any ("session/new" `T.isInfixOf`) dBrokenFrames)
          && not (any ("session/prompt" `T.isInfixOf`) dBrokenFrames)
          && case dBrokenTurns of
            [(_, Left SendClosed)] -> True
            _ -> False
  brokenVerdict <-
    checkV verbosity "scenario 4d unrelated resume failure remains a startup failure without stale fresh fallback or prompt" $
      dBrokenFailure && dBrokenNoFallback
  removePathForcibly (peRoot envHC)
  removePathForcibly (peRoot envDC)
  removePathForcibly (peRoot envHR)
  removePathForcibly (peRoot envHF)
  removePathForcibly (peRoot envDF)
  removePathForcibly (peRoot envHX)
  removePathForcibly (peRoot envDX)
  removePathForcibly (peRoot envHS)
  removePathForcibly (peRoot envDS)
  removePathForcibly (peRoot envDB)
  pure
    [ cancelVerdict,
      cancelMutationVerdict,
      cancelLifecycleVerdict,
      raceVerdict,
      raceMutationVerdict,
      raceLifecycleVerdict,
      failVerdict,
      failMutationVerdict,
      closeVerdict,
      closeMutationVerdict,
      staleVerdict,
      staleMutationVerdict,
      brokenVerdict
    ]

-- ---------------------------------------------------------------------------
-- Scenario 5: exact-token refresh
-- ---------------------------------------------------------------------------

refreshMeterAgree :: Int -> Int -> Int -> Bool -> Bool
refreshMeterAgree exactTokens occupancyTokens threshold triggered =
  triggered == (exactTokens >= threshold)
    && (exactTokens >= threshold || occupancyTokens < threshold || not triggered)

refreshLowObservation :: Int -> IO RefreshObservation
refreshLowObservation tokens = do
  let policy = RefreshPolicy 150000 400000 Nothing Nothing
      meter = actionAgent (const (pure (Right tokens)))
      main = actionAgent (const (pure ()))
  (_, (_, observation)) <-
    runK
      (step (refresh meter main))
      (initialRefreshState, (posixSecondsToUTCTime 1_800_000_000, Just policy, ()))
  pure observation

runRefreshSeat :: FilePath -> Backend -> IO (Either Text Int) -> FilePath -> Text -> IO [BPost']
runRefreshSeat root backend meter sessionFile promptText = do
  TIO.writeFile (root </> "log.jsonl") ""
  initialLog <- loadLog root
  _ <- commitOne root initialLog (OPost ["probe"] ["seat"] [] promptText)
  checks <- newIORef (0 :: Int)
  let policy = RefreshPolicy 150000 400000 (Just "PRE") (Just "POST")
      initialBus = writeCursor "seat" 0 (writeRefreshPolicy (Just policy) defaultBusState)
      baseAgents = parityRuntimeAgents root
      checkpointAfterHandoff =
        Step
          ( K $ \((), bus) -> do
              n <- atomicModifyIORef' checks (\count -> let next = count + 1 in (next, next))
              if n >= 4
                then ioError (userError "parity refresh handoff observed")
                else ((),) <$> saveBusState root bus
          )
      agents = baseAgents {runtimeCheckpoint = checkpointAfterHandoff}
      seat = Seat "seat" ["seat"] root
      reboot = RebootConfig sessionFile
  _ <-
    timeout 10_000_000 $
      try @SomeException
        (runRefreshedSeatWithMeter meter agents (Right initialBus) reboot seat backend parityRunAgent)
  readLogStrict (root </> "log.jsonl")

scenarioExactRefresh :: Verbosity -> IO [Bool]
scenarioExactRefresh verbosity = do
  envH <- newParityEnv "h-refresh"
  envD <- newParityEnv "d-refresh"
  let promptHigh = "probe PARITY_REPLY=refreshed PARITY_TOKENS=150000"
  hPosts <-
    withHermesPath envH $
      runRefreshSeat
        (peRoot envH)
        (hermesAt envH)
        (fmap snd <$> readHermesUsage (peHermesSession envH))
        (peHermesSession envH)
        promptHigh
  dPosts <-
    runRefreshSeat
      (peRoot envD)
      (dshAt envD (peRoot envD </> "refresh.jsonl"))
      (fmap snd <$> readDshSessionUsage (peDshHome envD) (peDshSession envD))
      (peDshSession envD)
      promptHigh
  let hHandoff =
        [post (snd p) | p <- hPosts, from (snd p) == ["refresh"] && to (snd p) == ["seat"]]
      dHandoff =
        [post (snd p) | p <- dPosts, from (snd p) == ["refresh"] && to (snd p) == ["seat"]]
      handoffAgrees =
        not (null hHandoff)
          && not (null dHandoff)
          && all (T.isInfixOf "refresh prompt tokens: 150000") (take 1 hHandoff)
          && all (T.isInfixOf "refresh prompt tokens: 150000") (take 1 dHandoff)
          && any (T.isInfixOf "previous session:") (take 1 hHandoff)
          && any (T.isInfixOf "previous session:") (take 1 dHandoff)
  highCheck <- checkV verbosity "scenario 5a exact-token refresh: both Hermes usage anchor and DSH native per-attempt tokens trigger the same 150000 handoff with archive facts" handoffAgrees

  -- low native tokens with high ACP occupancy never trigger refresh or supply meter
  envHL <- newParityEnv "h-low"
  envDL <- newParityEnv "d-low"
  (_, _, _) <- withHermesPath envHL $ runTurns (hermesAt envHL) [defaultRequest "PARITY_REPLY=low PARITY_TOKENS=1000"]
  hMeter <- withHermesPath envHL $ fmap snd <$> readHermesUsage (peHermesSession envHL)
  (_, _, dLowTurns) <-
    runTurns
      (dshAt envDL (peRoot envDL </> "low.jsonl"))
      [defaultRequest "PARITY_REPLY=low PARITY_TOKENS=1000 PARITY_OCCUPANCY"]
  dMeter <- fmap snd <$> readDshSessionUsage (peDshHome envDL) (peDshSession envDL)
  let dLowSummary = summarizeEvents (fst (dLowTurns !! 0))
      occupancyEvidence = dLowSummary >>= tsContextUsage
  hLowObs <- case hMeter of
    Right tokens -> Just <$> refreshLowObservation tokens
    Left _ -> pure Nothing
  dLowObs <- case dMeter of
    Right tokens -> Just <$> refreshLowObservation tokens
    Left _ -> pure Nothing
  let lowAgree =
        hMeter == Right 1000
          && dMeter == Right 1000
          && hLowObs == Just (RefreshObserved 1000)
          && dLowObs == Just (RefreshObserved 1000)
          && occupancyEvidence == Just (BackendContextUsage 999999 (Just 1000000))
      occupancyMutation =
        refreshMeterAgree 1000 999999 150000 False
          && not (refreshMeterAgree 1000 999999 150000 True)
  lowCheck <- checkV verbosity "scenario 5b occupancy boundary: low exact native tokens stay below threshold while ACP usage_update occupancy 999999 is retained only as evidence" lowAgree
  occupancyMutationCheck <- checkV verbosity "mutation: substituting ACP occupancy for the exact refresh meter fails the refresh comparison" occupancyMutation
  removePathForcibly (peRoot envH)
  removePathForcibly (peRoot envD)
  removePathForcibly (peRoot envHL)
  removePathForcibly (peRoot envDL)
  pure [highCheck, lowCheck, occupancyMutationCheck]

-- ---------------------------------------------------------------------------
-- Scenario 6: publication order, ancestry, cursors, transactions, settlement
-- ---------------------------------------------------------------------------

data PostView = PostView
  { pvFrom :: [Text],
    pvTo :: [Text],
    pvEdge :: [Natural],
    pvBody :: Text
  }
  deriving (Eq, Show)

viewPosts :: [BPost'] -> [PostView]
viewPosts posts =
  [ PostView (from (snd p)) (to (snd p)) (edge (snd p)) (post (snd p))
  | p <- posts,
    from (snd p) == ["seat"]
  ]

publicationAgree :: [PostView] -> [PostView] -> Maybe Natural -> Maybe Natural -> Maybe Natural -> Maybe Natural -> Bool
publicationAgree hPosts dPosts hCursor hTxn dCursor dTxn =
  hCursor == Just 1
    && hTxn == Just 1
    && dCursor == Just 1
    && dTxn == Just 1
    && not (null hPosts)
    && not (null dPosts)
    && startsHome hPosts
    && last (map firstTopic hPosts) == "assembled"
    && last (map firstTopic dPosts) == "assembled"
    && any ((== "completed") . firstTopic) hPosts
    && any ((== "completed") . firstTopic) dPosts
    && all ((== [0]) . pvEdge) (hPosts <> dPosts)
    && [pvBody p | p <- hPosts, firstTopic p == "reply"] == [pvBody p | p <- dPosts, firstTopic p == "reply"]
    && [pvBody p | p <- hPosts, firstTopic p == "assembled"] == [pvBody p | p <- dPosts, firstTopic p == "assembled"]
    && map firstTopic dPosts == ["started", "thought", "tool", "reply", "tool", "usage", "completed", "assembled"]
  where
    firstTopic p = case pvTo p of
      topic : _ -> topic
      [] -> ""
    startsHome posts = case map firstTopic posts of
      "started" : _ -> True
      _ -> False

scenarioPublication :: Verbosity -> IO [Bool]
scenarioPublication verbosity = do
  envH <- newParityEnv "h-publication"
  envD <- newParityEnv "d-publication"
  let promptText = "PARITY_ORDERED PARITY_REPLY=ordered"
  (hResult, hPosts, hState) <-
    withHermesPath envH $ runSeatOnce (peRoot envH) (hermesAt envH) promptText
  (dResult, dPosts, dState) <-
    runSeatOnce (peRoot envD) (dshAt envD (peRoot envD </> "publication.jsonl")) promptText
  let hView = viewPosts hPosts
      dView = viewPosts dPosts
      hCursor = either (const Nothing) (Just . (\bus -> readCursorAll bus "seat")) hState
      hTxn = either (const Nothing) (\bus -> readTransaction bus "seat") hState
      dCursor = either (const Nothing) (Just . (\bus -> readCursorAll bus "seat")) dState
      dTxn = either (const Nothing) (\bus -> readTransaction bus "seat") dState
      agrees = hResult == Right () && dResult == Right () && publicationAgree hView dView hCursor hTxn dCursor dTxn
      mutationEdge =
        publicationAgree hView dView hCursor hTxn dCursor dTxn
          && not (publicationAgree hView dView hCursor hTxn dCursor (Just 0))
      mutationOrder =
        publicationAgree hView dView hCursor hTxn dCursor dTxn
          && not (publicationAgree hView dView hCursor hTxn (Just 0) dTxn)
  checks <-
    sequence
      [ checkV verbosity "scenario 6 publication: Hermes and DSH share start/reply/completed/assembled semantics, ancestry, cursor and transaction settlement, with DSH native event order" agrees,
        checkV verbosity "mutation: wrong transaction or ancestry settlement fails the publication comparison" (mutationEdge && mutationOrder)
      ]
  removePathForcibly (peRoot envH)
  removePathForcibly (peRoot envD)
  pure checks

-- ---------------------------------------------------------------------------
-- Scenario 7: idle behaviour and clean shutdown
-- ---------------------------------------------------------------------------

idleAgree :: Text -> [Text] -> Either SendError () -> Either SendError () -> Bool
idleAgree hermesCalls dshFrames hermesAfterClose dshAfterClose =
  not ("prompt" `T.isInfixOf` hermesCalls)
    && not (any ("session/prompt" `T.isInfixOf`) dshFrames)
    && not (null dshFrames)
    && hermesAfterClose == Left SendClosed
    && dshAfterClose == Left SendClosed

scenarioIdleShutdown :: Verbosity -> IO [Bool]
scenarioIdleShutdown verbosity = do
  envH <- newParityEnv "h-idle"
  envD <- newParityEnv "d-idle"
  (hStartup, hAfterClose) <-
    withHermesPath envH $ do
      session <- openBackend (hermesAt envH)
      let startup = sessionStartupFailure session
      closeSession session
      leftover <- sendSession session (defaultRequest "after idle close")
      pure (startup, leftover)
  let dTranscript = peRoot envD </> "idle.jsonl"
  (dStartup, dAfterClose, dFrames) <-
    do
      session <- openBackend (dshAt envD dTranscript)
      let startup = sessionStartupFailure session
      closeSession session
      leftover <- sendSession session (defaultRequest "after idle close")
      frames <- readTranscriptFrames dTranscript
      pure (startup, leftover, frames)
  hCalls <- readTextMaybe (peRoot envH </> "hermes-calls.log")
  let agrees = hStartup == Nothing && dStartup == Nothing && idleAgree hCalls dFrames hAfterClose dAfterClose
      closePresent = any ("session/close" `T.isInfixOf`) dFrames
      mutationRejected = agrees && not (idleAgree hCalls (dFrames <> ["{\"method\":\"session/prompt\"}"]) hAfterClose dAfterClose)
  checks <-
    sequence
      [ checkV verbosity "scenario 7 idle and clean shutdown: both stay prompt-free while idle, close cleanly (DSH session/close), and reject later sends" (agrees && closePresent),
        checkV verbosity "mutation: an idle prompt or non-closed send fails the idle/shutdown comparison" mutationRejected
      ]
  removePathForcibly (peRoot envH)
  removePathForcibly (peRoot envD)
  pure checks

-- ---------------------------------------------------------------------------
-- Topic
-- ---------------------------------------------------------------------------

parityTopic :: Verbosity -> IO [Bool]
parityTopic verbosity = do
  when (verbosity == Axioms) $ putStrLn "scripted Hermes/DSH differential parity matrix"
  s1 <- scenarioFreshSecond verbosity
  s2 <- scenarioRestartResume verbosity
  s3 <- scenarioOrderedEvents verbosity
  s4 <- scenarioLifecycle verbosity
  s5 <- scenarioExactRefresh verbosity
  s6 <- scenarioPublication verbosity
  s7 <- scenarioIdleShutdown verbosity
  pure (concat [s1, s2, s3, s4, s5, s6, s7])
