{-# LANGUAGE OverloadedStrings #-}

-- | ACP seat (R2a): scripted in-memory protocol and activity witnesses.
module Axioma.Backend.Acp
  ( acpTopic,
  )
where

import Axioma.Test (tempRoot)
import Circuit.Axioma.Test (Verbosity (..), checkV)
import Circuit.Category (K (..))
import Circuit.Channel (Channel (..))
import Circuit.Parser.Json (Json (..), decodeJson, encodeJson)
import Control.Exception (IOException, bracket, throwIO, try)
import Control.Monad (when)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Maybe (fromMaybe, isNothing, mapMaybe)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import Data.Text.IO qualified as TIO
import Data.Time (UTCTime, addUTCTime, diffUTCTime)
import Data.Time.Clock (NominalDiffTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import FreeAgent.Backend
  ( AcpAdapterError (..),
    AcpAdapterLegs (..),
    AcpCloseDecision (..),
    BackendCapabilities (..),
    BackendContextUsage (..),
    BackendEvent (..),
    BackendEvidence (..),
    BackendKind (..),
    BackendOutcome (..),
    BackendOutput (..),
    EventDelivery (..),
    FailureKind (..),
    OutputChannel (..),
    SendError (..),
    SessionSupport (..),
    acpAdapterFailure,
    acpAdapterProtocolOutput,
    acpApplyClose,
    acpCloseDecision,
    acpInitializeOutcome,
    acpNewSessionResult,
    acpPromptOutcome,
    acpPromptOutputs,
    acpResumeSessionResult,
    cancelSession,
    closeSession,
    defaultRequest,
    dshAcpBackendFromConfig,
    nextEvent,
    openBackend,
    runAcpPromptBody,
    sendSession,
    sessionCapabilities,
    sessionStartupFailure,
  )
import FreeAgent.Backend.Acp
  ( AcpClient (..),
    AcpClientLease (..),
    AcpConfig (..),
    AcpConfigOption (..),
    AcpEmission (..),
    AcpExchangeLegs (..),
    AcpFrameResult (..),
    AcpPhase (..),
    AcpProfile (..),
    AcpProtocolError (..),
    AcpRequestState (..),
    AcpReversePlan (..),
    AcpRoute (..),
    AcpSelection (..),
    AcpSelectionLegs (..),
    AcpSelectionStep (..),
    AcpSessionInfo (..),
    AcpSettlement (..),
    AcpTurnPolicy (..),
    DshAct (..),
    DshBodyTyped (..),
    DshChannel (..),
    DshLegs (..),
    Frame (..),
    PromptResult (..),
    SessionId,
    Update (..),
    acpAdvertisedRoute,
    acpApplySelection,
    acpApplySelectionWith,
    acpCancelJson,
    acpCheckSelectionOption,
    acpCloseSession,
    acpErrorJson,
    acpInitialize,
    acpNewSession,
    acpNewSessionInfo,
    acpPrompt,
    acpRequestDeadline,
    acpRequestFrame,
    acpRequestJson,
    acpRequestOnSendUsing,
    acpRequestOnSendWith,
    acpResultJson,
    acpResumeSessionInfo,
    acpReversePlan,
    acpRouteValue,
    acpSelectionSteps,
    acpVerifySelectionResponse,
    acquireDshHandle,
    classifyFrame,
    closeAcp,
    closeDshChannel,
    defaultAcpConfig,
    dshAcpProfile,
    dshBody,
    dshBodyCommit,
    dshBodyEmit,
    dshBodyTyped,
    dshCommit,
    dshEmit,
    dshLiveChannel,
    dshPromptLegs,
    dshResponseMatches,
    dshReverseRequest,
    frameUpdate,
    jsonToInt,
    kimiAcpProfile,
    openDshChannel,
    parseAcpConfigOptions,
    promptResult,
    releaseDshHandle,
  )
import FreeAgent.Backend.Activity
import FreeAgent.Backend.StdPorts (DoubleStep (..), scriptedDouble)
import System.Directory (doesFileExist, removePathForcibly)
import System.FilePath ((</>))
import System.Timeout (timeout)

acpTopic :: Verbosity -> IO [Bool]
acpTopic verbosity = do
  -- A scripted NDJSON peer answers initialize / session/new / prompt with
  -- a streamed agent_message_chunk in memory. Counterexample: a peer whose
  -- response id does not echo the request hangs the turn; a chunk that is not
  -- a session/update notification leaves the reply empty.
  when (verbosity == Axioms) $ putStrLn "ACP seat (R2a)"

  protocolChecks <- do
    let ridOf line = case decodeJson (encodeUtf8 line) of
          Right (JObject ps) -> lookup "id" ps >>= jsonToInt
          _ -> Nothing
        resp rid body = "{\"jsonrpc\":\"2.0\",\"id\":" <> T.pack (show rid) <> ",\"result\":" <> body <> "}"
        initOut line = maybe "" (\r -> resp r "{\"protocolVersion\":1,\"capabilities\":{},\"serverInfo\":{\"name\":\"fake\",\"version\":\"0\"}}") (ridOf line)
        newOut line = maybe "" (\r -> resp r "{\"sessionId\":\"fake-session\"}") (ridOf line)
        chunkNote = "{\"jsonrpc\":\"2.0\",\"method\":\"session/update\",\"params\":{\"update\":{\"sessionId\":\"fake-session\",\"sessionUpdate\":\"agent_message_chunk\",\"content\":{\"type\":\"text\",\"text\":\"acp says hi\"}}}}"
        promptOut line = maybe "" (\r -> resp r "{\"stopReason\":\"end_turn\"}") (ridOf line)
    pp <- scriptedDouble [Reply initOut, Reply newOut, Reply2 (const chunkNote) promptOut]
    nref <- newIORef 1
    let client = AcpClient {acpPorts = pp, acpConfig = defaultAcpConfig, acpNextId = nref}
    _ <- acpInitialize client 1_000_000
    (msid, _) <- acpNewSession client 1_000_000 "."
    sessionCheck <-
      checkV verbosity "R2a initialize and session/new yield the peer's session id" $
        msid == Just "fake-session"
    let sid = fromMaybe "fake-session" msid
    result <- acpPrompt client 1_000_000 sid "You are terse.\n\nUser messages:\nhello\n"
    replyCheck <-
      checkV verbosity "R2a the ACP prompt returns the streamed chunk" $
        prReply result == "acp says hi"
    pure [sessionCheck, replyCheck]

  bodyChecks <- acpBodyWitness verbosity
  dshChecks <- dshProtocolWitnesses verbosity
  pure (protocolChecks <> bodyChecks <> dshChecks)

acpBodyWitness :: Verbosity -> IO [Bool]
acpBodyWitness verbosity = do
  root <- tempRoot "free-agent-acp-body"
  let evidenceFile = root </> "evidence.txt"
      transcriptFile = root </> "acp-transcript.jsonl"
      activityFile = root </> "activity.jsonl"
  TIO.writeFile evidenceFile "local evidence"
  let ridOf line = case decodeJson (encodeUtf8 line) of
        Right (JObject ps) -> lookup "id" ps >>= jsonToInt
        _ -> Nothing
      resp rid result = "{\"jsonrpc\":\"2.0\",\"id\":" <> T.pack (show rid) <> ",\"result\":" <> result <> "}"
      initOut line = maybe "" (\r -> resp r "{\"protocolVersion\":1}") (ridOf line)
      newOut line = maybe "" (\r -> resp r "{\"sessionId\":\"body-session\"}") (ridOf line)
      thoughtNote = "{\"jsonrpc\":\"2.0\",\"method\":\"session/update\",\"params\":{\"update\":{\"sessionUpdate\":\"agent_thought_chunk\",\"content\":{\"type\":\"text\",\"text\":\"two thoughts\"}}}}"
      reverseNote = "{\"jsonrpc\":\"2.0\",\"id\":41,\"method\":\"fs/read_text_file\",\"params\":{\"path\":\"" <> T.pack evidenceFile <> "\"}}"
      replyNote text = "{\"jsonrpc\":\"2.0\",\"method\":\"session/update\",\"params\":{\"update\":{\"sessionUpdate\":\"agent_message_chunk\",\"content\":{\"type\":\"text\",\"text\":\"" <> text <> "\"}}}}"
      promptOut line = maybe "" (\r -> resp r "{\"stopReason\":\"end_turn\"}") (ridOf line)
      usageNote = "{\"jsonrpc\":\"2.0\",\"method\":\"session/update\",\"params\":{\"update\":{\"sessionUpdate\":\"usage_update\",\"used\":11,\"size\":20}}}"
  pp <-
    scriptedDouble
      [ Reply initOut,
        Reply newOut,
        Quiet,
        ReplyMany (\line -> [thoughtNote, reverseNote, replyNote "two replies", promptOut line, usageNote]),
        Quiet,
        ReplyMany (\line -> [replyNote "later reply", promptOut line])
      ]
  nref <- newIORef 1
  let client = AcpClient pp (defaultAcpConfig {acpTranscript = Just transcriptFile}) nref
      acquire = do
        _ <- acpInitialize client 1_000_000
        (msid, _) <- acpNewSession client 1_000_000 "."
        pure (DshChannel Nothing (fromMaybe "body-session" msid) AcpDone [])
  constructed <- acquire
  quietTranscript <- TIO.readFile transcriptFile
  constructionCheck <-
    checkV verbosity "quiet construction retains SessionId without sending a prompt" $
      dshSession constructed == "body-session"
        && not ("session/prompt" `T.isInfixOf` quietTranscript)
  let (initialise, Channel commitBody emitBody) = dshBody (dshPromptLegs client (pure ())) (clientPolicy client 2_000_000) constructed
      step observer channel = do
        (next, emission) <- runK emitBody channel
        _ <- observeAcpEmission observer emission
        pure (next, emission)
  seeded <- runK initialise Cancel
  cancelTranscript <- TIO.readFile transcriptFile
  cancelCheck <-
    checkV verbosity "Cancel is an ordinary first act and does not acquire a prompt branch" $
      "session/cancel" `T.isInfixOf` cancelTranscript
        && not ("session/prompt" `T.isInfixOf` cancelTranscript)
        && case dshPhase seeded of
          AcpDone -> True
          _ -> False
  first <- runK commitBody (seeded, Prompt "first")
  promptCheck <-
    checkV verbosity "an ordinary Prompt after seeding commits against the quiet session" $
      dshSession first == "body-session"
        && case dshPhase first of
          AcpAwaiting _ _ -> True
          _ -> False
  observer <- newActivityObserver 0.5
  (done, result, emissionChecks) <-
    withActivitySampler observer 20_000 (appendActivitySample activityFile) $ do
      (thoughtChannel, thought) <- step observer first
      thoughtCount <- currentTokens observer
      thoughtCheck <-
        checkV verbosity "the first emit is a live thought chunk before reply or settlement" $
          thoughtCount == TokenCount 2
            && case thought of
              AcpProtocol raw -> frameUpdate raw == Just (AgentThoughtChunk "two thoughts")
              _ -> False
      (maintenanceChannel, maintenance) <- step observer thoughtChannel
      maintenanceCount <- currentTokens observer
      maintenanceCheck <-
        checkV verbosity "reverse RPC is protocol maintenance with no update or token output" $
          maintenanceCount == TokenCount 2
            && case maintenance of
              AcpProtocol raw -> frameUpdate raw == Nothing
              _ -> False
      (replyChannel, reply) <- step observer maintenanceChannel
      replyCount <- currentTokens observer
      replyCheck <-
        checkV verbosity "reply text commits independently after thought" $
          replyCount == TokenCount 4
            && case reply of
              AcpProtocol raw -> frameUpdate raw == Just (AgentMessageChunk "two replies")
              _ -> False
      (responseChannel, response) <- step observer replyChannel
      responseCheck <- checkV verbosity "the correlated stop frame starts draining rather than settling early" $
        case (response, dshPhase responseChannel) of
          (AcpProtocol _, AcpDraining _ _) -> True
          _ -> False
      (usageChannel, usage) <- step observer responseChannel
      usageCount <- currentTokens observer
      usageCheck <-
        checkV verbosity "trailing usage stays ordered and does not invent generated tokens" $
          usageCount == TokenCount 4
            && case usage of
              AcpProtocol raw -> case frameUpdate raw of
                Just (UsageUpdate _) -> True
                _ -> False
              _ -> False
      (settled, terminal) <- step observer usageChannel
      case terminal of
        AcpPromptDone terminalResponse messages -> pure (settled, promptResult terminalResponse messages, [thoughtCheck, maintenanceCheck, replyCheck, responseCheck, usageCheck])
        _ -> error "ACP Body did not settle after its bounded drain"
  terminalCheck <-
    checkV verbosity "one terminal result retains ordered thought, reply, usage, stop, and raw frames" $
      prReply result == "two replies"
        && prThoughts result == "two thoughts"
        && prStopReason result == Just "end_turn"
        && length (prMessages result) == 5
        && case prUpdates result of
          [AgentThoughtChunk _, AgentMessageChunk _, UsageUpdate _] -> True
          _ -> False
  reuseCheck <- checkV verbosity "the settled channel is reusable by a later commit" $
    case dshPhase done of
      AcpDone -> True
      _ -> False
  later <- runK commitBody (done, Prompt "second")
  (laterReplyChannel, laterReply) <- runK emitBody later
  laterCommitCheck <-
    checkV verbosity "later commit uses the same session and emits its own reply" $
      dshSession laterReplyChannel == "body-session"
        && case laterReply of
          AcpProtocol raw -> frameUpdate raw == Just (AgentMessageChunk "later reply")
          _ -> False
  (laterResponseChannel, _) <- runK emitBody laterReplyChannel
  (laterDone, laterTerminal) <- runK emitBody laterResponseChannel
  laterSettledCheck <- checkV verbosity "later prompt also settles exactly once" $
    case (laterTerminal, dshPhase laterDone) of
      (AcpPromptDone response messages, AcpDone) ->
        let value = promptResult response messages
         in prReply value == "later reply" && prStopReason value == Just "end_turn"
      _ -> False
  closeAcp client
  transcript <- TIO.readFile transcriptFile
  activity <- TIO.readFile activityFile
  busExists <- doesFileExist (root </> "log.jsonl")
  localCheck <-
    checkV verbosity "reverse RPC was answered and activity stayed on a local surface" $
      "fs/read_text_file" `T.isInfixOf` transcript
        && "local evidence" `T.isInfixOf` transcript
        && not (T.null activity)
        && not busExists
  removePathForcibly root
  pure (concat [[constructionCheck, cancelCheck, promptCheck], emissionChecks, [terminalCheck, reuseCheck, laterCommitCheck, laterSettledCheck, localCheck]])

-- ---------------------------------------------------------------------------
-- DSH protocol contract witnesses
-- ---------------------------------------------------------------------------

acpRidOf :: T.Text -> Maybe Int
acpRidOf line = case decodeJson (encodeUtf8 line) of
  Right (JObject fields) -> lookup "id" fields >>= jsonToInt
  _ -> Nothing

acpResponse :: Maybe Int -> T.Text -> T.Text
acpResponse Nothing _ = ""
acpResponse (Just rid) body =
  "{\"jsonrpc\":\"2.0\",\"id\":" <> T.pack (show rid) <> ",\"result\":" <> body <> "}"

jsonText :: T.Text -> T.Text
jsonText = decodeUtf8 . encodeJson . JString

configOptionsArray :: T.Text -> T.Text -> T.Text
configOptionsArray currentModel currentReasoning =
  "["
    <> "{\"id\":\"model\",\"name\":\"Model\",\"category\":\"model\",\"type\":\"select\",\"currentValue\":"
    <> jsonText currentModel
    <> ",\"options\":[{\"group\":\"ollama\",\"name\":\"Ollama\",\"options\":[{\"value\":"
    <> jsonText "[\"ollama\",\"gemma4-house\"]"
    <> ",\"name\":\"gemma4\"}]},{\"group\":\"deepseek-official\",\"name\":\"DeepSeek\",\"options\":[{\"value\":"
    <> jsonText "[\"deepseek-official\",\"deepseek-v4-flash\"]"
    <> ",\"name\":\"flash\"}]}]},{\"id\":\"reasoning_effort\",\"name\":\"Reasoning effort\",\"category\":\"thought_level\",\"type\":\"select\",\"currentValue\":"
    <> jsonText currentReasoning
    <> ",\"options\":[{\"value\":\"off\",\"name\":\"Off\"},{\"value\":\"high\",\"name\":\"High\"},{\"value\":\"max\",\"name\":\"Max\"}]}]"

dshInitOut :: T.Text -> T.Text
dshInitOut line =
  acpResponse
    (acpRidOf line)
    "{\"protocolVersion\":1,\"agentCapabilities\":{\"sessionCapabilities\":{\"close\":{},\"list\":{},\"resume\":{}}},\"serverInfo\":{\"name\":\"fake-dsh\",\"version\":\"0\"}}"

dshNewOut :: T.Text -> T.Text -> T.Text -> T.Text -> T.Text
dshNewOut sid modelValue reasoning line =
  acpResponse
    (acpRidOf line)
    ("{\"sessionId\":" <> jsonText sid <> ",\"configOptions\":" <> configOptionsArray modelValue reasoning <> "}")

dshResumeOut :: T.Text -> T.Text -> T.Text -> T.Text
dshResumeOut modelValue reasoning line =
  acpResponse (acpRidOf line) ("{\"configOptions\":" <> configOptionsArray modelValue reasoning <> "}")

dshSetOut :: T.Text -> T.Text -> T.Text -> T.Text
dshSetOut modelValue reasoning line =
  acpResponse (acpRidOf line) ("{\"configOptions\":" <> configOptionsArray modelValue reasoning <> "}")

dshCloseOut :: T.Text -> T.Text
dshCloseOut line = acpResponse (acpRidOf line) "{}"

readRawFrames :: FilePath -> IO [T.Text]
readRawFrames path = do
  content <- TIO.readFile path
  pure
    [ raw
    | line <- T.lines content,
      Right (JObject fields) <- [decodeJson (encodeUtf8 line)],
      Just (JString raw) <- [lookup "raw" fields]
    ]

dshNote :: T.Text -> T.Text
dshNote body = "{\"jsonrpc\":\"2.0\",\"method\":\"session/update\",\"params\":{\"update\":" <> body <> "}}"

chunkUpdate :: T.Text -> T.Text -> T.Text
chunkUpdate kind text =
  "{\"sessionUpdate\":" <> jsonText kind <> ",\"content\":{\"type\":\"text\",\"text\":" <> jsonText text <> "}}"

toolCallBody :: T.Text
toolCallBody = "{\"sessionUpdate\":\"tool_call\",\"toolCallId\":\"call-1\",\"title\":\"bash\",\"kind\":\"other\",\"status\":\"in_progress\",\"rawInput\":{\"command\":\"pwd\"}}"

toolUpdateBody :: T.Text
toolUpdateBody = "{\"sessionUpdate\":\"tool_call_update\",\"toolCallId\":\"call-1\",\"status\":\"completed\",\"content\":[{\"type\":\"content\",\"content\":{\"type\":\"text\",\"text\":\"/tmp\"}}]}"

usageBody :: T.Text
usageBody = "{\"sessionUpdate\":\"usage_update\",\"used\":999999,\"size\":1000000}"

-- ---------------------------------------------------------------------------
-- Pure prompt-turn protocol witnesses
-- ---------------------------------------------------------------------------

data DshScript = DshScript
  { scriptFrames :: [Maybe Json],
    scriptNextId :: Int,
    scriptNow :: UTCTime,
    scriptAcquires :: Int,
    scriptReleases :: [String],
    scriptSends :: [(T.Text, Json)],
    scriptCancels :: [T.Text],
    scriptReverse :: [(Int, T.Text, Json)],
    scriptTranscript :: [(T.Text, T.Text)],
    scriptAfterSends :: Int,
    scriptReads :: [Int],
    scriptSendLatency :: NominalDiffTime,
    scriptAfterSendLatency :: NominalDiffTime,
    scriptReadLatency :: NominalDiffTime,
    scriptAdapterOutputs :: [BackendOutput],
    scriptAdapterClosed :: [T.Text],
    scriptSelectionResponses :: [Maybe Json],
    scriptSelectionCalls :: [(T.Text, T.Text)]
  }

newtype PureDsh a = PureDsh {runPureDsh :: DshScript -> (a, DshScript)}

instance Functor PureDsh where
  fmap f (PureDsh g) = PureDsh $ \s -> let (a, s') = g s in (f a, s')

instance Applicative PureDsh where
  pure a = PureDsh $ \s -> (a, s)
  PureDsh f <*> PureDsh x =
    PureDsh $ \s ->
      let (g, s1) = f s
          (a, s2) = x s1
       in (g a, s2)

instance Monad PureDsh where
  PureDsh x >>= f =
    PureDsh $ \s ->
      let (a, s1) = x s
       in runPureDsh (f a) s1

scriptDshLegs :: DshLegs PureDsh String
scriptDshLegs =
  DshLegs
    { dshAcquire = PureDsh $ \s -> ("scripted-handle", s {scriptAcquires = scriptAcquires s + 1}),
      dshRelease = \handle -> PureDsh $ \s -> ((), s {scriptReleases = scriptReleases s ++ [handle]}),
      dshSendRequest = \_ method params -> PureDsh $ \s ->
        let rid = scriptNextId s
            s1 =
              s
                { scriptNextId = rid + 1,
                  scriptSends = (method, params) : scriptSends s,
                  scriptTranscript = ("send", method) : scriptTranscript s
                }
         in (rid, advanceScript (scriptSendLatency s) s1),
      dshSendCancel = \_ sid -> PureDsh $ \s ->
        ( (),
          s
            { scriptCancels = sid : scriptCancels s,
              scriptTranscript = ("send", "session/cancel") : scriptTranscript s
            }
        ),
      dshReadFrame = \_ micros -> PureDsh $ \s ->
        let (next, remaining) = case scriptFrames s of
              [] -> (Nothing, [])
              (frame : rest) -> (frame, rest)
            s1 =
              s
                { scriptFrames = remaining,
                  scriptReads = micros : scriptReads s,
                  scriptTranscript = ("recv", "scripted") : scriptTranscript s
                }
         in (next, advanceScript (scriptReadLatency s) s1),
      dshClock = PureDsh $ \s -> (scriptNow s, s),
      dshAnswerReverse = \_ rid method params -> PureDsh $ \s ->
        ( (),
          s
            { scriptReverse = (rid, method, params) : scriptReverse s,
              scriptTranscript = ("send", "reverse:" <> method) : scriptTranscript s
            }
        ),
      dshAfterSend = PureDsh $ \s ->
        ((), advanceScript (scriptAfterSendLatency s) s {scriptAfterSends = scriptAfterSends s + 1})
    }

scriptPolicy :: AcpSettlement -> AcpTurnPolicy
scriptPolicy settlement = AcpTurnPolicy 2_000_000 settlement

clientPolicy :: AcpClient -> Int -> AcpTurnPolicy
clientPolicy client micros =
  AcpTurnPolicy micros (acpProfileSettlement (acpProfile (acpConfig client)))

advanceScript :: NominalDiffTime -> DshScript -> DshScript
advanceScript seconds s = s {scriptNow = addUTCTime seconds (scriptNow s)}

scriptT0 :: UTCTime
scriptT0 = posixSecondsToUTCTime 1_800_000_000

newScript :: [Maybe Json] -> DshScript
newScript frames =
  DshScript
    { scriptFrames = frames,
      scriptNextId = 1,
      scriptNow = scriptT0,
      scriptAcquires = 0,
      scriptReleases = [],
      scriptSends = [],
      scriptCancels = [],
      scriptReverse = [],
      scriptTranscript = [],
      scriptAfterSends = 0,
      scriptReads = [],
      scriptSendLatency = 0,
      scriptAfterSendLatency = 0,
      scriptReadLatency = 0,
      scriptAdapterOutputs = [],
      scriptAdapterClosed = [],
      scriptSelectionResponses = [],
      scriptSelectionCalls = []
    }

rawFrame :: T.Text -> Json
rawFrame text = case decodeJson (encodeUtf8 text) of
  Right value -> value
  Left why -> error ("pure ACP witness JSON fixture: " <> why)

updateFrame :: T.Text -> T.Text -> Json
updateFrame kind text = rawFrame (dshNote (chunkUpdate kind text))

responseFrame :: Int -> T.Text -> Json
responseFrame rid stop = rawFrame (acpResponse (Just rid) ("{\"stopReason\":" <> jsonText stop <> "}"))

reverseFrame :: Int -> T.Text -> Json
reverseFrame rid method =
  rawFrame
    ( "{\"jsonrpc\":\"2.0\",\"id\":"
        <> T.pack (show rid)
        <> ",\"method\":"
        <> jsonText method
        <> ",\"params\":{\"path\":\"/tmp/pure-acp\"}}"
    )

openAndPrompt :: DshLegs PureDsh String -> AcpTurnPolicy -> DshScript -> (Either AcpProtocolError (DshChannel String), DshScript)
openAndPrompt legs policy script =
  case runPureDsh (openDshChannel legs "pure-session") script of
    (Left err, state) -> (Left err, state)
    (Right opened, state) -> runPureDsh (dshCommit legs policy (Prompt "hello") opened) state

pureLifecycleWitness :: Bool
pureLifecycleWitness =
  let legs = scriptDshLegs
      policy = scriptPolicy AcpOrdered
      script0 = newScript []
   in case runPureDsh (openDshChannel legs "pure-session") script0 of
        (Left _, _) -> False
        (Right opened, s1) ->
          let (closed, s2) = runPureDsh (closeDshChannel legs opened) s1
              (blocked, _) = runPureDsh (dshCommit legs policy (Prompt "blocked") closed) s2
           in dshHandle opened == Just "scripted-handle"
                && dshSession opened == "pure-session"
                && dshSession closed == "pure-session"
                && dshPhase opened == AcpDone
                && dshHandle closed == Nothing
                && scriptAcquires s1 == 1
                && scriptReleases s2 == ["scripted-handle"]
                && blocked == Left AcpNoHandle
                && acquireDshHandle "second" opened == Left AcpHandleAlreadyOpen
                && releaseDshHandle opened == (Just "scripted-handle", closed)

pureOrderedWitness :: Bool
pureOrderedWitness =
  let legs = scriptDshLegs
      policy = scriptPolicy AcpOrdered
      updateRaw = updateFrame "agent_message_chunk" "hello"
      responseRaw = responseFrame 1 "end_turn"
      script0 = newScript [Just updateRaw, Just responseRaw]
      deadline = addUTCTime 2 scriptT0
   in case openAndPrompt legs policy script0 of
        (Left _, _) -> False
        (Right prompted, s2) ->
          case runPureDsh (dshEmit legs policy prompted) s2 of
            (Left _, _) -> False
            (Right (ch1, e1), s3) ->
              case runPureDsh (dshEmit legs policy ch1) s3 of
                (Left _, _) -> False
                (Right (ch2, e2), s4) ->
                  let result = case e2 of
                        AcpPromptDone (Just response) messages -> Just (promptResult (Just response) messages)
                        _ -> Nothing
                   in e1 == AcpProtocol updateRaw
                        && dshPhase ch1 == AcpAwaiting 1 deadline
                        && dshPhase prompted == AcpAwaiting 1 deadline
                        && e2 == AcpPromptDone (Just responseRaw) [updateRaw, responseRaw]
                        && dshPhase ch2 == AcpDone
                        && maybe False (\r -> prReply r == "hello" && prStopReason r == Just "end_turn") result
                        && scriptAfterSends s2 == 1
                        && any ((== "session/prompt") . fst) (scriptSends s2)
                        && length (scriptReads s4) == 2
                        && null (scriptReverse s4)

firstResponsePhase :: AcpSettlement -> Maybe AcpPhase
firstResponsePhase settlement =
  let legs = scriptDshLegs
      policy = scriptPolicy settlement
      responseRaw = responseFrame 1 "end_turn"
      script0 = newScript [Just responseRaw]
   in case openAndPrompt legs policy script0 of
        (Right prompted, s2) ->
          case runPureDsh (dshEmit legs policy prompted) s2 of
            (Right (channel, _), _) -> Just (dshPhase channel)
            _ -> Nothing
        _ -> Nothing

drainPhaseWitness :: AcpSettlement -> Bool
drainPhaseWitness settlement =
  case firstResponsePhase settlement of
    Just (AcpDraining _ _) -> True
    _ -> False

pureDrainWitness :: Bool
pureDrainWitness =
  let settlement = AcpDrain 500_000
      legs = scriptDshLegs
      policy = scriptPolicy settlement
      responseRaw = responseFrame 1 "end_turn"
      tailRaw = updateFrame "agent_message_chunk" "tail"
      script0 = (newScript [Just responseRaw, Just tailRaw]) {scriptReadLatency = 0.5}
      responseAt = addUTCTime 0.5 scriptT0
      deadline = addUTCTime 0.5 responseAt
   in case openAndPrompt legs policy script0 of
        (Left _, _) -> False
        (Right prompted, s2) ->
          case runPureDsh (dshEmit legs policy prompted) s2 of
            (Left _, _) -> False
            (Right (ch1, e1), s3) ->
              case runPureDsh (dshEmit legs policy ch1) s3 of
                (Left _, _) -> False
                (Right (ch2, e2), s4) ->
                  case runPureDsh (dshEmit legs policy ch2) s4 of
                    (Left _, _) -> False
                    (Right (ch3, e3), s5) ->
                      e1 == AcpProtocol responseRaw
                        && dshPhase ch1 == AcpDraining responseRaw deadline
                        && e2 == AcpProtocol tailRaw
                        && dshPhase ch2 == AcpDraining responseRaw deadline
                        && e3 == AcpPromptDone (Just responseRaw) [responseRaw, tailRaw]
                        && dshPhase ch3 == AcpDone
                        && length (scriptReads s4) == 2
                        && length (scriptReads s5) == 2
                        && firstResponsePhase AcpOrdered == Just AcpDone

purePoisonWitness :: Bool
purePoisonWitness =
  let legs = scriptDshLegs
      policy = scriptPolicy AcpOrdered
      script0 = newScript []
   in case openAndPrompt legs policy script0 of
        (Left _, _) -> False
        (Right prompted, s2) ->
          case runPureDsh (dshEmit legs policy prompted) s2 of
            (Left _, _) -> False
            (Right (poisoned, emission), s3) ->
              let (recommit, _) = runPureDsh (dshCommit legs policy (Prompt "later") poisoned) s3
                  (reemit, _) = runPureDsh (dshEmit legs policy poisoned) s3
               in emission == AcpPromptDone Nothing []
                    && dshPhase poisoned == AcpPoisoned
                    && recommit == Left AcpPromptPoisoned
                    && reemit == Left AcpEmitPoisoned
                    && length (scriptReads s3) == 1

type PureCommit = DshLegs PureDsh String -> AcpTurnPolicy -> DshAct -> DshChannel String -> PureDsh (Either AcpProtocolError (DshChannel String))

type PureEmit = DshLegs PureDsh String -> AcpTurnPolicy -> DshChannel String -> PureDsh (Either AcpProtocolError (DshChannel String, AcpEmission))

clockInjectionWitness :: PureEmit -> Bool
clockInjectionWitness emitFn =
  let legs = scriptDshLegs
      policy = scriptPolicy AcpOrdered
      responseRaw = responseFrame 1 "end_turn"
      script0 = newScript [Just responseRaw]
   in case openAndPrompt legs policy script0 of
        (Left _, _) -> False
        (Right prompted, s2) ->
          let late = s2 {scriptNow = addUTCTime 3 scriptT0}
           in case runPureDsh (emitFn legs policy prompted) late of
                (Right (poisoned, emission), s3) ->
                  emission == AcpPromptDone Nothing []
                    && dshPhase poisoned == AcpPoisoned
                    && null (scriptReads s3)
                    && scriptFrames s3 == [Just responseRaw]
                    && case runPureDsh (dshEmit legs policy prompted) s2 of
                      (Right (_, AcpPromptDone (Just raw) _), s4) ->
                        raw == responseRaw && length (scriptReads s4) == 1
                      _ -> False
                _ -> False
        _ -> False

mutantClockIgnoreEmit :: PureEmit
mutantClockIgnoreEmit legs _policy channel = case dshHandle channel of
  Nothing -> pure (Left AcpNoHandle)
  Just handle -> do
    mraw <- dshReadFrame legs handle 1000
    case mraw of
      Nothing -> pure (Right (channel {dshPhase = AcpPoisoned}, AcpPromptDone Nothing (reverse (dshMessages channel))))
      Just raw -> do
        let updated = channel {dshMessages = raw : dshMessages channel}
        pure (Right (updated, AcpProtocol raw))

reverseEmitWitness :: DshLegs PureDsh String -> Bool
reverseEmitWitness legs =
  let policy = scriptPolicy AcpOrdered
      reverseRaw = reverseFrame 41 "fs/read_text_file"
      responseRaw = responseFrame 1 "end_turn"
      script0 = newScript [Just reverseRaw, Just responseRaw]
   in case openAndPrompt legs policy script0 of
        (Left _, _) -> False
        (Right prompted, s2) ->
          case runPureDsh (dshEmit legs policy prompted) s2 of
            (Left _, _) -> False
            (Right (ch1, e1), s3) ->
              case scriptReverse s3 of
                [(41, "fs/read_text_file", _)] ->
                  e1 == AcpProtocol reverseRaw
                    && dshPhase ch1 == AcpAwaiting 1 (addUTCTime 2 scriptT0)
                    && not (null (scriptTranscript s3))
                _ -> False

pureReverseWitness :: Bool
pureReverseWitness = reverseEmitWitness scriptDshLegs

mutantEmitWrongId :: PureEmit
mutantEmitWrongId legs _policy channel = case dshHandle channel of
  Nothing -> pure (Left AcpNoHandle)
  Just handle -> do
    mraw <- dshReadFrame legs handle 1000
    case mraw of
      Nothing -> pure (Right (channel, AcpPromptDone Nothing []))
      Just raw -> case classifyFrame raw of
        Just (Response _ _) -> do
          let updated = channel {dshMessages = raw : dshMessages channel}
          pure (Right (updated {dshPhase = AcpDone}, AcpPromptDone (Just raw) (reverse (dshMessages updated))))
        _ -> pure (Right (channel {dshMessages = raw : dshMessages channel}, AcpProtocol raw))

wrongIdSettlesWith :: PureEmit -> Bool
wrongIdSettlesWith emitFn =
  let legs = scriptDshLegs
      policy = scriptPolicy AcpOrdered
      wrongRaw = responseFrame 99 "end_turn"
      script0 = newScript [Just wrongRaw]
   in case openAndPrompt legs policy script0 of
        (Left _, _) -> False
        (Right prompted, s2) ->
          case runPureDsh (emitFn legs policy prompted) s2 of
            (Right (_, AcpPromptDone (Just raw) _), _) -> raw == wrongRaw
            _ -> False

pureWrongIdWitness :: Bool
pureWrongIdWitness =
  let legs = scriptDshLegs
      policy = scriptPolicy AcpOrdered
      wrongRaw = responseFrame 99 "end_turn"
      rightRaw = responseFrame 1 "end_turn"
      script0 = newScript [Just wrongRaw, Just rightRaw]
   in case openAndPrompt legs policy script0 of
        (Left _, _) -> False
        (Right prompted, s2) ->
          case runPureDsh (dshEmit legs policy prompted) s2 of
            (Left _, _) -> False
            (Right (ch1, e1), s3) ->
              case runPureDsh (dshEmit legs policy ch1) s3 of
                (Right (ch2, e2), s4) ->
                  e1 == AcpProtocol wrongRaw
                    && dshPhase ch1 == AcpAwaiting 1 (addUTCTime 2 scriptT0)
                    && e2 == AcpPromptDone (Just rightRaw) [wrongRaw, rightRaw]
                    && dshPhase ch2 == AcpDone
                    && not (wrongIdSettlesWith dshEmit)
                    && wrongIdSettlesWith mutantEmitWrongId
                    && length (scriptReads s4) == 2
                _ -> False

promptDeadlineWitness :: PureCommit -> Bool
promptDeadlineWitness commitFn =
  let legs = scriptDshLegs
      policy = scriptPolicy AcpOrdered
      script0 = (newScript [Just (responseFrame 1 "end_turn")]) {scriptSendLatency = 0.4, scriptAfterSendLatency = 0.3}
      sentAt = addUTCTime 0.3 (addUTCTime 0.4 scriptT0)
      expected = addUTCTime 2 sentAt
   in case runPureDsh (openDshChannel legs "pure-session") script0 of
        (Left _, _) -> False
        (Right opened, s1) ->
          case runPureDsh (commitFn legs policy (Prompt "hello") opened) s1 of
            (Right prompted, s2) ->
              dshPhase prompted == AcpAwaiting 1 expected
                && scriptNow s2 == sentAt
                && scriptAfterSends s2 == 1
                && any ((== "session/prompt") . fst) (scriptSends s2)
            _ -> False

mutantStalePromptCommit :: PureCommit
mutantStalePromptCommit legs policy act channel = case (dshHandle channel, dshPhase channel) of
  (Just handle, AcpDone) -> do
    stale <- dshClock legs
    rid <- dshSendRequest legs handle "session/prompt" (JObject [("sessionId", JString (dshSession channel))])
    dshAfterSend legs
    let deadline = addUTCTime (fromIntegral (acpTurnMicros policy) / 1_000_000) stale
    pure (Right channel {dshPhase = AcpAwaiting rid deadline, dshMessages = []})
  _ -> dshCommit legs policy act channel

scriptRemaining :: UTCTime -> UTCTime -> Int
scriptRemaining deadline now =
  max 0 (round (realToFrac (deadline `diffUTCTime` now) * 1e6 :: Double))

drainLatencyWitness :: PureEmit -> Bool
drainLatencyWitness emitFn =
  let settlement = AcpDrain 500_000
      legs = scriptDshLegs
      policy = scriptPolicy settlement
      responseRaw = responseFrame 1 "end_turn"
      tailRaw = updateFrame "agent_message_chunk" "tail"
      script0 = (newScript [Just responseRaw, Just tailRaw]) {scriptReadLatency = 0.75}
      responseAt = addUTCTime 0.75 scriptT0
      deadline = addUTCTime 0.5 responseAt
   in case openAndPrompt legs policy script0 of
        (Left _, _) -> False
        (Right prompted, s2) ->
          case runPureDsh (emitFn legs policy prompted) s2 of
            (Left _, _) -> False
            (Right (ch1, e1), s3) ->
              case runPureDsh (emitFn legs policy ch1) s3 of
                (Left _, _) -> False
                (Right (ch2, e2), s4) ->
                  case runPureDsh (emitFn legs policy ch2) s4 of
                    (Left _, _) -> False
                    (Right (ch3, e3), s5) ->
                      e1 == AcpProtocol responseRaw
                        && dshPhase ch1 == AcpDraining responseRaw deadline
                        && e2 == AcpProtocol tailRaw
                        && dshPhase ch2 == AcpDraining responseRaw deadline
                        && e3 == AcpPromptDone (Just responseRaw) [responseRaw, tailRaw]
                        && dshPhase ch3 == AcpDone
                        && length (scriptReads s5) == 2
                    _ -> False
                _ -> False
            _ -> False
        _ -> False

mutantStaleDrainEmit :: PureEmit
mutantStaleDrainEmit legs policy channel = case dshHandle channel of
  Nothing -> pure (Left AcpNoHandle)
  Just handle -> case dshPhase channel of
    AcpDone -> pure (Left AcpEmitAfterSettlement)
    AcpPoisoned -> pure (Left AcpEmitPoisoned)
    AcpAwaiting rid deadline -> do
      now <- dshClock legs
      if now >= deadline
        then pure (Right (settle channel Nothing AcpPoisoned))
        else do
          mraw <- dshReadFrame legs handle (scriptRemaining deadline now)
          case mraw of
            Nothing -> pure (Right (settle channel Nothing AcpPoisoned))
            Just raw -> do
              let frame = classifyFrame raw
                  updated = channel {dshMessages = raw : dshMessages channel}
              case dshReverseRequest frame of
                Nothing -> pure ()
                Just (revId, method, params) -> dshAnswerReverse legs handle revId method params
              if dshResponseMatches rid frame
                then case acpTurnSettlement policy of
                  AcpOrdered -> pure (Right (settle updated (Just raw) AcpDone))
                  AcpDrain drainMicros -> do
                    let staleDeadline = addUTCTime (fromIntegral drainMicros / 1_000_000) now
                    pure (Right (updated {dshPhase = AcpDraining raw staleDeadline}, AcpProtocol raw))
                else pure (Right (updated, AcpProtocol raw))
    AcpDraining response deadline -> do
      now <- dshClock legs
      if now >= deadline
        then pure (Right (settle channel (Just response) AcpDone))
        else do
          mraw <- dshReadFrame legs handle (scriptRemaining deadline now)
          case mraw of
            Nothing -> pure (Right (settle channel (Just response) AcpDone))
            Just raw -> do
              let frame = classifyFrame raw
                  updated = channel {dshMessages = raw : dshMessages channel}
              case dshReverseRequest frame of
                Nothing -> pure ()
                Just (revId, method, params) -> dshAnswerReverse legs handle revId method params
              pure (Right (updated {dshPhase = AcpDraining response deadline}, AcpProtocol raw))
  where
    settle channel response phase =
      (channel {dshPhase = phase}, AcpPromptDone response (reverse (dshMessages channel)))

poisonReuseWitness :: PureCommit -> Bool
poisonReuseWitness commitFn =
  let legs = scriptDshLegs
      policy = scriptPolicy AcpOrdered
      poisonedChannel = DshChannel (Just "scripted-handle") "pure-session" AcpPoisoned []
   in case runPureDsh (commitFn legs policy (Prompt "reuse") poisonedChannel) (newScript []) of
        (Left AcpPromptPoisoned, _) -> True
        _ -> False

mutantReusePoisonedCommit :: PureCommit
mutantReusePoisonedCommit legs policy act channel = case (dshHandle channel, dshPhase channel) of
  (Just _, AcpPoisoned) -> pure (Right channel)
  _ -> dshCommit legs policy act channel

promptMicrosWitness :: PureCommit -> Bool
promptMicrosWitness commitFn =
  let legs = scriptDshLegs
      policy = AcpTurnPolicy 1_250_000 AcpOrdered
      script0 = newScript []
   in case runPureDsh (openDshChannel legs "pure-session") script0 of
        (Left _, _) -> False
        (Right opened, s1) ->
          case runPureDsh (commitFn legs policy (Prompt "hello") opened) s1 of
            (Right prompted, _) ->
              dshPhase prompted == AcpAwaiting 1 (addUTCTime 1.25 scriptT0)
            _ -> False

mutantIgnoredPromptMicros :: PureCommit
mutantIgnoredPromptMicros legs _policy act channel =
  dshCommit legs (AcpTurnPolicy 2_000_000 AcpOrdered) act channel

policyOwnerWitness :: Bool
policyOwnerWitness =
  promptMicrosWitness dshCommit
    && drainPhaseWitness (AcpDrain 500_000)
    && not (drainPhaseWitness AcpOrdered)

policyBehaviorWitness :: Bool
policyBehaviorWitness =
  let legs = scriptDshLegs
      responseRaw = responseFrame 1 "end_turn"
      script0 = newScript [Just responseRaw]
      shortPolicy = AcpTurnPolicy 1_000_000 AcpOrdered
      longPolicy = AcpTurnPolicy 2_000_000 AcpOrdered
      drainPolicy = AcpTurnPolicy 2_000_000 (AcpDrain 500_000)
      promptWith policy = case openAndPrompt legs policy script0 of
        (Right prompted, state) -> Just (prompted, state)
        _ -> Nothing
      expired = case promptWith shortPolicy of
        Just (prompted, state) ->
          let late = state {scriptNow = addUTCTime 1.5 scriptT0}
           in case runPureDsh (dshEmit legs shortPolicy prompted) late of
                (Right (channel, emission), finalState) ->
                  emission == AcpPromptDone Nothing []
                    && dshPhase channel == AcpPoisoned
                    && null (scriptReads finalState)
                _ -> False
        Nothing -> False
      alive = case promptWith longPolicy of
        Just (prompted, state) ->
          let late = state {scriptNow = addUTCTime 1.5 scriptT0}
           in case runPureDsh (dshEmit legs longPolicy prompted) late of
                (Right (channel, AcpPromptDone (Just raw) _), finalState) ->
                  raw == responseRaw
                    && dshPhase channel == AcpDone
                    && length (scriptReads finalState) == 1
                _ -> False
        Nothing -> False
      settlementDiff = case promptWith longPolicy of
        Just (prompted, state) ->
          case (runPureDsh (dshEmit legs longPolicy prompted) state, runPureDsh (dshEmit legs drainPolicy prompted) state) of
            ((Right (orderedChannel, AcpPromptDone (Just raw) _), _), (Right (drainedChannel, AcpProtocol raw'), _)) ->
              raw == responseRaw
                && raw' == responseRaw
                && dshPhase orderedChannel == AcpDone
                && case dshPhase drainedChannel of
                  AcpDraining response _ -> response == responseRaw
                  _ -> False
            _ -> False
        Nothing -> False
   in expired && alive && settlementDiff

sessionIdentityWitness :: Bool
sessionIdentityWitness =
  let legs = scriptDshLegs
      policy = scriptPolicy AcpOrdered
   in case runPureDsh (openDshChannel legs "channel-session") (newScript []) of
        (Left _, _) -> False
        (Right opened, s0) ->
          let (prompted, s1) = runPureDsh (dshCommit legs policy (Prompt "hello") opened) s0
           in case prompted of
                Left _ -> False
                Right promptedChannel ->
                  let promptUsesSession = case scriptSends s1 of
                        (method, JObject fields) : _ ->
                          method == "session/prompt"
                            && lookup "sessionId" fields == Just (JString "channel-session")
                        _ -> False
                      (cancelled, s2) = runPureDsh (dshCommit legs policy Cancel promptedChannel) s1
                   in promptUsesSession
                        && dshSession opened == "channel-session"
                        && dshSession promptedChannel == "channel-session"
                        && dshHandle opened == Just "scripted-handle"
                        && dshHandle promptedChannel == Just "scripted-handle"
                        && case cancelled of
                          Right cancelledChannel ->
                            scriptCancels s2 == ["channel-session"]
                              && dshSession cancelledChannel == "channel-session"
                              && dshHandle cancelledChannel == Just "scripted-handle"
                          Left _ -> False

-- ---------------------------------------------------------------------------
-- A1+A2: client exchange, reverse-RPC, selection, typed body, adapter wiring
-- ---------------------------------------------------------------------------

a12EmptyEvidence :: BackendEvidence
a12EmptyEvidence = BackendEvidence Nothing Nothing "" Nothing Nothing Nothing

scriptExchangeLegs :: AcpExchangeLegs PureDsh String
scriptExchangeLegs =
  AcpExchangeLegs
    { acpExchangeSend = \h method params -> dshSendRequest scriptDshLegs h method params,
      acpExchangeRead = \h micros -> dshReadFrame scriptDshLegs h micros,
      acpExchangeClock = dshClock scriptDshLegs,
      acpExchangeAnswer = \h rid method params -> dshAnswerReverse scriptDshLegs h rid method params
    }

exchangeAfterSend :: PureDsh ()
exchangeAfterSend =
  PureDsh $ \s ->
    ((), advanceScript (scriptAfterSendLatency s) s {scriptAfterSends = scriptAfterSends s + 1})

scriptAdapterLegs :: AcpAdapterLegs PureDsh
scriptAdapterLegs =
  AcpAdapterLegs
    { acpAdapterEmit = \output ->
        PureDsh $ \s ->
          ((), s {scriptAdapterOutputs = scriptAdapterOutputs s <> [output]}),
      acpAdapterMarkClosed =
        PureDsh $ \s ->
          ((), s {scriptAdapterClosed = scriptAdapterClosed s <> ["mark"]}),
      acpAdapterCancelPrompt =
        PureDsh $ \s ->
          ((), s {scriptAdapterClosed = scriptAdapterClosed s <> ["cancel"]}),
      acpAdapterCloseClient =
        PureDsh $ \s ->
          ((), s {scriptAdapterClosed = scriptAdapterClosed s <> ["close"]})
    }

selectionLegs :: AcpSelectionLegs PureDsh
selectionLegs =
  AcpSelectionLegs
    { acpSelectionSetOption = \_ configId wanted ->
        PureDsh $ \s ->
          let (response, rest) = case scriptSelectionResponses s of
                [] -> (Nothing, [])
                (r : rs) -> (r, rs)
           in ( response,
                s
                  { scriptSelectionResponses = rest,
                    scriptSelectionCalls = scriptSelectionCalls s <> [(configId, wanted)]
                  }
              )
    }

wireBuilderWitness :: Bool
wireBuilderWitness =
  acpRequestJson 7 "session/new" (JObject [("cwd", JString ".")])
    == JObject
      [ ("jsonrpc", JString "2.0"),
        ("id", JNumber 7),
        ("method", JString "session/new"),
        ("params", JObject [("cwd", JString ".")])
      ]
    && acpResultJson 2 (JObject [])
      == JObject [("jsonrpc", JString "2.0"), ("id", JNumber 2), ("result", JObject [])]
    && acpErrorJson 3 (-32601) "nope"
      == JObject
        [ ("jsonrpc", JString "2.0"),
          ("id", JNumber 3),
          ("error", JObject [("code", JNumber (-32601)), ("message", JString "nope")])
        ]
    && acpCancelJson "sid"
      == JObject
        [ ("jsonrpc", JString "2.0"),
          ("method", JString "session/cancel"),
          ("params", JObject [("sessionId", JString "sid")])
        ]

requestFrameWitness :: (AcpRequestState -> Maybe Json -> AcpFrameResult) -> Bool
requestFrameWitness frameFn =
  let legs = scriptExchangeLegs
      wrongRaw = responseFrame 99 "end_turn"
      rightRaw = responseFrame 1 "end_turn"
      script0 = newScript [Just wrongRaw, Just rightRaw]
      (result, state1) =
        runPureDsh
          (acpRequestOnSendUsing frameFn legs (pure ()) "handle" 2_000_000 "session/prompt" (JObject []))
          script0
   in result == (Just rightRaw, [wrongRaw, rightRaw])
        && any ((== "session/prompt") . fst) (scriptSends state1)
        && length (scriptReads state1) == 2

mutantAcceptWrongResponse :: AcpRequestState -> Maybe Json -> AcpFrameResult
mutantAcceptWrongResponse state mraw = case mraw of
  Just raw -> case classifyFrame raw of
    Just (Response _ _) ->
      let seen' = raw : acpRequestSeen state
          state' = state {acpRequestSeen = seen'}
       in AcpFrameResult Nothing (Just (Just raw, reverse seen')) state'
    _ -> acpRequestFrame state mraw
  Nothing -> acpRequestFrame state mraw

requestReverseWitness :: AcpExchangeLegs PureDsh String -> Bool
requestReverseWitness legs =
  let reverseRaw = reverseFrame 41 "fs/read_text_file"
      rightRaw = responseFrame 1 "end_turn"
      script0 = newScript [Just reverseRaw, Just rightRaw]
      (result, state1) =
        runPureDsh
          (acpRequestOnSendWith legs (pure ()) "handle" 2_000_000 "session/new" (JObject []))
          script0
   in result == (Just rightRaw, [reverseRaw, rightRaw])
        && length (scriptReads state1) == 2
        && case scriptReverse state1 of
          [(41, "fs/read_text_file", _)] -> True
          _ -> False

mutantWrongReverseLegs :: AcpExchangeLegs PureDsh String
mutantWrongReverseLegs =
  scriptExchangeLegs
    { acpExchangeAnswer = \_ rid method _ ->
        PureDsh $ \s ->
          ((), s {scriptReverse = (rid, "wrong/" <> method, JObject []) : scriptReverse s})
    }

requestClockWitness :: AcpExchangeLegs PureDsh String -> Bool
requestClockWitness legs =
  let responseRaw = responseFrame 1 "end_turn"
      scriptOk =
        (newScript [Just responseRaw])
          { scriptSendLatency = 0.2,
            scriptAfterSendLatency = 0.1,
            scriptReadLatency = 0.4
          }
      (okResult, okState) =
        runPureDsh
          (acpRequestOnSendUsing acpRequestFrame legs exchangeAfterSend "handle" 1_000_000 "initialize" (JObject []))
          scriptOk
      wrongRaw = responseFrame 99 "late"
      scriptTimeout = (newScript [Just wrongRaw]) {scriptReadLatency = 0.75}
      (timeoutResult, timeoutState) =
        runPureDsh
          (acpRequestOnSendUsing acpRequestFrame legs exchangeAfterSend "handle" 500_000 "initialize" (JObject []))
          scriptTimeout
      deadlineOk =
        acpRequestDeadline (AcpRequestState 1 scriptT0 1_000_000 [])
          == addUTCTime 1 scriptT0
   in deadlineOk
        && okResult == (Just responseRaw, [responseRaw])
        && scriptReads okState == [1_000_000]
        && timeoutResult == (Nothing, [wrongRaw])
        && scriptReads timeoutState == [500_000]
        && scriptNow timeoutState == addUTCTime 0.75 scriptT0

mutantStuckClockLegs :: AcpExchangeLegs PureDsh String
mutantStuckClockLegs = scriptExchangeLegs {acpExchangeClock = pure scriptT0}

reversePlanWitness :: (AcpProfile -> T.Text -> Json -> AcpReversePlan) -> Bool
reversePlanWitness planFn =
  planFn kimiAcpProfile "fs/read_text_file" (JObject [("path", JString "/tmp/x")])
    == AcpReverseReadFile "/tmp/x"
    && planFn kimiAcpProfile "fs/read_text_file" (JObject [])
      == AcpReverseError (-32602) "fs/read_text_file: missing uri/path"
    && planFn
      kimiAcpProfile
      "fs/write_text_file"
      (JObject [("uri", JString "file:///tmp/w"), ("content", JString "data")])
      == AcpReverseWriteFile "/tmp/w" "data"
    && planFn kimiAcpProfile "session/request_permission" permissionParams
      == AcpReverseResult
        ( JObject
            [ ( "outcome",
                JObject
                  [ ("outcome", JString ("selected" :: T.Text)),
                    ("optionId", JString "allow_once")
                  ]
              )
            ]
        )
    && planFn dshAcpProfile "fs/read_text_file" (JObject [("path", JString "/tmp/x")])
      == AcpReverseError (-32601) "method not found: fs/read_text_file"
    && planFn kimiAcpProfile "bogus" (JObject [])
      == AcpReverseError (-32601) "method not found: bogus"
  where
    permissionParams = rawFrame "{\"options\":[{\"optionId\":\"allow_once\"}]}"

mutantReversePlanWrong :: AcpProfile -> T.Text -> Json -> AcpReversePlan
mutantReversePlanWrong profile method params = case acpReversePlan profile method params of
  AcpReverseReadFile p -> AcpReverseReadFile (p <> ".wrong")
  AcpReverseWriteFile p content -> AcpReverseWriteFile p (content <> "!")
  AcpReverseResult _ -> AcpReverseResult (JObject [])
  AcpReverseError code msg -> AcpReverseError code ("wrong: " <> msg)

selectionResponse :: T.Text -> T.Text -> Maybe Json
selectionResponse currentModel currentReasoning =
  Just
    ( JObject
        [ ("jsonrpc", JString "2.0"),
          ("id", JNumber 1),
          ( "result",
            JObject
              [ ("configOptions", rawFrame (configOptionsArray currentModel currentReasoning))
              ]
          )
        ]
    )

selectionRunWith ::
  (AcpSelectionStep -> [AcpConfigOption] -> Either T.Text ()) ->
  AcpSelection ->
  [AcpConfigOption] ->
  DshScript ->
  (Either T.Text [AcpConfigOption], DshScript)
selectionRunWith checkFn selection options0 s0 =
  case acpSelectionSteps selection of
    Left why -> (Left why, s0)
    Right steps -> runPureDsh (go options0 steps) s0
  where
    go current [] = pure (Right current)
    go current (step : rest) = case checkFn step current of
      Left why -> pure (Left why)
      Right () -> do
        response <- acpSelectionSetOption selectionLegs "sid" (acpSelectionConfigId step) (acpSelectionValue step)
        case acpVerifySelectionResponse step response of
          Left why -> pure (Left why)
          Right nextOptions -> go nextOptions rest

selectionWitness :: (AcpSelectionStep -> [AcpConfigOption] -> Either T.Text ()) -> Bool
selectionWitness checkFn =
  let options0 = configOptionsFor modelFlash "high"
      successSelection = AcpSelection (Just "ollama") (Just "gemma4-house") (Just "max")
      successScript =
        (newScript [])
          { scriptSelectionResponses =
              [selectionResponse modelOllama "high", selectionResponse modelOllama "max"]
          }
      (successResult, successState) = selectionRunWith checkFn successSelection options0 successScript
      mismatchSelection = AcpSelection (Just "ollama") (Just "unknown-model") Nothing
      mismatchScript =
        (newScript [])
          { scriptSelectionResponses = [selectionResponse modelOllama "high"]
          }
      (mismatchResult, mismatchState) = selectionRunWith checkFn mismatchSelection options0 mismatchScript
      incompleteSelection = AcpSelection (Just "ollama") Nothing Nothing
      (incompleteResult, incompleteState) = selectionRunWith checkFn incompleteSelection options0 (newScript [])
      successOk = case successResult of
        Right finalOptions ->
          acpAdvertisedRoute finalOptions == Just (AcpRoute "ollama" "gemma4-house")
            && scriptSelectionCalls successState
              == [ ("model", acpRouteValue (AcpRoute "ollama" "gemma4-house")),
                   ("reasoning_effort", "max")
                 ]
        Left _ -> False
      mismatchOk = case mismatchResult of
        Left why -> "is not advertised" `T.isInfixOf` why && null (scriptSelectionCalls mismatchState)
        Right _ -> False
      incompleteOk = case incompleteResult of
        Left why ->
          "requires both provider and model" `T.isInfixOf` why
            && null (scriptSelectionCalls incompleteState)
        Right _ -> False
   in successOk && mismatchOk && incompleteOk
  where
    modelFlash = "[\"deepseek-official\",\"deepseek-v4-flash\"]"
    modelOllama = "[\"ollama\",\"gemma4-house\"]"

configOptionsFor :: T.Text -> T.Text -> [AcpConfigOption]
configOptionsFor modelValue reasoning =
  parseAcpConfigOptions (rawFrame (configOptionsArray modelValue reasoning))

selectionCanonicalWitness :: Bool
selectionCanonicalWitness =
  let options0 = configOptionsFor "[\"deepseek-official\",\"deepseek-v4-flash\"]" "high"
      selection = AcpSelection (Just "ollama") (Just "gemma4-house") (Just "max")
      script0 =
        (newScript [])
          { scriptSelectionResponses =
              [ selectionResponse "[\"ollama\",\"gemma4-house\"]" "high",
                selectionResponse "[\"ollama\",\"gemma4-house\"]" "max"
              ]
          }
      (result, state1) = runPureDsh (acpApplySelectionWith selectionLegs selection "sid" options0) script0
   in case result of
        Right finalOptions ->
          acpAdvertisedRoute finalOptions == Just (AcpRoute "ollama" "gemma4-house")
            && length (scriptSelectionCalls state1) == 2
        Left _ -> False

mutantSelectionIgnoreMismatch :: AcpSelectionStep -> [AcpConfigOption] -> Either T.Text ()
mutantSelectionIgnoreMismatch _ _ = Right ()

mutantSkipDrainEmit :: PureEmit
mutantSkipDrainEmit legs policy channel =
  dshEmit legs policy {acpTurnSettlement = AcpOrdered} channel

mutantClearPoisonEmit :: PureEmit
mutantClearPoisonEmit legs policy channel = do
  result <- dshEmit legs policy channel
  pure $ case result of
    Right (next, emission)
      | dshPhase next == AcpPoisoned -> Right (next {dshPhase = AcpDone}, emission)
    other -> other

poisonTimeoutWitness :: PureEmit -> Bool
poisonTimeoutWitness emitFn =
  let legs = scriptDshLegs
      policy = scriptPolicy AcpOrdered
      script0 = newScript []
   in case openAndPrompt legs policy script0 of
        (Left _, _) -> False
        (Right prompted, s2) ->
          case runPureDsh (emitFn legs policy prompted) s2 of
            (Right (poisoned, emission), s3) ->
              let (recommit, _) = runPureDsh (dshCommit legs policy (Prompt "later") poisoned) s3
                  (reemit, _) = runPureDsh (emitFn legs policy poisoned) s3
               in emission == AcpPromptDone Nothing []
                    && dshPhase poisoned == AcpPoisoned
                    && recommit == Left AcpPromptPoisoned
                    && reemit == Left AcpEmitPoisoned
            _ -> False

typedBodyErrorWitness :: Bool
typedBodyErrorWitness =
  let legs = scriptDshLegs
      policy = scriptPolicy AcpOrdered
      poisoned = DshChannel (Just "scripted-handle") "pure-session" AcpPoisoned []
      typedPoisoned = dshBodyTyped legs policy poisoned
      (commitResult, _) = runPureDsh (dshBodyCommit typedPoisoned poisoned (Prompt "blocked")) (newScript [])
      doneChannel = DshChannel (Just "scripted-handle") "pure-session" AcpDone []
      typedDone = dshBodyTyped legs policy doneChannel
      (emitResult, _) = runPureDsh (dshBodyEmit typedDone doneChannel) (newScript [])
   in commitResult == Left AcpPromptPoisoned
        && emitResult == Left AcpEmitAfterSettlement
        && acpAdapterFailure "sid" (AcpAdapterProtocol AcpPromptPoisoned)
          == Failed
            ProcessFailure
            "user error (acp: prompt on a timed-out channel)"
            a12EmptyEvidence {evidenceSessionId = Just "sid"}

adapterDriveWitness :: Bool
adapterDriveWitness =
  let legs = scriptDshLegs
      policy = scriptPolicy AcpOrdered
      updateRaw = updateFrame "agent_message_chunk" "live"
      responseRaw = responseFrame 1 "end_turn"
      script0 = newScript [Just updateRaw, Just responseRaw]
      channel = DshChannel (Just "scripted-handle") "pure-session" AcpDone []
      typed = dshBodyTyped legs policy channel
      (nonIncremental, state1) = runPureDsh (runAcpPromptBody scriptAdapterLegs False typed "hello") script0
      (incremental, state2) = runPureDsh (runAcpPromptBody scriptAdapterLegs True typed "hello") script0
      nonIncrementalOk = case nonIncremental of
        Right (Just response, collected) ->
          response == responseRaw
            && prReply collected == "live"
            && scriptAdapterOutputs state1 == acpPromptOutputs False collected
            && scriptAdapterOutputs state1 == [BackendOutput ReplyOutput "live"]
        _ -> False
      incrementalOk = case incremental of
        Right (Just response, collected) ->
          response == responseRaw
            && prReply collected == "live"
            && scriptAdapterOutputs state2 == [BackendOutput ReplyOutput "live"]
            && acpAdapterProtocolOutput True updateRaw == Just (BackendOutput ReplyOutput "live")
            && acpPromptOutputs True collected == []
        _ -> False
      poisoned = DshChannel (Just "scripted-handle") "pure-session" AcpPoisoned []
      (errorResult, stateError) =
        runPureDsh (runAcpPromptBody scriptAdapterLegs False (dshBodyTyped legs policy poisoned) "hello") script0
      errorOk = case errorResult of
        Left AcpPromptPoisoned -> null (scriptAdapterOutputs stateError)
        _ -> False
   in nonIncrementalOk && incrementalOk && errorOk

stopResponse :: Maybe T.Text -> Json
stopResponse stop =
  rawFrame
    ( "{\"jsonrpc\":\"2.0\",\"id\":1,\"result\":"
        <> maybe "{}" (\s -> "{\"stopReason\":" <> jsonText s <> "}") stop
        <> "}"
    )

startupOutcomeWitness :: Bool
startupOutcomeWitness =
  let message = rawFrame "{\"jsonrpc\":\"2.0\",\"id\":1,\"result\":{\"protocolVersion\":1}}"
      errorResponse = rawFrame "{\"jsonrpc\":\"2.0\",\"id\":1,\"error\":{\"code\":-1,\"message\":\"init failed\"}}"
      timeoutOk = case acpInitializeOutcome Nothing [message] of
        Left (Failed TimeoutFailure why evidence) ->
          why == "ACP initialize timed out" && evidenceRawOutput evidence == T.unlines [decodeUtf8 (encodeJson message)]
        _ -> False
      errorOk = case acpInitializeOutcome (Just errorResponse) [errorResponse] of
        Left (Failed ProtocolFailure why _) -> "init failed" `T.isInfixOf` why
        _ -> False
      initOk = acpInitializeOutcome (Just message) [message] == Right message
      newOk =
        case acpNewSessionResult [message] [] Nothing of
          Left (Failed TimeoutFailure why evidence) ->
            why == "ACP session/new timed out"
              && evidenceRawOutput evidence == T.unlines [decodeUtf8 (encodeJson message)]
          _ -> False
      newProtocolOk =
        case acpNewSessionResult [message] [message] Nothing of
          Left (Failed ProtocolFailure why _) -> why == "ACP session/new returned no session id"
          _ -> False
      newSuccess = acpNewSessionResult [] [] (Just (AcpSessionInfo "sid" [])) == Right ("sid", [])
      resumeTimeout =
        case acpResumeSessionResult "sid" [message] [message] Nothing of
          Left (Failed TimeoutFailure why evidence) ->
            why == "ACP session/resume timed out" && evidenceSessionId evidence == Just "sid"
          _ -> False
      resumeError =
        case acpResumeSessionResult "sid" [] [errorResponse] (Just errorResponse) of
          Left (Failed ProtocolFailure why _) -> "init failed" `T.isInfixOf` why
          _ -> False
      resumeOk = acpResumeSessionResult "sid" [] [message] (Just (rawFrame "{\"result\":{\"configOptions\":[]}}")) == Right ("sid", [])
   in timeoutOk && errorOk && initOk && newOk && newProtocolOk && newSuccess && resumeTimeout && resumeError && resumeOk

terminalOutcomeWitness :: (SessionId -> Bool -> Maybe Json -> PromptResult -> BackendOutcome) -> Bool
terminalOutcomeWitness outcomeFn =
  let sid = "sid"
      usageJson = JObject [("used", JNumber 7), ("size", JNumber 10)]
      emptyCollected = PromptResult "ok" "" (Just "end_turn") [] []
      errorResponse = rawFrame "{\"jsonrpc\":\"2.0\",\"id\":1,\"error\":{\"code\":-1,\"message\":\"boom\"}}"
      timeoutOk = case outcomeFn sid False Nothing emptyCollected of
        Failed TimeoutFailure why evidence ->
          why == "ACP prompt timed out; session closed against late responses"
            && evidenceSessionId evidence == Just sid
        _ -> False
      errorOk = case outcomeFn sid False (Just errorResponse) (PromptResult "" "" Nothing [] [errorResponse]) of
        Failed ProtocolFailure why evidence ->
          "boom" `T.isInfixOf` why && evidenceSessionId evidence == Just sid
        _ -> False
      cancelledFlagOk = case outcomeFn sid True (Just (stopResponse (Just "end_turn"))) emptyCollected of
        Cancelled _ -> True
        _ -> False
      stopOk stop reply = outcomeFn sid False (Just (stopResponse stop)) (PromptResult reply "" stop [] [])
      cancelledOk = case stopOk (Just "cancelled") "partial" of
        Cancelled _ -> True
        _ -> False
      exhaustedOk = case stopOk (Just "max_tokens") "" of
        Exhausted why _ -> why == "ACP stop reason max_tokens"
        _ -> False
      ceilingOk = case stopOk (Just "max_turn_requests") "" of
        Ceiling why _ -> why == "ACP stop reason max_turn_requests"
        _ -> False
      emptyOk = case stopOk (Just "end_turn") "  " of
        Failed EmptyReply why _ -> why == "ACP end_turn with an empty reply"
        _ -> False
      completedOk = case stopOk (Just "end_turn") "done" of
        Completed evidence ->
          evidenceSessionId evidence == Just sid
            && evidenceStopReason evidence == Just "end_turn"
        _ -> False
      noStopOk = case stopOk Nothing "done" of
        Failed ProtocolFailure why _ -> why == "ACP prompt response has no stopReason"
        _ -> False
      otherStopOk = case stopOk (Just "other") "done" of
        Failed ProtocolFailure why _ -> why == "unsupported ACP stop reason: other"
        _ -> False
      usageOk = case outcomeFn sid False (Just (stopResponse (Just "end_turn"))) (PromptResult "done" "" (Just "end_turn") [UsageUpdate usageJson] []) of
        Completed evidence ->
          evidenceUsage evidence == Just (T.unlines [decodeUtf8 (encodeJson usageJson)])
            && evidenceContextUsage evidence == Just (BackendContextUsage 7 (Just 10))
        _ -> False
   in timeoutOk
        && errorOk
        && cancelledFlagOk
        && cancelledOk
        && exhaustedOk
        && ceilingOk
        && emptyOk
        && completedOk
        && noStopOk
        && otherStopOk
        && usageOk

mutantMapTerminalOutcome :: SessionId -> Bool -> Maybe Json -> PromptResult -> BackendOutcome
mutantMapTerminalOutcome sid wasCancelled response collected =
  case acpPromptOutcome sid wasCancelled response collected of
    Exhausted why evidence -> Ceiling why evidence
    Ceiling why evidence -> Exhausted why evidence
    Failed TimeoutFailure _ evidence -> Completed evidence
    other -> other

closeDecisionWitness :: (BackendOutcome -> AcpCloseDecision) -> Bool
closeDecisionWitness decide =
  decide (Failed TimeoutFailure "timeout" a12EmptyEvidence) == AcpCloseDecision True True True
    && decide (Failed ProcessFailure "error" a12EmptyEvidence) == AcpCloseDecision True False True
    && decide (Completed a12EmptyEvidence) == AcpCloseDecision False False False
    && decide (Cancelled a12EmptyEvidence) == AcpCloseDecision False False False
    && decide (Failed ProtocolFailure "protocol" a12EmptyEvidence) == AcpCloseDecision False False False

scriptedCloseLegsWitness :: Bool
scriptedCloseLegsWitness =
  let timeoutOutcome = Failed TimeoutFailure "timeout" a12EmptyEvidence
      (_, timeoutState) = runPureDsh (acpApplyClose scriptAdapterLegs True timeoutOutcome) (newScript [])
      (_, nonCancelState) = runPureDsh (acpApplyClose scriptAdapterLegs False timeoutOutcome) (newScript [])
      (_, errorState) =
        runPureDsh
          (acpApplyClose scriptAdapterLegs True (Failed ProcessFailure "error" a12EmptyEvidence))
          (newScript [])
      (_, completedState) =
        runPureDsh (acpApplyClose scriptAdapterLegs True (Completed a12EmptyEvidence)) (newScript [])
   in scriptAdapterClosed timeoutState == ["mark", "cancel", "close"]
        && scriptAdapterClosed nonCancelState == ["mark", "close"]
        && scriptAdapterClosed errorState == ["mark", "close"]
        && null (scriptAdapterClosed completedState)

wrapperA12Witness :: Bool
wrapperA12Witness =
  let noneLegs = scriptExchangeLegs {acpExchangeRead = \_ _ -> pure Nothing}
      (noneResult, _) =
        runPureDsh
          (acpRequestOnSendWith noneLegs (pure ()) "handle" 1_000_000 "initialize" (JObject []))
          (newScript [Just (responseFrame 1 "end_turn")])
   in requestFrameWitness acpRequestFrame
        && not (requestFrameWitness mutantAcceptWrongResponse)
        && requestReverseWitness scriptExchangeLegs
        && not (requestReverseWitness mutantWrongReverseLegs)
        && requestClockWitness scriptExchangeLegs
        && not (requestClockWitness mutantStuckClockLegs)
        && reversePlanWitness acpReversePlan
        && not (reversePlanWitness mutantReversePlanWrong)
        && selectionWitness acpCheckSelectionOption
        && not (selectionWitness mutantSelectionIgnoreMismatch)
        && drainLatencyWitness dshEmit
        && not (drainLatencyWitness mutantSkipDrainEmit)
        && poisonTimeoutWitness dshEmit
        && not (poisonTimeoutWitness mutantClearPoisonEmit)
        && terminalOutcomeWitness acpPromptOutcome
        && not (terminalOutcomeWitness mutantMapTerminalOutcome)
        && closeDecisionWitness acpCloseDecision
        && noneResult == (Nothing, [])

a1a2Witnesses :: Verbosity -> IO [Bool]
a1a2Witnesses verbosity = do
  when (verbosity == Axioms) $ putStrLn "ACP A1+A2 client exchange, reverse-RPC, selection, typed body, adapter"
  sequence
    [ checkV verbosity "wire builders encode request/result/error/cancel JSON-RPC frames purely" wireBuilderWitness,
      checkV verbosity "client request pure frame decision waits on wrong response id, answers reverse-RPC, and settles on matching id" (requestFrameWitness acpRequestFrame),
      checkV verbosity "named mutation: accept wrong response id fails the client request frame witness" (requestFrameWitness acpRequestFrame && not (requestFrameWitness mutantAcceptWrongResponse)),
      checkV verbosity "scripted client request answers reverse-RPC through the exchange leg before settling" (requestReverseWitness scriptExchangeLegs),
      checkV verbosity "named mutation: answering reverse-RPC incorrectly fails the client exchange reverse witness" (requestReverseWitness scriptExchangeLegs && not (requestReverseWitness mutantWrongReverseLegs)),
      checkV verbosity "supplied-clock request exchange anchors deadline after send/afterSend and passes remaining budget to reads" (requestClockWitness scriptExchangeLegs),
      checkV verbosity "named mutation: ignoring supplied clock/deadline fails the supplied-clock request witness" (requestClockWitness scriptExchangeLegs && not (requestClockWitness mutantStuckClockLegs)),
      checkV verbosity "pure reverse-RPC plan covers read/write/permission/unsupported under Kimi and DSH profiles" (reversePlanWitness acpReversePlan),
      checkV verbosity "named mutation: incorrect reverse-RPC plan fails the pure reverse-RPC witness" (reversePlanWitness acpReversePlan && not (reversePlanWitness mutantReversePlanWrong)),
      checkV verbosity "pure/scripted selection applies model then reasoning and rejects advertised mismatch before any set-config or prompt" (selectionWitness acpCheckSelectionOption && selectionCanonicalWitness),
      checkV verbosity "named mutation: mismatch still prompts fails the selection witness" (selectionWitness acpCheckSelectionOption && not (selectionWitness mutantSelectionIgnoreMismatch)),
      checkV verbosity "named mutation: skipping drain policy fails the drained settlement witness" (drainLatencyWitness dshEmit && not (drainLatencyWitness mutantSkipDrainEmit)),
      checkV verbosity "named mutation: clearing poisoned timeout fails the timeout poison witness" (poisonTimeoutWitness dshEmit && not (poisonTimeoutWitness mutantClearPoisonEmit)),
      checkV verbosity "typed prompt body surfaces AcpProtocolError values and adapter error mapping preserves failure text" typedBodyErrorWitness,
      checkV verbosity "scripted adapter drive projects incremental/non-incremental outputs and typed body error without hidden outcome policy" adapterDriveWitness,
      checkV verbosity "pure adapter startup response classification maps initialize/new/resume outcomes with evidence" startupOutcomeWitness,
      checkV verbosity "pure adapter terminal outcome maps timeout/error/cancel/stops/empty/usage with evidence" (terminalOutcomeWitness acpPromptOutcome),
      checkV verbosity "named mutation: mapping terminal ACP outcome wrong fails the adapter outcome witness" (terminalOutcomeWitness acpPromptOutcome && not (terminalOutcomeWitness mutantMapTerminalOutcome)),
      checkV verbosity "pure adapter close decision and scripted close legs order mark/cancel/close only for timeout/error paths" (closeDecisionWitness acpCloseDecision && scriptedCloseLegsWitness),
      checkV verbosity "wrapper refusal: canonical A1+A2 transitions shared pure/scripted/production, bypass fails named witness, legs substitutable" wrapperA12Witness
    ]

dshPureWitness :: Verbosity -> IO [Bool]
dshPureWitness verbosity = do
  when (verbosity == Axioms) $ putStrLn "ACP DSH pure prompt-turn protocol witnesses"
  sequence
    [ checkV verbosity "pure lifecycle: handle moves Nothing -> Just -> Nothing through scripted acquire/release legs" pureLifecycleWitness,
      checkV verbosity "pure ordered settlement: update ordering, response correlation, and terminal projection" pureOrderedWitness,
      checkV verbosity "pure drained settlement: response enters drain window and trailing frame settles at deadline" pureDrainWitness,
      checkV verbosity "pure poison: timeout poisons channel and blocks later prompt and emit" purePoisonWitness,
      checkV verbosity "pure clock injection: expired deadline poisons without consuming a pending frame" (clockInjectionWitness dshEmit),
      checkV verbosity "pure reverse-RPC: classified agent request is dispatched before frame return" pureReverseWitness,
      checkV verbosity "pure wrong-id correlation: wrong response id does not settle; right id settles" pureWrongIdWitness,
      checkV verbosity "policy ownership: AcpTurnPolicy owns prompt micros and settlement; DshLegs carries actions only" policyOwnerWitness,
      checkV verbosity "acceptance: identical legs with different AcpTurnPolicy values observe their own timeout and settlement; dshEmit has one settlement owner" policyBehaviorWitness,
      checkV verbosity "acceptance: session id exists only in DshChannel and prompt/cancel requests use it" sessionIdentityWitness,
      checkV verbosity "deadline anchoring prompt: send/afterSend latency does not shorten prompt budget" (promptDeadlineWitness dshCommit),
      checkV verbosity "deadline anchoring drain: read latency beyond drain window still drains trailing frame" (drainLatencyWitness dshEmit),
      checkV verbosity "named mutation: stale pre-send prompt anchoring fails prompt deadline witness" (promptDeadlineWitness dshCommit && not (promptDeadlineWitness mutantStalePromptCommit)),
      checkV verbosity "named mutation: stale pre-read drain anchoring fails drain latency witness" (drainLatencyWitness dshEmit && not (drainLatencyWitness mutantStaleDrainEmit)),
      checkV verbosity "named mutation: ignoring deadline/clock fails clock-injection witness" (clockInjectionWitness dshEmit && not (clockInjectionWitness mutantClockIgnoreEmit)),
      checkV verbosity "named mutation: bypassing poison guard fails poison-reuse witness" (poisonReuseWitness dshCommit && not (poisonReuseWitness mutantReusePoisonedCommit)),
      checkV verbosity "named mutation: wrong-id acceptance via bypassed dshEmit fails correlation witness" (not (wrongIdSettlesWith dshEmit) && wrongIdSettlesWith mutantEmitWrongId),
      checkV verbosity "named mutation: no-op reverse-RPC answer leg fails dshEmit reverse witness" (reverseEmitWitness scriptDshLegs && not (reverseEmitWitness (scriptDshLegs {dshAnswerReverse = \_ _ _ _ -> pure ()}))),
      checkV verbosity "named mutation: ignoring AcpTurnPolicy prompt micros fails policy ownership witness" (promptMicrosWitness dshCommit && not (promptMicrosWitness mutantIgnoredPromptMicros)),
      checkV verbosity "named mutation: policy settlement swapped (ordered/drain confusion) fails pure drain witness" (drainPhaseWitness (AcpDrain 500_000) && not (drainPhaseWitness AcpOrdered))
    ]

dshProtocolWitnesses :: Verbosity -> IO [Bool]
dshProtocolWitnesses verbosity = do
  pureChecks <- dshPureWitness verbosity
  configChecks <- dshConfigWitness verbosity
  lifecycleChecks <- dshLifecycleWitness verbosity
  settlementChecks <- dshSettlementWitness verbosity
  cancelChecks <- dshCancelWitness verbosity
  acceptanceChecks <- dshAcceptanceWitness verbosity
  a1a2Checks <- a1a2Witnesses verbosity
  backendChecks <- dshBackendWitness verbosity
  pure (pureChecks <> configChecks <> lifecycleChecks <> settlementChecks <> cancelChecks <> acceptanceChecks <> a1a2Checks <> backendChecks)

dshConfigWitness :: Verbosity -> IO [Bool]
dshConfigWitness verbosity = do
  when (verbosity == Axioms) $ putStrLn "ACP DSH advertised config and explicit selection"
  root <- tempRoot "free-agent-acp-dsh-config"
  let modelFlash = "[\"deepseek-official\",\"deepseek-v4-flash\"]"
      modelOllama = "[\"ollama\",\"gemma4-house\"]"
      transcript = root </> "config.jsonl"
  pp <-
    scriptedDouble
      [ Reply dshInitOut,
        Reply (dshNewOut "dsh-session" modelFlash "high"),
        Reply (dshSetOut modelOllama "high"),
        Reply (dshSetOut modelOllama "max")
      ]
  nref <- newIORef 1
  let selection = AcpSelection (Just "ollama") (Just "gemma4-house") (Just "max")
      client = AcpClient pp (defaultAcpConfig {acpTranscript = Just transcript, acpProfile = dshAcpProfile, acpSelection = selection}) nref
  _ <- acpInitialize client 1_000_000
  (minfo, _) <- acpNewSessionInfo client 1_000_000 "."
  let config = maybe [] acpSessionInfoConfig minfo
      optionTextValues option = mapMaybe (\case JString value -> Just value; _ -> Nothing) (acpOptionValues option)
      modelOptions = concatMap optionTextValues (filter ((== "model") . acpOptionId) config)
      reasoningOption = filter ((== "reasoning_effort") . acpOptionId) config
      reasoningValues = concatMap optionTextValues reasoningOption
  selected <- acpApplySelection client 1_000_000 "dsh-session" config
  frames <- readRawFrames transcript
  let initFrame = fromMaybe "" (findFrame "initialize" frames)
      selectedModelFrame = any (\frame -> "session/set_config_option" `T.isInfixOf` frame && "\"configId\":\"model\"" `T.isInfixOf` frame) frames
      selectedReasoningFrame = any (\frame -> "session/set_config_option" `T.isInfixOf` frame && "\"configId\":\"reasoning_effort\"" `T.isInfixOf` frame) frames
      profileCheck =
        acpProfileSettlement dshAcpProfile == AcpOrdered
          && acpProfileSettlement kimiAcpProfile == AcpDrain 500_000
          && acpProfileReverseFs kimiAcpProfile
          && acpProfilePermissionFallback kimiAcpProfile
          && not (acpProfileReverseFs dshAcpProfile)
          && not (acpProfilePermissionFallback dshAcpProfile)
      advertisedCheck = case minfo of
        Just info ->
          acpSessionInfoId info == "dsh-session"
            && acpAdvertisedRoute config == Just (AcpRoute "deepseek-official" "deepseek-v4-flash")
            && modelOllama `elem` modelOptions
            && modelFlash `elem` modelOptions
            && all (`elem` reasoningValues) ["off", "high", "max"]
            && "\"readTextFile\":false" `T.isInfixOf` initFrame
            && "\"writeTextFile\":false" `T.isInfixOf` initFrame
        Nothing -> False
      selectionCheck = case selected of
        Right finalConfig ->
          acpAdvertisedRoute finalConfig == Just (AcpRoute "ollama" "gemma4-house")
            && any (\option -> acpOptionId option == "reasoning_effort" && acpOptionCurrent option == Just (JString "max")) finalConfig
            && selectedModelFrame
            && selectedReasoningFrame
            && not (any ("session/prompt" `T.isInfixOf`) frames)
        Left _ -> False
  mismatchRoot <- tempRoot "free-agent-acp-dsh-mismatch"
  let mismatchTranscript = mismatchRoot </> "mismatch.jsonl"
  ppMismatch <- scriptedDouble [Reply dshInitOut, Reply (dshNewOut "dsh-session" modelFlash "high")]
  nrefMismatch <- newIORef 1
  let mismatchSelection = AcpSelection (Just "ollama") (Just "unknown-model") Nothing
      mismatchClient = AcpClient ppMismatch (defaultAcpConfig {acpTranscript = Just mismatchTranscript, acpProfile = dshAcpProfile, acpSelection = mismatchSelection}) nrefMismatch
  _ <- acpInitialize mismatchClient 1_000_000
  (mismatchInfo, _) <- acpNewSessionInfo mismatchClient 1_000_000 "."
  mismatchResult <- acpApplySelection mismatchClient 1_000_000 "dsh-session" (maybe [] acpSessionInfoConfig mismatchInfo)
  mismatchFrames <- readRawFrames mismatchTranscript
  let mismatchCheck = case mismatchResult of
        Left err -> "select" `T.isInfixOf` err || "advertised" `T.isInfixOf` err
        Right _ -> False
      mismatchFramesCheck =
        not (any ("session/set_config_option" `T.isInfixOf`) mismatchFrames)
          && not (any ("session/prompt" `T.isInfixOf`) mismatchFrames)
  incompleteRoot <- tempRoot "free-agent-acp-dsh-incomplete"
  ppIncomplete <- scriptedDouble [Reply dshInitOut, Reply (dshNewOut "dsh-session" modelFlash "high")]
  nrefIncomplete <- newIORef 1
  let incompleteClient = AcpClient ppIncomplete (defaultAcpConfig {acpProfile = dshAcpProfile, acpSelection = AcpSelection (Just "ollama") Nothing Nothing}) nrefIncomplete
  _ <- acpInitialize incompleteClient 1_000_000
  (incompleteInfo, _) <- acpNewSessionInfo incompleteClient 1_000_000 "."
  incompleteResult <- acpApplySelection incompleteClient 1_000_000 "dsh-session" (maybe [] acpSessionInfoConfig incompleteInfo)
  let incompleteCheck = case incompleteResult of
        Left err -> "requires both provider and model" `T.isInfixOf` err
        Right _ -> False
  kimiRoot <- tempRoot "free-agent-acp-kimi-profile"
  let kimiTranscript = kimiRoot </> "kimi.jsonl"
  ppKimi <- scriptedDouble [Reply dshInitOut]
  nrefKimi <- newIORef 1
  let kimiClient = AcpClient ppKimi (defaultAcpConfig {acpTranscript = Just kimiTranscript}) nrefKimi
  _ <- acpInitialize kimiClient 1_000_000
  kimiFrames <- readRawFrames kimiTranscript
  let kimiInitFrame = fromMaybe "" (findFrame "initialize" kimiFrames)
      kimiProfileCheck =
        "\"readTextFile\":true" `T.isInfixOf` kimiInitFrame
          && "\"writeTextFile\":true" `T.isInfixOf` kimiInitFrame
  checks <-
    sequence
      [ checkV verbosity "DSH advertised config exposes model and reasoning options without Kimi client-fs capabilities" advertisedCheck,
        checkV verbosity "explicit DSH route and reasoning selection are applied and verified before prompting" selectionCheck,
        checkV verbosity "DSH selection mismatch is rejected before prompting with no set-config or prompt frame" (mismatchCheck && mismatchFramesCheck),
        checkV verbosity "incomplete explicit route selection is rejected before prompting" incompleteCheck,
        checkV verbosity "profile records keep Kimi reverse-fs, permission, and 500ms drain quirks apart from DSH ordered settlement" profileCheck,
        checkV verbosity "Kimi profile still advertises client filesystem capabilities" kimiProfileCheck
      ]
  removePathForcibly root
  removePathForcibly mismatchRoot
  removePathForcibly incompleteRoot
  removePathForcibly kimiRoot
  pure checks
  where
    findFrame needle = go
      where
        go [] = Nothing
        go (frame : rest)
          | needle `T.isInfixOf` frame = Just frame
          | otherwise = go rest

dshLifecycleWitness :: Verbosity -> IO [Bool]
dshLifecycleWitness verbosity = do
  when (verbosity == Axioms) $ putStrLn "ACP DSH fresh, resume, and close sessions"
  root <- tempRoot "free-agent-acp-dsh-lifecycle"
  let transcript = root </> "lifecycle.jsonl"
      modelFlash = "[\"deepseek-official\",\"deepseek-v4-flash\"]"
      modelOllama = "[\"ollama\",\"gemma4-house\"]"
  pp <-
    scriptedDouble
      [ Reply dshInitOut,
        Reply (dshNewOut "fresh-session" modelFlash "high"),
        Reply (dshResumeOut modelOllama "max"),
        Reply dshCloseOut
      ]
  nref <- newIORef 1
  let client = AcpClient pp (defaultAcpConfig {acpTranscript = Just transcript, acpProfile = dshAcpProfile}) nref
  _ <- acpInitialize client 1_000_000
  (freshInfo, _) <- acpNewSessionInfo client 1_000_000 "."
  (resumedInfo, _) <- acpResumeSessionInfo client 1_000_000 "persisted-session" "."
  (closed, _) <- acpCloseSession client 1_000_000 "persisted-session"
  frames <- readRawFrames transcript
  let freshCheck = case freshInfo of
        Just info ->
          acpSessionInfoId info == "fresh-session"
            && acpAdvertisedRoute (acpSessionInfoConfig info) == Just (AcpRoute "deepseek-official" "deepseek-v4-flash")
        Nothing -> False
      resumeCheck = case resumedInfo of
        Just info ->
          acpSessionInfoId info == "persisted-session"
            && acpAdvertisedRoute (acpSessionInfoConfig info) == Just (AcpRoute "ollama" "gemma4-house")
        Nothing -> False
      closeCheck = case closed of
        Just response -> resultOfJson response == Just (JObject [])
        Nothing -> False
      framesCheck =
        any (\frame -> "session/new" `T.isInfixOf` frame && "\"mcpServers\":[]" `T.isInfixOf` frame) frames
          && any (\frame -> "session/resume" `T.isInfixOf` frame && "persisted-session" `T.isInfixOf` frame) frames
          && any (\frame -> "session/close" `T.isInfixOf` frame && "persisted-session" `T.isInfixOf` frame) frames
  checks <-
    sequence
      [ checkV verbosity "fresh session yields its id and advertised configuration" freshCheck,
        checkV verbosity "resume restores the requested session id and advertised configuration" resumeCheck,
        checkV verbosity "explicit session close receives an empty result" closeCheck,
        checkV verbosity "fresh, resume, and close requests carry their session arguments" framesCheck
      ]
  removePathForcibly root
  pure checks
  where
    resultOfJson response = lookup "result" (unwrap response)
    unwrap (JObject fields) = fields
    unwrap _ = []

dshSettlementWitness :: Verbosity -> IO [Bool]
dshSettlementWitness verbosity = do
  when (verbosity == Axioms) $ putStrLn "ACP DSH ordered settlement without Kimi drain"
  root <- tempRoot "free-agent-acp-dsh-settlement"
  let transcript = root </> "settlement.jsonl"
      thoughtNote = dshNote (chunkUpdate "agent_thought_chunk" "ordered thought")
      toolCallNote = dshNote toolCallBody
      replyNote = dshNote (chunkUpdate "agent_message_chunk" "ordered reply")
      toolUpdateNote = dshNote toolUpdateBody
      usageNote = dshNote usageBody
      responseLine line = acpResponse (acpRidOf line) "{\"stopReason\":\"end_turn\"}"
  pp <-
    scriptedDouble
      [ ReplyMany (\line -> [thoughtNote, toolCallNote, replyNote, toolUpdateNote, usageNote, responseLine line]),
        Quiet
      ]
  nref <- newIORef 1
  let client = AcpClient pp (defaultAcpConfig {acpTranscript = Just transcript, acpProfile = dshAcpProfile}) nref
      channel0 = dshLiveChannel client "dsh-session"
      (_, Channel commitBody emitBody) = dshBody (dshPromptLegs client (pure ())) (clientPolicy client 2_000_000) channel0
      collect channel frames = do
        (next, emission) <- runK emitBody channel
        case emission of
          AcpProtocol raw -> collect next (frames <> [raw])
          AcpPromptDone response messages -> pure (next, response, messages, frames)
  seeded <- runK commitBody (channel0, Prompt "ordered")
  collected <- timeout 3_000_000 (collect seeded [])
  let frames = maybe [] (\(_, _, _, fs) -> fs) collected
      terminal = do
        (finalChannel, response, messages, _) <- collected
        pure (finalChannel, response, promptResult response messages)
      updates = mapMaybe frameUpdate frames
      orderedUpdates = case updates of
        [AgentThoughtChunk "ordered thought", ToolCall _, AgentMessageChunk "ordered reply", ToolCallUpdate _, UsageUpdate _] -> True
        _ -> False
  checks <-
    sequence
      [ checkV verbosity "DSH ordered settlement emits thought, tool, reply, tool-update, usage before the terminal response" $
          length frames == 5 && orderedUpdates,
        checkV verbosity "DSH settles directly on the correlated response without a draining phase" $
          case terminal of
            Just (finalChannel, _, result) ->
              (case dshPhase finalChannel of AcpDone -> True; _ -> False)
                && prReply result == "ordered reply"
                && prThoughts result == "ordered thought"
                && prStopReason result == Just "end_turn"
                && length (prUpdates result) == 5
                && acpProfileSettlement (acpProfile (acpConfig client)) == AcpOrdered
            Nothing -> False,
        checkV verbosity "Kimi profile retains its 500ms post-response drain as a separate profile" $
          acpProfileSettlement kimiAcpProfile == AcpDrain 500_000
      ]
  removePathForcibly root
  pure checks

dshCancelWitness :: Verbosity -> IO [Bool]
dshCancelWitness verbosity = do
  when (verbosity == Axioms) $ putStrLn "ACP DSH cancellation witness"
  root <- tempRoot "free-agent-acp-dsh-cancel"
  let transcript = root </> "cancel.jsonl"
      thoughtNote = dshNote (chunkUpdate "agent_thought_chunk" "before cancel")
      responseLine line = acpResponse (acpRidOf line) "{\"stopReason\":\"cancelled\"}"
  pp <-
    scriptedDouble
      [ ReplyMany (\line -> [thoughtNote, responseLine line]),
        Quiet
      ]
  nref <- newIORef 1
  let client = AcpClient pp (defaultAcpConfig {acpTranscript = Just transcript, acpProfile = dshAcpProfile}) nref
      channel0 = dshLiveChannel client "cancel-session"
      (_, Channel commitBody emitBody) = dshBody (dshPromptLegs client (pure ())) (clientPolicy client 2_000_000) channel0
  seeded <- runK commitBody (channel0, Prompt "cancel me")
  cancelled <- runK commitBody (seeded, Cancel)
  first <- runK emitBody cancelled
  second <- runK emitBody (fst first)
  frames <- readRawFrames transcript
  let promptIndex = length (takeWhile (not . ("session/prompt" `T.isInfixOf`)) frames)
      cancelIndex = length (takeWhile (not . ("session/cancel" `T.isInfixOf`)) frames)
      terminal = case second of
        (finalChannel, AcpPromptDone response messages) ->
          case dshPhase finalChannel of
            AcpDone -> prStopReason (promptResult response messages) == Just "cancelled"
            _ -> False
        _ -> False
      phaseBeforeCancel = case dshPhase cancelled of
        AcpAwaiting _ _ -> True
        _ -> False
  checks <-
    sequence
      [ checkV verbosity "cancel during an active prompt sends session/cancel after session/prompt" $
          promptIndex < cancelIndex
            && cancelIndex < length frames
            && phaseBeforeCancel,
        checkV verbosity "cancellation terminal response settles the DSH channel" terminal
      ]
  removePathForcibly root
  pure checks

dshAcceptanceWitness :: Verbosity -> IO [Bool]
dshAcceptanceWitness verbosity = do
  when (verbosity == Axioms) $ putStrLn "ACP DSH cleanup acceptance witnesses"
  root <- tempRoot "free-agent-acp-dsh-acceptance"
  let responseLine line = acpResponse (acpRidOf line) "{\"stopReason\":\"end_turn\"}"
      replyLine text =
        "{\"jsonrpc\":\"2.0\",\"method\":\"session/update\",\"params\":{\"update\":{\"sessionUpdate\":\"agent_message_chunk\",\"content\":{\"type\":\"text\",\"text\":\""
          <> text
          <> "\"}}}}"

  -- Production raw-frame logging without dshLogTranscript on DshLegs.
  let transcript1 = root </> "transcript.jsonl"
  pp1 <- scriptedDouble [Reply responseLine]
  nref1 <- newIORef 1
  let client1 = AcpClient pp1 (defaultAcpConfig {acpTranscript = Just transcript1, acpProfile = dshAcpProfile}) nref1
      channel1 = dshLiveChannel client1 "transcript-session"
      (_, Channel commitBody1 emitBody1) = dshBody (dshPromptLegs client1 (pure ())) (clientPolicy client1 2_000_000) channel1
  seeded1 <- runK commitBody1 (channel1, Prompt "transcript")
  (_, emission1) <- runK emitBody1 seeded1
  frames1 <- readRawFrames transcript1
  let transcriptOk =
        any ("session/prompt" `T.isInfixOf`) frames1
          && any ("stopReason" `T.isInfixOf`) frames1
          && case emission1 of
            AcpPromptDone (Just _) _ -> True
            _ -> False
  transcriptVerdict <-
    checkV verbosity "acceptance: production raw-frame transcript logging still works after dshLogTranscript leaves DshLegs" transcriptOk

  -- Dropping a lease clears DshChannel state while the outer client remains
  -- usable for a second prompt that settles with its reply.
  let transcript2 = root </> "lease.jsonl"
  pp2 <-
    scriptedDouble
      [ ReplyMany (\line -> [replyLine "lease reply", responseLine line]),
        ReplyMany (\line -> [replyLine "lease reply", responseLine line])
      ]
  nref2 <- newIORef 1
  let client2 = AcpClient pp2 (defaultAcpConfig {acpTranscript = Just transcript2, acpProfile = dshAcpProfile}) nref2
      legs2 = dshPromptLegs client2 (pure ())
      policy2 = clientPolicy client2 2_000_000
      runTurn promptText = do
        let channel0 = DshChannel Nothing "lease-session" AcpDone []
            (initialise, Channel _ emitBody) = dshBody legs2 policy2 channel0
        seeded <- runK initialise (Prompt promptText)
        let collect channel = do
              (next, emission) <- runK emitBody channel
              case emission of
                AcpProtocol _ -> collect next
                AcpPromptDone response messages -> pure (next, response, messages)
        (finalChannel, response, messages) <- collect seeded
        dropped <- closeDshChannel legs2 finalChannel
        pure (dshHandle dropped, dshPhase dropped, response, promptResult response messages)
  firstTurn <- runTurn "lease one"
  secondTurn <- runTurn "lease two"
  frames2 <- readRawFrames transcript2
  let promptFrames = length [frame | frame <- frames2, "session/prompt" `T.isInfixOf` frame]
      leaseTurnOk (handleAfterDrop, phaseAfterDrop, response, result) =
        isNothing handleAfterDrop
          && phaseAfterDrop == AcpDone
          && case response of
            Just _ -> prReply result == "lease reply" && prStopReason result == Just "end_turn"
            Nothing -> False
      leaseDropOk =
        leaseTurnOk firstTurn
          && leaseTurnOk secondTurn
          && promptFrames == 2
  leaseDropVerdict <-
    checkV verbosity "acceptance: dropping a lease leaves the outer client usable for a second prompt that settles with its reply" leaseDropOk

  -- Bracketed release: record dshRelease, closeDshChannel state, and exercise
  -- normal cancel plus a throwing body (same bracket shape as the owning
  -- runners acpPromptWithResponseOnSend and Backend.runAcp).
  let transcript3 = root </> "bracket-frames.jsonl"
  pp3 <- scriptedDouble [ReplyMany (\line -> [responseLine line]), Quiet]
  nref3 <- newIORef 1
  let client3 = AcpClient pp3 (defaultAcpConfig {acpTranscript = Just transcript3, acpProfile = dshAcpProfile}) nref3
      policy3 = clientPolicy client3 2_000_000
      liveChannel = dshLiveChannel client1 "lease-identity"
      leaseIdentityOk = case dshHandle liveChannel of
        Just lease ->
          dshSession liveChannel == "lease-identity"
            && acpTranscript (acpConfig (acpLeaseClient lease)) == acpTranscript (acpConfig client1)
        Nothing -> False
  releaseCount <- newIORef (0 :: Int)
  closedFlags <- newIORef ([] :: [Bool])
  let countedLegs =
        (dshPromptLegs client3 (pure ()))
          { dshRelease = \_ -> modifyIORef' releaseCount (+ 1)
          }
      releaseOpened openedResult = case openedResult of
        Right opened -> do
          closed <- closeDshChannel countedLegs opened
          modifyIORef' closedFlags (isNothing (dshHandle closed) :)
        Left _ -> pure ()
      normalCancelBody openedResult = case openedResult of
        Right opened -> do
          let (initialise, Channel commitBody _) = dshBody countedLegs policy3 opened
          seeded <- runK initialise (Prompt "normal cancel")
          _ <- runK commitBody (seeded, Cancel)
          pure ()
        Left _ -> pure ()
      useThrow openedResult = case openedResult of
        Right _ -> ioError (userError "cancel/exception path")
        Left _ -> pure ()
  _ <- bracket (openDshChannel countedLegs "bracket-normal") releaseOpened normalCancelBody
  normalReleases <- readIORef releaseCount
  exceptionResult <-
    try @IOException $
      bracket (openDshChannel countedLegs "bracket-cancel") releaseOpened useThrow
  afterException <- readIORef releaseCount
  flags <- readIORef closedFlags
  frames3 <- readRawFrames transcript3
  let promptFrames3 = [frame | frame <- frames3, "session/prompt" `T.isInfixOf` frame]
      cancelFrames3 = [frame | frame <- frames3, "session/cancel" `T.isInfixOf` frame]
      sessionFramesOk =
        not (null promptFrames3)
          && not (null cancelFrames3)
          && all
            (\frame -> "sessionId" `T.isInfixOf` frame && "bracket-normal" `T.isInfixOf` frame)
            (promptFrames3 <> cancelFrames3)
      bracketReleaseOk =
        normalReleases == 1
          && afterException == 2
          && length flags == 2
          && and flags
          && case exceptionResult of
            Left _ -> True
            Right _ -> False
  bracketVerdict <-
    checkV verbosity "acceptance: bracketed release runs on normal cancel and exception paths, calls release once, and leaves channel closed Nothing" bracketReleaseOk
  leaseIdentityVerdict <-
    checkV verbosity "acceptance: session id lives only in DshChannel.dshSession, AcpClientLease holds only the client, and prompt/cancel frames carry the channel session id" $
      leaseIdentityOk && sessionFramesOk

  -- Named mutation: skip the release finalizer when the body throws; the
  -- release count must then fail the bracketed-release expectation.
  let mutantBracket action = do
        openedResult <- openDshChannel countedLegs "bracket-mutant"
        result <- try @IOException (action openedResult)
        case result of
          Right value -> do
            releaseOpened openedResult
            pure value
          Left err -> throwIO err
  _ <- try @IOException (mutantBracket useThrow)
  afterMutant <- readIORef releaseCount
  let mutantSkipped = afterMutant == afterException
  bracketMutationVerdict <-
    checkV verbosity "named mutation: skipping release on exception leaves release count unchanged and fails the bracketed-release witness" $
      bracketReleaseOk && mutantSkipped
  removePathForcibly root
  pure [transcriptVerdict, leaseDropVerdict, bracketVerdict, leaseIdentityVerdict, bracketMutationVerdict]

fakeAcpServer :: T.Text
fakeAcpServer =
  T.unlines
    [ "import json, sys",
      "mode = sys.argv[1] if len(sys.argv) > 1 else 'ordered'",
      "model_flash = '[\"deepseek-official\",\"deepseek-v4-flash\"]'",
      "model_ollama = '[\"ollama\",\"gemma4-house\"]'",
      "state = {'model': model_flash, 'reasoning': 'high', 'session': 'fake-session'}",
      "def send(obj):",
      "    sys.stdout.write(json.dumps(obj, separators=(',', ':')) + '\\n')",
      "    sys.stdout.flush()",
      "def options():",
      "    return [",
      "        {'id': 'model', 'name': 'Model', 'category': 'model', 'type': 'select', 'currentValue': state['model'],",
      "         'options': [",
      "             {'group': 'ollama', 'name': 'Ollama', 'options': [{'value': model_ollama, 'name': 'gemma4'}]},",
      "             {'group': 'deepseek-official', 'name': 'DeepSeek', 'options': [{'value': model_flash, 'name': 'flash'}]},",
      "         ]},",
      "        {'id': 'reasoning_effort', 'name': 'Reasoning effort', 'category': 'thought_level', 'type': 'select', 'currentValue': state['reasoning'],",
      "         'options': [{'value': 'off', 'name': 'Off'}, {'value': 'high', 'name': 'High'}, {'value': 'max', 'name': 'Max'}]},",
      "    ]",
      "def update(sid, body):",
      "    send({'jsonrpc': '2.0', 'method': 'session/update', 'params': {'sessionId': sid, 'update': body}})",
      "def chunk(kind, text):",
      "    return {'sessionUpdate': kind, 'content': {'type': 'text', 'text': text}}",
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
      "        send({'jsonrpc': '2.0', 'id': rid, 'result': {'protocolVersion': 1, 'agentCapabilities': {'sessionCapabilities': {'close': {}, 'list': {}, 'resume': {}}}, 'agentInfo': {'name': 'fake-dsh', 'version': '0'}}})",
      "    elif method == 'session/new':",
      "        state['session'] = 'fake-session'",
      "        send({'jsonrpc': '2.0', 'id': rid, 'result': {'sessionId': 'fake-session', 'configOptions': options()}})",
      "    elif method == 'session/resume':",
      "        state['session'] = params.get('sessionId', 'persisted-session')",
      "        send({'jsonrpc': '2.0', 'id': rid, 'result': {'configOptions': options()}})",
      "    elif method == 'session/set_config_option':",
      "        cid = params.get('configId')",
      "        val = params.get('value')",
      "        if mode != 'stubborn':",
      "            if cid == 'model':",
      "                state['model'] = val",
      "            elif cid == 'reasoning_effort':",
      "                state['reasoning'] = val",
      "        send({'jsonrpc': '2.0', 'id': rid, 'result': {'configOptions': options()}})",
      "    elif method == 'session/close':",
      "        send({'jsonrpc': '2.0', 'id': rid, 'result': {}})",
      "    elif method == 'session/prompt':",
      "        sid = params.get('sessionId', 'fake-session')",
      "        if mode == 'cancel':",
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
      "                    send({'jsonrpc': '2.0', 'id': rid, 'result': {'stopReason': 'cancelled'}})",
      "                    break",
      "        elif mode == 'exhaust':",
      "            update(sid, chunk('agent_thought_chunk', 'before exhaust'))",
      "            send({'jsonrpc': '2.0', 'id': rid, 'result': {'stopReason': 'max_tokens'}})",
      "        elif mode == 'ceiling':",
      "            send({'jsonrpc': '2.0', 'id': rid, 'result': {'stopReason': 'max_turn_requests'}})",
      "        elif mode == 'empty':",
      "            send({'jsonrpc': '2.0', 'id': rid, 'result': {'stopReason': 'end_turn'}})",
      "        else:",
      "            update(sid, chunk('agent_thought_chunk', 'ordered thought'))",
      "            update(sid, {'sessionUpdate': 'tool_call', 'toolCallId': 'call-1', 'title': 'bash', 'kind': 'other', 'status': 'in_progress', 'rawInput': {'command': 'pwd'}})",
      "            update(sid, chunk('agent_message_chunk', 'ordered reply'))",
      "            update(sid, {'sessionUpdate': 'tool_call_update', 'toolCallId': 'call-1', 'status': 'completed', 'content': [{'type': 'content', 'content': {'type': 'text', 'text': '/tmp'}}]})",
      "            update(sid, {'sessionUpdate': 'usage_update', 'used': 999999, 'size': 1000000})",
      "            send({'jsonrpc': '2.0', 'id': rid, 'result': {'stopReason': 'end_turn'}})",
      "    elif method == 'session/cancel':",
      "        pass"
    ]

dshBackendWitness :: Verbosity -> IO [Bool]
dshBackendWitness verbosity = do
  when (verbosity == Axioms) $ putStrLn "ACP DSH public Backend boundary"
  root <- tempRoot "free-agent-acp-dsh-backend"
  let script = root </> "fake_acp.py"
  TIO.writeFile script fakeAcpServer
  let makeBackend mode selectionSpec sessionFile =
        dshAcpBackendFromConfig
          defaultAcpConfig
            { acpCommand = "python3",
              acpArgs = ["-u", script, T.unpack mode],
              acpWorkDir = root,
              acpTranscript = Just (root </> ("transcript-" <> T.unpack mode <> ".jsonl")),
              acpProfile = dshAcpProfile,
              acpSelection = selectionSpec
            }
          3_000_000
          "seat frame"
          sessionFile
      drainEvents session = do
        event <- nextEvent session
        case event of
          Output _ -> (event :) <$> drainEvents session
          Settled _ -> pure [event]
      orderedTranscript = root </> "transcript-ordered.jsonl"
      selection = AcpSelection (Just "ollama") (Just "gemma4-house") (Just "max")
  let orderedBackend = makeBackend "ordered" selection (root </> "fresh.sid")
  orderedSession <- openBackend orderedBackend
  let orderedCaps = sessionCapabilities orderedSession
      orderedStartup = sessionStartupFailure orderedSession
  accepted <- sendSession orderedSession (defaultRequest "hello")
  orderedEvents <- case accepted of
    Left _ -> pure Nothing
    Right () -> timeout 10_000_000 (drainEvents orderedSession)
  closeSession orderedSession
  orderedFrames <- readRawFrames orderedTranscript
  let orderedEventCheck = case orderedEvents of
        Just
          [ Output (BackendOutput ThoughtOutput "ordered thought"),
            Output (BackendOutput ToolOutput toolCall),
            Output (BackendOutput ReplyOutput "ordered reply"),
            Output (BackendOutput ToolOutput toolUpdate),
            Output (BackendOutput UsageOutput usage),
            Settled (Completed evidence)
            ] ->
            "tool_call" `T.isInfixOf` toolCall
              && "call-1" `T.isInfixOf` toolCall
              && "tool_call_update" `T.isInfixOf` toolUpdate
              && "999999" `T.isInfixOf` usage
              && evidenceContextUsage evidence == Just (BackendContextUsage 999999 (Just 1000000))
              && evidenceStopReason evidence == Just "end_turn"
              && evidenceSessionId evidence == Just "fake-session"
        _ -> False
      orderedWiringCheck =
        accepted == Right ()
          && orderedCaps == BackendCapabilities DshAcpBackend ServerSessions IncrementalEvents True
          && orderedStartup == Nothing
          && frameBefore "session/set_config_option" "session/prompt" orderedFrames
          && any (\frame -> "session/set_config_option" `T.isInfixOf` frame && "model" `T.isInfixOf` frame && "gemma4-house" `T.isInfixOf` frame) orderedFrames
          && any (\frame -> "session/set_config_option" `T.isInfixOf` frame && "reasoning_effort" `T.isInfixOf` frame && "max" `T.isInfixOf` frame) orderedFrames
          && any (\frame -> "session/close" `T.isInfixOf` frame && "fake-session" `T.isInfixOf` frame) orderedFrames

  let mismatchTranscript = root </> "transcript-mismatch.jsonl"
      mismatchBackend =
        dshAcpBackendFromConfig
          defaultAcpConfig
            { acpCommand = "python3",
              acpArgs = ["-u", script, "ordered"],
              acpWorkDir = root,
              acpTranscript = Just mismatchTranscript,
              acpProfile = dshAcpProfile,
              acpSelection = AcpSelection (Just "ollama") (Just "unknown-model") Nothing
            }
          3_000_000
          "seat frame"
          (root </> "mismatch.sid")
  mismatchSession <- openBackend mismatchBackend
  let mismatchStartup = sessionStartupFailure mismatchSession
  mismatchSend <- sendSession mismatchSession (defaultRequest "hello")
  closeSession mismatchSession
  mismatchFrames <- readRawFrames mismatchTranscript
  let mismatchCheck = case mismatchStartup of
        Just (Failed ProtocolFailure why _) ->
          "ACP configuration selection failed" `T.isInfixOf` why
            && "not advertised" `T.isInfixOf` why
            && mismatchSend == Left SendClosed
            && not (any ("session/set_config_option" `T.isInfixOf`) mismatchFrames)
            && not (any ("session/prompt" `T.isInfixOf`) mismatchFrames)
        _ -> False

  let stubbornTranscript = root </> "transcript-stubborn.jsonl"
      stubbornBackend =
        dshAcpBackendFromConfig
          defaultAcpConfig
            { acpCommand = "python3",
              acpArgs = ["-u", script, "stubborn"],
              acpWorkDir = root,
              acpTranscript = Just stubbornTranscript,
              acpProfile = dshAcpProfile,
              acpSelection = AcpSelection (Just "ollama") (Just "gemma4-house") Nothing
            }
          3_000_000
          "seat frame"
          (root </> "stubborn.sid")
  stubbornSession <- openBackend stubbornBackend
  let stubbornStartup = sessionStartupFailure stubbornSession
  stubbornSend <- sendSession stubbornSession (defaultRequest "hello")
  closeSession stubbornSession
  stubbornFrames <- readRawFrames stubbornTranscript
  let stubbornCheck = case stubbornStartup of
        Just (Failed ProtocolFailure why _) ->
          "currentValue different from requested" `T.isInfixOf` why
            && stubbornSend == Left SendClosed
            && any ("session/set_config_option" `T.isInfixOf`) stubbornFrames
            && not (any ("session/prompt" `T.isInfixOf`) stubbornFrames)
        _ -> False

  let resumeFile = root </> "resume.sid"
      resumeTranscript = root </> "transcript-resume.jsonl"
      resumeBackend =
        dshAcpBackendFromConfig
          defaultAcpConfig
            { acpCommand = "python3",
              acpArgs = ["-u", script, "ordered"],
              acpWorkDir = root,
              acpTranscript = Just resumeTranscript,
              acpProfile = dshAcpProfile,
              acpSelection = AcpSelection (Just "ollama") (Just "gemma4-house") Nothing
            }
          3_000_000
          "seat frame"
          resumeFile
  TIO.writeFile resumeFile "persisted-session\n"
  resumeSession <- openBackend resumeBackend
  resumeSend <- sendSession resumeSession (defaultRequest "resumed")
  resumeEvents <- case resumeSend of
    Left _ -> pure Nothing
    Right () -> timeout 10_000_000 (drainEvents resumeSession)
  closeSession resumeSession
  resumeFrames <- readRawFrames resumeTranscript
  let resumeCheck =
        case resumeEvents of
          Just events -> case reverse events of
            (Settled (Completed evidence) : _) ->
              evidenceSessionId evidence == Just "persisted-session"
                && any (\frame -> "session/resume" `T.isInfixOf` frame && "persisted-session" `T.isInfixOf` frame) resumeFrames
                && not (any ("session/new" `T.isInfixOf`) resumeFrames)
                && any (\frame -> "session/close" `T.isInfixOf` frame && "persisted-session" `T.isInfixOf` frame) resumeFrames
            _ -> False
          Nothing -> False

  let cancelTranscript = root </> "transcript-cancel.jsonl"
      cancelBackend =
        dshAcpBackendFromConfig
          defaultAcpConfig
            { acpCommand = "python3",
              acpArgs = ["-u", script, "cancel"],
              acpWorkDir = root,
              acpTranscript = Just cancelTranscript,
              acpProfile = dshAcpProfile
            }
          3_000_000
          "seat frame"
          (root </> "cancel.sid")
  cancelSessionHandle <- openBackend cancelBackend
  cancelAccepted <- sendSession cancelSessionHandle (defaultRequest "cancel me")
  firstEvent <- case cancelAccepted of
    Right () -> timeout 5_000_000 (nextEvent cancelSessionHandle)
    Left _ -> pure Nothing
  cancelled <- cancelSession cancelSessionHandle
  cancelSettled <- timeout 5_000_000 (nextEvent cancelSessionHandle)
  closeSession cancelSessionHandle
  cancelFrames <- readRawFrames cancelTranscript
  let cancelCheck =
        case (firstEvent, cancelSettled) of
          (Just (Output (BackendOutput ThoughtOutput "before cancel")), Just (Settled (Cancelled evidence))) ->
            cancelled
              && evidenceStopReason evidence == Just "cancelled"
              && frameBefore "session/prompt" "session/cancel" cancelFrames
          _ -> False

  let terminalBackend mode sessionName =
        dshAcpBackendFromConfig
          defaultAcpConfig
            { acpCommand = "python3",
              acpArgs = ["-u", script, mode],
              acpWorkDir = root,
              acpTranscript = Just (root </> ("transcript-" <> mode <> ".jsonl")),
              acpProfile = dshAcpProfile
            }
          3_000_000
          "seat frame"
          (root </> sessionName)
      terminalOutcome mode sessionName = do
        session <- openBackend (terminalBackend mode sessionName)
        accepted' <- sendSession session (defaultRequest "terminal")
        events <- case accepted' of
          Left _ -> pure Nothing
          Right () -> timeout 10_000_000 (drainEvents session)
        closeSession session
        pure $ case events of
          Just [Settled outcome] -> Just outcome
          Just [Output _, Settled outcome] -> Just outcome
          Just [Output _, Output _, Settled outcome] -> Just outcome
          _ -> Nothing
  exhaustOutcome <- terminalOutcome "exhaust" "exhaust.sid"
  ceilingOutcome <- terminalOutcome "ceiling" "ceiling.sid"
  emptyOutcome <- terminalOutcome "empty" "empty.sid"
  let terminalCheck =
        case (exhaustOutcome, ceilingOutcome, emptyOutcome) of
          ( Just (Exhausted _ exhaustEvidence),
            Just (Ceiling _ ceilingEvidence),
            Just (Failed EmptyReply _ emptyEvidence')
            ) ->
              evidenceStopReason exhaustEvidence == Just "max_tokens"
                && evidenceStopReason ceilingEvidence == Just "max_turn_requests"
                && evidenceSessionId emptyEvidence' == Just "fake-session"
          _ -> False

  checks <-
    sequence
      [ checkV verbosity "public DSH Backend streams ordered thought, tool, reply, usage then completes" (orderedEventCheck && orderedWiringCheck),
        checkV verbosity "public DSH Backend rejects an unadvertised selection before any set-config or prompt" mismatchCheck,
        checkV verbosity "public DSH Backend rejects a server selection mismatch before prompting" stubbornCheck,
        checkV verbosity "public DSH Backend resumes a stored session and closes it explicitly" resumeCheck,
        checkV verbosity "public DSH Backend cancellation sends session/cancel and settles Cancelled" cancelCheck,
        checkV verbosity "public DSH Backend maps exhaustion, ceiling, and empty-reply terminal outcomes" terminalCheck
      ]
  removePathForcibly root
  pure checks
  where
    frameBefore needle1 needle2 frames =
      let indexOf needle = length (takeWhile (not . (needle `T.isInfixOf`)) frames)
          i1 = indexOf needle1
          i2 = indexOf needle2
       in i1 < i2 && i1 < length frames && i2 < length frames
