{-# LANGUAGE OverloadedStrings #-}

-- | ACP seat (R2a): scripted in-memory protocol and activity witnesses.
module Axioma.Acp
  ( acpTopic,
  )
where

import Axioma.Test (tempRoot)
import Circuit.Axioma.Test (Verbosity (..), checkV)
import Circuit.Category (K (..))
import Circuit.Channel (Channel (..))
import Circuit.Parser.Json (Json (..), decodeJson)
import Circuit.Post (Post (..), pendingPost)
import Control.Concurrent (threadDelay)
import Control.Monad (when)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.Maybe (fromMaybe)
import Data.Text qualified as T
import Data.Text.Encoding (encodeUtf8)
import Data.Text.IO qualified as TIO
import Free.Agent.Acp (AcpClient (..), AcpConfig (..), AcpEmission (..), AcpPhase (..), DshAct (..), DshChannel (..), PromptResult (..), Update (..), acpHost, acpInitialize, acpNewSession, closeAcp, defaultAcpConfig, dshBody, frameUpdate, jsonToInt, promptResult)
import Free.Agent.Activity
import Free.Agent.Agent (runPosts)
import Free.Agent.Host (hostBody)
import Free.Agent.StdPorts (DoubleStep (..), scriptedDouble)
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
        sh = hostBody (acpHost "acp-seat" 1_000_000 "You are terse." client sid)
        ask = pendingPost ["human"] ["acp-seat"] "hello" 0
    outs <- runPosts [] sh [ask]
    replyCheck <- checkV verbosity "R2a the ACP seat answers from the streamed chunk" $
      case outs of
        [o] -> from o == ["acp-seat"] && post o == "acp says hi"
        _ -> False
    pure [sessionCheck, replyCheck]

  bodyChecks <- acpBodyWitness verbosity
  pure (protocolChecks <> bodyChecks)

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
        pure (DshChannel client (fromMaybe "body-session" msid) AcpDone [])
  constructed <- acquire
  quietTranscript <- TIO.readFile transcriptFile
  constructionCheck <-
    checkV verbosity "quiet construction retains SessionId without sending a prompt" $
      dshSession constructed == "body-session"
        && not ("session/prompt" `T.isInfixOf` quietTranscript)
  let (initialise, Channel commitBody emitBody) = dshBody (pure constructed) 2_000_000 (pure ())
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
  samples <- newIORef []
  (done, result, emissionChecks) <-
    withActivitySampler observer 20_000 (\sample -> modifyIORef' samples (sample :) >> appendActivitySample activityFile sample) $ do
      (thoughtChannel, thought) <- step observer first
      thoughtCount <- currentTokens observer
      thoughtCheck <-
        checkV verbosity "the first emit is a live thought chunk before reply or settlement" $
          thoughtCount == TokenCount 2
            && case thought of
              AcpProtocol raw -> frameUpdate raw == Just (AgentThoughtChunk "two thoughts")
              _ -> False
      samplerCheck <- waitForSamples verbosity samples 3
      live <- reverse <$> readIORef samples
      let quietDecay =
            any
              (\(before, after) -> sampleTokens before == sampleTokens after && sampleInstantRate after == 0 && sampleRate after < sampleRate before)
              (zip live (drop 1 live))
      liveCheck <-
        checkV verbosity ("independent live samples are monotonic, positive, and decay on quiet zeroes: " <> show live) $
          length live >= 3
            && and (zipWith (<) (map sampleTime live) (drop 1 (map sampleTime live)))
            && any ((> 0) . sampleInstantRate) live
            && quietDecay
            && sampleTokens (last live) == TokenCount 2
            && and (zipWith (<=) (map sampleTokens live) (drop 1 (map sampleTokens live)))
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
        AcpPromptDone terminalResponse messages -> pure (settled, promptResult terminalResponse messages, [thoughtCheck, samplerCheck, liveCheck, maintenanceCheck, replyCheck, responseCheck, usageCheck])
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

waitForSamples :: Verbosity -> IORef [ActivitySample] -> Int -> IO Bool
waitForSamples verbosity samples wanted = do
  found <- timeout 2_000_000 go
  checkV verbosity "independent activity sampler produces live samples" (found == Just ())
  where
    go = do
      current <- readIORef samples
      if length current >= wanted then pure () else threadDelay 10_000 >> go
