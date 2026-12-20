{-# LANGUAGE OverloadedStrings #-}

-- | Gateway SSE frame decoding, pure gateway/HTTP transitions, and scripted witnesses.
module Axioma.Backend.Gateway
  ( gatewayTopic,
  )
where

import Circuit.Axioma.Test (Verbosity (..), checkV)
import Circuit.Parser.Json (Json (..), encodeJson)
import Control.Monad (when)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BSC
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import FreeAgent.Backend
  ( BackendEvidence (..),
    BackendOutcome (..),
    BackendOutput (..),
    FailureKind (..),
    GatewayLegs (..),
    GatewayOpenError (..),
    GatewayRead (..),
    GatewayStream (..),
    GatewayTurn (..),
    HttpClassified (..),
    HttpLegs (..),
    OutputChannel (..),
    classifyHttpResponse,
    gatewayDone,
    gatewayEofOutcome,
    gatewayOpenOutcome,
    gatewayTurnEvent,
    gatewayTurnEvents,
    gatewayTurnStart,
    httpFailure,
    httpTransportFailure,
    runGatewayWith,
    runHttpWith,
  )
import FreeAgent.Backend.Gateway
  ( SseEvent (..),
    SseFold (..),
    appendSseRaw,
    classifySseEvent,
    emptySseFold,
    foldSseEvent,
    foldSseEvents,
    parseSseFrame,
    sseEventLine,
  )

gatewayTopic :: Verbosity -> IO [Bool]
gatewayTopic verbosity = do
  when (verbosity == Axioms) $ putStrLn "gateway SSE frame decoding"
  g1 <-
    checkV verbosity "G1 event names and JSON data are decoded with optional whitespace" $
      parseSseFrame (BSC.pack "event: assistant.delta\ndata:   {\"delta\":\"hello\"}")
        == Just ("assistant.delta", JObject [("delta", JString "hello")])
  g2 <-
    checkV verbosity "G2 comments and incomplete frames are ignored" $
      all
        (== Nothing)
        [ parseSseFrame (BSC.pack ": keep-alive"),
          parseSseFrame (BSC.pack "event: done"),
          parseSseFrame (BSC.pack "data: {}")
        ]
  g3 <-
    checkV verbosity "G3 malformed JSON is ignored" $
      parseSseFrame (BSC.pack "event: done\ndata: {") == Nothing

  when (verbosity == Axioms) $ putStrLn "gateway SSE fold and turn transitions"
  foldChecks <- pureFoldWitnesses verbosity
  turnChecks <- pureTurnWitnesses verbosity
  mutationChecks <- mutationWitnesses verbosity
  scriptedChecks <- scriptedGatewayWitnesses verbosity
  httpChecks <- httpWitnesses verbosity
  pure ([g1, g2, g3] <> foldChecks <> turnChecks <> mutationChecks <> scriptedChecks <> httpChecks)

-- * Event helpers

sseDeltaEvent :: Text -> (Text, Json)
sseDeltaEvent text = ("assistant.delta", JObject [("delta", JString text)])

sseCompletedEvent :: Text -> (Text, Json)
sseCompletedEvent text = ("assistant.completed", JObject [("content", JString text)])

sseFailedEvent :: Text -> (Text, Json)
sseFailedEvent message = ("run.failed", JObject [("error", JString message)])

sseDoneEvent :: (Text, Json)
sseDoneEvent = ("done", JObject [])

sseOtherEvent :: Text -> (Text, Json)
sseOtherEvent event = (event, JObject [("ignored", JBool True)])

sseFrameChunk :: (Text, Json) -> BS.ByteString
sseFrameChunk (event, value) =
  BSC.pack ("event: " <> T.unpack event <> "\ndata: " <> T.unpack (decodeUtf8 (encodeJson value)) <> "\n\n")

emptyEvidence :: BackendEvidence
emptyEvidence = BackendEvidence Nothing Nothing "" Nothing Nothing Nothing

-- * Pure SseFold witnesses

pureFoldWitnesses :: Verbosity -> IO [Bool]
pureFoldWitnesses verbosity = do
  let events = [sseDeltaEvent "hello", sseDeltaEvent " world", sseCompletedEvent "final", sseOtherEvent "assistant.note"]
      (fold', actions) = foldSseEvents emptySseFold events
      (singleFold, singleAction) = foldSseEvent emptySseFold (sseDeltaEvent "x")
  sequence
    [ checkV verbosity "pure SseFold concatenates deltas, keeps last completed reply, and preserves ordered raw evidence" $
        sseDeltas fold' == "hello world"
          && sseCompleted fold' == Just "final"
          && sseRawEvents fold' == map sseEventLine events
          && actions
            == [ SseDelta "hello",
                 SseDelta " world",
                 SseCompleted "final",
                 SseOther
               ],
      checkV verbosity "SseFold event classification names delta/completed/run.failed/done/other and raw append is policy-free" $
        classifySseEvent (sseFailedEvent "boom") == SseRunFailed "boom"
          && classifySseEvent sseDoneEvent == SseDone
          && singleAction == SseDelta "x"
          && sseDeltas singleFold == "x"
          && sseRawEvents (appendSseRaw singleFold (sseCompletedEvent "y"))
            == sseRawEvents singleFold <> [sseEventLine (sseCompletedEvent "y")]
    ]

-- * Pure GatewayTurn witnesses

pureTurnWitnesses :: Verbosity -> IO [Bool]
pureTurnWitnesses verbosity = do
  let events = [sseDeltaEvent "dra", sseDeltaEvent "ft", sseCompletedEvent "reply", sseDoneEvent]
      (streaming, eventEmits) = gatewayTurnEvents gatewayTurnStart events
      (doneTurn, doneEmits) = gatewayDone streaming
      expectedRaw = T.unlines (map sseEventLine events)
      deltaOnlyEvents = [sseDeltaEvent "a", sseDeltaEvent "b", sseDoneEvent]
      (deltaStreaming, deltaEmits) = gatewayTurnEvents gatewayTurnStart deltaOnlyEvents
      (deltaDone, deltaDoneEmits) = gatewayDone deltaStreaming
      (emptyDone, emptyEmits) = gatewayDone (fst (gatewayTurnEvents gatewayTurnStart [sseDoneEvent]))
  sequence
    [ checkV verbosity "GatewayTurn delta/completed/done emits ordered delta then completed once, evidence raw lines, Completed stop reason" $
        eventEmits == [BackendOutput DeltaOutput "dra", BackendOutput DeltaOutput "ft", BackendOutput ReplyOutput "reply"]
          && doneEmits == []
          && case gatewayTerminal doneTurn of
            Just (Completed evidence) ->
              evidenceRawOutput evidence == expectedRaw
                && evidenceStopReason evidence == Just "done"
            _ -> False,
      checkV verbosity "GatewayTurn delta-only done emits deltas live then one fallback ReplyOutput" $
        deltaEmits == [BackendOutput DeltaOutput "a", BackendOutput DeltaOutput "b"]
          && deltaDoneEmits == [BackendOutput ReplyOutput "ab"]
          && case gatewayTerminal deltaDone of
            Just (Completed evidence) ->
              evidenceRawOutput evidence == T.unlines (map sseEventLine deltaOnlyEvents)
                && evidenceStopReason evidence == Just "done"
            _ -> False,
      checkV verbosity "GatewayTurn empty done is EmptyReply with no fallback emit" $
        emptyEmits == []
          && case gatewayTerminal emptyDone of
            Just (Failed EmptyReply reason evidence) ->
              reason == "empty reply stream"
                && evidenceRawOutput evidence == T.unlines [sseEventLine sseDoneEvent]
                && evidenceStopReason evidence == Nothing
            _ -> False,
      checkV verbosity "GatewayTurn run.failed latches ProtocolFailure, keeps prior delta emit, and appends late raw only" $
        runFailedWitness gatewayTurnEvent,
      checkV verbosity "GatewayTurn EOF is ProtocolFailure retaining deltas and raw events" $
        eofWitness gatewayEofOutcome,
      checkV verbosity "GatewayTurn event order keeps delta before completed in emits and raw evidence" $
        orderWitness gatewayTurnEvents
    ]

-- * Named failing mutations

type GatewayEventFn = GatewayTurn -> (Text, Json) -> (GatewayTurn, [BackendOutput])

type GatewayEventsFn = GatewayTurn -> [(Text, Json)] -> (GatewayTurn, [BackendOutput])

type GatewayDoneFn = GatewayTurn -> (GatewayTurn, [BackendOutput])

foldWith :: GatewayEventFn -> GatewayTurn -> [(Text, Json)] -> (GatewayTurn, [BackendOutput])
foldWith eventFn = go []
  where
    go acc turn [] = (turn, acc)
    go acc turn (event : events) =
      let (next, emits) = eventFn turn event
       in go (acc <> emits) next events

runFailedWitness :: GatewayEventFn -> Bool
runFailedWitness eventFn =
  let events = [sseDeltaEvent "a", sseFailedEvent "boom", sseDeltaEvent "late", sseDoneEvent]
      (turn, emits) = foldWith eventFn gatewayTurnStart events
      expectedRaw = T.unlines (map sseEventLine [sseDeltaEvent "a", sseFailedEvent "boom"])
   in emits == [BackendOutput DeltaOutput "a"]
        && sseRawEvents (gatewayFold turn) == map sseEventLine events
        && case gatewayTerminal turn of
          Just (Failed ProtocolFailure reason evidence) ->
            reason == "run.failed: boom"
              && evidenceRawOutput evidence == expectedRaw
          _ -> False

mutantDropRunFailed :: GatewayEventFn
mutantDropRunFailed turn event@(name, _) =
  let (next, emits) = gatewayTurnEvent turn event
   in if name == "run.failed"
        then (next {gatewayTerminal = gatewayTerminal turn}, emits)
        else (next, emits)

completedReplyWitness :: GatewayDoneFn -> Bool
completedReplyWitness doneFn =
  let events = [sseDeltaEvent "dra", sseCompletedEvent "reply", sseDoneEvent]
      (streaming, eventEmits) = gatewayTurnEvents gatewayTurnStart events
      (doneTurn, doneEmits) = doneFn streaming
      allEmits = eventEmits <> doneEmits
   in allEmits == [BackendOutput DeltaOutput "dra", BackendOutput ReplyOutput "reply"]
        && case gatewayTerminal doneTurn of
          Just (Completed _) -> True
          _ -> False

mutantDuplicateCompletedReply :: GatewayDoneFn
mutantDuplicateCompletedReply turn =
  let (next, emits) = gatewayDone turn
   in case gatewayTerminal turn of
        Just _ -> (next, emits)
        Nothing ->
          let fold0 = gatewayFold turn
              reply = fromMaybe (sseDeltas fold0) (sseCompleted fold0)
           in if T.null (T.strip reply)
                then (next, emits)
                else (next, emits <> [BackendOutput ReplyOutput reply])

eofWitness :: (GatewayTurn -> BackendOutcome) -> Bool
eofWitness eofFn =
  let (streaming, _) = gatewayTurnEvents gatewayTurnStart [sseDeltaEvent "partial"]
      expectedRaw = T.unlines [sseEventLine (sseDeltaEvent "partial")]
   in case eofFn streaming of
        Failed ProtocolFailure reason evidence ->
          reason == "stream ended before done"
            && evidenceRawOutput evidence == expectedRaw
            && evidenceStopReason evidence == Just "done"
        _ -> False

mutantEofAsEmpty :: GatewayTurn -> BackendOutcome
mutantEofAsEmpty turn = case gatewayEofOutcome turn of
  Failed _ _ evidence -> Failed EmptyReply "empty reply stream" evidence
  other -> other

orderWitness :: GatewayEventsFn -> Bool
orderWitness eventsFn =
  let events = [sseDeltaEvent "a", sseCompletedEvent "b"]
      (turn, emits) = eventsFn gatewayTurnStart events
   in emits == [BackendOutput DeltaOutput "a", BackendOutput ReplyOutput "b"]
        && sseRawEvents (gatewayFold turn) == map sseEventLine events
        && sseDeltas (gatewayFold turn) == "a"
        && sseCompleted (gatewayFold turn) == Just "b"

mutantReorderDeltaCompleted :: GatewayEventsFn
mutantReorderDeltaCompleted turn events = gatewayTurnEvents turn (reverse events)

mutationWitnesses :: Verbosity -> IO [Bool]
mutationWitnesses verbosity =
  sequence
    [ checkV verbosity "named mutation: dropping run.failed terminal fails the gateway failure witness" $
        runFailedWitness gatewayTurnEvent && not (runFailedWitness mutantDropRunFailed),
      checkV verbosity "named mutation: EOF as empty fails the gateway EOF ProtocolFailure witness" $
        eofWitness gatewayEofOutcome && not (eofWitness mutantEofAsEmpty),
      checkV verbosity "named mutation: duplicate completed reply fails the single-completed-reply witness" $
        completedReplyWitness gatewayDone && not (completedReplyWitness mutantDuplicateCompletedReply),
      checkV verbosity "named mutation: reordering delta/completed fails the gateway event order witness" $
        orderWitness gatewayTurnEvents && not (orderWitness mutantReorderDeltaCompleted)
    ]

-- * Scripted gateway legs

data GatewayScriptState = GatewayScriptState
  { gwScriptChunks :: [BS.ByteString],
    gwScriptStatus :: Int,
    gwScriptOpenError :: Maybe GatewayOpenError,
    gwScriptReadError :: Maybe Text,
    gwScriptReads :: [GatewayRead],
    gwScriptEmits :: [BackendOutput],
    gwScriptOpens :: Int,
    gwScriptCloses :: Int
  }

emptyGatewayScript :: [BS.ByteString] -> Int -> GatewayScriptState
emptyGatewayScript chunks status =
  GatewayScriptState
    { gwScriptChunks = chunks,
      gwScriptStatus = status,
      gwScriptOpenError = Nothing,
      gwScriptReadError = Nothing,
      gwScriptReads = [],
      gwScriptEmits = [],
      gwScriptOpens = 0,
      gwScriptCloses = 0
    }

newtype GatewayScript a = GatewayScript
  { runGatewayScript :: GatewayScriptState -> (a, GatewayScriptState)
  }

instance Functor GatewayScript where
  fmap f (GatewayScript run) = GatewayScript $ \state ->
    let (value, next) = run state in (f value, next)

instance Applicative GatewayScript where
  pure value = GatewayScript $ \state -> (value, state)
  GatewayScript runF <*> GatewayScript runA = GatewayScript $ \state ->
    let (f, next) = runF state
        (value, final) = runA next
     in (f value, final)

instance Monad GatewayScript where
  GatewayScript run >>= next = GatewayScript $ \state ->
    let (value, nextState) = run state
     in runGatewayScript (next value) nextState

gatewayScriptLegs :: GatewayLegs GatewayScript String
gatewayScriptLegs =
  GatewayLegs
    { gatewayEmit = \output ->
        GatewayScript $ \state ->
          ((), state {gwScriptEmits = gwScriptEmits state <> [output]}),
      gatewayOpen =
        GatewayScript $ \state ->
          let next = state {gwScriptOpens = gwScriptOpens state + 1}
           in case gwScriptOpenError state of
                Just err -> (Left err, next)
                Nothing -> (Right (GatewayStream (gwScriptStatus state) "stream-handle"), next),
      gatewayRead = \_ mode ->
        GatewayScript $ \state ->
          let reads' = gwScriptReads state <> [mode]
           in case gwScriptReadError state of
                Just err -> (Left err, state {gwScriptReads = reads'})
                Nothing ->
                  let (chunk, rest) = takeChunk (gwScriptChunks state)
                   in (Right chunk, state {gwScriptReads = reads', gwScriptChunks = rest}),
      gatewayClose = \_ ->
        GatewayScript $ \state ->
          ((), state {gwScriptCloses = gwScriptCloses state + 1})
    }
  where
    takeChunk [] = (BS.empty, [])
    takeChunk (chunk : rest) = (chunk, rest)

gatewayScriptLegsAlt :: GatewayLegs GatewayScript String
gatewayScriptLegsAlt =
  gatewayScriptLegs
    { gatewayOpen =
        GatewayScript $ \state ->
          (Right (GatewayStream 200 "alt-stream"), state {gwScriptOpens = gwScriptOpens state + 1})
    }

scriptedGatewayWitnesses :: Verbosity -> IO [Bool]
scriptedGatewayWitnesses verbosity = do
  let deltaChunk text = sseFrameChunk (sseDeltaEvent text)
      doneChunk = sseFrameChunk sseDoneEvent
      completedChunk text = sseFrameChunk (sseCompletedEvent text)
      failedChunk text = sseFrameChunk (sseFailedEvent text)
      completedState =
        emptyGatewayScript
          [ deltaChunk "hel",
            deltaChunk "lo" <> completedChunk "world",
            doneChunk
          ]
          200
      (completedOutcome, completedRecorded) =
        runGatewayScript (runGatewayWith gatewayScriptLegs) completedState
      completedRaw =
        T.unlines
          ( map
              sseEventLine
              [ sseDeltaEvent "hel",
                sseDeltaEvent "lo",
                sseCompletedEvent "world",
                sseDoneEvent
              ]
          )
      completedOk = case completedOutcome of
        Completed evidence ->
          evidenceRawOutput evidence == completedRaw
            && evidenceStopReason evidence == Just "done"
        _ -> False
      fallbackState =
        emptyGatewayScript [deltaChunk "a", deltaChunk "b", doneChunk] 200
      (fallbackOutcome, fallbackRecorded) =
        runGatewayScript (runGatewayWith gatewayScriptLegs) fallbackState
      fallbackOk = case fallbackOutcome of
        Completed evidence ->
          evidenceRawOutput evidence
            == T.unlines (map sseEventLine [sseDeltaEvent "a", sseDeltaEvent "b", sseDoneEvent])
        _ -> False
      failedState =
        emptyGatewayScript
          [ deltaChunk "a",
            failedChunk "boom" <> doneChunk
          ]
          200
      (failedOutcome, failedRecorded) =
        runGatewayScript (runGatewayWith gatewayScriptLegs) failedState
      failedOk = case failedOutcome of
        Failed ProtocolFailure reason evidence ->
          reason == "run.failed: boom"
            && evidenceRawOutput evidence
              == T.unlines (map sseEventLine [sseDeltaEvent "a", sseFailedEvent "boom"])
        _ -> False
      eofState = emptyGatewayScript [deltaChunk "partial"] 200
      (eofOutcome, eofRecorded) =
        runGatewayScript (runGatewayWith gatewayScriptLegs) eofState
      eofOk = case eofOutcome of
        Failed ProtocolFailure reason evidence ->
          reason == "stream ended before done"
            && evidenceRawOutput evidence == T.unlines [sseEventLine (sseDeltaEvent "partial")]
            && evidenceStopReason evidence == Just "done"
        _ -> False
      emptyReplyState = emptyGatewayScript [completedChunk "", doneChunk] 200
      (emptyReplyOutcome, emptyReplyRecorded) =
        runGatewayScript (runGatewayWith gatewayScriptLegs) emptyReplyState
      emptyReplyOk = case emptyReplyOutcome of
        Failed EmptyReply reason evidence ->
          reason == "empty reply stream"
            && evidenceRawOutput evidence
              == T.unlines (map sseEventLine [sseCompletedEvent "", sseDoneEvent])
        _ -> False
      non2xxState = emptyGatewayScript [BSC.pack "down"] 503
      (non2xxOutcome, non2xxRecorded) =
        runGatewayScript (runGatewayWith gatewayScriptLegs) non2xxState
      non2xxOk = case non2xxOutcome of
        Failed (HttpFailure 503) reason evidence ->
          reason == "HTTP 503" && evidenceRawOutput evidence == "down"
        _ -> False
      requestErrorState =
        (emptyGatewayScript [] 200) {gwScriptOpenError = Just (GatewayRequestError "bad url")}
      (requestErrorOutcome, requestErrorRecorded) =
        runGatewayScript (runGatewayWith gatewayScriptLegs) requestErrorState
      responseErrorState =
        (emptyGatewayScript [] 200) {gwScriptOpenError = Just (GatewayResponseError "connect failed")}
      (responseErrorOutcome, responseErrorRecorded) =
        runGatewayScript (runGatewayWith gatewayScriptLegs) responseErrorState
      readErrorState =
        (emptyGatewayScript [doneChunk] 200) {gwScriptReadError = Just "read failed"}
      (readErrorOutcome, readErrorRecorded) =
        runGatewayScript (runGatewayWith gatewayScriptLegs) readErrorState
      substituteState =
        emptyGatewayScript [deltaChunk "a", doneChunk] 500
      (canonicalSubOutcome, _) =
        runGatewayScript (runGatewayWith gatewayScriptLegs) substituteState
      (altSubOutcome, altSubRecorded) =
        runGatewayScript (runGatewayWith gatewayScriptLegsAlt) substituteState
      canonicalSubOk = case canonicalSubOutcome of
        Failed (HttpFailure 500) _ _ -> True
        _ -> False
      altSubOk = case altSubOutcome of
        Completed _ -> True
        _ -> False
      pureEvents =
        [ sseDeltaEvent "hel",
          sseDeltaEvent "lo",
          sseCompletedEvent "world",
          sseDoneEvent
        ]
      (pureStreaming, pureEventEmits) = gatewayTurnEvents gatewayTurnStart pureEvents
      (pureDoneTurn, pureDoneEmits) = gatewayDone pureStreaming
      wrapperOk =
        pureEventEmits <> pureDoneEmits == gwScriptEmits completedRecorded
          && gatewayTerminal pureDoneTurn == Just completedOutcome
          && runFailedWitness gatewayTurnEvent
          && not (runFailedWitness mutantDropRunFailed)
  sequence
    [ checkV verbosity "scripted gateway stream frames chunks, emits ordered delta/completed, closes response, and matches pure transitions" $
        completedOk
          && gwScriptEmits completedRecorded
            == [ BackendOutput DeltaOutput "hel",
                 BackendOutput DeltaOutput "lo",
                 BackendOutput ReplyOutput "world"
               ]
          && gwScriptOpens completedRecorded == 1
          && gwScriptCloses completedRecorded == 1
          && gwScriptReads completedRecorded
            == [GatewayReadChunk, GatewayReadChunk, GatewayReadChunk],
      checkV verbosity "scripted gateway delta-only done emits one fallback ReplyOutput" $
        fallbackOk
          && gwScriptEmits fallbackRecorded
            == [ BackendOutput DeltaOutput "a",
                 BackendOutput DeltaOutput "b",
                 BackendOutput ReplyOutput "ab"
               ]
          && gwScriptCloses fallbackRecorded == 1,
      checkV verbosity "scripted gateway run.failed terminal beats following done and keeps prior emits" $
        failedOk
          && gwScriptEmits failedRecorded == [BackendOutput DeltaOutput "a"]
          && gwScriptCloses failedRecorded == 1,
      checkV verbosity "scripted gateway EOF before done is ProtocolFailure, not empty reply" $
        eofOk
          && gwScriptEmits eofRecorded == [BackendOutput DeltaOutput "partial"]
          && gwScriptCloses eofRecorded == 1,
      checkV verbosity "scripted gateway empty completed reply is EmptyReply with no reply emit" $
        emptyReplyOk
          && null (gwScriptEmits emptyReplyRecorded)
          && gwScriptCloses emptyReplyRecorded == 1,
      checkV verbosity "scripted gateway non-2xx reads error body once, emits RawOutput, and fails HttpFailure" $
        non2xxOk
          && gwScriptEmits non2xxRecorded == [BackendOutput RawOutput "down"]
          && gwScriptReads non2xxRecorded == [GatewayReadErrorBody 4096]
          && gwScriptCloses non2xxRecorded == 1,
      checkV verbosity "scripted gateway open errors map request errors to Unavailable and response errors to ProcessFailure" $
        requestErrorOutcome == gatewayOpenOutcome (GatewayRequestError "bad url")
          && responseErrorOutcome == gatewayOpenOutcome (GatewayResponseError "connect failed")
          && gwScriptCloses requestErrorRecorded == 0
          && gwScriptCloses responseErrorRecorded == 0,
      checkV verbosity "scripted gateway read error is ProcessFailure with empty evidence and still closes" $
        readErrorOutcome == Failed ProcessFailure "read failed" emptyEvidence
          && gwScriptCloses readErrorRecorded == 1,
      checkV verbosity "scripted gateway legs are substitutable: alternate open leg changes status/outcome without rewriting caller" $
        canonicalSubOk
          && altSubOk
          && gwScriptEmits altSubRecorded
            == [ BackendOutput DeltaOutput "a",
                 BackendOutput ReplyOutput "a"
               ]
          && gwScriptCloses altSubRecorded == 1,
      checkV
        verbosity
        "wrapper refusal: pure gateway turn is the only outcome kernel; scripted runner shares it and bypass mutation fails named witness"
        wrapperOk
    ]

-- * Scripted direct HTTP legs

data HttpScriptState = HttpScriptState
  { httpScriptResponse :: Either Text (Int, BS.ByteString),
    httpScriptEmits :: [BackendOutput],
    httpScriptSends :: Int
  }

newtype HttpScript a = HttpScript
  { runHttpScript :: HttpScriptState -> (a, HttpScriptState)
  }

instance Functor HttpScript where
  fmap f (HttpScript run) = HttpScript $ \state ->
    let (value, next) = run state in (f value, next)

instance Applicative HttpScript where
  pure value = HttpScript $ \state -> (value, state)
  HttpScript runF <*> HttpScript runA = HttpScript $ \state ->
    let (f, next) = runF state
        (value, final) = runA next
     in (f value, final)

instance Monad HttpScript where
  HttpScript run >>= next = HttpScript $ \state ->
    let (value, nextState) = run state
     in runHttpScript (next value) nextState

httpScriptLegs :: HttpLegs HttpScript
httpScriptLegs =
  HttpLegs
    { httpSend =
        HttpScript $ \state ->
          (httpScriptResponse state, state {httpScriptSends = httpScriptSends state + 1}),
      httpEmit = \output ->
        HttpScript $ \state ->
          ((), state {httpScriptEmits = httpScriptEmits state <> [output]})
    }

httpScriptLegsAlt :: HttpLegs HttpScript
httpScriptLegsAlt =
  httpScriptLegs
    { httpSend =
        HttpScript $ \state ->
          ( Right (200, "{\"choices\":[{\"message\":{\"content\":\"alt\"}}]}"),
            state {httpScriptSends = httpScriptSends state + 1}
          )
    }

httpWitnesses :: Verbosity -> IO [Bool]
httpWitnesses verbosity = do
  let validText = "{\"choices\":[{\"message\":{\"content\":\"hello\"}}]}" :: Text
      emptyText = "{\"choices\":[{\"message\":{\"content\":\"\"}}]}" :: Text
      missingText = "{\"choices\":[]}" :: Text
      validBody = encodeUtf8 validText
      emptyBody = encodeUtf8 emptyText
      missingBody = encodeUtf8 missingText
      pureValid = classifyHttpResponse 200 validBody
      pureFailure = classifyHttpResponse 503 (BSC.pack "down")
      pureInvalid = classifyHttpResponse 200 (BSC.pack "{")
      pureMissing = classifyHttpResponse 200 missingBody
      pureEmpty = classifyHttpResponse 200 emptyBody
      runHttpScriptState state =
        runHttpScript (runHttpWith httpScriptLegs) state
      (validOutcome, validRecorded) =
        runHttpScriptState (HttpScriptState (Right (200, validBody)) [] 0)
      (failureOutcome, failureRecorded) =
        runHttpScriptState (HttpScriptState (Right (503, "down")) [] 0)
      (invalidOutcome, invalidRecorded) =
        runHttpScriptState (HttpScriptState (Right (200, "{")) [] 0)
      (missingOutcome, missingRecorded) =
        runHttpScriptState (HttpScriptState (Right (200, missingBody)) [] 0)
      (emptyOutcome, emptyRecorded) =
        runHttpScriptState (HttpScriptState (Right (200, emptyBody)) [] 0)
      (sendErrorOutcome, sendErrorRecorded) =
        runHttpScriptState (HttpScriptState (Left "network down") [] 0)
      (canonicalAltOutcome, _) =
        runHttpScriptState (HttpScriptState (Right (503, "down")) [] 0)
      (altOutcome, altRecorded) =
        runHttpScript (runHttpWith httpScriptLegsAlt) (HttpScriptState (Right (503, "down")) [] 0)
      invalidOk = case invalidOutcome of
        Failed DecodeFailure _ evidence -> evidenceRawOutput evidence == "{"
        _ -> False
      missingOk = case missingOutcome of
        Failed DecodeFailure reason _ -> reason == "missing choices[0].message.content"
        _ -> False
      altOk = case altOutcome of
        Completed evidence ->
          evidenceRawOutput evidence == "{\"choices\":[{\"message\":{\"content\":\"alt\"}}]}"
        _ -> False
  sequence
    [ checkV verbosity "pure HTTP classifier: 2xx JSON reply gives Completed evidence and one ReplyOutput" $
        httpOutcome pureValid == Completed (emptyEvidence {evidenceRawOutput = validText})
          && httpOutputs pureValid == [BackendOutput ReplyOutput "hello"]
          && httpEvidence pureValid == emptyEvidence {evidenceRawOutput = validText},
      checkV verbosity "pure HTTP classifier: non-2xx gives HttpFailure evidence and one RawOutput" $
        httpOutcome pureFailure
          == Failed (HttpFailure 503) "HTTP 503" (emptyEvidence {evidenceRawOutput = "down"})
          && httpOutputs pureFailure == [BackendOutput RawOutput "down"]
          && httpOutcome (httpFailure 503 (BSC.pack "down")) == httpOutcome pureFailure,
      checkV verbosity "pure HTTP classifier: invalid JSON, missing content, and empty reply keep evidence with no/empty outputs" $
        case (httpOutcome pureInvalid, httpOutcome pureMissing, httpOutcome pureEmpty) of
          (Failed DecodeFailure _ invalidEvidence, Failed DecodeFailure reason missingEvidence, Completed emptyEvidence') ->
            evidenceRawOutput invalidEvidence == "{"
              && reason == "missing choices[0].message.content"
              && evidenceRawOutput missingEvidence == missingText
              && evidenceRawOutput emptyEvidence' == emptyText
              && httpOutputs pureInvalid == []
              && httpOutputs pureMissing == []
              && httpOutputs pureEmpty == []
          _ -> False,
      checkV verbosity "scripted HTTP runner shares the pure classifier for 2xx, non-2xx, decode, missing, empty, and transport failures" $
        validOutcome == httpOutcome pureValid
          && httpScriptEmits validRecorded == httpOutputs pureValid
          && httpScriptSends validRecorded == 1
          && failureOutcome == httpOutcome pureFailure
          && httpScriptEmits failureRecorded == httpOutputs pureFailure
          && invalidOk
          && null (httpScriptEmits invalidRecorded)
          && missingOk
          && null (httpScriptEmits missingRecorded)
          && emptyOutcome == httpOutcome pureEmpty
          && null (httpScriptEmits emptyRecorded)
          && sendErrorOutcome == httpTransportFailure "network down"
          && sendErrorOutcome == Failed ProcessFailure "network down" emptyEvidence
          && null (httpScriptEmits sendErrorRecorded),
      checkV verbosity "scripted HTTP legs are substitutable: alternate send leg changes outcome without rewriting caller" $
        canonicalAltOutcome == httpOutcome pureFailure
          && altOk
          && httpScriptEmits altRecorded == [BackendOutput ReplyOutput "alt"]
          && httpScriptSends altRecorded == 1,
      checkV verbosity "wrapper refusal: HTTP runner classifies only via pure classifyHttpResponse and scripted outputs match it" $
        httpOutcome (classifyHttpResponse 200 validBody) == httpOutcome pureValid
          && httpOutputs (classifyHttpResponse 200 validBody) == httpScriptEmits validRecorded
    ]
