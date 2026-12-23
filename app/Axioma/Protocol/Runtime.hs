{-# LANGUAGE OverloadedStrings #-}

module Axioma.Protocol.Runtime
  ( runtimeTopic,
  )
where

import Axioma.Run (check)
import Axioma.Test (tempRoot)
import Bus.Log (BPost', BusPost, OBusPost, Stamper, deliversTo, fromCommitted, loadLog, readFileStrict, readLogStrict, stamperGraph, stamperPosts)
import Bus.Post (Post (..), nextStamp, stamp, unStamped)
import Bus.State (BoardState (..), defaultBoardState, loadBoardState, readCursorAll, readTransaction, saveBoardState)
import Circuit.Category (K (..))
import Circuit.Channel (Channel (..), Step (..))
import Control.Concurrent (newChan, readChan, writeChan)
import Control.Concurrent.Async (link, withAsync)
import Control.Exception (bracket)
import Data.Functor.Identity (Identity, runIdentity)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.Map qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Time (UTCTime (..), fromGregorian, getCurrentTime)
import FreeAgent.Backend (BackendAgent, BackendEvent (..), BackendEvidence (..), BackendOutcome (..), BackendOutput (..), BackendSession (..), FailureKind (..), OutputChannel (..), SendError (..), closeSession, commandBackend, openBackend)
import FreeAgent.Bus.File (Flow (..))
import FreeAgent.Bus.Log (commitPost, commitPosts)
import FreeAgent.Protocol.Conversion
  ( AttemptStatus (..),
    TerminalKind (..),
    attemptStarted,
    attemptStatus,
    busConversion,
    convertEvent,
    derivedReplies,
    entryPosts,
    withReplies,
  )
import FreeAgent.Protocol.Pipeline
  ( Batch (..),
    BatchSelection (..),
    Pipeline (..),
    Settlement (..),
    TurnAgents (..),
    TurnError (..),
    TurnInput (..),
    TurnResult (..),
    pureAgents,
    runPureTurn,
    runTurn,
    selectBatch,
    turnChannel,
  )
import FreeAgent.Protocol.Refresh (RefreshPolicy (..), RefreshRequest (..), RefreshState (..), initialRefreshState, rebootHandoff)
import FreeAgent.Protocol.Runtime
  ( AfterTurn (..),
    RebootConfig (..),
    RefreshDecision (..),
    RefreshHandoffPlan (..),
    RuntimeAgents (..),
    RuntimeError (..),
    RuntimeLegs (..),
    RuntimeState (..),
    Seat (..),
    SeatChannel (..),
    acquireSeatResource,
    applyRefreshHandoff,
    checkpointResult,
    closeSeatChannel,
    initialRuntimeState,
    openSeatChannel,
    refreshDecision,
    releaseSeatResource,
    retireRuntime,
    runRefreshedSeat,
    runSeat,
    seatChannelClosed,
  )
import FreeAgent.SeatState (SeatState (..), defaultSeatState)
import GHC.IO.Handle (hDuplicate, hDuplicateTo)
import System.Directory (doesFileExist, removePathForcibly)
import System.FilePath ((</>))
import System.IO (IOMode (WriteMode), hClose, hFlush, hSetEncoding, stderr, utf8, withFile)
import System.Timeout (timeout)

data ScriptedSession = ScriptedSession
  { scriptedPrompts :: [T.Text],
    scriptedEvents :: [BackendEvent]
  }
  deriving (Eq, Show)

scriptedAgent :: BackendAgent (->) ScriptedSession
scriptedAgent =
  Channel
    ( \(session, prompt) ->
        case scriptedEvents session of
          [] -> Left SendClosed
          _ -> Right session {scriptedPrompts = scriptedPrompts session <> [prompt]}
    )
    ( \session ->
        case scriptedEvents session of
          [] -> (session, Settled (Unavailable "script exhausted"))
          event : rest -> (session {scriptedEvents = rest}, event)
    )

scriptedAgentIO :: BackendAgent (K IO) ScriptedSession
scriptedAgentIO =
  Channel
    (K (pure . commit scriptedAgent))
    (K (pure . emit scriptedAgent))

emptyStamper :: Stamper UTCTime
emptyStamper = either (error . show) id (fromCommitted ([] :: [(UTCTime, BusPost)]))

scriptedRuntimeLegs :: RuntimeLegs Identity String
scriptedRuntimeLegs =
  RuntimeLegs
    { runtimeLegMarker = const (pure False),
      runtimeLegPid = pure (fromIntegral (4242 :: Int)),
      runtimeLegAcquireSeat = \_ _ _ _ -> pure (Right (Right defaultSeatState)),
      runtimeLegReleaseSeat = \_ _ _ -> pure (Right ()),
      runtimeLegSetBusRoot = \_ _ -> pure (),
      runtimeLegOpenSession = const (pure "scripted-session"),
      runtimeLegCloseSession = const (pure ()),
      runtimeLegLoadLog = const (pure emptyStamper),
      runtimeLegCheckpoint = const (pure (Right ())),
      runtimeLegSeatCheckpoint = \_ _ -> pure (Right ()),
      runtimeLegMeter = pure (Right 150000),
      runtimeLegArchive = \_ _ _ _ -> pure "archive facts",
      runtimeLegHandoff = \_ stamper _ -> pure stamper
    }

recordingRuntimeLegs :: IORef [String] -> RuntimeLegs IO String
recordingRuntimeLegs orderRef =
  RuntimeLegs
    { runtimeLegMarker = const (pure False),
      runtimeLegPid = pure (fromIntegral (4242 :: Int)),
      runtimeLegAcquireSeat = \_ _ _ _ -> pure (Right (Right defaultSeatState)),
      runtimeLegReleaseSeat = \_ _ _ -> pure (Right ()),
      runtimeLegSetBusRoot = \_ _ -> pure (),
      runtimeLegOpenSession = const (pure "recorded-session"),
      runtimeLegCloseSession = const (pure ()),
      runtimeLegLoadLog = \_ -> modifyIORef' orderRef (<> ["load"]) >> pure emptyStamper,
      runtimeLegCheckpoint = const (pure (Right ())),
      runtimeLegSeatCheckpoint = \_ _ -> pure (Right ()),
      runtimeLegMeter = pure (Right 150000),
      runtimeLegArchive = \_ _ _ _ -> modifyIORef' orderRef (<> ["archive"]) >> pure "archive facts",
      runtimeLegHandoff = \_ stamper _ -> modifyIORef' orderRef (<> ["handoff"]) >> pure stamper
    }

greenAgent :: BackendAgent (->) Bool
greenAgent =
  Channel
    (\(emitted, _) -> Right emitted)
    ( \emitted ->
        if emitted
          then (True, Settled (Completed (BackendEvidence Nothing Nothing "" Nothing Nothing Nothing)))
          else (True, Output (BackendOutput ReplyOutput "🟢"))
    )

attemptTerminalKind :: AttemptStatus -> Maybe TerminalKind
attemptTerminalKind = \case
  AttemptTerminal kind _ -> Just kind
  _ -> Nothing

commitOne :: FilePath -> Stamper UTCTime -> OBusPost -> IO (Stamper UTCTime, BPost')
commitOne root state open = runK (step (commitPost root)) (state, open)

runtimeTopic :: IO [Bool]
runtimeTopic = do
  let conversion = busConversion "seat" [0, 1, 0]
      firstPost = Post ["alice"] ["seat"] (Just 0) [] "one" :: BusPost
      secondPost = Post ["bob", "carol"] ["seat", "alice"] (Just 1) [0] "two" :: BusPost
      channels = [ReplyOutput, ThoughtOutput, ToolOutput, DeltaOutput, UsageOutput, StdoutOutput, StderrOutput, RawOutput]
      topics = ["reply", "thought", "tool", "delta", "usage", "stdout", "stderr", "raw"]
      evidence = BackendEvidence Nothing Nothing "" Nothing Nothing Nothing
      outcome = Completed evidence
      rawWitness = "quote \" slash \\ newline\nλ {\"json\":true}\n"
      rawOutcome = Completed (evidence {evidenceRawOutput = rawWitness, evidenceUsage = Just "tokens λ\n\"usage\""})
      outcomes =
        [ outcome,
          Detached "lost" evidence,
          Cancelled evidence,
          Failed SpawnFailure "bad" evidence,
          Stale "old" evidence,
          Exhausted "full" evidence,
          Interrupted "stop" evidence,
          Ceiling "loop" evidence,
          Unavailable "offline"
        ]
      outcomeTopics = ["completed", "detached", "cancelled", "failed", "stale", "exhausted", "interrupted", "ceiling", "unavailable"]
      outcomePayloads = ["", "lost", "", "SpawnFailure: bad", "old", "full", "stop", "loop", "offline"]
  promptCheck <-
    check "bus conversion renders the ordinary multi-post prompt" $
      commit conversion ((), [firstPost, secondPost])
        == "[post 0] alice: one\n\n[post 1] bob,carol: two"
  metadataCheck <-
    check "entryPosts drops metadata only from the backend path" $
      entryPosts ([("first metadata", firstPost), ("second metadata", secondPost)] :: [(T.Text, BusPost)]) == [firstPost, secondPost]
  outputCheck <-
    check "every output channel retains its topic, native content, and stable input edges" $
      all
        (\(channel, topic) -> emit conversion (Output (BackendOutput channel "text")) == (Nothing, [unStamped ["seat"] [topic] [0, 1] "text"]))
        (zip channels topics)
  settledCheck <-
    check "terminal posts keep exact small diagnostics and discard backend evidence" $
      all
        (\(terminal, topic, payload) -> emit conversion (Settled terminal) == (Just terminal, [unStamped ["seat"] [topic] [0, 1] payload]))
        (zip3 outcomes outcomeTopics outcomePayloads)
  let hugeOutcome = case rawOutcome of
        Completed rawEvidence -> Completed (rawEvidence {evidenceRawOutput = T.replicate 100000 rawWitness})
        _ -> outcome
      repeatedTerminal = concatMap (convertEvent "seat" [0, 1] . Settled) (replicate 8 hugeOutcome)
  boundedTerminalCheck <-
    check "repeated completed conversion stays empty as raw evidence grows" $
      length repeatedTerminal == 8
        && all (\(Post _ eventTopics _ _ payload) -> eventTopics == ["completed"] && T.null payload) repeatedTerminal
        && not (T.isInfixOf rawWitness (T.concat [payload | Post _ _ _ _ payload <- repeatedTerminal]))
        && not (T.isInfixOf "BackendEvidence" (T.concat [payload | Post _ _ _ _ payload <- repeatedTerminal]))
        && not (T.isInfixOf "evidenceRawOutput" (T.concat [payload | Post _ _ _ _ payload <- repeatedTerminal]))
  startCheck <-
    check "attempt-start evidence has no invented payload and shares deduplicated input ancestry" $
      attemptStarted "seat" [0, 1, 0] == unStamped ["seat"] ["started"] [0, 1] ""
  routingCheck <-
    check "thought and usage posts are delivered only through their explicit topics" $
      case ( convertEvent "seat" [0] (Output (BackendOutput ThoughtOutput "note")),
             convertEvent "seat" [0] (Output (BackendOutput UsageOutput "tokens"))
           ) of
        ([thought], [usage]) ->
          let committedThought = stamp 8 thought
              committedUsage = stamp 9 usage
           in deliversTo committedThought ["thought"]
                && not (deliversTo committedThought ["seat"])
                && not (deliversTo committedThought ["usage"])
                && deliversTo committedUsage ["usage"]
                && not (deliversTo committedUsage ["thought"])
        _ -> False
  nativeTextCheck <-
    check "event conversion does not trim or summarise native text" $
      convertEvent "seat" [0] (Output (BackendOutput ThoughtOutput " \nλ\n  indented\n\n"))
        == [unStamped ["seat"] ["thought"] [0] " \nλ\n  indented\n\n"]
  let native =
        concatMap
          (convertEvent "seat" [0, 1, 0])
          [ Output (BackendOutput ReplyOutput "hel"),
            Output (BackendOutput ReplyOutput "lo"),
            Output (BackendOutput ThoughtOutput "pause"),
            Output (BackendOutput ReplyOutput "next"),
            Settled outcome
          ]
      derived = derivedReplies native
  assemblyCheck <-
    check "reply assembly concatenates contiguous runs exactly, preserves native events, and addresses only the observation topic" $
      derived
        == [ unStamped ["seat"] ["assembled"] [0, 1] "hello",
             unStamped ["seat"] ["assembled"] [0, 1] "next"
           ]
        && all (\(Post _ dests _ _ _) -> dests == ["assembled"]) derived
        && withReplies native == native <> derived
  let placed = zipWith stamp [20 ..]
      started = attemptStarted "seat" [0, 1, 0]
      silent = placed [started]
      active = placed [started, unStamped ["seat"] ["thought"] [0, 1] "note"]
      completed = placed (started : native)
      completedWithReplies = placed (withReplies (started : native))
      failedEvents =
        started
          : concatMap
            (convertEvent "seat" [0, 1])
            [Output (BackendOutput ReplyOutput "partial"), Settled (Failed ProcessFailure "bad" evidence)]
      failed = placed failedEvents
      failedWithReplies = placed (withReplies failedEvents)
      detached = placed (started : convertEvent "seat" [0, 1] (Settled (Detached "lost" evidence)))
  statusCheck <-
    check "status distinguishes unstarted, active, detached, completed, and failed attempts" $
      attemptStatus "seat" [0, 1] [] == AttemptUnstarted
        && attemptStatus "seat" [0, 1] (placed [attemptStarted "seat" [0]]) == AttemptUnstarted
        && attemptStatus "seat" [0, 1] silent == AttemptActive Nothing
        && case attemptStatus "seat" [0, 1] detached of
          AttemptDetached p -> to p == ["detached"] && post p == "lost"
          _ -> False
        && case attemptStatus "seat" [0, 1] active of
          AttemptActive (Just p) -> post p == "note" && to p == ["thought"] && edge p == [0, 1]
          _ -> False
        && case attemptStatus "seat" [0, 1] completed of
          AttemptTerminal CompletedTerminal p -> to p == ["completed"]
          _ -> False
        && case attemptStatus "seat" [0, 1] failed of
          AttemptTerminal FailedTerminal p -> to p == ["failed"]
          _ -> False
  statusProjectionCheck <-
    check "attempt status ignores assembled replies and reads native input-linked outcomes" $
      attemptStatus "seat" [0, 1] completedWithReplies == attemptStatus "seat" [0, 1] completed
        && attemptTerminalKind (attemptStatus "seat" [0, 1] completedWithReplies) == Just CompletedTerminal
        && attemptTerminalKind (attemptStatus "seat" [0, 1] (placed [last native])) == Just CompletedTerminal
        && attemptStatus "seat" [0, 1] failedWithReplies == attemptStatus "seat" [0, 1] failed
        && attemptTerminalKind (attemptStatus "seat" [0, 1] (placed [last failedEvents])) == Just FailedTerminal
  retryStatusCheck <-
    check "a later accepted attempt supersedes an older terminal verdict" $
      attemptStatus "seat" [0, 1] (completed <> silent) == AttemptActive Nothing

  let thirdPost = Post ["carol"] ["seat"] (Just 2) [] "three"
      selfPost = Post ["seat"] ["seat"] (Just 3) [] "self"
      selectionPosts = [("first", firstPost), ("third", thirdPost), ("self", selfPost)] :: [(T.Text, BusPost)]
      selectionState = defaultBoardState
      occupiedState = defaultBoardState {boardCursors = Map.singleton "seat" 7}
  selectionCheck <-
    check "batch selection excludes self-posts and advances past the examined tail" $
      step (selectBatch "seat") (selectionState, selectionPosts)
        == (selectionState, DeliverBatch (Batch [("first", firstPost), ("third", thirdPost)] 4))
  skipCheck <-
    check "batch selection skips self-only mail without rewinding an occupied cursor" $
      step (selectBatch "seat") (occupiedState, [("self", selfPost)] :: [(T.Text, BusPost)])
        == (occupiedState, SkipBatch 7)

  let seedPost = Post ["probe"] ["seat"] (Just 0) [] "question" :: BusPost
      seedEntries = [("seed", seedPost)] :: [(T.Text, BusPost)]
      seedLog = either (error . show) id (fromCommitted seedEntries)
      session =
        ScriptedSession
          []
          [ Output (BackendOutput ReplyOutput "answer"),
            Output (BackendOutput ThoughtOutput "note"),
            Settled outcome
          ]
      input = TurnInput "seat" [fromMaybe 0 (node seedPost)] 1 (commit conversion ((), entryPosts seedEntries)) AutomaticSession
      turnAgents = pureAgents "generated" scriptedAgent
      initialPipeline = Pipeline seedLog defaultBoardState session
      pureResult = runPureTurn input turnAgents initialPipeline
      channel = turnChannel turnAgents
      channelResult = do
        acceptedStart <- runK (commit channel) (Pipeline seedLog defaultBoardState session, input)
        finished <- runK (emit channel) acceptedStart
        pure (acceptedStart, finished)
  pipelineCheck <-
    check "a pure backend pipeline records prompts and appends ordered posts with metadata" $
      case pureResult of
        Right (Pipeline stored bus finished, Right (TurnResult observed SettlementCompleted (Just ()))) ->
          observed == outcome
            && map (node . snd) (stamperPosts stored) == map Just [0, 1, 2, 3, 4, 5]
            && map (post . snd) (stamperPosts stored) == ["question", "", "answer", "note", "", "answer"]
            && map (to . snd) (stamperPosts stored) == [["seat"], ["started"], ["reply"], ["thought"], ["completed"], ["assembled"]]
            && map (edge . snd) (drop 1 (stamperPosts stored)) == replicate 5 [0]
            && map fst (stamperPosts stored) == ["seed", "generated", "generated", "generated", "generated", "generated"]
            && scriptedPrompts finished == ["[post 0] probe: question"]
            && scriptedEvents finished == []
            && readCursorAll bus "seat" == 1
            && readTransaction bus "seat" == Just 1
        _ -> False
  channelCheck <-
    check "turn channel legs compose through their diagonal state" $
      case channelResult of
        Right ((accepted, Right returnedInput), ((finished, Right _), result)) ->
          returnedInput == input
            && pipelineBus accepted == defaultBoardState
            && Right (finished, result) == pureResult
        _ -> False
  agentEdgesCheck <-
    check "turn observation and finishing agents run independently" $
      runK (step (turnObserve turnAgents)) ((), outcome) == Right ((), ())
        && runK (step (turnFinish turnAgents)) (initialPipeline, (outcome, SettlementCompleted))
          == Right (initialPipeline, (Just (), []))
  let expectedEntries =
        [ ("seed", seedPost),
          ("green", Post ["seat"] ["started"] (Just 1) [0] ""),
          ("green", Post ["seat"] ["reply"] (Just 2) [0] "🟢"),
          ("green", Post ["seat"] ["completed"] (Just 3) [0] ""),
          ("green", Post ["seat"] ["assembled"] (Just 4) [0] "🟢")
        ]
      expectedBus =
        defaultBoardState
          { boardCursors = Map.singleton "seat" 1,
            boardTransactions = Map.singleton "seat" 1
          }
      greenResult = runPureTurn input (pureAgents "green" greenAgent) (Pipeline seedLog defaultBoardState False)
  pureSmokeCheck <-
    check "a const green backend produces the complete expected pure log and BoardState" $
      case greenResult of
        Right (Pipeline stored bus emitted, Right (TurnResult observed SettlementCompleted (Just ()))) ->
          stamperPosts stored == expectedEntries
            && bus == expectedBus
            && observed == outcome
            && emitted
        _ -> False
  fanoutCheck <-
    check "five scripted seats emitting idle replies produce only observation topics and no seat-addressed mail" $
      let fanoutSeats = ["swarm0", "swarm1", "swarm2", "swarm3", "swarm4"]
          fanoutSeed = Post ["deep"] ("assembled" : fanoutSeats) (Just 0) [] "findings" :: BusPost
          fanoutEntries = [("seed", fanoutSeed)] :: [(T.Text, BusPost)]
          fanoutLog = either (error . show) id (fromCommitted fanoutEntries)
          idleRun name (logState, count) =
            case runPureTurn (TurnInput name [0] 1 "idle" AutomaticSession) (pureAgents "green" greenAgent) (Pipeline logState defaultBoardState False) of
              Right (Pipeline nextLog _ _, Right (TurnResult _ SettlementCompleted _)) -> (nextLog, count + 1 :: Int)
              _ -> (logState, count)
          (fanoutFinal, invocations) = foldl (\acc name -> idleRun name acc) (fanoutLog, 0) fanoutSeats
          fanoutPosts = map snd (stamperPosts fanoutFinal)
          newPosts = drop 1 fanoutPosts
          seatAddressed = [p | p <- newPosts, any (`elem` ("deep" : fanoutSeats)) (to p)]
       in invocations == length fanoutSeats
            && length newPosts == 4 * length fanoutSeats
            && null seatAddressed
            && all (\p -> to p `elem` [["started"], ["reply"], ["completed"], ["assembled"]]) newPosts
  refusalCheck <-
    check "a pure refused send leaves the batch unsettled" $
      case runPureTurn input (pureAgents "generated" scriptedAgent) (Pipeline seedLog defaultBoardState (ScriptedSession [] [])) of
        Right (Pipeline _ bus _, Left (TurnRefused SendClosed)) ->
          readCursorAll bus "seat" == 0
            && readTransaction bus "seat" == Nothing
        _ -> False
  let settlementCases =
        [ (Cancelled evidence, SettlementCancelled),
          (Detached "lost" evidence, SettlementDetached "lost"),
          (Stale "old" evidence, SettlementRetry "old"),
          (Failed SpawnFailure "bad" evidence, SettlementFailed "SpawnFailure: bad"),
          (Ceiling "loop" evidence, SettlementTerminal "tool-iteration ceiling" "loop"),
          (Exhausted "full" evidence, SettlementTerminal "context exhaustion" "full"),
          (Interrupted "stop" evidence, SettlementInterrupted "stop"),
          (Unavailable "offline", SettlementUnavailable "offline")
        ]
      checkSettlement (terminal, expected) =
        case runPureTurn input (pureAgents "generated" scriptedAgent) (Pipeline seedLog defaultBoardState (ScriptedSession [] [Settled terminal])) of
          Right (Pipeline _ bus _, Right (TurnResult _ actual _)) ->
            actual == expected
              && readCursorAll bus "seat" == 1
              && readTransaction bus "seat" == Just 1
          _ -> False
  settlementCheck <-
    check "all terminal outcomes share classification and settle the batch" $
      all checkSettlement settlementCases

  equivalenceRoot <- tempRoot "free-agent-pipeline-equivalence"
  TIO.writeFile (equivalenceRoot </> "log.jsonl") ""
  emptyEquivalence <- loadLog equivalenceRoot
  (initialEquivalence, _) <- commitOne equivalenceRoot emptyEquivalence (unStamped ["probe"] ["seat"] [] "question")
  let ioAgents =
        TurnAgents
          { turnBackend = scriptedAgentIO,
            turnPublish = commitPosts equivalenceRoot,
            turnObserve = Step $ K $ \((), _) -> pure ((), ()),
            turnFinish = Step $ K $ \(state, (_, settlement)) ->
              pure (state, (if settlement == SettlementCompleted then Just () else Nothing, []))
          }
  (Pipeline _ ioBus ioSession, ioResult) <-
    runTurn input ioAgents (Pipeline initialEquivalence defaultBoardState session)
  storedEquivalence <- readLogStrict (equivalenceRoot </> "log.jsonl")
  equivalenceCheck <-
    check "pure and JSONL agent interpretations observe the same canonical turn" $
      case (pureResult, ioResult) of
        (Right (Pipeline stored pureBus pureSession, Right pureCompleted), Right ioCompleted) ->
          pureCompleted == ioCompleted
            && map snd (stamperPosts stored) == map snd storedEquivalence
            && pureBus == ioBus
            && scriptedPrompts pureSession == scriptedPrompts ioSession
            && scriptedEvents pureSession == scriptedEvents ioSession
        _ -> False
  removePathForcibly equivalenceRoot

  putStrLn "runtime error boundary"
  root <- tempRoot "free-agent-runtime-error"
  let agents =
        RuntimeAgents
          { runtimeCheckpoint =
              Step (K (\((), _) -> ((),) <$> ioError (userError "checkpoint called before startup"))),
            runtimeReport =
              Channel
                (K (\((), _) -> ioError (userError "report called before startup")))
                (K (\() -> pure ((), ())))
          }
      seat = Seat "seat" ["seat"] root root
      backend = commandBackend "/bin/echo" []
      agent = Channel (K (\_ -> pure "")) (K (const (pure (CarryOn, []))))
  (result, errorOutput) <- captureStderr root (runSeat agents (Left "bad snapshot") seat backend agent)
  verdict <-
    check "a load failure is an Either with no library stderr" $
      result == Left (RuntimeLoadError "bad snapshot") && T.null errorOutput
  removePathForcibly root
  deliveryRoot <- tempRoot "free-agent-runtime-delivery"
  TIO.writeFile (deliveryRoot </> "log.jsonl") ""
  checkpoints <- newChan
  let deliveryAgents =
        RuntimeAgents
          { runtimeCheckpoint =
              Step
                ( K $ \((), bus) -> do
                    saved <- saveBoardState deliveryRoot bus
                    writeChan checkpoints bus
                    pure ((), saved)
                ),
            runtimeReport =
              Channel
                (K (\((), _) -> pure ()))
                (K (\() -> pure ((), ())))
          }
      deliverySeat = Seat "seat" ["seat"] deliveryRoot deliveryRoot
      deliveryBackend = commandBackend "/bin/echo" []
      deliveryAgent =
        Channel
          (K (\(_, posts) -> pure (T.intercalate "\n" (map post posts))))
          (K (const (pure (CarryOn, []))))
      awaitCursor wanted = do
        bus <- readChan checkpoints
        if readCursorAll bus "seat" == wanted then pure bus else awaitCursor wanted
      runDelivery = runRefreshedSeat deliveryAgents (Right (defaultBoardState, defaultSeatState)) (RebootConfig (deliveryRoot </> "unused.sid")) deliverySeat deliveryBackend deliveryAgent
  observed <- timeout 5_000_000 $ withAsync runDelivery $ \running -> do
    link running
    _ <- awaitCursor 0
    initialDelivery <- loadLog deliveryRoot
    (nextDelivery, (_, firstInput)) <- commitOne deliveryRoot initialDelivery (unStamped ["probe"] ["seat"] [] "one")
    let firstCursor = maybe 0 succ (node firstInput)
    first <- awaitCursor firstCursor
    (secondDelivery, (_, secondInput)) <- commitOne deliveryRoot nextDelivery (unStamped ["probe"] ["seat"] [] "two")
    let secondCursor = maybe 0 succ (node secondInput)
    second <- awaitCursor secondCursor
    (handoffLog, ()) <- runK (step (commitPosts deliveryRoot)) (secondDelivery, rebootHandoff "seat" (Just "resume") Nothing "archive facts")
    let thirdCursor = nextStamp (stamperGraph handoffLog)
    third <- awaitCursor thirdCursor
    stored <- readLogStrict (deliveryRoot </> "log.jsonl")
    transcriptExists <- doesFileExist (deliveryRoot </> ".transcripts" </> "seat.jsonl")
    pure (first, second, third, stored, transcriptExists, firstCursor, secondCursor, thirdCursor)
  deliveryVerdict <-
    check "refreshed command seat settles consecutive turns without production transcript artifacts" $
      case observed of
        Just (first, second, third, stored, transcriptExists, firstCursor, secondCursor, thirdCursor) ->
          let posts = map snd stored
           in readTransaction first "seat" == Just firstCursor
                && readTransaction second "seat" == Just secondCursor
                && readTransaction third "seat" == Just thirdCursor
                && map to posts
                  == [ ["seat"],
                       ["started"],
                       ["reply"],
                       ["completed"],
                       ["assembled"],
                       ["seat"],
                       ["started"],
                       ["reply"],
                       ["completed"],
                       ["assembled"],
                       ["seat"],
                       ["started"],
                       ["reply"],
                       ["completed"],
                       ["assembled"]
                     ]
                && [post p | p <- posts, to p `elem` [["reply"], ["assembled"]]] == ["one", "one", "two", "two", "resume", "resume"]
                && not transcriptExists
                && not (T.isInfixOf "Completed (BackendEvidence" (T.concat (map post posts)))
        Nothing -> False
  removePathForcibly deliveryRoot

  restartRoot <- tempRoot "free-agent-runtime-restart"
  TIO.writeFile (restartRoot </> "log.jsonl") ""
  initialRestart <- loadLog restartRoot
  (restartNext, (_, restartInput)) <- commitOne restartRoot initialRestart (unStamped ["probe"] ["seat"] [] "already answered")
  (restartStarted, _) <- commitOne restartRoot restartNext (attemptStarted "seat" [fromMaybe 0 (node restartInput)])
  (restartCompleted, _) <- commitOne restartRoot restartStarted (unStamped ["seat"] ["completed"] [fromMaybe 0 (node restartInput)] "")
  _ <- commitOne restartRoot restartCompleted (unStamped ["seat"] [] [fromMaybe 0 (node restartInput)] "malformed derived addressing")
  let restartAgents =
        RuntimeAgents
          { runtimeCheckpoint = Step (K (\((), bus) -> ((),) <$> saveBoardState restartRoot bus)),
            runtimeReport =
              Channel
                (K (\((), _) -> pure ()))
                (K (\() -> pure ((), ())))
          }
      restartSeat = Seat "seat" ["seat"] restartRoot restartRoot
      invocationMarker = restartRoot </> "backend-invoked"
      restartBackend = commandBackend "/bin/sh" ["-c", "printf invoked > '" <> invocationMarker <> "'; printf should-not-run"]
      restartAgent =
        Channel
          (K (\(_, _) -> pure "unused prompt"))
          ( K $ \() -> do
              ended <- getCurrentTime
              pure (StopAfter (RefreshRequest ended 0 (RefreshPolicy 0 0 Nothing Nothing)), [])
          )
      restartBus = defaultBoardState {boardCursors = Map.singleton "seat" 0}
  _ <- timeout 5_000_000 (runSeat restartAgents (Right (restartBus, defaultSeatState)) restartSeat restartBackend restartAgent)
  invoked <- doesFileExist invocationMarker
  restartState <- loadBoardState restartRoot
  restartVerdict <-
    check "reselecting prior activity continues in a new round and settles without refusal" $
      invoked
        && case restartState of
          Right bus ->
            readCursorAll bus "seat" == 1
              && readTransaction bus "seat" == Just 1
          Left _ -> False
  removePathForcibly restartRoot

  putStrLn "runtime resource seam"
  let closedSeat = seatChannelClosed :: SeatChannel String
      openedSeat = openSeatChannel "session-handle" closedSeat
      (closedHandle, closedSeatAgain) = closeSeatChannel openedSeat
      (noneHandle, stillClosed) = closeSeatChannel closedSeat
      scriptedOpened = runIdentity (acquireSeatResource scriptedRuntimeLegs (commandBackend "/bin/echo" []))
      scriptedReleased = runIdentity (releaseSeatResource scriptedRuntimeLegs scriptedOpened)
      alternateLegs = scriptedRuntimeLegs {runtimeLegOpenSession = const (pure "other-handle")}
      alternateOpened = runIdentity (acquireSeatResource alternateLegs (commandBackend "/bin/echo" []))
      requestPolicyVal = RefreshPolicy 150000 400000 (Just "pre") (Just "post")
      now = UTCTime (fromGregorian 2026 1 1) 0
      refreshRequest = RefreshRequest now 150000 requestPolicyVal
      refreshState = RefreshState (Just (Right 150000)) (Just refreshRequest)
      nextBusState = defaultBoardState {boardCursors = Map.singleton "seat" 7}
      acceptedDecision = refreshDecision initialRefreshState (Just refreshRequest) (Just "note") nextBusState (Just refreshState)
      plannedState = refreshState {refreshPending = Nothing}
      acceptedPlan = RefreshHandoffPlan refreshRequest (Just "note") nextBusState plannedState
      rejectedDecision = refreshDecision initialRefreshState Nothing (Just "note") nextBusState (Just refreshState)
      handoffWitness decision = case decision of
        RefreshHandoff plan ->
          refreshHandoffRequest plan == refreshRequest
            && refreshHandoffNote plan == Just "note"
            && refreshHandoffBus plan == nextBusState
            && refreshPending (refreshHandoffState plan) == Nothing
        RefreshComplete -> False
      mutantSkipHandoff = RefreshComplete :: RefreshDecision
      mutantKeepPending = RefreshHandoff (acceptedPlan {refreshHandoffState = refreshState})
      pendingCleared decision = case decision of
        RefreshHandoff plan -> refreshPending (refreshHandoffState plan) == Nothing
        RefreshComplete -> False
      mutantArchiveBeforeAccepted = RefreshHandoff acceptedPlan
      rejectedOnly decision = decision == RefreshComplete
      scriptedHandoff = runIdentity (applyRefreshHandoff scriptedRuntimeLegs "/tmp/root" "seat" "/tmp/seat.sid" acceptedPlan)
  resourceSession <- bracket (openBackend (commandBackend "/bin/echo" [])) closeSession pure
  handoffOrder <- newIORef []
  _ <- applyRefreshHandoff (recordingRuntimeLegs handoffOrder) "/tmp/root" "seat" "/tmp/seat.sid" acceptedPlan
  observedHandoffOrder <- readIORef handoffOrder
  mutantOrder <- newIORef []
  let mutantLegs =
        (recordingRuntimeLegs mutantOrder)
          { runtimeLegHandoff = \_ stamper _ -> pure stamper
          }
  _ <- applyRefreshHandoff mutantLegs "/tmp/root" "seat" "/tmp/seat.sid" acceptedPlan
  mutantHandoffOrder <- readIORef mutantOrder
  let handoffOrderWitness order = order == ["archive", "load", "handoff"]
      baseState = initialRuntimeState Nothing defaultBoardState defaultSeatState emptyStamper resourceSession
      checkpointWitness f =
        runtimeError (f baseState (Left "checkpoint failed")) == Just (RuntimeCheckpointError "checkpoint failed")
          && runtimeFlow (f baseState (Left "checkpoint failed")) == Halt
      mutantSkipCheckpoint state _ = state
      resourceSeat = Seat "seat" ["seat"] "/tmp/seat" "/tmp/seat"
      retireWitness f = "seat" `Set.member` seatRetirements (runtimeSeatState (f resourceSeat baseState))
      mutantSkipRetire _ state = state
  resourceChecks <-
    sequence
      [ check "seat resource channel exposes Nothing -> Just handle -> Nothing" $
          seatChannelHandle closedSeat == Nothing
            && seatChannelHandle openedSeat == Just "session-handle"
            && closedHandle == Just "session-handle"
            && seatChannelHandle closedSeatAgain == Nothing
            && noneHandle == Nothing
            && seatChannelHandle stillClosed == Nothing,
        check "scripted resource legs open and release the same seat channel transition" $
          scriptedOpened == SeatChannel (Just "scripted-session")
            && seatChannelHandle scriptedReleased == Nothing
            && scriptedReleased == seatChannelClosed,
        check "effect legs are substitutable without rewriting the resource transition" $
          alternateOpened == SeatChannel (Just "other-handle"),
        check "accepted refresh decision carries request, note, bus, and clears refreshPending" $
          acceptedDecision == RefreshHandoff acceptedPlan
            && handoffWitness acceptedDecision
            && pendingCleared acceptedDecision
            && rejectedDecision == RefreshComplete
            && scriptedHandoff == acceptedPlan
            && handoffOrderWitness observedHandoffOrder,
        check "named mutation: skipping handoff fails the accepted refresh witness" $
          handoffWitness acceptedDecision && not (handoffWitness mutantSkipHandoff),
        check "named mutation: bypassing the handoff leg fails the ordered handoff witness" $
          handoffOrderWitness observedHandoffOrder && not (handoffOrderWitness mutantHandoffOrder),
        check "named mutation: dropping refreshPending clearing fails the accepted refresh witness" $
          pendingCleared acceptedDecision && not (pendingCleared mutantKeepPending),
        check "named mutation: archiving before an accepted request fails the no-request witness" $
          rejectedOnly rejectedDecision && not (rejectedOnly mutantArchiveBeforeAccepted),
        check "named mutation: skipping checkpoint fails the checkpoint failure witness" $
          checkpointWitness checkpointResult && not (checkpointWitness mutantSkipCheckpoint),
        check "named mutation: skipping retire fails the retirement bus witness" $
          retireWitness retireRuntime && not (retireWitness mutantSkipRetire)
      ]

  pure ([promptCheck, metadataCheck, outputCheck, settledCheck, boundedTerminalCheck, startCheck, routingCheck, nativeTextCheck, assemblyCheck, fanoutCheck, statusCheck, statusProjectionCheck, retryStatusCheck, selectionCheck, skipCheck, pipelineCheck, channelCheck, agentEdgesCheck, pureSmokeCheck, refusalCheck, settlementCheck, equivalenceCheck, verdict, deliveryVerdict, restartVerdict] <> resourceChecks)

captureStderr :: FilePath -> IO a -> IO (a, T.Text)
captureStderr root action = do
  hFlush stderr
  bracket (hDuplicate stderr) restore $ \_ -> do
    result <- withFile (root </> "stderr.out") WriteMode $ \handle -> do
      hSetEncoding handle utf8
      hDuplicateTo handle stderr
      result <- action
      hFlush stderr
      pure result
    output <- readFileStrict (root </> "stderr.out")
    pure (result, output)
  where
    restore saved = do
      hFlush stderr
      hDuplicateTo saved stderr
      hClose saved
