{-# LANGUAGE OverloadedStrings #-}

module Axioma.Protocol.Runtime
  ( runtimeTopic,
  )
where

import Axioma.Test (tempRoot)
import Circuit.Axioma.Test (Verbosity (..), checkV)
import Circuit.Category (K (..))
import Circuit.Channel (Channel (..), Step (..))
import Circuit.Post (OPost (..), Post (..), from, node, post, to)
import Circuit.Post.Bus (BusPost)
import Control.Concurrent (newChan, readChan, writeChan)
import Control.Concurrent.Async (link, withAsync)
import Control.Exception (bracket)
import Control.Monad (when)
import Data.Foldable (traverse_)
import Data.Map qualified as Map
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import FreeAgent.Backend (BackendAgent, BackendEvent (..), BackendEvidence (..), BackendOutcome (..), BackendOutput (..), BackendSession (..), FailureKind (..), OutputChannel (..), SendError (..), commandBackend)
import FreeAgent.Protocol.Bus (fromCommitted, stamperPosts)
import FreeAgent.Protocol.BusLog (commitShared, initialiseSharedLog, postLocal, readFileStrict, readLogStrict)
import FreeAgent.Protocol.BusSnapshot (saveBusState)
import FreeAgent.Protocol.BusState (BusState (..), RefreshPolicy (..), claimActiveBatch, defaultBusState, readActiveBatch, readCursorAll, readTransaction, writeRefreshPolicy)
import FreeAgent.Protocol.Conversion (busConversion, entryPosts)
import FreeAgent.Protocol.Pipeline
  ( Batch (..),
    BatchSelection (..),
    Pipeline (..),
    Settlement (..),
    TurnAdapter (..),
    TurnError (..),
    TurnInput (..),
    TurnResult (..),
    pureAdapter,
    runPureTurn,
    runTurn,
    selectBatch,
    turnChannel,
  )
import FreeAgent.Protocol.Refresh (rebootHandoff)
import FreeAgent.Protocol.Runtime
  ( AfterTurn (..),
    RebootConfig (..),
    RuntimeAgents (..),
    RuntimeError (..),
    Seat (..),
    runRefreshedSeat,
    runSeat,
  )
import GHC.IO.Handle (hDuplicate, hDuplicateTo)
import System.Directory (createDirectoryIfMissing, removePathForcibly)
import System.Environment (getEnv, setEnv)
import System.FilePath ((</>))
import System.IO (IOMode (WriteMode), hClose, hFlush, stderr, withFile)
import System.Posix.Files (setFileMode)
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

greenAgent :: BackendAgent (->) Bool
greenAgent =
  Channel
    (\(emitted, _) -> Right emitted)
    ( \emitted ->
        if emitted
          then (True, Settled (Completed (BackendEvidence Nothing Nothing "" Nothing Nothing Nothing)))
          else (True, Output (BackendOutput ReplyOutput "🟢"))
    )

runtimeTopic :: Verbosity -> IO [Bool]
runtimeTopic verbosity = do
  let conversion = busConversion "seat"
      firstPost = Post ["alice"] ["seat"] 0 [] "one" :: BusPost
      secondPost = Post ["bob", "carol"] ["seat"] 1 [0] "two"
      channels = [ReplyOutput, ThoughtOutput, DeltaOutput, UsageOutput, StdoutOutput, StderrOutput, RawOutput]
  promptCheck <-
    checkV verbosity "bus conversion renders the ordinary multi-post prompt" $
      commit conversion ((), [firstPost, secondPost])
        == "[post 0] alice: one\n\n[post 1] bob,carol: two"
  metadataCheck <-
    checkV verbosity "entryPosts drops metadata only from the backend path" $
      entryPosts ([("first metadata", firstPost), ("second metadata", secondPost)] :: [(T.Text, BusPost)]) == [firstPost, secondPost]
  outputCheck <-
    checkV verbosity "bus conversion publishes every backend output channel" $
      all
        (== (Nothing, [OPost ["seat"] [] [] "text"]))
        [emit conversion (Output (BackendOutput channel "text")) | channel <- channels]
  settledCheck <-
    checkV verbosity "bus conversion exposes a terminal outcome without a post" $
      emit conversion (Settled (Unavailable "offline")) == (Just (Unavailable "offline"), [])

  let thirdPost = Post ["carol"] ["seat"] 2 [] "three"
      selfPost = Post ["seat"] ["seat"] 3 [] "self"
      selectionPosts = [("first", firstPost), ("third", thirdPost), ("self", selfPost)] :: [(T.Text, BusPost)]
      selectionState = defaultBusState
      occupiedState = defaultBusState {busCursors = Map.singleton "seat" 7}
  selectionCheck <-
    checkV verbosity "batch selection excludes self-posts and advances past the examined tail" $
      step (selectBatch "seat") (selectionState, selectionPosts)
        == (selectionState, DeliverBatch (Batch [("first", firstPost), ("third", thirdPost)] 4))
  skipCheck <-
    checkV verbosity "batch selection skips self-only mail without rewinding an occupied cursor" $
      step (selectBatch "seat") (occupiedState, [("self", selfPost)] :: [(T.Text, BusPost)])
        == (occupiedState, SkipBatch 7)

  let outcome = Completed (BackendEvidence Nothing Nothing "" Nothing Nothing Nothing)
      seedPost = Post ["probe"] ["seat"] 0 [] "question" :: BusPost
      seedEntries = [("seed", seedPost)] :: [(T.Text, BusPost)]
      seedLog = either (error . show) id (fromCommitted seedEntries)
      session =
        ScriptedSession
          []
          [ Output (BackendOutput ReplyOutput "answer"),
            Output (BackendOutput ThoughtOutput "note"),
            Settled outcome
          ]
      input = TurnInput "seat" [node seedPost] 1 (commit conversion ((), entryPosts seedEntries)) AutomaticSession
      pureResult = runPureTurn input (pureAdapter "generated" scriptedAgent) (Pipeline seedLog defaultBusState session)
      channel = turnChannel (pureAdapter "generated" scriptedAgent)
      channelResult = do
        started <- runK (commit channel) (Pipeline seedLog defaultBusState session, input)
        finished <- runK (emit channel) started
        pure (started, finished)
  pipelineCheck <-
    checkV verbosity "a pure backend pipeline records prompts and appends ordered posts with metadata" $
      case pureResult of
        Right (Pipeline stored bus finished, Right (TurnResult observed SettlementCompleted (Just ()))) ->
          observed == outcome
            && map (node . snd) (stamperPosts stored) == [0, 1, 2]
            && map (post . snd) (stamperPosts stored) == ["question", "answer", "note"]
            && map fst (stamperPosts stored) == ["seed", "generated", "generated"]
            && scriptedPrompts finished == ["[post 0] probe: question"]
            && scriptedEvents finished == []
            && readCursorAll bus "seat" == 1
            && readTransaction bus "seat" == Just 1
            && readActiveBatch bus "seat" == Nothing
        _ -> False
  channelCheck <-
    checkV verbosity "turn channel legs compose through their diagonal state" $
      case channelResult of
        Right ((claimed, Right returnedInput), ((finished, Right _), result)) ->
          returnedInput == input
            && readActiveBatch (pipelineBus claimed) "seat" == Just [node seedPost]
            && Right (finished, result) == pureResult
        _ -> False
  let expectedEntries =
        [ ("seed", seedPost),
          ("green", Post ["seat"] [] 1 [] "🟢")
        ]
      expectedBus =
        defaultBusState
          { busCursors = Map.singleton "seat" 1,
            busTransactions = Map.singleton "seat" 1
          }
      greenResult = runPureTurn input (pureAdapter "green" greenAgent) (Pipeline seedLog defaultBusState False)
  pureSmokeCheck <-
    checkV verbosity "a const green backend produces the complete expected pure log and BusState" $
      case greenResult of
        Right (Pipeline stored bus emitted, Right (TurnResult observed SettlementCompleted (Just ()))) ->
          stamperPosts stored == expectedEntries
            && bus == expectedBus
            && observed == outcome
            && emitted
        _ -> False
  refusalCheck <-
    checkV verbosity "a refused send clears its claim without settling the batch" $
      case runPureTurn input (pureAdapter "generated" scriptedAgent) (Pipeline seedLog defaultBusState (ScriptedSession [] [])) of
        Right (Pipeline _ bus _, Left (TurnRefused SendClosed)) ->
          readCursorAll bus "seat" == 0
            && readTransaction bus "seat" == Nothing
            && readActiveBatch bus "seat" == Nothing
        _ -> False
  let evidence = BackendEvidence Nothing Nothing "" Nothing Nothing Nothing
      settlementCases =
        [ (Cancelled evidence, SettlementCancelled, False),
          (Stale "old" evidence, SettlementRetry "old", False),
          (Failed SpawnFailure "bad" evidence, SettlementFailed "SpawnFailure: bad", False),
          (Ceiling "loop" evidence, SettlementTerminal "tool-iteration ceiling" "loop", True),
          (Exhausted "full" evidence, SettlementTerminal "context exhaustion" "full", True),
          (Interrupted "stop" evidence, SettlementInterrupted "stop", False),
          (Unavailable "offline", SettlementUnavailable "offline", False)
        ]
      checkSettlement (terminal, expected, settled) =
        case runPureTurn input (pureAdapter "generated" scriptedAgent) (Pipeline seedLog defaultBusState (ScriptedSession [] [Settled terminal])) of
          Right (Pipeline _ bus _, Right (TurnResult _ actual _)) ->
            actual == expected
              && readCursorAll bus "seat" == (if settled then 1 else 0)
              && readTransaction bus "seat" == (if settled then Just 1 else Nothing)
              && readActiveBatch bus "seat" == Nothing
          _ -> False
  settlementCheck <-
    checkV verbosity "all terminal outcomes share classification and settlement" $
      all checkSettlement settlementCases
  let (claimed, occupiedBus) = claimActiveBatch "seat" [0] defaultBusState
      occupiedSession = ScriptedSession [] [Settled outcome]
  occupiedCheck <-
    checkV verbosity "an occupied batch is refused before backend commit" $
      case runPureTurn input (pureAdapter "generated" scriptedAgent) (Pipeline seedLog occupiedBus occupiedSession) of
        Right (Pipeline _ bus finished, Left TurnAmbiguous) ->
          claimed && bus == occupiedBus && scriptedPrompts finished == [] && scriptedEvents finished == [Settled outcome]
        _ -> False

  equivalenceRoot <- tempRoot "free-agent-pipeline-equivalence"
  TIO.writeFile (equivalenceRoot </> "log.jsonl") ""
  _ <- postLocal equivalenceRoot (OPost ["probe"] ["seat"] [] "question")
  initialShared <- initialiseSharedLog equivalenceRoot
  let ioAdapter =
        TurnAdapter
          { turnBackend = scriptedAgentIO,
            turnPublish =
              Step $ K $ \(shared, posts) ->
                (shared, ()) <$ traverse_ (commitShared shared) posts,
            turnObserve = const (pure ()),
            turnFinish = \_ settlement state ->
              pure (state, if settlement == SettlementCompleted then Just () else Nothing, [])
          }
  (Pipeline _ ioBus ioSession, ioResult) <-
    runTurn input ioAdapter (Pipeline initialShared defaultBusState session)
  storedEquivalence <- readLogStrict (equivalenceRoot </> "log.jsonl")
  equivalenceCheck <-
    checkV verbosity "pure and JSONL adapters observe the same canonical turn" $
      case (pureResult, ioResult) of
        (Right (Pipeline stored pureBus pureSession, Right pureCompleted), Right ioCompleted) ->
          pureCompleted == ioCompleted
            && map snd (stamperPosts stored) == map snd storedEquivalence
            && pureBus == ioBus
            && scriptedPrompts pureSession == scriptedPrompts ioSession
            && scriptedEvents pureSession == scriptedEvents ioSession
        _ -> False
  removePathForcibly equivalenceRoot

  when (verbosity == Axioms) $ putStrLn "runtime error boundary"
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
      seat = Seat "seat" ["seat"] root
      backend = commandBackend "/bin/echo" []
      agent = Channel (K (\_ -> pure "")) (K (const (pure (CarryOn, []))))
  (result, errorOutput) <- captureStderr root (runSeat agents (Left "bad snapshot") seat backend agent)
  verdict <-
    checkV verbosity "a load failure is an Either with no library stderr" $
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
                    saved <- saveBusState deliveryRoot bus
                    writeChan checkpoints bus
                    pure ((), saved)
                ),
            runtimeReport =
              Channel
                (K (\((), _) -> pure ()))
                (K (\() -> pure ((), ())))
          }
      deliverySeat = Seat "seat" ["seat"] deliveryRoot
      deliveryBackend = commandBackend "/bin/echo" []
      deliveryAgent =
        Channel
          (K (\(_, posts) -> pure (T.intercalate "\n" (map post posts))))
          (K (const (pure (CarryOn, []))))
      awaitCursor wanted = do
        bus <- readChan checkpoints
        if readCursorAll bus "seat" == wanted then pure bus else awaitCursor wanted
      runDelivery = runRefreshedSeat deliveryAgents (Right defaultBusState) (RebootConfig (deliveryRoot </> "unused.sid")) deliverySeat deliveryBackend deliveryAgent
  observed <- timeout 5_000_000 $ withAsync runDelivery $ \running -> do
    link running
    _ <- awaitCursor 0
    _ <- postLocal deliveryRoot (OPost ["probe"] ["seat"] [] "one")
    first <- awaitCursor 1
    _ <- postLocal deliveryRoot (OPost ["probe"] ["seat"] [] "two")
    second <- awaitCursor 3
    traverse_ (postLocal deliveryRoot) (rebootHandoff "seat" (Just "resume") Nothing "archive facts")
    third <- awaitCursor 5
    stored <- readLogStrict (deliveryRoot </> "log.jsonl")
    pure (first, second, third, stored)
  deliveryVerdict <-
    checkV verbosity "refreshed command seat settles consecutive turns and refresh handoff mail" $
      case observed of
        Just (first, second, third, stored) ->
          readTransaction first "seat" == Just 1
            && readActiveBatch first "seat" == Nothing
            && readTransaction second "seat" == Just 3
            && readActiveBatch second "seat" == Nothing
            && readTransaction third "seat" == Just 5
            && readActiveBatch third "seat" == Nothing
            && map (post . snd) stored == ["one", "one", "two", "two", "resume", "resume"]
        Nothing -> False
  removePathForcibly deliveryRoot

  refreshRoot <- tempRoot "free-agent-runtime-refresh"
  TIO.writeFile (refreshRoot </> "log.jsonl") ""
  let fakeBin = refreshRoot </> "bin"
      fakeHermes = fakeBin </> "hermes"
      refreshSession = refreshRoot </> "session.sid"
  createDirectoryIfMissing True fakeBin
  TIO.writeFile fakeHermes "#!/bin/sh\nprintf '%s\\n' '{\"model_config\":{\"_usage_anchor\":{\"prompt_tokens\":150000}}}'\n"
  setFileMode fakeHermes 0o755
  TIO.writeFile refreshSession "old-session\n"
  refreshCheckpoints <- newChan
  let refreshAgents =
        RuntimeAgents
          { runtimeCheckpoint =
              Step
                ( K $ \((), bus) -> do
                    saved <- saveBusState refreshRoot bus
                    writeChan refreshCheckpoints bus
                    pure ((), saved)
                ),
            runtimeReport =
              Channel
                (K (\((), _) -> pure ()))
                (K (\() -> pure ((), ())))
          }
      refreshSeat = Seat "seat" ["seat"] refreshRoot
      refreshBackend = commandBackend "/bin/echo" []
      refreshAgent =
        Channel
          (K (\((), posts) -> pure (T.intercalate "\n" (map post posts))))
          (K (const (pure (CarryOn, []))))
      awaitRefreshCursor wanted = do
        bus <- readChan refreshCheckpoints
        if readCursorAll bus "seat" == wanted then pure bus else awaitRefreshCursor wanted
      initialRefreshBus = writeRefreshPolicy (Just (RefreshPolicy 150000 Nothing (Just "resume"))) defaultBusState
      runRefresh = runRefreshedSeat refreshAgents (Right initialRefreshBus) (RebootConfig refreshSession) refreshSeat refreshBackend refreshAgent
  refreshed <- bracket (getEnv "PATH") (setEnv "PATH") $ \path -> do
    setEnv "PATH" (fakeBin <> ":" <> path)
    timeout 5_000_000 $ withAsync runRefresh $ \running -> do
      link running
      _ <- awaitRefreshCursor 0
      _ <- postLocal refreshRoot (OPost ["probe"] ["seat"] [] "trigger")
      settled <- awaitRefreshCursor 4
      stored <- readLogStrict (refreshRoot </> "log.jsonl")
      pure (settled, stored)
  refreshVerdict <-
    checkV verbosity "refresh handoff is delivered as a post to the fresh session" $
      case refreshed of
        Just (settled, stored) ->
          readTransaction settled "seat" == Just 4
            && readActiveBatch settled "seat" == Nothing
            && case (map (post . snd) stored, drop 3 stored) of
              (["trigger", "trigger", notice, "resume", "resume"], [(_, handoff), (_, answer)]) ->
                "automatic refresh at " `T.isInfixOf` notice
                  && from handoff == ["refresh"]
                  && to handoff == ["seat"]
                  && post answer == "resume"
              _ -> False
        Nothing -> False
  removePathForcibly refreshRoot
  pure [promptCheck, metadataCheck, outputCheck, settledCheck, selectionCheck, skipCheck, pipelineCheck, channelCheck, pureSmokeCheck, refusalCheck, settlementCheck, occupiedCheck, equivalenceCheck, verdict, deliveryVerdict, refreshVerdict]

captureStderr :: FilePath -> IO a -> IO (a, T.Text)
captureStderr root action = do
  hFlush stderr
  bracket (hDuplicate stderr) restore $ \_ -> do
    result <- withFile (root </> "stderr.out") WriteMode $ \handle -> do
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
