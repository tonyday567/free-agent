{-# LANGUAGE OverloadedStrings #-}

-- | Explicit-log following and process-owned bus state witnesses.
module Axioma.Protocol.BusFile
  ( busFileTopic,
  )
where

import Axioma.Test (tempRoot)
import Circuit.Axioma.Test (Verbosity (..), checkV)
import Circuit.Category (K (..))
import Circuit.Channel (Channel (..), Step (..))
import Circuit.Post (OPost (..), Post (..))
import Control.Concurrent (forkIO, killThread, modifyMVar_, newEmptyMVar, newMVar, putMVar, readMVar, takeMVar, threadDelay)
import Control.Concurrent.Async (forConcurrently)
import Control.Monad (forM, replicateM, when)
import Data.List (sort)
import Data.Map qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Time (UTCTime)
import FreeAgent.Bus (BPost', OBusPost, Stamper, readSince, stamperPosts)
import FreeAgent.Bus.File (Flow (..), tailLog)
import FreeAgent.Bus.Log (commitPost, loadLog, logPath, syncLog, syncLogPoll)
import FreeAgent.Bus.State
  ( BusState (..),
    RefreshPolicy (..),
    checkpointBusState,
    clearRefreshOverride,
    decodeBusState,
    defaultBusState,
    encodeBusState,
    loadBusState,
    modifyBusState,
    readCursor,
    readCursorAll,
    readRefreshPolicy,
    readTransaction,
    recoverTransaction,
    registerAgent,
    registerNames,
    saveBusState,
    writeCursor,
    writeRefreshOverride,
    writeRefreshPolicy,
    writeTransaction,
  )
import FreeAgent.Protocol.Heartbeat (recordPid, writeRetirement)
import System.Directory (listDirectory, removePathForcibly)
import System.FileLock (SharedExclusive (Exclusive), withFileLock)
import System.FilePath ((<.>))
import System.Timeout (timeout)

commitOne :: FilePath -> Stamper UTCTime -> OBusPost -> IO (Stamper UTCTime, BPost')
commitOne root state open = runK (step (commitPost root)) (state, open)

seatWitness :: Int -> Text -> BusState -> BusState
seatWitness n name base =
  writeRefreshOverride name (Just policy)
    . recordPid name (fromIntegral (1000 + n))
    . writeTransaction name (fromIntegral (100 + n))
    . writeCursor name (fromIntegral (10 + n))
    . registerAgent name (Set.singleton (name <> "-topic"))
    $ base
  where
    policy = RefreshPolicy (100000 + n) (400000 + n) (Just ("pre-" <> name)) (Just ("post-" <> name))

seatWitnessMatches :: Int -> Text -> BusState -> Bool
seatWitnessMatches n name actual =
  let expected = seatWitness n name defaultBusState
   in Map.lookup name (busAgents actual) == Map.lookup name (busAgents expected)
        && Set.isSubsetOf (busNames expected) (busNames actual)
        && Map.lookup name (busCursors actual) == Map.lookup name (busCursors expected)
        && Map.lookup name (busTransactions actual) == Map.lookup name (busTransactions expected)
        && Map.lookup name (busPids actual) == Map.lookup name (busPids expected)
        && Set.member name (busRetirements actual) == Set.member name (busRetirements expected)
        && Map.lookup name (busRefreshOverrides actual) == Map.lookup name (busRefreshOverrides expected)

busFileTopic :: Verbosity -> IO [Bool]
busFileTopic verbosity = do
  when (verbosity == Axioms) $ putStrLn "explicit-log tailLog"
  root <- tempRoot "free-agent-tail-axioma"
  initial <- loadLog root
  collected <- newMVar []
  let batchAgent = Channel (K commitBatch) (K emitBatch)
      commitBatch (((n, _), committed), storedBatch) = do
        modifyMVar_ collected (pure . ((n, storedBatch) :))
        pure ((n + 1, storedBatch), committed)
      emitBatch ((n, storedBatch), committed) =
        pure (((n, storedBatch), committed), if any ((== "halt") . post . snd) storedBatch then Halt else Continue)
      bodies batches = map (post . snd) (concatMap snd batches)
      await wanted = do
        batches <- readMVar collected
        if wanted `elem` bodies batches
          then pure True
          else threadDelay 10_000 >> await wanted
  (seeded, _) <- commitOne root initial (OPost ["human"] ["test"] [] "one")
  done <- newEmptyMVar
  tid <- forkIO $ tailLog root ["test"] 0 batchAgent ((0 :: Int, []), seeded) >>= putMVar done
  observed <- timeout 5_000_000 $ do
    firstSeen <- await "one"
    external <- loadLog root
    _ <- commitOne root external (OPost ["human"] ["test"] [] "two")
    secondSeen <- await "two"
    latest <- loadLog root
    _ <- commitOne root latest (OPost ["human"] ["test"] [] "halt")
    finalState <- takeMVar done
    pure (firstSeen, secondSeen, finalState)
  case observed of
    Nothing -> killThread tid
    Just _ -> pure ()
  finalBatches <- reverse <$> readMVar collected
  latest <- loadLog root
  (completed, _) <- commitOne root latest (OPost ["human"] ["test"] [] "four")
  let allPosts = stamperPosts completed
  followChecks <- case observed of
    Nothing -> sequence [checkV verbosity "explicit-log follower completes" False]
    Just (firstSeen, secondSeen, (finalState, _)) ->
      sequence
        [ checkV verbosity "the initial committed state is available to the follower" $
            firstSeen && take 1 (bodies finalBatches) == ["one"],
          checkV verbosity "an external commit syncs into the same follower sequence" $
            secondSeen && "two" `elem` bodies finalBatches,
          checkV verbosity "the follower threads state and halts after the complete examined batch" $
            bodies finalBatches == ["one", "two", "halt"]
              && map fst finalBatches == [0, 1, 2]
              && finalState == (3, snd (last finalBatches)),
          checkV verbosity "history queries remain available after the follower halts" $
            map (post . snd) allPosts == ["one", "two", "halt", "four"]
        ]
  secondFollower <- timeout 5_000_000 (tailLog root ["test"] 2 batchAgent ((0 :: Int, []), completed))
  pointerCheck <-
    checkV verbosity "followers have independent pointers and queries do not consume history" $
      case secondFollower of
        Just ((1, batch), _) ->
          map (post . snd) batch == ["halt", "four"]
            && map (post . snd) (readSince completed ["test"] 3) == ["four"]
        _ -> False
  when (verbosity == Axioms) $ putStrLn "log lock contention"
  let lockPath = logPath root <.> "lock"
      lockedPoll micros action = do
        held <- newEmptyMVar
        holder <- forkIO $ withFileLock lockPath Exclusive $ \_ -> do
          putMVar held ()
          threadDelay micros
        readMVar held
        outcome <- action
        killThread holder
        pure outcome
  unchangedUnderLock <- lockedPoll 2_000_000 (timeout 1_000_000 (syncLog root completed))
  contendedPoll <- lockedPoll 1_000_000 (timeout 5_000_000 (syncLogPoll root latest))
  stalePoll <- lockedPoll 11_000_000 (timeout 15_000_000 (syncLogPoll root latest))
  lockChecks <-
    sequence
      [ checkV verbosity "an unchanged log syncs without taking the log lock" $
          unchangedUnderLock == Just completed,
        checkV verbosity "a contended follower poll retries and picks up the appended post" $
          contendedPoll == Just completed,
        checkV verbosity "a lock held past the timeout leaves the follower on its prior view instead of crashing" $
          stalePoll == Just latest
      ]
  when (verbosity == Axioms) $ putStrLn "idle followers under concurrent polling"
  idleRoot <- tempRoot "free-agent-idle-followers"
  idleSeeded <- loadLog idleRoot
  let oneShot =
        Channel
          (K (\((seen, st), batch) -> pure (seen <> map (post . snd) batch, st)))
          (K (\(seen, st) -> pure ((seen, st), if null seen then Continue else Halt)))
      startIdle = do
        out <- newEmptyMVar
        _ <- forkIO $ tailLog idleRoot ["test"] 0 oneShot ([], idleSeeded) >>= putMVar out
        pure out
  idleOuts <- replicateM 3 startIdle
  threadDelay 1_500_000
  externalIdle <- loadLog idleRoot
  _ <- commitOne idleRoot externalIdle (OPost ["human"] ["test"] [] "wake")
  idleResults <- forM idleOuts $ \out -> timeout 5_000_000 (takeMVar out)
  idleChecks <-
    sequence
      [ checkV verbosity "three idle followers all receive one external commit after an idle poll window" $
          case sequence idleResults of
            Nothing -> False
            Just results -> all (\case (seen, _) -> seen == ["wake"]) results
      ]
  removePathForcibly idleRoot
  when (verbosity == Axioms) $ putStrLn "transaction recovery"
  recoveryChecks <-
    sequence
      [ checkV verbosity "no completed transaction authorises no recovery" $
          recoverTransaction Nothing Nothing == Nothing,
        checkV verbosity "a completed transaction restores a missing cursor" $
          recoverTransaction (Just 4) Nothing == Just 4,
        checkV verbosity "a later transaction advances an older cursor" $
          recoverTransaction (Just 4) (Just 3) == Just 4,
        checkV verbosity "an equal transaction leaves the cursor alone" $
          recoverTransaction (Just 4) (Just 4) == Nothing,
        checkV verbosity "an older transaction cannot rewind a newer cursor" $
          recoverTransaction (Just 3) (Just 4) == Nothing
      ]
  when (verbosity == Axioms) $ putStrLn "pure bus state and whole snapshots"
  let missingMail = readCursorAll defaultBusState "seat"
      coldCursor = readCursor 4 defaultBusState "seat"
      state1 = writeCursor "seat" 2 defaultBusState
      state2 = writeTransaction "seat" 4 state1
      state6 = registerAgent "agent-1" (Set.fromList ["a-topic", "b-topic"]) state2
      state7 = registerNames ["direct"] state6
      policy = RefreshPolicy 150000 400000 (Just "pre") (Just "post")
      state8 = writeRefreshPolicy (Just policy) state7
      state9 = writeRefreshOverride "custom" (Just policy {policyTokens = 200000}) state8
      state10 = writeRefreshOverride "disabled" Nothing state9
      snapshot = writeRetirement "retired" (recordPid "seat" 123 state10)
  saved <- saveBusState root snapshot
  loaded <- loadBusState root
  entries <- sort <$> listDirectory root
  stateChecks <-
    sequence
      [ checkV verbosity "missing mail and cold-seat cursors retain their distinct pure defaults" $
          missingMail == 0 && coldCursor == 4,
        checkV verbosity "cursor writes are pure channel transitions" $ readCursorAll state1 "seat" == 2,
        checkV verbosity "transaction writes are pure channel transitions" $ readTransaction state2 "seat" == Just 4,
        checkV verbosity "topics need no agent and agent identity need not be addressable" $
          busNames state7 == Set.fromList ["a-topic", "b-topic", "direct"]
            && Map.lookup "agent-1" (busAgents state7) == Just (Set.fromList ["a-topic", "b-topic"])
            && Map.notMember "a-topic" (busAgents state7)
            && Set.notMember "agent-1" (busNames state6),
        checkV verbosity "refresh policy selects defaults, overrides, disablement, and inheritance" $
          readRefreshPolicy "other" snapshot == Just policy
            && readRefreshPolicy "custom" snapshot == Just policy {policyTokens = 200000}
            && readRefreshPolicy "disabled" snapshot == Nothing
            && readRefreshPolicy "disabled" (clearRefreshOverride "disabled" snapshot) == Just policy,
        checkV verbosity "the complete state codec round-trips every field" $
          decodeBusState (encodeBusState snapshot) == Right snapshot,
        checkV verbosity "a snapshot without refresh state keeps refresh disabled" $
          decodeBusState "{\"names\":[],\"agents\":{},\"cursors\":{},\"transactions\":{},\"pids\":{},\"retired\":[],\"active\":{}}" == Right defaultBusState,
        checkV verbosity "one whole snapshot loads on a later runner" $
          saved == Right () && loaded == Right snapshot && entries == ["log.jsonl", "log.jsonl.lock", "state.json", "state.json.lock"]
      ]
  when (verbosity == Axioms) $ putStrLn "concurrent bus-state checkpoints"
  concurrentRoot <- tempRoot "free-agent-concurrent-state"
  let defaultPolicy = RefreshPolicy 50000 400000 (Just "default-pre") (Just "default-post")
      base = writeRefreshPolicy (Just defaultPolicy) defaultBusState
      seats = ["checkfold", "chusem", "emitobs"]
      numberedSeats = zip [0 ..] seats
  baseSaved <- saveBusState concurrentRoot base
  let completeState iteration results loadedState =
        baseSaved == Right ()
          && all (== Right ()) results
          && case loadedState of
            Left _ -> False
            Right current ->
              busRefreshDefault current == Just defaultPolicy
                && all (\(n, name) -> seatWitnessMatches (iteration + n) name current) numberedSeats
  controlledSaved <- forM numberedSeats $ \(n, name) ->
    checkpointBusState concurrentRoot name (seatWitness n name base)
  controlledLoaded <- loadBusState concurrentRoot
  controlledCheck <-
    checkV verbosity "stale concurrent checkpoints preserve every independent seat field" $
      completeState 0 controlledSaved controlledLoaded
  stressChecks <- forM [1 .. 30] $ \iteration -> do
    results <- forConcurrently numberedSeats $ \(n, name) ->
      if even iteration
        then checkpointBusState concurrentRoot name (seatWitness (iteration + n) name base)
        else modifyBusState concurrentRoot (seatWitness (iteration + n) name)
    loadedState <- loadBusState concurrentRoot
    pure (completeState iteration results loadedState)
  stressCheck <-
    checkV verbosity "thirty concurrent checkpoint and command-transition rounds retain every seat and the refresh default" $
      and stressChecks
  removePathForcibly concurrentRoot
  removePathForcibly root
  pure (followChecks <> [pointerCheck] <> lockChecks <> idleChecks <> recoveryChecks <> stateChecks <> [controlledCheck, stressCheck])
