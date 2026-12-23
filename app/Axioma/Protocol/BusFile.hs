{-# LANGUAGE OverloadedStrings #-}

-- | Explicit-log following and process-owned bus state witnesses.
module Axioma.Protocol.BusFile
  ( busFileTopic,
  )
where

import Axioma.Run (check)
import Axioma.Test (tempRoot)
import Bus.Log (BPost', OBusPost, Stamper, loadLog, logPath, readSince, stamperPosts, syncLog, syncLogPoll)
import Bus.Post (Post (..), unStamped)
import Bus.State
  ( BoardState (..),
    checkpointBoardState,
    decodeBoardState,
    defaultBoardState,
    encodeBoardState,
    loadBoardState,
    modifyBoardState,
    readCursor,
    readCursorAll,
    readTransaction,
    recoverTransaction,
    registerAgent,
    registerNames,
    saveBoardState,
    writeCursor,
    writeTransaction,
  )
import Circuit.Category (K (..))
import Circuit.Channel (Channel (..), Step (..))
import Control.Concurrent (forkIO, killThread, modifyMVar_, newEmptyMVar, newMVar, putMVar, readMVar, takeMVar, threadDelay)
import Control.Concurrent.Async (forConcurrently)
import Control.Monad (forM, replicateM)
import Data.List (sort)
import Data.Map qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Time (UTCTime)
import FreeAgent.Bus.File (Flow (..), tailLog)
import FreeAgent.Bus.Log (commitPost)
import FreeAgent.Protocol.Heartbeat (recordPid, writeRetirement)
import FreeAgent.SeatState
  ( RefreshPolicy (..),
    SeatState (..),
    clearRefreshOverride,
    decodeSeatState,
    defaultSeatState,
    encodeSeatState,
    loadSeatState,
    readRefreshPolicy,
    saveSeatState,
    writeRefreshOverride,
    writeRefreshPolicy,
  )
import System.Directory (listDirectory, removePathForcibly)
import System.FileLock (SharedExclusive (Exclusive), withFileLock)
import System.FilePath ((<.>))
import System.Timeout (timeout)

commitOne :: FilePath -> Stamper UTCTime -> OBusPost -> IO (Stamper UTCTime, BPost')
commitOne root state open = runK (step (commitPost root)) (state, open)

seatWitness :: Int -> Text -> BoardState -> BoardState
seatWitness n name base =
  writeTransaction name (fromIntegral (100 + n))
    . writeCursor name (fromIntegral (10 + n))
    . registerAgent name (Set.singleton (name <> "-topic"))
    $ base

seatWitnessMatches :: Int -> Text -> BoardState -> Bool
seatWitnessMatches n name actual =
  let expected = seatWitness n name defaultBoardState
   in Map.lookup name (boardAgents actual) == Map.lookup name (boardAgents expected)
        && Set.isSubsetOf (boardNames expected) (boardNames actual)
        && Map.lookup name (boardCursors actual) == Map.lookup name (boardCursors expected)
        && Map.lookup name (boardTransactions actual) == Map.lookup name (boardTransactions expected)

busFileTopic :: IO [Bool]
busFileTopic = do
  putStrLn "explicit-log tailLog"
  root <- tempRoot "free-agent-tail-axioma"
  initial <- loadLog root
  collected <- newMVar []
  let batchAgent = Channel (K commitBatch) (K emitBatch)
      commitBatch ((n, _), storedBatch) = do
        modifyMVar_ collected (pure . ((n, storedBatch) :))
        pure (n + 1, storedBatch)
      emitBatch (n, storedBatch) =
        pure ((n, storedBatch), if any ((== "halt") . post . snd) storedBatch then Halt else Continue)
      bodies batches = map (post . snd) (concatMap snd batches)
      await wanted = do
        batches <- readMVar collected
        if wanted `elem` bodies batches
          then pure True
          else threadDelay 10_000 >> await wanted
  (seeded, _) <- commitOne root initial (unStamped ["human"] ["test"] [] "one")
  done <- newEmptyMVar
  tid <- forkIO $ tailLog root ["test"] 0 batchAgent ((0 :: Int, []), seeded) >>= putMVar done
  observed <- timeout 5_000_000 $ do
    firstSeen <- await "one"
    external <- loadLog root
    _ <- commitOne root external (unStamped ["human"] ["test"] [] "two")
    secondSeen <- await "two"
    latest <- loadLog root
    _ <- commitOne root latest (unStamped ["human"] ["test"] [] "halt")
    finalState <- takeMVar done
    pure (firstSeen, secondSeen, finalState)
  case observed of
    Nothing -> killThread tid
    Just _ -> pure ()
  finalBatches <- reverse <$> readMVar collected
  latest <- loadLog root
  (completed, _) <- commitOne root latest (unStamped ["human"] ["test"] [] "four")
  let allPosts = stamperPosts completed
  followChecks <- case observed of
    Nothing -> sequence [check "explicit-log follower completes" False]
    Just (firstSeen, secondSeen, (finalState, _)) ->
      sequence
        [ check "the initial committed state is available to the follower" $
            firstSeen && take 1 (bodies finalBatches) == ["one"],
          check "an external commit syncs into the same follower sequence" $
            secondSeen && "two" `elem` bodies finalBatches,
          check "the follower threads state and halts after the complete examined batch" $
            bodies finalBatches == ["one", "two", "halt"]
              && map fst finalBatches == [0, 1, 2]
              && finalState == (3, snd (last finalBatches)),
          check "history queries remain available after the follower halts" $
            map (post . snd) allPosts == ["one", "two", "halt", "four"]
        ]
  secondFollower <- timeout 5_000_000 (tailLog root ["test"] 2 batchAgent ((0 :: Int, []), completed))
  pointerCheck <-
    check "followers have independent pointers and queries do not consume history" $
      case secondFollower of
        Just ((1, batch), _) ->
          map (post . snd) batch == ["halt", "four"]
            && map (post . snd) (readSince completed ["test"] 3) == ["four"]
        _ -> False
  putStrLn "log lock contention"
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
      [ check "an unchanged log syncs without taking the log lock" $
          unchangedUnderLock == Just completed,
        check "a contended follower poll retries and picks up the appended post" $
          contendedPoll == Just completed,
        check "a lock held past the timeout leaves the follower on its prior view instead of crashing" $
          stalePoll == Just latest
      ]
  putStrLn "idle followers under concurrent polling"
  idleRoot <- tempRoot "free-agent-idle-followers"
  idleSeeded <- loadLog idleRoot
  let oneShot =
        Channel
          (K (\(seen, batch) -> pure (seen <> map (post . snd) batch)))
          (K (\seen -> pure (seen, if null seen then Continue else Halt)))
      startIdle = do
        out <- newEmptyMVar
        _ <- forkIO $ tailLog idleRoot ["test"] 0 oneShot ([], idleSeeded) >>= putMVar out
        pure out
  idleOuts <- replicateM 3 startIdle
  threadDelay 1_500_000
  externalIdle <- loadLog idleRoot
  _ <- commitOne idleRoot externalIdle (unStamped ["human"] ["test"] [] "wake")
  idleResults <- forM idleOuts $ \out -> timeout 5_000_000 (takeMVar out)
  idleChecks <-
    sequence
      [ check "three idle followers all receive one external commit after an idle poll window" $
          case sequence idleResults of
            Nothing -> False
            Just results -> all (\case (seen, _) -> seen == ["wake"]) results
      ]
  removePathForcibly idleRoot
  putStrLn "transaction recovery"
  recoveryChecks <-
    sequence
      [ check "no completed transaction authorises no recovery" $
          recoverTransaction Nothing Nothing == Nothing,
        check "a completed transaction restores a missing cursor" $
          recoverTransaction (Just 4) Nothing == Just 4,
        check "a later transaction advances an older cursor" $
          recoverTransaction (Just 4) (Just 3) == Just 4,
        check "an equal transaction leaves the cursor alone" $
          recoverTransaction (Just 4) (Just 4) == Nothing,
        check "an older transaction cannot rewind a newer cursor" $
          recoverTransaction (Just 3) (Just 4) == Nothing
      ]
  putStrLn "pure board/seat state and whole snapshots"
  let missingMail = readCursorAll defaultBoardState "seat"
      coldCursor = readCursor 4 defaultBoardState "seat"
      state1 = writeCursor "seat" 2 defaultBoardState
      state2 = writeTransaction "seat" 4 state1
      state6 = registerAgent "agent-1" (Set.fromList ["a-topic", "b-topic"]) state2
      boardSnapshot = registerNames ["direct"] state6
      policy = RefreshPolicy 150000 400000 (Just "pre") (Just "post")
      state8 = writeRefreshPolicy (Just policy) defaultSeatState
      state9 = writeRefreshOverride "custom" (Just policy {policyTokens = 200000}) state8
      state10 = writeRefreshOverride "disabled" Nothing state9
      seatSnapshot = writeRetirement "retired" (recordPid "seat" 123 state10)
  savedBoard <- saveBoardState root boardSnapshot
  savedSeats <- saveSeatState root seatSnapshot
  loadedBoard <- loadBoardState root
  loadedSeats <- loadSeatState root
  entries <- sort <$> listDirectory root
  stateChecks <-
    sequence
      [ check "missing mail and cold-seat cursors retain their distinct pure defaults" $
          missingMail == 0 && coldCursor == 4,
        check "cursor writes are pure channel transitions" $ readCursorAll state1 "seat" == 2,
        check "transaction writes are pure channel transitions" $ readTransaction state2 "seat" == Just 4,
        check "topics need no agent and agent identity need not be addressable" $
          boardNames boardSnapshot == Set.fromList ["a-topic", "b-topic", "direct"]
            && Map.lookup "agent-1" (boardAgents boardSnapshot) == Just (Set.fromList ["a-topic", "b-topic"])
            && Map.notMember "a-topic" (boardAgents boardSnapshot)
            && Set.notMember "agent-1" (boardNames state6),
        check "refresh policy selects defaults, overrides, disablement, and inheritance" $
          readRefreshPolicy "other" seatSnapshot == Just policy
            && readRefreshPolicy "custom" seatSnapshot == Just policy {policyTokens = 200000}
            && readRefreshPolicy "disabled" seatSnapshot == Nothing
            && readRefreshPolicy "disabled" (clearRefreshOverride "disabled" seatSnapshot) == Just policy,
        check "the complete board codec round-trips every board field" $
          decodeBoardState (encodeBoardState boardSnapshot) == Right boardSnapshot,
        check "the complete seat codec round-trips every seat field" $
          decodeSeatState (encodeSeatState seatSnapshot) == Right seatSnapshot,
        check "a legacy combined snapshot without refresh state keeps seat refresh disabled" $
          decodeSeatState "{\"names\":[],\"agents\":{},\"cursors\":{},\"transactions\":{},\"pids\":{},\"retired\":[],\"active\":{}}" == Right defaultSeatState,
        check "board and seat snapshots load independently on a later runner" $
          savedBoard == Right ()
            && savedSeats == Right ()
            && loadedBoard == Right boardSnapshot
            && loadedSeats == Right seatSnapshot
            && entries == ["log.jsonl", "log.jsonl.lock", "seat-state.json", "seat-state.json.lock", "state.json", "state.json.lock"]
      ]
  putStrLn "concurrent board-state checkpoints"
  concurrentRoot <- tempRoot "free-agent-concurrent-state"
  let base = defaultBoardState
      seats = ["checkfold", "chusem", "emitobs"]
      numberedSeats = zip [0 ..] seats
  baseSaved <- saveBoardState concurrentRoot base
  let completeState iteration results loadedState =
        baseSaved == Right ()
          && all (== Right ()) results
          && case loadedState of
            Left _ -> False
            Right current ->
              all (\(n, name) -> seatWitnessMatches (iteration + n) name current) numberedSeats
  controlledSaved <- forM numberedSeats $ \(n, name) ->
    checkpointBoardState concurrentRoot name (seatWitness n name base)
  controlledLoaded <- loadBoardState concurrentRoot
  controlledCheck <-
    check "stale concurrent checkpoints preserve every independent board field" $
      completeState 0 controlledSaved controlledLoaded
  stressChecks <- forM [1 .. 30] $ \iteration -> do
    results <- forConcurrently numberedSeats $ \(n, name) ->
      if even iteration
        then checkpointBoardState concurrentRoot name (seatWitness (iteration + n) name base)
        else modifyBoardState concurrentRoot (seatWitness (iteration + n) name)
    loadedState <- loadBoardState concurrentRoot
    pure (completeState iteration results loadedState)
  stressCheck <-
    check "thirty concurrent checkpoint and command-transition rounds retain every board seat" $
      and stressChecks
  removePathForcibly concurrentRoot
  removePathForcibly root
  pure (followChecks <> [pointerCheck] <> lockChecks <> idleChecks <> recoveryChecks <> stateChecks <> [controlledCheck, stressCheck])
