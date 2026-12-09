{-# LANGUAGE OverloadedStrings #-}

-- | Shared-log following and process-owned bus state witnesses.
module Axioma.Protocol.BusFile
  ( busFileTopic,
  )
where

import Axioma.Test (tempRoot)
import Circuit.Axioma.Test (Verbosity (..), checkV)
import Circuit.Category (K (..))
import Circuit.Channel (Channel (..))
import Circuit.Post (OPost (..), Post (..))
import Control.Concurrent (forkIO, killThread, modifyMVar_, newEmptyMVar, newMVar, putMVar, readMVar, takeMVar, threadDelay)
import Control.Monad (when)
import Data.List (sort)
import Data.Map qualified as Map
import Data.Set qualified as Set
import FreeAgent.Protocol.Bus (readSince)
import FreeAgent.Protocol.BusFile (Flow (..), tailLog)
import FreeAgent.Protocol.BusLog (commitShared, initialiseSharedLog, postLocal, readSharedLog)
import FreeAgent.Protocol.BusSnapshot (decodeBusState, encodeBusState, loadBusState, saveBusState)
import FreeAgent.Protocol.BusState
  ( BusState (..),
    RefreshPolicy (..),
    claimActiveBatch,
    clearRefreshOverride,
    defaultBusState,
    readActiveBatch,
    readCursor,
    readCursorAll,
    readRefreshPolicy,
    recoverCommittedActive,
    recoverTransaction,
    registerAgent,
    registerNames,
    writeCursor,
    writeRefreshOverride,
    writeRefreshPolicy,
    writeTransaction,
  )
import FreeAgent.Protocol.Heartbeat (recordPid, writeRetirement)
import System.Directory (listDirectory, removePathForcibly)
import System.Timeout (timeout)

busFileTopic :: Verbosity -> IO [Bool]
busFileTopic verbosity = do
  when (verbosity == Axioms) $ putStrLn "shared-log tailLog"
  root <- tempRoot "free-agent-tail-axioma"
  shared <- initialiseSharedLog root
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
  _ <- commitShared shared (OPost ["human"] ["test"] [] "one")
  done <- newEmptyMVar
  tid <- forkIO $ tailLog shared ["test"] 0 batchAgent (0 :: Int, []) >>= putMVar done
  observed <- timeout 5_000_000 $ do
    firstSeen <- await "one"
    _ <- postLocal root (OPost ["human"] ["test"] [] "two")
    secondSeen <- await "two"
    _ <- commitShared shared (OPost ["human"] ["test"] [] "halt")
    finalState <- takeMVar done
    pure (firstSeen, secondSeen, finalState)
  case observed of
    Nothing -> killThread tid
    Just _ -> pure ()
  finalBatches <- reverse <$> readMVar collected
  _ <- commitShared shared (OPost ["human"] ["test"] [] "four")
  allPosts <- readSharedLog shared
  followChecks <- case observed of
    Nothing -> sequence [checkV verbosity "shared-log follower completes" False]
    Just (firstSeen, secondSeen, finalState) ->
      sequence
        [ checkV verbosity "a local commit wakes the follower without file rediscovery" $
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
  secondFollower <- timeout 5_000_000 (tailLog shared ["test"] 2 batchAgent (0 :: Int, []))
  pointerCheck <-
    checkV verbosity "followers have independent pointers and queries do not consume history" $
      case secondFollower of
        Just (1, batch) ->
          map (post . snd) batch == ["halt", "four"]
            && map (post . snd) (readSince allPosts ["test"] 3) == ["four"]
        _ -> False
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
      (claimed, state3) = claimActiveBatch "seat" [2] state2
      (competing, state4) = claimActiveBatch "seat" [3] state3
      active = readActiveBatch state4 "seat"
      state5 = recoverCommittedActive "seat" state4
      state6 = registerAgent "agent-1" (Set.fromList ["a-topic", "b-topic"]) state5
      state7 = registerNames ["direct"] state6
      policy = RefreshPolicy 150000 (Just "pre") (Just "post")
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
        checkV verbosity "active claims are pure and committed recovery clears them" $
          claimed && not competing && active == Just [2] && readActiveBatch state5 "seat" == Nothing,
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
          saved == Right () && loaded == Right snapshot && entries == ["log.jsonl", "log.jsonl.lock", "state.json"]
      ]
  removePathForcibly root
  pure (followChecks <> [pointerCheck] <> recoveryChecks <> stateChecks)
