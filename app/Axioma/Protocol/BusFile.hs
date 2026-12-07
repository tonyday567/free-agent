{-# LANGUAGE OverloadedStrings #-}

-- | tailLog draining witnesses.
module Axioma.Protocol.BusFile
  ( busFileTopic,
  )
where

import Axioma.Test (tempRoot)
import Circuit.Axioma.Test (Verbosity (..), checkV)
import Circuit.Category (K (..))
import Circuit.Channel (Channel (..))
import Circuit.Parser.Framing (encodeRow)
import Circuit.Post (Post (..))
import Control.Concurrent (forkIO, killThread, modifyMVar_, newMVar, readMVar, threadDelay)
import Control.Monad (void, when)
import Data.ByteString qualified as BS
import Data.List (sort)
import Data.Map qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.IO qualified as TIO
import Data.Time (UTCTime, defaultTimeLocale, parseTimeM)
import FreeAgent.Protocol.BusFile (Flow (..), drainLog, tailLog)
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
import System.FilePath ((</>))

parseTimeText :: Text -> Maybe UTCTime
parseTimeText = parseTimeM True defaultTimeLocale "%Y-%m-%dT%H:%M:%S" . T.unpack

busFileTopic :: Verbosity -> IO [Bool]
busFileTopic verbosity = do
  -- tailLog reads complete lines only; a writer mid-append is left for the
  -- next drain. An Agent that emits 'Halt' stops after the whole drained
  -- batch; control-within-batch belongs to Protocol.Runtime, not this file tail.
  when (verbosity == Axioms) $ putStrLn "tailLog"
  root <- tempRoot "free-agent-tail-axioma"
  let path = root </> "log.jsonl"
      mkWirePost i ts f t b = case parseTimeText ts of
        Just ts' -> (ts', Post i [f] t [] b)
        Nothing -> error $ "bad timestamp: " <> show ts
      frame i ts f t b = encodeRow (mkWirePost i ts f t b)
      firstLine = frame 0 "2026-08-05T00:00:00" "human" ["test"] "one" <> "\n"
      partialRow = frame 1 "2026-08-05T00:00:01" "human" ["test"] "two"
      firstOffset = fromIntegral (BS.length (TE.encodeUtf8 firstLine))
  pureChecks <-
    sequence
      [ checkV verbosity "pure drain selects complete rows and retains a partial suffix" $
          case drainLog 0 ["test"] 0 (TE.encodeUtf8 (firstLine <> partialRow)) of
            Right (posts, off) -> map (post . snd) posts == ["one"] && off == firstOffset
            Left _ -> False,
        checkV verbosity "pure drain advances past rows outside the subscription" $
          case drainLog 0 ["other"] 0 (TE.encodeUtf8 firstLine) of
            Right (posts, off) -> null posts && off == firstOffset
            Left _ -> False
      ]
  TIO.writeFile path (firstLine <> partialRow)
  collected <- newMVar []
  let batchAgent = Channel (K commitBatch) (K emitBatch)
      commitBatch ((n, _), storedBatch) = do
        modifyMVar_ collected (pure . ((n, storedBatch) :))
        pure (n + 1, storedBatch)
      emitBatch (n, storedBatch) =
        pure ((n, storedBatch), if any ((== "halt") . post . snd) storedBatch then Halt else Continue)
  tid <- forkIO $ void $ tailLog path ["test"] 0 batchAgent (0 :: Int, [])
  threadDelay 200000
  initial <- readMVar collected
  initialCheck <-
    checkV verbosity "offset drain: the complete line is delivered, the partial line is not" $
      map (post . snd) (concatMap snd (reverse initial)) == ["one"]
  TIO.appendFile
    path
    ( "\n"
        <> frame 2 "2026-08-05T00:00:02" "human" ["test"] "halt"
        <> "\n"
        <> frame 3 "2026-08-05T00:00:03" "human" ["test"] "four"
        <> "\n"
    )
  threadDelay 1000000
  killThread tid
  final <- readMVar collected
  let bodies = map (post . snd) (concatMap snd (reverse final))
  finalChecks <-
    sequence
      [ checkV verbosity "partial trailing line is delivered once it is completed" $
          bodies == ["one", "two", "halt", "four"],
        checkV verbosity "a batch halt presents the complete drained batch before stopping" $
          "four" `elem` bodies,
        checkV verbosity "the runner threads the Agent channel across drained batches" $
          map fst (reverse final) == [0, 1]
      ]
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
          saved == Right () && loaded == Right snapshot && entries == ["log.jsonl", "state.json"]
      ]
  removePathForcibly root
  pure (pureChecks <> (initialCheck : finalChecks) <> recoveryChecks <> stateChecks)
