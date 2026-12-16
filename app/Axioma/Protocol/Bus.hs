{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

-- | File-log kernel witnesses.
module Axioma.Protocol.Bus
  ( busTopic,
  )
where

import Axioma.Protocol.Bus.Codec (codecTopic)
import Axioma.Test (tempRoot)
import Circuit.Axioma.Test (Verbosity (..), checkV)
import Circuit.Category (K (..))
import Circuit.Channel (Step (..))
import Circuit.Post (OPost (..), Post (..))
import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar, threadDelay)
import Control.Exception (SomeException, displayException, try)
import Control.Monad (foldM, when)
import Data.List (sort)
import Data.Text qualified as T
import Data.Time (UTCTime)
import FreeAgent.Bus
import FreeAgent.Bus.Log (commitPost, commitPosts, loadLog, readLogStrict, syncLog, withBusLock)
import System.Directory (removePathForcibly)
import System.FilePath ((</>))
import System.Timeout (timeout)

commitOne :: FilePath -> Stamper UTCTime -> OBusPost -> IO (Stamper UTCTime, BPost')
commitOne root state open = runK (step (commitPost root)) (state, open)

busTopic :: Verbosity -> IO [Bool]
busTopic verbosity = do
  when (verbosity == Axioms) $ putStrLn "canonical post and JSONL codec"
  codecChecks <- codecTopic verbosity
  when (verbosity == Axioms) $ putStrLn "incremental JSONL stamper"
  incrementalChecks <- do
    root <- tempRoot "free-agent-incremental-stamper"
    initial <- loadLog root
    (seeded, _) <- commitOne root initial (OPost ["seed"] ["seat"] [] "seed")
    (committed, _) <- commitOne root seeded (OPost ["alice"] ["seat"] [] "one")
    commitCheck <-
      checkV verbosity "explicit commits extend the committed entries and graph index" $
        map (node . snd) (stamperPosts committed) == [0, 1]
          && map (post . snd) (stamperPosts committed) == ["seed", "one"]
    external <- loadLog root
    _ <- commitOne root external (OPost ["external"] ["seat"] [] "external")
    refreshed <- syncLog root committed
    emitCheck <-
      checkV verbosity "sync reconciles an external append into the same committed log" $
        map (node . snd) (stamperPosts refreshed) == [0, 1, 2]
          && map (post . snd) (stamperPosts refreshed) == ["seed", "one", "external"]
    (final, _) <- commitOne root refreshed (OPost ["bob"] ["seat"] [] "two")
    disk <- readLogStrict (root </> "log.jsonl")
    logCheck <-
      checkV verbosity "the in-memory log and complete JSONL log agree" $
        stamperPosts final == disk
    removePathForcibly root
    pure [commitCheck, emitCheck, logCheck]

  streamChecks <- do
    root <- tempRoot "free-agent-commit-stream"
    initial <- loadLog root
    (final, ()) <-
      runK
        (step (commitPosts root))
        (initial, [OPost ["event"] ["seat"] [] (T.pack (show i)) | i <- [1 .. 925 :: Int]])
    disk <- readLogStrict (root </> "log.jsonl")
    streamCheck <-
      checkV verbosity "one loaded log commits a Gateway-sized event stream in order" $
        map (node . snd) (stamperPosts final) == [0 .. 924]
          && stamperPosts final == disk
          && length (readSince final ["seat"] 900) == 25
    removePathForcibly root
    pure [streamCheck]

  when (verbosity == Axioms) $ putStrLn "canonical stamping"
  let seed = Post ["seed"] ["seat"] 0 [] "seed" :: BusPost
      initial = fromCommitted ([("seed", seed)] :: [(T.Text, BusPost)])
      duplicate = fromCommitted ([("first", seed), ("second", seed)] :: [(T.Text, BusPost)]) == Left (DuplicateStamp 0)
      invalid = case initial of
        Right state -> commitStamper "next" (state, OPost ["alice"] ["seat"] [1] "bad") == Left (InvalidCommit 1)
        Left _ -> False
      valid = case initial of
        Right state -> case commitStamper "next" (state, OPost ["alice"] ["seat"] [0] "good") of
          Right (_, stored) -> fst stored == "next" && node (snd stored) == 1
          Left _ -> False
        Left _ -> False
      constantAppend = case initial of
        Right state -> case commitStamper "next" (state {stamperEntries = error "previous entries evaluated"}, OPost ["alice"] ["seat"] [0] "good") of
          Right (next, stored) -> case stamperEntries next of
            latest : _ -> latest == stored
            [] -> False
          Left _ -> False
        Left _ -> False
      boundedRead = case initial of
        Right state -> case commitStamper "next" (state, OPost ["alice"] ["seat"] [0] "good") of
          Right (next, stored) ->
            let bounded = next {stamperEntries = take 2 (stamperEntries next) <> [error "history before the cursor evaluated"]}
             in readSince bounded ["seat"] 1 == [stored]
          Left _ -> False
        Left _ -> False
  stampingChecks <-
    sequence
      [ checkV verbosity "one gateway allocates the next identity and attaches metadata" valid,
        checkV verbosity "forward ancestry is rejected before commitment" invalid,
        checkV verbosity "duplicate committed identities are rejected" duplicate,
        checkV verbosity "commit conses without evaluating previous entries" constantAppend,
        checkV verbosity "cursor reads stop at the first older entry" boundedRead
      ]
  when (verbosity == Axioms) $ putStrLn "bus malformed-row decode"
  decodeChecks <- do
    let line0 = "{\"id\":0,\"ts\":\"2026-11-12T05:00:00\",\"from\":\"a\",\"to\":[\"b\"],\"edge\":[],\"post\":\"hi\"}\n"
        bad = "{\"id\":1,\"ts\":\"2026-08-07T01:01:14.369092+00:00\",\"from\":\"a\",\"to\":[\"b\"],\"edge\":[],\"post\":\"x\"}\n"
    cleanCheck <- checkV verbosity "a clean log decodes as one post" $
      case decodeLogStrict line0 of
        Right [_] -> True
        _ -> False
    malformedCheck <-
      checkV verbosity "a malformed row carries its 1-based row, 0-based offset and parser reason" $
        decodeLogStrict (line0 <> bad)
          == Left (RowError 2 (T.length line0) "ts: expected %Y-%m-%dT%H:%M:%S UTC timestamp")
    blankCheck <- checkV verbosity "blank and whitespace-only lines are tolerated, not flagged" $
      case decodeLogStrict (line0 <> "\n\n   \n" <> line0) of
        Right posts -> length posts == 2
        _ -> False
    pure [cleanCheck, malformedCheck, blankCheck]

  when (verbosity == Axioms) $ putStrLn "same-process bus-handle exclusion"
  handleChecks <- do
    root <- tempRoot "free-agent-handle-exclusion"
    seedLog <- loadLog root
    _ <- commitOne root seedLog (OPost ["seed"] ["seat"] [] "seed")
    started <- newEmptyMVar
    result <- newEmptyMVar
    early <- withBusLock root $ do
      _ <- forkIO $ do
        putMVar started ()
        r <- try @SomeException (loadLog root >>= \state -> commitOne root state (OPost ["writer"] ["seat"] [] "held"))
        putMVar result r
      takeMVar started
      threadDelay 50_000
      timeout 1_000_000 (takeMVar result)
    earlyCheck <- checkV verbosity "a same-process bus writer waits for the file lock" $
      case early of
        Nothing -> True
        Just _ -> False
    settled <- timeout 5_000_000 (takeMVar result)
    errorChecks <- case settled of
      Just (Left err) -> do
        failed <- checkV verbosity "contending writer failed" False
        putStrLn (displayException err)
        pure [failed]
      _ -> pure []
    settledCheck <- checkV verbosity "the contender completes after handle release" $
      case settled of
        Just (Right _) -> True
        _ -> False
    (posts :: [BPost']) <- readLogStrict (root </> "log.jsonl")
    postsCheck <-
      checkV verbosity "both posts survive the excluded handle windows" $
        length posts == 2
    removePathForcibly root
    pure ([earlyCheck] <> errorChecks <> [settledCheck, postsCheck])

  when (verbosity == Axioms) $ putStrLn "locked concurrent file appends"
  lockChecks <- do
    root <- tempRoot "free-agent-lock-stress"
    let writers = 4
        iterations = 25
        total = writers * iterations
    result <- timeout 60_000_000 $ do
      dones <- sequence [newEmptyMVar | _ <- [1 .. writers]]
      mapM_
        ( \(w, done) ->
            forkIO $ do
              writerInitial <- loadLog root
              (_, ids) <-
                foldM
                  ( \(state, ids) i -> do
                      (next, stored) <- commitOne root state (OPost ["w" <> T.pack (show w)] ["seat"] [] (T.pack (show (w, i))))
                      pure (next, node (snd stored) : ids)
                  )
                  (writerInitial, [])
                  [1 .. iterations]
              putMVar done (reverse ids)
        )
        (zip [1 :: Int ..] dones)
      mapM takeMVar dones
    checks <- case result of
      Nothing -> (: []) <$> checkV verbosity "lock stress completes within 60s" False
      Just collected -> do
        idsCheck <-
          checkV verbosity "locked appends return every unique file id exactly once" $
            sort (concat collected) == [0 .. total - 1]
        (posts :: [BPost']) <- readLogStrict (root </> "log.jsonl")
        postsCheck <-
          checkV verbosity "the file contains every locked append exactly once" $
            sort (map (node . snd) posts) == [0 .. total - 1]
        pure [idsCheck, postsCheck]
    removePathForcibly root
    pure checks
  pure (concat [codecChecks, incrementalChecks, streamChecks, stampingChecks, decodeChecks, handleChecks, lockChecks])
