{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

-- | File-log kernel witnesses.
module Axioma.Protocol.Bus
  ( busTopic,
  )
where

import Axioma.Test (tempRoot)
import Circuit.Axioma.Test (Verbosity (..), checkV)
import Circuit.Category (K (..))
import Circuit.Channel (Channel (..))
import Circuit.Parser.Framing (RowError (..))
import Circuit.Post (Post (..), pendingPost)
import Circuit.Post.Graph (nextStamp, toPosts)
import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar, threadDelay)
import Control.Exception (SomeException, displayException, try)
import Control.Monad (when)
import Data.List (sort)
import Data.Text qualified as T
import Data.Time (UTCTime)
import FreeAgent.Protocol.Bus (decodeLogStrict, stamperGraph)
import FreeAgent.Protocol.BusLog (initialiseStamper, postLocal, readLogStrict, stamperBody, withBusFiles)
import Numeric.Natural (Natural)
import System.Directory (removePathForcibly)
import System.FilePath ((</>))
import System.IO (IOMode (AppendMode), withFile)
import System.Timeout (timeout)

busTopic :: Verbosity -> IO [Bool]
busTopic verbosity = do
  when (verbosity == Axioms) $ putStrLn "incremental JSONL stamper"
  incrementalChecks <- do
    root <- tempRoot "free-agent-incremental-stamper"
    _ <- postLocal root (pendingPost ["seed"] ["seat"] "seed")
    initial <- initialiseStamper root
    let machine = stamperBody root
    committed <- runK (commit machine) (initial, pendingPost ["alice"] ["seat"] "one")
    (observed, graph) <- runK (emit machine) committed
    commitCheck <-
      checkV verbosity "incremental commits extend an initialised graph" $
        nextStamp (stamperGraph observed) == 2
          && map (snd . post) (toPosts graph) == ["seed", "one"]
    _ <- postLocal root (pendingPost ["external"] ["seat"] "external")
    (refreshed, externalGraph) <- runK (emit machine) observed
    emitCheck <-
      checkV verbosity "emit independently reconciles an external append" $
        nextStamp (stamperGraph refreshed) == 3
          && map (snd . post) (toPosts externalGraph) == ["seed", "one", "external"]
    final <- runK (commit machine) (refreshed, pendingPost ["bob"] ["seat"] "two")
    disk <- readLogStrict (root </> "log.jsonl")
    logCheck <-
      checkV verbosity "the incremental graph and complete JSONL log agree" $
        nextStamp (stamperGraph final) == 4
          && toPosts (stamperGraph final) == [fmap (ts,) p | (ts, p) <- disk]
    removePathForcibly root
    pure [commitCheck, emitCheck, logCheck]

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
    _ <- postLocal root (pendingPost ["seed"] ["seat"] "seed")
    started <- newEmptyMVar
    result <- newEmptyMVar
    early <- withBusFiles $ withFile (root </> "log.jsonl") AppendMode $ \_ -> do
      _ <- forkIO $ do
        putMVar started ()
        r <- try @SomeException (postLocal root (pendingPost ["writer"] ["seat"] "held"))
        putMVar result r
      takeMVar started
      threadDelay 50_000
      timeout 1_000_000 (takeMVar result)
    earlyCheck <- checkV verbosity "a same-process bus writer waits for an open log handle" $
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
    (posts :: [(UTCTime, Post Natural [] T.Text T.Text)]) <- readLogStrict (root </> "log.jsonl")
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
              ids <-
                mapM
                  ( \i ->
                      stamp . snd
                        <$> postLocal root (pendingPost ["w" <> T.pack (show w)] ["seat"] (T.pack (show (w, i))))
                  )
                  [1 .. iterations]
              putMVar done ids
        )
        (zip [1 :: Int ..] dones)
      mapM takeMVar dones
    checks <- case result of
      Nothing -> (: []) <$> checkV verbosity "lock stress completes within 60s" False
      Just collected -> do
        idsCheck <-
          checkV verbosity "locked appends return every unique file id exactly once" $
            sort (concat collected) == [0 .. total - 1]
        (posts :: [(UTCTime, Post Natural [] T.Text T.Text)]) <- readLogStrict (root </> "log.jsonl")
        postsCheck <-
          checkV verbosity "the file contains every locked append exactly once" $
            sort (map (stamp . snd) posts) == [0 .. total - 1]
        pure [idsCheck, postsCheck]
    removePathForcibly root
    pure checks
  pure (concat [incrementalChecks, decodeChecks, handleChecks, lockChecks])
