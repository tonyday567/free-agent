{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

-- | File-log lock and same-process handle-exclusion witnesses.
module Axioma.Lifecycle
  ( lifecycleTopic,
  )
where

import Axioma.Test (tempRoot)
import Circuit.Axioma.Test (Verbosity (..), checkV)
import Circuit.Parser.Framing (TimedPost)
import Circuit.Post (pendingPost, stamp)
import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar, threadDelay)
import Control.Exception (SomeException, displayException, try)
import Control.Monad (when)
import Data.List (sort)
import Data.Text qualified as T
import Free.Agent.Bus (postLocal, readLogStrict, withBusFiles)
import System.Directory (removePathForcibly)
import System.FilePath ((</>))
import System.IO (IOMode (AppendMode), withFile)
import System.Timeout (timeout)

lifecycleTopic :: Verbosity -> IO [Bool]
lifecycleTopic verbosity = do
  -- A bus-path handle held in this process excludes another bus-path writer.
  -- The contender must wait for handle release rather than interleaving an
  -- open/write window with the holder.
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
    (posts :: [TimedPost]) <- readLogStrict (root </> "log.jsonl")
    postsCheck <-
      checkV verbosity "both posts survive the excluded handle windows" $
        length posts == 2
    removePathForcibly root
    pure ([earlyCheck] <> errorChecks <> [settledCheck, postsCheck])

  -- Concurrent locked appends assign unique file-positional ids and lose no
  -- posts. This tests the file kernel itself, without a persister or image.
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
        (posts :: [TimedPost]) <- readLogStrict (root </> "log.jsonl")
        postsCheck <-
          checkV verbosity "the file contains every locked append exactly once" $
            sort (map (stamp . snd) posts) == [0 .. total - 1]
        pure [idsCheck, postsCheck]
    removePathForcibly root
    pure checks
  pure (handleChecks <> lockChecks)
