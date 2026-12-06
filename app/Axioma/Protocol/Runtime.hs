{-# LANGUAGE OverloadedStrings #-}

module Axioma.Protocol.Runtime
  ( runtimeTopic,
  )
where

import Axioma.Test (tempRoot)
import Circuit.Axioma.Test (Verbosity (..), checkV)
import Circuit.Category (K (..))
import Circuit.Channel (Channel (Channel))
import Control.Exception (bracket)
import Control.Monad (when)
import Data.Text qualified as T
import FreeAgent.Agent (actionAgent)
import FreeAgent.Backend (commandBackend)
import FreeAgent.Protocol.Bus (readFileStrict)
import FreeAgent.Protocol.Runtime
  ( AfterTurn (..),
    RuntimeAgents (..),
    RuntimeError (..),
    Seat (..),
    runSeat,
  )
import GHC.IO.Handle (hDuplicate, hDuplicateTo)
import System.Directory (removePathForcibly)
import System.FilePath ((</>))
import System.IO (IOMode (WriteMode), hClose, hFlush, stderr, withFile)

runtimeTopic :: Verbosity -> IO [Bool]
runtimeTopic verbosity = do
  when (verbosity == Axioms) $ putStrLn "runtime error boundary"
  root <- tempRoot "free-agent-runtime-error"
  let agents =
        RuntimeAgents
          { runtimeCheckpoint = actionAgent (\_ -> ioError (userError "checkpoint called before startup")),
            runtimeReport = actionAgent (\_ -> ioError (userError "report called before startup"))
          }
      seat = Seat "seat" ["seat"] root (commandBackend "/bin/echo" []) (Channel (K (\_ -> pure "")) (K (const (pure (CarryOn, [])))))
  (result, errorOutput) <- captureStderr root (runSeat agents (Left "bad snapshot") seat)
  verdict <-
    checkV verbosity "a load failure is an Either with no library stderr" $
      result == Left (RuntimeLoadError "bad snapshot") && T.null errorOutput
  removePathForcibly root
  pure [verdict]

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
