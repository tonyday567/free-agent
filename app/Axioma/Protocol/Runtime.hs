{-# LANGUAGE OverloadedStrings #-}

module Axioma.Protocol.Runtime
  ( runtimeTopic,
  )
where

import Axioma.Test (tempRoot)
import Circuit.Axioma.Test (Verbosity (..), checkV)
import Circuit.Category (K (..))
import Circuit.Channel (Channel (Channel))
import Circuit.Post (pendingPost, post)
import Control.Concurrent (newChan, readChan, writeChan)
import Control.Concurrent.Async (link, withAsync)
import Control.Exception (bracket)
import Control.Monad (when)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import FreeAgent.Backend (commandBackend)
import FreeAgent.Protocol.BusLog (postLocal, readFileStrict, readLogStrict)
import FreeAgent.Protocol.BusSnapshot (saveBusState)
import FreeAgent.Protocol.BusState (defaultBusState, readActiveBatch, readCursorAll, readTransaction)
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
import System.Directory (removePathForcibly)
import System.FilePath ((</>))
import System.IO (IOMode (WriteMode), hClose, hFlush, stderr, withFile)
import System.Timeout (timeout)

runtimeTopic :: Verbosity -> IO [Bool]
runtimeTopic verbosity = do
  when (verbosity == Axioms) $ putStrLn "runtime error boundary"
  root <- tempRoot "free-agent-runtime-error"
  let agents =
        RuntimeAgents
          { runtimeCheckpoint =
              Channel
                (K (pure . fst))
                (K (\bus -> (bus,) <$> ioError (userError "checkpoint called before startup"))),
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
              Channel
                (K (pure . fst))
                ( K $ \bus -> do
                    saved <- saveBusState deliveryRoot bus
                    writeChan checkpoints bus
                    pure (bus, saved)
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
    _ <- postLocal deliveryRoot (pendingPost ["probe"] ["seat"] "one")
    first <- awaitCursor 1
    _ <- postLocal deliveryRoot (pendingPost ["probe"] ["seat"] "two")
    second <- awaitCursor 3
    stored <- readLogStrict (deliveryRoot </> "log.jsonl")
    pure (first, second, stored)
  deliveryVerdict <-
    checkV verbosity "refreshed command seat settles consecutive turns" $
      case observed of
        Just (first, second, stored) ->
          readTransaction first "seat" == Just 1
            && readActiveBatch first "seat" == Nothing
            && readTransaction second "seat" == Just 3
            && readActiveBatch second "seat" == Nothing
            && map (post . snd) stored == ["one", "one", "two", "two"]
        Nothing -> False
  removePathForcibly deliveryRoot
  pure [verdict, deliveryVerdict]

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
