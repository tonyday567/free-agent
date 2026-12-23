{-# LANGUAGE OverloadedStrings #-}

-- | Runner-tail notification machine witnesses over scratch buses and scripted
-- callbacks. No seat delivery, provider session, or live harness participates.
module Axioma.Protocol.RunnerTail
  ( runnerTailTopic,
  )
where

import Axioma.Run (check)
import Axioma.Test (tempRoot)
import Bus.Cli (BusCommand (..), busParser)
import Bus.Log (BPost', OBusPost, Stamper, loadLog)
import Bus.Post (Post (..), unStamped)
import Bus.State (defaultBoardState, loadBoardState, saveBoardState, writeCursor, writeTransaction)
import Circuit.Category (K (..))
import Circuit.Channel (Step (..))
import Control.Concurrent (forkIO, killThread, newEmptyMVar, putMVar, takeMVar, threadDelay, throwTo)
import Control.Exception (AsyncException (UserInterrupt))
import Control.Monad (foldM)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.Maybe (fromMaybe)
import Data.Text qualified as T
import Data.Time (UTCTime)
import FreeAgent.Bus.File (Flow (..))
import FreeAgent.Bus.Log (commitPost)
import FreeAgent.Bus.Runner
  ( CallbackResult (..),
    RunnerNotification (..),
    RunnerStart (..),
    RunnerStop (..),
    RunnerTail (..),
    runRunnerTail,
  )
import Options.Applicative (ParserResult (..), defaultPrefs, execParserPure, info)
import System.Timeout (timeout)

commitOne :: FilePath -> Stamper UTCTime -> OBusPost -> IO (Stamper UTCTime, BPost')
commitOne root state open = runK (step (commitPost root)) (state, open)

commitAll :: FilePath -> Stamper UTCTime -> [OBusPost] -> IO (Stamper UTCTime, [BPost'])
commitAll root initial = foldM commitOpen (initial, [])
  where
    commitOpen (current, entries) open = do
      (next, stored) <- commitOne root current open
      pure (next, entries <> [stored])

recorded ::
  IORef [RunnerNotification] ->
  (RunnerNotification -> CallbackResult) ->
  RunnerNotification ->
  IO CallbackResult
recorded seen decide notification = do
  modifyIORef' seen (<> [notification])
  pure (decide notification)

notificationId :: RunnerNotification -> Int
notificationId = fromMaybe 0 . node . snd . notificationEntry

notificationBody :: RunnerNotification -> T.Text
notificationBody = post . snd . notificationEntry

runnerTailTopic :: IO [Bool]
runnerTailTopic =
  concat
    <$> sequence
      [ tipWitness,
        replayWitness,
        failureWitness,
        interruptWitness,
        cliWitness
      ]

tipWitness :: IO [Bool]
tipWitness = do
  putStrLn "runner-tail committed tip and independent state"
  root <- tempRoot "free-agent-runner-tip"
  empty <- loadLog root
  (withHistory, _) <- commitOne root empty (unStamped ["human"] ["runner"] [] "history")
  (withOther, _) <- commitOne root withHistory (unStamped ["human"] ["other"] [] "unaddressed")
  (_, fresh) <- commitOne root withOther (unStamped ["alice"] ["runner", "audit"] [0] "fresh")
  let before = writeTransaction "runner" 41 (writeCursor "runner" 0 defaultBoardState)
  saved <- saveBoardState root before
  seen <- newIORef []
  result <-
    timeout 5_000_000 $
      runRunnerTail root ["runner"] RunnerTip withHistory $
        recorded seen (const (CallbackAccepted Halt))
  observed <- readIORef seen
  after <- loadBoardState root
  sequence
    [ check "the default cursor skips history and unaddressed posts" $
        observed == [RunnerNotification fresh],
      check "an accepted notification halts after advancing only the runner cursor" $
        result == Just (RunnerTail 3 Nothing (Just RunnerShutdown))
          && map notificationId observed == [2],
      check "the complete committed identity, ancestry, route, and metadata reach the callback" $
        map notificationEntry observed == [fresh],
      check "runner observation never touches seat cursors or postal transactions" $
        saved == Right () && after == Right before
    ]

replayWitness :: IO [Bool]
replayWitness = do
  putStrLn "runner-tail explicit replay and committed order"
  root <- tempRoot "free-agent-runner-replay"
  empty <- loadLog root
  (committed, entries) <-
    commitAll
      root
      empty
      [ unStamped ["human"] ["runner"] [] "old",
        unStamped ["human"] ["other"] [] "skip one",
        unStamped ["alice"] ["runner"] [0] "first",
        unStamped ["human"] ["other"] [] "skip two",
        unStamped ["bob"] ["runner", "audit"] [2, 0] "second",
        unStamped ["carol"] ["runner"] [4] "after halt"
      ]
  case entries of
    [old, _, first, _, second, after] -> do
      seen <- newIORef []
      let decide notification =
            CallbackAccepted $ if notificationBody notification == "second" then Halt else Continue
      result <-
        timeout 5_000_000 $
          runRunnerTail root ["runner"] (ReplayFrom 2) committed (recorded seen decide)
      observed <- readIORef seen
      sequence
        [ check "explicit replay starts at its next-post cursor" $
            RunnerNotification old `notElem` observed
              && all ((>= 2) . notificationId) observed,
          check "multi-post delivery is filtered, ordered, and exact" $
            observed == map RunnerNotification [first, second]
              && map notificationId observed == [2, 4],
          check "accepted halt leaves later committed posts unobserved" $
            RunnerNotification after `notElem` observed
              && result == Just (RunnerTail 5 Nothing (Just RunnerShutdown))
        ]
    _ -> sequence [check "replay fixture commits six entries" False]

failureWitness :: IO [Bool]
failureWitness = do
  putStrLn "runner-tail callback failure and resumption"
  root <- tempRoot "free-agent-runner-failure"
  empty <- loadLog root
  (committed, entries) <-
    commitAll
      root
      empty
      [ unStamped ["alice"] ["runner"] [] "before",
        unStamped ["bob"] ["runner"] [0] "reject",
        unStamped ["carol"] ["runner"] [1] "after"
      ]
  case entries of
    [before, rejected, after] -> do
      seen <- newIORef []
      let decide notification = case notificationBody notification of
            "reject" -> CallbackFailure "scripted rejection"
            _ -> CallbackAccepted Continue
      failed <-
        timeout 5_000_000 $
          runRunnerTail root ["runner"] (ReplayFrom 0) committed (recorded seen decide)
      failedSeen <- readIORef seen
      failureChecks <-
        sequence
          [ check "callback rejection retains the exact pending post and does not accept later posts" $
              failed == Just (RunnerTail 1 (Just (RunnerNotification rejected)) (Just (RunnerFailed "scripted rejection")))
                && failedSeen == map RunnerNotification [before, rejected],
            check "the failed notification, rather than the following post, owns the resume cursor" $
              fmap runnerCursor failed == Just 1
          ]
      resumeChecks <- case failed of
        Nothing -> sequence [check "the failed follower stops with resumable state" False]
        Just final -> do
          resumedSeen <- newIORef []
          let resume notification =
                CallbackAccepted $ if notificationBody notification == "after" then Halt else Continue
          resumed <-
            timeout 5_000_000 $
              runRunnerTail root ["runner"] (ReplayFrom (runnerCursor final)) committed (recorded resumedSeen resume)
          observed <- readIORef resumedSeen
          sequence
            [ check "resumption offers the failed post once, then preserves committed order" $
                observed == map RunnerNotification [rejected, after]
                  && resumed == Just (RunnerTail 3 Nothing (Just RunnerShutdown))
            ]
      exceptionSeen <- newIORef []
      exception <-
        timeout 5_000_000 $
          runRunnerTail root ["runner"] (ReplayFrom 1) committed $ \notification -> do
            modifyIORef' exceptionSeen (<> [notification])
            ioError (userError "scripted exception")
      thrown <- readIORef exceptionSeen
      exceptionCheck <-
        check "a synchronous callback exception becomes failure with the selected post still pending" $
          thrown == [RunnerNotification rejected]
            && case exception of
              Just (RunnerTail 1 (Just (RunnerNotification entry)) (Just (RunnerFailed why))) ->
                entry == rejected && "scripted exception" `T.isInfixOf` why
              _ -> False
      pure (failureChecks <> resumeChecks <> [exceptionCheck])
    _ -> sequence [check "failure fixture commits three entries" False]

interruptWitness :: IO [Bool]
interruptWitness = do
  putStrLn "runner-tail interruption and shutdown"
  root <- tempRoot "free-agent-runner-interrupt"
  empty <- loadLog root
  (committed, selected) <- commitOne root empty (unStamped ["alice"] ["runner"] [] "interrupt")
  seen <- newIORef []
  interrupted <-
    timeout 5_000_000 $
      runRunnerTail root ["runner"] (ReplayFrom 0) committed $
        recorded seen (const (CallbackInterrupted "scripted interrupt"))
  callbackSeen <- readIORef seen
  callbackChecks <-
    sequence
      [ check "callback interruption exposes the unaccepted notification and its cursor" $
          interrupted == Just (RunnerTail 0 (Just (RunnerNotification selected)) (Just (RunnerInterrupted "scripted interrupt")))
            && callbackSeen == [RunnerNotification selected]
      ]
  resumedSeen <- newIORef []
  resumed <-
    timeout 5_000_000 $
      runRunnerTail root ["runner"] (ReplayFrom 0) committed $
        recorded resumedSeen (const (CallbackAccepted Halt))
  resumeSeen <- readIORef resumedSeen
  resumeCheck <-
    check "an interrupted selected post remains deliverable after restart" $
      resumeSeen == [RunnerNotification selected]
        && resumed == Just (RunnerTail 1 Nothing (Just RunnerShutdown))
  idleSeen <- newIORef []
  done <- newEmptyMVar
  tid <-
    forkIO $
      runRunnerTail root ["runner"] RunnerTip committed (recorded idleSeen (const (CallbackAccepted Continue)))
        >>= putMVar done
  threadDelay 50_000
  throwTo tid UserInterrupt
  external <- timeout 5_000_000 (takeMVar done)
  case external of
    Nothing -> killThread tid
    Just _ -> pure ()
  idleObserved <- readIORef idleSeen
  externalCheck <-
    check "asynchronous interruption is typed while idle and invents no pending post" $
      idleObserved == []
        && case external of
          Just (RunnerTail 1 Nothing (Just (RunnerInterrupted _))) -> True
          _ -> False
  pure (callbackChecks <> [resumeCheck, externalCheck])

cliWitness :: IO [Bool]
cliWitness = do
  putStrLn "runner-tail CLI surface"
  let parseFlags = execParserPure defaultPrefs (info busParser mempty)
  sequence
    [ check "bus notify defaults to the committed tip" $
        case parseFlags ["notify", "--root", "scratch", "runner", "ops"] of
          Success (NotifyCommand "scratch" ["runner", "ops"] Nothing) -> True
          _ -> False,
      check "bus notify --since is the explicit replay choice" $
        case parseFlags ["notify", "--root", "scratch", "runner", "--since", "0"] of
          Success (NotifyCommand "scratch" ["runner"] (Just 0)) -> True
          _ -> False
    ]
