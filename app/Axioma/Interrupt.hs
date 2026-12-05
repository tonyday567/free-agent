{-# LANGUAGE OverloadedStrings #-}

-- | The interrupted handler (Z1) and the failed delivery (Z2).
--
-- The census of 5-6 Nov 2026 (coffee\/loom\/scully-agent-deaths.md) measured one
-- class repeatedly: macOS idle sleep outlives the host's 300s session turn
-- lease, the host interrupts the turn, the backend exits 130, and free-agent
-- read that as a seat death.  Seat @yang@ on 31 Oct 2026 reads the other half:
-- four resumed attempts of the same session, 1,196s to 5,550s, every one ending
-- in the same interruption, because a resumed session inherits the cut-off turn.
--
-- Z1 — an interruption is the host's, not the turn's work: the batch is retried
-- once in a FRESH session (no resume, the stored id dropped first) and never in
-- the session that was cut off.  Two invocations, not four.
--
-- Z2 — a delivery that fails is retried once, then relayed and skipped, so a
-- backend failure cannot end a seat.  Explicit cancellation and a decided quiet
-- still do, and a halt decided by one batch admits no work drained behind it.
--
-- The witnesses use pure classifiers and direct in-memory turns through the
-- real runner paths, because the claims are about how many times the loop
-- invokes and what it commits. The cursor is read back from the bus, and the
-- assertions are those invocation counts and durable states.
module Axioma.Interrupt
  ( interruptTopic,
  )
where

import Axioma.Common (assert, pendingPost, tempRoot)
import Circuit.Post (PendingPost, Post (..))
import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar, threadDelay)
import Control.Exception (throwIO)
import Control.Monad (void)
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Free.Agent.Agent (actionAgent, runAgentLoop)
import Free.Agent.Bus (postLocal)
import Free.Agent.Bus.File (readCursor, writeCursor)
import Free.Agent.Cli (cliCeiling, cliInterrupted)
import Free.Agent.Delivery
  ( Turn (..),
    TurnCeiling (..),
    TurnMetrics (..),
    TurnResult (..),
    awaitTurn,
    newDeliveryGrant,
  )
import Free.Agent.Mark (Mark (..), markGlyph)
import Numeric.Natural (Natural)
import System.Directory (doesFileExist)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Timeout (timeout)

-- ---------------------------------------------------------------------------
-- Shared log evidence
-- ---------------------------------------------------------------------------

linesOf :: FilePath -> IO [Text]
linesOf path = do
  exists <- doesFileExist path
  if exists then filter (not . T.null) . T.lines <$> TIO.readFile path else pure []

-- | A handler whose turn was stopped at the host budget.
ceilingTurn :: String -> Turn [PendingPost Natural [] Text Text]
ceilingTurn why =
  Turn
    { awaitTurn = throwIO (TurnCeiling (T.pack why)),
      cancelTurn = pure (),
      turnMetrics = pure (TurnMetrics False False 0)
    }

-- ---------------------------------------------------------------------------
-- Z2 helpers
-- ---------------------------------------------------------------------------

settledTurn :: [PendingPost Natural [] Text Text] -> Turn [PendingPost Natural [] Text Text]
settledTurn ps =
  Turn
    { awaitTurn = pure (TurnResponse ps),
      cancelTurn = pure (),
      turnMetrics = pure (TurnMetrics False False 0)
    }

failingTurn :: String -> Turn [PendingPost Natural [] Text Text]
failingTurn why =
  Turn
    { awaitTurn = ioError (userError why),
      cancelTurn = pure (),
      turnMetrics = pure (TurnMetrics False False 0)
    }

cancelledTurn :: Turn [PendingPost Natural [] Text Text]
cancelledTurn =
  Turn
    { awaitTurn = pure TurnCancelled,
      cancelTurn = pure (),
      turnMetrics = pure (TurnMetrics False False 0)
    }

-- | Bounded wait for the cursor to reach n.
awaitCursor :: FilePath -> Text -> Int -> IO Bool
awaitCursor root name n = go (500 :: Int)
  where
    go 0 = pure False
    go k = do
      c <- readCursor root name
      if c >= fromIntegral n then pure True else threadDelay 20000 >> go (k - 1)

-- | Bounded wait for the seat to have relayed n skipped batches.
awaitRelays :: FilePath -> Int -> IO Bool
awaitRelays root n = go (500 :: Int)
  where
    go 0 = pure False
    go k = do
      text <- TIO.readFile (root </> "log.jsonl")
      if T.count "batch skipped" text >= n then pure True else threadDelay 20000 >> go (k - 1)

interruptTopic :: IO ()
interruptTopic = do
  -------------------------------------------------------------------------
  -- Z1 · the interrupted handler
  -------------------------------------------------------------------------
  putStrLn "the interrupted handler (Z1)"
  assert "Z1a exit 130 and the interruption words are both interruptions" $
    cliInterrupted (ExitFailure 130) ""
      && cliInterrupted ExitSuccess "Operation interrupted: waiting for model response (4.8s elapsed)."
  assert "Z1b an ordinary failure is not an interruption" $
    not (cliInterrupted (ExitFailure 1) "transient backend error")
      && not (cliInterrupted (ExitFailure 143) "killed")
  -------------------------------------------------------------------------
  -- Z2 · the failed delivery
  -------------------------------------------------------------------------
  putStrLn "the failed delivery (Z2)"
  -- A batch that fails twice is relayed and skipped; new mail is still served.
  rootD <- tempRoot "free-agent-skip-batch"
  writeCursor rootD "seat" 0
  _ <- postLocal rootD (pendingPost ["human"] ["seat"] "first")
  seenD <- newIORef ([] :: [Text])
  attemptsD <- newIORef (0 :: Int)
  doneD <- newEmptyMVar
  grantD <- newDeliveryGrant 100
  let handlerD storedBatch = do
        modifyIORef' seenD (++ map (post . snd) storedBatch)
        n <- readIORef attemptsD
        writeIORef attemptsD (n + 1)
        if n < 2 then pure (failingTurn "backend down") else pure (settledTurn [])
  _ <- forkIO (runAgentLoop "seat" ["seat"] rootD Nothing grantD (actionAgent handlerD) >> putMVar doneD ())
  skippedD <- awaitRelays rootD 1
  _ <- postLocal rootD (pendingPost ["human"] ["seat"] "second")
  answeredD <- awaitCursor rootD "seat" 3
  aliveD <- fmap (isNothing) (timeout 2000000 (takeMVar doneD))
  attempts <- readIORef attemptsD
  seen <- readIORef seenD
  assert ("Z2a a failing batch costs two attempts (attempts " <> show attempts <> ")") (attempts == 3)
  assert "Z2b the failed batch is relayed as a skip" skippedD
  assert "Z2c the seat survives a failed delivery" aliveD
  assert ("Z2d later mail is still answered after the skip (seen " <> show seen <> ")") $
    answeredD && "second" `elem` seen && length (filter (== "first") seen) == 2
  -- An interruption cannot duplicate publication: a delivery that fails once
  -- and settles on the retry publishes one reply for the batch, once.
  rootK <- tempRoot "free-agent-retry-single-publish"
  writeCursor rootK "seat" 0
  _ <- postLocal rootK (pendingPost ["human"] ["seat"] "work")
  attemptsK <- newIORef (0 :: Int)
  doneK <- newEmptyMVar
  grantK <- newDeliveryGrant 100
  let handlerK _ = do
        n <- readIORef attemptsK
        writeIORef attemptsK (n + 1)
        if n == 0
          then pure (failingTurn "backend down")
          else pure (settledTurn [pendingPost ["seat"] ["human"] "one reply"])
  _ <- forkIO (runAgentLoop "seat" ["seat"] rootK Nothing grantK (actionAgent handlerK) >> putMVar doneK ())
  committed <- awaitCursor rootK "seat" 1
  logK <- linesOf (rootK </> "log.jsonl")
  assert "Z2m a batch that fails once and settles publishes exactly one reply" $
    committed && length (filter (T.isInfixOf "one reply") logK) == 1
  -- Explicit cancellation still halts, with the mail left behind the cursor.
  rootE <- tempRoot "free-agent-cancel-halts"
  writeCursor rootE "seat" 0
  _ <- postLocal rootE (pendingPost ["human"] ["seat"] "go")
  doneE <- newEmptyMVar
  grantE <- newDeliveryGrant 100
  callsE <- newIORef (0 :: Int)
  let handlerE _ = modifyIORef' callsE (+ 1) >> pure cancelledTurn
  _ <- forkIO (runAgentLoop "seat" ["seat"] rootE Nothing grantE (actionAgent handlerE) >> putMVar doneE ())
  exitedE <- fmap (isJust) (timeout 5000000 (takeMVar doneE))
  cursorE <- readCursor rootE "seat"
  assert "Z2e explicit cancellation still halts the loop" exitedE
  assert ("Z2f and leaves the mail behind the cursor (cursor " <> show cursorE <> ")") (cursorE == 0)
  -- A decided quiet still halts, and commits the batch it decided on.
  rootF <- tempRoot "free-agent-standdown-halts"
  writeCursor rootF "seat" 0
  _ <- postLocal rootF (pendingPost ["human"] ["seat"] "go")
  doneF <- newEmptyMVar
  grantF <- newDeliveryGrant 100
  let handlerF _ = pure (settledTurn [pendingPost ["seat"] [] (markGlyph StandDown)])
  _ <- forkIO (runAgentLoop "seat" ["seat"] rootF Nothing grantF (actionAgent handlerF) >> putMVar doneF ())
  exitedF <- fmap (isJust) (timeout 5000000 (takeMVar doneF))
  cursorF <- readCursor rootF "seat"
  assert "Z2g a StandDown reply still halts the loop" exitedF
  assert ("Z2h and commits the batch it decided on (cursor " <> show cursorF <> ")") (cursorF == 1)
  -- Three consecutive skips mean a broken seat, not broken mail: it stands down.
  rootG <- tempRoot "free-agent-skip-three"
  writeCursor rootG "seat" 0
  doneG <- newEmptyMVar
  grantG <- newDeliveryGrant 100
  let handlerG _ = pure (failingTurn "backend down")
  _ <- forkIO (runAgentLoop "seat" ["seat"] rootG Nothing grantG (actionAgent handlerG) >> putMVar doneG ())
  okA <- postThenSkip rootG "one" 1
  okB <- postThenSkip rootG "two" 2
  okC <- postThenSkip rootG "three" 3
  let threeSkips = okA && okB && okC
  exitedG <- fmap (isJust) (timeout 5000000 (takeMVar doneG))
  assert "Z2i three consecutive skips stand the seat down" (threeSkips && exitedG)
  -- The already-drained batch: a halt decided by one batch admits no work from
  -- a batch drained behind it (the ~/net race: 103s and 768s of post-halt work).
  rootH <- tempRoot "free-agent-halt-fence"
  writeCursor rootH "seat" 0
  _ <- postLocal rootH (pendingPost ["human"] ["seat"] "first")
  seenH <- newIORef ([] :: [Text])
  doneH <- newEmptyMVar
  grantH <- newDeliveryGrant 100
  let handlerH storedBatch = do
        modifyIORef' seenH (++ map (post . snd) storedBatch)
        -- Append the next batch while this one still holds the drain lock.
        void (postLocal rootH (pendingPost ["human"] ["seat"] "late"))
        threadDelay 400000
        pure (settledTurn [pendingPost ["seat"] [] (markGlyph StandDown)])
  _ <- forkIO (runAgentLoop "seat" ["seat"] rootH Nothing grantH (actionAgent handlerH) >> putMVar doneH ())
  exitedH <- fmap (isJust) (timeout 6000000 (takeMVar doneH))
  threadDelay 500000
  seenH' <- readIORef seenH
  cursorH <- readCursor rootH "seat"
  assert ("Z2j the batch drained behind the halt never reaches the handler (seen " <> show seenH' <> ")") $
    seenH' == ["first"]
  assert "Z2k the halt decided by one batch stops the loop" exitedH
  assert ("Z2l and it leaves the cursor at the decided batch (cursor " <> show cursorH <> ")") (cursorH == 1)
  -------------------------------------------------------------------------
  -- Z3 · the tool-iteration ceiling
  -------------------------------------------------------------------------
  putStrLn "the tool-iteration ceiling (Z3)"
  -- The classification is the CLI's own verdict, not its prose.
  assert "Z3a exit 2 with a partial verdict is a ceiling" $
    cliCeiling (ExitFailure 2) ("partial work\nturn_partial:true\nturn_exit_reason:max_iterations_reached(500)")
  assert "Z3b exit 2 without the partial verdict is an ordinary failure" $
    not (cliCeiling (ExitFailure 2) "provider error\nturn_partial:false\nturn_exit_reason:provider_error")
  assert "Z3c an interruption, a plain failure and a success are never ceilings" $
    not (cliCeiling (ExitFailure 130) "turn_partial:true")
      && not (cliCeiling (ExitFailure 1) "turn_partial:true")
      && not (cliCeiling ExitSuccess "turn_partial:true")
  -- The batch: committed once, never replayed, and the seat lives.
  rootN <- tempRoot "free-agent-ceiling-commit"
  writeCursor rootN "seat" 0
  _ <- postLocal rootN (pendingPost ["human"] ["seat"] "first")
  callsN <- newIORef (0 :: Int)
  doneN <- newEmptyMVar
  grantN <- newDeliveryGrant 100
  let handlerN _ = do
        n <- readIORef callsN
        writeIORef callsN (n + 1)
        if n == 0 then pure (ceilingTurn "max_iterations_reached(500)") else pure (settledTurn [])
  _ <- forkIO (runAgentLoop "seat" ["seat"] rootN Nothing grantN (actionAgent handlerN) >> putMVar doneN ())
  committedN <- awaitCursor rootN "seat" 1
  _ <- postLocal rootN (pendingPost ["human"] ["seat"] "second")
  answeredN <- awaitCursor rootN "seat" 3
  aliveN <- fmap isNothing (timeout 2000000 (takeMVar doneN))
  calls <- readIORef callsN
  logN <- linesOf (rootN </> "log.jsonl")
  assert ("Z3i the ceiling batch is committed and only later mail is presented (handler calls " <> show calls <> ")") (committedN && calls == 2)
  assert "Z3j its senders are told the batch closed without a reply" (any (T.isInfixOf "tool-iteration ceiling") logN)
  assert "Z3k and the seat answers the next batch" (answeredN && aliveN)
  -- Publication that happened outside the runner is not duplicated by a replay.
  rootO <- tempRoot "free-agent-ceiling-single-publish"
  writeCursor rootO "seat" 0
  _ <- postLocal rootO (pendingPost ["human"] ["seat"] "work")
  callsO <- newIORef (0 :: Int)
  doneO <- newEmptyMVar
  grantO <- newDeliveryGrant 100
  let handlerO _ = do
        modifyIORef' callsO (+ 1)
        void (postLocal rootO (pendingPost ["seat"] ["human"] "published outside the runner"))
        pure (ceilingTurn "max_iterations_reached(500)")
  _ <- forkIO (runAgentLoop "seat" ["seat"] rootO Nothing grantO (actionAgent handlerO) >> putMVar doneO ())
  committedO <- awaitCursor rootO "seat" 1
  callsO' <- readIORef callsO
  logO <- linesOf (rootO </> "log.jsonl")
  assert "Z3l a reply published outside the runner is not duplicated on a ceiling" $
    committedO && callsO' == 1 && length (filter (T.isInfixOf "published outside the runner") logO) == 1

-- | Post one more batch and wait until the seat has relayed n skips in total.
postThenSkip :: FilePath -> Text -> Int -> IO Bool
postThenSkip root label n = do
  _ <- postLocal root (pendingPost ["human"] ["seat"] label)
  awaitRelays root n
