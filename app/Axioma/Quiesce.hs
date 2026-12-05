{-# LANGUAGE OverloadedStrings #-}

-- | tailLog draining + the quiescence Moore (Q1-Q5).
module Axioma.Quiesce
  ( quiesceTopic,
  )
where

import Axioma.Test (tempRoot)
import Circuit.Axioma.Test (Verbosity (..), checkV)
import Circuit.Channel (scanM_)
import Circuit.Parser.Framing (encodeRow)
import Circuit.Post (Post (..), pendingPost)
import Control.Concurrent (forkIO, killThread, modifyMVar_, newMVar, readMVar, threadDelay)
import Control.Monad (when)
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Time (UTCTime, defaultTimeLocale, parseTimeM)
import Free.Agent.Bus.File (Decision (..), Flow (..), QEvent (..), quiesceAgent, tailLog)
import Free.Agent.Mark (Mark (..), markGlyph, markOf)
import System.FilePath ((</>))

parseTimeText :: Text -> Maybe UTCTime
parseTimeText = parseTimeM True defaultTimeLocale "%Y-%m-%dT%H:%M:%S" . T.unpack

quiesceTopic :: Verbosity -> IO [Bool]
quiesceTopic verbosity = do
  -- tailLog reads complete lines only; a writer mid-append is left for the
  -- next drain. A callback that returns 'Halt' stops after the whole drained
  -- batch; control-within-batch belongs to Seat.Runtime, not this file tail.
  when (verbosity == Axioms) $ putStrLn "tailLog"
  tailChecks <- do
    root <- tempRoot "free-agent-tail-axioma"
    let path = root </> "log.jsonl"
        mkWirePost i ts f t b = case parseTimeText ts of
          Just ts' -> (ts', Post i [f] t [] b)
          Nothing -> error $ "bad timestamp: " <> show ts
        frame i ts f t b = encodeRow (mkWirePost i ts f t b)
    -- Write one complete line and one partial line (no trailing newline).
    TIO.writeFile
      path
      ( frame 0 "2026-08-05T00:00:00" "human" ["test"] "one"
          <> "\n"
          <> frame 1 "2026-08-05T00:00:01" "human" ["test"] "two"
      )
    collected <- newMVar []
    tid <-
      forkIO $
        tailLog path ["test"] 0 Nothing $ \storedBatch -> do
          modifyMVar_ collected (pure . (storedBatch :))
          pure (if any ((== "halt") . post . snd) storedBatch then Halt else Continue)
    -- Wait for the initial drain to finish before appending.
    threadDelay 200000
    initial <- readMVar collected
    initialCheck <-
      checkV verbosity "offset drain: the complete line is delivered, the partial line is not" $
        map (post . snd) (concat (reverse initial)) == ["one"]
    -- Complete the partial line and append a halt plus one more post.
    TIO.appendFile
      path
      ( "\n"
          <> frame 2 "2026-08-05T00:00:02" "human" ["test"] "halt"
          <> "\n"
          <> frame 3 "2026-08-05T00:00:03" "human" ["test"] "four"
          <> "\n"
      )
    -- Wait for fsnotify to wake the drain and for the halt to stop the loop.
    threadDelay 1000000
    killThread tid
    final <- readMVar collected
    let bodies = map (post . snd) (concat (reverse final))
    finalChecks <-
      sequence
        [ checkV verbosity "partial trailing line is delivered once it is completed" $
            bodies == ["one", "two", "halt", "four"],
          checkV verbosity "a batch halt presents the complete drained batch before stopping" $
            "four" `elem` bodies
        ]
    pure (initialCheck : finalChecks)

  -- Pure event-sequence tests over the quiescence machine; no wall clock in
  -- the room. Tick = an empty cycle ends with nothing addressed delivered;
  -- Delivered = an addressed post drained; Activity = chatter to other seats.
  when (verbosity == Axioms) $ putStrLn "quiesceAgent"
  quiesceChecks <- do
    let n = 3
        sys = quiesceAgent n
        run = scanM_ sys 0
        outsN = run (replicate n Tick)
        outsNm1 = run (replicate (n - 1) Tick)
        rearmed = run [Tick, Tick, Delivered, Tick, Tick, Tick]
        afterDelivered = run (Delivered : replicate n Tick)
    -- Q1 catches a startup drain counted as a tick: that machine stands down
    -- at n-1. Q2 catches reset-on-any-signal, which starves under chatter.
    -- Q3 catches Delivered-as-no-op; Q4 catches an initial state that drops a
    -- delivery before the first tick. Q5 catches a StandDown glyph laundering
    -- the Timeout verdict.
    eventChecks <-
      sequence
        [ checkV verbosity "Q1 silent bus: Tick × n stands down; Tick × (n-1) does not" $
            isJust (outsN !! (n - 1)) && isNothing (outsNm1 !! (n - 2)),
          checkV verbosity "Q2 chatter: Activity between ticks neither stalls nor resets" $
            isJust (last (run [Tick, Activity, Tick, Activity, Tick])),
          checkV verbosity "Q2 chatter: Activity alone never stands down" $
            all isNothing (run (replicate (n + 1) Activity)),
          checkV verbosity "Q3 delivered resets: a delivery blocks stand-down" $
            all isNothing (run [Tick, Tick, Delivered, Tick, Tick]),
          checkV verbosity "Q3 delivered resets: the count re-arms and stands down again" $
            isNothing (rearmed !! 4) && isJust (rearmed !! 5),
          checkV verbosity "Q4 a delivery before the first tick is honored" $
            all isNothing (run (Delivered : replicate (n - 1) Tick)),
          checkV verbosity "Q4 after a delivery, n fresh ticks stand down" $
            all isNothing (init afterDelivered) && isJust (last afterDelivered)
        ]
    verdictChecks <- case outsN !! (n - 1) of
      Just d ->
        sequence
          [ checkV verbosity "Q5 the verdict carries Timeout, not StandDown" $
              markOf (pendingPost ["seat"] ["boss"] (decisionBody d) 0) == Just Timeout
                && markOf (pendingPost ["seat"] ["boss"] (decisionBody d) 0) /= Just StandDown,
            checkV verbosity "Q5 the verdict names the cycle count" $
              decisionBody d == markGlyph Timeout <> " standing down after 3 empty cycles"
          ]
      Nothing -> (: []) <$> checkV verbosity "Q5 a verdict was reached" False
    pure (eventChecks <> verdictChecks)
  pure (tailChecks <> quiesceChecks)
