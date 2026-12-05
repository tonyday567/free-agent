{-# LANGUAGE OverloadedStrings #-}

-- | The quiescence Moore (Q1-Q5).
module Axioma.Protocol.Quiesce
  ( quiesceTopic,
  )
where

import Circuit.Axioma.Test (Verbosity (..), checkV)
import Circuit.Channel (scanM_)
import Circuit.Post (pendingPost)
import Control.Monad (when)
import Data.Maybe (isJust, isNothing)
import FreeAgent.Protocol.Mark (Mark (..), markGlyph, markOf)
import FreeAgent.Protocol.Quiesce (Decision (..), QEvent (..), quiesceAgent)

quiesceTopic :: Verbosity -> IO [Bool]
quiesceTopic verbosity = do
  -- Pure event-sequence tests over the quiescence machine; no wall clock in
  -- the room. Tick = an empty cycle ends with nothing addressed delivered;
  -- Delivered = an addressed post drained; Activity = chatter to other seats.
  when (verbosity == Axioms) $ putStrLn "quiesceAgent"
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
