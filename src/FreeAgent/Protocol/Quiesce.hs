{-# LANGUAGE OverloadedStrings #-}

-- | Quiescence configuration, percepts, and the pure stand-down machine.
module FreeAgent.Protocol.Quiesce
  ( QuiesceConfig (..),
    QEvent (..),
    Decision (..),
    quiesceAgent,
  )
where

import Circuit.Channel (Channel (..), Moore)
import Data.Text (Text)
import Data.Text qualified as T
import FreeAgent.Post.Name (Name)
import FreeAgent.Protocol.Mark (Mark (Timeout), markGlyph)

-- | Quiescence configuration for long-running agents.
data QuiesceConfig = QuiesceConfig
  { -- | Number of empty cycles before taking action.
    qcCycles :: Int,
    -- | Recipient name for the quiescence marker.
    qcPitboss :: Name,
    -- | Length of one cycle in microseconds.
    qcCycleMicros :: Int
  }
  deriving (Show)

-- | Quiescence percepts, classified from drains by the pump in the tail loop.
-- 'Tick' ends an empty cycle — a wait that woke with nothing addressed
-- delivered; 'Delivered' is an addressed post drained to the callback;
-- 'Activity' is an append not addressed to this seat; 'Halted' is the end
-- of the exchange — the pump exits rather than feeding it.
data QEvent = Tick | Delivered | Activity | Halted
  deriving (Eq, Show)

-- | The quiescence verdict after the configured number of consecutive
-- empty cycles: the body of the stand-down post. It carries the ⌛
-- 'Timeout' mark — a timeout is an inference from wall-clock silence,
-- not a decided quiet (🔵).
newtype Decision = Decision {decisionBody :: Text}
  deriving (Eq, Show)

-- | The quiescence machine: a pure Moore over 'QEvent'. N consecutive
-- 'Tick's with no 'Delivered' emit the verdict once; 'Delivered' resets
-- the count; 'Activity' — chatter to other seats — does not; 'Halted'
-- is inert. Time is a percept: the pump feeds ticks, no wall clock
-- lives here.
quiesceAgent :: Int -> Moore (,) Int (->) QEvent (Maybe Decision)
quiesceAgent n = Channel step (\count -> ((), decide count))
  where
    step (count, i) = case i of
      Tick -> min n (count + 1)
      Delivered -> 0
      Activity -> count
      Halted -> count
    decide count
      | count >= n =
          Just (Decision (markGlyph Timeout <> " standing down after " <> T.pack (show n) <> " empty cycles"))
      | otherwise = Nothing
