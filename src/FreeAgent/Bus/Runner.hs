-- | Compatibility exports for the acknowledgement-sensitive runner. The
-- observation state and callback machine live in "Bus.Follow"; free-agent no
-- longer maintains a second implementation.
module FreeAgent.Bus.Runner
  ( RunnerStart (..),
    RunnerNotification (..),
    CallbackResult (..),
    RunnerStop (..),
    RunnerTail (..),
    initialRunnerTail,
    runRunnerTail,
  )
where

import Bus.Follow
  ( CallbackResult (..),
    RunnerNotification (..),
    RunnerStart (..),
    RunnerStop (..),
    RunnerTail (..),
    initialRunnerTail,
    runRunnerTail,
  )
