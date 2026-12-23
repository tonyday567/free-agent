-- | The circuits 'Agent' adapter over 'Bus.Follow.follow'.
module FreeAgent.Bus.File
  ( Flow (..),
    tailLog,
  )
where

import Bus.Follow (Flow (..), follow)
import Bus.Log (BPost', Stamper)
import Circuit.Category (K)
import Data.Text (Text)
import Data.Time (UTCTime)
import FreeAgent.Agent (Agent, runAgent)

tailLog ::
  FilePath ->
  [Text] ->
  Int ->
  Agent (K IO) s [BPost'] Flow ->
  (s, Stamper UTCTime) ->
  IO (s, Stamper UTCTime)
tailLog root names startCursor agent =
  follow root names startCursor $ curry (runAgent agent)
