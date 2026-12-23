-- | Circuit adapters over the board library's locked file commits.
module FreeAgent.Bus.Log
  ( commitPost,
    commitPosts,
  )
where

import Bus.Log (BPost', OBusPost, Stamper, commitFile)
import Circuit.Category (K (..))
import Circuit.Channel (Step (..))
import Control.Monad (foldM)
import Data.Time (UTCTime)

commitPost :: FilePath -> Step (,) (,) (Stamper UTCTime) (Stamper UTCTime) (K IO) OBusPost BPost'
commitPost root = Step $ K $ commitFile root

commitPosts :: FilePath -> Step (,) (,) (Stamper UTCTime) (Stamper UTCTime) (K IO) [OBusPost] ()
commitPosts root = Step $ K $ \(state, posts) ->
  (,()) <$> foldM (\current open -> fst <$> commitFile root (current, open)) state posts
