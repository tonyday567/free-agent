-- | Lineage resolves the provenance claimed by posts. Forgotten
-- parents are skipped; a post with no claimed edges has no vertical sources.
module Free.Agent.Lineage
  ( Lineage (..),
    lineage,
    valid,
    chaseLog,
  )
where

import Circuit.Post
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Set qualified as Set
import Numeric.Natural (Natural)

-- | A post and the prior posts its claimed edges resolve to.
data Lineage n a = Lineage
  { dPost :: Post Natural [] n a,
    dParents :: [Post Natural [] n a]
  }
  deriving (Show, Eq)

-- | Resolve claimed edges against the available prior posts.
lineage :: [Post Natural [] n a] -> Post Natural [] n a -> Lineage n a
lineage prior p =
  Lineage
    p
    (mapMaybe (\i -> Map.lookup i index) (edge p))
  where
    index = Map.fromList [(stamp q, q) | q <- prior]

-- | Claimed edges point strictly backwards. Resolution is deliberately not
-- required: forgotten provenance remains valid but incomplete.
valid :: [Post Natural [] n a] -> Post Natural [] n a -> Bool
valid _ p = all (< stamp p) (edge p)

-- | The posts reachable from the last post by chasing available provenance.
-- Each stamp is visited at most once.
chaseLog :: [Post Natural [] n a] -> [Post Natural [] n a]
chaseLog [] = []
chaseLog posts = go Set.empty [last posts]
  where
    index = Map.fromList [(stamp p, p) | p <- posts]
    go _ [] = []
    go seen (p : ps)
      | stamp p `Set.member` seen = go seen ps
      | otherwise =
          p
            : go
              (Set.insert (stamp p) seen)
              (mapMaybe (\i -> Map.lookup i index) (edge p) ++ ps)
