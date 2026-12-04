{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}

-- | A pure meeting driver and replay witness. Inputs already carry stamps;
-- agents emit constructors and the driver assigns stamps when each round
-- enters the log.
module Free.Agent.Meeting
  ( AgentBox (..),
    quoter,
    runAgentBox,
    meet,
    meetLog,
    unchanged,
  )
where

import Circuit.Channel (Channel (..), Moore)
import Circuit.Post
import Data.List (inits, intersect)
import Data.Text (Text)
import Data.Text qualified as T
import Free.Agent.Agent (Name, Pending)
import Free.Agent.Lineage (chaseLog)
import Free.Agent.Query (synthesisPosts)

-- | Existential box around a pure batch agent, carrying its current state.
data AgentBox where
  AgentBox :: s -> Moore (,) s (->) [Post [] Text Text] [Pending Text Text] -> AgentBox

-- | One batch step: commit the input and observe the response constructors.
runAgentBox :: AgentBox -> [Post [] Text Text] -> ([Pending Text Text], AgentBox)
runAgentBox (AgentBox s (Channel k o)) ins =
  let s' = k (s, ins)
   in (snd (o s'), AgentBox s' (Channel k o))

-- | The quoter's output at a state: one synthesis per non-empty batch.
quoterOut :: Name -> Text -> [Post [] Text Text] -> [Pending Text Text]
quoterOut who tag batch = case batch of
  [] -> []
  _ -> synthesisPosts who batch (tag <> " saw " <> T.pack (show (map (from . addressed . stamped) batch)))

-- | A deterministic oracle agent. The tag marks the model being replayed.
quoter :: Name -> Text -> Moore (,) ([Post [] Text Text], [Post [] Text Text]) (->) [Post [] Text Text] [Pending Text Text]
quoter who tag =
  Channel
    (\((hist, _), ins) -> (reverse ins ++ hist, ins))
    (\(_, batch) -> ((), quoterOut who tag batch))

-- | Run rounds over a roster. Every box sees the previous round's outputs;
-- the first round sees the seed. Each round is stamped as it is produced.
meet :: Int -> [AgentBox] -> [Post [] Text Text] -> [[Post [] Text Text]]
meet n boxes seed = go n boxes seed
  where
    go 0 _ _ = []
    go k boxes' ins =
      let (pending, boxes'') = runRound boxes' ins
          next = case ins of
            [] -> 0
            _ -> succ (maximum (map stamp ins))
          outs = zipWith (\newStamp make -> make newStamp) [next ..] pending
       in outs : go (k - 1) boxes'' outs

-- | One round: every box sees the same batch; outputs concatenate in roster order.
runRound :: [AgentBox] -> [Post [] Text Text] -> ([Pending Text Text], [AgentBox])
runRound boxes ins =
  let results = map (`runAgentBox` ins) boxes
   in (concatMap fst results, map snd results)

-- | The full log of a meeting: seed followed by the rounds, oldest first.
meetLog :: Int -> [AgentBox] -> [Post [] Text Text] -> [Post [] Text Text]
meetLog n boxes seed = seed ++ concat (meet n boxes seed)

-- | Posts whose claimed, resolvable provenance avoids the given author names.
unchanged :: [Name] -> [Post [] Text Text] -> [Post [] Text Text]
unchanged banned posts =
  [ p
  | (prior, p) <- zip (inits posts) posts,
    let ancestry = chaseLog (prior ++ [p]),
    null (concatMap (from . addressed . stamped) ancestry `intersect` banned)
  ]
