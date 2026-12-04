{-# LANGUAGE OverloadedStrings #-}

-- | Meeting skeletons, panel meetings, replay, derivations, and provenance.
module Axioma.Meeting
  ( meetingTopic,
  )
where

import Axioma.Common (assert, boxLabels, countSpiders, mkPost, testPost)
import Circuit.Diagram (SDiagram (..))
import Circuit.Diagram.Hyper
  ( BoundaryEnd (..),
    HyperGraph (..),
    PortDir (..),
    PortEnd (..),
    Wire (..),
    hyperEquiv,
    normalise,
  )
import Circuit.Post hiding (mkPost)
import Data.List (inits)
import Data.Set qualified as Set
import Data.Text (Text)
import Free.Agent.Agent (runAgent)
import Free.Agent.Diagram (meetingSkeleton, skeletonLabels)
import Free.Agent.Lineage (chaseLog, dParents, lineage, valid)
import Free.Agent.Meeting (AgentBox (..), meetLog, quoter, unchanged)
import Free.Agent.Query (queryBody, replyPosts, synthBody)

meetingTopic :: IO ()
meetingTopic = do
  putStrLn "meeting skeleton"
  do
    let seed = mkPost "human" ["a"] "start" 0
        a1 = replyTo 1 ["a"] seed "ack"
        b1 = replyTo 2 ["b"] a1 "ack"
        a2 = replyTo 3 ["a"] b1 "ack"
        convo = [seed, a1, b1, a2]
    assert "skeleton of a ping-pong is the speaker chain (hyper-normal form)" $
      hyperEquiv (meetingSkeleton convo) $
        SThenD (SBox "human" 0 1) (SThenD (SBox "a" 1 1) (SThenD (SBox "b" 1 1) (SBox "a" 1 1)))
    assert "single-thread provenance is the reversed speaker chain" $
      map (from . addressed . stamped) (chaseLog convo) == [["a"], ["b"], ["a"], ["human"]]

  putStrLn "meeting skeleton: forks, syntheses, forgotten parents"
  do
    let p0 = mkPost "a" [] "seed" 0
        r1 = replyTo 1 ["b"] p0 "r1"
        r2 = replyTo 2 ["c"] p0 "r2"
        forkSkel = meetingSkeleton [p0, r1, r2]
        hgFork = normalise forkSkel
    assert "fork: one wire joins the parent's output to both replies' inputs" $
      Wire [] [PortEnd "a" Out 0, PortEnd "b" In 0, PortEnd "c" In 0] `elem` hgWires hgFork
    assert "fork: no free inputs, both replies reach the boundary" $
      hgInArity hgFork == 0 && hgOutArity hgFork == 2
    assert "fork: the copy spider is visible in the drawing" $
      "spider" `elem` skeletonLabels forkSkel

  do
    let pA = mkPost "a" [] "1" 0
        pB = mkPost "b" [] "2" 1
        pC = mkPost "c" [] "3" 2
        s = testPost 3 ["s"] [] [0, 1, 2] "sum"
        synSkel = meetingSkeleton [pA, pB, pC, s]
        hgSyn = normalise synSkel
    assert "synthesis: the box input descends from a merge of exactly the three parents' outputs" $
      Wire [] [PortEnd "a" Out 0, PortEnd "b" Out 0, PortEnd "c" Out 0, PortEnd "s" In 0] `elem` hgWires hgSyn
    assert "synthesis: no free inputs, one boundary output" $
      hgInArity hgSyn == 0 && hgOutArity hgSyn == 1
    assert "synthesis: the merge spider is visible in the drawing" $
      "spider" `elem` skeletonLabels synSkel

  do
    let d = testPost 1 ["a"] [] [99] ("x" :: Text)
        hgD = normalise (meetingSkeleton [d])
    assert "forgotten parent: a free input wire feeds the box" $
      hgInArity hgD == 1 && Wire [InB 0] [PortEnd "a" In 0] `elem` hgWires hgD

  putStrLn "panel meeting"
  do
    let seed = mkPost "human" ["agent-1", "agent-2", "agent-3"] "Q" 0
        a1 = replyTo 1 ["agent-1"] seed "A1"
        b1 = replyTo 2 ["agent-2"] seed "B1"
        c1 = replyTo 3 ["agent-3"] seed "C1"
        a2 = replyTo 4 ["agent-1"] b1 "A2"
        b2 = replyTo 5 ["agent-2"] c1 "B2"
        c2 = replyTo 6 ["agent-3"] a1 "C2"
        synth = testPost 7 ["synth"] ["human"] [4, 5, 6] "S"
        skel = meetingSkeleton [seed, a1, b1, c1, a2, b2, c2, synth]
    assert "panel skeleton has the 8 boxes in label order" $
      boxLabels skel
        == ["human", "agent-1", "agent-2", "agent-3", "agent-1", "agent-2", "agent-3", "synth"]
    assert "the seed's fork spider is visible (SSpider 1 3)" $
      countSpiders (1, 3) skel == 1
    assert "the synthesis merge spider is visible (SSpider 3 1)" $
      countSpiders (3, 1) skel == 1

  putStrLn "replay"
  do
    let box who tg = AgentBox ([], []) (quoter who tg)
        roster tg = [box "a" "A", box "b" tg, box "c" "C"]
        seed = [mkPost "human" ["panel"] "Q" 0]
        log1 = meetLog 2 (roster "B") seed
        log2 = meetLog 2 (roster "B-ALT") seed
    assert "replay with a fresh identical roster reproduces the log" $
      log1 == meetLog 2 (roster "B") seed
    assert "the swap takes effect in round 1" $
      log1 !! 2 /= log2 !! 2
    assert "unchanged subtrees reproduce identical posts" $
      unchanged ["b"] log1 == unchanged ["b"] log2
    assert "unchanged subtree is seed plus the unswapped round-1 posts" $
      length (unchanged ["b"] log1) == 3
    assert "posts downstream of the swap differ" $
      drop 4 log1 /= drop 4 log2
    assert "provenance stamps reproduce exactly between identical replays" $
      map (to . edged . stamped) log1 == map (to . edged . stamped) log2

  putStrLn "derivations as 2-cells"
  do
    let box who tg = AgentBox ([], []) (quoter who tg)
        seed = [mkPost "human" ["panel"] "Q" 0]
        log3 = meetLog 2 [box "a" "A", box "b" "B", box "c" "C"] seed
    assert "every square in a meeting log is valid" $
      and [valid prior p | (prior, p) <- zip (inits log3) log3]
    assert "vertical pasting: the chase covers every author" $
      Set.fromList (concatMap (from . addressed . stamped) (chaseLog log3)) == Set.fromList ["human", "a", "b", "c"]
    assert "the first reply chases only the seed and its own author" $
      Set.fromList (concatMap (from . addressed . stamped) (chaseLog (take 2 log3))) == Set.fromList ["human", "a"]
    assert "a square's vertical sources are the resolved parents" $
      case drop 5 log3 of
        (p : _) -> map stamp (dParents (lineage (take 5 log3) p)) == to (edged (stamped p))
        _ -> False

  putStrLn "query provenance"
  do
    let inputs = [mkPost "a" ["query"] "one" 0, mkPost "b" ["query"] "two" 1]
    replyAgent <- queryBody "query" pure
    replies <- runAgent replyAgent inputs
    assert "queryBody uses the actual parent stamp in the reply" $
      case replies of
        [reply] -> to (edged (stamped reply)) == [1] && to (addressed (stamped reply)) == ["b"]
        _ -> False
    assert "replyPosts excludes the replier and preserves other recipients" $
      let input = mkPost "query" ["query", "other"] "prompt" 0
       in case replyPosts "query" [input] "response" of
            [pending] -> let reply = pending 1 in to (addressed (stamped reply)) == ["other"] && to (edged (stamped reply)) == [0]
            _ -> False
    synthesisAgent <- synthBody "query" pure
    syntheses <- runAgent synthesisAgent inputs
    assert "synthBody cites every input stamp" $
      case syntheses of
        [reply] -> to (edged (stamped reply)) == [0, 1] && to (addressed (stamped reply)) == ["a", "b"]
        _ -> False
