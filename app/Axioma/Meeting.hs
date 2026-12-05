{-# LANGUAGE OverloadedStrings #-}

-- | Meeting skeletons, panel meetings, replay, derivations, and provenance.
module Axioma.Meeting
  ( meetingTopic,
  )
where

import Axioma.Common (assert, boxLabels, countSpiders)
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
import Circuit.Post
import Data.List (inits)
import Data.Set qualified as Set
import Data.Text (Text)
import Free.Agent.Agent (circuitAgent, meeting, runPosts, tape)
import Free.Agent.Diagram (meetingSkeleton, skeletonLabels)
import Free.Agent.Lineage (chaseLog, dParents, lineage, valid)
import Free.Agent.Meeting (AgentBox (..), meetLog, quoter, unchanged)
import Numeric.Natural (Natural)

meetingTopic :: IO ()
meetingTopic = do
  putStrLn "meeting skeleton"
  do
    let seed = pendingPost ["human"] ["a"] "start" 0 :: Post Natural [] Text Text
        a1 = replyFrom 1 ["a"] seed "ack"
        b1 = replyFrom 2 ["b"] a1 "ack"
        a2 = replyFrom 3 ["a"] b1 "ack"
        convo = [seed, a1, b1, a2]
    assert "skeleton of a ping-pong is the speaker chain (hyper-normal form)" $
      hyperEquiv (meetingSkeleton convo) $
        SThenD (SBox "human" 0 1) (SThenD (SBox "a" 1 1) (SThenD (SBox "b" 1 1) (SBox "a" 1 1)))
    assert "single-thread provenance is the reversed speaker chain" $
      map (from) (chaseLog convo) == [["a"], ["b"], ["a"], ["human"]]
    assert "replyFrom addresses only the previous author" $
      map to convo == [["a"], ["human"], ["a"], ["b"]]

  putStrLn "meeting skeleton: forks, syntheses, forgotten parents"
  do
    let p0 = pendingPost ["a"] [] "seed" 0 :: Post Natural [] Text Text
        r1 = replyFrom 1 ["b"] p0 "r1"
        r2 = replyFrom 2 ["c"] p0 "r2"
        forkSkel = meetingSkeleton [p0, r1, r2]
        hgFork = normalise forkSkel
    assert "fork: one wire joins the parent's output to both replies' inputs" $
      Wire [] [PortEnd "a" Out 0, PortEnd "b" In 0, PortEnd "c" In 0] `elem` hgWires hgFork
    assert "fork: no free inputs, both replies reach the boundary" $
      hgInArity hgFork == 0 && hgOutArity hgFork == 2
    assert "fork: the copy spider is visible in the drawing" $
      "spider" `elem` skeletonLabels forkSkel
    assert "replyFrom does not require parent recipients" $
      map to [r1, r2] == [["a"], ["a"]]

  do
    let pA = pendingPost ["a"] [] "1" 0 :: Post Natural [] Text Text
        pB = pendingPost ["b"] [] "2" 1
        pC = pendingPost ["c"] [] "3" 2
        s = Post 3 ["s"] [] [0, 1, 2] "sum"
        synSkel = meetingSkeleton [pA, pB, pC, s]
        hgSyn = normalise synSkel
    assert "synthesis: the box input descends from a merge of exactly the three parents' outputs" $
      Wire [] [PortEnd "a" Out 0, PortEnd "b" Out 0, PortEnd "c" Out 0, PortEnd "s" In 0] `elem` hgWires hgSyn
    assert "synthesis: no free inputs, one boundary output" $
      hgInArity hgSyn == 0 && hgOutArity hgSyn == 1
    assert "synthesis: the merge spider is visible in the drawing" $
      "spider" `elem` skeletonLabels synSkel

  do
    let d = Post 1 ["a"] [] [99] ("x" :: Text)
        hgD = normalise (meetingSkeleton [d])
    assert "forgotten parent: a free input wire feeds the box" $
      hgInArity hgD == 1 && Wire [InB 0] [PortEnd "a" In 0] `elem` hgWires hgD

  putStrLn "panel meeting"
  do
    let seed = pendingPost ["human"] ["agent-1", "agent-2", "agent-3"] "Q" 0 :: Post Natural [] Text Text
        a1 = replyFrom 1 ["agent-1"] seed "A1"
        b1 = replyFrom 2 ["agent-2"] seed "B1"
        c1 = replyFrom 3 ["agent-3"] seed "C1"
        a2 = replyFrom 4 ["agent-1"] b1 "A2"
        b2 = replyFrom 5 ["agent-2"] c1 "B2"
        c2 = replyFrom 6 ["agent-3"] a1 "C2"
        synth = Post 7 ["synth"] ["human"] [4, 5, 6] "S"
        skel = meetingSkeleton [seed, a1, b1, c1, a2, b2, c2, synth]
    assert "panel skeleton has the 8 boxes in label order" $
      boxLabels skel
        == ["human", "agent-1", "agent-2", "agent-3", "agent-1", "agent-2", "agent-3", "synth"]
    assert "the seed's fork spider is visible (SSpider 1 3)" $
      countSpiders (1, 3) skel == 1
    assert "the synthesis merge spider is visible (SSpider 3 1)" $
      countSpiders (3, 1) skel == 1
    assert "replyFrom keeps panel audiences singular and cites the previous author" $
      map to [a1, b1, c1, a2, b2, c2]
        == [["human"], ["human"], ["human"], ["agent-2"], ["agent-3"], ["agent-1"]]

  putStrLn "replay"
  do
    let box who tg = AgentBox ([], []) (quoter who tg)
        roster tg = [box "a" "A", box "b" tg, box "c" "C"]
        seed = [pendingPost ["human"] ["panel"] "Q" 0]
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
      map (edge) log1 == map (edge) log2

  putStrLn "derivations as 2-cells"
  do
    let box who tg = AgentBox ([], []) (quoter who tg)
        seed = [pendingPost ["human"] ["panel"] "Q" 0]
        log3 = meetLog 2 [box "a" "A", box "b" "B", box "c" "C"] seed
    assert "every square in a meeting log is valid" $
      and [valid prior p | (prior, p) <- zip (inits log3) log3]
    assert "vertical pasting: the chase covers every author" $
      Set.fromList (concatMap (from) (chaseLog log3)) == Set.fromList ["human", "a", "b", "c"]
    assert "the first reply chases only the seed and its own author" $
      Set.fromList (concatMap (from) (chaseLog (take 2 log3))) == Set.fromList ["human", "a"]
    assert "a square's vertical sources are the resolved parents" $
      case drop 5 log3 of
        (p : _) -> map stamp (dParents (lineage (take 5 log3) p)) == edge p
        _ -> False

  putStrLn "circuit agent"
  do
    let inputs = [pendingPost ["a"] ["query"] "one" 0, pendingPost ["b"] ["query"] "two" 1]
        replyAgent = circuitAgent "query" pure
    replies <- runPosts [] replyAgent inputs
    assert "circuitAgent transforms each body separately and replies to its author" $
      map post replies == ["one", "two"]
        && map edge replies == [[0], [1]]
        && map to replies == [["a"], ["b"]]
    assert "replyAll excludes the replier and preserves other recipients" $
      let input = pendingPost ["query"] ["query", "other"] "prompt" 0 :: Post Natural [] Text Text
          reply = replyAll 1 ["query"] [input] "response" :: Post Natural [] Text Text
       in to reply == ["other"] && edge reply == [0]
    assert "replyAll preserves leading and trailing response whitespace" $
      let reply = replyAll 2 ["query"] inputs " \nresponse\n" :: Post Natural [] Text Text
       in post reply == " \nresponse\n"

  putStrLn "streaming meeting"
  do
    let seed = pendingPost ["human"] ["loop"] "start" 0 :: Post Natural [] Text Text
        agent = tape $ \case
          [] -> []
          p : _ -> [\newStamp -> Post newStamp ["loop"] ["loop"] [stamp p] "again"]
        stream = meeting [("loop", agent)] [seed]
    assert "a non-quiescent meeting streams before termination" $
      map stamp (take 4 stream) == [0, 1, 2, 3]
        && map post (take 4 stream) == ["start", "again", "again", "again"]
