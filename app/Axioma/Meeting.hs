{-# LANGUAGE OverloadedStrings #-}

-- | Circuit agents and streaming meetings.
module Axioma.Meeting
  ( meetingTopic,
  )
where

import Axioma.Common (assert)
import Circuit.Post
import Data.Text (Text)
import Free.Agent.Agent (circuitAgent, meeting, runPosts, tape)
import Numeric.Natural (Natural)

meetingTopic :: IO ()
meetingTopic = do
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
