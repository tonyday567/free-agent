{-# LANGUAGE OverloadedStrings #-}

-- | Circuit agents and streaming meetings.
module Axioma.Agent
  ( agentTopic,
  )
where

import Axioma.Run (check)
import Bus.Log (BusPost)
import Bus.Post (Post (..), replyAll, stamp, unStamped)
import Circuit.Category (K (..))
import Circuit.Channel (Channel (Channel))
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Maybe (fromMaybe)
import Data.Text qualified as T
import FreeAgent.Agent (PostAgent, circuitAgent, meeting, runPosts, tape)

agentTopic :: IO [Bool]
agentTopic = do
  putStrLn "circuit agent"
  circuitChecks <- do
    let inputs = [stamp 0 (unStamped ["a"] ["query"] [] "one"), stamp 1 (unStamped ["b"] ["query"] [] "two")]
        replyAgent = circuitAgent "query" pure
    replies <- runPosts [] replyAgent inputs
    sequence
      [ check "circuitAgent transforms each body separately and replies to its author" $
          map post replies == ["one", "two"]
            && map edge replies == [[0], [1]]
            && map to replies == [["a"], ["b"]],
        check "replyAll excludes the replier and preserves other recipients" $
          let input = stamp 0 (unStamped ["query"] ["query", "other"] [] "prompt") :: BusPost
              reply = stamp 1 (replyAll ["query"] [input] "response") :: BusPost
           in to reply == ["other"] && edge reply == [0],
        check "replyAll preserves leading and trailing response whitespace" $
          let reply = stamp 2 (replyAll ["query"] inputs " \nresponse\n") :: BusPost
           in post reply == " \nresponse\n"
      ]

  putStrLn "streaming meeting"
  streamingCheck <- do
    let seed = stamp 0 (unStamped ["human"] ["loop"] [] "start") :: BusPost
        agent = tape $ \case
          [] -> []
          p : _ -> [unStamped ["loop"] ["loop"] [fromMaybe 0 (node p)] "again"]
        stream = meeting [("loop", agent)] [seed]
    check "a non-quiescent meeting streams before termination" $
      map node (take 4 stream) == map Just [0, 1, 2, 3]
        && map post (take 4 stream) == ["start", "again", "again", "again"]
  emissionCheck <- do
    emissions <- newIORef []
    let agent :: PostAgent Int
        agent =
          Channel
            (K (\(count, _) -> pure (count + 1)))
            ( K $ \count -> do
                modifyIORef' emissions (<> [count])
                pure (count, [unStamped ["seat"] [] [] (T.pack (show count))])
            )
        inputs = [stamp 0 (unStamped ["human"] ["seat"] [] "one"), stamp 1 (unStamped ["human"] ["seat"] [] "two")]
    outs <- runPosts 0 agent inputs
    observed <- readIORef emissions
    check "runPosts emits after every committed post" $
      observed == [1, 2] && map post outs == ["1", "2"] && map node outs == [Just 2, Just 3]
  pure (circuitChecks <> [streamingCheck, emissionCheck])
