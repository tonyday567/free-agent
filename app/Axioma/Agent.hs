{-# LANGUAGE OverloadedStrings #-}

-- | Circuit agents and streaming meetings.
module Axioma.Agent
  ( agentTopic,
  )
where

import Circuit.Axioma.Test (Verbosity (..), checkV)
import Circuit.Category (K (..))
import Circuit.Channel (Channel (Channel))
import Circuit.Post
import Control.Monad (when)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Text (Text)
import Data.Text qualified as T
import FreeAgent.Agent (PostAgent, circuitAgent, meeting, runPosts, tape)
import Numeric.Natural (Natural)

agentTopic :: Verbosity -> IO [Bool]
agentTopic verbosity = do
  when (verbosity == Axioms) $ putStrLn "circuit agent"
  circuitChecks <- do
    let inputs = [pendingPost ["a"] ["query"] "one" 0, pendingPost ["b"] ["query"] "two" 1]
        replyAgent = circuitAgent "query" pure
    replies <- runPosts [] replyAgent inputs
    sequence
      [ checkV verbosity "circuitAgent transforms each body separately and replies to its author" $
          map post replies == ["one", "two"]
            && map edge replies == [[0], [1]]
            && map to replies == [["a"], ["b"]],
        checkV verbosity "replyAll excludes the replier and preserves other recipients" $
          let input = pendingPost ["query"] ["query", "other"] "prompt" 0 :: Post Natural [] Text Text
              reply = replyAll 1 ["query"] [input] "response" :: Post Natural [] Text Text
           in to reply == ["other"] && edge reply == [0],
        checkV verbosity "replyAll preserves leading and trailing response whitespace" $
          let reply = replyAll 2 ["query"] inputs " \nresponse\n" :: Post Natural [] Text Text
           in post reply == " \nresponse\n"
      ]

  when (verbosity == Axioms) $ putStrLn "streaming meeting"
  streamingCheck <- do
    let seed = pendingPost ["human"] ["loop"] "start" 0 :: Post Natural [] Text Text
        agent = tape $ \case
          [] -> []
          p : _ -> [\newStamp -> Post newStamp ["loop"] ["loop"] [stamp p] "again"]
        stream = meeting [("loop", agent)] [seed]
    checkV verbosity "a non-quiescent meeting streams before termination" $
      map stamp (take 4 stream) == [0, 1, 2, 3]
        && map post (take 4 stream) == ["start", "again", "again", "again"]
  emissionCheck <- do
    emissions <- newIORef []
    let agent :: PostAgent Natural
        agent =
          Channel
            (K (\(count, _) -> pure (count + 1)))
            ( K $ \count -> do
                modifyIORef' emissions (<> [count])
                pure (count, [pendingPost ["seat"] [] (T.pack (show count))])
            )
        inputs = [pendingPost ["human"] ["seat"] "one" 0, pendingPost ["human"] ["seat"] "two" 1]
    outs <- runPosts 0 agent inputs
    observed <- readIORef emissions
    checkV verbosity "runPosts emits after every committed post" $
      observed == [1, 2] && map post outs == ["1", "2"] && map stamp outs == [2, 3]
  pure (circuitChecks <> [streamingCheck, emissionCheck])
