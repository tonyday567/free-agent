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
import Circuit.Post.Bus (BusPost)
import Control.Monad (when)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Text qualified as T
import FreeAgent.Agent (PostAgent, circuitAgent, meeting, runPosts, tape)
import Numeric.Natural (Natural)

agentTopic :: Verbosity -> IO [Bool]
agentTopic verbosity = do
  when (verbosity == Axioms) $ putStrLn "circuit agent"
  circuitChecks <- do
    let inputs = [closePost 0 (OPost ["a"] ["query"] [] "one"), closePost 1 (OPost ["b"] ["query"] [] "two")]
        replyAgent = circuitAgent "query" pure
    replies <- runPosts [] replyAgent inputs
    sequence
      [ checkV verbosity "circuitAgent transforms each body separately and replies to its author" $
          map post replies == ["one", "two"]
            && map edge replies == [[0], [1]]
            && map to replies == [["a"], ["b"]],
        checkV verbosity "replyAll excludes the replier and preserves other recipients" $
          let input = closePost 0 (OPost ["query"] ["query", "other"] [] "prompt") :: BusPost
              reply = closePost 1 (replyAll ["query"] [input] "response") :: BusPost
           in to reply == ["other"] && edge reply == [0],
        checkV verbosity "replyAll preserves leading and trailing response whitespace" $
          let reply = closePost 2 (replyAll ["query"] inputs " \nresponse\n") :: BusPost
           in post reply == " \nresponse\n"
      ]

  when (verbosity == Axioms) $ putStrLn "streaming meeting"
  streamingCheck <- do
    let seed = closePost 0 (OPost ["human"] ["loop"] [] "start") :: BusPost
        agent = tape $ \case
          [] -> []
          p : _ -> [OPost ["loop"] ["loop"] [node p] "again"]
        stream = meeting [("loop", agent)] [seed]
    checkV verbosity "a non-quiescent meeting streams before termination" $
      map node (take 4 stream) == [0, 1, 2, 3]
        && map post (take 4 stream) == ["start", "again", "again", "again"]
  emissionCheck <- do
    emissions <- newIORef []
    let agent :: PostAgent Natural
        agent =
          Channel
            (K (\(count, _) -> pure (count + 1)))
            ( K $ \count -> do
                modifyIORef' emissions (<> [count])
                pure (count, [OPost ["seat"] [] [] (T.pack (show count))])
            )
        inputs = [closePost 0 (OPost ["human"] ["seat"] [] "one"), closePost 1 (OPost ["human"] ["seat"] [] "two")]
    outs <- runPosts 0 agent inputs
    observed <- readIORef emissions
    checkV verbosity "runPosts emits after every committed post" $
      observed == [1, 2] && map post outs == ["1", "2"] && map node outs == [2, 3]
  pure (circuitChecks <> [streamingCheck, emissionCheck])
