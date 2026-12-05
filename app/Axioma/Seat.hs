{-# LANGUAGE OverloadedStrings #-}

-- | Host shard round-trips for BodyWords and BodyLines.
module Axioma.Seat
  ( seatTopic,
  )
where

import Axioma.Common (assert, pendingPost)
import Circuit.Category (K (..))
import Circuit.Channel (Channel (Channel))
import Circuit.Post (Post (..))
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Text (Text)
import Data.Text qualified as T
import Free.Agent.Agent (PostAgent, runPosts)
import Free.Agent.Host (BodyMode (..), Host (..), hostBody, mkHost)
import Numeric.Natural (Natural)

seatTopic :: IO ()
seatTopic = do
  -------------------------------------------------------------------------
  -- Host shard round-trip
  -------------------------------------------------------------------------
  putStrLn "Host shard round-trip"

  do
    let h = mkHost "echo" (pure . map ("echo:" <>))
        sh :: PostAgent [Post Natural [] Text Text]
        sh = hostBody h
        p = pendingPost ["human"] ["ops"] "hi there" 0
    outs <- runPosts [] sh [p]
    assert "host replies only to the sender" $
      map post outs == ["echo:hi", "echo:there"]
        && all (\x -> to x == ["human"]) outs
        && all (\x -> from x == ["echo"]) outs
        && all (\x -> edge x == []) outs

  do
    let h = mkHost "echo" (pure . map ("echo:" <>))
        sh :: PostAgent [Post Natural [] Text Text]
        sh = hostBody h
        posts =
          [ pendingPost ["human"] ["echo"] "one two" 0,
            pendingPost ["human"] ["echo"] "three" 1
          ]
    outs <- runPosts [] sh posts
    assert "host emits one reply batch per committed post" $
      map post outs == ["echo:one", "echo:two", "echo:three"]
        && length outs == 3
        && all (\x -> to x == ["human"]) outs
        && all (\x -> from x == ["echo"]) outs

  do
    let h = (mkHost "echo" (pure . map ("echo:" <>))) {hostBodyMode = BodyLines}
        sh :: PostAgent [Post Natural [] Text Text]
        sh = hostBody h
        p = pendingPost ["human"] ["echo"] "hi\nthere" 0
    outs <- runPosts [] sh [p]
    assert "host BodyLines splits on newlines" $
      map post outs == ["echo:hi", "echo:there"]
        && all (\x -> to x == ["human"]) outs
        && all (\x -> from x == ["echo"]) outs

  do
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
    assert "runPosts emits after every committed post" $
      observed == [1, 2] && map post outs == ["1", "2"] && map stamp outs == [2, 3]
