{-# LANGUAGE OverloadedStrings #-}

-- | Host shard round-trips for BodyWords and BodyLines.
module Axioma.Seat
  ( seatTopic,
  )
where

import Axioma.Common (assert, mkPost)
import Circuit.Post (Addressed (..), Post, PostF (..), Stamped (..))
import Data.Text (Text)
import Free.Agent.Agent (Agent, runAgent)
import Free.Agent.Host (BodyMode (..), Host (..), hostBody, mkHost)

seatTopic :: IO ()
seatTopic = do
  -------------------------------------------------------------------------
  -- Host shard round-trip
  -------------------------------------------------------------------------
  putStrLn "Host shard round-trip"

  do
    let h = mkHost "echo" (pure . map ("echo:" <>))
        sh :: Agent [Post [] Text Text]
        sh = hostBody h
        p = mkPost "human" ["ops"] "hi there" 0
    outs <- runAgent sh [p]
    assert "host replies only to the sender" $
      map (post . stamped) outs == ["echo:hi", "echo:there"]
        && all (\x -> to (addressed (stamped x)) == ["human"]) outs
        && all (\x -> from (addressed (stamped x)) == ["echo"]) outs
        && all (\x -> to (edged (stamped x)) == []) outs

  do
    let h = mkHost "echo" (pure . map ("echo:" <>))
        sh :: Agent [Post [] Text Text]
        sh = hostBody h
        posts =
          [ mkPost "human" ["echo"] "one two" 0,
            mkPost "human" ["echo"] "three" 1
          ]
    outs <- runAgent sh posts
    assert "host emits one reply batch per committed post" $
      map (post . stamped) outs == ["echo:one", "echo:two", "echo:three"]
        && length outs == 3
        && all (\x -> to (addressed (stamped x)) == ["human"]) outs
        && all (\x -> from (addressed (stamped x)) == ["echo"]) outs

  do
    let h = (mkHost "echo" (pure . map ("echo:" <>))) {hostBodyMode = BodyLines}
        sh :: Agent [Post [] Text Text]
        sh = hostBody h
        p = mkPost "human" ["echo"] "hi\nthere" 0
    outs <- runAgent sh [p]
    assert "host BodyLines splits on newlines" $
      map (post . stamped) outs == ["echo:hi", "echo:there"]
        && all (\x -> to (addressed (stamped x)) == ["human"]) outs
        && all (\x -> from (addressed (stamped x)) == ["echo"]) outs
