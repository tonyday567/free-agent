{-# LANGUAGE OverloadedStrings #-}

-- | Host shard round-trips for BodyWords and BodyLines.
module Axioma.Agent.Host
  ( hostTopic,
  )
where

import Circuit.Axioma.Test (Verbosity (..), checkV)
import Circuit.Post (Post (..), pendingPost)
import Control.Monad (when)
import Data.Text (Text)
import FreeAgent.Agent (PostAgent, runPosts)
import FreeAgent.Host (BodyMode (..), Host (..), hostBody, mkHost)
import Numeric.Natural (Natural)

hostTopic :: Verbosity -> IO [Bool]
hostTopic verbosity = do
  when (verbosity == Axioms) $ putStrLn "Host shard round-trip"

  senderCheck <- do
    let h = mkHost "echo" (pure . map ("echo:" <>))
        sh :: PostAgent [Post Natural [] Text Text]
        sh = hostBody h
        p = pendingPost ["human"] ["ops"] "hi there" 0
    outs <- runPosts [] sh [p]
    checkV verbosity "host replies only to the sender" $
      map post outs == ["echo:hi", "echo:there"]
        && all (\x -> to x == ["human"]) outs
        && all (\x -> from x == ["echo"]) outs
        && all (\x -> edge x == []) outs

  batchCheck <- do
    let h = mkHost "echo" (pure . map ("echo:" <>))
        sh :: PostAgent [Post Natural [] Text Text]
        sh = hostBody h
        posts =
          [ pendingPost ["human"] ["echo"] "one two" 0,
            pendingPost ["human"] ["echo"] "three" 1
          ]
    outs <- runPosts [] sh posts
    checkV verbosity "host emits one reply batch per committed post" $
      map post outs == ["echo:one", "echo:two", "echo:three"]
        && length outs == 3
        && all (\x -> to x == ["human"]) outs
        && all (\x -> from x == ["echo"]) outs

  linesCheck <- do
    let h = (mkHost "echo" (pure . map ("echo:" <>))) {hostBodyMode = BodyLines}
        sh :: PostAgent [Post Natural [] Text Text]
        sh = hostBody h
        p = pendingPost ["human"] ["echo"] "hi\nthere" 0
    outs <- runPosts [] sh [p]
    checkV verbosity "host BodyLines splits on newlines" $
      map post outs == ["echo:hi", "echo:there"]
        && all (\x -> to x == ["human"]) outs
        && all (\x -> from x == ["echo"]) outs

  pure [senderCheck, batchCheck, linesCheck]
