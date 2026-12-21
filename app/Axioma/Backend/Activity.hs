{-# LANGUAGE OverloadedStrings #-}

-- | Independent activity-sampling witnesses.
module Axioma.Backend.Activity
  ( activityTopic,
  )
where

import Axioma.Run (check)
import Axioma.Test (tempRoot)
import Control.Concurrent (threadDelay)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import FreeAgent.Backend.Activity
import System.Directory (removePathForcibly)
import System.FilePath ((</>))
import System.Timeout (timeout)

activityTopic :: IO [Bool]
activityTopic = do
  putStrLn "independent activity sampling"
  root <- tempRoot "free-agent-activity"
  observer <- newActivityObserver 0.5
  samples <- newIORef []
  withActivitySampler observer 20_000 (\sample -> modifyIORef' samples (sample :) >> appendActivitySample (root </> "activity.jsonl") sample) $
    do
      _ <- observeChunk observer "two thoughts"
      samplerCheck <- waitForSamples samples 3
      live <- reverse <$> readIORef samples
      let quietDecay =
            any
              (\(before, after) -> sampleTokens before == sampleTokens after && sampleInstantRate after == 0 && sampleRate after < sampleRate before)
              (zip live (drop 1 live))
      liveCheck <-
        check ("independent live samples are monotonic, positive, and decay on quiet zeroes: " <> show live) $
          length live >= 3
            && and (zipWith (<) (map sampleTime live) (drop 1 (map sampleTime live)))
            && any ((> 0) . sampleInstantRate) live
            && quietDecay
            && sampleTokens (last live) == TokenCount 2
            && and (zipWith (<=) (map sampleTokens live) (drop 1 (map sampleTokens live)))
      pure [samplerCheck, liveCheck]
      <* removePathForcibly root

waitForSamples :: IORef [ActivitySample] -> Int -> IO Bool
waitForSamples samples wanted = do
  found <- timeout 2_000_000 go
  check "independent activity sampler produces live samples" (found == Just ())
  where
    go = do
      current <- readIORef samples
      if length current >= wanted then pure () else threadDelay 10_000 >> go
