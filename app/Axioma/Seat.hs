{-# LANGUAGE OverloadedStrings #-}

-- | host shard round-trips: mkHost echo sketches (BodyWords / BodyLines),
-- a real process host, and a live CLI host (fake binary, exact oracle with
-- session scrape and resume).
module Axioma.Seat
  ( seatTopic,
  )
where

import Axioma.Common (assert, mkPost, tempRoot)
import Circuit.Post (Addressed (..), Post, PostF (..), Stamped (..))
import Control.Monad (when)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Free.Agent.Agent (Agent, runAgent)
import Free.Agent.Cli (Cli (..), StderrPolicy (..), cliDeliverTo, parseSessionId)
import Free.Agent.Delivery (TurnResult (..), awaitTurn)
import Free.Agent.Host (BodyMode (..), Host (..), hostBody, mkHost, processHost)
import System.Directory (doesFileExist, removeFile)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))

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

  -------------------------------------------------------------------------
  -- Real-host sketch: external process
  -------------------------------------------------------------------------
  putStrLn "Real-host sketch"

  do
    let h = processHost "shell" "echo" ["hello"]
        sh :: Agent [Post [] Text Text]
        sh = hostBody h
        p = mkPost "human" ["shell"] "ignored" 0
    outs <- runAgent sh [p]
    assert "process host runs echo and replies" $
      map (post . stamped) outs == ["hello ignored"] && all (\x -> to (addressed (stamped x)) == ["human"]) outs

  -------------------------------------------------------------------------
  -- Real-host sketch: live CLI host (fake binary, exact oracle)
  -------------------------------------------------------------------------
  putStrLn "CLI host sketch"

  do
    dir <- tempRoot "free-agent-cli-axioma"
    let script = dir </> "fake-cli.sh"
        sf = dir </> "session"
    se <- doesFileExist sf
    when se (removeFile sf)
    TIO.writeFile script $
      T.pack $
        unlines
          [ "#!/bin/sh",
            "echo \"session_id: free-fake\"",
            "echo \"argv:$*\"",
            "printf 'stdin:'",
            "cat"
          ]
    let cli =
          Cli
            { cliCommand = "/bin/sh",
              cliArgv = \_ mSid -> [script] <> maybe [] (\sid -> ["--resume", T.unpack sid]) mSid,
              cliStdin = T.unpack,
              cliSessionFile = sf,
              cliSessionId = parseSessionId,
              cliStale = \code _ -> code /= ExitSuccess,
              cliExhausted = \_ _ -> False,
              cliScrub = id,
              cliStderr = StderrMerge,
              cliStderrTee = Nothing,
              cliSessionReport = Nothing
            }
        transcriptLog = dir </> "transcript.jsonl"
    result1 <- cliDeliverTo cli transcriptLog 1 "hello\nworld" >>= awaitTurn
    assert "cli delivery preserves multi-line input verbatim" $
      case result1 of
        TurnResponse response -> "stdin:hello\nworld" `T.isInfixOf` response
        TurnCancelled -> False
    stored <- TIO.readFile sf
    assert "cli delivery session id persisted" $ T.strip stored == "free-fake"
    result2 <- cliDeliverTo cli transcriptLog 2 "hello\nworld" >>= awaitTurn
    assert "cli delivery resumes the stored session" $
      case result2 of
        TurnResponse response -> "argv:--resume free-fake" `T.isInfixOf` response
        TurnCancelled -> False
