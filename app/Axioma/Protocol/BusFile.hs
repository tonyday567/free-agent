{-# LANGUAGE OverloadedStrings #-}

-- | tailLog draining witnesses.
module Axioma.Protocol.BusFile
  ( busFileTopic,
  )
where

import Axioma.Test (tempRoot)
import Circuit.Axioma.Test (Verbosity (..), checkV)
import Circuit.Parser.Framing (encodeRow)
import Circuit.Post (Post (..))
import Control.Concurrent (forkIO, killThread, modifyMVar_, newMVar, readMVar, threadDelay)
import Control.Monad (when)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Time (UTCTime, defaultTimeLocale, parseTimeM)
import FreeAgent.Protocol.BusFile (Flow (..), tailLog)
import System.FilePath ((</>))

parseTimeText :: Text -> Maybe UTCTime
parseTimeText = parseTimeM True defaultTimeLocale "%Y-%m-%dT%H:%M:%S" . T.unpack

busFileTopic :: Verbosity -> IO [Bool]
busFileTopic verbosity = do
  -- tailLog reads complete lines only; a writer mid-append is left for the
  -- next drain. A callback that returns 'Halt' stops after the whole drained
  -- batch; control-within-batch belongs to Protocol.Runtime, not this file tail.
  when (verbosity == Axioms) $ putStrLn "tailLog"
  root <- tempRoot "free-agent-tail-axioma"
  let path = root </> "log.jsonl"
      mkWirePost i ts f t b = case parseTimeText ts of
        Just ts' -> (ts', Post i [f] t [] b)
        Nothing -> error $ "bad timestamp: " <> show ts
      frame i ts f t b = encodeRow (mkWirePost i ts f t b)
  TIO.writeFile
    path
    ( frame 0 "2026-08-05T00:00:00" "human" ["test"] "one"
        <> "\n"
        <> frame 1 "2026-08-05T00:00:01" "human" ["test"] "two"
    )
  collected <- newMVar []
  tid <-
    forkIO $
      tailLog path ["test"] 0 Nothing $ \storedBatch -> do
        modifyMVar_ collected (pure . (storedBatch :))
        pure (if any ((== "halt") . post . snd) storedBatch then Halt else Continue)
  threadDelay 200000
  initial <- readMVar collected
  initialCheck <-
    checkV verbosity "offset drain: the complete line is delivered, the partial line is not" $
      map (post . snd) (concat (reverse initial)) == ["one"]
  TIO.appendFile
    path
    ( "\n"
        <> frame 2 "2026-08-05T00:00:02" "human" ["test"] "halt"
        <> "\n"
        <> frame 3 "2026-08-05T00:00:03" "human" ["test"] "four"
        <> "\n"
    )
  threadDelay 1000000
  killThread tid
  final <- readMVar collected
  let bodies = map (post . snd) (concat (reverse final))
  finalChecks <-
    sequence
      [ checkV verbosity "partial trailing line is delivered once it is completed" $
          bodies == ["one", "two", "halt", "four"],
        checkV verbosity "a batch halt presents the complete drained batch before stopping" $
          "four" `elem` bodies
      ]
  pure (initialCheck : finalChecks)
