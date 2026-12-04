{-# LANGUAGE OverloadedStrings #-}

-- | Shared helpers for the free-agent axioma topic modules.
module Axioma.Common
  ( assert,
    iterateAgent,
    runMono,
    mkPost,
    testPost,
    tempRoot,
    boxLabels,
    countSpiders,
  )
where

import Circuit.Channel (Channel (..), Moore, scanM)
import Circuit.Diagram (SDiagram (..))
import Circuit.Post (Addressed (..), Post, PostF (..), Stamp, Stamped (..))
import Control.Monad (unless)
import Data.Text (Text)
import Data.Text qualified as T
import Free.Agent.Agent (Pending)
import Free.Agent.Diagram (skeletonLabels)
import Free.Agent.Protocol (ResultKind (..), defaultProtocol, resultWord)
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory, removeFile)
import System.Exit (exitFailure)
import System.IO (hClose, openTempFile)

assert :: String -> Bool -> IO ()
assert msg ok = do
  putStrLn ("  " <> T.unpack (resultWord defaultProtocol (if ok then Pass else Fail)) <> " " <> msg)
  unless ok exitFailure

-- | The list runner: post-commit observations only, dropping the canonical
-- initial observation.
iterateAgent :: Moore (,) s (->) i o -> s -> [i] -> [o]
iterateAgent machine s0 = drop 1 . scanM s0 machine

-- | The Eval-shaped reading of a body state: emit, and the step
-- function as an input-indexed state update.
runMono :: Moore (,) s (->) i o -> s -> (o, i -> s)
runMono (Channel k o) s = (snd (o s), \i -> k (s, i))

mkPost :: Text -> [Text] -> Text -> Pending Text Text
mkPost f t b newStamp = testPost newStamp [f] t [] b

testPost :: Stamp -> [name] -> [name] -> [Stamp] -> p -> Post [] name p
testPost identity authors routes parents payload =
  Stamped identity (PostF (Addressed authors routes) (Addressed [] parents) payload)

-- | Per-run unique directory under the temp root: @TMPDIR/name-XXXXXX@,
-- created fresh through 'openTempFile''s exclusive naming. Sibling suite
-- instances used to share fixed names and orphan each other's daemons on
-- unlinked fifos (wave H); a unique root per run kills that class. The
-- directory exists on return; callers should 'removePathForcibly' when
-- done.
tempRoot :: String -> IO FilePath
tempRoot name = do
  tmp <- getTemporaryDirectory
  (p, h) <- openTempFile tmp (name <> "-")
  hClose h
  removeFile p
  createDirectoryIfMissing True p
  pure p

-- | The 'SBox' labels of a meeting skeleton, in composition order (meeting
-- skeletons contain only boxes, spiders and swaps besides wires).
boxLabels :: SDiagram -> [String]
boxLabels = filter (`notElem` ["spider", "swap"]) . skeletonLabels

-- | Count the spiders of a given arity in a diagram tree.
countSpiders :: (Int, Int) -> SDiagram -> Int
countSpiders (m, n) (SSpider m' n') = if m == m' && n == n' then 1 else 0
countSpiders mn (SBeside f g) = countSpiders mn f + countSpiders mn g
countSpiders mn (SThenD f g) = countSpiders mn f + countSpiders mn g
countSpiders _ _ = 0
