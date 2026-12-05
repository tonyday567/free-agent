{-# LANGUAGE OverloadedStrings #-}

-- | Shared helpers for the free-agent axioma topic modules.
module Axioma.Common
  ( assert,
    iterateAgent,
    pendingPost,
    tempRoot,
  )
where

import Circuit.Channel (Moore, scanM)
import Circuit.Post (pendingPost)
import Control.Monad (unless)
import Data.Text qualified as T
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

-- | Create a unique temporary directory for filesystem-backed witnesses.
-- The caller is responsible for recursive cleanup.
tempRoot :: String -> IO FilePath
tempRoot name = do
  tmp <- getTemporaryDirectory
  (p, h) <- openTempFile tmp (name <> "-")
  hClose h
  removeFile p
  createDirectoryIfMissing True p
  pure p
