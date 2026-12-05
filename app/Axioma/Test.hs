-- | Shared helpers for filesystem-backed free-agent oracles.
module Axioma.Test
  ( tempRoot,
  )
where

import System.Directory (createDirectoryIfMissing, getTemporaryDirectory, removeFile)
import System.IO (hClose, openTempFile)

-- | Create a unique temporary directory. The caller is responsible for
-- recursive cleanup.
tempRoot :: String -> IO FilePath
tempRoot name = do
  tmp <- getTemporaryDirectory
  (p, h) <- openTempFile tmp (name <> "-")
  hClose h
  removeFile p
  createDirectoryIfMissing True p
  pure p
