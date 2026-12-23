-- | Manual gate over a committed log: decode every row with the package's own
-- codec, check the stamps are the dense range, and re-encode byte for byte.
--
-- The bus CLI surfaces are audience-filtered (/bus read/, /bus notify/) and so
-- cannot sweep a whole log, which is why this probe exists. It runs against the
-- real library through the project's GHC environment file:
--
-- > runghc smoke/LogSweep.hs ~/storage/bus/bus5/log.jsonl
module Main (main) where

import qualified Data.ByteString as BS
import Data.List (sort)
import Data.Maybe (mapMaybe)
import qualified Data.Text.Encoding as TE
import FreeAgent.Bus (decodeLogStrict, encodeLog, loadStamper, stamperGraph)
import Bus.Post (nextStamp, node)
import System.Environment (getArgs)
import System.Exit (exitFailure)

main :: IO ()
main = do
  args <- getArgs
  case args of
    [path] -> sweep path
    _ -> putStrLn "usage: DecodeSweep <log.jsonl>"

sweep :: FilePath -> IO ()
sweep path = do
  bytes <- BS.readFile path
  case decodeLogStrict (TE.decodeUtf8 bytes) of
    Left err -> do
      putStrLn ("FAIL decode: " ++ show err)
      exitFailure
    Right stored -> do
      let storedCount = length stored
          ids = mapMaybe (node . snd) stored
          dense = ids == [0 .. storedCount - 1]
          encoded = TE.encodeUtf8 (encodeLog stored)
          identical = encoded == bytes
          tip = fmap (nextStamp . stamperGraph) (either (const Nothing) Just (loadStamper bytes))
          tipMatches = maybe False (== storedCount) tip
      verdict True ("decoded rows: " ++ show storedCount)
      verdict (length ids == storedCount) ("every row carries a stamp: " ++ show (length ids))
      verdict dense ("ids sorted and dense 0.." ++ show (storedCount - 1))
      verdict identical ("re-encode is byte identical: " ++ show (BS.length encoded) ++ " bytes")
      verdict tipMatches ("store tip equals the row count: " ++ show tip)
      if dense && identical && tipMatches && length ids == storedCount
        then pure ()
        else exitFailure

verdict :: Bool -> String -> IO ()
verdict ok label = putStrLn ((if ok then "PASS " else "FAIL ") ++ label)
