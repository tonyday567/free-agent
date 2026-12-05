{-# LANGUAGE OverloadedStrings #-}

module Axioma.Protocol.Refresh
  ( refreshTopic,
  )
where

import Axioma.Test (tempRoot)
import Circuit.Axioma.Test (Verbosity (..), checkV)
import Control.Monad (when)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Time (UTCTime (..), addUTCTime, fromGregorian)
import FreeAgent.Protocol.BusFile (readCursor, writeCursor)
import FreeAgent.Protocol.Refresh (preserveForRefresh, refreshCadence, refreshDue, refreshRequestPath, writeRefreshRequest)
import System.Directory (createDirectoryIfMissing, doesFileExist, listDirectory, removePathForcibly)
import System.FilePath ((</>))

refreshTopic :: Verbosity -> IO [Bool]
refreshTopic verbosity = do
  when (verbosity == Axioms) $ putStrLn "Automatic same-name refresh"
  thresholdChecks <-
    sequence
      [ checkV verbosity "below threshold does not refresh" $ not (refreshDue 150000 149999),
        checkV verbosity "threshold is inclusive" $ refreshDue 150000 150000,
        checkV verbosity "above threshold refreshes" $ refreshDue 150000 150001
      ]
  let now = UTCTime (fromGregorian 2026 1 1) 0
      (ten, stopTen) = refreshCadence now (replicate 9 (addUTCTime (-1) now))
      (_, stopEleven) = refreshCadence now (replicate 10 (addUTCTime (-1) now))
      (pruned, stopPruned) = refreshCadence now (replicate 10 (addUTCTime (-61) now))
  cadenceChecks <-
    sequence
      [ checkV verbosity "ten refreshes inside a minute remain restartable" $ length ten == 10 && not stopTen,
        checkV verbosity "the eleventh refresh inside a minute is refused" stopEleven,
        checkV verbosity "refresh history outside the minute does not trip the limit" $ length pruned == 1 && not stopPruned
      ]
  root <- tempRoot "free-agent-refresh"
  let sessionFile = root </> ".sessions" </> "seat.sid"
  createDirectoryIfMissing True (root </> ".sessions")
  TIO.writeFile sessionFile "old-session\n"
  writeCursor root "seat" 41
  writeRefreshRequest root "seat" 150000
  notePath <- preserveForRefresh root "seat" sessionFile
  sessionGone <- not <$> doesFileExist sessionFile
  requestGone <- not <$> doesFileExist (refreshRequestPath root "seat")
  archives <- listDirectory (root </> ".sessions")
  archiveName <- case archives of
    [name] -> pure name
    _ -> fail "refresh did not leave exactly one sid archive"
  archiveChecks <-
    sequence
      [ checkV verbosity "refresh archives the old sid" $ sessionGone && "seat.sid.pre-refresh-" `T.isPrefixOf` T.pack archiveName,
        checkV verbosity "refresh consumes the request" requestGone
      ]
  archive <- TIO.readFile (root </> ".sessions" </> archiveName)
  note <- TIO.readFile notePath
  cursor <- readCursor root "seat"
  preservationChecks <-
    sequence
      [ checkV verbosity "archived sid preserves the old session" $ T.strip archive == "old-session",
        checkV verbosity "reboot note carries measured tokens and old sid" $ "150000" `T.isInfixOf` note && "old-session" `T.isInfixOf` note,
        checkV verbosity "refresh preserves cursor" $ cursor == 41,
        checkV verbosity "reboot note names no objectives" $ not ("JEV" `T.isInfixOf` note)
      ]
  removePathForcibly root
  pure (concat [thresholdChecks, cadenceChecks, archiveChecks, preservationChecks])
