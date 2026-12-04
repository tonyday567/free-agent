{-# LANGUAGE OverloadedStrings #-}

module Axioma.Refresh
  ( refreshTopic,
  )
where

import Axioma.Common (assert, tempRoot)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Time (UTCTime (..), addUTCTime, fromGregorian)
import Free.Agent.Bus.File (readCursor, writeCursor)
import Free.Agent.Refresh (preserveForRefresh, refreshCadence, refreshDue, refreshRequestPath, writeRefreshRequest)
import System.Directory (createDirectoryIfMissing, doesFileExist, listDirectory, removePathForcibly)
import System.FilePath ((</>))

refreshTopic :: IO ()
refreshTopic = do
  putStrLn "Automatic same-name refresh"
  assert "below threshold does not refresh" $ not (refreshDue 150000 149999)
  assert "threshold is inclusive" $ refreshDue 150000 150000
  assert "above threshold refreshes" $ refreshDue 150000 150001
  let now = UTCTime (fromGregorian 2026 1 1) 0
      (ten, stopTen) = refreshCadence now (replicate 9 (addUTCTime (-1) now))
      (_, stopEleven) = refreshCadence now (replicate 10 (addUTCTime (-1) now))
      (pruned, stopPruned) = refreshCadence now (replicate 10 (addUTCTime (-61) now))
  assert "ten refreshes inside a minute remain restartable" $ length ten == 10 && not stopTen
  assert "the eleventh refresh inside a minute is refused" stopEleven
  assert "refresh history outside the minute does not trip the limit" $ length pruned == 1 && not stopPruned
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
  assert "refresh archives the old sid" $ sessionGone && "seat.sid.pre-refresh-" `T.isPrefixOf` T.pack archiveName
  assert "refresh consumes the request" requestGone
  archive <- TIO.readFile (root </> ".sessions" </> archiveName)
  note <- TIO.readFile notePath
  cursor <- readCursor root "seat"
  assert "archived sid preserves the old session" $ T.strip archive == "old-session"
  assert "reboot note carries measured tokens and old sid" $ "150000" `T.isInfixOf` note && "old-session" `T.isInfixOf` note
  assert "refresh preserves cursor" $ cursor == 41
  assert "reboot note names no objectives" $ not ("JEV" `T.isInfixOf` note)
  removePathForcibly root
