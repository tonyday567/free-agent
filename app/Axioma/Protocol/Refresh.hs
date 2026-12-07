{-# LANGUAGE OverloadedStrings #-}

module Axioma.Protocol.Refresh
  ( refreshTopic,
  )
where

import Axioma.Test (tempRoot)
import Circuit.Axioma.Test (Verbosity (..), checkV)
import Circuit.Category (K (..))
import Circuit.Channel (Channel (Channel), Step (..))
import Control.Monad (when)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Time (UTCTime (..), addUTCTime, fromGregorian)
import FreeAgent.Agent (Agent, actionAgent)
import FreeAgent.Protocol.BusState (defaultBusState, readCursorAll, writeCursor)
import FreeAgent.Protocol.Refresh
  ( RefreshObservation (..),
    RefreshRequest (..),
    RefreshState (..),
    initialRefreshState,
    preserveForRefresh,
    rebootHandoff,
    refresh,
    standardCodePolicy,
  )
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, listDirectory, removePathForcibly)
import System.FilePath ((</>))

refreshTopic :: Verbosity -> IO [Bool]
refreshTopic verbosity = do
  when (verbosity == Axioms) $ putStrLn "Fused refresh Step"
  let now = UTCTime (fromGregorian 2026 1 1) 0
      later = addUTCTime 1 now
      policy = standardCodePolicy 150000
      mainAgent :: Agent (K IO) () () Text
      mainAgent =
        Channel
          (K (\((), ()) -> pure ()))
          (K (\() -> pure ((), "main output")))
      runRefresh machine = runK (step machine)
      observed selected tokens =
        runRefresh
          (refresh (actionAgent (const (pure tokens))) mainAgent)
          (initialRefreshState, (now, selected, ()))
  (belowState, (belowOutput, belowObservation)) <- observed (Just policy) (Right 149999)
  (dueState, (_, dueObservation)) <- observed (Just policy) (Right 150000)
  (errorState, (_, errorObservation)) <- observed (Just policy) (Left "usage unavailable")
  (disabledState, (disabledOutput, disabledObservation)) <-
    runRefresh
      (refresh (actionAgent (const (fail "disabled policy measured usage"))) mainAgent)
      (initialRefreshState, (now, Nothing, ()))
  (pendingState, (_, pendingObservation)) <-
    runRefresh
      (refresh (actionAgent (const (pure (Right 200000)))) mainAgent)
      (dueState, (later, Just policy, ()))
  let request = RefreshRequest now 150000 policy
  agentChecks <-
    sequence
      [ checkV verbosity "below threshold preserves main output and records usage" $
          belowOutput == "main output"
            && belowObservation == RefreshObserved 149999
            && refreshUsage belowState == Just (Right 149999)
            && refreshPending belowState == Nothing,
        checkV verbosity "threshold emits a typed request carrying the selected policy" $
          dueObservation == RefreshRequested request
            && refreshPending dueState == Just request,
        checkV verbosity "pending request is stable until the protocol acknowledges it" $
          pendingObservation == RefreshRequested request
            && refreshUsage pendingState == Just (Right 150000)
            && refreshPending pendingState == Just request,
        checkV verbosity "usage failure is a fact rather than a file or stop decision" $
          errorObservation == RefreshUsageUnavailable "usage unavailable"
            && refreshUsage errorState == Just (Left "usage unavailable")
            && refreshPending errorState == Nothing,
        checkV verbosity "disabled refresh does not measure usage" $
          disabledOutput == "main output"
            && disabledObservation == RefreshDisabled
            && refreshUsage disabledState == Nothing
      ]
  promptChecks <-
    sequence
      [ checkV verbosity "no reboot prompts adds no fresh-session content" $
          rebootHandoff Nothing Nothing "archive facts" == Nothing,
        checkV verbosity "post-reboot prompt works without a note" $
          rebootHandoff (Just "read the readme") Nothing "archive facts" == Just "read the readme",
        checkV verbosity "pre-reboot note carries archive facts without post instructions" $
          rebootHandoff Nothing (Just "remember this") "archive facts"
            == Just "archive facts\n# note from the previous session\nremember this",
        checkV verbosity "both prompts compose instructions, archive facts, and note" $
          rebootHandoff (Just "you left a note") (Just "remember this") "archive facts"
            == Just "you left a note\n\narchive facts\n# note from the previous session\nremember this"
      ]
  root <- tempRoot "free-agent-refresh"
  let sessionFile = root </> ".sessions" </> "seat.sid"
  createDirectoryIfMissing True (root </> ".sessions")
  TIO.writeFile sessionFile "old-session\n"
  let bus = writeCursor "seat" 41 defaultBusState
  note <- preserveForRefresh bus "seat" sessionFile request
  sessionGone <- not <$> doesFileExist sessionFile
  requestAbsent <- not <$> doesFileExist (root </> ".refresh-seat")
  handoffsAbsent <- not <$> doesDirectoryExist (root </> "handoffs")
  archives <- listDirectory (root </> ".sessions")
  archiveName <- case archives of
    [name] -> pure name
    _ -> fail "refresh did not leave exactly one sid archive"
  archive <- TIO.readFile (root </> ".sessions" </> archiveName)
  let cursor = readCursorAll bus "seat"
  preservationChecks <-
    sequence
      [ checkV verbosity "accepted refresh archives the old sid without a request file" $
          sessionGone && requestAbsent && "seat.sid.pre-refresh-" `T.isPrefixOf` T.pack archiveName,
        checkV verbosity "handoff is a returned value rather than a control file" handoffsAbsent,
        checkV verbosity "archived sid preserves the old session" $ T.strip archive == "old-session",
        checkV verbosity "handoff carries measured tokens and old sid" $ "150000" `T.isInfixOf` note && "old-session" `T.isInfixOf` note,
        checkV verbosity "refresh preserves cursor" $ cursor == 41,
        checkV verbosity "handoff names no objectives" $ not ("JEV" `T.isInfixOf` note)
      ]
  removePathForcibly root
  pure (concat [agentChecks, promptChecks, preservationChecks])
