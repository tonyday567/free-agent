{-# LANGUAGE OverloadedStrings #-}

module Axioma.Protocol.Refresh
  ( refreshTopic,
  )
where

import Axioma.Test (tempRoot)
import Circuit.Axioma.Test (Verbosity (..), checkV)
import Circuit.Category (K (..))
import Circuit.Channel (Channel (Channel))
import Control.Monad (when)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Time (UTCTime (..), addUTCTime, fromGregorian)
import FreeAgent.Agent (Agent, actionAgent, runAgent)
import FreeAgent.Protocol.BusState (defaultBusState, readCursorAll, writeCursor)
import FreeAgent.Protocol.Refresh
  ( RefreshAgents (..),
    RefreshObservation (..),
    RefreshPolicy (..),
    RefreshRequest (..),
    RefreshState (..),
    decodeRefreshPolicy,
    initialRefreshState,
    preserveForRefresh,
    readRefreshPolicy,
    rebootHandoff,
    refresh,
    refreshCadence,
    refreshPolicyPath,
    standardCodePolicy,
  )
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, listDirectory, removePathForcibly)
import System.FilePath ((</>))

refreshTopic :: Verbosity -> IO [Bool]
refreshTopic verbosity = do
  when (verbosity == Axioms) $ putStrLn "Composable refresh Agent"
  let now = UTCTime (fromGregorian 2026 1 1) 0
      later = addUTCTime 1 now
      policy = standardCodePolicy 150000
      mainAgent :: Agent (K IO) () () Text
      mainAgent =
        Channel
          (K (\((), ()) -> pure ()))
          (K (\() -> pure ((), "main output")))
      observed selected tokens =
        runAgent
          (refresh (RefreshAgents (actionAgent (const (pure (Right selected)))) (actionAgent (const (pure tokens)))) mainAgent)
          (initialRefreshState (), (now, ()))
  (belowState, (belowOutput, belowObservation)) <- observed (Just policy) (Right 149999)
  (dueState, (_, dueObservation)) <- observed (Just policy) (Right 150000)
  (errorState, (_, errorObservation)) <- observed (Just policy) (Left "usage unavailable")
  (disabledState, (disabledOutput, disabledObservation)) <-
    runAgent
      (refresh (RefreshAgents (actionAgent (const (pure (Right Nothing)))) (actionAgent (const (fail "disabled policy measured usage")))) mainAgent)
      (initialRefreshState (), (now, ()))
  (_, (_, policyErrorObservation)) <-
    runAgent
      (refresh (RefreshAgents (actionAgent (const (pure (Left "bad json")))) (actionAgent (const (fail "invalid policy measured usage")))) mainAgent)
      (initialRefreshState (), (now, ()))
  (pendingState, (_, pendingObservation)) <-
    runAgent
      (refresh (RefreshAgents (actionAgent (const (pure (Right (Just policy))))) (actionAgent (const (pure (Right 200000))))) mainAgent)
      (dueState, (later, ()))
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
            && refreshPending dueState == Just request
            && refreshHistory dueState == [],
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
            && refreshUsage disabledState == Nothing,
        checkV verbosity "invalid JSON is a policy fact and does not measure usage" $
          policyErrorObservation == RefreshPolicyUnavailable "bad json"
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
  let liveJson =
        "{\"tokens\":300000,\"prompts\":\"code\",\"agents\":{"
          <> "\"chisel\":{\"tokens\":200000},"
          <> "\"coder\":{\"tokens\":null},"
          <> "\"max\":{\"prompts\":{\"pre_reboot\":\"leave a note\"}}}}"
  policyChecks <-
    sequence
      [ checkV verbosity "default JSON policy applies standard code prompts to any agent" $
          decodeRefreshPolicy "other" liveJson == Right (Just (standardCodePolicy 300000)),
        checkV verbosity "agent limit overrides default and inherits code prompts" $
          decodeRefreshPolicy "chisel" liveJson == Right (Just (standardCodePolicy 200000)),
        checkV verbosity "null agent limit disables refresh" $
          decodeRefreshPolicy "coder" liveJson == Right Nothing,
        checkV verbosity "custom prompt object independently selects pre and post prompts" $
          decodeRefreshPolicy "max" liveJson == Right (Just (RefreshPolicy 300000 (Just "leave a note") Nothing)),
        checkV verbosity "malformed token state fails closed" $
          case decodeRefreshPolicy "seat" "{\"tokens\":true}" of
            Left _ -> True
            Right _ -> False
      ]
  let (ten, stopTen) = refreshCadence now (replicate 9 (addUTCTime (-1) now))
      (_, stopEleven) = refreshCadence now (replicate 10 (addUTCTime (-1) now))
      (pruned, stopPruned) = refreshCadence now (replicate 10 (addUTCTime (-61) now))
  cadenceChecks <-
    sequence
      [ checkV verbosity "ten refreshes inside a minute remain restartable" $ length ten == 10 && not stopTen,
        checkV verbosity "the eleventh refresh inside a minute is refused" stopEleven,
        checkV verbosity "refresh history outside the minute does not trip the limit" $ length pruned == 1 && not stopPruned
      ]
  root <- tempRoot "free-agent-refresh"
  let policyFile = refreshPolicyPath root
  missingPolicy <- readRefreshPolicy policyFile "seat"
  TIO.writeFile policyFile "{\"tokens\":300000,\"prompts\":\"none\"}"
  firstPolicy <- readRefreshPolicy policyFile "seat"
  TIO.writeFile policyFile "{\"tokens\":200000,\"prompts\":\"none\"}"
  editedPolicy <- readRefreshPolicy policyFile "seat"
  liveFileChecks <-
    sequence
      [ checkV verbosity "missing JSON file disables refresh" $ missingPolicy == Right Nothing,
        checkV verbosity "rereading JSON observes a manual limit edit" $
          firstPolicy == Right (Just (RefreshPolicy 300000 Nothing Nothing))
            && editedPolicy == Right (Just (RefreshPolicy 200000 Nothing Nothing))
      ]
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
  pure (concat [agentChecks, promptChecks, policyChecks, cadenceChecks, liveFileChecks, preservationChecks])
