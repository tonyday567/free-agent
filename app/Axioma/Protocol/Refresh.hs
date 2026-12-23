{-# LANGUAGE OverloadedStrings #-}

module Axioma.Protocol.Refresh
  ( refreshTopic,
  )
where

import Axioma.Run (check)
import Axioma.Test (tempRoot)
import Bus.Post (unStamped)
import Bus.State (defaultBoardState, readCursorAll, writeCursor)
import Circuit.Category (K (..))
import Circuit.Channel (Channel (Channel), Step (..))
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Time (UTCTime (..), addUTCTime, fromGregorian)
import FreeAgent.Agent (Agent, actionAgent)
import FreeAgent.Protocol.Refresh
  ( RefreshLegs (..),
    RefreshObservation (..),
    RefreshRequest (..),
    RefreshState (..),
    defaultRefreshAllowedTokens,
    defaultRefreshSoftTokens,
    initialRefreshState,
    preserveForRefresh,
    preserveForRefreshWith,
    rebootHandoff,
    refresh,
    standardCodePolicy,
    standardCodePolicyWith,
    standardDshPolicy,
  )
import FreeAgent.SeatState (RefreshPolicy (..))
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, listDirectory, removePathForcibly)
import System.FilePath ((</>))

refreshTopic :: IO [Bool]
refreshTopic = do
  putStrLn "Fused refresh Step"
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
  let invalidPolicy = standardCodePolicyWith 400000 250000
  (invalidState, (_, invalidObservation)) <-
    runRefresh
      (refresh (actionAgent (const (pure (Right 300000)))) mainAgent)
      (initialRefreshState, (now, Just invalidPolicy, ()))
  let request = RefreshRequest now 150000 policy
  agentChecks <-
    sequence
      [ check "below threshold preserves main output and records usage" $
          belowOutput == "main output"
            && belowObservation == RefreshObserved 149999
            && refreshUsage belowState == Just (Right 149999)
            && refreshPending belowState == Nothing,
        check "threshold emits a typed request carrying the selected policy" $
          dueObservation == RefreshRequested request
            && refreshPending dueState == Just request,
        check "pending request is stable until the protocol acknowledges it" $
          pendingObservation == RefreshRequested request
            && refreshUsage pendingState == Just (Right 150000)
            && refreshPending pendingState == Just request,
        check "usage failure is a fact rather than a file or stop decision" $
          errorObservation == RefreshUsageUnavailable "usage unavailable"
            && refreshUsage errorState == Just (Left "usage unavailable")
            && refreshPending errorState == Nothing,
        check "disabled refresh does not measure usage" $
          disabledOutput == "main output"
            && disabledObservation == RefreshDisabled
            && refreshUsage disabledState == Nothing,
        check "DSH refresh policy defaults are soft 250k and allowed 400k" $
          defaultRefreshSoftTokens == 250000
            && defaultRefreshAllowedTokens == 400000
            && policyTokens standardDshPolicy == 250000
            && policyAllowedTokens standardDshPolicy == 400000
            && policyAllowedTokens (standardCodePolicy 150000) == 400000,
        check "policy with allowed ceiling below soft threshold fails closed" $
          case invalidObservation of
            RefreshUsageUnavailable err ->
              "below soft tokens" `T.isInfixOf` err
                && refreshPending invalidState == Nothing
            _ -> False
      ]
  promptChecks <-
    sequence
      [ check "no reboot prompts emit no fresh-session post" $
          rebootHandoff "seat" Nothing Nothing "archive facts" == [],
        check "post-reboot prompt is addressed refresh mail" $
          rebootHandoff "seat" (Just "read the readme") Nothing "archive facts"
            == [unStamped ["refresh"] ["seat"] [] "read the readme"],
        check "pre-reboot note carries archive facts without post instructions" $
          rebootHandoff "seat" Nothing (Just "remember this") "archive facts"
            == [unStamped ["refresh"] ["seat"] [] "archive facts\n# note from the previous session\nremember this"],
        check "both prompts compose instructions, archive facts, and note" $
          rebootHandoff "seat" (Just "you left a note") (Just "remember this") "archive facts"
            == [unStamped ["refresh"] ["seat"] [] "you left a note\n\narchive facts\n# note from the previous session\nremember this"]
      ]
  root <- tempRoot "free-agent-refresh"
  let sessionFile = root </> ".sessions" </> "seat.sid"
  createDirectoryIfMissing True (root </> ".sessions")
  TIO.writeFile sessionFile "old-session\n"
  let bus = writeCursor "seat" 41 defaultBoardState
  archiveFacts <- preserveForRefresh bus "seat" sessionFile request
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
      [ check "accepted refresh archives the old sid without a request file" $
          sessionGone && requestAbsent && "seat.sid.pre-refresh-" `T.isPrefixOf` T.pack archiveName,
        check "handoff leaves no control file" handoffsAbsent,
        check "archived sid preserves the old session" $ T.strip archive == "old-session",
        check "archive facts carry measured tokens and old sid" $ "150000" `T.isInfixOf` archiveFacts && "old-session" `T.isInfixOf` archiveFacts,
        check "refresh preserves cursor" $ cursor == 41,
        check "archive facts name no objectives" $ not ("JEV" `T.isInfixOf` archiveFacts)
      ]
  removePathForcibly root
  scriptedRoot <- tempRoot "free-agent-refresh-scripted"
  orderRef <- newIORef []
  let scriptedSessionFile = scriptedRoot </> "seat.sid"
      scriptedLegs =
        RefreshLegs
          { refreshReadSessionFile = \path -> do
              modifyIORef' orderRef (<> ["read:" <> T.pack path])
              pure " old-session\n",
            refreshRenameSessionFile = \fromPath toPath ->
              modifyIORef' orderRef (<> ["rename:" <> T.pack fromPath <> "->" <> T.pack toPath])
          }
  scriptedFacts <- preserveForRefreshWith scriptedLegs bus "seat" scriptedSessionFile request
  scriptedOrder <- readIORef orderRef
  let renamePrefix = "rename:" <> T.pack scriptedSessionFile <> "->" <> T.pack scriptedSessionFile <> ".pre-refresh-"
      scriptedOrderWitness = case scriptedOrder of
        [readStep, renameStep] ->
          readStep == "read:" <> T.pack scriptedSessionFile
            && renamePrefix `T.isPrefixOf` renameStep
        _ -> False
      scriptedFactsWitness =
        "150000" `T.isInfixOf` scriptedFacts
          && "old-session" `T.isInfixOf` scriptedFacts
          && "bus cursor preserved at: 41" `T.isInfixOf` scriptedFacts
  scriptedChecks <-
    sequence
      [ check "scripted refresh legs run the same archive transition and preserve archive facts" $
          scriptedOrderWitness && scriptedFactsWitness
      ]
  removePathForcibly scriptedRoot
  pure (concat [agentChecks, promptChecks, preservationChecks, scriptedChecks])
