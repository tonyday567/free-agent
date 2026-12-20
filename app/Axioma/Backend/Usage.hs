{-# LANGUAGE OverloadedStrings #-}

module Axioma.Backend.Usage
  ( usageTopic,
  )
where

import Axioma.Test (tempRoot)
import Circuit.Axioma.Test (Verbosity (..), checkV)
import Control.Monad (when)
import Data.Either (fromRight, isLeft)
import Data.Functor.Identity (Identity, runIdentity)
import Data.Maybe (isJust)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import FreeAgent.Backend.Usage
  ( DshAttemptUsage (..),
    MeterSample (..),
    UsageIdentity (..),
    UsageLegs (..),
    UsageTotal (..),
    dshLogSample,
    dshSessionMeter,
    hermesExportSample,
    hermesSessionMeter,
    latestDshPromptTokens,
    parseDshSessionLog,
    promptTokensFromExport,
    readDshSessionUsage,
    readUsageIdentity,
    renderUsageIdentity,
    usageIdentityFromFile,
    usageIdentityMeter,
    usageShares,
  )
import System.Directory (createDirectoryIfMissing, removePathForcibly)
import System.FilePath ((</>))

usageTopic :: Verbosity -> IO [Bool]
usageTopic verbosity = do
  when (verbosity == Axioms) $ putStrLn "Hermes latest-prompt usage"
  let valid = "{\"model_config\":{\"_usage_anchor\":{\"prompt_tokens\":24111}},\"input_tokens\":18735}"
      stringConfig = "{\"model_config\":\"{\\\"_usage_anchor\\\":{\\\"prompt_tokens\\\":24111}}\"}"
  anchorChecks <-
    sequence
      [ checkV verbosity "usage anchor beats cumulative input" $ promptTokensFromExport valid == Right 24111,
        checkV verbosity "string-encoded live model_config unwraps" $ promptTokensFromExport stringConfig == Right 24111,
        checkV verbosity "cumulative input alone is not a context measurement" $ isLeft (promptTokensFromExport "{\"input_tokens\":18735}"),
        checkV verbosity "missing anchor is explicit" $ isLeft (promptTokensFromExport "{\"model_config\":{}}"),
        checkV verbosity "fractional anchor is rejected" $ isLeft (promptTokensFromExport "{\"model_config\":{\"_usage_anchor\":{\"prompt_tokens\":1.5}}}"),
        checkV verbosity "malformed export is rejected" $ isLeft (promptTokensFromExport "not-json"),
        checkV verbosity "empty export is rejected" $ isLeft (promptTokensFromExport "")
      ]

  let live =
        "{\"session_id\":\"session-live\",\"model\":\"deepseek/deepseek-v4-pro\","
          <> "\"provider\":\"nous\",\"api_calls\":2,\"input_tokens\":33424,"
          <> "\"output_tokens\":246,\"cache_read_tokens\":17408,"
          <> "\"cache_write_tokens\":0,\"total_tokens\":33670,"
          <> "\"completed\":true,\"failed\":false,"
          <> "\"auxiliary\":{\"api_calls\":1,\"total_tokens\":292},"
          <> "\"total_including_auxiliary\":{\"api_calls\":3,\"total_tokens\":33962}}"
      parsed = usageIdentityFromFile live
      expected =
        UsageIdentity
          { uiSession = "session-live",
            uiModel = "deepseek/deepseek-v4-pro",
            uiProvider = "nous",
            uiRequests = 2,
            uiC = 17408,
            uiF = 16016,
            uiO = 246,
            uiMass = 33670,
            uiAuxiliary = Just (UsageTotal 1 292),
            uiIncluding = Just (UsageTotal 3 33962)
          }
  identityChecks <-
    sequence
      [ checkV verbosity "usage-file extracts the real session C/F/O identity" $ parsed == Right expected,
        checkV verbosity "C/F/O shares divide by main mass" $ case parsed of
          Left _ -> False
          Right u ->
            let (c, f, o) = usageShares u
             in abs (c - 51.70) < 0.01 && abs (f - 47.57) < 0.01 && abs (o - 0.73) < 0.01,
        checkV verbosity "usage-file render names unavailable context history" $ case parsed of
          Left _ -> False
          Right u -> "ctx0=unavailable" `T.isInfixOf` renderUsageIdentity u && "compaction segments=unavailable" `T.isInfixOf` renderUsageIdentity u,
        checkV verbosity "total-prompt accounting mismatch fails closed" $
          isLeft (usageIdentityFromFile (T.replace "\"total_tokens\":33670" "\"total_tokens\":33671" live)),
        checkV verbosity "cache traffic cannot exceed input" $
          isLeft (usageIdentityFromFile (T.replace "\"cache_read_tokens\":17408" "\"cache_read_tokens\":33425" live)),
        checkV verbosity "failed runs are not metered as live sessions" $
          isLeft (usageIdentityFromFile (T.replace "\"failed\":false" "\"failed\":true" live))
      ]
  when (verbosity == Axioms) $ putStrLn "DSH native exact-token meter"
  let dshLog =
        T.unlines
          [ "{\"type\":\"session\",\"version\":4,\"id\":\"dsh-sid\",\"createdAt\":1,\"isSeeded\":false}",
            "{\"type\":\"request/header\",\"seq\":10,\"data\":{\"header\":{\"config\":{\"provider\":\"deepseek-official\",\"model\":\"deepseek-v4-flash\"}}}}",
            "{\"type\":\"assistant/message\",\"seq\":11,\"data\":{\"turn\":1,\"step\":1,\"usage\":{\"inputTokens\":100,\"outputTokens\":7,\"cacheReadTokens\":1000,\"cacheWriteTokens\":50}}}",
            "{\"type\":\"assistant/attempt\",\"seq\":12,\"data\":{\"turn\":1,\"step\":2,\"stream\":[{\"type\":\"chunk\",\"chunk\":{\"type\":\"usage\",\"usage\":{\"inputTokens\":20,\"outputTokens\":1,\"cacheReadTokens\":500}}}]}}",
            "{\"type\":\"assistant/message\",\"seq\":13,\"data\":{\"turn\":2,\"step\":1,\"usage\":{\"inputTokens\":10,\"outputTokens\":3,\"cacheReadTokens\":1200,\"reasoningTokens\":2}}}"
          ]
      parsedDsh = parseDshSessionLog dshLog
      attemptPrompts = either (const []) (map dshAttemptPromptTokens) parsedDsh
      latestDsh = either (const Nothing) latestDshPromptTokens parsedDsh
      malformedUsage = T.replace "\"inputTokens\":10" "\"inputTokens\":-10" dshLog
  exactChecks <-
    sequence
      [ checkV verbosity "DSH native log yields exact per-attempt prompt tokens (input + cache read/write)" $
          attemptPrompts == [1150, 520, 1210] && latestDsh == Just 1210,
        checkV verbosity "DSH native log retains attempt metadata and used stream usage sample" $
          case parsedDsh of
            Right [_, attempt, message] ->
              dshAttemptTurn attempt == Just 1
                && dshAttemptStep attempt == Just 2
                && dshAttemptOutputTokens attempt == 1
                && dshAttemptTurn message == Just 2
                && dshAttemptSeq message == Just 13
                && dshAttemptReasoningTokens message == Just 2
            _ -> False,
        checkV verbosity "malformed DSH usage fails closed" $ isLeft (parseDshSessionLog malformedUsage),
        checkV verbosity "DSH log without exact assistant usage yields no meter" $
          latestDshPromptTokens [] == Nothing && not (isJust (latestDshPromptTokens []))
      ]
  let acpOccupancyOnly = "{\"sessionUpdate\":\"usage_update\",\"used\":999999,\"size\":1000000}\n"
      occupancyParsed = parseDshSessionLog acpOccupancyOnly
  occupancyCheck <-
    checkV verbosity "ACP usage_update occupancy frame never supplies the exact native refresh meter" $
      case occupancyParsed of
        Right attempts -> null attempts && latestDshPromptTokens attempts == Nothing
        Left _ -> False
  dshRoot <- tempRoot "free-agent-dsh-usage"
  let sessionFile = dshRoot </> "seat.sid"
      sessionDir = dshRoot </> "sessions" </> "--workspace--" </> "dsh-sid"
      usageReportFile = dshRoot </> "usage.json"
  createDirectoryIfMissing True sessionDir
  TIO.writeFile sessionFile "dsh-sid\n"
  TIO.writeFile (sessionDir </> "session.v4.jsonl") dshLog
  TIO.writeFile usageReportFile live
  meterResult <- readDshSessionUsage dshRoot sessionFile
  missingMeter <- readDshSessionUsage dshRoot (dshRoot </> "missing.sid")
  productionIdentity <- readUsageIdentity usageReportFile
  let hermesExport = "{\"model_config\":{\"_usage_anchor\":{\"prompt_tokens\":321}}}"
      scriptedLegs =
        UsageLegs
          { meterReadSessionFile = \label _ ->
              pure (Right (if label == "DSH session" then " dsh-sid\n" else "hermes-sid\n")),
            meterListDshLogs = \_ _ -> pure (Right ["/native/session.v4.jsonl"]),
            meterReadDshLog = \_ -> pure (Right dshLog),
            meterRunHermesExport = \_ -> pure (Right hermesExport),
            meterReadUsageReport = \_ -> pure (Right live)
          } ::
          UsageLegs Identity
      scriptedDsh = runIdentity (dshSessionMeter scriptedLegs "/tmp/dsh" "/tmp/seat.sid")
      scriptedHermes = runIdentity (hermesSessionMeter scriptedLegs "/tmp/hermes.sid")
      scriptedIdentity = runIdentity (usageIdentityMeter scriptedLegs "/tmp/usage.json")
      alternateLog =
        "{\"type\":\"assistant/message\",\"seq\":1,\"data\":{\"usage\":{\"inputTokens\":40,\"outputTokens\":2,\"cacheReadTokens\":2,\"cacheWriteTokens\":0}}}\n"
      alternateLegs = scriptedLegs {meterReadDshLog = \_ -> pure (Right alternateLog)}
      alternateDsh = runIdentity (dshSessionMeter alternateLegs "/tmp/dsh" "/tmp/seat.sid")
      missingLogLegs = scriptedLegs {meterListDshLogs = \_ _ -> pure (Right [])}
      missingLogMeter = runIdentity (dshSessionMeter missingLogLegs "/tmp/dsh" "/tmp/seat.sid")
      occupancyLog = "{\"sessionUpdate\":\"usage_update\",\"used\":999999,\"size\":1000000}\n"
      occupancyLegs = scriptedLegs {meterReadDshLog = \_ -> pure (Right occupancyLog)}
      occupancyMeter = runIdentity (dshSessionMeter occupancyLegs "/tmp/dsh" "/tmp/seat.sid")
      mutantCacheWrite usage =
        usage {dshAttemptPromptTokens = dshAttemptInputTokens usage + dshAttemptCacheReadTokens usage}
      parsedAttempts = fromRight [] parsedDsh
      mutantCachePrompts = map (dshAttemptPromptTokens . mutantCacheWrite) parsedAttempts
      cacheWitness prompts = prompts == [1150, 520, 1210]
      mutantLatest attempts = case attempts of
        [] -> Nothing
        xs -> Just (sum (map dshAttemptPromptTokens xs))
      latestWitness f = either (const False) (\attempts -> f attempts == Just 1210) parsedDsh
      mutantFallback = Right (MeterSample "dsh-sid" 999999)
  meterChecks <-
    sequence
      [ checkV verbosity "DSH session id resolves native log and returns exact latest prompt tokens" $
          meterResult == Right ("dsh-sid", 1210),
        checkV verbosity "missing DSH session evidence fails closed rather than falling back to occupancy" $
          isLeft missingMeter,
        checkV verbosity "pure meter calculations produce explicit samples" $
          hermesExportSample "hermes-sid" valid == Right (MeterSample "hermes-sid" 24111)
            && dshLogSample "dsh-sid" "/native/session.v4.jsonl" dshLog == Right (MeterSample "dsh-sid" 1210),
        checkV verbosity "scripted pure legs and production IO run the same canonical meter transitions" $
          scriptedDsh == Right (MeterSample "dsh-sid" 1210)
            && scriptedHermes == Right (MeterSample "hermes-sid" 321)
            && scriptedIdentity == parsed
            && fmap (\(MeterSample sid tokens) -> (sid, tokens)) scriptedDsh == meterResult
            && productionIdentity == parsed,
        checkV verbosity "effect legs are substitutable without rewriting caller transitions" $
          alternateDsh == Right (MeterSample "dsh-sid" 42),
        checkV verbosity "missing native log and ACP occupancy-only log fail closed" $
          isLeft missingLogMeter && isLeft occupancyMeter,
        checkV verbosity "named mutation: dropping cache-write tokens fails the exact prompt-token witness" $
          cacheWitness attemptPrompts && not (cacheWitness mutantCachePrompts),
        checkV verbosity "named mutation: summing attempts instead of taking the latest fails the meter witness" $
          latestWitness latestDshPromptTokens && not (latestWitness mutantLatest),
        checkV verbosity "named mutation: occupancy or missing-log fallback fails the fail-closed witness" $
          isLeft missingLogMeter && isLeft occupancyMeter && not (isLeft mutantFallback)
      ]
  removePathForcibly dshRoot
  pure (anchorChecks <> identityChecks <> exactChecks <> [occupancyCheck] <> meterChecks)
