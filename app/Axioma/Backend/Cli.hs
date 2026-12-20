{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Backend interruption, ceiling, and pure/scripted CLI run witnesses.
module Axioma.Backend.Cli
  ( cliTopic,
  )
where

import Axioma.Test (tempRoot)
import Circuit.Axioma.Test (Verbosity (..), checkV)
import Control.Applicative ((<|>))
import Control.Exception (IOException, bracket, try)
import Control.Monad (when)
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import FreeAgent.Backend
  ( BackendEvent (..),
    BackendEvidence (..),
    BackendOutcome (..),
    BackendOutput (..),
    CliLegs (..),
    CliRun (..),
    FailureKind (..),
    OutputChannel (..),
    RunInput (..),
    RunReport (..),
    RunResult (..),
    Session,
    applyCliPersistence,
    closeSession,
    defaultRequest,
    nextEvent,
    openBackend,
    processBackend,
    runCliResult,
    runCliWith,
    sendSession,
  )
import FreeAgent.Backend.Cli (Cli (..), StderrPolicy (..), cliCeiling, cliDetached, cliInterrupted, parseSessionId, routeStderr)
import System.Directory (removePathForcibly)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Timeout (timeout)

cliTopic :: Verbosity -> IO [Bool]
cliTopic verbosity = do
  when (verbosity == Axioms) $ putStrLn "interruption classification"
  z1a <-
    checkV verbosity "Z1a exit 130 and the interruption words are both interruptions" $
      cliInterrupted (ExitFailure 130) ""
        && cliInterrupted ExitSuccess "Operation interrupted: waiting for model response (4.8s elapsed)."
  z1b <-
    checkV verbosity "Z1b an ordinary failure is not an interruption" $
      not (cliInterrupted (ExitFailure 1) "transient backend error")
        && not (cliInterrupted (ExitFailure 143) "killed")
  z1c <-
    checkV verbosity "Z1c only an explicit unknown gateway outcome is detached" $
      cliDetached (ExitFailure 1) "Error: Gateway disconnected; turn outcome is unknown. Do not resend the work."
        && not (cliDetached (ExitFailure 1) "Gateway disconnected before the request was sent; nothing was sent.")
        && not (cliDetached ExitSuccess "Gateway disconnected; turn outcome is unknown")

  when (verbosity == Axioms) $ putStrLn "tool-iteration ceiling classification"
  z3a <-
    checkV verbosity "Z3a exit 2 with a partial verdict is a ceiling" $
      cliCeiling (ExitFailure 2) "partial work\nturn_partial:true\nturn_exit_reason:max_iterations_reached(500)"
  z3b <-
    checkV verbosity "Z3b exit 2 without the partial verdict is an ordinary failure" $
      not (cliCeiling (ExitFailure 2) "provider error\nturn_partial:false\nturn_exit_reason:provider_error")
  z3c <-
    checkV verbosity "Z3c an interruption, a plain failure and a success are never ceilings" $
      not (cliCeiling (ExitFailure 130) "turn_partial:true")
        && not (cliCeiling (ExitFailure 1) "turn_partial:true")
        && not (cliCeiling ExitSuccess "turn_partial:true")

  when (verbosity == Axioms) $ putStrLn "CLI process run transitions"
  runChecks <-
    sequence
      [ checkV verbosity "pure CliRun/RunInput->RunResult routes stderr, builds evidence, and decides session persistence and tee" (routingBehaviour runCliResult),
        checkV verbosity "outcome precedence cancelled > stale > ceiling > interrupted > exhausted > detached > failed > completed with report and recovery variants" (precedenceWitness runCliResult),
        checkV verbosity "named mutation: cancelled after stale precedence fails the CLI precedence witness" (precedenceWitness runCliResult && not (precedenceWitness mutantCancelledAfterStale)),
        checkV verbosity "named mutation: stale after ceiling precedence fails the CLI precedence witness" (precedenceWitness runCliResult && not (precedenceWitness mutantStaleAfterCeiling)),
        checkV verbosity "pure session-write decision uses report then scraped id, never the stored old id" (persistenceBehaviour runCliResult),
        checkV verbosity "named mutation: wrong sid persistence fails the CLI session-write witness" (persistenceBehaviour runCliResult && not (persistenceBehaviour mutantWrongSidPersistence)),
        checkV verbosity "named mutation: dropping stderr merge/mark fails the CLI routing witness" (routingBehaviour runCliResult && not (routingBehaviour mutantDropStderrMerge)),
        checkV verbosity "named mutation: dropping stderr tee fails the CLI routing witness" (routingBehaviour runCliResult && not (routingBehaviour mutantDropStderrTee)),
        checkV verbosity "persistence failure folds Detached into qualified Detached and other outcomes into ProcessFailure with raw outputs" (persistenceFailureWitness runCliResult),
        checkV verbosity "scripted CLI runner sequences spawn/write/wait/read/tee/persist/emit and records leg effects" scriptedStructureWitness,
        checkV verbosity "scripted persistence failure uses applyCliPersistence before emitting routed outputs" scriptedPersistFailureWitness,
        checkV verbosity "cancelled before spawn settles with no CLI legs; cancelled after spawn terminates and keeps evidence" cancelledRunWitness,
        checkV verbosity "wrapper refusal: pure transition shared by scripted legs, bypass fails named witness, legs substitutable" wrapperRefusalWitness
      ]
  production <- productionCliWitness verbosity
  pure ([z1a, z1b, z1c, z3a, z3b, z3c] <> runChecks <> [production])

-- * Scripted legs for the CLI run runner

data CliScriptState = CliScriptState
  { cliScriptSpawns :: [(FilePath, [String])],
    cliScriptWrites :: [String],
    cliScriptWaits :: Int,
    cliScriptTerminates :: Int,
    cliScriptTees :: [(FilePath, Text)],
    cliScriptPersists :: [(FilePath, Text)],
    cliScriptEmits :: [BackendOutput],
    cliScriptReports :: Int,
    cliScriptCancels :: Int,
    cliScriptExit :: ExitCode,
    cliScriptStdout :: Text,
    cliScriptStderr :: Text,
    cliScriptReportRaw :: Maybe Text,
    cliScriptReport :: Maybe RunReport,
    cliScriptCancelledFlags :: [Bool],
    cliScriptKilled :: Bool,
    cliScriptPersistResult :: Either Text ()
  }

emptyCliScript :: CliScriptState
emptyCliScript =
  CliScriptState
    { cliScriptSpawns = [],
      cliScriptWrites = [],
      cliScriptWaits = 0,
      cliScriptTerminates = 0,
      cliScriptTees = [],
      cliScriptPersists = [],
      cliScriptEmits = [],
      cliScriptReports = 0,
      cliScriptCancels = 0,
      cliScriptExit = ExitSuccess,
      cliScriptStdout = "",
      cliScriptStderr = "",
      cliScriptReportRaw = Nothing,
      cliScriptReport = Nothing,
      cliScriptCancelledFlags = [False, False, False],
      cliScriptKilled = False,
      cliScriptPersistResult = Right ()
    }

newtype CliScript a = CliScript
  { runCliScript :: CliScriptState -> (a, CliScriptState)
  }

instance Functor CliScript where
  fmap f (CliScript run) = CliScript $ \state ->
    let (value, next) = run state in (f value, next)

instance Applicative CliScript where
  pure value = CliScript $ \state -> (value, state)
  CliScript runF <*> CliScript runA = CliScript $ \state ->
    let (f, next) = runF state
        (value, final) = runA next
     in (f value, final)

instance Monad CliScript where
  CliScript run >>= next = CliScript $ \state ->
    let (value, nextState) = run state
     in runCliScript (next value) nextState

cliScriptLegs :: CliLegs CliScript String
cliScriptLegs =
  CliLegs
    { cliSpawn = \command argv ->
        CliScript $ \state ->
          (Right "proc", state {cliScriptSpawns = cliScriptSpawns state <> [(command, argv)]}),
      cliWrite = \_ input ->
        CliScript $ \state ->
          ((), state {cliScriptWrites = cliScriptWrites state <> [input]}),
      cliRead = \_ ->
        CliScript $ \state ->
          ((cliScriptStdout state, cliScriptStderr state), state),
      cliWait = \_ ->
        CliScript $ \state ->
          (cliScriptExit state, state {cliScriptWaits = cliScriptWaits state + 1}),
      cliTerminate = \_ ->
        CliScript $ \state ->
          ((), state {cliScriptTerminates = cliScriptTerminates state + 1}),
      cliCleanup = \_ -> CliScript $ \state -> ((), state),
      cliTee = \path text ->
        CliScript $ \state ->
          ((), state {cliScriptTees = cliScriptTees state <> [(path, text)]}),
      cliPersist = \path sid ->
        CliScript $ \state ->
          (cliScriptPersistResult state, state {cliScriptPersists = cliScriptPersists state <> [(path, sid)]}),
      cliEmit = \output ->
        CliScript $ \state ->
          ((), state {cliScriptEmits = cliScriptEmits state <> [output]}),
      cliCancelled =
        CliScript $ \state ->
          let (flag, rest) = case cliScriptCancelledFlags state of
                (c : cs) -> (c, cs)
                [] -> (False, [])
           in (flag, state {cliScriptCancelledFlags = rest, cliScriptCancels = cliScriptCancels state + 1}),
      cliKilled = CliScript $ \state -> (cliScriptKilled state, state),
      cliClearReport = \_ -> CliScript $ \state -> ((), state),
      cliReadReport = \_ ->
        CliScript $ \state ->
          ((cliScriptReportRaw state, cliScriptReport state), state {cliScriptReports = cliScriptReports state + 1})
    }

cliScriptLegsAlt :: CliLegs CliScript String
cliScriptLegsAlt =
  cliScriptLegs
    { cliRead = \_ -> CliScript $ \state -> (("alt-out\n", "alt-err\n"), state),
      cliWait = \_ -> CliScript $ \state -> (ExitFailure 3, state {cliScriptWaits = cliScriptWaits state + 1})
    }

-- * Pure transition witnesses and named mutations

type CliTransition = CliRun -> RunInput -> RunResult

testCli :: StderrPolicy -> Maybe FilePath -> Maybe FilePath -> Cli
testCli policy tee report =
  Cli
    { cliCommand = "fake-cli",
      cliArgv = \prompt mSid -> ["-p", T.unpack prompt] <> maybe [] (\sid -> ["--resume", T.unpack sid]) mSid,
      cliStdin = const "",
      cliSessionFile = "seat.sid",
      cliSessionId = parseSessionId,
      cliStale = \_ raw -> "STALE-MARK" `T.isInfixOf` raw,
      cliExhausted = \_ raw -> "EXHAUSTED-MARK" `T.isInfixOf` raw,
      cliScrub = T.strip,
      cliStderr = policy,
      cliStderrTee = tee,
      cliSessionReport = report,
      cliRecoveryArgv = Nothing
    }

cliRunFor :: Cli -> Maybe Text -> Bool -> CliRun
cliRunFor cli stored recovering =
  CliRun
    { cliRunRecipe = cli,
      cliRunArgv = cliArgv cli "hello" stored,
      cliRunStdin = cliStdin cli "hello",
      cliRunStored = stored,
      cliRunRecovering = recovering
    }

outcomeTag :: BackendOutcome -> Text
outcomeTag outcome = case outcome of
  Completed _ -> "completed"
  Detached _ _ -> "detached"
  Cancelled _ -> "cancelled"
  Failed _ _ _ -> "failed"
  Stale _ _ -> "stale"
  Exhausted _ _ -> "exhausted"
  Interrupted _ _ -> "interrupted"
  Ceiling _ _ -> "ceiling"
  Unavailable _ -> "unavailable"

staleWins :: CliRun -> RunInput -> Bool
staleWins run input =
  not (cliRunRecovering run)
    && isJust (cliRunStored run)
    && cliStale (cliRunRecipe run) (runExit input) (runStdout input <> runStderr input)

ceilingWins :: CliRun -> RunInput -> Bool
ceilingWins _ input =
  let raw = runStdout input <> runStderr input
   in cliCeiling (runExit input) raw
        || (runExit input == ExitFailure 2 && maybe False reportPartial (runReport input))

precedenceWitness :: CliTransition -> Bool
precedenceWitness transition =
  let cli = testCli StderrMerge Nothing Nothing
      staleRun = cliRunFor cli (Just "old-sid") False
      recoveringRun = cliRunFor cli (Just "old-sid") True
      freshRun = cliRunFor cli Nothing False
      outTag run input = outcomeTag (runResultOutcome (transition run input))
      markers =
        "out\nSTALE-MARK\nturn_partial:true\nOperation interrupted\nEXHAUSTED-MARK\nGateway disconnected; turn outcome is unknown.\n"
      allMarkers = RunInput (ExitFailure 2) markers "" Nothing Nothing False False
      interruptedInput =
        RunInput
          (ExitFailure 1)
          "out\nSTALE-MARK\nOperation interrupted\nEXHAUSTED-MARK\nGateway disconnected; turn outcome is unknown.\n"
          ""
          Nothing
          Nothing
          False
          False
      exhaustedInput =
        RunInput
          (ExitFailure 1)
          "out\nSTALE-MARK\nEXHAUSTED-MARK\nGateway disconnected; turn outcome is unknown.\n"
          ""
          Nothing
          Nothing
          False
          False
      detachedInput =
        RunInput
          (ExitFailure 1)
          "out\nGateway disconnected; turn outcome is unknown.\n"
          ""
          Nothing
          Nothing
          False
          False
      failedInput = RunInput (ExitFailure 1) "out\n" "" Nothing Nothing False False
      completedInput = RunInput ExitSuccess "out\n" "" Nothing Nothing False False
      reportCeilingInput =
        RunInput (ExitFailure 2) "out\n" "" Nothing (Just (RunReport (Just "sid") True False Nothing)) False False
      reportInterruptedInput =
        RunInput (ExitFailure 2) "out\n" "" Nothing (Just (RunReport (Just "sid") False True Nothing)) False False
   in outTag staleRun (allMarkers {runCancelled = True, runKilled = True}) == "cancelled"
        && outTag staleRun allMarkers == "stale"
        && outTag freshRun allMarkers == "ceiling"
        && outTag recoveringRun allMarkers == "ceiling"
        && outTag freshRun interruptedInput == "interrupted"
        && outTag freshRun exhaustedInput == "exhausted"
        && outTag freshRun detachedInput == "detached"
        && outTag freshRun failedInput == "failed"
        && outTag freshRun completedInput == "completed"
        && outTag freshRun reportCeilingInput == "ceiling"
        && outTag freshRun reportInterruptedInput == "interrupted"
        && outTag freshRun (failedInput {runCancelled = True}) == "failed"
        && outTag freshRun (completedInput {runCancelled = True, runKilled = True}) == "completed"
        && outTag freshRun (failedInput {runCancelled = True, runKilled = True}) == "cancelled"

mutantCancelledAfterStale :: CliTransition
mutantCancelledAfterStale run input =
  let result = runCliResult run input
   in if runCancelled input && runKilled input && staleWins run input
        then
          result
            { runResultOutcome =
                Stale (runStdout input <> runStderr input) (runResultEvidence result)
            }
        else result

mutantStaleAfterCeiling :: CliTransition
mutantStaleAfterCeiling run input =
  let result = runCliResult run input
   in if staleWins run input && ceilingWins run input
        then
          result
            { runResultOutcome =
                Ceiling (runStdout input <> runStderr input) (runResultEvidence result)
            }
        else result

mutantWrongSidPersistence :: CliTransition
mutantWrongSidPersistence run input =
  let result = runCliResult run input
   in result {runResultSessionWrite = cliRunStored run <|> runResultSessionWrite result}

routingBehaviour :: CliTransition -> Bool
routingBehaviour transition =
  let markCli = testCli StderrMark (Just "seat.stderr.log") Nothing
      mergeCli = testCli StderrMerge (Just "seat.stderr.log") Nothing
      dropCli = testCli StderrDrop (Just "seat.stderr.log") Nothing
      input = RunInput ExitSuccess "out\n" "err\n" Nothing Nothing False False
      markResult = transition (cliRunFor markCli Nothing False) input
      markEmptyResult = transition (cliRunFor markCli Nothing False) (input {runStderr = "  \n"})
      mergeResult = transition (cliRunFor mergeCli Nothing False) input
      dropResult = transition (cliRunFor dropCli Nothing False) input
      failedDropResult =
        transition (cliRunFor dropCli Nothing False) (input {runExit = ExitFailure 1})
      rawOk result = runResultEvidence result == BackendEvidence (Just 0) Nothing "out\nerr\n" Nothing Nothing Nothing
   in runResultReply markResult == "out\n\n-- stderr --\nerr"
        && rawOk markResult
        && runResultOutputs markResult == [BackendOutput ReplyOutput (runResultReply markResult)]
        && runResultTee markResult == Just ("seat.stderr.log", "err\n")
        && runResultReply markEmptyResult == "out"
        && runResultTee markEmptyResult == Just ("seat.stderr.log", "  \n")
        && runResultReply mergeResult == "out\nerr"
        && runResultReply dropResult == "out"
        && runResultOutputs dropResult == [BackendOutput ReplyOutput "out"]
        && runResultTee dropResult == Just ("seat.stderr.log", "err\n")
        && runResultOutputs failedDropResult
          == [BackendOutput StdoutOutput "out\n", BackendOutput StderrOutput "err\n"]
        && routeStderr StderrMark "err\n" == "\n-- stderr --\nerr\n"
        && routeStderr StderrDrop "err\n" == ""

mutantDropStderrMerge :: CliTransition
mutantDropStderrMerge run input =
  let cli = cliRunRecipe run
   in runCliResult (run {cliRunRecipe = cli {cliStderr = StderrDrop}}) input

mutantDropStderrTee :: CliTransition
mutantDropStderrTee run input =
  (runCliResult run input) {runResultTee = Nothing}

persistenceBehaviour :: CliTransition -> Bool
persistenceBehaviour transition =
  let cli = testCli StderrMerge Nothing Nothing
      storedOld = cliRunFor cli (Just "old-sid") False
      fresh = cliRunFor cli Nothing False
      newSidInput =
        RunInput
          ExitSuccess
          "ok\nsession_id: fresh-sid\n"
          ""
          Nothing
          Nothing
          False
          False
      freshResult = transition fresh newSidInput
      storedResult = transition storedOld newSidInput
      noSidResult = transition fresh (RunInput ExitSuccess "ok\n" "" Nothing Nothing False False)
      reportCli = testCli StderrMerge Nothing (Just "report.json")
      reportInput =
        RunInput
          ExitSuccess
          "session_id: fresh-sid\n"
          ""
          (Just "{\"session_id\":\"report-sid\"}")
          (Just (RunReport (Just "report-sid") False False (Just "end_turn")))
          False
          False
      reportResult = transition (cliRunFor reportCli Nothing False) reportInput
   in runResultSessionWrite freshResult == Just "fresh-sid"
        && runResultSessionWrite storedResult == Just "fresh-sid"
        && runResultSessionWrite noSidResult == Nothing
        && runResultSessionWrite reportResult == Just "report-sid"
        && runResultEvidence reportResult
          == BackendEvidence (Just 0) (Just "report-sid") "session_id: fresh-sid\n" (Just "end_turn") (Just "{\"session_id\":\"report-sid\"}") Nothing

persistenceFailureWitness :: CliTransition -> Bool
persistenceFailureWitness transition =
  let cli = testCli StderrMerge Nothing Nothing
      run0 = cliRunFor cli Nothing False
      detachedInput =
        RunInput
          (ExitFailure 1)
          "Gateway disconnected; turn outcome is unknown.\nsession_id: fresh-sid\n"
          ""
          Nothing
          Nothing
          False
          False
      completedInput = RunInput ExitSuccess "ok\nsession_id: fresh-sid\n" "" Nothing Nothing False False
      detached = applyCliPersistence (transition run0 detachedInput) (Left "disk full")
      completed = applyCliPersistence (transition run0 completedInput) (Left "disk full")
      detachedOk = case runResultOutcome detached of
        Detached why evidence ->
          why
            == "Gateway disconnected; turn outcome is unknown.\nsession_id: fresh-sid\n; session persistence failed: disk full"
            && evidenceSessionId evidence == Just "fresh-sid"
            && runResultOutputs detached == [BackendOutput StdoutOutput (runStdout detachedInput)]
        _ -> False
      completedOk = case runResultOutcome completed of
        Failed ProcessFailure why evidence ->
          why == "disk full"
            && evidenceSessionId evidence == Just "fresh-sid"
            && runResultOutputs completed == [BackendOutput StdoutOutput (runStdout completedInput)]
        _ -> False
      rightOk = applyCliPersistence (transition run0 completedInput) (Right ()) == transition run0 completedInput
   in detachedOk && completedOk && rightOk

-- * Scripted runner and wrapper-refusal witnesses

scriptedStructureWitness :: Bool
scriptedStructureWitness =
  let cli = testCli StderrMark (Just "seat.stderr.log") (Just "report.json")
      run0 = cliRunFor cli (Just "old-sid") False
      report = RunReport (Just "report-sid") False False (Just "end_turn")
      reportRaw = Just "{\"session_id\":\"report-sid\"}"
      input =
        RunInput
          ExitSuccess
          "out\nsession_id: fresh-sid\n"
          "err\n"
          reportRaw
          (Just report)
          False
          False
      expected = runCliResult run0 input
      initial =
        emptyCliScript
          { cliScriptExit = runExit input,
            cliScriptStdout = runStdout input,
            cliScriptStderr = runStderr input,
            cliScriptReportRaw = reportRaw,
            cliScriptReport = Just report,
            cliScriptCancelledFlags = [False, False, False]
          }
      (outcome, recorded) = runCliScript (runCliWith cliScriptLegs run0) initial
   in outcome == runResultOutcome expected
        && cliScriptSpawns recorded == [("fake-cli", cliArgv cli "hello" (Just "old-sid"))]
        && cliScriptWrites recorded == [cliStdin cli "hello"]
        && cliScriptWaits recorded == 1
        && cliScriptTerminates recorded == 0
        && cliScriptTees recorded == [("seat.stderr.log", "err\n")]
        && cliScriptPersists recorded == [("seat.sid", "report-sid")]
        && cliScriptEmits recorded == runResultOutputs expected
        && cliScriptReports recorded == 1
        && cliScriptCancels recorded == 3

scriptedPersistFailureWitness :: Bool
scriptedPersistFailureWitness =
  let cli = testCli StderrMerge Nothing Nothing
      run0 = cliRunFor cli Nothing False
      input =
        RunInput
          ExitSuccess
          "ok\nsession_id: fresh-sid\n"
          ""
          Nothing
          Nothing
          False
          False
      expected = applyCliPersistence (runCliResult run0 input) (Left "disk full")
      initial =
        emptyCliScript
          { cliScriptExit = runExit input,
            cliScriptStdout = runStdout input,
            cliScriptStderr = runStderr input,
            cliScriptCancelledFlags = [False, False, False],
            cliScriptPersistResult = Left "disk full"
          }
      (outcome, recorded) = runCliScript (runCliWith cliScriptLegs run0) initial
      failureOk = case runResultOutcome expected of
        Failed ProcessFailure "disk full" _ -> True
        _ -> False
   in outcome == runResultOutcome expected
        && cliScriptPersists recorded == [("seat.sid", "fresh-sid")]
        && cliScriptEmits recorded == [BackendOutput StdoutOutput "ok\nsession_id: fresh-sid\n"]
        && failureOk

cancelledRunWitness :: Bool
cancelledRunWitness =
  let cli = testCli StderrMerge (Just "seat.stderr.log") Nothing
      run0 = cliRunFor cli Nothing False
      preState = emptyCliScript {cliScriptCancelledFlags = [True]}
      (preOutcome, preRecorded) = runCliScript (runCliWith cliScriptLegs run0) preState
      postState =
        emptyCliScript
          { cliScriptCancelledFlags = [False, True, True],
            cliScriptKilled = True,
            cliScriptExit = ExitFailure 143,
            cliScriptStdout = "out\n",
            cliScriptStderr = "err\n"
          }
      (postOutcome, postRecorded) = runCliScript (runCliWith cliScriptLegs run0) postState
      lateState =
        postState
          { cliScriptExit = ExitSuccess,
            cliScriptStderr = ""
          }
      (lateOutcome, lateRecorded) = runCliScript (runCliWith cliScriptLegs run0) lateState
      emptyEvidence = BackendEvidence Nothing Nothing "" Nothing Nothing Nothing
      postOk = case postOutcome of
        Cancelled evidence ->
          evidenceRawOutput evidence == "out\nerr\n"
            && evidenceExitCode evidence == Just 143
        _ -> False
      lateOk = case lateOutcome of
        Completed _ ->
          cliScriptTerminates lateRecorded == 1
            && cliScriptEmits lateRecorded == [BackendOutput ReplyOutput "out"]
        _ -> False
   in preOutcome == Cancelled emptyEvidence
        && null (cliScriptSpawns preRecorded)
        && null (cliScriptWrites preRecorded)
        && cliScriptWaits preRecorded == 0
        && cliScriptTerminates preRecorded == 0
        && null (cliScriptTees preRecorded)
        && null (cliScriptPersists preRecorded)
        && null (cliScriptEmits preRecorded)
        && cliScriptReports preRecorded == 0
        && cliScriptCancels preRecorded == 1
        && cliScriptTerminates postRecorded == 1
        && postOk
        && cliScriptEmits postRecorded
          == [BackendOutput StdoutOutput "out\n", BackendOutput StderrOutput "err\n"]
        && lateOk

wrapperRefusalWitness :: Bool
wrapperRefusalWitness =
  let cli = testCli StderrMark (Just "seat.stderr.log") Nothing
      run0 = cliRunFor cli (Just "old-sid") False
      input =
        RunInput
          ExitSuccess
          "out\nsession_id: fresh-sid\n"
          "err\n"
          Nothing
          Nothing
          False
          False
      expected = runCliResult run0 input
      initial =
        emptyCliScript
          { cliScriptExit = runExit input,
            cliScriptStdout = runStdout input,
            cliScriptStderr = runStderr input,
            cliScriptCancelledFlags = [False, False, False]
          }
      (scriptedOutcome, recorded) = runCliScript (runCliWith cliScriptLegs run0) initial
      (altOutcome, altRecorded) = runCliScript (runCliWith cliScriptLegsAlt run0) initial
   in scriptedOutcome == runResultOutcome expected
        && cliScriptEmits recorded == runResultOutputs expected
        && cliScriptPersists recorded == [("seat.sid", "fresh-sid")]
        && cliScriptTees recorded == [("seat.stderr.log", "err\n")]
        && outcomeTag altOutcome == "failed"
        && altOutcome /= scriptedOutcome
        && cliScriptEmits altRecorded == [BackendOutput StdoutOutput "alt-out\n", BackendOutput StderrOutput "alt-err\n"]
        && cliScriptSpawns altRecorded == cliScriptSpawns recorded
        && precedenceWitness runCliResult
        && not (precedenceWitness mutantCancelledAfterStale)

-- * Production CLI process witness

liveCli :: FilePath -> Cli
liveCli root =
  Cli
    { cliCommand = "/bin/sh",
      cliArgv = \_ _ -> ["-c", "printf 'alpha\\n'; printf 'beta\\n' >&2; printf 'session_id: live-sid\\n'"],
      cliStdin = const "",
      cliSessionFile = root </> "seat.sid",
      cliSessionId = parseSessionId,
      cliStale = \_ raw -> "STALE-MARK" `T.isInfixOf` raw,
      cliExhausted = \_ _ -> False,
      cliScrub = T.strip,
      cliStderr = StderrMark,
      cliStderrTee = Just (root </> "seat.stderr.log"),
      cliSessionReport = Nothing,
      cliRecoveryArgv = Nothing
    }

productionCliWitness :: Verbosity -> IO Bool
productionCliWitness verbosity = do
  root <- tempRoot "free-agent-cli-run"
  result <-
    bracket
      (openBackend (processBackend (liveCli root)))
      closeSession
      $ \session -> do
        accepted <- sendSession session (defaultRequest "hello")
        case accepted of
          Left _ -> pure False
          Right () -> do
            events <- drainCliEvents session
            sidText <- readFileMaybe (root </> "seat.sid")
            teeText <- readFileMaybe (root </> "seat.stderr.log")
            let cli = liveCli root
                run0 =
                  CliRun
                    { cliRunRecipe = cli,
                      cliRunArgv = cliArgv cli "hello" Nothing,
                      cliRunStdin = cliStdin cli "hello",
                      cliRunStored = Nothing,
                      cliRunRecovering = False
                    }
                input =
                  RunInput
                    ExitSuccess
                    "alpha\nsession_id: live-sid\n"
                    "beta\n"
                    Nothing
                    Nothing
                    False
                    False
                expected = runCliResult run0 input
                expectedEvents =
                  map Output (runResultOutputs expected) <> [Settled (runResultOutcome expected)]
            pure $
              events == expectedEvents
                && sidText == Just "live-sid"
                && teeText == Just "beta\n"
                && runResultSessionWrite expected == Just "live-sid"
                && runResultTee expected == Just (root </> "seat.stderr.log", "beta\n")
  removePathForcibly root
  checkV verbosity "production CLI process shares the pure transition: stderr mark, stderr tee, sid persistence, reply routing" result

drainCliEvents :: Session -> IO [BackendEvent]
drainCliEvents session = do
  events <- timeout 10_000_000 (go [])
  pure $
    fromMaybe
      [Settled (Failed TimeoutFailure "local witness deadline" (BackendEvidence Nothing Nothing "" Nothing Nothing Nothing))]
      events
  where
    go acc = do
      event <- nextEvent session
      case event of
        Output _ -> go (event : acc)
        Settled _ -> pure (reverse (event : acc))

readFileMaybe :: FilePath -> IO (Maybe Text)
readFileMaybe path = do
  result <- try @IOException (TIO.readFile path)
  pure $ case result of
    Left _ -> Nothing
    Right text -> Just text
