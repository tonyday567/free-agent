{-# LANGUAGE OverloadedStrings #-}

-- | Native backend recipes, output projections, and command process witnesses.
module Axioma.Backend
  ( backendTopic,
  )
where

import Circuit.Axioma.Test (Verbosity (..), checkV)
import Control.Exception (bracket)
import Control.Monad (when)
import Data.Either (fromRight)
import Data.Maybe (fromMaybe, isNothing)
import Data.Text qualified as T
import FreeAgent.Backend
import FreeAgent.Backend.Cli (Cli (..), cleanCliOut, dshText, hermesCli, kimiText)
import FreeAgent.Cli.Config (BackendTag (..), defaultBackendTag)
import System.Timeout (timeout)

backendTopic :: Verbosity -> IO [Bool]
backendTopic verbosity = do
  when (verbosity == Axioms) $ putStrLn "backend native recipes and command processes"
  recipes <- recipeWitnesses verbosity
  projections <- projectionWitnesses verbosity
  command <- commandWitness verbosity
  envelope <- sessionEnvelopeWitnesses verbosity
  pure (concat [recipes, projections, command, envelope])

recipeWitnesses :: Verbosity -> IO [Bool]
recipeWitnesses verbosity = do
  let hermes = hermesBackend (Just "model") (Just "provider") (Just "high") True "seat.sid"
  hermesCaps <- openCapabilities hermes
  kimiCaps <- openCapabilities (kimiBackend Nothing Nothing "kimi.sid")
  dshCaps <- openCapabilities (dshBackend (Just "CARD") "base.patch" (Just "model.patch") "dsh.sid")
  directCaps <- openCapabilities (directHttpBackend (defaultBareConfig {baseUrl = "http://127.0.0.1:1"}) "system")
  sequence
    [ checkV verbosity "the bare executable default selects Hermes" $
        defaultBackendTag == HermesTag,
      checkV verbosity "the Hermes provider override uses the inference provider flag" $
        cliArgv (hermesCli (Just "k3.1-pro") (Just "kimi2-coding") (Just "high") True "seat.sid") "prompt" (Just "session-1")
          == [ "-z",
               "prompt",
               "-m",
               "k3.1-pro",
               "--provider",
               "kimi2-coding",
               "--reasoning",
               "high",
               "--usage-file",
               "seat.usage.json",
               "--yolo",
               "--resume",
               "session-1"
             ],
      checkV verbosity "Hermes has no fake no-prompt recovery command" $
        isNothing (cliRecoveryArgv (hermesCli Nothing Nothing Nothing False "seat.sid")),
      checkV verbosity "named process constructors expose one-shot file sessions" $
        hermesCaps == BackendCapabilities HermesBackend FileSessions OneShot True
          && kimiCaps == BackendCapabilities KimiBackend FileSessions OneShot True
          && dshCaps == BackendCapabilities DshBackend FileSessions OneShot True,
      checkV verbosity "direct HTTP is one-shot, stateless, and not cancellable" $
        directCaps == BackendCapabilities DirectHttpBackend NoSessions OneShot False
    ]

projectionWitnesses :: Verbosity -> IO [Bool]
projectionWitnesses verbosity = do
  let hermesRaw = "hermes chat --resume old\n┊ Calling a tool\n────────────────\nHere is the result:\n\n  main = do\n    print \"hello\"\n\nTo resume this session: kimi -r old\n"
      hermesProjected = "Here is the result:\nmain = do\nprint \"hello\""
      kimiRaw = "  main = do\n    print \"hello\"\n\nnext paragraph\nTo resume this session: kimi -r abc\n"
      kimiProjected = "main = do\n    print \"hello\"\n\nnext paragraph"
      dshRaw = "{\"type\":\"session\",\"sessionId\":\"sid\"}\n{\"type\":\"final\",\"text\":\"main = do\\n  print \\\"hello\\\"\\n\\nnext\"}\n"
  sequence
    [ checkV verbosity "Hermes projection exposes filtering, blank-line loss, and indentation loss" $
        cleanCliOut hermesRaw == hermesProjected,
      checkV verbosity "Kimi projection removes only its resume hint and outer whitespace" $
        kimiText kimiRaw == kimiProjected,
      checkV verbosity "DSH projection selects final text and preserves its embedded formatting" $
        dshText dshRaw == "main = do\n  print \"hello\"\n\nnext",
      checkV verbosity "DSH projection retains raw NDJSON when no final event exists" $
        dshText "  {\"type\":\"session\",\"sessionId\":\"sid\"}\n" == "{\"type\":\"session\",\"sessionId\":\"sid\"}"
    ]

commandWitness :: Verbosity -> IO [Bool]
commandWitness verbosity = do
  session <- openBackend (commandBackend "/bin/sh" ["-c", "printf '  main = do\\n    print \"x\"\\n\\n'; printf 'warning\\n' >&2"])
  events <- runRequest session (defaultRequest "ignored")
  unsupported <- sendSession session (BackendRequest "again" (ResumeSession "unsupported"))
  closeSession session
  immediate <- openBackend (commandBackend "/bin/true" [])
  accepted <- mapM (immediateResend immediate) [1 .. 20 :: Int]
  closeSession immediate
  sequence
    [ checkV verbosity "command output merges stderr and applies only outer stripping" $
        events
          == [ Output (BackendOutput ReplyOutput "main = do\n    print \"x\"\n\nwarning"),
               Settled (Completed (BackendEvidence (Just 0) Nothing "  main = do\n    print \"x\"\n\nwarning\n" Nothing Nothing Nothing))
             ],
      checkV verbosity "a stateless command rejects explicit native resume" $
        unsupported == Left SendUnsupportedSession,
      checkV verbosity "observing settlement frees the next command send" $
        all (== Right ()) accepted
    ]

openCapabilities :: Backend -> IO BackendCapabilities
openCapabilities backend = bracket (openBackend backend) closeSession (pure . sessionCapabilities)

runRequest :: Session -> BackendRequest -> IO [BackendEvent]
runRequest session request = do
  accepted <- sendSession session request
  case accepted of
    Left err -> error ("local backend rejected input: " <> show err)
    Right () -> drainEvents session

immediateResend :: Session -> Int -> IO (Either SendError ())
immediateResend session n = do
  accepted <- sendSession session (defaultRequest (T.pack (show n)))
  case accepted of
    Left err -> pure (Left err)
    Right () -> do
      _ <- drainEvents session
      pure (Right ())

drainEvents :: Session -> IO [BackendEvent]
drainEvents session = do
  events <- timeout 10_000_000 (go [])
  pure (fromMaybe [Settled (Failed TimeoutFailure "local witness deadline" (BackendEvidence Nothing Nothing "" Nothing Nothing Nothing))] events)
  where
    go acc = do
      event <- nextEvent session
      case event of
        Output _ -> go (event : acc)
        Settled _ -> pure (reverse (event : acc))

-- ---------------------------------------------------------------------------
-- Session envelope (B1): pure/scripted witnesses, mutations, IO boundary
-- ---------------------------------------------------------------------------

data SessionScriptState = SessionScriptState
  { sessionScriptEvents :: [BackendEvent],
    sessionScriptSpawns :: [(SessionRequest, String)],
    sessionScriptStops :: [String],
    sessionScriptOutcomes :: [(String, BackendOutcome)],
    sessionScriptCloses :: Int
  }

emptySessionScript :: SessionScriptState
emptySessionScript = SessionScriptState [] [] [] [] 0

newtype SessionScript a = SessionScript
  { runSessionScript :: SessionScriptState -> (a, SessionScriptState)
  }

instance Functor SessionScript where
  fmap f (SessionScript run) = SessionScript $ \state ->
    let (value, next) = run state in (f value, next)

instance Applicative SessionScript where
  pure value = SessionScript $ \state -> (value, state)
  SessionScript runF <*> SessionScript runA = SessionScript $ \state ->
    let (f, next) = runF state
        (value, final) = runA next
     in (f value, final)

instance Monad SessionScript where
  SessionScript run >>= next = SessionScript $ \state ->
    let (value, nextState) = run state
     in runSessionScript (next value) nextState

sessionScriptGet :: SessionScript SessionScriptState
sessionScriptGet = SessionScript $ \state -> (state, state)

sessionScriptLegs :: SessionLegs SessionScript String
sessionScriptLegs =
  SessionLegs
    { sessionSpawn = \request handle ->
        SessionScript $ \state ->
          ((), state {sessionScriptSpawns = sessionScriptSpawns state <> [(request, handle)]}),
      sessionEmit = \event ->
        SessionScript $ \state ->
          ((), state {sessionScriptEvents = sessionScriptEvents state <> [event]}),
      sessionStop = \handle ->
        SessionScript $ \state ->
          ((), state {sessionScriptStops = sessionScriptStops state <> [handle]}),
      sessionWaitDone = \handle ->
        SessionScript $ \state ->
          (fromMaybe (Completed noSessionEvidence) (lookup handle (sessionScriptOutcomes state)), state),
      sessionCloseResource =
        SessionScript $ \state ->
          ((), state {sessionScriptCloses = sessionScriptCloses state + 1}),
      sessionOnError = \request err -> case request of
        SessionSend _ -> Failed ProcessFailure err noSessionEvidence
        SessionRecover -> Detached ("reattachment exception: " <> err) noSessionEvidence
    }

noSessionEvidence :: BackendEvidence
noSessionEvidence = BackendEvidence Nothing Nothing "" Nothing Nothing Nothing

sessionProcessCaps :: BackendCapabilities
sessionProcessCaps = BackendCapabilities HermesBackend FileSessions OneShot True

sessionNoSessionCaps :: BackendCapabilities
sessionNoSessionCaps = BackendCapabilities CommandBackend NoSessions OneShot True

sessionNoCancelCaps :: BackendCapabilities
sessionNoCancelCaps = BackendCapabilities DirectHttpBackend NoSessions OneShot False

sessionEnvelopeWitnesses :: Verbosity -> IO [Bool]
sessionEnvelopeWitnesses verbosity = do
  when (verbosity == Axioms) $ putStrLn "backend session envelope transitions"
  -- Production IO boundary: accepted send settles once, close rejects send,
  -- unsupported recovery refuses, and cancel on idle returns False.
  immediate <- openBackend (commandBackend "/bin/sh" ["-c", "true"])
  accepted <- sendSession immediate (defaultRequest "ignored")
  events <- drainEvents immediate
  recoverUnsupported <- recoverSession immediate
  closeSession immediate
  afterClose <- sendSession immediate (defaultRequest "after close")
  cancelAfterClose <- cancelSession immediate
  closeSession immediate
  let ioOk =
        accepted == Right ()
          && events == [Settled (Completed (BackendEvidence (Just 0) Nothing "" Nothing Nothing Nothing))]
          && recoverUnsupported == Left SendUnsupportedRecovery
          && afterClose == Left SendClosed
          && not cancelAfterClose
  sequence
    [ checkV verbosity "pure session lifecycle: start/send/recover idle->active->idle envelope, output before settle, close idempotent and refuses send" sessionLifecycleWitness,
      checkV verbosity "named mutation: allowing send while active fails the session envelope witness" sessionSendActiveMutation,
      checkV verbosity "pure session cancel: True only for Cancelled outcome, no stop when non-cancellable, active close cancels and closes resource" sessionCancelWitness,
      checkV verbosity "named mutation: cancel True for Completed fails the session cancel witness" sessionCancelMutation,
      checkV verbosity "pure session settle ordering: outputs precede settlement; double settle and post-settle output are rejected" sessionOrderWitness,
      checkV verbosity "named mutation: settling before outputs bypasses canonical ordering and fails the session witness" sessionOrderMutation,
      checkV verbosity "named mutation: permitting a second settlement fails the double-settle witness" sessionDoubleSettleMutation,
      checkV verbosity "named mutation: close accepts send fails the closed-session send witness" sessionCloseSendMutation,
      checkV verbosity "IO production session envelope: send settles once, close rejects later send with SendClosed, recovery unsupported, cancel idle False" ioOk
    ]

sessionLifecycleWitness :: Bool
sessionLifecycleWitness =
  let legs = sessionScriptLegs
      action = do
        recoverUnsupported <- sessionStartTransition legs sessionProcessCaps False "recover-x" sessionIdleEnvelope SessionRecover
        unsupportedChoice <-
          sessionStartTransition
            legs
            sessionNoSessionCaps
            True
            "turn-x"
            sessionIdleEnvelope
            (SessionSend (BackendRequest "x" (ResumeSession "sid")))
        started <- sessionStartTransition legs sessionProcessCaps True "turn-1" sessionIdleEnvelope (SessionSend (defaultRequest "hello"))
        case started of
          Left _ -> pure False
          Right env1 -> do
            activeSend <- sessionStartTransition legs sessionProcessCaps True "turn-2" env1 (SessionSend (defaultRequest "again"))
            outputResult <- sessionOutput legs env1 (BackendOutput ReplyOutput "hello")
            let envOutput = fromRight env1 outputResult
            settled <- sessionSettle legs envOutput (Completed noSessionEvidence)
            let envIdle = fromRight envOutput settled
            outputAfterSettle <- sessionOutput legs envIdle (BackendOutput ReplyOutput "late")
            doubleSettle <- sessionSettle legs envIdle (Completed noSessionEvidence)
            recovered <- sessionStartTransition legs sessionProcessCaps True "turn-3" envIdle SessionRecover
            let envRecover = fromRight envIdle recovered
            recoverSettled <- sessionSettle legs envRecover (Completed noSessionEvidence)
            let envAfterRecover = fromRight envRecover recoverSettled
            closed <- sessionCloseTransition legs sessionProcessCaps envAfterRecover
            closedAgain <- sessionCloseTransition legs sessionProcessCaps closed
            sendAfterClose <- sessionStartTransition legs sessionProcessCaps True "turn-4" closed (SessionSend (defaultRequest "after close"))
            scriptState <- sessionScriptGet
            pure $
              recoverUnsupported == Left SendUnsupportedRecovery
                && unsupportedChoice == Left SendUnsupportedSession
                && sessionPhase env1 == SessionActive
                && sessionHandle env1 == Just "turn-1"
                && activeSend == Left SendActive
                && outputResult == Right env1
                && settled == Right (SessionEnvelope SessionIdle Nothing)
                && outputAfterSettle == Left SessionNotActive
                && doubleSettle == Left SessionNotActive
                && recovered == Right (SessionEnvelope SessionActive (Just "turn-3"))
                && closed == SessionEnvelope SessionClosed Nothing
                && closedAgain == SessionEnvelope SessionClosed Nothing
                && sendAfterClose == Left SendClosed
                && sessionScriptSpawns scriptState
                  == [ (SessionSend (defaultRequest "hello"), "turn-1"),
                       (SessionRecover, "turn-3")
                     ]
                && sessionScriptCloses scriptState == 1
                && sessionScriptEvents scriptState
                  == [ Output (BackendOutput ReplyOutput "hello"),
                       Settled (Completed noSessionEvidence),
                       Settled (Completed noSessionEvidence)
                     ]
   in fst (runSessionScript action emptySessionScript)

sessionSendActiveMutation :: Bool
sessionSendActiveMutation =
  let legs = sessionScriptLegs
      run transition = do
        first <- sessionStartTransition legs sessionProcessCaps True "turn-1" sessionIdleEnvelope (SessionSend (defaultRequest "first"))
        case first of
          Left _ -> pure (Left SendActive)
          Right env1 -> transition legs sessionProcessCaps True "turn-2" env1 (SessionSend (defaultRequest "second"))
      canonical = runSessionScript (run sessionStartTransition) emptySessionScript
      mutant = runSessionScript (run mutantStartAllowActive) emptySessionScript
   in fst canonical == Left SendActive
        && case fst mutant of
          Right _ -> True
          Left _ -> False

mutantStartAllowActive ::
  SessionLegs SessionScript String ->
  BackendCapabilities ->
  Bool ->
  String ->
  SessionEnvelope String ->
  SessionRequest ->
  SessionScript (Either SendError (SessionEnvelope String))
mutantStartAllowActive legs caps recoveryAvailable handle env request = case sessionHandle env of
  Just _ -> do
    sessionSpawn legs request handle
    pure (Right env {sessionPhase = SessionActive, sessionHandle = Just handle})
  Nothing -> sessionStartTransition legs caps recoveryAvailable handle env request

sessionCancelWitness :: Bool
sessionCancelWitness =
  let legs = sessionScriptLegs
      active = SessionEnvelope SessionActive (Just "turn-1")
      cancelledState = emptySessionScript {sessionScriptOutcomes = [("turn-1", Cancelled noSessionEvidence)]}
      completedState = emptySessionScript {sessionScriptOutcomes = [("turn-1", Completed noSessionEvidence)]}
      (cancelResult, cancelState) = runSessionScript (sessionCancelTransition legs sessionProcessCaps active) cancelledState
      (completedResult, completedState') = runSessionScript (sessionCancelTransition legs sessionProcessCaps active) completedState
      (noCapResult, noCapState) = runSessionScript (sessionCancelTransition legs sessionNoCancelCaps active) cancelledState
      (closedActive, closeState) = runSessionScript (sessionCloseTransition legs sessionProcessCaps active) cancelledState
   in cancelResult
        && not completedResult
        && not noCapResult
        && sessionScriptStops cancelState == ["turn-1"]
        && sessionScriptStops completedState' == ["turn-1"]
        && null (sessionScriptStops noCapState)
        && closedActive == SessionEnvelope SessionClosed Nothing
        && sessionScriptStops closeState == ["turn-1"]
        && sessionScriptCloses closeState == 1

sessionCancelMutation :: Bool
sessionCancelMutation =
  let legs = sessionScriptLegs
      active = SessionEnvelope SessionActive (Just "turn-1")
      completedState = emptySessionScript {sessionScriptOutcomes = [("turn-1", Completed noSessionEvidence)]}
      (canonical, _) = runSessionScript (sessionCancelTransition legs sessionProcessCaps active) completedState
      (mutant, _) = runSessionScript (mutantCancelAlwaysTrue legs sessionProcessCaps active) completedState
   in not canonical && mutant

mutantCancelAlwaysTrue ::
  SessionLegs SessionScript String ->
  BackendCapabilities ->
  SessionEnvelope String ->
  SessionScript Bool
mutantCancelAlwaysTrue legs caps env
  | not (backendCancellation caps) = pure False
  | otherwise = case sessionHandle env of
      Nothing -> pure False
      Just handle -> do
        sessionStop legs handle
        _ <- sessionWaitDone legs handle
        pure True

sessionOrderRun :: Bool -> [BackendEvent]
sessionOrderRun canonical =
  let legs = sessionScriptLegs
      action = do
        started <- sessionStartTransition legs sessionProcessCaps True "turn-1" sessionIdleEnvelope (SessionSend (defaultRequest "hello"))
        case started of
          Left _ -> pure ()
          Right env1 ->
            if canonical
              then do
                _ <- sessionOutput legs env1 (BackendOutput ReplyOutput "hello")
                _ <- sessionSettle legs env1 (Completed noSessionEvidence)
                pure ()
              else do
                _ <- sessionSettle legs env1 (Completed noSessionEvidence)
                sessionEmit legs (Output (BackendOutput ReplyOutput "late"))
      (_, scriptState) = runSessionScript action emptySessionScript
   in sessionScriptEvents scriptState

sessionOrderWitness :: Bool
sessionOrderWitness =
  sessionOrderRun True
    == [ Output (BackendOutput ReplyOutput "hello"),
         Settled (Completed noSessionEvidence)
       ]

sessionOrderMutation :: Bool
sessionOrderMutation =
  sessionOrderWitness
    && sessionOrderRun False
      /= [ Output (BackendOutput ReplyOutput "hello"),
           Settled (Completed noSessionEvidence)
         ]

sessionDoubleSettleRun :: Bool -> (Either SessionStepError (SessionEnvelope String), [BackendEvent])
sessionDoubleSettleRun canonical =
  let legs = sessionScriptLegs
      action = do
        started <- sessionStartTransition legs sessionProcessCaps True "turn-1" sessionIdleEnvelope (SessionSend (defaultRequest "hello"))
        case started of
          Left _ -> pure (Left SessionNotActive)
          Right env1 -> do
            first <- sessionSettle legs env1 (Completed noSessionEvidence)
            case first of
              Left err -> pure (Left err)
              Right env2 ->
                if canonical
                  then sessionSettle legs env2 (Completed noSessionEvidence)
                  else do
                    sessionEmit legs (Settled (Completed noSessionEvidence))
                    pure (Right env2)
      (result, scriptState) = runSessionScript action emptySessionScript
   in (result, sessionScriptEvents scriptState)

sessionOrderMutationDoubleSettle :: Bool
sessionOrderMutationDoubleSettle =
  let (canonicalResult, canonicalEvents) = sessionDoubleSettleRun True
      (mutantResult, mutantEvents) = sessionDoubleSettleRun False
   in canonicalResult == Left SessionNotActive
        && length canonicalEvents == 1
        && case mutantResult of
          Right _ -> True
          Left _ -> False
        && length mutantEvents == 2

sessionDoubleSettleMutation :: Bool
sessionDoubleSettleMutation = sessionOrderMutationDoubleSettle

sessionCloseSendMutation :: Bool
sessionCloseSendMutation =
  let legs = sessionScriptLegs
      closed = SessionEnvelope SessionClosed Nothing
      canonical = runSessionScript (sessionStartTransition legs sessionProcessCaps True "turn-1" closed (SessionSend (defaultRequest "after close"))) emptySessionScript
      mutant = runSessionScript (mutantStartAllowClosed legs sessionProcessCaps True "turn-1" closed (SessionSend (defaultRequest "after close"))) emptySessionScript
   in fst canonical == Left SendClosed
        && case fst mutant of
          Right _ -> True
          Left _ -> False

mutantStartAllowClosed ::
  SessionLegs SessionScript String ->
  BackendCapabilities ->
  Bool ->
  String ->
  SessionEnvelope String ->
  SessionRequest ->
  SessionScript (Either SendError (SessionEnvelope String))
mutantStartAllowClosed legs caps recoveryAvailable handle env request =
  case (sessionPhase env, sessionHandle env) of
    (SessionClosed, Nothing) -> do
      sessionSpawn legs request handle
      pure (Right env {sessionPhase = SessionActive, sessionHandle = Just handle})
    _ -> sessionStartTransition legs caps recoveryAvailable handle env request
