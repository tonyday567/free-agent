{-# LANGUAGE OverloadedStrings #-}

-- | Native backend recipes, output projections, and command process witnesses.
module Axioma.Backend
  ( backendTopic,
  )
where

import Circuit.Axioma.Test (Verbosity (..), checkV)
import Control.Exception (bracket)
import Control.Monad (when)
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
  pure (concat [recipes, projections, command])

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
