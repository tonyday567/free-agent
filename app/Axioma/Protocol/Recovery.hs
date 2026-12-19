{-# LANGUAGE OverloadedStrings #-}

-- | Detached and cold-restart recovery through thread continuation.
module Axioma.Protocol.Recovery
  ( recoveryTopic,
  )
where

import Axioma.Test (tempRoot)
import Circuit.Axioma.Test (Verbosity (..), checkV)
import Circuit.Category (K (..))
import Circuit.Channel (Channel (..), Step (..))
import Circuit.Post (OPost (..), Post (..), edge, post, to)
import Control.Concurrent (Chan, newChan, readChan, writeChan)
import Control.Concurrent.Async (link, wait, withAsync)
import Control.Monad (when)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Time (UTCTime, getCurrentTime)
import FreeAgent.Backend (Backend, processBackend)
import FreeAgent.Backend.Cli (Cli (..), StderrPolicy (..))
import FreeAgent.Bus (BPost', OBusPost, Stamper)
import FreeAgent.Bus.Log (commitPost, loadLog, readLogStrict)
import FreeAgent.Bus.State (BusState, defaultBusState, loadBusState, readCursorAll, readTransaction, saveBusState)
import FreeAgent.Protocol.Refresh (RefreshPolicy (..), RefreshRequest (..))
import FreeAgent.Protocol.Runtime (AfterTurn (..), RuntimeAgents (..), Seat (..), SeatAgent, runSeat)
import Numeric.Natural (Natural)
import System.Directory (doesFileExist, removePathForcibly)
import System.FilePath ((-<.>), (</>))
import System.Timeout (timeout)

recoveryTopic :: Verbosity -> IO [Bool]
recoveryTopic verbosity = do
  when (verbosity == Axioms) $ putStrLn "detached recovery with a no-prompt recovery recipe"
  root <- tempRoot "free-agent-detached-recovery"
  TIO.writeFile (root </> "log.jsonl") ""
  let sessionFile = root </> "seat.sid"
      usageFile = sessionFile -<.> "usage.json"
      script = root </> "fake-hermes.sh"
      backend = fakeBackend script sessionFile usageFile (Just (\sid -> [script, "recover", T.unpack sid, usageFile]))
      seat = Seat "seat" ["seat"] root
  TIO.writeFile script (fakeCli True)
  checkpoints <- newChan
  outcome <- timeout 10_000_000 $ withAsync (runSeat (runtimeAgents root checkpoints) (Right defaultBusState) seat backend stopAgent) $ \running -> do
    link running
    awaitCursor checkpoints 0
    initial <- loadLog root
    _ <- commitOne root initial (OPost ["probe"] ["seat"] [] "original")
    wait running
  finalState <- loadBusState root
  stored <- readLogStrict (root </> "log.jsonl")
  calls <- readCalls root
  sessionExists <- doesFileExist sessionFile
  session <-
    if sessionExists
      then T.strip <$> TIO.readFile sessionFile
      else pure ""
  let posts = map snd stored
      native topic = [post p | p <- posts, to p == [topic]]
      assembled = [post p | p <- posts, case to p of "assembled" : _ -> True; _ -> False]
      settled = case finalState of
        Right bus ->
          readCursorAll bus "seat" == 1
            && readTransaction bus "seat" == Just 1
        Left _ -> False
  reattachCheck <-
    checkV verbosity "gateway disconnect reattaches without a prompt and settles once" $
      outcome == Just (Right ())
        && settled
        && session == "session-1"
        && calls == ["prompt:fresh", "recover:session-1"]
        && native "started" == [""]
        && native "reply" == ["late answer"]
        && assembled == ["late answer"]
        && length (native "completed") == 1
        && length (native "detached") == 1
        && null (native "failed")
        && all ((== [0]) . edge) (filter ((`elem` [["started"], ["reply"], ["completed"]]) . to) posts)
  removePathForcibly root

  when (verbosity == Axioms) $ putStrLn "continuation round when no recovery recipe exists"
  contRoot <- tempRoot "free-agent-continuation"
  TIO.writeFile (contRoot </> "log.jsonl") ""
  let contSessionFile = contRoot </> "seat.sid"
      contUsage = contSessionFile -<.> "usage.json"
      contScript = contRoot </> "fake-hermes.sh"
      contBackend = fakeBackend contScript contSessionFile contUsage Nothing
      contSeat = Seat "seat" ["seat"] contRoot
  TIO.writeFile contScript (fakeCli False)
  contCheckpoints <- newChan
  contOutcome <- timeout 10_000_000 $ withAsync (runSeat (runtimeAgents contRoot contCheckpoints) (Right defaultBusState) contSeat contBackend stopAgent) $ \running -> do
    link running
    awaitCursor contCheckpoints 0
    initial <- loadLog contRoot
    _ <- commitOne contRoot initial (OPost ["probe"] ["seat"] [] "original")
    wait running
  contState <- loadBusState contRoot
  contStored <- readLogStrict (contRoot </> "log.jsonl")
  contCalls <- readCalls contRoot
  let contPosts = map snd contStored
      contReplies = [post p | p <- contPosts, to p == ["reply"]]
      contSettled = case contState of
        Right bus ->
          readCursorAll bus "seat" == 1
            && readTransaction bus "seat" == Just 1
        Left _ -> False
      continuedPrompt =
        T.isInfixOf "prompt:fresh" (T.intercalate "\n" contCalls)
          && T.isInfixOf "prompt:session-1:(Recovery round" (T.intercalate "\n" contCalls)
          && length (filter ("prompt:" `T.isPrefixOf`) contCalls) == 2
  continuationCheck <-
    checkV verbosity "no recovery recipe continues in the same session with a recovery round" $
      contOutcome == Just (Right ())
        && contSettled
        && continuedPrompt
        && contReplies == ["continued answer"]
  removePathForcibly contRoot
  pure [reattachCheck, continuationCheck]

fakeBackend :: FilePath -> FilePath -> FilePath -> Maybe (T.Text -> [String]) -> Backend
fakeBackend script sessionFile usageFile recovery =
  processBackend
    Cli
      { cliCommand = "/bin/sh",
        cliArgv = \prompt mSid ->
          [ script,
            "prompt",
            maybe "fresh" T.unpack mSid,
            T.unpack prompt,
            usageFile
          ],
        cliStdin = const "",
        cliSessionFile = sessionFile,
        cliSessionId = const Nothing,
        cliStale = \_ _ -> False,
        cliExhausted = \_ _ -> False,
        cliScrub = T.strip,
        cliStderr = StderrMerge,
        cliStderrTee = Nothing,
        cliSessionReport = Just usageFile,
        cliRecoveryArgv = recovery
      }

-- | With recovery: prompt detaches, recover completes. Without recovery:
-- first prompt detaches, second prompt (session-2) continues and completes.
fakeCli :: Bool -> T.Text
fakeCli hasRecovery =
  T.unlines
    [ "#!/bin/sh",
      "set -eu",
      "root=$(CDPATH= cd -- \"$(dirname -- \"$0\")\" && pwd)",
      "mode=$1",
      "sid=$2",
      "if [ \"$mode\" = recover ]; then value=; usage=$3; else value=$3; usage=$4; fi",
      "detached() {",
      "  printf '%s\\n' '{\"session_id\":\"session-1\",\"completed\":false,\"partial\":false,\"interrupted\":false,\"failed\":true}' > \"$usage\"",
      "  printf '%s\\n' 'Error: Gateway disconnected; turn outcome is unknown; do not resend the work.' >&2",
      "}",
      "case $mode in",
      "  recover)",
      "    printf 'recover:%s\\n' \"$sid\" >> \"$root/calls\"",
      "    printf '%s\\n' '{\"session_id\":\"session-1\",\"completed\":true,\"partial\":false,\"interrupted\":false,\"failed\":false}' > \"$usage\"",
      "    printf 'late answer\\n'",
      "    exit 0",
      "    ;;",
      "  prompt)",
      "    if [ \"$sid\" = \"session-2\" ]; then",
      "      printf 'prompt:%s:%s\\n' \"$sid\" \"$value\" >> \"$root/calls\"",
      "      printf '%s\\n' '{\"session_id\":\"session-2\",\"completed\":true,\"partial\":false,\"interrupted\":false,\"failed\":false}' > \"$usage\"",
      "      printf 'continued answer\\n'",
      "      exit 0",
      "    fi",
      "    if [ -f \"$root/first-done\" ]; then",
      "      if [ \"" <> (if hasRecovery then "1" else "0") <> "\" = \"0\" ]; then",
      "        printf 'prompt:%s:%s\\n' \"$sid\" \"$value\" >> \"$root/calls\"",
      "        printf '%s\\n' '{\"session_id\":\"session-2\",\"completed\":true,\"partial\":false,\"interrupted\":false,\"failed\":false}' > \"$usage\"",
      "        printf 'continued answer\\n'",
      "        exit 0",
      "      fi",
      "    fi",
      "    : > \"$root/first-done\"",
      "    printf 'prompt:%s\\n' \"$sid\" >> \"$root/calls\"",
      "    detached",
      "    exit 1",
      "    ;;",
      "esac"
    ]

runtimeAgents :: FilePath -> Chan BusState -> RuntimeAgents
runtimeAgents root checkpoints =
  RuntimeAgents
    { runtimeCheckpoint =
        Step
          ( K $ \((), bus) -> do
              saved <- saveBusState root bus
              writeChan checkpoints bus
              pure ((), saved)
          ),
      runtimeReport =
        Channel
          (K (\((), _) -> pure ()))
          (K (\() -> pure ((), ())))
    }

awaitCursor :: Chan BusState -> Natural -> IO ()
awaitCursor checkpoints wanted = do
  bus <- readChan checkpoints
  if readCursorAll bus "seat" == wanted then pure () else awaitCursor checkpoints wanted

commitOne :: FilePath -> Stamper UTCTime -> OBusPost -> IO (Stamper UTCTime, BPost')
commitOne root state open = runK (step (commitPost root)) (state, open)

stopAgent :: SeatAgent
stopAgent =
  Channel
    (K (\(_, posts) -> pure (T.intercalate "\n" (map post posts))))
    ( K $ \() -> do
        ended <- getCurrentTime
        pure (StopAfter (RefreshRequest ended 0 (RefreshPolicy 0 Nothing Nothing)), [])
    )

readCalls :: FilePath -> IO [T.Text]
readCalls root = do
  exists <- doesFileExist (root </> "calls")
  if exists then T.lines <$> TIO.readFile (root </> "calls") else pure []
