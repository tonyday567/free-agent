{-# LANGUAGE ExtendedDefaultRules #-}
{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -Wno-type-defaults #-}

-- | Process ports: framing, death-as-content, merged stdio, and doubles.
module Axioma.Backend.StdPorts
  ( stdPortsTopic,
  )
where

import Circuit.Axioma.Test (Verbosity (..), checkV)
import Circuit.Category (K (..))
import Circuit.Channel (Channel (Channel), Moore, commit, emit)
import Circuit.Syntax (eval)
import Circuit.Tensor (Const (..))
import Control.Monad (void, when)
import Data.ByteString qualified as BS
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as T
import FreeAgent.Backend.StdPorts
import FreeAgent.Backend.StdPorts qualified as Ports
import System.Exit (ExitCode (..))
import System.Process (getProcessExitCode)
import System.Timeout (timeout)

default (Text)

stdPortsTopic :: Verbosity -> IO [Bool]
stdPortsTopic verbosity = do
  when (verbosity == Axioms) $ putStrLn "death honesty"

  -- S1: frame extraction is invariant under byte-chunk boundaries.
  framingChecks <- do
    let runFrames :: ProcMarks -> [Maybe BS.ByteString] -> [BS.ByteString]
        runFrames marks inputs = concat (go (BS.empty, []) inputs)
          where
            sys = frameAgent marks id
            go _ [] = []
            go st (i : is) =
              let (o, st') = runCell sys st i
               in o : go st' is
        whole marks s = runFrames marks [Just s, Nothing]
        cuts2 s = [[BS.take i s, BS.drop i s] | i <- [0 .. BS.length s]]
        cuts3 s =
          [ [a, b, c]
          | i <- [0 .. BS.length s],
            let (a, bc) = BS.splitAt i s,
            j <- [i .. BS.length s],
            let (b, c) = BS.splitAt (j - i) bc
          ]
        samples =
          [ (lineMarks, "a\nb\n"),
            (hermesMarks, "output\n❯ rest"),
            (sseMarks, "event: e\ndata: d\n\nevent: e2\n")
          ]
        properPrefixes (ProcMarks ms) =
          [(m1, m2) | m1 <- ms, m2 <- ms, m1 /= m2, m1 `T.isPrefixOf` m2]
        colliding = ProcMarks ["\n\n", "\n"]
    sequence
      [ checkV verbosity "S1 shipped grammars have no proper-prefix mark pairs" $
          all ((null . properPrefixes) . fst) samples,
        checkV verbosity "S1 frames are invariant under every 2- and 3-cut" $
          all
            (\(marks, s) -> all (\cs -> runFrames marks (map Just cs ++ [Nothing]) == whole marks s) (cuts2 s ++ cuts3 s))
            samples,
        checkV verbosity "S1 the prefix collision breaks the cut (the guard is load-bearing)" $
          runFrames colliding [Just "a\n", Just "\nb", Nothing]
            /= runFrames colliding [Just "a\n\nb", Nothing]
      ]

  -- S2: death is content — a dead child delivers its exit code.
  deathCheck <- do
    pp <- runK (eval (openStdPorts id id (shellConfig "exit 3"))) ()
    m <- timeout 5_000_000 (payload <$> runK (emit (stdOut pp)) ())
    result <-
      checkV verbosity "S2 a dead child delivers the terminal frame with exit 3" $
        m == Just (Exited (ExitFailure 3))
    stdClose pp
    pure result

  -- S3: close reaps — terminate, wait, no zombie.
  closeChecks <- do
    pp <- runK (eval (openStdPorts id id (shellConfig "sleep 30"))) ()
    mClose <- timeout 5_000_000 (void (stdClose pp))
    closed <- checkV verbosity "S3 stdClose terminates and reaps within the bound" $ isJust mClose
    reaped <- case stdProcess pp of
      Just ph -> do
        mc <- getProcessExitCode ph
        checkV verbosity "S3 the child is reaped: getProcessExitCode returns Just" $ isJust mc
      Nothing -> checkV verbosity "S3 openStdPorts carries the process handle" False
    pure [closed, reaped]

  -- S5: a dribbled frame arrives whole, exactly once.
  dribbleCheck <- do
    pp <- runK (eval (openStdPorts id id (shellConfig "printf 'par'; sleep 0.2; printf 'tial\\n'; exec sleep 5"))) ()
    f1 <- timeout 5_000_000 (payload <$> runK (emit (stdOut pp)) ())
    result <-
      checkV verbosity "S5 a dribbled frame arrives whole, exactly once" $
        f1 == Just (Payload "partial")
    stdClose pp
    pure result

  -- S6: honest doubles — block, die, zero frames, two frames.
  doubleChecks <- do
    pp <- Ports.echo pure :: IO (StdPorts String String ())
    mBlocked <- timeout 200_000 (payload <$> runK (emit (stdOut pp)) ())
    blocked <- checkV verbosity "S6 a read before any write blocks" $ mBlocked == Nothing
    runK (commit (stdIn pp)) (Const "hi")
    f <- payload <$> runK (emit (stdOut pp)) ()
    echoed <- checkV verbosity "S6 the echo replies after the write" $ f == Payload "hi"

    sp <- scriptedDouble [Quiet, Reply2 (++ "1") (++ "2"), Die (ExitFailure 7)]
    runK (commit (stdIn sp)) (Const "a")
    mq <- timeout 200_000 (payload <$> runK (emit (stdOut sp)) ())
    quiet <- checkV verbosity "S6 Quiet answers nothing (the read blocks)" $ mq == Nothing
    runK (commit (stdIn sp)) (Const "b")
    g1 <- payload <$> runK (emit (stdOut sp)) ()
    g2 <- payload <$> runK (emit (stdOut sp)) ()
    replied <-
      checkV verbosity "S6 Reply2 emits two frames for one token" $
        [g1, g2] == [Payload "b1", Payload "b2"]
    runK (commit (stdIn sp)) (Const "c")
    g3 <- payload <$> runK (emit (stdOut sp)) ()
    died <- checkV verbosity "S6 Die delivers the terminal frame once" $ g3 == Exited (ExitFailure 7)
    runK (commit (stdIn sp)) (Const "d")
    mAfter <- timeout 200_000 (payload <$> runK (emit (stdOut sp)) ())
    afterDeath <- checkV verbosity "S6 reads block after death" $ mAfter == Nothing
    pure [blocked, echoed, quiet, replied, died, afterDeath]

  when (verbosity == Axioms) $ putStrLn "merged stdio (S4)"
  mergedChecks <- do
    pp <-
      runK
        ( eval
            ( openStdPorts
                id
                id
                (shellConfig "printf 'b\\n' >&2; printf 'a\\n'; sleep 1") {procMergeStderr = True}
            )
        )
        ()
    f1 <- timeout 5_000_000 (payload <$> runK (emit (stdOut pp)) ())
    stderrFirst <-
      checkV verbosity "S4 merged: stderr rides the same pipe, ordered before stdout" $
        f1 == Just (Payload "b")
    f2 <- timeout 5_000_000 (payload <$> runK (emit (stdOut pp)) ())
    stdoutSecond <-
      checkV verbosity "S4 merged: the stdout follow-up arrives second" $
        f2 == Just (Payload "a")
    mErr <- timeout 200_000 (payload <$> runK (emit (stdErr pp)) ())
    separateErr <- checkV verbosity "S4 merged: the stderr pole has nothing of its own" $ mErr == Nothing
    stdClose pp
    pure [stderrFirst, stdoutSecond, separateErr]
  pure (concat [framingChecks, [deathCheck], closeChecks, [dribbleCheck], doubleChecks, mergedChecks])

shellConfig :: String -> ProcConfig
shellConfig script =
  ProcConfig
    { procCommand = "sh",
      procArgs = ["-c", script],
      procWorkingDir = ".",
      procEnv = Nothing,
      procMarks = lineMarks,
      procMergeStderr = False
    }

runCell :: Moore (,) s (->) a b -> s -> a -> (b, s)
runCell (Channel step output) state input =
  let next = step (state, input)
   in (snd (output next), next)
