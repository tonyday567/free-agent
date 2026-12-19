{-# LANGUAGE OverloadedStrings #-}

-- | Backend interruption and tool-iteration ceiling classifiers.
module Axioma.Backend.Cli
  ( cliTopic,
  )
where

import Circuit.Axioma.Test (Verbosity (..), checkV)
import Control.Monad (when)
import FreeAgent.Backend.Cli (cliCeiling, cliDetached, cliInterrupted)
import System.Exit (ExitCode (..))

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
  pure [z1a, z1b, z1c, z3a, z3b, z3c]
