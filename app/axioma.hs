-- | free-agent oracle tests — thin dispatcher over the 'Axioma' topics.
--
-- The accretion monolith is split into topic modules on the circuits canon
-- model: one command per topic plus @all@.  The topic modules are the
-- curation; oracle IDs (B1-B8, Q1-Q5, M1a, Q7, R2a/R2b, R3c) are kept
-- where wave journals reference them.
module Main (main) where

import Axioma.Acp (acpTopic)
import Axioma.Bus (busTopic)
import Axioma.Delivery (deliveryTopic)
import Axioma.Flow (flowTopic)
import Axioma.Halt (haltTopic)
import Axioma.Interrupt (interruptTopic)
import Axioma.Lifecycle (lifecycleTopic)
import Axioma.Meeting (meetingTopic)
import Axioma.Ports (portsTopic)
import Axioma.Quiesce (quiesceTopic)
import Axioma.Recovery (recoveryTopic)
import Axioma.Refresh (refreshTopic)
import Axioma.Seat (seatTopic)
import Axioma.Usage (usageTopic)
import Control.Exception (SomeException, displayException, try)
import Control.Monad (unless)
import Data.Text qualified as T
import Free.Agent.Protocol (ResultKind (Fail), defaultProtocol, resultWord)
import Options.Applicative
import System.Exit (exitFailure)

data Topic
  = All
  | Seat
  | Delivery
  | Meeting
  | Ports
  | Bus
  | Flow
  | Halt
  | Interrupt
  | Quiesce
  | Refresh
  | Recovery
  | Acp
  | Lifecycle
  | Usage
  deriving (Show, Eq, Bounded, Enum)

topicName :: Topic -> String
topicName All = "all"
topicName Seat = "seat"
topicName Delivery = "delivery"
topicName Meeting = "meeting"
topicName Ports = "ports"
topicName Bus = "bus"
topicName Flow = "flow"
topicName Halt = "halt"
topicName Interrupt = "interrupt"
topicName Quiesce = "quiesce"
topicName Refresh = "refresh"
topicName Recovery = "recovery"
topicName Acp = "acp"
topicName Lifecycle = "lifecycle"
topicName Usage = "usage"

topicDesc :: Topic -> String
topicDesc All = "run all topics"
topicDesc Seat = "pure host and BodyLines behaviour"
topicDesc Delivery = "delivery settlement: quiet response, exactly-once await, explicit root and reply posts"
topicDesc Meeting = "meeting skeletons, panel meeting, replay, derivations as 2-cells"
topicDesc Ports = "process framing, death-as-content, merged stdio, and honest doubles (S1-S6)"
topicDesc Bus = "file-log kernel, CLI projections, and runtime witnesses"
topicDesc Flow = "pure post-log classification, ancestry, slicing, statistics, and rendering"
topicDesc Halt = "the halt form (Y1): a status label is content, a bare first line is control"
topicDesc Interrupt = "interrupted handling: fresh-session retry and direct runner witnesses"
topicDesc Quiesce = "tailLog draining + the quiescence Moore (Q1-Q5)"
topicDesc Refresh = "automatic same-name session refresh and durable handoff"
topicDesc Recovery = "B16 recovery classes: a resume failure is not a turn failure, and what a skip records"
topicDesc Acp = "ACP scripted protocol, body, activity, and transcript witnesses"
topicDesc Lifecycle = "file-log lock stress and same-process handle exclusion"
topicDesc Usage = "Hermes latest-prompt usage anchor"

topicParser :: Parser Topic
topicParser =
  subparser $
    foldr
      (<>)
      (commandGroup "Topics:")
      [ command
          (topicName t)
          (info (pure t <**> helper) (progDesc (topicDesc t)))
      | t <- [minBound .. maxBound],
        t /= All
      ]
      <> command
        "all"
        (info (pure All <**> helper) (progDesc (topicDesc All)))

opts :: ParserInfo Topic
opts =
  info
    (topicParser <**> helper)
    ( fullDesc
        <> progDesc "Run free-agent oracles by topic"
        <> header "free-agent-axioma — topic-selectable axiom oracles"
    )

runTopic :: Topic -> IO ()
runTopic All = do
  results <- mapM runOne (filter (/= All) [minBound .. maxBound])
  unless (and results) exitFailure
  where
    runOne topic = do
      result <- try (runTopic topic) :: IO (Either SomeException ())
      case result of
        Right () -> pure True
        Left err -> do
          putStrLn ("  " <> T.unpack (resultWord defaultProtocol Fail) <> " " <> topicName topic <> ": " <> displayException err)
          pure False
runTopic Seat = seatTopic
runTopic Delivery = deliveryTopic
runTopic Meeting = meetingTopic
runTopic Ports = portsTopic
runTopic Bus = busTopic
runTopic Flow = flowTopic
runTopic Halt = haltTopic
runTopic Interrupt = interruptTopic
runTopic Quiesce = quiesceTopic
runTopic Refresh = refreshTopic
runTopic Recovery = recoveryTopic
runTopic Acp = acpTopic
runTopic Lifecycle = lifecycleTopic
runTopic Usage = usageTopic

main :: IO ()
main = do
  putStrLn "free-agent oracle tests"
  topic <- execParser opts
  runTopic topic
  putStrLn "All tests passed"
