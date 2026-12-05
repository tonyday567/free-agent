-- | free-agent oracle tests — thin dispatcher over the 'Axioma' topics.
-- Oracle IDs are kept where wave journals reference them.
module Main (main) where

import Axioma.Acp (acpTopic)
import Axioma.Bus (busTopic)
import Axioma.Flow (flowTopic)
import Axioma.Halt (haltTopic)
import Axioma.Interrupt (interruptTopic)
import Axioma.Lifecycle (lifecycleTopic)
import Axioma.Meeting (meetingTopic)
import Axioma.Ports (portsTopic)
import Axioma.Quiesce (quiesceTopic)
import Axioma.Refresh (refreshTopic)
import Axioma.Seat (seatTopic)
import Axioma.Usage (usageTopic)
import Circuit.Axioma.Test (Topics, runAxioma)

topics :: Topics
topics =
  [ ("seat", "pure host and BodyLines behaviour", seatTopic),
    ("meeting", "circuit agents and streaming meetings", meetingTopic),
    ("ports", "process framing, death-as-content, merged stdio, and honest doubles (S1-S6)", portsTopic),
    ("bus", "file-log kernel and CLI projections", busTopic),
    ("flow", "pure post-log classification, ancestry, slicing, statistics, and rendering", flowTopic),
    ("halt", "the halt form (Y1): a status label is content, a bare first line is control", haltTopic),
    ("interrupt", "backend interruption and tool-iteration ceiling classifiers", interruptTopic),
    ("quiesce", "tailLog draining + the quiescence Moore (Q1-Q5)", quiesceTopic),
    ("refresh", "automatic same-name session refresh and durable handoff", refreshTopic),
    ("acp", "ACP scripted protocol, body, activity, and transcript witnesses", acpTopic),
    ("lifecycle", "file-log lock stress and same-process handle exclusion", lifecycleTopic),
    ("usage", "Hermes latest-prompt usage anchor", usageTopic)
  ]

main :: IO ()
main = runAxioma "free-agent" topics
