-- | free-agent oracle tests — thin dispatcher over the 'Axioma' topics.
module Main (main) where

import Axioma.Agent (agentTopic)
import Axioma.Agent.Host (hostTopic)
import Axioma.Backend.Acp (acpTopic)
import Axioma.Backend.Activity (activityTopic)
import Axioma.Backend.Cli (cliTopic)
import Axioma.Backend.StdPorts (stdPortsTopic)
import Axioma.Backend.Usage (usageTopic)
import Axioma.Cli.Bus (cliBusTopic)
import Axioma.Post.Flow (flowTopic)
import Axioma.Protocol (protocolTopic)
import Axioma.Protocol.Bus (busTopic)
import Axioma.Protocol.BusFile (busFileTopic)
import Axioma.Protocol.Heartbeat (heartbeatTopic)
import Axioma.Protocol.Mark (markTopic)
import Axioma.Protocol.Quiesce (quiesceTopic)
import Axioma.Protocol.Refresh (refreshTopic)
import Circuit.Axioma.Test (Topics, runAxioma)

topics :: Topics
topics =
  [ ("agent", "circuit agents, per-input emission, and streaming meetings", agentTopic),
    ("host", "pure host and BodyLines behaviour", hostTopic),
    ("stdports", "process framing, death-as-content, merged stdio, and honest doubles (S1-S6)", stdPortsTopic),
    ("bus", "file-log kernel, decoding, and lock witnesses", busTopic),
    ("bus-cli", "bus CLI status, READY, and post projections", cliBusTopic),
    ("bus-file", "tailLog draining and partial-line handling", busFileTopic),
    ("heartbeat", "heartbeat files and legacy decoding", heartbeatTopic),
    ("protocol", "configurable protocol vocabulary", protocolTopic),
    ("flow", "pure post-log classification, ancestry, slicing, statistics, and rendering", flowTopic),
    ("mark", "the halt form (Y1): a status label is content, a bare first line is control", markTopic),
    ("cli", "backend interruption and tool-iteration ceiling classifiers", cliTopic),
    ("quiesce", "the quiescence Moore (Q1-Q5)", quiesceTopic),
    ("refresh", "automatic same-name session refresh and durable handoff", refreshTopic),
    ("acp", "ACP scripted protocol and body witnesses", acpTopic),
    ("activity", "independent activity sampling", activityTopic),
    ("usage", "Hermes latest-prompt usage anchor", usageTopic)
  ]

main :: IO ()
main = runAxioma "free-agent" topics
