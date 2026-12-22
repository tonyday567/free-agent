-- | free-agent oracle tests — thin dispatcher over the 'Axioma' topics.
module Main (main) where

import Axioma.Agent (agentTopic)
import Axioma.Backend (backendTopic)
import Axioma.Backend.Acp (acpTopic)
import Axioma.Backend.Activity (activityTopic)
import Axioma.Backend.Cli (cliTopic)
import Axioma.Backend.Gateway (gatewayTopic)
import Axioma.Backend.StdPorts (stdPortsTopic)
import Axioma.Backend.Usage (usageTopic)
import Axioma.Cli.Bus (cliBusTopic)
import Axioma.Parity (parityTopic)
import Axioma.Protocol.Bus (busTopic)
import Axioma.Protocol.BusFile (busFileTopic)
import Axioma.Protocol.Heartbeat (heartbeatTopic)
import Axioma.Protocol.Recovery (recoveryTopic)
import Axioma.Protocol.Refresh (refreshTopic)
import Axioma.Protocol.RunnerTail (runnerTailTopic)
import Axioma.Protocol.Runtime (runtimeTopic)
import Axioma.Protocol.Stop (stopTopic)
import Axioma.Run (Topic, runAxioma)
import System.IO (hSetEncoding, stderr, stdout, utf8)

topics :: [Topic]
topics =
  [ ("agent", "circuit agents, per-input emission, and streaming meetings", agentTopic),
    ("stdports", "process framing, death-as-content, merged stdio, and honest doubles (S1-S6)", stdPortsTopic),
    ("bus", "file-log kernel, decoding, and lock witnesses", busTopic),
    ("bus-cli", "bus CLI status, thread reading, and post projections", cliBusTopic),
    ("bus-file", "process-owned bus state and explicit-log following", busFileTopic),
    ("runner-tail", "runner notification acknowledgement, replay, and interruption", runnerTailTopic),
    ("heartbeat", "pid-backed liveness and independent retirement state", heartbeatTopic),
    ("cli", "backend interruption and tool-iteration ceiling classifiers", cliTopic),
    ("backend", "native backend recipes, output projections, and command processes", backendTopic),
    ("gateway", "gateway SSE frame decoding", gatewayTopic),
    ("refresh", "live JSON policy, composable requests, and session preservation", refreshTopic),
    ("runtime", "channel-owned state and silent Either error boundaries", runtimeTopic),
    ("recovery", "detached process recovery through reattachment or continuation", recoveryTopic),
    ("stop", "red stop button, marker, and single live seat", stopTopic),
    ("acp", "ACP scripted protocol and body witnesses", acpTopic),
    ("parity", "scripted Hermes/DSH differential parity matrix", parityTopic),
    ("activity", "independent activity sampling", activityTopic),
    ("usage", "Hermes latest-prompt usage anchor", usageTopic)
  ]

main :: IO ()
main = do
  -- Same reason as the CLI: a C-locale ssh makes the oracle's own output an
  -- encoding error rather than a receipt.
  hSetEncoding stdout utf8
  hSetEncoding stderr utf8
  runAxioma "free-agent" topics
