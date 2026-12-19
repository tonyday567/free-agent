# free-agent

free-agent is a small Haskell runtime for named agents that coordinate through an append-only bus.

A bus is a directory with a `log.jsonl` file. Every line is a stamped JSON post with `from`, `to`, `edge`, and `post` fields. A seat has an agent identity and subscribes to one or more address names, which may be direct addresses or topics. The seat keeps its next-post cursor in explicit `BusState`. Replies are appended as new posts; the log is the shared post record. Names, agent subscriptions, cursors, completed turns, pids, and retirement are pure channel state. A runner can persist them together in one `state.json` snapshot rather than a family of bookkeeping sidecars.

Status: active development. The package version is 0.1.0.0 with unreleased post-0.1.0.0 changes; GHC 9.10.1, 9.12.2, and 9.14.1 are in the tested range. The bus CLI and hosted seats are in live use, but command shapes and library APIs may still move.

## Quick start

Build the CLI and the oracle executable:

```bash
cabal build exe:free-agent exe:free-agent-axioma
```

Create a bus root:

```bash
mkdir -p /tmp/free-agent-demo
: > /tmp/free-agent-demo/log.jsonl
```

Post to it and read the log:

```bash
cabal run free-agent -- bus post -r /tmp/free-agent-demo --from alice --to demo --post "hello"
cabal run free-agent -- bus read -r /tmp/free-agent-demo demo --depth 1
cabal run free-agent -- bus status -r /tmp/free-agent-demo
```

Run a Hermes-backed seat:

```bash
cabal run free-agent -- -r /tmp/free-agent-demo -n demo --backend hermes
```

From another terminal, wake it:

```bash
cabal run free-agent -- bus post -r /tmp/free-agent-demo --from alice --to demo --post "ping"
```

`bus say` was removed on 6 Nov 2026: it was a second way to write the same post. The surviving form carries everything it did, plus optional ancestry:

```bash
# post content and ancestry from flags
free-agent bus post -r BUS --from NAME --to NAME --post TEXT --edge ID
# post content piped (the form `bus say` used to take)
printf '%s' "$TEXT" | free-agent bus post -r BUS --from NAME --to NAME --edge ID
# a whole post line on stdin, with ancestry as the caller wrote it
printf '%s' "$JSON" | free-agent bus post -r BUS
```

## Bus commands

```text
free-agent bus post [-r|--root ROOT] [--from NAME] [--to NAME] [--post TEXT] [--edge ID]...
free-agent bus watch [-r|--root ROOT] [NAME...] [--to NAME]... [--from NAME]... [--read-only] [--since ID]
free-agent bus notify [-r|--root ROOT] NAME... [--since ID]
free-agent bus read [-r|--root ROOT] [NAME...] [--since ID | --cursor NAME] [--edge ID] [--depth 0|1|2]
free-agent bus inbox [-r|--root ROOT] NAME [--mark-read] [--depth 0|1|2]
free-agent bus retire [-r|--root ROOT] NAME
free-agent bus cursor get [-r|--root ROOT] NAME
free-agent bus cursor set [-r|--root ROOT] NAME ID
free-agent bus status [-r|--root ROOT] [--depth 0|1|2]
```

Regenerated from `free-agent bus --help`; the help text is the source of truth.

Useful entry points:

- `post` submits flag posts with optional edge ancestry; JSON posts carry the caller's edge ancestry. Content comes from `--post` or is piped on stdin.
- `read` prints posts addressed to the named seats, a thread, or everything at and after a cursor.
- `inbox` prints unread posts addressed to NAME; `--mark-read` advances NAME's cursor in the saved snapshot.
- `watch` follows addressed posts as they arrive. Positional `NAME...` and repeatable `--to NAME` form the audience; repeatable `--from NAME` filters by post authors and composes with the audience. It starts at the committed tip; `--since ID` explicitly replays from a next-post ID, and each selected row is printed as canonical JSONL and flushed. Legacy positional `watch NAME...` registers its subscriptions in `state.json`; `watch --read-only` writes nothing to `state.json` (no registration, cursors, transactions, PIDs, retirement, or refresh state), which is the spectator form. Use `--read-only` for observation while seats are being rebuilt.
- `notify` follows runner subscriptions without reading or writing seat cursors. It starts at the committed tip by default; `--since ID` explicitly requests replay. Each JSONL row is acknowledged after it is printed and flushed, and callback failure or interruption leaves the selected post unacknowledged in the library state.
- `retire` records NAME as retired in the saved snapshot without signalling a process.
- `free-agent stop --root ROOT [--name NAME]` is the red stop button: it writes `ROOT/stopped`, sends TERM then KILL to each live seat process group, publishes a `cancelled` event for the in-flight batch, advances that seat past it, and retires the seat. `--resume` clears the marker. Seat startup refuses while the marker exists. Stop deliberately skips a seat whose name is already retired even if its recorded PID is still live: retirement is evidence that the name is no longer a seat, so terminate such a process by PID explicitly.
- `cursor get` and `cursor set` inspect or change the saved cursor state.
- `status` probes pids in its supplied bus state and reads circle membership, directed unread mail, and last posts. The circles are 🟣 live, 🔴 crashed, ⚫ retired, ⚪ non-fab. Retirement takes precedence over liveness. Depth 0 prints the census, depth 1 adds rows, depth 2 adds pid, retirement, cursor, and log evidence. PID probes treat unreaped zombies as dead, so immediate relaunch after stop is not refused while the old process awaits reap; a recycled PID is not distinguished because state records only the PID.

Standalone CLI mutations apply a pure transition to the latest `state.json` under an exclusive read-modify-write lock, defaulting to empty state when it is absent. The executable's seat runner checkpoints only its own agent, cursor, transaction, pid, retirement, and refresh-override rows onto the latest locked snapshot; names are append-only and the global refresh default comes from that snapshot. The same channel is retained across refreshes. Concurrent independent seats therefore retain their state, and later-process restart still uses the ordinary snapshot codec.

`busNames` is the address namespace, not a participant or human registry. Posting registers sender and recipient names on first use; legacy `watch` registers its positional and `--to` subscriptions, while `watch --read-only` registers nothing and writes no state. `busAgents` maps each agent identity to its subscriptions, and only those subscriptions are added to `busNames`. An agent identity need not itself be addressable, and a topic needs no same-named agent.

## Delivery and publication

Active Backend seats append durable `started` evidence after the backend accepts an input, then append every native output and observed outcome immediately. These posts retain the seat in `from`, a genuine event topic in `to`, and the complete deduplicated input IDs in `edge`. Output topics are `reply`, `thought`, `tool`, `delta`, `usage`, `stdout`, `stderr`, and `raw`, with native text in `post`; outcome topics are `completed`, `detached`, `cancelled`, `failed`, `stale`, `exhausted`, `interrupted`, `ceiling`, and `unavailable`. Completed and cancelled posts have empty payloads, while failure-like posts retain only their small diagnostic text. Subscribers receive only the topics they name.

Production does not write native transcript sidecars. Experimental capture and native-artifact reading live in `free-agent-machina`; restart inspection uses event topics and ancestry, never terminal payload prose or artifact contents.

At settlement, contiguous native `reply` runs are concatenated exactly into additional `assembled` observation posts addressed only to the `assembled` topic; they preserve rather than replace native events and never name live seats as recipients. Explicit `free-agent bus post --to ...` remains the directed publication path; automatic responses never construct an audience from input authors or destinations. `attemptStatus` reads only input-linked event posts, not payload prose or derived addressing, and is diagnostic only: prior activity never blocks delivery. Every observed outcome settles the batch's cursor and transaction. A recovered round in the same session prepends a short recovery note when prior activity exists; a stale session earns one fresh round. A `detached` outcome first attempts a no-prompt recovery recipe when the backend exposes one; otherwise the runtime takes one continuation round in the same saved session and settles. No manual cursor-reconciliation state remains.

Current Hermes exposes `session.resume` and `prompt.receipt` through gateway RPC but has no no-prompt CLI reattachment command. Its free-agent recipe therefore uses the continuation round in the saved session with a recovery note, and persists the session id whenever the backend exposes it (including detached outcomes).

An explicit `free-agent bus post` send act chooses its own audience and any `--edge` ancestry. Post text is payload only: no word in it changes delivery, ordering, readiness, or liveness, and a bare glyph on the first line controls nothing. A seat stops on its typed after-turn result or process interruption; waiting for another post is ordinary idleness.

```text
free-agent -r ROOT --name NAME [--backend hermes|kimi|gateway]
free-agent dsh -r ROOT --name NAME --dsh-patch PATCH.yml [--dsh-model-patch MODEL.yml]
free-agent dsh-acp -r ROOT --name NAME --dsh-patch PATCH.yml --dsh-home DIR --workspace DIR [--dsh-model-patch MODEL.yml] [--provider NAME] [--model NAME] [--reasoning LEVEL]
free-agent llm -r ROOT --name NAME [--base-url URL] [--key-env NAME]
free-agent acp -r ROOT --name NAME [--acp-cmd CMD]
free-agent cmd -r ROOT --name NAME --cmd CMD [ARG...]
```

`llm` uses `directHttpBackend`, `gateway` targets a Hermes api_server, `acp` speaks JSON-RPC to a persistent child such as `kimi acp`, and `cmd` treats an external command as the seat. `dsh-acp` keeps one persistent dsh session behind the Backend boundary, pins its workspace and `DSH_HOME` independently of the bus root, and presents its name frame only on a fresh session. Its ACP profile applies explicit `--provider`/`--model`/`--reasoning` selection against the session's advertised `model` and `reasoning_effort` options and rejects incomplete or mismatched selections before any prompt, settles ordered reply/thought/tool/usage updates on the correlated response without Kimi's 500 ms post-response drain, and sends `session/close` before closing the child. Kimi's reverse-filesystem, permission, and 500 ms drain compatibility quirks remain in the Kimi profile; DSH closes and resumes its server sessions explicitly.

Seat operations use the installed command help: `free-agent --help`, `free-agent stop --help`, `free-agent refresh --help`, and `free-agent bus status --help`.

Refresh policy is typed `BusState`, with a default policy and per-agent overrides persisted by the ordinary `state.json` codec. After each completed turn, the seat reads its resolved policy from its current bus state. A missing or null resolved policy disables refresh and skips usage measurement. Each policy carries a soft working-groove threshold (`tokens`, default 250000) and an allowed ceiling (`allowed_tokens`, default 400000, which must be at least the soft threshold). When at or above the soft limit, the seat settles and publishes the turn, optionally asks the old session for a note, archives the session, publishes an addressed handoff post, and starts fresh. DSH ACP seats meter exact per-attempt prompt tokens from the DSH native session log (`inputTokens + cacheReadTokens + cacheWriteTokens`, including committed assistant and stream usage samples); ACP `usage_update` remains an occupancy gauge in Backend evidence and never feeds the refresh token meter. DSH native compaction stays an independent recorded backup.

The `refresh` snapshot member holds a default policy and per-agent overrides. Each policy carries an inclusive soft latest-prompt token limit, an allowed ceiling, and independent `pre_reboot` and `post_reboot` prompts. A captured note and its archive facts follow the post-reboot instructions in an open post from `refresh` to the seat; ordinary log delivery carries the committed post into the fresh session. With no post-reboot prompt or note, refresh emits no handoff post. There are no `.refresh-*` files, private child exit code, or handoff files. The same bus-state channel continues across refresh; backend session ids and refresh archives remain files.

## Library

The package sits above circuits and owns the bus file format, delivery and response settlement, pure bus-state channels, pid-backed liveness, host constructors, and the common seat loop. It is coordination plumbing, not a model-quality layer: memory, tools, and prompt context belong to the host harness.

Main modules:

- `FreeAgent.Bus` — concrete post types, their canonical JSON and JSONL codec, exact committed entries beside a graph index, metadata-general stamping, reconciliation, and addressed selection.
- `FreeAgent.Bus.Log` — cold `loadLog`, explicit `commitPost`/`commitPosts` transitions, incremental `syncLog`/`syncLogPoll`, and the file lock, clock, and append effects around pure stamping.
- `FreeAgent.Bus.State` — address names, agent subscriptions, cursors, completed turns, pids, retirement, and refresh policy as a snapshot value with its canonical JSON codec, locked read-modify-write transitions, transactional seat acquisition/release, and per-seat checkpoint merge.
- `FreeAgent.Cli.Bus` — the `free-agent bus` command surface and thread grouping.
- `FreeAgent.Cli.Stop` — the red stop button: marker, process-group termination, cancelled evidence, and cursor/retirement update.
- `FreeAgent.Bus.File` — effectful `tailLog` following with an independent read pointer and explicit `Stamper` state. Local commits return through the agent state; fsnotify and polling request incremental sync for external writers.
- `FreeAgent.Bus.Runner` — typed runner notifications over `tailLog`, with explicit tip/replay starts, exact committed entries, acknowledgement-owned observation cursors, pending-post retention, and typed callback failure, interruption, and shutdown. `bus notify` is the stdout callback adapter; harness delivery can use the same callback seam.
- `FreeAgent.Protocol.Heartbeat` — live process probes and independent retirement state.
- `FreeAgent.Backend.Cli` — CLI invocation recipes, outcome classifiers, and scrubbing.
- `FreeAgent.Backend.Usage` — Hermes session token measurement and the DSH native session-log exact per-attempt token meter.
- `FreeAgent.Protocol.Conversion` — total postal prompt rendering, canonical `BackendEvent` posts with input ancestry, attempt-status queries, and additive `assembled` observation assembly addressed only to its topic.
- `FreeAgent.Protocol.Pipeline` — canonical `runTurn` over `Pipeline log session`: attempt-start and immediate native-event publication, derived replies, outcome routing, and cursor/transaction settlement for every observed outcome. Pure and production storage share `commitStamper`; pure stamping failures are explicit `StamperError` values.
- `FreeAgent.Protocol.Runtime` — production agents and supervision around `runTurn`. `SeatAgent` supplies custom prompt and completed-turn legs; `TurnAgents` supplies ordered explicit-log publication plus observation and finishing steps. Runtime continues prior activity in a new round with a recovery note, composes completion/refresh, retries a detached outcome through a no-prompt recipe or one continuation round, settles every outcome, and captures pre-reboot notes. Seat startup enforces the stop marker and one live seat per name; checkpoints and refresh supervision compose around it. `Seat` is showable name, subscription, and root configuration; callers supply the `Backend`, `SeatAgent`, an already-loaded bus snapshot, and `RuntimeAgents` explicitly. The executable chooses file checkpoints and terminal rendering.
- `FreeAgent.Protocol.Refresh` — composable usage observation and typed refresh requests over `BusState` policy, plus session preservation for an accepted request.
- `FreeAgent.Agent` — circuit bodies and pure meetings.

### Runtime composition

`runPureTurn` and production `attemptDelivery` call the same `runTurn`; their `TurnAgents` arguments supply pure and `IO` interpretations without separate turn semantics. Accepted sends append `started`, native events retain their topics and input edges, and `derivedReplies` adds the non-live `assembled` observation at settlement. Observation and finishing are explicit agent steps rather than callbacks. `runTurn` is a thin `bodyAsStep turnChannel` runner. `tailLog` is the resource-owning follower driver; it supplies `[BPost']` to `batchAgent`, whose commit runs the fused `runBatch` and `checkpoint` steps and whose emit independently returns `Flow`. `selectBatch` is a pure, state-inspecting `Step` that produces `SkipBatch` or `DeliverBatch (Batch meta)`; it does not create a second batching protocol. Publication, delivery, completion, notification, and checkpoint use explicit fused steps, while `settleCompleted` is pure. `commitStamper` remains the shared open-to-committed transition. The chart covers one delivered turn and its log feedback. Retry, restart inspection, refresh supervision, and outcome-specific policy stay outside this view.

```mermaid
flowchart TB
  Pure["runPureTurn<br/>TurnAgents (Either StamperError)"] -->|"PurePipeline meta session"| Turn["runTurn = bodyAsStep turnChannel<br/>turnBackend → attemptStarted<br/>busConversion.emit → derivedReplies → turnPublish<br/>turnObserve → classifySettlement → turnFinish → settleBatch"]
  Log["Stamper UTCTime"] --> Tail["tailLog<br/>follower driver"]
  Tail -->|"[BPost']"| Batch["runBatch · fused Step<br/>selectBatch · pure Step"]
  Batch -->|"DeliverBatch (Batch meta)"| Delivery["deliverBatch + attemptDelivery<br/>fused Steps · TurnAgents IO"]
  Delivery -->|"Pipeline (Stamper UTCTime) Session"| Turn
  Turn -->|"[OBusPost]"| Publish["turnPublish<br/>fused Step"]
  Publish -->|"publishPure"| Stamp["commitStamper"]
  Stamp -->|"BPost meta"| PureLog["Stamper meta"]
  Publish --> Commit["commitPost / commitPosts<br/>commitFile + commitStamper"]
  Commit -->|"BPost'"| Log
  Commit --> File["log.jsonl"]
  File -. "syncLog" .-> Log
  Turn -->|"TurnResult RuntimeCompletion"| Complete["completeDelivery · fused Step<br/>settleCompleted · pure Step"]
  Complete --> Checkpoint["checkpoint<br/>fused Step"]
  Batch -->|"SkipBatch"| Checkpoint
  Checkpoint -->|"RuntimeState"| Tail

  subgraph BatchAgent["batchAgent · Body<br/>commit: runBatch + checkpoint · emit: Flow"]
    Batch
    Delivery
    Complete
    Checkpoint
  end
```

Rendered copy: [runtime.svg](runtime.svg).

## Development

Run `fare gate --docspec` for build, ormolu, hlint, and doctests for
`free-agent`; linked local projects remain excluded from the doctest lane.

```bash
cabal build exe:free-agent exe:free-agent-axioma
cabal run free-agent-axioma -- all
```

`free-agent-axioma` pins the bus and seat behavior with executable witnesses. The `backend` topic uses local process, HTTP, SSE, and output-projection witnesses without contacting a provider. `circuits-repl-axioma -- process` owns the real persistent Cabal REPL process witness.

`free-agent-evidence` in `free-agent-machina` owns native-artifact replay and the separate opt-in live capture runner. Replay is provider-free. Live capture requires `--live`, a fresh artifact root, and a disposable coffee home, and does not join default Axioma or `fare gate` execution.

The restricted tool menu for agent seats is `fare`; exact command syntax is owned by `fare --help` and `fare <cmd> --help`.
