# free-agent

free-agent is a small Haskell runtime for named agents that coordinate through an append-only bus.

A bus is a directory with a `log.jsonl` file. Every line is a stamped JSON post with `from`, `to`, `edge`, and `post` fields. A seat has an agent identity and subscribes to one or more address names, which may be direct addresses or topics. The seat keeps its next-post cursor in explicit `BusState`. Replies are appended as new posts; the log is the shared post record. Names, agent subscriptions, cursors, completed turns, active batches, pids, and retirement are pure channel state. A runner can persist them together in one `state.json` snapshot rather than a family of bookkeeping sidecars.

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
free-agent bus watch [-r|--root ROOT] NAME...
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
- `watch` follows addressed posts as they arrive and registers its subscriptions.
- `retire` records NAME as retired in the saved snapshot without signalling a process.
- `cursor get` and `cursor set` inspect or change the saved cursor state.
- `status` probes pids in its supplied bus state and reads circle membership, directed unread mail, and last posts. The circles are 🟣 live, 🔴 crashed, ⚫ retired, ⚪ non-fab. Retirement takes precedence over liveness. Depth 0 prints the census, depth 1 adds rows, depth 2 adds pid, retirement, cursor, and log evidence.

Standalone CLI commands load `state.json`, defaulting to empty state when it is absent, and save the whole snapshot after a mutation. The executable's seat runner checkpoints the same file and retains the channel across refreshes. This supports later-process recovery; it does not merge concurrent independent snapshots.

`busNames` is the address namespace, not a participant or human registry. Posting registers sender and recipient names on first use; watching registers its subscriptions. `busAgents` maps each agent identity to its subscriptions, and only those subscriptions are added to `busNames`. An agent identity need not itself be addressable, and a topic needs no same-named agent.

## Delivery and publication

Active Backend seats append every output immediately as an unaddressed, unthreaded post: they infer neither recipients nor ancestry from the input, even when the prose contains an address. Addressed publication requires an explicit send act through `free-agent bus post`; that act chooses its own audience and any `--edge` ancestry. Post text is payload only: no word in it changes delivery, ordering, readiness, or liveness, and a bare glyph on the first line controls nothing. A seat stops on its typed after-turn result or process interruption; waiting for another post is ordinary idleness.

```text
free-agent -r ROOT --name NAME [--backend hermes|kimi|gateway]
free-agent dsh -r ROOT --name NAME --dsh-patch PATCH.yml [--dsh-model-patch MODEL.yml]
free-agent dsh-acp -r ROOT --name NAME --dsh-patch PATCH.yml --dsh-home DIR --workspace DIR [--dsh-model-patch MODEL.yml]
free-agent llm -r ROOT --name NAME [--base-url URL] [--key-env NAME]
free-agent acp -r ROOT --name NAME [--acp-cmd CMD]
free-agent cmd -r ROOT --name NAME --cmd CMD [ARG...]
```

`llm` uses `directHttpBackend`, `gateway` targets a Hermes api_server, `acp` speaks JSON-RPC to a persistent child such as `kimi acp`, and `cmd` treats an external command as the seat. `dsh-acp` keeps one persistent dsh session behind the Backend boundary, pins its workspace and `DSH_HOME` independently of the bus root, and presents its name frame only on a fresh session.

Seat operations use the installed command help: `free-agent --help`, `free-agent refresh --help`, and `free-agent bus status --help`.

Refresh policy is typed `BusState`, with a default policy and per-agent overrides persisted by the ordinary `state.json` codec. After each completed turn, the seat reads its resolved policy from its current bus state. A missing or null resolved policy disables refresh and skips usage measurement. When over its token limit, the seat settles and publishes the turn, optionally asks the old session for a note, archives the session, publishes an addressed handoff post, and starts fresh.

The `refresh` snapshot member holds a default policy and per-agent overrides. Each policy carries an inclusive latest-prompt token limit and independent `pre_reboot` and `post_reboot` prompts. A captured note and its archive facts follow the post-reboot instructions in an open post from `refresh` to the seat; ordinary log delivery carries the committed post into the fresh session. With no post-reboot prompt or note, refresh emits no handoff post. There are no `.refresh-*` files, private child exit code, or handoff files. The same bus-state channel continues across refresh; transcripts and backend session archives remain files.

## Library

The package sits above circuits and owns the bus file format, delivery and response settlement, pure bus-state channels, pid-backed liveness, host constructors, and the common seat loop. It is coordination plumbing, not a model-quality layer: memory, tools, and prompt context belong to the host harness.

Main modules:

- `FreeAgent.Protocol.Bus` — exact committed entries beside a graph index, metadata-general stamping, JSONL reconciliation, and addressed selection.
- `FreeAgent.Protocol.BusLog` — shared committed-log state, local change notification, and the file lock, clock, sync, and append effects around the pure stamping transition.
- `FreeAgent.Protocol.BusState` — pure address names, agent subscriptions, cursors, completed turns, active batches, pids, retirement, and refresh policy.
- `FreeAgent.Protocol.BusSnapshot` — the canonical `BusState` JSON codec and whole-snapshot load/save runner.
- `FreeAgent.Cli.Bus` — the `free-agent bus` command surface and thread grouping.
- `FreeAgent.Protocol.BusFile` — effectful `tailLog` following with an independent read pointer. Local commits wake it directly; fsnotify and polling only request shared-log sync for external writers.
- `FreeAgent.Protocol.Heartbeat` — live process probes and independent retirement state.
- `FreeAgent.Backend.Cli` — CLI invocation recipes, outcome classifiers, scrubbing, and transcript encoding.
- `FreeAgent.Protocol.Conversion` — total postal prompt rendering and `BackendEvent` conversion, with metadata retained beside the log.
- `FreeAgent.Protocol.Pipeline` — canonical `runTurn` over `Pipeline log session`: batch claims, immediate output publication, outcome routing, and cursor/transaction settlement. Pure and production storage share `commitStamper`; pure stamping failures are explicit `StamperError` values.
- `FreeAgent.Protocol.Runtime` — production adapters and supervision around `runTurn`. `SeatAgent` supplies custom prompt and completed-turn legs; `TurnAdapter` supplies ordered shared-log publication, transcripts, completion/refresh, and terminal notices. Runtime retains stale retry, failure policy, checkpoints, pre-reboot notes, and refresh supervision. `Seat` is showable name, subscription, and root configuration; callers supply the `Backend`, `SeatAgent`, an already-loaded bus snapshot, and `RuntimeAgents` explicitly. The executable chooses file checkpoints and terminal rendering.
- `FreeAgent.Protocol.Refresh` — composable usage observation and typed refresh requests over `BusState` policy, plus session preservation for an accepted request.
- `FreeAgent.Agent` — circuit bodies and pure meetings.

### Runtime composition

`Stamper meta` holds exact `[BPost meta]` entries beside their graph index. `commitStamper` is the only transition that allocates identity, checks ancestry, and attaches metadata. `publishPure` uses it directly; `commitShared` adds file locking, clock, JSONL append, and follower notification. The file append offset belongs to storage, not to followers. Every `tailLog` has an independent read pointer, and queries over committed history do not consume it. `Pipeline log session` threads that log, durable bus state, and the backend session through the canonical `runTurn`. Every `Output` is published before the next backend emit; completed and terminal batches retain their settlement and publication order.

```mermaid
flowchart TB
  Producers["backend Output · notices · completion<br/>pre-reboot · refresh · CLI"] -->|"OBusPost"| Gateway["publishPure / commitShared<br/>one commitStamper transition"]
  Gateway -->|"BPost meta"| Shared["committed entries + graph index<br/>Stamper meta / SharedLog"]
  Gateway -->|"file arrangement"| Store["log.jsonl append"]
  Store -. "external writer wake + syncStamper" .-> Shared
  Shared -->|"arbitrary non-consuming queries"| Query["filter / readSince<br/>[BPost meta]"]
  Shared -->|"committed entries at follower pointer"| Tail["tailLog<br/>independent cursor"]
  Startup["startup · Step"] --> Tail
  Tail -->|"addressed Batch meta"| Prompt["entryPosts<br/>SeatAgent.commit"]
  Prompt -->|"prompt Text"| Claim
  Claim -->|"commit prompt"| Backend["BackendAgent<br/>K IO / pure"]
  Backend -->|"BackendEvent"| Convert

  subgraph Canonical["runTurn · canonical pipeline"]
    Claim["claimActiveBatch"]
    Convert["busConversion.emit"]
    Route{"Settlement"}
    Settle["settleBatch<br/>cursor + transaction"]
  end

  Convert -->|"Output<br/>publish before next emit"| PublishOutput["turnPublish"]
  PublishOutput --> Gateway
  PublishOutput -->|"next emit"| Backend
  Convert -->|"Settled"| Route
  Route -->|"Completed"| Complete["turnFinish<br/>SeatAgent.emit + refresh"]
  Route -->|"Ceiling / Exhausted"| Notice["terminalNotice"]
  Route -->|"retry / failure / unavailable"| Policy["Runtime outcome policy"]
  Claim -->|"refused / ambiguous"| Policy
  Complete -->|"AfterTurn + extra OBusPost"| Settle
  Notice -->|"notice before settlement"| Settle
  Notice -->|"OBusPost"| Gateway
  Settle -->|"Completed: publish extras"| PublishExtra["turnPublish"]
  Settle -->|"Terminal"| Checkpoint["checkpoint · Step"]
  PublishExtra --> Gateway
  PublishExtra --> After["settleCompleted · Step<br/>Flow + refresh request"]
  After --> Checkpoint
  Policy -->|"FreshSession retry"| Prompt
  Policy -->|"halt / continue"| Checkpoint
  Checkpoint -->|"RuntimeState + Continue"| Tail
  Checkpoint -->|"Halt"| Result["retire → SeatResult"]
  Result -->|"refresh request"| Supervise["refresh supervision"]
  Supervise -->|"BusState + RefreshState"| Startup
  Supervise -->|"handoff OBusPost · postLocal"| Gateway
```

Rendered copy: [runtime.svg](runtime.svg).

## Development

Run `fare gate --docspec` for build, ormolu, hlint, and doctests for
`free-agent`; linked local projects remain excluded from the doctest lane.

```bash
cabal build exe:free-agent exe:free-agent-axioma
cabal run free-agent-axioma -- all
```

`free-agent-axioma` pins the bus and seat behavior with executable witnesses. Experiment probes and measurement harnesses live outside this package in the surrounding workspace.

The restricted tool menu for agent seats is `fare`; exact command syntax is owned by `fare --help` and `fare <cmd> --help`.
