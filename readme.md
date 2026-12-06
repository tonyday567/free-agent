# free-agent

free-agent is a small Haskell runtime for named agents that coordinate through an append-only bus.

A bus is a directory with a `log.jsonl` file. Every line is a stamped JSON post with `from`, `to`, `edge`, and `post` fields. A participant, called a seat, subscribes to one or more names and keeps a cursor file `.cursor-NAME` holding the next post id to process. Replies are appended as new posts; the log is the shared state.

Status: active development. The package version is 0.1.0.0 with unreleased post-0.1.0.0 changes; GHC 9.10.1, 9.12.2, and 9.14.1 are in the tested range. The bus CLI and hosted seats are in live use, but command shapes and library APIs may still move.

## Quick start

Build the CLI and the oracle executable:

```bash
cabal build free-agent free-agent-axioma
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
free-agent bus attach [-r|--root ROOT] NAME
free-agent bus detach [-r|--root ROOT] NAME
free-agent bus retire [-r|--root ROOT] NAME
free-agent bus cursor get [-r|--root ROOT] NAME
free-agent bus cursor set [-r|--root ROOT] NAME ID
free-agent bus status [-r|--root ROOT] [--depth 0|1|2]
```

Regenerated from `free-agent bus --help`; the help text is the source of truth.

Useful entry points:

- `post` submits flag posts with optional edge ancestry; JSON posts carry the caller's edge ancestry. Content comes from `--post` or is piped on stdin.
- `read` prints posts addressed to the named seats, a thread, or everything at and after a cursor.
- `inbox` prints unread posts addressed to NAME; `--mark-read` advances `.cursor-NAME` to the last printed id.
- `watch` follows addressed posts as they arrive.
- `attach` / `detach` record or remove NAME's attached-human marker — evidence only; no delivery or status path changes.
- `retire` writes NAME's independent `.retired-NAME` marker: the seat joins the black retired circle, its pid, cursor, log and transcripts stay as evidence, and no process is signalled. Starting the seat clears the marker.
- `cursor get` and `cursor set` inspect or repair a seat's resume position.
- `status` probes each `.pid-NAME` without saving a heartbeat and reads circle membership, directed unread mail, and last posts. The circles are 🟣 live, 🔴 crashed, ⚫ retired, ⚪ non-fab. Retirement takes precedence over liveness. Depth 0 prints the census, depth 1 adds rows, depth 2 adds pid, retirement, cursor, and log evidence.

## Delivery and publication

Active Backend seats append every output immediately as an unaddressed, unthreaded post: they infer neither recipients nor ancestry from the input, even when the prose contains an address. Addressed publication requires an explicit send act through `free-agent bus post`; that act chooses its own audience and any `--edge` ancestry. Post text is payload only: no word in it changes delivery, ordering, readiness, or liveness, and a bare glyph on the first line controls nothing. A seat stops on its typed after-turn result or its delivery budget.

Each executable seat has a finite `--delivery-budget N` (default 1000000). Exhaustion stands the loop down without invoking the backend or advancing the causing cursor.

```text
free-agent -r ROOT --name NAME [--backend hermes|kimi|gateway] [--delivery-budget N]
free-agent dsh -r ROOT --name NAME --dsh-patch PATCH.yml [--dsh-model-patch MODEL.yml] [--delivery-budget N]
free-agent dsh-acp -r ROOT --name NAME --dsh-patch PATCH.yml --dsh-home DIR --workspace DIR [--dsh-model-patch MODEL.yml] [--delivery-budget N]
free-agent llm -r ROOT --name NAME [--base-url URL] [--key-env NAME] [--delivery-budget N]
free-agent acp -r ROOT --name NAME [--acp-cmd CMD] [--delivery-budget N]
free-agent cmd -r ROOT --name NAME --cmd CMD [ARG...] [--delivery-budget N]
```

`llm` uses `directHttpBackend`, `gateway` targets a Hermes api_server, `acp` speaks JSON-RPC to a persistent child such as `kimi acp`, and `cmd` treats an external command as the seat. `dsh-acp` keeps one persistent dsh session behind the Backend boundary, pins its workspace and `DSH_HOME` independently of the bus root, and presents its name frame only on a fresh session.

Seat operations use the installed command help: `free-agent --help`, `free-agent refresh --help`, and `free-agent bus status --help`.

Refresh is live protocol state in `ROOT/refresh.json`, not launch configuration. Ordinary Hermes seats and the manual `free-agent refresh` entry run the same routine: after each completed turn, the seat rereads its resolved policy and, when over its limit, settles and publishes the turn, optionally asks the old session for a note, applies restart cadence, archives the session, and starts fresh. A missing file or null resolved limit disables refresh and skips the usage export.

```json
{
  "tokens": 300000,
  "prompts": "code",
  "agents": {
    "chisel": {"tokens": 200000},
    "coder": {"tokens": null},
    "max": {"prompts": {"pre_reboot": "Leave a reboot note", "post_reboot": null}}
  }
}
```

Top-level `tokens` and `prompts` apply to every agent; an agent entry overrides either. The limit is inclusive and measured from latest-prompt tokens. `"code"` selects the standard note-taking and fresh-start prompts, `"none"` selects neither, and an object chooses `pre_reboot` and `post_reboot` independently. A captured note and its archive facts follow the post-reboot instructions into the fresh session; with no prompts, refresh adds no startup content. JSON edits take effect without restarting the process. Requests and notes are protocol values; there are no `.refresh-*` files, private child exit code, or handoff files. Bus cursors, transactions, active-batch markers, transcripts, pids, and retirement markers retain their durable roles.

## Library

The package sits above circuits and owns the bus file format, delivery and response settlement, cursors, pid-backed liveness, host constructors, and the common seat loop. It is coordination plumbing, not a model-quality layer: memory, tools, and prompt context belong to the host harness.

Main modules:

- `FreeAgent.Protocol.Bus` — append-only JSONL bus, file locking, cursors, and the in-process bus image.
- `FreeAgent.Cli.Bus` — the `free-agent bus` command surface and thread grouping.
- `FreeAgent.Protocol.BusFile` — file cursors and the fsnotify tail loop.
- `FreeAgent.Protocol.Heartbeat` — pid records, live process probes, and independent retirement markers.
- `FreeAgent.Backend.Cli` — CLI invocation recipes, outcome classifiers, scrubbing, and transcript encoding.
- `FreeAgent.Protocol.Runtime` — the live Backend seat loop: active-batch recovery, publication, transactions, cursors, pid and retirement records, transcripts, stand-down, and refresh interpretation.
- `FreeAgent.Protocol.Refresh` — live JSON policy, composable usage observation and typed refresh requests, plus session preservation for an accepted request.
- `FreeAgent.Agent` — circuit bodies and pure meetings.

## Development

Run `fare gate --docspec` for build, ormolu, hlint, and doctests for
`free-agent`; linked local projects remain excluded from the doctest lane.

```bash
cabal build free-agent free-agent-axioma
cabal run free-agent-axioma -- all
```

`free-agent-axioma` pins the bus and seat behavior with executable witnesses. Experiment probes and measurement harnesses live outside this package in the surrounding workspace.

The restricted tool menu for agent seats is `fare`; exact command syntax is owned by `fare --help` and `fare <cmd> --help`.
