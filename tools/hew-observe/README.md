# hew-observe

Terminal observer for running Hew programs, and the engine behind it.

`hew_observe::engine` reads a program's profiler endpoint and joins actors,
supervisors, crashes, waits and trace events into one `System`. It has no
terminal code. The terminal interface draws that state.

## Views

![Actors view](docs/screenshots/actors.png)

| Key | View | Rows | Columns |
| --- | --- | --- | --- |
| `1` | Actors | supervision tree, or a flat list when sorted | state, handler, time in the turn, what the turn waits for, queue and its recent history, messages/s, mean turn, crashes |
| `2` | Waits | wait cycles, then each actor that others wait for with its waiters under it | state, handler, time in the turn, what it waits for, actors behind it |
| `3` | Events | trace events, newest first; `g` groups them by sender, receiver and handler | time, kind, from, to, handler |
| `4` | Node | cluster members and connections, then every runtime series | value |

`Enter` opens a row in place: mailbox limits and losses, turn totals, the chain
of waits, the actors waiting for it, crashes with their source positions, and
its latest events.

| Key | Action |
| --- | --- |
| `↑` `↓` `PgUp` `PgDn` `Home` `End` | move |
| `Enter` `→` `←` | open or close a row |
| `e` | events of the selected actor |
| `s` | change the sort |
| `/` | filter actors |
| `Space` | freeze and resume |
| `[` `]` | previous or next process |
| `r` | read now |
| `?` | keys |
| `q` | quit |

When the program ends, its last state stays on screen.

A program that the observer started has a fifth view, `5` Output, with its
standard output and error. The header shows its exit status, and an open crash
shows the source around it. Quitting ends the program.

A program writes its last state to the file that `HEW_OBSERVE_RECORD` names,
with its actors as they were before the end stopped or cancelled them:

```sh
HEW_OBSERVE_RECORD=last.json ./myapp
hew observe last.json
```

## Protocol contract

The authoritative v1 HTTP/JSON contract is
[`protocol/observe/v1/openapi.json`](../../protocol/observe/v1/openapi.json).
This client consumes the generated Rust models from `hew-observe-protocol`.
Swift and `bigint` TypeScript bindings are generated beside the
contract for native and web clients. Regenerate and verify all outputs with:

```sh
make observe-protocol-generate
make observe-protocol-check
```

## Usage

```sh
# Build a program, start it and follow it past its end
hew observe myapp.hew
hew observe myapp.hew -- --port 8080

# Start your Hew program with profiling enabled (auto unix-socket discovery)
hew run myapp.hew --profile

# In another terminal, attach the observer (auto-discovers on Unix)
hew observe

# Or target a specific TCP address
hew observe --addr localhost:6060
hew observe --addr https://profiler.example.com

# List all discovered profiler processes (Unix only)
hew observe --list

# If multiple profilers are running, pick one explicitly (Unix only)
hew observe --pid 12345

# Observe several processes in one pane (Unix only)
hew observe --pid 12345 --pid 23456
```

Repeat `--pid` (or use `--pid 12345,23456`) to watch several processes, and
press `[` and `]` to switch between them.

You can also run an already-compiled binary directly without `hew run`:

```sh
HEW_PPROF=auto ./myapp      # Unix: per-user socket, auto-discovered
HEW_PPROF=:6060 ./myapp     # TCP on port 6060
hew observe                 # or: hew observe --addr localhost:6060
```

## Part of the Hew compiler

This crate is an internal component of the [Hew](https://github.com/hew-lang/hew) compiler toolchain.

## Discovery order

On Unix, `hew observe` resolves the profiler socket directory in this order:

1. `$XDG_RUNTIME_DIR/hew-profilers/` (Linux, if `$XDG_RUNTIME_DIR` is set)
2. `$TMPDIR/hew-profilers-{uid}/` (macOS / BSD, if `$TMPDIR` is set)
3. `/tmp/hew-profilers-{uid}/` (fallback)

The Hew runtime writes a JSON descriptor (`{pid}.json`) to whichever
directory it chooses. `hew observe` reads from the first directory that
exists and is owned by your UID. Stale entries (processes that are no longer
alive) are pruned automatically on the next scan.

## Troubleshooting

**No profiler discovered at startup?**

The observer waits, scans the discovery directory every **3 seconds**, and
connects when a profiler appears.

Run `hew observe --list` to check what is currently visible.

Make sure the Hew program was started with profiling enabled:

```sh
hew run myapp.hew --profile
# or
HEW_PPROF=auto ./myapp
```

**"Multiple profilers running" error?**

Use `hew observe --list` to see all active profilers, then select the processes
to watch:

```sh
hew observe --list        # shows PID, program name, uptime, socket path
hew observe --pid 12345   # attach to that specific PID
hew observe --pid 12345 --pid 23456   # attach to both processes
```

**"No profiler found for PID …" error?**

The process may have exited or profiling may not be enabled. Check with
`hew observe --list` to see what is currently available.

**On non-Unix platforms (Windows)?**

Automatic discovery is not available. Use `--addr` to specify the profiler
address explicitly:

```sh
HEW_PPROF=:6060 myapp.exe
hew observe --addr localhost:6060
```
