# Hew Standard Library

The Hew standard library provides core types, data structures, networking, encoding, and utilities.

This file is the canonical index of shipped stdlib modules in this repository. Module links below go to the public `.hew` surface that Hew programs import.

For a released SDK, consult the library index at its corresponding
[release tag](https://github.com/hew-lang/hew/releases). This index describes
`main`.

For the curated language-only playground snippets, start with [`../examples/playground/manifest.json`](../examples/playground/manifest.json) and [`../examples/README.md`](../examples/README.md). Use this README when you need the canonical index of shipped `std.*` modules.

## Builtins — auto-imported, plain function calls

`println`, `print`, `sleep`, `exit`, and `panic` are **ordinary function calls** auto-imported into every Hew file — no `!` suffix, no special syntax.

```hew
fn main() {
    print("count: ");
    println(42);
}
```

All other standard library modules require an explicit import at the top of the file:

```hew,no_run
import std.fs;
import std.encoding.value;

fn main() {
    let raw = fs.read("data.json").expect("read succeeds");
    let document = value.parse(raw, .Json).expect("parse succeeds");
    println(document.stringify(.Yaml).expect("encode succeeds"));
}
```

## Calls, tasks, and cleanup

Calls wait for their results, including actor handlers returning unit. Use
`fork` to start concurrent work; `await` takes `Task<T>` or `Vec<Task<T>>` and
returns `T` or `Vec<T>`. Pipe calls wait directly, and streams are drained
with ordinary `for` loops.

A `scope` produces its body value after child tasks and cleanup finish.
`scope within duration { ... } handle failure { ... }` provides deadline
recovery. Ordinary application `Err` values stay values; structured faults
and cancellation govern scope failure.

Actor `stop(actor)` requests a cooperative stop; `stopped(actor)` waits for
terminal cleanup. `mailbox` is the submission view and
`policy` selects completion-call admission. Supervisor lifecycle forms and
typed request recovery in `ActorError` follow the contracts in
[builtins](builtins.hew).

Resource cleanup uses `close(consume self)` returning unit, automatically at
scope exit or explicitly for early release. Handle any separate fallible
finish or flush operation first, where the type provides one. Explicit
`exit(code)` skips cleanup. Returning from `main` lets the actors finish their
work, then stops them in order; `shutdown` requests the same stop with an
optional deadline and status.

Unbounded generic `Vec<T>` indexing and iteration borrow elements. Use
`into_iter()` for owned items; the current implementation may still clone
cloneable elements. Iterator adapters consume the iterator they wrap.

## Quick wayfinding

- **CLI, files, and OS** — [`std.cli`](cli.hew), [`std.io`](io.hew), [`std.fs`](fs.hew), [`std.path`](path.hew), [`std.os`](os.hew), [`std.process`](process.hew)
- **Collections and scans** — [`std.vec`](vec.hew), [`std.arena`](arena.hew), [`std.deque`](deque.hew), [`std.iter`](iter.hew), [`std.sort`](sort/sort.hew)
- **Deferred values** — [`std.lazy`](lazy.hew): single-owner initialization on first demand, with independent value reads
- **Keyed memoization** — [`std.cache`](cache.hew): independent cached values, renewable TTL and bounded FIFO or LRU eviction, with explicit fallible loaders
- **Streams and coordination** — [`std.stream`](stream.hew), [`std.semaphore`](semaphore.hew), [`std.concurrency`](concurrency.hew), [`std.concurrency.lifecycle`](concurrency/lifecycle.hew)
- **Concurrent iteration** — [`std.pipeline`](pipeline/pipeline.hew): bounded prefetch and parallel mapping with input or completion order
- **Work across nodes** — [`std.work`](work.hew): map a source on this node and on every enrolled node that joins to help
- **Data formats and wire protocols** — [`std.encoding.json`](encoding/json/json.hew), [`std.encoding.yaml`](encoding/yaml/yaml.hew), [`std.encoding.toml`](encoding/toml/toml.hew), [`std.encoding.value`](encoding/value/value.hew), [`std.encoding.csv`](encoding/csv/csv.hew), [`std.encoding.xml`](encoding/xml/xml.hew)
- **Networking** — [`std.net`](net/net.hew), [`std.net.http.server`](net/http/server.hew), [`std.net.dns`](net/dns/dns.hew), [`std.net.tls`](net/tls/tls.hew), [`std.net.quic`](net/quic/quic.hew), [`std.net.url`](net/url/url.hew)
- **Perf and observability** — [`std.bench`](bench/bench.hew), [`std.observe`](observe.hew)

## Common tasks

| Task                                            | Call                                                                                        | Module                                    |
| ----------------------------------------------- | ------------------------------------------------------------------------------------------- | ----------------------------------------- |
| Hash a file                                     | `hash.digest(fs.read_bytes(path)?)`                                                         | `std.crypto.hash`, `std.fs`               |
| Authenticate a message                          | `hash.hmac(key, data)`                                                                      | `std.crypto.hash`                         |
| Compare a secret, token or MAC                  | `hash.constant_time_eq(a, b)`                                                               | `std.crypto.hash`                         |
| Generate secret bytes                           | `hash.random_bytes(n)`                                                                      | `std.crypto.hash`                         |
| Test an address for loopback or a private range | `ipnet.is_loopback(addr)`, `ipnet.is_private(addr)`                                         | `std.net.ipnet`                           |
| Replace a file so readers never see half of it  | `fs.write_atomic(path, data)`                                                               | `std.fs`                                  |
| Keep a secret file private                      | `fs.create_new(path, data)`, `fs.read_private(path, limit)`, `fs.mkdir(path, .Some(0o700))` | `std.fs`                                  |
| Check a path's owner, mode or link              | `fs.metadata(path, follow_links: false)`, `fs.current_owner()`                              | `std.fs`                                  |
| Let one process own some state                  | `fs.try_lock(path)`                                                                         | `std.fs`                                  |
| Free space on a volume                          | `fs.space(path)`                                                                            | `std.fs`                                  |
| Join or extend byte buffers                     | `a + b`, `buf.append(more)`                                                                 | built-in `bytes`                          |
| Encode bytes as text                            | `hex.encode(data)`, `base64.encode(data)`                                                   | `std.encoding.hex`, `std.encoding.base64` |

`ipnet` reads literal addresses: `ipnet.is_loopback("::1")` is true, while a
host name such as `localhost` is false until resolved with `std.net.dns`.

```hew,no_run
import std.crypto.hash;
import std.encoding.hex;
import std.fs;

fn digest(path: string) -> string fails fs.IoError {
    hex.encode(hash.digest(fs.read_bytes(path)?))
}

fn main() {
    let expected = "9f86d081884c7d659a2feaa0c55ad015a3bf4f1b2b0b822cd15d6c15b0f00a08";
    match digest("release.tar.gz") {
        .Ok(actual) => println(hash.constant_time_eq(actual.to_bytes(), expected.to_bytes())),
        .Err(error) => println(f"cannot read: {error}"),
    }
}
```

## Command-line applications

[`std.cli`](cli.hew) parses supplied `Vec<string>` arguments without reading
process state. A command schema defines flags, typed integer or choice options,
child commands and help. `Command.parse` returns `Outcome.Help` or parsed
command levels in a `Result`; it never prints or exits.

Pass arguments after the executable name. Options before a child command belong
to the parent; subsequent options belong to the child. Single-value options
reject duplicates; declare `.repeated()` to retain values in input order.
`cli.required("INPUT", help)` and `cli.optional("OUTPUT", help)` declare
positional arguments by name: a missing one is refused, and help lists both.
Read them with `matches.required("INPUT")` and `matches.value("OUTPUT")`.
A leaf command's `.positionals("FILE")` accepts any number more, and `--`
preserves every subsequent argument literally, including leading dashes.

See [`cli_argparse.hew`](../examples/cli_argparse.hew) for an application using
`std.os.args()`, generated help, subcommands and error handling.

## Shipped module index

Every shipped module under `std/` should appear here.

### Core and formatting

| Module                     | Import            | Use for                                             |
| -------------------------- | ----------------- | --------------------------------------------------- |
| [`builtins`](builtins.hew) | _(auto-imported)_ | `println`, `print`, `sleep`, `exit`, and `panic`    |
| [`string`](string.hew)     | `std.string`      | String conversion and manipulation utilities        |
| [`fmt`](fmt/fmt.hew)       | `std.fmt`         | Number formatting, padding, and repetition helpers  |
| [`option`](option.hew)     | `std.option`      | Helper functions for common `Option<T>` patterns    |
| [`result`](result.hew)     | `std.result`      | Helper functions for common `Result<T, E>` patterns |
| [`math`](math/math.hew)    | `std.math`        | Integer helpers, float ops, and common constants    |
| [`failure`](failure.hew)   | `std.failure`     | Crash-hook payloads and lifecycle failure actions   |

### Files, OS, and processes

| Module                      | Import           | Use for                                               |
| --------------------------- | ---------------- | ----------------------------------------------------- |
| [`cli`](cli.hew)            | `std.cli`        | Flags, typed options, subcommands and generated help  |
| [`io`](io.hew)              | `std.io`         | stdin, stdout, and stderr helpers                     |
| [`scanner`](io/scanner.hew) | `std.io.scanner` | Line and word scanning over strings, stdin, and files |
| [`fs`](fs.hew)              | `std.fs`         | File system operations and atomic writes              |
| [`path`](path.hew)          | `std.path`       | File path and glob utilities                          |
| [`os`](os.hew)              | `std.os`         | Operating system interfaces                           |
| [`process`](process.hew)    | `std.process`    | Commands, bounded output capture and piped stdio      |

### Collections, iteration, and concurrency

| Module                                   | Import                      | Use for                                                                  |
| ---------------------------------------- | --------------------------- | ------------------------------------------------------------------------ |
| [`vec`](vec.hew)                         | `std.vec`                   | Utility helpers for `Vec<T>`                                             |
| [`arena`](arena.hew)                     | `std.arena`                 | Single-owner generational slotmap with stable value keys                 |
| [`deque`](deque.hew)                     | `std.deque`                 | Double-ended queue operations                                            |
| [`iter`](iter.hew)                       | `std.iter`                  | `map`, `filter`, `fold` and the other methods of every iterator          |
| [`sort`](sort/sort.hew)                  | `std.sort`                  | Sorting and reversing vector helpers                                     |
| [`stream`](stream.hew)                   | `std.stream`                | The one pipe family: `Stream<T>`/`Sink<T>` over pipes, files and sockets |
| [`pipeline`](pipeline/pipeline.hew)      | `std.pipeline`              | Bounded prefetch and parallel map over owned iterators                   |
| [`work`](work.hew)                       | `std.work`                  | Parallel map shared with helper nodes that join while it runs            |
| [`semaphore`](semaphore.hew)             | `std.semaphore`             | Counting semaphore for concurrency control                               |
| [`concurrency`](concurrency.hew)         | `std.concurrency`           | Structured waits over sendable operations                                |
| [`lifecycle`](concurrency/lifecycle.hew) | `std.concurrency.lifecycle` | Generic resource-service lifecycle state machine                         |
| [`link_monitor`](link_monitor.hew)       | `std.link_monitor`          | Actor monitor handles and partition policies                             |
| [`toggle`](machines/toggle.hew)          | `std.machines.toggle`       | Minimal reusable two-state machine                                       |

### Encoding and wire formats

| Module                                       | Import                  | Use for                                 |
| -------------------------------------------- | ----------------------- | --------------------------------------- |
| [`base64`](encoding/base64/base64.hew)       | `std.encoding.base64`   | Base64 encoding and decoding            |
| [`binary`](encoding/binary/binary.hew)       | `std.encoding.binary`   | Checked fixed-width integers and floats |
| [`compress`](encoding/compress/compress.hew) | `std.encoding.compress` | Compression and decompression           |
| [`csv`](encoding/csv/csv.hew)                | `std.encoding.csv`      | CSV parsing                             |
| [`hex`](encoding/hex/hex.hew)                | `std.encoding.hex`      | Hexadecimal encoding and decoding       |
| [`json`](encoding/json/json.hew)             | `std.encoding.json`     | Typed JSON encoding and decoding        |
| [`markdown`](encoding/markdown/markdown.hew) | `std.encoding.markdown` | Markdown to HTML conversion             |
| [`msgpack`](encoding/msgpack/msgpack.hew)    | `std.encoding.msgpack`  | MessagePack serialization               |
| [`protobuf`](encoding/protobuf/protobuf.hew) | `std.encoding.protobuf` | Protocol Buffers message construction   |
| [`toml`](encoding/toml/toml.hew)             | `std.encoding.toml`     | Typed TOML encoding and decoding        |
| [`value`](encoding/value/value.hew)          | `std.encoding.value`    | JSON, YAML and TOML of any shape        |
| [`xml`](encoding/xml/xml.hew)                | `std.encoding.xml`      | XML parsing and manipulation            |
| [`yaml`](encoding/yaml/yaml.hew)             | `std.encoding.yaml`     | Typed YAML encoding and decoding        |

### Crypto

| Module                                     | Import                | Use for                                                 |
| ------------------------------------------ | --------------------- | ------------------------------------------------------- |
| [`hash`](crypto/hash/hash.hew)             | `std.crypto.hash`     | SHA-2, HMAC, secure random bytes, constant-time compare |
| [`encrypt`](crypto/encrypt/encrypt.hew)    | `std.crypto.encrypt`  | Symmetric encryption and decryption                     |
| [`jwt`](crypto/jwt/jwt.hew)                | `std.crypto.jwt`      | JSON Web Token encoding and validation                  |
| [`password`](crypto/password/password.hew) | `std.crypto.password` | Password hashing and verification                       |
| [`sign`](crypto/sign/sign.hew)             | `std.crypto.sign`     | Signatures: ML-DSA-65 with Ed25519, or Ed25519          |

### Networking

| Module                                     | Import                | Use for                                                          |
| ------------------------------------------ | --------------------- | ---------------------------------------------------------------- |
| [`net`](net/net.hew)                       | `std.net`             | TCP listeners and connections                                    |
| [`dns`](net/dns/dns.hew)                   | `std.net.dns`         | DNS hostname resolution                                          |
| [`server`](net/http/server.hew)            | `std.net.http.server` | HTTP server and request/response handling                        |
| [`router`](net/http/router/router.hew)     | `std.net.http.router` | Typed method/path routing and fallible path-parameter extraction |
| [`codec`](net/http/codec/codec.hew)        | `std.net.http.codec`  | Pure HTTP/1.1 request and response encoding and parsing          |
| [`client`](net/http/client.hew)            | `std.net.http.client` | Outbound HTTP request helpers (`request`, `get`, `post`)         |
| [`ipnet`](net/ipnet/ipnet.hew)             | `std.net.ipnet`       | IP address checks (loopback, private) and CIDR utilities         |
| [`mime`](net/mime/mime.hew)                | `std.net.mime`        | MIME type detection                                              |
| [`quic`](net/quic/quic.hew)                | `std.net.quic`        | QUIC transport for internode messaging                           |
| [`smtp`](net/smtp/smtp.hew)                | `std.net.smtp`        | SMTP client for sending email                                    |
| [`tls`](net/tls/tls.hew)                   | `std.net.tls`         | TLS client connections with deadlines and trust                  |
| [`url`](net/url/url.hew)                   | `std.net.url`         | URL parsing                                                      |
| [`websocket`](net/websocket/websocket.hew) | `std.net.websocket`   | WebSocket text and binary messages, WSS and subprotocols         |

### Text, time, and utilities

| Module                                   | Import              | Use for                                          |
| ---------------------------------------- | ------------------- | ------------------------------------------------ |
| [`regex`](text/regex/regex.hew)          | `std.text.regex`    | Regular expression matching                      |
| [`semver`](text/semver/semver.hew)       | `std.text.semver`   | Semantic version parsing and comparison          |
| [`template`](text/template/template.hew) | `std.text.template` | Go-style text template parsing and rendering     |
| [`datetime`](time/datetime/datetime.hew) | `std.time.datetime` | Date and time operations                         |
| [`cron`](time/cron/cron.hew)             | `std.time.cron`     | Cron expression parsing and scheduling           |
| [`log`](log/log.hew)                     | `std.log`           | Structured logging                               |
| [`uuid`](uuid/uuid.hew)                  | `std.uuid`          | UUID generation and validation                   |
| [`random`](random/random.hew)            | `std.random`        | Seedable random numbers, shuffling, and sampling |

### Testing and benchmarking

| Module                           | Import        | Use for                                                              |
| -------------------------------- | ------------- | -------------------------------------------------------------------- |
| [`bench`](bench/bench.hew)       | `std.bench`   | Benchmark harness for measuring function performance                 |
| [`observe`](observe.hew)         | `std.observe` | Runtime-owned observability reads, series discovery, and scrape text |
| [`metrics`](metrics/metrics.hew) | `std.metrics` | Application counters, gauges, and histograms                         |

## Architecture

Each stdlib module includes:

- **`.hew` surface** -- Declares the public API (types, traits, functions) that Hew programs import, including Hew-native wrappers that can lift raw native status codes/messages into `Result` and enum surfaces like `IoError`
- **Native implementation** (when needed) -- `#[no_mangle] pub extern "C" fn` symbols in the [`hew-std`](../runtime/hew-std/) crate (or in [`hew-runtime`](../runtime/hew-runtime/) for runtime-owned services), declared by the module's `extern` blocks

Implementation strategy varies by module:

- Some modules are implemented entirely in Hew
- Some modules, such as `std.math` and `std.mem`, expose a Hew surface that the compiler lowers directly to intrinsics
- Modules that need native capabilities call into `hew-std` or `hew-runtime`

The compiler resolves `import std.*` paths against the `HEW_STD` directory. The native symbols ship in one archive, `libhew.a` (built by [`hew-native`](../runtime/hew-native/) from `hew-runtime` and `hew-std`), which every native program links.
