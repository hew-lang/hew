# Browser runtime behaviour and limits

The browser compiler shares Hew's frontend and verified ownership SIR.
`@hew-lang/wasm` exports editor analysis and `compileToSandboxBytecode`;
`@hew-lang/sandbox-vm` executes the resulting v1 package.

The package carries the compiler's ownership transfers, cleanup edges,
checked operations, selected callables, actor protocols and suspension
points. The VM loader validates every declared operation before execution and
returns `sandbox_rejected` for capabilities outside the browser runtime.

## Executed language surfaces

The VM executes ordinary functions, closures, records, enums, machines,
collections and checked arithmetic. Resumable frames support actors,
supervisors, periodic handlers, links, monitors, tasks, scopes, deadlines,
select, generators and bounded in-memory pipes. Structural formatting follows the checked nested `Display`
selections and can suspend or fail through those callbacks.

Typed JSON, CBOR, YAML, TOML and MessagePack (plus untyped `json`/`yaml`/`toml`
parsing/stringifying and `std.encoding.markdown`) use the native Rust codec
engine through `@hew-lang/wasm`'s `executeCodec` export. The host supplies
that initialized export as the VM's `codecBridge` option. Codec plans, exact
integers, bytes and structured decode errors cross the bridge without a
second format implementation. In-process runtime counters and scrapes
(`std.observe`) also execute directly in the VM.

Authored resource close runs during normal cleanup and fault recovery.
Task results, generator captures and buffered pipe items retain their owned
cleanup obligations. Supervised roles follow replacement incarnations;
observing a failed call alone does not settle the run's crash debt.

`make sandbox-parity` compiles and executes the same source programs with the
native compiler and VM. Additional browser tests exercise concurrency,
recovery, cleanup and deterministic replay. The capability categories below
define the boundary for programs outside that corpus.

## Capability refusal

The loader returns `sandbox_rejected` with entries containing `category`,
`code`, `capability`, `message` and `span`. The message is intended for
developers; `capability` retains the operation identity for tooling.

| Category | Meaning | Examples |
| --- | --- | --- |
| `native_only` | The operation requires a native host capability. | Network sockets, process spawning, remote actor calls, un-scoped host filesystem I/O. |
| `not_implemented` | The browser executor lacks an implementation, or the host omitted a required browser capability. | Unimplemented stdlib families (`std.crypto.encrypt`, `std.crypto.sign`, `std.encoding.compress`, `std.log`, `std.metrics`, `std.random.gauss`, `std.bench`, `std.encoding.msgpack` JSON helpers), missing Wasm bridge, missing OPFS `directoryRoots`, or live-only operations under deterministic execution. |
| `invalid_package` | The package does not satisfy the supported bytecode contract. | Missing entry point, unknown schema or opcode. |

Unimplemented features are refused before the program prints output.
Compiler diagnostics, language panics, checked traps, VM failures and step
budget exhaustion have separate result statuses. A consumer may offer
explicit remote execution; it should not silently reroute failures.

The shipped standard library is embedded in the Wasm compiler from the same
sources as native Hew, including intrinsic provenance. Resolving an import
does not grant the browser its host capabilities.

## Deterministic execution

The VM schedules resumable frames on one JavaScript thread. The bytecode,
seed and recorded inputs reproduce the same scheduler choices. Native
thread interleavings and host scheduling fairness are outside that promise.

Sleep and deadline operations advance a virtual clock. Random APIs use the
run's seeded PRNG. Actor identifiers and scheduler resume tickets are
deterministic, and an actor's identity is its place in spawn order, as
natively. A step budget bounds execution, and an allocation budget bounds
the bytes a run may allocate for strings, collections and output, including
bytes it has since released. Neither represents native CPU time or
allocator usage.

Browser `isize` and `usize` use 64-bit semantics to match the native parity
reference, rather than wasm32 pointer width. Strings and owned byte arrays
retain their Hew value semantics.

Structural rendering of an `#[opaque]` handle (`f"{v:?}"` with no `Display`
override) prints `<Name@identity>` on both engines. Native uses the handle's
address; the VM assigns an identity to its own handle representation. Compare
the shape of this output across targets, not the identity value.

## Host differences

Standard input and output belong to the embedding application. Input is
consumed one line per `read_line` call and recorded for replay; end of input
returns `None`. Pipes connect in-memory producers and consumers,
without opening operating-system handles.

The native-to-VM parity harness runs on Linux. Windows currently skips that
Node-based harness; native and WASI checks are separate evidence.

`timestamp.now()` reads the replay clock's `current_ms` as Unix milliseconds.
That coordinate already includes `epoch_ms`; it is not added again. The default
clock starts at the Unix epoch, and hosts can supply the existing replay clock
to choose another coordinate. Clock acquisition has millisecond precision; stored
timestamps and timestamp arithmetic retain nanosecond precision. Native programs
read the operating system wall clock. Neither clock is a monotonic `instant`.


Calendar operations use the same UTC calendar engine on native and sandbox
hosts. Hosts supply the initialized `executeCalendar` export from
`@hew-lang/wasm` as `calendarBridge`. Decimal-string integer transport
preserves normalized Unix seconds and nanoseconds. Calendar results and owned
error messages follow the checked source record descriptors; formatting,
offset normalization, leap-second rejection and range errors share one engine.

Unicode scalar classification, scalar case mapping, and string case mapping /
trimming (`CharIs*`, `CharToUpper`, `CharToLower`, `CharToTitle`,
`StringToUppercase`, `StringToLowercase`, `StringTrim`) execute through
`unicodeBridge` (`charProperties`, `charToUpper`, `charToLower`, `charToTitle`,
`stringToUpper`, `stringToLower`, `stringTrim`), backed by the same Rust `char`
/ `str` implementations and pinned `finl_unicode` tables.

Additional Wasm host bridges supply exact native-parity engines for standard
library modules:

- `cryptoBridge` (`executeCrypto`) backs deterministic `std.crypto.hash`
  operations (`sha256`, `sha384`, `sha512`, `hmac_sha256`,
  `constant_time_eq`), `std.crypto.password.verify`, and
  `std.crypto.jwt.encode` / `decode_insecure` (using the typed
  `jwt.Algorithm` enum and structured `JwtError` / `PasswordError` details).
- `urlBridge` (`executeUrl`) backs `std.net.url` (surfacing structured
  `UrlError` parse/resolve reasons).
- `regexBridge` (`compileSandboxRegex`) backs `std.text.regex`.
- `globBridge` (`compileSandboxGlob`) backs `std.path.glob` (together with an
  OPFS `directoryRoots.read` handle).
- `protobufBridge` (`newSandboxProtobuf`) backs `std.encoding.protobuf`.
- `xmlBridge` (`parseSandboxXml`) backs `std.encoding.xml`.

### Scoped OPFS filesystem and live host capabilities

Scoped browser filesystem operations in `std.fs` and `std.path` (whole-file
read/write, existence/type queries, `mkdir_all`, `delete`, directory/file
handle traversal, and `glob` with structured `PathError` classification via
`hew_glob_error_kind`, plus OS errno formatting via `hew_errno_message`)
execute through host-supplied Origin Private File System
(OPFS) `FileSystemDirectoryHandle` roots (`directoryRoots.read` and
`directoryRoots.write`). Authority comes only from the embedding host, never
from arbitrary paths or a working directory. If the host omits the required
read or write root, the loader refuses the package with `not_implemented`
(`directoryRoots.read` / `directoryRoots.write`); non-OPFS host filesystem
operations (such as `FileRead` families, `append`, or raw path handles) remain
`native_only` or `not_implemented`.

Operations requiring real host entropy (`crypto.getRandomValues`) or wall clock
(`Date.now()`) — `std.crypto.hash.random_bytes`, `std.uuid.v4`, `std.uuid.v7`,
`std.crypto.password.hash` / `hash_custom`, and clock-checked
`std.crypto.jwt.decode` / `validate` — are refused under deterministic
execution (`not_implemented`) and execute when the host opts in with
`live: true` (alongside `cryptoBridge` for password and JWT operations).
Live results are not replayable in deterministic playground runs.

### WASI-passing stdlib families unimplemented in the browser VM

Several stdlib families pass the WASI target checker (`wasm32-wasip1`) but are
refused at browser VM load time as `not_implemented`: `std.crypto.encrypt`,
`std.crypto.sign`, `std.encoding.compress`, `std.encoding.msgpack` JSON
conversion helpers (`from_json` / `to_json`), `std.log`, `std.metrics`,
`std.random.gauss`, and `std.bench`.
