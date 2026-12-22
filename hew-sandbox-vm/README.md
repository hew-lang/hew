# Hew Sandbox VM

`@hew-lang/sandbox-vm` executes verified ownership SIR packages compiled by
`@hew-lang/wasm`. It consumes the shared compiler's decisions for value moves,
borrows, cleanup, checked failures, actor protocols and suspension edges.

Actors, tasks and pipes use resumable frames on a deterministic scheduler.
Timers advance virtual time. Hosts can supply real origin-private filesystem
(OPFS) directory handles; network and ambient filesystem operations are refused
before execution. Other missing operations are reported separately as
`not_implemented`. The loader is the capability admission authority.

## Browser API

```js
import { compileToSandboxBytecode } from "@hew-lang/wasm";
import { runBytecode } from "@hew-lang/sandbox-vm";

const { diagnostics, bytecode } = JSON.parse(compileToSandboxBytecode(source));
if (bytecode) {
  const trace = await runBytecode(bytecode, {
    replay: { step_budget: 100000 },
  });
}
```

Initialize the Wasm compiler using its generated default export before calling
it. `runProgram(source, stdin)` is also available for existing page bridges;
install `globalThis.compileToSandboxBytecode` first. Both entrypoints return a Promise. The page result includes
`stdout`, `stderr`, `exit_code`, `diagnostics`, `status`, `runtime_failures`, `sandbox_rejections`,
`compiler_version` and `hew_version`.

For a result that needs fresh randomness or the current time, opt into a
live run. For example, this runs a Hew program that calls `uuid.v7()`.

```js
import * as compiler from "@hew-lang/wasm";
import { bridgesFromWasmModule, runForResult } from "@hew-lang/sandbox-vm";

await compiler.default();
const source = "import std.uuid; fn main() { println(uuid.v7()); }";
const { bytecode } = JSON.parse(compiler.compileToSandboxBytecode(source));
const result = await runForResult(bytecode, {
  ...bridgesFromWasmModule(compiler),
  live: true,
});
console.log(result.final_state.stdout.join(""));
```

A live run reads the host wall clock. Timers still use the virtual scheduler.
Web Crypto supplies random bytes, UUID randomness and fresh password salts.
The VM returns the program's output with `replay.replayable` set to `false`.
It records no execution history or entropy draws. Keep secrets out of program
output. Replays, generators and the deterministic driver refuse live mode.

The authentication bridge shares JWT and Argon2id operations with native Hew
and WASI. JWT verification needs the live clock. Browser password operations
allow up to 64 MiB, ten passes and four lanes per call.

To grant filesystem authority, pass only the directories the program needs:

```js
const trace = await runBytecode(bytecode, {
  directoryRoots: { read: inputDirectory, write: outputDirectory },
  signal: controller.signal,
});
```

Both roots are optional and default to no authority. The handles must belong to
this origin's OPFS; external picker-backed handles are refused because their
symlink confinement is not standardized. Relative paths in `fs.open_read`,
`fs.read` and `fs.read_bytes` start at the read root. `fs.open_write`, `fs.write`
and `fs.write_bytes` use the write root. Opening the same name for input and
output can refer to two different files. `fs.open_read_dir(".")` and
`fs.open_write_dir(".")` acquire the supplied roots. Relative traversal stays
beneath the current directory owner, including after narrowing with `subdir`.
Children remain usable after closing a parent. `stream.open` reads up to
4096 bytes at a time from the read root, yielding `Ok(bytes)` items. A failed
read yields a final `Err(fs.IoError)` before EOF. A cancelled receive or losing
selection leaves the next chunk available. `fs.mkdir_all` and `fs.delete`
use the write root. File deletion requires a host with handle removal.
Path metadata and `path.glob` use the read root. Supply the Wasm module's
`compileSandboxGlob` as `globBridge` for matching directory entries.
Each `file.write` publishes its bytes before it returns, even while the
file owner remains open.

`AbortSignal` requests cancellation through the source's authored cleanup edges.
Filesystem acquisition publishes its owner before observing cancellation, as on
native hosts. An in-progress file operation drains or aborts its browser writer
before cancellation releases its inputs. Pure execution retains the deterministic
virtual scheduler and runs until a host wait or completion. Pass the same options
as the fourth argument to `runProgram(source, stdin, files, options)`; signals are
for direct calls rather than worker message payloads.

A `sandbox_rejected` result includes rejection entries with `category`, `code`,
`capability`, `message` and `span`. Categories are `native_only`,
`not_implemented` and `invalid_package`. Compiler errors, language panics,
checked traps, VM failures and exhausted budgets have distinct statuses. A run may
execute 1,000,000 steps and allocate 512 MiB for strings, collections and output by
default; `stepBudget` and `allocationBudget` change those limits.
Consumers can offer explicit remote execution for native capabilities.

## Crash details

Actor callers and crash hooks receive the same originating `CrashInfo`, with
owned kind, trap, message, site and trace fields. The VM captures up to 48 real
Hew activations before unwind and folds consecutive identical functions into
`StackFrame.repeat`. Distinct instruction sites remain separate. Diagnostic
messages are bounded to 4096 UTF-8 bytes, including an explicit ` [truncated]`
suffix when needed; oversized function names are omitted. Capture is always enabled; there is no VM trace-control
option. Frames describe the failing execution rather than its observer.

When the compiler can identify the source, `CrashInfo.site` names the failing
instruction and `StackFrame.site` names the function declaration. Both use
one-based lines and Unicode scalar columns. A missing location is `None`.
A failure outside an executing Hew activation has no trace.

When an actor has limited space, it drops the trace first, then the source
site and finally the message. The original kind and trap survive.

## Validation

From the repository root:

```sh
make npm-packages
make sandbox-parity
make sandbox-fixtures-record
make sandbox-fixtures-check
```

The [package contract](bytecode/package-v1.md) describes the SIR projection.
Source fixtures are compiled by the public compiler and executed to record
deterministic traces. Tests also compare executable sources with native Hew.

With `hew-wasm/pkg` and `hew-sandbox-vm/dist` built, serve the repository on
localhost and open `hew-sandbox-vm/test/browser/directory-handles.html` to run the
real browser filesystem controls. They compile the shared acceptance programs,
read expectations from their TOML manifests and exercise split read and write
roots, streams, cancellation and cleanup in a temporary OPFS directory.
The page accepts a `compiler` module URL query parameter to reuse another
built compiler package.

`RunOptions.argv` supplies process arguments, including the executable name at
index zero. It defaults to `["main.hew"]` and is copied for each run. For example,
`runBytecode(bytecode, { argv: ["greet", "--", "Zoë", ""] })` supplies those exact
strings to `std.os.args()`. The VM never reads Node or browser process arguments.

Give a program its own environment with
`runBytecode(bytecode, { env: { HOME: "/guest", MODE: "preview" } })`.
Each run copies the supplied variables and starts with an empty environment
if you omit them. Changes are visible to tasks in that run only. The VM
uses `/` as its working directory. Directory names confer no file access.

Typed serialization executes the shared Rust codecs in `@hew-lang/wasm`.
Pass its initialized `executeCodec` export as `runBytecode`'s `codecBridge`
option. The Node test host loads that package automatically; in a source
checkout, run `make wasm` to build `hew-wasm/pkg` first. An explicit
`HEW_WASM_MODULE` module URL can select another build of the same package.

The VM runs on a deterministic scheduler. `std.testing.seed()` returns the
replay seed under either scheduling policy. `std.testing.settle()` runs
ready work and timers due now, leaving later timers for the next wait.

When the host supplies `HEW_GENERATE_POLICY` in the initial environment,
the generator clock stays at zero. A future timer cannot wake a sleeping
actor. Argument zero reads `hew generate` and browser directory grants
are unavailable for that run, as on WASI without a native path policy.

JSON, TOML and YAML values use this same bridge for parsing and formatting.
Their ordinary value operations execute in the VM, including independent copies,
checked access, mutation and cleanup. The bridge preserves full-width JSON
integers, YAML mapping keys and tags, and TOML datetimes using the native engines.

`std.encoding.markdown` renders through the codec bridge. Both rendering
modes return strings. The safe mode uses the same HTML and link policy as
native Hew.

For `std.encoding.protobuf`, pass the compiler’s `newSandboxProtobuf`
export as `protobufBridge` or use `bridgesFromWasmModule`. Messages preserve
signed 64-bit values and distinguish an empty string from a missing field.

For `std.encoding.xml`, pass the compiler’s `parseSandboxXml` export as
`xmlBridge` or use `bridgesFromWasmModule`. Each child stays usable after
its parent closes. The VM releases any remaining nodes when a run ends,
even if it reaches its instruction limit.

Regex match arms and `std.text.regex` use the same Rust regex engine as native
Hew. Pass the initialized compiler’s `compileSandboxRegex` export as
`regexBridge` or use `bridgesFromWasmModule` to extract it.

UTC calendar operations also require the initialized `executeCalendar`
export as `calendarBridge`. Both hosts use the shared UTC calendar engine.
The bridge preserves integer seconds and nanoseconds exactly.

Unicode scalar classification, case-mapping and string case/trim operations
(`char.is_*`, `char.to_upper`, `char.to_lower`, `char.to_title`,
`string.to_upper`, `string.to_lower`, `string.trim`) execute against the same
Rust `char`/`str` + `finl_unicode` tables via `unicodeBridge` (`{
charProperties, charToUpper, charToLower, charToTitle, stringToUpper,
stringToLower, stringTrim }`).

Cryptographic digests, HMAC-SHA256, and constant-time equality in
`std.crypto.hash` execute via `executeCrypto` (`cryptoBridge`), while
`random_bytes` stays refused under deterministic execution. Parsed URL
operations in `std.net.url` execute via `executeUrl` (`urlBridge`).
