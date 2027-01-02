# Hew Standard Library Specification

**Status:** normative, and versioned with the Hew release that ships it. For a
released compiler, read this file at that release's tag, such as
`https://github.com/hew-lang/hew/blob/vX.Y.Z/docs/specs/HEW-STD-SPEC.md`.

This document specifies the modules under `std/`: their conventions, their
types and the behaviour a program can rely on. The [language
specification](HEW-SPEC-2026.md) defines the core language, including the
prelude, `Option`, `Result`, literals, indexing and the `Stream<T>` and
`Sink<T>` types; "language spec §N" below refers to it. Nodes, publication and
membership are in the [cluster mesh specification](HEW-DIST-SPEC.md).
`hew doc std/` generates the reference page of every module.

## 1. Modules

The library is Hew source under `std/`, imported by module path
(`import std.math;`, `import std.fs;`). There is no user-visible
`core`/`alloc`/`std` tier split.

The surface of these modules is normative:

- Core types and builtins: `Option<T>`, `Result<T, E>`, `Vec<T>`, `string`,
  `HashMap<string, V>`, `print`, `println`, `panic`.
- Concurrency: `Task<T>`, `Stream<T>`, `Sink<T>`, `ScopeFailure`, actor
  completion and submission envelopes (language spec §2.1.1), `scope`, `fork`,
  `await`, `select` (language spec §4); `after` is a select timer arm
  (language spec §4.11.3).
- System and I/O: `std.fs`, `std.io`, `std.path`, `std.os`, `std.time`.
- Formatting: `std.fmt`.
- Encoding: `std.encoding.json`, `std.encoding.cbor`, `std.encoding.value`.
- HTTP: `std.net.http.server` and `std.net.http.client`, at the
  request/response level.
- Utilities: `std.math`.

The first two groups are declared by the language, which also defines their
constructors and semantics; §3 and §4 specify the methods of the collections,
`string`, `bytes`, `Stream<T>` and `Sink<T>`.

The surface of every other module is informative. That includes `std.net.dns`,
`std.net.tls`, `std.net.quic`, `std.net.websocket`, `std.encoding.xml`,
`yaml`, `toml`, `msgpack` and `csv`, `std.text.regex`, `std.process` and
`std.encoding.compress`. Sections 4 to 8 also describe the behaviour of some
of these modules.

**Nothing is a grab-bag.** There is no `misc` namespace and no module whose
job is "the rest": a module is named for what it holds, and a module with no
consumer is removed. `std.crypto.hash` is the hashing module; `std.log` and
`std.uuid` sit at the top level. `std.arena` is a handle type (language
spec §3.4.3) rather than a collection. It and `std.deque` sit at the top level
and not under a `collections/` path.
[`docs/migrations/v0.6.0.md`](../migrations/v0.6.0.md) records retired
spellings.

Commonly used functions:

| Module             | Example functions                                                                                                                                            |
| ------------------ | ------------------------------------------------------------------------------------------------------------------------------------------------------------ |
| `std.net.http.server` | `http.listen`, server `.incoming()`/`.accept()`/`.port()`, `.stop_accepting()`, `.cancel_connections()`, request accessors and consuming `.respond()`/`.respond_stream()` methods |
| `std.fs`           | `fs.read`, `fs.write`, `fs.append`, `fs.exists`, `fs.delete`, `fs.size`                                                                                     |
| `std.io`           | `io.read_line`, `io.lines`, `io.write`, `io.write_err`, `io.read_all`                                                                                       |
| `std.os`           | `os.args`, `os.env`, `os.set_env`, `os.has_env`, `os.cwd`, `os.home_dir`, `os.hostname`, `os.pid`                                          |
| `std.net`          | `net.listen`, `net.connect`, `net.parse_endpoint`; `Connection.recv/send/finish/split/close` (§4.5)                               |
| `std.text.regex`   | `regex.new`; `Pattern.is_match/find/replace/captures`                                                                                               |
| `std.net.mime`     | `mime.from_path`, `mime.from_ext`, `mime.kind`                                                                                                              |
| `std.process`      | `process.run`, `process.run_argv`, `process.command`, `process.start`                                                                                        |

Predicate functions (`fs.exists`, `Pattern.is_match`,
`os.has_env`) return `bool`.

## 2. Conventions

### 2.1 Failure and absence

**Fallible means `Result` (normative).** A standard-library function reports
failure in the type system or not at all. Three rules cover the whole surface:

1. **Fallible is `fails E` with `E: Error`.** The bare name fails through its
   edge and its call is a `Result<T, E>`; there is no `try_`-prefixed twin
   beside it. A caller that wants a crash on failure writes `expect(reason)`
   at the call site, where the decision and its reason are both visible.
2. **Absence is `Option<T>`.** A lookup that can miss returns `None`, never a
   zero value, an empty string, or a designated "not found" variant of the
   success type.
3. **Nothing returns a status integer or a sentinel.** A negative `i64`, a
   zero-length string standing for "unset", and an error enum variant meaning
   "no error" are all fail-open shapes: the caller who forgets to test them
   runs on with wrong data. `ActorError` has no `NoError` variant.

The one stated exception is **indexing**. `v[i]`, `m[k]`, and `Vec.set` out of
bounds trap (language spec §3.10.3), because a bounds failure is a program
error rather than a fallible operation. `Vec.get` and `HashMap.get` remain the
`Option`-returning forms for the case where a miss is expected.

Signatures the rules fix:

| Function | Signature |
| --- | --- |
| `os.env(name)` | `-> Option<string>` |
| `os.args()` | `-> Vec<string>` |
| `os.set_env(name, value)` | `-> Result<(), EnvError>` (`InvalidName` / `InvalidValue`) |
| `os.cwd()`, `os.hostname()` | `-> Result<string, fs.IoError>` |
| `os.home_dir()` | `-> Option<string>` |
| `fs.read(path)` | `-> Result<string, IoError>` (`InvalidUtf8` on bad UTF-8) |
| `stream.pipe(capacity)` | `-> Result<(Sink<T>, Stream<T>), PipeError>` |
| `stream.open(path)` | `-> Result<Stream<Result<bytes, fs.IoError>>, fs.IoError>` |
| `dns.resolve(host)`, `dns.resolve(host, timeout: d)` | `-> Result<Vec<string>, NetError>` |
| `observe.read(key)` | `-> Option<i64>` |
| `observe.barrier()` | `-> Result<(), ObserveError>` |
| `http.Server.accept()` | `-> Result<Request, NetError>` |
| `Request.respond(…)` | consumes the request; `-> Result<(), NetError>` |
| `Request.respond_stream(…)` | consumes the request; `-> Result<Sink<T>, NetError>`, where `T` is `string` or `bytes` |
| `json.decode<T>(text)` | `-> Result<T, wire.DecodeError>` |

**No error is reported by a side channel.** A module does not expose a
`*_message(e) -> string` function beside its error type — `Display` is the one
rendering authority (§2.2). A module does not expose a `last_error()` poll
backed by a thread-local slot: an error that is returned cannot be missed,
while an error that must be fetched can. Runtime FFI may use internal status
channels, but wrappers capture their detail in the returned error before
another operation can replace it. These channels are not the public recovery
API.

### 2.2 Error types

Every public error enum in `std` and in a `hew.` package implements `Error`
(language spec §3.10.2). `f"{e}"`, `println(e)`, a log line and a JSON error
body all reach the same `Display` text.

**`Display` style for errors (normative).** An error's `Display` text names
its variant first, then the detail, separated by `": "` — for example
`Partition: the route to the monitored peer is unavailable or the peer is suspect`.
A log line or a JSON error body is then searchable by the same name the
program matches on in a `match`. Prose-only text that omits the variant name
is not conforming. The `Display` the compiler supplies for an enum (language
spec §3.10.2) already has this form, so an error writes its own only to add
detail.

One kind of error is exempt: one whose text a program shows to the people who
run it, who never see its variants. `cli.ParseError` is the only one in `std`;
it prints ``unknown option `--colour` ``.

Each module defines its own error enum, as `std.fs` does:

```hew,ignore
#[open]
pub enum IoError {
    NotFound(i64);
    PermissionDenied(i64);
    AlreadyExists(i64);
    TimedOut(i64);
    Cancelled(i64);
    Unsupported(i64);
    InvalidUtf8(utf8.Utf8Error);
    Message(string);
}
```

It is an `#[open]` enum (language spec §3.1), so the module can report a new
kind of failure without breaking its callers, and it has no `Other` catch-all
variant. `std.io` and `std.io.scanner` share `std.fs.IoError`. OS errnos in
`fs.IoError`, `net.NetError` and `process.ProcessError.System` render as the
operating system's description. There is no single cross-module error enum: a
function that composes errors from several modules names `dyn Error` as its
error type (language spec §2.2.1).

### 2.3 One form per operation

Where a generic form compiles, the monomorphic twins beside it do not exist:
`std.vec`, `std.option`, `std.result`, and `std.sort` expose the generic
function and nothing per element type. A module exposes an operation once — a
method or a free function, never both. Iterator adapters and terminals are the
explicit exception: free generic functions support every `Iterator`, and
receiver methods provide chaining through the same implementation. A
`#[resource]` type's release is its `close` method, so there is no `Closable`
trait and no per-type `free` function (scope-exit drop glue and an early
`close()` are the two ways a resource ends, language spec §3.7.8).

### 2.4 Handles

Standard library functions return opaque typed handle objects. A handle is
released by its `close()` method or by scope-exit drop glue, whichever comes
first: a `#[resource]` handle is closed at scope exit (language spec §3.7.8),
and `close()` is the way to release one early. A handle that is neither
`#[resource]` nor closed is a leak, so a new handle type carries the
attribute.

Every acquisition and every operation that can fail reports it as a `Result`
(§2.1); there is no `try_`-prefixed twin beside any of these names.

| Type             | Created by                                 | Methods                                                                                                                              |
| ---------------- | ------------------------------------------ | ------------------------------------------------------------------------------------------------------------------------------------- |
| `http.Server`    | `http.listen(addr)` or `http.listen(addr, .Some(limits))` → `Result<Server, NetError>` | `.incoming()` → `Stream<http.Request>` (consumes the server; ends on a shutdown request), `.accept()` → `Result<http.Request, NetError>`, `.stop_accepting()`, `.cancel_connections()`, `.close()` |
| `http.Request` | `server.accept()` | `.path()`/`.method()` → `string`, `.body()` → `Result<string, NetError>`, `.body_bytes()` → `Result<bytes, NetError>`, `.header(name)` → `Result<Option<string>, NetError>`, `.headers()` → `Result<Vec<(string, string)>, NetError>`; `.respond()` and `.respond_stream()` each consume the request; `.close()` abandons it |
| `client.Response` | `client.request/get/post` → `Result<Response, HttpError>` | `.status()`, `.body()` → `Result<string, HttpError>`, `.body_bytes()` → `Result<bytes, HttpError>`, `.body_stream()` → `Result<Stream<Result<bytes, fs.IoError>>, HttpError>`, `.header(name)`/`.content_type()` → `Result<Option<string>, HttpError>`, `.headers()` → `Result<Vec<(string, string)>, HttpError>`, `.close()` |
| `net.Listener`   | `net.listen(addr) -> Result<Listener, NetError>` | `.accept()` → `Result<net.Connection, NetError>`, `.close()` |
| `net.Connection` | `listener.accept()` or `net.connect(addr)` | `.recv()` → `Option<bytes> fails fs.IoError`, `.send(data)` → `Result<(), SendError>`, `.finish()`, `.split()` → `(Stream<Result<bytes, fs.IoError>>, Sink<bytes>)`, `.set_read_timeout(timeout)`, `.set_write_timeout(timeout)`, `.close()` |
| `process.Child`  | `process.start(command) -> Result<Child, ProcessError>` | `.id()`, `.stdin()` → `Result<Sink<bytes>, ProcessError>`, `.stdout()`/`.stderr()` → `Result<Stream<Result<bytes, fs.IoError>>, ProcessError>`, `.wait()` → `Result<ExitStatus, ProcessError>`, `.try_wait()` → `Result<Option<ExitStatus>, ProcessError>`, `.terminate()`, `.kill()` → `Result<(), ProcessError>`, `.close()` (§4.6) |

Handle types are opaque — their internal representation is not accessible.
They can be stored in variables, passed as function arguments, and returned
from functions. Opaque resource handles are affine: a second binding transfers
ownership rather than creating another closer. `is` compares handle identity,
and each method's declared receiver controls borrowing, mutation or
consumption. The actor ownership rules of language spec §3.9.6 still apply.

One handle grows with what Hew code puts in it, and an actor with
`#[max_heap]` (language spec §2.2) is charged for that growth. A
`std.encoding.protobuf.Message` is charged 32 bytes per field plus the length
of each string or bytes field. The actor whose code grows the message pays for
its whole size, in state or in a local, until the message is freed, and a set
it cannot hold faults it with `HeapExceeded` and leaves the message
unchanged. The other foreign state such
an actor can reach is capped or fixed. A stream pair's queue is capped by its
item count, not by bytes, and a queued item is charged when the actor receives
it. A compiled `regex.Pattern` is fixed once compiled, though a short source
can compile to about 20 KB. An HTTP client `Response` holds a body that
`body()` or `body_bytes()` reads up to 10 MiB, and of one that `body_stream()`
reads only what the actor has yet to take. A `GlobResult`, an `xml` `Node` and the cluster
membership view are fixed when they are created.

`net.Listener.accept()` and `net.Connection.recv()` are plain suspending calls
(language spec §4.0): they park the calling execution context rather than
blocking its thread, and they carry no `await`. Each ends at the earlier of
the socket's own read or write timeout and the ambient deadline (language spec
§4.5.1); there is no expression timeout combinator.

## 3. Values and collections

### 3.1 `Vec<T>`

| Method                    | Returns    | Description                    |
| ------------------------- | ---------- | ------------------------------- |
| `Vec.new()`               | `Vec<T>`   | Create empty vector             |
| `v.push(item)`            | `()`       | Append an element               |
| `v.pop()`                 | `T`        | Remove and return the last element; traps on empty vec |
| `v.len()`                 | `i64`      | Number of elements              |
| `v.get(index)`            | `Option<T>`| Look up an element by index     |
| `v.set(index, item)`      | `()`       | Overwrite an element; traps out of bounds |
| `v.contains(item)`        | `bool`     | Test membership                 |
| `v.clear()`               | `()`       | Remove all elements             |
| `v.append(other)`         | `()`       | Copy all elements of `other` onto the end |

`push` and `set` copy copyable elements and consume non-copyable ones;
`append` copies its argument's elements (language spec §3.2). `Vec<T>` has the
range slices and the borrowed iteration of language spec §3.10.5.

`Vec.reduce` takes the combining closure first and the seed second
(`numbers.reduce(|acc, x| acc + x, 0)`). It is `fold` with the argument order
flipped for chain readability — `fold` takes the seed first
(`numbers.fold(0, |acc, x| acc + x)`); both fold left over the elements with
an explicit seed. A seedless `reduce` (first element as the accumulator) is
not provided: it would need an empty-vector answer, and Hew refuses to invent
one.

### 3.2 `HashMap<K, V>` and `HashSet<T>`

| Method                    | Returns         | Description                      |
| ------------------------- | --------------- | -------------------------------- |
| `HashMap.new()`           | `HashMap<K,V>`  | Create empty map                 |
| `m.get(key)`              | `Option<V>`     | Look up a key                    |
| `m.insert(key, value)`    | `()`            | Insert or overwrite              |
| `m.remove(key)`           | `Option<V>`     | Remove a key; `Some(value)` if present, else `None` |
| `m.contains_key(key)`     | `bool`          | Test membership                  |
| `m.len()`                 | `i64`           | Number of entries                |
| `m.is_empty()`            | `bool`          | True if no entries               |
| `m.keys()`                | `Vec<K>`        | Snapshot of all keys             |
| `m.values()`              | `Vec<V>`        | Snapshot of all values, same order as `keys()` |
| `m.clear()`               | `()`            | Remove all entries               |

**HashMap value ownership.** Keys must satisfy `Hash` and `Eq` as well as the
supported layout contract. Values need a release contract. `get` may borrow a
clone-free value, and `remove` transfers it; operations that return
independent copies require a clone contract. `insert` releases the value a
present key held, while `replace(key, value) -> Option<V>` returns it, so a
map of linear values is filled with `replace`. A map containing an affine
value cannot be implicitly copied. Admission is checked per operation, not by
a fixed list of scalar value types.

`HashMap.update(key, f)` takes `f: fn(consume V) -> V`. It moves the entry's
value into `f` and stores the result back, so `f` receives a value no one else
holds and may change it in place:

```hew,ignore
var index: HashMap<string, Vec<i64>> = HashMap.new();
index.insert("even", Vec.new());
let _ = index.update("even", |consume list| {
    var grown = list;   // takes the only reference; no copy
    grown.push(2);
    grown
});
```

`update` requires `V: Clone` and returns `Option<V>`. If the key is absent, it
returns `.None` without calling `f`. On success it keeps the replacement in
the map and returns `.Some` of the replacement. A failure before ownership
passes to `f` leaves the map unchanged. If `f` faults after taking the value,
the key is absent when the caller recovers.

`HashSet<T>` admits any element type that is `Hash` and `Eq` (language spec
§3.6): scalars, `string`, `bytes`, tuples, `Vec`s and records of such values.
Any other element type is refused during type checking, including in nested
annotations, function signatures and `#[wire] enum` payloads.

| Method                    | Returns         | Description                      |
| ------------------------- | --------------- | -------------------------------- |
| `HashSet.new()`           | `HashSet<T>`    | Create empty set                 |
| `s.insert(item)`          | `()`            | Insert; duplicate inserts are a no-op |
| `s.contains(item)`        | `bool`          | Test membership                  |
| `s.remove(item)`          | `bool`          | Remove an item; true if present  |
| `s.len()`                 | `i64`           | Number of entries                |
| `s.is_empty()`            | `bool`          | True if no entries               |

### 3.3 `string` and `char`

String operations are methods on `string`. `s.len()`, `s[a..b]`,
`s.contains(t)`, and `f"{v}"` are the spellings; there is no second name for
any of them. A type renders itself through `Display` (language spec §3.10.2),
never through a per-type `to_string` builtin.

Commonly used string operations include `+`, `==`, `!=`, `.len()`,
`.contains()`, `.trim()`, `.replace()`, `.split()` and `.lines()`.

`len()` counts Unicode scalars; `byte_len()` counts encoded UTF-8 bytes. Both
lengths and scalar indexing take O(1) time, including on non-ASCII text.
`get(i)`, `first()` and `last()` return `Option<char>` in O(1) time. A range
such as `s[a..=b]` copies the selected scalars in O(result length) time;
`get(range)` returns `None` for invalid bounds and `Some("")` for a valid
empty range. Negative bounds, reversed ranges and inclusive endpoints that
cannot name a scalar are invalid; an inclusive maximum integer is a bounds
failure, not an arithmetic overflow.

Strings have value semantics. `s += suffix` and `s.push(c)` update a writable
string and preserve earlier copies and iterators as snapshots. Unique storage
grows in amortized O(added length) time; `s + suffix` creates a new string.
`clear()` empties a writable string. Indexed assignment is refused with
`E_STRING_INDEX_ASSIGN`. `s.iter()` yields scalars in linear time without
first building a vector. `find(needle)` and `find_from(needle, start)` return
scalar positions; the latter searches from `start` without copying the tail.

Character classification belongs to `char`: `is_digit` means ASCII digits,
`is_letter` means Unicode Alphabetic, and `is_alphanumeric` is their union.
`is_whitespace`, `is_upper`, `is_lower`, `is_punctuation`, `is_control` and
`is_ascii` expose their Unicode or ASCII properties. `to_upper`, `to_lower`
and `to_title` return a single scalar, leaving it unchanged when the full
mapping expands; string case conversion performs full mapping. `to_digit`
accepts radices 2 through 36 and returns `Option<i64>`. `len_utf8` reports a
scalar's encoded width. `as u32`, `as i64`, `as_u32()` and `as_i64()` preserve
the scalar value. Casts to 8-bit or 16-bit integers are refused; use an exact
integer conversion such as `(c as u32).try_to_u8()`. Every integer type has
`try_to_char()`, returning `None` for a negative value, surrogate or value
above U+10FFFF. Integer `as char` casts remain refused.

### 3.4 `bytes`

| Method | Signature | Description |
| --- | --- | --- |
| `bytes.new()` | `() -> bytes` | An empty buffer |
| `.len()` | `() -> i64` | Number of bytes |
| `.is_empty()` | `() -> bool` | True if `len()` is 0 |
| `.get(i)` | `(i64) -> Option<u8>` | Byte at index `i`; `None` out of range |
| `.contains(b)` | `(u8) -> bool` | True if the buffer holds the byte `b` |
| `.starts_with(p)` | `(bytes) -> bool` | True if the buffer begins with the run `p` |
| `.ends_with(s)` | `(bytes) -> bool` | True if the buffer ends with the run `s` |
| `.push(b)` | `(u8) -> ()` | Append one byte |
| `.pop()` | `() -> Option<u8>` | Remove and return the last byte; `None` when empty |
| `.set(i, b)` | `(i64, u8) -> ()` | Overwrite the byte at index `i`; faults out of range |
| `.append(other)` | `(bytes) -> ()` | Append a copy of `other` |
| `.clear()` | `() -> ()` | Remove every byte |

Decode text with `std.encoding.utf8.decode`, which returns a `Result`, or
`decode_lossy`, which replaces invalid sequences with U+FFFD.

### 3.5 Iterators and sorting

`std.iter` gives every type that implements `Iterator` the same methods, with
no import. The adapters `map`, `filter`, `take`, `skip` and `enumerate` return
another iterator, as does `rev` on a `DoubleEndedIterator`. The terminal
methods `fold`, `count`, `collect`, `any`, `all` and `find` read the iterator;
`sum` and `product` do so for an iterator of numbers. A `Vec<T>` gives an
iterator through `.iter()` or `.into_iter()`. Every method consumes its
iterator: an adapter stores it, and a terminal finishes or releases it. Ordinary iterator
values copy when reused; affine iterators move and cannot be reused after the
call. Callable arguments retain their own declared consume/borrow contract.

The methods come from the traits `IteratorMethods`, `DoubleEndedMethods` and
`NumericMethods`, implemented once for every iterator. A type's own method of
the same name wins.

`std.deque.Deque<T>` is a double-ended queue. It is a value as `Vec<T>` is:
`push_front` and `push_back` change a `var` binding, and a copy is
independent. `pop_front` and `pop_back` return `None` when it is empty.
`deque.from(items)` makes one from a `Vec<T>`, `into_vec()` gives one back, and
iterating reads it from front to back. Two deques are equal when they hold
equal items in the same order.

`std.sort` exposes `sort<T: Ord>` and `reverse<T>` over `Vec<T>`, preserving
an independent input value. `sort_by<T>` accepts an explicit strict ordering
and consumes its comparator, which may keep private mutable state. Floats
retain their partial ordering and use
`sort_by(values, |a, b| math.total_cmp(a, b) < 0)` for a total order that puts
`-0.0` before `0.0` and NaN after every other value.

```hew,no_run
import std.deque;
import std.fmt;
import std.io;
import std.math;
import std.sort;

fn main() {
    let ints: Vec<i64> = Vec.new();
    let set: HashSet<i64> = HashSet.new();
    var dq = deque.new();
    dq.push_front(1);

    println(math.abs(-5));
    println(fmt.to_base(255, .Hex));
    println(ints.into_iter().sum());
    assert(set.is_empty());
    println(io.read_all().expect("standard input"));
}
```

`std.io` provides plain functions (`read_line`, `write`, `write_err`,
`read_all`), not `Read`, `Write` or `BufRead` traits.

## 4. Streams

The language defines `Stream<T>` and `Sink<T>`, their operations, lifecycle
and failure rules (language spec §6.4). This section covers what the library
adds.

### 4.1 Constructors (`std.stream`)

```
stream.pipe<T>(capacity: i64) -> Result<(Sink<T>, Stream<T>), PipeError>
stream.open(path: string)     -> Result<Stream<Result<bytes, fs.IoError>>, fs.IoError>
stream.forward<T>(consume from: Stream<Result<T, fs.IoError>>, consume to: Sink<T>) fails fs.IoError
stream.from_generator<T>(consume g: Generator<T, ()>) -> Stream<T>
conn.split()                  -> (Stream<Result<bytes, fs.IoError>>, Sink<bytes>)   // std.net
```

The element type of `pipe` comes from use or from the binding's annotation.
`open` reads a file as chunks of bytes. `forward` drains `from` into `to` and
finishes `to` at EOF; it stops early once `to` is closed, and returns the
first read or write error. Any other stream is copied with a `for` loop
and `to.finish()`. A `Stream<T>` is an iterator, so the methods of §3.5 read it
item by item as items arrive. Bytes already read are
forwarded even if Close takes effect while either end is waiting. A deadline
cut still aborts an unfinished transfer.

`split` consumes a `Connection` and gives its two directions separate owners.
The `Generator<T, ()>` in the signature of the `from_generator` intrinsic
describes the required yield and return types. The compiler checks `Send` on
the generator supplied at the call (language spec §4.12). The generator may
wait. The stream supplies its items on demand.

### 4.2 Transport failures

A file opened with `stream.open`, a socket read half and a child output pipe
yield `Result<bytes, fs.IoError>`. A receive gives `Some(Ok(chunk))` for data,
`None` at clean EOF and `Some(Err(error))` on failure. The reader's deadline
gives `IoError.TimedOut` when the read would wait. Ready data or EOF wins over
an expired deadline. If a synchronous file read crosses its deadline after
reading a chunk, the chunk arrives first and the next read reports the
timeout. Taking the error ends the stream. Later reads return `None` without
polling the transport. An in-memory pipe carrying the same item type can send
more items after an `Err`.

On these transports, `lines()` yields `Result<string, fs.IoError>` and
`chunks(n)` yields `Result<bytes, fs.IoError>`. Only clean EOF flushes a
partial line or chunk. A line that is not UTF-8, including one that EOF cuts off
partway through a character, is the stream's `Err(IoError.InvalidUtf8(error))`,
and the stream then ends. Collecting the lines returns
`string fails fs.IoError`.

A socket `send` whose peer reset or closed the connection reports
`SendError.Closed`, and one whose write timeout passes reports
`SendError.WriteTimedOut(n)`, where `n` is how many bytes of the item reached
the operating system first; the peer's view of the stream is then unknown, so
the caller retires the stream rather than resending. Any other socket write
failure traps.

### 4.3 Waits as streams

Runtime sources give waits on things other than data the same stream shape:

```
listener.incoming(consume)  -> Stream<Connection>                 // std.net
io.watch_readable(fd: i32)  -> Result<Stream<()>, io.WatchError>  // std.io
io.watch_writable(fd: i32)  -> Result<Stream<()>, io.WatchError>
os.shutdown_signal()        -> Stream<()>                         // std.os, language spec §5.9
```

`incoming` owns the listener and accepts one connection per receive, so a
losing arm accepts nothing and a pending client waits for the next receive.
Each `Connection` it yields is owned by the receiver, and it buffers none:
`try_recv` accepts a connection already waiting and otherwise returns `None`
at once. It ends once a shutdown request (language spec §5.9.3) closes
listener admission, so `for conn in listener.incoming()` stops cleanly; an
accept failure traps the accepting actor.

`watch_readable` and `watch_writable` observe foreign descriptors on Unix.
Each returns a `Stream<()>` that yields when a read or write could make
progress, including an end-of-stream or error. A receive leaves the data
transfer to the caller. `try_recv` checks the current state immediately. A
losing `select` arm withdraws its wait.

For example, when a nonblocking pipe is full, wait for `watch_writable` before
retrying the write. Another writer can take the available space between
notification and the retry.

Keep the original descriptor open until watch construction returns. Each watch
holds a close-on-exec duplicate, so the program and any watches can close
their handles independently. `WatchError.NotOpen` identifies a closed
descriptor. `Unsupported` covers an incompatible access mode, a regular file
or directory, or a platform without descriptor readiness, including Windows.
`System(detail)` carries an operating-system error such as descriptor
exhaustion.

```hew,ignore
import std.io;
import std.net;
import std.os;

fn serve(radio_fd: i32) {
    let listener = net.listen("0.0.0.0:7000").expect("listen");
    let clients = listener.incoming();
    let radio = io.watch_readable(radio_fd).expect("watch the radio");
    let stop = os.shutdown_signal();
    loop {
        select {
            next from clients.recv() => match next {
                .Some(conn) => greet(conn),
                .None => break,
            }
            ready from radio.recv() => read_frame(radio_fd),
            request from stop.recv() => break,
        }
    }
}
```

A child process's stdout or stderr stream (§4.6) is a select source on every
native host, for data, EOF or an I/O failure. A losing selection leaves the
next item available, and a cancelled receive returns without waiting for the
child to produce data. A line, chunk or take adapter over a socket or child
pipe stream is also a select source: its checked producer advances without
discarding a partial buffer when another arm wins. A file stream over a pipe,
device or terminal, whose next read can wait, is not a select source. The set
of select sources only grows: admitting another stream kind refuses no program
that compiles today and changes the meaning of none.

### 4.4 Codecs

`trait Codec<T>` frames bytes into items and back:

```hew,ignore
enum Decoded<T> {
    Frame(T, bytes);
    Incomplete(bytes);
}

trait Codec<T> {
    fn decode(var self, buf: bytes) -> Result<Decoded<T>, CodecError>;
    fn encode(self, item: T) -> bytes;
}
```

`decode` returns the first complete frame with the bytes that follow it, or
`Incomplete` with the bytes to keep when more bytes are needed (the buffer
unchanged unless the codec discarded a malformed record); `encode` returns one
item's frame. The shape follows value semantics: a `var` parameter is the
callee's own copy, so a codec hands the remaining bytes back instead of
advancing the caller's buffer in place. `decode` takes `var self`, so a codec
may remember how much of the kept bytes it has already searched: the next call
receives the bytes it handed back with new ones after them. The shipped codecs
do, so a frame costs time in proportion to its length however many pieces it
arrives in. `std.stream` ships `Lines` (`Codec<string>`), where a line from
`Lines.new(max)` holds at most `max` bytes before its newline (1 MiB, 1,048,576
bytes, by default) and is otherwise `FrameTooLarge { declared: max + 1, max }`
whether or not the newline has arrived, and three `Codec<bytes>` framings:
`FixedWidth.new(width)`, records of exactly `width` bytes; `LengthPrefixed {
width, order, max }`, a 1-, 2- or 4-byte length in either byte order whose
declared length above `max` is `FrameTooLarge { declared, max }` (a
length-prefixed stream cannot resynchronize; `CodecError` also distinguishes
`InvalidConfig(string)`, `UnexpectedEof`, and `Malformed(string)`), and
`Slip.new(max)` (RFC 1055), which skips an empty, malformed or oversized record to the
next END and never errors. Because `encode` returns `bytes`, an item past a
codec's bound panics and names the codec. The `lines()` convenience retains its
existing line-normalization and EOF behaviour; `frames(Lines.new())` delivers
typed codec errors. On a file, socket or child stream, a line that is not UTF-8
is the stream's one `Err`, and the lines after it are not read (§4.2). On a
`Stream<bytes>`, whose items cannot carry an error, `lines()` faults on such a
line. A character split across Close decodes normally.

`input.frames(codec)` consumes a `Stream<bytes>` and a `Codec<T> + Send`
value, returning `Stream<Result<T, CodecError>>` for `T: Send`. The adapter
buffers across chunk boundaries and yields every complete frame in order. On a
`Stream<Result<bytes, fs.IoError>>` the same adapter reports a read failure as
one terminal `Err(CodecError.Io(error))` and preserves the underlying
`fs.IoError` even when a frame is incomplete. Malformed input, a complete
frame that consumes no buffered bytes, or EOF with an incomplete frame
produces one terminal `Err`, then EOF. Input and codec cleanup finishes before
that error is delivered. A clean EOF with no buffered bytes produces EOF
directly. Decode never suspends: `Codec` is a runtime-called hook (language
spec §3.6), so an impl whose `decode` or `encode` could suspend is refused at
the impl. Closing or cancelling the adapter drains any active poll and
releases its input, buffered bytes and codec. `try_recv()` performs one
nonblocking poll; pending work belongs to the retained stream after the
calling function returns.

`output.framed(codec)` consumes a `Sink<bytes>` and a `Codec<T> + Send` value,
returning `Sink<T>` for `T: Send`. Encode never suspends (language spec §3.6).
Encode is infallible, so send retains the ordinary `SendError` admission
contract. Accepted partial-write remainders are flushed before another item is
admitted.

Encoding retains ordinary cooperative compute polling. `try_send()` never
waits for sink readiness and does not report `Full` because encoding is
unfinished; after encoding it makes one capacity attempt.

Cloning a sink shares one sender owner. Framed clones share its codec, pending
frame and underlying sink without requiring `C: Clone`; concurrent admission
is serialized and `try_send()` returns `Full` when that owner is busy.
Finishing an endpoint retires that producer, and the last open endpoint
finishes the underlying sink. The final endpoint release closes the codec
exactly once through ordinary affine cleanup.

```hew
import std.stream;

fn main() {
    let (output, input): (Sink<bytes>, Stream<bytes>) = stream.pipe(2).expect("pipe");
    let sender: Sink<string> = output.framed(stream.Lines.new());
    let frames: Stream<Result<string, stream.CodecError>> = input.frames(stream.Lines.new());
    sender.send("hello").expect("send");
    sender.close();
    assert(frames.recv().expect("frame").expect("decode") == "hello");
    assert(frames.recv().is_none());
    frames.close();
}
```

### 4.5 Sockets

`std.net.Connection` provides `recv() -> Option<bytes> fails IoError`,
`send(bytes) -> Result<(), SendError>`, `finish()`, `close()` and `split()`. A
direct receive returns `Ok(Some(chunk))` for data, `Ok(None)` for clean EOF
and `Err(error)` for a read failure. The error type is `std.fs.IoError`
(§4.2). A receive across Close waits for data or peer EOF (language spec
§5.9.3). A peer that has gone away is `SendError.Closed` and a passed write
timeout is `SendError.WriteTimedOut(n)` on `send`, on the connection and on
its split sink alike (§4.2). The write timeout is `set_write_timeout` on the
connection before `split()`. A socket send cancelled by `scope within` also
leaves the stream position unknown. See `std/net/net.hew` for the full API.

### 4.6 Child processes

A child process started by `std.process.start` with `Stdio.Piped` hands its
pipes out once each: `child.stdin()` is a `Sink<bytes>` whose `finish()` gives
the child end of input, and `child.stdout()` and `child.stderr()` are
`Stream<Result<bytes, fs.IoError>>` values. A second take, or a take of a
stream that was not piped, is `Err(ProcessError.NotPiped)`. A child that
closed its stdin makes `send` report `SendError.Closed`. `child.wait()`
suspends the calling task and yields `ExitStatus.Exited(code)` or
`ExitStatus.Signalled(signal)`. While the child runs, a wait holds no thread:
neither a scheduler worker nor a blocking-pool thread. It holds one exit watch
registered for that wait alone, which the I/O reactor observes like a pipe (a
pidfd on Linux, a kqueue `EVFILT_PROC` filter on FreeBSD and macOS), and on
Windows a registration with the system thread pool's wait on the process
handle. The `Child` owns the process until it is reaped and keeps the status,
so a second `wait` returns it again and a later `terminate()` or `kill()`
signals nothing. A wait cancelled by `scope within` releases its watch and
leaves the child running and unreaped. Releasing a `Child` that is still
running kills and reaps it.

## 5. Files and directories

`std.fs.open_read(path)` returns an owning `ReadFile`, and
`std.fs.open_write(path)` returns an owning `WriteFile`. These resources
retain the opened file, not its path. `ReadFile.read()` reads the remaining
bytes; `WriteFile.write(bytes)` advances the write cursor. Neither resource
can open another path or perform the other direction's operation. Moving or
replacing the original path does not redirect an already supplied resource.
Their ordinary consuming `close` methods also run through required cleanup.

`std.fs.open_read_dir(path)` and `std.fs.open_write_dir(path)` acquire
`ReadDir` and `WriteDir` resources over existing directories. A root retains
the opened directory object. Child operations accept relative paths beneath
that object; traversal above the root, absolute paths and escaping symlinks
are refused. Relative symlinks that stay within the supplied root are
permitted. Renaming a root does not redirect its authority to a replacement at
the original path; an operating system may refuse the rename while the root is
open.

`ReadDir.read(path)` reads a child file's bytes, and
`WriteDir.write(path, bytes)` creates or truncates a child file.
`subdir(path)` narrows either resource to an existing child directory without
changing its direction. `ReadDir.open_read` and `WriteDir.open_write` return
the ordinary directional file resources above. Narrowed roots and opened files
own independent handles and remain valid after the parent closes. No directory
operation grants the other direction or ambient path access. Required cleanup
consumes these resources just as it consumes opened files; acquisition and
narrowing do not suspend.

A `#[confined]` actor or function (language spec §4.7.1) does its file I/O
through resources like these, supplied by its caller.

On WASI, `std.fs.read`, `std.fs.open_read`, `std.fs.open_write` and
`std.stream.open` resolve guest paths under directories explicitly preopened
by the host. The default CLI runner supplies no such grant. An inaccessible
path returns an error at acquisition. Regular file streams support chunk
reads, line decoding, EOF and `select`. As on native targets, construction
restrictions and generator policy apply independently of the host's filesystem
grants.

On WASI, `std.os.temp_dir()` reads the guest's `TMPDIR`,
defaulting to `/tmp` when absent or empty. Naming a directory confers no
permission to read or write it.

A web page supplies its files through the host's execution options, and a
program has no other files by default. The page and other WASI hosts use the
ordinary `ReadDir`, `WriteDir` and child file APIs. WASI preview1 host syscalls
are synchronous and cannot be interrupted after entry.

## 6. HTTP and WebSocket servers

An HTTP request or response body is text or `bytes`, and a string is sent as
UTF-8: `Request.respond` takes any `fs.Contents` value, and `client.request` and
`client.post` take a `client.Body`, which text, `bytes` and streams of `bytes`
are. `body()` reads a body as text and fails when it is not UTF-8;
`body_bytes()` reads any body unchanged. A server request hands its body to the
first read, and a later one is empty.

A request sends a `Stream<bytes>` or `Stream<Result<bytes, fs.IoError>>` as it
reads it, in chunks unless the headers give its `Content-Length`. The request's
deadline covers the reads too. When the stream yields an error the client closes
the connection before the body's end and returns `BodyFailed`. When the server
answers with a status of 300 or more before the body's end, the client sends no
more of it and returns that response. GET, HEAD and DELETE refuse a stream with
`InvalidRequest`. A WebAssembly host takes the whole body before it sends it.

A client request returns when the response's status and headers arrive, and its
deadline covers that wait. The body is read on demand: `body()` and
`body_bytes()` are waits of their own, fail with `BodyTooLarge` over 10 MiB, and
leave the body to be read again either way, also after a read that timed out.
`body_stream()` moves the body, of any length, to a stream that yields it as it
arrives and holds the peer back while the program does not read; each later read
of that response's body fails with `BodyTaken`. A failed read is the stream's
last item. Releasing a response or its stream before the end abandons the rest.

The standard HTTP server releases idle keep-alive connections at Close
(language spec §5.9.3). It finishes admitted requests, including reading their
bodies and delivering their responses, and sends `connection: close` when the
response headers are still open. It declines the next request.

`server.stop_accepting()` starts this drain for one HTTP listener. Pending and
subsequent accepts return `NetError.Cancelled`. The address is released before
the method returns. `server.cancel_connections()` also stops admission and
interrupts open connections. Both methods borrow the server. Releasing the
handle through `close()` or scope exit stops admission and lets accepted
requests finish.

`http.listen(addr, .Some(limits))` applies `http.Limits` from the first TCP
connection. It closes connections beyond `max_connections` (1 to 1024).
`request_timeout` bounds each request head and body separately.
`max_connection_age: .Some(age)` sets one deadline from TCP acceptance through
all requests and responses, including the drain. `.None` omits this deadline.
Durations must be positive and round up to whole milliseconds.

The HTTP client keeps connections open between requests. A server may close a
kept connection just as the next request goes out on it. A `GET` or `HEAD`
request that got no part of an answer then goes out once more on a new
connection, within the same timeout. Other methods report
`HttpError.Protocol`, because the server may have acted on the request.

A WebSocket server begins the closing handshake at a message boundary. If a
message has started, the session finishes receiving it first.

## 7. Regular expressions (`std.text.regex`)

`std.text.regex` compiles patterns and supports matching, replacement, indexed
and named captures, and multi-match capture tables. A `re"..."` literal in a
match arm is part of the language (language spec §3.10.6).

`regex.Pattern` is a `#[resource]`-annotated type with RAII handles (language
spec §3.7.8): `close()` releases early, and the implicit scope-exit drop
covers the rest. `regex.new(pattern)` returns a checked
`Result<Pattern, RegexError>`. Invalid patterns return
`RegexError.InvalidPattern`; `expect` is an explicit caller choice.
`Pattern.find(input)` returns `Option<string>`, distinguishing no match from a
matched empty string.

## 8. Encoding

`#[wire]` declarations, their field numbers and their compatibility rules are
part of the language (language spec §7). This section specifies the documents
the library's format modules produce.

### 8.1 Codec surface

- Each of `std.encoding.cbor`, `json`, `yaml`, `toml` and `msgpack` offers
  `encode<T: Serializable>(value: T)` and
  `decode<T: Serializable>(document) -> Result<T, wire.DecodeError>`. The
  document is `string` for the text formats and `bytes` for `cbor` and
  `msgpack`.
- `T` must be named by the call or its context; an unsettled value type is
  `E_TYPE_ANNOTATION_NEEDED`.
- A `#[wire]` type has no codec methods of its own; `#[wire]` supplies the
  `@N` schema every format module reads.
- `wire.DecodeError` names the path of the value that failed. A malformed
  document returns `Err`; it does not trap.
- An `f32` field reads its number as the nearest `f64` and narrows that to the
  nearest `f32`; a finite number past the `f32` range is `DecodeError.Range`.
  In a text format the decimal is rounded twice, so a value within half an
  `f64` unit of the midpoint between two `f32` values may round differently
  from direct decimal-to-`f32` parsing, including a `Range` error for a value
  just below the overflow midpoint. Binary formats carry an exact `f64` and
  round once.
- `toml.encode` and `toml.decode` refuse a non-record root and a `#[wire]`
  record with a required `Option` field (`E_FORMAT_CANNOT_REPRESENT`).
- `std.encoding.value` holds a JSON, YAML or TOML document whose shape is not
  known at compile time. `value.parse(text, format)` and `stringify(format)`
  take the format as an argument, and one `Value` type serves all three. An
  object's keys are strings, kept in key order. `stringify` returns an
  `EncodeError` for what a format cannot say: NaN and infinity in JSON, a date
  outside TOML, and in TOML a null, an integer above `i64`'s range or a
  document that is not an object. A YAML tag, or a YAML key that is a sequence
  or a mapping, is a `ParseError`; a number, bool or null key becomes its text.

Encoding:

```hew
import std.encoding.cbor;
import std.encoding.json;
import std.encoding.yaml;

#[wire]
type MyMessage {
    id: u64 @1;
    text: string @2;
}

fn main() {
    let msg = MyMessage { id: 1, text: "hello" };
    let binary = cbor.encode(msg); // CBOR bytes
    let json_str = json.encode(msg); // JSON string
    let yaml_str = yaml.encode(msg); // YAML string
    println(f"{binary.len()} {json_str} {yaml_str}");
}
```

Decoding:

```hew
import std.encoding.cbor;
import std.encoding.json;
import std.encoding.yaml;

#[wire]
type MyMessage {
    id: u64 @1;
    text: string @2;
}

fn main() {
    let msg = MyMessage { id: 1, text: "hello" };
    let msg1 = cbor.decode<MyMessage>(cbor.encode(msg)); // Result<MyMessage, wire.DecodeError>
    let msg2 = json.decode<MyMessage>(json.encode(msg));
    let msg3 = yaml.decode<MyMessage>(yaml.encode(msg));
    println(f"{msg1.expect("cbor").id} {msg2.expect("json").id} {msg3.expect("yaml").id}");
}
```

JSON is the usual choice for HTTP bodies, debugging and logs; files use
whatever format their readers expect. Messages between nodes always use CBOR,
and local messages are not serialized.

### 8.2 Field presence

Field presence is independent of `Option<T>`'s null/value representation:

```hew
#[wire]
type Config {
    timeout_ms: u64 @1;
    proxy_url: Option<string> @2 optional;
}

// Config { timeout_ms: 5000, proxy_url: None } encodes as:
// CBOR map: { 1: 5000 }

// Config { timeout_ms: 5000, proxy_url: Some("http://proxy:8080") } encodes as:
// CBOR map: { 1: 5000, 2: "http://proxy:8080" }
```

| Field declaration | Encode | Absent key | Present null |
| ----------------- | ------ | ---------- | ------------ |
| required `T` | emit key and value | reject | reject |
| required `Option<T>` | emit key; `None` is null | reject | `None` |
| `optional Option<T>` | omit `None`; emit `Some` | `None` | `None` |

The text codecs use the same table. Their compiler descriptor carries explicit
required/optional presence for every field and is rejected if that metadata is
missing. It never derives presence from an `Option<T>` value descriptor.

### 8.3 CBOR

CBOR is the shipped binary encoding for Hew wire types and actor transport.
`#[wire]` record bodies are maps keyed by unsigned field tags; enum bodies are
bare tags or map-of-one payloads. The exact schema is
`runtime/hew-runtime/schemas/wire-body.cddl`.

#### Types

Hew wire types map to CBOR values as follows:

| Hew type | CBOR representation | Notes |
| --- | --- | --- |
| integers, floats, `bool` | corresponding CBOR scalar | fixed-width integer decoders reject out-of-range values |
| `string` | text string | UTF-8 |
| `bytes` | byte string | raw bytes |
| `#[wire] type` | map | unsigned field-tag keys |
| `#[wire] enum` | unsigned tag or map-of-one | unit variant: bare tag `N`; payload variant: `{ N: value }` (one positional field), `{ N: [...] }` (several), or `{ N: { "field": ... } }` (named fields) |
| `Option<T>` | null or `T` value | value shape only; field presence is separate |
| `Vec<T>` | array | element-wise encoding |
| `HashMap<K, V>` | map | recursively encoded keys and values in canonical key order |
| `HashSet<T>` | array | elements in canonical order |

#### Records

A `#[wire]` type is encoded as a CBOR **map**. Field numbers are unsigned
integer keys, and values use the table above.

```hew
#[wire]
type User {
    id: u64 @1;
    name: string @2;
    email: Option<string> @3 optional;
}

// User { id: 42, name: "alice", email: Some("alice@example.com") } encodes as:
// CBOR map: {
//   1 (uint): 42 (uint),
//   2 (uint): "alice" (text),
//   3 (uint): "alice@example.com" (text)
// }

// User { id: 42, name: "alice", email: None } encodes as:
// CBOR map: {
//   1 (uint): 42 (uint),
//   2 (uint): "alice" (text)
// }
// (optional field 3 omitted)
```

#### Enums

Unit wire enum variants are encoded as bare unsigned CBOR tags. Payload
variants use a single-entry map from the variant's tag to its payload: the
value itself for one positional field, a CBOR array for several positional
fields, or a text-keyed CBOR map for named fields.

```hew
#[wire]
enum Status {
    Pending @0;
    Active @1;
    Completed @2;
}

// Status.Pending   -> CBOR integer: 0
// Status.Active    -> CBOR integer: 1
// Status.Completed -> CBOR integer: 2
```

Language spec §7.1 defines what a decoder does with a tag it does not know.
Text formats name variants instead, so decoding an unknown name fails with
`UnknownVariant` for open and closed enums alike.

#### Lists and nesting

Lists are encoded as CBOR **arrays**. Each element is encoded according to the
element type:

```hew
#[wire]
type Data {
    values: [i64] @1;
    tags: [string] @2;
}

// Data { values: [1, 2, 3], tags: ["a", "b"] } encodes as:
// CBOR map: {
//   1: [1, 2, 3] (array of 3 ints),
//   2: ["a", "b"] (array of 2 strings)
// }
```

Nested `#[wire]` types are encoded recursively as CBOR maps:

```hew
#[wire]
type Inner {
    x: i32 @1;
}

#[wire]
type Outer {
    inner: Inner @1;
    nested_list: [Inner] @2;
}

// Outer { inner: Inner { x: 150 }, nested_list: [Inner { x: 200 }] } encodes as:
// CBOR map: {
//   1: { 1: 150 } (nested map),
//   2: [{ 1: 200 }] (array of nested maps)
// }
```

#### Unknown fields

Unknown fields are tolerated and discarded by the decoder. This lets an older
reader accept a newer sender without pretending that a decoded Hew value owns
data for fields absent from its type. Re-encoding that value does not preserve
unknown fields.

#### Order and determinism

To enable deterministic encoding (important for hashing, signatures, and
comparison):

- **Encoding:** Fields SHOULD be written in ascending field-number order.
- **Decoding:** Decoders MUST accept fields in any order.
- **Duplicate fields:** Duplicate CBOR map keys are rejected as ambiguous.

#### Versioning

A decoder that implements this section reads every document that the encoder
writes. A later version may increment the descriptor version to signal a
breaking change.

### 8.4 JSON

#### Types

| Hew Type                               | JSON Representation                                         |
| -------------------------------------- | ----------------------------------------------------------- |
| `bool`                                 | JSON boolean                                                |
| integers (`i8`..`i64`, `u8`..`u64`)    | JSON number; decode refuses a fraction or an out-of-range value |
| `f32`, `f64`                           | JSON number (special: `"NaN"`, `"Infinity"`, `"-Infinity"`) |
| `string`                               | JSON string                                                 |
| `bytes`                                | JSON string (base64-encoded)                                |
| Lists                                  | JSON array                                                  |
| `#[wire] type`                         | JSON object with field names as keys                        |
| `#[wire] enum`                         | JSON string (variant name)                                  |
| required `Option<T>` `None`            | present JSON key with `null`                                |
| `optional Option<T>` `None`            | field omitted                                                |
| any `Option<T>` `Some(v)`              | JSON value of `v`                                            |

A JSON integer literal beyond 128 bits decodes as a float, so decoding it into
an integer field reports a type error rather than a range error.

#### Field names

JSON field names are determined by the following rules, in priority order:

1. **Per-field override** — `#[serial(key = "name")]` on the field sets the
   exact text key.
2. **Type-level convention** — `#[serial(case = "convention")]` on the type
   declaration transforms all field names. Valid conventions: `camelCase`,
   `PascalCase`, `snake_case`, `SCREAMING_SNAKE`, `kebab-case`.
3. **Default** — field name is used as-is (no transformation).

Per-field override always wins over the type-level convention.

```hew
#[serial(case = "camelCase")]
#[wire]
type User {
    user_name: string @1; // JSON: "userName"
    email_address: string @2; // JSON: "emailAddress"
    #[serial(key = "id")]
    internal_id: string @3; // JSON: "id"  (override wins)
}
```

JSON representation:

```json
{
  "userName": "alice",
  "emailAddress": "alice@example.com",
  "id": "u-42"
}
```

Without the type-level attribute, names are preserved exactly:

```hew
#[wire]
type User {
    user_name: string @1;
    email_address: string @2;
}
```

```json
{
  "user_name": "alice",
  "email_address": "alice@example.com"
}
```

#### Enums

Wire enums encode as the string name of the variant:

```hew
#[wire]
enum Status {
    Pending @0;
    Active @1;
    Completed @2;
}
```

```json
"Active"
```

Payload variants encode as a single-key JSON object mapping the variant name
to its payload (the value itself for one positional field, a JSON array for
several positional fields, or a JSON object for named fields):

```json
{ "Error": { "code": 500, "message": "Internal error" } }
```

Enum variant names are used as-is by default. Apply
`#[serial(case = "camelCase")]` (or another convention) to the enum
declaration to transform variant names consistently.

```hew
#[serial(case = "camelCase")]
#[wire]
enum Status {
    PendingReview @0;
    ActiveNow @1;
    Completed @2;
}
```

```json
"activeNow"
```

#### Unknown fields

JSON decoders SHOULD ignore unknown fields (permissive parsing). This enables
forward compatibility when newer services send fields unknown to older
clients.

### 8.5 YAML

Wire types serialize to and from YAML using `yaml.encode` and
`yaml.decode<T>` (§8.1).

YAML follows the JSON mapping and the same required/optional presence table in
§8.2. Missing required fields and null for bare required fields are errors; an
absent or explicitly-null `optional Option<T>` reconstructs `None`.
