# Changelog

## [Unreleased]

## [0.16.0-rc2] - 2027-01-02

### Added

- `request.respond_stream()` sends text or `bytes`: what the program sends
  decides the sink's item type. `stream.forward(stream.open(path)?, body)?`
  serves a file of any size.
- `client.post` and `client.request` take a stream of `bytes` as the body and
  send it as they read it, so an upload can be of any length: a file from
  `stream.open`, a pipe, a generator, or another response's `body_stream()`. A
  stream that fails gives the request up with `HttpError.BodyFailed`.
- `response.body_stream()` reads an HTTP response of any length as it arrives,
  as a `Stream<Result<bytes, fs.IoError>>`. In a page too. A body that it has
  taken is `HttpError.BodyTaken` to later reads.

### Changed

- Programs whose actors exchange many small messages use less CPU time on machines with many cores, up to half. The runtime now wakes one idle worker at a time to look for work, and that worker wakes the next one if more is waiting.
- A turn that starts many long computations spreads them over more workers, so they finish sooner. A worker that already has computations under way now leaves queued ones to workers that sleep.
- A forked task that waits, for example in `sleep` or an actor call, takes about a third of the memory while it waits: 24 MB instead of 65 MB for 10,000 tasks. This holds when the function that waits is called only by name from tasks, is not called in a loop, and has no loop of its own that runs without waiting.
- Copying a value of an `indirect enum` that holds only plain data no longer copies the whole tree. The copies share their nodes, so a program that walks or edits syntax trees runs faster and uses less memory; an interpreter that evaluates an expression tree took less than half the time. `hew check --show-costs` reports such a copy as `retain`.
- `hew pkg info` shows the Hew versions a package's newest version supports. When that version doesn't support the Hew you run, it names the newest one that does.

### Changed (breaking)

- If the supervisor of a `children` set ends while `spawn sup.set { … }` is in the
  new member's `init`, and that `init` fails all the same, the start answers
  `Faulted` instead of `Stopping`. That is so for a panic in its cleanup and for
  a deadline of its own that had already passed.
- `request.respond_stream()` returns `Sink<T>`, where `T` is `string` or
  `bytes`. Write the type where nothing is sent on the sink.
- `client.get`, `client.post` and `client.request` return once the response's
  headers arrive, and `body()` and `body_bytes()` wait for the body. A body that
  is slow, breaks off or is over 10 MiB fails that read instead of the request.
- A program whose `main` has returned ends when only the shutdown could still
  move it, also if a call or the stop of a supervisor is what waits for it.

### Fixed

- A panic in the cleanup of a cancelled `init` or `#[on(start)]` hook is reported
  and sets the exit status also when a supervisor was starting the actor. It was
  lost when a `terminate` or a shutdown cut the start of a supervisor, a restart
  or the start of a set member.
- On FreeBSD, `step` and `next` in gdb with the Hew helper no longer run past the next line when a thread starts during the step.
- When a program ends by itself, its `#[background]` actors end before the
  shutdown is announced. One that waited for it, in `os.wait_for_shutdown()`, on
  `os.shutdown_signal()` or in `accept()`, could run on, call `exit` and keep the
  `#[on(stop)]` hooks of other actors from running. An open server or connection
  no longer announces the shutdown early either. Where ordinary code waits for
  the shutdown, `#[background]` actors still see it, as with any shutdown.
- `hew check` and `hew build` no longer take minutes on a small program in which a recursive function walks a tree that holds closures, lists and maps.
- In a `rest_for_one` or `one_for_all` supervisor, a crash that no restart is left
  for no longer counts as one that restarts its siblings. While its
  `#[on(crash)]` hook runs, `restarted` on a running sibling returns at once and
  `stop` on one takes effect at once. Both waited for the hook. A `stop` of a
  permanent sibling needs a restart too, so the supervisor then gives up without
  waiting for the hook.
- Releasing two copies of a `Sink` at the same moment on two threads now always
  frees what they share. Sometimes neither did, which leaked the sink and, for a
  sink made with an encoder, the values the encoder holds.

## [0.16.0-rc1] - 2027-01-02

### Added

- `@hew-lang/browser-compiler` reports in `used_files` which project files a
  program imports.
- `@hew-lang/browser-compiler` can run a project's tests in a page, stream
  results in the `hew test` JSON format and replay a failure by name and seed.
- `std.cli` commands can name their positional arguments with
  `cli.required("INPUT", help)` and `cli.optional("OUTPUT", help)`. The parser
  refuses a missing one by name, and help lists them under "Arguments".
- `hew doc` documents the enclosing package when you omit the paths.
- `hew clean DIR` cleans a package or workspace from another directory.
- `hew.compiler` is an experimental package that compiles Hew to WebAssembly
  from inside a running program. `hew add hew.compiler` puts the compiler into
  the program, which then needs no Hew installation. Each compiler works in a
  process of its own with limits on time, memory and size. It can also hand the
  work to an installed `hew`, which optimizes with LLVM. The package does not
  work on Windows yet.
- In gdb and lldb, `hew-break NAME` breaks on a Hew function, method or handler
  and on every form of a generic one.
- In gdb and lldb, `hew-actor ID` shows the stack of an actor that waits, and
  `hew-actor ID COMMAND` runs a debugger command there.
- On Windows, a debug build carries a visualizer that shows the text of a string
  and the elements of a `Vec` in cdb.
- Editor completion offers the project's and the standard library's modules
  that a file doesn't import yet, and adds the import when one is chosen. A
  quick fix adds the import for a module that is used without it.
- The `hew eval` prompt keeps values on Windows. A variable, an actor or a
  closure from one line is there on the next, as on Linux and macOS, and
  Ctrl-C stops the line that is running rather than the prompt. The Windows
  archive carries `hew-live-host.exe` and `hew_native.dll` for it.
- `process.start(command, group: true)` starts a child in its own process group. Stopping or
  releasing the child, or the child exiting, ends every process in the group.
  Windows refuses it.
- `hew env --link-args` prints the runtime library and system libraries that a C
  program links with an object from `hew build --emit-obj`.
- A range becomes an iterator with `into_iter()`, so `(0..n).into_iter()` can be
  passed to `work.map` or used as any iterator.
- `concurrency.first_ok(calls, stagger: d)` starts the operations one at a time,
  each `d` after the last or as soon as a running one fails, so a second request
  goes out only when the first is slow or has failed.
- The HTTP client and server send and receive `bytes`. `client.request`,
  `client.post` and `request.respond` take text or `bytes`, and `body_bytes()`
  on a response or a request reads a body that is not text.
- `std.net.http.server` and `std.net.http.client` work in a program built with
  `--target wasm32-wasi --link=dynamic` and in the browser compiler. The page
  sends requests to the program through `@hew-lang/wasm-host`, the program
  reaches its own server at `localhost`, and other sites through the browser's
  `fetch` where the page and the site allow it. The browser must support
  WebAssembly JavaScript Promise Integration: Chrome or Edge 137, Firefox 153,
  or Safari 27. A program run by a WASI engine has no network, so the checker
  still refuses HTTP there.
- `instant` is its own type all the way through the compiler, so a trait can be
  implemented for it, for types that hold one such as `Vec<instant>`, and for
  `i64` beside it. `instant` also implements `Display`, so `now.fmt()` works.
- `hew explain`, `hew doc`, `hew query hover` and editor hover show the
  compiler's method signatures and descriptions for maps, sets, pipes,
  reference counts, ranges, generators and numbers.
- A registry can sign a proof for each version it accepts, and Hew checks it
  against that registry's keys. Hew carries the official registry's; list those
  of any other as `signing-keys` in `~/.hew/config.toml`. See
  [Registry proofs](docs/package-manifest.md#registry-proofs).
- `hew run` and `hew build` keep the programs they finish, so running or
  building an unchanged program again starts at once, with the same warnings.
  Set `HEW_CACHE` to move the kept programs, or to `off` to keep none, and use
  `hew clean --cache` to remove them.
- `std.deque.Deque<T>` holds any type, compares with `==`, iterates from front
  to back and converts to and from a `Vec<T>`.
- Every type that implements `Iterator` has all the iterator methods, with no
  import: your own types, generators, streams and strings as well as collections and
  ranges. Before, each iterator type had its own selection of them.
- A closure passed to a method of a blanket `impl<T: Bound> Trait for T` no
  longer needs its parameter types written out.
- `Pattern.capture` takes a group's index or its name.
- `template.Ctx.set` takes any value that implements `Display`.
- `quic.new_client(trust)` takes a `tls.Trust`, so a QUIC client can trust the
  bundled public authorities or its own.
- `fs.is_file` reports whether a path is a regular file.
- `mime.ContentType` names the content types a program sends most.
- TCP, HTTP, SMTP and WebSocket waits all take their limit the same way:
  `timeout: 5s` in the call.
- `hash.hmac` also computes HMAC-SHA-384 and HMAC-SHA-512.
- `binary.read` and `binary.put` carry any fixed-width number type, `u8` and
  `f64` included, and its type sets the width.
- `log.field` takes any value that implements `Display`.
- `std.encoding.value` reads and writes JSON, YAML and TOML documents of any
  shape with one `Value` type. The format is an argument, so a program can pick
  it while it runs: `value.parse(text, .Yaml)`, then `doc.stringify(.Json)`.
- `set`, `push` and `value.from` take a `bool`, `i64`, `u64`, `f64` or `string`
  directly: `doc.set("port", 8080)`. Implement `ToValue` and `FromValue` to
  store and read your own types.
- A TLS, WebSocket, HTTP or QUIC client can refuse servers that have no
  post-quantum key exchange: set `key_exchange` to `.PostQuantum` in
  `tls.TlsOptions`, or pass it to `client.get`, `client.post`, `client.request`
  or `quic.new_client`. See
  [Network security](docs/network-security.md).
- `hew tool batch` runs many `check`, `build` and `tool compile` commands in
  one process. Each line of input is a JSON request with a command line, and
  may name a directory and a time limit. A command gets the output and exit
  status that its own process would give it, and a crash in one leaves the
  others unharmed.
- `hew tool compile --opt-level 0,2` checks a program once and writes both
  levels, into the `O0` and `O2` directories below `--emit-dir`.
- `hew tool compile --link=dynamic` links the program against the shared Hew
  runtime, as `hew build --link=dynamic` does.
- `impl<T: Bound> Trait for T` implements a trait for every type that meets the
  bound. Only the package that defines the trait can write one, and it
  conflicts with every other impl of the trait at the same trait arguments. A
  dot call prefers the type's own methods.
- A trait method guarded by `where Self: ..` can be called through a `dyn` that
  names the bound, as in `dyn (Shape + Clone)`.
- The fields of a type such as `type Span(i64, i64);` can be used. `span.0`
  reads one, `span.0 = 4` replaces it through a `var`, and `let Span(a, b) =
span` takes both apart, as do `match`, `if let`, `let … else` and `for`.
  `:?` renders the value as `Span(1, 2)`. Before, such a value could be built
  but not read. In the editor, hover, completion, go to definition and find
  references work on these positions.
- A vector may hold values that contain a function, such as a record with a
  callback field, a variant, a tuple or an `Option`.
- A supervisor child's `wired_to` can fill a plain field, not only an `init`
  parameter: `child front: Front wired_to: { store };` sets `front`'s `store`
  field to the sibling `store`, and does so again after a restart.

### Changed

- On macOS, starting an actor, asking it once and stopping it takes about a
  quarter less time and half the heap allocations, and an idle actor uses about
  1 kB less memory. The locks in an actor's mailbox, cleanup and fault records
  no longer allocate.
- Taking a collection out of a record field or an enum payload, changing it and
  building the value again no longer copies the collection when nothing else
  holds it, so a loop over such an update is no longer quadratic.
- Actor calls that pass plain values such as strings, options, lists, maps, and
  records between actors without `#[max_heap]` run faster: a key-value store
  uses about 12% fewer instructions and a message pipeline about 15% fewer.
- Reads, writes and waits on sockets, files and pipes use cheaper locks. A
  small HTTP service runs up to 3% fewer instructions per request.
- Calling a function with a value that the caller still needs no longer copies
  the value unless the function keeps it. Before, `fields[2].to_int()` copied
  the field on every call because `to_int` returns it in an error.
- Comparing part of a string no longer copies it: `s[a..].starts_with(p)`,
  `s[a..b] == p`, `p == s[a..b]` and `!=` read the text in place when `p` is a
  literal, a constant or a plain variable or field. A Markdown renderer runs
  54% fewer instructions. The comparison also no longer counts against
  `#[max_heap(N)]`.
- Programs compiled with `@hew-lang/browser-compiler` run tight loops faster
  by using WebAssembly branches and local variables.
- `@hew-lang/browser-compiler` now includes the editor functions from
  `@hew-lang/wasm`. Playgrounds can load one WebAssembly module for editing
  and compilation. Reusing a `Compiler` across edits also reuses the checked
  standard library. Call `compiler.warm_up()` while the page loads to prepare
  the first run. Both packages reuse checked standard library declarations
  across editor requests.
- The browser compiler avoids redundant conversions when loops branch on
  comparisons and overflow checks.
- The browser compiler reports `E_NO_MAIN` for a file without a `main`, in place
  of an internal message.
- `std.cache.Cache` keeps its keys in one map instead of two. Reading and
  updating a cache takes about a third fewer instructions, and a large cache
  about a third less memory. Removing the last entry gives that memory back.
- Turning an integer into text, `f"{n}"` included, is faster.
- The compiler checks larger programs faster. A call whose closure takes an
  associated type, such as `pick(items.iter(), |x| x + 1)` for
  `fn pick<I: Iterator>(it: I, f: fn(I.Item) -> i64)`, no longer costs more the
  longer the program is: 200 of them in a program of 400 functions add 0.4 s to
  `hew check`, down from 4 s. The same goes for a method that a blanket impl
  gives a built-in type.
- An actor that waits for another costs less. The runtime checks that a
  handler's stack may be set aside each time it waits, and now remembers what
  that check found instead of walking the whole stack again. An HTTP job
  service runs about 22% fewer instructions, and a loop of small actor calls
  about 46% fewer.
- `hew check` and builds of larger programs use less processor time, because
  the compiler no longer searches the whole program for each library function
  and method call. Checking a 28,000-line project takes about a quarter of
  the processor time it did.
- Compiling a program takes 7 to 9% less processor time: the compiler no longer
  names intermediate LLVM values that nobody reads.
- On Linux, `hew` uses the mimalloc memory allocator, and on every platform it
  no longer counts its own allocations as a running program does. Compiling a
  small program takes about 10% less CPU, linking included.
- The compiler reuses ownership checks for functions that optimization leaves unchanged and prepares generic signatures only when a program needs them.
- gdb and lldb show enums, `Option`, `Result`, `HashMap`, `HashSet`, durations,
  characters and actor handles as Hew values. `hew-bt`, and `bt` in gdb, leave
  the runtime's frames out; `bt -no-filters` shows them all.
- A failure under `hew debug` selects the Hew line that failed.
- The launch configuration from `hew debug --print-config` loads the Hew helper,
  so an editor shows Hew values too.
- The editor renames a type's own method together with the trait method that an
  empty impl uses it for, and lists calls through the trait among its uses.
- A task or actor that waits briefly no longer gives its unused stack memory
  back to the system at every wait. A worker thread keeps it for the 32 turns
  that parked last, up to 16 KB each, and gives it back before it sleeps. Hew
  code that went deeper gives it back at once. What a native library used deeper
  in the stack, such as for a nested regular expression, is kept as well.
- A message handler that never waits runs directly, without the setup that a
  waiting handler needs. A program that sends many one-way messages takes about
  18% fewer instructions, and a worker pool about 10% fewer.
- Maps and sets whose keys are numbers, `bool`, `char`, `string` or `bytes`
  find an entry in one runtime call. Work that is all map lookups and inserts
  takes well under half as many instructions as before, and no lookup
  allocates memory for its own bookkeeping.
- One-way sends and repeated actor calls cost less processor time. A program
  that sends one message to many actors takes about 24% fewer instructions.
- Replacing or removing an item in a `Vec`, `HashMap` or `HashSet` no longer
  allocates when releasing the old value runs no code of yours and cannot wait,
  as with strings and plain records. Programs that sort, count words or keep a
  cache run 21 to 44% fewer instructions.
- Replacing or removing a value in a `Vec`, `HashMap`, `HashSet` or `Rc` inside
  a function that can wait costs less when releasing the old value runs no code
  of yours and cannot wait, as with strings and plain records. Closures, trait
  objects, streams, sinks and types with a `close` are released as before. Two
  example programs run about a quarter fewer instructions.
- `hew live` applies an edit to a large program much faster, because it
  compiles only the parts that changed. In a program of 9,000 lines an edit
  takes effect in about 1.5 seconds instead of 7.
- `hew test` starts sooner in a project with many test files. It looks for
  tests in several files at once and reads each source and the standard library
  once. In a project of 27,000 lines, a run after an edit to one module takes
  about a third of the time.
- `hew` looks up the path of each source file once in a build instead of once
  for each declaration, so checking and building a large program take less time.
- `hew test` notices sooner that a test has finished, which shortens a run of
  many quick tests by about a fifth.
- The language server checks open documents side by side and answers completion,
  hover and go to definition as soon as the document they concern is checked,
  without waiting for the other files that read it. Opening a file, or saving
  one the editor already showed, no longer checks its readers again. In a
  six-file project, errors after an edit to a shared file appear in 0.4 s
  instead of 1.8 s, and opening all six files takes 1 s instead of 6 s.
- Hover shows the documentation of enum variants, fields and machines, and of
  traits and constants from other files. A constant shows its value, and a
  machine reads as a `machine` with its states instead of as an `enum`.
- Two packages can add methods with the same name to a type. A call
  that sees both methods reports one error naming the providers.
- The new `extension_shadows_trait_method` lint warns when an extension hides a
  trait method from the type’s own package. Calls in that package still use
  the original method. Use `// hew:allow(extension_shadows_trait_method)` to
  silence the warning locally.
- The compiler and the language server do about a fifth less work to check a program, because they hash names with a faster function. Reports no longer depend on a random seed, so the same source always gives the same report.
- The compiler and the editor check large files and code that uses `HashMap` or
  `HashSet` faster. In a 1,092-line file, the editor shows errors about a fifth
  sooner after an edit.
- Long functions compile faster. The compiler listed the variables that hold a
  value afresh at every step of a function, so its time grew with the square of
  the function's length. An unoptimized build of a program whose `main` has
  3,200 lines takes 3.7 s, down from 8.1 s.
- `hew doc` leaves a directory's test files (`*_test.hew`) out of the pages.
- A call refused because the program is shutting down, for example after
  Ctrl-C, says so instead of naming only the local node.
- Dropping a list of strings or byte buffers takes about a third of the work it
  did, and `split` on a one-byte separator no longer grows its list as it goes.
- On Linux and macOS, the system itself refuses sockets and new processes to a
  running `[[generate]]` program, whatever code asks for them.
- A `[[generate]]` program that reaches the network, a process, the environment
  or another input it did not declare is now also stopped while it runs, with
  `E_GENERATE_HOST_OPERATION`.
- An HTTP server uses less processor time per request. It turns the method, the
  address and the headers into strings only when your program reads them.
- Reading a character of a string by position, with `s[i]` or `s.get(i)`, no
  longer calls the runtime when the string is ASCII. A small HTTP service runs
  7 to 9% fewer instructions per request.
- Reading and copying a `json.Value` shares the document instead of duplicating
  it, and strings of up to 22 bytes need no separate allocation. Reading one field
  no longer costs more in a larger document. A shared value is copied only when
  it is edited.
- `json.Value.keys()` counts one slot per key against `max_heap`, not at least
  four.
- Decoding and encoding typed JSON values with `std.encoding.json` is faster
  and allocates less memory.
- A deterministic test or generator can call a function it took from a list, a
  map, a generator or an actor's state. The call is refused only when a
  function that the program makes does I/O that the test can't schedule.
- A native prebuilt may now have 32 MiB, and 256 MiB unpacked, instead of
  10 MiB and 64 MiB. It is also compressed harder. A source archive keeps its
  limits.
- An idle actor takes a third less memory: 100,000 small actors use 186 MB
  instead of 284 MB.
- `hew build` and `hew run` finish sooner: Hew looks for the C compiler and
  linker while it generates code instead of afterwards.
- Updating a map entry in place (`m[k] += 1`, `m[k].field = ...`, `HashMap.update`) is faster when no other value shares the map.
- Creating and releasing closures costs less, most of all closures that capture nothing. Counting words with `HashMap.update` takes about 16% fewer instructions.
- Programs that update maps with string or number keys run faster: a word count
  takes about 19% fewer instructions, a CSV report about 10% fewer, and a
  key-value store about 4% fewer.
- Sending a record or an enum that holds text or bytes to another actor does
  less work. A query loop that returns 64 rows runs about 16% fewer
  instructions, and one that returns 8 rows about 8% fewer.
- A string of one ASCII character made while a program runs, such as `f"{c}"`, `text[i..i + 1]` or a single digit, no longer allocates memory or counts towards `#[max_heap]`. Parsing a CSV file makes about 90% fewer allocations.
- `hew pkg install` stops at a package version made for an earlier Hew, with
  `E_PKG_COMPILER_RANGE`, where it used to install an even older version that
  states no upper limit. It still goes back to an older version when the newest
  one needs a newer Hew. An error inside an installed package names the Hew
  series the package was made for, when that is an earlier one.
- `hew pkg publish --local` needs no signing key.
- `hew build` and `hew check` work on a workspace's packages at the same time.
  Their messages still appear package by package.
- On multicore machines, `hew build` now checks and optimizes independent
  functions in parallel in larger modules. Diagnostics stay in source order.
- Messages to actors cost less when they carry plain values, such as records of
  numbers, or need no reply. A pool that asks workers with small records takes
  about 6% fewer instructions, and one-way sends about 10% fewer.
- Waiting for I/O and timers no longer clears a buffer first. Requests to a
  small HTTP service that wait for a socket or a timer run 2 to 6% fewer
  instructions.
- A call to a function that an imported module declares without `pub`, written
  without the module's name, says so and how to reach it. It said only
  "undefined function".
- Reading the next item from a generator, such as a line from `lines()`, no
  longer sets up a wait when the item is ready. A program that reads a text
  file line by line takes about 10% fewer instructions.
- When a registry does not answer, the error of `hew pkg` says so and tells you
  whether the package is in your cache, where `--offline` can use it.
- When a registry does not answer, `hew pkg` also asks its mirror for prebuilt
  native libraries. The install used to fail.
- Workspace packages and commands in one `hew tool batch` share the checked
  standard library for each target. Each compile reads the files it reaches
  and picks up edits to them.
- Repeated checks and rename checks in the language server reuse parsed
  standard-library files, signatures, checked bodies, type facts and lowered
  items. Each request reads only the standard-library files it reaches.
  Edits on disk and unsaved changes in the editor take effect on the next
  check.
- Short strings made by `f"..."` or by appending take less memory: a list of a million such strings takes about 20% less, and a `#[max_heap]` actor is charged for less spare room.
- `find` and `find_from` on strings are faster, most of all in long text:
  searching 100 KB takes a small fraction of the work it did.
- Programs that make many short lists run faster. A list literal, a short
  slice, or the result of `split` or `lines` keeps up to 64 bytes of elements
  with the list itself, which saves an allocation. A merge sort takes 37%
  fewer instructions. An empty list of small elements takes up to 32 bytes
  more.
- Hew starts faster on small programs by checking ordinary functions and methods
  in the bundled standard library as the program needs them. Checking a standard
  library source file directly still checks every body.
- Linker names for closures and generators now follow their position within the
  enclosing function. Editing an unrelated function no longer renumbers them.
- `hew check` and builds of a program that imports a standard library module
  are a little faster: Hew checks only the library functions that the program reaches,
  in every module instead of only the ones each program loads.
- Hew reuses source ownership information during each check, reducing the
  time spent resolving standard-library imports.
- `std.log` writes `Info` and more severe messages without being configured.
  Before, it wrote nothing until `log.setup()` or `log.set_level` was called.
- `Stream<bytes>.lines()` and the line readers built on it find line ends
  faster and no longer slice the unread bytes for every line. A program that
  reads a CSV file line by line runs about 7% fewer instructions.
- Splitting a string on a one-byte separator such as `,` is faster. A program
  that splits the rows of a CSV file runs about 6% fewer instructions.
- Creating, splitting and decoding strings takes less work, and each string
  uses 16 bytes less memory. A program that reads and splits lines of a text
  file takes about 17% fewer instructions.
- A reply to a waiting actor or task wakes its worker thread only when that
  thread sleeps. Before, every reply made a system call.
- A task no longer unwinds its whole stack each time a worker takes it up. A
  small HTTP service that answers each request in a task needs about 18%
  fewer instructions.
- `hew run`, `hew test` and `hew eval` load the shared Hew runtime instead of
  linking a copy of it into each temporary program, so small programs start
  sooner. Programs with native libraries and `-g` builds still get their own
  copy, as does every program `hew build` makes by default.
- `hew test` compiles only the test files whose sources changed since the last
  run, and still runs every test.
- A program that walks or builds text by character takes about 40% fewer instructions.
- Finding the next timer no longer walks every slot of the timer wheel. A
  small HTTP service runs about 4% fewer instructions per request, and one
  that sleeps in each request about 9% fewer.
- Waiting for an actor's reply or a task costs less: a pool that asks workers
  with small records takes about 7% fewer instructions, and a web service about
  3% fewer.
- Sending to a typed pipe with free space, and reading one that holds an item,
  takes about half the time it did.
- `hew run` and `hew build` rebuild a large program faster after an edit,
  because they reuse the machine code of the parts that did not change.
- The compiler builds large programs faster. After an edit, a program of
  26,000 lines builds in about a quarter less time.
- Reading an element of a `Vec` of plain records, tuples or enums no longer
  calls the runtime, and writing or appending one is cheaper, as was already
  so for numbers. The ray tracer example runs 30% fewer instructions.
- Loops that update numbers in a `Vec` are faster: a matrix multiplication takes about
  30% fewer instructions.
- On Windows, building a program again from the same sources writes the same
  executable: it no longer holds the time of the link.

### Changed (breaking)

- `#[deprecated]` on a type is refused with `E_UNKNOWN_ATTRIBUTE`. It was
  accepted and had no effect. The `deprecated` wire field modifier is unchanged.
- The wire field qualifier `since N` and the `min_version` argument of
  `#[wire(...)]` are removed, and an unknown argument on a wire type is refused
  with `E_ATTRIBUTE_ARGUMENT`. `hew wire check` compares schemas by shape.
- **`std.encoding.base64.decode` rejects non-zero trailing padding bits.**
  Inputs whose final Base64 quantum carries non-zero unused padding bits
  (RFC 4648 §3.5) now return `DecodeError.InvalidPadding(index)` instead of
  silently discarding those bits.
- **`std.text.semver.matches` returns `false` for empty or blank requirements.**
  Requirement strings with no comparators (such as `""`, `"   "`, or `",,,"`)
  no longer match every version vacuously.
- **`std.net.broadcast_except` and `hew_tcp_broadcast_except` removed.**
  Removed the process-global TCP broadcast helper that wrote synchronously to
  every open TCP socket across actors.
- Pages that serve individual files from `@hew-lang/wasm-host` must also
  serve `stack.js` beside `index.js`.
- `@hew-lang/wasm-host` now reports exhaustion of the engine's call stack as
  `StackOverflow (215)` on stderr with exit code 1. Applications that handle
  traps should update their result checks.
- `hew test` runs tests natively and no longer accepts `--engine`. Remove
  the option and its value from scripts and saved replay commands.
- `hew_compile::check_file` and `check_program` also check ownership and
  effects. Broken compiler contracts and layout limits have their own
  diagnostic codes. See the
  [migration notes](BREAKING.md#hew-0160).
- `std.net.ipnet` applies the same address rules inside a CIDR as outside one.
  It refuses leading zeros in IPv4 octets, and an IPv6 `::` that stands for no
  group.
- Ctrl-C and SIGTERM run the `defer`s and closes of a program that uses no
  actors or tasks. Such a program used to end at once and skip them. A second
  Ctrl-C still ends it at once.
- `cli.ValueKind` gains `Required` and `Optional`, so a `match` that lists every
  kind needs arms for them.
- `stream.Codec.decode` takes `var self`, so a codec can remember how far it has
  searched. `Lines` and `Slip` do: a 200 KB SLIP frame that arrives in 100-byte
  pieces decodes in 0.07 s instead of 1.6 s.
- `stream.Lines.new(max)` sets the longest line it accepts, 1 MiB by default.
  `Lines.new()` and `Slip.new(max)` replace the `Lines {}` and `Slip { max }`
  literals.
- A type meets a trait only through an `impl Trait for Type`. Methods that match
  the trait's by name no longer count on their own. The impl can be one line:
  `impl Labelled for Card {}` uses the `label` that `Card` already has, also when
  the trait has a default for it. The error names the line to write, and
  `hew fix` adds it when the type and the trait are in the same file.
- A test without `#[real_time]`, and a program under `hew run --deterministic`,
  is also stopped while it runs if it reaches the network, a process, standard
  input, a descriptor or a signal. See
  [BREAKING.md](BREAKING.md#hew-0160).
- Every mistake that reported `InvalidOperation` now has a diagnostic code of
  its own, in calls, actors and messages, tasks and `select`, traits and
  declarations, collections, patterns and literals. `hew explain CODE` shows an
  example and a fix. The [migration notes](BREAKING.md#hew-0160) list
  the codes.
- `len_zero_comparison` now also warns on `HashMap` and `bytes`. Builds that
  deny the warning may need to use `is_empty()`.
- The C function `hew_process_start` takes the options, environment and process
  group that `hew_process_start_with_options` took, and replaces it.
- A module using an inherent method added by a third package must import
  the module providing that method. See [the migration notes](BREAKING.md#hew-0160).
- Rust hosts matching `LintId` or `MethodSelection` exhaustively need new
  arms. See [the migration notes](BREAKING.md#hew-0160).
- A program that replaces a prelude impl, such as `Display` for `bool`, no
  longer changes standard library code that names the type itself. Generic
  library code used with the type still picks the replacement.
  See [the migration notes](BREAKING.md#hew-0160).
- `hew eval` with lines piped into its prompt exits 1 when one of them failed.
  The lines after it still run.
- Entries of a `HashMap` or `HashSet` are placed by every bit of the key's hash.
  The order in which a loop, `keys()` and `values()` visit them differs from
  earlier versions; it is still unspecified, and still the same on every run and
  in the browser.
- The C function `hew_string_hash_fnv1a` is replaced by `hew_string_hash`, which
  takes the state to start from.
- `client.get`, `client.post` and `client.request` return a response whose body
  is not UTF-8. `response.body()` reports `InvalidUtf8` instead of the request.
- `codec.build_response`, `codec.response_text` and `codec.response_json`
  refuse a non-empty body on 1xx, 204, 205 and 304 responses with
  `BuildError.InvalidField`, omit `Content-Length` on 1xx, 204 and 304 (205
  keeps `Content-Length: 0`), and omit `Content-Type` when `content_type` is
  empty, in line with RFC 9110.
- `std.net.http.codec` reads messages that arrive in pieces with
  `request_reader()` and `response_reader()`, which replace `over_limit`,
  `request_complete`, `response_over_limit`, `MAX_READS` and
  `CLIENT_MAX_READS`. A character may be split over two reads, a body of up to
  the size limit may arrive in 1 KB pieces, and headers are read once however
  many reads they take.
- Rust crates that match on `hew_types::ResolvedTy` handle its new `Instant`
  variant.
- `std.crypto.jwt` no longer accepts tokens whose `crit` header names an
  extension.
- Text diagnostics identify a lint in the header, including when promoted to
  an error. Paste the header into `hew explain` to look up the lint.
- A `match` on an enum that is read again copies only the payloads its arm
  binds. It copied the whole enum, so an authored `Clone` ran for payloads no
  pattern named, even in a match that only tested the variant. This covers
  variables, fields of `self`, captures and actor state. A match with a guard,
  or with an arm that names the whole value, still copies it.
- A record or tuple `match` copies each part once, for the arm that binds it.
  It copied each part twice, so an authored `Clone` ran twice and
  `strong_count()` counted one holder too many, and it copied parts that only
  other arms bind. A match with a guard still copies the parts its arms name
  before the guards run.
- `math.clamp` works for any ordered type, such as `u8`, `f64` or `duration`,
  and returns the value itself. Reversed bounds panic. `math.MathError`, which
  only `clamp` returned, is gone.
- `hew test` checks the whole directory module even when selecting one file.
  As in `hew check`, tests in the same module must have distinct names.
- A native package whose Rust crate uses the `hew-cabi` of another Hew release
  is refused with `E_NATIVE_ABI`.
- `--no-typecheck` is a flag of `hew check` only. `hew build`, `hew run` and
  the other commands refuse it as a usage error that names `hew check`, and
  leave it out of their help. Compiling a program needs its types.
- Every NaN reads as one value: `to_bits()` returns `0x7FF8000000000000`,
  `is_sign_negative()` is false, `math.total_cmp` puts NaN last and equal to
  itself, and any two NaNs match in structural `==`, `HashMap` keys and
  `HashSet`. The sign used to depend on the processor and on constant folding,
  so a set could hold two NaNs and a sort could put NaN at either end.
- `hew pkg` signs packages with ML-DSA-65 and Ed25519 together (RFC 10073), and
  publishers need a new key. See [BREAKING.md](BREAKING.md#hew-0160).
- `hew pkg install` refuses every set of packages that depend on each other in a circle. It missed some circles that go through an optional dependency. See BREAKING.md.
- A `let`, tuple, record or nested pattern moves the parts it binds out of a
  variable that is not read again, as a `match` on an enum variant already did.
  An authored `Clone` no longer runs there, and `strong_count()` no longer
  counts the variable as a second holder.
- `hew env --link-args` quotes linker arguments for pasting into a shell
  command or expanding in a Make recipe. See [linking](docs/linking.md).
- `ActorError.Refused` carries the reason given to `call.refuse`, for calls,
  streams and callers on other nodes. Match `.Refused(reason)` to read it. Code
  that builds the error passes a string.
- The runtime no longer reports `registry.conflicts_total`, which always read
  zero. See the migration entry in `BREAKING.md`.
- The browser runs Hew programs only as compiled WebAssembly. The sandbox VM
  (`@hew-lang/sandbox-vm`) is gone, and `@hew-lang/wasm` provides editor
  analysis alone.
- In `@hew-lang/wasm`, `isize` and `usize` are 32 bits, as they are in the
  programs a page compiles.
- A restart delay (`backoff`) no longer keeps a program running after a shutdown
  request, such as SIGTERM, unless other work is still going on. A service whose
  child kept failing in `init` under a long backoff used to ignore SIGTERM until
  the restart budget was spent. The child's crash then makes the program exit 1.
- Rust compiler hosts now use shared module item lists, signature tables and
  lowered functions.
  Library modules, files and declarations have reserved
  number ranges in compiler inspection output. See [the migration notes](BREAKING.md#hew-0160).
- An `if`, `if let` or `match` statement whose branch would drop a value is
  `E_BLOCK_STATEMENT_VALUE`, the rule other block statements already follow.
- A handler whose parameter or reply type can never be sent, such as `Rc<i64>`,
  is `E_NOT_SEND` at its declaration, not only where it is called.
- A second `#[on(crash)]` hook is `E_DUPLICATE_HOOK`; it used to be accepted.
- A function declared `-> Never` must not reach its end.
- An unknown attribute on an `import` or a `macro` is `E_UNKNOWN_ATTRIBUTE`; it
  used to be ignored.
- A macro pattern whose capture can be followed by a token it does not permit is
  refused when a repetition stands between them, too.
- `value is TypeName` is gone. It was always true.
- `Deque` is a value, as `Vec` is, instead of a handle to a native queue of
  `i64`. Popping an empty one returns `None` instead of trapping.
- **Errors in `std` print their variant's name first.** `f"{error}"` reads
  `InvalidCapacity: -1 (must be >= 0)` or `Connect: …` for every error enum, so
  a log line carries the name a `match` uses. `cli.ParseError` keeps its
  wording for a program's users.
- The standard library's `…Methods` traits, such as `net.ConnectionMethods`, are
  gone. Their methods belong to the types, so calls don't change.
- `std.iter` has only methods: `iter.map(it, f)` is `it.map(f)`.
- `scanner.Scanner` is an iterator of its lines or words.
- `std.text.regex`, `std.text.template`, `std.time.datetime` and
  `std.encoding.xml` lose functions that repeated another one.
- `std.net`, `std.net.http`, `std.net.smtp`, `std.net.websocket`,
  `std.net.quic`, `std.process` and `std.fs` have one function per operation.
  The payload's type, the connection's security, the response's content type
  and the child's options are arguments.
- `net.connect` refuses a malformed address with `InvalidArgument` before it
  looks up a name.
- Several standard library modules had a function for each variant of one task.
  Each now has one function, and the variant is an argument that a program can
  also choose at run time. This changes `std.crypto.hash`, `std.crypto.jwt`,
  `std.crypto.password`, `std.encoding.base64`, `std.encoding.binary`,
  `std.encoding.compress`, `std.encoding.csv`, `std.encoding.hex`,
  `std.encoding.markdown`, `std.fmt`, `std.log` and `std.net.mime`.
- `markdown.to_html` removes raw HTML and unsafe links unless it is told that
  the source is `.Trusted`.
- `std.encoding.json`, `yaml` and `toml` hold only the typed `encode` and
  `decode`. Their `Value`, `parse` and constructors are in `std.encoding.value`.
- `stream.forward_io` is renamed to `stream.forward`. The earlier `forward`, for
  a stream whose items cannot fail, is removed.
- Strings are laid out differently in memory. Rebuild native packages against
  the `hew-cabi` of this release.
- `split` and `lines` return a vector without spare room, which is what
  `#[max_heap]` charges for it.
- `stop` on a supervisor waits only for the crashes it met. A child that crashes
  later is not started again unless one of the restarts under way takes it
  along. Its crash then makes the program exit 1, and the report says why.
  Children that kept crashing used to hold the stop until the restart budget was
  spent.
- The fields of `StringIter` are private.
- `tls.TlsOptions` has a `key_exchange` field, and the C function
  `hew_async_http_send` takes one more argument. See
  [BREAKING.md](BREAKING.md#hew-0160).
- A trait method with a `where Self: ..` clause can be called through `dyn`
  only when the `dyn` type itself names the bound. A type that does not satisfy
  the clause can become a trait object of the trait again.
- A call that uses an impl whose conditions its type does not meet is refused
  with `E_TRAIT_BOUND` at the call.
- `hew check` refuses a call that needs more than 1,024 versions of generic
  actors, or of generic actor methods, as `hew build` does.
- A wait that `#[nowait]` forbids has the code `E_NOWAIT_SUSPENDS`.
  `TypeErrorKind` gains `NowaitSuspends` and `ClassError` gains
  `ImplConditionUnmet`.
- A field, variant payload or type alias must meet the bounds of the generic
  types it names, as a function signature must.
- Hew warns about each unused name in a selective import. `hew fix` removes
  the unused names and keeps imports needed for method calls and operators.
  Editors can remove unused imports in a single code action.
- `hew_cabi::value::HewValueLayout` has a new `release_flags` byte. Rebuild
  native libraries that describe their own value types.

### Fixed

- `hew node admit --key` checks the authority and the region before it creates a
  node key, so a refused admission leaves no key file behind.
- Deep recursion in a browser can now unwind through `defer` and resource
  cleanup and reach an actor's crash hook, monitors and supervisor. A
  `StackOverflow` report names the function entry that ran out of stack.
  The browser compiler also uses fewer stack frames for ordinary calls.
- Deep recursion in a program that uses HTTP in a page now runs `defer`,
  resource cleanup and supervisor restarts in Chromium and Firefox too, when
  the browser compiler built the program.
- The browser compiler suggests a standard library module for an import that
  names none, as `hew check` does. `import std.net.http;` now lists the modules
  in that folder.
- A cache was unusable after a fault while it stored an entry, such as a
  refused allocation in an actor with `#[max_heap]`. It keeps working now.
- Casting a value that already has an error, such as an out-of-range literal or
  an undefined name, no longer adds "cannot cast `<error>`".
- The checker reports vector reads that the compiler cannot build, inherent
  methods on built-in types, and lambda actors that capture or call their own
  handle, each at the place in the source. These used to appear only after type
  checking, or as a compiler fault.
- `hew check` refuses an enum with more cases than the compiler can represent,
  as `hew build` does.
- Building a source with nothing to compile says how to export a function or
  check a library.
- `hew fix` and editor quick fixes can simplify Boolean branches, redundant
  scalar clones, redundant `else` clauses, simple option matches and indexed
  loops over scalar values. They can spell out invisible characters in comments.
- Spelling errors point to the affected name. The checker suggests methods
  from generic bounds, identifies unknown machine states and explains when a
  task needs `await`. A conflicting wire number points to its own member and
  leaves the following declaration intact.
- After an upgrade of Hew, the first build of a package with a prebuilt library
  needs the registry. Without a network it now names the package and says to
  build once online, where it showed only an address.
- `hew pkg publish` says why it refuses a file name such as `aux.hew`, and
  reports a signing key that it cannot read as a file problem instead of a
  missing login. On Windows it says what to do about a key that is a link.
- The installers and the Linux packages include `THIRD-PARTY-LICENSES`.
- When `hew build -o` cannot write the output, it names the file, explains why
  and suggests how to choose a writable path.
- `hew build` and `hew run` honour Ctrl-C during a native Rust build even
  when Cargo exits before Hew checks for the interrupt.
- Releasing a long chain of values that run a `close` takes no stack for each
  link. A chain of some 50,000 `Rc` cells, lists, maps or `dyn` values that
  each ran one ended the program with a stack overflow.
- After Ctrl-C, a program with unrecovered actor crashes reports
  `hew: 1 unrecovered actor crash`. It said `exiting 1` before, although the
  signal ends it and a shell shows status 130.
- `hew debug attach` explains when a program lacks debug information and
  shows how to rebuild it with `-g`. It still attaches and sets the fault
  breakpoint when the debugger can resolve it.
- `hew debug` finds the checkout's debugger scripts when a debug compiler
  lives in an external Cargo target directory. LLDB's `hew-break` and
  `hew-break-receive` resolve qualified source names in the program.
- Native panic traces distinguish function declarations from the failure
  site. `HEW_BACKTRACE=full` includes the addresses of named frames and the
  image base for `hew debug symbolize`.
- An unsupported `hew build -g --split-debug` on macOS or Windows leaves
  the previous executable intact.
- In programs built with `-g`, debuggers list loop and pattern variables only in their own scopes. When two `match` arms bind the same name, each arm shows its own value.
- A debugger that stops at a program's fault names the frame `hew_fault_raise`
  with an optimized runtime too, instead of a function inlined into it.
- `hew-actors` and `hew-break-receive ACTOR` work. `hew-actors` lists each actor
  with its state, handler, wait and mailbox.
- In an optimized build with `-g`, a debugger can break on an actor's handler
  by name or line, and its stack traces name the handler.
- A debugger shows an actor's fields inside its handlers and a closure's
  captured values inside its body.
- Stepping through an unoptimized program stops once on each line and ends at
  the function's closing brace. It no longer returns to an earlier line or
  steps onto the next handler's declaration.
- A breakpoint on the first line of a handler is one location, and the resumed
  part of a function that waits is named after the function.
- A local that holds the result of a call that waits shows its value from the
  next line on, not one line later.
- Stepping past a `yield` leaves the generator instead of returning to its
  first line.
- With the Hew helper in gdb and lldb, a step out of a handler ends on the next
  line of the program that runs instead of in the runtime, and `step` goes into
  a closure instead of over it.
- Stepping through a closure whose last line only names a value no longer visits
  the closing brace before that line.
- On Windows, a debugger can read an actor's fields, a closure's captured
  values and the locals of a function that waits. It used to call them
  unavailable.
- On Windows, a debugger's stack trace names the code that starts a handler
  instead of giving it a neighbouring function's name.
- On Windows a local shows its value from the first instruction of the line
  after its `let`.
- Comparing, hashing or printing with `{:?}` a value nested very deeply, such
  as a chain of 300,000 records that each hold the next in a vector, no longer
  overflows the stack.
- In the browser, a handler that calls `terminate` on its own actor and then
  returns without waiting now delivers its reply, as it does natively. The
  caller got `Dead` instead.
- In the browser, a handler that terminates its own actor and then spawns
  another ends cancelled when the new actor's `init` waits, as it does natively.
  It ran to its end.
- Under the deterministic driver, virtual time no longer passes the end of a
  `#[background]` child that the restart of an ordinary child or the stop of a
  supervisor waits for. A `sleep` could end before a shorter `backoff`, and a
  shutdown deadline could cut a restart that had seconds left.
- Requests that wait for a check no longer keep the language server from reading
  the next keystroke or a cancellation.
- The editor offers missing fields in record literals and enum variants at
  the start of match arms. Deleting a member name before a binary operator
  keeps the receiver available for completion.
- Editor completion offers the members of a value, type or module after a
  half-typed name, the variants of the expected enum after a leading dot, the
  types in scope where a type is written, and a module's public names inside
  `import module.{ }`.
- Completion lists local names first, then the file's own and imported names,
  then the library's, with keywords and snippets last. Imported modules are
  offered by name.
- The compiler costs in an editor's hover belong to the code under the cursor,
  and each is listed once.
- Neovim, Helix and other editors that can request errors as well as receive
  them show each Hew error once instead of twice.
- Editor hover describes the name under the cursor instead of the expression
  around it: variants and bindings in patterns, `.Ok` and `.Err`, constants,
  type parameters, traits, modules, and the names in an import. Signatures show
  their `self` receiver and generic parameters with their bounds, and a type
  lists its fields and variants in the order it declares them.
- Hover shows nothing for a name whose type the compiler could not determine,
  instead of `<unknown>` and an internal note.
- Go to definition and rename no longer land on a field's name written in a
  comment beside its declaration.
- Semantic colouring in editors tells modules, fields, enum variants, methods,
  parameters and type parameters apart from variables, functions and types, and
  colours the code inside an f-string.
- `hew doc` and `hew explain` show the `self` receiver of the methods the
  compiler provides, as they do for every other method.
- The language server omits reference counts on tests, benchmarks, `main`
  and periodic receive handlers. Test run and rerun commands remain available.
- Import completion and spelling hints skip builtins and internal standard
  library modules. Explicit imports still work.
- The editor no longer suggests names inside comments and strings.
- Rename checks the editor's existing analysis against the open versions and
  freshly resolved files. It shares checked dependencies when proving an edit
  and checks independent importers concurrently. Opening a folder inside a
  larger Hew checkout keeps the workspace index in the folder you opened.
- `hew fix` and editor quick fixes can now apply the `is_empty()` suggestion
  for length comparisons. They keep the receiver and skip edits that would
  remove a comment.
- `hew explain len_zero` suggests `len_zero_comparison`. Lint searches accept
  hyphens as well as underscores, and a qualified method name no longer
  prompts suggestions for unrelated error codes.
- An assignment written as a `match` or `select` arm, such as `.None => x += 1`,
  is reported as one, with a fix that adds the braces. `hew fix` used to insert a
  comma.
- The crash report of an actor that ends because a linked actor crashed names
  that actor.
- A `var` parameter of a type that cannot be copied, such as a generator, no
  longer stops the compiler with an internal error when the body has an `if` or
  a loop. Replacing such a parameter inside a loop is an ownership error.
- Find references in the editor lists every use in the workspace, including
  those in files that aren't open and in the test file beside a module. It no
  longer lists methods and fields of other types that only share the name.
- Find references and `hew query refs` on a trait's method list the methods
  that implement it and the calls that reach it.
- A generic type that holds itself with other arguments, such as
  `type Chain<A, B> { first: A; second: B; rest: Vec<Chain<B, B>>; }`, is
  `Send`, `Sync`, `Clone` and so on when its parts are. The compiler could
  refuse `Chain<i64, (i64, i64)>` although it reaches only two types.
- When a call on a generic parameter finds no method, the error suggests the
  bounds that would supply it. A misspelt bound gets that advice at the bound,
  and the calls it breaks are not reported again.
- A name used after its block, loop or match arm ends points back to where it
  was declared.
- A `machine` with an error no longer makes its constructors look wrong.
- When a closure's parameters do not match the function it is passed to, that
  error comes before the ones inside the closure.
- Reading a consumed value inside a closure no longer also advises moving it.
- A renamed trait method is one error that names both the old and the new
  method, instead of one missing and one extra.
- A variant written without its payload, such as `ActorError.Refused` or
  `Option.Some`, says what it needs and shows the form to write. These errors
  no longer show a name with `::` in it.
- `hew-wasm-run` names a file it cannot read or that is not WebAssembly, and
  exits 2, instead of printing a stack trace.
- `hew fmt` formats a list whose last item is an open range, as in `[1..,]`. It
  refused these files. `hew check` now explains `[1..]` as an open range that
  needs an end, where it said that an expression was missing.
- `hew eval` reports a temporary-directory or startup failure and exits
  non-zero, and reports non-symbol link errors as they are.
- Building a package's `[native]` sources reports non-permission directory
  errors at the package path instead of falling back to the temporary directory.
- Atomic file writes remove their temporary file when writing or syncing fails.
- A generator that yields inside a `scope` of its own, or that forks, follows
  the cancellation of whoever reads it, as any other generator does. In 0.15.0
  it stayed tied to its first reader, so the next read after that reader failed
  or ran out of time reported the failure too.
- A `[[generate]]` program can't call `sign.generate()`: a fresh random key
  differs on every run, so the files it writes would too.
- A `hew generate` program that sleeps or waits for a timer fails with a report
  that time does not pass in a generator. It named only work that cannot
  arrive, and an actor's line promised a wake that never came.
- A generator can yield a function or a closure through a written function
  type, as in `gen fn steps() -> fn(i64) -> i64 { yield plus_one; }`. It used
  to end in an internal compiler error.
- `isize`, `usize` and `()` can be `HashMap` keys and `HashSet` elements. They
  were refused by name, and passing them to a generic function with a `Hash`
  bound ended in an internal compiler error.
- Completion offers an enum's variants right after the dot in
  `shade == .`, before the first letter of a name is typed.
- A statement that ends in an operator, or in a `.` for a variant that has no
  name yet, is one error instead of up to four. The rest of the function keeps
  its types, so completion and hover go on working around it.
- A `handle` block may end in an expression that makes a temporary value, as in `handle _ { f"{names[0].len()}" }`. It stopped the compiler with an internal error.
- Keys that somebody chose to collide no longer slow a `HashMap` or `HashSet`
  down with the square of their number. Inserting 40,000 such keys, 360 KB of
  text, took 13.6 seconds and now takes under a tenth of a second. A map that
  such keys crowd rearranges itself once by a secret of the process, so its
  order then differs between runs; every other map keeps the same order on
  every run. Keys to which your own `impl Hash` gives the same number still
  collide.
- Filling one large `HashMap` or `HashSet` from a loop over another no longer
  slows down with the square of its size. Copying 1.4 million integer entries
  this way took 68 seconds and now takes half a second. Keys whose hashes share
  their low bits, such as whole numbers stored as `f64`, had the same problem.
- A `GET` or `HEAD` request no longer fails with `Protocol` when the server closes a kept connection just as the request goes out. The client sends it again on a new connection.
- When several imported modules export a name, Hew suggests each module once
  in import order.
- On Windows, installing Hew into a different folder now puts that folder in
  the old one's place on your PATH. Before, the old `hew` still ran, with the
  new release's standard library.
- Ctrl-C just as `hew run`, `hew debug` or `hew test` starts to compile no
  longer sometimes leaves an empty temporary directory behind.
- The help for looping over a generator that a function only borrows names the
  parameter, as in `consume g: Generator<string, ()>`. It named a variable of
  the compiler's own.
- The error for a `match` that doesn't cover every value now lists every missing
  case at once, so its quick fix completes the match. It could leave out cases
  of a variant that some arms already matched, and suggest an arm that takes a
  nested tuple or record apart where the language doesn't allow that.
- `hew test` runs inline tests with their module.
  Tests and documentation examples can use private helpers in peer
  files, including in examples on methods, fields and variants. Diagnostics,
  failures and coverage point to the original file and line.
- `hew test --doc` expands macros in statements, declarations and `main`
  in Markdown and Hew doc comments. Expansion errors point to the authored line.
- Expanding a macro in the REPL keeps earlier mutable bindings writable.
- A native package built from source against another release's `hew-cabi` could
  link without a message and then corrupt memory.
- `hew test` over several packages with Rust code no longer fails with
  `E_NATIVE_TOOLCHAIN` when the pinned Rust version is missing. The packages
  now install it once instead of all at the same time.
- Nested scopes and generators cost the same at every depth. Each level used to
  subscribe to the cancellation of every enclosing level, so a nest of N levels
  did N squared work: 400 nested scopes that each fork a task took 147 million
  instructions and now take 9 million. An authored `Clone` that enters a scope
  at each link no longer pays for every level it is nested in.
- A `scope ... handle failure` in a branch that is not taken costs nothing. A
  function that contained one used to open a scope on every call.
- On Linux before 6.13, every coroutine stack has a guard page while the
  process has memory mappings to spare, up to an eighth of
  `vm.max_map_count` stacks. Only the first of each 64 stacks had one.
- `hew check` shows how to print values with f-strings and points out
  functions that need a call to produce the expected value.
- Attribute errors suggest close spellings and explain where each attribute
  is allowed.
- A misplaced `yield` and an empty `Vec` whose element type is unknown
  each produce one error.
- `observe.barrier()` lets other tasks and actors run while it waits. It held
  its worker, so with one worker, or when the handler it waited for needed
  that worker, it ended in `ObserveError.TimedOut` after 30 seconds.
- An actor that a C host frees or drains with the runtime's C functions tells its
  monitors that it ended. They heard nothing.
- `hew build --target wasm32-wasi --link=dynamic` says that `wasm-ld` is too old
  when it is, with the version it found and the one it needs (LLD 15 or later).
  Debian 12 ships LLD 14.
- A `scope within` whose time runs out reports its deadline once. With tasks
  still running, it sometimes reported
  `Deadline; secondary failure: Deadline`, depending on which finished first.
- A method such as `to_bits` or `abs` on a variable that a float literal
  initialized no longer stops the compiler with an internal error when its
  result meets a whole-number literal, as in `x.to_bits() == 5`.
- A `match` guard or the source of a `select` arm may end in parentheses, as in
  `n if !(ready) =>`. The compiler took `(ready) =>` for a closure in the old
  `(params) => body` form.
- `hew check` and `hew test` now identify private functions and constants
  used from another module, including in tests. They point to the
  declaration and suggest adding `pub` when it belongs to your package.
- Using another module's private function as a value, such as
  `tools.helper` without a call, reports that it is private instead of
  stopping the compiler with an internal error.
- `terminate` of a child that waits for the shutdown brings the child back also
  when `main` returns right after it. In rare runs the program ended first.
- A stop hook that waits for the shutdown, with `os.wait_for_shutdown()` or by
  reading `os.shutdown_signal()`, finishes when the program ends without a
  request. It waited forever.
- A `stop` of a supervisor that `main` requested before it returned finishes
  before the program ends its `#[background]` actors, also when it waits for the
  crash hook of one. That hook was cut short.
- Commands suggested by `hew check`, `hew test` and `hew add` quote arguments
  that contain spaces or shell punctuation. Debugger source mappings printed
  by `hew build -g` also preserve spaces.
- Renaming a type, field, method, trait, constant, actor handler or parameter
  in the editor changes every file of the project that uses it. Such a rename
  was refused as soon as another file used the name. A trait's method is
  renamed together with the methods that implement it.
- A rename can start from any use, from a name in an import, or from an
  argument label, and it reaches the test file beside a module. An error
  elsewhere in a file no longer blocks a rename whose uses are all known.
- In a file of a directory module, find references, rename, highlights and
  inlay hints recognize the declarations of that file.
- Renaming a method in the editor is faster when many files import its type
  and a trait declares a method with the old or new name.
- Renaming a method in the editor is faster in directory modules when a
  trait declares a method with the old or new name.
- Editor completion no longer offers `simple_one_for_one`, and the browser
  compiler's `get_keywords` no longer lists it or `race`. Hew has retired both.
- A node no longer keeps a record of released handles for every node that left
  the cluster while it held handles from it.
- A program that keeps publishing or withdrawing names no longer queues without
  limit for a peer that reads slowly. Such a peer loses its connection at 64 MiB
  unread, as it does for other notices, and gets the current names when it
  reconnects.
- A call of a function declared `-> Never` ends its path, as `panic` does, so it
  needs no unreachable value after it.
- A repeated or unknown field in a `mailbox` block, and a field number or
  `optional` on a type that is not `#[wire]`, give one error that says so
  instead of a string of syntax errors.
- The error for `is` on something other than an actor reference no longer calls
  an `Rc` or a resource a value type.
- A type that cannot be a `HashMap` key or `HashSet` element is reported once,
  where it is first written, instead of at every use.
- A generator can use a trait that a blanket impl gives every iterator when one
  of the trait's methods returns `Self` inside another type.
- A closure or function that must not wait can call a static trait method
  through a bound, such as `T.make()`, when the type it is used with has a
  method that doesn't wait.
- A dynamic child that `terminate` itself refused could also start its stop
  hook; it no longer does.
- A panic in the `init` or `#[on(start)]` of a restarted child is reported, and
  counts for the exit status, when a stop had overtaken the restart. It used to
  be lost.
- Stopping thousands of dynamic children that had crashed, while a slow `init`
  held up their restarts, took time that grew with the square of their number.
- A crash counts as recovered only once its child is back. When restarts of a
  group overlapped and a child that waited out its `backoff` was asked to end,
  a crash could count although no replacement had started, and the program could
  exit 0 instead of 1.
- When a program ends while a supervisor is being rebuilt, a child of the new
  supervisor that crashes is not restarted any more, and calls to it answer
  `Dead`. Nothing waited for that supervisor, which ended right after. If its
  hook answers `Escalate` and the child is `temporary`, the crash is accepted in
  every order of events; it could fail the run.
- A child that fails while a stop waits reads as returning if a supervisor
  beside it has been asked to stop too and its end will bring the group back. It
  read as gone until that stop was carried out.
- A child that fails below a supervisor that is ending reads as gone at once,
  also while a stop further up waits. It could read as returning if a sibling of
  that supervisor's child had crashed too, though nothing would restart it.
- The `spawn` event of a supervisor in a trace names its type.
- A `permanent` child that is asked to end while its supervisor has no restart
  left stays gone when it crashes before its end is over. If a stop of the
  supervisor was waiting for the crash of a sibling, the role could read as
  returning again.
- `terminate` ends a handler that spends its time in closes, such as a loop
  that takes ready items from a stream and releases a resource for each. The
  handler could go on for seconds, or for good when it never waited.
- `terminate` is no longer lost when a generator that the handler read earlier
  had given way to other work in a `close`. The handler slept or waited on as
  if nothing had been asked.
- A long loop in a resource's `close` no longer ends the handler it cleans up
  for. After `terminate`, a handler whose result was ready answered `Dead`
  instead of replying if such a `close` ran on its way out. The handler's own
  waits and loops still observe the termination.
- `terminate` ends an actor whose turn computes in a generator behind a
  stream's `try_recv`. It couldn't before.
- `terminate` now ends a stop hook that goes on to wait after the request. The
  hook waited to its end before.
- A trait method for `string` with the name of one of the type's own methods,
  such as `iter` or `first`, crashed the compiler when a program called the
  type's own method.
- A method that is private to another module no longer hides a trait method of
  the same name, and is no longer suggested for a misspelled name.
- A default that uses `==` is refused at the call that needs `Eq`, not at the
  impl that inherits it.
- A type whose only copy is its own `Clone`, such as one that holds a closure,
  can be cloned through `T: Clone`.
- A closure held in a generic record no longer crashes the compiler.
- Checking a deep chain of generic calls no longer takes cubic time.
- `vec.min` and `vec.max` run an authored `Clone` once for the item returned,
  not once for each comparison.
- A name from a refused import is no longer also reported as undefined.
- A `try_recv` on a generator that was still computing could find no item when
  other work was waiting. It now lets that work run and returns the item. It
  still finds none when the generator waits for something.
- Reading a generator that computed for a long time could keep a worker until
  the generator produced an item: when an ordinary function read it with `recv`,
  or when it computed in a function it called. With every worker taken, no other
  actor ran, and terminating the reader had no effect. The read now lets other
  work run while the generator computes.
- A `select` could miss its `after` while one arm read a generator that was
  computing, if nothing else in the program could run.
- `hew check` reports `E_LIMIT_CLASS_RECURSION` for a generic type that grows
  without end through an associated type. It ran for half a minute and then
  crashed, or never finished.
- An impl's associated type can name a type whose bound needs that same impl,
  such as `type Next = Wrap<P>;` in `impl Step for P`.
- `f"{value:?}"` renders a field whose type is an associated type of a generic
  impl.
- `span[0]` on a type with unnamed fields or on a tuple offers `span.0` as its
  fix, and `span[i]` says that the position must be known when the program
  compiles.
- `location!()` in a file that isn't saved yet works in the editor on Windows.
  It reported that the file could not be found.
- On Windows, `hew doctor` and `hew test` print paths as people write them,
  without the `\\?\` prefix. The summary of `hew test` names a file that does
  not compile by its path below the current directory, as it names tests.
  The language server names tests in the same way.
- `hew fmt` keeps a `wired_to` key written alone, as in `wired_to: { store }`.
  It used to refuse the whole file.

### Security

- `std.crypto.jwt` rejects a token whose `crit` header names an extension it
  does not support, as RFC 7515 requires. Before, it ignored the header and
  accepted the token.
- A node's own TLS certificate uses ML-DSA-65 instead of ECDSA P-256. Nodes still
  connect to Hew 0.15 nodes.
- `hew pkg` refuses a package archive whose long names, extended headers or
  directory paths would use up memory. An archive of a few hundred bytes could
  take gigabytes, because the 64 MB limit only counted file contents.
- On Windows, the commands that `hew` prints for you to run quote file names with
  quotes, trailing backslashes, `%`, `$`, backticks and line breaks.

### Documentation

- The language guide now describes the index returned by `string.find` in
  Unicode scalars.
- `std.crypto.sign` says when NIST stops allowing new signatures with Ed25519
  alone: after 2027.

## [0.15.1] - 2027-01-02

### Fixed

- A `defer` in a `fork` or a call-once closure can use a captured string, list
  or other owned value. The compiler stopped with an internal error.
- A fixed array can hold functions, as in `let steps: [fn(i64) -> i64; 2] =
[|x| x + 1, double];`. Each such array ended in an internal compiler error,
  and so did a repeat such as `[|x| x + 1; 3]` for a list of functions.
- A pipe written with a generator or function type, such as
  `Sink<Generator<string, ()>>`, takes any value a parameter of that type
  takes. The compiler stopped with an internal error.
- An enum case without a value accepts written type arguments, as in
  `Option<string>.None`. It ended in an internal compiler error, and the
  arguments on your own enums weren't checked.
- After `import "shapes.hew";`, enum cases with values and associated functions
  can be reached through the file's module name, as in `shapes.Shape.Full(3)`.
  The compiler said that the module had no such value.
- An actor with `#[max_heap]` can call methods that consume a trait object, also
  in a `select` arm, as in `s from value.finish() => s`. The object's box stayed
  in its account, and the program could end in a later allocation.
- A generator that `init` makes and reads keeps its `Rc` values when the actor
  that spawned the new one ends. They were released with that actor, so a
  resource among them closed early and the next read failed.
- An actor with `#[max_heap]` can cancel a file read or another host call with a
  deadline, and can start a node. The program could end in a later allocation,
  because what it lent stayed in its account.
- Splitting a string charges an actor's `#[max_heap]` limit for the pieces and
  their list only, not for spare room in the list.
- In the browser engine, a terminated actor's handler that returns without
  waiting again delivers its reply, as in native programs.
- `hew pkg install` leaves a registry package alone when the project already
  holds exactly those files. It used to replace the package's folder each time,
  so the next `hew run` or `hew build` compiled the package's Rust code again.
- When native code crashes a handler that holds a generator from another actor,
  and a task of that generator still runs, the program now stops with a clear
  message, as it does for the handler's own generators. Such a task could go on
  with memory that the crashed actor had freed.
- An actor that has passed its generator on before such a crash no longer takes
  the whole program down with it.
- Sending a generator to another actor no longer waits for its forked tasks to
  end when they wait in a function they call, as in `fork load(id)` where
  `load` sleeps or asks an actor. If the task asked the actor that sent the
  generator, both waited forever.
- In the browser engine, a task of a generator can ask the actor that replied
  with the generator. The run ended with a wait cycle that wasn't there.
- A `scope` block or its `handle` block can have a local of the enclosing code
  as its value while later code still uses that local. Before, `let r = scope {
work() } handle failure { fallback };` followed by a use of `fallback` stopped
  the compiler with an internal error, and `scope { kept }` was refused as a
  use after a move.
- A supervised child that waits for the shutdown comes back when `terminate` ends
  it as `main` returns. The program could end first, in about one run in seven
  hundred, and the child's replacement never started.
- A program whose only remaining work is a forked task that waits for something
  that cannot arrive, such as room in a pipe nobody reads, now reports "program
  cannot finish" and exits 1. It hung before, except under `--deterministic`.
- A task inside a generator that an actor keeps now counts as that actor's work
  after the handler that started it returned: the stall and shutdown reports
  name the actor, and a shutdown deadline or a second signal ends it. The
  program ignored both before. In a program with a `#[background]` actor, the
  program now waits for such a task instead of ending without it.
- In the browser engine, an actor whose `scope` closes a result that nobody took
  no longer ends the run with an internal error while a caller waits for it.
- A generator can be read again after a deadline ended a read while the generator
  was in a `close`. The program could abort without a message.
- A `GET` or `HEAD` request of `std.net.http.client` that meets a kept
  connection which its server is closing goes out again on a new connection.
  It used to fail now and then with `Protocol: error sending request`, for
  example when the server had just stopped.
- An actor whose `init` or `#[on(start)]` hook fails tells its links and
  monitors that it crashed. Links heard nothing, and a monitor received
  `DownReason.Terminated`.
- When restarts of a supervised group overlap, a crash whose child never comes
  back counts as unrecovered. The program could exit 0 instead of 1.
- A `#[on(stop)]` hook that waits for the shutdown goes on when the program ends
  by itself. It waited forever.
- When a program ends by itself, its `#[background]` actors that wait for the
  shutdown are ended where they wait. One could run on after the wait, change
  the exit status or keep the other actors' stop hooks from running.
- In the browser engine, a cancelled `init` or `#[on(start)]` hook ends its actor
  as `Terminated`, as in native programs, and no longer as a crash.

### Changed

- `hew pkg install` tries lower versions when the highest ones do not fit
  together, and refuses a graph only when no combination of versions fits.
  Before, it stopped at the first conflict, and it could also refuse a graph
  because of a requirement made by a version it did not choose. The answer no
  longer depends on the order of the downloads.

### Changed (breaking)

[BREAKING.md](BREAKING.md#hew-0151) has migration steps for each change.

- `hew pkg install` refuses every set of packages that depend on each other in a
  circle. It missed some circles that go through an optional dependency.

## [0.15.0] - 2027-01-01

### Added

- `std.crypto.sign` has an `Algorithm` that a program can choose while it runs,
  such as from configuration: `MlDsa65Ed25519`, the default, or `Ed25519`.
- Experimental: Hew compiles and runs inside a web page, with no server and no
  LLVM. `@hew-lang/browser-compiler` turns source into a WebAssembly module and
  returns the checker's diagnostics. The module runs with `@hew-lang/wasm-host`
  and the `hew_runtime.wasm` in the compiler's package, actors and supervisors
  included. The code it writes is not optimized, so a program that spends its
  time in tight loops runs several times slower than one built with
  `hew build --target wasm32-wasi`, or worse. Sockets, HTTP, processes,
  distributed nodes and C code are refused with an error.
  Browsers give WebAssembly about 1 MB of stack, so very deep recursion ends
  the program with the browser's own error, `Maximum call stack size exceeded`
  in Chromium, where a native build reports `StackOverflow`. Node runs the same
  module normally with `hew-wasm-run`.
- Traits can be implemented for tuples and fixed arrays, so `(1, 2).area()`
  works, and `impl<A: Area, B: Area> Area for (A, B)` gives a pair the trait
  when both parts have it. Only the package that declares the trait can do
  this, and its methods appear only in files that can see the trait.
- `hew live app.hew` runs a program and replaces its code each time you save.
  Running actors keep their state, open connections stay open, and an edit
  that does not compile leaves the program as it was. An edit to an actor's
  fields or messages offers a restart. Linux with glibc, FreeBSD and macOS.
- The `hew eval` prompt keeps values, including running actors, from one line
  to the next. A crash, a timeout or Ctrl-C ends a line and not the prompt,
  which says when a value is gone and why. Lines can import what the
  enclosing package's `main` can, Tab completes names, and history lasts
  between runs. A failure names the line that was running, but not yet the
  position inside a function it called. On Windows and musl the prompt still
  forgets values after each line, and nowhere can it load a package's
  `[native]` code.
- `hew machine list` prints every transition with its guard and each machine's
  file, takes `--format json`, and like `hew machine diagram` covers the whole
  package when no file is named.
- `hew eval script.hew` runs a file of definitions, statements and
  expressions, with each expression's value printed. `hew eval -` reads one
  from standard input. Scripts link a package's `[native]` code.
- The language server completes module names in `import` lines, lists members
  after `value.` whatever follows on the next line, and shows the signature
  and documentation of a called function or method on hover.
- `http.Server.incoming()` yields requests as a stream that ends on a shutdown
  request, so `for req in server.incoming()` serves until Ctrl-C or SIGTERM.
- `io.lines()` yields the lines of standard input as a stream.
- A call takes the values it consumes after its other arguments are evaluated,
  so they can read the same value, as in `req.respond_text(200, req.path())`.
  This used to be a use after move.
- `hew fmt` without a path formats the package around the current directory.
- `hew check` and the language server give `foo_test.hew` the `pub` items of
  `foo.hew` beside it, as `hew test` does. A test file may also import the
  file it tests, as in `import main;`, which used to be a name collision.
- `hew new` and `hew init` write a test that calls the starter code, refuse a
  name that no import can spell before creating anything, and turn a name
  such as `My-App` into the package `my_app`.
- Several packages work together with less setup. `hew add --path DIR` reads
  the name from the package, `hew add NAME` finds a workspace member, and
  `hew new` adds the package to the workspace around it. At a workspace root,
  `hew build` and `hew check` cover every member and `hew run` starts the only
  program.
- A package with a local dependency can be published: give the dependency a
  `version` beside its `path`, and the published package keeps the version.
- `hew add` and `hew remove` keep the comments and layout of `hew.toml`.
- An import that is not found points at its line and suggests the module, file
  or standard library module that it most likely means. An import of a
  folder, such as `std.net.http`, lists the modules in it. An import cycle is
  reported as one whichever way its modules are spelled.
- Diagnostics name a package's files from the current directory instead of by
  absolute path.
- `hew tool compile --deterministic` refuses a program whose host operations
  the deterministic scheduler cannot schedule, as `hew run --deterministic`
  does.
- `hew observe` alone, inside a package, builds and starts the package, and
  lists running programs to choose from where there are any. `-p NAME` starts a
  workspace member. The header says whether the program was started or
  attached, and `/` filters events and output.
- `hew run` and `hew test` take `--opt-level 0` or `--opt-level 2`, and
  `hew test --format junit` records the level in each `<testsuite>`.
- `#[blocking_on(conn, interrupt: hook)]` lets a blocking C call borrow
  one opaque resource on a dedicated thread pool. Cancellation waits for
  the call and optional interrupt hook to return before cleanup.
- `hew build --target wasm32-wasi --link=dynamic` builds a side module of a
  few kilobytes that imports its runtime from the release's shared
  `hew_runtime.wasm` (the runtime and standard library as one module, now in
  the WASI SDK). The new `hew-wasm-host` package runs such a program in a
  browser, WebView or Node: in-memory files, a stdin buffer, a virtual
  clock, a time budget, and cancellation through a worker.
- `extern "C"` blocks declare and call C variadic functions such as
  `printf` with C's own spelling, `fn printf(fmt: *const u8, ...) -> i32;`.
  Arguments after the named parameters take C's default argument
  promotions; values with no C form are refused with
  `E_VARIADIC_ARGUMENT`.
- `hew agent` prints, in one call, a guide for coding agents: the work loop,
  output conventions and every command with its flags. `hew agent schema`
  prints the same command tree as JSON, or one command's subtree with
  `hew agent schema wire check`. Both are generated from the parser, so they
  list exactly what `hew` accepts.
- `hew build`, `hew check`, `hew run` and `hew test` install missing
  dependencies before they compile. `--locked` refuses to change `hew.lock`
  and `--offline` refuses to use the network, though it can still write
  `hew.lock` and install local and cached packages.
- `hew explain` explains lints, keywords and the shipped standard library as
  well as error codes, as in `hew explain select` and
  `hew explain Vec.push`. `hew explain --search TEXT` searches all of them.
- `hew query` answers an editor's questions from the shell: `hover`, `def`,
  `refs` and `calls` at `FILE:LINE:COLUMN`, `symbols` for a file or a name,
  and `cow` for ownership at actor sends and codec calls.
- `hew agent context` prints the project's packages, dependencies and source
  files as JSON. `hew agent mcp` serves the commands as Model Context
  Protocol tools. `hew agent init` adds a Hew section to AGENTS.md.
  `hew agent schema` also says what each command writes, contacts and runs.
- `hew clean` removes build output, and `hew doctor` checks that the machine
  can build, run and debug Hew programs.
- `hew -C DIR` runs a command in another directory. `check`, `fix`, `build`
  and `test` take `-p/--package` and `--workspace`, and `run` takes `-p`.
- Every failure that is not a diagnostic has a code, such as
  `error[E_NO_MANIFEST]`, that `hew explain` covers. With `--format json` it
  is one `hew.error/1` object. `hew tree` and `hew pkg list`, `search`, `info`
  and `outdated` take `--format json`.
- `HEW_FORMAT=json` makes every command whose output is text or JSON print
  JSON, without passing `--format json` to each one. `hew explain` takes
  `--format json` for a page or for the list of codes.
- `hew check --show-costs` (and `--format json`) reports the compiler's
  verified per-line waits, copies and resource closes; `hew lsp` caches the
  same report for hover details and opt-in cost inlay hints.
- `std.observe` exposes the hot-tier collection counters
  `collection.retains_total`, `collection.copied_elements_total`,
  `collection.copied_bytes_total` and `collection.traversed_slots_total`, the
  string counter `string.retains_total`, and a deterministic `N` versus `4N`
  end-to-end suite checks the normative cost-model guarantees.
- `/api/actors` reports each actor's `activity`: the handler its turn runs,
  what a waiting turn waits on and for which actors, how long a sleep has
  left, and how long the turn has taken.
- `hew observe` shows what each actor is doing: its handler, how long the
  turn has taken, what it waits for and which actors wait behind it. Rows
  open in place, wait cycles come first in the Waits view, and the last state
  stays after the program ends. Five views (Actors, Map, Waits, Events, Node)
  replace the seven tabs.
- `/api/edges` counts every message by sender type, receiver type and
  handler, with distributions of the time it queued and the time its turn
  took. The Map view of `hew observe` draws them with rates, percentiles and
  how full each receiver's mailbox is.
- `hew observe app.hew` builds a program, starts it and follows it past its
  end, with its output, exit status and the source around each crash.
- `HEW_OBSERVE_RECORD=<file>` makes a program write its last state, with its
  actors as they were before the end stopped them. `hew observe <file>.json`
  opens it.
- Types can define operators. An explicit, non-suspending impl of the prelude
  traits `Add`, `Sub`, `Neg`, `Mul`, `Div`, `Rem`, `MulBy<N>` or `DivBy<N>`
  gives a user type such as `Money` `+`, `-`, unary `-` and scaling by
  numbers, including compound assignment. Unsigned integers have no `Neg`,
  division scales only on the right, and an indexed `+=` evaluates its index
  once.
- `#[open]` enums can gain variants without breaking other packages, which
  match them with a final `_`. An open `#[wire]` enum decodes an unknown tag
  to an unnamed value that keeps its tag and payload, so distinct unknowns
  stay distinct as map keys and set members.
- Supervisors mix named children with `children` sets under any restart
  strategy. A set starts `count:` members, grows with
  `spawn sup.set { ... }`, is bounded by `max:` when one is given, and returns
  a refused start's keys with `.retry()`. Restart windows take sub-second
  durations.
- Mailboxes declare separate bounds in a block,
  `mailbox { capacity: n; waiters: m; }`, and accept construction
  expressions. `Mailbox.set_capacity`, `Mailbox.set_waiters` and
  `Mailbox.set_limits` change them at run time, and `Mailbox.capacity()` and
  `Mailbox.waiters()` read them.
- `Node.publish(name, actor, visibility: ...)` publishes an actor under a
  name and returns a `Publication` whose `close()` withdraws the name and
  revokes every handle acquired through it. `.Local`, `.Cluster` and
  `.Filter(fn[nowait, send](PeerInfo) -> bool)` choose who can see it. A
  `.Cluster` name over 1,024 bytes of UTF-8 is `PublishError.InvalidName`.
  `Node.lookup<A>(name)` returns a typed handle after visibility and contract
  checks, and `cluster.snapshot()` and `cluster.wait_registered(name)` give
  location metadata.
- Experimental `with (TENANT: id) { store.read() }` attaches metadata to the
  actor calls in its block. Forks, closures and inline generators capture the
  bindings, and interceptors read `call.meta(TENANT)`, `call.trace()` and
  `deadline_remaining()`.
- `std.concurrency.first_ok(calls)` starts every operation, drains the
  losers and returns the first success, or every error in failure order.
  `shed` releases a request refused with `Full` and returns
  `.Ok(.Discarded)`.
- A plain `fn(...)` parameter is transparent: a call waits only when the
  callback passed to it waits, so one higher-order function serves waiting
  and non-waiting callers. `fn[nowait]`, `#[nowait]` and `fn[send]` state the
  guarantees a callback or function must keep.
- `dyn (Trait + Clone)` is a shared trait object: copies share storage and
  clone the implementor at an explicit `.clone()` or when a mutating or
  consuming call needs a private value. A plain `dyn Trait` has one owner and
  supports borrowed reads of `Vec<dyn Trait>` elements with `v[i]`, `get` and
  `for`.
- Standard-library I/O inherits the earliest scope or incoming request
  deadline, a per-call `timeout:` argument shortens it, and
  `deadline_remaining()` reads what is left.
- Crash hooks and trapped replies carry `CrashInfo.stage`, where the delivery
  trapped, across suspension and remote replies.
- A generator's `Send` is inferred from what it captures and holds, a
  non-waiting generator fills `dyn Iterator`, and `stream.from_generator`
  adapts a `Send` generator to a stream.
- Service grants and `hew wire check` compare operations and their reachable
  schemas structurally. Rolling upgrades can add optional fields at fresh
  tags, remove optional fields with reserved tags, add operations and extend
  open enums; incompatible contracts fail before dispatch. Wire codecs handle
  fixed arrays, reply-only collection keys and payload declarations that
  share a leaf name across modules.
- The default `repeated_detach` warning flags loops that keep two versions of
  a value alive and write one, with a machine-applicable fix for map entries.
- `hew check --watch`, `hew build --watch`, `hew run --watch` and
  `hew test --watch` replace `hew watch`. `hew --help` groups the commands
  by task.

### Changed

- An impl that targets a bare type parameter, `impl<T> Trait for T` or
  `impl<T> T`, is reported by the checker as `E_BLANKET_IMPL`, with the rest of
  the program's errors, instead of failing later in lowering.
- Copies of `Vec`, `HashMap` and `HashSet` share one backing and detach one
  level on a shared write, so copying, sending, looping and capturing are
  O(1). Writes through a `var` binding's fields, vector elements and map
  entries happen in place when the storage is unique, including rows that own
  resources. Compound writes evaluate each index once.
- Direct calls borrow parameters the callee only reads and transfer the owner
  when it changes or keeps the value, so `v = add(v, i)` reuses unique storage
  and `s = s + t` grows like `s += t`. No signature changes are needed.
- Actor timers keep their periodic phase while they wait for capacity, and
  Observe reports destination refusals and timer rejections separately.

### Changed (breaking)

- `quic.new_client()` checks the server's certificate against the bundled
  public authorities. `quic.new_client_with_ca(pem)` trusts a private authority,
  and the new `quic.new_insecure_client()` accepts any server. See
  [BREAKING.md](BREAKING.md#behaviour-changes).
- `hew pkg install` refuses packages without the signatures it needs unless you
  pass `--allow-unsigned`; packages from the official registry always need the
  registry's signature, and packages take compiler flags from a known list. See [BREAKING.md](BREAKING.md#behaviour-changes).
- Password costs and template nesting have limits, the HTTP client
  no longer follows a redirect from HTTPS to HTTP, and log messages stay apart
  from their fields. See
  [BREAKING.md](BREAKING.md#behaviour-changes).
- `std.crypto.sign` signs with ML-DSA-65 and Ed25519 together (RFC 10073) by
  default, and such a signature is valid only when both parts are. Its key and
  verification functions have changed. See
  [BREAKING.md](BREAKING.md).
- Cluster nodes and authorities sign with ML-DSA-65 and Ed25519 together. The
  node and wire protocol is version 16, and every node needs a new key and
  enrolment. Peers on an earlier protocol, such as 0.15.0-rc1 to rc4, are refused.
  See [BREAKING.md](BREAKING.md).
- The first Ctrl-C or SIGTERM now ends `main` in a program with actors. In
  0.14.0 it closed listeners and refused new calls from `main`, but `main`
  itself ran on: a `sleep`, a loop or an `io.read_line()` kept the program
  open until it finished or a second Ctrl-C skipped all cleanup. `main` now
  ends where it waits or at its next loop check. Its `defer`s and closes run,
  its actors finish the messages they accepted, and the stop hooks run.
- A `main` that has called `os.wait_for_shutdown()`, waited for a connection,
  opened `os.shutdown_signal()` or called `shutdown()` still decides for itself
  when to end. It can now keep calling its actors, and start processes and
  connections, until it returns, so it can save something at the end.
- After a `shutdown()` in a handler, any other `main` ends quietly at the next
  new work it starts, where that work used to fail with an error. A call to an
  actor that it has just started counts, so a loop that starts one each round
  ends too.
- A monitor or link on a named actor of another node keeps the grant it was
  made under while it lasts, also after the handle is gone. It counts toward
  `HEW_NODE_GRANT_LIMIT`.
- A stop or a terminate reaches a supervised role in the cases where a restart
  delay or an earlier stop used to hide it, and a `transient` nested supervisor
  restarts after a `terminate`. See
  [BREAKING.md](BREAKING.md#behaviour-changes).
- A private actor method that can fail with a state field moved out is refused
  when its caller could carry on and read the empty field. See
  [BREAKING.md](BREAKING.md#source-changes).
- A constant is computed as the running program computes the same expression.
  A constant that mixed integer widths could have another value without an
  error. See [BREAKING.md](BREAKING.md#behaviour-changes).
- Set members started together join their set, and so take their stop order,
  in the order their `init` finishes rather than the order their starts began.
- `frames(stream.Lines {})` refuses a line longer than 1 MiB as
  `CodecError.FrameTooLarge`.
- The `where` clause of a trait method binds any method that fills a trait
  object's slot without coming from an impl of the trait, such as an inherent
  method or another trait's method of the same name. A type that does not
  satisfy it can no longer become a trait object of the trait.
- A method that two traits implemented for an alias both provide is ambiguous
  on the alias, `E_AMBIGUOUS_METHOD`, even when the alias's target has a
  method of that name. The target's method was called instead.
- A trait that is its own supertrait, directly or through other traits, is
  refused with `E_SUPERTRAIT_CYCLE`, once for each group of traits that reach
  one another, at its earliest-declared trait, naming the cycle.
- Remote admission refuses two peers that number two same-typed `#[wire]`
  fields or variants the other way round, with `LookupError.TypeMismatch` at
  lookup and the incompatible-offer error at a session offer. They were
  admitted and exchanged the values. Metadata schema fingerprints now cover
  member keys.
- A service contract names each payload type by its declaration name alone,
  and refuses one that reaches two types with one name, such as
  `orders.Event` and `audit.Event`, with `E_WIRE_SERVICE_CONTRACT`. Adding such
  a handler used to rename the existing payload and break existing clients.
- `string.repeat` and `pad_left`/`pad_right` with a length that cannot be
  allocated trap the actor with `HeapExceeded` instead of aborting the process.
- A `#[max_heap]` actor counts extern string, bytes and collection results,
  offloaded and native I/O results, codec results, interceptor metadata,
  `split`, `lines`, regex captures and a pending `mailbox(self, after:)`
  message against its budget, so a program near its limit can trap where it
  used to run.
- A `#[max_heap]` actor pays for the ring a `std.deque.Deque` grows and the
  fields a `std.encoding.protobuf.Message` holds, in state or in a local. A
  push or set it cannot hold traps the actor with `HeapExceeded`; both grew
  without limit before.
- The C ABI's `hew_deque_push_front`, `hew_deque_push_back`,
  `hew_proto_msg_set_string` and `hew_proto_msg_set_varint` are now
  `_checked` forms that return `0`, or `HEAP_EXCEEDED` with the deque or
  message unchanged when a `#[max_heap]` actor cannot hold the growth.
- An `#[offload]` or `#[blocking_on]` extern function whose parameter or result
  is not `Send`, such as `Rc<T>`, `Weak<T>` or a record or collection holding
  one, is refused with `E_OFFLOAD_SIGNATURE` or `E_BLOCKING_ON_SIGNATURE`
  respectively. The job's copy was released on a blocking-pool thread while the
  caller could still use the original, so the non-atomic count could be updated
  from two threads at once.
- `std.net.http.codec` ends a body after `Content-Length` bytes, returns what
  follows from `remaining()`, and refuses header lines that other HTTP servers
  can read as different headers.
- `std.net.http.codec` refuses a request or response with more than 256 header
  lines as `TooLarge`, as it does a head over 64 KiB. A read loop reads every
  line again after each read, so a client that sent thousands of short lines,
  then a byte at a time, could use many seconds of a server's CPU.
- `std.net.http.codec` refuses a `Content-Length` of more than 19 digits,
  leading zeros included, as `TooLarge`. HTTP allows that padding, but a
  client could send 65,000 zeros and make each later read check them again.
- A node closes a connection whose peer reads nothing for 10 seconds, and limits
  the unsent data it holds for each peer to 64 MiB.
- A remote client that the cluster has forgotten after an outage must look its
  actors up again.
- `--locked` refuses a `hew.lock` whose local packages no longer match their
  manifests and checksums each installed registry package on every build. On
  Windows, a path dependency copied instead of linked may no longer hold a
  symbolic link or junction.
- A generator is `Send` only if every value alive at a `yield` is, a binding
  moved away earlier in its scope included, and so is the first value of a
  `_`-prefixed name that the same scope binds again; declare that value in
  an inner block. Generic recursion is checked
  for `Send` and waiting in every instance it builds; when the instances
  cannot all be listed, the call is refused.
- A generic function that forks a block over a generator holding a value of
  its type parameter, as in `fork { g.next() }`, is refused in each instance
  whose type is not `Send`, such as an `Rc`. It compiled before.
- A generic closure, such as `|<T> consume x: T| { ... }`, that forks or
  sends a generator holding `x` is refused whatever it is called with,
  because a generic closure's instances are not listed. It compiled, with an
  `Rc` too. Write it as a generic function.
- A transport stream's `lines()` reports invalid UTF-8 as
  `.Err(IoError.InvalidUtf8(error))` and ends, where it used to fault.
- Decoding a finite number past the `f32` range into `f32` is
  `.Err(DecodeError.Range)`, where it used to be `.Ok` with an infinity.
- `gzip_decompress` returns every gzip member, and `gzip_decompress`,
  `zlib_decompress` and `deflate_decompress` refuse bytes after the compressed
  data as corrupt input. Trailing bytes used to be ignored. Zero padding after
  the last gzip member is still accepted.
- `string.to_float()` results are correctly rounded, so some values differ in
  the last bit, and a magnitude past the `f64` range is an infinity rather
  than a hang, a trap or NaN.
- `stream.forward_io` fails with `IoError.TimedOut` or `IoError.Cancelled` when
  a write stops partway, where it used to return success.
- A QUIC stream whose send timed out or was cancelled is reset, and later
  sends on it fail.
- `brew install hew-lang/hew/hew` gives finished releases, and
  `hew-lang/hew/hew-next` release candidates too. `hew` used to follow
  candidates.
  The [migration guide](BREAKING.md#hew-0150) gives the old code, the new code
  and the diagnostic for each change.

- **Traits and generics:** impls involving `instant` are refused
  (`E_IMPL_RECEIVER`, `E_CONFLICTING_IMPL`, `E_TRAIT_BOUND`); a type
  satisfies a trait without an `impl` only by declaring every method with the
  trait's receiver; impl signatures must match the trait
  (`E_TRAIT_IMPL_SIGNATURE`); trait arguments must meet the trait's bounds;
  `impl Send` and `impl Sync` are refused (`E_DERIVED_PREDICATE_IMPL`);
  `Frozen` is no longer built in; a trait method's `where Self: ..` clause is
  proved, for written bodies as for defaults; a type satisfies a subtrait only
  where its own supertrait impls apply; defaults that compare need `Eq`; a borrowing default cannot call a
  consuming one on a value with no copy; a call inside a trait default runs
  that trait's method; ordering a still-open type needs `PartialOrd`;
  `indirect enum` derives no ordering; a call must settle every type
  parameter; unbounded specialization is refused in uncalled code; a generic
  annotation needs its arguments; and a type that contains itself through an
  associated type is `E_RECURSIVE_TYPE`.
- **Closures and captures:** a closure that takes a captured value with no
  copy runs once (`E_OWN_USE_AFTER_MOVE`, `fn[once]`); a lambda actor cannot
  rename a captured payload with no copy (`E_USE_AFTER_CONSUME`); a closure
  that can run again needs a copy of a captured `T` (`E_TRAIT_BOUND`); a
  callable type needs `fn[send]` to cross a boundary; and `HashMap.update`
  takes `fn(consume V) -> V`.
- **Resources, matches and results:** a discarded `Result` is refused at the
  end of a branch or loop body and in `fork` and `defer` (`E_RESULT_DROPPED`);
  matches on another package's open enums need `_`, and the standard
  library's error enums, `ActorError`, `TrapKind` and `CrashKind` are open;
  `#[opaque]` handles move; cleanup and runtime hooks cannot wait; only an
  inherent impl supplies `close`; a `#[linear]` value given to `_` is
  `E_MUST_CONSUME`; machines hold only data; and named regex groups bind
  through `as m`.
- **Actors and concurrency:** mailboxes default to 1,024 messages and 1,024
  waiters, with options in a `mailbox { ... }` block; `on_full: .Wait` and
  `.DropNewest` are removed; `ActorError` gains `Full`; `receive gen fn`
  streams yield `Result` items; a written `Generator` is local-only; `race` is
  removed; interceptors wait only through `call.proceed()`; lambda actor
  handles lose `.send`; supervisor pools become `children` sets; `CrashInfo`
  gains `stage`; `Node.publish` and `Node.lookup<A>` replace
  `Node.register`, `whereis` and untyped lookups, with `PublishError`;
  `#[offload]` calls return `Result<T, OffloadError>`; and `with` is a
  keyword.
- **Numerics and constants:** division by a constant zero, out-of-range
  constant shifts, invalid constant durations, negative or out-of-range
  constant indices and invalid protobuf field numbers are refused, and
  `instant` does not satisfy `Num`.
- **Standard library API:** `fs.IoError` replaces `io.IoError`;
  `IoError.Other` and `NetError.Other` become `Message`; node, config,
  stream, codec, metrics, process, OS, path, HTTP, SMTP, compression,
  MessagePack, CSV, URL, password and JWT errors have new variants;
  `Connection.recv()` and transport streams yield `Result` items;
  `client.set_timeout`, `dns.resolve_timed` and `dns.lookup_host_timed` give
  way to a `timeout:` argument; `path.combine` is `path.join`;
  `string.lines()` drops the empty last line; `HashSet.clone()` needs
  `T: Clone`; `HashSet` iterates as `HashSetIter<T>`; and seven built-in
  metric names are reserved.
- **Attributes, imports and syntax:** importing a private name is refused;
  private trait methods stay in their module; a quoted file import binds its
  file name (`E_IMPORT_BINDING_COLLISION`); compiler-only attributes and
  `#[returns_receiver]` are `E_UNKNOWN_ATTRIBUTE`; attribute arguments are
  checked; a parenthesized record literal name is a syntax error; a variadic
  `extern` is written `, ...`; and distributed operations are refused on
  WASI.
- **Tooling warnings:** `hew wire check --against` fails on new required
  fields and unreserved removals, and `repeated_detach`,
  `invalid_stdlib_literal` and `dead_error_handler` are on by default.
- **Copies and `Clone`:** an authored `impl Clone` runs for every copy that
  clones, including where a body copies a borrowed parameter (declare it
  `consume` to avoid the copy); collections are copy-on-write; a resource
  passed to a `consume self` default closes when the default returns; a `_`
  arm closes a resource it ignores; and `HashMap.update` and compound writes
  fault without reinserting a taken key.
- **Numbers:** float `math.min` and `math.max` follow IEEE 754-2019 on every
  engine and optimization level, `vec.min` and `vec.max` skip NaN and order
  the zeros, and `"-0.0".to_float()` returns `-0.0`.
- **Actor runtime:** timers follow the destination's overflow policy and
  `#[every]` keeps at most one pending tick; obligated calls are never
  discarded; `waiters: 0;` refuses parking; `ActorError.Refused` reports
  `CallOutcome.Ran`; crash reports carry a delivery stage; actor generator
  streams start at their first pull; I/O inherits deadlines; transport reads
  report `fs.IoError`; a failing `close()` during cancellation is the primary
  fault; open wire enums accept unknown tags; children sets return refused
  keys; the deterministic clock starts at the Unix epoch; and untraced relays
  forward trace identifiers unchanged.
- **Standard library behaviour:** encoders share the decoders' depth limit of
  127; OS errors carry their description; child working directories fail
  alike on every host; HTTP header names are checked; `regex.new` bounds
  search memory at 256 MiB; `msgpack.to_json` refuses non-finite numbers;
  `path.absolute` and `path.glob` fail closed; and the largest `CodecError`
  payload grew by eight bytes.
- **Command line and packages:** package commands moved under `hew pkg`,
  `hew watch` became `--watch`, `hew check --fix` became `hew fix`,
  `hew check --explain-cow` became `hew query cow`, and `hew tool live` is
  removed; machine output is `--format json` and `HEW_FORMAT` selects it
  wherever a command offers it; failures exit with 5 or 2 and carry a code;
  builds optimize by default; commands install missing dependencies;
  `hew eval` keeps values and has no default time limit; whole packages are
  checked; `hew test` fails on unresolved imports and leaves out unlisted
  nested packages; `hew add`, `hew update`, `hew pkg install` and
  `hew pkg outdated` follow the registry and the lock; a root `path` decides
  a package's source; diagnostics use relative paths and
  `E_MODULE_NOT_FOUND`; the browser sandbox stops at 512 MiB; and the
  processor example can answer 429 earlier.
- **Distributed peers:** wire protocol 15 refuses older peers; service
  contracts are structural and limited to 256 operations and 65,408 bytes
  for peers; and open enums change layout.
- **C embedders:** about 400 runtime exports that no compiled program calls
  are gone, including the C actor, mailbox, supervisor, cluster, timer-wheel,
  tracing, scheduler-metrics, Arc, iterator and actor-group APIs and most
  typed vector entry points; collection mutators take the address of the
  handle; and several runtime signatures and status codes changed.
- **Rust crates using Hew's libraries:** `hew-cabi`, `hew-auth`,
  `hew-runtime` and the compiler crates add, rename and remove public
  variants and fields.
- **Sandbox and browser hosts:** regenerate sandbox packages, and give a
  custom `UnicodeBridge` `stringToUpper`, `stringToLower` and `stringTrim`.

### Fixed

- A program that uses `hew.db.postgres` links on Windows. The build stopped with
  "undefined symbol: GetUserNameExW".
- A function that passes a closure or a `dyn` value to an actor and waits
  nowhere else compiles. It stopped with "resumable destruction lacks caller
  continuation".
- `link`, `monitor` and `unlink` act for the actor whose code calls them in
  `init`, in an `#[on(start)]` hook and in a task the actor forks. They acted
  for the actor that spawned it, so that actor received the notice or the
  crash, and answered `LinkError.NoContext` when `main` did the spawning or a
  task made the call.
- An actor with `#[max_heap]` can take strings, lists, maps and other owned
  values as `init` arguments. They were left in the memory account of the actor
  that spawned it, so the program aborted or stopped responding when `init` or
  a later handler changed or dropped them. An actor that can't hold the
  arguments is now refused with `HeapExceeded` before `init` runs.
- An item from a byte stream that a package's C code makes counts against the
  `#[max_heap]` limit of the actor that reads it. It didn't, and the program
  ended when the actor released the item.
- A cluster subscription can move to or from an actor with `#[max_heap]`, as a
  field or as an argument for `init`. The program ended without a message, or
  the new actor was refused with `HeapExceeded`. Its queue is foreign state,
  which the limit doesn't count.
- A supervisor's arguments, and the keys of its members, no longer count
  against the `#[max_heap]` limit of the actor that started it. Starting
  several supervisors could end that actor with `HeapExceeded`, or stop the
  program when a child changed an argument.
- Decoding into an actor with `#[max_heap]` keeps its memory account right when
  an element is left out of the result, and so does an `Rc` cycle made by the
  initializer of a field, an error that a one-way message leaves to its actor,
  and the partial text of a list or map whose element panics in its `Display`.
- A generator passed to `init` keeps working after the actor that spawned the
  new one has ended. The `Rc` values of its running task were released with
  that actor.
- A fault of the runtime on a worker thread ends the program with a message
  instead of leaving it waiting.
- A program with a `#[background]` actor waits for a child that crashes as
  `main` returns. It could end before the supervisor decided to restart the
  child, and then exited 1. A program could also end, or stop with "program
  cannot finish", just as a restart delay ran out.
- A program with a `#[background]` actor waits for the replacement of a child
  that `stop` or `terminate` ended. It ended while the replacement's `init`
  still waited. A group restart under way when `main` returns also brings back
  every child it takes, when a `#[background]` one of them is slow to stop or
  start, and so does a nested supervisor that returns after a delay.
- A Ctrl-C or SIGTERM that arrives just before `main` starts to wait ends
  `main` there. When the stop finished what `main` was about to wait for, such
  as a call to an actor whose listener loop it ended, `main` could take the
  result and run on.
- Setting a key again on a template context replaces its value, `mime` reads file
  extensions in any case, `std.encoding.csv` takes time in proportion to its
  input, and closing a QUIC endpoint no longer waits for its peers.
- `hew fmt` replaces a file in one step, so an interrupted run leaves it whole.
- `hew test`, `hew run --deterministic` and `hew generate` no longer use all of
  the memory on a generic function that calls itself with its arguments in
  other orders, or on callbacks that a chain of functions wraps more than once.
- A generator that waits at a `yield` follows the cancellation of whoever reads
  it next. One first read inside a `scope within` failed with a deadline fault
  at every read after that scope's time had run out, also outside the scope.
  `terminate` also couldn't end an actor whose turn computed in a generator that
  an earlier turn had started. A generator that yields in a `scope` of its own,
  or that forks, still belongs to the reader that started it, and a `select` or
  `try_recv` doesn't change its reader either.
- A program that handles a generator's fault and reads the generator again gets
  that fault again, as from a failed pipe. The read ended its program, handler
  or task without a message, with exit status 0 for a program, or crashed. If
  the reader's own cancellation or time limit ended the body, the generator is
  finished and the next read finds no item.
- A `try_recv` on a generator that waits for an actor no longer leaves that wait
  registered as the caller's, which could report a wait cycle that did not
  exist. A read that does wait for a moved generator now finds a real cycle.
- Moving a generator to an actor after its body has finished an `await` no longer
  uses freed memory.
- `try_recv` of a string or bytes item from a generator no longer aborts the
  process in an actor with `#[max_heap]`.
- In the browser VM, a generator runs only while something reads it, and
  `try_recv` returns an item that is ready at once. A generator that waited ran
  on without a reader, `try_recv` found nothing, and a handled fault of a
  generator could still end the program with exit status 1.
- A read that a time limit or cancellation ended just after the generator had
  published its item no longer crashes the program at the next read.
- Dropping a generator that waits in a `scope within` whose time has run out now
  cancels the rest of its body. The drop waited until the body had finished, and
  in the browser VM it still does.
- A crash of a replacement in its `init` is reported with the role it was made
  for, such as `supervised as App#3/worker`, and appears in the crash list that
  `hew observe` shows. The report named the supervisor as the failed actor.
- A program that exits 1 because of a crash nobody recovered always says so, with
  the number of crashes. The last line was missing when `terminate` or the
  program's end cut a restart, and when a stop hook failed.
- A program recovers from any number of crashes that wait for their restart at
  the same time. From the 65th on, each such crash counted as unrecovered, so
  the program exited 1 although every child came back.
- A supervisor with thousands of children restarts them faster. The time for a
  group restart, or for a crash or stop of many children at once, grew with the
  square of their number, and now it grows with the number.
- Several restarts of one supervisor at the same time no longer lose a child or
  miscount a crash. It took a restart delay or a slow `init`, together with
  another crash, a `stop` or a `terminate`:
  - Stopping a child that waited out its delay could leave a sibling down that
    had crashed too, although its kind brings it back.
  - A crash could count as unrecovered, so that the program exited 1, although
    its child came back. The other way round, a crash could count as recovered
    although a `stop` had ended its restart.
  - When a member of a `children` set failed in its `init` during a group
    restart, children that were already back could be restarted once more.
  - A call to a child, `restarted` and `stopped` could take a child for gone
    that was still to come back, or the other way round.
  - A child that crashed with the restart budget spent read as gone, and its
    supervisor gave up, although a sibling's restart delay was about to end in a
    group restart that takes both.
  - When a shutdown cancelled one restart of a group, another that was still to
    run left the children both take down, and counted their crashes as recovered.
- A `stop` during the rebuild of a supervisor that gave up without a crash runs
  the stop hooks of the new children whose `init` has finished. They used to end
  without them. A child whose `init` is still running is cancelled, as before.
- `terminate`, and a `stop:` bound on a supervisor above, cut the stop hook of a
  dynamic child that its stopping supervisor refused. The stop used to wait for
  the whole hook, however long.
- When a program cannot finish, or its shutdown deadline passes, `main` and the
  waiting handlers are cancelled before the children they wait for read as gone.
  Code after a `restarted` could run although the program was already ending.
- A SIGTERM that reaches a program just as it finishes no longer kills it
  before its last output and its exit status. A second signal still ends it at
  once.
- `shutdown()` and SIGTERM end a program whose supervisor and a supervisor
  below it both restart children. With one more crash waiting for its restart,
  the runtime failed and the program never exited.
- A supervisor that gives up always says so, on stderr and in traces. When a
  `terminate` arrived at the same moment, the report could be missing.
  A nested supervisor that its parent leaves down also has its
  `supervisor_escalate` trace event again.
- The trace events and stderr lines of a supervisor tree appear in the order the
  decisions were made. When two children crashed at the same moment, a
  supervisor's restart could follow its own give-up, or a give-up could follow
  the one that it caused. A program that calls `exit` also writes the reports
  that were still due, and a supervisor that gives up no longer waits for a slow
  reader of stderr before it ends its children.
- A nested supervisor whose restart was cancelled because the program is ending
  no longer counts against its parent when it gives up. The parent could give up
  too and stop children that still had work.
- A socket's read or write timeout limits only the time spent waiting for the
  peer. On a busy machine, a write could report `SendError.WriteTimedOut`
  before it was tried, a read or write could time out although its socket had
  become ready in time, and closing a sink with nothing left to send could end
  the program with `TCP I/O timeout`.
- On Windows, `irm https://hew.sh/install.ps1 | iex` no longer closes the
  PowerShell window when Hew is up to date or the install fails, and no longer
  leaves strict mode and `$ErrorActionPreference = "Stop"` on in the session.
  Run as a file, the script still exits 1 when it fails.
- A child that waits with `restarted` on a nested supervisor above it, while
  that supervisor stops it for a group restart, no longer hangs the program.
  The child is ended at once and the restart finishes.
- A program that is stopping now refuses new network clients at once, over TCP,
  WebSocket and QUIC as it already did over HTTP. Before, a client could still
  connect while the program finished its work, and then waited for an answer
  until the program exited.
- A `defer` in a cancelled function now runs to its end when it sends a
  message, as with `mailbox(leases, on_full: .Reject).release(id)`. Such a
  message from an actor that `terminate` ended used to be lost, together with
  the rest of the `defer`, and one sent after a `scope within` deadline was
  refused. An actor that such a `defer` starts now runs too, and a generator
  that it reads yields to its end.
- A shutdown deadline no longer cuts a `defer` that runs for more than a
  second.
- After Ctrl-C, a `defer` or stop hook that takes longer than a second says
  what the program is waiting for.
- `hew run --watch` passes Ctrl-C and SIGTERM on, so the program's `defer`s and
  stop hooks run, and the watch then ends.
- An interrupted `hew test` removes its temporary directories.
- `hew live` asks for a restart when an edit changes the `hash` or `eq` of a
  type that a map or set has as its key, or a function either of them calls.
  Before, it applied the edit, and maps the program already had could miss the
  keys they held.
- An actor with a heap limit no longer crashes with `HeapExceeded` far below
  that limit when a value from another actor arrives at an address the actor
  has just freed, as while it grows a vector.
- `hew eval` writes everything a line printed before it answers the next line
  or ends. On a busy machine the output of the last line could be lost.
- A crash asked for from another thread, such as a call refused by the
  receiver's `#[max_heap]`, is no longer lost when the actor is just becoming
  idle. It was recorded as a clean stop: nothing reported it, and a program
  with no other failure exited 0.
- `restarted(role)` right after a call answered `Trapped` because of the
  receiver's `#[max_heap]` waits for the replacement. It could return before
  the supervisor knew of the crash, so the next call was answered `Dead`.
- A monitor's notice that an actor ended is handled before a call made because
  of that end. On more than one worker the call could be handled first.
- A socket write that timed out while the socket became ready again could
  freeze all of the program's network I/O.
- A program that ends while a supervisor restarts a group can no longer hang
  when a child that the restart left behind, after failing to stop it, waits
  for one of the group's roles.
- While a nested supervisor starts, a child whose restart budget is already
  spent is reported as `Restarting`, as it is once the subtree runs, because
  the parent can still bring it back. It was reported as `Dead`, for good.
- A child that crashes while its supervisor is still starting no longer reads
  parts of the supervisor that are being written.
- A `spawn` into a supervisor's set that waits behind a group restart when the
  supervisor is stopped always answers `.Stopping`. It could answer `.Ok` with
  an actor that was already being stopped.
- A node that stops while a peer is linking to one of its actors no longer
  waits out its five-second limit for accepted requests. An actor that ended
  during a node's stop also kept its worker waiting until the stop was over.
- An actor whose link with a peer's actor is still being set up when its own
  node stops no longer crashes as if the peer had been lost.
- When a connection between nodes drops and comes back, a monitor reports how
  its target really ended. Before, it could report `MonitorLost` if the program
  no longer held the target's handle, or if a named target had ended while the
  connection was down.
- An actor linked to one on another node no longer crashes when the connection
  returns if the other actor stopped cleanly or unlinked in the meantime. If
  the other actor crashed, the link reports that crash and not a partition.
- When a member of a `children` set faults in `init` while its group restarts,
  the children after it start again. They stayed down, and a program that waited
  for one could not finish.
- `stop` waits for the rebuild of a nested supervisor whose child crashed before
  the parent had taken the new subtree in. It cut the rebuild, so a program that
  had recovered could exit with status 1.
- A program whose replacement `init` awaits a task that starts a member of its
  own supervisor is reported as a stall at its end. It hung with no report.
- `stop` answers a member start `Stopping` when the `init` of a restarting child
  waits on it, whenever the stop comes and also from a supervisor above. A stop
  that came after the start, or reached a nested supervisor, waited for ever.
- `stop` and `terminate` of a child below a supervisor that is being replaced
  reach the child that the new supervisor starts, and `stopped` waits for that
  child. The request was lost, and `stopped` answered for the old child. The same
  holds for a request that already waited when the replacement began.
- A restart is refused only when one intensity window holds it and too many
  others. One that began before earlier restarts were charged could be refused
  although no window held them all.
- A replacement that a stop or the program's end makes unwanted, and a
  `children` member stopped as it joins a set with `stop: 0s`, run no stop
  hook. Neither was ever in service.
- The line that says a supervisor gives up is written when it does. It could
  appear although a stop had come first.
- A supervised actor whose replacement panics in `init` reports the panic.
- Trace events and crash reports name a supervisor by its type. A crash
  report always gives the full path from the top-level supervisor, also while
  the parent restarts or stops the subtree.
- A host program that shuts the runtime down no longer has its `permanent`
  children rebuilt as they stop.
- A program that is stuck behind a stop always reports its stall. The report
  could be missed when another call used the supervisor at that moment.
- A nested supervisor that its `stop:` bound cuts ends as `Terminated`, as an
  actor does. `stopped` and a monitor read `Stopped`.
- A program that ends while another thread stops a supervisor no longer waits
  forever for that supervisor. The stop could hand its last work to the
  scheduler just as the scheduler's threads left.
- Ending the runtime frees an actor that was still waiting for its turn when
  the scheduler's threads left. It was reported as non-quiescent and leaked.
- In the browser, a stop or a terminate of a supervised role reaches the same
  incarnation as in a native program while a supervisor is being replaced. It
  could be lost, end the wrong incarnation, or leave `stopped` answering for an
  old one.
- A program could, very rarely, end with "program cannot finish" while an actor
  that had waited in an ordinary function was about to go on.
- Traces record every `crash` and `stop` of an actor. They left out the crash of
  an actor with a `#[on(stop)]` hook and most requested stops. A nested
  supervisor that gives up records `supervisor_escalate` again.
- `hew observe` keeps a crash with its role after a supervisor above it is
  replaced, and shows a replacement that crashed in its `init` under the role it
  was made for. Both were listed as actors of their own below the tree.
- A program that ended while one of its supervisors was still stopping could
  read an actor that the supervisor had just freed.
- `monitor` and `link` on a supervised child no longer fail with a send error
  when two children in a row end just as the call looks for one. From another
  node, they no longer report a crashed child as stopped when its replacement
  starts during the call.
- `monitor` and `link` from another node hear how an actor ended when it ends
  during the call. A `monitor` heard that the actor was lost, and a `link`
  treated the end as a lost connection.
- `monitor` on an actor that is still closing its resources reports a crash if a
  close fails. It could report a clean stop.
- `hew observe` shows for how long a cluster link has been quiet. Its `ACTIVE`
  column showed when the link was last active, counted from the program's start.
- A task no longer gives way to another while a C function that called back
  into Hew is still running, whatever the C function was built with. If its
  code had no unwind tables, as in a Rust library with `panic = "abort"` on
  macOS, another task could run in the middle of the C function.
- An HTTP server answers 413 as soon as the program reads the body of a request
  whose `Content-Length` is over the limit, without waiting for the body. It
  answers 400, not 500, when a client ends its body early or sends a malformed
  one.
- An `impl` that names an associated type its trait does not declare, such as
  `type Output` in `impl Add for Point`, gets an ordinary error. The compiler
  reported an internal error before.
- An actor handler that takes a state field and then returns or panics on
  every path no longer has to put the field back at an end it never reaches.
  Each `return` is still checked.
- `Vec<()>` can be indexed and sliced directly, as it already could be in
  generic code.
- An `#[on(crash)]` hook that assigns a state field the failed turn left empty
  no longer closes a value that never existed.
- An actor can call one of its own generic methods while a state field the
  method does not use is moved out. The compiler stopped with an internal
  error.
- In the browser playground, replacing or clearing a character held in a
  collection no longer stops the program with an internal error when another
  copy of that character is in use. A bounds fault now names an index beyond
  2^53 exactly.
- In the browser playground, an `Rc` cycle left by the initializer of an
  actor's field is released when that actor ends, as in a native program. It
  waited for the actor that started the new one. An actor whose first state is
  over its `#[max_heap]` limit is refused. The program stopped there with an
  internal error.
- `hew fmt` formats a file with a `///` comment inside the attribute of a macro
  call. It refused the file, because the comment swallowed the rest of the
  attribute.
- `hew fmt` keeps a list on several lines when an item has type arguments, as
  in `make<A, B>(x)`. It joined the list onto one line.
- `hew fmt` formats a record whose `..base` has a comment beside it or fields
  after it, and `82 .e7`, a field named like an exponent. It refused these files.
- A constant can use `%` on floats, and a `<<` in a constant drops the bits
  that leave the type, as it does elsewhere. Both were refused.
- A closure can use the value that a catch-all arm of a `match` or an arm of a
  `select` binds, as in `other => items.map(|item| item + other)`. The compiler
  stopped with an internal error.
- A program with a nested supervisor that its parent stops during a group
  restart no longer ends, rarely, with "program cannot finish".
- A nested supervisor stopped by its parent no longer reads one of its own
  actors after another thread has freed it.
- `hew live` asks for a restart when an edit adds or removes the `close` or the
  `Clone` of a type that running actors hold. It used to apply the edit, and
  the program could abort when it replaced or copied a value it already held.
- A generic function that calls itself with a type that is not `Send` can no
  longer send a generator, or start a task over one, that holds a value of
  that type. Every instance the recursion builds is checked, through one
  function, two, a closure or a trait method, and so is a callback passed
  where a `fn[nowait]` is expected.
- A generic impl method that a trait object's table holds is checked for
  `Send` and waiting in the instance each coercion builds. When `Holder<T>`'s
  `walk` sends a generator holding `x`, this coercion is refused, whether or
  not a call names that method:
  `let w: dyn Walk = Holder { x: Rc.new(1) };`.
- A generic call or a coercion to `dyn Trait` inside a generator block or a
  `gen fn` is checked in the instance that made the generator, and one inside
  a trait's default method in each impl that inherits it. A generic call in
  a generator block over `Send` types was refused with "captured `T` is not
  proven Send". A default
  method that erases its receiver, as in `let d: dyn Walk = Holder { x: self };`,
  compiles; the compiler used to stop with an internal error.
- A closure passed as `fn[send, once]`, and a lambda actor, can capture a
  generator whose frame holds a type parameter of the enclosing function.
  Each instance is checked on its own, so `run(5)` compiles and
  `run(Rc.new(1))` is refused. Both were refused with "captured `T` is not
  proven Send", and that error now names the instance's type, as in
  `Rc<i64>`. This holds for a generator the closure captures itself; one
  inside a captured tuple or another closure is still refused in every
  instance.
- A `Send` error for a generator that a `fork` body or an actor callback
  captures names the value alive at the `yield` and how to release it. The
  note for a generic instance points at the call or coercion that brings in
  the type that is not `Send`, in the file that holds it.
- A generator that keeps a value alive at a `yield` on some path only, or in
  a temporary of the statement around the `yield`, is no longer `Send` when
  that value is not. The error names the binding, its type and the `yield`.
- A recursive function that wraps its callback at each call, such as
  `fold(n - 1, move |acc| k(acc + n))`, can be called from a `Display` impl,
  a `close` method and a `#[nowait]` function when no callback waits. It was
  refused as waiting.
- A generator inside a closure or a `fork` body that takes a captured value,
  or loops over a captured stream, compiles. The compiler used to stop with
  an internal error.
- A `#[max_heap]` actor that cancels a `mailbox(self, after:)` timer gets its
  message back in its budget. The cancelled message stayed counted, so a later
  string of a different length could trap with `HeapExceeded`, and one of the
  same length went uncounted.
- A set member's `init` no longer holds up the rest of its supervisor. While
  one member's `init` waited, every other start in the supervisor waited too,
  and a crashed sibling was not restarted: calls to it answered `Restarting`
  until that `init` returned. A member whose `init` started another member of
  the same supervisor, or waited for a sibling's restart, never finished.
  Members now join their set as their own `init` returns, in that order,
  natively and in the playground.
- A restart whose replacement's `init` waits, through a call to another
  actor, on work that cannot arrive is reported as a stall at the program's
  end. The program kept running with no report.
- A replacement's `init` that starts a member of its own supervisor directly
  now waits idle and is reported as a stall at the program's end. The
  supervisor kept rerunning its turn, using the processor, and the program
  never ended.
- In the playground, a member built while its supervisor stops runs its own
  stop hooks within its declaration's `stop:` bound, as natively. It ended
  without them.
- `stop(sup.role)` of a transient role whose restart delay had just passed no
  longer stops the whole supervisor. When the restart was still waiting for
  the supervisor, for example behind a sibling's restart, the supervisor took
  it anyway, found the role gone and gave up, stopping its healthy children.
- A group restart that replaces a role whose restart delay passes before the
  supervisor takes that restart, for example while the group waits on a
  sibling's stop hook, charges the restart budget once. The waiting restart
  charged it a second time, so a supervisor could give up with budget to
  spare.
- A crash of a role that a group restart has taken, while the group still
  stops its roles, joins the group without charging the restart budget again,
  whether or not the role has a restart delay. A supervisor at its intensity
  limit gave up on such a crash, so a program may now keep running where it
  stopped before. A crash hook's `GiveUp` or `Escalate` keeps its meaning,
  and a crash that widens the group or of a replacement it started is still
  charged.
- The editor's rename works for a field, function or type declared in a file that
  has not been saved yet. It was refused as changing what the name means.
- On Windows, `path.dirname` returns `/` for a path of repeated separators such
  as `////`, which it returned whole, and `path.join` keeps the drive when the
  second path starts with three or more separators. Only two separators before a
  name start a server path, and they may be `/`, `\` or one of each.
- A scope that forks, such as `main` or a long-running handler, no longer
  keeps every finished child until it exits. Each `fork`, awaited or
  discarded, held its task and result, about 600 bytes, so a service that
  forked actor calls grew without bound, and an actor with `#[max_heap]`
  failed with `HeapExceeded` once finished forks filled its budget. A child
  now leaves its scope as soon as it has finished and its handle is gone,
  even while the scope forks nothing more.
- In the sandbox VM, a `close` that fails on a discarded `fork` result fails
  its scope, as it does natively, and reaches the scope's `handle failure`.
  The VM lost the fault.
- A set member that ends on its first turn, for example one whose `init`
  queues its own work, still reports its start. `spawn sup.set { ... }`
  returned `.Err(.Stopping(..))` for it, so a caller using `retry()` ran the
  job twice, and a bounded set could answer `.Err(.Full(..))` with no member
  alive. A member now takes its first turn only once its supervisor holds it.
- A supervisor whose declared `child` or `count:` member stops or crashes on
  its first turn, for example one whose `init` queues its own work, no longer
  fails to start. `spawn` of such a supervisor could fail with
  `UnknownFault (-5)` when a worker ran the child before the supervisor had
  recorded it, and a restart of such a child could
  make its supervisor give up. Every supervised child now takes its first turn
  only once its supervisor holds it.
- A nested supervisor that gives up as soon as it starts, for example one
  with `intensity: 0` whose child crashes on its first turn, no longer ends
  the program. It could give up before its parent had recorded it and was then
  treated as the root of the tree: `spawn` of the parent failed with
  `UnknownFault (-5)`, or a restart was lost, and the program exited 1. The
  failure now reaches the parent, which rules on it by its own policy.
- `stop(sup.role)` settles at once when the role is a nested supervisor that
  waits out a restart delay, or when the stop arrives before the supervisor
  has ruled on the role's crash. The stop was held until the delay passed: the
  subtree was built again and only then stopped, and the program exited 0
  although the crash was never recovered.
- A crash that the program's own policy leaves down, in a `temporary` child or
  after a crash hook answers `GiveUp`, no longer makes the program exit 1 when
  it arrives while its supervisor is stopping during a member start.
- A `temporary` nested supervisor that gives up, or whose child's crash hook
  escalates, while its parent is stopping no longer makes the program exit 1.
  The stopping tree could not rule on the escalation, or the subtree had
  already been detached from it, and counted it as unrecovered; it now
  leaves the role down, as its ruling would have, on native targets and in
  the playground.
- A `temporary` nested supervisor that gives up now stops the children it
  still holds and ends when its parent leaves the role down. It used to stay
  until the parent ended, so `stopped(parent.role)` never returned and the
  program failed with "program cannot finish".
- When two children of a nested supervisor crash together and it gives up, the
  program's exit status no longer depends on when the stopped supervisor hears
  of the second crash. If that came after the parent had restarted the
  subtree, the second crash counted as unrecovered and the program exited 1
  with the subtree running again. The parent's ruling now answers every crash
  of the subtree it took over, on native targets and in the playground. That
  includes a child that crashes only while the subtree is still stopping,
  after the parent left a `temporary` role down or a group restart stopped a
  `temporary` nested role for good.
- In the playground, a crash in a nested supervisor that gave up, while it
  stops for its parent's restart or because its parent leaves a `temporary`
  role down, names its role from that supervisor down, as a compiled program
  does. The playground still named the parent, so its crash report differed.
- In the playground, a parent whose restart budget is spent reports that it
  gives up as soon as a nested supervisor escalates to it, as a compiled
  program does. The report was missing when the program stopped the parent
  before the nested supervisor had ended.
- In the playground, a `transient` nested supervisor that gives up is
  restarted by its parent, as it is in a compiled program. The playground
  treated the give-up as a requested stop: the subtree stayed down, calls to
  it answered `Dead`, and the program exited 1.
- A one-way send to a full `drop_old` or `coalesce` mailbox no longer waits
  for the receiver's next dequeue after it met a parked call being admitted.
  A receiver whose next handler called the sender back could wait forever.
- A stalled program cancels a turn that was resuming when the stall asked
  and that then waits again. The request found the turn running, woke
  nobody, and the turn parked for good with its cancellation still pending.
- A send wakes a parked worker even when the scheduler's record of parked
  workers is out of date. With spinning off (`HEW_SPIN=0`, or more workers
  than cores) the work could wait until a busy worker finished its turn.
- `string.to_float()` returns the correctly rounded `f64` at once for any
  input. A long exponent such as `"1e9999999999999"` used to hang and a
  20-digit one trapped with `IntegerOverflow`; `"0e400"` gave NaN,
  `"5e-324"` gave zero and ordinary decimals such as `"1.1038"` could miss by
  one bit. The accepted text is unchanged.
- `lines()` on a file, socket or child stream yields
  `.Err(IoError.InvalidUtf8(error))` for a line that is not UTF-8, then ends,
  instead of faulting the reading task.
- `frames(stream.Lines {})` stops at the first newline of each frame, so a
  chunk of many short lines costs time linear in its length, and it waits for
  a long line with one native search per chunk. A line longer than 1 MiB is
  `CodecError.FrameTooLarge` instead of being buffered without limit. A 64 KiB
  chunk of newlines took about a second.
- `io.read_all(timeout:)` that times out, fails or is cancelled returns the
  input it had read to standard input, so the next read starts with it. The
  input used to be lost.
- Decoding a finite number past the `f32` range into an `f32` is
  `.Err(DecodeError.Range)` in every format, as an integer past its type is.
  It used to give an infinity.
- `compress.gzip_decompress` returns every member of a multi-member file, with
  the output limit applied to their sum. It used to return the first member
  only.
- `path.basename`, `dirname`, `extension` and `stem` take time linear in the
  path. Trailing separators, many segments or many dots made them quadratic.
- `io.read_line(timeout:)` ends at its deadline while input keeps arriving
  without a newline, and the part of the line already read stays for the next
  read. A worker used to stay in the read past the deadline and past `SIGTERM`.
- A standard input or output deadline prints as `TimedOut(0)` on every
  platform. It carried the socket timeout code, so Windows described a stdin
  timeout as a failed connection.
- `stream.forward_io` returns `IoError.TimedOut` when a socket write passes its
  deadline partway through an item, and `IoError.Cancelled` when it is
  cancelled. It used to report success.
- A QUIC `send` or `send_timeout` that a deadline or cancellation stops partway
  resets the stream's send side, so later sends fail instead of following a
  truncated item.
- `std.net.http.codec` reads the headers once per call. Parsing a small
  request takes about 85% fewer instructions, and a client that sends 64 KB of
  headers and then single bytes costs a server less than half the CPU it did.
  `request_complete` now also returns true for a message over a limit, so the
  caller stops reading and lets `parse_request` refuse it.
- An editor rename changes every use of a name and nothing else, or refuses
  and says what is in the way. Renaming an actor handler, a parameter that
  calls label, a field that a pattern names, or a method or constant used
  inside an f-string used to leave uses behind. Renaming a parameter to the
  name of a constant in the same function used to change what the function
  computes. An `extern "C"` function keeps its name, because the linker looks
  it up, unless `#[extern_symbol(name)]` gives the symbol separately.
  In a large package, renaming a method that shares its old or new name with a
  trait's method can take up to a minute. The editor keeps answering
  meanwhile, and shows a message from which the rename can be cancelled.
- `hew query refs`, `hew query calls` and "Find references" include actor
  handler calls, argument and `spawn` labels, shorthand field patterns, uses
  under an import alias, uses inside f-strings, and names such as `state` that
  are keywords elsewhere. They leave out builtins that only share a name. A
  query lists the places that could be uses but that the compiler cannot
  confirm, in text and as `unresolved` in JSON, instead of leaving them out.
- A recursive type alias, or a declaration that redeclares a protected prelude
  name, in a peer file of a directory module is reported in that file instead
  of the module's first file. The prelude refusal no longer adds an internal
  identity error.
- A method call on a value of a recursive type alias reports the alias instead
  of hanging the compiler.
- A method call on a trait of a supertrait cycle reports the method missing
  instead of overflowing the compiler's stack.
- A method with type parameters of its own no longer satisfies a trait method
  that has none. A bound or trait object that relied on it is refused with
  `E_TRAIT_BOUND` instead of failing inside the compiler.
- `"ab".repeat(n)` and `pad_left`/`pad_right` with a huge length trap the
  actor with `HeapExceeded` instead of aborting the process, and repeat writes
  its result once at its final length. On WASI a count past the address space
  used to give an empty string.
- A `#[max_heap]` actor no longer aborts the whole process when it drops a
  value from `split`, `lines`, regex captures, `os.env`, `path.join`,
  `fs.read`, an extern call, a codec such as `json.decode`, a failed
  `Node.peer`, or `call.meta` in an interceptor, or when it encodes, formats
  or hashes a map or set it holds. Those values now count against its
  budget, and a refusal traps only that actor.
- A `#[max_heap]` actor can hold any `#[opaque]` handle, generic or not: a
  socket, file, regex pattern, URL, child process, signing key, stream pair,
  `Publication<A>` lease or a package's own FFI type, also inside a closure.
  Spawning one used to fail with a bare `HeapExceeded` in the spawning code.
  A read in such an actor, from TCP, TLS, QUIC, a pipe or a file stream,
  takes at most what the actor can hold, so a reader that keeps one chunk
  live at a time drains any stream on a small budget.
- `pad_left` and `pad_right` write their result once, so a `#[max_heap]`
  actor needs room only for the padded string, as with `repeat`. They needed
  room for the padding twice over.
- In the browser sandbox, a pending `mailbox(self, after:)` message counts
  against a `#[max_heap]` actor's budget from when it is armed, as it does
  natively, so an actor that keeps arming timers traps at the same point.
- `{:?}` renders a fixed array as `[1, 2, 3]`, on its own and inside records,
  enum payloads, tuples, collections and other arrays. A record holding one
  passed the checker and then failed to compile with `E_PHYSICAL_LOWERING`.
- `{:?}` on a value with a part that has no structural rendering, such as a
  record holding a callable, is refused with `E_TRAIT_BOUND` naming that part
  and the type of this package to give `Display`. In a generic function that
  renders a type parameter with `:?` or compares it in `assert`, the call that
  chooses such a type is refused. Both passed the checker and failed when the
  rendering was lowered. A failed `assert` comparison of a generic record now
  shows its fields, not its type name.
- `{:?}` renders a `Vec`, fixed array, `Option` or tuple of `duration` or
  another builtin that prints through `Display`, as `[1s, 250ms]`. A `Vec` or
  array of one was refused with `E_TRAIT_BOUND`.
- `std.net.http.codec` no longer puts a pipelined request in the previous
  body, and refuses a header such as `X-A: b\nTransfer-Encoding: chunked` or a
  second `Host`.
- A peer that stops reading no longer delays calls, relayed circuits or failure
  detection on a node's other connections.
- `Node.shutdown()` sends the replies of handlers that finish while the node
  drains.
- A node frees the actor handles held by a client that shut down, or that the
  cluster has forgotten after a crash. They used to count against the node's
  256 grants until it restarted, so later clients got `LookupError.AtCapacity`.
  It also frees them when an actor stops after its name was published again
  for another actor.
- A supervisor restarting a group of children looks again when a child it
  waits on finishes stopping just as the restart goes back to waiting, and
  sends its wake-up again when the runtime could not queue it. The restart
  could wait for good, and the program ended with "cannot finish".
- A supervisor's stop that starts to wait just after another actor's turn
  ended is looked at once more before the program is reported as unable to
  finish.
- A build rereads the manifests of every local package below the root. A
  local package's own path dependency that moves to another directory, or
  whose requirement or version changes, now reaches the next `hew run`,
  `hew build` or `hew check`, and `--locked` refuses the old `hew.lock` as
  `hew pkg install --locked` does. A build used to keep the package the lock
  had linked. A build judges registry packages by their copies in
  `.hew/packages`, so it still works after the package cache is cleared, and
  replaces a copy edited since the install. A registry copy that has lost its
  provenance is reinstalled from the package cache, checked against the
  checksum in `hew.lock`; the build used to refuse it.
- Each build writes its intermediate objects to a directory of its own.
  Outputs that share a stem, such as `program.one` and `program.two`, used to
  share `program.o`, so one build could delete an object that `--emit-obj` had
  written and concurrent builds could link each other's program. An
  interrupted build removes the directory.
- `runInWorker` in `@hew-lang/wasm-host` starts a queued run's time limit when
  that run starts, so a run no longer pays for the one ahead of it. Runs that
  share a thread or worker now take turns.
- **The Windows installer keeps your PATH entries as they are.** It wrote out
  entries such as `%USERPROFILE%\bin` as fixed folders. Running it again when
  Hew is installed now adds Hew to your PATH if it is missing.
- A `var self` method call in a `select` arm, on a parameter, a vector
  element, a map value or a nested element, and an indexed write through a
  `#[resource]` key held in a variable (`entries[key].push(3)`), no longer
  stops the compiler with an internal error.
- A `match`, `if let` or `let … else` on a borrowed enum or `Option` whose
  payload is a collection of values with no copy no longer stops the
  compiler with an internal error when an arm names an element or loops over
  the collection.
- Closing a monitor just as its node reconnects no longer leaves the peer
  counting a watcher that is gone. The close could be sent before the
  monitor's repeated registration, which nothing then took back.
- **Registry packages with Rust code compile once.** Every `hew run` compiled
  their crate and all its dependencies again. When the installed Rust version is
  wrong, the error now names a fix you can apply. The first build says
  that it is compiling the crate, and Cargo's own output appears only if it
  fails. For a crate of your own, Cargo's output appears as it is written.
- A copy of a record, tuple or other value that holds an `Rc` or `Weak` stays
  a holder until its own scope ends. With `{ let b = a; }`, `a` used to be
  emptied at the copy, so `strong_count()` read one too few, `Weak.upgrade()`
  gave `.None` while `a` was still in scope and a resource closed early.
  A value handed to a `consume` parameter, a collection, a `match` on its
  enum variant or back to its own variable, and one whose copy runs an
  authored `Clone`, still moves at its last use. A tuple, record,
  nested-payload or `let` pattern copies the parts it binds, and the
  variable keeps its value until its scope ends.
- A record literal evaluates its `..base` before its fields, wherever the base
  is written, as `hew fmt` writes it. `Q { ..q, a: { q.b = 99; 7 } }` used to
  read `q` after the field and carry `99`. A base moved out of a variable
  that a field assigns keeps the value the variable had.
- A call no longer copies an argument because a later argument is a call or
  names another variable: `inspect(p, text)` and `read(t, one())` lend `p`
  and `t` instead of running their authored `Clone`. A later argument that
  changes the first one still leaves the call the value it was given.
- A variable passed to a `consume` parameter, declared or inferred, moves
  after the arguments that read it, so `eat(d, d.n)` runs no `Clone` and
  `v = grow(v, v.len())` grows the vector in place. One that a later
  argument changes, as in `eat(v, v.pop())`, is passed as it was, and so is
  actor state, which a call may change without naming it.
- A consuming trait method called on a generic or `dyn` receiver may read the
  receiver in its arguments, as on a concrete type:
  `request.respond(request.label())` no longer reports a use after move.
- A destructuring `for` loop such as `for (k, v) in pairs` copies each item
  at most once, and not at all when it consumes the collection. It used to
  run an authored `Clone` two or three times per item.
- Reading a field of a vector element or map value, or calling a borrowing
  method on one, no longer runs the element's authored `Clone`: `v[0].n`,
  `m[k].n` and `v[0].show()` lend the element as 0.14.0 did. A read whose
  value is kept still copies it once.
- A vector repeat `[x; n]` moves a temporary `x`, or a variable read for the
  last time, into its last element, so it runs an authored `Clone` `n - 1`
  times rather than `n`.
- Reading a field of an element that holds an `Rc`, or calling a borrowing
  method on one, no longer copies the element: `v[0].r.strong_count()` counts
  the holders the program made, not one more.
- The help for `unwrap`, `unwrap_or` and `??` on a `Result` shows how to recover
  with `handle`. It used to suggest `??`, which takes only an `Option`.
- `compileToSandboxBytecode(source)` from `@hew-lang/wasm` works without its
  second argument, as the README shows. It used to throw a `TypeError`.
- `hew-wasm-run --stdin -` gives a program the command's own standard input, and
  a wrong option prints the usage instead of a stack trace.
- `hew new` no longer warns when git is not installed.
- A seed keeps reconnecting when its connection drops while a second
  connection to the same node is being admitted and that admission then
  fails. The failed admission used to restore the dropped connection as live,
  so discovery waited on it until the process restarted.
- A remote monitor or link survives a peer that reconnects at the same
  session just as its old connection is being torn down. The observation used
  to stay with the old connection, and the target's exit never reached the
  watcher while the new connection stayed up.
- A filtered `Node.lookup` treats a peer that answers with an invalid grant
  as declining and waits for the publisher's grant. One faulty peer used to
  fail the whole lookup.
- A call still waiting on a peer when its own node stops reports
  `ConnectionDropped`. The peer forgets the caller's grant once the stopping
  node announces its leave, and its `Unauthorized` refusal could reach the
  caller first.
- An actor that calls `unlink` no longer crashes from that link when the target
  had already crashed. The notice could be queued behind the running handler
  and arrive after it.
- A chain of generic calls that doubles its type argument is refused in less
  than half the time. The checker used to classify the doubled types at every
  call, up to the bound, before refusing the program.
- A body in a generic impl renders or dispatches through a conditional impl its
  bounds satisfy: with `impl<T: Display> Display for Wrap<T>`, `f"{self}"` in an
  inherited trait default, an override or an inherent method of
  `impl<T: Display> .. Wrap<T>`, or in a method with `where T: Display`, no
  longer fails inside the compiler.
- A native actor stops charging a message's slot against `#[max_heap]` once
  its handler runs, as the sandbox VM does, so a handler's parameters no longer
  cost 8 bytes each against the budget. A message that is never dispatched
  still releases its whole charge once.
- `to_string` renders a value whose `Display` comes from a generic impl, such
  as `impl<T: Display> Display for Wrap<T>`, called on an instance or from a
  generic function. It used to fail inside the compiler.
- A dot call on a value declared with an alias of a primitive, such as
  `type Num = i64`, finds the trait methods of the primitive.
- A `Clone` that recurses through trait objects, by cloning or by writing to
  the next link, fails with a recoverable `StackOverflow` once the chain is
  too deep. It used to crash the process natively and under WASI. The
  playground runs such a `Clone` as an ordinary call, so it reaches the same
  depth as a direct recursion. It used to stop with an internal error after a
  few hundred links.
- A deep `Clone` no longer subscribes again to every enclosing level at each
  link: each nested `Clone` shares the cancellation of the copy it runs in. A
  copy of 8,000 links took 9.6 seconds and now takes a fraction of one. A
  `Clone` body that enters `scope ... handle failure` at each link still pays
  for every level it is nested in.
- `math.min`, `math.max` and `math.abs` work inside a generic body such as
  `fn bigger<T: Num>(a: T, b: T) -> T { math.max(a, b) }`, where they failed
  inside the compiler, and at every `Num` type: all integer widths, signed
  and unsigned, and `f32`. Before, only `i64` and `f64` compiled. `abs` of a
  narrow signed minimum, such as `-128 as i8`, traps as an integer overflow.
- `vec.min` and `vec.max` over `f64` or `f32` follow the same rule whatever
  the element order: a NaN element loses to numbers, so `[NaN, 1.0]` and
  `[1.0, NaN]` both give `1.0`, and all-NaN gives NaN. Other ordered types
  keep their order and the first of equal elements. `math.replaces_min` and
  `math.replaces_max` give the same answer for a running minimum or maximum
  in a generic fold.
- Lambda actors at the same position in two modules each run their own body.
  The second one ran the first one's body, or failed inside the compiler when
  their captures differed. Two files of one directory module can also hold
  closures at the same position, which crashed the compiler, and a generic
  call refused in both files is reported in each.
- A lambda actor in a trait default runs as its own actor in each impl that
  inherits the default. Two such impls failed inside the compiler.
- A trait whose supertrait is a compiler predicate, such as `Send`, `Clone` or
  `Serializable`, can be implemented for exactly the types the predicate holds
  of as a bound. Such impls asked for a written `impl Send`, refused
  `Serializable` records, strings and floats, and accepted a resource for a
  `Clone` supertrait, which then failed inside the compiler.
- Closure and lambda actor bodies see the enclosing impl's type parameter
  bounds and a trait's associated type bounds, so `f"{item}"` on a
  `T: Display` or `Self.Item: Display` value compiles there as it does in the
  method body.
- An associated type bounded by `Ord` orders its values in a trait default.
- A generic impl of a trait with a `Clone` supertrait is accepted when its
  receiver clones under the impl's bounds, through a conditional
  `impl Clone` or the derived copy.
- A parameter or receiver whose type has its own `Clone` is copied where the
  body copies it, and only then. Through `dyn`, a direct call or a generic
  bound, the compiler could copy it before the call instead, so a default
  method that called `self.clone()` saw the copy as `self`. A default method
  declared `consume self` now takes its receiver through `dyn`, where it
  failed inside the compiler.
- `hew fmt` keeps the space in `[.. .variant]`. It printed `...`, which does
  not parse, so it refused to format the file.
- An operand that never produces a value, as in `f(panic("p"))`, `f(return 1)`
  or `[return 1]`, ends the expression around it after the operands before it
  have run. It failed inside the compiler.
- `()` can be compared with `<`, `<=`, `>` and `>=`.
- A natively built program whose `main` holds an actor through a stream and
  joins two or more tasks that ask that actor from ordinary functions no
  longer hangs: each such ask fails with `CrashKind.WaitCycle`, as on WASI.
- **Format on save keeps up with typing.** The language server formats the open
  text at once instead of waiting for the check of the last edit, which could
  outlast an editor's save deadline.
- **Neovim, Helix and Emacs start the language server** with the settings in
  `editors/README.md`; `hew-mode` registers it with Eglot.
- **Upgrading replaces the standard library.** The installers left modules
  behind that the new release had removed or moved, and they could still be
  imported. The shell installer also says when no C compiler is on your PATH.
- **Debugging shows what a program is working on.** A breakpoint on a function
  shows its arguments in gdb and LLDB, a loop's variable is readable from the
  first line of its body, and vectors print as `Vec(3) = {3, 4, 5}` in gdb and
  `Vec(3) {3, 4, 5}` in LLDB. Variables the compiler adds stay hidden, `next`
  no longer jumps back to an earlier line, and `hew debug` starts without
  gdb's banner and trust warning.
- A function that is lent a value can pass one of its resource fields on to
  another borrowing call, as in `look(pair.left)`. It used to end in an
  internal compiler error.
- A call that takes a collection together with an element borrowed from it, as
  in `both(first, items)`, is refused with an error that names the element
  instead of an internal compiler error.
- Passing a borrowed element of a collection to a call that takes the
  collection, as in `f(bag.items[0], bag)`, is refused with an explanation. It
  used to end in an internal compiler error.
- A generator can yield an `#[opaque]` resource, such as an HTTP request. It
  stopped the compiler with an internal error.
- A failed `hew test` shows each failure once. It used to print the message
  again as output and a third time in the summary.
- `--watch` sees every save on FreeBSD. A write into a source, a file renamed
  over it and a new source beside it each rerun the command.
- A syntax error names the mistake and the Hew spelling, and the rest of the
  file is still checked: a missing `;` points at the end of its own line, a
  missing `}` names the line of the `{` it belongs to, and habits from other
  languages (`struct`, `func`, `elif`, `switch`, `try`, `:=`, `Vec[i64]`,
  C `for` headers and others) each give one message with its replacement.
- A type error says what to write instead. A misspelt variant, module function,
  type, trait, field, machine state or event names the close spelling, and a
  method, function or type from another language (`unwrap_or`, `sort`, `parse`,
  `substring`, `str`, `Optional` and others) gives Hew's way to do the same. A
  number where a `bool`, `duration` or `string` belongs, and text where a
  number or `char` belongs, come with the conversion.
- An unused import in a file of a directory module is reported in that file.
  The warning pointed into the entry file, where `hew fix` then removed text.
- One mistake gives one error: a misspelt field is no longer also missing, a
  misspelt import is no longer undefined at every use, and a refused machine
  no longer makes each of its states unknown.
- A message handler with type parameters of its own, an actor written without
  `spawn`, and a generic type written without its arguments, such as a bare
  `Vec`, are ordinary errors with a fix instead of internal compiler errors.
- `hew fix` repairs only errors while a program has errors, so it no longer
  changes a `var` that code with a mistake in it still reassigns. It writes
  nothing when its fixes would leave a file that does not parse. `hew check`
  ends with the `hew fix` command when there are fixes to apply.
- `HEW_REGISTRY` selects the registry for installs too. They failed with a
  registry identity mismatch.
- `hew.lock` holds no absolute paths, so `--locked` works in another checkout
  of packages that depend on each other by path. A copied project no longer
  builds against the dependencies of the original.
- `--watch` follows local dependencies, `hew.toml` and, from a subdirectory,
  the whole package.
- `hew tree` shows every level with resolved versions and local paths, and
  `hew pkg outdated` no longer calls local dependencies outdated.
- A library without a `main` field starts in the file named after its package
  in every command, as it did in `hew pkg publish`.
- On Windows a path dependency is linked into the project, as on other
  platforms, instead of copied. Importing a module of a package kept inside
  the project no longer fails with `E_IMPORT_AMBIGUOUS`. A dependency is
  copied only where a junction cannot reach it, on a network share or a FAT
  or exFAT volume, and a failed reinstall leaves the previous link in place.
- On Windows `hew pkg install` works when a package's cache path is longer than
  260 characters.
- `hew add --path` writes `/` in `hew.toml` on Windows, so the manifest works
  on every platform.
- The language server renames a field when the workspace is opened through a
  symbolic link.
- A type parameter's `Send`, `Copy` or `PartialOrd` bound is honoured where
  lambda actors capture, receive and reply, where `Rc.get` reads a value and
  where tuples of the parameter are ordered. A generic `actor |m: T|` with
  `T: Send` is no longer refused.
- A lambda actor in a generic body can receive, hold and return an associated
  type such as `S.Item`, and call a static method through its parameter, as in
  `T.zero()`. The call failed inside the compiler.
- A trait default that copies a collection of `Self`, of a trait parameter or of
  an associated type, as in `v.clone()` with `v: Vec<Self>`, is refused at the
  call for a type that has no copy (`E_TRAIT_BOUND`), and at a coercion to
  `dyn Trait`. It failed inside the compiler.
- Two packages can give one type a method of the same name through different
  traits. A trait the calling file cannot see no longer makes the call
  ambiguous, and calls through a bound no longer fail inside the compiler.
- Copying a very long list built from an `indirect enum`, or sending one to
  another actor, no longer overflows the stack.
- Sending a value nested very deeply through vectors, maps, sets, tuples or
  closures no longer overflows the stack, on its way to an actor or back.
- A very long chain of `Rc` values no longer overflows the stack when it is
  released, or when an actor with a heap limit builds it.
- A very long chain of `dyn` values, or of closures that each capture the next,
  no longer overflows the stack when it is released.
- An `indirect enum` that holds a `dyn` value or a closure no longer stops the
  compiler with an internal error.
- What a `close` drops is released before the `close` goes on, also when the
  closed value is an element of a collection. A loop in such a `close` could
  exceed the actor's heap limit with values it had already dropped.
- A `match` in generic code moves an owned payload out of a local at its last
  use, as it does in other code. It used to copy the payload.
  Encoding dynamic JSON makes about half as many allocations as before.
- Reading `rows[i]`, or looping over a vector that something else keeps, no
  longer copies an element that the body only looks at. An HTTP route makes
  about a tenth of the collection copies it did.
- A `Clone` that panics while a record, enum, closure, array, vector, map or
  set is being copied runs the `defer`s and closes of the code that asked for
  the copy. They were skipped, and an actor whose handler failed this way
  never finished stopping, so `stopped(actor)` waited forever.
- An actor's heap limit counts what a `Clone` builds while a larger copy is
  still being made. The limit used to see only the size of the original.
- Decoding a set or map moves each decoded key and value into it instead of
  copying the key and releasing the original.
- `HashMap.insert` takes a key its caller no longer uses instead of copying
  it and releasing the original.
- A `Clone` may call `Rc.new`, and on WASI it may contain loops and
  recovering scopes. Both used to fail with an internal compiler error.
- `.clone()` accepts a type whose field, tuple element or enum payload is
  declared through a type alias.
- `Rc.new(point.x)` and `rc.set(point.x)` compile when `point` holds only
  plain data. They used to fail with an internal compiler error.
- "Find references" in the editor finds qualified calls such as
  `shapes.area(n)` and methods called from another file.
- A cluster whose nodes all use one seed converges up to the 64-node design
  bound. It stopped at about 20 nodes, when the seed ran out of relayed
  sessions, and printed nothing. A node whose connection table is full now
  says so on standard error.
- A node that restarts, or loses its seed for a while, gets back every peer's
  published names and sees every connected peer as a member. Some names could
  stay missing for as long as both nodes ran.
- A node retries a seed that is down every 2 s or so. The wait used to grow to
  30 s, so a cluster could stay apart that long after its seed was back.
- An idle node listener waits for connections instead of waking about a
  thousand times a second, and a node holds up to 128 direct connections
  instead of 64.
- Renaming a method, field, type or enum in the editor no longer changes only
  some of its uses. A rename that would leave one behind is refused, with the
  file and line.
- `/api/actors` gives the state of an actor that waits inside a handler as
  `suspended`; it said `running` for a sleep or a call in progress.
- A call to a local actor from `main` or a task stays within the budget of
  two heap allocations. It made about four, and the number depended on
  whether the reply was ready when the caller first looked for it.
- On macOS, a call to an actor under a `scope within` deadline and a call
  whose handler faults each make two fewer heap allocations.
- `--trim-paths` and `hew pkg native build` no longer leave local
  directories in a `[native]` Rust crate's library. A `CARGO_TARGET_DIR`
  outside the package, or named through a link or Windows short name, was
  recorded in objects with debug info on Windows and by generated sources
  everywhere. Registry sources kept the Cargo home, and an enclosing
  workspace or an outside path dependency kept its checkout.
- A decode error for a repeated map key or set element names that key or
  element. When a type's own `Eq` made two distinct keys equal, it could
  name the last value nested inside the entry instead.
- `hew fmt` no longer breaks or rewrites these programs: a record base that
  starts with a dot (`{ .. .Default }`) keeps its space, shorthand fields in
  a record literal after a general expression stay shorthand, an empty
  supervisor clause (`supervisor App() { }`) is kept, and a `///` comment
  inside a function body no longer moves past an operator, method call or
  list item.
- Trait default methods compile and dispatch correctly for every impl. A
  default that calls a sibling method works on a generic or specialized
  receiver. Defaults can use `Self.Item` in signatures, annotations and bodies,
  along with its declared bounds, and the trait's own type parameters. A
  `consume self` default owns its receiver, so a resource closes when the
  default returns.
- Bounds on associated types and on a trait's own type parameters apply
  everywhere the type is abstract: `S.Item: Clone + Ord + Eq + Hash` can be
  cloned, compared and used as a map key in a generic function too.
- A type without `Eq` that reaches an `==` in an impl method through a trait
  bound, `dyn`, a `for` loop or an interpolation is refused with
  `E_NOT_COMPARABLE` at the call, not with an internal compiler error.
- Interpolating a generic value, as in `f"{self}"` inside `impl<T: Display>`,
  no longer fails with an internal checker error.
- An associated type means the same thing wherever it is written: as an impl's
  own associated type, as a trait argument
  (`impl<W: Source> Keyed<W.Item> for Pass<W>`), in a bound, in a signature or
  in a default. A default or impl that
  calls a method of an associated type can fill a `dyn` slot and run in a
  `#[nowait]` function when that method does not wait.
- An associated type can be an enum payload, an actor field, a message, an
  element of a generic alias such as `type Items<S: Source> = Vec<S.Item>` and
  part of a value rendered with `:?`. These failed inside the compiler or were
  refused.
- `for` loops, `?` conversions, interpolation, map keys, `clone` through a
  collection and a resource's `close` work with a generic impl or type that
  names an associated type. These failed inside the compiler or were refused.
- A container of a `Clone` parameter, such as `Vec<T>` or a record, satisfies a
  `Clone` bound.
- A container of an associated type meets a bound that its trait declares for
  the associated type, so `type Item = Vec<W.Item>` can fill
  `type Item: Clone`. The same applies to `Eq`, `Hash`, `PartialOrd` and `Send`.
- `Trait.method(value)` calls that trait's method on any receiver a dot call
  accepts: records, built-in types, bounded parameters and `dyn` values. The
  message for an ambiguous method names this form.
- A trait implemented for `Option`, `Result`, `Range`, `Rc`, `Weak` or
  `duration` can be called on a value of the type and through a bound. Calling
  a trait's `var self` method on a built-in value bound with `let` is
  `E_NOT_MUTABLE`, not an internal compiler error.
- A closure in a trait default or a generic impl can compare, copy or render a
  captured value when the type each call supplies allows it.
- A generic function whose recursion needs a longer associated type at every
  call is refused with `E_LIMIT_SPECIALIZATION`, also when each call wraps the
  type in another one. These failed inside the compiler or never finished
  compiling.
- `E_LIMIT_SPECIALIZATION` points at the call that needs too many versions of a
  generic function, not at the function. A type nested 64 levels deep can use a
  trait implemented level by level, and one level more is this error, not an
  internal compiler error.
- Arming and cancelling a timer takes constant time however many timers
  are pending, and stopping an actor cancels only its own timers.
- A `dyn Trait` call passes ownership to a `consume` parameter instead of
  failing inside the compiler.
- A generic call infers a type parameter that appears only as a trait
  argument of another parameter's bound, as `K` in
  `fn read<K, X: Keyed<K>>(x: X)`.
- `for` accepts an iterator adaptor whose item is its inner iterator's
  (`type Item = I.Item;`).
- A completion call to a local actor makes at most 2 heap allocations end
  to end, as §1.3 of the specification requires: none for a scalar or unit
  reply, and one for a reply wider than 16 bytes or one that owns heap
  storage. It previously made 9 for scalar or unit replies and 12 for wider
  records or strings. CI checks this budget, the 8 KB parked-turn budget and
  the cost model on every change.
- A stackful actor checks for cancellation as soon as it resumes at a
  safepoint, before running another loop iteration.
- If `close()` fails while a cancelled frame unwinds, the runtime reports
  the first cleanup failure as the primary fault. Actor constructors also
  drain surviving `Rc` allocations before reading the final fault, so a
  cleanup failure reaches the caller.
- CBOR frame and setup decoders reject trailing bytes, duplicate keys
  and invalid field keys. Encoders and decoders check link policy,
  reciprocity and setup status tags.
- Machine purity checks follow `#[linear]` values through helpers and
  events to their `#[on(abandon)]` hooks. Pure string operations such as
  `to_lower()` work in machines.
- A `dyn (Trait + Send)` value can cross a `Send` boundary when its
  underlying value satisfies the bound.
- Browser string case conversion and trimming follow the same Unicode
  rules as native execution. Browser programs can call
  `observe.scrape()`, `observe.series()` and `observe.barrier()` directly.
- `Node.start` identity failures and WebSocket and TLS errors no longer
  print unsolicited diagnostics to standard error. TLS and QUIC keep
  the OS error code when one is available.
- `fs.list_dir` reports failures even when the OS supplies no error
  number. Confined code can format file, network and process errors.
- A pattern that leaves out a resource, as in `let (_, n) = pair` or
  `Entry { count, .. }`, reads a captured value, a borrowed parameter or actor
  state without taking it. These forms previously failed inside the compiler
  or were refused as a consume.
- `let _ = value` leaves a place with its owner, as a `_` arm does, so the value
  stays usable. It previously counted as a move.
- A `match`, `if let` or `let ... else` in a closure can give away the payload
  of a captured enum, which makes the closure call-once. It was previously
  refused even for one call. An arm that only reads the payload still leaves
  the closure repeatable.
- `let ... else` reads a borrowed or captured enum in place, as a `match` arm
  does. Binding a payload that has no copy was previously refused.
- A `defer` in a `match` arm or after a `let ... else` can read a payload the
  pattern borrows when the function returns early or fails. It was previously
  refused.
- `break` out of a `match` arm that reads a captured record's enum field no
  longer crashes the compiler.
- A pattern can reuse the name of the value it matches, as in
  `if let .Some(held) = held { ... }`, when the payload has no copy. The name
  was previously reported as already moved.
- `??` and `handle` inside a closure can return a captured resource as their
  fallback. The compiler previously failed.
- `E_MUST_CONSUME` for a temporary points at the expression that made the value
  instead of the whole function.
- A generic body reached through a trait bound, an associated function or a
  trait object has its requirements checked for each instance. `==` on a type
  without `Eq` in such a body previously failed inside the compiler.
- A generic body that copies a collection's elements, as in
  `fn dup<T>(v: Vec<T>) -> Vec<T> { v.clone() }`, is refused at the call that
  gives it an element type with no copy. The same holds for `HashMap` keys
  and pipelines such as `filter` and `map`. These calls previously failed inside
  the compiler.
- A lambda actor can take a captured value with no copy, or the payload of a
  captured enum, when it stores a replacement on every path, as a named actor
  can with a `var` field. One that can finish without a replacement is refused
  where it gives the value away. Taking the whole capture and replacing it on
  some paths, or renaming it as in `let kept = lock`, previously failed inside
  the compiler.
- A named actor can read the payload of an enum in a field in place, as in
  `.Some(lock) => lock.n`, also through a nested `match`. One that takes a payload
  out of its state is refused at the move instead of at the pattern.
- A tuple or record pattern inside a payload, as in
  `.Pair((lock, count)) => lock.n + count`, reads a borrowed parameter, a
  capture or actor state in place. It was refused, with an error that named an
  internal variable.
- `.clone()` on a `Vec`, `HashMap`, `HashSet`, `Option` or record that holds a
  resource reports `E_NOT_CLONEABLE`. The error had no code.
- A resource field of a borrowed value or a capture can be passed to a
  borrowing parameter, as in `peek(entry.lock)`.
- The compiler checks reserved metric names against the same built-in
  series as the runtime. Glob errors are classified by cause, independently
  of the host's wording.
- The language server honours `--pkg-path` for definitions, document
  links, references and renames across files.
- `hew test --trace` preserves the failing test’s actor steps through
  shutdown. Previously, the trace recorded only the failure.
- The `monitor_dropped` warning no longer fires when a kept `MonitorRef` is
  taken out of storage and dropped, as in `watches.remove(peer);` inside an
  `#[on(down)]` handler. It still flags a reference dropped where it is made.
- Actor ask quota refusals and `select`-arm traps now attribute their fault
  location to the call expression rather than the last argument or the
  `select` keyword.
- `--opt-level 2` builds of large programs are much faster on every native
  platform. A 4,200-line distributed program on four cores went from 44 to
  about 10 seconds, and from 15 to about 8 without optimization. The compiler
  divides a large program and compiles its parts in parallel, unless the build
  uses `-g`, AddressSanitizer, `--emit-llvm` or `--emit-obj`.

### Removed

- The runtime's circuit breakers and its hand-built supervisors, which no Hew
  program could reach, and the three `supervisor_circuit_*` trace events.

### Security

- `hew pkg` checks publisher keys, registry keys and archives more strictly,
  downloads over HTTPS only from an HTTPS registry, bounds what it unpacks, and
  keeps key and token files private to their owner.
- `hew doc` shows raw HTML in Markdown as text, without its comments and with
  `<br>` as a line break, and leaves out script links.
- The profiler's HTTP server (`HEW_PPROF`) answers only local requests, and
  `hew live` checks who sends it a reload.
- Standard library and host limits: HTTP responses are refused by their declared
  size, stalled WebSocket clients no longer hold up others, `@hew-lang/wasm-host`
  bounds its file system and output, and encoding a document longer than `bytes`
  can hold fails instead of ending the process.
- `hew pkg` checks packages from the official registry against a registry key
  that Hew carries. It downloads packages cached by an earlier version again,
  so run `hew pkg install` online once before you build offline.
- Markdown with many nested image wikilinks, `![[![[…]]]]`, no longer takes
  time that grows with the square of its length to render
  (`RUSTSEC-2026-0433`). Only the innermost one is now an image; the outer
  brackets stay as text. This covers `std.encoding.markdown` and `hew doc`.
- `hew-live-node` moves to the Wasmtime 48.0.12 long-term-support release,
  from 49.0.6, which no longer receives fixes. This clears 18 Wasmtime
  advisories, among them `RUSTSEC-2026-0634` and `RUSTSEC-2026-0637`: in both,
  Cranelift could miscompile a crafted component so that it ran arbitrary
  native code in the node that hosted it. An authenticated deployment or job
  peer could send such a component to `hew-live-node serve`.
- The release dependency check and `THIRD-PARTY-LICENSES` now cover every
  optional feature. Before, they missed the Wasmtime crates that ship in
  `hew-live-node`, so its advisories went unreported and its licence notices
  were missing from the release archive.

### Known issues

- `hew pkg install` can report that no version matches when a later dependency
  lowers a package's version. Naming an older version yourself avoids it.
- If an actor panics in `init` or in its `#[on(start)]` hook, actors that
  monitor it receive `DownReason.Terminated` instead of `Crashed`, and actors
  linked to it are not told. The `spawn` itself still fails with the panic.
- A program can end before a `one_for_all` or `rest_for_one` group restarts
  if the group's `#[background]` child was ended just as `main` returned. The
  end of a `#[background]` actor isn't work that a program waits for.
- `std.net.http.codec` still reads a message's head again after each read.
  A client that sends 64 KB of headers and then single bytes can cost a
  server seconds of CPU time. Give a read loop that serves untrusted clients
  a deadline.
- `restarted(sup.child)` can return although failures of other children are
  about to end that supervisor, so the next call can fail. For a nested
  supervisor, wait with `restarted(sup.nested)` instead.
- A crash hook must not wait for `restarted` on its own role or on a
  supervisor above it, directly or through other actors. The program then
  ends with "program cannot finish".
- A request to an actor that is being terminated can be answered `Dead`
  instead of with its reply when a resource's `close` runs a very long loop.
- When thousands of dynamic children crash and are all stopped while a slow
  `init` holds up their restarts, stopping them takes time that grows with
  the square of their number: about 35 s for 4,000.
- A stop of a supervisor whose children keep crashing can wait until its
  restart budget runs out.
- When a supervisor is stopped while it restarts a child, and that child's new
  `init` or `#[on(start)]` panics, the panic is not reported, and the program
  can exit with status 0.
- In the browser sandbox, `terminate` still waits for the stop hook of a dynamic
  child that its stopping supervisor refused.
- In the browser sandbox, overlapping failures of one supervisor can go
  differently than in a compiled program. A child can read `Restarting` though
  the restart budget is spent, a group can restart twice and bring back a child
  that was stopped, `terminate` can wait, and the exit status can be 1 instead
  of 0. Check such a program with `hew run`.
- A generator that yields inside a `scope` of its own, or that forks, stays tied
  to the cancellation of whoever read it first. If the first read is inside
  `scope within 10ms { ... }` and that time later runs out, the next read
  outside the scope fails. Read such a generator once outside the scope before
  using it inside.
- `try_recv` on a generator that is still computing can return no item when
  other work is waiting, and a time limit around that call may not stop the
  generator. Use `recv` to wait for the item.
- A bounded actor (`#[max_heap]`) attached to a TLS or WebSocket connection
  with `attach` traps with `HeapExceeded` if the peer sends faster than its
  handler drains the messages. For a peer you do not trust, read with
  `conn.read(size)` or `recv()` instead of attaching.
- On a machine without the Rust version Hew pins, `hew test` over several
  packages with Rust code can fail with `E_NATIVE_TOOLCHAIN`, because each
  package starts its own `rustup toolchain install` at the same time.
  Install that toolchain once first, then run the tests again.
- Filling a large `HashMap` or `HashSet` from a loop over another one takes
  quadratic time: copying 350,000 integer entries takes about 4 s, and
  1.4 million about 68 s. To copy a map, use `clone()`; to build another map
  from one, insert from its sorted keys instead of looping over the map
  itself. Sets and maps keyed by whole numbers stored as `f64` are also slow
  to fill, and these workarounds don't help them.

## [0.14.0] - 2026-12-14

### Added

- Browser hosts can opt into live, non-replayable execution with
  `runForResult`. Hew programs can generate UUIDs and random bytes,
  sign and verify JWTs, and hash and verify passwords.
- Hot observation in the sandbox VM counts completed actor turns and
  guest bytes allocated and freed, including short-lived actor state.
- Browser hosts can supply separate input and output directories for
  ordinary `std.fs` file opens, reads and writes. File streams use the
  same input directory. Hosts with file handle removal can delete files
  in the output directory. Path inspection and glob expansion use the
  input directory.
- Browser tests can read the replay seed with `testing.seed()` and run
  ready work with `testing.settle()` without jumping to a future timer.
- `hew-live-node describe` pairs a portable transform with a qualified
  operation and revision. A queue can give it a local name and choose
  workers whose execution profile matches the contract.
- The experimental Linux SDK includes the processor launcher, coordinator
  sources and public actor interfaces. A durable queue keeps accepted
  transforms and results across restarts.
- Build WASI commands with the prebuilt SDK and `wasm-ld`. The SDK ships
  the target C library, so you can link a guest without installing Rust.
- Browser programs can split strings into lines and use `std.deque`.
  Deques support both ends and close on scope exit.
- Preview machine events with `std.machine.preview`, commit reviewed events
  with `std.machine.plan` and search for counterexamples with
  `std.machine.explore`. Keep bounded undo and redo history with
  `std.timeline`. See the [value tools guide](docs/guides/value-tools.md).
- WASI programs can combine paths, inspect files and expand glob patterns
  under directories preopened by the host.
- Browser programs can wait for an absolute deadline with `sleep_until`.
  Periodic handlers keep their fractional millisecond intervals.
- On WASI and in the browser VM, `os.temp_dir()` reads the guest's
  `TMPDIR`. It returns a path without opening a directory.
- Browser programs can use `std.os` with their own environment. The VM
  copies the variables supplied to each run.
- Build command arguments, spawn options and HTTP server limits on WASI
  without starting a child process or listening on a socket.
- Validate endpoints and build TLS and WebSocket options on WASI without
  requiring a socket from the host.
- WASI embedders can drain a set of actors with `hew_actor_drain_set`
  and release the result with `hew_actor_drain_outcome_free`.
- WASI programs can read and write files and consume file streams under
  directories explicitly preopened by their host.
- WASI programs can read command-line arguments, work with their own
  environment and read the guest working and home directories through
  `std.os`. The host chooses the arguments, variables and directory grants.

### Fixed

- Sending more than once through `mailbox(..)` over a lambda actor's
  handle no longer aborts with "unowned actor identity release". Each
  copy of a lambda actor's handle now keeps its own reference.
- On Windows, cancelling a WebSocket write to a paused reader now lets the
  sending task stop. A partial frame closes that connection, and unrelated
  connections keep working.
- In the browser, appending or slicing a large collection no longer passes
  its elements as separate JavaScript arguments.
- `Stream.take` honours the full count on WASI and in browser programs.
  An unsuccessful non-blocking read leaves the count unchanged.
- In the browser, `math.abs` on the minimum signed integer reports
  `IntegerOverflow` and runs cleanup.
- Optimized Wasm builds can suspend and resume an ask 10,000 calls deep
  without reserving space for the reply on every caller’s stack.
- When an actor stops before dispatch, the browser VM releases queued
  payloads in the same order as the native runtime.
- The browser VM drains completed child tasks without growing the JavaScript
  stack and reports a task's cleanup failure at its origin.
- In the browser VM, recover the original request when a selected actor
  call is refused. A failed `main` now cuts outstanding work after cleanup.

### Changed (breaking)

- `hew install` now checks compiler requirements for the project, path
  dependencies and cached packages, including locked and offline installs.
- `std.crypto.password.verify` reports unreadable password records as
  `MalformedHash` even when the outer PHC format parses.
- Configure node listeners, seeds and dials with endpoint URIs. Native
  executables infer transports or accept `--transports`. Replace the old
  node support flags, environment settings and native node record as
  described in [the migration guide](BREAKING.md#hew-0140).
- Browser runs with `HEW_GENERATE_POLICY` use the generator clock and
  argument zero. Omit it when running with browser directory handles.
- On WASI, calling `observe.barrier()` inside an actor now returns
  `ObserveError.ActorTurn`. Call it from the requesting task instead.
- Timers due in one tick wake by deadline, with ties in registration
  order. Deterministic runs can select a different winner in a race.
- Observe snapshots and traces follow the selected runtime. Remove
  manual actor registration from Rust profiler clients. WASI commands
  and reduced native builds now measure heap, actor and mailbox activity.
- WASI commands can replace a file without a process ID. An unconfirmed
  directory sync returns `CommitError.Uncertain` after replacement.
- The live processor interface and transport now carry execution profiles
  and optional job contracts. Rebuild the transport and regenerate callers.
- Limit jobs pinned to one processor to its share of the example queue.
  Movable jobs can use all available slots and upload bytes.
- Closing a browser actor stream before dispatch releases the queued
  arguments without starting the producer. A wait on a supervised role
  now detects a cycle through the selected actor.
- Report a single actor failure when a handler observes an external stop.
  Retain independent cleanup failures and omit child cancellation acknowledgements.
- Record new replay schedules for pipe writes, browser collection callbacks
  and browser stop hooks. A ready pipe write and a call to `Hash` or `Eq`
  can continue in the current turn. Releasing a message no longer wakes
  a sleeping actor. Browser stop hooks take a scheduler turn.
- In the browser, replacing an empty string leaves the original text intact.
- Recompile saved sandbox programs with rejecting `select` arms. The VM
  requires the request layout at the point where a call can be refused.
- The sandbox compiler takes the checked sources when emitting bytecode.
  Actor failures and captured frames now include available source locations.
- Remove `BuiltinTypeRole::WasmNativeOnlyHandle`. The checker identifies
  native handles by their standard library declarations.
- Actor-set drain reports a pinned actor as still live when the deadline
  expires before it can be released.
- Version 2 of the Wasm capability manifest generates Rust capability
  identifiers from feature rows and removes separate backlog identifiers.
- The Rust checker API drops `WasmUnsupportedFeature::FilesystemStreams`.
  WASI file operations now check the guest's directory grants at run time.
- The Rust checker API drops the WASI timer warning variants and
  `WasmFeatureDisposition`. Timer calls and periodic handlers are supported.

## [0.13.1] - 2026-12-13

### Added

- Give an independently built worker a portable job through a processor
  grant. The worker can fetch a missing component from its caller without
  granting the caller permission to deploy a service.

- `hew wire emit main.hew --actor original.Worker` preserves the
  provider's qualified owner in a standalone interface. Handwritten
  interfaces can use the same `#[wire(owner = "original.Worker")]`.

### Changed (breaking)

[BREAKING.md](BREAKING.md#hew-0131) has migration steps for each change.

- `NodeConfig` gains `local` and `NodeTransport` gains `Unix`. Use
  `--node-support` and `HEW_NODE_SUPPORT` to restrict node connections.
- Node wire version 14 uses hybrid TLS 1.3 and independent Ed25519 node
  identities across Unix sockets, TCP, QUIC and relays. Re-enrol nodes with
  fresh keys. Managed deployments can use SPIFFE admission and ephemeral
  replicas.
  Start nodes with a complete `NodeConfig` and keep persistent keys and
  session journals private to the service account.
- Rust frontends constructing actor declarations or protocol descriptors
  must supply the optional service owner.
- Isolated jobs now use a bounded cache per submitting node. Digest-only
  calls may need to resend a component after eviction.
- Re-uploading a validated live component repairs a damaged cache entry
  with the same digest.
- Regenerate the experimental live node transport on both peers for the
  generation-checked `route_at` operation and the separate processor service.
  Local native filters must match the transport compiler build.
  Rust embedders must handle the new `Stage::Transform` timeout.

### Fixed

- Windows programs could exit during their first encrypted connection.
  Rebuild Windows executables with Hew 0.13.1 to pick up the runtime fix.
- A pending pipe write keeps its value layout until the transfer finishes,
  including when the reader closes the pipe.
- A native actor callback that returns without replying or suspending now
  releases its reply sender. Cancelling the unanswered call releases the
  request and any associated service grant.
- A cycle through a callback on another node could hang if a probe
  reached the peer before the request. The request now goes first.
- A group restart accounts for simultaneous child failures before
  starting replacements. Exceeding the restart limit ends the tree.

## [0.13.0] - 2026-12-11

### Changed (breaking)

[BREAKING.md](BREAKING.md#hew-0130) has migration steps for each change.

- Rust tools constructing `HirModule` must reserve binding IDs for synthetic
  callables with `first_synthetic_binding`.
- TCP nodes, QUIC mesh and node relays require hybrid post-quantum key
  establishment. Upgrade communicating clusters together.

- Service grants check request and reply schemas at import. Rebuild both
  ends. Handle `ActorError.Refused` on a contract mismatch.
  Offers for other services stay available for their own receivers.
- Native registration moves from `hew_node_api_register_handle_string` to
  `hew_node_name_register` with an actor type ID. Use unsigned 32-bit
  restart and time limits with `hew_supervisor_new`.
- Move `link` and `monitor` outside `defer` because they may wait. An
  `#[opaque]` close must consume its receiver on every path.
- `Node.register` returns `Result<(), RegisterError>` instead of an `i32`
  status, and works before `Node.start`. `LookupError` gains `TypeMismatch`.
- `stopped` returns the `DownReason` the actor or tree ended with, instead
  of unit.
- A dropped connection to a peer the failure detector still counts as live
  holds its remote monitors and links instead of ending them. They register
  again when the peer reconnects at the same session, and end with
  `MonitorLost` only once the peer is ruled DEAD, leaves, or restarts.
- A type written with the wrong number of type arguments is refused. It
  compiled when unused, and otherwise failed with a mismatch such as
  ``expected `Vec<i64>`, found `Vec<i64>` `` or an internal compiler error.
- A `#[linear]` type marks one `#[on(abandon)]` method, which runs when a live
  value is released by a fault, a cancellation or an undelivered message;
  `abandon(value)` runs it explicitly.
- A linear value is never released implicitly on a normal exit. Consuming
  methods, closes and abandonment actions consume each linear field of their
  receiver; an abandonment action cannot move `self` whole
  (`E_ABANDON_MOVES_SELF`); assigning, inserting or clearing linear elements
  of a `Vec`, array or `HashMap` is refused (`E_OWN_ELEMENT_RELEASE`); a
  linear type cannot be a map key or set element; a linear value cannot
  become a `dyn Trait` (`E_OWN_LINEAR_ERASURE`); a linear actor state
  field is assigned only after it is taken on every path; and streams, tasks and
  generators holding linear values are linear themselves.
- `Vec.append` is refused for an element type with no copy, such as a
  resource or a linear type (`E_ELEMENT_NO_COPY`), and for a type parameter
  without a `Clone` bound; move the elements with `into_iter` and `push`.
- `abandon(self)` inside an ordinary consuming method runs the abandonment
  action, and trait-impl consuming methods protect their receiver on a fault
  like inherent ones. Unbounded recursion through an abandonment action or a
  `close` fails with `StackOverflow` instead of crashing the process.
- The `std.net.http` server closes a client that does not send a request
  head within the request timeout (30 seconds by default), including an idle
  kept-alive connection, and serves at most 1024 clients at once.
- The package cache is read only from its per-registry directories under
  `~/.hew/packages/.registries/`; packages cached by older releases directly
  under `~/.hew/packages/` are no longer used.
- A link's partition behaviour is written at the call:
  `link(peer, on_partition: LinkPartition.Unlink)` survives the peer's node
  being ruled unreachable, and a plain `link(peer)` crashes with
  `PartitionDetected`. `set_partition_policy`, `PartitionPolicy`,
  `PartitionPolicyError` and the `hew_set_partition_policy` export are
  removed; a send or ask to a peer ruled dead always fails with `Partition`
  until it rejoins.
- A remote link reports what a local link reports: the peer's crash crashes
  the linked actor whatever the partition choice, and its clean stop,
  termination or this node's shutdown do not.
- `hew fmt --migrate`, `--root` and `--exclude` are removed. Retired spellings
  are still refused with the current spelling in the error.
- `toml.encode` and `toml.decode` refuse a `Vec`, `HashSet` or `Option` as the
  document root at compile time, as they already did for other non-table
  roots.
- `hew check --format json` and the language server report a diagnostic's
  `E_*` code as its `code`, matching the terminal's `error[E_*]` header,
  instead of a broader kind such as `InvalidOperation`; the message no longer
  repeats the code.
- Type-checker and parser errors that reported a plain kind, such as
  `Mismatch`, `UndefinedVariable` or `UnexpectedToken`, now report an `E_*`
  code in the terminal, JSON, the language server and the playground, and
  each code has a reference page. Raw-pointer dereferences in `unsafe` exit
  with code 3 as a compiler limitation.
- Fifteen kinds of `InvalidOperation` error, among them operators,
  comparisons, indexing, `for` loops, loop labels, `defer` exits, `?`, record
  patterns, `main`'s signature and `await`, now report their own `E_*` codes,
  each with a reference page.
- A `main` that panics or traps stops the program: actors still working are
  cut and reported, idle ones run their stop hooks, and the run exits 1.
  Before, it kept running until every actor finished. `HEW_SHUTDOWN_WITHIN`
  gives that work time to finish.
- A `duration` prints in its largest unit, such as `1.156299313s` or
  `1m30s`, instead of a nanosecond count such as `1156299313ns`.
- A top-level supervisor that fails (budget spent, or `Escalate` past it)
  stops its tree and requests shutdown; the run exits 1. Before, the process
  kept running with a dead tree.
- A crash of a `temporary` child, or one an `#[on(crash)]` hook answers with
  `GiveUp`, no longer makes the run exit 1: the supervisor ruled as declared.
- `stop` and `terminate` on an imported actor release this node's grant:
  later calls return `ActorError.Dead` and `stopped` returns at once. They
  used to do nothing. The remote actor keeps running.
- `peer.export` refuses an imported actor with `ActorError.RoutingFailed`
  instead of `ActorError.Dead`.
- A `one_for_all` or `rest_for_one` restart stops a `temporary` sibling and
  does not start it again, and leaves down a sibling whose requested stop its
  kind does not bring back. Before, the group ran the sibling's `init` again.
- An `#[on(crash)]` hook that answers `Escalate` stops its supervisor, which
  escalates once, as when its restart budget runs out. Before, the supervisor
  kept running and escalated again on its next escalating crash.
- `stop` of a top-level supervisor while it restarts children after a crash
  waits for that restart to settle, so the crash counts as recovered and the
  program exits 0. Before, the stop cut the restart and the run exited 1.
- `terminate` of a supervisor, top-level or nested, while it restarts
  children after a crash is never held: it cuts the restart and the crash
  stays unrecovered.
- When a shutdown is requested or a termination signal arrives while a crash
  restart's replacement is still in its `init`, the replacement is cancelled
  and a stop held behind it applies. Before, a replacement whose `init` never
  finished kept the program running, and a termination signal did not end
  it. A restart under way when `main` returns still finishes as ordinary
  work.
- A replacement that faults in its `init` is a crash of its role: the
  supervisor restarts the role again within its intensity and after its
  `backoff`, and gives up, with the give-up line, only once the intensity is
  spent. Before, a compiled program's supervisor gave up at the first such
  fault whatever its intensity, without the give-up line, and a parent
  rebuilt an escalated nested supervisor once.

### Security

- Encrypted standard library connections and HTTPS clients prefer
  X25519MLKEM768 with compatible servers.

- A quic-mesh node completes inbound handshakes concurrently, each within
  5 seconds. One client that stalled its handshake blocked every other peer
  from connecting for 30 seconds.
- A TCP node authenticates at most four inbound connections at once from one
  address. Idle connections from one source could hold every admission slot
  and keep enrolled peers out.
- `hew tool live` accepts only the worker it started on its control
  connection. Another local process could connect first and receive the
  session's commands.

### Added

- `hew wire emit file.hew --actor Name` writes an importable service
  interface. Providers can also implement a hand-written interface composed
  from several sets of receive signatures. Use `--package store` to create
  an importable library with API documentation and operation identities.
- `std.net.service` acquires named services and exchanges grants between
  peers. Providers can add operations while retaining existing clients.
- `whereis<A>(name)` returns the local actor registered under `name`, only
  when it was registered as `A`, and `Node.unregister(name)` withdraws a
  name. Names work without a node; a running node publishes them, including
  names registered before it started.
- `std.work` shares a pipeline's work with nodes that join while it runs.
  `work.map(name, source, transform)` works like `pipeline.map` on the busy
  node; any enrolled node that calls `work.serve(name, transform)` takes jobs
  from it. A helper's jobs return to the queue if its node leaves or is ruled
  dead, and each result is delivered once.
- `HashMap.replace(key, value)` stores a value and returns the one it
  displaces as an `Option`, for any value type; it is how a map of linear
  values is filled.
- `ActorError.outcome()` says whether a failed call's handler ran, as a
  `CallOutcome`: `NotRun` (safe to repeat), `Ran`, or `Unknown`.
- Every compiler error code has a reference page: `hew explain E_NO_MAIN` shows
  it in the terminal, and docs.hew.sh/err/E_NO_MAIN (or hew.sh/err/E_NO_MAIN)
  online. Each page explains the cause and shows a failing example and a fix,
  and CI checks that every emitted code has a page whose example still
  produces it. `hew --help` mentions the reference, and the language server
  links each coded diagnostic to its page.
- Enums, `Option` and `Result` are `Hash` when every payload is, so they can
  be `HashMap` keys and `HashSet` elements, alone or inside records, tuples
  and `Vec`s. A hash mixes the variant's tag, then its payload fields; an
  `impl Hash` on an enum now replaces the derived hash. A fieldless enum's
  hash and equality compile to a tag read with no payload dispatch, and its
  variants never share a home slot in a table with at least as many slots.
  Native code and the sandbox compute the same hashes.
- The `monitor_dropped` warning flags a `MonitorRef` dropped where it is
  made, as in `monitor(x).is_ok()` or `let _ = monitor(x)`. Dropping the
  reference closes the monitor, so such a watcher never gets its DOWN
  notification.

### Changed

- The sandbox VM names the actor a failure ends in the lines native writes,
  `hew:   in actor Worker#2 handler Worker.run` and
  `hew:   supervised as App#3/worker`, in place of
  `hew: actor crash in Worker.run (actor 2): UserPanic`. Spec §5.8 states
  which actor a failure names.
- On x86_64 and aarch64 Linux, macOS and FreeBSD, a function whose only
  suspension points are loop or recursion safepoints is compiled as an
  ordinary function instead of a coroutine. When its turn has run long enough
  and other work waits, the runtime parks the turn's pooled stack and resumes
  it later, so fairness, cancellation and shutdown deadlines behave as before.
  Optimized objects and IR shrink substantially, and recursive code runs much
  faster (`fib(32)` drops from about 330 ms to about 25 ms).
  WebAssembly keeps the coroutine lowering.
- On the same platforms, `sleep` no longer makes a function a coroutine
  either: a sleeping turn parks its pooled stack until the timer or a
  cancellation wakes it. Pooled stacks are carved from shared reservations
  instead of one mapping each, so the number of turns waiting at once is
  not bounded by the kernel's mapping limit.
- On the same platforms, an actor ask no longer makes a function a coroutine:
  the asking turn parks its pooled stack until the reply, a deadline or a
  cancellation wakes it. Code that a generator, a runtime callback or a
  runtime-run release reaches keeps coroutine waits, so a selection can still
  abandon a step in progress there.
- On the same platforms, native I/O (files, sockets, processes, sink
  finishes, shutdown waits) and offloaded calls no longer make a function a
  coroutine: the waiting turn parks its pooled stack until the operation
  completes or a cancellation wakes it.
- On the same platforms, a stream `recv()` or `send()` no longer makes a
  function a coroutine when its element needs no waiting cleanup: the turn
  parks its pooled stack until the pipe has an item or room, or a
  cancellation wakes it.
- On the same platforms, a task scope, `await`, or a `handle` that recovers a
  scope's failure no longer makes a function a coroutine: an ordinary
  function keeps the scope's state on the turn's stack, and the body's waits
  and calls observe the scope's cancellation and deadline. A function that
  creates a closure, such as one that forks, is still a coroutine.
- A turn of any depth parks its pooled stack; it used to keep its worker when
  more than 256 frames deep. Parking walks the turn's frames with a buffer
  off the stack, so a waiting turn keeps about two pages of its stack
  resident (100,000 actors waiting on streams use about 7 KB each beyond an
  idle actor).
- Cleanup after a fault, a cancellation or an expired deadline in a
  `#[max_heap(N)]` actor has a 512-byte reserve, so `defer` blocks and `close`
  methods run after `HeapExceeded` instead of faulting on their first
  allocation.

### Fixed

- A callback that wakes an actor while its task waits on a remote peer
  can no longer suppress both nodes' checks for the same wait cycle.
- A work hub waits for a helper to acknowledge the end of the queue before
  withdrawing its grant. The last reply could be lost during shutdown.
- Actor construction keeps explicit arguments alive while initializing
  collection defaults. This combination could crash the compiler.
- `hew test` finds inline tests when given a standard library source file.
- Retiring an actor turn releases its wait graph entries, even when a
  task still holds a wake handle.
- The language server identifies service interfaces in hover and hierarchy
  views and excludes them from `spawn` suggestions.
- FreeBSD release libraries retain the stack and scheduler thread-local
  symbols when cross-linked with Zig.
- A fault in a field initializer or `init` of a supervisor's child names the
  actor whose turn spawned the supervisor. Native named no actor.
- A fault in an `#[on(stop)]` hook or a `#[resource]` close of an ending
  actor's state names that actor and its supervised role in the sandbox VM,
  which named no actor.
- A generic function can offer or receive a generic actor through
  `peer.export` and `peer.receive_service`. It failed to compile with an
  internal compiler error.
- `for item in v.into_iter()` over a `Vec` of linear elements compiles when
  the loop reads every element; it was refused with `E_MUST_CONSUME` on the
  loop's hidden cursor.
- A peer's first call can use the route as soon as the cluster announces
  the connection. Previously, a call made during a join or reconnect
  could see a live peer and fail with a stale reference.
- Once a supervisor gives up, callers outside its tree can no longer
  reach a child that has yet to stop. A child's stop hook and the tasks
  it forks can still call a live sibling.
- A call that races a permanent or transient role's restart answers
  `Restarting`, not `Dead`, when the incarnation that refused it was already
  replaced, also when the role sits below a nested supervisor its parent
  restarts.
- A crash whose role a sibling's group restart took while its
  `#[on(crash)]` hook ran is ruled by the hook's answer: `Restart` joins that
  restart, `GiveUp` leaves the role down instead of the group starting it
  again, and `Escalate` escalates once. A crash below a supervisor that
  escalated joins the escalation. These left the program exiting 1 after
  every role had returned.
- A stop requested of a nested supervisor while it restarted a crashed child
  waits for that restart to settle, so the crash counts as recovered, and no
  longer escalates to the parent, which restarted the stopped subtree and
  charged its own budget.
- A `permanent` nested supervisor stopped by a `stop(parent.role)` that was
  held behind its restart is started again once it has stopped. Before, the
  role answered `Restarting` for the rest of the run.
- A parent's rebuild of an escalated nested supervisor whose replacement's
  `init` waits on work that cannot arrive is reported as a stall, naming the
  crashed role, and the run exits 1. Before, the program idled until a
  signal.
- A restart whose replacement's `init` waits on work that cannot arrive is
  reported as a stall and the run exits 1 on every engine. Before, native
  runs counted the restart as a source of progress and hung.
- A group restart whose sibling's stop hook or resource close waits on work
  that cannot arrive is reported as a stall, and the ladder cuts the hook.
  Before, the restart counted as a source of progress and the program hung.
- A crash of a child that a sibling's group restart had already taken counts
  as recovered when the group starts the role again before the crash reaches
  the supervisor. Such a run sometimes exited 1 with every role running.
- `stopped` on a nested role whose stop waited for a restart returns only
  once that subtree has ended. It could return while the restarted child
  still answered calls.
- An `Escalate` answer under a top-level supervisor rules the tree ending
  before `restarted` returns, so a sibling called next is `Dead` instead of
  sometimes still answering.
- An actor wait cycle that crosses nodes now crashes the turn that closes it
  with `CrashKind.WaitCycle`, as a local cycle does. Before, such calls waited
  until a deadline, or forever without one. Both nodes need this release; the
  wait probes it sends are gated on a new handshake feature bit, so older
  peers are unaffected.
- A remote call or submission to a peer the failure detector has declared
  dead returns `ActorError.Partition` at once. When the peer stopped
  answering without closing its connection, such as a frozen process, every
  call after the first waited forever.
- A `Tcp` node given a QUIC mesh identity file, or a `QuicMesh` node given a
  TCP one, says so and names the command that creates the right key, instead
  of reporting a bad magic number or an oversized identity file.
- `hew check` refuses `peer.export` and `peer.receive_service` for an actor
  with a receive handler that lacks `#[wire]`, or with no handlers, and names
  the handlers. `hew check` used to pass and `hew build` failed with an
  internal compiler error.
- A call or waiting send inside `scope within` that is still waiting when the
  deadline passes cancels the scope, whose `handle failure` sees `.Deadline`.
  The call's own copy of the deadline could expire first and resume the body
  with `Err(TimedOut)`, so `.expect(...)` there panicked about once in a
  thousand rounds instead of reaching the handler.
- A debugger shows a local of an ordinary function as unavailable until its
  first assignment, as it already did in coroutine bodies, instead of
  whatever its stack slot held. Functions that now park their stack while
  they sleep stay honest in a debugger.

### Documentation

- The language specification, guide and reference now match the compiler on
  message payloads (closures, generators and lambda actor handles are local
  payloads when their captures are `Send`; `#[opaque]` handles never are),
  `HashSet` element types, field reads through `Rc`, and the keyword tables. Six diagnostic
  codes the specification named but no compiler emits are gone, and
  `make spec-tables-check` keeps the keyword tables and every cited code
  in step with the compiler.
- The monitor examples in the guide and the distribution specification use
  the current `DownReason` variants (`Stopped` and `Terminated`, not
  `Exited`) and are now compiled with the documentation tests. The guide's
  example keeps its `MonitorRef`, since dropping it closes the monitor.

## [0.12.0] - 2026-12-08

### Changed (breaking)

[BREAKING.md](BREAKING.md#hew-0120) has migration steps for each change.

- Untyped integer arithmetic in a float context now computes in floating
  point: `let half: f64 = 7 / 2;` gives `3.5` where it gave `3`. An untyped
  literal binding that reaches a float context becomes a float everywhere it
  is used, so after `let n = 7; let half: f64 = n / 2;` the unannotated
  `let q = n / 2;` is also `3.5`. To keep integer division, annotate the
  binding and cast its float uses: `let n: i64 = 7;` and
  `let half: f64 = (n / 2) as f64;`.
- Integer-only expressions such as `1 << 3` and `~3` require an explicit
  cast in a float context.
- The values of an `if` with no expected type join only at one type, as a
  `match`'s arms already did: `if c { small } else { wide }` with an `i32` and
  an `i64`, or an integer and a float, needs `as` on one side. A literal still
  takes the other value's type.
- A struct-variant pattern follows the record rule: it names every field or
  ends with `..`. `.Moved { tint }` on a variant with other fields is
  refused; write `.Moved { tint, .. }`. A machine state's pattern still names
  only the fields the state declares.
- `(x,)` is refused in a type, value or pattern; it read silently as `x`,
  whose `.0` then failed. There is no one-element tuple.
- A literal index outside a fixed array's length, such as `a[3]` on
  `[i64; 3]`, is a compile error instead of a run-time fault.
- `\xHH` above `\x7F` is refused outside `b"..."`, with a hint to write the
  character as `\u{HH}` or the byte in a byte string.
- Duplicate parameter names are refused at the second name.
- `link`, `unlink` and `monitor` on a supervisor handle are refused at compile
  time; before, they compiled and faulted when they ran.
- `CrashKind` gains `WaitCycle` and `TrapKind` gains `ActorWaitCycle`: a wait
  cycle crashes the turn that closes it with that kind, instead of as an
  ordinary panic. Exhaustive matches over either enum need the new arm.
- A `var self` method's deferred actions run before its receiver returns to
  the caller, so the caller sees what they write, on return and when the
  method fails. With
  `impl Point { fn bump(var self) -> i64 { defer { self.x = self.x + 100; } self.x } }`,
  two calls of `p.bump()` on `Point { x: 1, y: 2 }` leave `p.x` at `201`,
  where it stayed `1`: a deferred write to `self` was dropped before. A
  defer that only cleans up `self` and should not reach the caller belongs
  in the caller.
- A temporary ends with the statement that created it, in every block and
  function body. After `let n = issue(1).id; println(n);` the value from
  `issue(1)` is released before the `println`, where it was released when the
  enclosing block or function ended. A temporary in a block's result, as in
  `let n = scope { issue(1).id };`, is released when the block ends, before
  the statement that used it moves on. To keep a value until the block ends,
  bind it: `let t = issue(1); let n = t.id;`.
- Temporaries within one statement are released in reverse order of
  creation, at the end of the statement. A call, a runtime operation, an
  f-string piece and a collection literal no longer release their argument or
  element temporaries early: `let s = sum(issue(3).id, 0) + issue(4).id;`
  and `let v = [issue(3).id, issue(4).id];` close `4` then `3`, where they
  closed `3` then `4`. A `while` condition
  releases its temporaries before each branch, so
  `while issue(i).id < 2 { … }` compiles where it failed inside the
  compiler. A temporary created on one side of `&&`, `||`, an `if` or a
  `match` arm is released where the paths meet.
- An `if` condition releases its temporaries before the branch it chooses,
  as a `while` condition and a `match` guard do: `if issue(1).id > 0 {
println("then"); }` closes `1` before printing `then`, where it closed it
  after the body.
- A `match`, `if let` or `while let` over an actor state field reads it as
  it reads a local: an arm that binds a payload by value takes the field on
  that arm's path, where it read through a loan. `match slot { .Some(c) =>
take(c), .None => -1 }` compiles where it was refused, and an arm that
  only reads, as in `.Some(c) => c.id`, now leaves the field empty and is
  refused where the turn ends. Put the payload back in the arm:
  `.Some(c) => { let n = c.id; slot = .Some(c); n }`, or test without
  binding with `.Some(_)`.
- An enum that a `match` only tests stays with its owner and is released
  where the owner ends, not at the end of the `match`. After
  `match o { .Some(_) => println("has"), .None => {} } println("after");`
  a resource inside `o` closes after `after`, where it closed before it. To
  release it at the `match`, bind the payload and close it in the arm, as in
  `.Some(c) => { println("has"); c.close(); }`.
- A `for` loop over a collection whose elements have no clone holds the
  collection until the loop ends, so pushing to, draining or replacing it in
  the loop body is refused. `for s in seats { seats.push(next()); }`
  compiled before and kept walking the old length; collect the new elements
  in another vector and append them after the loop.
- A `var self` method that moves a field out of `self` across a step that
  can fail is refused with `E_OWN_RECEIVER_HOLE` at that step, where it was
  `E_OWN_PARTIAL_CONSUME` at the operation.
- `hew_supervisor_native_spawn_new` adds a trailing `const char *name`
  parameter so supervised role paths and give-up diagnostics report declared
  supervisor type names; rebuild precompiled object files or C-ABI consumers
  against the matching `0.12.0` SDK and runtime library.
- `hew_rc_strong_count` and `hew_rc_weak_count` return `u64` instead of
  `usize`.
- Behaviour that existing programs may depend on also changes, as described
  below and collected in BREAKING.md: native `n as bool`, the removed
  five-second default `stop:` limit, stop order, `stopped(role)`,
  `Restarting` for calls queued on a restarting child, `Dead` for calls from
  outside a stopping tree, the exit status of a stalled `main`, and
  `observe.read` for disabled hot-tier counters.

### Language and tooling

- Numeric literals take their type from all their uses, in any order. An
  immutable integer literal binding used as both `i32` and `i64` takes type
  `i32` and widens at the `i64` use. A method call on the binding sees the
  same inferred type. When only arithmetic or comparisons constrain the
  width, the binding takes the widest peer width.
- `math.fmod(x, y)` returns the float remainder of `x / y`.
- A deferred action that reads a value moved later in its scope is refused
  when a step that can fail runs while the value is out, before it is
  assigned again: the failure would run the action on the empty value. A
  move followed straight away by its refill, with nothing between them that
  can fail, stays valid. The refusal points at the step that can fail. A
  deferred action that assigns an actor field restores it whether the exit
  came before or after the field moved.
- An actor state field may be empty on some paths inside a handler and full
  on others, as a local may: `if retire { n = take(seat); } seat = fresh();`
  compiles where it failed inside the compiler, and the assignment releases
  the old value only where one is present. The field must still hold a value
  wherever the handler ends, and a read while it may be empty is a use of a
  moved value. A `defer err` action does not count as restoring a field on
  an exit that does not fail.
- Deferred actions that take and restore an actor field or a local run from
  the state the previous action left. When a step that can fail runs while
  the value is moved out, in a deferred action or in a `scope ... handle`
  that recovers, a later use of the value is refused, including a read
  through one of the actor's own methods. Preparing the refill value before
  the move keeps such code valid.
- A `match`, `if let`, `while let` or `let ... else` over an enum held in a
  local, a parameter the function consumes or a field borrows it to test it.
  Only an arm that binds a payload by value takes the value, and only on that
  arm's path. A cursor loop such as
  `while let .Some(n) = cur { cur = next(n); }` followed by
  `cur.is_none()`, and an inspection such as `match o { .Some(_) => … }`
  followed by a use of `o`, compile and run where they failed inside the
  compiler, including in generic code. A second arm that binds the payload
  again after the first took it is a use of a moved value.
- A local or field that a recovered `scope` or a deferred action can leave
  empty in one loop iteration is refused where the next iteration uses it,
  instead of failing inside the compiler.
- A generic function that reads a value twice is refused in an
  instantiation whose type has no copy, naming that type, instead of
  failing inside the compiler.
- A generic function that mutates a `var` parameter, as in
  `fn bump<T>(var b: Box<T>) { b.n = b.n + 1; }`, is refused with
  `E_OWN_MUTATE_BORROWED` in an instantiation whose type has no copy,
  instead of failing inside the compiler. Mark the parameter `consume var`,
  or replace it whole before mutating it.
- Deferred actions can loop with `for` and `while` and call `var self`
  methods on locals and fields, including a field inside a resource.
- A `var self` method can be called on a collection element, as in
  `points[0].bump()`; the updated element is written back through the index
  when the call returns and when it fails, as last written, as for a local
  receiver. If that write itself fails, the collection keeps its value from
  before the call.
- An actor can read one element of a tuple state field that holds a
  resource, as in `pair.1`, and can change one state field while a loop or
  binding borrows an element of another.
- A collection can be assigned again, and an actor can call its own
  methods, once a binding that borrows an element is no longer used,
  instead of failing inside the compiler. A call to one of the actor's own
  methods inside a loop over one of its fields is refused, since the method
  may change the field.
- Every ownership refusal in a program is reported, one for each function
  it refuses, rather than only the first. A refusal in an imported module
  names its file and line, where it had no location.
- An ownership refusal in a non-generic function, method or actor handler
  of the program's own source is reported whether or not anything calls it
  or spawns its actor; a generic body is refused for each instantiation
  that exists.
- An actor state field of type `Option`, `Vec` or tuple can move into a
  `consume` parameter, a literal, a `move` closure, a spawned actor, a
  message or a forked task, including while a sibling field is borrowed.
- Synchronous callbacks can call an actor's read-only, non-suspending
  methods and assign the result to an actor field. A lazy iterator can use
  the same methods when it finishes on the turn before state changes or
  execution suspends. The compiler identifies the reason when a callback
  cannot call a method, including a field it cannot snapshot.
- `_` is never read as a value: a `_` parameter, closure parameter or
  handler binder takes its argument without naming it. Reusing an affine
  item after a failed stream send now reports where the send consumed it.
- Non-literal index expressions in array repeats (`[xs[idx()]; n]`, including
  count `0`), array spreads (`[..rows[idx()]]`) and borrowed `for` loops
  evaluate once before re-reads rather than repeating or skipping the index
  expression, while preserving reverse-order temporary release and independent
  element ownership across native and sandbox execution.
- Generate editor syntax data and TextMate, Sublime, nano and Vim grammars
  directly from compiler tables, covering keywords, operators (including `&+`,
  `&-`, `&*` and `?.`), contextual words, duration suffixes, string prefixes,
  built-in types and marker traits. LSP and WebAssembly semantic tokens now
  classify names from type-checker resolutions (including type parameters,
  variant patterns, spawn targets and machine states and events) and keep
  checker facts across syntax errors; `@hew-lang/wasm`'s `semantic_tokens`
  accepts an optional `files` map for imported modules. Delivery recovery
  completions (`.retry()`, `.to(actor)`) derive their signatures from the
  checker, and invalid `spawn` targets point at the target name rather than
  the `spawn` keyword.
- Unify `hew.toml` manifest dependency and edition schema validation across
  `hew-compile` and `hew-pkg`, rejecting unknown dependency fields (such as
  `default_features` instead of `default-features`) and validating
  `[dev-dependencies]` consistently.

### Patterns

- Add integer and `char` range patterns, `lo..=hi` and `lo..hi`, in `match`,
  `if let` and `while let`, at the top of a pattern and inside tuples,
  records, variant payloads and or-patterns. Ranges that together cover a
  type's every value make a match exhaustive, and a gap is named in the error,
  as in `missing 6..=255`. An empty range such as `5..=1` is refused.
- Warn about a `match` arm written after an unguarded wildcard or binding arm,
  which can never run.
- The sandbox orders `char` values by Unicode scalar, as native code does;
  characters outside the Basic Multilingual Plane compared wrongly before.

### Tuples, arrays and conversions

- Native `n as bool` is `true` for every non-zero integer; it kept only the
  low byte, so `256 as bool` was `false`.
- A range expression with `char`, float or other non-integer bounds, such as
  `for c in 'a'..='e'` or `a..b` over a generic `T`, is a type error instead
  of an internal compiler error.
- Numeric conversion errors name the cast to write: "cannot implicitly convert
  `i32` to `f64`; use an explicit `as f64` cast", and "cannot mix `i32` and
  `u32` in arithmetic; use an explicit cast".

### Lexical rules

- Skip a leading UTF-8 byte-order mark.
- `////` and longer runs of slashes, and `///` inside a function body, are
  plain comments rather than misplaced documentation comments.
- `.5`, `5.`, `.5e3` and `5.e3` are refused with a hint that gives the
  literal, such as `0.5` or `5.0e3`.
- A range pattern whose bound is a float, string, name or constant, or that
  is written `1...5` or `1..=5..=9`, gets a diagnostic naming that mistake.

### Program lifetime and shutdown

- Add `#[background]` for actors that should never hold a program open: such
  an actor's turns, waits, timers and restart backoffs are not work, and once
  everything else is done it is cancelled without its stop hooks, without a
  report and without changing the exit status. A busy background actor does
  not hold the clock either: sleeps and timers beside it still come due under
  the deterministic driver, on WASI and in the sandbox.
- A child's graceful stop no longer has a five-second default: it has no limit
  unless its `stop:` clause sets one, and `stop: none` says so explicitly.
  Unsupervised actors have no stop limit either.
- Stop now runs in the documented order on every engine: unsupervised actors
  in reverse spawn order, closed to new messages together and then stopped
  together, then top-level supervisors, latest first. A supervisor stop
  already under way, such as one `main` requested, is work: it finishes, hooks
  included, before `#[background]` actors end and before the stop order
  begins, so its hooks can still call any actor.
- A stall is reported once and recovered the same way on every engine. It
  cancels `main`, when `main` waits, and every handler turn that nothing can
  wake: each caller is answered as by a stopped actor, the messages queued
  behind the turn are discarded, and the actor keeps serving and stops in
  order with its hooks, so a stop hook can still call it. Only when nothing
  more can be cancelled is a stuck stop hook terminated, and an actor whose
  cleanup still waits after that is left behind while the rest of the
  program, its siblings included, stops.
- Close refuses a root call parked on a full mailbox, as it already refused one
  that had not yet parked.
- The held-open, stall and cut reports name actor types without the profiler,
  so WASI and release builds no longer print every actor as `Actor`. A parked
  turn's line names its handler and what it waits on: `sleeping, wakes in 58m`,
  `waiting for a reply`, `waiting on a stream`, `waiting on I/O` or
  `waiting for a task`, and `suspended` for any other wait.
- The threaded runtime decides a program's end when its last wake source goes,
  its last worker parks or `main` parks, instead of polling every 10ms. A
  `main` parked on work that nothing can wake is reported as a stall and the
  program exits 1, as under the deterministic driver, instead of running until
  it is killed.

### Supervision

- A child that stops itself gracefully no longer fails the run when its
  supervisor stops before restarting it: a graceful stop carries no fault.
- `stopped(role)` waits for the role's latest ending incarnation (by any
  cause), or the incarnation its latest held request selects, so
  `stop(role); stopped(role);` on a permanent child returns once that
  incarnation's cleanup is done instead of waiting on its replacement; once a
  role has ended before, `stopped(role)` returns at once (use `monitor` to
  observe a live replacement's future end).
- Supervised children stop serially in reverse start order — at `stop(sup)`,
  during a group restart and at program end — so a child stops before the
  dependency it is `wired_to`.
- A child's `stop:` bound may be a constant, a call or arithmetic over the
  supervisor's parameters, evaluated once at construction; such a bound
  previously stopped the build with an internal error.
- A closure in a supervisor's child argument, pool count, backoff policy or
  `stop:` bound may capture the supervisor's parameters; such a closure
  previously stopped the build with an internal error.
- `stop: none` beside a function named `none` still sets no limit, and the
  compiler now warns that the function is not the bound; `stop: none()` calls
  it.
- A supervisor that gives up because a child's graceful stop spent its restart
  budget leaves no fault, nested or not: a nested give-up of that kind no
  longer makes the program exit 1.
- On WASI, a call queued behind a message that crashes its actor is answered
  as the call to a stopped actor, as on native targets, instead of waiting
  forever.
- A supervisor that begins to stop closes its tree to the outside at once: a
  call from outside the tree answers `Dead`, `restarted` on a role under it
  returns at once, and members of the tree keep serving one another until
  each one's own stop begins. Before, an outside call answered by how far the
  teardown had come.
- `stop(role)` and `terminate(role)` are addressed to the role. A request made
  while a crash is still being ruled on is held for the incarnation the
  restart installs, and `stopped(role)` waits for that incarnation's end; a
  request during a restart delay settles at once, ending a transient or
  temporary role for good. Before, the request reached whichever incarnation
  the schedule left in the slot.
- A requested end that the restart budget refuses reports that the
  supervisor gives up, as any other refused restart does.
- Delayed restarts are armed on the runtime's timer wheel instead of a thread
  per supervisor, and runtime cleanup waits for C ABI calls in flight on other
  threads to return instead of leaking a tree after a deadline.

### Diagnostics

- An ownership refusal in a function or supervisor declared in an imported
  module names that module's file, line and column; it previously printed no
  location. It names the declaration as written, such as `lib.rename`, rather
  than an internal symbol.

### Actors and runtime

- A periodic handler that runs exactly one interval late no longer runs twice
  at once: the slot the clock has reached is skipped, as the sandbox already
  did.
- `observe.read` returns `None` for a hot-tier counter while `HEW_OBSERVE`
  leaves that tier off, and the scrape leaves the counter out, including the
  labelled mailbox loss and per-handler turn series, instead of reporting a
  zero that was never counted.
- A link reports a crash and nothing else, whether it is made before or after
  the end: a clean stop or terminate no longer reaches an `#[on(link)]` hook as
  a fault when the link comes later, and a link made after a role's child
  crashed, or after its supervisor gave up, delivers that crash.
- A call to a role whose child just ended reports `Restarting` only when its
  supervisor will bring the child back: a terminated `transient` child does,
  and a crashed `temporary` child no longer reports `Restarting` on a
  multi-worker runtime.
- A wait cycle is reported even when a task that a generator moved to ends the
  generator's wait while its actor waits again; before, that end could hide
  the actor's new wait and leave the cycle hanging.
- A call to a crashed `transient` child's role reports `Restarting`, not
  `Dead`, while its `#[on(crash)]` hook has yet to answer, as the sandbox
  already did.
- A `monitor` or `link` on a role made after its tree ends, or while a group
  restart stops the child it held, hears how that child ended, as one made
  before does: a terminated child reports `Terminated`, not `Stopped`.
- A call to a pool member after its pool or tree has ended answers `Dead`
  instead of faulting because the pool is gone.
- `HEW_OBSERVE=hot` takes effect in a program that starts no actor.
- A closure that passes its parameter to `link`, `unlink` or `monitor`, or to
  `stop`, `terminate`, `stopped` or `restarted`, stays generic and each call
  is judged with the value it passes: `watch(db); watch(cache);` still runs,
  while a call passing a supervisor or a non-actor is refused at that call
  instead of faulting or stopping the compiler.
- A `defer` body's warnings are reported once, not once per exit.
- `restarted(role)` after a sibling's crash under `one_for_all`, or an earlier
  sibling's under `rest_for_one`, waits for the group restart; before, it
  could return with the incarnation the restart was about to replace.
- A group restart stops its siblings one at a time, the last declared first,
  as the sandbox already did; before, their stop hooks ran at the same time.
- A crash report names the incarnation it was restarted from only within its
  own supervisor; a new supervisor's first crash no longer names a child of an
  ended one. The sandbox reports the same line.
- The sandbox reports a supervisor giving up on a child with the line native
  writes, and native names a `simple_one_for_one` supervisor's strategy instead
  of `unknown` in that line.
- A call queued on a child that crashes, or that another actor terminates,
  reports `Restarting` when the child will come back, so the caller can await
  `restarted` and repeat it; before, it reported `Dead`. The sandbox reports
  the same.
- A group restart stops each sibling as its supervisor's own stop does: the
  running turn and the calls queued behind it finish first, within the child's
  `stop:` bound, and `stop: 0s` terminates at once; before, the running turn
  was cancelled and the queued calls dropped. A stop of the supervisor, or the
  program's end, lets a sibling still stopping finish within its bound. A
  sibling whose turn, or a task the turn started, waits with `restarted` for a
  role the same restart takes is terminated at once rather than holding the
  restart until its bound passes. The sandbox applies a `stop:` bound the same
  way.
- A call to a role below a nested supervisor answers `Dead` once a supervisor
  above it gives up, as a call to its own child does; before, it could still
  reach the child while the nested supervisor had yet to stop it.
- The sandbox joins a crash that arrives while a group restart still stops its
  siblings into that restart, as native does; before, it restarted the group a
  second time. A crash under a restart delay joins once its delay passes, as
  native does; before, the sandbox held it until the group restart finished.
- Closing an HTTP server, WebSocket server, TCP listener or node TCP transport
  shuts the socket down before closing its descriptor so a concurrent child
  process between `fork` and `exec` cannot hold the port open and trigger
  `EADDRINUSE` on rebind.
- Quoted log fields decode as UTF-8 instead of byte-by-byte, and QUIC
  receives drain queued final frames before reporting peer closure.

### Platform and build

- **Windows:** normalize verbatim `\\?\` paths and separators in companion
  test imports so `hew test` accepts them without `E_IMPORT_PATH_SEPARATOR`;
  close a `CancelIoEx` `ERROR_NOT_FOUND` race window during async file I/O
  cancellation; stop the runtime blocking pool before actor cleanup and
  scheduler teardown and guard off-dispatch default-runtime borrows so
  in-flight file completions cannot touch freed scheduler memory during exit;
  clear Windows Clippy lints and non-Unix sandbox parity test build failures.
- **macOS and Unix:** block `SIGQUIT` across child `exec` until runtime report
  handlers are installed so reportable child processes do not terminate with
  empty diagnostics during cold start; hold the async I/O host source across
  completion in file and FIFO opens so parked opens cannot race shutdown drain
  before waking callers; clear macOS Clippy lints.
- **FreeBSD and cross-OS tooling:** replace non-portable GNU `sed` usage in
  `scripts/bump-version.sh` with Python updates, add FreeBSD shared-library
  build support to `scripts/build-ast-grep-lang.sh`, select `gmake` in FreeBSD
  tooling tests and handle single-element `npm view --json` responses.
- **Build, lint and verification velocity:** isolate the local `xtask` target
  directory and decouple `xtask-debug` to eliminate Cargo feature-unification
  churn across native, WASM, lint and test targets; enforce architectural,
  C-ABI, lock-order and commit-style invariants mechanically in `make lint`
  and CI.

### Security

- Update `serde_json` to 1.0.157 to address `RUSTSEC-2026-0649` (`RawValue`
  deserialization from `Map` skipping JSON validation) and `RUSTSEC-2026-0650`
  (stack overflow parsing crafted `RawValue` nesting), and update
  `pin-project-lite` off yanked 0.2.17 to 0.2.19.

## [0.11.3] - 2026-12-02

### Changed (breaking)

[BREAKING.md](BREAKING.md#hew-0113) has migration steps for each change.

- Add `.Restarting` to `ActorError` and `SendError`. Update exhaustive matches
  on supervised role calls and sends to handle this transient result during
  restart, backoff or circuit-breaker cooldown.
- Add `.Cancelled` to `std.net.http.client.HttpError` and
  `std.net.smtp.SmtpError` for requests and exchanges refused by a shutdown
  request. Update exhaustive matches.
- C embedders should replace `hew_shutdown_initiate(drain_timeout_ms)` with
  `hew_shutdown_request(within_ns, code, has_code)`. Convert a deadline from
  milliseconds to nanoseconds. Pass `(-1, 0, false)` for an unbounded request
  with no requested exit status.
- Runtime symbols behind the arena, CIDR, IP, UUID parsing, HTTP server,
  QUIC stream, SMTP, stream pipe and WebSocket client modules are no longer
  declarable through `extern "rt"`; use the standard-library modules.
- Behaviour that existing programs may depend on also changes, as described
  below and collected in BREAKING.md: returning from `main` no longer drains
  for five seconds, an `#[every]`-only actor no longer keeps a program alive,
  signal exit statuses change and status 124 is gone, and the mailbox-loss
  series drop the `spawn_serial` label.

### Program lifetime and shutdown

- A program now runs until its work is done: returning from `main` no longer
  starts a five-second drain that abandons accepted work and skips stop hooks.
  Queued turns, sleeps, pending `mailbox(self, after: d)` timers and restart
  backoffs finish, `#[every]` handlers keep ticking meanwhile, and the actors
  then stop. Finishing that work has no default time limit.
- Add the `shutdown` builtin beside `exit`: `shutdown()`,
  `shutdown(within: 25s)`, `shutdown(code: 2)` and
  `shutdown(within: 10s, code: 2)` request an orderly stop and return at once.
  A deadline that cuts unfinished work, `main` included, writes a report and
  exits 1. A program that cannot finish because nothing can wake the remaining
  work is reported at once and exits 1.
- Preserve data transfers across shutdown, including pipes, sockets, child
  output and HTTP bodies. Idle HTTP and WebSocket sessions close at request
  and message boundaries. Armed restart backoffs continue during Finish.
  A deterministic run that finishes its last socket transfer exits cleanly
  when the socket wake and the final shutdown check overlap.
- Add `os.wait_for_shutdown()` for code that waits for Close, including
  `select` arms. A daemon can wait in `main` and retain default signal
  handling. Both `exit` and `shutdown(code:)` accept an `i64` status.
- A fault in a fork cancels its scope's parked body and drains cleanup before
  delivering the fault.
- Add `hew: ... held open by` reports (SIGQUIT, SIGINFO, Ctrl-Break, stalls,
  cuts and `hew test` timeouts) that name what keeps a program running. An actor
  with only an `#[every]` handler no longer keeps a program alive.
- `HEW_SHUTDOWN_WITHIN=<duration>` bounds the finishing of work after a
  signal-requested shutdown. It does not bound stop hooks, which `stop:` on
  supervised children bounds, and it does not apply to a program that
  observes the signal through `os.shutdown_signal()` and calls `shutdown`
  itself. Set it below `terminationGracePeriodSeconds` or `TimeoutStopSec`,
  with room for the stop hooks that follow. A value that is not a duration
  stops the program at start-up.
- A signal-requested shutdown with work remaining prints
  `hew: stopping; finishing N actors (no deadline). Signal again to end now.`,
  so Ctrl-C may need a second press to end a program at once. A completed
  SIGINT shutdown now ends by SIGINT (status 130) and SIGTERM exits with the
  program's final status; status 124 and the `hew run` signal grace period are
  gone. A closed standard output ends the program by SIGPIPE.
- The `chat_server` example loops over `listener.incoming()`, so it stops
  accepting when a termination request arrives.

### Actors and observability

- An unsupervised actor that stops or crashes is now freed when its terminal
  cleanup ends, instead of at runtime cleanup, so a program that spawns an
  actor per request runs in memory bounded by the actors alive at once. Handle
  values that outlive the actor keep only its identity and terminal result, so
  `stopped` still reports the actor's own result, and a stale handle never
  reaches a later actor. A stopped supervisor's identity and the roles taken
  from it likewise go with their last handle values, including pool views, so
  spawning and stopping supervisors no longer grows memory.
- Crash reports, runtime warnings, `std.observe` labels, traces and
  `hew-observe` name an actor by its place in the program's spawn order, such
  as `Worker#7` or `actor="7"`, also where a running node packed its route
  into that number. `ActorId`, `DownTarget.Local` and wait-cycle messages show
  the same number, and the sandbox counts supervisors in it as natively. The
  mailbox loss series drop their redundant `spawn_serial` label, and profiles
  and the `hew-observe` actor list drop the PID that repeated the id.
- `observe.scrape()` adds `mailbox_dropped_on_stop_by_type_total`, the queued
  messages each actor type's incarnations lost at stop, termination or fault.
  It keeps counting after those actors are freed, unlike the per-actor series.

### Language and tooling

- `hew eval` and the REPL accept a sequence of statements followed by an
  expression without an enclosing block. The language server refreshes
  imported definitions after edits and reads a closed file from disk. Hover
  and signature help distinguish actor methods from same-named functions.
  Workspace search includes unsaved files when the workspace path uses a
  filesystem alias or contains directories that have yet to be created.
- A literal without a contextual type takes the type its first constraining use
  selects through every value built from it, such as a generic record, a
  collection, arithmetic, a call result or a closure, instead of failing in
  lowering when that use is narrower than `i64`. A literal that does not fit is
  refused where it is written.
- A closure, task, generator or lambda actor inside an actor can capture state
  fields, each as an independent snapshot. Calling one of the actor's own
  methods from such code is `E_ACTOR_METHOD_OUTSIDE`.
- A wait cycle between local actors is judged by everything a turn waits on:
  its handler, the tasks it forked and the actors it constructs. A call back
  into an actor whose forked call or construction was already answered no
  longer fails, and a cycle that only forms once other calls end is reported
  instead of hanging. A selection inside `scope within` reports a cycle at
  once, as a plain call does. The sandbox reports the same cycles in place of
  an internal error.

### Standard library and portable targets

- Add `fmt.fixed` for fixed-point decimal formatting, `math.is_nan`,
  `math.is_infinite` and `math.is_finite`, and `os.args_tail()` for arguments
  after the program name. Add `string.strip_prefix`, `string.strip_suffix`,
  `string.trim_start`, `string.trim_end` and `path.stem`.
- Typed TOML encoding writes scalar fields before tables regardless of record
  field order. The checker diagnoses nested types TOML cannot represent.
  Standard-library errors implement `Error`, and file and socket error
  conversion recognizes WASI preview 1 error numbers on WASI.
- On `wasm32-wasip1`, add cryptographic randomness, AES-256-GCM and Ed25519,
  URL parsing, UUID generation, and support for compression, Markdown,
  MessagePack, Protobuf and XML. IP network parsing and UUID validation
  share their Hew implementations across native, WASI and the sandbox.
- The browser sandbox uses the same Unicode character properties, URL parsing
  and deterministic hash and HMAC operations as native Hew. Browser hosts can
  pass the options returned by `bridgesFromWasmModule(compiler)` to `runBytecode`
  to connect the VM to the initialized `@hew-lang/wasm` module.
  `runProgram` returns program stderr, including shutdown reports, and
  honours the host’s replay settings.

### Performance and reliability

- Actors on different workers no longer meet at one lock on every message, so
  independent actors scale with the workers that run them.
- The `heap.*` counters report what reaches the allocator, as documented. A
  coroutine frame or message envelope the runtime keeps for reuse stays live,
  and reusing it adds to no total. Native scalar vector writes and numeric
  loops have lower per-iteration overhead. Actor replies are charged to the
  receiving actor’s heap budget, including inline replies.

### Security

- Update `snow` to 0.10.3 to fix cipher-state rollback after a failed Noise
  handshake, and `curve25519-dalek` to 5.1.0 to correct scalar multiplication
  on its AVX-512 backend. [RUSTSEC-2026-0626](https://rustsec.org/advisories/RUSTSEC-2026-0626.html) · [RUSTSEC-2026-0620](https://rustsec.org/advisories/RUSTSEC-2026-0620.html)

## [0.11.2] - 2026-11-23

### Changed (breaking)

[BREAKING.md](BREAKING.md#hew-0112) has migration steps for each change.

- Top-level `hew compile` and `hew playground verify` have been removed. Use
  `hew build` to produce an executable, replace `hew compile` with
  `hew tool compile` (same arguments; bare `hew file.hew` keeps its existing
  artifact paths) and replace `hew playground verify` with
  `hew tool playground-verify`.
- `std.cache.Cache` fields are now module-private; migrate direct field reads
  and writes to `capacity()`, `ttl()` and `set_limits(capacity, ttl)`.
  `CacheError` display messages carry a `cache:` prefix.

### Other changes

- Support module-private fields on named records, enforced at the declaring
  module and reflected in completions, documentation and syntax highlighting.
- Add `touch(key)` and `eviction: .Lru` in `std.cache`.
- Run weighted random draws in `std.random` in Hew across native and browser
  targets.
- Resume newline scans across chunked input in `std.stream`, drop the
  `T: Clone` bound on `Arena.contains` and `Arena.remove`, preserve owned
  vector elements, numeric representation-limit errors and UTF-8 boundaries in
  HTTP and streams, preserve indentation in multiline YAML strings, normalize
  empty Markdown heading ranges in `std.text.markdown` / `hew doc` (vendored
  `pulldown-cmark`) and preserve source grouping, macro input and comments in
  the formatter.
- Large static `--release` builds (or `--opt-level 2` without `-g`) on Linux
  x86-64 (glibc) can generate native objects in parallel when sufficient CPU
  and memory headroom, `ld.lld` and `llvm-objcopy` or `objcopy` are available.
  Hew verifies the linked source ranges before using the split object.
- Show authored function names for split-coroutine DWARF frames, reduce
  coroutine frame, ownership verification, runtime allocation and actor-wait
  overhead, count unrecovered supervised crashes consistently across native and
  WASI execution and report local capacity or shutdown errors when an unstarted
  remote send cannot proceed.
- Update `url` to `2.5.9` (`RUSTSEC-2026-0592`) and align `regex` `1.13.2`
  across Hew and its fuzz targets.

See the [0.11.2 release notes](docs/releases/v0.11.2.md) for behaviour,
migration guidance and details.

## [0.11.1] - 2026-11-20

### Changed (breaking)

[BREAKING.md](BREAKING.md#hew-0111) has migration steps for each change.

- Inherent methods and associated functions follow module and package
  visibility: mark cross-module methods `package fn` or `pub fn`.
- `std.io.WatchError` gains `.System(message)`.
- `std.time.datetime` custom patterns use the Rust `time` crate's strftime
  dialect; `%f`, `%.f`, `%.9f` and `%:z` are no longer accepted.
- YAML flow collections need a space between an explicit key marker and a
  collection key.
- `hew run` ends by its program's signal instead of printing a failure and
  exiting 1.
- Source builds need LLVM 23 and `LLVM_SYS_231_PREFIX`. Rust callers of
  `hew_pkg::happy_eyeballs` and `HewTcpTransport` move to
  `hew_pkg::client::RegistryClient`.

### Other changes

- `hew build --link=dynamic` and `hew run --link=dynamic` link programs
  against the shared Hew runtime instead of copying it in. The shared runtime
  is `libhew.so.<version>` on Linux (glibc) and FreeBSD and
  `libhew.<version>.dylib` on macOS. Each release's runtime has its own name
  and installs beside the others, so upgrading Hew keeps earlier programs
  running while their runtime stays installed. `--rpath DIR` sets where such
  programs look for it. Builds that trim paths (`--release` by default)
  record no build-machine directory for it. Static linking stays the default. See
  [Linking Hew programs](docs/linking.md).
- Release archives, the Docker image and the Arch package ship the shared
  runtime. Debian and RPM ship it as a per-release package (`libhew<version>`).
- A missing C compiler, a missing clang for cross-target links, or missing C
  library development files now produce one install command for the host
  (for example `sudo apt install gcc libc6-dev` on Debian or Ubuntu, or
  `xcode-select --install` on macOS). Windows advice no longer pins an LLVM
  download.

- `hew run`, `hew debug` and `hew eval` build into a directory each
  invocation creates for itself, `$TMPDIR/hew-run-XXXXXX` (also
  `hew-debug-` and `hew-eval-`). The directory is owner-only and is removed
  when the program finishes, whether it exits normally, fails, is stopped by
  a timeout, or Ctrl-C or SIGTERM ends it, including while it is still
  compiling. No invocation sweeps directories
  that earlier ones left behind. A `hew run` killed outright (SIGKILL) cannot
  remove its directory, as with `go run`. On Linux, FreeBSD and Windows its
  program now dies with it instead of running on. Directories left in
  `$TMPDIR/hew-run-v2` by earlier releases are no longer used and can be
  deleted.
- Interactive programs work under `hew run` in a terminal. The program
  shares the terminal as it would run on its own, so it reads input and
  receives Ctrl-C and Ctrl-\ directly; previously a terminal read hung. Run
  without a terminal, the program keeps its own process group, which a
  timeout or termination request stops as a whole. The program is named
  after its source file (`argv[0]`) rather than `hew_run_bin`.
- `hew run` ends the way its program ends, and adds nothing. A program
  stopped by a signal, such as Ctrl-C's SIGINT, SIGTERM, or SIGPIPE from a
  closed pipe, ends `hew run` by the same signal. Previously `hew run` printed
  `hew: failure: UnknownFault (2): native program terminated by signal 2 (SIGINT)`
  and exited 1. A shell now sees what it would see from the program itself,
  so a loop over `hew run` stops on Ctrl-C. Faults the
  runtime reports keep that report, unchanged.

- Inherent methods and associated functions now enforce the same module and
  package visibility as free functions. Use `package fn` for calls from other
  modules in the same package and `pub fn` for callers in other packages.

- On Unix, wait for a foreign pipe or socket to accept a write with
  `std.io.watch_writable(fd)`. The watch owns a duplicate descriptor and
  leaves the write to your program. When matching `std.io.WatchError`
  exhaustively, add `.System(message)` for operating system failures such
  as descriptor exhaustion.

- `std.time.datetime` supports proleptic Gregorian years −999999 through
  +999999 on native and sandbox targets. Custom `format` and `parse`
  patterns use the Rust `time` crate's strftime dialect. Use `%z` for a
  numeric offset such as `+0000`. Migrate patterns using Chrono's fractional
  directives (`%f`, `%.f`, `%.9f`) or colonized offsets (`%:z`) to
  `to_iso8601` and `parse_iso8601` for lossless timestamp text.
- Build the compiler against LLVM 23.1 (inkwell 0.11, llvm-sys 231). Source
  builds need LLVM 23 development libraries (`llvm@23`, `llvm-23-dev`,
  `llvm23`) and set `LLVM_SYS_231_PREFIX` instead of `LLVM_SYS_221_PREFIX`.
  The LLVM version now lives in `llvm-version.env`, and any 23.1 maintenance
  release is accepted.

- Native and browser YAML decoding use a pure Rust parser. Rust callers of
  `hew_codec::yaml_value::parse` can name the returned value through
  `hew_codec::yaml_value::Value`. Hew programs keep the existing
  `std.encoding.yaml` API. In YAML flow collections, add a space between an
  explicit key indicator and a collection key, as in `? [north, west]`.

- Configure the native package registry client, TCP Observe connections,
  `std.net.http.client` and the optional OTLP exporter with `HTTP_PROXY`,
  `HTTPS_PROXY` and `NO_PROXY`. The proxy forwards plain HTTP requests and
  tunnels HTTPS with `CONNECT`. Add internal hosts to `NO_PROXY` for direct
  connections. To connect Observe through TLS, use
  `hew observe --addr https://profiler.example.com`. Install a private CA
  in the operating system's trust store, or set `SSL_CERT_FILE` to a trusted
  CA bundle on Linux.
- Rust callers of `hew_pkg::happy_eyeballs::HappyEyeballsConnector` or
  `HewTcpTransport` should use `hew_pkg::client::RegistryClient` for registry
  operations. For other HTTP requests, configure your HTTP client's connector
  directly. Hew's native client handles IPv4 and IPv6 connection racing.

See the [0.11.1 release notes](docs/releases/v0.11.1.md) for behaviour,
migration guidance and known limitations.

## [0.11.0] - 2026-11-12

### Changed (breaking)

[BREAKING.md](BREAKING.md#hew-0110) has migration steps for each change.

- `ActorError.Trapped` carries a `CrashInfo`, and `CrashInfo` gains `trap`,
  `site` and `trace`.
- Distributed nodes use wire protocol 13 and refuse version 12 peers.
- `hew_crash_log_last` and `hew_crash_log_push` are no longer declarable
  through `extern "rt"`.
- String growth can retain extra capacity, so a bounded actor can reach its
  `#[max_heap(...)]` limit sooner.

### Other changes

- Add owned actor failure diagnostics, native debugger launch and symbolization.
- Reduce string interpolation allocations and compile long flat expressions
  reliably in the browser.
- Improve formatter fidelity, completion suggestions and selected math imports.
- Repair incomplete Unix and Windows installations.

See the [0.11.0 release notes](docs/releases/v0.11.0.md) for behaviour,
migration guidance and known limitations.

## [0.11.0-rc4] - 2026-11-12

- Offer completions with valid source spelling and call context for free
  functions, static constructors and instance methods.
- Compile selected and renamed `std.math` `abs`, `min` and `max` imports,
  and selected `sqrt`, in native and browser sandbox programs.
- Preserve grouped machine guards when formatting, keep consecutive constants
  together and use a consistent layout for multiline `else if` chains.
- Correct the machine guide's mutable record example and document existing
  state spread behaviour.
- Repair incomplete Unix and Windows installations and verify the published
  bytes and stable formula during release channel publication.

## [0.11.0-rc3] - 2026-11-11

- Supersede RC2 before binary publication to correct native debug source
  attribution for imported functions.
- Preserve the exact destination of admitted remote requests so authenticated
  withdrawal can prevent queued work from starting.

## [0.11.0-rc2] - 2026-11-11

- Supersede the unpublished RC1 binaries and include its debugging,
  interpolation and compiler robustness improvements.
- Package the actual macOS compiler dSYM and validate its UUID and source
  line table against the shipped executable.

## [0.11.0-rc1] - 2026-11-11

- Add first-class failure diagnostics and native debugging support.
- Retain owned crash kind, optional trap, message, source site and trace through
  actor hooks and trapped local and remote calls, including budget-safe fallback.
- Change `ActorError.Trapped` to carry `CrashInfo`; migrate matching arms and
  construct the new optional diagnostic fields when constructing that record.
- Launch or attach a debugger, publish failures before the common raise
  breakpoint, resolve native symbols and DWARF inline locations, and package
  split debug symbols.
- Capture available browser sandbox frames and reject mixed version 12 and 13
  distributed peers explicitly.
- Reduce temporary allocations in native and browser string interpolation while
  preserving evaluation order. Ordinary string growth can retain extra capacity
  and change when a bounded actor reaches its heap limit.
- Compile long flat binary expressions and pattern alternatives in the browser,
  retaining left-to-right evaluation, overflow checks and failure cleanup.

## [0.10.0] - 2026-11-11

### Changed (breaking)

[BREAKING.md](BREAKING.md#hew-0100) has migration steps for each change.

- `CrashKind` gains `StackOverflow`; exhaustive matches need the new arm.
- A package manifest's `main` must name a file inside the package
  (`E_INVALID_MAIN`).
- Supervisors without `backoff` restart crashed children immediately, every
  time.
- `#[max_heap(...)]` budgets every managed value an actor retains.
- The typed JSON decoder refuses numbers outside the `f64` range; JSON,
  MessagePack and typed wire decoding share a nesting limit of 127; YAML
  limits expanded nodes instead of anchors and aliases; XML refuses invalid
  element and attribute names.
- The JSON, YAML and TOML value builders and the `Rng`, `stream.chunks` and
  `stream.lines` runtime symbols are no longer declarable through
  `extern "rt"`.

### Other changes

- Combine the 0.10 candidate improvements in actor memory budgets, persistent
  authoring, stack exhaustion recovery, compiler robustness and service sessions.
- Preserve Windows runtime archives and matching PDBs during concurrent builds.
- Apply the WASI stack policy to Windows execution and line-processing commands.
- Build Windows SDK libraries against current Microsoft SDK manifests.

See the [0.10.0 release notes](docs/releases/v0.10.0.md) for behaviour and
migration guidance. First-class failure traces and streaming interpolation are
planned for 0.11.

## [0.10.0-rc2] - 2026-11-11

- Prepare the next qualification candidate; supported platform and packaged
  toolchain results remain pending before publication.
- Recover native stack exhaustion through Hew failure and supervision, retaining
  stack space for cleanup.
- Preserve cleanup reserves across loaded code images, drain deep indirect-enum
  and generator notification chains iteratively, and keep cleanup code alive.
- Compile long postfix chains through native and browser paths, evaluate chained
  method receivers once, and bound malformed prefix and legacy-path diagnostics.
- Avoid receiver snapshots for read-only computed collection keys while retaining
  snapshots for later mutations and cleanup for faults.
- Preserve authenticated service grants across connection replacement, deduplicate
  replayed offers with explicit capacity backpressure, and settle owner shutdown.
- Announce graceful peer departure before closing I/O, including QUIC stream
  acknowledgement within the bounded shutdown window.
- Repair scalar vector-push compilation, Windows stream-error linkage, GNU Linux
  unwind linkage and macOS temporary-file identity in editor diagnostics.
- Preserve live frontend context and inspect multiple processes through Observe.
- Reduce repeated compiler work, coroutine allocations and scheduler overhead.
- Expand native and sandbox fuzz regression coverage for parsing, numeric
  operations, encoding ownership and formatting.
- Escape tab, newline and carriage-return in XML attribute values and text so
  they read back unchanged, read literal CRLF and CR in text as LF, and refuse
  element and attribute names XML does not allow.
- Refuse YAML whose aliases expand it past about a million nodes instead of
  counting anchors and aliases; the 200-anchor and 1,024-alias limits
  are gone.
- Cap MessagePack, JSON and typed wire decoding at one shared nesting depth of
  127, so every document `msgpack.to_json` converts is one `json.parse` reads.
- Refuse JSON numbers beyond the `f64` range (`1e400`, a 400-digit integer) in
  the typed wire decoder with an ordinary parse error, as `json.parse` already
  does. Underflow (`1e-400`) still rounds to 0.
- Read JSON floats back to the value they were printed from.
- Restart crashed supervised children immediately unless the supervisor
  declares `backoff`; default the backoff maximum to 30 seconds and never
  delay less than the initial delay.
- Override a supervisor's restart delay per child with a `backoff:` clause, and
  switch it off for one child with `restart.immediate()`.

## [0.10.0-rc1] - 2026-10-26

- Account for actor-owned managed values across native and browser execution,
  including collections, suspended work, message admission and cleanup.
- Preserve ownership through generator transfers and split coroutine frames.
- Reduce communication allocations, unnecessary wake-ups and Observe read costs.
- Add persistent native source sessions, typed portable components, explicit
  replacement and generated asynchronous service bindings.
- Supply the experimental live tools in the Linux x86_64 SDK, with editor
  activation and Observe status/preview integration.
- Add a pure-Hew keyed cache, implement independent RNG values in Hew and format
  short conditional expressions compactly.
- Render human compiler diagnostics with an AOT Hew component and retain
  structured diagnostic contracts in the test harness.
- Reclaim unreferenced retired actor identities.

See the [release candidate notes](docs/releases/v0.10.0-rc1.md) for usage,
qualification and migration guidance. This is a pre-release for real-program
testing before 0.10.0.

## [0.9.3] - 2026-10-24

- Prefer lexical values over same-named modules when resolving method calls.
- Lower `Vec.fold` through the checked collection pipeline.
- Infer crash-hook return variants from the declared `CrashAction` type.
- Apply nested-supervisor stop deadlines to the whole child subtree.
- Preserve explicit process-exit behaviour when a scope contains deferred work.
- Expand language guides and public API reference coverage, and publish a
  checksummed reference documentation archive with release artifacts.

See the [adoption release notes](docs/releases/v0.9.3.md) for the language,
installation and migration entry points.

## [0.9.2] - 2026-10-24

- Resolve private peer files in embedded standard-library directory imports,
  including browser single-source and project compilation.

## [0.9.1] - 2026-10-24

- Recognize optimized recurrences spanning multiple LLVM blocks in packaged SDK
  validation, while checking every loop member for memory operations and calls.
- Collect independent packaged SDK case failures in one run.

This release delivers the [0.9 language and library cohort](docs/releases/v0.9.0.md).
The [0.9 migration guide](docs/migrations/v0.9.0.md) applies.

## [0.9.0] - 2026-10-23

### Changed (breaking)

[BREAKING.md](BREAKING.md#hew-090) summarizes each change and the
[migration guide](docs/migrations/v0.9.0.md) has examples.

- Standard-library modules move (`std.misc.log` to `std.log`,
  `std.crypto.crypto` to `std.crypto.hash`, the HTTP modules to
  `std.net.http.server`, `client` and `codec`, and others).
- Standard streams, HTTP, TLS, QUIC, cron, regex and template operations
  return checked errors; public `last_error` queries are removed.
- Typed string, vector and iterator helper families are replaced by generic
  methods; `random.crypto_bytes` is removed.
- `CryptoError` and `JwtError` lose `None`; `NetError` gains `Protocol`,
  `UrlError` gains `Invalid` and `VersionError` gains `ComponentOutOfRange`.
- `for` and `select` bindings must be irrefutable.
- The fixed-`i64` pipeline API is replaced by `pipeline.prefetch` and
  `pipeline.map`.

### Other changes

- Use consistent checked standard-library APIs for networking, codecs, numeric
  operations and standard streams; migrate library namespaces and callers.
- Execute imported aliases, typed constant expressions, aggregate patterns and
  builtin callable values through their checked type and ownership contracts.
- Require irrefutable `for` and `select` bindings, with explicit variant
  selection in their bodies.
- Initialize deferred values once with `std.lazy`, preserving ordinary value
  semantics, terminal faults and automatic capture cleanup.
- Configure per-role supervisor restart delays with typed, bounded backoff.
- Compose streams and generators with bounded generic prefetch and parallel
  mapping, explicit ordering and cancellation that drains owned work.
- Support consuming callable parameters, including inferred closure modes and
  resource-preserving pipeline transforms, through shared ownership facts.
- Generate asynchronous native call owners for host event loops, including
  readiness notifications, cancellation and one-shot owned result transfer.
- Reuse loaded source identities during compilation to avoid repeated path
  resolution for the same source.
- Avoid dormant tracing allocation and ordinary-turn completion scans while
  preserving observation barriers and remote crash origins.
- Preserve diagnostic help and related-file locations in compiler JSON, and
  provide a full-symbol debugger build for compiler and runtime development.

See the [release notes](docs/releases/v0.9.0.md) and
[migration guide](docs/migrations/v0.9.0.md) for examples and source updates.

## [0.8.0] - 2026-10-23

### Changed (breaking)

[BREAKING.md](BREAKING.md#hew-080) summarizes each change and the
[migration guide](docs/migrations/v0.8.0.md) has examples.

- `capture(var ...)` is removed.
- Machine `step(event)` returns a typed result; `step_with_limit` is
  `step(event, limit:)`.
- Duration-taking APIs refuse unitless integers.

### Other changes

- Infer generic closure signatures and private mutable captures, including
  contextual callable types and independent cloned environments.
- Add declaration-scoped default arguments to functions, methods, actor calls
  and constructors. Unify machine stepping as `step(event, limit: 1024)`,
  returning a typed result with rollback on limit exhaustion.
- Parse decimal duration literals exactly and use typed durations throughout
  public timeout APIs, with explicit conversions at host boundaries.
- Add owned semaphore leases, useful local progress diagnostics and matching
  sandbox waiting, cancellation and deadline behaviour.
- Enforce confined code's supplied-service boundary across transitive calls,
  default expressions and actor construction.
- Inspect selected or whole-file macro expansions through CLI and editor
  views, with source provenance and ordinary test discovery for generated code.
- Update cryptographic utilities and Tokio for constant-time and I/O-safety
  fixes, and replace the yanked Windows clipboard dependency with its patch.

See the [release notes](docs/releases/v0.8.0.md) and
[migration guide](docs/migrations/v0.8.0.md) for examples and source updates.

## [0.7.1] - 2026-10-22

- Suspend WebSocket text and binary writes through native I/O so scope deadlines
  and cancellation can interrupt a backpressured peer. Close interrupted writes
  without replaying partial messages, preserving ordering for healthy clients.

See the [release notes](docs/releases/v0.7.1.md) for upgrade details.

## [0.7.0] - 2026-10-22

- Execute JSON, TOML and YAML values in the sandbox using the native parsing and
  formatting engines, preserving format-specific values, ownership and errors.
- Bound QUIC hostname resolution across cancellation and node recreation while
  retaining connection and listener deadlines.

See the [release notes](docs/releases/v0.7.0.md) for browser host integration.

## [0.6.6] - 2026-10-21

### Changed (breaking)

[BREAKING.md](BREAKING.md#hew-066) has migration steps for each change.

- `into_iter()` on a cloneable actor field iterates an independent copy.
- `hew_vec_take_all` is no longer declarable through `extern "rt"`.

### Other changes

- Preserve ordinary value semantics through consuming parameters, receivers and
  cloneable once-callables, while retaining affine ownership checks.
- Implement owning vector iteration in Hew with linear total movement and
  ordered cleanup; use ordinary snapshot semantics for cloneable actor fields.
- Suspend WebSocket accepts through native I/O so deadlines and shutdown cancel
  idle listeners and incomplete handshakes, preserving cleanup failures.
- Return application fault text directly through recovery and actor crash
  notices, and diagnose unsupported `Vec.with_capacity` calls during checking.

## [0.6.5] - 2026-10-21

- Fix browser Test compilation failing with a missing `std.link_monitor` module.

See the [release notes](docs/releases/v0.6.5.md) for upgrade details.

## [0.6.4] - 2026-10-21

### Changed (breaking)

[BREAKING.md](BREAKING.md#hew-064) has migration steps for each change.

- Nodes join a cluster through an admission authority: `NodeConfig.peers` is
  replaced by `NodeConfig.cluster`, `Node.allow_peer` is removed and
  `Node.peer` takes a `NodeId`.
- Machine step reports carry `rules: Vec<i64>` instead of `rule`.
- Distributed nodes use wire protocol 12.

### Other changes

- Authenticate discovered nodes through Noise or TLS relays under one cluster
  admission authority; select peers by typed `NodeId` and retain revocable actor
  service grants.
- Add parallel machine regions, owned child initializers, shallow history and
  typed deep snapshots with atomic observed departures.
- Stabilize completion and eventless machine transitions with bounded evaluation
  and rollback; report every selected rule in `rules`.
- Share ordinary wire schemas across generic records, enums and annotated
  machine families, including saved history and step reports.
- Export authored machine diagrams as Mermaid, Graphviz/DOT and JSON.
- Remove dead coroutine cleanup helpers at O0 while preserving dynamic and
  exported roots.

See the [release notes](docs/releases/v0.6.4.md) for examples and upgrade steps.

## [0.6.3] - 2026-10-21

### Changed (breaking)

[BREAKING.md](BREAKING.md#hew-063) has migration steps for each change.

- Type methods must be declared in `impl` blocks.
- `std.time.datetime` and `std.time.cron` take and return `timestamp` values
  instead of integer epoch times; `datetime.now_ms`, `now_secs` and
  `now_nanos` are removed.
- `ActorError` and `SendError` gain `MessageTooLarge`, `DateTimeError` gains
  `Range`, and `CronError.InvalidEpoch` becomes `CronError.CalendarRange`.
- Distributed nodes use wire protocol 10.

### Other changes

- Add typed wall-clock timestamps with calendar, formatting, codec and cron
  operations, plus lazy Map updates and per-child process environments.
- Execute actor supervision, links and monitors through the shared WASI
  lifecycle implementation, including startup failure and cancellation cleanup.
- Return typed errors for oversized remote requests and replies while keeping
  unrelated calls and the connection alive.
- Generate membership, registry, service-offer and terminal controls from Hew
  wire types through the shared codec, with publication-bound cleanup.
- Expose the shared multi-file browser project compiler and structured
  diagnostic fixes across CLI, editor and browser consumers.
- Preserve package publication provenance and resume against exact artifacts;
  require Linux and browser products for patch releases.

See the [release notes](docs/releases/v0.6.3.md) for upgrade details.

## [0.6.2] - 2026-10-19

- Give `std.encoding.toml` values the checked owning model used by JSON and
  YAML: typed kinds and errors, optional lookups, independent copies and
  mutation on a `var`. Remove the old public resource and builder APIs.
- Use an actor's own type for local, supervised and authenticated imported
  references. Preserve stable supervised roles across restart and distinguish
  definite mailbox rejection from uncertain remote admission.
- Let `stopped` finish after an actor's original crash without raising it again,
  while preserving distinct cleanup faults for local and remote waiters. Wire
  protocol 8 carries those diagnostics; communicating peers must upgrade together.
- Add revocable actor service grants, actor-owned timers, typed crash notices
  and configured supervisor pools. Allow crash hooks to suspend within the
  child's stop budget, with restart fallback after failure or deadline expiry.
- Observe machine inputs through bounded feeds, atomic snapshots and ordered
  notices with explicit lag. Select ordinary calls while retaining input loans
  through cancellation and cleanup.
- Add indexed Unicode strings, projected fields and generic indexing, and move
  generic sorting, command-line parsing and HTTP routing into Hew.
- Capture process output with combined byte limits, deadlines and structured
  cancellation; install signed native packages and expose typed C host owners.
- Run the language server and Observe through `hew lsp` and `hew observe` in
  one executable, and extend browser/WASI task, select and periodic execution.
- Preserve generic signatures across repeated imports, bound cleanup analysis
  of invalid recursive types and remove superseded actor lowering paths.

See the [release notes](docs/releases/v0.6.2.md) and
[migration guide](docs/migrations/v0.6.2.md) for changed actor, string,
sorting, native SDK and tool interfaces.

## [0.6.1] - 2026-10-15

- Add generic closures and associated-type projection bounds for reusable helpers.
- Embed typed JSON, YAML and TOML at compile time, and add source locations,
  contextual macros and declared source generation.
- Support deeper machine hierarchies and full-branch computed transitions.
- Confine actors and functions around supplied services, with directional native
  file resources, rooted directory resources and checked transitive authority.
- Preserve actor request deadlines through local and distributed calls, bound
  inbound asks per actor incarnation, and keep cancellation responsive during
  stalled transport.
- Improve native coroutine lowering, synchronous calls and owned payload transfer.
- Avoid redundant function-value allocations and align browser VM string
  comparisons with native UTF-8 ordering.
- Avoid repeated task-lifetime analysis of data types that cannot contain tasks
  or captured callbacks, fixing excessive checking time in large applications.
- Compile parent-relative imports of generic actors without a mangling panic,
  and reject scoped tasks escaping inside positional records.
- Upgrade rustls to 0.23.46 to address four upstream security advisories.

See the [release notes](docs/releases/v0.6.1.md) for upgrade steps and details.

## [0.6.0] - 2026-10-12

- Compile native programs through ownership SIR and physical MIR, including
  explicit suspension states and cleanup.
- Compose generic associated results, mutable trait objects, aggregate
  ordering, optional chaining and double-ended iterators.
- Add task-producing race, typed failure propagation and failure-only defer.
- Make scheduling event driven and suspend native TLS and process capture.
- Isolate child-process pipes on macOS so unrelated children cannot delay EOF.
- Handle zero-sized actor arguments, replies and state without memory accesses.
- Preserve Windows TLS connections across cancelled reads and writes.
- Complete authenticated distributed send ownership and runtime safety fixes.
- Add typed properties and shrinking, benchmark comparisons, shared source
  coverage and five-format native/sandbox codecs.
- Align compiler tooling, editor grammars, package-root imports and registry
  identities, and reduce checker-backed migration memory use.

See the [release notes](docs/releases/v0.6.0.md) and
[migration guide](docs/migrations/v0.6.0.md).

### v0.6.0-rc8

- Lower native suspension from physical MIR and reuse sequential child storage.
- Make `race [...]` produce a scoped task; preserve task lifetimes through
  callbacks, aggregates and generic calls.
- Add definite assignment for typed locals, brace-keyed construction and
  package-root imports.
- Complete typed failure edges, owned stream composition and nonblocking
  partial-write handling.
- Correct actor teardown, binding-aware rename and registry wire identities.
- Reduce migration memory use and preserve debugger-local lifetimes across
  suspension.

See the [candidate notes](docs/releases/v0.6.0-rc8.md) for migration guidance.

### v0.6.0-rc5

This candidate is scoped to errors and data.

- Import `std.concurrency.lifecycle` in place of the removed `std.concurrency`
  module; `ActorError.Timeout` is `ActorError.TimedOut`.
- `link` and `monitor` answer a dead or unreachable target with an immediate
  exit or `DOWN`; `LinkError.NoContext` is their only error.

## [0.6.0-rc4] - 2026-09-27

This candidate updates declaration syntax, actor lifecycle operations and the
native/sandbox testing workflow. See the [release notes](docs/releases/v0.6.0-rc4.md)
for migration details and candidate scope.

- Use semicolons after bodyless declaration members, explicit `let`/`var` actor
  state fields and dotted builtin enum variants.
- Distinguish actor stop requests, forceful termination and completion observers;
  use `let _ =` when deliberately discarding a `Result`.
- Run deterministic source and documentation tests with exact selectors, structured
  failures, typed assertion operands, watch mode and saved failure traces.
- Show test failures and seeded reruns in editors through the shared test stream.
- Preserve imported declaration identity, concrete dyn construction and declared
  ordering capabilities through compilation.
- Prevent lost actor wake-ups while owned pipelines drain under concurrent load.

## [0.6.0-rc3] - 2026-09-16

This native-focused candidate replaces the compiler core and expands value,
resource and concurrency support. See the [release notes](docs/releases/v0.6.0-rc3.md)
for migration guidance and known limitations.

### Changed

- Native compilation now uses ownership SIR and physical MIR before LLVM
  emission. The previous native lowering implementation has been removed.
- Nested aggregates, fixed arrays, closures, trait objects, resources and
  linear values compose through explicit ownership and cleanup operations.
  Nested collection updates preserve value semantics.
- Tasks, generators, actor calls and native I/O participate in structured
  cleanup. Native main-context panics unwind through cleanup before exit.
- Strings preserve UTF-8 and embedded NUL contents, with codepoint operations
  and explicit fallible or lossy byte decoding.
- Native C interop carries ownership contracts for arguments, results and
  opaque resources. Rebuild integrations against the matching rc3 toolchain.

### Added

- Typed actor completion and rejected-request recovery; mailbox and policy
  views; actor-call selection; restart-aware supervision and shutdown observers.
- Machine step reports, typed outputs, generic and constant parameters,
  entry/exit hooks and one level of composite states.
- Automatic JSON/YAML value cleanup, expanded numeric operations and seeded
  random generators.
- `hew new`, build output under `target/<profile>`, consistent `-o` handling,
  clearer command help and stricter package configuration diagnostics.

### Changed (breaking)

- Records use `type`; bodyless declaration members end with semicolons, while
  commas separate values and lists; enum variants use dotted
  forms, and matches must be exhaustive.
- Actor handle types use the actor name instead of `Pid<T>` or `LocalPid<T>`.
  Supervised child handles use `ChildRef<T>`.
- Ordinary actor calls wait for completion and return a result. Use `fork`
  for concurrent work, `await` for tasks and mailbox views for submission.
  The former send, join, actor-await and timeout-combinator forms are removed.
- Fallible library calls use bare names returning `Result`; `expect(reason)`
  replaces parameterless `unwrap()`. Environment lookup returns `Option`.
- Resource cleanup uses `close(consume self)` returning unit; callable types
  carry explicit capabilities and mutable captures use `capture(var ...)`.
- Bytes require explicit UTF-8 decoding; optional wire fields require
  `Option<T>`; `Vec.get` requires a copyable element.

### Known limitations

- WebAssembly emission and native source-level debug metadata are not yet
  implemented on the new compiler path. Some distributed, resource, generator
  and shutdown combinations remain recorded expected failures.
- Native mailbox coalescing, supervisor sibling wiring and stream-read
  selection remain unsupported. See the release notes for the candidate scope.

## [0.6.0-rc2] - 2026-08-24

Hew v0.6.0-rc2 is the second release candidate for v0.6. It completes the
dotted-path language cutover, hardens ownership and actor shutdown behavior,
adds manifest-first package commands, and makes the release and CI gates more
deterministic. It remains a candidate: the mandatory rc3 pass will retire the
remaining ownership advisories and exercise the final promotion path.

### Changed (breaking)

- **We have adopted one dotted path surface throughout Hew.** `::` path
  separators, Rust-style turbofish generic application, and glob
  imports are retired. Write dotted paths, explicit `.{ Name, Other }`
  selections, ordinary Hew generic application (`name<T>(...)`), and
  contextual `.Variant` patterns and constructors instead. Each retired
  spelling now produces a diagnostic that names the migrated form. Run
  `hew fmt --migrate --root .` to mechanically migrate every Hew source file
  in a codebase before reviewing and committing the result.
- **Always-in-scope prelude declarations are protected in every module.** A
  root, file-import, or package declaration that reuses a protected prelude
  name such as `Option`, `Result`, or `Iterator` now fails with
  `E_PRELUDE_DECL_COLLISION`. Rename the user declaration; importing it under
  another module does not create a separate authority for the protected name.

### Added

- **Manifest-first package commands.** `hew build`, `hew run`, and `hew check`
  resolve a project from its manifest, including test imports and native FFI
  dependencies, and fail closed when registry publication fails.
- **More composable language surfaces.** Top-level type aliases, trait objects
  in return position and `Vec` storage, multi-statement `fork` bodies, fluent
  `Vec` iterator methods, and structural aggregate formatting are now covered
  by end-to-end compiler tests.
- **Generated language reference pages.** Actors, supervision, machines,
  concurrency, and resources are generated from executable Hew sources and
  deployed with the standard-library reference.

### Fixed — ownership and compiler correctness

- **Owned aggregates keep one release authority through control flow.** Nested
  tuple carries, projected record reads, divergent selections, call-result
  matches, temporary receivers, closure environments, resource matches, and
  collection ingress no longer lose or duplicate their drop obligation.
- **Imported and generic identities remain canonical.** Qualified calls,
  imported machines and wire types, dyn traits, generic layouts, structural
  clone/equality, and opaque `try` payloads retain their defining identity
  through checking, HIR, MIR, and code generation.
- **Diagnostics and lints are fail-closed.** Checker state resets between
  compilations, direct-iteration suggestions require proven clone support,
  and deprecated path spellings are rejected by the stdlib ratchet. MIR
  ownership findings are consolidated by function and root with source spans
  and concrete local types; a real multi-module project that previously
  produced 279 `E_MIR_CHECK` warnings now produces none.

### Fixed — runtime and concurrency

- **Faults produce an observable failed process.** Actor and supervised-child
  failures converge on the runtime exit status, while failed registered sends
  are reported as connection drops rather than successful delivery.
- **Shutdown settles outstanding work before reclamation.** Cancelled restart
  records, abandoned asks, timer ticks, parked asks, worker joins, and scheduler
  cleanup use bounded, ordered hand-offs that do not publish drained state or
  free runtime state prematurely.
- **Actor scheduling tests use explicit happens-before edges.** Mailbox,
  periodic-timer, restart, ask, and link-race coverage no longer relies on
  incidental wall-clock ordering.

### Changed — build, CI, and release trust

- **Dogfood compiler build time fell from 113 seconds to 12 seconds.** LLVM IR
  is emitted only when requested, the requested LLVM optimization level is
  honored, and an IR-shape gate catches accidental compiler growth.
- **Preflight is derived from declared gate inputs.** Gate routing follows the
  artifact graph, shared test artifacts build once before execution, Linux CI
  is split into balanced shards, and generated baselines have one registry and
  regeneration target.
- **Release validation covers the shipped layouts.** Windows and FreeBSD
  candidates exercise the external static-library consumer, packaged archives
  run clean-room smoke tests, npm publication is pinned to an immutable tag,
  and documentation deployment validates its generated page set.
- **Nightly sanitizer and coverage signals are executable again.** ASan keeps
  timed-out runtime workers alive until bounded reclamation, and the coverage
  workflow proves that test failures and missing reports cannot be masked.

## [0.6.0-rc1] - 2026-07-29

Hew v0.6.0-rc1 is the first release candidate for v0.6. It completes the
ownership model, closes a batch of actor and machine correctness gaps, and
reshapes several language surfaces. The headline change is that ownership and
drop elaboration are now unconditional and type-directed: every owned value
walks a single type-directed release authority instead of an ad-hoc per-shape
heap walker. A small number of edges (a never-resolved crash-path projection
transfer, an unvalidated Cancel/Panic drop path, one documented constant
credential-file allocation) remain tracked residual leak-only surfaces rather
than double-free risks.

### Changed — ownership and drop elaboration

- **Unconditional, type-directed exactly-once drop elaboration.** MIR drop
  elaboration now walks each owned value's type and drops its fields exactly
  once from a single seed authority, replacing the conditional per-shape release
  paths. Match-bound and tuple-chain escapes are compensated so no owned value
  is dropped twice or leaked, the legacy CBOR heap walker is retired onto the one
  ownership authority, and borrow classification is unified into a single
  ownership table. (#2382, #2386)
- **`#[resource]` fields embedded in records are released.** A record that embeds
  a `#[resource]` field now runs field-wise close on scope exit. (#2312)

### Removed (breaking)

- **User `impl Drop` is rejected.** Declaring `impl Drop for T` is now a
  compile error: the checker emits a spanned diagnostic (`impl Drop` is not
  supported — its `drop` method would not run). Migrate handle types that
  require deterministic cleanup to `#[resource]` with a `fn close(self)` method;
  plain data types continue to receive automatic field-wise drop with no changes
  required. Stdlib `Child` (`std::process`) and `MonitorRef`
  (`std::link_monitor`) have been migrated to the `#[resource]` close model.
  (#1986)
- **`extern "C"` symbol declarations are program-wide unique.** A second
  declaration of an already-declared C symbol must repeat its established
  parameter types, return type, variadic shape, and `consume` ownership modes
  exactly; a drifting redeclaration is now a compile error even if it is never
  called. Previously such a redeclaration was accepted, and codegen would
  bind every call site to whichever declaration's signature the linker
  happened to pick. Identical redeclarations of the same symbol still
  coexist and resolve to the one established contract.

### Removed — actor system-message symbols (breaking)

- **The runtime's system-message symbols are no longer user-declarable.** An
  actor's Exit, Down and supervisor-lifecycle messages travel on a queue that is
  separate from its user mailbox, and the symbols that produce, install, observe
  or destroy state on that queue can no longer be named in an `extern "rt"`
  block. Declaring any of them is now a compile error naming the symbol. The
  affected symbols and their replacements:

  | Removed from the user surface                                                                                                                             | Replacement                                                                                                                                                                          |
  | --------------------------------------------------------------------------------------------------------------------------------------------------------- | ------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------ |
  | `hew_mailbox_has_messages`                                                                                                                                | `hew_mailbox_has_user_messages` — the old name answered "any message at all", including undelivered lifecycle signals, so a receive loop could spin on a message it could never read |
  | `hew_actor_link`, `hew_actor_monitor`                                                                                                                     | the `link(target)` / `monitor(target)` language forms; the compiler supplies the calling actor as the subject                                                                        |
  | `hew_local_pid_link`, `hew_local_pid_monitor`                                                                                                             | same                                                                                                                                                                                 |
  | `hew_actor_trap`                                                                                                                                          | `trap(code)` / an actor crash; the compiler lowers a trap to `hew_trap_with_code`                                                                                                    |
  | `hew_actor_free`                                                                                                                                          | let the runtime reclaim the actor: supervisor teardown, or `hew_runtime_cleanup`                                                                                                     |
  | `hew_mailbox_new`, `hew_mailbox_new_bounded`, `hew_mailbox_new_coalesce`, `hew_mailbox_new_with_policy`, `hew_mailbox_free`                               | a mailbox is created and destroyed with its actor; use the spawn entry points                                                                                                        |
  | `hew_mailbox_send_sys`, `hew_mailbox_try_recv_sys`, `hew_mailbox_sys_len`, `hew_mailbox_try_recv`                                                         | none — lifecycle messages are delivered by the runtime to `#[on(exit)]` / `#[on(down)]`, and a receive is what an actor's `#[on(...)]` handlers already are                          |
  | `hew_supervisor_start`, `hew_supervisor_add_child_spec`, `hew_supervisor_add_child_dynamic`, `hew_supervisor_remove_child`, `hew_supervisor_handle_crash` | the `supervise` language form; the compiler emits the whole construction sequence                                                                                                    |
  | `hew_supervisor_notify_child_event`                                                                                                                       | renamed `hew_supervisor_notify_child_actor_event` and not user-declarable                                                                                                            |

  A symbol staying linkable for ahead-of-time embedders is unchanged; what is
  withdrawn is the ability for Hew source to declare it. `make lint` computes
  the affected set from the call graph rather than from a list, so a symbol that
  starts reaching system-message state is withdrawn automatically.

### Changed — `HewChildSpec` layout (breaking ABI)

- **`HewChildSpec` grew a trailing field and therefore changed size.** A
  `sys_dispatch` slot is appended after `message_drop_fn` so every incarnation
  of a supervised child — the initial spawn and each restart — registers the
  child's system dispatch entry point from the spec itself. C and
  ahead-of-time embedders that build a `HewChildSpec` by hand must add the
  field; passing the previous, shorter struct leaves the runtime reading an
  indeterminate function pointer. Hew source is unaffected: the compiler emits
  the spec literal. See [`BREAKING.md`](BREAKING.md) for the old and new shapes.

### Security — distributed peer identity (breaking)

- **Key-derived `NodeId` and protocol epoch 2.** A node's 128-bit identity is
  derived from its authenticated stable Noise key or TLS SPKI. The fixed 72-byte
  v2 handshake carries that identity plus a durable session incarnation and has
  no fallback to an older epoch. Mismatched keys, stale sessions, malformed
  reserved fields, and unbound peers are rejected before route publication.
- **Receiver-local route slots.** `Node::allow_peer(route_slot,
credential_hex)` pins a peer credential to a non-zero local `u16` alias; slot
  `0` is reserved. Route slots are never distributed identity. The runtime
  enforces one-to-one slot/credential bindings and derives each peer `NodeId`
  after transport authentication.
- **Durable full actor locations.** `RemotePid<T>` is now an allocation-free
  32-byte value carrying `{ NodeId, actor slot, session incarnation }`. A
  same-key restart advances the durable session and fences every PID from the
  prior process with `StaleRef`. Registry names remain discovery aliases:
  repointing a name changes future lookup only.
- **Single monitor/link lifecycle authority.** `#[on(down)]` receives typed
  `DownNotification` values, `MonitorRef::id()` correlates the originating
  registration, and clean exit, crash, partition, close, and shutdown converge
  on exactly-once observation cleanup and mailbox delivery.

### Fixed — actor and machine correctness (correctness fence)

- **Bounded mailboxes.** Codegen now honours a declared mailbox capacity and its
  overflow policy instead of treating every mailbox as unbounded. (#2389)
- **Machine `when` guards are evaluated.** A state-machine `when` guard is now
  evaluated at the transition, and an exhaustiveness fallthrough traps instead of
  silently taking a wrong edge. (#2390)
- **Machine `emit` delivery.** Unit `emit` from a machine is delivered through
  `take_emits` so emitted events are not dropped. (#2393)
- **`for-in` over an array literal is drop-safe.** HIR captures the array-literal
  iterator source, so iterating a temporary array no longer double-frees. (#2394)
- **Fault-isolation hardening.** Root-supervisor escalation guards against a null
  parent, collection bounds failures route through actor fault isolation, and
  `SIGPIPE` is ignored so a broken-pipe send fails closed rather than killing the
  process. (#2327)

### Added — language surface

- **`try_to_*` numeric conversions.** Fallible numeric conversions with exactness
  checking (`try_to_i32`, `try_to_u8`, …) return an error on an out-of-range or
  lossy conversion instead of truncating silently. (#2368)
- **Named local dispatch and typed remote `.send()`.** Local fire-and-forget
  dispatch remains `ref.method(args)`, using the declared `receive fn` name.
  `.send(args)` on a `LocalPid` dispatches only to a handler literally named
  `send`; it is not a universal local-send spelling. `RemotePid<T>.send(message)`
  remains the remote fire-and-forget surface, and lambda-actor handles retain
  `.send()`. (#2369)
- **`#[wire]` types.** Wire-format declarations use the `#[wire]` type attribute;
  the `struct` keyword has been removed. (#2370, closes #2365)
- **Iterator-trait completion.** The iterator surface is completed across
  diagnostics, docs, and the standard collections, including `Vec<T>::iter()`
  non-consuming iteration and `HashMap::into_iter()`, so pipeline and `for-in`
  forms match across collections. (#2323, #2299)
- **Actor sleep-loop mailbox lint.** `hew check` now warns when an actor receive
  handler loops around `sleep`/`sleep_until` without an in-handler exit path, and
  the guide documents the cancellable `#[every(duration)]` + flag pattern.
  (closes #2271)
- **`set_partition_policy`.** `std::link_monitor::set_partition_policy(policy)`
  selects the partition-resolution policy for the current actor dispatch — the
  first `.hew`-callable surface over the runtime's per-dispatch policy slot. The
  variant-to-discriminant mapping is exhaustive and fail-closed; the call returns
  `false` when made outside a dispatch, where no execution context exists to
  type it.

## [0.5.1] — 2026-06-14

v0.5.1 is a correctness and trust release. It ships no new user-language
surface; every change closes a gap in what 0.5.0 promised or hardens the
substrate those promises rest on. The companion narrative release notes live at
[`docs/releases/v0.5.1.md`](docs/releases/v0.5.1.md). This entry is the
structured changelog.

### Fixed — ownership and memory safety

- **Ask-reply lifecycle is owned.** A per-reply-type destructor thunk is
  registered on the reply channel at ask time, so an owned reply value is
  reclaimed on every non-consume edge — delivered-but-never-read teardown,
  cancellation before delivery, and producer-side allocation failure — on both
  the native and WASM channel paths. (#1869, closes #1739, #1735)
- **Nested collection elements own their storage.** Pushing a `Vec`, `HashMap`,
  or `HashSet` into an outer `Vec` now deep-copies through the owned descriptor
  ABI instead of sharing backing storage, removing a silent aliasing hazard.
  (#1868, closes #1722)
- **Supervised-restart safety.** The checker now rejects owned-heap types
  (`String`, `Vec`, `Bytes`, `HashMap`, and similar) as supervised child init
  args (`E_SUPERVISOR_INIT_ARG_NON_BITCOPY`), closing a use-after-free on
  restart from the byte-copy template. Pool children are exempt. (#1852,
  closes #1719)
- **Three stdlib FFI defects closed.** `std/misc/uuid` aligns
  `hew_uuid_parse` to its `i32` return; `std/crypto/jwt` fails closed to
  `TokenMalformed` on an unexpected error-slot discriminant; and
  `std/crypto/sign` promotes the ed25519 fixed-buffer length checks from
  release-stripped `debug_assert!` to hard checks in every profile through a
  single checked-copy seam. (#1888)

### Fixed — runtime

- **Droppable runtime.** The process-global runtime statics now live as fields
  of a single droppable `RuntimeInner` resolved through an explicit-install
  lifecycle; `rt_current()` fails closed when no runtime is installed rather
  than materializing one lazily, and teardown drops the runtime last. (#1874)
- **Thread-local current runtime.** Worker threads install the owning runtime
  on entry via a thread-local slot behind a borrow-based RAII `enter()` guard,
  preserving the single-runtime observable behaviour with no added refcount.
  (#1891)
- **Orderly WASM teardown.** The runtime cleanup chain now fires on all normal
  WASM exits, including short-lived programs that exit via `_start` before the
  post-main cleanup hooks. (#1851, closes #1718)
- **SWIM clock determinism on Linux.** The SWIM failure detector runs on an
  injectable clock so the driven-clock test advances deterministically without
  depending on wall-clock scheduling. (#1846, #1872, closes #1716)

### Fixed — compiler fail-closed guarantees

- **Single-source trap codes.** The runtime `HEW_TRAP_*` constants are the
  single source for all trap-code values; codegen reads them directly and a
  source self-scan test rejects raw-literal trap emission, closing the
  unclassified-exit gap for trap code 209. (#1883)
- **`AskError::DecodeFailure` is reachable.** ABI discriminant 13 is reconciled
  across the runtime, the `hew-types` surface enum, HIR lowering, and
  `std/builtins.hew`, with a cross-crate parity test pinning the `AskError`,
  `SendError`, and `RecvError` discriminants. (#1883)
- **Qualified-by-default cross-module type identity.** Module-qualified type
  args are normalized through a single enforced shortening authority across the
  HIR/MIR/codegen layout-key spine, so same-bare-name types from different
  packages no longer collide in layout keying and monomorphisation. (#1880)
- **Fail-closed on unregistered bytes-typed externs.** A `bytes`-signature
  extern whose symbol is absent from the BytesTriple registries now produces a
  build error naming the symbol rather than silently reinterpreting the return;
  this surfaced and fixed two live ABI mismatches in the TCP and TLS surfaces.
  (#1849)

### Fixed — language correctness

- **Closure pid captures** lower correctly: pid captures are classified
  strong/no-drop in the capture-env layout and module layout tables thread into
  child builders so nested spawns resolve layouts. (#1838, closes #1827)
- **Fork task type-checking.** `fork name = call()` bindings are type-checked
  in scope bodies, with fail-closed rejections for arg-bearing non-named fork
  spawns, task-value awaits in let position, and `Vec` fork args. (#1839,
  closes #1829)
- **Machine transition `select`.** Machine values are observable through the
  channel pattern: machines are admitted as channel elements, local handles
  transfer with consume intent, and the MIR select-arm CFG dataflow fix treats
  arm bodies as real successors. (#1840, closes #1818)
- **Block-wrapped actor-ask await.** A `match await { actor.method(args) }`
  scrutinee is now recognised as an actor ask and typed
  `Result<T, AskError>`. (#1841)
- **Range loop const inference.** Const-bound range loop variables are resolved
  before method lookup. (#1857, closes #1762)
- **`actor` as a module path segment.** `use actor::queue::Queue` parses
  instead of failing on the reserved word. (#1848, closes #1729)
- **Unicode brace escapes.** `\u{...}` escape sequences in string literals are
  decoded. (#1856, closes #1675)
- **Reserved-word recovery.** Using a reserved word as a method or function
  name now emits one diagnostic with a rename hint and recovers at the next
  item boundary instead of cascading. (#1842)
- **Miri-clean parser.** The recursion guard holds an `Rc<Cell<u32>>` instead
  of a raw pointer to `Parser.depth`, fixing an aliasing UB Miri flagged;
  `cargo miri test -p hew-parser` is clean. (#1836)

### Changed — `hew eval`

- **Runtime failures are no longer silent.** A child that died from a signal
  (e.g. divide-by-zero) while producing no stderr now yields a synthesized
  message naming the terminating signal and its likely cause, in both raw and
  `--json` output (`stderr` and `diagnostics` are populated identically).
- **`--jit auto` falls back to AOT.** `auto` now selects the best available
  backend (today the AOT path) instead of failing; the explicit
  `--jit inprocess` mode still fails closed with a named diagnostic because the
  in-process LLJIT bridge is not implemented yet. (#1227, #1235, #1873)
- **No whole-program lints against REPL fragments.** Defining and then using a
  function, binding or import across separate inputs no longer raises
  "never called", "unused variable", "unused import" or "unused mut" — these
  completeness lints are suppressed for the synthetic single-fragment program
  while `hew check`/`hew build` keep reporting them.
- `hew eval` is presented as a lightweight, one-shot evaluator — a single
  expression, a piped snippet, or a `-f <file>` program, plus an interactive
  session for exploration — rather than a stateful interpreter. The `--help`
  and interactive `:help` say so and point at `-f <file>` or `hew run` for a
  multi-statement program.
- The startup notice about a prior session that ended without `:quit` is now a
  calm, actionable note explaining that each input runs in its own subprocess,
  rather than an alarming uncaught-signal warning.

### Changed — tooling and standard library

- **`hew test` path loading.** Paths are canonicalized before test discovery,
  so all tests in a file are found regardless of the invoking directory.
  (#1853, closes #1695)
- **`hew-observe` in release packages.** `hew-observe` is built, verified, and
  shipped in all release packages alongside `hew-lsp`, and non-TTY invocations
  exit with a clear diagnostic instead of aborting. (#1871)
- **POSIX installer and PowerShell completions.** The Unix installer is a
  single `/bin/sh` script with no bash dependency; `install.ps1` generates
  PowerShell completions and prints a `$PROFILE` activation snippet. (#1859,
  closes #1710)
- **`std/time` consolidated** into a single `hew-std-time` crate with `cron`
  and `datetime` as modules; the consolidation is symbol-transparent and
  per-module dead-strip is preserved. (#1886)

### Changed — Windows, CI, and build

- **Three Windows compile fixes:** `.exe` extensions on native binaries, a
  corrected `cc` fallback selection, and an `xml2s.lib` stub for LLVM 22
  tarball consumers. (#1787, #1786, #1788)
- **ASan lane building and green.** Both sanitizer jobs pass
  `-Cunsafe-allow-abi-mismatch=sanitizer`; the ASan lane is fully trustworthy
  and a heap-use-after-free in `hew_stream_poll` is closed. The TSan lane
  builds but runs advisory-only until instrumented-std is available upstream.
  (#1894)
- **CI reliability and supply chain.** Every GitHub Action is pinned to a
  verified commit SHA, the abandoned `ilammy/msvc-dev-cmd` action is replaced
  by an in-repo `setup-msvc` composite, macOS builds use Homebrew `llvm@22`,
  and `make ci-local-linux` reproduces the Linux CI step sequence locally.
  (#1834)
- **Preflight gap closed.** The `runtime-net` preflight lane now runs
  `make test-hew-ratchet` and `make test-vertical-slice` so a runtime ABI
  change cannot pass preflight while breaking the compiled Hew suite. (#1879)
- **WASM packages.** `wasm-opt` is re-enabled for the published browser and
  sandbox packages, `hew-std-encoding-toml` is included in the wasm32-wasip1
  runtime archives, and the WASM packages are published to GitHub Packages.
  (#1865, closes #1855; #1847, closes #1678; #1837)
- **Targets no CI job reached are removed.** `make check-gate-reachability`
  proves every gate-shaped Makefile target is invoked by a CI workflow step, and
  the targets that failed it are gone: `test-all`, `test-hew`, `test-stdlib`,
  `test-real-timing`, `test-lane`, `test-lane-all`, `test-fast`, `lane-gates`,
  `fuzz-smoke`, `grammar`, `install-check`, and the `profile.lane`
  nextest tier they shared. Use `make test` for the workspace suite,
  `make test-hew-ratchet` and `make test-stdlib-ratchet` for the ratcheted `.hew`
  and stdlib sweeps, `make fuzz-oracle` for the fuzz corpus, and
  `cargo nextest run -p <crate> --profile ci` for fast per-crate iteration. The
  same gate now proves the reverse direction too: every `make <target>` written
  in tracked documentation or in a script comment must name a target the
  Makefile still defines.

## [0.5.0] — 2026-06-11

v0.5.0 is the user-trust release: the language, runtime, and toolchain are
aligned around a single substrate that distributed-systems engineers can build
service backends and real-time pipelines on without reaching through the C ABI
for the load-bearing parts. The companion narrative release notes live at
[`docs/releases/v0.5.0.md`](docs/releases/v0.5.0.md). This entry is
the structured changelog.

### Added — language surface

- **Generator blocks — `gen { ... }`:** `gen` blocks type-check as
  `Generator<Yield, Return>` from their yielded values and final expression.
  Empty generator blocks fail with `E_EMPTY_GENERATOR`, and `yield` is valid
  only inside a `gen` block.
- **Unified concurrency substrate — `Duplex<S,R>`, `Sink<T>`, `Stream<T>`:**
  Three typed channel primitives replace the legacy send-operator surface.
  `Duplex<S,R>` is a full-duplex channel constructed via
  `duplex_pair<S,R>(capacity)`; `Sink<T>` and `Stream<T>` are the directional
  halves exposed by std / runtime streaming surfaces (file, network, HTTP,
  `std::stream`). Generic in-memory message channels use the `std::channel`
  `Sender<T>`/`Receiver<T>` pair (`channel.new(capacity)`, `await rx.recv()`,
  deadline-aware recv). In 0.5.0 the lowered surface is tell-shaped `.send(msg)`
  on `Duplex`; the remaining Duplex/Sink methods (`.try_send`, `.try_recv`,
  `.close`, ask-shaped send) type-check but refuse with named diagnostics until
  their lowering lands.
- **Lambda-actor form — `actor |params| { body }`:** A lambda-actor literal
  evaluates to a `Duplex<Msg, Reply>` handle running in a supervised child
  context. Both bare-call syntax `handle(msg)` and `.send(msg)` are accepted.
- **Structured concurrency — `scope` block + `fork` verb:** `scope { ... }` is
  the lexical lifetime bracket for child tasks; `fork { call(); }` starts a
  child inside it, and the scope joins all children at its closing brace.
  Scopes are available in suspendable contexts (actor handlers, closures,
  task entries). The name-bound form `fork name = call(...)`, argument-
  bearing forks, and awaiting a child's value parse but are rejected with
  named diagnostics — they land in a follow-up release.
- **Actor lifecycle hooks — `#[on(start)]`, `#[on(stop)]`, `#[on(crash)]`:**
  `#[on(start)]` runs before the message loop; `#[on(stop)]` runs after it
  exits; `#[on(crash)]` runs on the supervisor when a child faults. Multiple
  `#[on(stop)]` hooks execute in declaration order; the others are each allowed
  at most once per actor. `#[on(upgrade)]` is reserved and rejected with a
  diagnostic pending the upgrade-runtime track.
- **Periodic receive handlers — `#[every(duration)]`:** A receive handler
  annotated with `#[every(duration)]` fires automatically at the specified
  interval for the actor's lifetime. The timer is armed at spawn and repeats
  inside the actor's ordinary message loop — single-threaded actor semantics are
  preserved. Previously the attribute parsed but did nothing; it is now end-to-end
  in checker, HIR, MIR, codegen, and runtime (`hew_actor_schedule_periodic`).
- **Receive deadlines:** Awaiting a message now accepts a deadline. The outcome
  is a typed `Result<Option<T>, TimeoutError>`: a value, a clean end-of-stream,
  or an explicit timeout. The same deadline discipline applies to socket
  await-read, `accept`, channel and stream `recv`, and cross-node `ask` via the
  `| after` combinator.
- **Qualified actor identity:** Actor identities are now carried as module-
  qualified names through the entire pipeline — checker, HIR, MIR, runtime
  message routing and supervision — so two actors sharing a short name in
  different modules are genuinely distinct everywhere they are referenced.
- **Bind-and-propagate sugar — `let r? = expr`:** Sugar for `let r = expr?;`.
  Works with `Result<T, E>` and `Option<T>`.
- **String methods raised into Hew — `.len()`, `.slice(a, b)`, `.find(needle)`,
  indexing, concatenation:** String operations are now first-class Hew methods.
  Semantics are byte-oriented in 0.5.0: `.len()` counts bytes, `.slice(a, b)`
  and indexing address byte offsets (slicing inside a multi-byte codepoint
  yields replacement output), and `.find` returns a byte index as `i64` (`-1`
  when absent). Indexing and the `+` concatenation operator desugar through
  the same method surface.
- **Display trait + f-string interpolation lowering:** `Display` is the
  user-facing formatting trait; `f"{x}"` lowers through it. User types
  participate by implementing `Display` with `fn fmt(val: Self) -> string`.
- **Record types — named-field decl, literal, functional update:**
  `record Point { x: f64, y: f64 }` declares a named-field record with
  literal construction and functional update (`Point { x: 3.0, ..base }`).
  Structural equality, hashing, the positional tuple-record form, and `is`
  shape checks on records are specified but refuse with diagnostics in
  0.5.0.
- **Primitive width canonicalisation:** Integer widths are
  explicit: `i8 / i16 / i32 / i64 / u8 / u16 / u32 / u64` for fixed widths
  (`isize`/`usize` are reserved names whose arithmetic surface is not yet
  usable). Untyped integer literals inherit
  context width with a defined defaulting rule. Overflow, divide-by-zero,
  modulo-by-zero, and shift-out-of-range now **trap** rather than silently wrap.
  Wrapping arithmetic is opt-in via `.wrapping_add()`, `.wrapping_sub()`,
  `.wrapping_mul()`, `.wrapping_shl()`, `.wrapping_shr()`.
- **`u8` width and `bytes[]` / `b"..."` literals:** A first-class `u8` integer
  width, `bytes[]` collection literals, and `b"..."` byte-string literals now
  lower through the full pipeline.
- **Vec bounds — OOB traps:** `Vec<T>` indexing traps on out-of-bounds
  access instead of reading out of range. (A `.slice(a, b)` range view is
  specified but not in the 0.5.0 method surface.)
- **Split actor identity types — `LocalPid<T>` and `RemotePid<T>`:** Builtins
  distinguish local from remote process identifiers; split makes remote dispatch,
  serialization, and same-node fast paths explicit in the type surface.
- **Associated types, initial surface:** Edition 2026 admits one associated type
  per trait: `type Item;` in traits, `type Item = ...;` in impls, `Self::Item`
  in type position. Multi-type trait families and associated-type bounds remain
  deferred.
- **`Result` / `Option` constructors + match-on-enum-variant lowering:** `Ok(x)`,
  `Err(e)`, `Some(x)`, and `None` are first-class constructors; their match-arm
  patterns lower through the canonical HIR enum path.
- **`extern` / `unsafe` blocks (substrate L0):** Foreign and authority-bearing
  surfaces are gated by `extern` and `unsafe` blocks; the type checker refuses
  raw-pointer or foreign-call operations outside them.
- **Value-typed state machines (`machine` declarations):** `machine` is a new
  nominal type declaring a closed set of states, named events (`events {}` header),
  an optional output vocabulary (`emits {}` header), and transition rules
  (`on E: Source => Target`). The `reenter` modifier opts a self-transition into
  entry/exit lifecycle re-execution. Depth-1 composite state blocks and inline
  `entry {}` / `exit {}` hooks ship in v0.5. Machines execute natively:
  `MachineName::State` constructs a value, `.step(Event)` drives transitions,
  and `.state_name()` reads the current state. The checker enforces total
  event coverage — every declared state must handle every declared event.
  `hew machine diagram` renders any `machine` declaration as a Mermaid,
  Graphviz DOT, or JSON schema diagram.
- **Cross-module function values:** Non-generic function values cross module
  boundaries cleanly; imported actors, impl blocks, and private record types
  resolve correctly through the module graph. Module-scoped span keys prevent
  cross-module fact collisions in large programs.
- **Literal match patterns:** `match` arms now accept integer, boolean,
  character, and string literals — including nested literal patterns with binding
  subpatterns — so value dispatch no longer requires guard expressions or
  enum-only encodings.
- **Loop control flow:** Bare `loop` expressions, `break`, and `continue` now
  lower through the full compiler pipeline.
- **Top-level constants:** `const` declarations lower through HIR, MIR, and
  native codegen as LLVM globals.
- **`Result` and `Option` propagation with `?`:** The `?` operator desugars for
  both `Result<T, E>` and `Option<T>`, complementing the `let r? = expr` form
  with expression-level propagation.
- **Collection iteration and layout-backed collections:** `Vec<T>` participates
  in `IntoIterator` / `Iterator`, including mutable `Iterator::next` receivers.
  `Vec<T>`, `HashMap<K, V>`, and `HashSet<T>` gained layout-backed runtime and
  codegen support for non-primitive element, key, and value shapes.
- **Composite values and tuple literals:** Tuple literal construction lowers end
  to end; `BitCopy` composite return values travel through return slots rather
  than being restricted to scalar paths.
- **Opaque handles and borrow markers:** `#[opaque]` type declarations model
  runtime handles as `BitCopy` values; immutable `&T` borrow markers support
  copy-on-write value semantics without transferring ownership.
- **String and bytes operations:** String/bytes indexing and slicing use
  codepoint-aware semantics; string concatenation lowers to the runtime concat
  ABI; `Bytes::push` is wired through native codegen.
- **Numeric casts and discard bindings:** Numeric `as` casts lower through native
  codegen; top-level wildcard `let _` bindings are treated as explicit discards.
- **Generic, trait, and machine dispatch:** Machine declarations gained
  where-clause and const-generic support; generic actor spawns accept explicit
  type arguments; static trait calls, resolved impl calls, dynamic trait vtables,
  and machine-generic bound enforcement flow through canonical checker, HIR, MIR,
  and codegen metadata.
- **Cancellation and resource cleanup:** `CancellationToken` is available as a
  frontend value type; cancellation observation lowers to the runtime; `defer`
  lowers through scope-exit control flow; user resource `close` operations route
  through typed drop dispatch.
- **Editor diagnostics:** HIR diagnostics surface through LSP editor diagnostics;
  editor syntax definitions recognise the newer record and actor-decorator forms.
- **`let`-field immutability enforcement (BREAKING — migration is `var`):** A
  field declared `let` is immutable; the checker now enforces it with a compile
  error that points at the fix. Fields intended for reassignment must be declared
  `var`.

### Added — runtime, mesh, and observability

- **Native mesh substrate (`Node::*`):** The runtime exposes `Node::start`,
  `Node::connect`, `Node::shutdown`, `Node::set_transport`, `Node::register`, and
  `Node::lookup`. `RemotePid<T>` names a remote actor; `LookupError`
  (`NotFound`, `WrongType`, `NodeUnreachable`, …) replaces stringly-typed lookup
  errors. A two-node cross-process integration test exercises
  register-on-A → lookup-from-B → ask round-trip end-to-end.
- **mTLS via QUIC mesh:** Inter-node traffic flows over QUIC with mutual TLS.
  Peer identity is pinned by an SPKI allowlist; anonymous inbound mesh connections
  are refused; the handshake hardens against downgrade, version-mismatch, and
  identity-mismatch.
- **Supervisor surface — `max_heap`, restart strategies:**
  A per-actor `max_heap` cap triggers a supervised restart on
  violation rather than an OOM-killed process. Restart strategies
  (`one_for_one`, `one_for_all`, `rest_for_one`) are declared alongside supervised
  children.
- **`PartitionDetected` mesh signal:** When the local node loses connectivity to
  a peer, monitors of remote actors receive a `PartitionDetected { node, last_seen
}` notification distinct from ordinary actor-exit signals.
- **Actor `Blocked` state removed:** The scheduler now models awaits and blocking
  I/O through receive-cursor state on the actor's mailbox/scope, simplifying the
  runtime and the traces it emits.
- **`CrashInfo` and `TrapInfo` at the language surface:** `#[on(crash)]` handlers
  receive structured `CrashInfo` (`reason`, `source_location`, `actor_id`,
  `restart_count`) and the underlying `TrapInfo` (trap kind, faulting instruction,
  backtrace) rather than an opaque string.
- **Profiler schema versioning + trace taxonomy v0.5:** Profiler output carries a
  `schema_version` field and emits the v0.5 concurrency-event taxonomy (`fork`,
  `join`, `cancel`, `ask`, `reply`, `partition`, `restart`, `upgrade`). Older
  trace consumers receive a typed mismatch error rather than silent drift.
- **`path` and `glob` runtime surface:** `hew_glob` expands POSIX glob patterns
  and returns an owned `HewGlobResult`; `hew_glob_count`, `hew_glob_get`, and
  `hew_glob_free` complete the surface. Filesystem metadata helpers live in the
  same `path` module. On Windows, glob expansion records unsupported rather than
  silently failing.
- **Typed runtime-call descriptors:** Runtime calls are now described by typed
  descriptor structs passed through the compilation pipeline, replacing the
  untyped shim dispatch used in earlier releases.
- **Single-owner timer free protocol:** The periodic-timer runtime was rewritten
  to a single-owner model, verified clean under AddressSanitizer; the deferred-
  free threads spawned during restart are now joined on supervisor teardown.

### Added — sandbox runtime parity

- **Canonical-frontend bytecode emission:** The sandbox bytecode emitter goes
  through the canonical typed-IR frontend; bytecode from the sandbox path and the
  native LLVM path share lowering through MIR.
- **Control-flow lowering parity:** `match`, `if`/`else`, `while`, `for`,
  `?`-propagation, `scope`/`fork`, and `gen`-block lowering share control-flow
  shape between native and sandbox targets.
- **`make sandbox-parity` harness:** Runs every parity fixture through both
  backends, diffs observable outputs, and fails closed on divergence. The
  accepted-divergence catalog lives at
  [`docs/sandbox-vm-divergences.md`](https://github.com/hew-lang/hew/blob/v0.5.0/docs/sandbox-vm-divergences.md).

### Added — wire format doctrine

- **CDDL + CBOR for inter-process messaging:** The runtime actor envelope is a
  CBOR `wire-frame` keyed by small integers, schema fixed at
  `hew-runtime/schemas/envelope.cddl`. Fields: `version`, `frame_type`,
  `target_actor_id`, `source_actor_id`, `msg_type`, `payload`, `request_id`,
  `source_node_id`. Decoders must reject unknown `version` values with
  `UnknownVersion`; best-effort parsing of an unrecognised version is forbidden.
- **User-facing encoding under `std::encoding::*`:** Programs reading or writing
  JSON, CBOR, or other formats use the stdlib encoding modules; the runtime
  envelope is not a user-extension surface.
- **Wire-format anti-doctrine:** The full rationale for what is out of scope is
  in
  [`docs/specs/HEW-WIRE-FORMAT-DOCTRINE.md`](docs/specs/HEW-WIRE-FORMAT-DOCTRINE.md).

### Added — developer trust

- **Test suite ratchets in CI and preflight:** `make test-hew-ratchet` and
  `make test-stdlib-ratchet` compare failing tests against a tracked set and fail
  closed if any new failures appear. Both ratchet snapshots are empty for this
  release: 745/745 `.hew` suite tests pass, stdlib type-check 71/71.
- **Per-crate lane test tier (`test-lane`):** A narrower nextest profile
  (`profile.lane`) covers in-process tests only and excludes the subprocess-
  spawning exec/e2e/oracle corpus, enabling fast per-crate iteration without
  paying the full suite.
- **WASM-LSP analyser fixture coverage:** Thirty new v0.5-substrate fixtures
  cover the WASM-hosted language-server analyser: hover, goto-definition,
  find-references, signature help, and diagnostics. The browser-LSP compile path
  (parse → check → diagnostic emission) is covered alongside.
- **Editor grammar keyword updates:** Sublime, Emacs, and Nano syntax bundles
  updated for the v0.5 keyword set (`actor`, `scope`, `fork`, `gen`, `#[on(...)]`,
  `record`, `isize`, `usize`, and the removed-keyword diagnostics).

### Changed

- **`let`-field mutability is now a compile error:** A `let` field assigned after
  declaration fails with a checker diagnostic pointing at the fix. The migration
  is `let` → `var` on any field you intend to reassign. (See also: Breaking.)
- **Collection dispatch authority:** Collection methods moved from legacy
  dual-dispatch shims to resolved-call, layout-witness, and declarative FFI
  descriptors; legacy untyped `HashMap` / `HashSet` and primitive Vec families
  are retired behind the new layout-managed path.
- **String ownership model:** Runtime `String` is now copy-on-write and
  refcounted, with header-aware C-string allocation and container ingress rules
  that distinguish move ownership from copy-in semantics.
- **Actor message ownership:** Actor send and receive paths carry an alias-mode
  discriminant and support shareable-value borrowing with retain-on-escape,
  replacing implicit ownership assumptions with explicit single-release envelope
  behaviour.
- **Machine transition resource lifetimes:** Machine state changes release
  `@resource`-typed payload fields when leaving a state or taking a `reenter`
  transition. Plain self-transitions without `reenter` keep payloads live.
- **State-field overwrite releases:** When an actor or machine overwrites a state
  field that owns heap memory — a collection, record, enum payload, `bytes`, or
  `string` value — the prior contents are now released. Local `HashMap` and
  `HashSet` handles are dropped at scope exit; heap-owning `Option` bindings drop
  correctly across loop back-edges; per-frame byte buffers release on stream
  receive loops.
- **Lambda-actor handles accept `.send()`:** Both `handle(msg)` (bare call) and
  `handle.send(msg)` are accepted; actors and channels share a uniform method
  surface. The prior `E_LAMBDA_NO_SEND_METHOD` restriction is lifted.
- **WASM and target gates:** Unsupported coroutine, blocking receive, scope,
  memory intrinsic, and sandbox-profile paths now fail closed at the frontend or
  lowering boundary instead of depending on backend behaviour.
- **Legacy runtime substrate:** Deprecated `HewScope` infrastructure and obsolete
  MLIR-era scripts removed; scope and task behaviour routes through the current
  actor/task substrate.

### Fixed

- **Fail-closed compiler boundaries:** The checker, HIR, MIR, and codegen front
  reject ambiguous module resolution, unsupported collection layouts, missing
  type layouts, unresolved named-type readiness, and stale lowering shapes
  instead of silently continuing with partial metadata.
- **Recursive value types:** Recursive value-type definitions are rejected during
  checking, preventing invalid self-contained layouts from reaching lowering or
  runtime code.
- **Runtime memory safety:** Actor state clone/drop wiring, scheduler teardown,
  lambda-actor drop, task-scope cancellation cleanup, layout `HashSet` clone/drop,
  actor-state offsets, C-string allocation, and string-container ownership now use
  correct lifetime and allocator discipline. All findings held to AddressSanitizer-
  clean as a hard bar.
- **Actor and mesh ABI correctness:** Remote actor `tell`, link/monitor,
  supervisor stop, shareable-value send and receive, mailbox envelopes,
  `Node::register`, typed `Node::lookup`, and mesh errors route through typed
  runtime ABIs with fail-closed envelope modes.
- **Wire-format hardening:** CBOR envelope frames conform to the schema; unknown
  ask-rejection reason bytes are rejected; mailbox payload classes and cross-node
  envelope fields are pinned at the ABI boundary.
- **Builtin and imported call resolution:** Bare builtin enum constructors,
  builtin `None`, imported public impl methods, imported free-function helpers,
  where-clause associated bindings, and same-module helper calls resolve through
  checker-authoritative metadata.
- **Trait-object and composite lowering:** Trait-object drops, dynamic vtable
  calls, borrow and trait-object type-parameter substitution, enum-payload
  clone/drop/eq synthesis, composite cancel-exit returns, and unreachable-
  predecessor initialisation checks preserve correct value semantics.
- **CLI and editor feedback:** `hew check` runs through the HIR, MIR, and
  codegen-front gates and renders MIR diagnostics. LSP diagnostics use the
  accepted v0.5 surface rather than stale parser-only assumptions.
- **Build and platform reliability:** Native macOS objects carry the correct
  deployment target; sanitizer and WASI lanes gate on available runners; fuzz
  smoke propagates target crash exit codes; the WASM channel-full path reports a
  typed last-error instead of panicking.
- **Cross-module monomorphisation:** Imported actor spawns, impl methods, and
  generic types from other modules monomorphise correctly; module-scoped span keys
  eliminate the cross-module fact collisions that made large programs fragile in
  prior releases.
- **Supervision teardown ordering:** Supervisor teardown joins the threads it is
  responsible for, including deferred-free threads spawned during restart, so
  shutdown is orderly rather than racing the actor sweep.

### Removed (breaking)

- **`int` / `uint` type aliases.** Use explicit-width types: `i64` / `u64` for
  fixed 64-bit integers. The compiler emits a diagnostic with the correct
  suggestion when these removed names appear in type annotations.
- **`pure fn` modifier.** `pure fn` now fails during parsing; ordinary `fn`
  declarations are unchanged.
- **Legacy CLI compile surface.** `hew compile` is the single v0.5 IR-ladder
  entry point, and `hew build` is its native-binary front end (like `go
build`). The dormant legacy run/build bodies and the old
  `compile::compile()` entry point are gone.
- **`hew-codegen` C++/MLIR subtree retired.** The C++ MLIR-based code generator,
  its generated msgpack reader, and the `hew-astgen` helper crate are deleted.
  `hew-codegen-rs` (LLVM via inkwell) is the sole compiler backend, linked into
  the `hew` binary as a normal Cargo dependency. The CMake/Ninja/build-script
  path and C++ codegen sanitizer path are gone.
- **`scope |s| { s.launch / s.spawn / s.cancel }`.** The binding form exposing a
  scope handle `s` with imperative launch/spawn/cancel methods no longer parses.
  Migrate to `scope { ... }` with `fork { call(); }` children inside.
- **`<-` send operator.** The parser emits `E_OPERATOR_REMOVED` on adjacent `<`
  and `-` in expression position. Use `handle.send(msg)` or call-syntax
  `handle(msg)`.
- **`spawn (params) => body` lambda-actor syntax.** The parser emits
  `E_SPAWN_LAMBDA_SYNTAX_REMOVED` with a fixit note. Use `actor |params| { body
}` instead.
- **`terminate { }` block.** Migrate cleanup logic to
  `#[on(stop)] fn <name>() { ... }` inside the actor body.
- **`=~` and `!~` regex operators.** Use `p.is_match(s)` for a boolean match
  result or `p.matches(s)` to iterate over all matches.
- **`fs.read_line` compatibility alias.** Callers must use `io.read_line()`
  directly.
- **`ActorStream<Y>` type alias.** Use `Stream<Y>` instead.
- **`legacy-wire-msgpack` Cargo feature.** The `hew-serialize` crate no longer
  exposes the feature flag or the `serialize_wire_decl_legacy` function. Migrate
  to the standard wire serializer.
- **`hew_file_last_error` C ABI export.** The errno value is surfaced through
  the standard `LAST_ERRNO` path.
- **`hew_duplex_new` C ABI export.** The self-loopback duplex without a peer is
  gone. Use `hew_duplex_pair` to create a matched bidirectional pair.

### Known WASM behavioural gaps

- **Reply-channel state is process-global on WASM:** cooperative scheduling on
  WASM still routes ask reply-channel state through process-global storage, so
  concurrent ask races can diverge from native per-execution-context behaviour.
- **`#[on(stop)]` observability is narrower on WASM:** the WASM terminate path
  runs without the native signal-recovery and lifecycle-tracing path, so stop-hook
  semantics hold but lifecycle tracing is omitted.

## [0.4.0] - 2026-05-03

See [migration guide](docs/migrations/v0.4.0.md) for upgrade steps.

### Changed

- **`hew-wasm` empty-result encoding (BREAKING for browser consumers):** WASM
  exports that returned an empty string `""` to indicate "no result" now return
  `"null"` (optional scalar exports — `hover`, `goto_definition`,
  `find_references`, `prepare_rename`, `signature_help`) or `"[]"` (collection
  exports — `rename`, `inlay_hints`). Browser/editor integrations that special-
  cased `result === ""` must update to handle the canonical JSON literals
  (#1506).
- **Explicit HTTP/regex handle teardown:** `http.Server` and `regex.Pattern`
  no longer auto-release on scope exit. Callers must invoke `close()` /
  `free()` explicitly before those values go out of scope to avoid leaks
  (#1314).
- **Explicit HTTP request and JSON value teardown:** `http.Request` and
  `json.Value` no longer auto-release on scope exit. Callers must invoke
  `free()` explicitly before those values go out of scope. This mirrors
  the `Server`/`Pattern` migration and decouples handle release from the
  codegen drop-slot null-after-move path (#1500).
- **`std/encoding/compress` decompression functions require `max_output_len`:**
  `gzip_decompress`, `deflate_decompress`, and `zlib_decompress` each gained a
  required second argument `max_output_len: int`. Old shape:
  `gzip_decompress(data: bytes) -> bytes`. New shape:
  `gzip_decompress(data: bytes, max_output_len: int) -> bytes`. Migration: add
  a `max_output_len` argument at every call site; callers without a tighter
  bound should pass `64 * 1024 * 1024` (64 MiB). The function fails closed when
  the decompressed output would exceed the limit (#1471).
- **`http_client` string helpers return `Option<String>`:** `request_string`,
  `get_string`, and `post_string` changed return type from `String` to
  `Option<String>`. Old shape: `get_string(url: String) -> String`. New shape:
  `get_string(url: String) -> Option<String>`. Migration: pattern-match on the
  result — `None` is returned on transport failure (mirrors how other fallible
  HTTP operations return) (#1030).
- **stdlib public API uses `int` uniformly (i32/i64 removed from public
  surfaces):** All public function signatures across `std/**/*.hew` now use
  `int` instead of `i32` or `i64`. Affected modules include `channel`,
  `encoding/json`, `encoding/toml`, `encoding/yaml`, `encoding/csv`,
  `encoding/xml`, `encoding/protobuf`, `encoding/msgpack`, `encoding/wire`,
  `fs`, `net/http`, `net/http_client`, `net/smtp`, `net/tls`, `net/websocket`,
  `net/ipnet`, `net/quic`, `net/net`, `path`, `semaphore`, `text/semver`, and
  `time/cron`. Migration: update bindings and variable declarations that
  previously used `i32` or `i64` to use `int`. The full invariant and
  exemption rules are documented in `docs/stdlib-style-contract.md` (#1218).

### Added

- **LSP document formatting:** `textDocument/formatting` is now implemented in
  the language server, delegating to `hew_parser::fmt`. Editors that send
  formatting requests receive correctly formatted source without needing a
  separate `hew fmt` invocation (#1614).
- **LSP stdlib navigation:** goto-definition and find-references now resolve
  symbols from the standard library across file boundaries, including cross-file
  find-references and stdlib goto-definition (#1616).
- **Trait method dispatch on primitives:** trait methods can now be called on
  primitive and builtin-generic receivers (e.g., `int`, `String`, `Vec<T>`),
  enabling user-defined extension traits over stdlib types (#1596).
- **Per-call network deadlines:** DNS lookup, TCP connect, QUIC connections, and
  WebSocket I/O now accept an optional deadline argument. Calls that exceed the
  deadline fail closed rather than blocking indefinitely (#1557).
- **Structured parse diagnostics:** `ParseDiagnosticKind` discriminant is now
  available in WASM and LSP code-action routing, giving tooling consumers a
  machine-readable parse error classification (#1583, #1592).
- **HTTP + JSON demo example:** `examples/http_json_demo.hew` demonstrates a
  complete HTTP server that parses JSON request bodies and responds with JSON,
  using the v0.4.0 explicit teardown pattern (#1618).
- **LSP transitive goto-definition:** `find_cross_file_definition` now follows
  one import hop with a cycle guard, so goto-definition works through re-export
  and glob chains (#1073).
- **Module search-path documentation:** `HEWPATH`, `HEW_STD`, the four-step
  resolution order, and the `hew.toml` non-role are documented across the
  user-facing module discovery docs (#1074).
- **Eval WASM + `--json` ok-path coverage:** integration coverage now exercises
  `hew eval --json --target wasm32-wasi` on the success path, and the WASM
  capability matrix documents the non-interactive eval contract (#1075).
- **stdlib URL percent-encoding proof surface:** `url.encode`, `url.decode`,
  and `url.encode_query` are now confirmed end-to-end on native and WASM, and
  `hew-runtime` exports bounded `hew_bytes_to_string` support so `url.decode`
  works correctly under `wasm32-wasip1` (#1077).

### Fixed

- **JIT inprocess SIGSEGV:** the inprocess JIT mode (`--jit`) no longer
  crashes on programs that use the search-generator pattern. Root causes were a
  missing runtime-symbol export and a use-after-free in the search-generator
  lambda capture (#1613).
- **LSP stdlib navigation:** stdlib symbols now resolve correctly in
  goto-definition and find-references responses — previously these returned
  empty results for cross-file stdlib lookups (#1616, see also Added above).
- **Cross-module enum variant construction:** enum variants defined in one
  module can now be constructed with a payload from another module without a
  parser error (#1605).
- **Type checker `Ok(())` pattern:** the type checker now accepts `Ok(())` as a
  valid unit-payload variant pattern in match arms (#1617).
- **Formatter inline comments:** `hew fmt` preserves inline comments inside
  enum bodies, struct field lists, match arm bodies, and around `else if`
  branch headers instead of dropping them (#1535).
- **REPL piped-mode flush:** the interactive REPL now flushes stdout after each
  submission when running in piped mode, and `--jit` is forwarded correctly to
  interactive mode (#1553).
- **`hew doc` publish pipeline:** stdlib doc generation is cleaned up and a
  `make publish-docs` target wires the output to Cloudflare Pages (#1555).
- **Release binary macOS SIGABRT fix:** three function-local
  `static const std::regex` declarations in MLIR codegen triggered a libc++ ABI
  mismatch at process exit (Homebrew-compiled locale freed by the system
  allocator), aborting the release binary on every `hew run`. Removed `static`
  from those declarations so each `std::regex` is destroyed within the call
  frame (#1607).
- **`fs.try_read_bytes` binary-safety:** `try_read_bytes` now calls
  `hew_file_read_bytes` directly with proper `hew_file_last_error` handling
  instead of routing through the UTF-8 string path, so non-UTF-8 and
  NUL-containing binary files round-trip correctly (#1076).

### Documentation

- HEW-SPEC.md re-audited for v0.4.0 surface deltas (#1588).
- v0.4.0 migration guide added at `docs/migrations/v0.4.0.md` (#1590).
- Compiler-stack audit and admission finalization tests committed (#1591).
- linux-aarch64 pre-release gate added to CI (#1608).

## [0.3.0] - 2026-04-06

### Added

- **Cross-target object emission (`--emit-obj`):** `hew build --target <triple> --emit-obj`
  now emits correctly-formatted object files for arm64-apple-darwin, x86_64-unknown-linux-gnu,
  and x86_64-pc-windows-gnu without requiring a separate `-o` flag (output name defaults to
  `<stem><target-object-suffix>`). Foreign native executable linking is rejected early with a
  clear error directing users to `--emit-obj`. Verified by e2e tests that inspect object-file
  format and architecture via the `object` crate (#730, closes phase-1 of #254).
- **HTTP client surface:** `std::net::http` now includes bounded client wrapper helpers plus
  request/response header accessors for Hew programs, making it easier to build clients without
  dropping into Rust glue (#722, #747, #750).

### Fixed

- **Non-root module typechecking:** module graph bodies are now typechecked end-to-end while
  keeping local non-root types visible inside their own module, preventing imported private helper
  leaks, preserving static type methods, and restoring preregistered QUIC handle method
  enrichment (#756).
- **HTTP request typing precision:** request-building header inputs now stay aligned with the
  tuple-based header model exposed elsewhere in the HTTP surface (#758).
- **Composite generic codegen fail-closed behavior:** the remaining composite type-argument
  struct-init path now rejects unsupported inputs instead of reaching a late build-time crash
  during code generation (#769).
- **Builtin collection clone support:** `clone()` now works correctly for `Vec`, `HashMap`, and
  `HashSet`, including chained receiver expressions such as `v.clone().len()` and the missing
  `hew_hashset_clone` runtime hook (#772).
- **FreeBSD embedded codegen builds:** FreeBSD now uses the correct static LLVM/MLIR embedded
  codegen path, and the CLI fails closed when embedded codegen was explicitly requested but could
  not be configured instead of linking undefined embedded symbols (#775).
- **Release smoke portability and reliability:** the Darwin release path keeps its deployment
  target pin scoped correctly, pre-release validation no longer depends on GNU-only `mktemp`
  behavior, sanitizer OOM tests are hardened, and the QUIC remote-service smoke gate is
  stabilized (#763, #764, #771, #773).

### Changed

- **Release gating:** the pre-tag release gate is stronger, and the rust-runtime TSan lane is now
  explicitly documented as advisory until upstream toolchain support is restored (#757, #765).
- **Runtime/WASM parity proof:** closed-mailbox send behavior plus mailbox/scheduler/reply-channel
  parity are now explicitly covered in the native and wasm test matrix (#754).
- **CLI/docs truth surfaces:** the CLI/playground docs, first-run examples, and `hew fmt`/`hew
doc` guidance now match the actual user-facing behavior more closely (#720, #748, #752, #755).

### Known Limitations

- **Nightly C++ sanitizer advisory:** the nightly `Codegen C++ ASan+UBSan` lane still reports a
  retired-backend container-overflow false-positive candidate in teardown. It is tracked as #774
  and carried as an explicit advisory for v0.3.0; ordinary release builds and focused validation
  are otherwise green.

### Fixed

- **Fail-closed type metadata boundaries:** reject unresolved type-checker output holes and serializer-side explicit `-> _` survivors instead of leaking unresolved inference variables or reconstructing missing type data downstream (#838, #848, #849)
- **Trait default `-> _` resolution:** default trait methods with bodies now resolve explicit `-> _` from checker signatures and fail closed when the return type remains unresolved (#849)
- **CLI E2E bootstrap hardening:** serialize shared `hew-lib` bootstrap in the CLI test harness so concurrent integration runs do not race codegen setup (#851)
- **Codegen metadata hardening:** MLIR lowering now fails closed on missing indirect-enum scrutinee metadata and preserves bytes-stream ABI selection through tracked stream-metadata fallbacks (#852, #853)

## [0.2.2] - 2026-03-29

### Added

- **hew-observe unix socket discovery:** profiler binds to a per-user unix domain socket when `HEW_PPROF=auto`, with auto-discovery so `hew-observe` finds running programs without specifying ports (#380)
- **hew-observe CLI modes:** `--list` prints discovered profilers, `--pid N` connects to a specific process, auto-reconnects when the observed program restarts (#380)
- **WebSocket server support:** `websocket.listen(addr)` → `server.accept()` → `Conn` in std::net::websocket, with the same send/recv/close API as the client (#379)
- **Observe showcase example:** `examples/observe_showcase.hew` exercises Overview, Actors, Cluster, Messages, and Timeline tabs (#380)

### Fixed

- **Reply channel convention rewrite:** route reply channels through `HewMsgNode.reply_channel` field instead of embedding in the data buffer, eliminating SIGSEGV when actors receive messages with arguments (#380, fixes #382)
- **Duplicate trait impl generation:** track type-defining module so imported impls use the correct mangled names, preventing duplicate functions that executed as static constructors before `main()` (#386, fixes #384)
- **Vec.remove() semantics:** `v.remove(value)` is always value-based removal; the new `VecRemoveAtOp` is reserved for index-based `remove_at()` (#379)
- **hew-observe connection status:** only the metrics probe sets the connection indicator; secondary endpoint failures no longer poison it (#380)
- **Supervisor label JSON escaping:** child names containing quotes or backslashes no longer produce malformed JSON in `/api/supervisors` (#380)
- **Orphaned reply channels:** `hew_msg_node_free` sends an empty reply for undispatched ask messages so callers don't deadlock (#380)
- **Crash recovery reply handling:** scheduler sends an empty reply when an actor crashes during an ask dispatch (#380)
- **Silent analysis skips:** fix bugs where AST analysis passes silently skipped nodes (#377)
- **Diagnostic quality:** use operator symbols in error messages, correct LSP severity levels (#378)
- **Codegen type validation:** validate `convertType` results for generic types and thunk lookup (#372)
- **Runtime aliasing violation:** eliminate aliasing violation in `hew_connmgr_add` (#371)

### Changed

- **Profiler server:** replace tiny_http with hyper 1.x on a single-threaded tokio runtime, enabling unix domain socket support and cleaner shutdown (#380)
- **Pre-commit hook:** fix Bash 3.2 compatibility (macOS default) — clippy now runs on commit (#380)
- **CLI:** migrate hew to clap derive with auto-generated shell completions (#373)
- **Clippy clean:** resolve all clippy warnings across the workspace (`-D warnings` clean) (#380)
- Remove the unused export-metadata toolchain (`hew-stdlib-gen`, `hew-export-macro`, `hew-export-types`, and the `export-meta` Cargo feature) now that `hew-types` loads canonical stdlib `.hew` sources directly
- Quality consolidation: DRY deduplication, dead code removal, YAGNI cleanup (#374, #376)
- Update workspace dependencies (#375)

## [0.2.1] - 2026-03-23

### Added

- Generic `Channel<T>` for String and int types (#271)
- `Stream<T>` and `Sink<T>` monomorphization for String and bytes (#265)
- Stream bytes API exposed in stdlib (#265)
- Actor terminate cleanup blocks — run teardown logic when an actor stops (#268)
- Temporary materialization for RAII drop of unbound heap values (#274)
- `Option<T>` return from Channel `try_recv` (#272)
- 17 new test modules covering wire protocol, file I/O, timers, routing, crypto, generators, HTTP, iterators, streams, and Result/Option FFI wrappers (#295–#350)
- DateTime and JWT E2E tests (#345), JSON/YAML/TOML encoding E2E tests (#342, #343)
- C++ unit tests for codegen_capi and msgpack_reader (#291)
- 562 E2E tests (up from 451 in v0.2.0)
- Pre-release cross-platform validation script for Linux, macOS, FreeBSD, and Windows (#360–#362)

### Fixed

- **Runtime hardening (memory safety):** prevent use-after-free in actor lifecycle cleanup (#311), cache actor data before supervisor trap in crash handler (#303), drain queued values on generator free (#317), make `HewTask.state` atomic to prevent data races (#314), sync WASM `HewActor` struct with native layout (#322)
- **Runtime hardening (concurrency):** correct atomic orderings and consolidate CStr conversion (#332), eliminate lock unwraps and panics from production code (#333), use poison-recovery for blocking pool, registry, and link RwLocks (#318, #320), route supervisor restarts through mailbox to prevent budget race (#313), make actor state copy fallible on allocation failure (#326)
- **Runtime hardening (shutdown):** harden profiler shutdown and timer cancel protocol (#353), add graceful ticker shutdown to prevent timer wheel UAF (#307), prevent shutdown self-deadlock and spawn-failure stall (#309), close shutdown lifecycle and env-lock gaps (#330), shutdown profiler thread before freeing node resources (#308), shutdown sockets before dropping to prevent reader thread deadlock (#292)
- **Runtime hardening (networking):** harden Noise crypto — zeroize handshake buffers and return full keypair (#329), clean up connection on decrypt failure (#300), harden stream buffering — cap line buffer and add buffer-reuse API (#328)
- **Runtime hardening (scheduling):** propagate worker spawn failures during scheduler init (#315), treat Stopping as non-terminal in scope wait (#316), synchronise environment variable access with RwLock (#302), auto-seed MT19937 from OS entropy (#304)
- **Runtime hardening (observability):** preserve trace context in mailbox MPSC dequeue (#301), add `set_last_error` calls to FFI functions that silently return null (#335), standardise FFI string ownership on `malloc_cstring` (#324)
- **Codegen:** RAII drop system hardening with null-guard and infrastructure (#273), align actor send drop semantics with deep-copy transport (#275), path-specific drops for struct return from nested scopes (#284), handle Result return type in actor receive functions (#267), systematic RAII memory leak audit
- **Analysis:** classify function calls as FUNCTION in semantic tokens (#354), classify type annotations as TYPE in semantic tokens (#269)
- **Types:** prevent non-trivial wrappers from being treated as pass-throughs (#293), resolve channel.hew standalone type-check failures (#294), default unresolved Range type variable to i64 (#266)
- **CLI:** use cross-platform home directory resolution in adze (#351), handle `--help` flag in hew-lsp before server initialisation (#349)
- **Build:** fix static link ordering for aarch64 Linux release builds — include libstdc++ and libgcc in archive group for GNU ld circular dependency resolution (#359, #363–#369), fix macOS build detection and Make 3.81 segfault (#355), register encoding/hex and fix crypto interface location in stdlib (#338)

### Changed

- Embed MLIR/LLVM codegen into single `hew` binary — `hew-codegen` is no longer a separate executable (#261)
- Decompose `compile()` into pipeline stages (#287)
- Decompose `synthesize_inner` into focused helpers (#285)
- Simplify type checker and enrich passes (#283)
- Simplify enrich.rs tree-walkers and eliminate duplication (#286, #299)
- Decompose method dispatch and extract helpers (#282)
- Unify let/var drop registration and extract helpers (#280)
- Extract shared overflow-policy logic from mailbox send functions (#334)
- Replace LIVE_ACTORS linear scan with HashMap index (#325)
- Auto-discover E2E tests and consolidate test categories
- Strip `hew_` prefix from internal connection helpers (#331)

## [0.2.0] - 2026-03-15

### Added

- QUIC transport for inter-node messaging in the Node mesh (#152, #163)
- Happy Eyeballs (RFC 8305) TCP connector in adze package manager (#162)
- Distributed reply channels for remote `await` across nodes (#169)
- Cross-node registry gossip for `Node::lookup` (#168)
- Remote actor dispatch through the Node mesh
- Two-process QUIC mesh demo with transport cleanup
- Node API builtins wired through typechecker and MLIR codegen
- Comprehensive doc comments added to stdlib modules; improved doc renderer template and markdown rendering (#170)
- Duration as a distinct primitive type (#104)
- `hew-analysis` crate extracted; `hew-wasm` brought to feature parity with `hew-lsp` (#111)
- Stdlib gap fill: `string.split`/`lines`/`join`, filesystem directory helpers, URL encoding, HTTP response accessors (#132)
- Schema version field added to MessagePack AST boundary (#124)
- Grammar fuzzer for TextMate and tree-sitter grammars (#120)
- Centralized downstream generator and sync script for editor integrations
- Duration type design document and implementation plan

### Fixed

- Allow `await` on void receive handlers (#156, #159)
- Mark module as used when spawning `module.Actor()` (#160)
- MLIR codegen lowering for `to_float()` builtin (#158)
- Forward direct SIGTERM/SIGINT to `hew run` child process (#151)
- Emit error instead of silently defaulting `None` to `Option<i32>` (#115)
- Eliminate silent type fallbacks in codegen (#117)
- Close type-checker inference gaps found in audit (#116)
- Improve integer literal type inference and coercion (#114)
- Array literal to `Vec` coercion for enum variant elements (#112)
- Ecosystem package resolution for `--pkg-path` and lib search; module resolution and actor field access in codegen (#146)
- Suppress unused-import warnings for sub-module imports
- Replace catch-all match arms in `enrich.rs` with exhaustive variants (#122)
- Eliminate silent fallbacks in deserializer, codegen, and parser (#129)
- Convert warnings to errors and remove dead string dispatch (#126)
- Scope `zlib`/`zstd` static link and `-static-libstdc++` to Linux only
- Static-link `zlib`/`zstd`/`libstdc++` in hew-codegen; simplify distro packaging
- Strip phantom z3 dependency from hew-codegen; add multi-distro test script
- Correct release packaging — stdlib sources, static libs, and codegen static build
- Resolve all pre-existing Clippy warnings in workspace (#133)
- Remove stale `isolated`/`and`/`or` keywords from tmLanguage generator (#131)
- Refactor `convertType` validation into `convertTypeOrError` helper (#119)
- Unused import fixes (#140, #141)

### Changed

- Migrate actor examples away from sleep-based synchronization (#157)
- Homogeneous module resolution and stdlib pure-Hew migration (#128)
- Observer TUI polish — theme, clamping, and UX fixes (#130)
- Deduplicate `Ty` mapping and add FFI symbol verification (#127)
- Replace raw `is_null()` + return boilerplate with `cabi_guard!` macro (#125)
- Unify `vecElemSuffix` and `vecElemSuffixWithPtr` into a single function (#123)
- Canadian English `-our` spellings adopted across codebase (#113)
- Sync spec and grammars to v0.9.0 against implementation (#103)
- Prune superseded lessons and consolidate duplicates (#121)
- Remove stale plan docs for completed features (#110)

## [0.1.9] - 2026-03-07

### Added

- FreeBSD platform support (x86_64-freebsd compilation target)
- FreeBSD CI and release pipelines
- kqueue-based I/O poller for FreeBSD and macOS (replaces epoll on those platforms)

### Fixed

- WASM runtime: fix HewError import path
- Runtime: handle ask send failures explicitly (prevents hangs on failed sends)
- Serializer: report unsupported inferred types instead of silently dropping them
- Serializer: harden type conversion diagnostics in enrich pass

### Changed

- Refactor: consolidate Linux/FreeBSD ELF linker flags into shared path
- Refactor: extract shared `exe_suffix()` helper across CLI
- Refactor: extract shared signal recovery logic
- Refactor: remove dead `linkExecutable` from hew-codegen

## [0.1.8] - 2026-03-06

### Added

- Numeric literal type coercion: integer and float literals automatically coerce to the expected type with range validation (e.g., `var t: i32 = 4` works without explicit cast)
- Untyped const coercion: `const N: Int = 10` can be used as i32, u8, etc.
- `indirect enum` for recursive data types (expression trees, linked lists, etc.) with automatic heap allocation and RAII cleanup
- Named supervisor child access via field syntax (`sup.child_name` resolves to `supervisor_child(sup, idx)` at compile time)
- WASM platform capability documentation
- `s.spawn {}` parallel task syntax for structured concurrency
- Custom type indexing via `get()` method (`obj[key]` desugars to `obj.get(key)`)
- HashSet data structure with insert, contains, remove, len operations
- Granular visibility modifiers: `package fn` (package-visible) alongside `pub fn` (public) and bare `fn` (private)
- Bare `self` parameter in methods (no type annotation required)
- Label support on `for` loops (@label: for ...)
- Char literal support (`'a'`, `'\n'`, escape sequences)
- Associated type declarations inside `impl` blocks, including trait defaults and `Self::Alias` resolution
- `Self::Type` syntax in type position for associated type references
- Negative literal patterns in match expressions (-1, -3.14)
- `if let` conditional pattern syntax
- Array repeat syntax `[value; count]` for initializing arrays
- Struct-like enum variants with named fields (Variant { field: Type })
- Trait bound enforcement at call sites for generic functions
- Unsafe block enforcement: extern FFI calls require `unsafe { }` wrapper
- Multi-trait dyn objects: `dyn (Trait1 + Trait2)`
- Range expressions as first-class values (variable-bound ranges in for loops)
- Timeout expression codegen support (`expr | after duration`)
- Generic lambda syntax support (<T>(x: T) => expr)
- Coroutine support for aarch64 (ARM64) architecture
- String predicate methods: `.is_digit()`, `.is_alpha()`, `.is_alphanumeric()`, `.is_empty()`
- `String.lines()` method: split string on newlines (strips `\r`) returning `Vec<String>`
- `Vec<String>.join(sep)` method: join elements with separator string
- `Vec<T>.map((x) => expr)` method: transform each element, returns new `Vec<U>`
- `Vec<T>.filter((x) => expr)` method: keep elements where closure returns true, returns new `Vec<T>`
- `Vec<T>.fold(init, (acc, x) => expr)` method: reduce to a single value
- LLVM coroutine-based `gen fn` codegen: `yield` inside `while`/`for`/`loop` now works correctly (loop variables preserved across yields)
- `HashMap.keys()` method: return `Vec<K>` of all keys (type checker; codegen already existed)
- `join` is now a contextual keyword, usable as a method name in dot-call position

### Fixed

- Type checker: reject match arms using variants from wrong enum type
- Type checker: bare `return;` in non-unit functions now produces error
- Type checker: `dyn (A + B)` now unifies with `dyn (B + A)` (order-independent)
- Type checker: match statements now check exhaustiveness (missing variants warn)
- Type checker: `Self` in generic impls now resolves to full type (e.g., `Pair<T>` not bare `Pair`)
- Type checker: `dyn Trait<Args>` method dispatch now substitutes bound type args into signatures
- Type checker: lambda arity mismatch now detected (1-param lambda can't pass as `fn(int,int)->int`)
- Type checker: OR-patterns (`Some(x) | None`) now counted in exhaustiveness checks
- Type checker: guarded wildcard/identifier patterns no longer count as exhaustive (`_ if false => ...` warns)
- Parser: missing parameter type annotation now reports error instead of silent drop
- Parser: `pub(invalid)` now defaults to private instead of silently promoting to pub
- Parser: string interpolation sub-parser errors now propagated to parent
- Parser: empty struct literal `Foo {}` now parses correctly for zero-field structs
- Parser: invalid escape sequences now report error instead of silent failure
- Parser: positional args after named args now skipped instead of producing malformed AST
- Codegen: string ordering operators (`<`, `<=`, `>`, `>=`) now use lexicographic comparison instead of pointer comparison
- Codegen: `if let` statements now fully implemented (pattern matching with variable binding)
- Codegen: array repeat expressions `[val; count]` now generate Vec with runtime loop
- Codegen: struct variant patterns as last match arm now check tag (fixes UB with wrong variant)
- Codegen: `if let` bodies with `return`/`break`/`continue` now correctly guard subsequent code
- Codegen: lambda capture analysis now respects pattern-bound variables in match/for/if-let
- Codegen: `ExprIfLet` and `ExprArrayRepeat` inside lambdas now correctly tracked for capture analysis
- Codegen: `..=` inclusive range now accepts all integer widths (was only i64/index)
- Codegen: ordering operators on actor pointers now emit error instead of calling string compare (prevents UB)
- Codegen: indexed compound assignment (`v[i] += 1`) now applies the operator (was silently dropping it)
- Codegen: HashSet insert/contains/remove no longer double-evaluate argument expressions
- Codegen: Vec<bool> now uses consistent runtime suffixes (fixes data corruption)
- Codegen: tuple patterns in match expressions now destructure correctly (was silently skipped)
- Codegen: return statements now evaluate expression before dropping locals (fixes use-after-free)
- Codegen: labeled break/continue now deactivates ALL intermediate loops (fixes infinite loop with 3+ nesting)
- Codegen: labeled break/continue now drops resources in ALL intermediate scopes (fixes leaks)
- Codegen: scope binding (`scope |s| { }`) now declares variable for body access (fixes scope_spawn)
- Codegen: scope spawn now captures mutable variables via heap cells (cross-task mutation works)
- Codegen: compound assignment switches now have default case (prevents UB)
- Codegen: IfLet, ArrayRepeat, generic lambda type_params now deserialize without crash
- Codegen: TypeExpr::Infer now deserializes in C++ (was crashing with unknown variant)
- Runtime: HashMap/Vec string getters return owned copies (prevents use-after-free)
- Runtime: HashMap strdup calls now abort on NULL (prevents silent corruption on OOM)
- Runtime: `hew_string_compare` added for correct lexicographic string ordering
- Codegen: f32 values now print correctly (promoted to f64, was falling through to i32 printer)
- Codegen: f32↔f64 float coercion now handled via ExtFOp/TruncFOp (was missing)
- Codegen: nested constructor patterns like `Some((a, b))` now destructure tuple payloads
- Codegen: `char_at` index extension uses zero-extend (prevents signed misinterpretation)
- Type checker: type variables resolved before pattern matching (fixes false mismatches on generics)
- Type checker: unknown fields in struct patterns now report `UndefinedField` error with suggestions
- Codegen: for-loop over stored ranges uses ExtSIOp instead of IndexCastOp (fixes MLIR verification)
- Codegen: for-loop over stored ranges now uses continue guards and MutableTableScopeT
- Codegen: constructor pattern guards now bind PatTuple sub-patterns (e.g., `Some((a,b)) if a > 0`)
- Codegen: `loop {}` now checks returnFlag before re-entering body (fixes infinite loop on return)
- Codegen: `var` declaration with failed expression no longer leaks pendingDeclaredType into subsequent expressions
- Codegen: stream/generator/for-await loops now respect `continue` via continue guards
- Codegen: log emit now drops temporary string after hew_log_emit call (fixes leak)
- Runtime: integer overflow checks in string replace_all, string repeat, and hashmap resize (prevents UB)
- Parser: `expect()` and `parse_identifier()` no longer panic on unexpected EOF (returns error)
- Serialization: `rewrite_builtin_calls` now traverses all expression variants (InterpolatedString, PostfixTry, Await, Yield, Send, Range, Unsafe, Join, Timeout, ScopeLaunch, ScopeSpawn, Scope, SpawnLambdaActor, Match, Lambda, Spawn, StructInit, Select)
- Zero compiler warnings across entire Rust workspace
- All 333 codegen e2e tests pass (up from 321)
- Codegen: log emit double-free fixed — non-string args no longer freed twice in ownedTemps cleanup
- Codegen: labeled loop flags (activeFlags/continueFlags) now cleaned up in all 5 for-loop variants
- Codegen: `for await` stream loops now support labeled break/continue
- Codegen: or-pattern with enum unit variants now generates correct tag comparison (was always-true)
- Codegen: inclusive range `..=` now accepts all integer widths (was only i64/index)
- Codegen: range type mismatch between start and end now coerced (was silently ignored)
- Runtime: Vec strdup calls abort on NULL (OOM safety, consistent with HashMap)
- Serialization: normalization now covers Trait, TypeBodyItem::Variant, Const, TypeAlias items
- Codegen: ToStringOp now promotes f32 to f64 before calling hew_float_to_string (fixes garbled output)
- Codegen: AssertOp/AssertEqOp/AssertNeOp now handle i8, i16, and f32 types (fixes ABI mismatch)
- Codegen: VecNewOp struct layout now correct for f32 fields (was using 8-byte size instead of 4)
- Codegen: lambda capture analysis now covers Spawn, SpawnLambdaActor, Scope, ScopeLaunch, ScopeSpawn, Select, Join, Range, Timeout, Yield, Unsafe expressions
- Codegen: Vec<bool>/Vec<i8>/Vec<i16> inline push/get/set now use correct i32 element stride (fixes memory corruption)
- Codegen: SleepOp saturates i64→i32 truncation at INT32_MAX (prevents silent wrap)
- Codegen: Vec<f32> now uses \_f64 runtime path with f32↔f64 promotion/truncation (fixes crash)
- Codegen: VecPop now handles f32 and narrow int return type conversion
- Codegen: Vec push/get/set/pop fallback paths now promote/truncate for f32 and narrow ints
- Codegen: trait object default value uses null pointer for vtable (was i32(0), type violation)
- Codegen: collectFreeVarsInStmt now handles StmtMatch, StmtBreak, StmtDefer
- Runtime: string concat overflow check (checked_add before malloc)
- Runtime: string split NULL check after malloc_cstring
- Runtime: TCP framing overflow check before u32 cast
- Codegen: VecRemoveOp now promotes i1/i8/i16 to i32 and f32 to f64 (fixes type mismatch in runtime calls)
- Codegen: HashMapInsertOp now promotes f32 to f64 and i1/i8/i16 to i32 (fixes silent miscompile for narrow types)
- Codegen: HashMapGetOp now declares correct return type and narrows result (i32→i1/i8/i16, f64→f32)
- Codegen: PrintOp now emits error for unhandled types instead of silent i32 fallback
- Runtime: added hew_vec_remove_f64 for Vec<f64>/Vec<f32> remove-by-value
- Codegen: return inside loop body now sets continueFlag (prevents side effects after return in same iteration)
- Codegen: labeled break across 3+ nesting levels now sets continue flags for ALL intermediate loops
- Codegen: AssertEqOp/AssertNeOp fallthrough replaced with explicit i64/index check + error for unknown types
- Codegen: unhandled match pattern now emits error instead of silent skip with warning
- Runtime: Vec append overflow check (checked_add before ensure_cap)
- Codegen: HashMap.get() now returns Option<T> at MLIR level (fixes let-binding + match pattern)
- Codegen: non-exhaustive match now traps at runtime instead of silently returning zero
- Type checker: non-exhaustive match warning now covers all types (int, float, string), not just enums
- Runtime: Vec push functions use checked_add for overflow protection
- Runtime: Vec append validates elem_size/elem_kind match before memcpy
- Runtime: added hew_vec_set_ptr and hew_vec_pop_ptr for pointer-type vectors
- All 335 codegen e2e tests pass (up from 321)
- Type checker: implicit integer narrowing (e.g., i64→i32) now rejected; only widening allowed
- Type checker: Vec/HashMap/HashSet/String method indices and lengths use int (i64) instead of i32
- Type checker: array/index expressions check index against int (i64) instead of i32
- Codegen: StmtReturn now included in stmtMightContainBreakOrContinue guard (fixes incorrect SCF yield)
- Codegen: LitChar uses char32_t for full Unicode codepoint preservation
- Codegen: msgpack char deserializer decodes multi-byte UTF-8 sequences
- Codegen: var reassignment now drops old owned value (prevents memory leak for String/Vec/HashMap)
- Codegen: function argument coercion now passes isUnsigned flag (u32→u64 uses extui not extsi)
- Codegen: `generateLiteral()` now emits literals at correct MLIR width from resolved type (was always i64/f64)
- All 338 codegen e2e tests pass (100%, up from 263/335 = 79%)

### Changed

- **BREAKING**: Collection indices and lengths are now `int` (i64) instead of `i32`
- Test files updated: 80+ test files changed from i32 to int for function signatures and variables

- Function call results can be silently discarded — no more `let _ =` required
- Parser: deduplicated function modifier handling (extracted `parse_fn_with_modifiers`)
- Improved WASM target error messages for unsupported concurrency operations
- **Breaking**: `HashMap.get(key)` now returns `Option<T>` instead of raw `T` — use `match` to unwrap

## v0.1.5 — 2026-02-28

### Added

- 112 algorithm and data structure examples (sorting, searching, graphs, trees, heaps, etc.)
- 57 Go-comparison benchmarks with ops/sec measurements
- Inline Vec get/set/len/push for primitive types (2–5× speedup on native)
- Inline string `char_at` (direct GEP+load with bounds check)
- While-loop invariant hoisting (pre-evaluates loop-invariant conditions)
- Inline Vec push fast path (store+len-increment when capacity allows)
- `<-` send operator now works correctly in codegen

### Fixed

- Break stack desync in `for..in` Vec/HashMap loops (loopBreakValueStack push/pop)
- `hew_actor_free` manifest ABI mismatch (void → i32)
- Vec `<String>` double-free (exclude VecGetOp/HashMapGetOp from temporary drop)
- HashMap.get() match wraps raw value in Option for Some/None patterns
- WASM32 inline lowering: skip on non-64-bit targets (struct layout mismatch)
- Windows `libc::write` type mismatch in string abort handler
- Silent codegen fallbacks replaced with warnings/errors
- Parser silent token skips replaced with error messages

### Changed

- Converted all counting `while` loops to idiomatic `for i in 0..N` range syntax
- Code audit: 25 Mutex poison-recovery fixes, 5 unsafe UTF-8 fixes, ~70 Clippy warnings
- Parser deduplication: extracted `contextual_keyword_name()` and `collect_doc_comments_with_prefix()`

## v0.1.4 — 2026-02-26

### Fixed

- Eliminate false 'function is never called' warnings
- Properly static-link MLIR/LLVM in hew-codegen release builds
- Resolve all codegen test failures and WASM build warnings
- Windows test compatibility and end-to-end build pipeline

### Changed

- Simplify over-engineering: parser, runtime, std libraries

## v0.1.3 — 2026-02-25

### Fixed

- Resolve all codegen test failures and WASM build warnings

### Changed

- Bump version to 0.1.3

## v0.1.2 — 2026-02-24

### Added

- Windows x86_64 build support (#13)
- Distributed actors v2: bridge, transport synchronization, cluster membership (#14)
- Distributed observer HTTP API endpoints
- Distributed TUI: Cluster, Messages, and Timeline tabs

### Fixed

- Runtime: actor sync hardening, free wait
- Runtime: transport connection slot synchronization
- Runtime: close transport before dropping connection actor
- Runtime: supervisor delayed restart safety
- Runtime: pool lifecycle and mailbox sys backlog
- Runtime: hew_node start cleanup and actor ID encoding
- Wire varint validation
- Cluster membership message handling hardening
- Allowlist strict mode and zeroize key copies
- Bridge.rs post-rebase build errors

## v0.1.1 — 2026-02-23

### Fixed

- Release packaging: adze completions, RPM spec, Docker image, macOS signing
- macOS notarization: switch from Apple ID to App Store Connect API keys
- Non-Linux builds: continue-on-error for cross-platform CI
- Secret checks: use job-level env vars for signing conditions

## v0.1.0 — 2026-02-22

**Hew** is a statically-typed, actor-oriented programming language for concurrent and distributed systems. It features Erlang-inspired supervision trees, first-class async/await, and message-passing concurrency — compiled to native code via the Rust hew-codegen-rs backend over LLVM (inkwell).

### Added

#### Language

- Full compilation pipeline: `.hew` → Rust frontend → hew-codegen-rs → LLVM → native binary
- Core language: functions, variables (`let`/`var`), control flow (`if`/`else`, `while`, `for`, `loop`), match expressions, closures/lambdas (including mutable capture), generics, traits with vtable dispatch, tuples, string interpolation (f-strings), range expressions, `defer`
- Actors: `spawn`, `send`, `receive`, `ask`/`await`, lambda actors
- Supervision trees: `supervisor` keyword with `one_for_one`, `one_for_all`, `rest_for_one` strategies
- Fault propagation: `link`, `monitor`, `unlink`, `demonitor`
- Actor priorities and mailbox policies (`block`, `drop_new`, `drop_old`, `coalesce`)
- Collections: `Vec<T>`, `HashMap<K,V>`, `bytes`
- Structured concurrency with `scope` and `launch`
- Streams: `stream.channel()` returning `(Sink, Stream)` tuples, `stream.pipe()`, `for await` loops, file-backed streams with `Result` error handling

#### Compilation Targets

- x86_64-linux
- x86_64-macos
- aarch64-macos
- wasm32-wasi (single-threaded programs only)

#### Standard Library

- **Standard:** `std::fs`, `std::log`, `std::os`, `std::net`, `std::encoding::json`, `std::text::regex`, `std::process`, `std::misc::uuid`, `std::time::datetime`, `std::net::url`, `std::path`, `std::encoding::base64`, `std::encoding::hex`, `std::crypto::crypto`, `std::encoding::compress`, `std::stream`
- **Extended:** `std::net::http`, `std::crypto::jwt`, `std::encoding::yaml`, `std::encoding::toml`, `std::encoding::csv`, `std::encoding::msgpack`
- **Ecosystem (separate repo):** `db::postgres`, `db::redis`, `db::sqlite`, `misc::glob` — see [hew-lang/ecosystem](https://github.com/hew-lang/ecosystem)

#### Tooling

- **LSP**: diagnostics, completion, hover, symbols, semantic tokens
- **VS Code extension**: syntax highlighting and language support
- **REPL**: `hew eval` for interactive expression evaluation
- **Test runner**: `hew test` for `.hew` test files
- **Doc generator**: `hew doc` for generating documentation from source
- **Package manager**: `adze` — init, install, publish, search, with single-fallback registry resilience
- **Observability**: `hew-observe` TUI for live actor inspection (connects to runtime profiler endpoint)

#### Installation

- Shell installer (`curl | bash`)
- Homebrew
- Docker
- Debian, RPM, Arch, Alpine, and Nix packages
- Shell completions for bash, zsh, and fish

#### Developer Experience

- Clear, actionable compiler error messages for common mistakes

### Known Limitations

- WASM target is single-threaded: basic actors (spawn, send, ask/await) work, but supervision trees, link/monitor, and scoped concurrency are not supported
- No incremental compilation
- `unsafe` blocks are parsed but not yet enforced (treated as regular blocks)

### Getting Started

```bash
# Install Hew
curl -fsSL https://hew.sh/install | bash

# Create and run your first program
echo 'fn main() { println("Hello from Hew!"); }' > hello.hew
hew run hello.hew

# Try the REPL
hew eval

# Start a new project
hew init my_project
```

Visit [hew.sh](https://hew.sh) for documentation and examples.
