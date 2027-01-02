# Hew Language Guide

A guide to Hew's language surface. See the
[published releases](https://github.com/hew-lang/hew/releases) for released
toolchains and [Unreleased](releases/UNRELEASED.md) for changes in development.
The [language specification](specs/HEW-SPEC-2026.md), the
[standard library specification](specs/HEW-STD-SPEC.md) and the
[cluster mesh specification](specs/HEW-DIST-SPEC.md) have the full contract.

An actor gets its own handle by writing `self`, so it can hand another actor a way to call back:

```hew,ignore
actor Worker {
    var registry: Registry;
    receive fn enrol() {
        let _ = registry.take(self); // `self` is this worker, of type `Worker`
    }
    receive fn done() {
        println("called back");
    }
}
```

## Toolchain quick-start

```
# Create a package, then work from anywhere inside it
hew new myproject
cd myproject

# Run the entry point from hew.toml, and the tests
hew run
hew test

# Check, format, build and document the package
hew check
hew fmt
hew build
hew doc

# Pass arguments to your program (the -- separator is required)
hew run -- Alice 42

# Explicit-file forms remain available for standalone sources
hew check hello.hew
hew build hello.hew
hew run hello.hew
```

`hew build`, `hew run`, and `hew check` locate the nearest `hew.toml` by
walking up from the current directory. You can also name a package directory,
as in `hew build .` or `hew build path/to/package`. The optional
`[package] main` field selects an entry point relative to the manifest and
defaults to `main.hew`. `hew check` also checks the modules that the entry
does not import. A build writes the binary into `target/debug/`, or
`target/release/` with `--release`, named after the last dotted component of
the package name. Use `-o PATH` to choose a file. Hew creates missing parent
directories.
If the package declares `[native]` code (a Rust crate, C or C++ sources, or
system libraries), Hew builds it and links it into every program that compiles
the package; see the [package manifest reference](package-manifest.md).

Every native executable records the compiler that built it, in a read-only
`.hewbuildinfo` section (`__DATA,__hewbuildinfo` on macOS, `.hewinfo` on
Windows) that linking and optimization keep. The record is the text
`HEW-BUILD-INFO: hew <version> <target triple>`, with the same version
`hew --version` prints, so `strings app | grep HEW-BUILD-INFO` shows which
compiler produced a deployed binary. WebAssembly output carries no record.

`hew build`, `hew check`, `hew run` and `hew test` first install any dependency
that `hew.toml` names and `.hew/packages` lacks. In CI, pass `--locked` to fail
instead of changing `hew.lock`, or `--offline` to fail instead of using the
network. In a workspace, `-p NAME` selects one member and `--workspace` all of
them. At its root, `hew build` and `hew check` cover every member, and `hew run`
starts the only program. See
[Local packages](package-manifest.md#local-packages) to build two packages
together. Also, `hew -C DIR <command>` runs as if started in `DIR`.

`hew doc` documents the enclosing package and writes the pages to `./doc`.
`hew clean` removes build outputs and caches for the enclosing package or,
at a workspace root, for all members. Use `hew clean path/to/package --dry-run`
to preview which files Hew would remove. `hew doctor` checks
that the machine has what building and debugging need.

Hew keeps the programs that `hew run`, `hew build` and `hew test` make, so
running, building or testing an unchanged program again starts at once and
prints the same warnings. A change to a source, a package, an option, the
environment, the compiler, the runtime or the linker builds it again. After an
edit, `hew test` compiles only the test files that use what changed, and still
runs every test. Hew also keeps the machine code of a large program in parts,
and after an edit makes only the parts that changed again. Hew always builds
WebAssembly modules, programs with `[native]` code, programs built with `-g`,
`--link-lib` or `--emit-llvm`, and tests run with `--coverage` or `--doc`.

Both are in `~/.cache/hew` (`$XDG_CACHE_HOME/hew` if that is set),
`~/Library/Caches/hew` on macOS, or `%LOCALAPPDATA%\hew` on Windows, and Hew
removes the ones used least recently when they take more than about 1 GiB. Set
`HEW_CACHE` to another folder, or to `off` to keep none.
`hew clean --cache --dry-run` shows where they are and how much space they
take, and `hew clean --cache` removes them.

`hew` exits with 0 on success, 1 when the program, its tests or its package are
at fault, 2 when the command line is, 3 for something the compiler does not
support yet, 4 for a compiler bug, and 5 when the machine, the network or
credentials are at fault. `hew run` passes on the program's own status. With
`--format json`, or `HEW_FORMAT=json` for a whole session, a command that fails
without diagnostics prints one object with a `code`, `message`, `help` and
`exit_code`.

The `--` separator is mandatory when passing program arguments — everything before `--` is parsed as `hew run` options, and everything after is forwarded to your program as `os.args()`. Without `--`, unrecognised flags produce a usage error.

**Working inside the Hew source checkout?** A compiler built from a checkout
uses that checkout's `std/` as its shipped std. Set `HEW_STD` to select any
other standard library; a `std/` beside the source or in the current directory
is never used. See
[Module search paths & stdlib discovery](../README.md#module-search-paths--stdlib-discovery)
for the documented resolver precedence.

## Edit a running program

`hew live` runs a program and replaces its code each time you save. Start the
[live counter](../examples/live_counter.hew), a small web server with one actor
that counts visits:

```sh
hew live examples/live_counter.hew
# open http://127.0.0.1:8080
```

Reload the page a few times, change the text in `page`, save, and reload again.
The new text appears and the count carries on, because the actor that holds it
never stopped. `hew live` reports each change:

```text
hew live: applied page in 0.63 s; 1 running actor kept its state.
```

Code that is already running finishes as it was. Each message an actor takes
next, and each function called next, runs the new version. Closures and lambda
actors that already exist keep the code they were made with.

- **An edit that does not compile** changes nothing. The errors are printed and
  the program keeps running its last version.
- **An edit that changes an actor's fields, or the message or reply of a
  handler,** does not fit the actors that are running. `hew live` says so, and
  the program keeps running its last version until you type `r` and press Enter.
  A restart begins again from `main`, with fresh state. `hew live --restart`
  does this without asking.
- **An edit that changes how a type is copied or released,** such as adding or
  removing its `close` or its `Clone`, does not fit actors that hold values of
  that type. Changing what an existing `close` or `clone` does applies at once.
- **An edit that changes how a map or set finds its keys** also needs a
  restart: adding, removing or editing the `hash` or `eq` of a type used as a
  key, or a function either of them calls. A key stays where the earlier code
  put it, so the new code would not find it.
- **An edit to a package's C, C++ or Rust code** also needs a restart.
- **An edit to `main`,** to a supervisor or to an actor's initial values takes
  effect at the next restart, because that code has already run. A loop that is
  already running keeps its earlier code too. `hew live` names both when it
  applies the rest of an edit.

A file read by `include_str!` or `embed!` and the inputs of a source generator
count as part of the program, so saving one of them applies it.

New functions, actors and handlers can be added at any time. If the program
crashes or ends, the next save runs it again. An actor that crashed without a
supervisor stays gone while the program runs, so `hew live` names it with the
next edit it applies and offers a restart. A supervised actor comes back by
itself, running the new code.

Policy is a good first thing to change in a running service. In the
[live policy example](../examples/live_policy.hew), an
[interceptor](#interceptors) limits how often each client may order from a shop.
Raise a limit or refuse orders altogether, save, and the next request follows the
new rule while the stock stays as it is.

`hew live` works on Linux with glibc, FreeBSD and macOS. Elsewhere,
`hew run --watch` restarts the program on every save.

## Core idioms

- Primitive types are lowercase: `i64`, `string`, `f64`, `bool`, `char` — never `Int`, `String`, `Float`.
- Integer literals default to `i64`, float literals to `f64`. Contextual types select the integer range, including the full `u64` range; there is no bigint source type.
- Interpolate `Display` values with `f"x={x}"`. Use explicit formatting methods for structural debug output.
- Convert numbers with `as`: `x as i64`, `pi as i32`. It is the only conversion mechanism.
- Arithmetic on two signed integers or two unsigned integers uses the wider width. To choose a different width, cast an operand before the operation.
- **`var` for mutable bindings, `let` for immutable.** Hew does not have `let mut` — use `var` whenever you need to reassign a name, assign through a place (`p.x`, `v[0]`, `m["k"]`, `t.0`), or call a method that mutates its receiver. Collections are values, so `var v: Vec<i64> = Vec.new(); v.push(1)` is the mutating form and `let v` refuses it. Handles are the exception by category, not by syntax: `let d = deque.new(); d.push_back(1)` is fine because `d` names a resource rather than holding a value.
- Dispatch with `match`, not if/else chains — `match` on a closed enum enforces exhaustiveness.
- Iterate counts with `for i in 0..n` (exclusive) or `0..=n` (inclusive); the binding must be a named identifier.
- Read collection elements with `v[i]` (returns `T`, traps on out-of-bounds) or `.get(i)` (returns `Option<T>`, never traps) — both universal across element types.
- `Vec<string>` supports `v[i]` (returns a fresh owned `string`; the Vec stays usable), `.get(i)`, range-slices, and for-in. Both accessors work for `Vec<enum>` too.
- Build maps/sets with `Type.new()` + `.insert()`; bind with `var`, since `.insert()` mutates the receiver.
- Use `.get` for optional collection reads and `match`, `??`, `?` or expression-local `handle` as appropriate. Use `expect(reason)` for a deliberate invariant assertion.
- Semicolons end bodyless declaration members and statements. Members with their own `{ }` body end at `}`. Commas separate values and list elements; newlines are whitespace.
- Declare records with `type Name { field: T; }` and enums with `enum Choice { First; Second; }`. Actor fields start with `let` or `var`.
- Inside an actor body, `self` as a value is its handle, of type `Self`, which is the actor itself; `self.field` accesses state, and bare field names also work. `this` is not a keyword.
- Every actor call waits for completion, including a void handler. Use `mailbox(target)` for submission-only delivery; handle its outcome.
- Ask (request-reply) is `ref.method(arg)` and returns `Result<R, ActorError<E>>` — match `Ok`/`Err`. The call waits; `fork` runs it concurrently.
- Sending a value into an actor delivers a logical snapshot; the sender's binding stays valid afterward — no `clone` needed to keep using it. Types that cannot be sent are rejected at compile time.
- Ordinary data has value semantics. Mutating one value does not silently mutate another; borrowing and consuming uses are checked, including collection-element loans.
- Last expression of a block (no trailing semicolon) is its value; a trailing `;` makes it unit.
- `Option`, `Result`, strings and iterators have their methods without an import. Do not import `std.option`/`std.result`.
- Negate a bool with `!`: `!x` is `true` when `x` is `false`.
- `break` and `continue` work in both `loop {}` and `while` loops.
- Iterate all HashMap keys with `.keys()` → `Vec<K>`; all values with `.values()` → `Vec<V>`.
- Coming from Rust/Go/TS: there is no `struct` keyword — `type` declares both plain data records and generic containers, so one keyword covers what Rust splits into `struct`/`enum` shapes. Writing `struct` is a parse error with a `write \`type Name { ... }\`` hint.

## Process input and handle failures

[Order totals](../examples/order_totals.hew) reads a JSON file, validates each
item and prints totals in integer cents. Save this as `order.json`.

```json
{"items":[{"units":2,"unit_cents":1250},{"units":3,"unit_cents":499}]}
```

```sh
hew run examples/order_totals.hew -- order.json
# 5 units, 3997 cents
```

`json.decode<Order>` checks the file against the order record. It reports a missing
key or a value of the wrong type with its field path, such as `.items[0].units`.
The reader adds the file name to those errors. The validator then checks that
units and prices are non-negative and uses checked arithmetic for the totals.
Resources are cleaned up even when the reader returns an error. Use `std.encoding.value`
for documents whose shape varies at run time.

Use this straight-line reader for a single file. [Order batch](../examples/order_batch.hew)
uses the same reader for several independent orders and prints in input
order. `pipeline.map` caps concurrent reads at four. Each invalid order
returns an error value, so the batch still reports valid orders and exits
with status 1 after a mixed result. The enclosing `scope within 5s` bounds
the batch and starts cancellation if the deadline passes. The scope waits
for its tasks to clean up before producing its failure. Completion order
is available when the caller can use results as soon as they arrive.
The transform takes a `consume` parameter because each job owns its input.

## Restart a failed worker

[Worker pool](../examples/supervisor_worker_pool.hew) runs two stateful actors
under `one_for_one`. It sends work to both, triggers a failure in one, and
shows the other worker's count surviving.

```sh
hew run examples/supervisor_worker_pool.hew
# after the restart: alpha 1, beta 7
```

The call that fails returns an error. `restarted(alpha)` waits for the replacement,
and the same role handle sends work to the new worker. Alpha counts one new job
from fresh state. Beta keeps the seven it had already counted.

To inspect a restart in Observe, run the
[recording showcase](../examples/observe_supervisor_showcase.hew) with
`HEW_OBSERVE=hot HEW_PPROF=127.0.0.1:6060` and pass `--wait-for-recording`.
Start a recording, then press Enter in the producer terminal to fail the worker.

## Primitives

### Type names and literal defaults

```hew
fn main() {
    let a = 42;          // i64
    let c: i32 = 7;
    let f = 3.14;        // f64
    let h: bool = true;
    let j: char = 'A';
    let k: string = "hello";
    println(f"a={a} c={c} f={f} h={h} j={j} k={k}");
}
```

Use lowercase names always. Let literals default (`i64`/`f64`); annotate only for narrower widths. `char` uses single quotes, `string` double; they are distinct types. The compiler rejects `Int`/`int`/`String`/`uint` and names the correct type in the diagnostic.

### Integer and string literal forms

```hew
fn main() {
    let hex = 0xFF;
    let bin = 0b1010;
    let oct = 0o17;
    let big = 1_000_000;
    let s: string = "a\tb \"q\"";
    println(f"hex={hex} bin={bin} oct={oct} big={big}");
    println(s);
}
```

Use `0x`/`0b`/`0o` prefixes and `_` digit separators. Escapes are C-style: `\n \t \" \' \\`.

### f-string interpolation

```hew
fn main() {
    let a = 42;
    let name = "hew";
    println(f"a={a} name={name} next={a + 1} len={name.len()}");
}
```

Prefix interpolated strings with `f`. Expressions inside braces use Display;
use an explicit Display implementation to choose the user-facing text.

Each pair of braces holds one expression, optionally followed by `:?`.
Anything else after the expression is an error, including width, alignment and
precision specifiers such as `{x:<8}` or `{f:.2}`. Format the value first, for
example with string `.pad_left` and `.pad_right`, or `fmt.to_base` from `std.fmt`.

### Structural rendering with `:?`

```hew
type Point {
    x: i64;
    label: string;
}

fn main() {
    let point = Point { x: 7, label: "west" };
    var scores: Vec<i64> = Vec.new();
    scores.push(5);
    println(f"{point:?} {scores:?} {Option.Some(3):?}");
    // Point { x: 7, label: west } [5] Some(3)
}
```

`{value:?}` renders a value from its own parts: scalars, strings, tuples,
fixed arrays, records, enums, `Vec` and `HashMap`, nested to any depth. A fixed
array renders like a `Vec`, as `[1, 2, 3]`. A type with an
`impl Display` renders through that instead at every depth, including inside
records, enum payloads and collections. A struct-like enum case preserves its
field names (`Circle { radius: 3 }`); a tuple case renders positionally
(`Square(1)`). `HashMap` uses its iteration order, and `f32` is widened to `f64`
before rendering, as in ordinary `Display`.

An `#[opaque]` handle renders as its identity, `<Name@address>`,
without disclosing its contents. Anything else -- a callable, an actor
handle, a task -- has no parts to spell, and `:?` on one is an error that
names the type.

The same holds at any depth: `:?` on a record that holds a callable or a task
is an error that names the record and the part. A generic function that
renders a type parameter this way is checked at each call: the call that
chooses such a type is the error. Supply a `Display`
implementation for the enclosing type when its public spelling should omit
such a field.

### Numeric conversion via `as`

```hew
fn main() {
    let i: i32 = 42;
    let w: i64 = i as i64;      // widening
    let f: f64 = i as f64;      // int -> float
    let pi: f64 = 3.99;
    let n: i32 = pi as i32;     // float -> int, truncates toward zero -> 3
    println(f"w={w} f={f} n={n}");
}
```

Use `as` for all defined numeric conversions: widening, narrowing, int↔float, and signed↔unsigned. Integer narrowing keeps the target width's low bits. Integer→float and float→float casts round to the target float type. Float→int casts truncate toward zero for in-range finite values and use defined saturation for every edge case:

| Source value                              | Signed result      | Unsigned result    |
| ----------------------------------------- | ------------------ | ------------------ |
| In-range finite                           | Truncated toward 0 | Truncated toward 0 |
| `+Inf` or greater than the target maximum | Target maximum     | Target maximum     |
| `-Inf` or less than the target minimum    | Target minimum     | `0`                |
| `NaN`                                     | `0`                | `0`                |

Use `.try_to_X()` when a conversion must fail instead of losing information. It returns `Option<X>` and produces `Some` only when the value round-trips through the target type exactly.

```hew
fn main() {
    let bytes: i64 = 255;
    let byte: Option<u8> = bytes.try_to_u8();       // Some(255)

    let negative: i32 = -1;
    let unsigned: Option<u32> = negative.try_to_u32(); // None

    let exact: i32 = 16777216;
    let exact_float: Option<f32> = exact.try_to_f32(); // Some(16777216.0)

    let inexact: i32 = 16777217;
    let rounded_float: Option<f32> = inexact.try_to_f32(); // None
}
```

The available methods are `.try_to_i8()`, `.try_to_i16()`, `.try_to_i32()`, `.try_to_i64()`, `.try_to_u8()`, `.try_to_u16()`, `.try_to_u32()`, `.try_to_u64()`, `.try_to_isize()`, `.try_to_usize()`, `.try_to_f32()`, and `.try_to_f64()`. They return `None` for out-of-range values, negative values converted to unsigned targets, `NaN`, infinities, nonzero fractional parts in float→integer conversions, and inexact integer→float or float→float conversions.

`char as u32` and `char as i64` extract the Unicode scalar value without loss. Casts to 8-bit or 16-bit integers are refused: use `(c as u32).try_to_u8()` for an exact optional conversion. Every integer type supports `n.try_to_char()`, which returns `None` for negative values, surrogates and values above U+10FFFF. Integer `as char` casts remain refused. Render a character with `f"{c}"`.

### Numeric widths in arithmetic

```hew
fn main() {
    let x: i32 = 1;
    let y: i64 = x as i64 + 1;   // cast the narrow operand up first
    println(f"y={y}");
}
```

When two typed integers have fixed widths and the same signedness, arithmetic
uses the wider width. To do the arithmetic at a different width, cast an
operand with `as`. If you leave a literal untyped, Hew considers all its uses.
For example, `let cell = Cell { value: 42 };` returned as `Cell<i32>` gives
the field type `i32`. An unconstrained integer defaults to `i64`, and an
unconstrained float defaults to `f64`.

```hew
fn main() {
    let k = 5;
    let wide: i64 = k;
    let narrow: i32 = k;      // k is i32 in either declaration order
    let m = 7;
    let half: f64 = m / 2;    // float division gives 3.5
    println(f"{wide} {narrow} {half}");
}
```

An immutable integer literal binding widens at a use if its entire type
fits there. Use an explicit cast for conflicting types such as `i32` and
`u32`, for mixed integer and float uses, or to widen a mutable binding.
An annotation, parameter, field or return type sets a required width. An
arithmetic or comparison operand supplies a preference. With only preferences,
the binding takes the widest peer width. For example, adding an untyped
integer to an `i64` and comparing it with an `i16` gives the binding type
`i64`.

A method call or unary operation on `k` uses its inferred width, even when
the result goes to a wider destination. Cast the result to widen it, or cast
the receiver to select a different implementation. Bitwise operations,
shifts, wrapping integer arithmetic, integer methods, range bounds and indexes
require integers. To use their result as a float, write a cast
such as `(1 << 3) as f64`.

### Explicit-intent arithmetic — `.wrapping_*` / `.checked_*` / `.saturating_*`

```hew
fn main() {
    let a: i32 = 2147483647;
    let wrapped: i32 = a.wrapping_add(1);
    println(wrapped);          // -2147483648 (wraps around)

    let checked: Option<i32> = a.checked_add(1);
    match checked {
        .Some(v) => println(v),
        .None => println("overflow"),   // overflow
    }

    let clamped: i32 = a.saturating_add(1);
    println(clamped);          // 2147483647 (clamped to i32.MAX)
}
```

The plain `+`, `-`, `*` operators **trap on overflow** — Hew's default
integer arithmetic is checked, not wrapping. Every integer type (`i8`…`i64`,
`isize`, `u8`…`u64`, `usize`) also has three `add`/`sub`/`mul` method
families for opting into a different overflow policy explicitly.
`.wrapping_add()`/`.wrapping_sub()`/`.wrapping_mul()` wrap on overflow — the
same behaviour §12.2 documents for the `&+`/`&-`/`&*` operators, spelled as a
method rather than an operator. `.checked_add()`/`.checked_sub()`/
`.checked_mul()` return `Option<T>` (`None` on overflow, `.Some(v)`
otherwise). `.saturating_add()`/`.saturating_sub()`/`.saturating_mul()` clamp
to the type's max/min instead of wrapping or trapping.

Only `add`/`sub`/`mul` are implemented today — no `div`/`rem`/shift variants
exist yet, and none of the three families apply to `f32`/`f64`. These
methods and the `&+`/`&-`/`&*` operators are the explicit-intent spellings
for wrapping (or clamping, or `Option`-returning) arithmetic; the plain
operators keep trapping by default.

## Bindings — var and let

### var for mutable, let for immutable

```hew
fn main() {
    var count = 0;
    count = count + 1;
    count += 1;
    println(count);          // 2

    var greeting = "hello";
    greeting = greeting + " world";
    println(greeting);       // hello world

    let frozen = 42;
    // frozen = 43;           // compile error: cannot assign to immutable binding
    println(frozen);         // 42
}
```

> **Coming from Rust?** Hew does not have `let mut`. Use `var` for any binding you will reassign; use `let` for everything else. Writing `let mut x = 0` is one compile error carrying the fix-it that rewrites it to `var x = 0`. `mut` stays reserved because `*mut T` uses it in foreign declarations, but it is never a binding modifier.

Use `var` when the name will be reassigned, when a field or element under it will be assigned, or when you will call a method that mutates the receiver. Collections are values, so `.push()`/`.insert()` are `var self` methods: `var v: Vec<i64> = Vec.new(); v.push(1)` is the working form and a `let` binding refuses the call. Handles are different — `let d = deque.new(); d.push_back(1)` is fine, because `d` names a resource instead of holding a value.

Compound-assign operators (`+=`, `-=`, `*=`, `/=`) are available for `var` bindings.

The `!` prefix operator negates a `bool`:

```hew
fn main() {
    let x = true;
    println(!x);               // false
    let empty = false;
    if !empty { println("not empty"); }  // not empty
}
```

`!` is the logical NOT operator. You can also use `== false` or `!= true` — all three spellings are accepted, but `!x` is the shortest form.

### var binding with a type annotation

```hew
fn main() {
    var total: i64 = 0;
    var items: Vec<string> = Vec.new();
    items.push("a");
    items.push("b");
    for s in items { total += s.len() as i64; }
    println(total);   // 2
}
```

Annotate a `var` (or `let`) binding when the type cannot be inferred from the initial value (e.g. an empty `Vec.new()`). Use `var` when you reassign a name, write through a field or index, or call a mutating method. Use `let` for a collection you only read.

## Control flow

### if/else as an expression

```hew
fn grade(n: i64) -> string {
    if n >= 90 { "A" } else if n >= 80 { "B" } else { "C" }
}
```

Use if/else as an expression to produce a value; the last expression of each block is its value. An `if` used as an expression needs an `else`, and every branch must produce the same type.

Short conditional values use the same spelling on one line: `let sign = if x < 0 { -1 } else { 1 };`. Only the selected branch runs. The formatter keeps short, comment-free expression branches compact; statements, comments and longer expressions use expanded blocks. Hew uses this expression form instead of a separate `?:` operator.

A block-like form that starts a statement — a block, `unsafe { }`, `scope`, `select`, `fork { }`, `gen { }`, `if`, `match`, a loop or `defer` — ends the statement at its closing `}`. A `.Ok(value)` on the next line is therefore the function's tail, not a method call on the block. To use such a block as an operand at the start of a statement, parenthesize it: `(unsafe { f() }) != 0`; without the parentheses the compiler reports `E_BLOCK_STATEMENT_OPERAND`. A block statement that is not the tail and has no `;` must produce `()`: a value it would drop is `E_BLOCK_STATEMENT_VALUE`, so `unsafe { f() }` followed by `- 1` on the next line fails instead of quietly returning `-1`. The branches of an `if` or `match` statement follow the same rule; write `f();` in a branch to discard what `f` returns.

### match on literals with wildcard

```hew
fn name_of(day: i64) -> string {
    match day {
        1 => "Mon",
        2 => "Tue",
        3 => "Wed",
        _ => "other",
    }
}
```

`match` returns a value. Use commas between expression arms. `_` is the catch-all final arm.

### match guards and block-bodied arms

```hew
fn classify(n: i64) -> string {
    match n {
        x if x < 0 => "negative",
        0 => "zero",
        x if x % 2 == 0 => {
            "even"
        }
        _ => "odd",
    }
}
```

Bind with a name, then add a guard as in `x if cond =>`. A block-bodied arm
may have a comma after `}`. The formatter omits it. Guards do not contribute
to exhaustiveness, so keep a `_` or unguarded fallback.

### match on enum variants binding payloads

```hew
enum Event {
    Number(i64);
    Text(string);
    Empty;
}

fn describe(e: Event) -> string {
    match e {
        .Number(n) if n > 100 => "big number",
        .Number(n) => "number",
        .Text(s) => s,
        .Empty => "empty",
    }
}
```

Variant arms bind their payload positionally. Construct values with dotted variant names (`.Number(5)`, `.Empty`). Enum variants end with semicolons.

### match exhaustiveness is enforced

```hew
enum Colour {
    Red;
    Green;
    Blue;
}
// match c { .Red => 1, .Green => 2 }  // compile error: non-exhaustive match: missing Blue
fn code(c: Colour) -> i64 {
    match c {
        .Red => 1,
        .Green => 2,
        .Blue => 3,
    }
}
```

Omit `_` when matching a closed enum so the compiler forces every variant. A missing variant is a hard error naming it. The same rule covers tuple and record scrutinees: a match that does not cover every combination of a slot's constructors, literals, wildcards and bindings is a compile error naming the missing case, never a runtime fallthrough.

Declare an enum `#[open]` when its package may add variants. Inside the
package, a match may list every known variant. Outside the package, end
the match with an unguarded `_` arm. A binding or a guarded wildcard alone
still gives `E_NON_EXHAUSTIVE_MATCH`. For nested matches, cover future
variants too, for example with `.Err(_)` after specific error patterns.

Standard library errors are open, as are `TrapKind` and `CrashKind`.
`DownReason`, `CrashAction`, `LinkPartition`, `CallOutcome` and
`ScopeFailure` are closed. For an unclassified OS error, `IoError` and
`NetError` carry a `Message` with the number and available OS description.

### Full-field record pattern

```hew
type Point {
    x: i64;
    y: i64;
}

fn sum(p: Point) -> i64 {
    match p {
        Point { x, y } => x + y,
    }
}
```

Destructure a record by naming every field, or write `Point { x, .. }` to bind the fields you name and ignore the rest. The dots are the same dots that spread a value into a literal — one idea, read on the pattern side.

### ranges in for-loops

```hew
fn main() {
    var sum = 0;
    for i in 0..5 { sum += i; }      // 0..n exclusive -> 0+1+2+3+4 = 10
    var count = 0;
    for i in 0..=3 { count += 1; }   // 0..=n inclusive -> 0,1,2,3 = 4
    println(f"sum={sum} count={count}");
}
```

`0..n` iterates 0 through n-1; `0..=n` includes n. The loop binding may be a named identifier or `_` (wildcard). Use `_` when the loop body does not need the iteration value.

Ranges are accepted as loop iterables and range selectors for indexing or
slicing; they are not standalone values that can be stored in a binding.

### for x in collection

```hew
fn main() {
    var v: Vec<i64> = Vec.new();
    v.push(10); v.push(20); v.push(30);
    var total = 0;
    for x in v { total += x; }
    println(total);   // 60
}
```

For a fixed-size array, `[value; count]` repeats the value `count` times:

```hew
fn main() {
    let zeros = [0; 4];
    println(zeros[2]); // 0
}
```

`for x in collection` binds each element value. Index Vec elements with `v[i]` (traps on out-of-bounds) or `.get(i)` (returns `Option<T>`).

### while loop

```hew
fn main() {
    var n = 27;
    var steps = 0;
    while n != 1 {
        if n % 2 == 0 { n = n / 2; } else { n = 3 * n + 1; }
        steps += 1;
    }
    println(steps);   // 111
}
```

Condition is a bare expression (no parens); body is a brace block. Compound-assign (`+=`) is available. Reach for `while` only when the loop is genuinely condition-driven — for a fixed count use `for i in 0..n` (or `(0..n).rev()` / `.step_by(k)`), which says the iteration bound up front instead of hand-rolling an init/increment.

### loop + break (statement form)

```hew
fn main() {
    var n = 0;
    loop {
        n += 1;
        if n == 5 { break; }
    }
    println(n);   // 5
}
```

`loop` is a statement, not an expression — capture results in a `var` declared before the loop, then `break`.

### break and continue in while loops

```hew
fn main() {
    var i = 0;
    while i < 10 {
        if i == 7 { break; }
        if i % 2 == 0 { i += 1; continue; }
        println(i);   // 1, 3, 5
        i += 1;
    }
}
```

`break` and `continue` work inside `while` loops, not just `loop` blocks. `break` exits the loop immediately; `continue` skips the rest of the body and re-evaluates the condition.

### if let on Option

```hew
fn main() {
    let some: Option<i64> = .Some(42);
    if let .Some(v) = some { println(v); } else { println(-1); }
}
```

Use `if let .Some(v) = opt` for a one-armed destructure; prefer `match` when you want the unwrapped-or-default as an expression result. Every pattern `match` accepts works here and in `while let`: unit variants, records, tuples, literals, or-patterns and nested patterns.

### Chained conditions

A condition joins `let` patterns and boolean tests with `&&`. Each `let` binds its names for the tests to its right and for the block; nothing it binds is visible in the `else` arm, and the condition stops at the first operand that fails.

```hew
fn main() {
    let first: Option<i64> = .Some(20);
    let second: Result<string, string> = .Ok("ready");
    if let .Some(n) = first && n > 10 && let .Ok(text) = second {
        println(f"{n}: {text}");
    } else {
        println("not ready");
    }
}
```

`||` cannot join a `let` pattern — write the alternatives as separate arms, or match on the value.

### let … else

A `let` with a refutable pattern takes an `else` block for the no-match path. The block must diverge, so the bindings are live for the rest of the enclosing block:

```hew
import std.string;

fn port(raw: Option<string>) -> Result<i64, string> {
    let .Some(text) = raw else {
        return .Err("port missing");
    };
    let .Ok(value) = (text).to_int() else {
        return .Err("port is not a number");
    };
    .Ok(value)
}
```

A refutable pattern in a plain `let` without `else` is `E_REFUTABLE_LET`; an `else` block that can fall through is `E_LET_ELSE_FALLTHROUGH`.

## Collections — Vec

### Construct, populate, measure

```hew
fn main() {
    var v: Vec<i64> = Vec.new();
    v.push(10);
    v.push(20);
    v.push(30);
    println(v.len());   // 3
    println(v[0]);      // 10
}
```

Annotate the binding type so the element type is inferred. `.len()` returns `i64`.

### v[i] — trapping element accessor

```hew
type Point {
    x: i64;
    y: i64;
}

fn main() {
    var v: Vec<Point> = Vec.new();
    v.push(Point { x: 1, y: 2 });
    v.push(Point { x: 3, y: 4 });
    let p = v[1];
    println(p.x); // 3
}
```

```hew
fn main() {
    var names: Vec<string> = Vec.new();
    names.push("ada");
    names.push("alan");
    let who = names[1];        // owned string read; names retains its element
    println(who);              // alan
    println(names[0]);         // ada — names is still usable
}
```

`v[i]` traps on an out-of-bounds index. For supported cloneable elements,
it reads an owned value without moving the element out; a concrete
`Vec<string>` read retains the string and leaves the vector usable.
Clone-free elements are borrowed instead. In a generic body with unbounded
`T`, indexing borrows at every instantiation, even when instantiated with a
cloneable type. A borrowed read cannot consume the element; use `into_iter()`
when ownership is needed. This does not promise admission for every type.

### .get(i) — safe Option accessor

```hew
fn main() {
    var v: Vec<string> = Vec.new();
    v.push("a");
    v.push("b");
    match v.get(0) {
        .Some(s) => println(s),   // a
        .None => println("oob"),
    }
}
```

`.get(i)` returns `Option<T>` for every element type, including `Vec<string>`
and `Vec<enum>`. It never traps: an out-of-bounds index yields `None`. Consume
it with `match` (or guard `i < v.len()` and index with `v[i]` when you only need
the trapping read). Use `.get(i)` whenever the index may be invalid.

### Range-slice v[a..b] returns a new Vec

```hew
fn main() {
    var v: Vec<i64> = Vec.new();
    v.push(10); v.push(20); v.push(30); v.push(40);
    let s = v[1..3];
    println(s.len());    // 2
    println(s[0]);       // 20
}
```

`v[a..b]` yields a fresh `Vec<T>` (half-open, `b` exclusive) with its own
`.len()`/`.get()`/for-in, for every element type including `Vec<string>`.
(Single elements come straight from `v[i]`; the older `v[i..i+1]` slice is no
longer required for that.)

### for-in over Vec

```hew
fn main() {
    var v: Vec<string> = Vec.new();
    v.push("alpha");
    v.push("beta");
    for s in v {
        println(s);
    }
}
```

Prefer for-in for read-only traversal of any element type, including
`Vec<enum>`. for-in iterates a snapshot taken when the loop starts, so
mutating `v` in the loop body — push, remove, reassign an index — is defined,
not undefined behaviour: the loop keeps reading its own copy and never
observes the mutation.

### Index-loop with v[i] or .get(i)

```hew
enum Colour {
    Red;
    Green;
    Blue;
}

fn main() {
    var v: Vec<Colour> = Vec.new();
    v.push(Colour.Red);
    v.push(Colour.Blue);
    let c = v[1];
    match c {
        Colour.Red => println("red"),
        Colour.Green => println("green"),
        Colour.Blue => println("blue"),
    }
}
```

When you index by a computed offset, `v[i]` returns the element and traps if the
offset is out of range; `v.get(i)` returns `Option<T>` and yields `None`
instead. Both work for every element type, enums included. Hoist `let n =
v.len()` before a `for i in 0 .. n` loop.

### Out-of-bounds and .pop()

```hew
fn main() {
    var v: Vec<i64> = Vec.new();
    v.push(1);
    v.push(2);
    let last = v.pop();   // i64 — the removed element, returned directly
    println(last);        // 2
}
```

`v[i]` and `.pop()` return `T` directly and trap on a bad index or empty vec;
`.get(i)` returns `Option<T>` and never traps. Guard with `i < v.len()` (and
check `.len()` before `.pop()`), or use `.get(i)` for the non-trapping read.

### .set(i, v) — write by index

```hew
fn main() {
    var v: Vec<i64> = Vec.new();
    v.push(10); v.push(20); v.push(30);
    v.set(1, 99);
    println(v[0]);   // 10
    println(v[1]);   // 99
    println(v[2]);   // 30
}
```

`v.set(i, value)` overwrites the element at index `i` in place. It complements `v[i]` (read) — reading uses the subscript, writing uses `.set()`. Out-of-bounds traps at runtime; guard with `i < v.len()`.

### .contains(), .clear(), .append()

```hew
fn main() {
    var v: Vec<i64> = Vec.new();
    v.push(1); v.push(2); v.push(3);
    println(v.contains(2));   // true
    println(v.contains(9));   // false

    var v2: Vec<i64> = Vec.new();
    v2.push(4); v2.push(5);
    v.append(v2);             // v is now [1, 2, 3, 4, 5]
    println(v.len());         // 5

    v.clear();                // removes all elements
    println(v.len());         // 0
}
```

`.contains(x)` returns `bool` — works for scalars, strings, and records. `.append(v2)` appends every element of `v2` to `v` in order; to build a new `Vec` instead of growing one in place, spread the sources into a literal ("Spread in literals"). `.clear()` empties the Vec without freeing it (you can push again afterward).

### Vec<Vec<T>> — nested Vecs

```hew
fn main() {
    var matrix: Vec<Vec<i64>> = Vec.new();

    var row0: Vec<i64> = Vec.new();
    row0.push(1); row0.push(2); row0.push(3);

    var row1: Vec<i64> = Vec.new();
    row1.push(4); row1.push(5); row1.push(6);

    matrix.push(row0);
    matrix.push(row1);

    println(matrix.len());            // 2
    let r = matrix[1];
    println(r[2]);                    // 6
}
```

`Vec<Vec<T>>` works for any element type, including other `Vec<T>` and `HashMap<K,V>`. Use `v[i]` to retrieve the inner Vec, then chain further operations.

## Collections — HashMap and HashSet

### Create and insert into a HashMap

```hew
fn main() {
    var m: HashMap<string, i64> = HashMap.new();
    m.insert("alice", 10);
    m.insert("bob", 20);
    println(m.len());   // 2
}
```

Use `var` — `.insert` mutates the receiver, and a mutating method needs a `var` binding. The element types may be inferred from later use; annotate when that use does not determine them. `.insert` returns unit and overwrites on duplicate key.

### Look up a key (returns Option)

```hew
fn main() {
    var m: HashMap<string, i64> = HashMap.new();
    m.insert("alice", 10);
    match m.get("alice") {
        .Some(v) => println(f"alice={v}"),
        .None => println("alice missing"),
    }
}
```

`m.get(k)` returns an optional value. For clone-free values it is a borrowed read: the map must remain live and cannot be mutated while that loan is in use. Use `.get` when absence is expected; indexing traps on a missing key.

### Membership, remove, length

```hew
fn main() {
    var m: HashMap<string, i64> = HashMap.new();
    m.insert("alice", 1);
    m.insert("bob", 2);
    let has_alice = m.contains_key("alice");   // true
    let removed = match m.remove("bob") {
        .Some(v) => f"removed bob={v}",
        .None => "bob not present",
    };
    println(f"has={has_alice} {removed} len={m.len()}");
}
```

`.contains_key(k)` returns `bool`; `.remove(k)` returns `Option<V>` — the removed value if the key was present, or `None`. Consume it with `match`. Nested string literals can appear inside interpolation expressions; bind a method result when that makes the expression easier to read. Test emptiness with `m.is_empty()`, or remove every entry at once with `m.clear()`.

### Supported HashMap value types

```hew
type User {
    name: string;
    score: i64;
}

fn main() {
    // Scalar values
    var flags: HashMap<string, bool> = HashMap.new();
    flags.insert("debug", true);
    var ratios: HashMap<string, f64> = HashMap.new();
    ratios.insert("pi", 3.14);

    // User-defined records work as values
    var users: HashMap<string, User> = HashMap.new();
    users.insert("alice", User { name: "Alice", score: 100 });

    // Vec<T> also works as a value
    var tags: HashMap<string, Vec<string>> = HashMap.new();
    var v: Vec<string> = Vec.new();
    v.push("admin");
    tags.insert("alice", v);
}
```

Keys can be any type implementing `Hash + Eq` — including `string`, `bytes`,
any integer type, `f32`/`f64`, `bool`, `char`, `timestamp`, and records or
enums whose fields are hashable and comparable. Value types include primitives,
`string`, `bytes`, user-defined records and enums, `Vec<T>`, nested maps/sets,
and handles. Note what indexing returns: `m[k]` yields the bare value `V` and
traps with `IndexOutOfBounds` when the key is absent, so use `.get(k)` — which
returns `Option<V>` — whenever the key may be missing.

### Changing a value in a HashMap

Use a `var` binding to write through an existing key. For example,
`scores["alice"] += 5` increments a score and `index["even"].push(2)` appends
to a vector. A missing key faults. Use `insert` to add a new key.

You can also write `rows["a"].count += 1` or `rows["a"].values.push(2)`
when the row owns a resource. The map moves the row out of its slot for
the write and puts it back with the resource intact. A separate read
such as `let row = rows["a"]` requires a copy. Use `get` to borrow a
row that cannot be copied, or `remove` to take ownership.

If the value type implements `Add`, `balances["a"] += delta` borrows
both operands and stores the result in the occupied slot. This works
even when the balance owns a resource. A separate map index on the
right, as in `balances["a"] += balances["b"]`, still requires a copy
of the right operand.

A write through a path such as `grid[i].push(x)` or `rows[i].vals.push(x)`
evaluates each index once, in order. Each collection along the path changes
in place if it has one owner. If a snapshot still shares that level, the
first write detaches it. The snapshot keeps its previous contents.

When the key might be missing, use `update`. It passes the existing value
to a consuming callback and returns `.Some` of the replacement. The value
type must implement `Clone` so the caller and the map can each keep the
result. If the key is missing, `update` returns `.None` without calling the
callback.

```hew
fn main() {
    var index: HashMap<string, Vec<i64>> = HashMap.new();
    index.insert("even", Vec.new());
    let changed = index.update("even", |consume list| {
        var grown = list;
        grown.push(2);
        grown
    });
    assert(changed.expect("even")[0] == 2);
}
```

If the callback faults after taking the value, the key is absent when the
caller recovers. A failure before transfer leaves the map unchanged.

For copyable values, `.get(k)` returns an independent copy. For clone-free
values it returns a borrowed read that keeps the map immutable while the
loan is live.

### Iterating a HashMap

```hew
fn main() {
    var m: HashMap<string, i64> = HashMap.new();
    m.insert("alice", 10);
    m.insert("bob", 20);
    m.insert("carol", 30);

    let ks = m.keys();         // Vec<string> — all keys
    let vs = m.values();       // Vec<i64>    — all values (same order)

    for k in ks {
        println(k);            // alice, bob, carol (order unspecified)
    }
    for v in vs {
        println(v);            // 10, 20, 30 (order matches keys())
    }
}
```

`.keys()` returns a `Vec<K>` snapshot of every key; `.values()` returns a `Vec<V>` snapshot of the corresponding values. Order is unspecified but both snapshots use the same internal order, so `keys()[i]` maps to `values()[i]`. Both return new Vecs — safe to iterate or pass to other functions.

Use `for (key, value) in m` to iterate paired entries directly, or
`m.into_iter()` to obtain a `HashMapIter<K, V>` cursor. Both retain the table
and keep a slot position. Later changes to `m` do not change that cursor.
Iteration order is unspecified. It repeats from run to run, unless a map met
keys chosen to collide: it then rearranges itself in a way nobody outside the
program can predict.

`HashMap<K, V>` implements the ordinary `IntoIterator` trait with
`Item = (K, V)` and `IntoIter = HashMapIter<K, V>`, so it also works with
generic collection consumers. Snapshot iteration requires copyable keys and
values: generic declarations express this with `K: Hash + Eq + Clone` and
`V: Clone`. `Clone` describes Hew's semantic copy operation; an ordinary
record whose fields can be copied needs no explicit `Clone` implementation.


### Create and use a HashSet

```hew
fn main() {
    var s: HashSet<i64> = HashSet.new();
    s.insert(1);
    s.insert(2);
    s.insert(2);                 // dedups
    let n = s.len();             // 2
    let has1 = s.contains(1);    // true
    let removed = s.remove(1);   // true
    println(f"n={n} has1={has1} removed={removed}");
}
```

Set membership is `.contains(x)` (note: `.contains_key` is the HashMap spelling). Inserts dedup automatically. An element type must be `Hash` and `Eq`: scalars, `string`, `bytes`, and tuples, `Vec`s, records and enums of those, `Option` and `Result` included. The same types are valid `HashMap` keys.

`s.into_iter()` returns a double-ended `HashSetIter<T>`. It retains the table
and keeps its own positions. Use `s.to_vec()` when you need a vector of all
the elements in unspecified order. Like `m.keys()` and `m.values()`, this
builds a new vector. Calling `.clear()` empties the set.

## Functions and ownership

### fn declaration with params and return type

```hew
fn add(a: i64, b: i64) -> i64 { a + b }
fn square(n: i64) -> i64 { return n * n; }
fn main() { println(add(2, 3)); println(square(5)); }   // 5, 25
```

Prefer the bare trailing expression (no semicolon) as the return value; reserve explicit `return expr;` for early exits. A trailing semicolon turns the last expression into unit.

### Named arguments

```hew
fn span(start: i64, end: i64) -> string { f"{start}..{end}" }
fn main() {
    println(span(2, 9));                 // 2..9
    println(span(end: 9, start: 2));     // 2..9
    println(span(2, end: 9));            // 2..9
}
```

Give each parameter a distinct name. A call can use those names after any
positional arguments, in any order. The arguments run left to right as
written. Supply each parameter that has no default. Closures and function
values take positional arguments only. An `impl` keeps its trait's parameter names, so renaming a
parameter is a change callers can see (HEW-SPEC-2026 §12.7).

A bare name in a call is always positional: `f(b, a)` passes `b` first, even
when the parameters are called `a` and `b`. Names bind by name only inside
braces — record literals, `spawn` and supervisor children.

### Long argument lists

```hew
type Identity {
    name: string;
    password: string;
    admin: string;
}

fn describe(identity: Identity, width: i64, verbose: bool, colour: bool) -> string {
    f"{identity.name}/{identity.admin} width={width} verbose={verbose} colour={colour}"
}

fn main() {
    let name = "relay";
    let password = "hunter2";
    let line = describe(
        Identity { name, password, admin: "ops" },
        80,
        verbose: true,
        colour: false,
    );
    println(line); // relay/ops width=80 verbose=true colour=false
}
```

When a function takes several values of the same type, name the ones a reader
could confuse: `verbose: true, colour: false` cannot be swapped silently the
way two bare `bool`s can. When adjacent strings travel together, gather them
into a record; shorthand keeps the call site short, and the record's keys make
the order irrelevant.

### Closure types and inference

Write a closure with `|parameters| body`. A function argument or a type
annotation can supply its parameter types. A directly bound literal can also
infer a generic signature and accept different types on successive calls:

```hew
fn identity_factory() -> fn<T>(T) -> T { |value| value }

fn main() {
    let identity = |value| value;
    assert(identity(42) == 42);
    assert(identity("hello") == "hello");
    let returned = identity_factory();
    assert(returned(true));
    let same = |left, right| left == right;
    assert(same(7, 7) && same("word", "word"));
}
```

The body supplies unambiguous trait requirements: `same` accepts types that
support `Eq`. You can write the contract explicitly when it helps the reader:
`|<T: Eq> left: T, right: T| left == right`. Public parameter and return types
spell a universal callable as `fn<T>(T) -> T`. The literal in
`identity_factory` is checked against that signature.

A generic closure keeps one private captured environment across calls. Body
writes infer mutable captures, so only the callable binding needs `var`:

```hew
fn main() {
    let count = 0;
    var counted = |value| { count += 1; (count, value) };
    let (first, number) = counted(42);
    let (second, text) = counted("next");
    assert(first == 1 && number == 42);
    assert(second == 2 && text == "next");
    assert(count == 0);
}
```

Captured storage keeps one type. If the body stores `value` in a captured
`Option<i64>`, that parameter must remain `i64` on every call. Annotate the
storage when its intended type is unclear. Unrelated parameters can still be
generic, and an inferred generic `var` keeps its signature when reassigned.

Some bodies need a concrete choice. For `|left, right| left + right`, write
`|left: i64, right: i64| left + right` or give the binding the type
`fn(i64, i64) -> i64`. Identity comparison with `is` needs concrete actor
reference types too, such as `fn(Worker, Worker) -> bool`. Generalization
applies to directly bound literals; a call used as an initializer keeps the
type returned by that call.

### Callbacks that wait or cross a task boundary

A callback parameter such as `f: fn(i64) -> i64` accepts both ordinary and
waiting functions. Calling `f` contributes the wait of the argument supplied
at that call. Writing `fn[suspends]` on the parameter gives the same result.
A callback that the function never calls contributes no wait. The same
parameter rule applies inside a stored function type. For example, a field
of type `fn(fn(i64) -> i64, i64) -> i64` can hold a function that simply
calls its first argument. Calling the field with a waiting argument can wait.

If a helper forks its callback with `fork f()` or `fork { f() }`, the caller
must supply a non-waiting callback. The same requirement applies when a
helper captures and calls the callback in a closure it returns as a
non-waiting value or invokes during `defer`. Through `dyn`, pass a non-waiting
callback unless the trait declares the method `fn[suspends]`. A direct call
to the implementation still takes its effect from the callback.

Use `fn[nowait]` when the callback must finish without waiting, as in a
deferred action. Put `#[nowait]` on a function or generator to check the whole
body, including its callbacks. Creating a generator is lazy. Pulling a value
with `for` or `.next()` and releasing the generator take the wait effect of
the producer with the arguments you supplied.

A stored callback in a field, collection, return type or annotated binding
can wait only if you write `fn[suspends]`.

```hew
fn with_cleanup(work: fn(), cleanup: fn[nowait]()) {
    defer cleanup();
    work();
}

#[nowait]
fn finish() {
    println("done");
}

fn main() {
    with_cleanup(|| println("working"), finish);
    let base = 40;
    let job: fn[send]() -> i64 = move || base + 2;
    let child = fork job();
    assert(await child == 42);
}
```

Write `fn[send]` for callbacks that cross into a task or actor. Here the
child can run `job` because its only capture, `base`, is sendable. Use
`fn[send, suspends]` to store a sendable callback that may wait. A function
with no captures is sendable. A closure is sendable when every capture is
`Send`. If you capture an `Rc`, the checker reports the error where you
supply the closure. Capture the owned value you need instead.

### A `var` parameter is the callee's own copy

```hew
fn grown(buf: bytes, val: i64) -> bytes {
    var out = buf;
    out.push(val as u8);
    out
}
fn push_here(var buf: bytes, val: i64) { buf.push(val as u8); }
fn main() {
    var packet = bytes.new();
    push_here(packet, 7);
    println(packet.len());              // 0: the callee grew its own copy
    packet = grown(packet, 7);
    println(packet.len());              // 1
}
```

Values are passed by value. `var` on a parameter lets the callee mutate its
copy; the caller's binding never changes. To hand a grown collection back,
return it and reassign at the call site. The same rule covers `Vec`, `string`,
`HashMap` and records. Only handles — actors, pipe halves, resources — share
identity across a call.

### Unit return and bare early return

```hew
fn maybe_print(x: i64) {
    if x < 0 { return; }
    println(x);
}
fn main() { maybe_print(-1); maybe_print(42); }   // prints only 42
```

Omit the arrow for unit-returning fns (not `-> ()`). Use bare `return;` for early exit.

### Exit codes — main() -> i32 and exit()

The return value of `main() -> i32` (or `main() -> i64`) becomes the process exit code. A unit `main()` has no code of its own, so it exits 0 — even if it prints an error message. Use `exit(code)` to exit with a specific code from inside a unit `main()`.

One thing overrides a zero: an actor fault that no supervisor recovered. The full rule, applied on every way a program can end (returning from `main`, `shutdown`, or calling `exit`), is:

- a non-zero code you choose takes precedence. The process reports its low byte, using 1 if that byte would be zero (so `exit(256)` reports 1).
- otherwise, if any actor crashed and no supervisor recovered it, if the program stalled, or if a `shutdown(within:)` deadline cut work, the exit code is 1;
- otherwise 0.

So `exit(0)` does not paper over a crashed actor, and `return 7` is still 7 when one crashed. One ending is outside the rule: a shutdown that Ctrl-C (SIGINT) requested runs its stop hooks and then ends by SIGINT, which a shell reports as 130 (on Windows, `0xC000013A`). See HEW-SPEC-2026 §5.8.

```hew
// Pattern 1: return the code directly
fn main() -> i32 {
    println("all good");
    0
}
```

The next example expects a command-line argument; running it without one exits with code 1.

```hew,no_run
import std.os;

// Pattern 2: check args, exit non-zero on error
fn main() -> i32 {
    let arguments = os.args();
    if arguments.len() < 2 {
        println("usage: prog <arg>");
        return 1;
    }
    match arguments.get(1) {
        .Some(argument) => println(f"arg: {argument}"),
        .None => return 1,
    }
    0
}
```

```hew,no_run
// Pattern 3: exit() builtin from a unit main
fn main() {
    println("something failed");
    exit(1);            // exits with code 1 immediately
}
```

| Declaration        | How to exit non-zero                                           |
| ------------------ | -------------------------------------------------------------- |
| `fn main() -> i32` | return the code as the last expression or with `return N;`     |
| `fn main() -> i64` | same — return the code value                                   |
| `fn main()` (unit) | call `exit(N)` explicitly; the function itself can only exit 0 |

Shell pipelines and `&&` chains read the exit code — write `main() -> i32` for any program that signals failure to the caller. `assert(false)`, `panic(...)`, and traps (div-by-zero, an out-of-range index) are faults under the same rule: each writes one line to stderr — `hew: failure: DivideByZero (202)`, or the panic text after the kind — and exits 1. The number in that line names the failure; it is not the exit code.

### Return the collection a helper builds

```hew
fn filled() -> Vec<i64> {
    var values: Vec<i64> = Vec.new();
    values.push(1);
    values.push(2);
    values.push(3);
    values
}
fn main() {
    let values = filled();
    println(values.len());
}
```

Return the updated collection when a helper builds it. On a direct call Hew
borrows ordinary parameters that the callee only reads. A callee that changes,
stores, returns, captures or sends a value gets its own reference. The same
rule applies when the callee forwards the value to another owning parameter.
The caller hands over its reference at the last use, or keeps a copy when
it still needs the old value.

```hew
fn add(items: Vec<i64>, item: i64) -> Vec<i64> {
    var grown = items;
    grown.push(item);
    grown
}

fn main() {
    var v: Vec<i64> = Vec.new();
    for i in 0..1000 { v = add(v, i); }
    println(v.len());
}
```

When `v` is unique, each call can reuse its storage. The same applies to
`s = s + t`, which grows a unique string like `s += t`. A later read, even
from a deferred action or a later argument, preserves the value it needs.

The same holds for a part of a value. A function that takes a vector out of a
record or an enum payload, changes it and builds the value again reuses that
vector when the caller is finished with the old value. Changing a string field
with `+` still copies the string.

```hew
type Log {
    lines: Vec<string>;
    count: i64;
}

fn added(log: Log, line: string) -> Log {
    var lines = log.lines;
    lines.push(line);
    Log { lines: lines, count: log.count + 1 }
}

fn main() {
    var log = Log { lines: [], count: 0 };
    for i in 0..1000 { log = added(log, f"line {i}"); }
    println(log.count);
}
```

Inference leaves callable types and explicit `consume` contracts unchanged.

### Avoid repeated copies in a loop

The `repeated_detach` warning means a loop keeps both versions of a collection
alive across a write. If you only need the previous length, save
`let previous = v.len();` before calling `v.push(x);`. Keeping a snapshot
of the whole vector and reading it after the push copies the backing on
each iteration.

For a map of vectors, replace `var xs = m[k]; xs.push(x); m.insert(k, xs);`
with `m[k].push(x);`. Both forms require the key to exist. When the key and
argument are safe to evaluate and the copy has no other uses, `hew fix` and
the editor can apply the change. If the old version is needed, Hew explains
the cost and leaves the code alone.

### Reuse a passed value without clone (intra-actor)

```hew
fn total(v: Vec<i64>) -> i64 {
    var sum: i64 = 0;
    let n = v.len();
    for i in 0 .. n { sum = sum + v[i]; }
    sum
}
fn main() {
    var xs: Vec<i64> = Vec.new();
    xs.push(10); xs.push(20);
    println(total(xs));
    println(total(xs));   // total borrows xs, so it remains usable
}
```

Copying a `Vec`, `HashMap` or `HashSet` retains one backing in constant time.
This holds for a binding, a capture and a message. An iterator also keeps
the backing alive. A write through a shared handle detaches just that
collection. For example, changing a copy of a `Vec<Vec<string>>` leaves
the inner vectors shared until one of them changes. A unique collection
updates in place and can grow as needed. A collection of move-only elements
remains move-only.

Clearing a shared collection releases its reference to the old backing.
The other copies keep their contents. The cleared vector starts with no
slots, and a cleared map or set starts with an empty table at its initial
capacity. Clearing a unique collection keeps its capacity for reuse.

`Send` is the only marker for crossing actor and task boundaries. `Sync`
governs concurrent borrows. Each actor counts a shared backing once against
its heap limit. A write that needs a new backing must fit the new storage
before the change takes effect.

An ordinary borrowed argument stays usable after the call. A parameter marked
`consume` accepts ownership. Ordinary values copy when the caller needs them
again, and may move at last use; copy-on-write preserves independent values
without requiring an immediate storage copy. Affine values have no copy
operation and must move. This is the same rule for parameters, consuming method
receivers and cloneable once-callables.

A call takes what it consumes after its other arguments are evaluated, so they
can read the same value: `req.respond(200, req.path())`.

A borrowed ordinary value can supply an independent copy to an owning call,
record, escaping closure, generator or return. A borrowed affine value cannot:
declare its forwarding parameter `consume` to transfer ownership. Clone-free
collection elements move on owning ingress and borrow on read. A callable's
`clone` capability supplies its copy operation.

### .clone() produces an independent copy

```hew
fn main() {
    var a: Vec<i64> = Vec.new();
    a.push(1); a.push(2);
    var b = a.clone();
    b.push(99);
    println(a.len());   // 2
    println(b.len());   // 3
}
```

Use an explicit clone when the operation requires a second owned copy and the
type supports it. Ordinary data passed to an actor preserves value semantics;
a resource transfer has a different, consuming contract.

### clone x — the canonical duplication prefix

```hew
fn main() {
    var a: Vec<i64> = Vec.new();
    a.push(1); a.push(2);
    var b = clone a;    // independent copy — same effect as `a.clone()`
    b.push(99);
    println(a.len());   // 2
    println(b.len());   // 3
}
```

`clone x` is the canonical way to duplicate a value: a contextual prefix that
reads the operand without consuming it and yields an owned copy, dropped
normally. It is exactly equivalent to the `x.clone()` method form and resolves
the same way — strings and `Vec<T>` clone; a type with no clone path fails
closed at compile time (the same diagnostic as `x.clone()`), never a silent
alias. `clone` is not a reserved word, so it stays usable as an ordinary
identifier or method name; it only acts as the prefix when an operand follows
directly (`clone x`, `clone foo.bar()`), never in `clone(args)` or `clone.field`.

It binds at unary precedence and takes the whole postfix chain: `clone x.f()`
clones the result of `x.f()`, and `clone a + b` is `(clone a) + b`. Ordinary
Hew uses values, implicit sharing, and `clone`; it has no borrow expression or
reference type. Writing `&x` is rejected with a diagnostic pointing you at
`clone x`. The separate `&T` spelling is confined to foreign declarations; see
[Appendix A](#appendix-a---ffi-boundary-types).

### Shared ownership inside one actor with Rc and Weak

`Rc<T>` gives multiple bindings ownership of one payload inside a single
actor. Construct it with `Rc.new(value)` and create another strong owner with
`.clone()`. Rebinding a handle retains the allocation the way rebinding a
string retains its buffer, so both names stay live and both release.
Neither `Rc<T>` nor `Weak<T>` can be sent to another actor.

```hew
fn main() {
    let value = Rc.new(7);
    let alias = value.clone();
    value.set(9);
    println(alias.get());          // 9
    println(value.strong_count()); // 2
}
```

`.get()` requires a `Copy` payload. `.set(value)` works for supported aggregate
payloads and replaces the whole shared value; the displaced payload is released,
and a replacement with a copy recipe leaves the caller's own binding valid.
A `#[resource]` payload is supported and releases through its own `close` when
the last strong owner goes; a `#[linear]` payload is refused.

Use `Weak<T>` for graph back-edges so the graph does not form a strong cycle:

```hew
type Node {
    label: string;
    parent: Option<Weak<Node>>;
}

fn main() {
    let root = Rc.new(Node { label: "root", parent: .None });
    let weak = root.downgrade();
    root.set(Node { label: "child", parent: .Some(weak.clone()) });
    match weak.upgrade() {
        .Some(owner) => println(owner.strong_count()),
        .None => println("payload already released"),
    }
}
```

`upgrade()` returns `Some` only while at least one strong owner exists. There
is no `Weak.new()`; construction starts with `Option<Weak<T>>.None`, then uses
`downgrade()` and `set()`. `Rc.new_cyclic`, direct deref/borrow access to the
payload, and cross-actor transfer are not supported.

> **Reference cycles and actor-exit sweeps.** Hew reclaims shared storage with
> reference counts and has no tracing cycle collector. The compiler warns with
> `StrongRcCycle` (`E_RC_CYCLE`) when a payload type can reach itself solely
> through strong `Rc<T>` storage and suggests breaking the cycle with
> `Weak<T>`. Each actor owns the `Rc` allocations it creates and sweeps every
> surviving allocation (cycles included) at actor exit, closing each payload
> once and emitting an `actor.rc_sweep` observation event. Use `Weak<T>` for
> local graph back-edges so cycles release promptly rather than waiting for
> actor exit — strong cycles owned outside an actor (at the program root) are
> not reclaimed by an actor-exit sweep.

### Record parameters and return values

```hew
type Point {
    x: i64;
    y: i64;
}

fn translate(p: Point, dx: i64, dy: i64) -> Point {
    Point { x: p.x + dx, y: p.y + dy }
}

fn main() {
    let p = Point { x: 1, y: 2 };
    let q = translate(p, 10, 20);
    println(q.x); // 11
    println(p.x); // 1 (original still usable)
}
```

For transformations, return a new record value or mutate a `var` binding. Immutability belongs to the binding.

### Snapshot-on-send: the sender keeps its value

```hew
actor Sink {
    let id: i64;
    receive fn take(data: string) -> i64 {
        data.len()
    }
}

fn main() {
    let s = spawn Sink { id: 0 };
    let msg: string = "hello";
    let n = s.take(msg); // receiver gets a snapshot of msg
    match n {
        .Ok(len) => println(len),
        .Err(_) => println("ask failed"),
    }
    println(msg.len()); // 5 — msg still valid after the send
}
```

Passing a value into an actor's `receive fn` sends the receiver a logical snapshot: the receiver observes an independent value, and the sender's binding stays valid. Reuse after send — including sending the same value to many actors in a loop — is ordinary code with no `clone` ceremony. Types that cannot cross an actor boundary (such as `Rc<T>` and `Weak<T>`) are still rejected with a compile-time diagnostic. `actor.method(...)` on a request-reply fn returns `Result<R, ActorError<E>>` — match it.

### Strings and scalars are freely reusable

```hew
fn shout(s: string) -> string { s + "!" }
fn double(n: i64) -> i64 { n * 2 }
fn main() {
    let greeting = "hi";
    println(shout(greeting));
    println(shout(greeting));   // string reused freely
    let x = 21;
    println(double(x));
    println(x);                 // scalars are copied
}
```

Pass strings and scalars without ceremony and keep using them. Concatenation with `+` builds a new string; it does not mutate the argument.

## Types — records and enums

Type and enum bodies declare data. Put ordinary methods in a sibling `impl`
block, including associated functions and methods that borrow, mutate or consume
`self`. A method written inside the data declaration is a parse error; the
diagnostic points to the required `impl TypeName { ... }` form. Trait default
bodies, actor handlers and lifecycle methods, and machine bodies keep their own
declaration forms.

### Record declaration, construction, field access

```hew
type Point {
    x: i64;
    y: i64;
}

fn main() {
    let p = Point { x: 3, y: 4 };
    println(p.x);
    println(p.y);
}
```

Record fields use `name: T;` with semicolons and no `let`/`var` prefix. A `let`
binding is immutable; a `var` binding permits field updates.

Module-private record fields were added in Hew 0.11.2. The defining module
can mark a field `private`. Callers can read `label` on this record and obtain
`sequence` through the module’s API.

```hew
pub type Receipt {
    label: string;
    private sequence: i64;
}

pub fn receipt(label: string) -> Receipt {
    Receipt { label: label, sequence: 1 }
}

pub fn sequence_of(r: Receipt) -> i64 { r.sequence }
```

Another module can use `Receipt { label: "paid", ..existing }` to change the
label while preserving the private sequence.

### Types with unnamed fields

A type can list its fields by type alone. It is built, read and matched by
position, as a tuple is, but it is a type of its own, so a `Span` and another
pair of integers cannot be mixed up.

```hew
type Span(i64, i64);
type Meters(i64);

fn length(span: Span) -> Meters {
    let Span(from, to) = span;
    Meters(to - from)
}

fn main() {
    var span = Span(2, 9);
    span.0 = 4;
    println(length(span).0);
    match span {
        Span(0, _) => println("from the start"),
        Span(at, _) => println(f"from {at}"),
    }
    println(f"{span:?}");
}
// Output:
// 5
// from 4
// Span(4, 9)
```

Write the position after a dot, `span.0`. Brackets are for an index that the
running program computes, so `span[0]` and `pair[i]` are errors on these types
and on tuples; use an array for that. Give the fields names once their order
stops being obvious.

### Mutable record via var binding

```hew
type Point {
    x: i64;
    y: i64;
}

fn main() {
    var p = Point { x: 1, y: 2 };
    p.x = 10;
    println(p.x); // 10
}
```

Bind with `var` to reassign fields; `let` is immutable. Immutability is on the binding, not the type.

### Field-init shorthand

```hew
type Endpoint {
    host: string;
    port: i64;
    secure: bool;
}

fn endpoint(host: string, port: i64) -> Endpoint {
    Endpoint { host, port, secure: port == 443 }
}

fn main() {
    let site = endpoint("hew.sh", 443);
    let port = 8443;
    let staging = Endpoint { ..site, port };
    println(f"{staging.host}:{staging.port} {staging.secure}"); // hew.sh:8443 true
}
```

A field written as a bare name takes the binding of the same name: `Endpoint { host, port }` is `Endpoint { host: host, port: port }`. Bare and explicit fields mix freely, and a bare field overrides `..base` like any named field. The same spelling works wherever fields are named: enum struct variants (`Shape.Circle { radius }`, `.Circle { radius }`), actor spawn arguments (`spawn Counter { count }`), and machine `emit` and transition field lists (a transition list needs two fields or an explicit one; see below). It mirrors the record pattern `.Circle { radius }`, which binds the field to a name of the same name. `hew fmt` keeps each field as you wrote it.

Where a block follows the expression — after an `if let` or `while let` scrutinee or a `for` iterable — `{ name }` is that block, not a one-field literal; write `(Wrapper { value })` there. A machine transition body is the same: `=> Failed { why }` is a body block yielding `why`, so a one-field list is written `=> Failed { why: why }`.

### Spread in literals

```hew
type Point {
    x: i64;
    y: i64;
    label: string;
}

fn main() {
    let low: Vec<i64> = [1, 2];
    let high: Vec<i64> = [8, 9];
    let all = [..low, 5, ..high];
    println(all.len()); // 5
    let origin = Point { x: 0, y: 0, label: "origin" };
    let shifted = Point { ..origin, x: 3 };
    println(shifted.x); // 3
    println(shifted.label); // origin
    println(origin.x); // 0 — the base is still usable
}
```

`..expr` inside a literal splices a value. In a bracket literal each spread operand is a `Vec` of the element type and its elements land where they are written, so `[..low, 5, ..high]` is `[1, 2, 5, 8, 9]`. In a record literal `..base` supplies every field the literal does not name; a named field wins over the base, and a literal takes one base. Write the base first — the value reads in the order it is built.

Spreading reads the operand, it does not consume it: `low` and `origin` are still usable afterwards. When the base is a temporary, a field it owns and the literal does not name is transferred rather than copied, so a `#[resource]` field is closed exactly once.

A transition's field list is a record literal's field list, so it takes the same spread — which is how a transition writes only the field that changes:

```hew
machine Till {
    events {
        Sale;
    }
    state Empty;
    state Filled { count: i64; label: string; }
    on Sale: Empty => Filled { count: 1, label: "open" }
    on Sale: Filled => Filled reenter { ..state, count: state.count + 1 }
    default { state }
}

fn main() {
    var till = Till.Empty;
    let _ = till.step(.Sale).expect("machine step failed");
    let _ = till.step(.Sale).expect("machine step failed");
    println(till.state_name()); // Filled
}
```

Spread is pure, so it is admitted inside a transition body.
The source and target can be different states: name the target fields that
change, and `..state` reads each remaining target field from the source state.
Those fields must exist on the source and have compatible types.

```hew
machine Motion {
    events { Tick { now: i64; } }
    state Hold { side: bool; since: i64; flash: i64; }
    state Dodge { side: bool; until: i64; flash: i64; }
    on Tick { now }: Dodge => Hold when now >= state.until {
        ..state, side: !state.side, since: now
    }
    default { state }
}

fn main() {
    var motion = Motion.Dodge { side: true, until: 3, flash: 9 };
    let _ = motion.step(.Tick { now: 3 }).expect("machine step failed");
    match motion {
        .Hold { side, since, flash } => println(f"{side} {since} {flash}"),
        _ => println("Dodge"),
    }
}
```

This prints `false 3 9`: the transition changes `side` and `since` and carries
`flash` across. The spread reads fields just as explicit `state.field`
expressions do; ordinary type and ownership rules still apply.

### Nested record fields

```hew
type Point {
    x: i64;
    y: i64;
}

type Line {
    start: Point;
    end: Point;
}

fn main() {
    let l = Line { start: Point { x: 0, y: 0 }, end: Point { x: 3, y: 4 } };
    println(l.start.x);
    println(l.end.y);
}
```

Compose records by nesting; access depth-chains directly. Every field must be supplied — there is no partial/default fill.

### Structural separators

Use commas for record fields, enum variants and actor state fields. Executable
statements and bodyless function declarations end with semicolons.

```hew
type Point {
    x: i64;
    y: i64;
}

enum Colour {
    Red;
    Green;
    Blue;
}

fn main() {
    let point = Point { x: 1, y: 2 };
}
```

### Enum with unit, tuple, and record variants

```hew
enum Shape {
    Empty;
    Circle(f64);
    Rect { w: f64; h: f64;  }
}

fn area(s: Shape) -> f64 {
    match s {
        .Empty => 0.0,
        .Circle(r) => 3.14159 * r * r,
        .Rect { w, h } => w * h,
    }
}

fn main() {
    println(area(.Circle(2.0)));
    println(area(Shape.Rect { w: 3.0, h: 4.0 }));
}
```

Mix unit, tuple, and record variants in one enum. Commas separate variants and record-variant fields; the variant pattern uses `{ w, h }` shorthand. Construct variants with dotted names such as `Shape.Rect { w: 3.0, h: 4.0 }`.

### Pattern destructuring in match

```hew
enum Cmd {
    Move(i64, i64);
    Stop;
    Speak { text: string;  }
}

fn describe(c: Cmd) -> string {
    match c {
        .Move(0, 0) => "noop",
        .Move(x, _) => "move",
        .Stop => "stop",
        .Speak { text } => text,
    }
}
```

Combine literal patterns for special cases above general binding patterns — order matters, specific arms first. Wildcard `_` ignores a payload slot.

### Qualified variant construction

```hew
indirect enum Expr {
    Lit(i64);
    Add(Expr, Expr);
}

fn eval(e: Expr) -> i64 {
    match e {
        .Lit(n) => n,
        .Add(l, r) => eval(l) + eval(r),
    }
}

fn main() {
    let e = Expr.Add(Expr.Lit(10), Expr.Lit(5));
    println(eval(e)); // 15
}
```

Use `EnumName.Variant` to qualify construction or disambiguate across modules. In a match, use the contextual `.Variant` pattern when the scrutinee type selects the enum.

The bare spelling — a variant name with neither the dot nor the type qualifier — is not the language, and `Option` and `Result` are no exception: write `.Some(x)` or `.None` where the expected type selects the enum and `Option.Some(x)` where nothing does. Since v0.6.0 the bare spelling is rejected in expression position with `E_BARE_VARIANT_EXPR` and in pattern position with `E_BARE_VARIANT_PATTERN`, each with a fix-it that inserts the dot or the type.

### Self-referential recursive enum (indirect)

```hew
indirect enum Expr {
    Lit(i64);
    Add(Expr, Expr);
    Neg(Expr);
}

fn eval(e: Expr) -> i64 {
    match e {
        .Lit(n) => n,
        .Add(l, r) => eval(l) + eval(r),
        .Neg(inner) => 0 - eval(inner),
    }
}

fn main() {
    let e = Expr.Add(.Lit(1), .Neg(.Lit(2)));
    println(eval(e)); // -1
}
```

Prefix the enum keyword with `indirect` for self-referential variants (AST/tree types). It applies to the whole enum and heap-allocates behind a pointer. Construct and match exactly like a regular enum. Copying such a value is cheap: when it holds only plain data, such as numbers, strings and collections, the copy shares the nodes of the original, and a node is copied only if you take it apart while another value still holds it.

### User-defined generic enum

```hew
enum MyOpt<T> {
    Has(T);
    Empty;
}

fn main() {
    let a: MyOpt<i64> = .Has(42);
    match a {
        .Has(v) => println(v),
        .Empty => println(-1),
    }
}
```

Parameterize an enum with `<T>` for container-like sum types; annotate the binding so the type argument is fixed.

### Record or enum as a receive fn message parameter

```hew
type Record {
    key: i64;
    val: i64;
}

actor Sink {
    var last: i64;
    init() {
        last = 0;
    }
    receive fn put(r: Record) {
        last = r.val;
    }
    receive fn get() -> i64 {
        last
    }
}

fn main() {
    let s = spawn Sink;
    let _ = s.put(Record { key: 1, val: 99 });
    let r = s.get();
    match r {
        .Ok(v) => println(v),
        .Err(_) => println("err"),
    }
}
```

Structs and enums cross the actor boundary as message payloads — pass them as receive-fn parameters. Keep the actor's own state fields scalar and feed structured data in via messages. Access state by bare field name.

### Block-bodied match arms

```hew
enum Op {
    Inc(i64);
    Reset;
}

actor Acc {
    var total: i64;
    init() {
        total = 0;
    }
    receive fn apply(op: Op) {
        match op {
            .Inc(n) => {
                total = total + n;
            }
            .Reset => {
                total = 0;
            }
        }
    }
    receive fn value() -> i64 {
        total
    }
}
```

When a match arm runs statements (e.g. an assignment), wrap the body in `{ ... }`. Its closing brace ends the arm. An assignment is not an expression, so a bare arm cannot hold it.

## Actors

### Actor declaration with state fields

```hew
actor Bank {
    var balance: i64 = 0;
    receive fn deposit(amt: i64) {
        balance = balance + amt;
    }
    receive fn balance_of() -> i64 {
        balance
    }
}

fn main() {
    let acct = spawn Bank { balance: 100 };
    let _ = acct.deposit(50);
    let r = acct.balance_of();
    match r {
        .Ok(v) => println(f"balance={v}"),
        .Err(_) => println("ask failed"),
    }
}
```

Use `var` for fields a handler mutates (give a default), `let` for fields set once at spawn. A spawn is written like a record literal: its keys go in braces, by name and in any order, with the same shorthand (`spawn Bank { balance }`). Every field without a default that `init` does not assign is a required key, and so is every `init` parameter. An actor with no keys to supply is spawned by name alone: `spawn Logger`. Parentheses are for positional arguments, so `spawn Bank(balance: 100)` is refused with a fix-it.

### Fields initialized by init

```hew
actor Worker {
    var label: string;
    let count: i64;
    init(name: string, size: i64) {
        label = name.to_upper();
        count = size + 1;
    }
    receive fn label() -> string {
        label
    }
}

fn main() {
    let worker = spawn Worker { name: "ready", size: 6 };
    println(worker.label().expect("label"));
    stop(worker);
    stopped(worker);
}
```

A field without a default that `init` assigns belongs to `init`: `spawn` cannot name it, and `init` must assign it on every path before it finishes. Read it, or call an actor method, only after every such field is assigned, and initialize it in every arm of a branch or before the branch, never inside a loop body. A later assignment in `init` replaces the value. If `init` faults part way, what it stored is released along with the spawn's own arguments; no handler sees partial state.

### Bare field access (read and write)

```hew
actor Counter {
    var count: i64 = 0;
    receive fn increment(n: i64) {
        count = count + n;
    }
    receive fn total() -> i64 {
        count
    }
}
```

Reference and assign state fields by bare name — there is no field prefix. State persists across invocations. Keep handler param names distinct from field names (shadowing is an error). Inside an actor body, `self` as a value is the actor's own handle, of type `Self`, which is the actor itself; `self.field` accesses its state.

### Limit an actor's heap with #[max_heap]

`#[max_heap(N)]` on an actor declaration limits the managed values the actor
owns to `N` bytes: its state, its collections, its temporaries and the values
held by its tasks, generators and streams. An allocation past the limit faults
the handler with `HeapExceeded`. A forked call that is still running counts
against the budget, so an actor that forks calls in a loop should await some of
them to pace itself.

### An actor is the type of its handle

```hew
actor Greeter {
    let name: i64;
    receive fn greet() -> i64 {
        name
    }
}

fn main() {
    let g: Greeter = spawn Greeter { name: 5 };
    let r = g.greet();
    match r {
        .Ok(v) => println(f"name={v}"),
        .Err(_) => println("ask failed"),
    }
}
```

`spawn Greeter { ... }` has type `Greeter`: the actor is the type of its handle, so the annotation above is optional and every field, parameter, return, collection element and record field that holds an actor is written with the actor's own name. No separate handle wrapper is needed. Handlers may take multiple arguments.

`fork g.greet()` is the forked call: keep the task and `await` it later, or leave it unawaited as a bare statement (`fork g.greet();`) and it joins at the enclosing scope's exit like every fork, which is how a one-shot send is written. Discarding or never awaiting the task (`let _ = fork g.greet();`) joins it at the same point. A discarded `Result` from a waiting call is still `E_RESULT_DROPPED`.

A completion call automatically inherits the earliest `scope within` expiry
and incoming request expiry. Admission and queue time use that budget. If it
expires before dispatch, the handler never starts. Once the actor claims the
request, it owns the handler: abandoning the reply does not undo its effects
or cancel its work. Nested calls made by that handler, including through
forked ordinary functions, still return `ActorError.TimedOut` after expiry.
A longer inner scope cannot reset the budget, and this ordinary error does not
cancel the handler's own scope.

### Calling a handler that returns nothing

```hew
actor Logger {
    var n: i64 = 0;
    receive fn log(msg: i64) {
        println(f"log: {msg}");
        n = n + 1;
    }
    receive fn ping() {
        println("pong");
    }
}

fn main() {
    let lg = spawn Logger { n: 0 };
    let _ = lg.log(7); // waits until the handler has finished
    let _ = lg.ping();
}
```

A call on an actor handle waits, whether or not the handler returns a value: `lg.log(7)` has type `Result<(), ActorError>` and comes back only once the handler's turn is over, so the log line is written before the next statement runs. `?` propagates a failure, `match` or `handle` inspects it, and `let _ =` discards it on purpose. Dropping it as a bare statement is `E_RESULT_DROPPED`, because an ignored failure loses work silently.

### Submitting without waiting

```hew
actor Logger {
    var n: i64 = 0;
    receive fn log(msg: i64) {
        println(f"log: {msg}");
        n = n + 1;
    }
}

fn main() {
    let lg = spawn Logger { n: 0 };
    let inbox = mailbox(lg);
    let _ = inbox.log(7); // accepted, not processed
}
```

`mailbox(target)` is a one-way view: its calls return a delivery outcome after
submission, without waiting for the handler to finish. Bind it once and call
through the binding, as above. A value-returning handler is refused on this
view; use `fork target.m(..)` for a concurrent completion call. If a submitted
`fails` handler returns an error, the actor faults with that error's Display
text and its supervisor decides.

By default, an actor queues up to 1,024 messages and lets up to 1,024 more
callers wait for room. Lambda actors have the same defaults. To choose
different bounds, put a single declaration inside the actor.

```hew
actor Worker {
    mailbox { capacity: 256; waiters: 32; overflow: block; }

    receive fn record(value: i64) {
        println(value);
    }
}
```

When this queue fills, up to 32 callers can wait. A further bare call
returns `ActorError.Full` with outcome `CallOutcome.NotRun`. A refused
mailbox submission or rejecting policy call keeps the request in
`ActorError.Rejected` with reason `SendError.Full`.

Use `waiters: 0;` to prevent parking. Omit `waiters` to start with as
many waiter places as queue slots. Write `mailbox 256;` to use that
default and blocking overflow. Each field in a block ends in a semicolon.
The closing brace needs no punctuation. To refuse submissions when full,
write `mailbox { capacity: 256; overflow: fail; }`.

Use a constant, an immutable spawn field or an `init` parameter to set
the limits at construction. A bad constant is a compile-time error.
A bad computed limit fails the spawn before `init` runs.

```hew
actor Queue {
    let burst: i64;
    mailbox { capacity: burst * 2; waiters: burst; }

    receive fn resize(n: i64) -> Result<(), MailboxError> {
        Mailbox.set_limits(capacity: n, waiters: 0)
    }
}
```

On your actor's turn, `Mailbox.set_limits(n, 0)` changes both limits
atomically. `Mailbox.set_capacity(n)` and `Mailbox.set_waiters(n)` change
them independently. All three return a result. Handle `InvalidLimit(detail)`
for bad bounds, `Unbounded` for an unbounded mailbox and `NoContext` for
a helper running outside an actor turn or after admission closes.
Calling a control directly in `main` gives `E_ACTOR_CONTEXT_REQUIRED`.
`Mailbox.capacity()` and `Mailbox.waiters()` return `.Some(n)` or `None`
when there is no bounded mailbox in the current context.

Capacity starts at one and the waiter limit can be zero. Both have a
maximum of 2,147,483,647. Growing the queue wakes waiting senders.
Lowering a bound keeps queued messages and
parked callers. If you lower capacity to one with two messages queued,
the queue still follows its full-mailbox policy. With `block`, callers can
still park while waiter places remain. They enter the queue in order once
occupancy falls below capacity. With `drop_new`, a new submission returns
`.Ok(Delivery.Discarded)`. With `drop_old`, it replaces the oldest evictable
one-way message, keeping the count at two, or returns a rejection with
`SendError.Full` if every message is obligated.
To remove both limits, declare `mailbox unbounded;` with no other clauses.
An unbounded mailbox cannot be resized.

The `on_full` option accepts only the literal `.Reject`.
`mailbox(target, on_full: .Reject)` refuses at once where the declaration
would wait. No sender can turn a refusal into waiting.

If a log message can be lost when the queue is full, use
`shed(mailbox(lg, on_full: .Reject).log(7))`. The standard `shed` function
consumes the submission result. For `ActorError.Rejected` with reason
`SendError.Full`, it releases the returned message and yields
`.Ok(.Discarded)`. It returns every other result unchanged, including
`SendError.Dead` with the message still available for redirection.

The declaration decides first. An actor declaring `drop_new` discards the
arriving submission itself; one declaring `drop_old` admits it over the queued
message it evicts; one declaring `coalesce(k)` replaces the message its key
supersedes. Replacement and `drop_old` report `Delivery.Accepted` for the
incoming submission. `Delivery.Discarded` means the incoming submission was
dropped; it carries no message back and is not retryable. Coalescing compares
integer, boolean and string keys exactly within the same handler, only when
the bounded queue is full. A miss applies the declared `drop_new` (default),
`drop_old` or `fail` fallback. Completion calls and stream starts wait for a
slot even under `overflow: fail;`, subject to the waiter bound. The receiver
never evicts them. If they occupy every slot, `drop_old` refuses the
incoming submission with
`SendError.Full`. The destination owns cleanup of every payload its
declaration displaces.

`policy(target)` is the other view: its calls still complete — the handler result wrapped in `Result<R, ActorError<E, Req>>`, with `Req` inferred for rejected requests — and the policy chooses only what happens when the destination mailbox is full. A bare handle waits for room if a waiter place is available. `policy(target, on_full: .Reject)` refuses instead of parking and reports `ActorError.Rejected(failure)`. Read `failure.reason` for the refusal reason. The owned request remains in `failure.message`: `.retry()` consumes it and resubmits to the original actor; `.to(other)` consumes it and resubmits to a compatible handler. Both wait for completion. Dropping the request releases its payload. Only a rejection returns the request to retry. For any other error, `error.outcome()` says whether the delivery ran, counting the actor's interceptors as well as the handler: `CallOutcome.NotRun` means nothing ran and a repeated call cannot run it twice, while `Ran` and `Unknown` mean it may already have taken effect. For example, `ActorError.Refused` gives `Ran` because the refusing interceptor ran even though the handler did not. `policy` completes, `mailbox` submits.

Use a mailbox view when submission must not wait for handler completion.
An ordinary send can wait for ownership transfer and, on an imported handle,
for the destination to acknowledge admission. This also applies to `.retry()`
and `.to(other)`. The `.Reject` option avoids waiting for mailbox space.
Only destination admission yields `Delivery.Accepted`.
Use a one-way send for a callback into an actor whose handler is waiting
for you, to avoid a completion-call cycle.

### Interceptors

An experimental `#[intercept]` method runs inside the receiving actor's turn.
Both actor and supervisor interceptors may wait only through `call.proceed()`.
A helper or callback that waits also triggers `E_INTERCEPT_WAIT`. Keep the
policy in actor state, or move work that needs a reply into a receive handler.
Use `call.refuse(reason)` to finish the delivery without running the handler.
The caller receives the reason, on this node or another:

```hew
actor Store {
    #[intercept]
    fn guard(call: Call<Self>) -> Outcome<Self> {
        if call.handler_name() == "erase" {
            call.refuse("read-only store")
        } else {
            call.proceed()
        }
    }

    receive fn erase(key: string) {
        println(f"erased {key}");
    }
}

fn main() {
    let store = spawn Store;
    match store.erase("notes") {
        .Ok(_) => println("erased"),
        .Err(.Refused(reason)) => println(f"refused: {reason}"),
        .Err(error) => println(f"{error}"),
    }
}
```

A one-way send written directly in an interceptor uses immediate admission
when the receiver's declaration never waits for room or when you specify
`.Reject`. For example, handle the result of
`mailbox(audit, on_full: .Reject).record(event)`. If ownership transfer would
wait or the actor is remote, the request comes back with
`SendError.Backpressure` before publication. A retry inside the interceptor
has the same restriction. A receive handler can retry the returned message
and wait for acknowledgement. A completion call through
`policy(audit, on_full: .Reject)` still waits for a reply.

#### Sending metadata to interceptors

Use an experimental `with` expression (§1.2 of the specification) to give
interceptors information without adding a parameter to every handler.
Declare each key as a constant using `MetaKey.new()`. Its value type must
be `Send` and wire-encodable. The prelude reserves `MetaKey`, `TraceContext`,
`TraceId` and `SpanId`. Rename any declarations using those names or the
keyword `with`.

Put the whole list in parentheses, even for a single binding. If you see
[`E_META_PARENS`](diagnostics/E_META_PARENS.md), write
`with (TENANT: 7) { store.read() }`.

```hew
const TENANT: MetaKey<i64> = MetaKey.new();
const REGION: MetaKey<i64> = MetaKey.new();

actor Store {
    #[intercept]
    fn guard(call: Call<Self>) -> Outcome<Self> {
        let span = call.trace().span_id;
        assert(to_string(span).len() == 16);
        match call.meta(TENANT) {
            .Some(id) => println(id),
            .None => println("anonymous"),
        }
        call.proceed()
    }

    receive fn read() -> i64 {
        42
    }
}

fn main() {
    let store = spawn Store;
    let reply = with (TENANT: 7, REGION: 2) {
        with (TENANT: 9) {
            assert(store.read().expect("inner") == 42);
        };
        store.read()
    };
    assert(reply.expect("outer") == 42);
    assert(store.read().expect("plain") == 42);
    stop(store);
    stopped(store);
}
```

The guard prints `9`, `7` and `anonymous`. The inner block overrides only
`TENANT`. The two keys stay distinct even though both hold integers.
You can import a key and write `auth.REGION` in either position. Bind a
key at most once per list. Record values work directly inside the
parentheses, such as `with (REGION: Region { id: 2 }) { ... }`.

Only actor calls written in the block carry the bindings, including calls
to remote actors. A helper function called from the block starts without
them. A closure or inline `gen` block written inside captures the values
at creation, even if you call it or advance it later. A fork takes its
snapshot at the fork site. Wrapping `call.proceed()` in a `with` block does
not change the handler's outgoing calls.

Each binding may leave up to 256 distinct keys and 1 MiB of CBOR-encoded
values in total. An override replaces the old value before counting.
Exceeding either limit traps with `TrapKind.MetadataLimit` before the
block runs, even for a local call. If an actor exceeds the limit, its
caller can match `.Err(.Trapped(info))` and inspect `info.trap`.
A node rejects an incoming frame if a known key's value cannot be decoded.

Supervisor and actor interceptors read the same incoming values.
A handler must set any metadata it wants to send. The incoming deadline is available through
`deadline_remaining()`. Use `let span = call.trace().span_id;` before
`call.proceed()` to keep the sender's span across that wait. The handler's
`@trace_span` identifies the receiving span.

Both kinds of interceptor can read `call.trace()` even when trace recording
is disabled. In that case an outgoing call forwards the incoming identifiers
unchanged or starts a new trace if none arrived.
The read-only `TraceContext` contains a 128-bit `trace_id` of
type `TraceId` and two 64-bit identifiers, `span_id` and `parent_span_id`,
of type `SpanId`. Both ID types are opaque. They implement `Copy`, `Send`,
`Eq` and `Hash`, so you can compare them and use them as map keys.
`Display` prints lowercase hexadecimal with leading zeroes, 32 digits for
a trace and 16 for a span.

### Ask / request-reply

```hew
actor Counter {
    var count: i64 = 0;
    receive fn increment(n: i64) {
        count = count + n;
    }
    receive fn total() -> i64 {
        count
    }
}

fn main() {
    let c = spawn Counter { count: 0 };
    let _ = c.increment(10);
    let _ = c.increment(20);
    let _ = c.increment(12);
    let r = c.total();
    match r {
        .Ok(v) => println(f"total={v}"),
        .Err(_) => println("ask failed"),
    }
}
```

Write request-reply as `ref.method(args)` and match `Ok`/`Err` — the call waits on its own, with no `await`. The reply value is the trailing expression of the `receive fn`. A bare call yields `Result<R, ActorError<E>>`, where `E` is the declared handler error
(or `Never`). To run an ask
concurrently, `fork` it and `await` the task.

### What `await` waits for

`await task` consumes a `Task<T>` and yields `T`. `await tasks` consumes a
`Vec<Task<T>>` and yields `Vec<T>` in vector order. If `T` is a `Result`,
that result remains an ordinary value. Other waiting operations are calls:

| You want                          | You write                            |
| --------------------------------- | ------------------------------------ |
| a reply from an actor             | `worker.method(args)`                 |
| that reply concurrently           | `let t = fork worker.method(args);` then `await t` |
| an actor to stop, and to wait     | `stop(worker); stopped(worker);`       |
| an actor to stop, without waiting | `stop(worker)`                        |
| to wait for a stop someone else asked for | `stopped(worker)`             |
| each item of another actor's stream | `for x in worker.stream()`          |

Do not put `await` on an actor call, actor handle or generator operation.
Use it on the task created by `fork`.

A scope is a value-producing expression that owns its child tasks. Plain calls
inside it remain ordinary calls; only `fork` starts concurrent work. Scope exit
waits for child cleanup before returning its value.

```hew
fn left() -> i64 { 20 }
fn right() -> i64 { 22 }
fn main() {
    let total = scope {
        let a = fork left();
        let b = fork right();
        (await a) + (await b)
    };
    println(total);
}
```

A fork that returns `Err` completes with that value. If the fork faults,
the scope cancels its other children and its body, even when the body is
parked in a read. Deferred actions run before `handle failure` receives
the original fault. Parent cancellation continues outward.

### A failing ask inside a failing fn

```hew
actor Counter {
    var count: i64 = 0;
    receive fn bump() -> i64 {
        count = count + 1;
        count
    }
}

fn run() -> i64 fails string {
    let c = spawn Counter { count: 0 };
    match c.bump() {
        .Ok(v) => match c.bump() {
            .Ok(w) => v + w,
            .Err(_) => {
                return error "call failed";
            }
        }
        .Err(_) => {
            return error "call failed";
        }
    }
}

fn main() {
    match run() {
        .Ok(t) => println(f"total={t}"),
        .Err(_) => println("failed"),
    }
}
```

A bare completion call returns `Result<R, ActorError<E>>`, where `E` is
the handler's declared error. For an infallible handler you can write
`let result: Result<i64, ActorError> = c.bump();`. A rejecting policy
view infers an additional request type for retry or redirection.
Match or recover the envelope, or propagate it
with `?`. There is one propagation spelling: `?` goes on the expression, so a forked
call propagates as `(await task)?`.

When the enclosing function fails with its own error type, convert the
envelope first. `.map_err(..)` converts at one call site; an
`impl<Req> From<ActorError<E, Req>> for MyError` lets every `?` on such a call convert.
Match `ActorError.Failed(e)` to keep the handler's own error apart from
delivery failures such as `Dead` or `Trapped`:

```hew
actor Store {
    var blocks: Vec<bytes> = [];

    receive fn put(block: bytes) {
        blocks.push(block);
    }

    receive fn read(index: i64) -> bytes fails string {
        match blocks.get(index) {
            .Some(block) => block,
            .None => return error f"no block {index}",
        }
    }
}

enum LoadError {
    Missing(string);
    Unavailable(string);
}

impl Display for LoadError {
    fn fmt(self) -> string {
        match self {
            LoadError.Missing(why) => f"missing: {why}",
            LoadError.Unavailable(why) => f"unavailable: {why}",
        }
    }
}

impl Error for LoadError {}

impl<Req> From<ActorError<string, Req>> for LoadError {
    fn from(value: ActorError<string, Req>) -> LoadError {
        match value {
            ActorError.Failed(why) => LoadError.Missing(why),
            _ => LoadError.Unavailable(f"{value}"),
        }
    }
}

fn load_pair(store: Store) -> bytes fails LoadError {
    let first = store.read(0)?;
    let second = store.read(1)?;
    first + second
}

fn main() {
    let store = spawn Store;
    store.put(b"\x01\x02").expect("put is delivered");
    match load_pair(store) {
        .Ok(block) => println(block.len()),
        .Err(error) => println(f"{error}"), // missing: no block 1
    }
}
```

### Lifecycle hooks #[on(start)] and #[on(stop)]

```hew
actor Boot {
    var ready: i64 = 0;
    #[on(start)]
    fn boot() {
        ready = 99;
        println("started");
    }
    #[on(stop)]
    fn done() {
        println("stopped");
    }
    receive fn status() -> i64 {
        ready
    }
}

fn main() {
    let b = spawn Boot { ready: 0 };
    let r = b.status();
    match r {
        .Ok(v) => println(f"ready={v}"),
        .Err(_) => println("ask failed"),
    }
}
```

Put post-spawn initialization in `#[on(start)]` and teardown in `#[on(stop)]`. Both take no params; fields are in scope by bare name. They are plain fns, not receive fns. `#[on(start)]` appears at most once; `#[on(stop)]` may repeat.

### Ending a program

A program runs until its work is done. Returning from `main` ends the root
task; the actors keep going until their accepted turns, sleeps and pending
`mailbox(self, after: d)` timers have finished, and then they stop in order.
Nothing has a default time limit, so a batch job needs no code to wait for its
actors:

```hew,no_run
actor Printer {
    var lines: i64 = 0;

    receive fn print(line: string) {
        sleep(100ms);
        println(line);
        lines += 1;
    }

    #[on(stop)]
    fn summary() {
        println(f"printed {lines} lines");
    }
}

fn main() {
    let printer = spawn Printer;
    let _ = mailbox(printer).print("one");
    let _ = mailbox(printer).print("two");
}
```

Both lines print, then the summary, then the program exits 0. An actor parked
in `accept`, `recv` or `io.read_line` is also work, so a server stays up until
something asks it to stop. An actor waiting for messages and an `#[every]`
handler between ticks are not work.

A `main` that fails is different. When `main` panics or traps, its own cleanup
runs and then the program stops at once: work still running is cut and
reported, idle actors run their stop hooks, and the run exits 1. Set
`HEW_SHUTDOWN_WITHIN` to give that work time to finish first.

A top-level supervisor that fails, because its restart budget is spent or a
crash was escalated past it, also asks the program to stop. `main` keeps
running, so it can wait with `stopped(tree)` and return, but listeners close
and shutdown observers wake, and the run exits 1. Nest a part under a parent
supervisor when its failure should stay local.

`shutdown` asks a program that still has work to stop. `shutdown()` finishes
what was accepted and exits. `shutdown(within: 25s)` gives that work 25 seconds
and then cancels it, `main` included: the run exits 1 and writes a report of
what was cut, so a zero never hides lost work. `shutdown(code: 2)` sets the
exit status. The call returns at once and can be made from `main` or any
handler. A termination signal is the same request, so a server that loops on
`listener.incoming()`, or on an HTTP server's `server.incoming()`, leaves the
loop when SIGTERM arrives and can finish with
`shutdown(within: 25s)`. A request leaves data transfers in progress.
To end an idle session, select between `item from input.recv()` and
`_ from os.wait_for_shutdown()` before starting the next request.
Once you take a request, read its body and write the reply normally.
The standard HTTP server does this for keep-alive connections. WebSocket
servers finish a partly received message before starting the closing handshake.

To drain one HTTP server while the rest of the program keeps running,
call `server.stop_accepting()`. Finish the requests you already accepted.
If your drain period runs out, call `server.cancel_connections()` to close
the remaining client connections. Pass [`http.Limits`](../std/net/http/README.md)
to `http.listen` to set a connection cap, a request timeout and an optional lifetime for
each connection. The lifetime still applies during the drain.

Ctrl-C or SIGTERM ends `main` wherever it is: in a `sleep`, a call to an actor,
a prompt or a loop that computes. Its `defer`s run, its resources close and
nothing is reported, and its actors finish the messages they accepted, so a
program needs no code for Ctrl-C:

```hew,no_run
actor Counter {
    var n: i64 = 0;

    receive fn increment() -> i64 {
        n += 1;
        n
    }
}

fn main() {
    let counter = spawn Counter;
    loop {
        println(counter.increment().expect("counter is running"));
        sleep(1s);
    }
}
```

A program without actors stops the same way, so its `defer`s run too.

When a handler calls `shutdown()` instead, `main` finishes what it is waiting
for and ends the same way at the next new work it starts.

A `main` that takes part in the stop is not ended. It keeps running, and
calling its actors, until it returns. It takes part once it has called
`os.wait_for_shutdown()`, waited for a connection, called `shutdown()` itself or
opened `os.shutdown_signal()`. Use that to save something at the end:

```hew,no_run
import std.os;

actor Store {
    receive fn save() -> i64 {
        3
    }
}

fn main() {
    let store = spawn Store;
    os.wait_for_shutdown();
    println(f"saved {store.save().expect("save")} entries");
}
```

A daemon can call `os.wait_for_shutdown()` in `main` to wait for a signal or
a call to `shutdown()`. The call returns immediately once Close takes effect.
It leaves default signal handling active. A task or actor waiting only to
observe Close allows the program to finish after `main` has returned.
`exit(code)` exits immediately and skips queued work and stop hooks. Both
`exit` and `shutdown(code:)` take an `i64`.

An actor that should never keep the program open, such as a cache refresher
that sleeps forever, is marked `#[background]`. When everything else is done it
is cancelled quietly and the exit status is unaffected.

If a program seems not to end, send it SIGQUIT (Ctrl-\ at a terminal): it
prints what is holding it open, one line per actor with its handler and what
it waits on, for example `hew:   Refresher#3 handler refresh: sleeping, wakes
in 58m, 2 queued`. If a program is still running after Ctrl-C, it prints what
it waits for, such as `hew: stopping; finishing 2 actors (no deadline). Signal
again to end now.` That is work an actor had accepted, a `main` that takes part
in the stop, or a `defer` or stop hook that takes longer than a second. Press
Ctrl-C a second time to end the program at once. A program that has called
`os.wait_for_shutdown()` can still ask a question before it stops.

**Deploying.** A platform ends a service that outlasts its grace period with
SIGKILL, which skips every stop hook, so the whole stop has to fit inside the
grace period. Three settings share the budget:

- `HEW_SHUTDOWN_WITHIN` bounds the finishing of accepted work after a signal.
  Past it, Hew cuts what is still running, `main` included. It does not bound
  a `defer` that is running, or the stop hooks that follow.
- `stop:` on a supervised child bounds that child's stop hook. A child with
  `stop: none`, or with no clause, and every unsupervised actor, may take as
  long as its hook needs, so a hook that can be slow belongs to a supervised
  child with a bound.
- A program that observes the signal itself through `os.shutdown_signal()` and
  then calls `shutdown` is not signal-requested, so `HEW_SHUTDOWN_WITHIN` does
  not apply. It passes its own `within:`, below the grace period.

The deadline, the bounded stops and the unbounded ones that remain must sum to
less than the grace period. A value that is not a duration, such as `25`
without a unit, stops the program at start-up with a message that names the
variable. A service that runs under a supervisor script or a container
entrypoint starts the Hew binary with `exec`, so the signal reaches it.

```text
# systemd unit
[Service]
ExecStart=/usr/local/bin/api
Environment=HEW_SHUTDOWN_WITHIN=20s
KillSignal=SIGTERM
TimeoutStopSec=30s

# Kubernetes pod spec
spec:
  terminationGracePeriodSeconds: 30
  containers:
    - name: api
      image: registry.example/api:1.4
      command: ["/usr/local/bin/api"]
      env:
        - name: HEW_SHUTDOWN_WITHIN
          value: "20s"
```

Leave several seconds between the deadline and the grace period for the stop
hooks that run after the cut. The specification is §5.9 of HEW-SPEC-2026.

### Ship a service in a container

A Hew program is one executable that needs only the C library, so its image
can hold little else. This service reads its port from the environment,
answers a health check, and leaves its loop when the platform sends SIGTERM:

```hew,no_run
import std.net;
import std.net.http.server as http;
import std.os;

fn main() fails net.NetError {
    let port = os.env("PORT") ?? "8080";
    let server = http.listen(f"0.0.0.0:{port}")?;
    println(f"listening on {port}");
    for req in server.incoming() {
        let reply = match req.path() {
            "/healthz" => "ok",
            path => f"hello from {path}",
        };
        // A client that has already gone is no reason to stop serving.
        let _ = req.respond(200, reply);
    }
    println("stopped");
}
```

Listen on `0.0.0.0`: a server on `127.0.0.1` cannot be reached from outside
its container. The `Dockerfile` beside `hew.toml` builds the program in the Hew
image and copies it into a small one:

```text
FROM ghcr.io/hew-lang/hew AS build
COPY . .
RUN ["hew", "build", "--release", "-o", "app"]

FROM gcr.io/distroless/cc-debian13
COPY --from=build /work/app /app
ENV HEW_SHUTDOWN_WITHIN=8s
EXPOSE 8080
ENTRYPOINT ["/app"]
```

List `target`, `.hew` and `.git` in `.dockerignore`. Then build it, run it and
stop it:

```sh
docker build -t hello .
docker run -d --name hello -p 8080:8080 hello
curl localhost:8080/healthz
docker stop hello
docker logs hello
```

The log ends with `stopped`: `docker stop` waits 10 seconds before it kills the
program, and `HEW_SHUTDOWN_WITHIN` keeps the stop inside that. The second image
must carry a glibc at least as new as the one in the image that built the
program, which is Ubuntu 24.04. Debian 13 and Ubuntu 24.04 do, Debian 12 does
not, and Alpine has no glibc.

### Own a resource with an actor

Keep a file, socket, or other non-sendable value inside one actor. Open it in
the actor's startup code, send ordinary data in messages, and release it when
the actor stops. The resource never crosses an actor boundary; callers share
the actor handle instead.

```hew
actor FileWriter {
    // Stand-in for the private descriptor of a file or socket.
    var descriptor: i64 = -1;

    #[on(start)]
    fn open() {
        descriptor = 7;
    }

    receive fn write(line: string) {
        println(f"sink {descriptor}: {line}");
    }

    #[on(stop)]
    fn close() {
        println(f"closed sink {descriptor}");
        descriptor = -1;
    }
}

fn main() {
    let writer = spawn FileWriter { descriptor: -1 };
    let _ = writer.write("service started");
}
```

Do not put the sink or socket in a message. Give every operation that needs it
a `receive fn` on its owning actor, then send the operation's sendable inputs.
Replace the stand-in assignments and prints with the library operations that
open, use, and close the real resource.

### #[on(crash)] hook

The hook and a caller matching `ActorError.Trapped(info)` can both inspect
`info.stage`. A delivery starts in `DeliveryStage.BeforeHandler` when an
interceptor runs. Refusal cleanup stays there. The handler runs in
`InHandler`, and its normal return puts the remaining interceptor code in
`AfterHandler`. A lifecycle or system fault has `stage: .None`. If a failed
child start traps the spawning handler, the parent sees `InHandler` while
the child's own start failure has no stage. When constructing a `CrashInfo`
literal for a fault outside a delivery, include `stage: .None`.

```hew
import std.failure.{CrashInfo, CrashAction};

actor Risky {
    var n: i64 = 0;
    #[on(start)]
    fn boot() {
        n = 1;
    }
    #[on(crash)]
    fn on_fail(info: CrashInfo) -> CrashAction {
        CrashAction.Restart
    }
    receive fn fail() {
        panic("forced crash")
    }
    receive fn value() -> i64 {
        n
    }
}

supervisor App {
    strategy: one_for_one;
    intensity: 5 within 60s;
    child worker: Risky { n: 0 };
}

fn main() {
    let app = spawn App;
    let worker = app.worker;
    let _ = worker.fail(); // the Err completion makes the crash pending
    restarted(worker);
    let v = worker.value(); // the retained role handle resolves its replacement
    match v {
        .Ok(x) => println(f"n={x}"),
        .Err(_) => println("failed"),
    }
}
```

`#[on(crash)]` runs for a supervised child after a crash. Return
`CrashAction.Restart` to request a replacement, or `CrashAction.GiveUp` to
leave the role stopped. A child the hook gives up on, like a `temporary` child
that crashes, stays down without failing the run: the program asked for it. `restarted(role)` waits until that role is live again
or permanently gone. The retained role handle resolves the current incarnation
after a restart, and the replacement starts from the child declaration and
configuration.

### Starting supervised members

Declare a `children` set to start actors under a supervisor as work arrives.
A set starts empty unless you give it a count. Write
`children workers: Worker count: 4;` to start four workers without keys.
Supply a key template before the count when the workers need keys.

```hew
actor Job {
    let id: i64;
    receive fn read() -> i64 { id }
}

supervisor Jobs {
    children workers: Job { id: 0 } count: 4 restart: permanent;
    children active: Job max: 1;
}

fn main() {
    let jobs = spawn Jobs;
    let first = spawn jobs.active { id: 1 }.expect("first job");
    let attempt = spawn jobs.active { id: 2 };
    match attempt {
        .Err(.Full(keys)) => {
            stop(first);
            stopped(first);
            let second = keys.retry().expect("start after stop");
            println(second.read().expect("read"));
        },
        _ => panic("expected a full set"),
    }
    stop(jobs);
    stopped(jobs);
}
```

Keep the actor handle returned by a successful start. The set is a local
`Children<Job>` handle that can be wired to a sibling. It has no index or
`get` operation. Its `len()` changes as members join and leave. Without
`max:`, only the supervisor's available memory limits membership. Explicit
sizes range from 0 to 2,147,483,647. If you specify both `count:` and
`max:`, the initial count must fit the maximum. Use `count: 0` for an empty set
and `max: 0` to refuse all starts.

Supervisor limits can depend on construction parameters. For example,
`intensity: retries + 1 within 250ms;` sets a sub-second restart window.
A child can use `stop: 2 * grace` and a set can use `count: n max: n * 2`.
A restart count must be non-negative and a window must be positive. The
compiler checks constant values. An invalid computed size or restart
budget fails construction before any child starts.

When there are no keys to supply, you can write `spawn farm.jobs {}`.
For a direct actor spawn, omit empty braces and write `spawn Job`.

A start returns `Result<Job, StartError>`. If the set is full, `Full(keys)`
returns the supplied keys in a sealed value. If the supervisor starts
stopping before the member joins, even during `init`, the result is
`Stopping(.Some(keys))` while the keys can still be replayed. This includes
starts refused before construction and starts of restartable members.
Once a temporary member takes its keys, shutdown gives `Stopping(.None)`.
Calling `keys.retry()` consumes the sealed value. Dropping it releases
the keys. A fault in the member's own `init` gives `Faulted(info)` and
frees the slot. A sink held by that member faults its pipe after any
queued values drain.

A member's `init` does not hold up its supervisor. While it runs, other
starts complete and crashed siblings restart, and the `init` can start
other members of the same supervisor or wait for a sibling's restart. The
member joins the set between the supervisor's turns; one whose `init`
returns during a group restart joins the rebuilt group afterwards. A
declared child's `init` is different: the supervisor builds declared
children one at a time, so a member start that such an `init` waits for
cannot join until the `init` returns. The supervisor then waits, idle. A
stop of that supervisor or of one above it answers the start `Stopping`, and
the `init` finishes. Terminating the supervisor or an ancestor, or shutting
the program down, cancels the `init`. If nothing ends the wait, the program
cannot finish and reports a stall at its end.

Set members default to `temporary`. A temporary handle names one incarnation.
A `permanent` or `transient` handle follows replacements, so all its keys must
support copying. Stopping or terminating a transient member retires it.
A member fault affects only that member and spends from the shared budget.
For a singleton fault, each set occupies one declaration position. A group
restart stops all members of the selected sets in reverse start order and
brings back only the members whose policy calls for a restart.

### Restart delays

Import `std.restart` and select an exponential delay on the supervisor:

```hew
import std.restart;

actor Worker {
    receive fn fail() { panic("worker failed"); }
}

supervisor App {
    strategy: one_for_one;
    intensity: 5 within 60s;
    backoff: restart.exponential(initial: 100ms, maximum: 5s);
    child worker: Worker;
}

fn main() {
    let app = spawn App;
    let worker = app.worker;
    let _ = worker.fail();
    restarted(worker);
    stop(app);
    stopped(app);
}
```

The first crash waits 100 milliseconds. Repeated crashes double the delay up
to five seconds. Each child role, nested supervisor or member of a `children` set keeps its
own delay. After a replacement runs without failure for the existing restart
window, its next crash starts at the initial delay again. Waiting for recovery
does not count as healthy execution, and the restart budget still applies.
The policy expression runs once when the supervisor is constructed and may
use its configuration parameters. Stopping the supervisor cancels pending
delays. `maximum` is optional and defaults to 30 seconds; the delay never drops below
`initial`, so `restart.exponential(initial: 1m)` waits one minute each time. Without `backoff`, a
crashed child restarts immediately and only the restart budget limits a crash
loop.

A child can replace its supervisor's policy with its own `backoff:` clause,
beside `restart:` and `stop:`. `restart.immediate()` switches the delay off for
one child:

```hew
import std.restart;

actor Client {
    let url: string;
    receive fn fail() { panic("upstream failed"); }
}

actor Cache {
    receive fn fail() { panic("cache failed"); }
}

supervisor Gateway(url: string) {
    strategy: one_for_one;
    intensity: 10 within 60s;
    backoff: restart.exponential(initial: 100ms, maximum: 5s);
    child upstream: Client { url } restart: permanent backoff: restart.exponential(initial: 1s, maximum: 1m);
    child cache: Cache restart: permanent backoff: restart.immediate();
}

fn main() {
    let gateway = spawn Gateway { url: "https://example.com" };
    let _ = gateway.cache.fail();
    restarted(gateway.cache);
    stop(gateway);
    stopped(gateway);
}
```

`upstream` waits one second after its first crash and doubles to a minute;
`cache` restarts at once. A child without a clause uses the supervisor's
policy, and every child still draws on the supervisor's one restart budget.

### Stopping a supervised tree

A supervisor stops its children in reverse start order, one at a time. The
start order is declaration order adjusted by `wired_to`, so a child stops
before the sibling it is wired to, and its stop hook can still call that
sibling. The same order applies to `stop(sup)`, to a group restart and to the
program's end:

```hew
actor Store {
    receive fn get() -> i64 { 7 }

    #[on(stop)]
    fn finish() { println("stop store"); }
}

actor Front {
    let store: Store;

    #[on(stop)]
    fn wind() {
        match store.get() {
            .Ok(n) => println(f"stop front: its store still answers {n}"),
            .Err(_) => println("stop front: its store is already gone"),
        }
    }
}

supervisor Service {
    child front: Front wired_to: { store };
    child store: Store;
}

fn main() {
    let service = spawn Service;
    stop(service);
    stopped(service);
}
// Output:
// stop front: its store still answers 7
// stop store
```

`wired_to: { store }` gives `front` the supervisor's `store` in its field of
that name. Write `key: sibling` when the names differ; a key can also be a
parameter of the child's `init`.

`front` is declared first but starts after `store`, so it stops first. A
child with a `stop:` clause is terminated when its bound passes; a child
without one may take as long as its hook needs.

`stopped(role)` waits for the most recent incarnation of the role that began
to end, whether it was stopped, crashed or quit by itself, and returns once
that incarnation's hooks have finished. It never waits for the replacement, so
`stop(worker); restarted(worker); stopped(worker);` returns at once. To wait
for a live incarnation's future end, monitor it. The full table of what calls,
waiters, monitors and links see while an actor ends is §5.10 of
HEW-SPEC-2026.

### Free functions callable from receive fns

```hew
fn double(x: i64) -> i64 {
    x * 2
}

actor Calc {
    var acc: i64 = 0;
    receive fn apply(n: i64) -> i64 {
        acc = acc + double(n);
        acc
    }
}

fn main() {
    let calc = spawn Calc { acc: 0 };
    let r = calc.apply(5);
    match r {
        .Ok(v) => println(f"acc={v}"),
        .Err(_) => println("ask failed"),
    }
}
```

Put logic shared between actors in top-level free functions and call them from receive fns.

### Actor methods

A plain `fn` in an actor body is an actor method: a helper over that actor's own state, with the same bare field access a handler has. Call it by bare name from the actor's receive fns, lifecycle hooks, `init`, and sibling methods.

```hew
actor Counter {
    var count: i64 = 0;
    fn next() -> i64 {
        count + 1
    }
    receive fn increment() {
        count = next();
    }
}
```

From outside the actor, call a `receive fn` through its handle. A private
actor method has no mailbox slot. Inside a handler, an eager callback such
as `items.map(|x| price(x))` can call `price` if it and the methods it calls
only read state and complete without suspension. An ordinary function can
also forward the callback to a synchronous consumer.

You can assign the callback's result to an actor field. For example,
`prices = items.map(|x| price(x));` finishes the mapping before it replaces
`prices`. A lazy adapter such as `items.into_iter().map(|x: i64| price(x))`
holds its callback until consumed. The compiler must be able to see that
consumption finishes on this turn before any suspension or state change.

The callback captures an independent snapshot of each field the method
reads. Even in a `move` closure a field used only by the method needs a
snapshot. To use an affine resource, call the method directly on the
actor's turn and pass its result to the callback. If you explicitly move a
resource field into a closure, evaluate any fallible arguments first so
`?` cannot leave the field empty. For a stored or returned closure, a fork,
a generator, a lambda actor or a `select` source, compute
the method's result on the turn and capture that result.

Inside the actor the bare name is the method, even when the module declares or imports a function with that name. A method may not take the name of one of the actor's fields; a `receive fn` may.

### Actor-to-actor messaging

```hew
actor Worker {
    let id: i64;
    receive fn work(n: i64) -> i64 {
        n * id
    }
}

actor Manager {
    var worker: Worker;
    receive fn dispatch(n: i64) -> i64 {
        let r = worker.work(n);
        match r {
            .Ok(v) => v,
            .Err(_) => -1,
        }
    }
}

fn main() {
    let w = spawn Worker { id: 3 };
    let m = spawn Manager { worker: w };
    let r = m.dispatch(7);
    match r {
        .Ok(v) => println(f"result={v}"),
        .Err(_) => println("failed"),
    }
}
```

Spawn the dependency first, pass it into the dependent actor's spawn, store it in a field typed with the dependency's own name, and call `dep.method(...)` from a handler. Asking another actor yields `Result<R, ActorError<E, Req>>` like any ask.

### Lambda actors — `actor |params| { .. }`

An `actor |params| { .. }` expression declares an actor with no source name.
Its captures become the actor's state, its body becomes its one handler, and
it evaluates to an `actor(Msg) -> Reply` handle, which mirrors an `fn` type.

```hew
fn main() {
    let factor = 3;
    let scale = actor |n: i64| -> i64 {
        return n * factor;
    };
    match scale(7) {
        .Ok(v) => println(v),
        .Err(_) => println("the call failed"),
    }
    stop(scale);
    stopped(scale);
}
```

Calling the handle is the completion call: it waits for the handler and yields
`Result<R, ActorError>`, as for an infallible named handler. A
multi-parameter lambda is called with one argument per parameter.

Captured ordinary values are independent snapshots, and affine resources
transfer their ownership. Assignments and mutating calls in the handler infer
mutable state fields. The actor's field starts from the captured value; the
enclosing binding can be `let` and never changes.

```hew
fn main() {
    let total: i64 = 0;
    let add = actor |n: i64| -> i64 {
        total += n;
        total
    };
    let _ = add(5);
    match add(7) {
        .Ok(sum) => println(sum), // 12
        .Err(_) => println("the call failed"),
    }
    println(total); // 0: main's own value
    stop(add);
    stopped(add);
}
```

The only way to read that state back is a reply. A lambda actor has one
handler, so give it an enum message when it offers several operations:

```hew
enum Tally {
    Add(i64);
    Get;
}

fn main() {
    let count: i64 = 0;
    let tally = actor |m: Tally| -> i64 {
        match m {
            .Add(n) => {
                count += n;
                count
            }
            .Get => count,
        }
    };
    let _ = tally(Tally.Add(3));
    let _ = tally(Tally.Add(4));
    match tally(Tally.Get) {
        .Ok(n) => println(f"tally = {n}"), // tally = 7
        .Err(_) => println("tally is gone"),
    }
    stop(tally);
    stopped(tally);
}
```

Writing a capture the prefix does not name is a compile error, even when the
enclosing binding is a `var`: the actor's copy is never the caller's variable,
so the write could not reach it.

An `actor(Msg) -> Reply` handle is an ordinary value. Store it in a record field or a
`Vec` and call it where it is stored; a handle read out of a collection is
borrowed, and the call addresses the actor through the borrow without taking
it. `stop(handle)` requests its termination, and `stopped(handle)` waits for
terminal cleanup, including a stop someone else requested.

Both delivery views apply to a lambda handle. `mailbox(handle)` submits one
way, so it accepts only a lambda that owes its caller nothing; a lambda that
returns a value is refused there, and the handle itself is how you wait for
the reply. `handle(msg)` waits for completion and returns the `Result`; a
lambda handle has no `.send` method. `policy(handle, on_full: .Reject)`
completes like the handle but refuses instead of waiting for room. A lambda
actor declares no mailbox, so it has the default bounded mailbox and both
views wait for room unless they say `.Reject`.

```hew
fn main() {
    let log = actor |line: string| {
        println(line);
    };
    let inbox = mailbox(log);
    let _ = inbox("queued");
    stop(log);
    stopped(log);
}
```

A lambda that captures its own handle is refused (`E_RECURSIVE_LAMBDA_ACTOR`):
the handle and the state seat it would live in own each other. Declare a named
actor when a handler needs to reach its own actor — inside a named actor's
body, `self` is that handle.

### Avoid reference cycles in actor state

Hew has no cycle collector and no weak reference for sendable strong handles.
If one actor's state owns a strong handle to a second actor and the second
actor's state owns a strong handle back, dropping every outside handle leaves
both reference counts above zero. Both actors and every value reachable from
their state then leak.

The leak is silent: there is no compiler diagnostic and no runtime warning.
Break the ownership cycle by storing a stable actor id and looking up a strong
handle only when it is needed. For named local actors, store the non-owning
actor handle shown above instead of a strong handle. Keep ownership flowing in
one direction when neither form is available.

Use `Weak<T>` for graph back-edges; a cycle made entirely of `Rc<T>` values
retains every member.

### Timers and scheduling — sleep and sleep_until

Hew provides two blocking/suspending timer builtins backed by a single
hierarchical timer wheel. The wheel is tickless — the scheduler thread parks
until the next deadline and never spins when no timers are armed.

**`sleep(d: duration)`** — suspend for a duration. Inside an actor handler
the actor suspends cooperatively and the worker is freed for other actors;
ordinary helper calls inherit their execution context. There is no actor-only
await spelling for timers.

```hew
actor Ticker {
    receive fn run(count: i64) {
        var i = 0;
        while i < count {
            sleep(5ms);
            println(f"tick {i}");
            i = i + 1;
        }
    }
}

fn main() {
    let t = spawn Ticker;
    let _ = t.run(3);
    stop(t);
    stopped(t);
    // tick 0
    // tick 1
    // tick 2
}
```

**`sleep_until(target: instant)`** — suspend until a monotonic `instant`.
Returns immediately if `target` is already in the past. Combine with
`instant.now()` and duration arithmetic to build deadline-bounded loops:

```hew
fn main() {
    let t0 = instant.now();
    let deadline = t0 + 50ms;
    // ... do some work ...
    sleep_until(deadline);    // waits only the remaining time
    let elapsed = t0.elapsed();
    println(elapsed.millis() >= 45);   // true
}
```

A handler that waits on a deadline releases its worker, so sibling actors
keep running while the timer is armed. Two workers napping for the same
interval finish in about one interval, not two:

```hew
actor Sleeper {
    receive fn nap() -> i64 {
        sleep_until(instant.now() + 300ms);
        1
    }
}

fn main() {
    let a = spawn Sleeper;
    let b = spawn Sleeper;
    let start = instant.now();
    let first = fork a.nap();
    let second = fork b.nap();
    let _ = await first;
    let _ = await second;
    println(start.elapsed().millis() < 500);   // true, not the 600 ms two naps would take
}
```

**Duration literals:** `10ms`, `2s`, `0.25s`, `1.5ms`, `1ns`, `1us`. A unit
suffix is required. Decimal values are exact at compile time: `0.25s` equals
`250ms`, with no floating-point rounding. A fraction smaller than a whole
nanosecond, such as `0.1ns`, is rejected. Runtime counts use explicit
constructors such as `duration.from_millis(count)`.

These produce a `duration` value. `instant + duration` and `duration + instant`
both produce a new `instant`. Timeouts in the networking APIs take `duration`,
so write `connection.set_read_timeout(250ms)`. Networking APIs with a
millisecond C ABI round positive fractions upward at that boundary.

**Timer model:** `sleep`, `sleep_until`, actor timers and I/O timer entries retain
nanosecond deadlines in a shared, tickless timer wheel. Its millisecond buckets
index timers without rounding their deadlines. Linux 5.11+ and macOS/FreeBSD
use high-resolution OS waits; older Linux kernels and Windows round waits up
to milliseconds. The deterministic driver and guest host clock protocol also
use milliseconds. Actual wake-up lateness depends on the OS and scheduler load;
a nanosecond deadline does not promise nanosecond wake-up accuracy.

On native targets, arming or cancelling a timer takes constant time regardless
of how many timers are pending. Stopping an actor cancels its timers in time
proportional to the number it owns.

### One-shot timers

`mailbox(self, after: delay).flush()` schedules a call to the actor's own
`flush` handler. If a `block` mailbox is full when the timer fires, the timer
holds the message until a slot opens. The actor can keep processing messages.
Call `timer.cancel()` to withdraw a message before admission. Dropping the
handle leaves the timer armed. Stopping the actor releases any held message.

Use `mailbox(self, after: delay, on_full: .Reject).flush()` to skip a delivery
that would wait for room. The runtime counts these skips separately from
refusals by an `overflow: fail;` mailbox. With `HEW_OBSERVE=hot`, look for
`timer_rejected_total` and `timer_refused_total` in `observe.scrape()`.
The destination still applies `drop_new`, `drop_old` and `coalesce` as declared.

### Periodic receive handlers — `#[every(duration)]`

`#[every(duration)]` marks a zero-argument `receive fn` as periodic. The timer
starts when the actor is spawned and repeats until the actor stops. Intervals
may be any positive whole number of nanoseconds. Each handler can have one pending
tick, held for capacity or queued in the mailbox. While it is pending, the
runtime drops further ticks for that handler. Later ticks stay on the original
schedule, at whole multiples of the interval after spawn.

```hew
actor Pulse {
    var count: i64 = 0;

    #[every(50ms)]
    receive fn tick() {
        count = count + 1;
    }

    receive fn total() -> i64 {
        count
    }
}

fn main() {
    let p = spawn Pulse { count: 0 };
    sleep(250ms);
    let r = p.total();
    match r {
        .Ok(n) => println(f"ticks={n}"),
        .Err(_) => println("ask failed"),
    }
}
```

Periodic handlers preserve the actor's single-threaded state model: a tick never
runs concurrently with another receive handler on the same actor. It is just a
separate mailbox dispatch armed by the runtime timer.

Periodic handlers keep ticking after `main` returns for as long as other work
holds the program open. For example, if a worker sleeps or yields while
handling an ordinary message, a second actor keeps ticking even if the worker
has a tick queued too. Once that work finishes, a running tick can finish
and queued ticks cannot keep the program alive. When a shutdown request
closes admission, every pending periodic entry is cancelled, including an
entry that is already due but has not yet been claimed. A callback already
claimed runs to completion.

### Cancellable long-running work in actor handlers

A receive handler runs to completion before the actor observes the next message.
If a handler writes `while running { sleep(...) }` and expects another receive
handler to set `running = false`, the stop message cannot be dispatched until
the loop exits. Use a periodic receive handler and a flag instead:

```hew
actor Worker {
    var running: bool = true;
    var ticks: i64 = 0;

    #[every(25ms)]
    receive fn tick() {
        if !running {
            return;
        }
        ticks = ticks + 1;
    }

    receive fn halt() {
        running = false;
    }

    receive fn total() -> i64 {
        ticks
    }
}

fn main() {
    let worker = spawn Worker { running: true, ticks: 0 };
    sleep(150ms);
    let _ = worker.halt();
    sleep(150ms);
    let r = worker.total();
    match r {
        .Ok(n) => println(f"ticks={n}"),
        .Err(_) => println("ask failed"),
    }
}
```

Here `receive fn halt()` is a user-defined actor message, and it is the flag
flip, not the actor's death. It is unrelated to the `#[on(stop)]` lifecycle
hook, which is a plain `fn` invoked when the actor is tearing down. The
`sleep_loop_blocks_mailbox` lint warns on the mailbox starvation shape where a
receive handler loops around `sleep`/`sleep_until` without an in-loop exit path.

The handler above is named `halt` for its application-level flag change. A
`receive fn stop()` is also allowed; the lifecycle operation is `stop(worker)`.
It requests a graceful stop and returns immediately, whether called inside or
outside the actor. `stopped(worker)` waits for terminal cleanup, while
`terminate(actor)` requests cancellation. After `stop(self)`, the current
handler finishes and queued messages drain before `#[on(stop)]` runs.
`stopped(worker)` does not raise an actor's original crash again: the crash
was reported when it happened and still counts toward the exit status. The
wait finishes after terminal cleanup. A fault from a stop or crash hook, or
from releasing actor state, does not pass to the waiting caller either:
`stopped` returns, and monitors and links see the actor end as a crash.

`stopped` returns how the actor ended, as a `DownReason`: `Stopped` after a
stop that finished (including `stop(self)`), `Terminated` after `terminate` or
a cut, and `Crashed(kind)` after a crash. A supervisor that gave up on a child reads
`Crashed(CrashKind.Fault)`. A statement that only waits ignores the value.
Name the type by importing it from `std.link_monitor`:

```hew
import std.link_monitor.{DownReason};

actor Worker {
    receive fn work() -> i64 {
        return 1;
    }
}

fn main() {
    let worker = spawn Worker;
    terminate(worker);
    match stopped(worker) {
        DownReason.Stopped => println("worker finished"),
        DownReason.Terminated => println("worker was cut short"),
        _ => println("worker crashed"),
    }
}
// stdout: worker was cut short
```

### Accepting connections and reading in a handler

Import `std.net` and use `let listener = net.listen("127.0.0.1:0")?;`
in a function that can propagate `net.NetError`. Port zero lets the OS
pick a free port. Read it with `listener.local_port()`. To bound the wait
for a client, call `listener.accept(timeout: 3s)`.

`listener.accept()` and `conn.recv()` are plain suspending calls. They park the
calling coroutine on the reactor while other actors can run; adding `await`
is not a switch from blocking I/O to coroutine I/O. Use the declared return
type to handle failures, and `fork` when the operation should run concurrently.

See [the network module](../std/net/net.hew) for the current operations and
[the suspension contract](specs/HEW-SPEC-2026.md#40-suspension-normative).

## State machines

### Declaring a machine: events, states, transitions

A machine holds one state from a closed set and evaluates typed events against
transition rules. The body contains members: the `events`
header, the `state` declarations, the `on` rules, and an optional `default`.

States, events and outputs hold only data. A step needs an independent copy
of each payload, so a field cannot hold a trait object such as `dyn Shape`,
a function such as `fn() -> i64` or a generator. It also cannot contain a resource,
a linear or opaque value, or a handle such as an actor reference. The checker
follows fields and type arguments through records, enums, collections,
`Option` and `Rc`. It reports `E_MACHINE_DECLARATION` at the field even if
the machine never steps. For example, keep a connection in the actor that
steps the machine and store `connection_id: i64` in the state.

```hew
machine Counter {
    events { Inc; Reset; }

    state Zero;
    state NonZero { value: i64; }

    on Inc: Zero => NonZero { value: 1 }
    on Inc: NonZero => NonZero reenter { value: state.value + 1 }
    on Reset: NonZero => Zero;

    default { state }
}

fn main() {
    var counter: Counter = .Zero;
    let _ = counter.step(.Inc).expect("machine step failed");
    let _ = counter.step(.Inc).expect("machine step failed");
    let _ = counter.step(.Inc).expect("machine step failed");
    println(counter.state_name());            // NonZero
    match counter {
        .Zero => println("is zero"),
        .NonZero { value } => println(f"value={value}"),   // value=3
    }
    let _ = counter.step(.Reset).expect("machine step failed");
    println(counter.state_name());            // Zero
}
```

A machine is a value type, so `step()` mutates in place and its receiver must
be a `var`. `step(event, limit: 1024)` returns a fallible report; the limit
defaults to 1024. Handle or propagate errors, then bind the report
(`let report = ...`)
or discard it deliberately (`let _ = ...`). Every `(state, event)` cell must be
covered or it is a compile error; `default { state }` makes the uncovered ones
a no-op stay.

> **Why `default` is a blanket catch-all, and what that costs you.** Without
> `default`, every `(state, event)` pair not covered by an explicit `on`
> rule is a compile error — this is what makes a machine an exhaustive
> state/event matrix instead of an ad-hoc set of handlers. `default { state }`
> exists because most machines have far more legal no-op transitions
> (an `Ajar` door ignoring a second `Open`) than meaningful ones, and
> writing every one of those out by hand is pure noise. The trade-off:
> `default` is all-or-nothing per machine, not per state. Adding it makes
> every currently-unlisted `(state, event)` pair a silent stay — including
> ones you meant to leave unhandled as a genuine error (a `Withdraw` event
> reaching a `Closed` account, say). To silence one event rather than every
> gap, write a wildcard-source rule instead of `default`:
> `on Bump: _ => _ { state }` keeps the state for `Bump` in every state
> (reporting `Taken`, not `Ignored`), while every other event stays
> exhaustive. A rule for a specific source state takes priority over the
> wildcard, so `on Bump: Dead => ...` can still give one state its own
> behaviour.

### Transition heads: the source is a pattern, the target is a state name

`on Event: Source => Target` reads symmetrically, but the two sides are
different grammatical things.

The **source** is a pattern matched against the machine's current state. It is
never evaluated and has no expected type. Write it bare (`Off`) or as the
wildcard `_`. A leading `.` is rejected there:

```
on Toggle: .Off => .On;
           ^ error: a machine transition source state is a pattern and cannot be
             written with a leading `.`
```

The **target** is a state name in the machine's own namespace, resolved against
its `state` declarations. It is not an enum variant, so it takes no dot:

```hew
machine Switch {
    events {
        Toggle;
    }

    state Off;
    state On;

    on Toggle: Off => On;
    on Toggle: On => Off;
}

fn main() {
    var switch: Switch = .Off;
    let _ = switch.step(.Toggle).expect("machine step failed");
    println(switch.state_name()); // On
}
```

Outside the machine — constructing a value, matching one — a state *is* an enum
variant and takes the usual contextual dot: `var switch: Switch = .Off;`,
`.NonZero { value } => ...`. With no expected type, qualify it:
`var switch = Switch.Off;`. A bare `Off` there is `E_BARE_VARIANT_EXPR`.

### Transition bodies: `state` and `event`

A rule head already says which state the transition produces, so the body says
only what the head cannot. Two names are bound inside it: `state` is the source
state's fields, `event` is the incoming payload. `self` is the receiver of an
actor or a method and is not bound here; writing it is refused with
`E_MACHINE_SELF`.

There are three body forms:

- A **unit target takes no body**: `on Reset: NonZero => Zero;`.
- A **fielded target takes the field list**, with the target elided:
  `on Inc: Zero => NonZero { value: 1 }`. The braces hold field initializers,
  nothing else.
- An **expression body** computes the state value. Use it when the rule also
  emits outputs, when the target is the wildcard `_`, or for the identity
  `{ state }` that keeps a fielded state unchanged.

Repeating the target inside its own body — `=> NonZero { NonZero { value: 1 } }`,
`=> Zero { .Zero }`, `=> Zero { Counter.Zero }` — is refused with
`E_MACHINE_REDUNDANT_TARGET`.

### Event payload access

```hew
machine Acc {
    events {
        Add { n: i64; }
    }

    state Seed;
    state Total { sum: i64; }

    on Add { n }: Seed => Total { sum: n }
    on Add: Total => Total reenter { sum: state.sum + event.n }
}

fn make_add(n: i64) -> Acc.Event {
    Acc.Event.Add { n: n }
}

fn main() {
    var acc: Acc = .Seed;
    let _ = acc.step(make_add(5)).expect("machine step failed");
    let _ = acc.step(make_add(7)).expect("machine step failed");
    match acc {
        .Seed => println("seed"),
        .Total { sum } => println(f"sum={sum}"), // sum=12
    }
}
```

The head binding `on Add { n }: ...` names the payload fields for the whole
rule, so the guard and the body both read `n`:
`on Add { n }: Seed => Total when n > 0 { sum: n }`. `event.n` is the equivalent
spelling without it. The compiler generates a
companion event type `{MachineName}.Event` you can name in signatures and construct
with `Acc.Event.Add { n: 1 }`.

### State field holding a Vec

A state field can own a heap value. Read the previous one out of `state`, work
on it, and produce the new state:

```hew
machine Log {
    events {
        Append { item: i64; }
        Clear;
    }

    state Empty;
    state Filled { items: Vec<i64>; }

    on Append { item }: Empty => Filled { items: [item] }
    on Append { item }: Filled => Filled reenter {
        var next = state.items;
        next.push(item);
        Filled { items: next }
    }
    on Clear: Filled => Empty;

    default { state }
}

fn main() {
    var log: Log = .Empty;
    let _ = log.step(.Append { item: 10 }).expect("machine step failed");
    let _ = log.step(.Append { item: 20 }).expect("machine step failed");
    match log {
        .Empty => println("empty"),
        .Filled { items } => {
            println(f"count={items.len()}"); // count=2
            println(f"first={items[0]}"); // first=10
        }
    }
}
```

### Emitting outputs

An `emits` header declares a typed output vocabulary, separate from the inputs.
`emit` appends a value to the report's `outputs`; the surrounding application
interprets them and does the actual work, since a transition body is pure.

```hew
machine Meter {
    events {
        Reading { value: i64; }
    }
    emits {
        Alarm { value: i64; }
    }

    state Watching { peak: i64; }

    on Reading: Watching => Watching when event.value > state.peak {
        emit Alarm { value: event.value };
        Watching { peak: event.value }
    }
    on Reading: Watching => Watching {
        state
    }
}

fn main() {
    var meter: Meter = .Watching { peak: 0 };
    let report = meter.step(.Reading { value: 7 }).expect("machine step failed");
    for output in report.outputs {
        match output {
            .Alarm { value } => println(f"alarm at {value}"), // alarm at 7
        }
    }
    let quiet = meter.step(.Reading { value: 3 }).expect("machine step failed");
    println(f"outputs={quiet.outputs.len()}"); // outputs=0
}
```

A state may also declare `entry` and `exit` hooks, which see the same `state`
and `event` bindings and may emit. A transition that changes state runs exit,
body, then entry; a fixed same-state rule runs only its body unless it says
`reenter`.

### Wildcard transitions and if-expression bodies

```hew
machine Conn {
    events {
        Start;
        Bump;
        Kill;
    }

    state Idle;
    state Live { hits: i64; }
    state Dead;

    on Start: Idle => Live { hits: 0 }
    on Bump: Live => _ {
        if state.hits + 1 >= 3 {
            Dead
        } else {
            Live { hits: state.hits + 1 }
        }
    }
    on Kill: _ => Dead;

    default { state }
}

fn main() {
    var conn: Conn = .Idle;
    let _ = conn.step(.Start).expect("machine step failed");
    let _ = conn.step(.Bump).expect("machine step failed");
    let _ = conn.step(.Bump).expect("machine step failed");
    println(conn.state_name()); // Live
    let _ = conn.step(.Bump).expect("machine step failed");
    println(conn.state_name()); // Dead
}
```

`_` in the source position matches any state, and `_` in the target position
lets the body choose, so an `if` returning different states is legal there. An
explicit cell rule always wins over a wildcard. Because the target is not known
until the body runs, a `_` target always leaves and re-enters: the source's
`exit` and the result's `entry` hooks run even when the body returns the state
it started in.

### Driving a machine from a function or an actor

```hew
machine Door {
    events {
        Open;
        Close;
    }

    state Shut;
    state Ajar { angle: i64; }

    on Open: Shut => Ajar { angle: 90 }
    on Close: Ajar => Shut;

    default { state }
}

fn drive(door: Door) -> string {
    var local = door;
    let _ = local.step(.Open).expect("machine step failed");
    local.state_name()
}

actor Porter {
    var door: Door = .Shut;

    receive fn accept(event: Door.Event) {
        let _report = door.step(event).expect("machine step failed");
        println(door.state_name());
    }
}

fn main() {
    println(drive(.Shut)); // Ajar
    let porter = spawn Porter;
    let _ = porter.accept(.Open); // Ajar
}
```

Pass machines by value into and out of free functions and mutate a local `var`.
A machine also works as an actor state field or as a field of a mutable record:

```hew
machine Door {
    events { Open; }
    state Shut;
    state Ajar;
    on Open: Shut => Ajar;
    default { state }
}

type House { door: Door; }

impl House {
    fn open(var self) {
        let _ = self.door.step(.Open).expect("machine step failed");
    }
}

fn main() {
    var house = House { door: Door.Shut };
    house.open();
    println(house.door.state_name()); // Ajar
}
```

The receiver must be mutable: a `var` record permits stepping its field, and a
`var self` method can step a field through `self`. Machines can also have
inherent `impl` methods.

### Grouping states: composite states

A `state` block that declares substates is a composite state. It groups them
under one name, holds the rules and hooks they share, and nests exactly one
level. Exactly one substate is marked `initial`: that is where a transition
targeting the group by name lands.

```hew
machine Session {
    events {
        Open;
        Authed;
        Close;
    }

    emits {
        Trace { text: string; }
    }

    state Closed;
    state Kicked;

    state Live {
        entry {
            emit Trace { text: "live" };
        }
        exit {
            emit Trace { text: "done" };
        }
        initial state Authing;
        state Active;

        on Close: _ => Closed;
    }

    on Open: Closed => Live;
    on Authed: Authing => Active;
    on Close: Active => Kicked;

    default { state }
}

fn main() {
    var session: Session = .Closed;
    let _ = session.step(.Open).expect("machine step failed");
    println(session.state_name()); // Authing
    let _ = session.step(.Authed).expect("machine step failed");
    println(session.state_name()); // Active
    let _ = session.step(.Close).expect("machine step failed");
    println(session.state_name()); // Kicked
}
```

`on Close: _ => Closed` inside the block is the group's rule: it applies from
every substate, so adding a fourth substate inherits it. `on Close: Active =>
Kicked` outside the block is `Active`'s own rule and beats the group's — the
position in the file does not matter, only which state the rule names.

The composite's hooks bracket the substates' own. Entering the group runs
`Live.entry` before the substate's `entry`; leaving it runs the substate's
`exit` before `Live.exit`. Moving to a named substate of the same group runs
neither, because the group was never left. A `_` target is the exception: it
leaves the whole active branch and re-enters the result, so `on Stay: Active =>
_ { Active }` runs `Live.exit` and `Live.entry`. Name the target when the group's
hooks must not run.

`hew machine diagram file.hew` shows the authored hierarchy, parallel regions,
initial child descent and scoped transition rules in Mermaid. Use
`--format dot` for Graphviz, or `--format json` for structured states, regions,
guards, actions and hooks. Parent and wildcard rules appear once at their
declared scope. The caller chooses the root state; arrows into initial children
represent the explicit `initial` declarations.

`hew machine list` prints each machine's states, events and transitions as
text, or as JSON with `--format json`. Both commands take a file, or cover the
whole package when you name none.

To try a machine, step it at the `hew eval` prompt:

```text
hew> :load traffic_light.hew
hew> var light = TrafficLight.Red;
hew> let _ = light.step(.Tick);
hew> light
Green
```

To export an SVG:

```sh
hew machine diagram file.hew --format dot > machine.dot
dot -Tsvg machine.dot -o machine.svg
```

### Fixed numbers in a machine: const parameters

A machine can declare `usize` const parameters. They name a fixed value of the
declaration, readable in guards, transition bodies and hooks.

```hew
machine Retry<const MAX: usize = 3> {
    events {
        Fail;
        Reset;
    }

    state Trying { attempts: usize; }
    state Exhausted;

    on Fail: Trying => Trying when state.attempts + 1 < MAX { attempts: state.attempts + 1 }
    on Fail: Trying => Exhausted;
    on Reset: Trying => Trying { attempts: 0 }
    on Reset: Exhausted => Trying { attempts: 0 }
    on Fail: Exhausted => Exhausted reenter;
}

fn main() {
    var retry: Retry = .Trying { attempts: 0 };
    for _ in 0 .. 3 {
        let _ = retry.step(.Fail).expect("machine step failed");
    }
    println(retry.state_name()); // Exhausted
}
```

The default is the value. A machine type annotation has no place to write a
const argument yet, so a const parameter without a default is refused where it
is declared, and rebinding the name inside a machine body is refused too.

## Generics

### Generic function with a trait bound

```hew
trait Named {
    fn name(self) -> string;
}

type User {
    name: string;
}

impl Named for User {
    fn name(self) -> string {
        self.name
    }
}

fn announce<T: Named>(item: T) {
    println(item.name());
}

fn main() {
    announce(User { name: "Bob" });
} // Bob
```

Declare the impl as `impl Trait for Type`, bound the parameter `<T: Trait>`, and call the method on the param. Monomorphized per concrete type.

A type meets a trait only through that impl. When the type already has the method, leave the body empty and the impl uses it:

```hew
trait Labelled {
    fn label(self) -> string;
}

type Card { title: string; }

impl Card {
    fn label(self) -> string { self.title }
}

impl Labelled for Card {}

fn show<T: Labelled>(item: T) { println(item.label()); }

fn main() { show(Card { title: "Ace" }); } // Ace
```

Write a method in the impl when the type has none by that name or you want a different one there. The type's own method also wins over a trait's default body.

### Arithmetic traits (experimental)

Write an explicit impl to give a type an arithmetic operator. For example,
`Add` lets a function add two prices without knowing how a price is stored.

```hew
type Money {
    cents: i64;
}

impl Add for Money {
    fn add(self, other: Money) -> Money {
        Money { cents: self.cents + other.cents }
    }
}

impl MulBy<i64> for Money {
    fn mul_by(self, n: i64) -> Money {
        Money { cents: self.cents * n }
    }
}

fn total<T: Add>(a: T, b: T) -> T {
    a + b
}

fn main() {
    let price = Money { cents: 125 };
    let shipping = Money { cents: 50 };
    println(total(2 * price, shipping).cents); // 300
    println(total(2, 3)); // 5
}
```

The same-type operators are `Add.add` (`+`), `Sub.sub` (`-`), `Mul.mul` (`*`),
`Div.div` (`/`) and `Rem.rem` (`%`). Each takes another value of the receiver's
type and returns that type. Unary minus calls `Neg.neg` with just the receiver.
All integer and floating-point types implement these traits except that
unsigned integers have no `Neg`. An inherent method named `add` alone cannot
satisfy `T: Add` or supply `+`.

For a built-in integer or float `N`, `MulBy<N>.mul_by` supports both
`price * n` and `n * price`. Hew evaluates the left operand first in both
forms. `DivBy<N>.div_by` supports only `price / n`. Compound assignments
use the same operations and evaluate the target once, including any index.
An operator may allocate or fault. It may never suspend, even through a
helper. Wrapping operators remain built in, as do duration arithmetic and
string and byte concatenation.

### Multi-bound and where-clause functions

```hew
trait HasName {
    fn name(self) -> string;
}

trait HasScore {
    fn score(self) -> i64;
}

type Player {
    name: string;
    score: i64;
}

impl HasName for Player {
    fn name(self) -> string {
        self.name
    }
}

impl HasScore for Player {
    fn score(self) -> i64 {
        self.score
    }
}

fn report<T: HasName + HasScore>(item: T) {
    print(item.name());
    print(": ");
    println(item.score());
}

fn main() {
    report(Player { name: "Zoe", score: 42 });
} // Zoe: 42
```

Use `<T: A + B>` for inline multi-bounds; the `where T: A,` form is equivalent and reads better with several params. Each concrete type needs explicit `impl Trait for Type`.

### Unbounded generic function

```hew
fn identity<T>(x: T) -> T { x }
fn main() { println(identity(99)); println(identity(2.5)); println(identity(true)); }
```

Unbounded `<T>` works when you only move/return the value. To call any method or operator on the value, add the relevant trait bound first.

### Generic free function over a generic record

```hew
type Pair<A, B> {
    first: A;
    second: B;
}

fn fst<A, B>(p: Pair<A, B>) -> A {
    p.first
}

fn main() {
    let p = Pair { first: 100, second: 2.5 };
    println(fst(p));
} // 100
```

Read fields of a generic record inside a generic free function — prefer a free `fn fst<A,B>(p: Pair<A,B>)` over a generic impl method.

### Generic record type with all-bitcopy fields

```hew
type Pair<A, B> {
    first: A;
    second: B;
}

fn main() {
    let p = Pair { first: 10, second: 3.5 };
    println(p.first);
    println(p.second);
}
```

Use generic records as lightweight bitcopy containers over scalar types (`i64`, `f64`, `bool`). The fields may also be owned — see the next example.

### Generic record type with an owned field

```hew
type Pair<A, B> {
    first: A;
    second: B;
}

fn make() -> Pair<i64, string> {
    Pair { first: 1, second: "owned" }
}

fn main() {
    let p = make();
    println(p.first);
    println(p.second);
}
```

Generic records derive ownership and cleanup from their substituted field
types. Owned fields need not be cloneable: a supported resource or opaque field
does not require replacing the generic record with a concrete declaration.
Copying still requires the relevant clone capability; borrowing, transferring
and cleanup follow the instantiated record's ownership contract. This is not a
promise that every opaque type or use site is supported.

### Generic function over Vec<T>

```hew
fn count<T>(items: Vec<T>) -> i64 { items.len() }
fn main() {
    var v: Vec<i64> = Vec.new();
    v.push(10); v.push(20); v.push(30);
    println(count(v));   // 3
}
```

Accept `Vec<T>` in a generic function and use `.len()`/`v[i]`.

### Vec of a concrete enum (including string payload)

```hew
enum Shape {
    Circle(f64);
    Named(string);
}

fn main() {
    var v: Vec<Shape> = Vec.new();
    v.push(Shape.Circle(1.5));
    v.push(Shape.Named("square"));
    println(v.len()); // 2
}
```

A monomorphic enum, even one carrying a string payload, is a valid Vec element. Construct variants as `Enum.Variant(payload)`. Generic type parameters (`Vec<T>`) are also supported for element methods (`get`, `push`, `set`, `pop`, `contains`, indexing, and range-slice).

### Vec of a concrete record

```hew
type Point {
    x: i64;
    y: i64;
}

fn main() {
    var v: Vec<Point> = Vec.new();
    v.push(Point { x: 1, y: 2 });
    v.push(Point { x: 3, y: 4 });
    let got = v[1];
    println(got.x); // 3
    println(got.y); // 4
}
```

Store concrete records in a Vec and bind the element with `let got = v[i]` before reading fields.

### Explicit type argument on a call

When a generic function takes no arguments from which the type can be inferred, use `func<T>()` to supply the type argument explicitly:

```hew
fn make_vec<T>() -> Vec<T> {
    Vec.new()
}
fn main() {
    var v = make_vec<i64>();
    v.push(10);
    v.push(20);
    println(v.len());   // 2
}
```

**An explicit type argument is one way to pin a generic constructor's type argument, not the only one.** The checker also resolves `T` from the **expected return type** at the call site — a `let` binding's declared type, a function's declared return type, or an argument position — without an explicit type argument:

```hew
type Stack<T> {
    items: Vec<T>;
}

fn new_empty<T>() -> Stack<T> {
    Stack { items: Vec.new() }
}

fn make_i64_stack() -> Stack<i64> {
    new_empty() // return-position inference — no explicit type argument
}

fn main() {
    let s: Stack<i64> = new_empty(); // let-annotation inference — no explicit type argument
    let s2 = new_empty<i64>(); // explicit type argument
    let s3 = make_i64_stack();
    println(s.items.len());
    println(s2.items.len());
    println(s3.items.len());
}
```

Only a **genuinely unconstrained** call — no explicit type argument, no annotation, no usage that pins `T` — fails, and it fails with the same clean `cannot infer type for local binding` / `consider adding a type annotation` diagnostic as any other unconstrained generic call. There is no separate NYI/MIR-lowering error for this pattern; add an explicit type argument or a type annotation to resolve it.

### Inherent impl on a generic record

Methods on a generic record need the impl itself to carry the type parameter — `impl<T> Stack<T> { ... }`, not `impl Stack<T> { ... }`. The bare form leaves `T` unbound inside the impl body and every use of `T` fails with `unknown type 'T'`.

```hew
type Stack<T> {
    items: Vec<T>;
}

impl<T> Stack<T> {
    fn push_item(consume self, consume v: T) -> Stack<T> {
        var items = self.items;
        items.push(v);
        Stack { items: items }
    }
    fn len(self) -> i64 {
        self.items.len()
    }
}

fn new_stack<T>() -> Stack<T> {
    Stack { items: Vec.new() }
}

fn main() {
    let s = new_stack<i64>();
    let s2 = s.push_item(1);
    let s3 = s2.push_item(2);
    println(s3.len()); // 2
}
```

Construct the empty generic record through the constructor function `new_stack`, either with an explicit type argument (`new_stack<i64>()`) or a `let` type annotation (`let s: Stack<i64> = new_stack();`). Both resolve `T` from the call site and lower identically. A bare `Stack { items: Vec.new() }` construction with no surrounding annotation is still ambiguous and needs one. `push_item` consumes the old stack and the new element, takes its items into a
mutable local, and returns the rebuilt stack. The old stack is no longer usable;
`len` only borrows it.

### Monomorphic functions as values (cross-module)

A monomorphic function exported from another module can be passed as a
first-class value; its type is recovered from the declared signature.

```hew,ignore
import math_utils;

fn apply(f: fn(i64) -> i64, x: i64) -> i64 {
    f(x)
}

fn main() {
    // Monomorphic cross-module function as a value
    let sq: fn(i64) -> i64 = math_utils.square;
    println(apply(sq, 7));                       // 49

    // Inline: pass a cross-module fn directly to a higher-order function
    println(apply(math_utils.add_one, 10));       // 11
}
```

Where `math_utils.hew` exports:

```hew,ignore
pub fn add_one(x: i64) -> i64 { x + 1 }
pub fn square(x: i64) -> i64 { x * x }
pub fn identity<T>(x: T) -> T { x }
```

> **Generic functions as values.** A generic function becomes a value once
> its type arguments are fixed, by the expected type
> (`let id: fn(i64) -> i64 = math_utils.identity;`) or explicitly
> (`let id = math_utils.identity<i64>;`). A generic function of the current
> module works the same way.
> Each reference checks the number of type arguments and their trait bounds.

### Generic Display and println

`println` and `print` accept any type `T: Display`. For primitive types
(`i64`, `f64`, `bool`, `char`, `string`) the `Display` impl is built in and
`println(v)` works without further setup. For a user-defined type, implement
`Display` and call `println` through a generic wrapper or use f-string
interpolation:

```hew
type Celsius {
    degrees: f64;
}

impl Display for Celsius {
    fn fmt(self) -> string {
        f"{self.degrees}°C"
    }
}

// Generic helper: accepts any T that implements Display
fn show<T: Display>(label: string, value: T) {
    println(f"{label}: {value}");
}

fn main() {
    show("int", 42); // int: 42
    show("float", 2.718); // float: 2.718
    show("str", "Hew"); // str: Hew
    let temp = Celsius { degrees: 36.6 };
    show("temp", temp); // temp: 36.6°C
}
```

`println(x)` called directly on a user type (without an f-string or a `<T:
Display>` wrapper) does not dispatch — the compiler emits
`UnresolvedBuiltinOverload: builtin call has no registered monomorphic overload`. Two correct
forms: `println(f"{val}")` (f-string interpolation) or a generic function
that takes `T: Display` and calls `println` internally. The `fmt` method is
also callable directly: `val.fmt()` returns the string representation.

## Errors — failing functions, Result and Option

### A function that can fail

```hew
fn divide(a: i64, b: i64) -> i64 fails string {
    if b == 0 {
        return error "division by zero";
    }
    a / b
}
fn main() {
    match divide(10, 2) { .Ok(v) => println(f"ok: {v}"), .Err(e) => println(f"err: {e}") }
    match divide(1, 0) { .Ok(v) => println(f"ok: {v}"), .Err(e) => println(f"err: {e}") }
}
```

`-> T fails E` declares the function's failure edge. The body produces the success value: the tail and `return v` are a `T`, and `return error e` leaves through the edge with an `E`. A call produces the ordinary value `Result<T, E>`, which the caller matches, propagates with `?` or recovers with `handle`. A function that only fails writes `fn check() fails E` with no arrow.

### Result as a value

```hew
fn parse_all(texts: Vec<string>) -> Vec<Result<i64, string>> {
    var out: Vec<Result<i64, string>> = [];
    for text in texts {
        out.push(if text == "" { .Err("empty") } else { .Ok(text.len()) });
    }
    out
}
fn main() {
    for r in parse_all(["ab", ""]) { println(f"{r:?}"); }
}
```

`Result<T, E>` is an ordinary enum: fields, collection elements and returns can hold one. Construct with `.Ok(v)`/`.Err(e)` where the expected type selects `Result`, or `Result.Ok(v)` where nothing does. A function declared `-> Result<T, E>` returns a `Result` as data and builds it itself; it has no failure edge, so `?` and `return error` are refused there with a fix-it that declares `-> T fails E`.

### Option construction and matching

```hew
fn first_positive(a: i64) -> Option<i64> {
    if a > 0 { .Some(a) } else { .None }
}
fn main() {
    match first_positive(5) { .Some(v) => println(f"some: {v}"), .None => println("none") }
    let n: Option<i64> = .None;
    match n { .Some(v) => println(f"some: {v}"), .None => println("none") }
}
```

`Option.Some(7)` infers `Option<i64>` on its own. A standalone none needs an annotation — `let n: Option<i64> = .None`.

### ? propagates a failure through the edge

```hew
fn divide(a: i64, b: i64) -> i64 fails string {
    if b == 0 {
        return error "division by zero";
    }
    a / b
}
fn chain(a: i64, b: i64, c: i64) -> i64 fails string {
    let x = divide(a, b)?;
    divide(x, c)?
}
fn main() {
    match chain(100, 5, 2) { .Ok(v) => println(f"ok: {v}"), .Err(e) => println(f"err: {e}") }
    match chain(100, 0, 2) { .Ok(v) => println(f"ok: {v}"), .Err(e) => println(f"err: {e}") }
}
```

`?` unwraps a success and sends a failure out through the enclosing function's edge, so it needs a function declared `fails`. On an `Option`, `?` propagates absence instead and needs a function returning `Option`.

### ? on Option propagates None

```hew
fn first(o: Option<i64>) -> Option<i64> {
    let v = o?;
    .Some(v + 1)
}
fn main() {
    match first(.Some(5)) { .Some(v) => println(f"some: {v}"), .None => println("none") }
    let n: Option<i64> = .None;
    match first(n) { .Some(v) => println(f"some: {v}"), .None => println("none") }
}
```

Inside an Option-returning fn, `o?` yields the inner value on Some and early-returns None on None.

### Matching a Result for a default

```hew
fn value_or(r: Result<i64, string>, fallback: i64) -> i64 {
    match r { .Ok(v) => v, .Err(_) => fallback }
}
fn main() {
    let ok: Result<i64, string> = .Ok(42);
    let err: Result<i64, string> = .Err("bad");
    println(value_or(ok, 0));     // 42
    println(value_or(err, -1));   // -1
}
```

`r handle e { fallback }` is the short form of that match: success supplies
the payload and only an error runs the block, with `e` bound to the error;
write `r handle _ { fallback }` when the block does not need the error.
`.is_ok()`/`.is_err()` also work directly as method calls on `Result`, with
no import needed (`Option` has the matching `.is_some()`/`.is_none()`/
`.expect()`, and `opt ?? fallback` supplies a default for an absent value),
along with the combinators in "Option and Result methods" below.

### Option .is_some() / .is_none()

```hew
fn main() -> i64 {
    let a: Option<i64> = .Some(5);
    let b: Option<i64> = .None;
    if a.is_some() == false { return 1; }
    if b.is_none() == false { return 3; }
    println("option method predicates ok");
    0
}
```

For Option presence checks, `.is_some()`/`.is_none()` read cleanly and return `bool`.

### Option and Result methods

```hew
fn main() {
    let some_five: Option<i64> = .Some(5);
    let none_i64: Option<i64> = .None;
    println(some_five.map(|x: i64| x * 2) ?? 0);  // 10
    println(none_i64 ?? 99);                      // 99

    let ok: Result<i64, string> = .Ok(10);
    match ok.map(|x: i64| x + 1) { .Ok(v) => println(v), .Err(_) => {} }  // 11
    let missing: Option<i64> = .None;
    let port: Result<i64, string> = missing.ok_or("no port");
    println(port.is_err());                               // true
}
```

Like `.len()`, these methods need no import. `Option` has `map`,
`and_then`, `or_else`, `ok_or` and `take`; `Result` has `map`, `map_err`,
`and_then`, `or_else`, `ok` and `err`.
The extracting and combining methods consume the value they are called
on. Ordinary values supply an independent copy when reused; a borrowed affine
parameter needs `consume` to transfer its value. `??` supplies a default without
taking ownership, and `handle` does the same for a `Result`.
`ok_or` consumes its error argument as well.

### Option .take()

```hew
fn main() {
    var pending: Option<string> = .Some("job");
    let job = pending.take();
    println(job ?? "none");            // job
    println(pending.is_none());         // true
}
```

`.take()` moves the value out of a `var` Option and leaves `None` behind. It is a write to the place, not a consume, so the binding stays usable. An actor keeps a resource it hands out this way in an `Option` field, which its `#[on(crash)]` hook may still read.

### match as a value-producing expression

```hew
fn classify(o: Option<i64>) -> string {
    match o {
        .Some(v) => if v > 0 {
            "positive"
        } else {
            "non-positive"
        }
        .None => "missing",
    }
}

fn main() {
    println(classify(.Some(5)));
    println(classify(.Some(-1)));
    let n: Option<i64> = .None;
    println(classify(n));
}
```

Each arm yields a value and the whole `match` is the function's return value. Arms may be if-expressions or blocks; all arms must produce the same type.

### A failing operation with no success value

```hew
fn validate(x: i64) fails string {
    if x < 0 {
        return error "negative";
    }
}
fn main() {
    match validate(5)  { .Ok(_) => println("valid"), .Err(e) => println(f"err: {e}") }
    match validate(-1) { .Ok(_) => println("valid"), .Err(e) => println(f"err: {e}") }
}
```

`fails E` with no arrow is a function that succeeds with unit; falling off the end is success.

### Error types

```hew
enum ConfigError {
    Missing(string);
    OutOfRange { name: string; value: i64; }
}

impl Error for ConfigError {}

fn port(text: string) -> i64 fails ConfigError {
    if text == "" {
        return error .Missing("port");
    }
    let value = text.len() * 10000;
    if value > 65535 {
        return error .OutOfRange { name: "port", value: value };
    }
    value
}
fn main() {
    match port("") { .Ok(p) => println(p), .Err(e) => println(f"{e}") }        // Missing: port
    match port("abcdefghij") { .Ok(p) => println(p), .Err(e) => println(f"{e}") }  // OutOfRange: name: port, value: 100000
}
```

An error type is an enum (or record) with `impl Error for X {}`. That one line also gives it a `Display` in the error style: the variant name, then `": "` and the payloads, each payload through its own `Display`. Write `impl Display for X` yourself when the text needs prose; yours is the one used.

### Errors that compose

```hew
enum ParseError {
    Empty;
    NotANumber(string);
}
impl Error for ParseError {}

enum StoreError {
    Missing(string);
}
impl Error for StoreError {}

enum AppError {
    Parse(ParseError);
    Store(StoreError);
}
impl Error for AppError {}

fn lookup(key: string) -> string fails StoreError {
    if key == "port" {
        return "80x";
    }
    return error .Missing(key);
}

fn parse(text: string) -> i64 fails ParseError {
    if text == "" {
        return error .Empty;
    }
    return error .NotANumber(text);
}

fn setting(key: string) -> i64 fails AppError {
    let text = lookup(key)?;   // a StoreError becomes AppError.Store
    parse(text)?               // a ParseError becomes AppError.Parse
}

fn report() fails dyn Error {
    let port = setting("port").context("reading the port")?;
    println(port);
}

fn main() {
    match setting("host") {
        .Ok(v) => println(v),
        .Err(.Store(.Missing(key))) => println(f"no setting {key}"),
        .Err(e) => println(f"{e}"),
    }
    report() handle e { println(f"error: {e}"); };
}
```

At a failure edge an error converts to the edge's type when it is the same type, when the edge is `dyn Error`, through a declared `impl From<E> for F`, or into the one variant of `F` whose only payload is the error, as `AppError.Store` above. Two variants carrying the same error type are ambiguous; declare a `From` to choose. Nothing converts away from an edge: a `.Err(e)` you build keeps its exact type.

`dyn Error` is the type to name when a function composes errors from several modules without an enum of its own, and `.context("doing what")` erases with a description; the program above prints `no setting host`, then `error: reading the port: Parse: NotANumber: 80x`. `main` may fail too: `fn main() fails E` with `E: Error` writes `error: {e}` to stderr and exits 1. Crash on the spot with `.expect(reason)`, the one deliberate invariant assertion; `unwrap()` is not a method in Hew.

### Failing closures and generators

```hew
fn parse(text: string) -> i64 fails string {
    if text == "" {
        return error "empty";
    }
    text.len()
}

gen fn lengths(texts: Vec<string>) -> i64 fails string {
    for text in texts {
        yield parse(text)?;
    }
}

fn main() {
    let doubled = |text: string| parse(text)? * 2;
    println(f"{doubled("abc"):?} {doubled(""):?}");    // Ok(6) Err(empty)
    for item in lengths(["ab", "", "c"]) {
        println(f"{item:?}");                          // Ok(2), then Err(empty)
    }
}
```

A closure whose body uses `?` or `return error` fails through its own edge, and can declare one as `|t| -> i64 fails string { .. }`; a fn type spells it `fn(string) -> i64 fails string`. A local generator declared `-> Y fails E` yields `Result<Y, E>` items and stops after the first `.Err`, so a consumer writes `let y = item?;`.

A generator can move between actors or tasks when its captures and everything
it keeps across a yield are `Send`. Returning it from a helper or pulling an
item preserves that guarantee. An item handed to the reader has left the
frame. For example, `gen { yield Rc.new(7); }` can move, but a generator that
captures an existing `Rc` stays local.

Keep the generator type inferred when you need to send it. An inferred
producer keeps its `Send` guarantee through generic helpers and inside a
`Vec` or `Option`. A written `Generator<Y, R>` parameter, record field or
actor reply is local-only, like a plain `fn()`. A helper that hands a
value to another task can require `Send` with a generic parameter such as
`fn hand_off<G: Send>(consume g: G)`.

Use `dyn Iterator<Item = Y>` to store different generators together when
none of them waits. Each iterator has one owner. Consume a vector of these
iterators with `.into_iter()`. For a producer that may wait, import
`std.stream` and call `stream.from_generator(g)` with a `Send` generator.
The resulting stream works in `select` and closing it ends the producer.

### Fallible means `fails`

Standard-library functions report failure in the type system. A fallible function fails through `fails E` under its plain name — there is no `try_read` beside `read` — and a lookup that can miss returns `Option<T>`, so `os.env("PORT")` gives you `None` rather than an empty string you have to guess about. Nothing returns a status integer or a sentinel value.

The exception is indexing: `v[i]` and `m[k]` trap when the index or key is absent, because that is a bug in the program rather than a condition to handle. Use `.get()` when a miss is expected.

## Strings

### f-string interpolation

```hew
fn main() {
    let name = "world";
    let n = 42;
    println(f"n={n} expr={n + 1} up={name.to_upper()}");
}
```

Arbitrary expressions, including arithmetic, method calls, field access and string literals, work inside `{}`. Bind an intermediate value when that makes the expression easier to read.

### .split(sep) and reading elements

```hew
fn main() {
    let parts = "a,b,c".split(",");
    println(f"count={parts.len()}");
    for i in 0 .. parts.len() {
        let p = parts[i];
        println(p);
    }
}
```

Read elements with `parts[i]`, or `.get(i)` when absence is expected. String
elements can be copied out while the vector remains usable. For clone-free
elements, reads and ordinary iteration borrow; `into_iter()` takes ownership.

### .trim()

```hew
fn main() {
    let t = "  hello world  ".trim();
    println(f"[{t}]");   // [hello world]
}
```

Trims leading/trailing whitespace, returns a new string.

### .starts_with / .ends_with and .slice

```hew
fn main() {
    let path = "src/main.hew";
    if path.starts_with("src/") {
        let rest = path[4..];
        println(rest);   // main.hew
    }
}
```

`.starts_with`/`.ends_with` return `bool`. `s[a..b]` is half-open; use `s[start..]` to slice to the end. Invalid bounds fault; `s.get(a..b)` returns `None` instead. No negative-index support.

### .find returns Option<i64>

```hew
fn main() {
    match "hello world".find("world") {
        .Some(idx) => println(f"find={idx}"),   // 6
        .None => println("not found"),
    }
    match "hello".find("xyz") {
        .Some(idx) => println(f"find={idx}"),
        .None => println("not found"),
    }
}
```

`.find(needle)` returns the Unicode scalar index of the first match, or
`.None` when there is no match. For example, `"🍁x".find("x")` returns
`.Some(1)`. Use `match` to handle both cases or `?? -1` for a sentinel.

### .len() and .contains()

```hew
fn main() {
    let t = "hello world";
    println(f"len={t.len()}");
    let has = t.contains("world");
    println(f"contains={has}");
}
```

`.len()` returns `i64` and `.contains(sub)` returns `bool`. Both can be interpolated directly in an f-string.

### std.string module functions

```hew
import std.string;
fn main() {
    println(f"{42}");            // 42
    let n = match ("42").to_int() {
        .Ok(v) => v,
        .Err(_) => 0,
    };
    println(f"n={n}");                        // 42
    println(("7").pad_left(3, '0'));   // 007
    println(["a", "b", "c"].join(", "));  // a, b, c
    let c = ("abcabc").count("abc");
    println(f"count={c}");                    // 2
}
```

Import `std.string` and call via the module name. Use f-strings to format values; `to_int` and `to_float` return Results: match, propagate or recover the error.
`parts.join(sep)` assembles text; it is unrelated to task joining.

### Concatenation, char round-trip, escapes

```hew
import std.string;
fn main() {
    let g = "Hello" + ", " + "world";
    println(g);
    match "Z".get(0) {
        .Some(ch) => println(f"{ch}"),   // Z
        .None => println("out of bounds"),
    }
    var acc = "";
    for i in 0 .. 3 { acc += "x"; }
    println(acc);                       // xxx
}
```

`+` creates a new string. Use `+=` to append a string and `push` to append a `char`; earlier copies keep their values. `get(i)` returns the Unicode scalar at index `i`, or `None` when out of bounds. String lengths and scalar indexing take O(1) time on both ASCII and non-ASCII text. `iter()` yields scalars without creating a vector. `find_from(needle, start)` searches from a scalar offset without copying the tail.

## Traits and stdlib

### Trait declaration + impl + dot-call

```hew
trait Greet {
    fn greet(self) -> string;
}

type Person {
    name: string;
}

impl Greet for Person {
    fn greet(self) -> string {
        f"Hello, {self.name}!"
    }
}

fn main() {
    let p = Person { name: "Ada" };
    println(p.greet()); // Hello, Ada!
    println(p.greet()); // still valid — `self` borrows
}
```

There are three receivers and one spelling each. `self` borrows: the caller's
binding stays valid, so `p.greet()` twice is ordinary code. `var self` mutates
the receiver in place and requires a `var` binding — `let p = ...; p.bump()` is
refused with "requires a mutable binding receiver". `consume self` accepts an
owned value. Ordinary values copy when reused; an affine receiver moves, and a
later use of its binding is a use-after-consume error. Naming the
first parameter after the target type (`fn greet(p: Person)`) is not a receiver
form; the fix-it rewrites it to `self`.

`var self` works on both trait methods and inherent `impl` methods. In either
case, call it through a `var` binding so the mutation updates the receiver.

A trait method can carry a default body (`fn shout(self) -> string { self.greet() + "!!!" }` inside the trait declaration); an `impl` only needs to supply the methods it overrides, and an uncalled default falls back to the trait's body, dispatching through `self.method()` like any other trait call. Defaults work within a single file and across a file import (`import "other.hew";`, including a default that dispatches back through a required method declared in another file). Defaults also work when only the _trait_ comes from a directory module (`import mymod.{ Greet };`) and the implementing type is local. Defaults also work when the trait, implementing type and impl come from a directory module in a package (for example, `import gm.{ Dog };`), including defaults that call the type's required methods.

### Choosing ownership for a trait object

Use `dyn Counter` when one owner is enough. Reading through a method
borrows the value. Assigning the object to another binding or passing it
to a consuming parameter transfers the box. A vector of these objects
lends its elements through `get` and a plain `for` loop. Use `pop`,
`remove` or `into_iter()` to take ownership.

Use `dyn (Counter + Clone)` when you need a second owner. The concrete
type must support `Clone` when you put it in the box. Assigning it or
calling `.clone()` shares the box. A mutable or consuming method gets a
private copy if another owner still shares the value. If you implement
`fn clone(self) -> Count` in `impl Clone for Count`, that method builds
the private copy. Subsequent writes to the unique box keep it in place.

```hew
trait Counter {
    fn read(self) -> i64;
    fn increment(var self);
}

type Count { n: i64; }

impl Counter for Count {
    fn read(self) -> i64 { self.n }
    fn increment(var self) { self.n = self.n + 1; }
}

fn main() {
    let original: dyn (Counter + Clone) = Count { n: 40 };
    var current = original;
    current.increment(); // Copies the concrete Count once.
    current.increment(); // Updates the private value in place.
    println(original.read()); // 40
    println(current.read()); // 42
}
```

A `Vec<dyn (Counter + Clone)>` also supports `.iter()` snapshots.
The snapshot keeps the values alive even if you clear the original vector.
Calling `counters[i].increment()` updates the element in a mutable vector.
A binding that borrows a plain trait object from a vector or a parameter
cannot mutate it, even if you declare the binding with `var`.

Use `dyn (Counter + Send)` to transfer a box to an actor, or
`dyn (Counter + Clone + Send)` to keep a copy. The compiler checks the
concrete type against those bounds when you create the box.

### Choosing between methods with the same name

A dot-call prefers the type's inherent method. A generic bound or `dyn` view
selects the method belonging to that trait:

```hew
trait Show {
    fn show(self) -> string;
}

trait Label {
    fn show(self) -> string;
}

type Item {
    value: i64;
}

impl Item {
    fn show(self) -> string {
        "inherent"
    }
}

impl Show for Item {
    fn show(self) -> string {
        "show"
    }
}

impl Label for Item {
    fn show(self) -> string {
        "label"
    }
}

fn via_show<T: Show>(value: T) -> string {
    value.show()
}

fn via_label(value: dyn Label) -> string {
    value.show()
}

fn main() {
    let item = Item { value: 1 };
    println(item.show()); // inherent
    println(via_show(item)); // show
    println(via_label(item)); // label
}
```

Without an inherent `show`, a bare `item.show()` would be ambiguous between
`Show` and `Label`. Declaration order does not choose a method. Structural
satisfaction uses the same order: an inherent method, then a unique compatible
trait method. Two traits imported from different modules stay distinct even
when they have the same name.

A user trait named `Clone` is an ordinary trait whose declared methods must be
satisfied:

```hew
trait Clone {
    fn dup(self) -> i64;
}

type Number {
    value: i64;
}

impl Clone for Number {
    fn dup(self) -> i64 {
        self.value
    }
}

fn duplicate<T: Clone>(value: T) -> i64 {
    value.dup()
}

fn main() {
    println(duplicate(Number { value: 7 }));
}
```

The spelling does not grant automatic cloning or sending capabilities.
Protected prelude declarations such as `Display` cannot be redeclared.

The runtime can call `Hash`, `Eq`, `Ord`, `PartialOrd`, `Display` and `Clone`
during operations such as lookup, comparison, interpolation and copying.
These hooks, arithmetic operators and both `std.stream.Codec` methods
(`encode` and `decode`) must return without suspending. The checker reports
a wait at the impl even when the program never calls it. Fetch any data you
need before constructing the value.

### Lexical callable names

A local callable shadows a module function. A module function can also shadow
a prelude function such as `len` or `println`:

```hew
fn helper(value: i64) -> i64 { 10 }
fn main() {
    let helper = |value: i64| -> i64 { value + 1 };
    println(helper(1)); // 2
}
```

### Display trait (fmt) for f-string interpolation

```hew
type Point {
    x: f64;
    y: f64;
}

impl Display for Point {
    fn fmt(self) -> string {
        f"({self.x}, {self.y})"
    }
}

fn main() {
    let pt = Point { x: 1.0, y: 2.0 };
    println(f"point = {pt}"); // point = (1, 2)
}
```

Implement `Display` via the `fmt` method and interpolate with f-strings. To print a user type, wrap it: `println(f"{value}")` — `println(value)` on a bare user Display type does not dispatch.

### Calling a Display fmt method directly

```hew
type Tag {
    id: i64;
}

impl Display for Tag {
    fn fmt(self) -> string {
        f"#{self.id}"
    }
}

fn main() {
    let t = Tag { id: 7 };
    let s = t.fmt();
    println(s); // #7
}
```

An explicitly-implemented trait method is callable directly with dot-syntax.

### Associated type in a trait

```hew
trait Counter {
    type Item;
    fn next_val(self) -> Self.Item;
}

type Ticker {
    current: i64;
}

impl Counter for Ticker {
    type Item = i64;
    fn next_val(self) -> i64 {
        self.current + 1
    }
}

fn main() {
    let t = Ticker { current: 41 };
    println(t.next_val()); // 42
}
```

Declare `type Item;` in the trait, bind it with `type Item = <concrete>;` in the impl, and write the concrete type in the impl method signature. At most one associated type per trait.

A generic function can constrain an associated type in a where-clause:

```hew
fn first_label<I: Iterator>(var items: I) -> string
where I.Item: Display {
    match items.next() {
        .Some(item) => item.fmt(),
        .None => "empty",
    }
}
```

This accepts iterators of numbers or strings and rejects items without a
`Display` implementation. The bound also works in imported helpers and calls
from generic closures. An equality binding such as `I: Iterator<Item = T>`
keeps its meaning: `where I.Item: Display` then constrains `T`.

### Trait impl for a builtin type (Vec)

```hew
trait Summable {
    fn total(self) -> i64;
}
impl Summable for Vec<i64> {
    fn total(self) -> i64 {
        var acc = 0;
        for x in self { acc += x; }
        acc
    }
}
fn main() {
    let v = [10, 20, 30];
    println(v.total());   // 60
}
```

You may add trait impls for builtin nominal types like `Vec`. (A bare inherent `impl Vec<T> { ... }` is reserved for stdlib and not available.)

### Trait impl for a tuple or a fixed array

A tuple or fixed array can have a trait, and a generic impl builds it from the
parts:

```hew
trait Area {
    fn area(self) -> i64;
}

impl Area for i64 {
    fn area(self) -> i64 { self * self }
}

impl<A: Area, B: Area> Area for (A, B) {
    fn area(self) -> i64 { self.0.area() + self.1.area() }
}

impl<T: Area> Area for [T; 3] {
    fn area(self) -> i64 { self[0].area() + self[1].area() + self[2].area() }
}

fn main() {
    println((1, 2).area());           // 5
    println(((1, 2), 3).area());      // 14
    let sides: [i64; 3] = [1, 2, 3];
    println(sides.area());            // 14
}
```

`(1, true).area()` is refused, because `bool` has no `Area`. Write one impl for
each arity or length you need. `[1, 2, 3]` alone is a `Vec`, so an array needs
its type written, as `sides` has. A value declared with an alias, such as
`type Sides = [i64; 3]`, has the same methods.

Nobody owns these types, so only the package that declares the trait can
implement it for them. To give a tuple methods of your own, declare a trait of
your own. Leave out `pub` and the methods stay inside the module; with `pub`,
another package sees them once it imports the trait or its module. If two
imported traits give a tuple the same method name, call `Area.area(value)`.

### Trait impl for every type with a trait

An impl can target its own type parameter. It then covers every type that meets
the bounds:

```hew
trait Named {
    fn name(self) -> string;
}

trait Greeter {
    fn greet(self) -> string;
}

impl<T: Named> Greeter for T {
    fn greet(self) -> string { f"hello, {self.name()}" }
}

type User { handle: string; }

impl Named for User {
    fn name(self) -> string { self.handle }
}

fn main() {
    println(User { handle: "ada" }.greet());   // hello, ada
}
```

Only the package that declares the trait can write such an impl, and it is then
the trait's only impl: another one for a single type conflicts with it, even
where the bounds are not met. Another package sees the methods once it imports
the trait.

### Builtin Option/Result via match (no import)

```hew
fn main() {
    let x = Option.Some(42);
    let v = match x { .Some(n) => n, .None => 0 };
    println(v);   // 42
    let r: Result<i64, i64> = .Ok(7);
    let w = match r { .Ok(n) => n, .Err(e) => e };
    println(w);   // 7
    let y: Option<i64> = .None;
    println(match y { .Some(n) => n, .None => -1 });   // -1
}
```

Option/Result and their constructors are builtin — do not import `std.option`/`std.result`. Unwrap with `match`. Annotate a standalone `None` with a type.

### The ? operator on Result

```hew
fn try_parse(s: string) -> i64 fails string {
    if s == "bad" {
        return error "bad input";
    }
    10
}
fn parse_add(a: string, b: string) -> i64 fails string {
    let x = try_parse(a)?;
    let y = try_parse(b)?;
    x + y
}
fn main() {
    match parse_add("a", "b") { .Ok(n) => println(n), .Err(e) => println(e) }       // 20
    match parse_add("bad", "b") { .Ok(n) => println(n), .Err(e) => println(e) }     // bad input
}
```

Use `?` to short-circuit a failure and propagate it; the enclosing fn declares its edge with `fails`, and the error converts to that edge's type.

### std.string helpers

```hew
import std.string;
fn main() {
    println(f"{42}");            // 42
    println(("100").to_int() handle _ { 0 });  // 100
    println("*".repeat(3));          // ***
    println(("7").pad_left(3, '0'));   // 007
}
```

Import `std.string` and call via the module name. Use ranges for slicing and methods for operations such as trimming and searching; `std.string` provides parsing and padding. `to_int` fails with `string.NumberError` (`Invalid` or `OutOfRange`, carrying the text) — use `?`, `handle` or `match` to deal with a parse failure.

### std.math helpers

```hew
import std.math;
fn main() {
    println(math.sqrt(16.0));      // 4
    println(math.abs(-5.0));       // 5
    println(math.max(3.0, 7.0));   // 7
    println(math.min(3.0, 7.0));   // 3
    println(math.hypot(3.0, 4.0)); // 5
    println(math.fma(2.0, 3.0, 1.0)); // 7
}
```

`abs`/`min`/`max` are generic over Num (work on `i64` and `f64`); `sqrt`/`pow`/`floor`/`ceil`/`round`/`trunc` take `f64`. Use `math.pi()`/`math.e()` (functions, not bare constants).

The trigonometric, hyperbolic, exponential and rounding family also takes `f64`: `tan`, `asin`, `acos`, `atan`, `atan2(y, x)`, `sinh`, `cosh`, `tanh`, `exp2`, `log2`, `log10`, `log1p`, `expm1`, `cbrt`, `hypot(x, y)`, `fmod(x, y)` (the float remainder, as `x % y` computes it), `fma(a, b, c)`, `copysign(x, y)`, `powi(x, n)` (integer exponent `n: i32`), and `from_bits(bits: u64)` (the inverse of `.to_bits()`; spelled as a module function because a bare type name such as `f64` cannot be used as a call receiver). Each lowers to the matching LLVM intrinsic where one exists, or to the C library implementation otherwise (`log1p`, `expm1`, `cbrt`, `hypot`, `fmod`).

Integer types (`i8`..`i64`, `isize`, `u8`..`u64`, `usize`) support bit-manipulation and overflow-policy methods directly, without importing `std.math`:

```hew
fn main() {
    let n: i32 = 0b1011;
    println(n.count_ones());        // 3
    println(n.leading_zeros());     // 28
    println(n.rotate_left(4));      // 176

    let max: i32 = 2147483647;
    println(max.wrapping_add(1));   // -2147483648 (wraps)
    println(max.saturating_add(1)); // 2147483647 (clamps)
}
```

`count_ones`, `count_zeros`, `leading_zeros`, `trailing_zeros`, `swap_bytes`, `reverse_bits`, `rotate_left(n)` and `rotate_right(n)` are implemented at every integer width: `i8`, `i16`, `i32`, `i64`, `isize`, `u8`, `u16`, `u32`, `u64` and `usize`. `swap_bytes` on `i8`/`u8` is the identity (a one-byte value has no other byte to swap with). `wrapping_add`/`sub`/`mul`, `saturating_add`/`sub`/`mul` and `checked_add`/`sub`/`mul` are implemented at every width too; `checked_add`/`sub`/`mul` return `Option<T>` and `saturating_mul` is built from an overflow-checked multiply plus a saturating select (no native saturating-multiply instruction exists).

`f64` also has classification and bit methods: `to_bits() -> u64`, `is_nan()`, `is_finite()`, `is_infinite()`, `is_sign_negative()`, and `abs()` (equivalent to `math.abs`). `math.from_bits(bits)` is the inverse of `.to_bits()`. Every NaN reads as one value: `to_bits()` returns `0x7FF8000000000000` for it and `is_sign_negative()` is false.

### Iterator methods

```hew
fn main() {
    let v: Vec<i64> = [1, 2, 3, 4, 5];
    println(v.iter().map(|x| x * 2).sum());         // 30
    println(v.iter().filter(|x| x % 2 == 0).sum()); // 6
    println(v.iter().fold(0, |acc, x| acc + x));    // 15
    println((1..=100).into_iter().sum());           // 5050
    println("a-b".iter().any(|c| c == '-'));        // true
}
```

Every type that implements `Iterator` has the same methods, with no import: the iterators of collections, ranges and strings, generators, and your own types. `map`, `filter`, `take`, `skip` and `enumerate` return another iterator and do their work as it is read; `rev` does too, for an iterator that can be read from both ends. `fold`, `count`, `collect`, `any`, `all` and `find` read the iterator, and so do `sum` and `product` when its items are numbers. Each method consumes the iterator it is called on. `v.iter()` takes an independent snapshot and keeps `v` live; `v.into_iter()` accepts ownership, copying an ordinary `v` if it is reused.

A `VecIter` holds the vector and its own positions at both ends. Creating
a cursor takes constant time. A step from either end moves the element when
the vector is unique. If another holder still needs the slot, the cursor
copies only the yielded value. Dropping the last holder releases the
remaining elements.

Reading an element does not always need that copy. When the body only reads
the element and something else keeps the vector, as with `rows[i]`, a field
of a parameter, a captured vector or actor state, the compiler lends the
element in place. `hew check --show-costs` lists the copies that remain.

A `for` loop or index read borrows clone-free elements. In a generic body with
unbounded `T`, the same borrowing rule holds at every instantiation. Use
`into_iter()` to take ownership of elements, or an explicit clone with `T: Clone`.
Do not assume reads of cloneable elements are clone-free. Iterator adapters
consume the iterator they wrap; the source collection and its iterator have
distinct ownership obligations.

Iterating an ordinary actor field supplies a snapshot, so later turns still
see the field's contents. To drain a field explicitly, bind its current value,
replace the field with an empty vector, then iterate over the bound value.
An affine field moved out during a receive handler must be re-initialized
before that handler returns.

### std.sort — sorting vectors

```hew
import std.sort;
import std.math;

fn main() {
    let nums: Vec<i64> = [3, 1, 4, 1, 5];
    let sorted = sort.sort(nums);
    let reversed = sort.reverse(sorted);
    println(sorted[0]);    // 1
    println(reversed[0]);  // 5
    assert(nums[0] == 3);

    let words: Vec<string> = ["banana", "apple", "cherry"];
    println(sort.sort(words)[0]); // apple

    let floats: Vec<f64> = [3.14, 1.41, 2.72];
    let ordered = sort.sort_by(floats, |a, b| math.total_cmp(a, b) < 0);
    println(ordered[0]); // 1.41
}
```

`sort.sort<T: Ord>(values)` sorts in ascending order, and
`sort.reverse<T>(values)` reverses any vector. Both return an independent vector
and preserve the input. Sorting is stable and uses O(n log n) comparisons.

`sort.sort_by(values, less)` consumes its comparator, which defines an explicit
strict ordering and may keep private mutable state inferred from its body.
For descending integer order, use `sort.sort_by(values, |a, b| a > b)`.

Floats retain their ordinary partial ordering and do not satisfy `Ord`.
`math.total_cmp(a, b)` returns -1, 0 or 1 in a total order: negative zero
precedes positive zero, and NaN follows every other value and equals itself.
Use the explicit comparator above when sorting floats in this order.

### std.random — pseudo-random number generation

```hew
import std.random;
fn main() {
    random.seed(42);                   // deterministic sequence
    let r = random.random();           // f64 in [0.0, 1.0)
    let n = random.randint(1, 7).expect("valid random draw");      // i64 in [1, 7)  — like a d6 roll
    let g = random.gauss(0.0, 1.0);   // Gaussian sample

    println(f"{r} {n} {g}");
}
```

Backed by a CPython-compatible MT19937 Mersenne Twister — the same seed produces the same sequence as CPython's `random` module. Call `seed(n)` first for reproducible output; without a seed, the state is initialised from OS entropy. `randint(lo, hi)` returns in the half-open range `[lo, hi)`.

The functions above share one implicit generator per thread. `random.Rng` is a plain value instead, so a caller can hold several independent streams at once:

```hew
import std.random;
fn main() {
    var rng = random.Rng.new(42);
    println(rng.next_u64());
    println(rng.next_f64());     // f64 in [0.0, 1.0)
    println(rng.range(1, 7).expect("valid range"));  // i64 in [1, 7)

    let hand: Vec<i64> = [1, 2, 3, 4, 5];
    let shuffled = rng.shuffle(hand);
    let another = random.shuffle(hand);
    // hand keeps its original order; both calls return independent values.
    assert(hand == [1, 2, 3, 4, 5]);
    println(f"Original first card: {hand[0]}");
    println(f"Shuffled first card: {shuffled[0]}");
    println(f"Another first card: {another[0]}");
}
```

Advancing an `Rng` requires a `var` binding. Copying one gives an independent stream at the same position. Both `rng.shuffle(values)` and `random.shuffle(values)` return a shuffled vector and preserve `values`.

`Rng` uses xoshiro256++ rather than MT19937, so it does not produce the same sequence as the module-level functions for the same seed; two `Rng` values created with the same seed always agree with each other. It is not cryptographically secure. For cryptographic randomness, use `hash.random_bytes` from `std.crypto.hash` or `random.crypto_u64`; both return checked results and draw from OS entropy:

```hew
import std.random;
import std.crypto.hash;
fn main() {
    let key = hash.random_bytes(32).expect("valid random draw");  // bytes, always freshly drawn
    let token = random.crypto_u64().expect("valid random draw");
    println(f"Generated {key.len()} key bytes and token {token}");
}
```

### std.time.datetime — timestamps and UTC calendar views

```hew
import std.time.datetime;

fn main() {
    let started = instant.now();
    let now: timestamp = timestamp.now();
    println(datetime.to_iso8601(now).expect("calendar range"));

    let fields = datetime.components(now).expect("calendar range");
    println(fields.year);
    println(fields.month);
    println(fields.day);

    let tomorrow = now + 24h;
    assert(tomorrow - now == 24h);
    let parsed = datetime.parse_iso8601("2026-01-01T01:30:00.123456789+01:30")
        .expect("valid datetime");
    assert(datetime.to_iso8601(parsed).expect("calendar range")
        == "2026-01-01T00:00:00.123456789Z");
    println(started.elapsed());
}
```

`timestamp` stores normalized signed Unix seconds and a nanosecond fraction.
Under the deterministic driver, wall time starts at the Unix epoch. A virtual
`sleep(1s)` advances both `timestamp.now()` and `instant.now()` by one second.
Use `timestamp.now()` for wall time and `instant.now()` for monotonic elapsed
time. Neither converts implicitly to an integer or to the other clock.

Calendar operations return checked `DateTimeError.Range`, `Format` or `Parse`
errors. The proleptic Gregorian calendar covers years −999999 through +999999.
Converting a timestamp outside those years to civil fields returns a range error. `components` and the individual `year`, `month`, `day`,
`hour`, `minute`, `second` and `weekday` accessors all use UTC. Monday is
weekday zero. `from_parts` checks a UTC year, month, day, hour, minute, second
and nanosecond fraction.

`format(value, pattern)` and `parse(text, pattern)` use the Rust `time` crate's
strftime dialect. For example, `%F %T %z` writes a date, whole seconds and a
numeric offset such as `+0000`. A custom format without an offset denotes UTC.
Use `to_iso8601` and `parse_iso8601` to round-trip fractional seconds.
ISO output uses UTC and zero, three, six or nine fractional digits. ISO input
accepts `Z` or a numeric offset and normalizes the result to UTC. Unix time
excludes leap seconds, so a seconds field of 60 returns a parse error.

`add_days` adds elapsed 24-hour durations, `add_hours` adds elapsed hours,
and `diff_secs` returns whole elapsed seconds truncated towards zero.
These operations use checked duration arithmetic; they do not imply named
time-zone or daylight-saving rules.

### std.deque — double-ended queue

```hew
import std.deque;
fn main() {
    var waiting = deque.from(["ada", "grace"]);
    waiting.push_front("first");
    waiting.push_back("last");
    println(waiting.len());            // 4
    println(f"{waiting.pop_back():?}"); // Some(last)
    while let .Some(name) = waiting.pop_front() {
        println(name);                 // first, ada, grace
    }
}
```

A `Deque<T>` is a value like `Vec<T>` and holds any type. `push_front` / `push_back` add to either end of a `var` deque; `pop_front` / `pop_back` remove an item and return it, or `None` when the deque is empty. `get(index)` counts from the front, and a `for` loop reads the items from front to back.

### Multiple stdlib imports coexisting

```hew
import std.math;
import std.sort;
fn main() {
    println(math.max(2, 9));          // 9
    println(sort.sort([3, 1, 2])[0]); // 1
}
```

Imports do not get in each other's way. An unused import warns but still compiles.

### std.encoding.value — JSON, YAML and TOML documents

`value.parse` reads a document whose shape is not known until the program runs,
and `stringify` writes one. The format is an argument, so a program can choose
it while it runs or move data from one format to another. A missing field is
distinct from asking for a field of something that is not an object.

```hew
import std.encoding.value;

fn main() {
    let document = value.parse("{\"name\": \"Hew\"}", .Json) handle error {
        println(f"invalid JSON: {error}");
        return;
    };
    let field = document.get_field("name") handle error {
        println(f"field access failed: {error}");
        return;
    };
    let name = field else {
        println("name is absent");
        return;
    };
    let text = name.get<string>() handle error {
        println(f"name is not text: {error}");
        return;
    };
    println(text);
    println(document.stringify(.Yaml).expect("YAML can hold it"));
}
```

`parse` returns `Result<Value, ParseError>`; `get_field` returns
`Result<Option<Value>, AccessError>`. `stringify` returns
`Result<string, EncodeError>`, an error when the format has no way to write the
value, such as a TOML date in JSON. See the
[module's README](../std/encoding/value/README.md) for building values. When the
shape is known, declare a type and use `json.decode<T>`, `yaml.decode<T>` or
`toml.decode<T>`.

### Importing your own modules

```hew,ignore
import "helpers.hew";

fn main() {
    println(shout("hi"));
}
```

A quoted string path (`import "relative/path.hew";`) pulls in a sibling
source file directly — no project layout is required. This is the fastest
way to split a script into files. The imported file is a module of its own:
its `pub` items are bound unqualified in the importing file, while its private
items, including a `fn main` that lets the file run on its own, stay inside it.
Two imported files may each keep a private `helper` or `const WIDTH` without
clashing; two that both publish the same `pub` name are refused as an import
binding collision. The file's name also works as a qualifier
(`import "lib/base64.hew";` answers to `base64.encode`), so a module imported
under the same name, such as `import std.encoding.base64;`, is refused the same
way. Two files with the same name can still be imported side by side. Alias
them to keep both:

```hew,ignore
import "codecs/huffman.hew" as huffman;
import "codecs/rle.hew" as rle;

fn main() {
    println(huffman.encode("aab"));
    println(rle.encode("aab"));
}
```

An aliased file import binds only the module name, so its items are always
written qualified (`huffman.encode`).

A dotted import names a module by its path: `import a.b.c;` finds
`a/b/c.hew` beside the importing file or from its package root (never in the
working directory). Distinct files answering the same import make it ambiguous.
The import binds the module under its last segment (`c` here) — call its public items
as `c.function_name()` /
`c.CONST_NAME`, the same dotted-access form used for `std.string`,
`std.math`, and every other stdlib module:

```hew
import std.string;

fn main() {
    println(f"{42}");
}
```

A selective import such as `import src.a.b.{Thing, other_fn};` makes
`Thing` and `other_fn` available by name. You can still use `b` to qualify
other public items. Writing `import src.a.b.{self, Thing, other_fn};`
makes that qualifier explicit. Each `self` refers to its own module.
Both forms resolve only `pub` items.

Hew warns about each unused name in a selection. For example, if you write
`import std.math.{pi, sqrt};` and call only `pi()`, the warning points to
`sqrt`. Running `hew fix` removes the unused names. If none remain, it
removes the import or keeps a plain module import when the program still
needs the qualifier or an implementation. An alias beginning with `_`
marks a binding you intend to keep.

**Reserved-word module path segments.** A dotted path segment may be a
keyword: `import src.workflow.machine.{Thing};`. Bare and selective imports
parse and resolve normally, as do `type` and `trait` segments.
The remaining restriction is on the _binding_, not the path — a bare
`import src.workflow.machine;` binds the module under the name `machine`,
and writing `machine.Thing` is then a parse error
(``unexpected `.` in block``). The same is true of `actor`. Use the
selective (`.{Name}`) form for a keyword-named module, or reach it via the quoted string-path import form above. Wildcard imports are retired.

**Directory-form modules.** Inside a package (a directory with a
`hew.toml`, made by `hew init`), a directory whose entry file's stem matches
the directory name (`greeting/greeting.hew`) is one module spanning every
`.hew` file in that directory — its peer files see each other's
declarations without any imports between them. A peer file has no import
identity of its own; reach its declarations through the directory module
(`import greeting;`), not the peer file directly. Files outside a package are
always single-file modules, so a multi-file module starts with `hew init`.
Imports between modules, directory-form or single-file, must not form a
cycle.

**Packages name their own modules.** A file in package `acme.http` can import
any module of its package by the package's name, wherever the file sits:
`import acme.http;` is the root module `http.hew` (the last segment of the
name), and `import acme.http.client;` is `client.hew` beside it. Tests and
examples in a package's `tests/` and `examples/` directories import it this
way. The checkout directory's name never matters: a package means the same
thing checked out as `http/`, as `my-http/` or installed as a dependency.

### `pub const` — module-level constants

```hew
const MAX_RETRIES: i64 = 3;

fn main() {
    println(MAX_RETRIES);
}
```

`const NAME: Type = expr;` declares a module-level constant; `pub const`
exports it. A const is evaluated once and is immutable — there is no `var
const`. Read a `pub const` from another module via dotted access on the
imported module (`reasons.MAX_RETRIES`), or import it by name
(`import src.reasons.reasons.{MAX_RETRIES};`) and use it bare.
Prefer a `pub const` over a zero-argument wrapper function
(`pub fn max_retries() -> i64 { 3 }`) for a fixed value — the const form is
shorter, makes the value's constancy visible at the call site, and avoids a
function-call indirection for something that never varies.

### Looking things up

Most errors carry a code in their header, as in `error[E_OWN_USE_AFTER_MOVE]`.
`hew explain E_OWN_USE_AFTER_MOVE` prints that code's page in the terminal:
what the error means, a small program that triggers it, and how to fix it.
The same pages are online at `https://docs.hew.sh/err/<CODE>`.

`hew explain` also knows the lints, the keywords and the standard library that
ships with the compiler:

```sh
hew explain dead_code            # a lint
hew explain select               # a keyword
hew explain Vec.push             # a method, function or type
hew explain std.encoding.json    # a module and everything in it
hew explain --search "read file" # everything that mentions both words
```

If you remember the start of a lint name, `hew explain len_zero` suggests
`len_zero_comparison`. To list matches, use `hew explain --search len-zero`.
Lint names accept hyphens or underscores in both lookups.

`hew query` answers what an editor would, from the shell. A position is
written the way diagnostics print it:

```sh
hew query def src/main.hew:12:5     # where the name is declared
hew query refs src/main.hew:12:5    # every use in the package or workspace
hew query hover src/main.hew:12:5   # its type and documentation
hew query calls src/main.hew:12:5   # who calls the function, and what it calls
hew query symbols --name parse      # declarations by name
```

Both take `--format json`.

`refs` and `calls` also list the places that could be a use but that the
compiler cannot confirm, such as a method call on a value with a type error or
a call through a trait. In JSON they are in `unresolved`; an empty list there
means that the compiler could explain every place with that name.

An editor rename changes the name in every place that uses it, or refuses and
says why. It does not look at names that a running program shows: after a
field is renamed, `{value:?}` prints the new name, and a type written as JSON
uses it as the key. To keep reading JSON that is already stored, give the field
its old key with `#[serial(key = "old_name")]`.

### Applying diagnostic fixes

Preview safe edits with `hew fix --dry-run main.hew`, then apply them
with `hew fix main.hew`. The compiler rechecks changed sources. Automatic
application selects only a single `machine_applicable` alternative per diagnostic
and stays within the selected package or loose module. Dependencies, the standard
library and generated files are left for their owners.

For example, `len_zero_comparison` offers to change `xs.len() == 0` to
`xs.is_empty()` and `0 < xs.len()` to `!xs.is_empty()` for `Vec`, `HashMap`,
`HashSet`, `string` and `bytes`. The editor offers the same edit. If the edit
would delete a comment, the compiler gives advice and leaves the edit to you.

While a program has errors, `hew fix` applies the fixes for errors only: a
warning may be wrong until the rest of the program compiles. Run it again to
act on the warnings. `hew check` ends with the command when there are fixes to
apply.

`hew check --format json` includes each diagnostic's exact `source_hash` and
`fixes`: a title, applicability and byte-range edits. Editors use the same
producer-owned alternatives with document versions and UTF-16 positions. Spelling
choices and underscore-prefix suggestions require a programmer's choice;
`has_placeholders` actions such as missing match arms require completing the
inserted body. Neither is applied automatically. Conflicting edits or changed
inputs stop application before writing. Each file is replaced atomically; an I/O
failure reports which files were updated and which remain.

### Suppressing a lint

`semaphore_progress` warns about locally certain semaphore progress problems,
including exhausting a fresh semaphore through nested acquisition while its
leases remain held. It follows clone aliases and known permit counts (including
`const` integers), and stops drawing conclusions when calls, escapes or control
flow make them uncertain. It is a local diagnostic, not a whole-program deadlock
detector.

Two additional default-warn lints catch provably invalid or unreachable error
paths before run time:

- `invalid_stdlib_literal` warns when a fallible standard-library constructor or
  parser (such as `regex.new`, `url.parse`, `cron.parse`, `semver.parse`,
  `stream.pipe`, `metrics.counter`, `os.set_env`, `http.server.Request.respond`,
  or `password.hash`) receives a provably invalid constant argument.
- `dead_error_handler` warns when `handle` or `?` operates on a `Result` whose
  error type is uninhabited (`Never` or an empty enum).

Unconditionally invalid constant operations — integer or duration division by
zero (`E_DIVISION_BY_ZERO`), out-of-range shift counts (`E_SHIFT_OVERFLOW`),
non-positive `scope within` or negative `after`/`overdue` durations
(`E_INVALID_DURATION`), constant negative or out-of-bounds array indices
(`E_INDEX_OUT_OF_RANGE`), and out-of-range protobuf field numbers
(`E_INVALID_STDLIB_ARG`) — are hard compile-time errors.

```hew
// hew:allow(dead_code)
pub fn reserved_for_future_use() -> i64 { 1 }

fn main() {
    println("hi");
}
```

`hew check`/`hew build`/`hew test` run a lint sweep after type-checking.
`dead_code` (an unreachable, never-called function) is the one most projects
hit first. In a program unit (a compilation root with `main`), it fires on
unreferenced root functions, `pub` included, because `main` (along with
`#[test]`, `#[bench]`, and `#[export]` functions) defines the executable's
entry points. In a library unit (a root without `main`), `pub` root functions
and their transitive callees are treated as reachable. Functions in imported
modules are not checked.

Suppress a finding in-source with `// hew:allow(<lint-name>)` (or
`// hew:allow(all)`) directly above the flagged item — this wins even under
`-D`. Suppress project-wide from the command line with `-A <lint-name>`
(`hew build -A dead_code`), or promote a lint with `-W`/`-D`. All three
flags are repeatable and accept `all` in place of a lint name. The
`dead_code` diagnostic's own suggested fix (`prefix with underscore:
_name`) is aimed at genuinely-unused private helpers; for a deliberately
exported function, reach for `// hew:allow(dead_code)` or `-A dead_code`
instead of renaming your public API to satisfy the linter.

## Structural equality

### Records and payload-bearing enums

Records and enums support `==` and `!=` out of the box; no extra
implementation is needed. Equality is structural: two record values are equal
when every field is equal, and two enum values are equal when they carry the
same variant and every payload field is equal. Fields of any equality-eligible
type participate — integers, `bool`, `char`, `string`, `duration`, nested
records/enums, and **floating-point** fields (`f64`/`f32`, see below).

```hew
type Point {
    x: i64;
    y: i64;
}

enum Color {
    Red;
    Green;
    Blue;
    Custom(i64);
}

fn main() {
    // Record equality — field-by-field
    let a = Point { x: 1, y: 2 };
    let b = Point { x: 1, y: 2 };
    let c = Point { x: 1, y: 3 };
    println(a == b); // true
    println(a == c); // false
    println(a != c); // true

    // Enum equality — unit variants
    println(Color.Red == Color.Red); // true
    println(Color.Red == Color.Green); // false

    // Enum equality — payload-bearing variants
    println(Color.Custom(42) == Color.Custom(42)); // true
    println(Color.Custom(42) == Color.Custom(99)); // false
    println(Color.Custom(42) != Color.Red); // true
}
```

### Vec.contains relies on structural equality

`Vec<T>.contains(v)` walks the vector using the same element-wise equality,
so records and enums with payloads work transparently:

```hew
type Point {
    x: i64;
    y: i64;
}

enum Tag {
    A;
    B(i64);
}

fn main() {
    // Primitive and string elements
    var nums: Vec<i64> = Vec.new();
    nums.push(10);
    nums.push(20);
    nums.push(30);
    println(nums.contains(20)); // true
    println(nums.contains(99)); // false
    var words: Vec<string> = Vec.new();
    words.push("hello");
    words.push("world");
    println(words.contains("hello")); // true
    println(words.contains("bye")); // false

    // Record elements
    var pts: Vec<Point> = Vec.new();
    pts.push(Point { x: 1, y: 2 });
    pts.push(Point { x: 3, y: 4 });
    println(pts.contains(Point { x: 1, y: 2 })); // true
    println(pts.contains(Point { x: 5, y: 6 })); // false

    // Payload enum elements
    var tags: Vec<Tag> = Vec.new();
    tags.push(Tag.A);
    tags.push(Tag.B(7));
    println(tags.contains(Tag.A)); // true
    println(tags.contains(Tag.B(7))); // true
    println(tags.contains(Tag.B(8))); // false
}
```

### Floating-point fields use bitwise (total) equality

Structural equality over a float field is **bitwise**, not IEEE numeric. The
compiler compares the bit patterns that `to_bits()` returns, so:

- it is **reflexive**: `x == x` holds for every value, including `NaN`. Every
  `NaN` has the same bits, so any two compare _equal_.
- `+0.0` and `-0.0` are **distinct** (their bit patterns differ), so a record
  holding `+0.0` is not equal to one holding `-0.0`.

This is deliberately different from the IEEE numeric `==` you get on a bare
`f64`/`f32` expression, where `NaN != NaN` and `+0.0 == -0.0`:

```hew
type Vec2 {
    x: f64;
    y: f64;
}

fn main() {
    let nan = 0.0 / 0.0;
    // Scalar `==` is IEEE numeric.
    println(nan == nan); // false  (NaN != NaN)
    println(0.0 == -0.0); // true   (signed zeros compare equal)

    // Structural `==` over a record is bitwise/total.
    let a = Vec2 { x: nan, y: 1.0 };
    let b = Vec2 { x: nan, y: 1.0 };
    println(a == b); // true   (every NaN has the same bits)
    let pz = Vec2 { x: 0.0, y: 0.0 };
    let nz = Vec2 { x: -0.0, y: 0.0 };
    println(pz == nz); // false  (+0.0 and -0.0 differ in bits)
}
```

Bitwise semantics are what structural equality needs to stay reflexive. This
guarantee applies to **structural positions** — record and enum fields, `Vec`
elements, `HashMap` keys and values, and `HashSet` elements — so a float-bearing record or enum can always find
itself in a `HashMap`/`HashSet` lookup, and dedup over records works correctly.
The hash of a float field is computed from the same bit pattern, so `==`
implies an equal hash and a float-bearing `record` is a sound `HashMap` key.

> **Every container agrees:** `Vec<f64>.contains`, `HashSet<f64>`
> membership and `HashMap<f64, V>` keys all compare by bit pattern, the same
> rule as a float-bearing record field. `[nan].contains(nan)` is `true`
> (reflexive bitwise equality), even though the bare scalar expression
> `nan == nan` is `false` (IEEE). A per-container exception would create a
> second equality authority, so only a bare `f64 == f64`/`f32 == f32`
> expression keeps IEEE semantics.

```hew
type Coord {
    x: f64;
    y: f64;
}

fn main() {
    var m: HashMap<Coord, i64> = HashMap.new();
    m.insert(Coord { x: 1.5, y: 2.5 }, 42);
    let v = m.get(Coord { x: 1.5, y: 2.5 });
    match v {
        .Some(n) => println(n), // 42 — structurally equal key round-trips
        .None => println(-1),
    }
}
```

Float ordering (`<`, `<=`, `>`, `>=`) is unaffected: it stays IEEE-partial. Only
equality (`==`/`!=`) and hashing use the bitwise/total form.

### `bytes` structural equality

`bytes` is a copy-on-write value type implementing `Eq` and `Hash`. Direct
comparisons (`a == b`, `a != b`), `HashMap` keys, and records or enums carrying
`bytes` fields all compare the bytes in order, regardless of the backing buffer.

```hew
type Packet {
    data: bytes;
}

fn main() {
    var buf = b"x";
    buf.push(121);
    println(Packet { data: b"xy" } == Packet { data: buf });
    println(Packet { data: b"xy" } == Packet { data: b"xz" });
}
// Output:
// true
// false
```

Note that `Vec.contains` retains a narrower layout-equality gate that currently
rejects `bytes`-bearing elements. Use an explicit loop or equality check there.

## Shipped surfaces

Each subsection below is a runnable snippet; a full idiomatic program per
surface lives under [`examples/v05/surfaces/`](../examples/v05/surfaces)
(text surfaces), [`examples/pipe/`](../examples/pipe) (pipes), or
[`examples/net/`](../examples/net) (networking).

### `#[wire]` — network-serializable schema types

```hew
import std.encoding.json;

#[wire]
type UserCreated {
    id: u64 @1;
    name: string @2;
}

fn main() {
    let e = UserCreated { id: 42, name: "ada" };
    let j = json.encode(e);
    println(j); // {"id":42,"name":"ada"}
    match json.decode<UserCreated>(j) {
        .Ok(back) => println(back.name), // ada
        .Err(_) => println("parse failed"),
    }
}
```

Fields and enum variants have numeric wire identities. Explicit `@N` tags
are preserved; omitted tags are assigned in declaration order, starting at 1
for fields and 0 for variants and skipping every explicit or reserved number.
Use `reserved @N;` for a removed identity. Reordering automatically numbered
members can break compatibility; pin the numbers when evolving a published
schema (HEW-SPEC-2026.md §7.2).

Add `#[open]` to a `#[wire]` enum to let older readers accept new numeric
tags. The unnamed value keeps the tag and any payload bytes. Different
unknown tags or payloads remain distinct in a `HashSet` or as `HashMap` keys.
A wildcard or a binding matches it, including inside a pattern like
`.Some(x)`. Outside the declaring package, a direct match still needs
a final unguarded `_` arm. You cannot construct the unnamed value.
Encoding it or reaching a known-only match inside the declaring package
raises a recoverable fault. Closed wire enums reject unknown tags on decode.

Generic wire declarations use the same rules:

```hew
#[wire]
type Envelope<T> { value: T; }

#[wire]
enum Outcome<T> { Ready(T); Missing; }
```

`Envelope<string>` and `Outcome<i64>` can be encoded and decoded. Concrete
arguments must be data: actor handles, resources, callables and ambiguous
nested options are refused at the codec or remote-actor boundary. Renaming
`T` preserves the schema; changing a field to another parameter does not.
`hew wire check` compares generic parameter positions and expanded declarations
from `#[wire] machine` using the same compatibility rules.

Both schema files pass through the ordinary frontend. Compatibility uses the
checked member types and effective encoded keys, including `#[serial(key =
"name")]`, case conversion and skipped fields. A source field can be renamed
while preserving its explicit encoded key and numeric tag; changing that key
changes the text schema.

Use `hew check --show-costs program.hew` to inspect every verified wait, copy
and resource close chosen by the compiler for each source line:

- **Copy kinds:** bit copy (`bit_copy`), atomic reference-count retain
  (`retain` — strings, `bytes`, actor handles, `Rc`/`Weak`, ordinary copies
  of shared trait objects, descriptor-backed `Vec`/`HashMap`/`HashSet`/`[T; N]` values, and
  an `indirect enum` of plain data),
  field-by-field structural copy (`structural_copy`), element copy
  (`element_copy` — collection slices, vector appends, map/set projections and
  owned-element cursors), deep copy (`deep_copy` — `bytes` concatenation,
  literal-prefix `string` concatenation such as `"a" + x`, and encoding
  clones), authored `impl Clone` (`user_clone` — including an explicit
  `.clone()` of a shared trait object, which runs its payload's Clone
  whatever that payload is) and conditional CoW detach on
  write (`conditional_detach` — including variable-prefix `string`
  concatenation such as `x + "!"`, paired with a `retain` when `x` stays
  live, and a match that takes the fields out of an `indirect enum` value
  whose node another copy may still hold).
- **Close kinds:** lexical scope exit (`scope_exit_close`), early return or
  `?` propagation (`early_return_close`), overwriting an occupied binding
  (`replacement_close`), temporary or losing `select` arm close
  (`temporary_close`), direct `.close()` call (`explicit_close`), abandoned
  generator or linear close (`abandon_close`) and exceptional unwind cleanup
  (`exceptional_close`).

Add `--format json` (`hew check --show-costs --format json program.hew`) for
machine-readable output. Unlike plain `hew check --format json` (which prints
a bare diagnostic array), `--show-costs --format json` always prints an object
envelope `{ "events": [...], "diagnostics": [...] }` on both success and error
(with `"events": []` and a non-zero exit code when checking fails). Each entry
in `events` carries:

- `file` (optional string) and `span` (optional object with 1-based
  `start_line`, `start_col`, `end_line`, `end_col` and 0-based byte offsets
  `start_byte`, `end_byte`),
- `category`: `"wait"`, `"copy"` or `"close"`,
- `action`: one of the 36 stable action identifiers —
  - waits: `actor_ask`, `actor_submit_wait`, `actor_stream_start`,
    `actor_lifecycle_wait`, `actor_observation_wait`, `supervisor_wait`,
    `sleep`, `sleep_until`, `task_await`, `scope_join`, `select`,
    `stream_recv`, `stream_send`, `generator_next`, `generator_yield`,
    `native_io`, `offload` (including `#[blocking_on]` calls),
    `semaphore_acquire`, `service_call`,
    `suspending_call`, `suspending_indirect_call`, `suspending_dyn_call`;
  - copies: `bit_copy`, `retain`, `structural_copy`, `element_copy`,
    `deep_copy`, `user_clone`, `conditional_detach`;
  - closes: `scope_exit_close`, `early_return_close`, `replacement_close`,
    `temporary_close`, `explicit_close`, `abandon_close`, `exceptional_close`,
- `subject` (optional binding or call target), `type` (optional public type
  name), `detail` (human-readable description), `callable` (enclosing callable
  name), `generic_args` (array of concrete type arguments, omitted when empty),
- `conditional` (boolean — true for conditional leaves, losing `select` arms,
  exceptional cleanups and possible CoW detaches) and `generated` (boolean —
  true for compiler-generated bodies omitted from text output).

Starting an actor stream registers a request without waiting. The first read
can wait for mailbox admission, so the report shows `stream_recv` there.
The `actor_stream_start` identifier remains reserved for compatibility.

Editors using `hew lsp` surface the same cost details on hover automatically
and provide opt-in inline hints controlled by the canonical boolean setting
`hew.inlayHints.costs` (default `false`, configured through
`initializationOptions` or `workspace/didChangeConfiguration`).

Use `hew query cow program.hew` to inspect ownership at actor sends
and typed codec calls. Codec entries show the demanded format and direction,
borrowed input and checked member keys and tags. The compiler emits codec walks
for the formats, types and directions the program uses. JSON encoding writes
directly into its output buffer; decoding uses the ordinary strict reader.

A field
marked `optional` must have type `Option<T>`; the marker admits only a value
that can represent absence. Presence and value shape are separate contracts:

| Declaration | Encode | Missing key | Explicit `null` |
| --- | --- | --- | --- |
| `value: T @1` | key is always emitted | decode error | decode error |
| `value: Option<T> @1` | key is always emitted; `None` is `null` | decode error | `None` |
| `value: Option<T> @1 optional` | `None` omits the key; `Some` emits it | `None` | `None` |

`Option<Option<T>>` is rejected because the null encoding cannot distinguish
its inhabitants. Unknown numeric CBOR tags and unknown JSON/YAML names remain
tolerated. Changing an existing field between required and `optional` changes
wire behaviour, so `hew wire check` rejects the change in either direction.

`json.encode(e)` and `json.decode<T>(text)` round-trip a wire type through
JSON. Every format module (`cbor`, `json`, `yaml`, `toml`, `msgpack`) offers the
same pair, and `decode` returns `Result<T, wire.DecodeError>` whose error names
the path of the value that did not fit; the type is named at the call, and an
unannotated `json.decode(text)` is `E_TYPE_ANNOTATION_NEEDED`. A document may
nest 127 levels deep, and in TOML at most 80 of them may be nested tables, or
nested arrays in one value: `decode` returns an error past that, and `encode`
faults with `cannot encode: nesting exceeds the limit of 127`. Bare values that
implement `Serializable`, including admitted `HashMap` and `HashSet` shapes, use
the same functions. Ordinary records, enums and tuples are also data when
their members are data, as are admitted `Vec`, `HashMap`, `HashSet`, `Option`
and `Result` shapes. Resources, actor handles and callables are refused where
the codec is called. Remote actors additionally require wire schemas for
named records and enums:

```hew
import std.encoding.cbor;
import std.encoding.json;

#[wire]
type Feature {
    enabled: bool @1;
}

fn main() {
    var features: HashMap<string, Feature> = HashMap.new();
    features.insert("preview", Feature { enabled: true });
    let text = json.encode(features);
    let parsed = json.decode<HashMap<string, Feature>>(text) handle error {
        println(f"decode failed: {error}");
        return;
    };
    println(parsed.len());
    let bytes = cbor.encode(features);
    let decoded = cbor.decode<HashMap<string, Feature>>(bytes).expect("decode");
    println(decoded.len());
}
```

Text formats key a record field by its name. `#[serial(key = "..")]` on a
field sets its exact key, and `#[serial(case = "..")]` on the type renames every
key (`camelCase`, `PascalCase`, `snake_case`, `SCREAMING_SNAKE`, `kebab-case`);
a field key wins over the type's case. Both directions use the renamed key, so
a document produced elsewhere decodes into idiomatic field names:

```hew
import std.encoding.json;

#[serial(case = "PascalCase")]
type RadioStats {
    #[serial(key = "PacketsRecv")]
    packets_received: i64;
    last_snr: f64;
}

fn main() {
    let stats = json.decode<RadioStats>("{\"PacketsRecv\":12,\"LastSnr\":6.5}").expect("decode");
    println(stats.packets_received); // 12
    println(json.encode(stats)); // {"PacketsRecv":12,"LastSnr":6.5}
}
```

`yaml`, `toml` and `msgpack` provide the equivalent surface. TOML has no null
and its documents are tables, so `toml.encode` and `toml.decode` refuse a
non-record root or a `#[wire]` record with a required `Option` field at compile
time (`E_FORMAT_CANNOT_REPRESENT`); mark the field `optional`. Each codec call
uses the same typed descriptor and compiler-emitted thunks as actor transport;
collections need no format-specific methods or wrapper record. A malformed
document returns `Err` rather than trapping.

The runtime envelope used for actor-to-actor message transport is CBOR; the
text surfaces are for cross-service and file I/O. Use `hew wire check
<file.hew> --against <baseline.hew>` to check schema
compatibility between two versions of a wire type.

Full example: [`examples/playground/types/wire_types.hew`](../examples/playground/types/wire_types.hew). Spec: HEW-SPEC-2026.md §7.

### `#[resource]` and `#[linear]` — compiler-checked resource ownership

```hew
#[resource]
type Conn {
    fd: i64;
}

impl Conn {
    fn close(consume self) {
        println(f"closing fd {self.fd}");
    }
}

fn main() {
    let c: Conn = Conn { fd: 7 };
    println("work");
    // c drops at scope exit here; Conn.close(c) runs automatically.
}
```

```hew
#[linear]
type Tx {
    id: i64;
}

impl Tx {
    fn commit(consume self) {
        println(f"commit {self.id}");
    }
    #[on(abandon)]
    fn rollback(consume self) {
        println(f"rollback {self.id}");
    }
}

fn main() {
    let t = Tx { id: 1 };
    t.commit(); // commit 1
}
```

Both attributes are affine — the compiler enforces a single live binding per
value via the move checker — but they differ in what happens at scope exit.
A `#[resource]` type auto-closes through `close(consume self)` returning unit
unless closed early; a `#[linear]` type has **no** implicit drop on a normal exit —
leaving one unconsumed there is a compile error. Its one `#[on(abandon)]` method
runs instead when a fault, a cancellation or an undelivered message releases a
live value, and `abandon(value)` runs it explicitly. This action cannot
suspend. If releasing a value requires a wait, put the wait in a separate
consuming method such as `finish`. Neither type supports a user-defined
`impl Drop`.

The `close` method (for `#[resource]`) and any `consume self` method (for
`#[linear]`) must be declared in a sibling `impl` block, never inline in the
type body — an inline declaration is rejected at parse time. A factory
function that constructs and returns a `#[resource]` or `#[linear]` value
works the same whether it lives in the current module or an imported one —
close/consume discipline is enforced on the value, not on where it was built.

On a `#[resource]`, `#[opaque]` or `#[linear]` type, only an inherent impl may
supply `close`. A trait impl cannot define a second `close`, even when
its signature differs. The inherent `close` cannot suspend.
The checker names the call that can wait, even if a helper makes the wait.
Put work that waits in an explicit operation such as `finish` and call it
before releasing the value.

A `close` body can fail. When it panics, its owner still finishes releasing
everything else it holds — the rest of the scope's locals, the other elements
of a vector, the remaining fields of a record — and the failure leaves the
frame afterwards. The first failing `close` is the failure you see; later ones
print under it as `hew: secondary failure:` lines. So a broken `close` strands
nothing behind it, and an actor whose two state fields both fail to close still
closes both.

`_` binds nothing, so it does not take the value it is given. A place keeps its
value, and a temporary is cleaned up at the end of the statement:

```hew
#[resource]
type Conn {
    fd: i64;
}

impl Conn {
    fn close(consume self) {
        println(f"closing fd {self.fd}");
    }
}

fn open(fd: i64) -> Conn {
    Conn { fd: fd }
}

fn main() {
    let c = open(7);
    let _ = c; // c is still open and usable
    match c {
        _ => println(f"fd {c.fd}"), // fd 7
    }
    let _ = open(8); // closing fd 8
    println("done"); // done, then closing fd 7
}
```

A `#[linear]` value under `_` is still unconsumed: `let _ = begin();` is
`E_MUST_CONSUME`. Consume it, or call `abandon(value)`.

Full example (`#[linear]`): [`examples/v05/linear/accept/linear_consumed_via_rollback_on_err.hew`](../examples/v05/linear/accept/linear_consumed_via_rollback_on_err.hew). For `#[resource]`, see HEW-SPEC-2026.md §3.7.8.

### `#[opaque]` — FFI-backed handle types

```hew
#[opaque]
pub type FileHandle {
}
```

An `#[opaque]` declaration exposes an external handle without fields or a
record-literal constructor. Use its declared ownership and release contract;
opacity does not make a handle freely copyable or remove cleanup obligations.
A resource's close method consumes its receiver and returns unit. Fallible
completion is a separate operation whose result the caller handles.

A user-defined opaque handle has one owner. Binding it to a new name,
storing it in a field or passing it to a `consume` parameter moves it.
This also applies to values containing the handle. You can borrow a live
handle for repeated foreign calls. Use a `consume` parameter to return
the handle or transfer it into an actor at `spawn`. After that transfer,
operate on the handle through the actor. A handle cannot satisfy `T: Send`,
cross into a forked task or travel in a local or remote message.

### Pipes — `sink.send(x)` / `stream.recv()`

One pipe family moves data between actors, sockets and files: `Sink<T>`
writes, `Stream<T>` reads. `stream.pipe(capacity)` makes an in-memory pair,
`stream.open(path)` reads a file, and `conn.split()` gives a socket's two
directions separate owners. Items can be any sendable value — primitives,
`string`, `bytes`, records, enums, containers (such as `Vec<T>`), machines,
actor handles, or transferable resources (such as `net.Connection`); the halves
are move-only handles themselves, moving between actors as messages or state
fields, and unread resources still queued when a stream closes are closed
automatically.

```hew
import std.stream;

type Order {
    id: i64;
    note: string;
}

actor Producer {
    let out: stream.Sink<Order>;

    receive fn emit(id: i64, note: string) {
        self.out.send(Order { id: id, note: note }).expect("send");
    }

    receive fn done() {
        self.out.finish();
    }
}

fn main() {
    let (orders, input): (stream.Sink<Order>, stream.Stream<Order>) = match stream.pipe(4) {
        .Ok(pair) => pair,
        .Err(error) => panic(to_string(error)),
    };
    let producer = spawn Producer { out: orders };
    let _ = producer.emit(1, "first");
    let _ = producer.emit(2, "second");
    let _ = producer.done();
    for order in input {
        println(f"{order.id} {order.note}"); // 1 first, 2 second
    }
}
```

`sink.send(x)` waits for capacity and returns `Result<(), SendError>`:
`.Err(SendError.Closed)` once the reader is gone. Discarding that result is
a compile error (`E_RESULT_DROPPED`); handle it, or write `let _ =`.
`try_send` never waits and adds `.Err(SendError.Full)`. `stream.recv()`
yields `Option<T>` and `None` is end of data only; `for item in input`
drains to the end. A zero-length `bytes` or empty `string` is an item.
Both calls suspend the calling turn instead of blocking a worker.

`sink.clone()` adds a producer; the pipe ends when the last one finishes.
`sink.finish()` publishes the end and keeps the handle (on a socket it
sends FIN); `close()` consumes either half, and scope exit releases a live
half the same way. A sink released by a crashing actor faults the pipe:
the reader traps instead of seeing a clean end. A sink released by a
normal return or stop ends the pipe cleanly.

`Stream<bytes>` re-frames with `lines()` (text lines), `chunks(n)` (byte
frames) and `take(n)`; each consumes the stream it adapts. `stream.forward(from, to)`
drains a stream of `Result` items into a sink, finishes it and returns the
first error. A `Stream<T>` is also a
`select` source: `item from input.recv() => ...` binds `Option<T>`. Full
example: [`examples/pipe/`](../examples/pipe).

### Handling transport read errors

For a direct socket read, `conn.recv()` returns `.Ok(.Some(chunk))`,
`.Ok(.None)` at clean EOF or `.Err(error)` on failure. Use `conn.recv()?` in
a function that propagates `fs.IoError`.

Files opened with `stream.open`, socket read halves from `conn.split()`
and a child's piped stdout and stderr yield `Result<bytes, fs.IoError>`.
A read failure produces one final `Err`. The next receive returns `None`
immediately. A losing `select` arm leaves the bytes and any pending error
for the next read, even on a direct `conn.recv()`.

Ready data and EOF take precedence over an expired deadline. A read that
would wait returns `fs.IoError.TimedOut`. If the deadline passes during a
synchronous file read, you receive the completed chunk before the timeout.

```hew
import std.fs;
import std.stream;

fn print_lines(path: string) fails fs.IoError {
    let file = stream.open(path)?;
    for line in file.lines() {
        println(line?);
    }
}

fn main() {
    if let .Err(error) = print_lines("notes.txt") {
        println(error);
    }
}
```

Both `lines()` and `chunks(n)` propagate the read error. Only clean EOF
flushes a partial line or chunk. Use `file.lines().collect()?` to join
the lines, or `stream.forward(file, output)?` to copy the bytes.
A framed stream reports a read failure as `stream.CodecError.Io(error)`
so you can distinguish it from an incomplete frame at clean EOF.

### Reading from an actor

Calling a `receive gen fn` creates a stream. Its first read starts one
exclusive turn on the actor. Before calling the producer again, close the
stream, read to the end or read its terminal failure. Otherwise a call from
another actor can crash the waiting turn with `CrashKind.WaitCycle`. A call
from `main`, even through a task it awaits, returns `.Err(.Trapped(info))`
with that kind. Closing early cancels the producer and keeps its changes.

Even a producer without a `fails` clause can crash or be unavailable.
Its stream carries `Result<Y, ActorError<Never>>`. Handle each item as
you would a reply to an actor call.

```hew
actor Counter {
    #[nowait]
    receive gen fn numbers() -> i64 {
        yield 7;
    }
}

fn main() {
    let counter = spawn Counter;
    let numbers: Stream<Result<i64, ActorError<Never>>> = counter.numbers();
    for item in numbers {
        match item {
            .Ok(number) => println(number),
            .Err(error) => println(error),
        }
    }
    stop(counter);
    stopped(counter);
}
```

`#[nowait]` checks the handler body. Reading the stream can still wait.
If the producer yields a `Result` as data, its errors arrive as
`.Ok(.Err(e))` and the next item can still arrive.

A handler declared `receive gen fn rows() -> Row fails DbError` gives you
`Stream<Result<Row, ActorError<DbError>>>`. Each row arrives in `Ok`.
After the last successful row, a declared failure arrives as
`.Err(.Failed(error))` and a crash as `.Err(.Trapped(info))`. Reading either
error releases the producer immediately. The next read returns `None`.
Use `error.split()` on an `ActorError` to get `.Ok(e)` for a declared
failure. All other errors, including delivery failures and the reader's
deadline, stay in `Err` with their original payloads.

### Regex patterns in match arms

Use `as` to name a match object. Its fields are available in the guard and
the arm body. A pattern without `as` only tests the input. A group named
`name` never introduces or shadows a local variable called `name`.

```hew
fn greet(line: string) -> string {
    match line {
        re"^hello (?P<name>.+)$" as m if m.name != "skip" => f"Hello, {m.name}!",
        _ => "Hello!",
    }
}

fn main() {
    println(greet("hello Zoë"));
}
```

Use a valid Hew field name for each named group. A group that participates
in every match gives a `string` field. For example, `(?P<x>a*)` can capture
`""`. A group that an alternative or repetition can skip gives an
`Option<string>` field. With `(?P<x>a*)?`, a participating empty group
gives `.Some("")` and a skipped group gives `None`. You can return the
captured strings or pass them to another function.

Regex alternatives separated by `|` can bind the same object when their
named fields have the same names and types. The groups can appear in
different orders. For example, `re"^(?P<x>a)$" as m | re"^(?P<x>b)$" as m`
makes `m.x` available for either match.

### Regex captures — `capture` / `find_all` / `captures`

```hew
import std.text.regex;

fn main() {
    let re = regex.new("(?P<k>[a-z]+)=(?P<v>[0-9]+)").expect("valid pattern");
    let text = "a=1 bb=22";
    match re.capture(text, "v") {
        .Some(v) => println(f"first value: {v}"),   // first value: 1
        .None => println("none"),
    }
    let rows = re.captures(text);
    for i in 0..rows.len() {
        let key = match rows.group(i, 1) { .Some(g) => g, .None => "?" };
        let val = match rows.group(i, 2) { .Some(g) => g, .None => "?" };
        println(f"{key} -> {val}");   // a -> 1 ; bb -> 22
    }
    re.close();
}
```

Compile a pattern with `regex.new`; invalid syntax returns `RegexError.InvalidPattern`. `capture(input, group)` returns
one group of the FIRST match as an `Option<string>`; name the group by its index
or its name. Group 0 is the whole match. `find_all` returns every whole match as a `Vec<string>`;
`captures` returns a row-major `CaptureMatches` table — `rows.len()`
rows, `rows.width()` groups each, read with `rows.group(row, col)` /
`rows.whole(row)`. `Pattern` is a `#[resource]` — it auto-closes at scope
exit; call `close()` to release it early. Full example:
[`examples/v05/surfaces/regex_captures.hew`](../examples/v05/surfaces/regex_captures.hew).

### Templates — `parse` and `render`

```hew
import std.text.template;

fn main() {
    var ctx = template.new_ctx();
    ctx.set("name", "Hew");
    var xs: Vec<string> = Vec.new();
    xs.push("a");
    xs.push("b");
    ctx.set_list("xs", xs);
    let t = template.parse("hi {{.name}}:{{range .xs}} {{.}}{{end}}") handle error {
        println(f"template parse failed: {error}");
        return;
    };
    match t.render(ctx) {
        .Ok(s) => println(s),   // hi Hew: a b
        .Err(_) => println("error"),
    }
}
```

Build a flat `Ctx` with `new_ctx()` in a `var` binding, then call its
`set` method for any value with `Display`, or `set_list` for a list of strings. `parse` compiles a
Go-style template — `{{.key}}` substitutes, `{{if .key}}…{{end}}` is conditional,
`{{range .list}}…{{.}}…{{end}}` iterates with `.` bound to each item. Render with
`t.render(ctx)`, which returns a checked result. Propagate
its error with `?`, recover with `handle`, or use `expect` for a known-valid
template. `TemplateError` supports `Display`. Full example:
[`examples/v05/surfaces/template_render.hew`](../examples/v05/surfaces/template_render.hew).

### Unicode scalars and character methods

```hew
fn main() {
    let text = "Aé!";
    println(f"scalars={text.len()} bytes={text.byte_len()}");
    for c in text.iter() {
        println(f"cp={c.as_i64()} upper={c.is_upper()} width={c.len_utf8()}");
    }
    assert('f'.to_digit(16).expect("hex digit") == 15);
    assert((0xD800).try_to_char().is_none());
}
```

`is_digit` recognises ASCII digits; `is_letter` recognises Unicode Alphabetic.
`is_alphanumeric` combines those two. Other character predicates are
`is_whitespace`, `is_upper`, `is_lower`, `is_punctuation`, `is_control` and
`is_ascii`. Character `to_upper`, `to_lower` and `to_title` preserve one scalar;
use string case conversion for mappings that expand, such as `"ß".to_upper()`.
Full example: [`examples/v05/surfaces/unicode_runes.hew`](../examples/v05/surfaces/unicode_runes.hew).

### Read input line by line

`io.lines()` yields the lines of standard input until it ends. Each item is a
`Result`, because a read can fail:

```hew,no_run
import std.fs;
import std.io;

fn main() fails fs.IoError {
    var errors = 0;
    for line in io.lines() {
        if (line?).contains("ERROR") {
            errors += 1;
        }
    }
    println(f"{errors} errors");
}
```

`io.read_line()` reads one line and returns `None` at the end of input, which
suits a prompt. `io.read_all()` reads everything into one string. For text
already in memory, `text.lines()` returns its lines as a `Vec<string>`; a
final newline does not add an empty line.

### Wait for a pipe to accept output

On Unix, `std.io.watch_writable(fd)` lets a task wait for space in a pipe or
socket the program already owns. Use `select` to bound the wait. The watch
owns a duplicate descriptor, so closing it leaves the original open.

The [example](../examples/io/wait_for_pipe.hew) writes a short status line to a
pipe on standard output. It reports a timeout on standard error and exits 1
if the reader leaves the pipe full.

```sh
hew build examples/io/wait_for_pipe.hew -o wait-for-pipe
./wait-for-pipe | cat
```

The pipe has one writer and the message fits in a single pipe write. When
sharing a descriptor, use nonblocking writes and wait again if another
writer takes the available space. A closed peer also wakes the watch, and the
write reports that outcome. Regular files do not support readiness watches.

Handle `io.WatchError.NotOpen` for a closed descriptor, `.Unsupported` for
an incompatible descriptor or platform, and `.System(detail)` for an
operating-system failure such as descriptor exhaustion.

### Scanner — line and word tokenisation

```hew
import std.io.scanner;

fn main() {
    for word in scanner.from_string("alpha beta\ncolour", .Words) {
        println(word);
    }
    let lines = scanner.from_string("first\n\nlast").filter(|line| line != "");
    println(lines.count());   // 2
}
```

A `Scanner` is an iterator of the lines it has not read yet, or of the words
when it is made with `.Words`. `scanner.from_string(text)` scans a string,
`scanner.from_stdin()` all of standard input and `scanner.from_file(path)` a
file; the last two fail with `fs.IoError`. Full example:
[`examples/v05/surfaces/scanner_tokens.hew`](../examples/v05/surfaces/scanner_tokens.hew).

### Suspending HTTP — async client + server

The flagship networking surface is a suspending HTTP/1.1 client and
server built on `net.connect` / `net.listen` plus the pure-Hew codecs in
`std.net.http.codec`. A server handler
accepts a connection, drives a `conn.recv()` loop until the
request is buffered, then replies; a client writes a request and reads the
response. Each call suspends the handler (not the worker), so one worker can
serve and fetch on the same thread. The request/response codecs are pure and
runnable in isolation:

```hew
import std.net.http.codec;

fn main() {
    let parts = codec.split_address("http://127.0.0.1:8080/health");
    println(f"connect to {parts.0}");   // connect to 127.0.0.1:8080
    let raw = "HTTP/1.1 200 OK\r\nContent-Type: application/json\r\n\r\n{\"ok\":true}";
    let resp = codec.parse_response(raw).expect("valid response").expect("complete response");
    println(f"status={resp.status()} type={resp.content_type().expect("content type header")} body={resp.body()}");
}
```

Build requests with `build_request(method, host, path)`, handling
`BuildError`. Parse replies with `parse_response`, which returns
`Result<Option<Response>, ResponseError>`:
`.Ok(.None)` needs more input, and `Err` reports malformed or oversized input.
A complete response provides `status()` / `body()` / `header(name)` /
`content_type()`. The server side uses `parse_request`, returning
`Result<Option<Request>, RequestError>`, then reads `method()` / `path()` /
`header(name)` from a complete request. `remaining()` returns what the buffer
held after the body, so a pipelined request starts the next parse.
`build_response(status, body, content_type)`
builds a reply, or returns a `BuildError`. A handler can open its own `Listener` or `Connection`.
An actor can also own a handle passed at construction. A supervisor that
needs to restart a child must be able to recreate its inputs. Full client+server program (two routes):
[`examples/net/http_await_service.hew`](../examples/net/http_await_service.hew)
(run with `HEW_WORKERS=1` to exercise serving and fetching on one worker).

### First completion and first success

Use `select` with an ordinary call in each arm when the first completion
wins, even if it is an `Err`. This replaces `await race [a(), b()]`.
The wait cancels and drains losing calls. If you select on task handles
you already forked, losing tasks remain owned by their enclosing scope.

Use `first_ok` from `std.concurrency` to keep waiting after an ordinary failure.

```hew
import std.concurrency;

fn primary() -> Result<i64, string> { .Err("offline") }
fn replica() -> Result<i64, string> { .Ok(42) }

fn main() {
    let calls: Vec<fn[send, suspends]() -> Result<i64, string>> = [primary, replica];
    match concurrency.first_ok(calls) {
        .Ok(value) => println(value),
        .Err(errors) => {
            for message in errors { println(message); }
        },
    }
}
```

Every call starts. The first success cancels the other producers and
waits for their cleanup before returning. If every call fails, `Err`
contains every error in failure order. Empty input returns `.Err([])`.
A producer fault propagates through the enclosing scope.

To send a second request only when the first is slow, pass `stagger`. The calls
then start in order, each one that long after the last, or as soon as a running
call fails. Calls that have not started when one succeeds never run:

```hew
import std.concurrency;

fn ask(name: string, delay: duration) -> Result<string, string> {
    sleep(delay);
    .Ok(name)
}

fn main() {
    let calls: Vec<fn[send, suspends]() -> Result<string, string>> = [|| ask("near", 2s), || ask("far", 5ms)];
    match concurrency.first_ok(calls, stagger: 50ms) {
        .Ok(name) => println(name), // far
        .Err(_) => println("no server answered"),
    }
}
```

### Deadlines for calls and I/O

A receive handler inherits the deadline of the request it is handling.
Whenever it waits on a call, send, stream read or standard-library I/O, the
earliest deadline wins. That includes every enclosing `scope within` and
the operation's own timeout. For example, `client.get(url, timeout: 2s)`
has only 500 ms to finish if the caller has 500 ms left. A second HTTP
request can use whatever remains of the inherited budget. There is no
process-wide timeout setter.

```hew,no_run
import std.net.http.client;

actor Gateway {
    receive fn fetch(url: string) -> string fails client.HttpError {
        let response = client.get(url, timeout: 2s)?;
        response.body()?
    }
}

fn main() {}
```

Use `deadline_remaining()` to pass the current budget to a blocking library.
This call never suspends, so you can use it inside an interceptor or in
`fn[nowait]` code. It returns `None` without an ambient deadline and
`.Some(0ns)` once the deadline has passed.

| Deadline | Effect |
| --- | --- |
| Incoming request | A later I/O operation reports its typed timeout, such as `HttpError.TimedOut` or `NetError.TimedOut`. The handler can finish its turn. |
| `scope within d { .. } handle failure { .. }` | Cancels the scope and waits for child and resource cleanup. |
| `timeout: d` on an operation | Shortens this wait only. A zero budget allows no waiting. |
| `after d => ..` inside `select { }` | Ends the wait for the first of several sources. |
| `conn.set_read_timeout(d)` or `conn.set_write_timeout(d)` | Limits operations on that socket. Progress can restart an inactivity timer only within the original deadline. |

An incoming deadline leaves `sleep` and `sleep_until` alone. It stays with
the request, so a spawned actor, one-way message or timer does not inherit it.

For a transport read, ready bytes or clean EOF win over expiry. When a read
would wait, `conn.recv(timeout: 2s)` returns `.Err(fs.IoError.TimedOut(_))` at
the earliest deadline. A split read half delivers the error as its final
item and returns `None` on the next read.

Use `net.connect(address, timeout: 2s)` for connection establishment and
`server.set_request_timeout(2s)` for incoming HTTP request bodies. TCP timeout
setters accept a negative duration to clear the socket's limit. DNS calls such as
`dns.resolve(host, timeout: 500ms)` and `dns.lookup_host(host, timeout: 1s)`
return `NetError.TimedOut` before resolution if the budget is zero or negative.
The QUIC stream timeout methods disable their local limit for non-positive durations. Positive
fractional milliseconds round upward at native APIs that use milliseconds.

An operation that finishes before the timer wins keeps its result. If the
deadline interrupts `conn.send(data)`, `SendError.WriteTimedOut(n)` reports
how many bytes reached the OS. For `fs.write_atomic`, a timeout before the
worker starts is `CommitError.NotCommitted`. Once the worker has started,
a timeout is `CommitError.Uncertain` because the replacement may still happen.

Use a value-producing scope to recover its structured failure after cleanup.

```hew
fn work() -> i64 { sleep(10ms); 42 }
fn main() {
    let result = scope within 1s {
        let task = fork work();
        await task
    } handle failure {
        println("work did not complete");
        0
    };
    println(result);
}
```

An operation's ordinary `Err` stays a value to handle at the call. Explicit
`exit(code)` flushes standard streams and terminates without scope cleanup.
An unrecovered fault prints its typed diagnostic and exits 1; an explicit
non-zero program exit status is preserved.

### Authenticated remote actor calls

Mark the receive handlers you want to publish with `#[wire]`. Other
handlers stay local. The arguments and results cross the node using Hew's
checked wire codec.

```hew
import std.net;

actor Echo {
    #[wire]
    receive fn handle(value: i64) -> i64 {
        value
    }
}

fn offer_echo(peer: net.PeerSession, echo: Echo, keep_alive: Stream<i64>) {
    let export = peer.export(echo).expect("service offer accepted");
    let _ = keep_alive.recv();
    export.close();
}

fn use_echo(peer: net.PeerSession) {
    let echo: Echo = peer.receive_service<Echo>().expect("receive Echo service");
    match echo.handle(7) {
        .Ok(answer) => println(f"answer={answer}"),
        .Err(_) => println("call failed"),
    }
}
```

The issuer keeps the returned `net.Export<Echo>` alive while the recipient
needs admission. Closing or dropping it revokes future calls through that
grant. The recipient receives an ordinary `Echo` handle and calls
`echo.handle(7)` like a local actor; completion calls wait for the handler and
return `Result`.

To offer an actor by name, keep its `Node.publish` result alive. An admitted
caller can obtain the handle with `Node.lookup<Echo>("echo")`. Both typed
lookup and a direct session offer check the remote contract. A client
receiving a concrete actor type must be able to call every receive handler
over the wire. For discovery metadata alone, `cluster.wait_registered(name)`
returns a `Location`, which cannot authorize a call.
An imported service cannot be exported onward: `peer.export` refuses it with
`ActorError.RoutingFailed`.

To distribute the API without the implementation, generate a Hew module.

```sh
hew wire emit examples/distributed/kv_server.hew --actor KeyValue > store.hew
```

The module contains the interface and the wire types its operations use.
For example, if a request contains `events.Event`, the module includes the
public `#[wire]` declaration of `Event` and the wire types its fields need.
A client imports only the generated module. Imports used solely by the
implementation stay private.

If `main.hew` imports `original as active` and starts `active.Worker`,
generate its API from the same entry point. Use the actor's declaration
path even when the program uses an import alias.

```sh
hew wire emit main.hew --actor original.Worker > view.hew
hew wire check main.hew --against view.hew
```

For a public actor that exports a `compute` handler with `#[wire]`, the
generated module looks like this. You can also write this view by hand.

```hew
#[wire(owner = "original.Worker")]
pub interface Worker {
    receive fn compute(value: i64) -> i64;
}
```

The client can `import view as api;` and receive `api.Worker` without
installing the provider. Keep the owner when copying the declaration.
A grant for a root `Worker` or for `another.Worker` cannot satisfy this
request, even with the same `compute` signature. If the provider already
implements a named interface, the generated module preserves that
interface's identity.

A service contract names each payload type by its declaration name alone, and
the generated module has one namespace. If the service needs both
`events.Event` and `audit.Event`, give the types distinct declaration names.
The compiler refuses a service that reaches both, so adding a handler never
renames a type an existing client uses.
Changing an import alias leaves the declaration name unchanged. The compiler
also rejects private imported types and names hidden by a generic parameter
before writing any output.

Before deploying a new version, run
`hew wire check examples/distributed/kv_server.hew --against store.hew`
to compare its service operations and data declarations with the published
module. The client can import the file with `import store;` and receive
the handle with `Node.lookup<store.KeyValue>("kv")`. Its normal calls
such as `kv.get("hello")` need no stub implementation.

To give another team a package, use a new directory with an importable
name. The package includes the public source, a README and a versioned
`contract.json` file containing the service owner, operation signatures
and shared payload schemas.

```sh
hew wire emit examples/distributed/kv_server.hew --actor KeyValue --package store
hew wire check examples/distributed/kv_server.hew --against store/store.hew
```

Review `store/hew.toml` before publishing. Set the version, `authors` and
`license` there. If you have configured `author` and `license` under
`[defaults]` in your Hew home’s `config.toml`, emission uses those values
just as `hew init` does. The generated `include` list limits the archive to
the manifest, public module, README and contract metadata.

To try the handoff locally, run `hew pkg publish --local` from
`store/`. In a separate project using the same local registry,
add `store = "0.1.0"` under `[dependencies]`, using your chosen version.
Run `hew pkg install --offline` to create the lock file. You can install the
locked version again with `hew pkg install --locked --offline` and build without
the provider’s source. For development, you can also use
`store = { path = "../store" }` and run `hew pkg install`.

The module is the source of truth for compatibility checks. A generic
operation keeps its dotted declaration. The compiler records its concrete
type arguments even if no message field uses them.

To wait for a server that publishes `"kv"` with `.Cluster`, first call
`cluster.wait_registered("kv")` from `std.net.cluster`. Then call
`Node.lookup<store.KeyValue>("kv")` to acquire a handle. The name can
change between these operations, so handle the lookup result even after
the wait succeeds. `LookupError.Partition` means the route failed: the
failure detector declared the publisher dead, which a stalled process can
cause, or the request timed out. Wait on `cluster.watch()` until that node
is Alive again, pause briefly, then repeat the lookup inside a deadline. See the [closed worker](../examples/distributed/closed_worker/README.md)
for separately compiled providers and recovery after an interrupted job.

You can also write the interface by hand. For example, publish
`interface Reader { receive fn get(key: string) -> string; }` and
declare `actor KeyValue: Reader` on the server. Only `get` crosses the
boundary. Combine declarations with `interface Store: Reader + Writer {}`
to expose both sets of operations through one actor. The compiler checks
each signature against the implementation. The publisher checks the
requested operations, including nested request and reply schemas, before
granting a handle.
An incompatible lookup returns `LookupError.TypeMismatch` before an
interceptor or handler runs. For session offers, the receiving peer gives
priority to an identical contract, followed by the earliest compatible one.
A mismatch returns `ActorError.Refused(_)` or `ServiceError.Incompatible`.

The compiler checks the encoded contract used for remote access.
The descriptor may list up to 256 operations and must fit in 65,408 bytes so the complete offer fits in 64 KiB.
Local actors need no offer. A peer without structural contract support is
refused during the node handshake.

During a rolling upgrade either peer can have newer members, even in
different parts of the same request. You can add
`memo: Option<string> @2 optional;` at a fresh tag, or remove that field and
write `reserved @2;` in its place. You can add variants to an `#[open]` enum.
Peers still check the payload of every shared variant.

Run `hew wire check current.hew --against published.hew` before deployment.
This check treats the published version as older, so it catches an unreserved
deletion even when a peer could interpret the difference as an addition.
Adding a required field fails even with `since`. Keep existing tags, presence
rules, concrete type arguments and declared failure signatures stable.

Deploy providers first when adding an operation. Existing
clients keep working, but clients that require the new operation cannot
acquire an older provider. For incompatible changes, publish two named
interfaces side by side and withdraw the old grant once its clients retire.
A different service from the same peer stays queued.
Use a scope deadline when the requested service might never be offered.

The issuer owns the imported actor's lifetime. `stop` or `terminate` on an
imported value releases this node's grant instead of ending the actor: later
calls through any copy of that value return `ActorError.Dead`, submissions
are rejected, and `stopped` returns at once. Other grants for the same actor,
on this node or elsewhere, are unaffected.

A wait cycle that crosses nodes faults like a local one. If a handler on one
node calls an imported actor whose handler calls back into the first, still
waiting, the turn whose call closes the cycle crashes with
`CrashKind.WaitCycle` instead of waiting forever, and its caller receives
`ActorError.Trapped`.

Setup, encoding and queue time consume the current request budget. A lost
connection or acknowledgement can leave remote admission uncertain. Use an
idempotency key, reconciliation or an explicit status call when the caller
needs to determine whether an operation happened; retry remains an application
decision.

Full paired example:
[`examples/distributed/kv_client.hew`](../examples/distributed/kv_client.hew)
and [`examples/distributed/kv_server.hew`](../examples/distributed/kv_server.hew).

#### Key-backed node identity and peer authentication (native only)

Every distributed node identity is derived from its stable authenticated public
credential. `NodeConfig.key` names the file that holds it, `Node.start` loads or
creates it, and `Node.identity_key()` returns the public half as lowercase
hexadecimal for out-of-band exchange. The key signs with ML-DSA-65 and Ed25519
together, and a peer checks both.

The first 16 bytes of SHA-256 over `hew-node-id-mldsa65-ed25519-v1\0` and the
1984-byte public key form the `NodeId`. Its display form has 32
lowercase hexadecimal digits. A transport change or TLS renewal preserves
the identity. A new signing key creates a new identity.

`NodeConfig.cluster` selects a signed enrolment or a
[SPIFFE workload policy](spiffe.md). With SPIFFE, use `:ephemeral:` as
the key for replicas that should start with a fresh identity each time.
Receiver-local route slots are internal compact aliases allocated at admission.

Starting a node is one call, and it returns `Result<(), NodeError>`, so a
refused start stops the program instead of printing and carrying on.
`NodeError` separates eight typed variants — `Config(string)`, `Key(string)`,
`BindFailed(string)`, `Unreachable(string)`, `Refused(string)`,
`TransportUnavailable(string)`, `AlreadyRunning(string)`, and
`NotRunning(string)` — each carrying an actionable diagnostic message:

```hew,no_run
fn main() {
    var config = NodeConfig.at("tcp://127.0.0.1:9000");
    config.key = "node.key";
    config.cluster = "node.enrollment";
    Node.start(config).expect("node starts");
    println(f"node credential: {Node.identity_key()}");
    Node.shutdown();
}
```

Create one authority with `hew node authority --key authority.key`. For a node
whose key you hold, `hew node admit --authority authority.key --key node.key
--output node.enrollment` creates the key if needed and issues its enrolment.
For a node that keeps its key elsewhere, run `hew node identity --key node.key`
there and enrol the printed credential with `--credential HEX` in place of
`--key`.

Add `--region eu` to `hew node admit` to include a region in the signed
enrolment. A publication filter can read the authenticated `peer.id` and
`peer.region`. Without a region the latter is the empty string.

Install each enrolment alongside its matching key. Keep the authority key with
the operator. The account that runs the node must own the files and have
exclusive access. On Unix, run `install -m 600 issued.enrollment node.enrollment`
as that account when copying an issued enrolment.
Add `--format json` to `hew node identity` to get both the public `credential` for
enrolment and the `node_id` to use for service grants. This reads the same
key without starting a session.
`std.net.quic` remains a separate socket API.

Set `config.key` before calling `Node.start`. For a persistent node, keep
the private signing key and its `.hew-state` journal together. Restarting
with those files retains the `NodeId` and advances the session incarnation.
Releases before 0.15.0 used another kind of key: [replace it and re-enrol each
node](../BREAKING.md) when you upgrade a cluster.

With a local SPIRE agent, set `config.cluster` to a
[SPIFFE workload policy](spiffe.md) such as `"spiffe:/etc/hew/processor.json"`.
Each replica can keep a persistent key or set `config.key = ":ephemeral:"`
to get a new `NodeId` on every start. Replicas can share the same workload ID.

To serve several endpoints, set
`config.listen = ["unix:///run/hew/worker.sock", "tcp://127.0.0.1:9000"];`.
Use `config.listen = [];` for a worker that only dials peers. Deployments
can map a logical name to a concrete endpoint with
`HEW_ROUTES='hew://production/orders=quic://orders.example:9000'`.
A worker can then call `Node.connect("hew://production/orders")`. Use
[build and runtime permissions](network-security.md#choose-which-processes-can-communicate)
to restrict deployment to the necessary carriers.

Unix sockets, TCP and QUIC mesh use TLS 1.3 with hybrid X25519 and ML-KEM-768.
Each endpoint signs its node handshake and a value derived from this
specific TLS session. Direct and relayed connections require membership
and proof of signing key possession before routing. Each actor needs its own
publication or session grant.

An enrolled client dials the server's address:

```hew,ignore
match Node.connect("tcp://127.0.0.1:9000") {
    .Ok(_) => {},
    .Err(e) => println(f"dial refused: {e}"),
}
```

Each successful start also advances a durable non-zero session incarnation in
the key's journal. A same-key restart therefore has the same `NodeId` and a
higher session. A `Location` carries the complete identity:

```text
{ node: NodeId, target: Direct(allocation) | Role(token), incarnation: u32 }
```

The value is an allocation-free 32-byte inline identity record. It has no
reference count, does not keep the actor alive, and cannot be constructed from
raw integers. A location from before a same-key restart is stale even if the
replacement process reuses the same actor slot.

Use `Node.publish(name, actor, visibility: .Local)` to name an actor for
other code in this process. The returned `Publication<Counter>` owns the
name and the handles granted through it. A typed lookup returns an ordinary
actor handle.

```hew,no_run
actor Counter {
    var count: i64;
    receive fn increment() -> i64 {
        count = count + 1;
        count
    }
}

fn main() {
    let counter = spawn Counter { count: 0 };
    let publication = Node.publish("counter", counter, visibility: .Local).expect("publish");
    match Node.lookup<Counter>("counter") {
        .Ok(found) => println(f"count {found.increment().expect("increment")}"),
        .Err(error) => println(f"{error}"),
    }
    publication.close();
}
```

Choose `.Cluster` to admit every authenticated cluster member. Use a
predicate such as `.Filter(|peer| peer.region == "eu")` to restrict access.
The publisher runs the predicate at lookup. Its type is
`fn[nowait, send](PeerInfo) -> bool`, where `PeerInfo` has fields
`id: NodeId` and `region: string` (`""` when admission metadata is absent). Every capture must be `Send`, and
the predicate cannot wait or declare a failure. Do any waiting
before publishing and capture the result. If a predicate traps or exceeds
its budget, the lookup receives `LookupError.NotFound`. The publisher records
the name, peer ID and reason in `cluster.snapshot().filter_events` and wakes
local watchers. Set `HEW_NODE_FILTER_BUDGET_MS` before startup to change
the default budget of 50 ms of CPU time. The budget covers only the CPU the
predicate uses. Waiting for a processor on a busy host is never charged to
it. A lookup still undecided after a further 30 seconds, such as one whose
predicate is blocked or that waits behind it, is also denied and recorded
with the reason `"budget"`. At most 256 lookups wait for a worker. The
publisher denies more with the reason `"queue_full"`, and denies a lookup that
it cannot start a thread for with `"no_worker"`. It records each of these
reasons once for each publication, until the queue has emptied or a worker
runs again.

Each recipient may hold 64 remote grants by default. Set
`HEW_NODE_GRANT_LIMIT` before startup to change that limit (maximum 255 of
256 slots). A monitor or link keeps the grant of the handle it was made
through, even after that handle is gone. On `LookupError.AtCapacity`, release
unneeded handles, monitors and links, or retry when capacity becomes available. A recipient that shuts down frees its grants
at once. One that crashes or loses its network frees them when the cluster
forgets it, 30 seconds after declaring it dead by default; if it returns later,
it must look its actors up again. Excluded callers receive only
`LookupError.NotFound`. Filtered names stay out of the registration list. Use typed lookup directly
once the provider signals that the publication is ready.

A filtered name is not a secret. A caller cannot know which node publishes it,
so `Node.lookup` sends the name and the contract of `A` to every connected peer,
including peers that do not publish it. The same happens for a cluster name the
caller has not yet learnt. A successful lookup returns with the first grant. An
unsuccessful one waits until every peer has answered or disconnected, or until
the caller's deadline expires.

Publishing works before `Node.start`. The node advertises existing cluster
publications when it starts. Empty names and names containing NUL return
`PublishError.InvalidName`, as does a `.Cluster` name longer than 1,024 bytes
of UTF-8. Publishing an actor that has ended returns
`PublishError.Dead`. Use an actor or interface as the type argument to
`Node.lookup<A>(name)`. If you publish a local `Counter` that implements
`Reader`, callers can look it up as either `Counter` or `Reader`. A
`Reader` handle exposes only the interface methods. Different
specializations of a generic actor are different types.

Keep the publication in scope while clients need access. Closing it or
leaving its scope revokes the handles it granted. Later calls through those
handles return `ActorError.Dead`. The original actor and independent grants
stay usable. Publishing the same name again for the same actor and non-filtered
visibility (`.Local` or `.Cluster`) keeps independent leases and selects the
newest entry, so closing one duplicate lease leaves the name available until
the last lease closes. Publishing a replacement actor, a different visibility
or a `.Filter(...)` predicate changes future lookups while existing handles
keep addressing their original actor until their publication closes or the
actor ends. An actor that ends withdraws its names.

Remote monitors deliver one typed notification through `#[on(down)]`. A
monitor lasts as long as its `MonitorRef`, so keep the reference for as long
as you want notifications; dropping it, even as a discarded call result,
closes the monitor. The checker warns (`monitor_dropped`) when a reference is
dropped where it is made, as in `monitor(x).is_ok()` or `let _ = monitor(x)`:

```hew
import std.link_monitor.{DownNotification, DownReason, MonitorRef};

actor Worker {
    receive fn work() {}
}

actor Watcher {
    // A monitor lasts as long as its `MonitorRef`: keep it.
    var watching: Vec<MonitorRef> = [];

    receive fn watch(target: Worker) -> bool {
        match monitor(target) {
            .Ok(reference) => {
                watching.push(reference);
                true
            }
            .Err(_) => false,
        }
    }

    #[on(down)]
    fn on_down(note: DownNotification) {
        match note.reason {
            DownReason.Stopped => println("peer stopped"),
            DownReason.Terminated => println("peer was terminated"),
            DownReason.Crashed(_) => println("peer crashed"),
            DownReason.MonitorLost => println("peer became unreachable"),
            DownReason.LocalShutdown => println("local node shut down"),
        }
    }
}
```

`MonitorRef.id()` matches `DownNotification.monitor`. Closing the handle
removes the registration and delivers no notification.

For a remote actor, `MonitorLost` means its node was ruled unreachable: declared
dead by the failure detector, gone, or restarted. A dropped connection on its
own reports nothing. If the node reconnects, the monitor carries on and later
reports the actor's own end.

A link reports only a crash, so a linked actor crashes when its peer crashes
and not when the peer stops. A remote link also crashes the linked actor with
`CrashKind.PartitionDetected` when the peer's node is ruled unreachable. When
losing the peer should not take the linker down, say so where the link is
made, and watch the peer with a monitor if you still want to hear about it:

```hew
actor Worker {
    receive fn work() {}
}

actor Coordinator {
    receive fn attach(worker: Worker) -> bool {
        link(worker, on_partition: LinkPartition.Unlink).is_ok()
    }
}
```

Local links and monitors use the same notification and lifetime rules on
native and WASI targets. The complete protocol and identity rules are normative
in [`HEW-DIST-SPEC.md`](specs/HEW-DIST-SPEC.md). Distributed nodes, remote
messaging, and link/monitor propagation between nodes remain native-only;
wasm32 rejects those distributed operations.

#### Sharing work with nodes that join later (native only)

`std.work` spreads a pipeline's work over the nodes that offer to help. The
busy node calls `work.map`, which works like `pipeline.map` with a pool name.
Any node enrolled in the same cluster can call `work.serve` with that name and
the same transform, and starts taking jobs as soon as it joins. The loop that
reads the results never learns which node ran a job.

```hew,no_run
import std.os;
import std.work;

#[wire]
type Scan {
    id: i64 @1;
    path: string @2;
}

fn measure(scan: Scan) -> i64 {
    scan.path.len()
}

fn main() {
    var config = NodeConfig.at(os.env("HEW_BIND") ?? "tcp://127.0.0.1:9100");
    config.key = "node.key";
    config.cluster = "node.enrollment";
    Node.start(config).expect("node starts");
    if os.args().get(1) == .Some("helper") {
        Node.connect(os.env("HEW_HUB") ?? "tcp://127.0.0.1:9100").expect("reach the hub");
        work.serve("scans", |scan: Scan| measure(scan), workers: 8).expect("hub finished");
    } else {
        var scans: Vec<Scan> = [];
        for i in 0..1000 {
            scans.push(Scan { id: i, path: f"in/{i}" });
        }
        var total = 0;
        for size in work.map("scans", scans.into_iter(), |scan: Scan| measure(scan), local: 4) {
            total = total + size;
        }
        println(total);
    }
    Node.shutdown();
}
```

Each job a helper takes is leased to that helper. If its node leaves or is
ruled dead, its jobs go back to the front of the queue and run elsewhere, so
a job can run more than once but its result is delivered once. Recovery waits
for the failure detector, about five seconds with the default settings.
`spill_after: n` keeps work local until more than `n` jobs are waiting. Jobs
and results travel as CBOR, so both types must be data; `#[wire]` keeps their
encoding stable across versions. The transform itself never travels: every
helper runs its own copy, and a helper built with a different job or result
type is refused. Supervision stays on each node: a helper supervises its own
workers, and the hub supervises nothing remote.

### TLS client

```hew,no_run
import std.fs;
import std.net.tls;

fn main() {
    var options = tls.options();          // bundled roots, 10s handshake, no I/O timeout
    options.trust = tls.Trust.Pem(fs.read_bytes("ca.pem").expect("ca bundle"));
    options.handshake_timeout = 3s;
    let stream = tls.connect("broker.internal", 8883, options).expect("connect");
    let req = "PING\r\n".to_bytes();
    let sent = stream.write(req).expect("write");
    let reply = stream.read(256).expect("read");
    println(f"sent {sent}, read {reply.len()} bytes");
}
```

`tls.connect(host, port, options)` opens the TCP connection and completes a
verified handshake before it returns, all within `handshake_timeout`; then
`io_timeout` bounds each read and write (`0s` is none). Failures are typed
`NetError`s: `TimedOut` past the deadline, `InvalidArgument` for a bad host,
port, duration or trust PEM, and `Protocol(detail)` for a certificate the trust
does not accept, with the alert carried by the error. `Trust.Bundled` is the Mozilla
root programme compiled into Hew, not the operating system's store;
`Trust.Pem(bytes)` trusts only the CAs given. Set `options.key_exchange` to
`.PostQuantum` to refuse a server that has no post-quantum key exchange. Each call blocks its worker
until it finishes.

Full example: [`examples/net/tls_client.hew`](../examples/net/tls_client.hew).

### `process.run` vs `process.run_argv` — shell vs no-shell

```hew,no_run
import std.process;

fn main() {
    let out = process.run("echo shell-form").expect("run succeeds");
    println(out.stdout.trim());

    var args: Vec<string> = Vec.new();
    args.push("no-shell-form");
    let result = process.run_argv("echo", args).expect("run_argv succeeds");
    println(result.stdout.trim());
}
```

`process.run(command: string)` hands `command` to the system shell (`sh -c`
on POSIX) and returns `Result<CommandOutput, ProcessError>`. Because it goes
through a shell, `command` is subject to shell quoting, globbing, and
injection the same way a hand-built shell string always is — building
`command` by concatenating untrusted input is a shell-injection bug in Hew
exactly as it would be in any language's `system()`/`sh -c` wrapper. This is
existing, documented behaviour, not a defect: a shell-executing `run` is
useful for exactly the cases where you want shell features (pipes,
redirects, globs), and `process.run_argv(command, args: Vec<string>)` is the
no-shell alternative — it execs `command` directly with `args` as an argv
array, so arguments containing spaces, quotes, or shell metacharacters pass
through literally with no injection surface. Prefer `process.run_argv`
whenever any part of the command line comes from outside your source code;
reach for `process.run` only when you deliberately want shell semantics.

When an incoming request expires during `child.wait()`, the wait returns
`ProcessError.TimedOut(d)`. The duration is the budget available when the
wait began, including `0ns` if it had already expired. The wait releases its
exit watch. The child remains running and unreaped under its owner's control.
A later turn can poll it with `try_wait()` or wait again.

## Testing — `hew test`

[Run tests in a page](../web/hew-browser-compiler/README.md#run-tests-in-a-page)
with the browser compiler to see results as each test finishes.

### Discovering tests: `#[test]` functions and file layout

```hew
fn add(a: i64, b: i64) -> i64 { a + b }

#[test]
fn add_two_positive_numbers_returns_sum() {
    assert(add(2, 3) == 5);
}
```

`hew test <path>` (a file or a directory) discovers every function tagged
`#[test]`, in any `.hew` file, and runs each in its own process. Without a path
it runs the tests of the package around the current directory. One report
covers them all:

```
hew test (3 tests)
ok  math_test.hew::add_two_positive_numbers_returns_sum
ok  math_test.hew::divide_by_zero_traps
skip  math_test.hew::slow_integration_probe

ok  2 passed, 0 failed, 1 ignored
```

A test can sit beside the function it tests, or in a file of its own. A file
named `foo_test.hew` sees the `pub` items of `foo.hew` beside it without an
import, so `main_test.hew` tests `main.hew`:

```hew,ignore
// main.hew
pub fn greeting(name: string) -> string {
    f"Hello, {name}!"
}

// main_test.hew
#[test]
fn greeting_names_the_guest() {
    assert(greeting("Ada") == "Hello, Ada!");
}
```

An `import` of the tested file replaces that: after `import main;` the test
calls `main.greeting`. Test a private function from inside its own file.

Each test compiles and runs as its own native subprocess — one test's
panic, timeout, or stray `std.process.exit` cannot take down another
test in the same run, and there is no shared global state between tests by
default.

`hew test --list` prints what was found without running it.

### Assertions: `assert`

`assert(condition)` panics when `condition` is `false`, and
`assert(condition, message)` adds a `string` that is evaluated only when the
assertion fails. The failure names the condition as written. When the
condition is a comparison (`==`, `!=`, `<`, `<=`, `>`, `>=`), each operand is
evaluated exactly once and both are shown, rendered the way `{:?}` renders
them, so `Option`, `Result`, records, enums and `Vec` values show their
contents:

```hew
#[test]
fn wrong_expectation_fails() {
    let actual = 2 + 2;
    assert(actual == 5, "arithmetic still works");
}
```

```
---- wrong_expectation_fails ----
hew: failure: UserPanic (212): assertion failed: actual == 5: arithmetic still works
  left: 4
 right: 5
```

A value too long or too many lines to compare by eye also gets a line diff
(`diff (-left +right):`), split field by field for a one-line record or
collection. Any other condition (`&&`, a method returning `bool`) shows its
text without operand values. `assert` is the same panic-based builtin used
everywhere else in Hew; a test failure is a panic, nothing
test-framework-specific.

### Deterministic execution and `#[real_time]`

Every test runs on a single-thread driver with a virtual clock unless it is
marked `#[real_time]`. Actors, `fork`ed tasks and the test body take turns on
one thread in a fixed order, and time moves only when nothing is ready: it
jumps to the next pending timer, so `sleep(10s)` in a test returns at once and
a periodic handler ticks an exact number of times. A test that parks with
nothing runnable and no timer pending fails immediately as a deadlock instead
of timing out.

```
hew test ledger_test.hew --schedules 64
```

The default schedule runs participants in the order they became ready
(`fifo`). `--schedules N` also runs each test under `N` seeded `random`
schedules; a failure reports how many schedules failed, the schedule and seed
of the first, and a command that reproduces it:

```
failed on 50 of 65 schedules
schedule random, seed 0x3f9a61c2d4e07b15
reproduce: hew test ledger_test.hew --filter concurrent_deposits_are_not_lost --schedule random --seed 0x3f9a61c2d4e07b15
```

`--schedule fifo|random` picks the first run's schedule and `--seed N` (hex or
decimal) its seed; the default seed is a stable hash of the test's identity.
Mark a test `#[real_time]` when it needs the host clock and host threads - a
subprocess, a socket peer or a deadline measured in wall time; it then runs
on the threaded scheduler and ignores `--schedule` and `--seed`.

A test without `#[real_time]` can't use the network, start a process, read
standard input, watch a descriptor or receive signals. `hew test` refuses such a
test before running it. The same holds while the test runs: reaching one of
these ends it with `E_DETERMINISTIC_HOST_OPERATION`. This applies
to `hew test` and `hew run --deterministic`, not to a compiled program you start
yourself with `HEW_DETERMINISTIC` set.

### `#[should_panic]` — tests that must panic

```hew
fn divide(a: i64, b: i64) -> i64 { a / b }

#[test]
#[should_panic]
fn divide_by_zero_traps() {
    divide(10, 0);
}
```

A `#[should_panic]` test passes when the function body panics (including a
runtime trap, like the integer division above) and fails when it completes
normally. With `#[should_panic("denied")]`, the fault kind or message must
also contain `denied`.

### `#[ignore]` — skip by default

```hew
#[test]
#[ignore]
fn slow_integration_probe() {
    assert(true);
}
```

An `#[ignore]`d test is discovered and listed but not run by a plain `hew
test` — it reports `ignored`, not `ok`. Run it (and every other ignored test
in the run) with `--include-ignored`.

### `#[serial]` — mutual exclusion for shared-state tests

Tag a test `#[serial]` when it touches process-wide shared state (an
environment variable, a fixed filesystem path, a fixed port) that would
race against another test running concurrently. All `#[serial]`-tagged
tests in a run are mutually exclusive with each other (never execute
concurrently), while non-`#[serial]` tests keep running in parallel around
them. `#[serial]` does not, by itself, fix a resource conflict — it only
serializes the tests that opt in; isolate the resource (a per-test temp
dir, an ephemeral port) instead of reaching for `#[serial]` wherever
possible, and use it as the fallback for the cases that generally can't be
isolated (a fixed env var read by library code you don't control, for
example).

### Filtering, listing, and sharding

```
hew test .                    # run everything discovered under .
hew test . --list             # list discovered test identities, run nothing
hew test . --filter add_two   # run only tests whose name contains "add_two"
hew test . --partition hash:1/2   # run this run's stable 1-of-2 shard
```

`--filter <pattern>` matches on substring of the test's bare name.
`--partition hash:SHARD/TOTAL` (one-based `SHARD`) splits the discovered
set into `TOTAL` stable hash-based shards — the same test always lands in
the same shard across runs, which is what a sharded CI matrix needs.
`--list` prints `<file>::<test-name>` identities without compiling or
running anything; run it first when a discovery count is a surprise.

### Property tests

A `#[test]` function with parameters runs generated cases. Parameters must have
concrete data types; records, enums, tuples and collections use their structural
shape without a derive or a generator declaration. Resources and callables are
not generated.

```hew
type Point {
    x: i64;
    label: string;
}

#[test]
fn point_keeps_its_label(point: Point) {
    let copied = point;
    assert(copied.label == point.label);
}
```

`hew test --cases 200 --seed 0x1234` chooses the case count and seed. The default
is 100 cases, with a stable seed for each test identity. A failing case is shrunk;
the report includes the counterexample, seed and reproduction command. Generated
inputs preserve nested optional states and fields marked `#[serial(skip)]`.

### Benchmarks

A benchmark receives its `Bencher` from the dispatcher:

```hew,no_run
import std.bench;

#[bench]
fn concatenate(b: bench.Bencher) {
    b.iter(|| "hello" + " world");
}
```

`hew bench [path::function ...]` compiles with optimization and runs on the host
clock. `Bencher.iter` calibrates its batch size, then records 31 samples. Results
show the median time per iteration and the interquartile range. Use `--save NAME`
to store a baseline and `--compare NAME` to show the percentage change against it;
`--format json` emits machine-readable measurements. Baselines live in
`.hew/benchmarks/`. Benchmarks replace the former `std.bench.Suite` API.

### Source coverage

`hew test --coverage` counts source-mapped SIR blocks and writes
`.hew/coverage/lcov.info`. The report gives a zero count for executable lines
that no selected test reached.

### Output formats: text and `--format junit`

`--format junit` emits a JUnit XML report instead of the default coloured
text — wire it into CI systems that already consume JUnit:

```
hew test . --format junit
```

```xml
<?xml version="1.0" encoding="UTF-8"?>
<testsuites name="hew test" tests="3" failures="0" skipped="1" time="0.43">
  <testsuite name="math_test.hew" tests="3" failures="0" skipped="1" time="0.43">
    <testcase name="add_two_positive_numbers_returns_sum" classname="math_test.hew" time="0.22"></testcase>
    <testcase name="divide_by_zero_traps" classname="math_test.hew" time="0.21"></testcase>
    <testcase name="slow_integration_probe" classname="math_test.hew" time="0.00"><skipped/></testcase>
  </testsuite>
</testsuites>
```

`--color never` drops ANSI colour codes from the default text output (useful
for log capture that doesn't strip escape codes on its own); `--color always`
keeps them when output is not a terminal.

### Timeouts

`--timeout <duration>` (default `30`, meaning 30 seconds; accepts `500ms`,
`30s`, `1m`) bounds each individual test's wall-clock time — a hung test
fails with a timeout message instead of hanging the whole run. Use
`--jobs N` (`-j`) to cap how many tests compile/run concurrently; it
defaults to the host's physical core count.

### The empty-run gate — `--allow-empty`

`hew test <path>` fails (non-zero exit) when discovery finds no tests to run:
`No test files found.` when the path itself is empty or typo'd, `No test
functions found.` when a discovered test file has zero `#[test]` functions —
this is deliberate, so a typo'd path or an empty `tests/` directory doesn't
silently report success in CI.
Pass `--allow-empty` for the rare case where an empty result is
legitimately fine (e.g. a generated/optional test directory that may not
exist yet on some branches).

## Declarative macros

For schema-driven generation with declared file inputs, see
[source generation](guides/source-generation.md).

Use [declarative macros](guides/macros.md) to generate declarations or reusable
syntax patterns with caller-safe bindings.

## Appendix A - FFI boundary types

Hew uses `&T` only inside the parameter and return type trees of functions in
an `extern` block. It describes an immutable, non-owning foreign view with the
same one-pointer ABI as C's `const T*`:

```hew
extern "C" {
    fn current_value() -> &i64;
    fn read_value(value: &i64) -> i64;
}

fn read_current() -> i64 {
    let view = unsafe { current_value() };
    unsafe { read_value(view) }
}
```

The foreign implementation owns the pointee and must keep it alive for every
use. A view returned by foreign code may be held in an inferred local, read, or
passed to another foreign function only while that foreign lifetime guarantee
holds. Hew does not retain, clone, or drop the pointee.

Ordinary function signatures, fields, aliases, and other Hew declarations use
`T`, not `&T`. There is no `&expr` operation and no conversion from `T` to
`&T`. Mutable FFI access uses the raw-pointer spelling `*mut T`; Hew does not
provide `&mut T` or `&var T`.

### Variadic C functions

A C function with a variable argument list is declared with C's `...` after
its named parameters, and called with any number of further arguments:

```hew,no_run
extern "C" {
    fn printf(fmt: *const u8, ...) -> i32;
}

fn report(fmt: *const u8, small: i8, ratio: f32, total: i64) -> i32 {
    unsafe { printf(fmt, small, ratio, total) }
}
```

The further arguments take C's default argument promotions: `bool`, `i8`,
`i16`, `u8` and `u16` arrive as `int` (`i32`), and `f32` as `double` (`f64`).
Only integers, floating-point numbers, `bool`, raw pointers and `#[opaque]`
handles can be passed this way; anything else, such as a `string`, is
`E_VARIADIC_ARGUMENT`. An integer literal with no other context is an `i64`,
so match it with `%lld` or write `5 as i32` for `%d`.

### Blocking foreign calls — `#[offload]`

A C function that blocks in the operating system takes `#[offload]`. Only
the calling task parks while the function runs on the runtime's blocking
pool. If the C function returns `T`, the Hew call returns
`Result<T, OffloadError>`. Use `?` to propagate `OffloadError.TimedOut` if
the budget expires or `OffloadError.Failed` if the job fails.

```hew,ignore
extern "C" {
    #[offload]
    fn render_report(template: string, rows: Vec<string>) -> string;
}

fn report(rows: Vec<string>) -> string fails OffloadError {
    (unsafe {
        render_report("monthly", rows, timeout: 5s)
    })?
}
```

The job gets its own copy of each argument, so a deadline or cancellation
resumes the caller immediately while the C call finishes on the pool and its
result is discarded there. The call can still have side effects. Parameters
and the result must be copyable `Send` values (scalars, `string`, `bytes`,
collections and records of them); a `consume` parameter, a variadic function,
an `Rc` or `Weak`, or an `#[opaque]` handle or raw pointer, even one held
inside a record or collection, is `E_OFFLOAD_SIGNATURE`. The standard library's file system and DNS calls are
declared this way.

### Blocking on a connection — `#[blocking_on]`

When a library needs an open connection, name the parameter it borrows.
The connection stays yours and you can use it again after the call, even
when the result is a timeout.

```hew,ignore
#[opaque]
#[resource]
type PgConnection {}

extern "C" {
    #[blocking_on(conn, interrupt: pg_cancel)]
    fn pg_query(conn: PgConnection, sql: string) -> i64;
    fn pg_cancel(conn: PgConnection);
    fn pg_close(consume conn: PgConnection);
}

impl PgConnection {
    fn close(consume self) {
        unsafe { pg_close(self); }
    }
}

fn count(conn: PgConnection) -> i64 fails OffloadError {
    (unsafe { pg_query(conn, "select count(*) from orders", timeout: 2s) })?
}
```

Only the connection crosses the call as an exclusive borrow. The job copies
the SQL and runs on a separate pool so file and DNS work can continue.
Set `HEW_BLOCKING_ON_THREADS` to bound concurrent calls from 1 to 64.

If the budget expires during the query, the runtime calls `pg_cancel` once
on a separate interrupt pool. Even if all the connection workers are busy,
the hook can run without blocking the I/O reactor or a scheduler worker.
Choose a thread-safe hook that returns promptly and
leaves the connection open. With no such hook, write `#[blocking_on(conn)]`.
The caller waits for both the query and any hook to return before it can see
`OffloadError.TimedOut` or close the connection. The same wait protects
cleanup when a select arm loses or an actor turn is cancelled.
