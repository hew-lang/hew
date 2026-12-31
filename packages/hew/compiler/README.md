# hew.compiler

**Experimental.** Compile Hew source to WebAssembly while a program runs, and
run the result in a browser.

```hew
import hew.compiler;

fn main() {
    let hew = spawn compiler.Compiler;
    match hew.compile("fn main() { println(6 * 7); }") {
        .Ok(program) => println(f"{program.wasm.len()} bytes of WebAssembly"),
        .Err(.Failed(error)) => println(f"{error}"),
        .Err(_) => println("the compiler stopped"),
    }
}
```

The program carries the compiler, the standard library and the runtime for
compiled programs. It needs no Hew installation. Importing the package adds
about 34 MB to it, 12 MB compressed.

`hew add hew.compiler` installs it. On Linux the library comes ready-built. On
macOS and FreeBSD the first build compiles it, which needs Rust and takes some
minutes.

[`examples/live_page.hew`](examples/live_page.hew) is a server that compiles
what a visitor writes and lets the page run it:

```sh
hew live --pkg-path packages packages/hew/compiler/examples/live_page.hew
```

## In a page

Serve the files that `compiler.web_file(name)` returns from one folder:
`index.js`, `wasi.js`, `stack.js`, `worker.js` and `hew_runtime.wasm`. They are
`@hew-lang/wasm-host` and the runtime, from the build of the compiler in your
program. The runtime is 5 MB, or 1.2 MB with Brotli, and a page downloads it
once. A compiled program is a few kilobytes.

## Several files

`compile_files(entry, files)` takes a project as it is on disk, with paths
relative to its root. Packages go where `hew add` puts them, below
`.hew/packages/`. A package with C or Rust code cannot become WebAssembly.

## Source from people you do not know

Each `Compiler` works in a process of its own, which is your program started a
second time. It gets no environment, no arguments and no open files, and
cannot open any. `Limits` bounds its time and memory and the length of the
source and the result. When a compile goes over them, that process ends, and
the next compile starts a new one in about 0.2 seconds.

- On macOS and FreeBSD the process checks its own memory every 10 ms, so a
  compile can go over the limit for a moment.
- Windows is not supported yet.
- The process runs as the user of your program. It is not a container.
- What a compiled program may do is up to the host that runs it. In a page it
  has memory, time and output limits, and no network.

## With LLVM

The compiler in your program does not use LLVM. For loops that have to be fast,
name an installed `hew` of the same release:

```hew
let hew = spawn compiler.Compiler { installed: .Some("/usr/local/bin/hew") };
```

Everything else stays the same. A compile takes about five times as long, and
the result runs with the same runtime. Use it only for source you trust: that
`hew` can open files. On Linux the memory limit counts for each process it
starts, and elsewhere it does not cover them.

## Sizes and times

Linux, 4 cores, `release-lib` build, the 45 programs of `examples/playground`:

|                       |       |
| --------------------- | ----: |
| Compile, median       | 38 ms |
| Compile, slowest      | 91 ms |
| Start the compiler    | 0.2 s |
| Memory of its process | 70 MB |

## Working on it

```sh
make compiler-package-test
```

This writes the package to `target/compiler-package/hew/compiler` as a release
publishes it, and runs its tests there. In a published package, the crate takes
the compiler from a Git tag:

```sh
make compiler-package COMPILER_PACKAGE_REV=v0.16.0
```

Each version of the package is for the Hew release with the same number.
