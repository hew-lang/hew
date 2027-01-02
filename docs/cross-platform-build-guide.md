# Cross-Platform Build Guide

The Hew compiler links against LLVM via the `hew-codegen` crate
(inkwell → llvm-sys). The previous C++/MLIR codegen subtree was retired;
the Rust IR ladder is the sole compiler backend. The platform-specific
complexity captured below is now about provisioning the LLVM development
libraries that `llvm-sys` builds against.

The supported LLVM release series is recorded once, in
[`llvm-version.env`](../llvm-version.env) (`LLVM_MAJOR`, `LLVM_SERIES`). Any
maintenance release of that series works. The commands below use LLVM 23
(series 23.1, llvm-sys's `LLVM_SYS_231_PREFIX`); substitute the values from
that file when it changes.

## Overview

The release build produces two binary artifacts per platform:

- `hew` — compiler driver and package manager (Rust), linking LLVM
  statically through `hew-codegen` (inkwell)

The Rust binaries build once the LLVM development libraries and headers are
available. `llvm-sys` finds `llvm-config-<major>` or `llvm-config` on `PATH`;
set `LLVM_SYS_231_PREFIX` to point at any other install root.

Use the Makefile from the repository root rather than invoking `cargo build
-p hew-cli` directly. The compiler driver is not enough for `hew build`: the
native `hew-native` staticlib must be built alongside it. `make hew-native` pairs
the debug driver and host archive for compiler development. `make` and
`make release` additionally build the consumer-linkable `release-lib` archive
for each native architecture supported by the host (when the matching Linux
multiarch sysroot exists, or for the opposite architecture on macOS), then
publish it under `build/lib/<triple>/`. This is the same layout `make install`
uses, so a source-built compiler can cross-compile without a test-only setup.

## Linux x86_64

**Tested on:** Ubuntu 24.04 (GitHub Actions `ubuntu-24.04`)

### Prerequisites

```bash
# LLVM from apt.llvm.org (the distribution's own packages lag behind)
sudo mkdir -p /etc/apt/keyrings
wget -qO- https://apt.llvm.org/llvm-snapshot.gpg.key \
  | sudo tee /etc/apt/keyrings/llvm.asc >/dev/null
echo "deb [signed-by=/etc/apt/keyrings/llvm.asc] \
  http://apt.llvm.org/noble/ llvm-toolchain-noble-23 main" \
  | sudo tee /etc/apt/sources.list.d/llvm.list >/dev/null
sudo apt-get update
# libpolly supplies libPolly.a, which `llvm-config --link-static` lists.
sudo apt-get install -y llvm-23-dev libpolly-23-dev clang-23 lld-23
```

CI uses LLVM's official Linux release tarball instead; its version and SHA256
digests are pinned in `llvm-version.env`.

### Build

Use `make` from the repository root. It builds the Rust workspace and links
`hew-codegen` into the `hew` binary through Cargo:

```bash
make           # developer toolchain: release-lib compiler + debug support + target libraries
make release   # optimized install/package toolchain
```

## Linux aarch64

**Tested on:** Raspberry Pi 5 (Debian 12 bookworm), GitHub Actions `ubuntu-24.04-arm`

### Prerequisites

Same as x86_64. For Debian bookworm specifically, use `bookworm` instead of `noble` in the
apt.llvm.org repository URL:

```
deb [signed-by=/etc/apt/keyrings/llvm.asc] \
  http://apt.llvm.org/bookworm/ llvm-toolchain-bookworm-23 main
```

### Build

Identical to Linux x86_64.

### Critical: `c_char` is `u8` on aarch64

On x86_64 Linux, Rust's `std::ffi::c_char` is `i8`. On aarch64 Linux, it is
`u8`. Any Rust FFI code that uses `*mut i8` or `*const i8` where it means
"pointer to C char" will fail to compile on aarch64.

**Always use `std::ffi::c_char`** instead of `i8` in FFI signatures:

```rust
// Wrong - breaks on aarch64:
pub extern "C" fn my_func(s: *const i8) -> *mut i8 { ... }

// Correct - works everywhere:
use std::ffi::c_char;
pub extern "C" fn my_func(s: *const c_char) -> *mut c_char { ... }
```

This applies to all crates that define `extern "C"` functions: `hew-runtime`,
`hew-cabi`, and any stdlib FFI crates.

Similarly, when casting `libc::malloc` results or building C strings, cast
to `c_char`, not `i8`.

## macOS (aarch64)

Supported macOS builds target Apple silicon. Intel macOS is no longer a
supported distribution or qualification target.

macOS source builds need the supported LLVM series discoverable by
`llvm-sys`. Install the versioned Homebrew formula rather than plain `llvm`,
which moves to each new LLVM major as soon as Homebrew ships it. `lld@<major>`
provides `wasm-ld` for WebAssembly targets.

### Prerequisites

```bash
brew install llvm@23 lld@23
```

Homebrew LLVM is keg-only (not symlinked into `/opt/homebrew/bin`). Put its
`bin` directory first on `PATH` so `llvm-sys` and `hew build` find it:

```bash
export PATH="$(brew --prefix llvm@23)/bin:$(brew --prefix lld@23)/bin:$PATH"
```

### Build

```bash
make
make release
```

## FreeBSD x86_64

**Status:** Tier 2 — builds and tests pass on FreeBSD 15.1 x86_64.
Prebuilt compiler and support tools require FreeBSD 15.1 or newer.

Tag releases build `libhew.a` on Linux with Rust 1.96.0,
`cargo-zigbuild` 0.22.3, and Zig 0.16.0. The archive is published between
jobs under the full `x86_64-unknown-freebsd` Rust triple. The FreeBSD 15.1
job still builds the compiler and support binaries natively, links a real Hew
consumer against the downloaded archive, and runs the packaged compile/run
smoke before that cross-built library can ship. Zig currently targets the
FreeBSD 14 ABI baseline for the library; this does not lower the tools'
FreeBSD 15.1 minimum. Release validation runs on native FreeBSD 15.1.

### Prerequisites

Install LLVM from the FreeBSD package collection (the `latest` branch
carries new LLVM majors before `quarterly` does):

```sh
pkg install llvm23
```

This places the LLVM tools and libraries under `/usr/local/llvm23`.
`llvm-sys` does not discover this path automatically; set
`LLVM_SYS_231_PREFIX` in your environment before building:

```sh
export LLVM_SYS_231_PREFIX=/usr/local/llvm23
```

Do **not** add this to a `.cargo/config.toml` `[env]` section — that would
attempt to use `/usr/local/llvm23` on Linux and macOS where the path does not
exist. Set it in your shell profile (`~/.profile` or `~/.zshenv`) on the
FreeBSD host, or pass it directly to make.

### Build

```sh
LLVM_SYS_231_PREFIX=/usr/local/llvm23 gmake
LLVM_SYS_231_PREFIX=/usr/local/llvm23 gmake release
```

### Quick Reference (updated table below)

## FreeBSD aarch64

**Status:** Tier 2 — native build and link checks run on FreeBSD 15.1
aarch64 under QEMU. An ARM64 SDK archive is not currently shipped.

Rust 1.96.0 does not publish a standard-library component for
`aarch64-unknown-freebsd`. Tag releases therefore install the matching
`rust-src` component and scope `RUSTC_BOOTSTRAP=1` with
`-Zbuild-std=std,panic_abort` to the `cargo-zigbuild` 0.22.3 archive command.
The producer records and checks Zig 0.16.0's FreeBSD 14.0 ABI baseline before
uploading the full-triple-keyed archive.

The FreeBSD 15.1 aarch64 release gate builds the native compiler and
consolidated native library, then compiles and runs a Hew smoke program.
A failed build or smoke execution rejects the release. The cross-built release
library receives separate consumer-link checks on Linux.

## Windows

**Status:** Supported for release builds when LLVM is installed locally
and discoverable by both `llvm-sys` and PATH. The runtime's low-level memory
paths have Windows implementations (`VirtualAlloc` / `VirtualFree`). Windows
is fail-soft / Tier 2 in `release.yml` today: the tag-release Windows job
remains `continue-on-error: true` until this validation path has proven itself
through a full release cycle.

Tag releases build `hew.lib` on Linux with Rust 1.96.0 and `cargo-xwin`
0.23.1, whose SDK manifest reader handles current payload path separators, then
publish it between jobs under the full
`x86_64-pc-windows-msvc` Rust triple. The Windows job keeps the native
compiler and support-binary builds, links a real Hew consumer against the
downloaded library, and runs the packaged compile/run smoke before the
cross-built library becomes the packaged authority.

### Prerequisites

Install Visual Studio C++ Build Tools with a current Windows SDK, then install
a prebuilt LLVM Windows MSVC toolchain of the supported series and put its
`bin` directory on `PATH`. Hew uses:

- `llvm-config.exe` / LLVM libraries for `llvm-sys`
- `clang.exe` as the `hew build` link driver
- `lld-link.exe` as the Cargo linker for `x86_64-pc-windows-msvc`

CI and tag releases use the
[hew-lang/llvm-toolchain](https://github.com/hew-lang/llvm-toolchain) build:
the `toolchain/llvm-<series>-windows-msvc` release (for example
`toolchain/llvm-23.1-windows-msvc`) always holds the latest maintenance
release of that series as `hew-llvm-<series>-windows-msvc.tar.gz`, with a
`.sha256` sidecar. Its archive root is `llvm-<major>\`. LLVM's own Windows
release archive statically embeds rpmalloc and omits `xml2s.lib`, so it does
not link with `llvm-sys` without the workarounds described below.

Set `LLVM_PREFIX` and `LLVM_SYS_231_PREFIX` to the extracted LLVM root and make
sure `where clang` and `where lld-link` both resolve before building. Run the
build from a Visual Studio Developer PowerShell/Command Prompt, or initialise
the environment with `VsDevCmd.bat` first, so `WindowsSdkDir`, `INCLUDE`, and
`LIB` are populated. Manual source builds of `hew-native` also require NASM:

```powershell
winget install --id NASM.NASM
```

The pre-release validator locates the installed C++ Build Tools with
`vswhere.exe`, imports `VsDevCmd.bat`, then restores the selected LLVM toolchain
to the front of `PATH` and sets `LLVM_PREFIX`. This ordering supplies the SDK
headers and libraries required by native dependencies without allowing the
developer environment to redirect `llvm-sys` to a different LLVM installation.
Like the hosted release workflow, the validator enables aws-lc's pregenerated
Windows assembly and bounds Cargo build parallelism for predictable memory use.

If you need to build LLVM locally instead of using the release archive:

Use the MSVC/UCRT allocator: LLVM's integrated rpmalloc object exports
`malloc`/`free`/`calloc`/`realloc`, which conflicts when `llvm-sys` links LLVM
statically with `lld-link`.

```powershell
choco install ninja cmake -y

git clone --depth 1 --branch llvmorg-23.1.6 `
  --filter=blob:none --sparse `
  https://github.com/llvm/llvm-project.git C:\llvm-src
Push-Location C:\llvm-src
git sparse-checkout set clang llvm cmake third-party
Pop-Location

cmake -S C:\llvm-src\llvm -B C:\llvm-build -G Ninja `
  -DCMAKE_BUILD_TYPE=Release `
  -DCMAKE_INSTALL_PREFIX="C:\llvm-23" `
  -DCMAKE_C_COMPILER=cl `
  -DCMAKE_CXX_COMPILER=cl `
  -DLLVM_ENABLE_PROJECTS="clang" `
  -DLLVM_TARGETS_TO_BUILD="X86;AArch64" `
  -DLLVM_BUILD_TOOLS=ON `
  -DLLVM_BUILD_UTILS=ON `
  -DLLVM_INSTALL_UTILS=ON `
  -DLLVM_INCLUDE_TESTS=OFF `
  -DLLVM_INCLUDE_BENCHMARKS=OFF `
  -DLLVM_INCLUDE_EXAMPLES=OFF `
  -DLLVM_INCLUDE_DOCS=OFF `
  -DLLVM_ENABLE_BINDINGS=OFF `
  -DLLVM_ENABLE_ZLIB=OFF `
  -DLLVM_ENABLE_ZSTD=OFF `
  -DLLVM_INTEGRATED_CRT_ALLOC=OFF `
  -DLLVM_ENABLE_DIA_SDK=OFF `
  -DLLVM_ENABLE_ASSERTIONS=OFF `
  -DLLVM_BUILD_LLVM_DYLIB=OFF `
  -DLLVM_LINK_LLVM_DYLIB=OFF `
  -DBUILD_SHARED_LIBS=OFF

cmake --build C:\llvm-build --config Release
cmake --install C:\llvm-build --config Release

Test-Path 'C:\llvm-23\bin\clang.exe'
```

If the host cannot use MSVC, override the validator/compiler environment with
`HEW_WINDOWS_CC` / `HEW_WINDOWS_CXX` and point `HEW_WINDOWS_LLVM_PREFIX` at the
matching install root. Such an override must still pass the complete release
and external-consumer validation; `clang-cl` is not assumed to be interchangeable
with `cl` for every native dependency.

### Build

Use a normal PowerShell or cmd.exe session with LLVM and NASM on `PATH`:

```powershell
$env:LLVM_SYS_231_PREFIX = 'C:\llvm-23'
$env:Path = 'C:\llvm-23\bin;' + $env:Path

make hew-native    # debug: target\debug\hew.exe + target\debug\hew_native.lib
make release-host  # release compiler + target\release-lib\hew_native.lib
```

`cargo build -p hew-cli` by itself is intentionally not the build recipe for a
working source checkout: it does not build `hew-native`, and `hew build` needs the
fresh `hew_native.lib` in the Cargo output. The installed archive is `hew.lib`.
If `make` is unavailable, use the equivalent
Cargo commands:

```powershell
cargo build -p hew-cli -p hew-native
cargo build --release -p hew-cli -p hew-lsp -p hew-observe
cargo build -p hew-native --profile release-lib
```

### Smoke test

```powershell
[System.IO.File]::WriteAllText(
    (Join-Path (Get-Location) '_smoke.hew'),
    'fn main() { println("smoke-ok") }',
    [System.Text.UTF8Encoding]::new($false)
)
.\target\release\hew.exe .\_smoke.hew -o .\_smoke.exe
.\_smoke.exe
Remove-Item -Force .\_smoke.hew, .\_smoke.exe
```

Expect `smoke-ok` on stdout. This verifies that the built `hew.exe` can still
compile and run a program through `hew-codegen`, not just print `--version`.

## Quick Reference

For a full build of `hew`, prefer `make` / `make release`. The table below
summarizes the LLVM install shape expected by local release validation.

| Platform      | Package                                     | LLVM discovery                                    |
| ------------- | ------------------------------------------- | ------------------------------------------------- |
| Linux         | apt.llvm.org `llvm-23-dev libpolly-23-dev`  | `llvm-config-23` on `PATH` or prefix              |
| macOS aarch64 | `brew install llvm@23 lld@23`               | `$(brew --prefix llvm@23)/bin` on `PATH`          |
| FreeBSD       | `pkg install llvm23`                        | `LLVM_SYS_231_PREFIX=/usr/local/llvm23`           |
| Windows       | hew-lang/llvm-toolchain `llvm-23.1` release | `LLVM_SYS_231_PREFIX=C:\llvm-23`, `bin` on `PATH` |

The LLVM major and series come from `llvm-version.env`.
