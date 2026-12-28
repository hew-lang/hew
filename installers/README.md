# Hew Installers

Installation options for [Hew](https://hew.sh).

## Quick Install (Linux / macOS)

```sh
curl -fsSL https://hew.sh/install | sh
```

This installs the newest published release, including release candidates. Pass `--stable` to install the
newest final release instead:

```sh
curl -fsSL https://hew.sh/install | sh -s -- --stable
```

Other `install.sh` flags: `--version <ver>` (pin an exact version),
`--prefix <dir>` (installation directory), `--dry-run` (print what would be
installed without installing it). `sh install.sh --help` lists all of them.

## Install downloaded Linux packages

For Debian, Ubuntu or Fedora, download the compiler package (`hew`) and its
matching runtime package (`libhew<version>`) from the same release for your
architecture. Put the two files in an empty directory and run the command for
your distribution there.

```sh
# Debian or Ubuntu
sudo apt install ./hew_*.deb ./libhew*.deb

# Fedora
sudo dnf install ./hew-*.rpm ./libhew*.rpm
```

On Arch Linux, the compiler and runtime share one package. Install the
downloaded file with `sudo pacman -U ./hew-bin-*.pkg.tar.zst`.

## Native build prerequisites

Hew includes LLVM and its runtime. Building a native Hew program also requires
a system C compiler driver and C development files for the final link; running
an already-built program does not. The Linux `.deb`, `.rpm` and Arch packages
install these dependencies through the package manager. When using the shell
installer or extracting a tarball, install them first:

| System          | Command                              |
| --------------- | ------------------------------------ |
| Debian / Ubuntu | `sudo apt-get install gcc libc6-dev` |
| Fedora / RHEL   | `sudo dnf install gcc glibc-devel`   |
| Arch Linux      | `sudo pacman -S gcc glibc`           |
| macOS           | `xcode-select --install`             |

On FreeBSD, the base system provides Clang and the C development files. On
Windows, put an LLVM release's `clang.exe` and `lld-link.exe` on `PATH`, and install
Visual Studio Build Tools with the Desktop development with C++ workload and
Windows SDK. The linker discovers the MSVC and Windows SDK libraries; a developer
shell is not required. Prebuilt SDK users do not need Rust or LLVM development
headers and libraries. The shipped Linux archives target glibc;
they do not run on an unmodified musl-based Alpine system.

Releases for Linux, FreeBSD and macOS also install the shared runtime
(`lib/libhew.so.<version>`, or `lib/libhew.<version>.dylib` on macOS) used
by `hew build --link=dynamic`. Each release's runtime has its own file name,
and upgrading never removes an earlier one. See
[Linking Hew programs](../docs/linking.md).

## Build a WASI program

Install `wasm-ld` from LLD to link a WASI command. The Hew compiler image
already includes it. The target libraries come with the SDK.

```sh
hew build --target wasm32-wasi main.hew -o main.wasm
wasmtime main.wasm
```

The second command uses Wasmtime to run the program.

## Quick Install (FreeBSD)

Prebuilt tools require FreeBSD 15.1 or newer. FreeBSD base includes `fetch(1)`:

```sh
fetch -o - https://hew.sh/install | sh
```

Download `hew-v<ver>-freebsd-x86_64.tar.gz` from the
[releases page](https://github.com/hew-lang/hew/releases). FreeBSD ARM64 has
build and link checks; an ARM64 SDK archive is not currently shipped.

## Quick Install (Windows)

```powershell
irm https://hew.sh/install.ps1 | iex
```

This installs the newest published release, including release candidates. Pass `-Stable` to install the newest final release instead:

```powershell
& ([scriptblock]::Create((irm https://hew.sh/install.ps1))) -Stable
```

Or download the script and run it with flags directly:

```powershell
.\install.ps1 -Stable
```

Other `install.ps1` flags: `-Version <ver>` (pin an exact version),
`-Prefix <dir>` (installation directory), `-DryRun` (print what would be
installed without installing it). `.\install.ps1 -Help` lists all of them.

## Package Managers

| Platform                 | Command                                                                                                                       |
| ------------------------ | ----------------------------------------------------------------------------------------------------------------------------- |
| macOS / Linux (Homebrew) | `brew install hew-lang/hew/hew` (newest release, rc included) or `brew install hew-lang/hew/hew-stable` (final releases only) |
| FreeBSD (script)         | `fetch -o - https://hew.sh/install \| sh`                                                                                     |
| Arch Linux (AUR)         | `yay -S hew-bin`                                                                                                              |
| Debian / Ubuntu          | `.deb` packages on the [releases page](https://github.com/hew-lang/hew/releases)                                              |
| Fedora / RHEL / openSUSE | See `rpm/hew.spec`                                                                                                            |
| Alpine Linux             | See `alpine/APKBUILD`                                                                                                         |
| Docker                   | `docker run --rm -v $(pwd):/work ghcr.io/hew-lang/hew build /work/main.hew`                                                   |

## Docker Usage

```sh
# Compile a Hew program to a native binary
docker run --rm -v $(pwd):/work ghcr.io/hew-lang/hew build /work/main.hew -o /work/out

# Run a Hew program directly
docker run --rm -v $(pwd):/work ghcr.io/hew-lang/hew run /work/main.hew

# Interactive shell with hew available
docker run --rm -it --entrypoint sh -v $(pwd):/work ghcr.io/hew-lang/hew
```

The image runs as uid 1000. If the mounted folder belongs to another uid, add
`-u "$(id -u):$(id -g)"` so that Hew can write to it.

To build a local image from a Linux release archive in `dist/`:

```sh
installers/build-packages.sh --version <version> --arch <arch> --skip-build --only docker
```

The image is tagged `hew:local-<version>` and uses the release Dockerfile.

## Files in This Directory

| File / Directory            | Description                                                                                     |
| --------------------------- | ----------------------------------------------------------------------------------------------- |
| `install.sh`                | Unix shell installer — POSIX `/bin/sh`, Linux / macOS / FreeBSD (`curl \| sh` or `fetch \| sh`) |
| `install.ps1`               | Windows PowerShell installer                                                                    |
| `arch/PKGBUILD`             | Arch Linux AUR binary package                                                                   |
| `debian/`                   | Debian/Ubuntu `.deb` packaging                                                                  |
| `rpm/hew.spec`              | Fedora/RHEL/openSUSE RPM spec                                                                   |
| `alpine/APKBUILD`           | Alpine Linux apk package template                                                               |
| `docker/Dockerfile.release` | Docker release image and clean-room test                                                        |

The Homebrew formula lives in the `homebrew-hew` tap repo, not here — the
release workflow's `homebrew` job triggers that repo's own
`update-formula.yml`, which updates `Formula/hew.rb` and
`Formula/hew-stable.rb`.

## Package templates

`build-packages.sh` fills template versions and builds from local SDK archives.
It computes Alpine checksums during packaging. The Arch and Alpine files are
templates, not standalone packages.
