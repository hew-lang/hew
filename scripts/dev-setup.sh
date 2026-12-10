#!/usr/bin/env bash
# Install everything Hew's local build and test suites need on Ubuntu 24.04
# (x86_64 or arm64): system packages, the pinned LLVM, the Rust toolchain from
# rust-toolchain.toml, and the pinned wasm-pack, Binaryen, wasmtime,
# cargo-nextest, ShellCheck, actionlint and Node.js.
#
# Versions and digests come from llvm-version.env, rust-toolchain.toml and
# tools/toolchain.env, so this script never needs editing for a bump. Every
# download is SHA-256 verified. Re-running it is cheap: an installed version
# is skipped.
#
# The dev image (.devcontainer/Dockerfile) is built by this script, and a
# cloud agent environment can run it as its setup script.
#
# Usage: scripts/dev-setup.sh [--no-apt] [--no-rust] [--keep-full-llvm] [--check]
#   --no-apt          skip apt packages (they are already installed)
#   --no-rust         skip rustup and the Rust toolchain
#   --keep-full-llvm  keep the whole LLVM release (12 GB); by default the
#                     tools and libraries Hew never uses are removed
#   --check           install nothing; report what is missing and exit 1 if
#                     anything is
#
# Environment: HEW_DEV_PREFIX (default /opt) is where tools are unpacked;
# HEW_DEV_BIN (default /usr/local/bin) receives their symlinks.
set -euo pipefail

repo="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
prefix="${HEW_DEV_PREFIX:-/opt}"
bindir="${HEW_DEV_BIN:-/usr/local/bin}"
do_apt=1 do_rust=1 prune_llvm=1 check_only=0
for arg in "$@"; do
    case "${arg}" in
    --no-apt) do_apt=0 ;;
    --no-rust) do_rust=0 ;;
    --keep-full-llvm) prune_llvm=0 ;;
    --check) check_only=1 ;;
    -h | --help)
        sed -n '2,/^set -euo/p' "${BASH_SOURCE[0]}" | sed '$d; s/^# \{0,1\}//'
        exit 0
        ;;
    *)
        echo "dev-setup: unknown option ${arg}" >&2
        exit 2
        ;;
    esac
done

# shellcheck source=/dev/null
. <(tr -d '\r' <"${repo}/llvm-version.env" | grep -E '^[A-Z0-9_]+=[^[:space:]]*$')
# shellcheck source=/dev/null
. <(tr -d '\r' <"${repo}/tools/toolchain.env" | grep -E '^[A-Z0-9_]+=[^[:space:]]*$')
llvm_prefix_var="LLVM_SYS_${LLVM_SERIES//./}_PREFIX"

case "$(uname -m)" in
x86_64 | amd64) arch=X64 rust_arch=x86_64 short_arch=x64 go_arch=amd64 ;;
aarch64 | arm64) arch=ARM64 rust_arch=aarch64 short_arch=arm64 go_arch=arm64 ;;
*)
    echo "dev-setup: unsupported architecture $(uname -m)" >&2
    exit 1
    ;;
esac
digest() { local name="$1_SHA256_LINUX_${arch}"; printf '%s' "${!name}"; }

sudo=()
if [ "$(id -u)" -ne 0 ]; then
    command -v sudo >/dev/null || {
        echo "dev-setup: run as root or install sudo" >&2
        exit 1
    }
    sudo=(sudo)
fi

missing=0
note() { printf '  %-12s %s\n' "$1" "$2"; }

# fetch <url> <sha256> <dest-dir> [tar arguments...]: download, verify and
# unpack one archive. Extra arguments select or exclude members.
fetch() {
    local url="$1" sha="$2" dest="$3" tmp attempt
    shift 3
    [[ "${sha}" =~ ^[0-9a-f]{64}$ ]] || {
        echo "dev-setup: no pinned digest for ${url}" >&2
        exit 1
    }
    tmp="$(mktemp -d)"
    for attempt in 1 2 3 4 5; do
        if curl -fsSL --retry 3 --retry-all-errors -o "${tmp}/archive" "${url}" &&
            echo "${sha}  ${tmp}/archive" | sha256sum -c --quiet -; then
            break
        fi
        [ "${attempt}" = 5 ] && {
            echo "dev-setup: could not download a verified ${url}" >&2
            exit 1
        }
        sleep $((attempt * 5))
    done
    "${sudo[@]}" mkdir -p "${dest}"
    case "${url}" in
    *.tar.gz) "${sudo[@]}" tar -xzf "${tmp}/archive" -C "${dest}" "$@" ;;
    *.tar.xz) "${sudo[@]}" tar -xJf "${tmp}/archive" -C "${dest}" "$@" ;;
    esac
    rm -rf "${tmp}"
}

link_bin() { "${sudo[@]}" ln -sfn "$1" "${bindir}/$(basename "$1")"; }

# tool <name> <installed-marker> <install-function>
tool() {
    local name="$1" marker="$2"
    if [ -e "${marker}" ]; then
        note "${name}" "ok"
    elif [ "${check_only}" = 1 ]; then
        note "${name}" "MISSING"
        missing=1
    else
        note "${name}" "installing"
        "$3"
    fi
}

echo "Hew dev toolchain (${rust_arch}) into ${prefix}"

# ── System packages ─────────────────────────────────────────────────────────
# libzstd/libxml2/libffi/zlib: llvm-sys links what `llvm-config --system-libs`
# names, and hew-cli links -lxml2. mold: CI's linker. gdb: debugger tests.
# mosquitto-clients: the MQTT broker e2e. shfmt: the pre-commit formatter.
apt_packages=(
    build-essential pkg-config git curl ca-certificates xz-utils zstd unzip jq
    file procps python3 python3-venv libzstd-dev libxml2-dev libffi-dev
    zlib1g-dev mold gdb mosquitto-clients shfmt perl
)
if [ "${do_apt}" = 1 ]; then
    if [ "${check_only}" = 1 ]; then
        for pkg in "${apt_packages[@]}"; do
            dpkg-query -W -f='${Status}' "${pkg}" 2>/dev/null | grep -q 'install ok installed' || {
                note "${pkg}" "MISSING (apt)"
                missing=1
            }
        done
    else
        export DEBIAN_FRONTEND=noninteractive
        apt_get=("${sudo[@]}" apt-get -o Acquire::Retries=3 -o DPkg::Lock::Timeout=60)
        if ! "${apt_get[@]}" install -y --no-install-recommends "${apt_packages[@]}" >/dev/null 2>&1; then
            "${apt_get[@]}" update -q >/dev/null
            "${apt_get[@]}" install -y --no-install-recommends "${apt_packages[@]}" >/dev/null
        fi
        note "apt" "ok"
    fi
fi

# ── LLVM ────────────────────────────────────────────────────────────────────
llvm_root="${prefix}/llvm-${LLVM_VERSION}"
# Hew links the LLVM core libraries (Polly included: llvm-config lists it) and
# runs clang, lld and a handful of llvm-* utilities. The release also ships
# MLIR, Flang, LLDB, BOLT, the clang tooling and statically linked copies of
# ~200 tools: 10 of its 12 GB. Unpack only what the repository uses.
llvm_bins=(
    clang clang++ clang-cpp "clang-${LLVM_MAJOR}" clang-cl clang-format git-clang-format
    lld ld.lld ld64.lld lld-link wasm-ld llvm-config opt llc lli
    llvm-ar llvm-ranlib llvm-as llvm-dis llvm-link llvm-mc llvm-nm llvm-objcopy
    llvm-objdump llvm-readobj llvm-readelf llvm-strip llvm-size llvm-strings
    llvm-symbolizer llvm-addr2line llvm-cxxfilt llvm-dwarfdump llvm-dwarfutil
    llvm-pdbutil llvm-cov llvm-profdata llvm-extract llvm-diff
)
llvm_excludes=(
    'lib/libMLIR*' 'lib/libmlir*' 'lib/libFortran*' 'lib/libflang*' 'lib/libFlang*'
    'lib/libFIR*' 'lib/libHLFIR*' 'lib/libCUF*' 'lib/libMIF*' 'lib/liblldb*' 'lib/libclang*.a'
    'lib/libclang.so*' 'lib/libclang-cpp.so*' 'lib/liblld*.a' 'lib/libLTO.so*' 'lib/libbolt*'
    'lib/libLLVMBOLT*' 'lib/libfindAllSymbols.a' 'lib/python3*' 'lib/objects-*' 'lib/libear'
    'lib/libscanbuild' 'lib/cmake/mlir' 'lib/cmake/flang' 'lib/cmake/clang' 'lib/cmake/lld'
    'include/mlir' 'include/mlir-c' 'include/flang' 'include/lldb' 'include/clang'
    'include/clang-c' 'include/clang-tidy' 'include/lld'
)
install_llvm() {
    local top="LLVM-${LLVM_VERSION}-Linux-${arch}" members=() b x
    # Selecting members while unpacking keeps the peak disk use near the
    # final size, which matters on CI runners and in image builds.
    if [ "${prune_llvm}" = 1 ]; then
        for x in "${llvm_excludes[@]}"; do members+=(--exclude "${top}/${x}"); done
        members+=(--wildcards "${top}/lib" "${top}/include")
        for b in "${llvm_bins[@]}"; do members+=("${top}/bin/${b}"); done
    fi
    fetch "https://github.com/llvm/llvm-project/releases/download/llvmorg-${LLVM_VERSION}/${top}.tar.xz" \
        "$(digest LLVM)" "${prefix}/.llvm-${LLVM_VERSION}.partial" "${members[@]}"
    "${sudo[@]}" mv "${prefix}/.llvm-${LLVM_VERSION}.partial/${top}" "${llvm_root}"
    "${sudo[@]}" rm -rf "${prefix}/.llvm-${LLVM_VERSION}.partial"
}
tool "llvm" "${llvm_root}/bin/llvm-config" install_llvm

# ── Pinned binaries ─────────────────────────────────────────────────────────
install_wasm_pack() {
    local dir="wasm-pack-v${WASM_PACK_VERSION}-${rust_arch}-unknown-linux-musl"
    fetch "https://github.com/rustwasm/wasm-pack/releases/download/v${WASM_PACK_VERSION}/${dir}.tar.gz" \
        "$(digest WASM_PACK)" "${prefix}"
    link_bin "${prefix}/${dir}/wasm-pack"
}
tool "wasm-pack" "${prefix}/wasm-pack-v${WASM_PACK_VERSION}-${rust_arch}-unknown-linux-musl/wasm-pack" install_wasm_pack

install_binaryen() {
    fetch "https://github.com/WebAssembly/binaryen/releases/download/${BINARYEN_VERSION}/binaryen-${BINARYEN_VERSION}-${rust_arch}-linux.tar.gz" \
        "$(digest BINARYEN)" "${prefix}"
    local b
    for b in "${prefix}/binaryen-${BINARYEN_VERSION}"/bin/*; do link_bin "${b}"; done
}
tool "binaryen" "${prefix}/binaryen-${BINARYEN_VERSION}/bin/wasm-opt" install_binaryen

install_wasmtime() {
    fetch "https://github.com/bytecodealliance/wasmtime/releases/download/${WASMTIME_VERSION}/wasmtime-${WASMTIME_VERSION}-${rust_arch}-linux.tar.xz" \
        "$(digest WASMTIME)" "${prefix}"
    link_bin "${prefix}/wasmtime-${WASMTIME_VERSION}-${rust_arch}-linux/wasmtime"
}
tool "wasmtime" "${prefix}/wasmtime-${WASMTIME_VERSION}-${rust_arch}-linux/wasmtime" install_wasmtime

install_nextest() {
    fetch "https://github.com/nextest-rs/nextest/releases/download/cargo-nextest-${NEXTEST_VERSION}/cargo-nextest-${NEXTEST_VERSION}-${rust_arch}-unknown-linux-gnu.tar.gz" \
        "$(digest NEXTEST)" "${prefix}/cargo-nextest-${NEXTEST_VERSION}"
    link_bin "${prefix}/cargo-nextest-${NEXTEST_VERSION}/cargo-nextest"
}
tool "nextest" "${prefix}/cargo-nextest-${NEXTEST_VERSION}/cargo-nextest" install_nextest

install_shellcheck() {
    fetch "https://github.com/koalaman/shellcheck/releases/download/v${SHELLCHECK_VERSION}/shellcheck-v${SHELLCHECK_VERSION}.linux.${rust_arch}.tar.xz" \
        "$(digest SHELLCHECK)" "${prefix}"
    link_bin "${prefix}/shellcheck-v${SHELLCHECK_VERSION}/shellcheck"
}
tool "shellcheck" "${prefix}/shellcheck-v${SHELLCHECK_VERSION}/shellcheck" install_shellcheck

install_actionlint() {
    fetch "https://github.com/rhysd/actionlint/releases/download/v${ACTIONLINT_VERSION}/actionlint_${ACTIONLINT_VERSION}_linux_${go_arch}.tar.gz" \
        "$(digest ACTIONLINT)" "${prefix}/actionlint-${ACTIONLINT_VERSION}"
    link_bin "${prefix}/actionlint-${ACTIONLINT_VERSION}/actionlint"
}
tool "actionlint" "${prefix}/actionlint-${ACTIONLINT_VERSION}/actionlint" install_actionlint

install_node() {
    fetch "https://nodejs.org/dist/v${NODE_VERSION}/node-v${NODE_VERSION}-linux-${short_arch}.tar.xz" \
        "$(digest NODE)" "${prefix}"
    local b
    for b in node npm npx corepack; do link_bin "${prefix}/node-v${NODE_VERSION}-linux-${short_arch}/bin/${b}"; done
}
tool "node" "${prefix}/node-v${NODE_VERSION}-linux-${short_arch}/bin/node" install_node

# Version-independent paths for images and tools that cannot source the
# environment file below.
if [ "${check_only}" = 0 ]; then
    "${sudo[@]}" ln -sfn "llvm-${LLVM_VERSION}" "${prefix}/llvm"
    "${sudo[@]}" ln -sfn "node-v${NODE_VERSION}-linux-${short_arch}" "${prefix}/node"
fi

# ── Rust ────────────────────────────────────────────────────────────────────
if [ "${do_rust}" = 1 ]; then
    # rust-toolchain.toml selects the channel inside the repository; install
    # it with its components and targets now so the first cargo call is not a
    # download. llvm-tools serves the coverage targets.
    read -r channel components targets < <(python3 - "${repo}/rust-toolchain.toml" <<'EOF'
import sys, tomllib
t = tomllib.load(open(sys.argv[1], "rb"))["toolchain"]
print(t["channel"], ",".join(t.get("components", []) + ["llvm-tools"]), ",".join(t.get("targets", [])))
EOF
    )
    if command -v rustup >/dev/null && rustup toolchain list 2>/dev/null | grep -q "^${channel}-" &&
        [ -z "$(comm -23 <(tr , '\n' <<<"${targets}" | sort) <(rustup target list --installed --toolchain "${channel}" | sort))" ]; then
        note "rust" "ok (${channel})"
    elif [ "${check_only}" = 1 ]; then
        note "rust" "MISSING (${channel})"
        missing=1
    else
        note "rust" "installing ${channel}"
        if ! command -v rustup >/dev/null; then
            # rustup publishes a digest beside each rustup-init build.
            init="https://static.rust-lang.org/rustup/dist/${rust_arch}-unknown-linux-gnu/rustup-init"
            tmp="$(mktemp -d)"
            curl -fsSL --retry 3 --retry-all-errors -o "${tmp}/rustup-init" "${init}"
            echo "$(curl -fsSL --retry 3 "${init}.sha256" | cut -d' ' -f1)  ${tmp}/rustup-init" | sha256sum -c --quiet -
            chmod +x "${tmp}/rustup-init"
            "${tmp}/rustup-init" -y --no-modify-path --profile minimal --default-toolchain none >/dev/null
            rm -rf "${tmp}"
            export PATH="${CARGO_HOME:-${HOME}/.cargo}/bin:${PATH}"
        fi
        rustup toolchain install "${channel}" --profile minimal \
            --component "${components}" --target "${targets}" >/dev/null
        rustup default "${channel}" >/dev/null
    fi
fi

# ── Environment ─────────────────────────────────────────────────────────────
# llvm-sys finds LLVM through LLVM_SYS_<series>_PREFIX; scripts read
# LLVM_PREFIX. Login shells get this from profile.d, interactive non-login
# shells from bash.bashrc.
env_file=/etc/profile.d/hew-dev.sh
node_root="${prefix}/node-v${NODE_VERSION}-linux-${short_arch}"
env_body="# Written by hew scripts/dev-setup.sh
export LLVM_PREFIX=${llvm_root}
export ${llvm_prefix_var}=${llvm_root}
for _hew_dir in ${node_root}/bin ${llvm_root}/bin; do
    case \":\${PATH}:\" in *\":\$_hew_dir:\"*) ;; *) PATH=\"\$_hew_dir:\${PATH}\" ;; esac
done
unset _hew_dir
export PATH"
if [ "${check_only}" = 0 ]; then
    printf '%s\n' "${env_body}" | "${sudo[@]}" tee "${env_file}" >/dev/null
    if [ -f /etc/bash.bashrc ] && ! grep -qF "${env_file}" /etc/bash.bashrc; then
        printf '[ -r %s ] && . %s\n' "${env_file}" "${env_file}" | "${sudo[@]}" tee -a /etc/bash.bashrc >/dev/null
    fi
elif ! cmp -s <(printf '%s\n' "${env_body}") "${env_file}"; then
    note "env" "MISSING or stale ${env_file}"
    missing=1
fi

if [ "${check_only}" = 1 ]; then
    [ "${missing}" = 0 ] && echo "All tools present." && exit 0
    echo "Run scripts/dev-setup.sh to install what is missing." >&2
    exit 1
fi
echo "Done. Open a new shell, or run: . ${env_file}"
