#!/bin/sh
# Hew installer — https://hew.sh
# Usage: curl -fsSL https://hew.sh/install | sh       (Linux / macOS)
#        fetch -o - https://hew.sh/install | sh        (FreeBSD — no extra packages needed)
#        wget -qO- https://hew.sh/install | sh         (wget fallback)
#        irm https://hew.sh/install.ps1 | iex          (Windows PowerShell)
#        sh install.sh [--version <ver>] [--next] [--prefix <dir>] [--dry-run] [--help]
#
# By default install the newest finished release. Pass --next to install a
# release candidate when one is newer.
set -eu

GITHUB_ORG="hew-lang"
GITHUB_REPO="hew"
GITHUB_API="https://api.github.com/repos/${GITHUB_ORG}/${GITHUB_REPO}"

# ---------------------------------------------------------------------------
# Colour helpers (disabled when stdout is not a tty)
# ---------------------------------------------------------------------------
setup_colours() {
    if [ -t 1 ] && [ -t 2 ]; then
        BOLD='\033[1m'
        DIM='\033[2m'
        GREEN='\033[0;32m'
        CYAN='\033[0;36m'
        YELLOW='\033[0;33m'
        RED='\033[0;31m'
        RESET='\033[0m'
    else
        BOLD='' DIM='' GREEN='' CYAN='' YELLOW='' RED='' RESET=''
    fi
}

info() { printf "  %b%s%b %s\n" "${GREEN}" "$1" "${RESET}" "$2"; }
warn() { printf "  %bwarning:%b %s\n" "${YELLOW}" "${RESET}" "$1" >&2; }
err() {
    printf "\n  %berror:%b %s\n\n" "${RED}" "${RESET}" "$1" >&2
    exit 1
}

# ---------------------------------------------------------------------------
# Cleanup
# ---------------------------------------------------------------------------
TMPDIR_INSTALL=""
cleanup() {
    if [ -n "$TMPDIR_INSTALL" ] && [ -d "$TMPDIR_INSTALL" ]; then
        rm -rf "$TMPDIR_INSTALL"
    fi
}
trap cleanup EXIT INT TERM

# ---------------------------------------------------------------------------
# Usage
# ---------------------------------------------------------------------------
usage() {
    cat <<EOF
Hew installer

USAGE:
sh install.sh [OPTIONS]

OPTIONS:
    --version <ver>    Install a specific version (e.g. 0.1.3). Default: the
                        newest finished release
    --next             Install the newest release, candidates included
    --stable           Install the newest finished release, as by default
    --prefix  <dir>    Installation directory. Default: \$HEW_HOME or \$HOME/.hew
    --dry-run          Resolve the version and print what would be installed,
                        without downloading or installing anything
    --help             Print this help message
EOF
    exit 0
}

# ---------------------------------------------------------------------------
# Argument parsing
# ---------------------------------------------------------------------------
REQUESTED_VERSION=""
INSTALL_PREFIX=""
STABLE=""
NEXT=""
DRY_RUN=""

parse_args() {
    while [ $# -gt 0 ]; do
        case "$1" in
        --version)
            [ -z "${2:-}" ] && err "--version requires a value"
            REQUESTED_VERSION="$2"
            shift 2
            ;;
        --stable)
            STABLE="1"
            shift
            ;;
        --next)
            NEXT="1"
            shift
            ;;
        --prefix)
            [ -z "${2:-}" ] && err "--prefix requires a value"
            INSTALL_PREFIX="$2"
            shift 2
            ;;
        --dry-run)
            DRY_RUN="1"
            shift
            ;;
        --help | -h)
            usage
            ;;
        *)
            err "unknown option: $1"
            ;;
        esac
    done
    if [ -n "$REQUESTED_VERSION" ] && [ -n "$STABLE$NEXT" ]; then
        err "--version cannot be combined with --stable or --next"
    fi
    if [ -n "$STABLE" ] && [ -n "$NEXT" ]; then
        err "--stable and --next are mutually exclusive"
    fi
}

# ---------------------------------------------------------------------------
# Platform detection
# ---------------------------------------------------------------------------
detect_platform() {
    case "$(uname -s)" in
    Linux*)
        OS="linux"
        # A musl host cannot execute the shipped glibc archive. Prefer an
        # explicit glibc identity so an extra musl toolchain does not disqualify
        # a glibc host; refuse only a positively identified musl system.
        if ! getconf GNU_LIBC_VERSION >/dev/null 2>&1 &&
            ldd --version 2>&1 | grep -qi musl; then
            err "prebuilt Linux SDKs require glibc; musl-based systems such as Alpine are not supported"
        fi
        ;;
    Darwin*) OS="darwin" ;;
    FreeBSD*) OS="freebsd" ;;
    *) err "unsupported operating system: $(uname -s)" ;;
    esac

    case "$(uname -m)" in
    x86_64 | amd64) ARCH="x86_64" ;;
    aarch64 | arm64) ARCH="aarch64" ;;
    *) err "unsupported architecture: $(uname -m)" ;;
    esac
    if [ "$OS" = freebsd ]; then
        [ "$ARCH" = x86_64 ] || err "prebuilt FreeBSD SDKs require amd64"
        # The loader uses the installed libc. A newer running kernel alone
        # does not supply the symbols needed by the compiler.
        userland=$(freebsd-version -u) || err "could not determine the FreeBSD userland version"
        if ! printf '%s\n' "$userland" | awk -F '[.-]' '
            NR == 1 { exit !($1 + 0 > 15 || ($1 + 0 == 15 && $2 + 0 >= 1)) }
        '; then
            err "prebuilt SDKs require FreeBSD 15.1 or newer (installed userland: $userland)"
        fi
    fi
    if [ "$OS" = darwin ] && [ "$ARCH" != aarch64 ]; then
        err "Hew supports macOS on Apple silicon; Intel macOS is no longer supported"
    fi
}

# ---------------------------------------------------------------------------
# HTTP helper — prefers fetch (FreeBSD base), then curl, then wget
# ---------------------------------------------------------------------------
has_cmd() { command -v "$1" >/dev/null 2>&1; }

http_get() {
    if has_cmd fetch; then
        fetch -o - "$1"
    elif has_cmd curl; then
        curl -fsSL "$1"
    elif has_cmd wget; then
        wget -qO- "$1"
    else
        err "need one of: fetch, curl, wget"
    fi
}

http_download() {
    if has_cmd fetch; then
        fetch -o "$2" "$1"
    elif has_cmd curl; then
        curl -fsSL -o "$2" "$1"
    elif has_cmd wget; then
        wget -q -O "$2" "$1"
    else
        err "need one of: fetch, curl, wget"
    fi
}

# ---------------------------------------------------------------------------
# Resolve version
#
# Picks the newest tag by semver (major.minor.patch[-rcN]), not by GitHub's
# release-creation order, since a hotfix tagged later could otherwise shadow
# a newer version. Both the default and --next pick from the same /releases
# listing so there is one authority for "what tags exist"; the default drops
# any tag containing '-', mirroring how the release workflow itself decides
# final vs. pre-release (release.yml, RELEASE_TAG check before attaching Linux
# packages).
#
# SHORTCUT: the semver comparison below only understands this repo's actual
# tag scheme, `vX.Y.Z` or `vX.Y.Z-rcN` — WHY: that is the only scheme the
# release workflow emits (release.yml sets `prerelease` from `contains(tag,
# '-rc')`); WHEN this breaks: a tag with any other prerelease label (e.g.
# `-beta1`) silently lands in the rc0 slot (`substr("beta1", 3) + 0` is `0`),
# below every rcN of the same core version and above any older final — that
# happens to match SemVer precedence for a single prerelease label, but two
# different labels on the same core version (`-beta1` and `-rc1`) would both
# collapse to rc0 and tie-break arbitrarily; WHAT the real fix looks like: a
# full SemVer 2.0.0 §11 precedence comparison if the tag scheme ever grows
# more prerelease kinds.
# ---------------------------------------------------------------------------
pick_newest_tag() {
    # stdin: one 'vX.Y.Z' or 'vX.Y.Z-rcN' tag per line (with leading 'v').
    # stdout: the highest tag by the scheme above.
    awk -F'[.-]' '
        {
            major = $1 + 0; minor = $2 + 0; patch = $3 + 0
            # $4 holds "rcN" for a candidate, empty for a final release.
            # A final release outranks any rc of the same major.minor.patch.
            rc = ($4 == "") ? 999999 : (substr($4, 3) + 0)
            key = sprintf("%06d.%06d.%06d.%06d", major, minor, patch, rc)
            if (key > best) { best = key; bestline = $0 }
        }
        END { print bestline }
    '
}

resolve_version() {
    if [ -n "$REQUESTED_VERSION" ]; then
        # Strip leading 'v' if provided
        VERSION="${REQUESTED_VERSION#v}"
        return
    fi

    # per_page=100 is a SHORTCUT: WHY — the repo has well under 100 release
    # tags today, so one unpaginated page covers every candidate; WHEN this
    # breaks — release count crosses 100; WHAT the real fix looks like —
    # follow the API's Link: rel="next" header across pages.
    _rv_response="$(http_get "${GITHUB_API}/releases?per_page=100")" ||
        err "failed to fetch releases from GitHub API"
    _rv_tags="$(printf '%s' "$_rv_response" | grep '"tag_name"' |
        sed 's/.*"tag_name":[[:space:]]*"//;s/".*//' | grep '^v[0-9]')"
    if [ -z "$_rv_tags" ]; then
        err "could not determine available versions"
    fi

    if [ -z "$NEXT" ]; then
        # Final releases only, matching the workflow's own final-vs-rc test.
        _rv_tags="$(printf '%s\n' "$_rv_tags" | grep -v -- '-')"
        if [ -z "$_rv_tags" ]; then
            err "could not find a finished release"
        fi
    fi

    _rv_best="$(printf '%s\n' "$_rv_tags" | sed 's/^v//' | pick_newest_tag)"
    VERSION="${_rv_best}"
    if [ -z "$VERSION" ]; then
        err "could not determine newest version"
    fi
}

# Only a named version replaces an installation with an older one.
keep_newer_install() {
    [ -z "$REQUESTED_VERSION" ] || return 0
    [ -x "$INSTALL_PREFIX/bin/hew" ] && [ -f "$INSTALL_PREFIX/.hew-version" ] || return 0
    installed="$(cat "$INSTALL_PREFIX/.hew-version")"
    [ "$installed" != "$VERSION" ] || return 0
    [ "$(printf '%s\n' "$VERSION" "$installed" | pick_newest_tag)" = "$installed" ] || return 0

    printf "\n  Hew v%s at %s is newer than v%s, so it stays.\n\n" \
        "$installed" "$INSTALL_PREFIX" "$VERSION"
    if [ -z "$NEXT" ]; then
        printf "  For the newest release candidate, run the installer with --next.\n"
    fi
    printf "  To go back to v%s, run it with --version %s.\n\n" "$VERSION" "$VERSION"
    exit 0
}

# ---------------------------------------------------------------------------
# SHA-256 helper
# ---------------------------------------------------------------------------
compute_sha256() {
    if has_cmd sha256sum; then
        sha256sum "$1" | awk '{print $1}'
    elif has_cmd sha256; then
        sha256 -q "$1"
    elif has_cmd shasum; then
        shasum -a 256 "$1" | awk '{print $1}'
    else
        err "sha256sum, sha256, or shasum is required to verify downloads"
    fi
}

# ---------------------------------------------------------------------------
# Banner
# ---------------------------------------------------------------------------
print_banner() {
    printf '%b' "${CYAN}"
    cat <<'ART'

    _   _
   | | | | _____      __
   | |_| |/ _ \ \ /\ / /
   |  _  |  __/\ V  V /
   |_| |_|\___| \_/\_/

ART
    printf '%b' "${RESET}"
}

# ---------------------------------------------------------------------------
# Progress helper
# ---------------------------------------------------------------------------
step_start() { printf "  %-18s" "$1..."; }
step_done() { printf " %bdone%b\n" "${GREEN}" "${RESET}"; }
step_skip() { printf " %bskipped%b\n" "${DIM}" "${RESET}"; }

# ---------------------------------------------------------------------------
# Main
# ---------------------------------------------------------------------------
main() {
    setup_colours
    parse_args "$@"
    detect_platform

    # Resolve install prefix
    if [ -z "$INSTALL_PREFIX" ]; then
        INSTALL_PREFIX="${HEW_HOME:-$HOME/.hew}"
    fi

    resolve_version
    keep_newer_install

    archive_name="hew-v${VERSION}-${OS}-${ARCH}.tar.gz"
    base_url="https://github.com/${GITHUB_ORG}/${GITHUB_REPO}/releases/download/v${VERSION}"

    if [ -n "$DRY_RUN" ]; then
        printf "  tag:      v%s\n" "$VERSION"
        printf "  platform: %s-%s\n" "$OS" "$ARCH"
        printf "  archive:  %s/%s\n" "$base_url" "$archive_name"
        printf "  prefix:   %s\n" "$INSTALL_PREFIX"
        exit 0
    fi

    print_banner
    printf "  %bInstalling Hew v%s (%s-%s)%b\n\n" "${BOLD}" "$VERSION" "$OS" "$ARCH" "${RESET}"

    # Check if same version is already installed
    version_file="$INSTALL_PREFIX/.hew-version"
    if [ -f "$version_file" ]; then
        installed="$(cat "$version_file")"
        if [ "$installed" = "$VERSION" ]; then
            if [ -x "${INSTALL_PREFIX}/bin/hew" ]; then
                printf "  Hew v%s is already installed at %s\n\n" "$VERSION" "$INSTALL_PREFIX"
                printf "  To reinstall, remove %s and run again.\n\n" "$version_file"
                exit 0
            fi
            printf "  Hew v%s is missing %s; restoring the release toolchain.\n\n" \
                "$VERSION" "hew"
        fi
    fi

    # Set up temp directory
    TMPDIR_INSTALL="$(mktemp -d)"

    checksums_name="hew-v${VERSION}-checksums.txt"

    # Download archive
    step_start "Downloading"
    http_download "${base_url}/${archive_name}" "${TMPDIR_INSTALL}/${archive_name}"
    step_done

    # Download and verify checksum
    step_start "Verifying"
    http_download "${base_url}/${checksums_name}" "${TMPDIR_INSTALL}/${checksums_name}"
    expected="$(grep "${archive_name}" "${TMPDIR_INSTALL}/${checksums_name}" | awk '{print $1}')"
    if [ -z "$expected" ]; then
        err "checksum not found for ${archive_name} in ${checksums_name}"
    fi
    actual="$(compute_sha256 "${TMPDIR_INSTALL}/${archive_name}")"
    if [ "$expected" != "$actual" ]; then
        err "checksum mismatch\n  expected: ${expected}\n  got:      ${actual}"
    fi
    step_done

    # Extract
    step_start "Extracting"
    tar -xzf "${TMPDIR_INSTALL}/${archive_name}" -C "${TMPDIR_INSTALL}"
    extracted_dir="${TMPDIR_INSTALL}/hew-v${VERSION}-${OS}-${ARCH}"
    [ -d "$extracted_dir" ] || err "expected directory ${extracted_dir} not found after extraction"

    # Validate the archive before creating or changing the installation.
    [ -f "${extracted_dir}/bin/hew" ] || err "release archive is missing required binary: hew"

    # Install files
    mkdir -p "${INSTALL_PREFIX}/bin" "${INSTALL_PREFIX}/lib" \
        "${INSTALL_PREFIX}/std" "${INSTALL_PREFIX}/include" \
        "${INSTALL_PREFIX}/completions" "${INSTALL_PREFIX}/share"

    # Install every executable the archive ships: hew itself, and companions
    # such as the hew eval prompt's hew-live-host.
    for src in "${extracted_dir}"/bin/*; do
        [ -f "$src" ] || continue
        b="${src##*/}"
        cp -f "$src" "${INSTALL_PREFIX}/bin/${b}"
        chmod +x "${INSTALL_PREFIX}/bin/${b}"
    done

    # The shared runtime (lib/libhew.so.<version>, lib/libhew.<version>.dylib)
    # may be mapped by running programs. Copying over it would rewrite their
    # code in place, so it is renamed into place instead, and set aside before
    # the bulk copy below. Each release's runtime has its own name, so earlier
    # releases' runtimes stay installed for the programs built against them.
    shared_stage="${TMPDIR_INSTALL}/shared-runtime"
    mkdir -p "$shared_stage"
    for runtime in "${extracted_dir}"/lib/libhew.so.* "${extracted_dir}"/lib/libhew.*.dylib; do
        [ -f "$runtime" ] || continue
        mv "$runtime" "$shared_stage/"
    done

    # Copy all of lib/ — preserves libhew.a at both the flat path and any
    # triple-specific subdirectory (e.g. lib/aarch64-apple-darwin/libhew.a)
    # that hew uses when resolving the linker search path.
    cp -rf "${extracted_dir}/lib/." "${INSTALL_PREFIX}/lib/"

    for runtime in "$shared_stage"/*; do
        [ -f "$runtime" ] || continue
        name=$(basename "$runtime")
        cp "$runtime" "${INSTALL_PREFIX}/lib/.${name}.new"
        chmod 755 "${INSTALL_PREFIX}/lib/.${name}.new"
        mv -f "${INSTALL_PREFIX}/lib/.${name}.new" "${INSTALL_PREFIX}/lib/${name}"
    done

    # Standard library (absent from older releases). An upgrade replaces it, so
    # a module the new release dropped or moved cannot still be imported.
    if [ -d "${extracted_dir}/std" ]; then
        if [ -f "$version_file" ]; then
            rm -rf "${INSTALL_PREFIX:?}/std"
            mkdir -p "${INSTALL_PREFIX}/std"
        fi
        cp -rf "${extracted_dir}/std/." "${INSTALL_PREFIX}/std/"
    fi

    # C header for C code that exchanges values with Hew (absent from older releases)
    if [ -d "${extracted_dir}/include" ]; then
        cp -rf "${extracted_dir}/include/." "${INSTALL_PREFIX}/include/"
    fi

    if [ -d "${extracted_dir}/share" ]; then
        cp -rf "${extracted_dir}/share/." "${INSTALL_PREFIX}/share/"
    fi

    # Generate shell completions from the installed binaries
    for shell in bash zsh fish; do
        "${INSTALL_PREFIX}/bin/hew" completions "${shell}" \
            >"${INSTALL_PREFIX}/completions/hew.${shell}" 2>/dev/null || true
    done

    for f in LICENSE-MIT LICENSE-APACHE NOTICE THIRD-PARTY-LICENSES README.md; do
        [ -f "${extracted_dir}/${f}" ] && cp -f "${extracted_dir}/${f}" "${INSTALL_PREFIX}/${f}"
    done

    printf '%s' "$VERSION" >"${INSTALL_PREFIX}/.hew-version"
    step_done

    printf '\n'
    printf "  %bHew was installed to %b%s%b\n\n" "${GREEN}" "${BOLD}" "$INSTALL_PREFIX" "${RESET}"

    if has_cmd clang || has_cmd cc; then
        printf "  Native builds link with your system's C compiler and development files.\n"
    else
        printf "  Install a C compiler before you build: Hew links programs with it, and\n"
        printf "  neither clang nor cc is on your PATH.\n"
    fi
    printf "  Prerequisites: https://github.com/hew-lang/hew/blob/main/installers/README.md#native-build-prerequisites\n\n"

    # Check if already on PATH
    bin_dir="${INSTALL_PREFIX}/bin"
    if echo "$PATH" | tr ':' '\n' | grep -qx "$bin_dir" 2>/dev/null; then
        printf "  Run %bhew version%b to verify the installation.\n\n" "${CYAN}" "${RESET}"
        return
    fi

    # Detect shell and suggest PATH configuration
    user_shell="$(basename "${SHELL:-/bin/sh}")"

    printf "  To get started, add Hew to your PATH:\n\n"
    printf "    %bexport HEW_HOME=\"%s\"%b\n" "${CYAN}" "$INSTALL_PREFIX" "${RESET}"
    printf "    %bexport PATH=\"\$HEW_HOME/bin:\$PATH\"%b\n\n" "${CYAN}" "${RESET}"

    rc_file=""
    case "$user_shell" in
    bash)
        if [ -f "$HOME/.bashrc" ]; then
            rc_file="$HOME/.bashrc"
        elif [ -f "$HOME/.bash_profile" ]; then
            rc_file="$HOME/.bash_profile"
        else
            rc_file="$HOME/.bashrc"
        fi
        printf "  Or add it permanently by running:\n\n"
        printf "    %becho 'export HEW_HOME=\"%s\"' >> %s%b\n" "${DIM}" "$INSTALL_PREFIX" "$rc_file" "${RESET}"
        printf "    %becho 'export PATH=\"\$HEW_HOME/bin:\$PATH\"' >> %s%b\n\n" "${DIM}" "$rc_file" "${RESET}"
        ;;
    zsh)
        rc_file="${ZDOTDIR:-$HOME}/.zshrc"
        printf "  Or add it permanently by running:\n\n"
        printf "    %becho 'export HEW_HOME=\"%s\"' >> %s%b\n" "${DIM}" "$INSTALL_PREFIX" "$rc_file" "${RESET}"
        printf "    %becho 'export PATH=\"\$HEW_HOME/bin:\$PATH\"' >> %s%b\n\n" "${DIM}" "$rc_file" "${RESET}"
        ;;
    fish)
        rc_file="$HOME/.config/fish/config.fish"
        printf "  Or add it permanently by running:\n\n"
        printf "    %bset -Ux HEW_HOME %s%b\n" "${DIM}" "$INSTALL_PREFIX" "${RESET}"
        printf "    %bfish_add_path \$HEW_HOME/bin%b\n\n" "${DIM}" "${RESET}"
        ;;
    *)
        printf "  Add the above lines to your shell's configuration file.\n\n"
        ;;
    esac
}

main "$@"
