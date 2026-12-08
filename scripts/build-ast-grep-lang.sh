#!/usr/bin/env bash
# Build Hew's ast-grep grammar from the checked-in lock contract.
set -euo pipefail

REPO_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
LOCK="$REPO_ROOT/tools/ast-grep.lock"
GRAMMAR_LOCK="$REPO_ROOT/tools/downstream/tree-sitter.lock"
ARTIFACT_DIR="$REPO_ROOT/.ast-grep"
CACHE_DIR="$ARTIFACT_DIR/cache"
GRAMMAR_ARCHIVE="$CACHE_DIR/tree-sitter-hew.tar.gz"
GRAMMAR_DIR="$CACHE_DIR/tree-sitter-hew"
TREE_SITTER_ROOT="$ARTIFACT_DIR/tree-sitter-tool"
OUT="$ARTIFACT_DIR/hew-lang.so"
BOOTSTRAP=0

usage() { echo "usage: $0 [--bootstrap]" >&2; }
if [[ "${1:-}" == "--bootstrap" ]]; then
    BOOTSTRAP=1
    shift
fi
[[ $# -eq 0 ]] || {
    usage
    exit 2
}
# shellcheck disable=SC1090
source "$LOCK"

grammar_lock_value() {
    sed -n "s/^$1 = \"\([^\"]*\)\"$/\1/p" "$GRAMMAR_LOCK"
}
TREE_SITTER_HEW_REV="$(grammar_lock_value commit)"
TREE_SITTER_HEW_REPOSITORY="$(grammar_lock_value repository)"
TREE_SITTER_HEW_ARCHIVE_SHA256="$(grammar_lock_value archive_sha256)"
[[ "$TREE_SITTER_HEW_REV" =~ ^[0-9a-f]{40}$ ]] &&
    [[ "$TREE_SITTER_HEW_ARCHIVE_SHA256" =~ ^[0-9a-f]{64}$ ]] &&
    [[ "$TREE_SITTER_HEW_REPOSITORY" == "https://github.com/hew-lang/tree-sitter-hew" ]] || {
    echo "error: invalid pinned Hew grammar contract in $GRAMMAR_LOCK" >&2
    exit 1
}

# The npm CLI is a Node launcher for an adjacent native executable. Copying
# that launcher to bin/tree-sitter makes its child path refer to itself.
# Resolve the installation before even the version probe can start a process.
select_tree_sitter() {
    TREE_SITTER="$TREE_SITTER_ROOT/bin/tree-sitter"
    [[ -x "$TREE_SITTER" ]] || return 0
    local interpreter companion
    if [[ "$(head -c 2 "$TREE_SITTER")" == '#!' ]]; then
        IFS= read -r interpreter <"$TREE_SITTER"
        if [[ "$interpreter" =~ (^|[[:space:]/])node([[:space:]]|$) ]]; then
            companion=$(python3 -c 'from pathlib import Path; import sys; print(Path(sys.argv[1]).resolve().with_name("tree-sitter"))' "$TREE_SITTER")
            if [[ ! -f "$companion" || ! -x "$companion" || "$companion" -ef "$TREE_SITTER" || "$(head -c 2 "$companion")" == '#!' ]]; then
                echo "error: tree-sitter's npm launcher requires its adjacent native binary; use the complete npm installation or bootstrap a fresh pinned CLI" >&2
                return 1
            fi
            TREE_SITTER="$companion"
        fi
    fi
}
select_tree_sitter

if [[ "$BOOTSTRAP" == 1 ]] && {
    [[ ! -x "$TREE_SITTER" ]] ||
        [[ "$("$TREE_SITTER" --version)" != "tree-sitter $TREE_SITTER_CLI_VERSION" ]]
}; then
    command -v cargo >/dev/null || {
        echo "error: cargo is required to install pinned tree-sitter-cli" >&2
        exit 1
    }
    # Some macOS strip versions misalign LINKEDIT in QuickJS proc macros.
    # Keep compiler-loaded helpers unstripped; the installed tool still uses
    # its normal release profile.
    CARGO_PROFILE_RELEASE_BUILD_OVERRIDE_STRIP=none \
        cargo install "$TREE_SITTER_CLI_CARGO_PACKAGE" \
        --version "$TREE_SITTER_CLI_VERSION" --locked --root "$TREE_SITTER_ROOT"
    select_tree_sitter
fi
[[ -x "$TREE_SITTER" ]] || {
    echo "error: pinned tree-sitter $TREE_SITTER_CLI_VERSION is absent; run '$0 --bootstrap' once (network required)." >&2
    exit 1
}
[[ "$("$TREE_SITTER" --version)" == "tree-sitter $TREE_SITTER_CLI_VERSION" ]] || {
    echo "error: pinned tree-sitter version mismatch; remove .ast-grep/tree-sitter-tool and bootstrap again" >&2
    exit 1
}

sha256_file() {
    local backend="${HEW_AST_GREP_SHA256_BACKEND:-auto}"
    if [[ "$backend" == "auto" ]]; then
        if command -v sha256sum >/dev/null 2>&1; then
            backend=sha256sum
        elif command -v shasum >/dev/null 2>&1; then
            backend=shasum
        else
            echo "error: sha256sum or shasum is required to verify the grammar archive" >&2
            return 1
        fi
    fi
    case "$backend" in
    sha256sum)
        command -v sha256sum >/dev/null 2>&1 || {
            echo "error: requested sha256sum backend is unavailable" >&2
            return 1
        }
        sha256sum "$1" | awk '{print $1}'
        ;;
    shasum)
        command -v shasum >/dev/null 2>&1 || {
            echo "error: requested shasum backend is unavailable" >&2
            return 1
        }
        shasum -a 256 "$1" | awk '{print $1}'
        ;;
    *)
        echo "error: unsupported SHA-256 backend: $backend" >&2
        return 1
        ;;
    esac
}

need() {
    [[ -f "$GRAMMAR_ARCHIVE" ]] || return 1
    [[ "$(sha256_file "$GRAMMAR_ARCHIVE")" == "$TREE_SITTER_HEW_ARCHIVE_SHA256" ]] || {
        echo "error: cached grammar archive checksum does not match tools/downstream/tree-sitter.lock" >&2
        return 1
    }
    [[ "$(tar -tzf "$GRAMMAR_ARCHIVE" | sed -n '1p')" == "tree-sitter-hew-$TREE_SITTER_HEW_REV/" ]] || {
        echo "error: cached grammar archive revision does not match tools/downstream/tree-sitter.lock" >&2
        return 1
    }
}

if ! need; then
    if [[ "$BOOTSTRAP" != 1 ]]; then
        echo "error: pinned grammar source is absent; run '$0 --bootstrap' once (network required)." >&2
        exit 1
    fi
    mkdir -p "$CACHE_DIR"
    tmp="$GRAMMAR_ARCHIVE.tmp"
    curl --fail --location --silent --show-error \
        "$TREE_SITTER_HEW_REPOSITORY/archive/$TREE_SITTER_HEW_REV.tar.gz" -o "$tmp"
    actual="$(sha256_file "$tmp")"
    [[ "$actual" == "$TREE_SITTER_HEW_ARCHIVE_SHA256" ]] || {
        rm -f "$tmp"
        echo "error: grammar archive checksum mismatch: expected $TREE_SITTER_HEW_ARCHIVE_SHA256, got $actual" >&2
        exit 1
    }
    mv "$tmp" "$GRAMMAR_ARCHIVE"
fi

# Idempotence: skip the extract/patch/regenerate/compile cycle when a stamp
# matching the pinned lock proves the checked-out grammar is already built
# for this exact contract. The archive checksum above still runs on every
# call, so a corrupted or stale cache is never silently trusted — only the
# expensive native rebuild is skipped, which is what makes repeated
# invocations (make lint, the bootstrap self-tests, CI) cheap instead of
# re-running a native build every time.
if [[ -f "$OUT" ]] && [[ -f "$ARTIFACT_DIR/hew-lang.stamp" ]] &&
    [[ "$(cat "$ARTIFACT_DIR/hew-lang.stamp")" == "$(printf '%s\n%s\n%s' "$TREE_SITTER_HEW_REV" "$TREE_SITTER_HEW_ARCHIVE_SHA256" "$TREE_SITTER_HEW_LANGUAGE_ABI")" ]]; then
    echo "pinned Hew grammar already built: $OUT"
    exit 0
fi

rm -rf "$GRAMMAR_DIR"
mkdir -p "$GRAMMAR_DIR"
tar -xzf "$GRAMMAR_ARCHIVE" --strip-components=1 -C "$GRAMMAR_DIR"
# Regenerate with the separately pinned tree-sitter CLI rather than trusting
# upstream's committed parser.c; that keeps the compiled dialect reproducible
# and auditable from grammar.js instead of an opaque pre-generated artefact.
(cd "$GRAMMAR_DIR" && "$TREE_SITTER" generate)
grep -q "#define LANGUAGE_VERSION $TREE_SITTER_HEW_LANGUAGE_ABI" "$GRAMMAR_DIR/src/parser.c" || {
    echo "error: pinned grammar ABI does not match tools/ast-grep.lock" >&2
    exit 1
}
mkdir -p "$ARTIFACT_DIR"
case "$(uname -s)" in
Darwin) cc -dynamiclib -fPIC "$GRAMMAR_DIR/src/parser.c" -o "$OUT" ;;
Linux | FreeBSD) cc -shared -fPIC "$GRAMMAR_DIR/src/parser.c" -o "$OUT" ;;
*)
    echo "error: unsupported platform for custom ast-grep grammar: $(uname -s)" >&2
    exit 1
    ;;
esac
printf '%s\n%s\n%s\n' "$TREE_SITTER_HEW_REV" "$TREE_SITTER_HEW_ARCHIVE_SHA256" "$TREE_SITTER_HEW_LANGUAGE_ABI" >"$ARTIFACT_DIR/hew-lang.stamp"
echo "built pinned Hew grammar: $OUT"
