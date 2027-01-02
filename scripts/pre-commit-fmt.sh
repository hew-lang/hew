#!/usr/bin/env bash
# Pre-commit: format staged files.
# Called by git-multi-hook via .git/hooks/pre-commit.d/format symlink.
#
# Compatible with Bash 3.2 (macOS default) and Bash 5+ (Linux).

say() { echo "pre-commit: $*" >&2; }

merging="$(git rev-parse --quiet --verify MERGE_HEAD)"

# Collect staged files matching the given glob patterns into a global
# array variable. Usage: staged_files VARNAME '*.rs' '*.toml'
# While merging, files taken unchanged from the other branch are left out:
# formatting them here would put unrelated changes in the merge commit.
# Uses eval to work around Bash 3.2 lacking `local -n` (nameref).
staged_files() {
    local varname=$1
    shift
    local _staged=()
    while IFS= read -r f; do
        [ -n "$f" ] || continue
        if [ -n "$merging" ] && git diff --cached --quiet MERGE_HEAD -- "$f"; then
            continue
        fi
        _staged+=("$f")
    done < <(git diff --cached --name-only --diff-filter=ACM -- "$@")
    # shellcheck disable=SC2294 # eval is intentional — Bash 3.2 compat
    eval "$varname=(\"\${_staged[@]}\")"
}

# Format files and re-stage them. Usage: fmt_and_restage VARNAME cmd args...
fmt_and_restage() {
    local varname=$1
    shift
    # shellcheck disable=SC2294,SC2154 # eval + indirect variable — Bash 3.2 compat
    eval "local _count=\${#${varname}[@]}"
    # shellcheck disable=SC2154 # _count set via eval above
    if ((_count > 0)); then
        if ! command -v "$1" >/dev/null 2>&1; then
            say "$1 is not installed; left $_count staged file(s) unformatted."
            return
        fi
        # shellcheck disable=SC2294 # eval is intentional — Bash 3.2 compat
        eval '"$@" "${'"$varname"'[@]}"' 2>/dev/null
        # shellcheck disable=SC2294 # eval is intentional — Bash 3.2 compat
        eval 'git add "${'"$varname"'[@]}"'
    fi
}

# Rust — cargo fmt formats the whole project; just restage what was staged.
# `make lint-rust` and CI run the authoritative JSON Clippy check.
staged_files rs_files '*.rs'
# shellcheck disable=SC2154 # rs_files set by staged_files via eval
if ((${#rs_files[@]} > 0)); then
    cargo fmt --all --quiet
    git add "${rs_files[@]}"
fi

# C++ / Headers. Each LLVM release formats a little differently.
staged_files cpp_files '*.cpp' '*.h' '*.hpp'
# shellcheck disable=SC2154 # cpp_files set by staged_files via eval
if ((${#cpp_files[@]} > 0)); then
    llvm_major="$(sed -n 's/^LLVM_MAJOR=//p' llvm-version.env)"
    if clang-format --version 2>/dev/null | grep -q "version $llvm_major\."; then
        fmt_and_restage cpp_files clang-format -i
    else
        say "clang-format $llvm_major is not on PATH; left C and C++ files unformatted."
    fi
fi

# TOML
staged_files toml_files '*.toml'
fmt_and_restage toml_files taplo fmt

# Shell
staged_files sh_files '*.sh'
fmt_and_restage sh_files shfmt -i 4 -w

# Markdown, YAML, JSON, JavaScript
staged_files pretty_files '*.yml' '*.yaml' '*.json' '*.md' '*.js' '*.jsx' '*.ts' '*.tsx'
# shellcheck disable=SC2154 # pretty_files set by staged_files via eval
if ((${#pretty_files[@]} > 0)); then
    # Prettier releases format differently, so only the pinned one may write.
    pinned="$(sed -n 's/.*"prettier": "\(.*\)".*/\1/p' web/hew-wasm-host/package.json)"
    prettier=""
    for candidate in web/hew-wasm-host/node_modules/.bin/prettier \
        "$(git rev-parse --git-common-dir)/../web/hew-wasm-host/node_modules/.bin/prettier" \
        prettier; do
        if [ -n "$pinned" ] && [ "$("$candidate" --version 2>/dev/null)" = "$pinned" ]; then
            prettier="$candidate"
            break
        fi
    done
    if [ -n "$prettier" ]; then
        fmt_and_restage pretty_files "$prettier" --write --log-level silent
    else
        say "prettier $pinned is not installed (\`npm --prefix web/hew-wasm-host ci\` installs it);" \
            "left ${#pretty_files[@]} staged file(s) unformatted."
    fi
fi

# Python
staged_files py_files '*.py'
fmt_and_restage py_files ruff format
