#!/usr/bin/env bash
# Pre-push gate: the CI failures a push can rule out in a minute or two.
# Invoked via .git/hooks/pre-push.d/ci-preflight, or as `make pre-push`.
#
# Commits made by a rebase skip the pre-commit hooks, so everything is checked
# here. Compatible with Bash 3.2 (macOS default) and Bash 5+ (Linux).

set -Eeuo pipefail

REPO_ROOT="$(git rev-parse --show-toplevel)"
cd "$REPO_ROOT"

say() { echo "pre-push: $*" >&2; }

# Git writes "<local ref> <local sha> <remote ref> <remote sha>" for each ref;
# a deleted ref has an all-zero local sha.
head=""
refs=0
if [ ! -t 0 ]; then
    while read -r _ local_sha _ _; do
        refs=$((refs + 1))
        case "$local_sha" in
            *[!0]*) head="$local_sha" ;;
        esac
    done
fi
if [ "$refs" -gt 0 ] && [ -z "$head" ]; then
    exit 0
fi
head="${head:-HEAD}"

if ! base="$(git merge-base origin/main "$head" 2>/dev/null)"; then
    say "no origin/main to compare with; run \`git fetch origin main\` and re-push."
    exit 1
fi

say "commit messages"
python3 scripts/check-commit-msg.py --range "$base..$head"

say "cargo fmt --all -- --check"
if ! cargo fmt --all -- --check; then
    say "cargo fmt failed; run \`cargo fmt --all\` and re-push."
    exit 1
fi

say "shell script syntax and style"
make --no-print-directory shell-script-lint

say "GitHub Actions syntax and expressions"
make --no-print-directory actionlint

plan="$(git diff --no-renames --name-only "$base" "$head" |
    cargo run --quiet -p hew-testutil --bin test-plan -- push)"
planned() { printf '%s\n' "$plan" | sed -n "s/^$1=//p"; }

clippy="$(planned clippy)"
if [ -n "$clippy" ]; then
    say "cargo clippy $clippy --tests"
    # shellcheck disable=SC2086 # the plan prints separate Cargo arguments
    cargo clippy --quiet $clippy --no-deps --tests -- -D warnings
fi

if [ "$(planned fuzz_seeds)" = true ]; then
    say "runtime fuzz seeds"
    if ! make fuzz-seeds-check; then
        say "after a wire change, run \`HEW_FUZZ_WRITE_SEEDS=1 make fuzz-seeds-check\` and commit the seeds."
        exit 1
    fi
fi

# CI also checks the pull request's title, which becomes the commit on main.
title=""
if command -v gh >/dev/null 2>&1; then
    title="$(gh api 'repos/{owner}/{repo}/pulls?head={owner}:{branch}&state=open' \
        --jq '.[0].title // empty' 2>/dev/null)" || title=""
fi
if [ -n "$title" ]; then
    python3 scripts/check-commit-msg.py --title "$title"
else
    say "the pull request title must follow COMMIT_STYLE.md too."
fi

consumers="$(planned consumers)"
if [ -n "$consumers" ]; then
    say "other hew-lang repositories use what this changes; run \`make preflight\` in each:"
    printf '%s\n' "$consumers" | sed 's/^/  /' >&2
fi
