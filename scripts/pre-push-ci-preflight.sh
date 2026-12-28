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

# The installed hook runs this copy of the script against whatever branch is
# checked out, and the plan below comes from that branch.
if [ ! -f hew-testutil/src/push_plan.rs ]; then
    say "this branch is older than the pre-push checks; run \`git merge origin/main\` and re-push."
    exit 1
fi

say "commit messages"
python3 scripts/check-commit-msg.py --range "$base..$head"

plan="$(git diff --no-renames --name-only "$base" "$head" |
    cargo run --quiet -p hew-testutil --bin test-plan -- push)"
planned() { printf '%s\n' "$plan" | sed -n "s/^$1=//p"; }

logs="$(mktemp -d)"
pids=()
names=()
trap 'rm -rf "$logs"' EXIT
trap 'kill ${pids[@]+"${pids[@]}"} 2>/dev/null; exit 130' INT TERM

# start NAME COMMAND...: run a check beside the others and keep its output.
start() {
    names+=("$1")
    shift
    say "$*"
    "$@" >"$logs/${#pids[@]}" 2>&1 &
    pids+=("$!")
}

start "formatting (fix with \`cargo fmt --all\`)" cargo fmt --all -- --check
start "shell scripts" make --no-print-directory shell-script-lint
start "GitHub Actions workflows" make --no-print-directory actionlint
clippy="$(planned clippy)"
if [ -n "$clippy" ]; then
    # shellcheck disable=SC2086 # the plan prints separate Cargo arguments
    start "Clippy" cargo clippy --quiet $clippy --no-deps --tests -- -D warnings
fi
# The fuzz crate has its own target directory, so this and Clippy do not wait
# for each other's Cargo lock.
if [ "$(planned fuzz_seeds)" = true ]; then
    start "fuzz seeds (after a wire change, run \`HEW_FUZZ_WRITE_SEEDS=1 make fuzz-seeds-check\` and commit them)" \
        make --no-print-directory fuzz-seeds-check
fi

failed=0
for index in "${!pids[@]}"; do
    if ! wait "${pids[$index]}"; then
        failed=1
        cat "$logs/$index" >&2
        say "FAILED: ${names[$index]}"
    fi
done
[ "$failed" -eq 0 ] || exit 1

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
