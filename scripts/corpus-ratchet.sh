#!/usr/bin/env bash
# corpus-ratchet.sh — every corpus-versus-expected-failures gate, one driver.
#
# A corpus ratchet answers one question: does the set of things that FAIL right
# now exactly equal the set recorded in tests/expected-failures.tsv (the one
# ratchet ledger, read through `cargo xtask ratchet rows`)? A new failure is a
# regression; a listed failure that now passes is a recovery, reported but
# never blocking (D555 amendment) — its row still needs deleting by hand.
#
# Two gates asked that question in two separate scripts:
#
#   hew-suite    make test-hew-ratchet    `hew test tests/hew/`
#   hew-corpus   make hew-check-all       `hew check` over the tracked corpus
#
# They differed in how the corpus is enumerated and run, and in the prose they
# print. The comparison itself — parse the list, diff the two sets, refuse an
# empty corpus, report both directions — was copied four times, so each copy
# was one edit away from drifting from the others. It now exists once, and a
# fifth corpus is a table entry rather than a fifth script.
#
# Each corpus supplies:
#   * a run hook that enumerates its corpus, executes it, and fills ACTUAL_STR
#     with the newline-delimited set of failing entry names;
#   * a summary hook that prints its own counts block (the four differ in
#     labels and column alignment);
#   * the strings the shared verdict prints, plus optional hooks for a
#     per-failure diagnostic, an extra failure class, and a trailing report.
#
# The set comparison uses scripts/lib/line-set.sh rather than a
# `producer | grep -q` pipeline: under `set -o pipefail` grep can exit on an
# early match, deliver SIGPIPE to the producer, and turn a present entry into a
# false absence. Every corpus floors its own selection through
# scripts/lib/corpus-nonempty.sh before anything is compared — an enumeration
# that matched nothing reports no failures, which agrees with any expected list.
#
# WHEN OBSOLETE: per corpus, when its expected-failures list is empty and stays
# empty. Then that corpus's gate runs the underlying command directly and its
# entry here is deleted; the driver goes when the last entry does.
#
# Usage:
#   scripts/corpus-ratchet.sh <corpus> [options]
#   scripts/corpus-ratchet.sh --help
#
# Corpora: hew-suite | hew-corpus
#
# Options (accepted only for the corpora that define them):
#   --expected-failures <path>  Override the corpus's expected-failures file.
#   --hew-bin <path>            Override the hew binary. [hew-corpus]
#   --emit-o0-outcomes <path>   Write the sorted per-test outcome lines for
#                               scripts/o2-differential.sh's --o0-outcomes to
#                               reuse instead of re-running the identical O0
#                               pass. [hew-suite]
#   --junit-output <path>       Where to write the parsed JUnit report.
#                               [hew-suite]
#
# The hew binary otherwise comes from $HEW_BIN, then from Cargo's resolved
# debug output directory.

set -euo pipefail

REPO_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
# shellcheck source=scripts/lib/line-set.sh
# shellcheck disable=SC1091
source "$REPO_ROOT/scripts/lib/line-set.sh"
# shellcheck source=scripts/lib/corpus-nonempty.sh
# shellcheck disable=SC1091
source "$REPO_ROOT/scripts/lib/corpus-nonempty.sh"
# shellcheck source=scripts/lib/cargo-output-dir.sh
# shellcheck disable=SC1091
source "$REPO_ROOT/scripts/lib/cargo-output-dir.sh"
# shellcheck source=scripts/lib/diagnostic-code-set.sh
# shellcheck disable=SC1091
source "$REPO_ROOT/scripts/lib/diagnostic-code-set.sh"

usage() {
    cat <<'EOF'
Usage: scripts/corpus-ratchet.sh <corpus> [options]

Run a corpus and assert it has no failures outside the tracked
expected-failures list. Exits 1 for a regression, infrastructure drift, or
when a scheduled strict run finds a recovered entry still in the ledger.
Ordinary PR runs report recovered entries and exit 0.

Corpora:
  hew-suite    `hew test tests/hew/`               (make test-hew-ratchet)
  hew-corpus   `hew check` over the tracked corpus (make hew-check-all)

Options:
  --expected-failures <path>  Override the corpus's expected-failures file.
  --hew-bin <path>            Override the hew binary.       [hew-corpus]
  --emit-o0-outcomes <path>   Write the O0 outcome set out.  [hew-suite]
  --junit-output <path>       Where to write the report.     [hew-suite]
  --help                      Show this message.
EOF
}

# ── Corpus selection ──────────────────────────────────────────────────────────

CORPUS=""
EXPECTED_FAILURES_FILE=""
HEW_BIN_ARG=""
EMIT_O0_OUTCOMES_FILE=""
JUNIT_OUTPUT_ARG=""

if [[ $# -eq 0 ]]; then
    echo "error: a corpus is required" >&2
    usage >&2
    exit 1
fi

case "$1" in
--help | -h)
    usage
    exit 0
    ;;
hew-suite | hew-corpus)
    CORPUS="$1"
    shift
    ;;
*)
    echo "error: unknown corpus: $1" >&2
    usage >&2
    exit 1
    ;;
esac

# An option that belongs to a different corpus is rejected rather than ignored:
# a silently dropped --expected-failures would ratchet against the production
# list while its caller believed it was using a fixture.
reject_unless_corpus() {
    local option="$1"
    shift
    local corpus
    for corpus in "$@"; do
        [[ "$CORPUS" == "$corpus" ]] && return 0
    done
    echo "error: $option is not a $CORPUS option" >&2
    exit 1
}

require_value() {
    [[ $# -gt 1 ]] || {
        echo "error: $1 requires a path" >&2
        exit 1
    }
}

while [[ $# -gt 0 ]]; do
    case "$1" in
    --expected-failures)
        require_value "$@"
        EXPECTED_FAILURES_FILE="$2"
        shift 2
        ;;
    --hew-bin)
        reject_unless_corpus --hew-bin hew-corpus
        require_value "$@"
        HEW_BIN_ARG="$2"
        shift 2
        ;;
    --emit-o0-outcomes)
        reject_unless_corpus --emit-o0-outcomes hew-suite
        require_value "$@"
        EMIT_O0_OUTCOMES_FILE="$2"
        shift 2
        ;;
    --junit-output)
        reject_unless_corpus --junit-output hew-suite
        require_value "$@"
        JUNIT_OUTPUT_ARG="$2"
        shift 2
        ;;
    --help | -h)
        usage
        exit 0
        ;;
    *)
        echo "error: unknown argument: $1" >&2
        usage >&2
        exit 1
        ;;
    esac
done

# hew-corpus historically defaulted to a literal target/debug/hew rather than
# Cargo's resolved output directory. Both entry points are driven by the
# Makefile with an explicit HEW_BIN, so the resolved default is the correct one
# for every corpus and the literal is not preserved.
HEW_BIN="${HEW_BIN_ARG:-${HEW_BIN:-$(cargo_debug_dir "$REPO_ROOT")/hew}}"

# The platform name the unified ledger (tests/expected-failures.tsv) and
# `cargo xtask ratchet rows` both spell.
ratchet_platform() {
    case "$(uname -s)" in
    Linux) echo linux ;;
    Darwin) echo macos ;;
    FreeBSD) echo freebsd ;;
    MINGW* | MSYS* | CYGWIN*) echo windows ;;
    *)
        echo "error: unsupported ratchet platform: $(uname -s)" >&2
        exit 1
        ;;
    esac
}

run_xtask() {
    local -a xtask_cmd
    if [[ -n "${HEW_XTASK_BIN:-}" && -x "${HEW_XTASK_BIN}" ]]; then
        xtask_cmd=("$HEW_XTASK_BIN")
    else
        xtask_cmd=(cargo run --quiet -p xtask --)
    fi
    (cd "$REPO_ROOT" && "${xtask_cmd[@]}" "$@")
}

# Materialize one suite's rows from the single unified ledger
# (tests/expected-failures.tsv) in the legacy per-line shape this script
# already parses, so read_expected_failures needs no format of its own.
generate_expected_failures_file() {
    local suite="$1" out
    out="$(mktemp)"
    RATCHET_GENERATED_FILES="${RATCHET_GENERATED_FILES:-}${out}"$'\n'
    if [[ -f "$REPO_ROOT/tests/expected-failures.tsv" ]] &&
        ! grep -qE '^[[:space:]]*[^[:space:]#]' "$REPO_ROOT/tests/expected-failures.tsv"; then
        : >"$out"
        printf '%s' "$out"
        return 0
    fi
    run_xtask ratchet rows --suite "$suite" --platform "$(ratchet_platform)" >"$out" || {
        echo "error: cargo xtask ratchet rows --suite $suite failed" >&2
        exit 1
    }
    printf '%s' "$out"
}

require_hew_bin() {
    if [[ ! -f "$HEW_BIN" ]]; then
        echo "error: hew binary not found at $HEW_BIN" >&2
        echo "       Run: cargo build -p hew-cli" >&2
        exit 1
    fi
}

# ── Shared ratchet core ───────────────────────────────────────────────────────

# EXPECTED_STR / ACTUAL_STR are newline-delimited sets of entry names. The
# corpus hooks fill ACTUAL_STR; read_expected_failures fills EXPECTED_STR.
# Hew-suite expected-failure rows pin a semantic compiled-test failure kind.
# Other corpora may additionally pin one stable `E_*` diagnostic code. The path
# remains the ratchet identity; the second field is corpus-specific metadata.
EXPECTED_STR=""
ACTUAL_STR=""
# The complete selected corpus, populated by each runner before outcome
# comparison. An expected row absent here is an inventory/configuration error,
# not evidence that a test recovered.
RATCHET_INVENTORY_STR=""
# Only an observed ordinary PASS may discharge an expected-failure row. An
# ignored test or skipped doc fence remains a hard ledger/inventory defect.
RATCHET_PASSED_STR=""
EXPECTED_DIAGNOSTICS_STR=""
EXPECTED_DIAGNOSTIC_CODE=""
EXPECTED_FAILURE_KINDS_STR=""
EXPECTED_FAILURE_KIND=""

# Parse corpus-specific expected-failure metadata. Hew-suite requires
# `<name> <compile|runtime|timeout|launch>`; the check-only corpora retain
# `<name> [E_DIAGNOSTIC_CODE]`. Reject every unsupported trailing field.
read_expected_failures() {
    local LC_COLLATE=C
    local line entry name metadata trailing last_id=""
    EXPECTED_STR=""
    EXPECTED_DIAGNOSTICS_STR=""
    EXPECTED_FAILURE_KINDS_STR=""
    while IFS= read -r line; do
        entry="${line%%#*}"
        entry="${entry#"${entry%%[![:space:]]*}"}" # ltrim
        entry="${entry%"${entry##*[![:space:]]}"}" # rtrim
        [[ -z "$entry" ]] && continue
        name=""
        metadata=""
        trailing=""
        read -r name metadata trailing <<<"$entry"
        [[ -z "$name" ]] && continue

        if [[ -n "$last_id" && "$name" < "$last_id" ]]; then
            echo "error: $EXPECTED_FAILURES_FILE is not sorted by id: '$name' follows '$last_id'" >&2
            exit 1
        fi
        last_id="$name"

        if line_set_contains "$EXPECTED_STR" "$name"; then
            echo "error: expected-failures file contains duplicate identity: $name" >&2
            exit 1
        fi

        if [[ "$CORPUS" == "hew-suite" ]]; then
            if [[ -z "$metadata" || -n "$trailing" ]]; then
                echo "error: Hew-suite expected-failure entry must be '<identity> <failure-kind>': $entry" >&2
                exit 1
            fi
            case "$metadata" in
            compile | runtime | timeout | launch) ;;
            *)
                echo "error: unsupported Hew-suite failure kind '$metadata' for $name" >&2
                exit 1
                ;;
            esac
            EXPECTED_STR="${EXPECTED_STR}${name}"$'\n'
            EXPECTED_FAILURE_KINDS_STR="${EXPECTED_FAILURE_KINDS_STR}${name}"$'\t'"${metadata}"$'\n'
            continue
        fi

        if [[ -n "$trailing" ]]; then
            echo "error: expected-failure entry has unsupported trailing fields: $entry" >&2
            echo "       Format: <name> [E_DIAGNOSTIC_CODE] # comment" >&2
            exit 1
        fi
        if [[ -n "$metadata" && ! "$metadata" =~ ^E_[A-Z0-9_]+$ ]]; then
            echo "error: invalid expected diagnostic code '$metadata' for $name" >&2
            echo "       Stable diagnostic codes must match E_[A-Z0-9_]+" >&2
            exit 1
        fi
        EXPECTED_STR="${EXPECTED_STR}${name}"$'\n'
        if [[ -n "$metadata" ]]; then
            EXPECTED_DIAGNOSTICS_STR="${EXPECTED_DIAGNOSTICS_STR}${name}"$'\t'"${metadata}"$'\n'
        fi
    done <"$EXPECTED_FAILURES_FILE"
}

# Set EXPECTED_FAILURE_KIND for one Hew-suite identity.
find_expected_failure_kind() {
    local wanted="$1" name kind
    EXPECTED_FAILURE_KIND=""
    while IFS=$'\t' read -r name kind; do
        [[ -z "$name" ]] && continue
        if [[ "$name" == "$wanted" ]]; then
            EXPECTED_FAILURE_KIND="$kind"
            return 0
        fi
    done <<<"$EXPECTED_FAILURE_KINDS_STR"
    return 1
}

# Set EXPECTED_DIAGNOSTIC_CODE and return success when an expected-failure row
# pins a code for the requested identity. A line-based lookup keeps this script
# compatible with the Bash 3 shipped by macOS.
find_expected_diagnostic() {
    local wanted="$1" name code
    EXPECTED_DIAGNOSTIC_CODE=""
    while IFS=$'\t' read -r name code; do
        [[ -z "$name" ]] && continue
        if [[ "$name" == "$wanted" ]]; then
            EXPECTED_DIAGNOSTIC_CODE="$code"
            return 0
        fi
    done <<<"$EXPECTED_DIAGNOSTICS_STR"
    return 1
}

require_expected_failures_file() {
    if [[ ! -e "$EXPECTED_FAILURES_FILE" ]]; then
        echo "error: expected-failures file not found: $EXPECTED_FAILURES_FILE" >&2
        exit 1
    fi
}

# Entries present in the first set and absent from the second.
set_difference() {
    local present="$1"
    local against="$2"
    local entry
    local out=""
    while IFS= read -r entry; do
        [[ -z "$entry" ]] && continue
        if ! line_set_contains "$against" "$entry"; then
            out="${out}${entry}"$'\n'
        fi
    done <<<"$present"
    printf '%s' "$out"
}

set_intersection() {
    local present="$1"
    local against="$2"
    local entry
    local out=""
    while IFS= read -r entry; do
        [[ -z "$entry" ]] && continue
        if line_set_contains "$against" "$entry"; then
            out="${out}${entry}"$'\n'
        fi
    done <<<"$present"
    printf '%s' "$out"
}

count_set() {
    local set="$1"
    [[ -z "$set" ]] && {
        printf '0\n'
        return
    }
    line_set_count "$set"
}

# Verdict strings, set by the corpus before ratchet_verdict runs.
RATCHET_INDENT=""
RATCHET_ALL_PASS_TEXT=""
RATCHET_ALL_PASS_LEADING_BLANK=0
RATCHET_LIST_TRACKED=0
RATCHET_FAIL_LEADING_BLANK=0
RATCHET_FAIL_PREFIX="RATCHET FAIL"
RATCHET_VERDICT_LABEL="Ratchet"
RATCHET_UNEXPECTED_HELP=""
RATCHET_NOWPASS_HELP=""
RATCHET_DIAGNOSTIC_FN=""
RATCHET_EXTRA_FAIL_FN=""
RATCHET_TAIL_FN=""
# A listed `hew check` refusal is valid only through a structured compiler
# diagnostic channel. Set membership must never bless a panic, signal, timeout,
# or harness failure under the same fixture identity.
RATCHET_REFUSAL_DRIFT_STR=""
# Filled by RATCHET_EXTRA_FAIL_FN with the count of its own failure class, so a
# corpus with an extra mutation class to detect beyond pass/fail reports
# it without the shared core knowing what it is.
RATCHET_EXTRA_FAIL_COUNT=0

record_expected_refusal_status() {
    local identity="$1" status="$2" log="$3" diagnostic_codes
    if ! line_set_contains "$EXPECTED_STR" "$identity"; then
        return 0
    fi

    case "$status" in
    1)
        return 0
        ;;
    3 | 4)
        diagnostic_codes="$(diagnostic_code_set "$log")"
        if [[ -n "$diagnostic_codes" ]]; then
            return 0
        fi
        ;;
    esac

    if line_set_contains "$EXPECTED_STR" "$identity"; then
        RATCHET_REFUSAL_DRIFT_STR="${RATCHET_REFUSAL_DRIFT_STR}${identity}"$'\t'"${status}"$'\n'
    fi
    return 1
}

# Compare EXPECTED_STR against ACTUAL_STR and exit with the gate's verdict.
ratchet_verdict() {
    local unexpected_failures recovered missing_expected nonpassing_expected
    local count_actual count_unexpected_fail count_recovered count_missing_expected count_nonpassing_expected count_refusal_drift
    local entry status sorted_actual

    unexpected_failures="$(set_difference "$ACTUAL_STR" "$EXPECTED_STR")"
    recovered="$(set_intersection "$EXPECTED_STR" "$RATCHET_PASSED_STR")"
    missing_expected="$(set_difference "$EXPECTED_STR" "$RATCHET_INVENTORY_STR")"
    nonpassing_expected="$(set_difference "$(set_difference "$EXPECTED_STR" "$ACTUAL_STR")" "$RATCHET_PASSED_STR")"
    nonpassing_expected="$(set_difference "$nonpassing_expected" "$missing_expected")"
    count_actual="$(count_set "$ACTUAL_STR")"
    count_unexpected_fail="$(count_set "$unexpected_failures")"
    count_recovered="$(count_set "$recovered")"
    count_missing_expected="$(count_set "$missing_expected")"
    count_nonpassing_expected="$(count_set "$nonpassing_expected")"
    count_refusal_drift="$(count_set "$RATCHET_REFUSAL_DRIFT_STR")"

    RATCHET_EXTRA_FAIL_COUNT=0
    if [[ -n "$RATCHET_EXTRA_FAIL_FN" ]]; then
        "$RATCHET_EXTRA_FAIL_FN" detect
    fi

    if ((count_unexpected_fail == 0 && count_missing_expected == 0 && \
        count_nonpassing_expected == 0 && \
        count_refusal_drift == 0 && RATCHET_EXTRA_FAIL_COUNT == 0)); then
        if ((count_recovered > 0)); then
            echo "${RATCHET_VERDICT_LABEL}: $count_recovered tracked failure(s) now PASS — ledger cleanup required:"
            while IFS= read -r entry; do
                [[ -z "$entry" ]] && continue
                echo "  NOW-PASSES: $entry"
            done <<<"$recovered"
            echo ""
            printf '%s\n' "$RATCHET_NOWPASS_HELP"
            echo ""
            # D555 amendment: a recovered row is reported for ledger cleanup,
            # never a blocking failure.
            echo "==> ${RATCHET_VERDICT_LABEL}: PASSED (recoveries reported)"
            exit 0
        fi
        if ((count_actual == 0)); then
            ((RATCHET_ALL_PASS_LEADING_BLANK == 1)) && echo ""
            echo "${RATCHET_INDENT}${RATCHET_ALL_PASS_TEXT}"
        else
            echo "${RATCHET_INDENT}Expected failure set matches. Tracked failures: $count_actual"
            if ((RATCHET_LIST_TRACKED == 1)); then
                sorted_actual="$(printf '%s' "$ACTUAL_STR" | sort)"
                while IFS= read -r entry; do
                    [[ -z "$entry" ]] && continue
                    echo "  - $entry"
                done <<<"$sorted_actual"
            fi
        fi
        echo ""
        echo "==> ${RATCHET_VERDICT_LABEL}: PASSED"
        exit 0
    fi

    ((RATCHET_FAIL_LEADING_BLANK == 1)) && echo ""

    if ((count_unexpected_fail > 0)); then
        echo "$RATCHET_FAIL_PREFIX: $count_unexpected_fail UNEXPECTED failure(s) — not in expected list:"
        while IFS= read -r entry; do
            [[ -z "$entry" ]] && continue
            if [[ -n "$RATCHET_DIAGNOSTIC_FN" ]]; then
                "$RATCHET_DIAGNOSTIC_FN" "$entry"
            else
                echo "  UNEXPECTED: $entry"
            fi
        done <<<"$unexpected_failures"
        echo ""
        printf '%s\n' "$RATCHET_UNEXPECTED_HELP"
        echo ""
    fi

    if ((count_missing_expected > 0)); then
        echo "$RATCHET_FAIL_PREFIX: $count_missing_expected expected entry/entries absent from the selected corpus:"
        while IFS= read -r entry; do
            [[ -z "$entry" ]] && continue
            echo "  MISSING-EXPECTED: $entry"
        done <<<"$missing_expected"
        echo ""
        echo "  This is an inventory or fixture-removal error, not a recovered test."
        echo ""
    fi

    if ((count_recovered > 0)); then
        echo "${RATCHET_VERDICT_LABEL}: $count_recovered tracked failure(s) now PASS — ledger cleanup required:"
        while IFS= read -r entry; do
            [[ -z "$entry" ]] && continue
            echo "  NOW-PASSES: $entry"
        done <<<"$recovered"
        echo ""
        printf '%s\n' "$RATCHET_NOWPASS_HELP"
        echo ""
    fi

    if ((count_nonpassing_expected > 0)); then
        echo "$RATCHET_FAIL_PREFIX: $count_nonpassing_expected expected entry/entries did not produce PASS or the pinned failure:"
        while IFS= read -r entry; do
            [[ -z "$entry" ]] && continue
            echo "  NONPASS-EXPECTED: $entry"
        done <<<"$nonpassing_expected"
        echo ""
        echo "  Skipped or otherwise nonterminal entries cannot be treated as recoveries."
        echo ""
    fi

    if ((count_refusal_drift > 0)); then
        echo "$RATCHET_FAIL_PREFIX: $count_refusal_drift expected refusal(s) changed process outcome:"
        while IFS=$'\t' read -r entry status; do
            [[ -z "$entry" ]] && continue
            echo "  OUTCOME DRIFT: $entry (exit $status, expected structured compiler diagnostic)"
        done <<<"$RATCHET_REFUSAL_DRIFT_STR"
        echo ""
        echo "  A listed compiler refusal cannot cover a panic, signal, timeout, or harness failure."
        echo ""
    fi

    if [[ -n "$RATCHET_EXTRA_FAIL_FN" ]] && ((RATCHET_EXTRA_FAIL_COUNT > 0)); then
        "$RATCHET_EXTRA_FAIL_FN" report
    fi

    if [[ -n "$RATCHET_TAIL_FN" ]]; then
        "$RATCHET_TAIL_FN"
    fi

    echo "==> ${RATCHET_VERDICT_LABEL}: FAILED"
    exit 1
}

# ── Corpus: hew-suite ─────────────────────────────────────────────────────────
#
# The full directory runs as one `hew test` transaction so the runner can use
# its cross-file worker pool. Verdicts are not cached: a fixture can import
# arbitrary Hew sources and links the current runtime archive, so a per-file
# key that does not reproduce compiler dependency resolution can reuse stale
# outcomes. The structured report is the artifact and handoff boundary CI needs.

STDERR_FILE=""
HEW_SUITE_FAILURE_KIND_DRIFT=""

run_hew_suite() {
    local tests_dir junit_output hew_junit_py fresh_report invalid_report rc
    local parsed summary_line report_total report_failures report_skipped
    local status identity failure_kind parsed_failed

    tests_dir="${HEW_TESTS_DIR:-$REPO_ROOT/tests/hew}"
    junit_output="${JUNIT_OUTPUT_ARG:-$REPO_ROOT/target/hew-test-reports/hew-suite-ratchet.xml}"
    hew_junit_py="$REPO_ROOT/scripts/lib/hew_junit.py"
    HEW_SUITE_JUNIT_OUTPUT="$junit_output"

    require_hew_bin
    if [[ ! -d "$tests_dir" ]]; then
        echo "error: tests/hew/ directory not found" >&2
        exit 1
    fi
    require_expected_failures_file
    read_expected_failures

    mkdir -p "$(dirname "$junit_output")"
    STDERR_FILE="$(mktemp "${TMPDIR:-/tmp}/hew-suite-ratchet-stderr.XXXXXX")"
    fresh_report="${junit_output}.new.$$"
    trap 'rm -f "$STDERR_FILE" "${fresh_report:-}"' EXIT
    rc=0
    env HEW_OPT_LEVEL=0 "$HEW_BIN" test "$tests_dir" --format junit --allow-empty \
        >"$fresh_report" 2>"$STDERR_FILE" || rc=$?

    # Parsing owns both XML validity and the runner-status contract. In
    # particular, status 1 with failed testcase elements is a complete run,
    # not an invalid report; the ratchet below decides whether those failures
    # are expected. Publish only a coherent report, atomically.
    parsed=""
    if ! parsed="$("${PYTHON:-python3}" "$hew_junit_py" --runner-exit "$rc" "$fresh_report")"; then
        echo "error: hew test did not produce a coherent JUnit result for $tests_dir" >&2
        if [[ -s "$fresh_report" ]]; then
            invalid_report="${junit_output}.invalid.$$"
            mv "$fresh_report" "$invalid_report"
            echo "error: preserved runner output at $invalid_report" >&2
        fi
        echo "==> stderr from the run:" >&2
        cat "$STDERR_FILE" >&2
        exit 1
    fi
    mv "$fresh_report" "$junit_output"

    summary_line="$(printf '%s\n' "$parsed" | grep '^__SUMMARY__' || true)"
    if [[ -z "$summary_line" ]]; then
        echo "error: hew_junit.py produced no __SUMMARY__ line; refusing to ratchet" >&2
        exit 1
    fi
    IFS=$'\t' read -r _ report_total report_failures report_skipped <<<"$summary_line"
    : "$report_skipped"

    # Emit the full per-test outcome set for the O2-differential gate to reuse
    # as its O0 baseline, reconstructed in the
    # "test <path>::<name> ... ok|ignored|FAILED[<tab><failure-kind>]" form
    # consumed by the differential gate. Written before the ratchet verdict is
    # known — the outcome set is valid either way.
    if [[ -n "$EMIT_O0_OUTCOMES_FILE" ]]; then
        printf '%s\n' "$parsed" |
            awk -F'\t' '$1 != "__SUMMARY__" {
                line = "test " $2 " ... " $1
                if ($3 != "") line = line "\t" $3
                print line
            }' |
            sort >"$EMIT_O0_OUTCOMES_FILE"
    fi

    # Floor the size of the run itself. A run that executed no tests reports an
    # empty failing set, which agrees with an empty expected list.
    if ! corpus_nonempty_assert "hew-suite-tests" "$report_total"; then
        cat "$STDERR_FILE" >&2
        exit 1
    fi

    while IFS=$'\t' read -r status identity failure_kind; do
        [[ -n "$identity" ]] || continue
        RATCHET_INVENTORY_STR="${RATCHET_INVENTORY_STR}${identity}"$'\n'
        [[ "$status" == "ok" ]] && RATCHET_PASSED_STR="${RATCHET_PASSED_STR}${identity}"$'\n'
        [[ "$status" == "FAILED" ]] || continue
        ACTUAL_STR="${ACTUAL_STR}${identity}"$'\n'
        if line_set_contains "$EXPECTED_STR" "$identity"; then
            if ! find_expected_failure_kind "$identity"; then
                echo "error: expected Hew-suite failure has no semantic kind: $identity" >&2
                exit 1
            fi
            if [[ "$failure_kind" != "$EXPECTED_FAILURE_KIND" ]]; then
                HEW_SUITE_FAILURE_KIND_DRIFT="${HEW_SUITE_FAILURE_KIND_DRIFT}${identity}"$'\t'"${EXPECTED_FAILURE_KIND}"$'\t'"${failure_kind}"$'\n'
            fi
        fi
    done <<<"$(printf '%s\n' "$parsed" | grep -v '^__SUMMARY__')"

    parsed_failed="$(count_set "$ACTUAL_STR")"
    if [[ "$parsed_failed" -ne "$report_failures" ]]; then
        echo "error: parsed $parsed_failed FAILED test(s) but report summary reports $report_failures failed; refusing to ratchet" >&2
        exit 1
    fi

    # The ratchet's verdict is this script's exit status, but CI publishes the
    # report through a parser that fails on any <failure>. Republish a recorded
    # failure as skipped so the check agrees with the ratchet; an unrecorded
    # one stays a failure and still turns the published report red.
    printf '%s' "$EXPECTED_STR" |
        "${PYTHON:-python3}" "$hew_junit_py" --ledger-skip "$junit_output" >/dev/null

    echo "==> Hew suite ratchet"
    echo "Expected failures: $(count_set "$EXPECTED_STR")"
    echo "Actual failures:   $(count_set "$ACTUAL_STR")"
    echo ""
}

# Reached through RATCHET_EXTRA_FAIL_FN; shellcheck cannot see an indirect call.
# shellcheck disable=SC2317,SC2329
hew_suite_extra_failures() {
    local identity expected_kind actual_kind

    case "$1" in
    detect)
        RATCHET_EXTRA_FAIL_COUNT="$(count_set "$HEW_SUITE_FAILURE_KIND_DRIFT")"
        ;;
    report)
        echo "$RATCHET_FAIL_PREFIX: $RATCHET_EXTRA_FAIL_COUNT expected failure(s) changed semantic kind:"
        while IFS=$'\t' read -r identity expected_kind actual_kind; do
            [[ -z "$identity" ]] && continue
            echo "  FAILURE KIND DRIFT: $identity (expected=$expected_kind actual=$actual_kind)"
        done <<<"$HEW_SUITE_FAILURE_KIND_DRIFT"
        echo ""
        echo "  A ledgered failure cannot cover a different compile, runtime, timeout, or launch failure."
        echo ""
        ;;
    esac
}

# Reached through RATCHET_TAIL_FN; shellcheck cannot see an indirect call.
# shellcheck disable=SC2317,SC2329
hew_suite_tail() {
    # Print the run's stderr (build/FFI errors, warnings) and point at the full
    # JUnit report — release and FreeBSD CI upload this file into the checks
    # UI, so failure detail is one click away there too.
    echo "==> stderr from the run:"
    cat "$STDERR_FILE"
    echo ""
    echo "==> Full JUnit report: $HEW_SUITE_JUNIT_OUTPUT"
    echo ""
}

# ── Corpus: hew-corpus ────────────────────────────────────────────────────────
#
# The repo-wide sweep is the migrate-forward safety net: it catches the class
# of bug where a breaking API change lands in the compiler while fixture files
# under crates, tests/ or examples/ keep the old call site, each a latent
# undefined-symbol or type error invisible to every narrower gate.

# Return true for intentional rejects or sources owned by another execution gate.
#
# Two conventions cover all known reject fixtures in the repo:
#   1. Path contains /reject/ — files inside reject/ subdirectories, used by
#      core-acceptance and test-pkg-import. Multi-file reject
#      cases include helper .hew files in the same directory that pass
#      `hew check` individually; they are still part of the reject fixture.
#   2. The basename contains "reject" — single-file reject tests use several
#      naming conventions (*_reject.hew, *_rejected.hew, reject_*.hew,
#      lsp_reject_*.hew, *_reject_reversed.hew). Matching on the basename
#      substring captures all variants without false positives.
is_separately_gated_or_reject_fixture() {
    local path="$1"
    local base
    base="${path##*/}"
    if [[ "${HEW_CORPUS_SKIP_STDLIB:-0}" == 1 && "$path" == std/* ]]; then
        # The composed CI gate runs stdlib-user-build-clean independently,
        # including a stricter source check of every stdlib module.
        return 0
    fi
    case "$path" in
    *"/reject/"*)
        return 0
        ;;
    examples/multifile/02_geometry/geo/area.hew | examples/multifile/02_geometry/geo/distance.hew)
        # These peer files share Point and abs_int through the geo directory
        # module. Checking main.hew below loads and checks all three together.
        return 0
        ;;
    hew-parser/tests/fmt_roundtrip_corpus/assoc_types/dyn_assoc_bindings.hew | hew-parser/tests/fmt_roundtrip_corpus/assoc_types/generic_projection_where.hew)
        # Parser/formatter fixtures exercise syntax without defining all of
        # their nominal types. The formatter fidelity gate owns these inputs.
        return 0
        ;;
    hew-cli/tests/fixtures/main_entry_exit/non_error.hew)
        # main_entry_exit.rs asserts the entry-bound diagnostic on this source.
        return 0
        ;;
    examples/distributed/closed_worker/retire/*)
        # The retirement launcher installs these templates into three separate
        # packages and generates each client's view and operations modules.
        # closed_worker.rs compiles and executes those assembled packages.
        return 0
        ;;
    hew-cli/tests/fixtures/distributed/qualified/client.hew | hew-cli/tests/fixtures/distributed/qualified/server.hew)
        # The two-process test emits the qualified view and relocates the left
        # provider module before compiling these package templates.
        return 0
        ;;
    hew-cli/tests/fixtures/newcomer_diagnostics/*)
        # newcomer_diagnostics_e2e.rs snapshots the diagnostics each of these
        # deliberately wrong programs reports.
        return 0
        ;;
    hew-compile/tests/fixtures/determinism_*.hew)
        # diagnostic_determinism.rs checks that these deliberately diagnosed
        # sources report identically on every check.
        return 0
        ;;
    hew-sandbox-vm/fixtures/09-compile-type-error/main.hew | hew-sandbox-vm/fixtures/29-mixed-scalar-compare-rejected/main.hew)
        # The VM fixture manifest expects a compile error for each source.
        return 0
        ;;
    tests/pkg-import/pkgs/assocreqimplbad/assocreqimplbad.hew | tests/pkg-import/pkgs/qmachbad/qmachbad.hew | tests/pkg-import/pkgs/sinkres/sinkres.hew | tests/pkg-import/published_bare_two_optin_ambiguous.hew | tests/pkg-import/sameleaf_named_*_ambiguous.hew)
        # The package gate imports these negative modules or files in their
        # package context and checks the intended diagnostic. Other package
        # fixtures remain in this positive compilation sweep.
        return 0
        ;;
    tests/core-acceptance/fixtures/*)
        # Manifests exercise these multi-file programs and support modules in
        # their owning context, including deliberate diagnostic cases.
        return 0
        ;;
    tests/core-acceptance/cases/*/*)
        # Subdirectories under cases/ hold multi-file programs and support
        # modules exercised by owning case manifests in cases/, including
        # deliberate diagnostic cases.
        return 0
        ;;
    tests/core-acceptance/cases/*)
        # The sibling manifest owns check/compile/run expectations, including
        # deliberate diagnostics. Rechecking it here duplicates that oracle.
        if [[ -f "$REPO_ROOT/${path%.hew}.toml" ]]; then
            return 0
        fi
        ;;
    tests/hew/*)
        # Files that contribute actual test cases are compiled and run through
        # `make test-hew-ratchet`, with exact per-test expected failures. Keep
        # support modules and standalone programs in this sweep: discovery may
        # parse them, but it does not independently type-check a file with no
        # `#[test]` case.
        if grep -qF '#[test]' "$REPO_ROOT/$path"; then
            return 0
        fi
        ;;
    esac
    case "$base" in
    *"reject"*)
        return 0
        ;;
    esac
    return 1
}

HEW_CORPUS_DIAGNOSTIC_DRIFT=""
HEW_CORPUS_DIAGNOSTIC_DRIFT_COUNT=0

default_corpus_jobs() {
    local cpus=""
    if command -v nproc >/dev/null 2>&1; then
        cpus="$(nproc 2>/dev/null || true)"
    fi
    if [[ -z "$cpus" ]] && command -v getconf >/dev/null 2>&1; then
        cpus="$(getconf _NPROCESSORS_ONLN 2>/dev/null || true)"
    fi
    if [[ -z "$cpus" ]] && command -v sysctl >/dev/null 2>&1; then
        cpus="$(sysctl -n hw.ncpu 2>/dev/null || true)"
    fi
    if [[ ! "$cpus" =~ ^[1-9][0-9]*$ ]]; then
        cpus=4
    fi
    ((cpus > 16)) && cpus=16
    printf '%s\n' "$cpus"
}

# Generate the same modules as the worker launcher and the live build,
# once before the parallel checks. Only wire emit needs a physical copy of
# the node source beside its WIT records. The sweep checks the tracked files.
prepare_corpus_sources() {
    local path generated="$HEW_CORPUS_RESULTS_DIR/generated"
    for path in "$@"; do
        case "$path" in
        examples/distributed/closed_worker/next.hew)
            "$HEW_BIN" wire emit "$REPO_ROOT/examples/distributed/closed_worker/upgraded.hew" \
                --actor Engine >"$HEW_CORPUS_RESULTS_DIR/contract.hew"
            ;;
        hew-live/*)
            if [[ ! -d "$generated" ]]; then
                run_xtask live-sources "$generated"
                cp "$REPO_ROOT/hew-live/src/component/network/node.hew" "$generated/node.hew"
                "$HEW_BIN" wire emit "$generated/node.hew" --actor Processor >"$generated/processor.hew"
                "$HEW_BIN" wire emit "$generated/node.hew" --actor Control >"$generated/control.hew"
            fi
            ;;
        esac
    done
}

check_corpus_source() {
    local source="$REPO_ROOT/$1" dir="${REPO_ROOT}/${1%/*}" generated="$HEW_CORPUS_RESULTS_DIR/generated"
    local -a args=()
    case "$1" in
    tests/pkg-import/*)
        args=(--pkg-path "$REPO_ROOT/tests/pkg-import/pkgs")
        ;;
    tests/host/copy_component.hew)
        args=(--pkg-path "$REPO_ROOT/tests/core-acceptance/fixtures/construction-capabilities")
        ;;
    examples/distributed/closed_worker/next.hew)
        args=(--source-overlay "$dir/contract.hew=$HEW_CORPUS_RESULTS_DIR/contract.hew")
        ;;
    hew-live/examples/processor/*)
        args=(--source-overlay "$dir/processor.hew=$generated/processor.hew"
            --source-overlay "$dir/control.hew=$generated/control.hew")
        ;;
    hew-live/src/component/network/node.hew)
        args=(--source-overlay "$dir/network_records.hew=$generated/network_records.hew")
        ;;
    hew-live/examples/telemetry.hew)
        args=(--source-overlay "$dir/telemetry_services.hew=$generated/telemetry_services.hew")
        ;;
    hew-live/examples/live_router.hew | hew-live/examples/labels/*_router.hew | hew-live/tests/fixtures/*router.hew | hew-live/tests/fixtures/interrupt.hew)
        args=(--source-overlay "$dir/router_services.hew=$generated/router_services.hew")
        if [[ "$1" == hew-live/tests/fixtures/interrupt.hew ]]; then
            local labels="$REPO_ROOT/hew-live/examples/labels"
            args+=(--source-overlay "$dir/function_router.hew=$labels/function_router.hew"
                --source-overlay "$dir/function.hew=$labels/function.hew")
        fi
        ;;
    esac
    "$HEW_BIN" check "${args[@]}" "$source"
}

run_hew_corpus() {
    local swept=() excluded=0 total f index worker pid jobs
    local check_log status expected_code actual_codes
    local pids=() worker_failed=0

    require_hew_bin
    require_expected_failures_file
    read_expected_failures
    HEW_CORPUS_DIAGNOSTIC_DRIFT=""
    if [[ "${HEW_CORPUS_SKIP_STDLIB:-0}" == 1 ]]; then
        # Match the source-check context of stdlib-user-build-clean.
        export HEW_STD="$REPO_ROOT/std"
    fi

    # Enumerate the corpus first so the floor can reject an empty or shrunken
    # sweep before spending minutes type-checking it.
    while IFS= read -r f; do
        if is_separately_gated_or_reject_fixture "$f"; then
            excluded=$((excluded + 1))
            continue
        fi
        swept+=("$f")
    done < <(cd "$REPO_ROOT" && git ls-files '*.hew')
    total=${#swept[@]}

    # `git ls-files` run from the wrong tree, or a pattern that stops matching,
    # yields an empty sweep: no files checked, no failures found, expected set
    # trivially satisfied.
    corpus_nonempty_assert "hew-corpus-check-files" "$total" || exit 1

    # Each check is independent. Keep output and exit status per input so the
    # existing ratchet still classifies every result in inventory order.
    jobs="${HEW_CORPUS_JOBS:-$(default_corpus_jobs)}"
    if [[ ! "$jobs" =~ ^[1-9][0-9]*$ ]]; then
        echo "error: HEW_CORPUS_JOBS must be a positive integer" >&2
        exit 1
    fi
    ((jobs > total)) && jobs="$total"
    HEW_CORPUS_RESULTS_DIR="$(mktemp -d "${TMPDIR:-/tmp}/hew-corpus-results.XXXXXX")"
    trap 'rm -rf -- "$HEW_CORPUS_RESULTS_DIR"' EXIT
    prepare_corpus_sources "${swept[@]}"
    for ((worker = 0; worker < jobs; worker++)); do
        (
            for ((index = worker; index < total; index += jobs)); do
                f="${swept[index]}"
                status=0
                check_corpus_source "$f" \
                    >"$HEW_CORPUS_RESULTS_DIR/$index.log" 2>&1 || status=$?
                printf '%s\n' "$status" >"$HEW_CORPUS_RESULTS_DIR/$index.status"
            done
        ) &
        pids+=("$!")
    done
    for pid in "${pids[@]}"; do
        if ! wait "$pid"; then
            worker_failed=1
        fi
    done
    if ((worker_failed)); then
        echo "error: corpus check worker failed" >&2
        exit 1
    fi

    for ((index = 0; index < total; index++)); do
        f="${swept[index]}"
        RATCHET_INVENTORY_STR="${RATCHET_INVENTORY_STR}${f}"$'\n'
        read -r status <"$HEW_CORPUS_RESULTS_DIR/$index.status"
        if [[ ! "$status" =~ ^[0-9]+$ ]]; then
            echo "error: invalid corpus check status for $f: $status" >&2
            exit 1
        fi
        if ((status != 0)); then
            check_log="$(<"$HEW_CORPUS_RESULTS_DIR/$index.log")"
            ACTUAL_STR="${ACTUAL_STR}${f}"$'\n'
            if record_expected_refusal_status "$f" "$status" "$check_log" &&
                line_set_contains "$EXPECTED_STR" "$f"; then
                # Set membership alone is not enough for a known compiler refusal:
                expected_code="<none pinned>"
                if find_expected_diagnostic "$f"; then
                    expected_code="$EXPECTED_DIAGNOSTIC_CODE"
                fi

                # A pinned row must retain its exact unique diagnostic code set
                # after the outcome classifier has accepted its channel.
                if [[ "$expected_code" != "<none pinned>" ]] &&
                    ! diagnostic_log_has_exact_code "$check_log" "$expected_code"; then
                    actual_codes="$(diagnostic_code_set "$check_log" | paste -sd, -)"
                    [[ -n "$actual_codes" ]] || actual_codes="<none>"
                    HEW_CORPUS_DIAGNOSTIC_DRIFT="${HEW_CORPUS_DIAGNOSTIC_DRIFT}${f}"$'\t'"${status}"$'\t'"${expected_code}"$'\t'"${actual_codes}"$'\n'
                fi
            fi
        else
            RATCHET_PASSED_STR="${RATCHET_PASSED_STR}${f}"$'\n'
        fi
    done

    echo "==> Hew corpus compile sweep"
    echo "Files checked:          $total"
    echo "Separately gated/reject skipped: $excluded"
    echo "Expected failures:      $(count_set "$EXPECTED_STR")"
    echo "Actual failures:        $(count_set "$ACTUAL_STR")"
    echo ""
}

# Reached through RATCHET_EXTRA_FAIL_FN; shellcheck cannot see an indirect call.
# shellcheck disable=SC2317,SC2329
hew_corpus_extra_failures() {
    local path status expected actual
    case "$1" in
    detect)
        HEW_CORPUS_DIAGNOSTIC_DRIFT_COUNT="$(count_set "$HEW_CORPUS_DIAGNOSTIC_DRIFT")"
        RATCHET_EXTRA_FAIL_COUNT="$HEW_CORPUS_DIAGNOSTIC_DRIFT_COUNT"
        ;;
    report)
        ((HEW_CORPUS_DIAGNOSTIC_DRIFT_COUNT > 0)) || return 0
        echo "CORPUS FAIL: $HEW_CORPUS_DIAGNOSTIC_DRIFT_COUNT expected failure(s) changed diagnostic class:"
        while IFS=$'\t' read -r path status expected actual; do
            [[ -z "$path" ]] && continue
            echo "  DIAGNOSTIC DRIFT: $path (exit $status, expected $expected, observed $actual)"
        done <<<"$HEW_CORPUS_DIAGNOSTIC_DRIFT"
        echo ""
        echo "  Fix the regression, or update the shared expected-failures row only when the tracked issue's failure class intentionally changes."
        echo ""
        ;;
    esac
}

# Reached through RATCHET_DIAGNOSTIC_FN; shellcheck cannot see an indirect call.
# shellcheck disable=SC2317,SC2329
hew_corpus_diagnostic() {
    echo "  UNEXPECTED: $1"
    # This command is known to fail — it is the failure being reported. `head`
    # under `pipefail` would instead turn a long diagnostic into SIGPIPE (141),
    # preventing the deliberate gate failure and hiding the rest of the compact
    # report. `sed -n` reads the full stream while printing only three lines, so
    # the compiler exits normally.
    check_corpus_source "$1" 2>&1 | sed -n '1,3{s/^/    /;p;}' || true
}

# ── Corpus table ──────────────────────────────────────────────────────────────

case "$CORPUS" in
hew-suite)
    EXPECTED_FAILURES_FILE="${EXPECTED_FAILURES_FILE:-$(generate_expected_failures_file hew-suite)}"
    RATCHET_ALL_PASS_TEXT="All tests passed. Remove the expected-failures file entries when the list is empty."
    RATCHET_LIST_TRACKED=1
    RATCHET_UNEXPECTED_HELP="  To accept these as known failures, add them to:
  $EXPECTED_FAILURES_FILE"
    RATCHET_NOWPASS_HELP="  Delete these lines from:
  $EXPECTED_FAILURES_FILE
  (Do not restore a failing entry to make this green — fix the test.)"
    RATCHET_EXTRA_FAIL_FN=hew_suite_extra_failures
    RATCHET_TAIL_FN=hew_suite_tail
    run_hew_suite
    ;;
hew-corpus)
    EXPECTED_FAILURES_FILE="${EXPECTED_FAILURES_FILE:-$(generate_expected_failures_file corpus)}"
    RATCHET_ALL_PASS_TEXT="All corpus files pass hew check. The expected-failures list is empty."
    RATCHET_LIST_TRACKED=1
    RATCHET_FAIL_PREFIX="CORPUS FAIL"
    RATCHET_VERDICT_LABEL="Corpus sweep"
    RATCHET_DIAGNOSTIC_FN=hew_corpus_diagnostic
    RATCHET_EXTRA_FAIL_FN=hew_corpus_extra_failures
    RATCHET_UNEXPECTED_HELP="  If these are deferred (NYI feature), add them to:
  $EXPECTED_FAILURES_FILE
  with a comment classifying the failure reason."
    RATCHET_NOWPASS_HELP="  Delete these lines from:
  $EXPECTED_FAILURES_FILE
  (Do not restore a failing entry to make this green — fix the file.)"
    run_hew_corpus
    ;;
esac

ratchet_verdict
