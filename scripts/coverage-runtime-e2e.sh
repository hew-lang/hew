#!/usr/bin/env bash
# Measure runtime (libhew) coverage exercised by compiled-and-run Hew programs.
#
# `make coverage` measures only Rust tests, which never call the runtime's
# `hew_*` C ABI directly: that surface is exercised by compiled Hew programs
# that link libhew.a and run as subprocesses.
#
# HOW it works:
#   1. libhew.a is rebuilt with `-C instrument-coverage`, so its object code
#      carries LLVM counter (`__llvm_prf_*`) and coverage-map (`__llvm_cov*`)
#      sections. rustc bundles the profiler *runtime* only when it links the
#      final artifact — but here clang links the final program, so the runtime
#      is missing and the counters are never written.
#   2. HEW_COVERAGE=1 keeps the coverage sections at link time, and
#      HEW_COVERAGE_PROFILER names the profile writer from the same rustc
#      target library directory as the instrumented runtime. Both are
#      environment variables, so every compile path (`hew build`, `hew test`,
#      `hew tool compile`) links the same way.
#   3. Each corpus compiles and runs its programs with LLVM_PROFILE_FILE set,
#      one raw profile per process (`%p`). Online merging (`%Nm`) is not
#      usable: binaries that link different runtime members can share a
#      signature, and the writer then reports the clash on the program's
#      stderr. Each corpus slice is folded into an indexed profile as soon as
#      it finishes, so raw profiles never accumulate past one slice.
#   4. The report object is the instrumented archive itself, unpacked: its
#      coverage map covers every runtime function, including functions no
#      program linked. Compiled programs are therefore deleted after running.
#      Coverage maps are keyed by function structural hashes that do NOT match
#      the cargo-test binaries, so this report cannot be folded into the
#      cargo-llvm-cov one.
#
# WHAT is captured: every corpus asserts its programs' behaviour, so a covered
# line was reached by a program whose output was checked.
#   examples    top-level self-contained examples/*.hew with a `main`
#               (network/server/service programs that need peers are skipped)
#   hew-suite   `hew test tests/hew/` against its ratchet
#   acceptance  native core acceptance run cases at O0, against the ratchet
#   cli-e2e     the hew-cli end-to-end tests that build and run native
#               programs: node meshes, TCP/QUIC services, work sharing and
#               the other multi-process behaviour no single program reaches
#   observe     the Observe functional harness: programs served by the
#               profiler endpoint, checked through its HTTP API
#
# Usage: scripts/coverage-runtime-e2e.sh [--html] [--corpus NAME]...
#   --corpus limits the run to the named corpora (repeatable). The line floor
#   is enforced only when every corpus runs.
set -euo pipefail

REPO_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
cd "$REPO_ROOT"

# The share of runtime lines the full corpus set must reach. Raise it as
# coverage climbs; a drop below it means a corpus or a subsystem stopped being
# exercised.
RUNTIME_LINE_FLOOR="${RUNTIME_LINE_FLOOR:-68}"
ALL_CORPORA="examples hew-suite acceptance cli-e2e observe"

WANT_HTML=0
CORPORA=""
while [ "$#" -gt 0 ]; do
    case "$1" in
    --html) WANT_HTML=1 ;;
    --corpus)
        shift
        case " $ALL_CORPORA " in
        *" ${1:-} "*) CORPORA="$CORPORA ${1}" ;;
        *)
            echo "error: unknown corpus '${1:-}' (expected one of: $ALL_CORPORA)" >&2
            exit 2
            ;;
        esac
        ;;
    *)
        echo "usage: scripts/coverage-runtime-e2e.sh [--html] [--corpus NAME]..." >&2
        exit 2
        ;;
    esac
    shift
done
FULL_RUN=0
if [ -z "$CORPORA" ]; then
    CORPORA="$ALL_CORPORA"
    FULL_RUN=1
fi
corpus_selected() {
    case " $CORPORA " in
    *" $1 "*) return 0 ;;
    *) return 1 ;;
    esac
}

# Exercise the program-invocation seam under the same shell running this
# harness. In particular, supported macOS hosts use Bash 3.2 and must retain
# both the zero-argument and deterministic command-argument paths.
"${BASH}" scripts/tests/test_coverage_runtime_program.sh
# shellcheck source=scripts/lib/coverage-runtime-program.sh
# shellcheck disable=SC1091
source "$REPO_ROOT/scripts/lib/coverage-runtime-program.sh"
# shellcheck source=scripts/lib/corpus-nonempty.sh
# shellcheck disable=SC1091
source "$REPO_ROOT/scripts/lib/corpus-nonempty.sh"

COV_DIR="${COV_DIR:-coverage-out}"
case "$COV_DIR" in
/*) ;;
*) COV_DIR="$REPO_ROOT/$COV_DIR" ;;
esac
RT_DIR="$COV_DIR/runtime-e2e"
BIN_DIR="$RT_DIR/bins"
PROFRAW_DIR="$RT_DIR/profraw"
PROFILE_DIR="$RT_DIR/profiles"
OBJECT_DIR="$RT_DIR/objects"
LOG_DIR="$RT_DIR/logs"
PROFDATA="$RT_DIR/runtime.profdata"
PER_PROG_TIMEOUT="${PER_PROG_TIMEOUT:-15}"
ACCEPTANCE_PARTITIONS="${ACCEPTANCE_PARTITIONS:-16}"

native_debug_dir="$(scripts/cargo-output-dir.py --native --profile debug)"
if [[ "${native_debug_dir}" != /* ]]; then
    native_debug_dir="${REPO_ROOT}/${native_debug_dir}"
fi
HEW_BIN="${native_debug_dir}/hew"
XTASK_BIN="${native_debug_dir}/dev/xtask"
RUNTIME_ARCHIVE="${native_debug_dir}/libhew_native.a"

# ── Locate version-matched LLVM tools ──────────────────────────────────
# Prefer the rustc-bundled llvm-tools (exact version match to the
# instrument-coverage producer); fall back to versioned/unversioned PATH tools.
# shellcheck source=llvm-version.env
# shellcheck disable=SC1091
source "$REPO_ROOT/llvm-version.env"
RUST_BIN_DIR="$(rustc --print sysroot)/lib/rustlib/$(rustc -vV | sed -n 's/host: //p')/bin"
pick_tool() {
    local name="$1"
    if [ -x "$RUST_BIN_DIR/$name" ]; then
        echo "$RUST_BIN_DIR/$name"
        return
    fi
    for cand in "$name-${LLVM_MAJOR}" "$name"; do
        if command -v "$cand" >/dev/null 2>&1; then
            echo "$cand"
            return
        fi
    done
    echo "error: cannot find $name (rust llvm-tools-preview or PATH)" >&2
    exit 1
}
LLVM_PROFDATA="$(pick_tool llvm-profdata)"
LLVM_COV="$(pick_tool llvm-cov)"
LLVM_AR="$(pick_tool llvm-ar)"
# The Hew backend and rustc can use different LLVM majors. A newer clang
# writer can crash at exit while walking rustc's older counter records.
rust_target_libdir="$(rustc --print target-libdir)"
profilers=("$rust_target_libdir"/libprofiler_builtins-*.rlib)
if [[ ${#profilers[@]} -ne 1 || ! -f "${profilers[0]}" ]]; then
    echo "error: expected one rustc profiler runtime in $rust_target_libdir" >&2
    exit 1
fi

# Discover top-level example programs with a `main`, skipping two classes:
#  - peer/port programs (network/server/service/distributed) — they hang or
#    fail closed waiting for a peer;
#  - long-running demos/UIs (observe/showcase/live/loop/bench) — they run to the
#    per-program timeout, adding wall time without new coverage.
# Each kept program still has a hard timeout, so an unexpected long-runner only
# costs PER_PROG_TIMEOUT. (Plain array append, not `mapfile`: macOS ships
# bash 3.2.)
#
# Enumerated before the builds, so a filter that stops matching fails in a
# second rather than silently narrowing the coverage number after an
# instrumented rebuild.
PROGRAMS=()
if corpus_selected examples; then
    for f in examples/*.hew; do
        b="$(basename "$f" .hew)"
        case "$b" in
        *server* | *service* | *client* | *chat* | *mqtt* | *http* | *quic* | *curl* | *net* | *distributed* | *tcp* | *socket* | *reader* | *broker*) continue ;;
        *observe* | *showcase* | *live* | *loop* | *bench* | *playground* | *orch* | *daemon*) continue ;;
        esac
        if grep -q 'fn main' "$f" 2>/dev/null; then
            PROGRAMS+=("$f")
        fi
    done
    corpus_nonempty_assert "coverage-e2e-programs" "${#PROGRAMS[@]}" || exit 1
fi

rm -rf "$RT_DIR"
mkdir -p "$BIN_DIR" "$PROFRAW_DIR" "$PROFILE_DIR" "$OBJECT_DIR" "$LOG_DIR"

echo "==> Phase 1: build instrumented libhew.a, then the uninstrumented hew CLI and xtask"
# Instrumented build scripts write a profile when they run; keep those out of
# the source tree and the cargo registry.
LLVM_PROFILE_FILE="$PROFRAW_DIR/build-%p.profraw" RUSTFLAGS="-C instrument-coverage" \
    cargo build -p hew-native
rm -f "$PROFRAW_DIR"/build-*.profraw
cargo build -p hew-cli --bin hew
cargo build -p xtask
if corpus_selected cli-e2e; then
    # The prompt keeps values only through the worker installed beside `hew`.
    cargo build -p hew-live --bin hew-live-host
    cargo nextest run -p hew-cli --no-run
fi
if corpus_selected observe; then
    cargo test -p hew-observe --test functional --no-run
fi

# Every compile below links the profile writer; every run writes a raw profile.
export HEW_COVERAGE=1
export HEW_COVERAGE_PROFILER="${profilers[0]}"

# Fold the raw profiles in $PROFRAW_DIR into one indexed profile and delete
# them. A corpus slice that produced nothing is a capture failure.
fold_profiles() {
    local name="$1"
    local raws=()
    local raw
    for raw in "$PROFRAW_DIR"/*.profraw; do
        [ -f "$raw" ] && raws+=("$raw")
    done
    if [ "${#raws[@]}" -eq 0 ]; then
        echo "error: corpus slice $name produced no raw profile" >&2
        exit 1
    fi
    # Tests kill some programs on purpose, and one killed while writing its
    # profile leaves a truncated file. Drop those and fail only when no
    # profile in the slice is readable.
    "$LLVM_PROFDATA" merge -sparse --failure-mode=all "${raws[@]}" \
        -o "$PROFILE_DIR/$name.profdata"
    rm -f "${raws[@]}"
}

if corpus_selected examples; then
    echo "==> Phase 2: compile + run self-contained example programs"
    # Inputs for command-style examples in the otherwise self-contained corpus.
    # Keep these deterministic and local: coverage must not depend on the
    # caller's argv, stdin, network, or filesystem state.
    printf 'alpha\nneedle one\nomega\nneedle two\n' >"$RT_DIR/hew-grep-input.txt"
    printf '%s\n' '{"items":[{"units":2,"unit_cents":1250},{"units":3,"unit_cents":499}]}' >"$RT_DIR/order.json"

    built=0
    ran=0
    BUILD_FAILURES=()
    RUN_FAILURES=()
    for f in "${PROGRAMS[@]}"; do
        stem="$(basename "$f" .hew)"
        bin="$BIN_DIR/$stem.bin"
        build_status=0
        "$HEW_BIN" build "$f" -o "$bin" \
            >"$LOG_DIR/$stem.build.stdout" 2>"$LOG_DIR/$stem.build.stderr" || build_status=$?
        printf '%s\n' "$build_status" >"$LOG_DIR/$stem.build.exit"
        if [ "$build_status" -ne 0 ]; then
            BUILD_FAILURES+=("$f")
            continue
        fi
        built=$((built + 1))
        run_status=0
        coverage_runtime_run_program \
            "$stem" \
            "$PROFRAW_DIR/${stem}-%m-%p.profraw" \
            "$(command -v timeout)" \
            "$PER_PROG_TIMEOUT" \
            "$bin" \
            "$RT_DIR" \
            >"$LOG_DIR/$stem.run.stdout" 2>"$LOG_DIR/$stem.run.stderr" || run_status=$?
        rm -f "$bin"
        printf '%s\n' "$run_status" >"$LOG_DIR/$stem.run.exit"
        expected_status=0
        completion_marker=""
        if [ "$stem" = supervisor_crash_budget ]; then
            # Exhausting a root supervisor's budget leaves an unrecovered fault.
            # Require the final observation too: an earlier assertion panic also
            # exits 1, but does not demonstrate the intended terminal role.
            expected_status=1
            completion_marker="Restart budget exhausted; failed child is unavailable."
        fi
        if [ "$run_status" -eq "$expected_status" ] && {
            [ -z "$completion_marker" ] || grep -Fxq "$completion_marker" "$LOG_DIR/$stem.run.stdout"
        }; then
            ran=$((ran + 1))
        else
            printf 'error: %s exited %s; expected %s\n' "$f" "$run_status" "$expected_status" >&2
            if [ -n "$completion_marker" ]; then
                printf '  required completion: %s\n' "$completion_marker" >&2
            fi
            RUN_FAILURES+=("$f")
        fi
    done
    echo "    programs: enumerated=${#PROGRAMS[@]} built=$built ran=$ran"

    # Coverage is evidence only for programs that actually completed. A raw
    # profile from one successful binary must never mask build failures,
    # crashes, or timeouts elsewhere in the corpus.
    if [ "${#BUILD_FAILURES[@]}" -ne 0 ] || [ "${#RUN_FAILURES[@]}" -ne 0 ]; then
        for f in ${BUILD_FAILURES[@]+"${BUILD_FAILURES[@]}"}; do
            stem="$(basename "$f" .hew)"
            printf 'error: build failed: %s (exit %s)\n' "$f" "$(cat "$LOG_DIR/$stem.build.exit")" >&2
            cat "$LOG_DIR/$stem.build.stdout" "$LOG_DIR/$stem.build.stderr" >&2
        done
        for f in ${RUN_FAILURES[@]+"${RUN_FAILURES[@]}"}; do
            stem="$(basename "$f" .hew)"
            printf 'error: run failed or timed out: %s (exit %s)\n' "$f" "$(cat "$LOG_DIR/$stem.run.exit")" >&2
            cat "$LOG_DIR/$stem.run.stdout" "$LOG_DIR/$stem.run.stderr" >&2
        done
        exit 1
    fi
    if [ "$built" -ne "${#PROGRAMS[@]}" ] || [ "$ran" -ne "$built" ]; then
        echo "error: runtime-coverage execution accounting drifted" >&2
        exit 1
    fi
    fold_profiles examples
fi

if corpus_selected hew-suite; then
    echo "==> Phase 3: run tests/hew against its ratchet"
    LLVM_PROFILE_FILE="$PROFRAW_DIR/hew-suite-%m-%p.profraw" \
        HEW_BIN="$HEW_BIN" scripts/corpus-ratchet.sh hew-suite
    fold_profiles hew-suite
fi

if corpus_selected acceptance; then
    echo "==> Phase 4: run core acceptance cases at O0 in $ACCEPTANCE_PARTITIONS slices"
    # The runtime archive is the same at every optimization level, so O2
    # reaches the runtime through the same calls as O0 and only doubles the
    # time. Slices bound the raw profiles on disk to one slice's worth.
    shard=0
    while [ "$shard" -lt "$ACCEPTANCE_PARTITIONS" ]; do
        LLVM_PROFILE_FILE="$PROFRAW_DIR/acceptance-%m-%p.profraw" \
            "$XTASK_BIN" core-acceptance --suite acceptance --hew-bin "$HEW_BIN" \
            --kind run --opt-level 0 --partition "$shard/$ACCEPTANCE_PARTITIONS"
        fold_profiles "acceptance-$shard"
        shard=$((shard + 1))
    done
fi

if corpus_selected cli-e2e; then
    echo "==> Phase 5: run the native hew-cli end-to-end tests"
    # WASI and wasm runs execute the uninstrumented wasm runtime. A dynamic
    # link has no instrumented runtime to load, the debugger needs ptrace, a
    # static node image keeps every driver once coverage disables section GC,
    # and a coverage link is never stripped, so a plain run keeps the
    # runtime's line tables. `hew generate` clears the environment, so the
    # profile writer drops `default_*.profraw` into the package and trips its
    # input-change check. `hew live` links every generation dynamically, and
    # its generator cases hit the same profile file first.
    LLVM_PROFILE_FILE="$PROFRAW_DIR/cli-e2e-%m-%p.profraw" \
        cargo nextest run -p hew-cli --no-fail-fast -E 'not (
            test(/wasi|wasm/)
            | binary(wasi_run_e2e) | binary(link_dynamic) | binary(eval_prompt)
            | binary(dwarf_debugger_locals_e2e) | binary(debugger_stepping_e2e)
            | binary(debugger_helper_e2e)
            | binary(live_reload)
            | test(=build_args_e2e::static_node_images_only_link_selected_drivers)
            | test(=run_e2e::only_a_debug_run_carries_debug_information)
            | test(=generate_e2e::generation_tracks_package_inputs_and_preserves_checked_output)
        )'
    fold_profiles cli-e2e
fi

if corpus_selected observe; then
    echo "==> Phase 6: run the Observe functional harness"
    # Outside nextest the harness would rebuild libhew.a without
    # instrumentation before its first program; Phase 1 already built it.
    HEW_TEST_NO_BUILD=1 LLVM_PROFILE_FILE="$PROFRAW_DIR/observe-%m-%p.profraw" \
        cargo test -p hew-observe --test functional -- --ignored
    fold_profiles observe
fi

echo "==> Phase 7: merge profiles + report runtime coverage"
"$LLVM_PROFDATA" merge -sparse "$PROFILE_DIR"/*.profdata -o "$PROFDATA"

# Unpack the instrumented archive: its members carry the coverage map of every
# runtime function, linked by some program or not.
(cd "$OBJECT_DIR" && "$LLVM_AR" x "$RUNTIME_ARCHIVE")
OBJECTS=("$OBJECT_DIR"/*.o)
OBJ_ARGS=()
for o in "${OBJECTS[@]:1}"; do OBJ_ARGS+=(-object "$o"); done

# Report only the runtime/stdlib source (drop the compiler crates, deps, std).
# Vendored crates are third-party code, like the registry's.
IGNORE='(/\.cargo/|/rustc/|/usr/|registry|^vendor/|/vendor/|/tests/|tools/hew-cli/|compiler/hew-types/|compiler/hew-hir/|compiler/hew-mir/|compiler/hew-codegen/|compiler/hew-parser/|compiler/hew-lexer/|compiler/hew-compile/|tools/hew-analysis/|tools/hew-lsp/|tools/hew-observe/|hew-wasm|tools/hew-pkg/|dev/xtask/|dev/hew-testutil/|dev/hew-capability-gen/)'

report() {
    "$LLVM_COV" report "${OBJECTS[0]}" "${OBJ_ARGS[@]}" \
        -instr-profile="$1" --ignore-filename-regex="$IGNORE"
}

report "$PROFDATA" >"$RT_DIR/runtime-summary.txt"
cat "$RT_DIR/runtime-summary.txt"

# What each corpus reaches on its own, so a drop can be traced to its corpus.
# llvm-cov's TOTAL row is: regions, functions, lines, branches; each group
# reports total, missed, percent.
{
    echo
    echo "Runtime lines covered by each corpus alone:"
    for corpus in $CORPORA; do
        parts=()
        for profile in "$PROFILE_DIR/$corpus".profdata "$PROFILE_DIR/$corpus"-*.profdata; do
            [ -f "$profile" ] && parts+=("$profile")
        done
        "$LLVM_PROFDATA" merge -sparse "${parts[@]}" -o "$RT_DIR/corpus.profdata"
        report "$RT_DIR/corpus.profdata" |
            awk -v name="$corpus" '$1 == "TOTAL" { printf "  %-12s %s\n", name, $10 }'
    done
    rm -f "$RT_DIR/corpus.profdata"
} | tee -a "$RT_DIR/runtime-summary.txt"

# Pin meaningful runtime reach, not just profiler-file existence. A source or
# corpus change that silently stops exercising a runtime subsystem therefore
# turns this gate red even when every program passes.
COVERED_FUNCTIONS="$(awk '$1 == "TOTAL" { print $5 - $6 }' "$RT_DIR/runtime-summary.txt")"
if [ -z "$COVERED_FUNCTIONS" ]; then
    echo "error: llvm-cov report did not contain a TOTAL row" >&2
    exit 1
fi
corpus_nonempty_assert "runtime-e2e-covered-functions" "$COVERED_FUNCTIONS" || exit 1
LINE_PERCENT="$(awk '$1 == "TOTAL" { sub("%", "", $10); print $10 }' "$RT_DIR/runtime-summary.txt")"
if [ "$FULL_RUN" -eq 1 ] && awk -v got="$LINE_PERCENT" -v floor="$RUNTIME_LINE_FLOOR" \
    'BEGIN { exit !(got < floor) }'; then
    echo "error: runtime line coverage ${LINE_PERCENT}% is below the floor of ${RUNTIME_LINE_FLOOR}%" >&2
    exit 1
fi

if [ "$WANT_HTML" -eq 1 ]; then
    echo "==> Generating HTML runtime report"
    "$LLVM_COV" show "${OBJECTS[0]}" "${OBJ_ARGS[@]}" \
        -instr-profile="$PROFDATA" \
        --ignore-filename-regex="$IGNORE" \
        -format=html -output-dir="$RT_DIR/html"
    echo "==> Open $RT_DIR/html/index.html"
fi

echo "==> Runtime e2e coverage: ${LINE_PERCENT}% of runtime lines; summary in $RT_DIR/runtime-summary.txt"
