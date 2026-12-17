#!/usr/bin/env bash
# Run the pinned ast-grep binary over the repository rules.
set -euo pipefail
REPO_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
LOCK="$REPO_ROOT/tools/ast-grep.lock"
# shellcheck disable=SC1090
source "$LOCK"
TOOL_ROOT="$REPO_ROOT/.ast-grep/tool"
AST_GREP="$TOOL_ROOT/bin/ast-grep"
BOOTSTRAP=0
# --install-only provisions and verifies the pinned toolchain, then stops
# before the scan. CI jobs that merely need the binary present provision
# through this; the scan itself stays owned by `make structural-lint` in the
# lint job, so it runs exactly once per commit instead of once per consumer.
INSTALL_ONLY=0
SELF_TEST=0
while [[ $# -gt 0 ]]; do
    case "$1" in
    --bootstrap)
        BOOTSTRAP=1
        shift
        ;;
    --install-only)
        INSTALL_ONLY=1
        shift
        ;;
    --self-test)
        SELF_TEST=1
        shift
        ;;
    *) break ;;
    esac
done

if [[ "$BOOTSTRAP" == 1 ]]; then
    "$REPO_ROOT/scripts/build-ast-grep-lang.sh" --bootstrap
    if [[ ! -x "$AST_GREP" ]] || [[ "$("$AST_GREP" --version)" != "ast-grep $AST_GREP_VERSION" ]]; then
        command -v cargo >/dev/null || {
            echo "error: cargo is required to install pinned ast-grep" >&2
            exit 1
        }
        cargo install "$AST_GREP_CARGO_PACKAGE" --version "$AST_GREP_VERSION" --locked --root "$TOOL_ROOT"
    fi
else
    "$REPO_ROOT/scripts/build-ast-grep-lang.sh"
fi
[[ -x "$AST_GREP" ]] || {
    echo "error: pinned ast-grep $AST_GREP_VERSION is absent; run '$0 --bootstrap' once (network required)." >&2
    exit 1
}
[[ "$("$AST_GREP" --version)" == "ast-grep $AST_GREP_VERSION" ]] || {
    echo "error: pinned ast-grep version mismatch; remove .ast-grep/tool and bootstrap again" >&2
    exit 1
}
if [[ "$INSTALL_ONLY" == 1 ]]; then
    echo "pinned ast-grep $AST_GREP_VERSION ready: $AST_GREP"
    exit 0
fi
cd "$REPO_ROOT"
if [[ "$SELF_TEST" == 1 ]]; then
    python3 scripts/tests/test_qualified_identity_literal_rule.py "$AST_GREP"
    python3 scripts/tests/test_no_string_keyed_semantic_map_rule.py "$AST_GREP"
    python3 scripts/tests/test_no_name_to_identity_fn_rule.py "$AST_GREP"
    python3 scripts/tests/test_no_leaf_name_join_rule.py "$AST_GREP"
    python3 scripts/tests/test_no_format_symbol_rule.py "$AST_GREP"
    python3 scripts/tests/test_no_builtin_name_literal_decision_rule.py "$AST_GREP"
    python3 scripts/tests/test_supervisor_roster_lock_rule.py "$AST_GREP"
    python3 scripts/tests/test_no_lifecycle_state_drop_suppression_rule.py "$AST_GREP"
    python3 scripts/tests/test_unwinding_c_export_rule.py "$AST_GREP"
    python3 scripts/tests/test_no_libc_allocator_rule.py "$AST_GREP"
    python3 scripts/tests/test_no_direct_env_temp_dir_rule.py "$AST_GREP"
    python3 scripts/tests/test_no_unsynchronized_env_mutation_rule.py "$AST_GREP"
    python3 scripts/tests/test_no_new_copy_predicate_rule.py "$AST_GREP"
    python3 scripts/tests/test_ok_question_in_lowering_rule.py "$AST_GREP"
    python3 scripts/tests/test_ty_var_constructed_post_inference_rule.py "$AST_GREP"
    exit 0
fi
# CI needs every finding and the real severity-derived exit status, but rich
# source previews turn the existing advisory backlog into thousands of log
# lines. Keep one actionable path/severity/message line per finding; developers
# can rerun a specific rule directly when they need its full note and context.
exec "$AST_GREP" scan --report-style short "$@"
