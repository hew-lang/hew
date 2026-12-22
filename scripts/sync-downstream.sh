#!/usr/bin/env bash
# sync-downstream.sh — Comprehensive downstream sync for the Hew ecosystem.
#
# Regenerates syntax-data.json from the compiler tables, generates artefacts into dist/,
# then distributes them to all downstream repos.
#
# Usage:
#   ./scripts/sync-downstream.sh           # generate + distribute
#   ./scripts/sync-downstream.sh --check   # dry-run: report drift only
#   ./scripts/sync-downstream.sh --commit  # also git commit each repo
#   ./scripts/sync-downstream.sh --push    # commit + push each repo
#
# Environment variables (override sibling repo locations):
#   HEW_SYNC_PARENT       Parent dir of sibling repos (default: parent of REPO_ROOT)
#   HEW_SYNC_VSCODE_HEW   Path to vscode-hew repo
#   HEW_SYNC_TREE_SITTER   Path to tree-sitter-hew repo
#   HEW_SYNC_VIM_HEW      Path to vim-hew repo
#   HEW_SYNC_APP_ANDROID  Path to hew-app-android repo
#   HEW_SYNC_APP_IOS      Path to hew-app-ios repo

set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "$0")" && pwd)"
REPO_ROOT="$(cd "$SCRIPT_DIR/.." && pwd)"
TOOLS_DIR="$REPO_ROOT/tools/downstream"
DIST_DIR="$REPO_ROOT/dist"

# Downstream repos (sibling directories by convention, overridable)
DOWNSTREAM_PARENT="${HEW_SYNC_PARENT:-$(dirname "$REPO_ROOT")}"
VSCODE_HEW="${HEW_SYNC_VSCODE_HEW:-$DOWNSTREAM_PARENT/vscode-hew}"
TREE_SITTER="${HEW_SYNC_TREE_SITTER:-$DOWNSTREAM_PARENT/tree-sitter-hew}"
VIM_HEW="${HEW_SYNC_VIM_HEW:-$DOWNSTREAM_PARENT/vim-hew}"
APP_ANDROID="${HEW_SYNC_APP_ANDROID:-$DOWNSTREAM_PARENT/hew-app-android}"
APP_IOS="${HEW_SYNC_APP_IOS:-$DOWNSTREAM_PARENT/hew-app-ios}"

COMMIT=false
PUSH=false
CHECK_ONLY=false
for arg in "$@"; do
    case "$arg" in
    --commit) COMMIT=true ;;
    --push)
        COMMIT=true
        PUSH=true
        ;;
    --check) CHECK_ONLY=true ;;
    --help | -h)
        echo "Usage: $0 [--check] [--commit] [--push]"
        echo ""
        echo "  --check   Dry-run: report drift only"
        echo "  --commit  Commit changes in each downstream repo after distribution"
        echo "  --push    Commit and push changes in each downstream repo"
        echo ""
        echo "Environment variables:"
        echo "  HEW_SYNC_PARENT       Parent dir of sibling repos"
        echo "  HEW_SYNC_VSCODE_HEW   Path to vscode-hew repo"
        echo "  HEW_SYNC_TREE_SITTER   Path to tree-sitter-hew repo"
        echo "  HEW_SYNC_VIM_HEW      Path to vim-hew repo"
        echo "  HEW_SYNC_APP_ANDROID  Path to hew-app-android repo"
        echo "  HEW_SYNC_APP_IOS      Path to hew-app-ios repo"
        exit 0
        ;;
    esac
done

RED='\033[0;31m'
GREEN='\033[0;32m'
YELLOW='\033[0;33m'
CYAN='\033[0;36m'
BOLD='\033[1m'
NC='\033[0m'

ok() { echo -e "  ${GREEN}✓${NC} $1"; }
warn() { echo -e "  ${YELLOW}⚠${NC} $1"; }
fail() { echo -e "  ${RED}✗${NC} $1"; }
info() { echo -e "  ${CYAN}→${NC} $1"; }

ERRORS=0
UPDATED=0
DRIFTS=0
SKIPPED=0
STEP=0

next_step() {
    STEP=$((STEP + 1))
    echo ""
    echo -e "${BOLD}${STEP}. $1${NC}"
}

CHECK_ROOT=""
cleanup() {
    if [ -n "$CHECK_ROOT" ] && [ -d "$CHECK_ROOT" ]; then
        rm -rf "$CHECK_ROOT"
    fi
    if [ -n "${APP_SNAPSHOT_ROOT:-}" ] && [ -d "$APP_SNAPSHOT_ROOT" ]; then
        rm -rf "$APP_SNAPSHOT_ROOT"
    fi
}

copy_repo_snapshot() {
    local src=$1 dest=$2
    rm -rf "$dest"
    mkdir -p "$dest"
    if command -v rsync >/dev/null 2>&1; then
        rsync -a --exclude .git "$src"/ "$dest"/
    else
        tar -C "$src" --exclude=.git -cf - . | tar -C "$dest" -xf -
    fi
}

# True when a path has no pending changes in the current repo (cwd) and no
# untracked file sits there either — `git diff --quiet <path>` alone reports
# "no diff" for an untracked path too, which would read a freshly copied
# artefact as already up to date instead of a change needing a commit.
file_unchanged() {
    [ -z "$(git status --porcelain -- "$1" 2>/dev/null)" ]
}

# Commit helper — commits staged files in the given repo directory
try_commit() {
    local repo_dir=$1
    local message=$2
    shift 2
    local files=("$@")

    cd "$repo_dir"
    git add "${files[@]}" 2>/dev/null || true
    if ! git diff --cached --quiet 2>/dev/null; then
        git commit -m "$message" --quiet
        ok "Committed"
        if $PUSH; then
            if git push --quiet 2>/dev/null; then
                ok "Pushed"
            else
                warn "Push failed (manual push needed)"
            fi
        fi
    fi
}

# Compare files between original and regenerated repos (for --check mode)
compare_files() {
    local original=$1 regenerated=$2 label=$3
    shift 3
    local drifted=0

    for file in "$@"; do
        local orig_file="$original/$file"
        local regen_file="$regenerated/$file"

        if [ -e "$orig_file" ] && [ -e "$regen_file" ]; then
            if ! cmp -s "$orig_file" "$regen_file"; then
                warn "$label drift: $file"
                drifted=1
            fi
        elif [ -e "$orig_file" ] || [ -e "$regen_file" ]; then
            warn "$label drift: $file (file presence differs)"
            drifted=1
        fi
    done

    return $drifted
}

if $CHECK_ONLY; then
    CHECK_ROOT="$(mktemp -d "${TMPDIR:-/tmp}/hew-downstream-sync.XXXXXX")"
fi
trap cleanup EXIT

echo ""
echo "╔══════════════════════════════════════════════════════╗"
echo "║  Hew Downstream Sync                                ║"
echo "╚══════════════════════════════════════════════════════╝"
echo ""

if $CHECK_ONLY; then
    info "Mode: check (dry-run, reporting drift only)"
elif $PUSH; then
    info "Mode: commit + push"
elif $COMMIT; then
    info "Mode: commit"
else
    info "Mode: generate + distribute"
fi

# ── Step 1: Regenerate docs/syntax-data.json from the compiler tables ──
next_step "Generating docs/syntax-data.json from the compiler tables..."

cd "$REPO_ROOT"

if $CHECK_ONLY; then
    if cargo run -q -p xtask -- syntax-data --check; then
        ok "docs/syntax-data.json matches the lexer, parser and checker tables"
    else
        fail "Drift detected in docs/syntax-data.json (run make syntax-data)"
        DRIFTS=$((DRIFTS + 1))
    fi
elif cargo run -q -p xtask -- syntax-data --write; then
    if file_unchanged docs/syntax-data.json; then
        ok "docs/syntax-data.json already up to date"
    else
        ok "Regenerated docs/syntax-data.json"
        UPDATED=$((UPDATED + 1))
    fi
else
    fail "syntax-data generation failed!"
    exit 1
fi

# ── Step 2: Generate artefacts into dist/ ─────────────────────────────
next_step "Generating artefacts into dist/..."

mkdir -p "$DIST_DIR"

# 2a. TextMate grammar
if [ -d "$VSCODE_HEW" ] && [ -f "$VSCODE_HEW/syntaxes/hew.tmLanguage.json" ]; then
    info "Generating TextMate grammar..."
    if HEW_VSCODE_HEW="$VSCODE_HEW" node "$TOOLS_DIR/generate-tmgrammar.mjs" 2>&1 | tail -3; then
        ok "dist/hew.tmLanguage.json generated"
    else
        fail "TextMate grammar generation failed!"
        ERRORS=$((ERRORS + 1))
    fi
else
    warn "vscode-hew not found at $VSCODE_HEW (skipping tmLanguage generation)"
    SKIPPED=$((SKIPPED + 1))
fi

# 2b. nano syntax
info "Generating nano syntax..."
if node "$TOOLS_DIR/generate-nano.mjs" 2>&1 | tail -2; then
    ok "dist/hew.nanorc generated"
else
    fail "nano syntax generation failed!"
    ERRORS=$((ERRORS + 1))
fi

# 2c. playground app syntax tables
info "Generating playground app syntax tables..."
if node "$TOOLS_DIR/generate-app-syntax.mjs" 2>&1 | tail -2; then
    ok "dist/HewSyntax.kt and dist/HewSyntax.swift generated"
else
    fail "app syntax table generation failed!"
    ERRORS=$((ERRORS + 1))
fi

# ── Step 3: Distribute to downstream repos ────────────────────────────

# 3a. vscode-hew — copy dist/hew.tmLanguage.json → syntaxes/
next_step "vscode-hew (TextMate grammar)..."
if [ -d "$VSCODE_HEW" ]; then
    if [ -f "$DIST_DIR/hew.tmLanguage.json" ]; then
        if $CHECK_ONLY; then
            info "Comparing dist/hew.tmLanguage.json with vscode-hew/syntaxes/..."
            if cmp -s "$DIST_DIR/hew.tmLanguage.json" "$VSCODE_HEW/syntaxes/hew.tmLanguage.json" 2>/dev/null; then
                ok "Already in sync"
            else
                fail "Drift detected in syntaxes/hew.tmLanguage.json"
                DRIFTS=$((DRIFTS + 1))
            fi
        else
            cp "$DIST_DIR/hew.tmLanguage.json" "$VSCODE_HEW/syntaxes/hew.tmLanguage.json"
            cd "$VSCODE_HEW"
            if file_unchanged syntaxes/hew.tmLanguage.json; then
                ok "Already up to date"
            else
                ok "Updated syntaxes/hew.tmLanguage.json"
                UPDATED=$((UPDATED + 1))
                if $COMMIT; then
                    try_commit "$VSCODE_HEW" "Sync TextMate grammar with compiler syntax data" \
                        syntaxes/hew.tmLanguage.json
                fi
            fi
        fi
    else
        warn "dist/hew.tmLanguage.json not available (skipped)"
        SKIPPED=$((SKIPPED + 1))
    fi
else
    warn "Not found at $VSCODE_HEW (skipped)"
    SKIPPED=$((SKIPPED + 1))
fi

# hew.run and hew.sh use the published @hew-lang/wasm package and hew-studio
# has no hew-wasm dependency, so only vscode-hew consumes dist/hew.tmLanguage.json.

# 3b. tree-sitter-hew — patch grammar.js keyword blocks
next_step "tree-sitter-hew (grammar.js keyword sync)..."
if [ -d "$TREE_SITTER" ] && [ -f "$TREE_SITTER/grammar.js" ]; then
    if $CHECK_ONLY; then
        info "Checking grammar.js for drift..."
        tmp_grammar="$(mktemp "${TMPDIR:-/tmp}/grammar-XXXXXX.js")"
        cp "$TREE_SITTER/grammar.js" "$tmp_grammar"
        if HEW_TREE_SITTER="$TREE_SITTER" node "$TOOLS_DIR/patch-tree-sitter-keywords.mjs" "$tmp_grammar" 2>&1 | tail -3; then
            if cmp -s "$tmp_grammar" "$TREE_SITTER/grammar.js"; then
                ok "Already in sync"
            else
                fail "Drift detected in grammar.js"
                DRIFTS=$((DRIFTS + 1))
            fi
        else
            fail "Patch script failed!"
            ERRORS=$((ERRORS + 1))
        fi
        rm -f "$tmp_grammar"
    else
        info "Patching grammar.js..."
        if HEW_TREE_SITTER="$TREE_SITTER" node "$TOOLS_DIR/patch-tree-sitter-keywords.mjs" 2>&1 | tail -3; then
            cd "$TREE_SITTER"
            if file_unchanged grammar.js; then
                ok "Already up to date"
            else
                ok "Patched grammar.js"
                UPDATED=$((UPDATED + 1))

                info "Running tree-sitter generate..."
                if (cd "$TREE_SITTER" && npx tree-sitter generate 2>&1 | tail -3); then
                    ok "Parser regenerated"
                else
                    warn "tree-sitter generate failed (manual regeneration needed)"
                fi

                if $COMMIT; then
                    try_commit "$TREE_SITTER" "Sync grammar keywords with compiler syntax data" \
                        grammar.js src/
                fi
            fi
        else
            fail "Patch script failed!"
            ERRORS=$((ERRORS + 1))
        fi
    fi
else
    warn "Not found at $TREE_SITTER (skipped)"
    SKIPPED=$((SKIPPED + 1))
fi

# 3c. vim-hew — patch syntax/hew.vim keyword blocks
next_step "vim-hew (hew.vim keyword sync)..."
if [ -d "$VIM_HEW" ] && [ -f "$VIM_HEW/syntax/hew.vim" ]; then
    if $CHECK_ONLY; then
        info "Checking hew.vim for drift..."
        tmp_vim="$(mktemp "${TMPDIR:-/tmp}/hew-XXXXXX.vim")"
        cp "$VIM_HEW/syntax/hew.vim" "$tmp_vim"
        if HEW_VIM_HEW="$VIM_HEW" node "$TOOLS_DIR/patch-vim-syntax.mjs" "$tmp_vim" 2>&1 | tail -3; then
            if cmp -s "$tmp_vim" "$VIM_HEW/syntax/hew.vim"; then
                ok "Already in sync"
            else
                fail "Drift detected in syntax/hew.vim"
                DRIFTS=$((DRIFTS + 1))
            fi
        else
            fail "Patch script failed!"
            ERRORS=$((ERRORS + 1))
        fi
        rm -f "$tmp_vim"
    else
        info "Patching syntax/hew.vim..."
        if HEW_VIM_HEW="$VIM_HEW" node "$TOOLS_DIR/patch-vim-syntax.mjs" 2>&1 | tail -3; then
            cd "$VIM_HEW"
            if file_unchanged syntax/hew.vim; then
                ok "Already up to date"
            else
                ok "Patched syntax/hew.vim"
                UPDATED=$((UPDATED + 1))
                if $COMMIT; then
                    try_commit "$VIM_HEW" "Sync Vim syntax with compiler syntax data" \
                        syntax/hew.vim
                fi
            fi
        else
            fail "Patch script failed!"
            ERRORS=$((ERRORS + 1))
        fi
    fi
else
    warn "Not found at $VIM_HEW (skipped)"
    SKIPPED=$((SKIPPED + 1))
fi

# 3d. editors/ — copy dist/hew.nanorc → editors/nano/hew.nanorc
next_step "editors/nano (nanorc)..."
if [ -f "$DIST_DIR/hew.nanorc" ]; then
    if $CHECK_ONLY; then
        info "Comparing dist/hew.nanorc with editors/nano/hew.nanorc..."
        if cmp -s "$DIST_DIR/hew.nanorc" "$REPO_ROOT/editors/nano/hew.nanorc" 2>/dev/null; then
            ok "Already in sync"
        else
            fail "Drift detected in editors/nano/hew.nanorc"
            DRIFTS=$((DRIFTS + 1))
        fi
    else
        cp "$DIST_DIR/hew.nanorc" "$REPO_ROOT/editors/nano/hew.nanorc"
        cd "$REPO_ROOT"
        if file_unchanged editors/nano/hew.nanorc; then
            ok "Already up to date"
        else
            ok "Updated editors/nano/hew.nanorc"
            UPDATED=$((UPDATED + 1))
        fi
    fi
else
    warn "dist/hew.nanorc not available (skipped)"
    SKIPPED=$((SKIPPED + 1))
fi

# 3e. playground apps — each app's syntax tables follow the Hew version of
# the compiler engine it bundles (compiler_version in its wasm manifest), so
# an app on an older engine is compared with that release's tables, not
# with this tree's. An app on an engine from before the generator existed
# gets its tables with its next engine sync.
TREE_VERSION=$(node -e 'console.log(JSON.parse(require("fs").readFileSync(process.argv[1], "utf8")).version)' "$REPO_ROOT/docs/syntax-data.json")

APP_SNAPSHOT_ROOT="$(mktemp -d "${TMPDIR:-/tmp}/hew-app-syntax.XXXXXX")"

app_tables_for() {
    # Prints the directory holding HewSyntax.{kt,swift} for Hew version $1,
    # or nothing when that release has no app tables.
    local version=$1
    if [ "$version" = "$TREE_VERSION" ]; then
        echo "$DIST_DIR"
        return
    fi
    git -C "$REPO_ROOT" cat-file -e "v$version:tools/downstream/generate-app-syntax.mjs" 2>/dev/null || return 0
    local snapshot="$APP_SNAPSHOT_ROOT/v$version"
    mkdir -p "$snapshot"
    git -C "$REPO_ROOT" archive "v$version" tools/downstream docs/syntax-data.json | tar -x -C "$snapshot"
    node "$snapshot/tools/downstream/generate-app-syntax.mjs" >/dev/null && echo "$snapshot/dist"
}

distribute_app_syntax() {
    local label=$1 app_dir=$2 manifest=$3 generated=$4 target=$5
    next_step "$label (syntax tables)..."
    if [ ! -d "$app_dir" ]; then
        warn "Not found at $app_dir (skipped)"
        SKIPPED=$((SKIPPED + 1))
        return
    fi
    local pinned tables
    pinned=$(node -e 'console.log(JSON.parse(require("fs").readFileSync(process.argv[1], "utf8")).compiler_version)' "$app_dir/$manifest")
    tables=$(app_tables_for "$pinned")
    if [ -z "$tables" ] || [ ! -f "$tables/$generated" ]; then
        warn "Bundles Hew $pinned, which has no generated tables; they arrive with its engine sync (skipped)"
        SKIPPED=$((SKIPPED + 1))
    elif $CHECK_ONLY; then
        if cmp -s "$tables/$generated" "$app_dir/$target"; then
            ok "In sync with Hew $pinned"
        else
            fail "Drift detected in $label $target against Hew $pinned"
            DRIFTS=$((DRIFTS + 1))
        fi
    else
        cp "$tables/$generated" "$app_dir/$target"
        cd "$app_dir"
        if file_unchanged "$target"; then
            ok "Already up to date for Hew $pinned"
        else
            ok "Updated $target for Hew $pinned"
            UPDATED=$((UPDATED + 1))
            if $COMMIT; then
                try_commit "$app_dir" "chore(editor): sync syntax tables with compiler syntax data" \
                    "$target"
            fi
        fi
    fi
}

distribute_app_syntax hew-app-android "$APP_ANDROID" app/src/main/assets/wasm/wasm_manifest.json \
    HewSyntax.kt app/src/main/java/sh/hew/playground/editor/HewSyntax.kt
distribute_app_syntax hew-app-ios "$APP_IOS" HewPlayground/Resources/wasm/wasm_manifest.json \
    HewSyntax.swift HewPlayground/Services/HewSyntax.swift

# ── Summary ───────────────────────────────────────────────────────────
echo ""
echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"

if [ $ERRORS -gt 0 ]; then
    fail "$ERRORS error(s) occurred"
fi

if [ $SKIPPED -gt 0 ]; then
    warn "$SKIPPED target(s) skipped (repo not found or artefact missing)"
fi

if $CHECK_ONLY; then
    if [ $DRIFTS -gt 0 ]; then
        fail "$DRIFTS downstream target(s) drifted from regenerated output"
    else
        ok "All checked downstream targets match regenerated output"
    fi
elif [ $UPDATED -gt 0 ]; then
    ok "$UPDATED target(s) updated"
    if ! $COMMIT; then
        info "Run with --commit to auto-commit changes"
    fi
else
    ok "All downstream targets already in sync"
fi

echo ""

if [ $ERRORS -gt 0 ]; then
    exit 1
elif $CHECK_ONLY && [ $DRIFTS -gt 0 ]; then
    exit 1
fi
