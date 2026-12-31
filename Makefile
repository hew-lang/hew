# ============================================================================
# Hew Developer Makefile
#
# Authority boundary: Cargo owns Rust dependency resolution, fingerprints, and
# crate compilation. This Makefile is the single repository authority for which
# crate artifacts form a usable Hew toolchain, how they are assembled, and
# which verification gates run. xtask is reserved for tasks that need Hew Rust
# APIs directly; it does not carry a second build or gate graph.
#
# Builds all project artifacts into build/ with a predictable layout:
#
#   build/
#     bin/hew              — compiler driver + package manager (Rust)
#     lib/libhew.a         — combined library: runtime + all stdlib packages
#     lib/<native-triple>/libhew.a — host/cross consumer-linkable archives
#     lib/wasm32-wasip1/*.a — WASM runtime, standard library and WASI libc
#     std/*.hew            — standard library stubs
#
# Each entry under build/ is a symlink into the real Cargo output dirs,
# so there are no redundant copies and incremental builds just work.
#
# Usage:
#   make          — build the native compiler and standard library
#   make help     — list every documented target, grouped by purpose
#   make preflight — run the unconditional local branch gates before a PR
#
# Each documented target carries a `## Section: purpose` annotation on its rule
# line; scripts/make-help.py renders them and refuses a malformed annotation.
# ============================================================================

.PHONY: all build bootstrap install-hooks pre-push help shell-script-lint test-install-version-resolution actionlint hew hew-debug hew-native shared-host-debug observe-functional-test observe-protocol-generate observe-protocol-check mqtt-broker-e2e libhew-link-race-test runtime stdlib wasm-runtime wasm wasm-capability wasm-capability-check playground-manifest playground-manifest-check sandbox-fixtures sandbox-fixtures-check sandbox-fixtures-record sandbox-vm-deps sandbox-vm-test sandbox-parity playground-check playground-wasi-check preflight ci-local-linux release licenses licenses-check dependency-policy release-checks baselines baselines-check
.PHONY: test test-strict test-cabi test-compiler-pipeline test-pkg-import test-package-install test-runtime-unit test-hew-ratchet test-o2-differential o2-differential-selftest test-release-lib-link asan tsan miri lint lint-rust structural-lint structural-lint-bootstrap-install test-ast-grep-contract stdlib-errno-gate hew-fmt-check hew-fmt-fidelity test-build-harness core-acceptance
.PHONY: test-packaged-sdk
.PHONY: stdlib-user-build-clean
.PHONY: clean install uninstall test-cabi-surface cabi-surface cabi-surface-check
.PHONY: assemble assemble-release stage-release-package dev-dist pre-release windows-release-candidate build-docs-reference
.PHONY: coverage coverage-runtime
.PHONY: fuzz-corpus fuzz-oracle fuzz-oracle-selftest fuzz-parity fuzz-seeds-check fuzz-smoke fuzz-smoke-bootstrap-install
.PHONY: perf-verify-linear
.PHONY: bench-calibration bench-calibration-smoke test-bench-calibration codegen-metrics
.PHONY: compile-determinism-verify compile-determinism-verify-build compile-determinism-selftest compile-determinism-selftest-build
.PHONY: hew-check-all
.PHONY: downstream-check
.PHONY: prove prove-runtime prove-runtime-checks prove-ready-gate prove-request-deadline prove-runtime-protocols prove-linear-cleanup prove-linear-conformance prove-evidence prove-llvm-frames proof-status
.PHONY: prove-tla prove-tla-checks prove-role-calls prove-distributed-reconnect
.PHONY: prove-pipeline prove-periodic prove-reactor prove-one-shot prove-machines prove-machine-codegen check-vector-widths

check-vector-widths: ## Prove: execute actual vector runtime and compiled Hew on native and wasm32
	@python3 proofs/runtime_protocols/check_vector_widths.py

prove: prove-runtime prove-llvm-frames prove-machines prove-tla ## Prove: verify runtime, emitted LLVM cleanup, machine selection and TLA+ protocols

prove-runtime: ## Prove: verify runtime rules and record evidence for this source tree
	@python3 proofs/coverage.py --run runtime

prove-runtime-checks: prove-ready-gate prove-request-deadline prove-runtime-protocols prove-linear-cleanup prove-evidence

prove-evidence:
	@python3 proofs/check_evidence.py

prove-llvm-frames: ## Prove: kernel-check frame cleanup in current O0/O2 LLVM output
	@python3 proofs/coverage.py --run llvm

# TLC from the pinned tla2tools.jar; CI installs it with .github/actions/setup-tla.
TLA2TOOLS ?= $(HOME)/.local/share/tlaplus/tla2tools.jar

prove-tla: ## Prove: model-check the TLA+ protocols and record evidence for this source tree
	@python3 proofs/coverage.py --run tla

prove-tla-checks: prove-role-calls prove-distributed-reconnect

prove-role-calls: ## Prove: model-check calls through a restarting role with TLC
	@TLA2TOOLS="$(TLA2TOOLS)" python3 proofs/tla_check.py proofs/role_calls/checks.json

prove-distributed-reconnect: ## Prove: model-check remote calls across reconnects and node restarts with TLC
	@TLA2TOOLS="$(TLA2TOOLS)" python3 proofs/tla_check.py proofs/distributed_reconnect/checks.json

proof-status: ## Prove: explain rules, confidence, current evidence and remaining gaps
	@python3 proofs/coverage.py

# Every check of a proof target runs; its recipe fails once they have.
prove-ready-gate: ## Prove: verify scheduled-work rules, implementation, races, and regression witnesses
	@status=0; \
	python3 proofs/ready_gate/generate.py || status=1; \
	kani proofs/ready_gate/check.rs --output-format terse -Z concrete-playback --concrete-playback print || status=1; \
	cargo test --manifest-path proofs/ready_gate/Cargo.toml --locked --lib --no-fail-fast || status=1; \
	python3 proofs/ready_gate/check_mutations.py || status=1; \
	exit $$status

prove-request-deadline: ## Prove: verify full-width deadline composition, arithmetic, and expiry
	@status=0; \
	kani proofs/request_deadline/check.rs --output-format terse -Z concrete-playback --concrete-playback print || status=1; \
	python3 proofs/request_deadline/check_mutations.py || status=1; \
	exit $$status

prove-linear-cleanup: ## Prove: kernel-check exactly-once finalization of linear values across actors and the cleanup reserve bound
	cd proofs/linear_cleanup && lean -DwarningAsError=true LinearCleanup.lean

prove-linear-conformance: hew-native sandbox-vm-deps $(if $(strip $(HEW_WASM_MODULE)),,wasm) ## Prove: run each linear cleanup rule as a program on native O0/O2 and the sandbox VM
	npm --prefix hew-sandbox-vm run build
	python3 proofs/linear_cleanup/run.py --hew "$(call _abspath,$(DEBUG_HEW))"

prove-pipeline: hew-native wasm-runtime ## Prove: check compiled timer, mailbox, restart and cleanup histories
	@status=0; \
	python3 proofs/runtime_protocols/run.py pipeline || status=1; \
	cargo run --manifest-path proofs/runtime_protocols/Cargo.toml --locked --features pipeline --bin pipeline -- "$(call _abspath,$(DEBUG_HEW))" || status=1; \
	exit $$status

prove-machines: ## Prove: validate machine charts, dispatch, reaction progress and commit structure (Z3)
	HEW_MACHINE_MUTATIONS=1 HEW_MACHINE_PROOF_DIR="$(CURDIR)/proofs/target/machines" cargo run --locked -p hew-types --example verify_machines --features verify-machines

prove-machine-codegen: hew-native wasm-runtime ## Prove: compare actual machine outcomes across native/WASI and O0/O2
	HEW_MACHINE_PROOF_DIR="$(CURDIR)/proofs/target/machines" cargo run --locked -p hew-types --example verify_machines --features verify-machines -- --compiler "$(call _abspath,$(DEBUG_HEW))"

prove-one-shot: ## Prove: verify production one-shot custody, consuming dispatch and terminal states
	@status=0; \
	python3 proofs/runtime_protocols/run.py one_shot || status=1; \
	python3 proofs/runtime_protocols/check_mutations.py --feature one_shot || status=1; \
	exit $$status

prove-periodic: ## Prove: check production periodic timer publication, cancellation and cadence
	@status=0; \
	python3 proofs/runtime_protocols/run.py periodic || status=1; \
	python3 proofs/runtime_protocols/check_mutations.py --feature periodic_loom || status=1; \
	exit $$status

prove-reactor: ## Prove: check production reactor parking, virtual-time behaviour, and defect witnesses
	@status=0; \
	python3 proofs/runtime_protocols/run.py reactor || status=1; \
	python3 proofs/runtime_protocols/check_mutations.py --feature reactor_loom || status=1; \
	exit $$status

.PHONY: mutation-anchors-check
LINT_GATES += mutation-anchors-check
mutation-anchors-check: ## Check: each proof mutation anchor matches its source exactly once
	@status=0; \
	for proof in ready_gate request_deadline runtime_protocols; do \
		$(PYTHON) proofs/$$proof/check_mutations.py --anchors-only || status=1; \
	done; \
	exit $$status

prove-runtime-protocols: ## Prove: verify production runtime contracts and bounded concurrent models
	@status=0; \
	python3 proofs/runtime_protocols/run.py || status=1; \
	python3 proofs/runtime_protocols/check_mutations.py || status=1; \
	exit $$status




.DEFAULT_GOAL := all

help:
	@$(PYTHON) scripts/make-help.py

# Explicit environment diagnostic; normal gates trust the configured tools.
.PHONY: check-requirements
check-requirements: ## Develop: check local build and lint prerequisites on demand
	@$(PYTHON) scripts/check-requirements.py

LINT_GATES += shell-script-lint
shell-script-lint:
	@$(PYTHON) scripts/shell-script-lint.py

observe-protocol-generate: ## Generate: Rust, Swift and TypeScript Observe v1 bindings
	@$(PYTHON) scripts/generate-observe-protocol.py

observe-protocol-check: ## Check: validate Observe v1 generated bindings are current
	@$(PYTHON) scripts/generate-observe-protocol.py --check
	@node --experimental-strip-types protocol/observe/v1/tests/typescript-smoke.mts
	@cargo test -p hew-observe-protocol

LINT_GATES += observe-protocol-check

.PHONY: observe-engine-check
observe-engine-check: ## Check: Hew Observe's engine builds alone, as the desktop app uses it
	@cargo check -p hew-observe --no-default-features

LINT_GATES += observe-engine-check

.PHONY: docs-links-check
docs-links-check: ## Check: relative links and heading anchors in tracked Markdown resolve
	@$(PYTHON) scripts/check-doc-links.py

LINT_GATES += docs-links-check

.PHONY: spec-tables-check
spec-tables-check: ## Check: the language spec's keyword tables and diagnostic codes match the compiler
	@$(PYTHON) scripts/check-spec-tables.py

LINT_GATES += spec-tables-check

# Installer ordering belongs to release validation, not general source lint.
test-install-version-resolution:
	@sh installers/test-pick-newest-tag.sh

.PHONY: test-install-archive
test-install-archive:
	@$(PYTHON) installers/test-install-sh.py


# Local GitHub Actions syntax, expression, local-action input, and embedded-shell
# validation. Run this before pushing workflow edits: a malformed CI workflow
# may be unable to start the job that would otherwise try to validate it.
actionlint:
	actionlint -color

# Static workflow validation produces no build artifacts.

# ── Configuration ───────────────────────────────────────────────────────────

# Optional, gitignored local settings in Make assignment syntax (NAME=value).
# Command-line assignments still take precedence. Export build-tool settings
# so Cargo, rustc and temporary-file helpers receive the same configuration.
-include .env
LOCAL_BUILD_ENV := $(filter TMPDIR CARGO_BUILD_JOBS RUSTC_WRAPPER CARGO_TARGET_DIR,$(.VARIABLES))
ifneq ($(LOCAL_BUILD_ENV),)
export $(LOCAL_BUILD_ENV)
endif

# Repository scripts require Python 3.12+ (PEP 701 and stdlib tomllib).
# Override with `make PYTHON=/path/to/python3.12 <target>` when needed.
# Python version enforcement happens lazily inside scripts/cargo-output-dir.py
# so lightweight queries like `make -n help` incur zero subprocess startup cost.
ifeq ($(OS),Windows_NT)
PYTHON ?= python
else
PYTHON ?= python3
endif

# Installation prefix (used by `make install`)
PREFIX     ?= /usr/local/hew
DESTDIR    ?=

# Output directory — all usable artifacts land here as symlinks
BUILD_DIR  := build
_COMMON_GIT_INIT = $(if $(_COMMON_GIT_DONE),,$(eval _COMMON_GIT_VAL := $(shell git rev-parse --git-common-dir 2>/dev/null))$(eval _COMMON_GIT_DONE := 1))
COMMON_GIT_DIR = $(_COMMON_GIT_INIT)$(_COMMON_GIT_VAL)
# Resolve helper scripts relative to the selected Makefile while package inputs
# remain relative to the caller's source checkout.
MAKEFILE_ROOT := $(abspath $(dir $(firstword $(MAKEFILE_LIST))))

# Cargo does not track its own CARGO_MANIFEST_DIR as a build-script rerun
# input. Keep shared targets tied to the checkout selected by this invocation.
# Only release/packaging goals track working-tree dirty state via git status so
# ordinary dev builds avoid dirty/clean rebuild churn between cargo and make.
HEW_BUILD_TRACK_DIRTY ?= $(if $(filter release release-host assemble-release dev-dist pre-release test-release-lib-link live-release-artifacts live-sdk-release stage-release-package install,$(MAKECMDGOALS)),1,0)
include $(dir $(firstword $(MAKEFILE_LIST)))scripts/build-source-identity.mk

# Cargo profile directory names.
#
# Cargo does not always write into `target/`: CARGO_TARGET_DIR, build.target-dir
# in any .cargo/config.toml, CARGO_BUILD_TARGET, build.target and an explicit
# --target each move the output directory. A rule that builds through Cargo and
# then touches, inspects or installs a hard-coded `target/debug` is looking at a
# different file than the one Cargo just wrote — which is precisely how a
# an old libhew.a in a shared scratch target directory was mistaken for the
# output Cargo had just produced.
# scripts/cargo-output-dir.py resolves the real directory the way Cargo does,
# and everything below is derived lazily from one cached invocation.
#
# TARGET_TRIPLE passes --target through to the native cargo invocations here;
# leave it empty to build for the host.
TARGET_TRIPLE ?=
CARGO_TARGET_FLAG = $(if $(TARGET_TRIPLE),--target $(TARGET_TRIPLE),)
_decode_make_token = $(subst %25,%,$(subst %20, ,$(1)))
_empty :=
_space := $(_empty) $(_empty)
_encode_make_token = $(subst $(_space),%20,$(subst %,%25,$(1)))
# Make's path functions split their argument on spaces. Use this in place of
# $(abspath) on any path under Cargo's target directory.
_abspath = $(call _decode_make_token,$(abspath $(call _encode_make_token,$(1))))
_CARGO_OUT_INIT = $(if $(_CARGO_OUT_DONE),,$(eval _CARGO_OUT_RAW := $(shell $(PYTHON) "$(MAKEFILE_ROOT)/scripts/cargo-output-dir.py" --vars $(CARGO_TARGET_FLAG)))$(if $(_CARGO_OUT_RAW),,$(error scripts/cargo-output-dir.py could not resolve Cargo's output directory))$(eval _CARGO_TARGET_ROOT := $(call _decode_make_token,$(patsubst root:%,%,$(word 1,$(_CARGO_OUT_RAW)))))$(eval _CARGO_NATIVE_OUT := $(call _decode_make_token,$(patsubst native:%,%,$(word 2,$(_CARGO_OUT_RAW)))))$(eval _EFFECTIVE_CARGO_TARGET := $(call _decode_make_token,$(patsubst triple:%,%,$(word 3,$(_CARGO_OUT_RAW)))))$(eval _CARGO_OUT_DONE := 1))
CARGO_TARGET_ROOT = $(_CARGO_OUT_INIT)$(_CARGO_TARGET_ROOT)
CARGO_NATIVE_OUT = $(_CARGO_OUT_INIT)$(_CARGO_NATIVE_OUT)
EFFECTIVE_CARGO_TARGET = $(_CARGO_OUT_INIT)$(_EFFECTIVE_CARGO_TARGET)

# Keep TMPDIR outside the checkout so fmt_roundtrip_corpus never races temporary
# .hew files created under $(CURDIR). Evaluated purely in Make unless triggered.
ifneq ($(strip $(TMPDIR)),)
_tmpdir_resolved := $(or $(realpath $(TMPDIR)),$(abspath $(TMPDIR)))
_curdir_resolved := $(or $(realpath $(CURDIR)),$(abspath $(CURDIR)))
ifneq ($(filter $(_curdir_resolved) $(_curdir_resolved)/%,$(_tmpdir_resolved)),)
export TMPDIR := $(call _abspath,$(CARGO_TARGET_ROOT)/tmp)
ifeq ($(findstring n,$(firstword -$(MAKEFLAGS))),)
_ := $(shell mkdir -p "$(TMPDIR)")
endif
endif
endif

DEBUG_DIR  = $(CARGO_NATIVE_OUT)/debug
RELEASE_DIR = $(CARGO_NATIVE_OUT)/release
# The SHIPPED libhew.a builds under the non-LTO `release-lib` cargo profile:
# a fat-LTO archive cannot dedupe its folded libstd against external Rust
# staticlibs (`--link-lib` packages), so packaging must never ship the
# `release` archive. See `[profile.release-lib]` in Cargo.toml.
RELEASE_LIB_DIR = $(CARGO_NATIVE_OUT)/release-lib
# Every release-lib build goes through one script: it adds frame pointers and
# remaps the checkout and toolchain homes, then strips debug info from every
# archive member except the runtime's line tables. Usage:
#   $(RELEASE_LIB_BUILD) <archive> -- cargo build ... --profile release-lib
RELEASE_LIB_BUILD = $(PYTHON) "$(MAKEFILE_ROOT)/scripts/release-lib.py" build --archive
# Staged executables keep the platform's suffix, so build/bin/hew.exe runs
# from cmd.exe and PowerShell as well as Git Bash.
ifeq ($(OS),Windows_NT)
EXE_SUFFIX := .exe
# An earlier build staged suffixless copies; Git Bash would run a stale
# `hew` ahead of `hew.exe`, so each incremental staging target drops its own.
# MSYS rm falls back from `NAME` to `NAME.exe` when only that exists, so a
# target only ever names the executable it re-stages on the next line.
# Usage: $(call STAGE_DROP_UNSUFFIXED,hew)
STAGE_DROP_UNSUFFIXED = @rm -f "$(BUILD_DIR)/bin/$(1)"
else
EXE_SUFFIX :=
STAGE_DROP_UNSUFFIXED =
endif
DEBUG_HEW = $(DEBUG_DIR)/hew$(EXE_SUFFIX)
RELEASE_HEW = $(RELEASE_DIR)/hew$(EXE_SUFFIX)
RELEASE_LIB_HEW = $(RELEASE_LIB_DIR)/hew$(EXE_SUFFIX)
# The wasm archives are always built with an explicit `--target wasm32-wasip1`,
# which outranks the environment, so they hang off the target root rather than
# the native output directory.
WASM_DEBUG_DIR  = $(CARGO_TARGET_ROOT)/wasm32-wasip1/debug
WASM_RELEASE_DIR = $(CARGO_TARGET_ROOT)/wasm32-wasip1/release

# Symlinks under build/ point into the Cargo output directory. While that
# directory is inside the repository the links stay relative, so a moved
# checkout keeps working; an out-of-tree CARGO_TARGET_DIR resolves to an
# absolute path, which must not have `../` hops prepended to it. Normalize
# Windows separators here so UNC and drive-qualified paths use the same test.
target_root_slashes = $(call _encode_make_token,$(subst \,/,$(CARGO_TARGET_ROOT)))
CARGO_TARGET_ROOT_ABSOLUTE = $(or $(filter /%,$(target_root_slashes)),$(and $(findstring :/,$(target_root_slashes)),$(filter %:,$(firstword $(subst /, ,$(target_root_slashes))))))
# The `../` hops assume the default build/ directory; any other BUILD_DIR
# (out of tree, or nested) links into the checkout by absolute path. Staged
# inputs and the source-identity checks below use the caller's checkout
# ($(CURDIR)), not MAKEFILE_ROOT, which only locates helper scripts.
ifeq ($(BUILD_DIR),build)
STD_LINK_TARGET := ../std
else
STD_LINK_TARGET := $(CURDIR)/std
endif
LINK_UP2 = $(if $(CARGO_TARGET_ROOT_ABSOLUTE),,$(if $(filter build,$(BUILD_DIR)),../../,$(CURDIR)/))
LINK_UP3 = $(if $(CARGO_TARGET_ROOT_ABSOLUTE),,$(if $(filter build,$(BUILD_DIR)),../../../,$(CURDIR)/))

# Every staging recipe runs STAGE_CHECK_DEST before it changes anything under
# BUILD_DIR: staging removes bin/, lib/ and std/ there and writes through a
# linked bin/ or lib/. scripts/check-stage-dest.py refuses an empty or root
# BUILD_DIR, one overlapping the caller's std/, and a bin/, lib/ or real std/
# that resolves to tracked sources of any checkout; it documents each rule
# and scripts/tests/test_check_stage_dest.py holds them under test.
#
# The shell first refuses a BUILD_DIR whose physical path is a root as the
# recipe shell sees it: under Git Bash, `/` (the MSYS root) or a drive mount
# such as `/c`. Git Bash rewrites such an argument to a Windows path before a
# native Python sees it, so only the shell can recognize these roots.
define STAGE_CHECK_DEST
	@if [ -d "$(BUILD_DIR)" ]; then \
		build_physical=$$(cd "$(BUILD_DIR)" && pwd -P) || exit 1; \
		case "$$build_physical" in /|/[A-Za-z]|/cygdrive/[A-Za-z]) \
			echo "error: BUILD_DIR='$(BUILD_DIR)' is the filesystem root $$build_physical" >&2; exit 1;; \
		esac; \
	fi
	@$(PYTHON) "$(MAKEFILE_ROOT)/scripts/check-stage-dest.py" "$(BUILD_DIR)"
endef

.PHONY: check-stage-dest
check-stage-dest: ## Check: refuse a BUILD_DIR that staging would turn against sources
	$(STAGE_CHECK_DEST)

# Point BUILD_DIR/std at the standard library. Git Bash's ln copies
# directories, and a later `ln -sfn` would then link inside that copy, so a
# copy is replaced rather than relinked over; a link that already resolves to
# the source is left alone. Run after STAGE_CHECK_DEST.
define STAGE_STD
	@if ! test "$(BUILD_DIR)/std" -ef "$(CURDIR)/std"; then \
		rm -rf "$(BUILD_DIR)/std" && ln -sfn "$(STD_LINK_TARGET)" "$(BUILD_DIR)/std"; \
	fi
endef

# Link the shared runtime for --link=dynamic, under its versioned name, and the
# prompt's worker that loads it. The macOS compiler looks for both beside its
# link in BUILD_DIR. Usage: $(call STAGE_SHARED_RUNTIME,<worker's directory>)
define STAGE_SHARED_RUNTIME
	@for runtime in "$(RELEASE_LIB_DIR)"/libhew.so.* "$(RELEASE_LIB_DIR)"/libhew.*.dylib; do \
		[ -e "$$runtime" ] || continue; \
		ln -sfn "$(LINK_UP2)$$runtime" "$(BUILD_DIR)/lib/$$(basename "$$runtime")"; \
		ln -sfn "$(LINK_UP2)$(1)/hew-live-host" "$(BUILD_DIR)/bin/hew-live-host"; \
	done
endef

# ── The combined runtime + stdlib archive ───────────────────────────────────
#
# `cargo build -p hew-cli` produces the compiler DRIVER only; linking a compiled
# Hew program additionally needs hew-lib's staticlib sitting beside it.
#
# The Cargo target name keeps the runtime DLL and compiler PDBs distinct.
# Use the public archive name only in assembled and installed toolchains.
#
# Do not put `$(LIBHEW)` itself in Make's target graph. Cargo permits target
# directories containing spaces, while Make splits expanded target and
# prerequisite names on whitespace. The phony build edge below lets Cargo
# perform its own incremental freshness check without corrupting the graph.
ifeq ($(OS),Windows_NT)
LIBHEW_NAME := hew.lib
CARGO_LIBHEW_NAME := hew_native.lib
else
LIBHEW_NAME := libhew.a
CARGO_LIBHEW_NAME := libhew_native.a
endif
LIBHEW = $(DEBUG_DIR)/$(CARGO_LIBHEW_NAME)
RELEASE_LIBHEW = $(RELEASE_LIB_DIR)/$(CARGO_LIBHEW_NAME)

TEST_RUN_ENV := HEW_TEST_NO_BUILD=1

# Allow CI to reuse a prebuilt xtask binary from the build job rather than
# compiling xtask independently in every downstream shard. Locally, build xtask
# in its own target directory so it never triggers feature-unification churn
# with `hew-native` / `hew-cli` and never pulls LLVM-dependent crates into
# LLVM-less jobs such as `playground-wasm-build`.
XTASK_TARGET_DIR = $(CARGO_TARGET_ROOT)/xtask
XTASK_BIN ?=
ifeq ($(strip $(XTASK_BIN)),)
XTASK_PREREQ := xtask-tool
XTASK = $(XTASK_TARGET_DIR)/debug/xtask$(EXE_SUFFIX)
else
XTASK_PREREQ :=
XTASK := $(XTASK_BIN)
endif

# Ordinary development and pull-request runs keep executing known failing tests
# while rejecting every unrecorded failure, changed outcome, missing test,
# process signal, setup error, or malformed report. Release gates use the same
# nextest invocation through `test-strict`, but require an all-pass exit.
NEXTEST_WORKSPACE_FILTER ?=
NEXTEST_WORKSPACE_EXCLUDE ?=
# Tests of the compiler's own logic give the same answer on every host, so
# Linux x86-64 runs them for all platforms and the others set
# NEXTEST_SKIP_PORTABLE. The type checker's file lookups stay on every platform.
NEXTEST_PORTABLE_CRATES := hew-lexer hew-parser hew-hir hew-sir hew-mir
NEXTEST_PORTABLE := package(hew-types) - test(/^(module_registry|def_table)::/)
ifdef NEXTEST_SKIP_PORTABLE
NEXTEST_WORKSPACE_EXCLUDE += $(NEXTEST_PORTABLE_CRATES)
endif
NEXTEST_WORKSPACE_SELECTION_ARGS := --workspace --exclude hew-cabi $(foreach package,$(NEXTEST_WORKSPACE_EXCLUDE),--exclude $(package)) --profile ci
# CI builds the test executables once, in an archive that each shard unpacks
# over the repository root before it installs the shared compiler and SDK.
# Cargo selection flags apply only when building the binaries.
NEXTEST_ARCHIVE ?= $(CARGO_TARGET_ROOT)/nextest.tar.zst
NEXTEST_BINARIES = target/nextest/binaries-metadata.json
ifdef NEXTEST_USE_BINARIES
NEXTEST_WORKSPACE_SELECTION_ARGS = --profile ci --binaries-metadata "$(NEXTEST_BINARIES)"
endif
NEXTEST_WORKSPACE_ARGS := $(NEXTEST_WORKSPACE_SELECTION_ARGS) --no-fail-fast
NEXTEST_FULL_INVENTORY = $(CARGO_TARGET_ROOT)/nextest-full-inventory.json
NEXTEST_PLAN_INVENTORY = $(CARGO_TARGET_ROOT)/nextest-plan-inventory.json
NEXTEST_SELECTED_INVENTORY = $(CARGO_TARGET_ROOT)/nextest-selected-inventory.json
NEXTEST_RATCHET_INVENTORY_ARGS =
NEXTEST_PREPARE_FULL_INVENTORY := :
NEXTEST_PREPARE_SELECTED_INVENTORY := :
ifneq ($(strip $(NEXTEST_WORKSPACE_FILTER)),)
# Ask nextest for both sides of the selection boundary. The ratchet may ignore
# an absent expected test only when the unfiltered inventory still contains it
# and the exact active filter excludes it; a selected test missing from JUnit
# remains a hard error.
# A shard's filterset is longer than the recipe text Windows can hand a shell,
# so recipes read it from the environment.
export NEXTEST_WORKSPACE_FILTER
NEXTEST_WORKSPACE_ARGS += --filterset "$$NEXTEST_WORKSPACE_FILTER"
NEXTEST_RATCHET_INVENTORY_ARGS = --full-inventory "$(NEXTEST_FULL_INVENTORY)" --selected-inventory "$(NEXTEST_SELECTED_INVENTORY)"
NEXTEST_PREPARE_FULL_INVENTORY = $(TEST_RUN_ENV) cargo nextest list $(NEXTEST_WORKSPACE_SELECTION_ARGS) --message-format json > "$(NEXTEST_FULL_INVENTORY)"
NEXTEST_PREPARE_SELECTED_INVENTORY = $(TEST_RUN_ENV) cargo nextest list $(NEXTEST_WORKSPACE_SELECTION_ARGS) --filterset "$$NEXTEST_WORKSPACE_FILTER" --message-format json > "$(NEXTEST_SELECTED_INVENTORY)"
endif
# nextest keeps its store under the workspace's `target/nextest`, not under
# `CARGO_TARGET_DIR`, so an out-of-tree build still reports here.
NEXTEST_STORE := target/nextest
NEXTEST_JUNIT := $(NEXTEST_STORE)/ci/junit.xml
NEXTEST_RATCHET_JUNIT := $(NEXTEST_STORE)/ci/ratchet.xml

ifeq ($(OS),Windows_NT)
UNAME_S = Windows_NT
UNAME_SM = Windows_NT
else
_UNAME_INIT = $(if $(_UNAME_DONE),,$(eval _UNAME_SM_VAL := $(shell uname -sm 2>/dev/null))$(eval _UNAME_DONE := 1))
UNAME_SM = $(_UNAME_INIT)$(_UNAME_SM_VAL)
UNAME_S = $(word 1,$(UNAME_SM))
endif

NEXTEST_PLATFORM ?= $(if $(filter Windows_NT,$(OS)),windows,$(if $(filter Darwin,$(UNAME_S)),macos,$(if $(filter Linux,$(UNAME_S)),linux,$(if $(filter FreeBSD,$(UNAME_S)),freebsd,unsupported))))

# wasm32-wasip1 has no profiler runtime. A Make-owned artifact build can run
# under cargo-llvm-cov's exported environment, so scrub only its
# instrumentation controls while retaining CARGO_TARGET_DIR and a developer's
# ordinary compiler wrapper (for example sccache).
WASM_UNINSTRUMENTED_ENV := env \
	-u LLVM_PROFILE_FILE \
	-u __CARGO_LLVM_COV_RUSTC_WRAPPER \
	-u __CARGO_LLVM_COV_RUSTC_WRAPPER_RUSTFLAGS \
	-u __CARGO_LLVM_COV_RUSTC_WRAPPER_CRATE_NAMES \
	-u __CARGO_LLVM_COV_RUSTC_WRAPPER_PRE_EXISTING \
	-u CARGO_LLVM_COV

# cargo-llvm-cov replaces RUSTC_WRAPPER and records the caller's wrapper here.
# Restore that value only when the coverage shim was installed; ordinary
# builds leave the user's environment or Cargo config untouched.
ifneq ($(strip $(__CARGO_LLVM_COV_RUSTC_WRAPPER)$(CARGO_LLVM_COV)),)
WASM_UNINSTRUMENTED_ENV += -u RUSTC_WRAPPER
ifneq ($(origin __CARGO_LLVM_COV_RUSTC_WRAPPER_PRE_EXISTING),undefined)
WASM_UNINSTRUMENTED_ENV += RUSTC_WRAPPER="$(__CARGO_LLVM_COV_RUSTC_WRAPPER_PRE_EXISTING)"
endif
endif

# Host triple used to populate lib/<triple>/ for target-aware lib lookup.
HOST_TRIPLE ?=
ifeq ($(strip $(HOST_TRIPLE)),)
_HOST_TRIPLE_INIT = $(if $(_HOST_TRIPLE_DONE),,$(eval _HOST_TRIPLE_VAL := $(shell rustc -vV 2>/dev/null | awk '/^host:/ { print $$2 }'))$(eval _HOST_TRIPLE_DONE := 1))
HOST_TRIPLE = $(_HOST_TRIPLE_INIT)$(_HOST_TRIPLE_VAL)
endif
# Make assembles a runnable host toolchain. Cross-target native archives have
# dedicated targets; accepting a foreign Cargo default here would mislabel that
# archive as the host library and eventually try to execute a foreign hew.
.PHONY: require-host-cargo-target
require-host-cargo-target:
	@if [ -n "$(EFFECTIVE_CARGO_TARGET)" ] && [ "$(EFFECTIVE_CARGO_TARGET)" != "$(HOST_TRIPLE)" ]; then \
		echo "Error: Cargo target $(EFFECTIVE_CARGO_TARGET) is not host $(HOST_TRIPLE); use a dedicated cross-library target" >&2; \
		exit 2; \
	fi
LINUX_CROSS_LIB_TRIPLE = $(if $(filter Linux,$(UNAME_S)),$(if $(filter aarch64-%-linux-musl,$(HOST_TRIPLE)),x86_64-unknown-linux-musl,$(if $(filter aarch64-%-linux-gnu,$(HOST_TRIPLE)),x86_64-unknown-linux-gnu,$(if $(filter x86_64-%-linux-musl,$(HOST_TRIPLE)),aarch64-unknown-linux-musl,$(if $(filter x86_64-%-linux-gnu,$(HOST_TRIPLE)),aarch64-unknown-linux-gnu)))))
LINUX_CROSS_SYSROOT = $(if $(filter Linux,$(UNAME_S)),$(if $(filter aarch64-%-linux-musl,$(HOST_TRIPLE)),/usr/x86_64-linux-musl,$(if $(filter aarch64-%-linux-gnu,$(HOST_TRIPLE)),/usr/x86_64-linux-gnu,$(if $(filter x86_64-%-linux-musl,$(HOST_TRIPLE)),/usr/aarch64-linux-musl,$(if $(filter x86_64-%-linux-gnu,$(HOST_TRIPLE)),/usr/aarch64-linux-gnu)))))
LINUX_CROSS_AVAILABLE = $(if $(LINUX_CROSS_SYSROOT),$(if $(wildcard $(LINUX_CROSS_SYSROOT)),$(LINUX_CROSS_LIB_TRIPLE)))
CROSS_NATIVE_LIB_TRIPLES = $(filter-out $(HOST_TRIPLE),$(LINUX_CROSS_AVAILABLE))
NATIVE_LIB_TRIPLES = $(HOST_TRIPLE) $(CROSS_NATIVE_LIB_TRIPLES)

# Local sanitizer targets for the Rust runtime. `make asan` also runs in
# release and nightly CI; `make tsan` runs in nightly CI.
#
# Default to the host triple so `make asan` works on any sanitizer-capable
# host (darwin-arm64, linux-x86_64, ...). CI selects its explicit runner target
# through `SANITIZER_RUST_TARGET` while retaining this single command authority.
SANITIZER_RUST_TARGET ?= $(HOST_TRIPLE)
#
# Each lane gets its own target directory under Cargo's resolved target root,
# so an out-of-tree CARGO_TARGET_DIR carries them with it instead of leaving a
# build tree in the checkout.
RUNTIME_ASAN_TARGET_DIR = $(CARGO_TARGET_ROOT)/sanitizer-runtime-asan
RUNTIME_TSAN_TARGET_DIR = $(CARGO_TARGET_ROOT)/sanitizer-runtime-tsan
RUNTIME_MIRI_TARGET_DIR = $(CARGO_TARGET_ROOT)/miri-runtime
RUNTIME_UNIT_TARGET_DIR = $(CARGO_TARGET_ROOT)/runtime-unit

# ── Default target ──────────────────────────────────────────────────────────

all: hew ## Build: build the native compiler and standard library

# Convenience alias for the native toolchain.
# Equivalent to `make all`; exists so that `make build` behaves as expected.
build: all

# ── Rust targets ────────────────────────────────────────────────────────────

# The supported developer launcher uses the non-LTO release-lib profile for
# both the driver and its linkable archive. Keep a separate debug launcher for
# compiler debugging without changing the stable build/bin/hew selection.
hew: require-host-cargo-target ## Build: build the release-lib compiler and native archive
	$(RELEASE_LIB_BUILD) "$(RELEASE_LIBHEW)" -- cargo build -p hew-lib -p hew-cli -p hew-live --profile release-lib $(CARGO_TARGET_FLAG)
	$(STAGE_CHECK_DEST)
	@mkdir -p "$(BUILD_DIR)/bin" "$(BUILD_DIR)/lib"
	$(call STAGE_DROP_UNSUFFIXED,hew)
	@ln -sfn "$(LINK_UP2)$(RELEASE_LIB_HEW)" "$(BUILD_DIR)/bin/hew$(EXE_SUFFIX)"
	@ln -sfn "$(LINK_UP2)$(RELEASE_LIBHEW)" "$(BUILD_DIR)/lib/$(LIBHEW_NAME)"
	$(call STAGE_SHARED_RUNTIME,$(RELEASE_LIB_DIR))
	$(STAGE_STD)

hew-debug: hew-native ## Build: build and stage the debug compiler
	$(STAGE_CHECK_DEST)
	@mkdir -p "$(BUILD_DIR)/bin"
	$(call STAGE_DROP_UNSUFFIXED,hew-debug)
	@ln -sfn "$(LINK_UP2)$(DEBUG_HEW)" "$(BUILD_DIR)/bin/hew-debug$(EXE_SUFFIX)"
	@echo "compiler profile: debug"
	@echo "compiler path: $(DEBUG_HEW)"
	@test -f "$(DEBUG_HEW)"

LSP_PROTOCOL_ARGS ?=
test-lsp-protocol: ## Test: drive the language server over its stdio protocol
	cargo test -p hew-cli --test lsp_protocol $(LSP_PROTOCOL_ARGS)

.PHONY: test-debugger
DEBUGGER_TEST_ARGS ?=
test-debugger: require-host-cargo-target ## Test: run live debugger fixtures with full runtime symbols
	cargo build -p hew-runtime -p hew-lib -p hew-cli --profile debugger $(CARGO_TARGET_FLAG)
	$(TEST_RUN_ENV) cargo nextest run --profile ci --cargo-profile debugger -p hew-cli --test dwarf_debugger_locals_e2e --test debugger_stepping_e2e --test debugger_helper_e2e $(DEBUGGER_TEST_ARGS)


.PHONY: xtask-tool
xtask-tool:
	cargo build -p xtask --target-dir "$(XTASK_TARGET_DIR)"

# Build the native artifacts required for `hew build` from a source checkout:
# the driver plus hew-lib's staticlib in the same Cargo profile.
shared-host-debug:
	cargo build -p hew-runtime -p hew-lib -p hew-cli -p hew-live $(CARGO_TARGET_FLAG) $(HOST_BUILD_ARGS)

.PHONY: test-live-native
test-live-native: hew-native ## Test: load native generations sharing one runtime
	HEW_LIVE_COMPILER="$(call _abspath,$(DEBUG_HEW))" \
	HEW_LIVE_RUNTIME_DIR="$(call _abspath,$(DEBUG_DIR))" \
		$(TEST_RUN_ENV) cargo nextest run --profile ci -p hew-live $(CARGO_TARGET_FLAG) --test native

.PHONY: live-host
live-host: ## Build: isolated persistent native execution worker
	cargo build -p hew-lib -p hew-live --lib --bin hew-live-host $(CARGO_TARGET_FLAG)

.PHONY: test-live-host test-live-authoring
test-live-host: live-host ## Test: execute persistent submissions through the native worker
	$(TEST_RUN_ENV) cargo nextest run --profile ci -p hew-codegen-rs -p hew-compile --lib -E 'test(native_session_places_host) | test(live_frontend)'

test-live-authoring: hew-native live-host ## Test: exercise persistent source authoring and recovery
	$(TEST_RUN_ENV) cargo nextest run --profile ci -p hew-cli --test eval_prompt

test-live-places: hew-native live-host ## Test: preserve compiler-owned slots across native submissions
	$(TEST_RUN_ENV) cargo nextest run --profile ci -p hew-codegen-rs -p hew-compile --lib -E 'test(native_session_places) | test(live_retained_type)'

.PHONY: live-component-bindings
live-component-bindings: ## Generate: C, Hew and TypeScript bindings for the portable reference router
	@test -n "$(COMPONENT_BINDINGS_DIR)" || { echo 'Set COMPONENT_BINDINGS_DIR to the output directory'; exit 1; }
	cargo run -p hew-live --features component --example component_bindings -- "$(COMPONENT_BINDINGS_DIR)"
	npm --prefix hew-live/typescript run generate -- "$(abspath $(COMPONENT_BINDINGS_DIR))/typescript" $(if $(COMPONENT_FILE),"$(abspath $(COMPONENT_FILE))")

.PHONY: test-live-typescript
HEW_LIVE_NODE ?= $(call _abspath,$(DEBUG_DIR)/hew-live-node)
test-live-typescript: ## Test: typecheck and execute generated bindings with the preview router component
	HEW_LIVE_NODE="$(HEW_LIVE_NODE)" npm --prefix hew-live/typescript test $(if $(COMPONENT_FILE),-- "$(abspath $(COMPONENT_FILE))")

.PHONY: lint-live-typescript
LINT_GATES += lint-live-typescript
lint-live-typescript: ## Check: validate the TypeScript binding generator and consumer runner
	node --check hew-live/typescript/generate.mjs
	node --check hew-live/typescript/test.mjs

.PHONY: live-node
live-node: ## Build: typed node adapter for the portable component host
	cargo build -p hew-live --features component --bin hew-live-node

LIVE_SDK_DEST ?= $(DEBUG_DIR)/live-sdk
LIVE_SDK_RUNTIME ?= $(DEBUG_DIR)/$(if $(filter Windows_NT,$(OS)),hew_native.dll,$(if $(findstring apple-darwin,$(HOST_TRIPLE)),libhew_native.dylib,libhew_native.so))
.PHONY: live-sdk
live-sdk: require-host-cargo-target wasm-runtime-debug ## Build: stage a matched experimental live execution SDK
	cargo build -p hew-runtime -p hew-lib -p hew-cli -p hew-live --features hew-live/component $(CARGO_TARGET_FLAG)
	@sh "$(MAKEFILE_ROOT)/scripts/stage-release-package.sh" \
		--source-dir "$(CURDIR)" --bin-dir "$(DEBUG_DIR)" \
		--bin-suffix "$(if $(filter Windows_NT,$(OS)),.exe,)" \
		--native-lib "$(LIBHEW)" --native-triple "$(HOST_TRIPLE)" \
		--native-lib-name "$(LIBHEW_NAME)" --wasi-lib-dir "$(WASM_DEBUG_DIR)" \
		--live-runtime "$(LIVE_SDK_RUNTIME)" --destination "$(LIVE_SDK_DEST)" \
		--completion-shells bash
	@printf 'Live SDK: %s\nSet HEW_WASI_SDK to your installed WASI SDK for component source builds.\n' "$(LIVE_SDK_DEST)"

# Linux experimental SDKs use one optimized, non-LTO profile for the compiler, runtime
# and companions. Keep ordinary release products on their existing profiles.
.PHONY: live-release-artifacts live-sdk-release
live-release-artifacts: require-host-cargo-target ## Build: matched optimized experimental live execution tools
	@test "$(HOST_TRIPLE)" = x86_64-unknown-linux-gnu || { echo 'The release live SDK is qualified only for Linux x86_64'; exit 1; }
	$(RELEASE_LIB_BUILD) "$(RELEASE_LIBHEW)" -- cargo build -p hew-lib -p hew-cli -p hew-live --features hew-live/component --profile release-lib $(CARGO_TARGET_FLAG)

LIVE_RELEASE_SDK_DEST ?= $(RELEASE_LIB_DIR)/live-sdk
live-sdk-release: live-release-artifacts wasm-runtime-release ## Release: stage the optimized experimental Linux live SDK
	$(MAKE) stage-release-package \
		RELEASE_PACKAGE_BIN_DIR="$(RELEASE_LIB_DIR)" \
		RELEASE_PACKAGE_NATIVE_LIB="$(RELEASE_LIBHEW)" \
		RELEASE_PACKAGE_WASI_LIB_DIR="$(WASM_RELEASE_DIR)" \
		RELEASE_PACKAGE_LIVE_RUNTIME="$(RELEASE_LIB_DIR)/libhew_native.so" \
		RELEASE_PACKAGE_DEST="$(LIVE_RELEASE_SDK_DEST)"

LIVE_BENCH_SDK ?= $(LIVE_SDK_DEST)
LIVE_BENCH_PROFILE ?= dev
LIVE_BENCH_SAMPLES ?= 20
LIVE_BENCH_GENERATIONS ?= 4
.PHONY: bench-live-loop
bench-live-loop: require-host-cargo-target ## Measure: authoring and retained runtime loops against a matched live SDK
	@HEW_LIVE_BENCH_REVISION="$$(git rev-parse HEAD)" cargo run -p hew-live --features component --example live_loop --profile "$(LIVE_BENCH_PROFILE)" $(CARGO_TARGET_FLAG) -- \
		--sdk "$(LIVE_BENCH_SDK)" --samples "$(LIVE_BENCH_SAMPLES)" --generations "$(LIVE_BENCH_GENERATIONS)"

.PHONY: live-processor test-live-processor
LIVE_PROCESSOR_ARGS ?=
test-live-processor: live-processor-filter
.PHONY: live-processor-filter
live-processor-filter:
	cargo build -p hew-live --features component --example local_filter

live-processor test-live-processor: hew-native live-node wasm-runtime-debug
	HEW_LIVE_COMPILER="$(call _abspath,$(DEBUG_HEW))" \
	HEW_LIVE_RUNTIME="$(call _abspath,$(LIVE_SDK_RUNTIME))" \
	HEW_LIVE_WASM_LIB_DIR="$(call _abspath,$(WASM_DEBUG_DIR))" \
	HEW_LIVE_NODE="$(call _abspath,$(HEW_LIVE_NODE))" \
	HEW_LIVE_FILTER="$(call _abspath,$(DEBUG_DIR))/examples/local_filter$(EXE_SUFFIX)" \
		python3 hew-live/examples/processor/run.py $(if $(filter test-live-processor,$@),--check,$(LIVE_PROCESSOR_ARGS))

.PHONY: test-live-network
LIVE_NETWORK_TEST_ARGS ?=
test-live-network: hew-native live-node wasm-runtime-debug ## Test: source replacement through authenticated QUIC nodes
	cargo build -p hew-live --features component --example transform_pool
	HEW_LIVE_JOINER="$(call _abspath,$(DEBUG_DIR))/examples/transform_pool$(EXE_SUFFIX)" \
	HEW_LIVE_COMPILER="$(call _abspath,$(DEBUG_HEW))" \
	HEW_LIVE_RUNTIME_DIR="$(call _abspath,$(DEBUG_DIR))" \
	HEW_LIVE_WASM_LIB_DIR="$(call _abspath,$(WASM_DEBUG_DIR))" \
		$(TEST_RUN_ENV) cargo nextest run --profile ci -p hew-live --features component --test network $(LIVE_NETWORK_TEST_ARGS)

.PHONY: test-live-source
test-live-source: hew-native live-node wasm-runtime-debug ## Test: portable source builds preserve project and diagnostic context
	HEW_LIVE_COMPILER="$(call _abspath,$(DEBUG_HEW))" \
	HEW_LIVE_WASM_LIB_DIR="$(call _abspath,$(WASM_DEBUG_DIR))" \
		$(TEST_RUN_ENV) cargo nextest run --profile ci -p hew-live --features component --test source_build

.PHONY: test-live-component live-component-foreign
live-component-foreign:
	cargo build --manifest-path hew-live/tests/fixtures/foreign-router/Cargo.toml --target wasm32-wasip1 --features rollback-refusal
	cp "$(WASM_DEBUG_DIR)/hew_foreign_router.wasm" "$(WASM_DEBUG_DIR)/hew_foreign_router_rollback.wasm"
	cargo build --manifest-path hew-live/tests/fixtures/foreign-router/Cargo.toml --target wasm32-wasip1

test-live-component: hew-native wasm-runtime-debug live-component-foreign ## Test: execute the portable Hew reference component
	HEW_LIVE_COMPILER="$(call _abspath,$(DEBUG_HEW))" \
	HEW_LIVE_WASM_LIB_DIR="$(call _abspath,$(WASM_DEBUG_DIR))" \
	HEW_LIVE_FOREIGN_COMPONENT="$(call _abspath,$(WASM_DEBUG_DIR))/hew_foreign_router.wasm" \
	HEW_LIVE_FOREIGN_ROLLBACK_COMPONENT="$(call _abspath,$(WASM_DEBUG_DIR))/hew_foreign_router_rollback.wasm" \
		$(TEST_RUN_ENV) cargo nextest run --profile ci -p hew-live --features component --lib --test component --test telemetry

test-live-code-ownership: hew-native ## Test: retain native code through typed ownership and cleanup
	$(TEST_RUN_ENV) cargo nextest run --profile ci -p hew-runtime --no-default-features --lib -E 'test(code_owner)'
	HEW_LIVE_COMPILER="$(call _abspath,$(DEBUG_HEW))" HEW_LIVE_RUNTIME_DIR="$(call _abspath,$(DEBUG_DIR))" \
		$(TEST_RUN_ENV) cargo nextest run --profile ci -p hew-live --lib --test native

# Human-facing compiler alias. The shared host transaction is also the
# inventory builder for the CLI, libhew and runtime archives, preventing Cargo
# feature-set churn between separate package invocations.
hew-native: shared-host-debug ## Build: compiler driver and native libhew archive for `hew build`
	@:

observe-functional-test: hew-native ## Test: HTTP-backed functional Observe harness
	$(TEST_RUN_ENV) cargo test -p hew-observe --test functional -- --ignored --nocapture

# Opt-in real-client proof for the advertised pure-Hew MQTT broker. Mosquitto
# clients are an explicit external prerequisite, so this is not folded into the
# hermetic workspace test lane.
mqtt-broker-e2e: hew-native ## Test: real MQTT broker publish and delivery oracle
	HEW_BIN="$(DEBUG_DIR)/hew" scripts/mqtt-broker-e2e.sh

# Real multi-process proof that test-run calls to
# `hew_testutil::ensure_hew_lib_built` are verify-only: concurrent real
# `hew tool compile` links share one NEXTEST_RUN_ID and a fail-closed Cargo spy
# proves that none of them attempts to rebuild `libhew.a`.
# Excluded from routine `cargo nextest run` (see the #[ignore] reasons in
# hew-testutil/tests/libhew_link_race.rs) because it repeatedly shells real
# cargo/hew subprocesses; run explicitly here instead, same convention as
# observe-functional-test above.
libhew-link-race-test: hew-native ## Test: multi-process libhew.a bootstrap-race proof
	$(TEST_RUN_ENV) cargo test -p hew-testutil --test libhew_link_race -- --ignored --nocapture --test-threads=1

# Build the runtime static library (debug)
runtime: ## Build: just libhew_runtime.a
	cargo build -p hew-runtime $(CARGO_TARGET_FLAG)

# Build libhew.a — the combined runtime + stdlib static library.
# The hew-lib umbrella crate depends on hew-runtime + all stdlib crates;
# Cargo produces a single deduplicated staticlib.
#
# Human-facing native standard-library archive.
stdlib: libhew-debug ## Build: build all standard-library packages

# Internal integration-test bootstrap. Broad artifacts are explicit here and
# are not imposed on every host-only gate.
.PHONY: test-artifacts
test-artifacts: hew-native libhew-cross-release-lib wasm-runtime

# Cargo owns freshness for its configurable output tree. This target remains
# phony deliberately: a fixed Make stamp cannot distinguish two different
# CARGO_TARGET_DIR/build.target/build.target-dir selections without putting the
# possibly space-bearing output path back into Make's target graph.
.PHONY: libhew-debug libhew-cross-release-lib
libhew-debug: shared-host-debug
	@:

# The compiler is useful for cross compilation only when its consumer-linkable
# native archive is available for the requested architecture. Build the
# non-LTO release-lib archive once and use it for both assembled/installed
# toolchains and cross-target tests. This avoids maintaining a test-only debug
# copy of the same large staticlib in every worktree. Build only the archive:
# the unused cdylib would require a configured target linker.
libhew-cross-release-lib:
	@case "$(UNAME_S)" in \
	Darwin) \
		for triple in $(CROSS_NATIVE_LIB_TRIPLES); do \
			$(RELEASE_LIB_BUILD) "$(CARGO_TARGET_ROOT)/$$triple/release-lib/libhew_native.a" -- \
				cargo rustc -p hew-lib --lib --crate-type staticlib --profile release-lib --target "$$triple" || exit $$?; \
		done ;; \
	Linux) \
		if [ -z "$(LINUX_CROSS_AVAILABLE)" ]; then \
			echo "Skipping $(LINUX_CROSS_LIB_TRIPLE) libhew.a: install its cross sysroot at $(LINUX_CROSS_SYSROOT) to include it"; \
		else \
			$(RELEASE_LIB_BUILD) "$(CARGO_TARGET_ROOT)/$(LINUX_CROSS_AVAILABLE)/release-lib/libhew_native.a" -- \
				cargo rustc -p hew-lib --lib --crate-type staticlib --profile release-lib --target "$(LINUX_CROSS_AVAILABLE)"; \
		fi ;; \
	esac

# Build the WASM runtime + the consolidated stdlib archive (libhew_std.a).
#
# Keep the Cargo output filenames out of Make's target graph for the same
# spacious-target-directory reason as libhew-debug. Cargo's own incremental
# graph makes repeated invocations cheap and authoritative.
# Use the C library built for the same guest as the runtime. A distinct
# archive name keeps -lc in live component builds on their own SDK's sysroot.
WASI_SDK_FILES = $(shell cat "$(MAKEFILE_ROOT)/scripts/wasi-sdk-files.txt")
define stage_wasi_libc
	@libdir=$$(rustc --print target-libdir --target wasm32-wasip1) && \
		cp "$$libdir/self-contained/libc.a" "$(1)/libwasi_libc.a"
	@cp "$(MAKEFILE_ROOT)/licenses/WASI-LIBC-LICENSES" "$(1)/"
endef

.PHONY: wasm-runtime-debug wasm-runtime-release stage-portable-release-libs
wasm-runtime-debug: $(XTASK_PREREQ)
	@# Every test program links a copy of these archives, and its engine
	@# compiles that copy anew. Nothing reads their debug information.
	$(WASM_UNINSTRUMENTED_ENV) CARGO_PROFILE_DEV_DEBUG=0 cargo build -p hew-runtime -p hew-std --target wasm32-wasip1 --no-default-features \
		--config 'profile.dev.package.hew-runtime.opt-level="s"'
	$(call stage_wasi_libc,$(WASM_DEBUG_DIR))
	"$(XTASK)" wasm-runtime-module --lib-dir "$(WASM_DEBUG_DIR)"

wasm-runtime-release: $(XTASK_PREREQ)
	@# The release profile's line tables serve the native compiler; the
	@# portable WASI archives have no debugger path and ship without them.
	$(WASM_UNINSTRUMENTED_ENV) CARGO_PROFILE_RELEASE_DEBUG=0 cargo build -p hew-runtime -p hew-std --target wasm32-wasip1 --no-default-features --release
	$(call stage_wasi_libc,$(WASM_RELEASE_DIR))
	"$(XTASK)" wasm-runtime-module --lib-dir "$(WASM_RELEASE_DIR)"

# Stage the platform-independent release libraries for packaging/CI transfer.
# Make owns product membership; callers choose only the destination.
PORTABLE_RELEASE_LIB_DIR := $(BUILD_DIR)/portable-release-libs
stage-portable-release-libs: wasm-runtime-release
	@rm -rf "$(PORTABLE_RELEASE_LIB_DIR)"
	@mkdir -p "$(PORTABLE_RELEASE_LIB_DIR)/wasm32-wasip1"
	@set -e; for file in $(WASI_SDK_FILES); do \
		cp "$(WASM_RELEASE_DIR)/$$file" "$(PORTABLE_RELEASE_LIB_DIR)/wasm32-wasip1/"; \
	done

# Assemble the platform-neutral release tree before platform-specific
# stripping, signing, archiving, and post-extraction smoke tests. The inputs are
# intentionally caller-selectable: release CI can package target-native and
# cross-built libraries without maintaining another copy of product membership.
RELEASE_PACKAGE_SOURCE_DIR ?= $(CURDIR)
RELEASE_PACKAGE_BIN_DIR ?= $(RELEASE_DIR)
RELEASE_PACKAGE_BIN_SUFFIX ?= $(if $(filter Windows_NT,$(OS)),.exe,)
RELEASE_PACKAGE_NATIVE_LIB ?= $(RELEASE_LIBHEW)
RELEASE_PACKAGE_NATIVE_TRIPLE ?= $(HOST_TRIPLE)
RELEASE_PACKAGE_NATIVE_LIB_NAME ?= $(LIBHEW_NAME)
RELEASE_PACKAGE_WASI_LIB_DIR ?= $(WASM_RELEASE_DIR)
RELEASE_PACKAGE_DEST ?= $(BUILD_DIR)/release-package
RELEASE_PACKAGE_LIVE_RUNTIME ?=
RELEASE_PACKAGE_COMPLETIONS ?= $(if $(filter Windows_NT,$(OS)),bash zsh fish powershell,bash zsh fish)

# `make dev-dist` produces a self-contained, host-specific development
# toolchain. The archive name is derived from the staged binary so it always
# matches `hew --version`, including the git development identity.
DEV_DIST_DIR ?= dist
DEV_DIST_STAGE_DIR ?= $(BUILD_DIR)/dev-dist-stage
DEV_DIST_PREFIX ?= hew

stage-release-package: ## Release: stage a validated distributable toolchain tree
	@sh "$(MAKEFILE_ROOT)/scripts/stage-release-package.sh" \
		--source-dir "$(RELEASE_PACKAGE_SOURCE_DIR)" \
		--bin-dir "$(RELEASE_PACKAGE_BIN_DIR)" \
		--bin-suffix "$(RELEASE_PACKAGE_BIN_SUFFIX)" \
		--native-lib "$(RELEASE_PACKAGE_NATIVE_LIB)" \
		--native-triple "$(RELEASE_PACKAGE_NATIVE_TRIPLE)" \
		--native-lib-name "$(RELEASE_PACKAGE_NATIVE_LIB_NAME)" \
		--wasi-lib-dir "$(RELEASE_PACKAGE_WASI_LIB_DIR)" \
		$(if $(RELEASE_PACKAGE_LIVE_RUNTIME),--live-runtime "$(RELEASE_PACKAGE_LIVE_RUNTIME)") \
		--destination "$(RELEASE_PACKAGE_DEST)" \
		--completion-shells "$(RELEASE_PACKAGE_COMPLETIONS)"

dev-dist: assemble-release ## Release: package the current development build as a portable .tgz
	@set -eu; \
	version="$$("$(RELEASE_HEW)" --version | sed -n 's/^hew //p')"; \
	[ -n "$$version" ] || { echo "Error: could not determine the Hew version" >&2; exit 1; }; \
	case "$$version" in *[!A-Za-z0-9.+-]*) echo "Error: unsafe Hew version: $$version" >&2; exit 1;; esac; \
	package="$(DEV_DIST_PREFIX)-v$$version-$(HOST_TRIPLE)"; \
	stage_root="$(DEV_DIST_STAGE_DIR)"; \
	stage="$$stage_root/$$package"; \
	archive="$(DEV_DIST_DIR)/$$package.tgz"; \
	rm -rf "$$stage_root"; \
	mkdir -p "$$stage_root" "$(DEV_DIST_DIR)"; \
	sh "$(MAKEFILE_ROOT)/scripts/stage-release-package.sh" \
		--source-dir "$(RELEASE_PACKAGE_SOURCE_DIR)" \
		--bin-dir "$(RELEASE_PACKAGE_BIN_DIR)" \
		--bin-suffix "$(RELEASE_PACKAGE_BIN_SUFFIX)" \
		--native-lib "$(RELEASE_PACKAGE_NATIVE_LIB)" \
		--native-triple "$(RELEASE_PACKAGE_NATIVE_TRIPLE)" \
		--native-lib-name "$(RELEASE_PACKAGE_NATIVE_LIB_NAME)" \
		--wasi-lib-dir "$(RELEASE_PACKAGE_WASI_LIB_DIR)" \
		--destination "$$stage" \
		--completion-shells "$(RELEASE_PACKAGE_COMPLETIONS)"; \
	tar -C "$$stage_root" -czf "$$archive" "$$package"; \
	printf 'Created %s\nInstall with: sudo mkdir -p /opt/hew && sudo tar -xzf %s -C /opt/hew --strip-components=1\n' "$$archive" "$$archive"

wasm-runtime: wasm-runtime-debug ## Build: WASM runtime and wire JSON/YAML/TOML archives

# Build the hew-wasm browser compiler package (requires wasm-pack).
# no-install uses an existing wasm-bindgen CLI in managed build environments.
WASM_PACK_MODE ?= normal
wasm: ## Build: build the browser WebAssembly package
	$(PYTHON) scripts/build-wasm.py hew-wasm --target web --release --mode $(WASM_PACK_MODE)

# The browser compiler package ships the release runtime. Build one unless
# HEW_NPM_RUNTIME names it.
.PHONY: npm-packages
npm-packages: $(if $(HEW_NPM_RUNTIME),,wasm-runtime-release) ## Release: build, stage and execute the npm packages together
	HEW_NPM_RUNTIME="$(or $(HEW_NPM_RUNTIME),$(abspath $(WASM_RELEASE_DIR))/hew_runtime.wasm)" node "$(MAKEFILE_ROOT)/scripts/build-npm-packages.mjs"
	node "$(MAKEFILE_ROOT)/scripts/smoke-npm-packages.mjs"

# Regenerate the typed WASM capability consumers.
wasm-capability:
	cargo run -p hew-capability-gen

# Verify the generated checker, playground, and matrix consumers are current.
wasm-capability-check: ## Check: verify manifest-owned generated outputs
	cargo run -p hew-capability-gen -- --check

# Regenerate the curated playground manifest consumed by downstream browser tooling.
playground-manifest: wasm-capability
	$(PYTHON) scripts/gen-playground-manifest.py

# Verify the checked-in playground manifest is current.
playground-manifest-check: wasm-capability-check ## Check: verify examples/playground/manifest.json is current
	$(PYTHON) scripts/gen-playground-manifest.py --check

.PHONY: syntax-data syntax-data-check editor-syntax editor-syntax-check diagnostics-docs diagnostics-docs-check
syntax-data: $(XTASK_PREREQ)
	"$(XTASK)" syntax-data --write

syntax-data-check: $(XTASK_PREREQ)
	"$(XTASK)" syntax-data --check

diagnostics-docs: $(XTASK_PREREQ) ## Generate: docs/diagnostics/README.md from compiler diagnostic enums
	"$(XTASK)" diagnostics-docs --write

LINT_GATES += diagnostics-docs-check
diagnostics-docs-check: $(XTASK_PREREQ) ## Check: docs/diagnostics/README.md matches compiler diagnostic enums
	"$(XTASK)" diagnostics-docs --check

# Each pull request writes its changelog entries in files of its own.
.PHONY: changes changes-check
changes: $(XTASK_PREREQ) ## Release: move the entries in changes/ into CHANGELOG.md and BREAKING.md
	"$(XTASK)" changes --write

LINT_GATES += changes-check
changes-check: $(XTASK_PREREQ) ## Check: validate the entries in changes/
	"$(XTASK)" changes --check

editor-syntax: syntax-data
	node tools/downstream/generate-nano.mjs
	HEW_TEXTMATE_TEMPLATE="$(MAKEFILE_ROOT)/editors/sublime/Hew.tmLanguage.json" node tools/downstream/generate-tmgrammar.mjs
	cp dist/hew.nanorc editors/nano/hew.nanorc
	cp dist/hew.tmLanguage.json editors/sublime/Hew.tmLanguage.json
	$(PYTHON) scripts/gen-emacs-mode.py --write

LINT_GATES += editor-syntax-check
editor-syntax-check: ## Check: verify editor syntax definitions match docs/syntax-data.json
	$(PYTHON) scripts/check-editor-syntax.py

sandbox-fixtures: $(XTASK_PREREQ)
	"$(XTASK)" sandbox-fixtures

sandbox-fixtures-check: $(XTASK_PREREQ) ## Check: verify sandbox VM fixture sources compile
	"$(XTASK)" sandbox-fixtures --check

# Regenerate fixture bytecode and its golden trace by running the VM. Goldens
# are never hand-edited; a review reads the trace family sequence and the final
# state. The recorder runs bridged calls with the browser WebAssembly package.
sandbox-fixtures-record: sandbox-vm-deps $(XTASK_PREREQ) $(if $(strip $(HEW_WASM_MODULE)),,wasm) ## Generate: regenerate sandbox fixture bytecode and golden traces
	npm --prefix hew-sandbox-vm run build
	"$(XTASK)" sandbox-fixtures --record

# Release dependency tools: cargo-deny 0.19.6 and cargo-about 0.9.0.
# Duplicate crate versions are not a release defect. Enforce only actionable
# licence, advisory and source policy, with no non-blocking warning backlog.
# Resolve every feature: the release archive ships optional ones, such as
# hew-live's component host in hew-live-node.
dependency-policy:
	cargo deny --all-features --locked check licenses advisories sources --deny warnings
	scripts/check-vendored-advisories.sh

# Keep the committed notice intact if licence generation fails.
licenses:
	@notice=$$(mktemp ./THIRD-PARTY-LICENSES.XXXXXX); trap 'rm -f "$$notice"' EXIT; \
	cargo about generate about.hbs --workspace --all-features --locked --fail > "$$notice" && \
	chmod 644 "$$notice" && \
	mv "$$notice" THIRD-PARTY-LICENSES

# Verify the notices for the exact locked dependency graph before publishing.
licenses-check: ## Check: verify THIRD-PARTY-LICENSES is current
	scripts/check-licenses-fresh.sh

release-checks: dependency-policy licenses-check test-install-version-resolution test-install-archive ## Release: validate dependency policy, notices and installer

# ── Derived baselines ─────────────────────────────────────────────────────
#
# Deterministic generated repository artifacts. Behavioural ratchets remain
# owned by their named test targets; they are intentionally not re-recorded by
# a generic command from observed compiler output.
baselines: node-protocol editor-syntax diagnostics-docs sandbox-bytecode wasm-capability playground-manifest licenses cabi-surface ## Generate: regenerate all deterministic generated metadata

baselines-check: version-locks-check llvm-version-check node-protocol-check syntax-data-check editor-syntax-check diagnostics-docs-check sandbox-bytecode-check wasm-capability-check playground-manifest-check sandbox-fixtures-check licenses-check cabi-surface-check ## Check: verify deterministic generated artifacts are current


# Check every tracked lock containing a local workspace package.
.PHONY: version-locks-check
version-locks-check:
	$(PYTHON) scripts/version-locks.py --check

# llvm-version.env is the LLVM pin; check llvm-sys, the inkwell feature and
# every LLVM_SYS_<ver>_PREFIX reference agree with it.
.PHONY: llvm-version-check
llvm-version-check: ## Check: verify the LLVM pin and its llvm-sys restatements agree
	$(PYTHON) scripts/lib/llvm_version.py --check

LINT_GATES += llvm-version-check

# tools/toolchain.env pins the tools outside Cargo and LLVM that
# scripts/dev-setup.sh installs; workflows that restate a version must agree.
.PHONY: toolchain-pins-check
toolchain-pins-check: ## Check: verify workflow tool versions match tools/toolchain.env
	$(PYTHON) scripts/check-toolchain-pins.py

LINT_GATES += toolchain-pins-check

# Install hew-sandbox-vm's npm dependencies, skipping the install when
# node_modules already matches package-lock.json (hash-stamped). Split out
# from sandbox-parity as its own reusable prerequisite.
sandbox-vm-deps: ## Build: install hew-sandbox-vm npm dependencies (hash-stamped)
	@set -e; \
	lock_hash=$$($(PYTHON) -c 'import hashlib, pathlib; print(hashlib.sha256(pathlib.Path("hew-sandbox-vm/package-lock.json").read_bytes()).hexdigest())'); \
	stamp=hew-sandbox-vm/node_modules/.package-lock.sha256; \
	if [ ! -d hew-sandbox-vm/node_modules ] || [ ! -f "$$stamp" ] || [ "$$lock_hash" != "$$(cat "$$stamp")" ]; then \
		echo "npm --prefix hew-sandbox-vm ci"; \
		npm --prefix hew-sandbox-vm ci; \
		printf '%s\n' "$$lock_hash" > "$$stamp"; \
	else \
		echo "hew-sandbox-vm dependencies are fresh; skipping install"; \
	fi

HEW_NATIVE_BIN ?= $(DEBUG_HEW)
SANDBOX_VM_TEST_ARGS ?=

sandbox-vm-test: sandbox-vm-deps
	npm --prefix hew-sandbox-vm run build
	HEW_NATIVE_BIN="$(HEW_NATIVE_BIN)" node --test $(SANDBOX_VM_TEST_ARGS) hew-sandbox-vm/test/*.test.mjs

# The browser host for compiled programs: unit tests (run in `preflight`),
# then every `wasi` acceptance case as a side module in real browsers
# (opt-in locally because Playwright browsers are not installed by dev-setup.sh;
# CI runs `wasm-host-browser-test` in its dedicated `wasm-host` job).
WASM_HOST_BROWSERS ?= chromium
WASM_HOST_CASES_DIR := $(BUILD_DIR)/wasm-host-cases
WASM_HOST_NODE ?= node
BROWSER_COMPILER_DIR = $(CARGO_TARGET_ROOT)/browser-compiler
.PHONY: browser-compiler browser-compiler-test browser-compiler-cases
browser-compiler: ## Build: compile the opt-in browser compiler and its web bindings
	$(PYTHON) scripts/build-wasm.py hew-browser-compiler --target web --release --mode $(WASM_PACK_MODE) --no-pack --out-dir "$(abspath $(BROWSER_COMPILER_DIR))"
	cp hew-browser-compiler/package.json hew-browser-compiler/README.md "$(BROWSER_COMPILER_DIR)/"

.PHONY: browser-compiler-host-test
browser-compiler-test: browser-compiler browser-compiler-host-test ## Test: compile and run Hew in Chromium
	CARGO_TARGET_DIR="$(CARGO_TARGET_ROOT)" timeout -k 10 120 node hew-browser-compiler/test/runner.mjs
	CARGO_TARGET_DIR="$(CARGO_TARGET_ROOT)" timeout -k 10 120 node hew-browser-compiler/test/browser.mjs "$(WASM_DEBUG_DIR)/hew_runtime.wasm"

browser-compiler-host-test: wasm-runtime-debug hew-native
	CARGO_TARGET_DIR="$(CARGO_TARGET_ROOT)" timeout -k 10 120 node hew-browser-compiler/test/runner.mjs --native
	HEW_TEST_CLI="$(abspath $(DEBUG_HEW))" HEW_TEST_RUNTIME="$(abspath $(WASM_DEBUG_DIR))/hew_runtime.wasm" timeout -k 10 400 cargo test -p hew-wasm-ir -p hew-browser-compiler -- --include-ignored

# The package as `hew pkg publish` takes it. COMPILER_PACKAGE_REV names the Git
# tag or commit its crate gets the compiler from; without it, this checkout.
COMPILER_PACKAGE_DIR ?= $(CARGO_TARGET_ROOT)/compiler-package
COMPILER_PACKAGE_REV ?=
COMPILER_PACKAGE_HEW ?= $(RELEASE_LIB_DIR)/hew
COMPILER_PACKAGE_RUNTIME ?= $(WASM_RELEASE_DIR)/hew_runtime.wasm

.PHONY: compiler-package compiler-package-test
compiler-package: $(XTASK_PREREQ) wasm-runtime-release ## Release: write the hew.compiler package for publishing
	@rm -rf "$(COMPILER_PACKAGE_DIR)/hew/compiler"
	"$(XTASK)" compiler-package --output "$(abspath $(COMPILER_PACKAGE_DIR))/hew/compiler" --runtime "$(COMPILER_PACKAGE_RUNTIME)" $(if $(COMPILER_PACKAGE_REV),--rev "$(COMPILER_PACKAGE_REV)")

compiler-package-test: hew compiler-package ## Test: compile Hew from inside a Hew program
	cd "$(COMPILER_PACKAGE_DIR)" && HEW_TEST_INSTALLED="$(abspath $(COMPILER_PACKAGE_HEW))" "$(abspath $(COMPILER_PACKAGE_HEW))" test hew/compiler/tests

browser-compiler-cases: browser-compiler wasm-runtime-debug ## Test: compile the WASI acceptance corpus in Chromium
	$(PYTHON) scripts/fuzz/acceptance_programs.py $(BROWSER_COMPILER_CASES_ARGS) > "$(CARGO_TARGET_ROOT)/browser-compiler-cases.json"
	CARGO_TARGET_DIR="$(CARGO_TARGET_ROOT)" timeout -k 10 1800 node hew-browser-compiler/test/browser.mjs "$(WASM_DEBUG_DIR)/hew_runtime.wasm" "$(CARGO_TARGET_ROOT)/browser-compiler-cases.json"

.PHONY: wasm-host-test wasm-host-cases wasm-host-browser-test
wasm-host-test: ## Test: unit-test the browser host for compiled programs
	node --test hew-wasm-host/test/*.test.mjs

wasm-host-cases: hew-native wasm-runtime-debug $(XTASK_PREREQ)
	"$(XTASK)" wasm-host-cases --hew "$(DEBUG_HEW)" --out $(WASM_HOST_CASES_DIR) $(WASM_HOST_CASES_ARGS)

wasm-host-browser-test: wasm-host-cases ## Test: run every wasi acceptance case as a side module in browsers (opt-in; needs Playwright)
	npm --prefix hew-wasm-host ci --ignore-scripts
	@set -e; for browser in $(WASM_HOST_BROWSERS); do \
		$(WASM_HOST_NODE) hew-wasm-host/test/browser.mjs --runtime "$(WASM_DEBUG_DIR)/hew_runtime.wasm" \
			--cases $(WASM_HOST_CASES_DIR)/cases.json --browser $$browser; \
	done

# The tests of the browser compiler package need Node and the built VM. The
# generic nextest runs leave its integration tests out and these targets own
# them. CI builds the programs once with `browser-tests-archive` and points
# BROWSER_TESTS_ARCHIVE at the result.
BROWSER_TESTS_ARCHIVE ?=
BROWSER_TESTS_FROM = $(if $(BROWSER_TESTS_ARCHIVE),--archive-file "$(BROWSER_TESTS_ARCHIVE)" --extract-to "$(CURDIR)" --extract-overwrite --workspace-remap "$(CURDIR)",-p hew-wasm $(HOST_BUILD_ARGS))
RUN_BROWSER_TESTS = $(TEST_RUN_ENV) cargo nextest run --profile browser $(BROWSER_TESTS_FROM) --no-fail-fast --no-tests fail
.PHONY: browser-tests-archive
browser-tests-archive:
	$(TEST_RUN_ENV) cargo nextest archive --profile browser -p hew-wasm $(HOST_BUILD_ARGS) --archive-file "$(BROWSER_TESTS_ARCHIVE)"

# Tests that need no native Hew.
PLAYGROUND_TESTS := kind(lib) | binary(v05_wasm_coverage) | binary(sandbox_actor_package) \
	| binary(sandbox_embedded_std) | binary(sandbox_spread_profile) | binary(sandbox_project)

# Native Hew <-> sandbox VM parity harness. The local browser package supplies
# the same codec bridge used by the VM.
SANDBOX_PARITY_SKIP_PLAYGROUND ?= 0
SANDBOX_PARITY_TESTS = $(if $(filter 1,$(SANDBOX_PARITY_SKIP_PLAYGROUND)),not ($(PLAYGROUND_TESTS)),all())
SANDBOX_PARITY_ARGS ?=
sandbox-parity: hew-native sandbox-vm-deps $(if $(strip $(HEW_WASM_MODULE)),,wasm) ## Test: native `hew run` against sandbox VM parity harness
	npm --prefix hew-sandbox-vm run build
	$(RUN_BROWSER_TESTS) --filterset '$(SANDBOX_PARITY_TESTS)' $(SANDBOX_PARITY_ARGS)

# Browser analysis and source-to-VM execution need Node and the built VM, but
# not LLVM. Native comparisons run with the complete package in sandbox-parity.
playground-check: playground-manifest-check sandbox-vm-deps $(if $(strip $(HEW_WASM_MODULE)),,wasm) ## Build: test and build the playground package
	npm --prefix hew-sandbox-vm run build
	$(RUN_BROWSER_TESTS) --filterset '$(PLAYGROUND_TESTS)'
	node --test hew-wasm/tests/project_wasm.mjs

# Run the curated examples through the actual WASI runner. Fail if the
# selector ever stops matching the test that consumes the manifest.
playground-wasi-check: wasm-runtime hew-native ## Test: curated playground manifest under the WASI runtime
	$(TEST_RUN_ENV) cargo nextest run -p hew-cli --test wasi_run_e2e --no-tests fail -E 'test(/^curated_playground::/)'

.PHONY: wasi-actor-drain-check wasi-actor-lifecycle-check
# The raw actor-set ABI is not a Hew source declaration. Exercise it directly
# on the guest driver, using the same runner as local Linux CI.
wasi-actor-drain-check: export CARGO_TARGET_WASM32_WASIP1_RUNNER ?= wasmtime run
wasi-actor-drain-check: ## Test: drive the raw actor-set drain ABI on WASI
	$(WASM_UNINSTRUMENTED_ENV) $(TEST_RUN_ENV) cargo nextest run -p hew-runtime \
		--no-default-features --target wasm32-wasip1 --test actor_drain \
		--no-tests fail -E 'test(=drain_set_on_driver)'

# Actor and task cases share the native acceptance manifests. The WASI
# runner shards them and checks both optimization levels.
wasi-actor-lifecycle-check: wasm-runtime hew-native wasi-actor-drain-check ## Test: native and WASI actor lifecycle behaviour
	$(TEST_RUN_ENV) cargo nextest run -p hew-cli --test wasi_run_e2e --no-tests fail -E 'test(/^wasi_manifest_shard_/) | test(/^(actor_|supervised_|stack_overflow_)/)'

# Standard per-branch gate: validate workflow syntax locally, then run the lint
# graph, tooling tests, browser-host Node unit tests, compiler measurements and
# the three Make-owned Linux test groups used by hosted CI. One Make graph lets
# shared prerequisites build once instead of being replanned by recursive
# invocations. Hosted CI invokes the named groups directly; `wasm-host-browser-test`
# stays opt-in locally because Playwright Chromium/WebKit browsers are provisioned
# only in CI's `wasm-host` job.
.NOTPARALLEL: preflight
pre-push: ## Check: what the pre-push hook checks: commit messages, formatting, Clippy and seeds
	@bash scripts/pre-push-ci-preflight.sh </dev/null

preflight: actionlint lint test-tooling wasm-host-test ci-shard-1 ci-shard-2 ci-shard-3 ## Develop: run unconditional local branch gates
	@:

.PHONY: ci-shard-1 ci-shard-2 ci-shard-3 test-tooling lint-rust lint-source
# Production Wasm lifecycle qualification remains in release-gate.yml until
# emission from verified semantics is implemented (#3368). Its native Rust
# lifecycle tests already run in the workspace suite; source ownership cases
# run through core acceptance and safety.
ci-shard-1: observe-functional-test test-cabi wasi-actor-drain-check \
	core-acceptance test-doc-examples test-pkg-import test-runtime-unit \
	o2-differential-selftest

ci-shard-2: libhew-link-race-test test \
	test-actor-leak-counterfactual \
	compile-determinism-verify compile-determinism-selftest \
	stdlib-user-build-clean stdlib-errno-gate \
	test-extern-bytes test-host-client

ci-shard-3: mqtt-broker-e2e sandbox-vm-test sandbox-parity \
	test-package-install \
	hew-check-all

# ── Local Linux CI-parity harness ────────────────────────────────────────────
# Runs the GitHub Actions `Build & test (Linux)` job on a NATIVE x86_64 Linux
# host over ssh — the faithful, fast local parity. Docker on Apple Silicon is a
# dead end here (qemu segfaults rustc; arm64 containers diverge from CI on the
# ppv-lite86 SIMD path and the ARM64 LLVM tarball). See scripts/ci-local-linux.sh
# and the parity principle in docs/internal/engineering-invariants.md.
#
#   make ci-local-linux CI_LINUX_HOST=user@host                   # full Linux job
#   make ci-local-linux CI_LINUX_HOST=user@host STEP=core-acceptance
#   STEP ∈ { all preflight lint ci-shard-1 ci-shard-2 ci-shard-3
#            core-acceptance test-pkg-import test-hew-ratchet sandbox-parity }
#
# The host must provide CI's toolchain (LLVM via LLVM_SYS_<ver>_PREFIX, the pinned
# Rust toolchain, cargo-nextest, wasmtime). Override the remote LLVM prefix with
# HEW_CI_LLVM_PREFIX for byte-faithful parity against CI's upstream LLVM tarball.
STEP ?= all

ci-local-linux: ## Develop: run the Linux CI job on a native Linux host over ssh (CI_LINUX_HOST=...)
	@test -n "$(CI_LINUX_HOST)" || { echo "error: set CI_LINUX_HOST=<user@host> (a native x86_64 Linux box)"; exit 2; }
	STEP="$(STEP)" CI_LINUX_HOST="$(CI_LINUX_HOST)" scripts/ci-local-linux.sh

fuzz-corpus: ## Develop: regenerate ignored cargo-fuzz corpora from fixtures and examples
	scripts/fuzz/hydrate-corpus.sh

# Explicit replay of raw libFuzzer inputs. Stable regression programs run in
# core-acceptance; arbitrary fuzz inputs use bounded process isolation here.
FUZZ_CORPUS_DIR ?= hew-parser/fuzz/corpus
fuzz-oracle: hew-native ## Develop: run the fuzz corpus through the compiler oracle
	$(PYTHON) scripts/fuzz/run-oracle.py --hew "$(DEBUG_HEW)" --corpus "$(FUZZ_CORPUS_DIR)" --timeout 30

fuzz-oracle-selftest:
	$(PYTHON) scripts/fuzz/test_run_oracle.py

# Differential execution of generated programs: native O0 and O2, WASI under
# wasmtime, the browser compiler and the sandbox VM must agree with each other and with the
# generator's model. Seeds name the same programs on every host; a libFuzzer
# corpus of fuzz_parity_gen inputs replays with FUZZ_PARITY_SOURCE="--corpus DIR".
# Without wasmtime, drop wasi from FUZZ_PARITY_ENGINES.
FUZZ_PARITY_SEEDS ?= 0..1000
FUZZ_PARITY_SOURCE ?= --seeds $(FUZZ_PARITY_SEEDS)
FUZZ_PARITY_ENGINES ?= native-O0,native-O2,wasi,vm,browser
FUZZ_PARITY_ARGS ?=
fuzz-parity: hew-native $(if $(findstring wasi,$(FUZZ_PARITY_ENGINES)),wasm-runtime) $(if $(or $(findstring browser,$(FUZZ_PARITY_ENGINES)),$(findstring side,$(FUZZ_PARITY_ENGINES))),browser-compiler wasm-runtime-debug) $(if $(findstring vm,$(FUZZ_PARITY_ENGINES)),sandbox-vm-deps $(if $(strip $(HEW_WASM_MODULE)),,wasm)) ## Develop: compare native, WASI, browser and sandbox VM execution
ifneq ($(findstring vm,$(FUZZ_PARITY_ENGINES)),)
	npm --prefix hew-sandbox-vm run build
endif
	cargo build -p hew-parity-gen --bin parity_gen
	CARGO_TARGET_DIR="$(CARGO_TARGET_ROOT)" $(PYTHON) scripts/fuzz/run-parity.py --hew "$(DEBUG_HEW)" --generator "$(DEBUG_DIR)/parity_gen" \
		$(FUZZ_PARITY_SOURCE) --engines $(FUZZ_PARITY_ENGINES) $(FUZZ_PARITY_ARGS)

# Replay compiled behaviour with the same public web package used by the editor.
.PHONY: browser-parity browser-parity-run
BROWSER_PARITY_PROOF ?= full
browser-parity: hew-native wasm-runtime-debug browser-compiler $(if $(filter full,$(BROWSER_PARITY_PROOF)),sandbox-vm-deps wasm) ## Test: compare generated and existing Hew programs across engines
	cargo build -p hew-parity-gen --bin parity_gen
	npm --prefix hew-wasm-host ci --ignore-scripts
	$(MAKE) browser-parity-run

BROWSER_PARITY_ARGS ?=
browser-parity-run:
ifeq ($(BROWSER_PARITY_PROOF),full)
	npm --prefix hew-sandbox-vm run build
endif
	CARGO_TARGET_DIR="$(CARGO_TARGET_ROOT)" timeout -k 10 5400 $(PYTHON) scripts/fuzz/run-parity.py \
		--hew "$(DEBUG_HEW)" --generator "$(DEBUG_DIR)/parity_gen" --proof $(BROWSER_PARITY_PROOF) \
		--json "$(CARGO_TARGET_ROOT)/browser-parity.json" $(if $(filter full,$(BROWSER_PARITY_PROOF)),--chromium "$(CARGO_TARGET_ROOT)/browser-parity-cases.json") $(BROWSER_PARITY_ARGS)
ifeq ($(BROWSER_PARITY_PROOF),full)
	CARGO_TARGET_DIR="$(CARGO_TARGET_ROOT)" timeout -k 10 2700 node hew-browser-compiler/test/browser.mjs "$(WASM_DEBUG_DIR)/hew_runtime.wasm" "$(CARGO_TARGET_ROOT)/browser-parity-cases.json"
endif

# Bounded libFuzzer smoke: nightly-only (see .github/workflows/nightly-sanitizers.yml).
# A per-PR fuzz run is nondeterministic (a corpus mutation can trip one run
# and not the next), so this stays off ci.yml. Self-provisioning mirrors
# structural-lint: the toolchain install is a prerequisite of the gate
# target, not a separate manual step, and it is idempotent.
FUZZ_SMOKE_MAX_TOTAL_TIME ?= 120

fuzz-smoke-bootstrap-install:
	bash scripts/fuzz/smoke-bootstrap.sh

fuzz-smoke: fuzz-smoke-bootstrap-install
	FUZZ_SMOKE_MAX_TOTAL_TIME="$(FUZZ_SMOKE_MAX_TOTAL_TIME)" bash scripts/fuzz/run-smoke.sh

# The runtime fuzz seeds come from the runtime's own encoders. Rewrite them
# with HEW_FUZZ_WRITE_SEEDS=1 after a wire change.
fuzz-seeds-check: ## Check: runtime fuzz seeds and dictionaries match the encoders
	cargo test --manifest-path hew-runtime/fuzz/Cargo.toml --test seeds

bootstrap: install-hooks

install-hooks:
	@common_git_dir="$(COMMON_GIT_DIR)"; \
	pre_commit_dir="$$common_git_dir/hooks/pre-commit.d"; \
	pre_push_dir="$$common_git_dir/hooks/pre-push.d"; \
	mkdir -p "$$pre_commit_dir" "$$pre_push_dir"; \
	format_link_target="../../../scripts/pre-commit-fmt.sh"; \
	preflight_link_target="../../../scripts/pre-push-ci-preflight.sh"; \
	wrote_links=""; \
	skipped_links=""; \
	dispatcher_summary=""; \
	if [ -L "$$pre_commit_dir/format" ] && [ "$$(readlink "$$pre_commit_dir/format")" = "$$format_link_target" ]; then \
		skipped_links="$$skipped_links\n  - $$pre_commit_dir/format -> $$format_link_target"; \
	else \
		ln -sfn "$$format_link_target" "$$pre_commit_dir/format"; \
		wrote_links="$$wrote_links\n  - $$pre_commit_dir/format -> $$format_link_target"; \
	fi; \
	if [ -L "$$pre_push_dir/ci-preflight" ] && [ "$$(readlink "$$pre_push_dir/ci-preflight")" = "$$preflight_link_target" ]; then \
		skipped_links="$$skipped_links\n  - $$pre_push_dir/ci-preflight -> $$preflight_link_target"; \
	else \
		ln -sfn "$$preflight_link_target" "$$pre_push_dir/ci-preflight"; \
		wrote_links="$$wrote_links\n  - $$pre_push_dir/ci-preflight -> $$preflight_link_target"; \
	fi; \
	hooks_path="$$(git config --global --get core.hooksPath 2>/dev/null; status=$$?; if [ $$status -eq 0 ]; then :; elif [ $$status -eq 1 ]; then printf ''; else exit $$status; fi)"; \
	if [ -z "$$hooks_path" ]; then \
		for hook_name in pre-commit pre-push; do \
			hook_path="$$common_git_dir/hooks/$$hook_name"; \
			hook_dir="$$common_git_dir/hooks/$$hook_name.d"; \
			if [ -e "$$hook_path" ] || [ -L "$$hook_path" ]; then \
				dispatcher_summary="$$dispatcher_summary\n  - $$hook_path (skipped: already exists)"; \
				continue; \
			fi; \
			{ \
				printf '%s\n' '#!/usr/bin/env bash'; \
				printf '%s\n' 'set -Eeuo pipefail'; \
				printf '%s\n' 'hook_name="$$(basename "$$0")"'; \
				printf '%s\n' 'hook_dir="$$(dirname "$$0")/$${hook_name}.d"'; \
				printf '%s\n' 'if [ ! -d "$$hook_dir" ]; then'; \
				printf '%s\n' '    exit 0'; \
				printf '%s\n' 'fi'; \
				printf '%s\n' 'for hook in "$$hook_dir"/*; do'; \
				printf '%s\n' '    [ -e "$$hook" ] || continue'; \
				printf '%s\n' '    [ -x "$$hook" ] || continue'; \
				printf '%s\n' '    "$$hook" "$$@"'; \
				printf '%s\n' 'done'; \
			} >"$$hook_path"; \
			chmod +x "$$hook_path"; \
			dispatcher_summary="$$dispatcher_summary\n  - $$hook_path (created fallback dispatcher)"; \
		done; \
	else \
		dispatcher_summary="$$dispatcher_summary\n  - skipped fallback dispatcher install (core.hooksPath=$$hooks_path)"; \
	fi; \
	echo "==> install-hooks summary"; \
	echo "Common git dir: $$common_git_dir"; \
	if [ -n "$$wrote_links" ]; then \
		echo "Symlinks written:"; \
		printf '%b\n' "$$wrote_links"; \
	else \
		echo "Symlinks written: none"; \
	fi; \
	if [ -n "$$skipped_links" ]; then \
		echo "Symlinks already correct:"; \
		printf '%b\n' "$$skipped_links"; \
	else \
		echo "Symlinks already correct: none"; \
	fi; \
	echo "Dispatcher status:"; \
	printf '%b\n' "$$dispatcher_summary"

# Build the native debug artifacts requested by `make assemble` in one Cargo graph.
# Individual targets remain separate for focused development builds, but running
# their Cargo commands concurrently through `assemble` just serializes on the
# shared target directory lock and re-plans overlapping dependency closures.
.PHONY: assemble-host-debug
assemble-host-debug:
	cargo build -p hew-lib -p hew-cli $(CARGO_TARGET_FLAG)

# Create symlinks from build/ into the real output locations.
# This gives you one stable directory to point PATH at during development.
assemble: require-host-cargo-target | hew assemble-host-debug libhew-cross-release-lib wasm-runtime ## Build: assemble native, debug, cross-target and WASI artifacts
	$(STAGE_CHECK_DEST)
	@rm -rf "$(BUILD_DIR)/bin" "$(BUILD_DIR)/lib"
	@mkdir -p "$(BUILD_DIR)/bin" "$(BUILD_DIR)/lib"
	@# Compiler drivers: keep the supported release-lib launcher stable while
	@# exposing the debug compiler under its explicit debug name.
	@ln -sfn "$(LINK_UP2)$(RELEASE_LIB_HEW)"              "$(BUILD_DIR)/bin/hew$(EXE_SUFFIX)"
	@ln -sfn "$(LINK_UP2)$(DEBUG_HEW)"                    "$(BUILD_DIR)/bin/hew-debug$(EXE_SUFFIX)"
	@# Combined Hew library (runtime + all stdlib packages)
	@ln -sfn "$(LINK_UP2)$(RELEASE_LIBHEW)"     "$(BUILD_DIR)/lib/$(LIBHEW_NAME)"
	$(call STAGE_SHARED_RUNTIME,$(RELEASE_LIB_DIR))
	@# WASM runtime, standard library and WASI libc (symlink if built)
	@for lib in $(WASI_SDK_FILES); do \
		if [ -f "$(WASM_DEBUG_DIR)/$$lib" ]; then \
			mkdir -p "$(BUILD_DIR)/lib/wasm32-wasip1"; \
			ln -sfn "$(LINK_UP3)$(WASM_DEBUG_DIR)/$$lib" \
				"$(BUILD_DIR)/lib/wasm32-wasip1/$$lib"; \
		fi; \
	done
	@# Native per-triple lib symlinks — mirrors the wasm32-wasip1 pattern,
	@# keeps the host lib under lib/<triple>/ on Linux and Darwin, and lets
	@# Darwin same-OS cross-arch linking pick up prebuilt libhew.a slices.
	@for triple in $(NATIVE_LIB_TRIPLES); do \
		[ -n "$$triple" ] || continue; \
		lib_path=""; \
		if [ -f "$(CARGO_TARGET_ROOT)/$$triple/release-lib/libhew_native.a" ]; then \
			lib_path="$(CARGO_TARGET_ROOT)/$$triple/release-lib/libhew_native.a"; \
		elif [ "$$triple" = "$(HOST_TRIPLE)" ] && [ -f "$(RELEASE_LIBHEW)" ]; then \
			lib_path="$(RELEASE_LIBHEW)"; \
		else \
			continue; \
		fi; \
		mkdir -p "$(BUILD_DIR)/lib/$$triple"; \
		ln -sfn "$(LINK_UP3)$$lib_path" "$(BUILD_DIR)/lib/$$triple/$(LIBHEW_NAME)"; \
	done
	@# Keep the complete nested standard library available from the staged tree.
	$(STAGE_STD)
	@echo "build/ assembled (release-lib compiler, debug support tools). Add to PATH:"
	@echo "  export PATH=\"$(CURDIR)/$(BUILD_DIR)/bin:\$$PATH\""

# ── Release build ───────────────────────────────────────────────────────────

# Host release product. Other release gates and scripts consume this target
# instead of repeating its Cargo package/profile selection.
.PHONY: release-compiler release-host
# Full LTO exhausted the 14 GiB FreeBSD builder. Bound concurrent ThinLTO
# work for the compiler only. The shipped archive has its own profile.
RELEASE_COMPILER_FLAGS = $(if $(filter x86_64-unknown-freebsd,$(HOST_TRIPLE)),--config 'profile.release.lto="thin"' --jobs 2)
release-compiler: require-host-cargo-target
	cargo build -p hew-cli -p hew-live --bins --release $(CARGO_TARGET_FLAG) $(RELEASE_COMPILER_FLAGS)

release-host: release-compiler
	$(RELEASE_LIB_BUILD) "$(RELEASE_LIBHEW)" -- cargo build -p hew-lib --profile release-lib $(CARGO_TARGET_FLAG)

# Build everything in release mode and repoint the build/ symlinks. Cargo's
# workspace config owns platform defaults while allowing caller overrides.
release: assemble-release test-release-lib-link ## Release: build optimized release artifacts
	@:

# Validate release builds on all supported platforms before tagging.
# Runs linux locally first (fail-fast), then remote platforms in parallel.
#   make pre-release                    — all platforms
#   make pre-release PLATFORMS="linux"  — linux only
pre-release: release-checks ## Release: build and validate a release candidate on requested platforms
	scripts/pre-release-validate.sh $(PLATFORMS)

# Build the staged source tree the Windows validator builds from
# (scripts/windows-release-build.ps1 runs `cargo build` itself; it needs
# Cargo.toml/Cargo.lock and every crate, not compiled artifacts). Archives
# the committed HEAD tree, so uncommitted changes are not included.
windows-release-candidate:
	@mkdir -p target
	git archive --format=tar.gz -o target/hew-windows-candidate.tar.gz HEAD
	@echo "Wrote target/hew-windows-candidate.tar.gz from $$(git rev-parse HEAD)"

# Build the reusable language and API reference consumed by publishing systems.
DOCS_HEW ?= $(RELEASE_DIR)/hew
DOCS_OUTPUT_DIR ?= $(CARGO_TARGET_ROOT)/doc
DOCS_VERSION ?=
DOCS_STD_SOURCE ?= std/
DOCS_LANGUAGE_SOURCE ?= docs/language/
DOCS_STABLE_REF ?=

build-docs-reference: ## Release: generate the versioned language and API reference
	@test -f "$(DOCS_HEW)" \
		|| { echo "Error: docs compiler not found at $(DOCS_HEW)."; exit 1; }
	@set -eu; \
	version="$(DOCS_VERSION)"; \
	if [ -z "$$version" ]; then \
		version="$$("$(DOCS_HEW)" --version | sed -n 's/^hew //p')"; \
	fi; \
	[ -n "$$version" ] || { echo "Error: could not determine the Hew version" >&2; exit 1; }; \
	if [ -n "$(DOCS_STABLE_REF)" ]; then \
		$(PYTHON) scripts/check-doc-source-fidelity.py \
			--stable-ref "$(DOCS_STABLE_REF)" \
			--candidate-std "$(DOCS_STD_SOURCE)"; \
	fi; \
	"$(DOCS_HEW)" doc "$(DOCS_STD_SOURCE)" "$(DOCS_LANGUAGE_SOURCE)" \
		--site-config docs/docs-site.toml \
		--site-version "$$version" \
		--output-dir "$(DOCS_OUTPUT_DIR)"
	$(PYTHON) scripts/check-reference-links.py "$(DOCS_OUTPUT_DIR)"

PACKAGED_SDK_ARCHIVE ?=
PACKAGED_SDK_DEBUG_ARCHIVE ?=
PACKAGED_SDK_RESULTS ?= build/packaged-sdk-acceptance
PACKAGED_SDK_EXPERIMENTAL_LIVE ?= 0
test-packaged-sdk: ## Release: execute SDK source/ABI contracts (PACKAGED_SDK_ARCHIVE=...)
	$(PYTHON) scripts/test-packaged-sdk.py --archive "$(PACKAGED_SDK_ARCHIVE)" --output "$(PACKAGED_SDK_RESULTS)" $(if $(PACKAGED_SDK_DEBUG_ARCHIVE),--debug-archive "$(PACKAGED_SDK_DEBUG_ARCHIVE)") $(if $(filter 1,$(PACKAGED_SDK_EXPERIMENTAL_LIVE)),--experimental-live)

# Prove the shipped archive can link a real Rust staticlib through the public
# `hew build --link-lib` interface. Rust controls archive member names, so the
# behavioural consumer proof is more stable than inspecting `ar t` output.
test-release-lib-link: release-host
ifeq ($(OS),Windows_NT)
	@powershell -NoProfile -ExecutionPolicy Bypass -File "$(CURDIR)/scripts/test-release-lib-link.ps1" -Hew "$(RELEASE_HEW)" -Archive "$(RELEASE_LIBHEW)"
else
	@"$(CURDIR)/scripts/test-release-lib-link.sh" --hew "$(RELEASE_HEW)" --archive "$(RELEASE_LIBHEW)"
endif

# Assemble build/ with release symlinks.
assemble-release: require-host-cargo-target release-host libhew-cross-release-lib wasm-runtime-release
	$(STAGE_CHECK_DEST)
	@rm -rf "$(BUILD_DIR)/bin" "$(BUILD_DIR)/lib"
	@mkdir -p "$(BUILD_DIR)/bin" "$(BUILD_DIR)/lib"
	@ln -sfn "$(LINK_UP2)$(RELEASE_HEW)"              "$(BUILD_DIR)/bin/hew$(EXE_SUFFIX)"
	@# Combined Hew library (runtime + all stdlib packages), from the non-LTO
	@# release-lib profile — never the fat-LTO target/release archive.
	@ln -sfn "$(LINK_UP2)$(RELEASE_LIBHEW)"     "$(BUILD_DIR)/lib/$(LIBHEW_NAME)"
	$(call STAGE_SHARED_RUNTIME,$(RELEASE_DIR))
	@for lib in $(WASI_SDK_FILES); do \
		if [ -f "$(WASM_RELEASE_DIR)/$$lib" ]; then \
			mkdir -p "$(BUILD_DIR)/lib/wasm32-wasip1"; \
			ln -sfn "$(LINK_UP3)$(WASM_RELEASE_DIR)/$$lib" \
				"$(BUILD_DIR)/lib/wasm32-wasip1/$$lib"; \
		fi; \
	done
	@# Native per-triple lib symlinks — mirrors the wasm32-wasip1 pattern.
	@for triple in $(NATIVE_LIB_TRIPLES); do \
		[ -n "$$triple" ] || continue; \
		lib_path=""; \
		if [ -f "$(CARGO_TARGET_ROOT)/$$triple/release-lib/libhew_native.a" ]; then \
			lib_path="$(CARGO_TARGET_ROOT)/$$triple/release-lib/libhew_native.a"; \
		elif [ "$$triple" = "$(HOST_TRIPLE)" ] && [ -f "$(RELEASE_LIBHEW)" ]; then \
			lib_path="$(RELEASE_LIBHEW)"; \
		else \
			continue; \
		fi; \
		mkdir -p "$(BUILD_DIR)/lib/$$triple"; \
		ln -sfn "$(LINK_UP3)$$lib_path" "$(BUILD_DIR)/lib/$$triple/$(LIBHEW_NAME)"; \
	done
	$(STAGE_STD)
	@echo "build/ assembled (release)."

# ── Tests ───────────────────────────────────────────────────────────────────

.PHONY: nextest-archive nextest-plan-inventory test-weighted
# The programs that the archive holds, as a nextest filterset without tests.
NEXTEST_ARCHIVE_PROGRAMS ?= not (package(hew-wasm) - kind(lib))
nextest-archive:
	@mkdir -p "$(CARGO_TARGET_ROOT)"
	$(TEST_RUN_ENV) cargo nextest archive $(NEXTEST_BUILD_ARGS) $(NEXTEST_WORKSPACE_SELECTION_ARGS) --filterset '$(NEXTEST_ARCHIVE_PROGRAMS)' --archive-file "$(NEXTEST_ARCHIVE)"

# The tests a change needs, as a nextest filterset. The test-plan program in
# hew-testutil chooses it; the default is every test.
NEXTEST_PLAN ?= all()
ifdef NEXTEST_SKIP_PORTABLE
NEXTEST_PLAN := ($(NEXTEST_PLAN)) - ($(NEXTEST_PORTABLE))
endif
# A shard runs the shared archive's tests over installed test artefacts.
NEXTEST_PLAN_SELECTION = --profile ci --binaries-metadata "$(NEXTEST_BINARIES)"
NEXTEST_SHARD_TEST_ARGS = -o test-artifacts NEXTEST_USE_BINARIES=1
# CI sets NEXTEST_LIST_RUNNER to a command that explains a listing that hangs.
NEXTEST_LIST_RUNNER ?=
nextest-plan-inventory:
	@mkdir -p "$(CARGO_TARGET_ROOT)"
	@$(TEST_RUN_ENV) $(NEXTEST_LIST_RUNNER) cargo nextest list $(NEXTEST_PLAN_SELECTION) --filterset '$(NEXTEST_PLAN)' --message-format json > "$(NEXTEST_PLAN_INVENTORY)"

# The strict form requires every test to pass, as release qualification does.
.PHONY: test-weighted-strict
test-weighted: NEXTEST_SHARD_TARGET = test
test-weighted-strict: NEXTEST_SHARD_TARGET = test-strict
test-weighted test-weighted-strict: nextest-plan-inventory
	@filter="$$($(PYTHON) scripts/ci-shards.py nextest "$(NEXTEST_SHARD)" "$(NEXTEST_PLAN_INVENTORY)" --shards "$(NEXTEST_SHARDS)")" && \
		$(MAKE) $(NEXTEST_SHARD_TEST_ARGS) $(NEXTEST_SHARD_TARGET) NEXTEST_WORKSPACE_FILTER="($(NEXTEST_PLAN)) & ($$filter)"

# Compares the working tree, untracked files included, with the point where
# the branch left AFFECTED_BASE.
AFFECTED_BASE ?= origin/main
AFFECTED_PLAN = $(CARGO_TARGET_ROOT)/test-plan
.PHONY: test-affected
test-affected: ## Test: run the workspace tests this branch's changes can affect
	@mkdir -p "$(CARGO_TARGET_ROOT)"
	@set -e; \
		base="$$(git merge-base "$(AFFECTED_BASE)" HEAD)"; \
		{ git diff --no-renames --name-only "$$base"; git ls-files --others --exclude-standard; } | \
			cargo run --quiet -p hew-testutil --bin test-plan -- paths > "$(AFFECTED_PLAN)"; \
		filter="$$(sed -n 's/^nextest=//p' "$(AFFECTED_PLAN)")"; \
		if [ -n "$$filter" ]; then $(MAKE) test NEXTEST_WORKSPACE_FILTER="$$filter" \
			NEXTEST_WORKSPACE_EXCLUDE="$$(sed -n 's/^unused_crates=//p' "$(AFFECTED_PLAN)")"; \
		else echo "No workspace test covers these changes."; fi; \
		for lane in acceptance:core-acceptance suites:test-hew-ratchet corpus:hew-check-all docs:test-doc-examples; do \
			if grep -qx "$${lane%%:*}=true" "$(AFFECTED_PLAN)"; then echo "CI will also run: make $${lane#*:}"; fi; \
		done

# Build the combined runtime+stdlib static lib, the native runtime staticlib,
# and the WASM runtime before running the full workspace test suite.  Several
# hew-cli integration tests (eval_e2e, eval_wasm_*) call `hew eval` which needs
# both libs at link time.
# The WASM runtime (libhew_runtime.a for wasm32-wasip1) is required by the
# wasm32-wasi eval tests even when they are expected to fail before codegen:
# the linker library search runs before the fast-typecheck diagnostic path,
# so a missing staticlib causes an unrelated error that aborts those tests.
# `runtime` builds the *native* libhew_runtime.a that the hew-codegen-rs coro
# substrate execution tests link directly.  `cargo test`/`nextest` build only
# hew-runtime's rlib, never its staticlib, so without this prereq a stale
# cached archive (e.g. one predating the hew_cont_* continuation substrate)
# would be linked against freshly-emitted coro objects and fail with
# undefined-symbol errors on a target dir carried across commits.
test: test-artifacts ## Test: run the ratcheted Rust workspace test suite
	@rm -f "$(NEXTEST_JUNIT)" "$(NEXTEST_RATCHET_JUNIT)" "$(NEXTEST_FULL_INVENTORY)" "$(NEXTEST_SELECTED_INVENTORY)"
	@if grep -qE '^[[:space:]]*[^[:space:]#]' tests/expected-failures.tsv; then \
		$(if $(XTASK_PREREQ),cargo build -p xtask --target-dir "$(XTASK_TARGET_DIR)" || exit $$?;) \
		$(NEXTEST_PREPARE_FULL_INVENTORY) || exit $$?; \
		$(NEXTEST_PREPARE_SELECTED_INVENTORY) || exit $$?; \
		status=0; \
		$(TEST_RUN_ENV) cargo nextest run $(NEXTEST_WORKSPACE_ARGS) || status=$$?; \
		"$(XTASK)" ratchet check \
			--suite nextest \
			--junit "$(NEXTEST_JUNIT)" \
			--output "$(NEXTEST_RATCHET_JUNIT)" \
			--platform "$(NEXTEST_PLATFORM)" \
			--runner-exit "$$status" $(NEXTEST_RATCHET_INVENTORY_ARGS); \
	else \
		status=0; \
		$(TEST_RUN_ENV) cargo nextest run $(NEXTEST_WORKSPACE_ARGS) || status=$$?; \
		if [ -f "$(NEXTEST_JUNIT)" ]; then cp "$(NEXTEST_JUNIT)" "$(NEXTEST_RATCHET_JUNIT)"; fi; \
		exit $$status; \
	fi

test-strict: test-artifacts ## Test: run the Rust workspace test suite with no known failures
	@rm -f "$(NEXTEST_JUNIT)" "$(NEXTEST_RATCHET_JUNIT)" "$(NEXTEST_FULL_INVENTORY)" "$(NEXTEST_SELECTED_INVENTORY)"
	$(TEST_RUN_ENV) cargo nextest run $(NEXTEST_WORKSPACE_ARGS)

# Explore schedules instead of loading the host: each repeat runs the programs
# a test compiles on the deterministic driver under another seed. A failure
# names its seed, and SEED=0x.. replays it.
# FILTER is a nextest filter expression over hew-cli's tests.
FILTER ?=
SCHEDULES ?=
SEED ?=
.PHONY: test-schedules
test-schedules: hew-native $(XTASK_PREREQ) ## Test: repeat FILTER='test(name)' under SCHEDULES=50 seeds; SEED=0x.. replays one
	@test -n '$(value FILTER)' || { echo "usage: make test-schedules FILTER='test(name)' [SCHEDULES=N] [SEED=S]" >&2; exit 2; }
	$(TEST_RUN_ENV) $(XTASK) test-schedules $(if $(SCHEDULES),--count $(SCHEDULES)) \
		$(if $(SEED),--seed $(SEED)) -- -p hew-cli -E '$(value FILTER)'

# Actor-box balance counterfactual: the runtime's shutdown sweep must report a
# deliberately skipped free. The leak oracles themselves run in the workspace
# nextest suite (leaks(1) and the poisoned allocator on macOS).
.PHONY: test-actor-leak-counterfactual
test-actor-leak-counterfactual: hew-native ## Test: actor leak-balance check fails on a deliberately leaked actor
	HEW_BIN="$(DEBUG_HEW)" scripts/tests/test_actor_leak_oracle_counterfactual.sh

# The C-ABI crate, run on its own.
#
# Every workspace-wide nextest invocation excludes hew-cabi: its `#[cfg(test)]`
# runtime stubs re-`#[no_mangle]` symbols hew-runtime also defines, so a
# workspace test binary that links both fails at link time. That exclusion is a
# link workaround, not a coverage decision -- but for a long time nothing ran
# the crate afterwards, so the FFI ownership contract's own tests executed on
# developer machines only. This target is that missing half; every job carrying
# an `--exclude hew-cabi` runs it.
test-cabi: ## Test: C-ABI crate tests (excluded from the workspace run)
	$(TEST_RUN_ENV) cargo nextest run --profile ci-cabi -p hew-cabi

# Build the combined runtime+stdlib static lib and the WASM runtime before
# running the compiler-pipeline tests.  Several hew-cli integration tests
# (eval_e2e, eval_wasm_*) call `hew eval` which needs both libs at link time.
# Without this prerequisite the lazy per-test build of libhew.a (~18 s on a
# cold worktree) consumes most of the default 30 s `hew eval --timeout` budget,
# causing spurious timeouts under the concurrent nextest run.  The WASM runtime
# (libhew_runtime.a for wasm32-wasip1) is needed by wasm32-wasi eval tests
# even when they are expected to fail before codegen (the linker search runs
# before the fast typecheck path reports its diagnostic).
# The CLI live tests launch a sibling executable from the hew-live package,
# which the selected pipeline packages do not build.
test-compiler-pipeline: test-artifacts $(if $(filter Linux Darwin,$(UNAME_S)),live-host) ## Test: lexer through CLI and package consumers
	$(TEST_RUN_ENV) cargo nextest run --profile ci \
		-p hew-lexer \
		-p hew-parser \
		-p hew-types \
		-p hew-hir \
		-p hew-sir \
		-p hew-mir \
		-p hew-codegen-rs \
		-p hew-cli \
		-p hew-pkg

# End-to-end Hew compiler oracle: real .hew fixtures through check/compile/run.
# Build libhew first so native fixture links use the current product.
#
# Audited native value-semantics cases.  hew-native is the sole compiler build
# edge; xtask only drives that already-built binary for its O0 and O2 outcomes.
CORE_ACCEPTANCE_ARGS ?=
core-acceptance: hew-native $(XTASK_PREREQ) ## Test: run audited native core acceptance cases
	"$(XTASK)" core-acceptance --suite acceptance --hew-bin "$(DEBUG_HEW)" $(CORE_ACCEPTANCE_ARGS)

.PHONY: test-blocking-on
test-blocking-on: hew-native core-safety-build ## Test: resource pool latency, isolation and cancellation under ASan
	python3 tests/host/blocking-on/run.py "$(call _abspath,$(DEBUG_HEW))" \
		"$(CORE_SAFETY_HEW)"

HOST_CLIENT_ARGS ?=
EXTERN_BYTES_ARGS ?=
.PHONY: test-extern-bytes test-extern-bytes-safety
test-extern-bytes: hew-native ## Test: compare C byte return ABIs and execute owned results
	python3 tests/extern-bytes/run.py --hew-bin "$(call _abspath,$(DEBUG_HEW))" \
		--out-dir "$(call _abspath,$(DEBUG_DIR))/extern-bytes" $(EXTERN_BYTES_ARGS)

test-extern-bytes-safety: core-safety-build ## Test: instrument C and Hew extern byte ownership
	python3 tests/extern-bytes/run.py \
		--hew-bin "$(CORE_SAFETY_HEW)" \
		--out-dir "$(call _abspath,$(CORE_SAFETY_TARGET_DIR))/extern-bytes" --sanitize $(EXTERN_BYTES_ARGS)

.PHONY: test-host-client test-host-client-c
test-host-client-c: hew-native ## Test: execute C11 and C++17 clients calling compiled Hew
	python3 tests/host/run.py --hew-bin "$(call _abspath,$(DEBUG_HEW))" --hew-lib "$(call _abspath,$(LIBHEW))" \
		--out-dir "$(call _abspath,$(DEBUG_DIR))/host-client" $(HOST_CLIENT_ARGS)

test-host-client: test-host-client-c ## Test: execute C11 and C++17 clients and host_export_e2e
	HEW_BIN="$(DEBUG_HEW)" cargo test -p hew-cli --test host_export_e2e

# The safety suites check compiled programs and the runtime, so only those are
# instrumented: the programs by the compiler, and the runtime archive by the
# sanitizer nightly. The compiler is an ordinary optimized build. Under ASan and
# without optimization it took most of the suite's time and tested nothing more.
# The runner also requires generated LLVM instrumentation and rejects unexpected
# stderr.
# Derived from Cargo's own resolved target root, so an out-of-tree
# CARGO_TARGET_DIR (or a build.target-dir in any .cargo/config.toml) keeps the
# sanitizer build out of the checkout instead of writing a second multi-gigabyte
# tree into it.
# The dated nightly the sanitizer, Miri and fuzz builds use.
RUST_NIGHTLY ?= $(shell sed -n 's/^RUST_NIGHTLY=\([^[:space:]]*\).*/\1/p' tools/toolchain.env)
CORE_SAFETY_TARGET_DIR ?= $(CARGO_TARGET_ROOT)/core-safety
CORE_SAFETY_HEW = $(call _abspath,$(CORE_SAFETY_TARGET_DIR))/debug/hew
# A compiler looks for the runtime archive under its target triple first, so
# this one finds the instrumented archive.
CORE_SAFETY_LIB = $(call _abspath,$(CORE_SAFETY_TARGET_DIR))/$(SANITIZER_RUST_TARGET)/debug/libhew_native.a
CORE_SAFETY_XTASK = $(or $(XTASK_BIN),$(call _abspath,$(CORE_SAFETY_TARGET_DIR))/debug/xtask)
.PHONY: core-safety core-safety-build core-safety-lib
core-safety-build: core-safety-lib
	CARGO_TARGET_DIR="$(call _abspath,$(CORE_SAFETY_TARGET_DIR))" \
		cargo build --config .github/ci-compiler.toml -p hew-cli -p xtask --bin hew --bin xtask

core-safety-lib:
	@test "$$(uname -s)" = Linux || { echo "core-safety requires Linux ASan/LSan" >&2; exit 1; }
	RUSTUP_TOOLCHAIN=$(RUST_NIGHTLY) CARGO_TARGET_DIR="$(call _abspath,$(CORE_SAFETY_TARGET_DIR))" \
		RUSTFLAGS="-Zsanitizer=address -Cforce-frame-pointers=yes -Cunsafe-allow-abi-mismatch=sanitizer" \
		cargo build -p hew-runtime -p hew-lib --target "$(SANITIZER_RUST_TARGET)" $(HOST_BUILD_ARGS)
	@grep -q __asan_report_load "$(CORE_SAFETY_LIB)" || { echo "$(CORE_SAFETY_LIB) is not instrumented" >&2; exit 1; }

core-safety: core-safety-build ## Test: run native ownership cases with generated and runtime ASan/LSan
	ASAN_SYMBOLIZER_PATH="$(ASAN_SYMBOLIZER)" "$(CORE_SAFETY_XTASK)" core-acceptance --suite safety \
		--hew-bin "$(CORE_SAFETY_HEW)" $(CORE_ACCEPTANCE_ARGS)

# Compiled programs under TSan, over a runtime and std instrumented with it,
# where one access of a race can be generated code. That std pauses at random
# before each lock and atomic write, as CORE_RACES_SEED picks, and records the
# order of locks (tools/race-std/std.patch). The compiler is the ordinary
# one, placed beside the archive so that it finds it. Windows has no TSan: there
# only the pauses remain. Only Linux records the locks.
CORE_RACES_TARGET_DIR ?= $(CARGO_TARGET_ROOT)/core-races
CORE_RACES_DIR = $(call _abspath,$(CORE_RACES_TARGET_DIR))/$(SANITIZER_RUST_TARGET)/debug
CORE_RACES_REPEAT ?= 1
CORE_RACES_SEED ?= 1
CORE_RACES_RUSTFLAGS = $(if $(filter Windows_NT,$(OS)),,-Zsanitizer=thread )-Cforce-frame-pointers=yes
.PHONY: core-races core-races-build core-races-std
# The copy is named for its toolchain and patch, so a change to either makes
# another.
CORE_RACES_STD = $(call _abspath,$(CORE_RACES_TARGET_DIR))/std-$(RUST_NIGHTLY)-$(firstword $(shell cksum tools/race-std/std.patch))
core-races-std:
	mkdir -p "$(CORE_RACES_TARGET_DIR)"
	test -d "$(CORE_RACES_STD)" || { \
	copy="$(CORE_RACES_STD).$$$$" && mkdir "$$copy" && \
	cp -Rp "$$(rustc +$(RUST_NIGHTLY) --print sysroot)/lib/rustlib/src/rust/library" "$$copy/library" && \
	patch --fuzz=0 -p1 -d "$$copy/library" < tools/race-std/std.patch && \
	mv "$$copy" "$(CORE_RACES_STD)"; }

core-races-build: hew-native core-races-std
	__CARGO_TESTS_ONLY_SRC_ROOT="$(CORE_RACES_STD)/library" \
	CARGO_TARGET_DIR="$(call _abspath,$(CORE_RACES_TARGET_DIR))" \
	RUSTFLAGS="$(CORE_RACES_RUSTFLAGS)" \
	cargo +$(RUST_NIGHTLY) build --locked --target $(SANITIZER_RUST_TARGET) \
		-Zbuild-std=std,panic_unwind -Zbuild-std-features=backtrace,panic-unwind \
		-p hew-lib --features hew-runtime/std-locks,hew-runtime/stall-dump
	install -m 755 "$(DEBUG_HEW)" "$(CORE_RACES_DIR)/hew$(EXE_SUFFIX)"

core-races: core-races-build $(XTASK_PREREQ) ## Test: compiled programs on worker threads under TSan, with random pauses
	HEW_STD="$(CURDIR)/std" "$(XTASK)" core-acceptance --suite races --opt-level 0 \
		--hew-bin "$(CORE_RACES_DIR)/hew$(EXE_SUFFIX)" --repeat $(CORE_RACES_REPEAT) --seed $(CORE_RACES_SEED) \
		--timeout-seconds 240 \
		$(CORE_ACCEPTANCE_ARGS)

# The same programs with the ordinary compiler, each stopped by a signal at
# moments that CORE_INTERRUPTS_SEED picks. A program must then end, in time and
# not by a crash.
CORE_INTERRUPTS_REPEAT ?= 6
CORE_INTERRUPTS_SEED ?= 1
.PHONY: core-interrupts
core-interrupts: hew-native $(XTASK_PREREQ) ## Test: compiled programs stopped by a signal at random moments
	HEW_STD="$(CURDIR)/std" "$(XTASK)" core-acceptance --suite interrupts --opt-level 0 \
		--hew-bin "$(DEBUG_HEW)" --repeat $(CORE_INTERRUPTS_REPEAT) --seed $(CORE_INTERRUPTS_SEED) \
		$(CORE_ACCEPTANCE_ARGS)

# The same programs, given less than a millisecond at a time and then none for
# up to 150 ms, at moments that CORE_STARVED_SEED picks. Each must do what its
# case says. They mostly wait, so more run at once than there are cores.
CORE_STARVED_REPEAT ?= 1
CORE_STARVED_SEED ?= 1
.PHONY: core-starved
core-starved: hew-native $(XTASK_PREREQ) ## Test: compiled programs given almost no processor time
	HEW_TEST_SLOTS=24 HEW_STD="$(CURDIR)/std" "$(XTASK)" core-acceptance --suite starved --opt-level 0 --jobs 24 \
		--hew-bin "$(DEBUG_HEW)" --repeat $(CORE_STARVED_REPEAT) --seed $(CORE_STARVED_SEED) \
		$(CORE_ACCEPTANCE_ARGS)

# The race run builds its runtime with the stall dump: a restart that never
# finishes then shows the supervisors' state after its report.
.PHONY: test-stall-dump
test-stall-dump: ## Test: a forced stall writes the stall dump after its report
	$(TEST_RUN_ENV) cargo test -p hew-runtime --features stall-dump --lib stall_dump

.PHONY: test-host-safety
test-host-safety: core-safety-build ## Test: instrument compiled Hew, C/C++ clients and Rust host runtime
	python3 tests/host/run.py \
		--hew-bin "$(CORE_SAFETY_HEW)" \
		--hew-lib "$(CORE_SAFETY_LIB)" \
		--out-dir "$(call _abspath,$(CORE_SAFETY_TARGET_DIR))/host-client" --sanitize $(HOST_CLIENT_ARGS)

# Cross-module package-import oracle: fixtures importing the in-tree
# `hew::testffi` package through `hew run --pkg-path` — imported-actor value
# asks, imported-type trait methods, and the [native] auto-link path.
test-pkg-import: hew-native
	HEW_BIN="$(DEBUG_DIR)/hew" bash tests/pkg-import/run.sh

# Package-manager consumer oracle: publish-like local setup, `hew pkg install`,
# lock/materialization assertions, `hew check`, and exact `hew run`
# stdout under an isolated HOME.
test-package-install: hew-native ## Test: prove installed packages import and execute
	HEW_BIN="$(DEBUG_DIR)/hew" bash tests/package-install/run.sh

.PHONY: test-native-prebuilt-sqlite
test-native-prebuilt-sqlite: hew-native ## Test: install signed SQLite without Cargo
	@test -n "$(HEW_ECOSYSTEM_SOURCE)" || { echo "set HEW_ECOSYSTEM_SOURCE to the ecosystem checkout"; exit 2; }
	HEW_BIN="$(call _abspath,$(DEBUG_DIR)/hew)" HEW_ECOSYSTEM_SOURCE="$(abspath $(HEW_ECOSYSTEM_SOURCE))" cargo test -p hew-pkg --test test_registry_wire_install native_prebuilt_sqlite_without_cargo -- --ignored --nocapture

# Repeated-compile determinism over the LL-oracle corpus: the same input
# compiled several times must produce the same exit status, the same
# physical MIR dump, and byte-identical stderr.
# This gate detects a compiler that reorders hashed ownership facts or
# accumulated diagnostics from run to run.
# inputs: tests/ll-oracle/corpus/*.hew scripts/compile-determinism-corpus.sh
# inputs: hew-hir/src/*.rs hew-mir/src/*.rs hew-cli/src/*.rs
compile-determinism-verify: hew-native
	HEW_BIN="$(DEBUG_HEW)" bash scripts/compile-determinism-corpus.sh

# inputs: scripts/tests/test_compile_determinism_corpus.py scripts/compile-determinism-corpus.sh
compile-determinism-selftest:
	$(PYTHON) scripts/tests/test_compile_determinism_corpus.py

# It uses Cargo's resolved release-lib binary by default, and honours HEW_BIN
# when a caller supplies a staged compiler explicitly.
HEW_BIN ?= $(RELEASE_LIB_HEW)

# Compile-time scaling gate. A chain of awaits in one function must lower to
# physical MIR in time proportional to its length; the script fails when the
# longest chain costs more than 6x the shortest.
#
#         tests/perf/verify-linear.sh
perf-verify-linear: hew ## Test: physical lowering stays linear in awaits per function
	HEW_BIN="$(HEW_BIN)" bash tests/perf/verify-linear.sh

BENCH_CALIBRATION_ARGS ?=
bench-calibration: ## Measure: compare primitive, scheduling and application build costs
	$(MAKE) -C examples/benchmarks/calibration run HEW="$(call _abspath,$(HEW_BIN))" ARGS="$(BENCH_CALIBRATION_ARGS)"

bench-calibration-smoke: ## Test: execute the calibration workloads with checked results
	$(MAKE) -C examples/benchmarks/calibration smoke HEW="$(call _abspath,$(HEW_BIN))" ARGS="$(BENCH_CALIBRATION_ARGS)"

test-bench-calibration: ## Test: reject invalid calibration measurements and failed commands
	$(MAKE) -C examples/benchmarks/calibration check PYTHON="$(PYTHON)"

# Measure what the compiler emits and how fast it runs at O0 and O2 over the
# algorithm programs. Compare two receipts with
# `scripts/codegen-metrics.py --compare OLD.json NEW.json`.
CODEGEN_METRICS_OUT ?= $(BUILD_DIR)/codegen-metrics.json
CODEGEN_METRICS_ARGS ?=
codegen-metrics: hew ## Measure: O0/O2 run time, compile time and emitted IR for the algorithm programs
	$(PYTHON) scripts/codegen-metrics.py --hew "$(call _abspath,$(HEW_BIN))" --out "$(CODEGEN_METRICS_OUT)" $(CODEGEN_METRICS_ARGS)

# Test the TCP/TLS runtime without optional QUIC and profiler features.
RUNTIME_TEST_ARGS ?=
test-runtime-unit: ## Test: hew-runtime tests without QUIC or the profiler
	CARGO_TARGET_DIR="$(RUNTIME_UNIT_TARGET_DIR)" $(TEST_RUN_ENV) cargo nextest run --profile ci --no-fail-fast -p hew-runtime --no-default-features $(RUNTIME_TEST_ARGS)

# Ratcheted wrappers for the Hew-language test suites.
#
# These targets run the suites through scripts/corpus-ratchet.sh, which hands
# the set of failing tests to `cargo xtask ratchet check` for comparison
# against tests/expected-failures.tsv. Unexpected failures fail every gate;
# recovered tracked failures are reported, never blocking (D555 amendment).
# When the converging lanes land and tracked failures drop to zero, delete the
# rows; the ratchets then pass with no tracking overhead.
#
# HEW_O0_OUTCOMES_FILE, when set, wires the ratchet's O0 outcome capture into
# test-o2-differential's O0 baseline so the differential gate does not re-run
# the identical O0 pass a second time (CI sets this across both targets in the
# same job; plain `make test-hew-ratchet` / `make test-o2-differential` with no
# env var keep their original standalone behaviour).
test-hew-ratchet:

ifneq ($(strip $(HEW_SHARD_REPORT_DIR)),)
test-hew-ratchet:
	$(PYTHON) scripts/compiled-hew-shards.py aggregate --mode ratchet \
		--reports-dir "$(HEW_SHARD_REPORT_DIR)" \
		--full-inventory "$(HEW_FULL_INVENTORY)" \
		--shard-count "$(HEW_SHARD_COUNT)"

# The shard-aggregate form reads reports; it builds nothing.
else
test-hew-ratchet: hew-native ## Test: run compiled Hew suites against their ratchet
	@echo "==> Running Hew test suite (ratcheted)"
	PYTHON="$(PYTHON)" HEW_BIN="$(DEBUG_DIR)/hew" scripts/corpus-ratchet.sh hew-suite $(if $(HEW_O0_OUTCOMES_FILE),--emit-o0-outcomes "$(HEW_O0_OUTCOMES_FILE)")

endif

# The -O0-vs-O2 differential-exec parity gate: every compiled `.hew` program
# must behave identically at -O0 and -O2. The no-miscompile oracle for the LLVM
# middle-end pipeline (RC9). A divergence is a miscompile and a full stop.
test-o2-differential:

ifneq ($(strip $(HEW_SHARD_REPORT_DIR)),)
test-o2-differential:
	$(PYTHON) scripts/compiled-hew-shards.py aggregate --mode differential \
		--reports-dir "$(HEW_SHARD_REPORT_DIR)" \
		--full-inventory "$(HEW_FULL_INVENTORY)" \
		--shard-count "$(HEW_SHARD_COUNT)"

# The shard-aggregate form reads reports; it builds nothing.
else
test-o2-differential: hew-native
	@echo "==> Running -O0-vs-O2 differential-exec parity gate"
	PYTHON="$(PYTHON)" HEW_BIN="$(DEBUG_DIR)/hew" scripts/o2-differential.sh $(if $(HEW_O0_OUTCOMES_FILE),--o0-outcomes "$(HEW_O0_OUTCOMES_FILE)")

endif

o2-differential-selftest:
	PYTHON="$(PYTHON)" bash scripts/o2-differential-selftest.sh

# Shell only; no artifacts.

# Every stdlib source must stay clean in isolation, and every module must stay
# silent when checked and built through a temporary user package.
stdlib-user-build-clean: hew-native $(XTASK_PREREQ)
	HEW_BIN="$(DEBUG_DIR)/hew" scripts/stdlib-user-build-clean.py --xtask "$(XTASK)"

# Every example with a paired `.expected` file is an `example-*`
# core-acceptance case whose `expected.stdout_file` points at that file, which
# stays the one authority for what the example prints. See
# tests/core-acceptance/cases/example-*.toml and examples/README.md.
#
# The TLS client (examples/net/tls_client.hew) is intentionally NOT gated: it
# dials a real public host (example.com:443), a genuine outbound network
# dependency that cannot run offline. It ships a paired .expected for local
# diffing only; tls-connect-failures covers connect offline.
#
# examples/benchmarks/hew is deliberately absent: those programs exist to be
# timed, and the slowest runs for minutes, well past a core-acceptance case's
# per-source deadline.

# Compile and run public README, manual and standard library examples.
DOC_TEST_PATHS ?= README.md docs std
test-doc-examples: hew-native
	"$(DEBUG_HEW)" test --doc $(DOC_TEST_PATHS) --filter '::doc('

# Nightly rust-runtime ASan command (Linux/nightly toolchain required).
#
# ASAN_SYMBOLIZER_PATH: ASan/LSan use llvm-symbolizer to resolve addresses
# into function names for suppression matching.  On Debian/Ubuntu the binary
# lives under /usr/lib/llvm-N/bin/ but is not always on PATH.  Detect the
# highest-versioned copy available and export it so LSAN suppression patterns
# that match by function name (e.g. leak:hew_sched_init) fire correctly.
# Falls back gracefully to the empty string if none is found (suppressions
# may not apply without a symbolizer, but the build will still run).
# NOTE: GNU make $(sort) is lexicographic, so llvm-9 would rank after llvm-17.
# Use a shell pipeline with sort -V (version-aware) to find the newest copy.
ASAN_SYMBOLIZER ?= $(shell ls /usr/lib/llvm-*/bin/llvm-symbolizer 2>/dev/null | sort -V | tail -1)
# NOTE: the suppressions path is passed RELATIVE, not absolute. The sanitizer
# runtime parses [LA]SAN_OPTIONS as a space-tolerant key=value:key=value list and
# treats an embedded space as a separator, so an absolute worktree path
# containing a space (e.g. /Volumes/Extreme SSD/...) aborts before any test runs
# with "expected '=' in LSAN_OPTIONS" (hew-lang/hew#1889). cargo runs the
# hew-runtime test binary with cwd = the package dir (hew-runtime/), so the bare
# filename `lsan.supp` resolves correctly and never contains a space regardless
# of the absolute worktree location.
# The runtime crate is instrumented but the prebuilt sysroot is not. Nightly
# Rust rejects that sanitizer ABI mismatch unless it is explicitly allowed;
# this lane intentionally measures Hew's runtime rather than rebuilding std.
# Hew installs its own per-worker alternate signal stack. Asking compiler-rt to
# manage a competing stack makes it unmap Hew's heap-backed stack at thread exit.
# Select a focused libtest name without rebuilding the sanitizer configuration.
# Empty ASAN_LSAN_OPTIONS disables suppressions for isolated ownership tests.
ASAN_TEST_FILTER ?=
ASAN_LSAN_OPTIONS ?= suppressions=lsan.supp
ASAN_TEST_ARGS ?= --lib
asan: ## Test: the nightly Rust runtime ASan command
	CARGO_TARGET_DIR="$(RUNTIME_ASAN_TARGET_DIR)" \
	RUSTFLAGS="-Zsanitizer=address -Cforce-frame-pointers=yes -Cunsafe-allow-abi-mismatch=sanitizer" \
	ASAN_OPTIONS="detect_leaks=1:use_sigaltstack=0" \
	ASAN_SYMBOLIZER_PATH=$(ASAN_SYMBOLIZER) \
	LSAN_OPTIONS="$(ASAN_LSAN_OPTIONS)" \
	cargo +$(RUST_NIGHTLY) test --target $(SANITIZER_RUST_TARGET) -p hew-runtime $(ASAN_TEST_ARGS) -- $(ASAN_TEST_FILTER) --test-threads=1

# Runtime TSan requires nightly rust-src to instrument std and libtest. The
# nightly sanitizer workflow runs it over the unit and integration tests with
# every runtime feature.
# Override TSAN_TEST_ARGS for optional features or integration tests, and
# TSAN_TEST_FILTER for libtest name filters. The suppressions stay in force
# when a caller overrides TSAN_OPTIONS. Their path is absolute, so test
# children started in another directory still find them, and quoted, which the
# sanitizer option parser accepts for a path containing a space.
# Loom models compile out of TSan builds (`hew_tsan`): Loom runs its threads
# as stack-switching coroutines that TSan cannot follow.
TSAN_TEST_ARGS ?= --lib
TSAN_TEST_FILTER ?=
tsan: ## Test: the nightly Rust runtime TSan command
	@if [ "$(UNAME_SM)" = "Darwin arm64" ]; then \
		echo "tsan: skipped on darwin-arm64 (not supported by this local target)"; \
	else \
		CARGO_TARGET_DIR="$(RUNTIME_TSAN_TARGET_DIR)" \
		RUSTFLAGS="-Zsanitizer=thread -Cforce-frame-pointers=yes -Cdebuginfo=1" \
		TSAN_OPTIONS="suppressions='$(CURDIR)/hew-runtime/tsan.supp' $${TSAN_OPTIONS:-halt_on_error=1 exitcode=66}" \
		cargo +$(RUST_NIGHTLY) test \
			--target $(SANITIZER_RUST_TARGET) \
			-Zbuild-std=std,test \
			-Zbuild-std-features=backtrace,panic-unwind \
			--locked \
			-p hew-runtime \
			--no-default-features \
			$(TSAN_TEST_ARGS) \
			-- $(TSAN_TEST_FILTER) --test-threads=1; \
	fi

# The runtime's unit tests under TSan with the random pauses of `core-races`,
# in RUNTIME_RACES_ROUNDS rounds from RUNTIME_RACES_SEED on. A race that needs
# one narrow order shows in few runs, and `tsan` runs each test once. The tests
# left out check long calculations on one thread.
RUNTIME_RACES_TARGET_DIR = $(CARGO_TARGET_ROOT)/runtime-races
RUNTIME_RACES_ROUNDS ?= 5
RUNTIME_RACES_SEED ?= 1
RUNTIME_RACES_FILTER ?= not test(/^(owned_value_budget::transfer_histories|metrics|string)::/)
.PHONY: runtime-races
runtime-races: ## Test: the runtime's unit tests under TSan, several rounds with random pauses
	$(MAKE) core-races-std CORE_RACES_TARGET_DIR="$(RUNTIME_RACES_TARGET_DIR)"
	@failed=0; seed=$(RUNTIME_RACES_SEED); \
	last=$$((seed + $(RUNTIME_RACES_ROUNDS) - 1)); \
	while [ "$$seed" -le "$$last" ]; do \
		echo "runtime-races: RUNTIME_RACES_SEED=$$seed RUNTIME_RACES_ROUNDS=1"; \
		HEW_SCHEDULE_NOISE="$$seed" \
		__CARGO_TESTS_ONLY_SRC_ROOT="$(call _abspath,$(RUNTIME_RACES_TARGET_DIR))/$(notdir $(CORE_RACES_STD))/library" \
		CARGO_TARGET_DIR="$(RUNTIME_RACES_TARGET_DIR)" \
		RUSTFLAGS="-Zsanitizer=thread -Cforce-frame-pointers=yes -Cdebuginfo=1" \
		TSAN_OPTIONS="suppressions='$(CURDIR)/hew-runtime/tsan.supp' halt_on_error=1 exitcode=66" \
		cargo +$(RUST_NIGHTLY) nextest run --target $(SANITIZER_RUST_TARGET) \
			-Zbuild-std=std,panic_unwind,test \
			-Zbuild-std-features=backtrace,panic-unwind \
			--locked -p hew-runtime --lib \
			--no-default-features --features full,std-locks \
			--no-fail-fast --status-level fail --final-status-level fail \
			-E '$(RUNTIME_RACES_FILTER)' || failed=1; \
		seed=$$((seed + 1)); \
	done; exit $$failed

# Curated rust-runtime Miri command (aliasing / uninit-read / provenance axis).
#
# Miri interprets MIR, so it catches the Stacked/Tree-Borrows aliasing,
# uninitialized-read, and pointer-provenance bugs that ASan/TSan cannot — and it
# runs on any host (no sanitizer-capable target required).  The lane is scoped to
# hew-runtime's unsafe data structures. The filters select pure Rust test
# execution; Cargo may still unify optional runtime features through native
# test dependencies. Socket, syscall and subprocess cases are outside this scope.
#
# One-time setup:  rustup component add --toolchain $(MIRI_TOOLCHAIN) miri rust-src
# No current CI workflow runs this target. The default is the pinned
# nightly; set MIRI_TOOLCHAIN to try another.
#
# MIRIFLAGS:
#   -Zmiri-disable-isolation       — timer/clock/random reads need host time/entropy.
#
# The filters select module test names. MIRI_JOBS is the number of interpreter
# processes, of about 1.5 GB each.
MIRI_TOOLCHAIN ?= $(RUST_NIGHTLY)
MIRI_JOBS ?= $(shell echo $$(( ($$(getconf _NPROCESSORS_ONLN) + 1) / 2 )))
MIRI_ALLOWLIST := send_ptr:: rc:: arc:: bytes:: vec:: cont:: mailbox:: reply_channel:: await_cancel:: read_slot:: string:: hashmap:: blocking_pool:: link:: hashset:: iter:: random:: layout_intrinsics:: timer_wheel::entry::index:: \
	profiler::actor_registry::tests:: profiler::allocator::tests::zeroed_growth_shrink_and_same_size_reallocation_keep_accounting_balanced \
	actor_native::wait_graph::tests:: runtime::tests::test_runtime_waits_for_scheduler_readers_before_drop \
	channel_core::typed::tests::accepted_writes_wake_blocked_peers_but_not_their_own_next_wait \
	actor_call_native::tests::unanswered_dispatch_releases_the_sender_and_request_once \
	cancel_token::wake::tests \
	channel_core::typed::tests::receiver_close_aborts_unpublished_pending_provider_and_reserved_capacity \
	owned_value_budget::transfer_histories::unchanged_or_unbounded_ownership_does_not_read_value_metadata \
	util::tests::a_full_pool_hands_batches_to_other_threads_through_its_depot
miri: ## Test: the curated Rust runtime Miri allowlist
	CARGO_TARGET_DIR="$(RUNTIME_MIRI_TARGET_DIR)" \
	MIRIFLAGS="-Zmiri-disable-isolation" \
	scripts/miri-tests.sh $(MIRI_TOOLCHAIN) $(MIRI_JOBS) $(MIRI_ALLOWLIST)

# ── Lint ────────────────────────────────────────────────────────────────────

.SECONDEXPANSION:
# The feature adds the machine proofs' code, which otherwise only the nightly
# compiles.
CLIPPY_ARGS ?= --workspace --features hew-types/verify-machines

lint: lint-rust lint-source hew-fmt-check ## Check: run Rust lint, source contracts and Hew formatting

lint-source: $$(LINT_GATES) ## Check: validate source and ABI contracts

lint-rust: ## Check: check Rust formatting, run Clippy and compile the proof hosts
	cargo fmt --all -- --check
	cargo clippy $(CLIPPY_ARGS) --tests --message-format=json -- -D warnings
	python3 proofs/check_hosts.py

# The runtime's Windows code is compiled nowhere else before the nightly. The
# GNU target needs only a MinGW compiler, so any Linux host can check it.
.PHONY: lint-runtime-windows
lint-runtime-windows: ## Check: run Clippy on the runtime's Windows code (needs gcc-mingw-w64-x86-64)
	cargo clippy -p hew-runtime --target x86_64-pc-windows-gnu --tests -- -D warnings

# Self-provisioning: the pinned toolchain install is a prerequisite of every
# structural-lint entry point, not a separate manual step. The install path
# (scripts/ast-grep-lint.sh --bootstrap --install-only, via
# build-ast-grep-lang.sh) is idempotent and checks the pinned lock/version
# before touching the network or recompiling, so a warm cache makes this a
# fast no-op — local `make lint` and CI both provision through the same
# target instead of drifting. --install-only stops after the verified
# install: the scan belongs to the structural-lint recipe
# below, so provisioning a consumer never re-runs the lint gate.
LINT_GATES += structural-lint
.NOTPARALLEL: structural-lint structural-lint-bootstrap-install
structural-lint: structural-lint-bootstrap-install ## Check: run the pinned ast-grep rules
	scripts/ast-grep-lint.sh

structural-lint-bootstrap-install:
	scripts/ast-grep-lint.sh --bootstrap --install-only

.PHONY: test-ast-grep-rules
test-ast-grep-rules: structural-lint-bootstrap-install
	scripts/ast-grep-lint.sh --self-test

test-ast-grep-contract: structural-lint-bootstrap-install
	bash scripts/tests/test_ast_grep_contract.sh

LINT_GATES += architecture-contracts
.PHONY: architecture-contracts test-architecture-contracts test-commit-msg-lint
architecture-contracts: ## Check: verify crate DAG, system-lane provenance, stdlib contracts, and doc-code fidelity
	$(PYTHON) scripts/check-architecture-contracts.py

test-architecture-contracts: ## Test: verify architecture contract checker counterfactuals
	$(PYTHON) scripts/tests/test_architecture_contracts.py

test-commit-msg-lint: ## Test: verify commit-message style and public-hygiene lint
	$(PYTHON) scripts/tests/test_check_commit_msg.py
	$(PYTHON) scripts/tests/test_pre_push_base.py

# These Hew-compiler-free behaviour tests have their own CI result. Source lint
# still validates the real ABI/symbol inputs; these prove checker failures.
test-tooling: test-build-harness test-build-version test-cabi-surface test-extern-string-abi test-architecture-contracts test-commit-msg-lint test-ast-grep-contract test-ast-grep-rules test-bench-calibration ## Test: verify build tooling and ABI checker behaviour

# Focused behaviour tests for the Hew JUnit transaction, shell discovery,
# and compiled-Hew report aggregation. None needs a built compiler.
test-build-harness:
	$(PYTHON) scripts/tests/test_ci_local_linux.py
	$(PYTHON) scripts/tests/test_hew_suite_runner.py
	$(PYTHON) scripts/tests/test_makefile_interfaces.py
	$(PYTHON) scripts/tests/test_cargo_output_dir.py
	$(PYTHON) scripts/tests/test_check_stage_dest.py
	$(PYTHON) scripts/tests/test_compiled_hew_shards.py
	$(PYTHON) scripts/tests/test_ci_shards.py
	$(PYTHON) scripts/tests/test_stdlib_user_build_clean.py
	$(PYTHON) scripts/tests/test_release_qualification.py
	$(PYTHON) scripts/tests/test_release_notes_body.py
	$(PYTHON) scripts/tests/test_packaged_debug_sdk.py
	$(PYTHON) scripts/tests/test_check_doc_links.py
	$(PYTHON) scripts/tests/test_reference_links.py
	$(MAKE) test-release-channels

.PHONY: test-release-channels
test-release-channels: ## Test: verify release delivery identity and completion
	$(PYTHON) scripts/tests/test_release_channels.py
	$(PYTHON) scripts/tests/test_nightly_reports.py
	$(PYTHON) scripts/tests/test_release_assets.py

# A dependency-free Rust fixture exercises the actual version producer; it does not
# build the compiler or share the toolchain target directory.
.PHONY: test-build-version
test-build-version:
	$(PYTHON) scripts/tests/test_build_version.py

# Python and shell only; no artifacts.

# Every .hew file in the workspace must reprint through `hew fmt` to the same
# program with every token and comment in place, and reach a fixed point.
# Other checkouts join only when named, as a path list that must exist:
#   make hew-fmt-fidelity HEW_FMT_FIDELITY_ROOTS=../examples:../ecosystem
HEW_FMT_FIDELITY_ROOTS ?=
hew-fmt-fidelity: ## Check: prove every .hew source reprints faithfully through hew fmt
	HEW_FMT_FIDELITY_ROOTS="$(HEW_FMT_FIDELITY_ROOTS)" cargo test -p hew-parser \
		--test fmt_roundtrip_corpus --test fmt_fidelity -- --nocapture

# Every token gap of every workspace .hew file, with a comment or line break
# written there, must still reprint faithfully. Release mode for millions of
# formats.
.PHONY: hew-fmt-sweep
hew-fmt-sweep: ## Check: prove hew fmt keeps a comment or line break at every token gap
	cargo test --release -p hew-parser --test fmt_roundtrip_corpus -- --ignored sweep::

# Check that std/ and examples/ .hew sources are formatted.
# Run `find std examples -type f -name "*.hew" -print0 | xargs -0 hew fmt` to fix.
hew-fmt-check: hew-native hew-fmt-fidelity ## Check: std/ and examples/ .hew files are formatted
	@echo "==> hew-fmt-check: checking std/ and examples/ .hew sources"
	@total=$$(find std examples -type f -name "*.hew" | wc -l | tr -d ' '); \
	bash scripts/lib/corpus-nonempty.sh hew-fmt-check-files "$$total" || exit 1; \
	find std examples -type f -name "*.hew" -print0 \
	    | xargs -0 "$(DEBUG_HEW)" fmt --check \
	    && echo "hew-fmt-check passed: all $$total .hew sources are formatted." \
	    || { echo "error: unformatted .hew sources found — run 'find std examples -type f -name \"*.hew\" -print0 | xargs -0 hew fmt' to fix." >&2; exit 1; }

# Repo-wide hew check sweep over all tracked .hew files (excluding intentional
# reject fixtures).  Ratchets against tests/expected-failures.tsv (suite = corpus).
# Catches the class of bug where a symbol rename or type change lands in the
# compiler but fixture files across crates/tests/examples are silently missed.
# See scripts/corpus-ratchet.sh for the allowlist format and classification guide.
hew-check-all: hew-native
	@scripts/tests/test_hew_corpus_diagnostic_channels.sh
	@echo "==> hew-check-all: compiling full .hew corpus"
	HEW_BIN="$(DEBUG_HEW)" scripts/corpus-ratchet.sh hew-corpus

# A documentation view of the editor grammar, without a separate grammar source.
GRAMMAR_VIEW_SOURCE ?= $(if $(HEW_SYNC_TREE_SITTER),$(HEW_SYNC_TREE_SITTER),../tree-sitter-hew)/src/grammar.json
GRAMMAR_VIEW_OUTPUT ?= dist/hew.ebnf
.PHONY: grammar-view
grammar-view: ## Develop: generate a readable EBNF view of the editor grammar
	node tools/downstream/generate-ebnf.mjs "$(GRAMMAR_VIEW_SOURCE)" "$(GRAMMAR_VIEW_OUTPUT)"

# Report drift between docs/syntax-data.json and every downstream sibling
# repo checkout found next to this one (vscode-hew, hew.sh, hew.run,
# tree-sitter-hew, vim-hew, hew-studio). A sibling repo not present locally
# is skipped, not failed — see scripts/sync-downstream.sh. This is an
# opt-in local check, outside preflight and hosted CI. In a worktree, set
# HEW_SYNC_PARENT to the directory containing the ecosystem checkouts.
downstream-check: ## Develop: check synchronization with available local sibling repos
	@echo "==> downstream-check: comparing docs/syntax-data.json against sibling repos"
	scripts/sync-downstream.sh --check

# An error is classified by its errno, never by the system's message for it.
stdlib-errno-gate:
	@if grep -rnE --include='*.hew' 'os error|contains\("(Connection refused|Permission denied|timed out)' std; then \
		echo "error: std classifies an error by the system's message text; use its errno" >&2; \
		exit 1; \
	fi

# ── Coverage ───────────────────────────────────────────────────────────────
#
#   make coverage          — Rust unit/integration tests only (cargo llvm-cov)
#   make coverage-runtime  — runtime (libhew) FFI coverage exercised by
#                            compiled-and-run Hew programs (print/assert/vec/
#                            string/bytes/hashmap/actor/...) — the surface the
#                            Rust-only report cannot see. See
#                            scripts/coverage-runtime-e2e.sh.
#
# Requires: cargo-llvm-cov, cargo-nextest and rustc llvm-tools-preview (the harness
# auto-discovers version-matched llvm-profdata/llvm-cov from the rust sysroot).

COV_DIR := coverage-out
COV_TARGET_DIR = $(call _abspath,$(or $(CARGO_LLVM_COV_TARGET_DIR),$(CARGO_TARGET_ROOT)/llvm-cov-target))

# Nextest isolates process-global runtime tests. Build the shared SDK archives
# after llvm-cov's clean, beside the instrumented compiler that consumes them.
# An online merge pool bounds raw-profile storage for thousands of processes.
ifneq ($(filter coverage,$(MAKECMDGOALS)),)
coverage: export CARGO_TARGET_DIR := $(COV_TARGET_DIR)
coverage: export CARGO_LLVM_COV_TARGET_DIR := $(COV_TARGET_DIR)
coverage: export CARGO_LLVM_COV_BUILD_DIR := $(COV_TARGET_DIR)
coverage: export HEW_STD := $(CURDIR)/std
endif
coverage: export LLVM_PROFILE_FILE_NAME = hew-%4m.profraw
coverage:
	cargo llvm-cov clean --workspace
	$(MAKE) test-artifacts
	cargo llvm-cov nextest --no-clean --workspace --exclude hew-wasm --no-fail-fast --html --output-dir $(COV_DIR)
	cargo llvm-cov report --lcov --output-path $(COV_DIR)/lcov.info
	cargo llvm-cov report
	@echo "==> Open $(COV_DIR)/html/index.html"

# Runtime FFI coverage via compiled-and-run Hew programs. Builds an
# instrument-coverage libhew.a, links the examples, tests/hew, the core
# acceptance run cases, the hew-cli end-to-end tests and the Observe harness
# with the profiler runtime (HEW_COVERAGE=1, handled in hew-cli/src/link.rs),
# runs them, and reports the runtime/stdlib surface.
# Pass HTML=1 for an HTML report, CORPUS="examples hew-suite" to measure only
# some corpora.
coverage-runtime:
	bash scripts/coverage-runtime-e2e.sh $(if $(HTML),--html,) $(foreach c,$(CORPUS),--corpus $(c))

# ── FFI declaration check ─────────────────────────────────────────────────
# A `.hew` extern declaring `string` or `bytes` reaches its Rust definition
# through the managed carrier. Nothing else compares the two sides, so a stale
# `c_char` signature is a runtime fault rather than a link error.
LINT_GATES += verify-extern-string-abi
verify-extern-string-abi:
	$(PYTHON) scripts/verify-extern-string-abi.py

.PHONY: test-extern-string-abi
test-extern-string-abi:
	$(PYTHON) -B scripts/tests/test_extern_string_abi.py

# Python only; no artifacts.

# Generate declaration-owned metadata before projecting the complete C ABI.
cabi-surface: $(XTASK_PREREQ)
	"$(XTASK)" runtime-declarations --write
	$(PYTHON) scripts/generate-cabi-surface.py --write


LINT_GATES += failure-kinds-check
failure-kinds-check:
	$(PYTHON) scripts/gen-failure-kinds.py --check

.PHONY: hash-policy-check
LINT_GATES += hash-policy-check
hash-policy-check:
	$(PYTHON) scripts/gen-hash-policy.py --check

LINT_GATES += cabi-surface-check
cabi-surface-check: $(XTASK_PREREQ)
	"$(XTASK)" runtime-declarations --check
	$(PYTHON) scripts/generate-cabi-surface.py --check

# Python only; no artifacts.

test-cabi-surface:
	$(PYTHON) scripts/tests/test_cabi_surface.py

# Python only; no artifacts.


# ── Install / Uninstall ────────────────────────────────────────────────────
# Installs release-built artifacts to $(DESTDIR)$(PREFIX).
# Run `make release` first; install fails closed if any required artifact is
# absent or a release binary cannot generate its completion scripts.

# Release-artefact preconditions for `install`. A macro rather than a target:
# it is only ever meaningful as the first step of `install`'s recipe.
define require_absolute_install_root
	@prefix="$(PREFIX)"; destdir="$(DESTDIR)"; \
	case "$$prefix" in \
		/*) ;; \
		*) echo "Error: PREFIX must be an absolute path (got '$$prefix')" >&2; exit 1 ;; \
	esac; \
	case "$$destdir" in \
		""|/*) ;; \
		*) echo "Error: DESTDIR must be empty or an absolute path (got '$$destdir')" >&2; exit 1 ;; \
	esac
endef

define require_release_artifacts
	@test -x "$(RELEASE_HEW)" \
		|| { echo "Error: release hew not built. Run 'make release' first."; exit 1; }
	@test -f "$(RELEASE_LIBHEW)" \
		|| { echo "Error: $(CARGO_LIBHEW_NAME) not built. Run 'make release' first."; exit 1; }
	@for file in $(WASI_SDK_FILES); do \
		test -f "$(WASM_RELEASE_DIR)/$$file" \
			|| { echo "Error: missing WASI $$file. Run 'make release' first."; exit 1; }; \
	done
endef

install: require-host-cargo-target ## Develop: install the release toolchain under PREFIX and DESTDIR
	$(call require_absolute_install_root)
	$(call require_release_artifacts)
	@echo "==> Installing to $(DESTDIR)$(PREFIX)"
	install -d "$(DESTDIR)$(PREFIX)/bin"
	install -d "$(DESTDIR)$(PREFIX)/lib"
	install -d "$(DESTDIR)$(PREFIX)/std"
	install -d "$(DESTDIR)$(PREFIX)/include"
	install -d "$(DESTDIR)$(PREFIX)/completions"
	install -d "$(DESTDIR)$(PREFIX)/share/hew"
	install -m 755 "$(RELEASE_HEW)"                    "$(DESTDIR)$(PREFIX)/bin/hew$(EXE_SUFFIX)"
	install -m 644 "$(RELEASE_LIBHEW)"                 "$(DESTDIR)$(PREFIX)/lib/$(LIBHEW_NAME)"
	@# The shared runtime for --link=dynamic, and the prompt's worker that loads it.
	@set -e; for runtime in "$(RELEASE_LIB_DIR)"/libhew.so.* "$(RELEASE_LIB_DIR)"/libhew.*.dylib; do \
		[ -e "$$runtime" ] || continue; \
		install -m 755 "$$runtime" "$(DESTDIR)$(PREFIX)/lib/"; \
		install -m 755 "$(RELEASE_DIR)/hew-live-host" "$(DESTDIR)$(PREFIX)/bin/"; \
	done
	install -d "$(DESTDIR)$(PREFIX)/lib/wasm32-wasip1"
	@set -e; for file in $(WASI_SDK_FILES); do \
		install -m 644 "$(WASM_RELEASE_DIR)/$$file" \
			"$(DESTDIR)$(PREFIX)/lib/wasm32-wasip1/$$file"; \
	done
	@# Native per-triple lib subtree — mirrors assemble-release and gives
	@# find_hew_lib() its preferred lib/<triple>/libhew.a probe path.
	@for triple in $(NATIVE_LIB_TRIPLES); do \
		[ -n "$$triple" ] || continue; \
		lib_path=""; \
		if [ -f "$(CARGO_TARGET_ROOT)/$$triple/release-lib/libhew_native.a" ]; then \
			lib_path="$(CARGO_TARGET_ROOT)/$$triple/release-lib/libhew_native.a"; \
		elif [ "$$triple" = "$(HOST_TRIPLE)" ] && [ -f "$(RELEASE_LIBHEW)" ]; then \
			lib_path="$(RELEASE_LIBHEW)"; \
		else \
			continue; \
		fi; \
		install -d "$(DESTDIR)$(PREFIX)/lib/$$triple"; \
		install -m 644 "$$lib_path" "$(DESTDIR)$(PREFIX)/lib/$$triple/$(LIBHEW_NAME)"; \
	done
	cp -r std/. "$(DESTDIR)$(PREFIX)/std/"
	@# Every debugger helper: gdb and lldb scripts, the init files and the natvis.
	@for helper in scripts/debug/*; do \
		[ -f "$$helper" ] || continue; \
		install -m 644 "$$helper" "$(DESTDIR)$(PREFIX)/share/hew/"; \
	done
	install -m 644 hew-cabi/include/hew.h hew-cabi/include/hew_host.h "$(DESTDIR)$(PREFIX)/include/"
	@set -e; for shell in bash zsh fish; do \
		"$(RELEASE_DIR)/hew" completions "$$shell" \
			> "$(DESTDIR)$(PREFIX)/completions/hew.$$shell"; \
		chmod 644 "$(DESTDIR)$(PREFIX)/completions/hew.$$shell"; \
	done
	@echo "==> Installed to $(DESTDIR)$(PREFIX)"
	@echo "    Add $(PREFIX)/bin to your PATH:"
	@echo "      export PATH=\"$(PREFIX)/bin:\$$PATH\""


uninstall: ## Release: remove a toolchain installed by `make install`
	$(call require_absolute_install_root)
	@install_root="$(DESTDIR)$(PREFIX)"; \
	if [ -z "$$install_root" ]; then \
		echo "Error: refusing to uninstall unsafe path '$$install_root'" >&2; exit 1; \
	fi; \
	case "$$install_root" in \
		*[!/]*) ;; \
		*) echo "Error: refusing to uninstall unsafe path '$$install_root'" >&2; exit 1 ;; \
	esac; \
	if [ -d "$$install_root" ]; then \
		case "$$install_root" in /*) cd_target="$$install_root" ;; *) cd_target="./$$install_root" ;; esac; \
		canonical_root=$$(CDPATH= cd -P "$$cd_target" 2>/dev/null && pwd -P) \
			|| { echo "Error: cannot resolve uninstall path '$$install_root'" >&2; exit 1; }; \
		if [ "$$canonical_root" = "/" ]; then \
			echo "Error: refusing to uninstall unsafe path '$$install_root'" >&2; exit 1; \
		fi; \
	fi; \
	rm -rf -- "$$install_root"
	@echo "==> Removed $(DESTDIR)$(PREFIX)"

# ── Cleanup ─────────────────────────────────────────────────────────────────

clean: ## Develop: remove generated build and test artifacts
	rm -rf -- "$(BUILD_DIR)"
	cargo clean
	rm -rf -- "$(COV_DIR)" "$(CURDIR)/.tmp"


.PHONY: sandbox-bytecode sandbox-bytecode-check
LINT_GATES += sandbox-bytecode-check
sandbox-bytecode: sandbox-vm-deps $(XTASK_PREREQ) ## Generate: Rust-owned sandbox instruction types and schema
	"$(XTASK)" sandbox-bytecode --write
	node hew-sandbox-vm/scaffolding/scripts/generate-bytecode-validator.mjs --write

sandbox-bytecode-check: sandbox-vm-deps $(XTASK_PREREQ) ## Check: generated sandbox instruction types and schema
	"$(XTASK)" sandbox-bytecode --check
	node hew-sandbox-vm/scaffolding/scripts/generate-bytecode-validator.mjs --check

.PHONY: node-protocol node-protocol-check
node-protocol: $(XTASK_PREREQ) ## Generate: checked internal node control bindings and CDDL
	"$(XTASK)" node-protocol --write

LINT_GATES += node-protocol-check
node-protocol-check: $(XTASK_PREREQ) ## Check: internal node control bindings match checked Hew plans
	"$(XTASK)" node-protocol --check
