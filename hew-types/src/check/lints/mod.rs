//! Compiler lint pass infrastructure.
//!
//! This module hosts the *semantic* lint layer — idiom / code-smell findings
//! that need more than syntax (def-use, types) and therefore live in the
//! compiler rather than in the syntactic ast-grep rule set. Most lints are
//! non-fatal by default, while narrowly-scoped correctness/security lints may be
//! `Deny` by default. The Trojan-Source text-direction lint uses a fixed
//! UAX #9 explicit-formatting codepoint set with no legitimate Hew-comment use,
//! so it fails closed for the CVE-2021-42574 class instead of emitting a warning
//! heuristic.
//!
//! ## Public surface (for the CLI / suppression integration)
//!
//! - [`LintId`] — a stable enum of known lints, each with a stable
//!   [`LintId::as_str`] name and a [`LintId::default_level`].
//! - [`LintLevel`] — `Allow` / `Warn` / `Deny`.
//! - [`LintLevels`] — the per-compilation level map. Build it with
//!   [`LintLevels::from_defaults`], read with [`LintLevels::level`], and
//!   reconfigure with [`LintLevels::set`]. The checker stores one of these
//!   (see [`super::Checker::set_lint_levels`]); the CLI threads `--warn` /
//!   `--allow` / `--deny` flags into it before [`super::Checker::check_program`]
//!   runs the sweep.
//! - [`LintSources`] — the per-compilation source text, keyed by module, that
//!   backs in-source `// hew:allow(...)` suppression. The CLI installs it via
//!   [`super::Checker::set_lint_sources`]; a directive on (or above) a finding's
//!   line drops it, even under `Deny`.
//!
//! ## The sweep
//!
//! [`super::Checker::run_lints`] walks every function/method body read-only,
//! constructs a [`LintCtx`] carrying the checker's resolved type facts, and
//! invokes each enabled lint. A lint whose resolved level is `Allow` emits
//! nothing; `Deny` emits at [`Severity::Error`], everything else at
//! [`Severity::Warning`]. The diagnostic carries its originating lint id on
//! [`TypeErrorKind::Lint`] so suppression, `--Werror`, and docs can key off it.

use rustc_hash::FxHashMap as HashMap;
use std::sync::{Arc, Mutex, OnceLock};

use hew_parser::ast::{
    condition_exprs, Block, CallArg, ElseBlock, Expr, MatchArm, SelectArm, Span, Stmt, StringPart,
};

use crate::error::{Severity, TypeError, TypeErrorKind};
use crate::ty::{Substitution, Ty};

use super::types::SpanKey;

mod dead_error_handler;
pub(super) mod edits;
mod len_zero_comparison;
mod monitor_dropped;
mod must_use;
mod needless_bool;
mod needless_match_to_if_let;
mod needless_range_loop;
mod redundant_else_after_return;
mod repeated_detach;
mod semaphore_progress;
mod sleep_loop_blocks_mailbox;
mod trojan_source;

/// Stable identifier for a single compiler lint.
///
/// Extend this enum (and [`LintId::ALL`]) when adding a lint; the exhaustive
/// matches on [`LintId::as_str`] / [`LintId::default_level`] then force every
/// new lint to declare a stable name and a default level.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum LintId {
    /// `for i in 0 .. xs.len()` where `i` is only ever used to index `xs` —
    /// the loop should iterate the collection directly.
    NeedlessRangeLoop,
    /// An `if` whose then-branch unconditionally diverges (`return` / `break`
    /// / `continue` / a `!`-typed call such as `panic`) yet still carries an
    /// `else`; the `else` can be dropped and its body de-indented.
    RedundantElseAfterReturn,
    /// A two-arm `match` on an `Option` where one arm binds `Some(x)` and the
    /// other is an empty `.None => {}` — exactly an `if let Some(x) = …`.
    NeedlessMatchToIfLet,
    /// A `.len()` call compared against the integer literal `0` / `1` where the
    /// receiver type has `is_empty()` — use `is_empty()` / `!is_empty()`.
    LenZeroComparison,
    /// `if c { true } else { false }` (or the inverted polarity) — the whole
    /// `if` is just `c` (or `!c`).
    NeedlessBool,
    /// `.clone()` on a `Copy` type — the value is already duplicated, so the
    /// `clone` is redundant. (Migrated from an ad-hoc style warning.)
    CloneOnCopy,
    /// A function that is defined but never reached from any entry point.
    /// (Migrated from an ad-hoc whole-program dead-code warning.)
    DeadCode,
    /// A discarded machine step report. A statement-position discard loses
    /// the step's typed outputs and disposition; read it or bind `let _ = …`.
    /// Result outcomes are `E_RESULT_DROPPED`, not a lint tier.
    MustUse,
    /// A receive handler contains a `sleep`/`sleep_until` loop whose only obvious
    /// exit is a sibling actor message, but the mailbox is not observed until
    /// the current handler returns.
    SleepLoopBlocksMailbox,
    /// A fresh semaphore cannot progress or has an invalid constant capacity.
    SemaphoreProgress,
    /// A comment contains one of Unicode's explicit bidirectional text controls,
    /// which can visually reorder source around the bytes the compiler sees.
    TextDirectionCodepointInComment,
    /// A comment contains an invisible/default-ignorable Unicode codepoint that
    /// can hide text or create visually indistinguishable source.
    InvisibleCodepointInComment,
    /// A by-value `var` parameter is mutated and nothing reads the result: the
    /// parameter is the callee's own copy, so the write reaches neither the
    /// caller nor the rest of the body.
    VarParamMutationLost,
    /// A forked task whose only consumer is a `select` with an `after` arm:
    /// when the timer wins, the task keeps running and its scope waits for
    /// it (§4.11.1). A `scope within` deadline cancels the work instead.
    ForkOutlivesTimedSelect,
    /// A `MonitorRef` dropped where it is made, as in `monitor(x).is_ok()`
    /// or `let _ = monitor(x)`: the monitor closes at once and no DOWN
    /// notification arrives.
    MonitorDropped,
    /// A fallible standard-library parser or constructor called with a
    /// compile-time constant argument that is provably invalid and will fail
    /// at run time.
    InvalidStdlibLiteral,
    /// A `handle` clause or `?` operator applied to an infallible
    /// `Result<T, Never>`, making the error path unreachable.
    DeadErrorHandler,
    /// A fresh snapshot forces a copy-on-write detach on a repeating path.
    RepeatedDetach,
    /// A foreign extension hides a trait method in the receiver’s package.
    ExtensionShadowsTraitMethod,
}

impl LintId {
    /// Every lint known to the registry, in declaration order.
    ///
    /// Used to seed [`LintLevels::from_defaults`] and to back
    /// [`LintId::from_name`] so the CLI flag parser stays in sync.
    pub const ALL: &'static [LintId] = &[
        LintId::NeedlessRangeLoop,
        LintId::RedundantElseAfterReturn,
        LintId::NeedlessMatchToIfLet,
        LintId::LenZeroComparison,
        LintId::NeedlessBool,
        LintId::CloneOnCopy,
        LintId::DeadCode,
        LintId::MustUse,
        LintId::SleepLoopBlocksMailbox,
        LintId::SemaphoreProgress,
        LintId::TextDirectionCodepointInComment,
        LintId::InvisibleCodepointInComment,
        LintId::VarParamMutationLost,
        LintId::ForkOutlivesTimedSelect,
        LintId::MonitorDropped,
        LintId::InvalidStdlibLiteral,
        LintId::DeadErrorHandler,
        LintId::RepeatedDetach,
        LintId::ExtensionShadowsTraitMethod,
    ];

    /// The stable, lowercase string name for this lint.
    ///
    /// This is the spelling accepted by the CLI `--warn` / `--allow` /
    /// `--deny` flags and surfaced on the diagnostic; it is part of the public
    /// contract and must not change without updating docs and editor tooling.
    #[must_use]
    pub fn as_str(self) -> &'static str {
        match self {
            LintId::NeedlessRangeLoop => "needless_range_loop",
            LintId::RedundantElseAfterReturn => "redundant_else_after_return",
            LintId::NeedlessMatchToIfLet => "needless_match_to_if_let",
            LintId::LenZeroComparison => "len_zero_comparison",
            LintId::NeedlessBool => "needless_bool",
            LintId::CloneOnCopy => "clone_on_copy",
            LintId::DeadCode => "dead_code",
            LintId::MustUse => "must_use",
            LintId::SemaphoreProgress => "semaphore_progress",
            LintId::SleepLoopBlocksMailbox => "sleep_loop_blocks_mailbox",
            LintId::TextDirectionCodepointInComment => "text_direction_codepoint_in_comment",
            LintId::InvisibleCodepointInComment => "invisible_codepoint_in_comment",
            LintId::VarParamMutationLost => "var_param_mutation_lost",
            LintId::ForkOutlivesTimedSelect => "fork_outlives_timed_select",
            LintId::MonitorDropped => "monitor_dropped",
            LintId::InvalidStdlibLiteral => "invalid_stdlib_literal",
            LintId::DeadErrorHandler => "dead_error_handler",
            LintId::RepeatedDetach => "repeated_detach",
            LintId::ExtensionShadowsTraitMethod => "extension_shadows_trait_method",
        }
    }

    /// Parse a lint name (as accepted by the CLI flags) back into a [`LintId`].
    ///
    /// Returns `None` for an unknown name so the caller can fail closed with a
    /// clear "unknown lint" diagnostic rather than silently ignoring the flag.
    #[must_use]
    pub fn from_name(name: &str) -> Option<LintId> {
        LintId::ALL.iter().copied().find(|id| id.as_str() == name)
    }

    /// The level applied when neither the CLI nor in-source attributes
    /// override this lint.
    #[must_use]
    pub fn default_level(self) -> LintLevel {
        match self {
            LintId::NeedlessRangeLoop
            | LintId::RedundantElseAfterReturn
            | LintId::NeedlessMatchToIfLet
            | LintId::LenZeroComparison
            | LintId::NeedlessBool
            | LintId::CloneOnCopy
            | LintId::DeadCode
            | LintId::MustUse
            | LintId::SemaphoreProgress
            | LintId::SleepLoopBlocksMailbox
            | LintId::InvisibleCodepointInComment
            | LintId::VarParamMutationLost
            | LintId::ForkOutlivesTimedSelect
            | LintId::MonitorDropped
            | LintId::InvalidStdlibLiteral
            | LintId::ExtensionShadowsTraitMethod
            | LintId::RepeatedDetach
            | LintId::DeadErrorHandler => LintLevel::Warn,
            LintId::TextDirectionCodepointInComment => LintLevel::Deny,
        }
    }

    /// One-line reference description for generated diagnostic documentation.
    #[must_use]
    pub const fn doc_summary(self) -> &'static str {
        match self {
            LintId::NeedlessRangeLoop => {
                "Range loop `for i in 0 .. xs.len()` only indexes `xs`; iterate `xs` directly."
            }
            LintId::RedundantElseAfterReturn => {
                "`else` branch follows an `if` branch that unconditionally diverges."
            }
            LintId::NeedlessMatchToIfLet => {
                "Two-arm `Option` match with an empty `.None` arm can be written with `if let`."
            }
            LintId::LenZeroComparison => {
                "Comparing `.len()` against `0` or `1` where `.is_empty()` is clearer."
            }
            LintId::NeedlessBool => {
                "`if c { true } else { false }` (or inverted) can be simplified to `c` or `!c`."
            }
            LintId::CloneOnCopy => "`.clone()` called on a `Copy` type is redundant.",
            LintId::DeadCode => "Function is declared but never reached from any entry point.",
            LintId::MustUse => "Machine step report was discarded in statement position.",
            LintId::SleepLoopBlocksMailbox => {
                "Actor receive handler sleeps in a loop, blocking mailbox delivery until it returns."
            }
            LintId::SemaphoreProgress => {
                "Semaphore has an invalid constant capacity or cannot make progress."
            }
            LintId::TextDirectionCodepointInComment => {
                "Comment contains a Unicode bidirectional text-control code point."
            }
            LintId::InvisibleCodepointInComment => {
                "Comment contains an invisible or default-ignorable Unicode code point."
            }
            LintId::VarParamMutationLost => {
                "Mutation to a by-value `var` parameter is never read afterwards."
            }
            LintId::ForkOutlivesTimedSelect => {
                "Forked task awaited only in a timed `select` continues running after timeout."
            }
            LintId::MonitorDropped => {
                "`MonitorRef` dropped where it is made, closing the monitor at once."
            }
            LintId::InvalidStdlibLiteral => {
                "Fallible standard-library call receives a provably invalid constant argument."
            }
            LintId::ExtensionShadowsTraitMethod => "An extension hides a trait method outside the receiver’s package.",
            LintId::RepeatedDetach => "A loop keeps two versions of a collection alive across a write, forcing repeated copies.",
            LintId::DeadErrorHandler => {
                "`handle` or `?` is applied to an infallible `Result<T, Never>`."
            }
        }
    }
}

/// The configured reporting level of a lint.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum LintLevel {
    /// Emit nothing for this lint.
    Allow,
    /// Emit a non-fatal [`Severity::Warning`] diagnostic.
    Warn,
    /// Emit a fatal [`Severity::Error`] diagnostic (fails the build like any
    /// other type error).
    Deny,
}

/// Per-compilation resolution of every lint's reporting level.
///
/// Seeded from [`LintId::default_level`] via [`LintLevels::from_defaults`] and
/// then reconfigured by the CLI layer through [`LintLevels::set`] before the
/// checker runs its sweep. Any lint not explicitly configured resolves to its
/// [`LintId::default_level`].
#[derive(Debug, Clone)]
pub struct LintLevels {
    levels: HashMap<LintId, LintLevel>,
}

impl LintLevels {
    /// Build a level map seeded with every lint's [`LintId::default_level`].
    #[must_use]
    pub fn from_defaults() -> Self {
        let mut levels =
            HashMap::with_capacity_and_hasher(LintId::ALL.len(), rustc_hash::FxBuildHasher);
        for id in LintId::ALL.iter().copied() {
            levels.insert(id, id.default_level());
        }
        Self { levels }
    }

    /// The resolved level for `id` (its default when not explicitly set).
    #[must_use]
    pub fn level(&self, id: LintId) -> LintLevel {
        self.levels
            .get(&id)
            .copied()
            .unwrap_or_else(|| id.default_level())
    }

    /// Override the level for `id`. Used by the CLI to apply `--warn` /
    /// `--allow` / `--deny`.
    pub fn set(&mut self, id: LintId, level: LintLevel) {
        self.levels.insert(id, level);
    }
}

impl Default for LintLevels {
    fn default() -> Self {
        Self::from_defaults()
    }
}

/// Lexical facts about a single source. Each checker applies its own
/// bindings, reporting levels and source routing to these positions.
#[derive(Debug, Default)]
pub struct SourceScans {
    pub(super) shipped: OnceLock<bool>,
    comments: OnceLock<Vec<(Span, char)>>,
    directives: Mutex<HashMap<(usize, LintId), bool>>,
    pub(super) selections: Mutex<HashMap<Span, Arc<[super::import_lint::SelectionToken]>>>,
}

/// Per-compilation source text, keyed by diagnostic routing identity, for
/// in-source suppression.
///
/// The checker only carries byte-offset [`Span`]s, not source text, so the
/// front end hands it the program's source(s) through
/// [`super::Checker::set_lint_sources`] before [`super::Checker::check_program`].
/// A lint then resolves the `// hew:allow(...)` directive on (or above) the line
/// of its finding's span. `root` is the entry source the user compiled;
/// `modules` maps a non-root module's dotted name, or an assembled peer file's
/// path token, to that source (the same key [`LintCtx::source_module`] carries).
#[derive(Debug, Clone, Default)]
pub struct LintSources {
    scans: HashMap<String, Arc<SourceScans>>,
    root: Option<std::sync::Arc<str>>,
    modules: HashMap<String, std::sync::Arc<str>>,
}

impl LintSources {
    /// An empty source set (no suppression resolution possible).
    #[must_use]
    pub fn new() -> Self {
        Self::default()
    }

    /// Install the root (entry) source — the file passed to `hew check`/`build`.
    pub fn set_root(&mut self, source: impl Into<std::sync::Arc<str>>) {
        self.root = Some(source.into());
    }

    /// Install a non-root source, keyed by its dotted module name (e.g.
    /// `"std.net.http"`) or assembled peer-file path, matching the
    /// `source_module` tag the lint sweep stamps onto its diagnostics.
    pub fn set_module(&mut self, module: String, source: impl Into<std::sync::Arc<str>>) {
        self.modules.insert(module, source.into());
    }

    /// Associate a standard-library source with its shared lexical facts.
    pub fn set_scans(&mut self, module: Option<&str>, scans: Arc<SourceScans>) {
        self.scans
            .insert(module.unwrap_or_default().to_owned(), scans);
    }

    pub(super) fn scans(&self, module: Option<&str>) -> Option<&SourceScans> {
        self.scans
            .get(module.unwrap_or_default())
            .map(AsRef::as_ref)
    }

    pub(super) fn suppressed(&self, module: Option<&str>, offset: usize, id: LintId) -> bool {
        let Some(text) = self.source_for(module) else {
            return false;
        };
        let query = || directive_suppresses(text, offset, id);
        let Some(scans) = self.scans(module) else {
            return query();
        };
        *scans
            .directives
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .entry((offset.min(text.len()), id))
            .or_insert_with(query)
    }

    /// The source text owning `module`'s spans: the root source when
    /// `module` is `None`, otherwise the named module's source (if known).
    pub(super) fn source_for(&self, module: Option<&str>) -> Option<&str> {
        match module {
            None => self.root.as_deref(),
            Some(name) => self.modules.get(name).map(AsRef::as_ref),
        }
    }
}

/// Read-only view of the checker's type facts that a lint needs.
///
/// Borrows the resolved-type side table and the substitution so a lint can ask
/// "what is the checker type of the expression at this span?" without mutating
/// checker state. `module_idx` selects the right [`SpanKey`] namespace (0 =
/// root unit, N = N-th non-root module) and `source_module` tags emitted
/// diagnostics so the CLI routes them to the correct source file.
pub(super) struct LintCtx<'a> {
    pub checker: &'a super::Checker,
    pub subst: &'a Substitution,
    pub expr_types: &'a crate::LayeredMap<SpanKey, Ty>,
    pub module_idx: u32,
    pub source_module: Option<&'a str>,
    /// Source text owning this body's spans, used to resolve in-source
    /// `// hew:allow(...)` directives. `None` when the front end did not
    /// install sources (e.g. internal callers of `check_program`), in which
    /// case suppression is simply skipped.
    pub source: Option<&'a str>,
}

impl LintCtx<'_> {
    /// The fully-resolved checker type recorded for the expression at `span`.
    ///
    /// Returns `None` when no type was recorded for the span — lints treat a
    /// missing type as "unknown" and stay silent (precision over recall).
    fn resolved_type_at(&self, span: &Span) -> Option<Ty> {
        let key = SpanKey::in_module(span, self.module_idx);
        self.expr_types.get(&key).map(|ty| self.subst.resolve(ty))
    }

    /// Emit one lint diagnostic, honouring suppression and the configured
    /// [`LintLevel`].
    ///
    /// An in-source `// hew:allow(<id>)` (or `// hew:allow(all)`) directive on
    /// the finding's own line or on the contiguous comment/blank lines directly
    /// above it drops the diagnostic outright — even under `Deny` — mirroring
    /// the rustc/Clippy rule that a local `allow` wins over a command-line
    /// `deny`. Otherwise `Allow` drops the finding, `Warn` emits a
    /// [`Severity::Warning`], and `Deny` emits a [`Severity::Error`]; the caller
    /// (the checker finalization) routes warnings and errors into the right
    /// output vector by severity.
    fn warn(
        &self,
        levels: &LintLevels,
        id: LintId,
        span: &Span,
        message: String,
        suggestion: String,
        out: &mut Vec<TypeError>,
    ) {
        self.emit(levels, id, span, message, suggestion, None, out);
    }

    #[allow(
        clippy::too_many_arguments,
        reason = "the optional edit and help belong to the same finding"
    )]
    fn emit(
        &self,
        levels: &LintLevels,
        id: LintId,
        span: &Span,
        message: String,
        suggestion: String,
        fix: Option<hew_parser::diagnostic::DiagnosticFix>,
        out: &mut Vec<TypeError>,
    ) {
        if self
            .checker
            .lint_sources
            .suppressed(self.source_module, span.start, id)
        {
            return;
        }
        let severity = match levels.level(id) {
            LintLevel::Allow => return,
            LintLevel::Warn => Severity::Warning,
            LintLevel::Deny => Severity::Error,
        };
        out.push(TypeError {
            fixes: fix.into_iter().collect(),
            severity,
            kind: TypeErrorKind::Lint(id),
            span: span.clone(),
            message,
            notes: Vec::new(),
            suggestions: vec![suggestion],
            source_module: self.source_module.map(str::to_string),
        });
    }
}

/// Whether an in-source `// hew:allow(...)` directive suppresses lint `id` for a
/// construct beginning at byte offset `span_start` in `source`.
///
/// A directive is honoured when it appears either as a trailing comment on the
/// construct's own line, or on the contiguous run of comment / blank lines
/// directly above it (the first line of real code stops the search). This
/// covers `// hew:allow(needless_range_loop)` placed on the line above the loop
/// and, for item-bodied constructs reached through only comments, the
/// item-level form. `all` matches every lint.
///
/// Exposed beyond the checker so a lint surfaced outside the HIR sweep resolves
/// `// hew:allow(...)` directives through this path instead of re-implementing
/// it.
#[must_use]
pub fn directive_suppresses(source: &str, span_start: usize, id: LintId) -> bool {
    let mut lines = lines_up_to(source, span_start);
    let Some(construct_line) = lines.next() else {
        return false;
    };
    if comment_allows(construct_line, id) {
        return true;
    }
    for line in lines {
        let trimmed = line.trim_start();
        if trimmed.is_empty() {
            continue;
        }
        if trimmed.starts_with("//") {
            if comment_allows(line, id) {
                return true;
            }
            continue;
        }
        break;
    }
    false
}

/// The lines of `source` from the one containing byte offset `offset`
/// (clamped to the source) back to the first, split as [`str::lines`] splits
/// them. The walk is lazy, so a query costs the lines it reads rather than the
/// whole file.
fn lines_up_to(source: &str, offset: usize) -> impl Iterator<Item = &str> {
    let clamped = offset.min(source.len());
    // Searched by byte so an offset inside a character stays valid.
    // Only an offset past a trailing `\n` at EOF clamps back to the last line;
    // when `position` finds `\n`, `clamped + at` already excludes this line's `\n`.
    let head = match source.as_bytes()[clamped..]
        .iter()
        .position(|&byte| byte == b'\n')
    {
        Some(at) => &source[..clamped + at],
        None => source.strip_suffix('\n').unwrap_or(source),
    };
    (!source.is_empty())
        .then(|| {
            head.rsplit('\n')
                .map(|line| line.strip_suffix('\r').unwrap_or(line))
        })
        .into_iter()
        .flatten()
}

/// Whether `line`'s comment carries a `// hew:allow(...)` directive naming `id`
/// (or `all`). Only the text after the first `//` is considered, so a directive
/// must live in a comment rather than in code.
fn comment_allows(line: &str, id: LintId) -> bool {
    let Some(comment_at) = line.find("//") else {
        return false;
    };
    let comment = &line[comment_at..];
    let Some(open) = comment.find("hew:allow(") else {
        return false;
    };
    let rest = &comment[open + "hew:allow(".len()..];
    let Some(close) = rest.find(')') else {
        return false;
    };
    rest[..close]
        .split(',')
        .map(str::trim)
        .any(|name| name == "all" || name == id.as_str())
}

/// Run every enabled lint over one function/method body.
///
/// Invoked once per body by [`super::Checker::run_lints`]; each lint is a pure
/// read-only visitor over the typed AST.
pub(super) fn lint_block(
    ctx: &LintCtx,
    levels: &LintLevels,
    body: &Block,
    out: &mut Vec<TypeError>,
) {
    repeated_detach::check(ctx, levels, body, out);
    needless_range_loop::check(ctx, levels, body, out);
    redundant_else_after_return::check(ctx, levels, body, out);
    needless_match_to_if_let::check(ctx, levels, body, out);
    len_zero_comparison::check(ctx, levels, body, out);
    needless_bool::check(ctx, levels, body, out);
    must_use::check(ctx, levels, body, out);
    monitor_dropped::check(ctx, levels, body, out);
    semaphore_progress::check(ctx, levels, body, out);
    dead_error_handler::check(ctx, levels, body, out);
}

/// Run receive-handler-only lints over one actor message handler body.
///
/// These diagnostics depend on actor mailbox run-to-completion semantics and
/// must not run on free functions, actor helper methods, or trait/impl methods.
pub(super) fn lint_receive_fn(
    ctx: &LintCtx,
    levels: &LintLevels,
    body: &Block,
    out: &mut Vec<TypeError>,
) {
    sleep_loop_blocks_mailbox::check(ctx, levels, body, out);
}

/// Run source-text lints over one module's raw source.
///
/// Invoked once per module by [`super::Checker::run_lints`], outside the
/// per-body sweep, so comments before, between, and after items are scanned
/// exactly once.
pub(super) fn lint_source(
    ctx: &LintCtx,
    levels: &LintLevels,
    source: &str,
    out: &mut Vec<TypeError>,
) {
    trojan_source::check(ctx, levels, source, out);
}

// ── shared read-only body walker ─────────────────────────────────────

/// Read-only pre-order visitor over a typed body.
///
/// A lint implements only the callbacks it needs; [`walk_body`] then drives the
/// exhaustive descent so every lint shares one traversal instead of
/// re-deriving its own block walker (the `needless_range_loop` module predates
/// this helper and keeps its bespoke use-tracking walk).
///
/// - [`NodeVisitor::visit_block`] sees a [`Block`] with full positional
///   context: its `stmts` are in statement position (value discarded) and its
///   `trailing_expr` is in tail position (the block's value). The
///   position-sensitive lints (`redundant_else_after_return`,
///   `needless_match_to_if_let`) key off this so they only rewrite where the
///   transform is sound.
/// - [`NodeVisitor::visit_stmt`] / [`NodeVisitor::visit_expr`] fire for every
///   node regardless of position, which the position-agnostic lints
///   (`len_zero_comparison`, `needless_bool`) use.
pub trait NodeVisitor {
    /// A block, visited before its contents are descended.
    fn visit_block(&mut self, _block: &Block) {}
    /// A block, after its contents have been visited.
    fn leave_block(&mut self, _block: &Block) {}
    /// A statement, visited before its sub-nodes are descended.
    fn visit_stmt(&mut self, _stmt: &Stmt, _span: &Span) {}
    /// An expression, visited before its sub-expressions are descended.
    fn visit_expr(&mut self, _expr: &Expr, _span: &Span) {}
    /// Whether the walk descends into the body of a nested callable (a
    /// closure, an actor closure or a `gen { }` block).
    fn enters_nested_callables(&self) -> bool {
        true
    }
}

/// Drive `visitor` over `body` and every node nested inside it.
pub(super) fn walk_body<V: NodeVisitor>(body: &Block, visitor: &mut V) {
    walk_block(body, visitor);
}

pub fn walk_block<V: NodeVisitor>(block: &Block, visitor: &mut V) {
    visitor.visit_block(block);
    for (stmt, span) in &block.stmts {
        walk_stmt(stmt, span, visitor);
    }
    if let Some(trailing) = &block.trailing_expr {
        walk_expr(&trailing.0, &trailing.1, visitor);
    }
    visitor.leave_block(block);
}

#[allow(
    clippy::too_many_lines,
    clippy::match_same_arms,
    reason = "exhaustive statement visitor enumerates every Stmt shape so a new node forces a decision; per-variant arms are kept even when two walks coincide"
)]
fn walk_stmt<V: NodeVisitor>(stmt: &Stmt, span: &Span, visitor: &mut V) {
    visitor.visit_stmt(stmt, span);
    match stmt {
        Stmt::Let {
            value, else_block, ..
        } => {
            if let Some(v) = value {
                walk_expr(&v.0, &v.1, visitor);
            }
            if let Some(eb) = else_block {
                walk_block(eb, visitor);
            }
        }
        Stmt::Var { value, .. } => {
            if let Some(v) = value {
                walk_expr(&v.0, &v.1, visitor);
            }
        }
        Stmt::Assign { target, value, .. } => {
            walk_expr(&target.0, &target.1, visitor);
            walk_expr(&value.0, &value.1, visitor);
        }
        Stmt::If {
            condition,
            then_block,
            else_block,
        } => {
            walk_expr(&condition.0, &condition.1, visitor);
            walk_block(then_block, visitor);
            if let Some(eb) = else_block {
                walk_else_block(eb, visitor);
            }
        }
        Stmt::IfLet {
            conditions,
            body,
            else_body,
        } => {
            for expr in condition_exprs(conditions) {
                walk_expr(&expr.0, &expr.1, visitor);
            }
            walk_block(body, visitor);
            if let Some(eb) = else_body {
                walk_expr(&eb.0, &eb.1, visitor);
            }
        }
        Stmt::Match { scrutinee, arms } => {
            walk_expr(&scrutinee.0, &scrutinee.1, visitor);
            for arm in arms {
                walk_arm(arm, visitor);
            }
        }
        Stmt::Loop { body, .. } => walk_block(body, visitor),
        Stmt::For { iterable, body, .. } => {
            walk_expr(&iterable.0, &iterable.1, visitor);
            walk_block(body, visitor);
        }
        Stmt::While {
            condition, body, ..
        } => {
            walk_expr(&condition.0, &condition.1, visitor);
            walk_block(body, visitor);
        }
        Stmt::WhileLet {
            conditions, body, ..
        } => {
            for expr in condition_exprs(conditions) {
                walk_expr(&expr.0, &expr.1, visitor);
            }
            walk_block(body, visitor);
        }
        Stmt::Return(value) => {
            if let Some(v) = value {
                walk_expr(&v.0, &v.1, visitor);
            }
        }
        Stmt::Break { .. } | Stmt::Continue { .. } => {}
        Stmt::Defer { body: expr, .. } => walk_expr(&expr.0, &expr.1, visitor),
        Stmt::Expression(expr) => walk_expr(&expr.0, &expr.1, visitor),
    }
}

fn walk_else_block<V: NodeVisitor>(else_block: &ElseBlock, visitor: &mut V) {
    if let Some(if_stmt) = &else_block.if_stmt {
        walk_stmt(&if_stmt.0, &if_stmt.1, visitor);
    }
    if let Some(block) = &else_block.block {
        walk_block(block, visitor);
    }
}

fn walk_arm<V: NodeVisitor>(arm: &MatchArm, visitor: &mut V) {
    if let Some(guard) = &arm.guard {
        walk_expr(&guard.0, &guard.1, visitor);
    }
    walk_expr(&arm.body.0, &arm.body.1, visitor);
}

fn walk_select_arm<V: NodeVisitor>(arm: &SelectArm, visitor: &mut V) {
    walk_expr(&arm.source.0, &arm.source.1, visitor);
    walk_expr(&arm.body.0, &arm.body.1, visitor);
}

fn walk_call_args<V: NodeVisitor>(args: &[CallArg], visitor: &mut V) {
    for arg in args {
        let (expr, span) = arg.expr();
        walk_expr(expr, span, visitor);
    }
}

pub fn walk_expr<V: NodeVisitor>(expr: &Expr, span: &Span, visitor: &mut V) {
    hew_parser::stack::ensure_sufficient_stack(|| walk_expr_inner(expr, span, visitor));
}

#[allow(
    clippy::too_many_lines,
    clippy::match_same_arms,
    reason = "exhaustive expression visitor enumerates every Expr shape so a new node forces a decision; per-variant arms are kept even when two walks coincide"
)]
fn walk_expr_inner<V: NodeVisitor>(expr: &Expr, span: &Span, visitor: &mut V) {
    visitor.visit_expr(expr, span);
    if !visitor.enters_nested_callables()
        && matches!(
            expr,
            Expr::Lambda { .. } | Expr::SpawnLambdaActor { .. } | Expr::GenBlock { .. }
        )
    {
        return;
    }
    match expr {
        Expr::Literal(_)
        | Expr::Ident(_)
        | Expr::QualifiedAssoc(_)
        | Expr::ChainValue
        | Expr::RegexLiteral(_)
        | Expr::ByteStringLiteral(_)
        | Expr::MacroCall(_)
        | Expr::MacroInvocation { .. }
        | Expr::ByteArrayLiteral(_) => {}
        Expr::ContextVariant(context) => {
            if let Some(record) = &context.record {
                for (_, value) in &record.fields {
                    walk_expr(&value.0, &value.1, visitor);
                }
                if let Some(base) = &record.base {
                    walk_expr(&base.0, &base.1, visitor);
                }
            }
        }
        Expr::GenericApplySuffix { target, .. } => {
            walk_expr(&target.0, &target.1, visitor);
        }
        Expr::RecordInitSuffix {
            target,
            fields,
            base,
            ..
        } => {
            walk_expr(&target.0, &target.1, visitor);
            for (_, value) in fields {
                walk_expr(&value.0, &value.1, visitor);
            }
            if let Some(base) = base {
                walk_expr(&base.0, &base.1, visitor);
            }
        }
        Expr::Binary { first, steps } => {
            for operand in Expr::binary_operands(first, steps) {
                walk_expr(&operand.0, &operand.1, visitor);
            }
        }
        Expr::Coalesce { left, right }
        | Expr::OptionalChain {
            receiver: left,
            body: right,
        } => {
            walk_expr(&left.0, &left.1, visitor);
            walk_expr(&right.0, &right.1, visitor);
        }
        Expr::Handle {
            operand: left,
            body: right,
            ..
        } => {
            walk_expr(&left.0, &left.1, visitor);
            walk_expr(&right.0, &right.1, visitor);
        }
        Expr::Unary { operand, .. } => walk_expr(&operand.0, &operand.1, visitor),
        Expr::ReturnError(inner) | Expr::Clone(inner) | Expr::Await(inner) => {
            walk_expr(&inner.0, &inner.1, visitor);
        }
        Expr::PostfixTry(inner)
        | Expr::Cast { expr: inner, .. }
        | Expr::FieldAccess { object: inner, .. } => walk_expr(&inner.0, &inner.1, visitor),
        Expr::Tuple(items) => {
            for item in items {
                walk_expr(&item.0, &item.1, visitor);
            }
        }
        Expr::Array(elements) => {
            for element in elements {
                let operand = element.expr();
                walk_expr(&operand.0, &operand.1, visitor);
            }
        }
        Expr::ArrayRepeat { value, count } => {
            walk_expr(&value.0, &value.1, visitor);
            walk_expr(&count.0, &count.1, visitor);
        }
        Expr::MapLiteral { entries } => {
            for (k, v) in entries {
                walk_expr(&k.0, &k.1, visitor);
                walk_expr(&v.0, &v.1, visitor);
            }
        }
        Expr::Block(block)
        | Expr::Scope { body: block }
        | Expr::ForkBlock { body: block }
        | Expr::GenBlock { body: block } => walk_block(block, visitor),
        Expr::UnsafeBlock(block) => walk_block(block, visitor),
        Expr::If {
            condition,
            then_block,
            else_block,
        } => {
            walk_expr(&condition.0, &condition.1, visitor);
            walk_expr(&then_block.0, &then_block.1, visitor);
            if let Some(eb) = else_block {
                walk_expr(&eb.0, &eb.1, visitor);
            }
        }
        Expr::IfLet {
            conditions,
            body,
            else_body,
        } => {
            for expr in condition_exprs(conditions) {
                walk_expr(&expr.0, &expr.1, visitor);
            }
            walk_block(body, visitor);
            if let Some(eb) = else_body {
                walk_expr(&eb.0, &eb.1, visitor);
            }
        }
        Expr::Match { scrutinee, arms } => {
            walk_expr(&scrutinee.0, &scrutinee.1, visitor);
            for arm in arms {
                walk_arm(arm, visitor);
            }
        }
        Expr::Lambda { body, .. } | Expr::SpawnLambdaActor { body, .. } => {
            walk_expr(&body.0, &body.1, visitor);
        }
        Expr::Spawn { target, args, .. } => {
            walk_expr(&target.0, &target.1, visitor);
            for (_, value) in args {
                walk_expr(&value.0, &value.1, visitor);
            }
        }
        Expr::ForkChild { expr, .. } => walk_expr(&expr.0, &expr.1, visitor),
        Expr::With { bindings, body, .. } => {
            for binding in bindings {
                walk_expr(&binding.key.0, &binding.key.1, visitor);
                walk_expr(&binding.value.0, &binding.value.1, visitor);
            }
            walk_block(body, visitor);
        }
        Expr::ScopeDeadline { duration, body } => {
            walk_expr(&duration.0, &duration.1, visitor);
            walk_block(body, visitor);
        }
        Expr::InterpolatedString(parts) => {
            for part in parts {
                if let StringPart::Expr(inner) | StringPart::StructuralExpr(inner) = part {
                    walk_expr(&inner.0, &inner.1, visitor);
                }
            }
        }
        Expr::Call { function, args, .. } => {
            walk_expr(&function.0, &function.1, visitor);
            walk_call_args(args, visitor);
        }
        Expr::MethodCall { receiver, args, .. } => {
            walk_expr(&receiver.0, &receiver.1, visitor);
            walk_call_args(args, visitor);
        }
        Expr::StructInit { fields, base, .. } => {
            for (_, value) in fields {
                walk_expr(&value.0, &value.1, visitor);
            }
            if let Some(base) = base {
                walk_expr(&base.0, &base.1, visitor);
            }
        }
        Expr::Select { arms, timeout } => {
            for arm in arms {
                walk_select_arm(arm, visitor);
            }
            if let Some(timeout) = timeout {
                walk_expr(&timeout.duration.0, &timeout.duration.1, visitor);
                walk_expr(&timeout.body.0, &timeout.body.1, visitor);
            }
        }
        Expr::Yield(value) | Expr::Return(value) => {
            if let Some(v) = value {
                walk_expr(&v.0, &v.1, visitor);
            }
        }
        Expr::Index { object, index } => {
            walk_expr(&object.0, &object.1, visitor);
            walk_expr(&index.0, &index.1, visitor);
        }
        Expr::Range { start, end, .. } => {
            if let Some(start) = start {
                walk_expr(&start.0, &start.1, visitor);
            }
            if let Some(end) = end {
                walk_expr(&end.0, &end.1, visitor);
            }
        }
        Expr::Is { lhs, rhs } => {
            walk_expr(&lhs.0, &lhs.1, visitor);
            walk_expr(&rhs.0, &rhs.1, visitor);
        }
        Expr::MachineEmit { fields, .. } => {
            for (_, value) in fields {
                walk_expr(&value.0, &value.1, visitor);
            }
        }
    }
}

struct RegexLiteralFinder {
    found: bool,
}

impl NodeVisitor for RegexLiteralFinder {
    fn visit_expr(&mut self, expr: &Expr, _span: &Span) {
        if matches!(expr, Expr::RegexLiteral(_)) {
            self.found = true;
        }
    }
}

fn scan_item_for_regex_literal(item: &hew_parser::ast::Item, finder: &mut RegexLiteralFinder) {
    use hew_parser::ast::{Item, TraitItem};
    if finder.found {
        return;
    }
    match item {
        Item::Const(cd) => walk_expr(&cd.value.0, &cd.value.1, finder),
        Item::Function(fd) => walk_block(&fd.body, finder),
        Item::Impl(id) => {
            for method in &id.methods {
                walk_block(&method.body, finder);
                if finder.found {
                    return;
                }
            }
        }
        Item::Trait(td) => {
            for trait_item in &td.items {
                if let TraitItem::Method(method) = trait_item {
                    if let Some(body) = &method.body {
                        walk_block(body, finder);
                        if finder.found {
                            return;
                        }
                    }
                }
            }
        }
        Item::Actor(ad) => {
            for (expr, span) in ad.mailbox_expressions() {
                walk_expr(expr, span, finder);
            }
            if let Some(init) = &ad.init {
                walk_block(&init.body, finder);
            }
            for field in &ad.fields {
                if let Some((default, span)) = &field.default {
                    walk_expr(default, span, finder);
                }
            }
            for receive_fn in &ad.receive_fns {
                walk_block(&receive_fn.body, finder);
            }
            for method in &ad.methods {
                walk_block(&method.body, finder);
            }
        }
        Item::Supervisor(sd) => {
            for (policy, span) in sd.policy_expressions() {
                walk_expr(policy, span, finder);
            }
            for child in &sd.children {
                for (arg, span) in child.expressions() {
                    walk_expr(arg, span, finder);
                }
            }
            for method in &sd.methods {
                walk_block(&method.body, finder);
            }
        }
        Item::Machine(md) => {
            for transition in md.authored_transitions() {
                if let Some((guard, span)) = &transition.guard {
                    walk_expr(guard, span, finder);
                }
                walk_expr(&transition.body.0, &transition.body.1, finder);
            }
        }
        Item::Macro(_)
        | Item::MacroCall(_)
        | Item::Import(_)
        | Item::TypeDecl(_)
        | Item::TypeAlias(_)
        | Item::ExternBlock(_)
        | Item::Record(_) => {}
    }
}

/// Library registration has already admitted literals from its own modules.
#[must_use]
pub(in crate::check) fn program_contains_regex_literal(
    program: &hew_parser::ast::Program,
    checked: &rustc_hash::FxHashSet<hew_parser::module::ModulePath>,
) -> bool {
    let mut finder = RegexLiteralFinder { found: false };
    for (item, _) in &program.items {
        scan_item_for_regex_literal(item, &mut finder);
        if finder.found {
            return true;
        }
    }
    if let Some(graph) = &program.module_graph {
        for mod_id in &graph.topo_order {
            if *mod_id == graph.root || checked.contains(mod_id) {
                continue;
            }
            if let Some(module) = graph.modules.get(mod_id) {
                for (item, _) in module.items.iter() {
                    scan_item_for_regex_literal(item, &mut finder);
                    if finder.found {
                        return true;
                    }
                }
            }
        }
    }
    false
}

#[cfg(test)]
mod tests {
    use super::{directive_suppresses, LintId};

    const ID: LintId = LintId::NeedlessRangeLoop;

    #[test]
    fn a_directive_applies_on_its_line_and_through_comments_and_blanks_above() {
        let source = "fn f() {\n    // hew:allow(needless_range_loop)\n\n    // note\n    for i in 0..n {}\n    g() // hew:allow(all)\r\n}\n";
        let loop_at = source.find("for").unwrap();
        let call_at = source.find("g()").unwrap();
        assert!(directive_suppresses(source, loop_at, ID));
        assert!(directive_suppresses(source, call_at, ID));
        // Code between the directive and the construct ends the search.
        assert!(!directive_suppresses(
            source,
            source.rfind('}').unwrap(),
            ID
        ));
        assert!(!directive_suppresses(source, 0, ID));
        // An offset past a final newline belongs to the last line.
        let trailing = "x // hew:allow(all)\n";
        assert!(directive_suppresses(trailing, trailing.len(), ID));
        assert!(!directive_suppresses("", 0, ID));
        // An empty line after a trailing code directive must not inherit it.
        let blank_lf = "let x = 1; // hew:allow(all)\n\nlet y = 2;\n";
        assert!(!directive_suppresses(
            blank_lf,
            "let x = 1; // hew:allow(all)\n".len(),
            ID
        ));
        let blank_crlf = "let x = 1; // hew:allow(all)\r\n\r\nlet y = 2;\r\n";
        assert!(!directive_suppresses(
            blank_crlf,
            "let x = 1; // hew:allow(all)\r\n".len(),
            ID
        ));
        let double_trailing = "let x = 1; // hew:allow(all)\n\n";
        assert!(!directive_suppresses(
            double_trailing,
            double_trailing.len(),
            ID
        ));
    }

    #[test]
    fn a_directive_query_reads_only_the_lines_it_needs() {
        // One query per construct over a long file must not rescan the
        // whole source each time.
        let source = "let x = 1;\n".repeat(200_000);
        for at in (0..source.len()).step_by(11) {
            assert!(!directive_suppresses(&source, at, ID));
        }
    }
}
