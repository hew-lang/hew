//! Type error representation with rich diagnostics.
//!
//! This module defines the error types produced by the type checker,
//! including source locations, suggestions, and secondary notes.

use crate::check::LintId;
use crate::ty::Ty;
use hew_parser::ast::Span;
use std::fmt;

pub use hew_parser::diagnostic::find_similar;

/// The message for `subject` written with the wrong number of type arguments.
pub(crate) fn type_argument_count_message(subject: &str, expected: usize, found: usize) -> String {
    match expected {
        0 => format!("{subject} takes no type arguments, found {found}"),
        1 => format!("{subject} takes 1 type argument, found {found}"),
        _ => format!("{subject} takes {expected} type arguments, found {found}"),
    }
}

/// Standard-library modules a newcomer reaches for by their short name,
/// keyed by the name an import binds. Every path is checked against `std/`
/// by a test, so a moved module fails the build instead of the hint.
pub(crate) const COMMON_STD_MODULES: &[(&str, &str)] = &[
    ("base64", "std.encoding.base64"),
    ("csv", "std.encoding.csv"),
    ("datetime", "std.time.datetime"),
    ("deque", "std.deque"),
    ("fmt", "std.fmt"),
    ("fs", "std.fs"),
    ("hex", "std.encoding.hex"),
    ("io", "std.io"),
    ("iter", "std.iter"),
    ("json", "std.encoding.json"),
    ("log", "std.log"),
    ("math", "std.math"),
    ("os", "std.os"),
    ("path", "std.path"),
    ("process", "std.process"),
    ("random", "std.random"),
    ("regex", "std.text.regex"),
    ("sort", "std.sort"),
    ("toml", "std.encoding.toml"),
    ("uuid", "std.uuid"),
    ("yaml", "std.encoding.yaml"),
];

/// The import path of a standard-library module bound as `name`, when
/// `name` is one of [`COMMON_STD_MODULES`].
#[must_use]
pub fn unimported_std_module(name: &str) -> Option<&'static str> {
    COMMON_STD_MODULES
        .iter()
        .find(|(short, _)| *short == name)
        .map(|(_, path)| *path)
}

/// A declaration path as source writes it: dots between its parts, and no
/// module for a name the prelude supplies.
#[must_use]
pub fn source_path(path: &str) -> String {
    path.strip_prefix("std.builtins.")
        .unwrap_or(path)
        .replace("::", ".")
}

/// `n` followed by `noun`, pluralized in English: `1 argument`, `2 arguments`.
#[must_use]
pub fn count_of(n: usize, noun: &str) -> String {
    if n == 1 {
        format!("1 {noun}")
    } else {
        format!("{n} {noun}s")
    }
}

/// `"was"` or `"were"` agreeing with a count of `n`.
#[must_use]
pub fn was_were(n: usize) -> &'static str {
    if n == 1 {
        "was"
    } else {
        "were"
    }
}

/// Whether `word` has the shape of a stable diagnostic code, `E_` followed
/// by upper-case letters, digits and underscores.
#[must_use]
pub fn is_diagnostic_code(word: &str) -> bool {
    word.strip_prefix("E_").is_some_and(|rest| {
        !rest.is_empty()
            && rest
                .bytes()
                .all(|byte| byte.is_ascii_uppercase() || byte.is_ascii_digit() || byte == b'_')
    })
}

/// Split a stable code out of a message that spells it inline, either as a
/// leading `E_CODE: ` (after any channel prefix) or a trailing ` [E_CODE]`.
///
/// Every renderer (terminal text, `--format json`, the language server) shows
/// the code this returns, so a message that spells its code inline reports
/// the same code everywhere: `error[E_CODE]: message`.
#[must_use]
pub fn split_inline_code(message: &str) -> Option<(&str, String)> {
    if let Some(body) = message.strip_suffix(']') {
        if let Some((text, code)) = body.rsplit_once(" [") {
            if is_diagnostic_code(code) {
                return Some((code, text.to_string()));
            }
        }
    }
    let channel_prefix = [
        DiagChannel::Limitation.prefix(),
        DiagChannel::Internal.prefix(),
    ]
    .into_iter()
    .find(|prefix| message.starts_with(prefix))
    .unwrap_or("");
    let rest = &message[channel_prefix.len()..];
    let (code, text) = rest.split_once(": ")?;
    is_diagnostic_code(code).then(|| (code, format!("{channel_prefix}{text}")))
}

/// The stable code a diagnostic reports, if it has one, and its message.
///
/// A code spelled inline in the message wins, and is removed from the
/// message; otherwise the kind's own name is the code when it has the `E_`
/// shape. Terminal text, `--format json` and the language server all report
/// through this, so a diagnostic shows one code everywhere.
#[must_use]
pub fn reported_code(kind: &str, message: &str) -> (Option<String>, String) {
    match split_inline_code(message) {
        Some((code, text)) => (Some(code.to_string()), text),
        None => (
            is_diagnostic_code(kind).then(|| kind.to_string()),
            message.to_string(),
        ),
    }
}

/// The `= help:` lines for a diagnostic's suggestions. A suggestion with no
/// whitespace is a replacement spelling, and a run of them becomes one
/// ``did you mean `count`?`` line; any other suggestion is help prose and is
/// shown as written.
#[must_use]
pub fn help_lines(suggestions: &[String]) -> Vec<String> {
    let mut lines = Vec::new();
    let mut spellings = Vec::new();
    for suggestion in suggestions {
        if suggestion.is_empty() || suggestion.chars().any(char::is_whitespace) {
            lines.extend(did_you_mean(&std::mem::take(&mut spellings)));
            lines.push(suggestion.clone());
        } else {
            spellings.push(suggestion.clone());
        }
    }
    lines.extend(did_you_mean(&spellings));
    lines
}

/// The help line offering replacement spellings, such as
/// ``did you mean `count`?``, or `None` when there are none.
#[must_use]
pub fn did_you_mean(spellings: &[String]) -> Option<String> {
    let quoted: Vec<String> = spellings.iter().map(|name| format!("`{name}`")).collect();
    match quoted.as_slice() {
        [] => None,
        [only] => Some(format!("did you mean {only}?")),
        [rest @ .., last] => Some(format!("did you mean {} or {last}?", rest.join(", "))),
    }
}

/// Diagnostic severity level.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Severity {
    /// A hard error that prevents compilation.
    Error,
    /// A warning that does not block compilation.
    Warning,
}

/// Which of the three diagnostic channels a compile-time diagnostic belongs
/// to. Every diagnostic the compiler prints — parse, type, HIR, MIR, lint,
/// codegen-front — carries exactly one channel, and the channel decides the
/// process exit code, the rendered text prefix, and the `--format json`
/// `channel` field.
///
/// Variant order is `User < Limitation < Internal` (see the derived `Ord`):
/// the worst channel among a batch of diagnostics is `Iterator::max`.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum DiagChannel {
    /// The program is wrong. Exit 1, no special text prefix (today's
    /// rendering).
    User,
    /// Legal Hew that this lowering cannot do yet. Exit 3, prefix
    /// `compiler limitation:`; the diagnostic's own code names the phase
    /// (`E_LIMIT_*`).
    Limitation,
    /// Two compiler facts disagree — a defect in the compiler, not the
    /// user's program. Exit 4, prefix `internal compiler error:`; the
    /// message carries a bug-report line.
    Internal,
    /// The program may be fine: a tool, file or service that Hew needs is
    /// missing or refused. Exit 5; the code names what (`E_TOOLCHAIN`,
    /// `E_FILE_ACCESS`).
    Environment,
}

impl DiagChannel {
    /// Every diagnostic channel, in exit-code order.
    pub const ALL: &'static [Self] = &[
        Self::User,
        Self::Limitation,
        Self::Internal,
        Self::Environment,
    ];

    /// Display name used in diagnostic reference tables.
    #[must_use]
    pub const fn name(self) -> &'static str {
        match self {
            Self::User => "User",
            Self::Limitation => "Limitation",
            Self::Internal => "Internal",
            Self::Environment => "Environment",
        }
    }

    /// Reference meaning rendered in generated diagnostic documentation.
    #[must_use]
    pub const fn doc_meaning(self) -> &'static str {
        match self {
            Self::User => {
                "The source violates a language rule; the diagnostic gives the location and available fix."
            }
            Self::Limitation => {
                "The source uses a specified form that this compiler build cannot lower or specialize within its finite budget."
            }
            Self::Internal => {
                "Compiler stages disagree; the diagnostic includes a bug-report line."
            }
            Self::Environment => {
                "A tool, file or service that Hew needs is missing or refused; the program itself may be fine."
            }
        }
    }

    /// The process exit code a compile failure on this channel reports,
    /// before the program has started running. Usage/configuration errors
    /// stay exit 2 and never construct a `DiagChannel` (there is nothing to
    /// classify: they never reach a diagnostic renderer at all).
    #[must_use]
    pub const fn exit_code(self) -> i32 {
        match self {
            Self::User => 1,
            Self::Limitation => 3,
            Self::Internal => 4,
            Self::Environment => 5,
        }
    }

    /// The text prefix rendered ahead of the diagnostic's own `E_*` code.
    /// Empty for `User` and `Environment`.
    #[must_use]
    pub const fn prefix(self) -> &'static str {
        match self {
            Self::User | Self::Environment => "",
            Self::Limitation => "compiler limitation: ",
            Self::Internal => "internal compiler error: ",
        }
    }

    /// The stable lowercase name used as the `--format json` `channel`
    /// field (`"user"`, `"limitation"`, `"internal"`, `"environment"`).
    #[must_use]
    pub const fn as_json_str(self) -> &'static str {
        match self {
            Self::User => "user",
            Self::Limitation => "limitation",
            Self::Internal => "internal",
            Self::Environment => "environment",
        }
    }
}

/// A secondary diagnostic location with its own source-file attribution.
pub type TypeErrorNote = (Span, String, Option<String>);

/// The attribution of a note in the root unit, on a diagnostic that belongs
/// to another module. A note with no attribution is drawn in its
/// diagnostic's own file.
pub const ROOT_NOTE_SOURCE: &str = "<root>";

/// A type error with location, message, and diagnostic hints.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TypeError {
    /// Exact fix alternatives produced with the diagnostic.
    pub fixes: Vec<hew_parser::diagnostic::DiagnosticFix>,
    /// The severity of this diagnostic.
    pub severity: Severity,
    /// The kind of error
    pub kind: TypeErrorKind,
    /// Source location of the error
    pub span: Span,
    /// Human-readable error message
    pub message: String,
    /// Additional context with locations
    pub notes: Vec<TypeErrorNote>,
    /// "Did you mean?" suggestions
    pub suggestions: Vec<String>,
    /// Source identity: a dotted module path or a consumed input's canonical path.
    /// `None` means the root compilation unit.
    pub source_module: Option<String>,
}

impl TypeError {
    /// Create a new type error.
    #[must_use]
    pub fn new(kind: TypeErrorKind, span: Span, message: impl Into<String>) -> Self {
        Self {
            fixes: Vec::new(),
            severity: Severity::Error,
            kind,
            span,
            message: message.into(),
            notes: Vec::new(),
            suggestions: Vec::new(),
            source_module: None,
        }
    }

    /// Attach a source module path to this diagnostic (builder).
    ///
    /// The module path is the dotted form (e.g. `"net.http"`) used by
    /// [`check_program`](crate::Checker::check_program) to tag non-root
    /// module body diagnostics.  The CLI uses it to select the right source
    /// file when rendering the diagnostic.
    #[must_use]
    pub fn with_source_module(mut self, module: impl Into<String>) -> Self {
        self.source_module = Some(module.into());
        self
    }

    /// Attribute this diagnostic to a file consumed by the shared input provider.
    #[must_use]
    pub fn with_source_input(mut self, path: &std::path::Path) -> Self {
        self.source_module = Some(path.to_string_lossy().into_owned());
        self
    }

    /// Add a note with location.
    #[must_use]
    pub fn with_note(mut self, span: Span, note: impl Into<String>) -> Self {
        self.notes
            .push((span, note.into(), self.source_module.clone()));
        self
    }

    /// Add a note whose span belongs to a specific module source.
    #[must_use]
    pub fn with_note_source(
        mut self,
        span: Span,
        note: impl Into<String>,
        source_module: Option<String>,
    ) -> Self {
        self.notes.push((span, note.into(), source_module));
        self
    }

    /// Attribute to the root unit each note that names no module, when this
    /// diagnostic belongs to another module. Call it once every note carries
    /// the module of its own span.
    pub fn attribute_root_notes(&mut self) {
        if self.source_module.is_some() {
            for (_, _, module) in &mut self.notes {
                module.get_or_insert_with(|| ROOT_NOTE_SOURCE.to_string());
            }
        }
    }

    /// Attach a producer-owned fix alternative.
    #[must_use]
    pub fn with_fix(mut self, fix: hew_parser::diagnostic::DiagnosticFix) -> Self {
        self.fixes.push(fix);
        self
    }

    /// Add a suggestion.
    #[must_use]
    pub fn with_suggestion(mut self, suggestion: impl Into<String>) -> Self {
        self.suggestions.push(suggestion.into());
        self
    }

    /// Create a type mismatch error.
    #[must_use]
    pub fn mismatch(span: Span, expected: &Ty, actual: &Ty) -> Self {
        Self::new(
            TypeErrorKind::Mismatch {
                expected: expected.user_facing().to_string(),
                actual: actual.user_facing().to_string(),
            },
            span,
            format!(
                "expected `{}`, found `{}`",
                expected.user_facing(),
                actual.user_facing()
            ),
        )
    }

    /// Create an undefined function error.
    #[must_use]
    pub fn undefined_function(span: Span, name: &str) -> Self {
        Self::new(
            TypeErrorKind::UndefinedFunction,
            span,
            format!("cannot find function `{name}` in this scope"),
        )
    }

    /// Create an undefined field error.
    #[must_use]
    pub fn undefined_field(span: Span, ty: &Ty, field: &str) -> Self {
        Self::new(
            TypeErrorKind::UndefinedField,
            span,
            format!("no field `{field}` on type `{}`", ty.user_facing()),
        )
    }

    /// Create an invalid operation error.
    #[must_use]
    pub fn invalid_operation(span: Span, op: &str, ty: &Ty) -> Self {
        Self::new(
            TypeErrorKind::InvalidOperator,
            span,
            format!("cannot apply `{op}` to type `{}`", ty.user_facing()),
        )
    }

    /// Create an inference failed error.
    #[must_use]
    pub fn inference_failed(span: Span, context: &str) -> Self {
        Self::new(
            TypeErrorKind::InferenceFailed,
            span,
            format!(
                "cannot infer type{}",
                if context.is_empty() {
                    String::new()
                } else {
                    format!(" for {context}")
                }
            ),
        )
        .with_suggestion("consider adding a type annotation".to_string())
    }

    /// Create a non-exhaustive match error.
    #[must_use]
    pub fn non_exhaustive_match(span: Span, missing_patterns: &[String]) -> Self {
        let detail = if missing_patterns.is_empty() {
            "missing some patterns".to_string()
        } else {
            format!("missing {}", missing_patterns.join(", "))
        };
        Self::non_exhaustive_match_detail(span, Severity::Error, detail)
    }

    /// Create a non-exhaustive match diagnostic with an explicit severity.
    #[must_use]
    pub(crate) fn non_exhaustive_match_detail(
        span: Span,
        severity: Severity,
        detail: impl Into<String>,
    ) -> Self {
        Self {
            fixes: Vec::new(),
            severity,
            kind: TypeErrorKind::NonExhaustiveMatch,
            span,
            message: format!("non-exhaustive match: {}", detail.into()),
            notes: Vec::new(),
            suggestions: Vec::new(),
            source_module: None,
        }
    }

    /// Create a duplicate definition error.
    #[must_use]
    pub fn duplicate_definition(span: Span, name: &str, prev_span: Span) -> Self {
        Self::new(
            TypeErrorKind::DuplicateDefinition,
            span,
            format!("`{name}` is defined multiple times"),
        )
        .with_note(prev_span, "previous definition here".to_string())
    }

    /// Create an `E_RESERVED_TYPE_NAME` error for a declaration that collides
    /// with a compiler-emitted type fragment.
    #[must_use]
    pub fn reserved_type_name(span: Span, name: &str) -> Self {
        Self::new(
            TypeErrorKind::ReservedTypeName,
            span,
            format!(
                "E_RESERVED_TYPE_NAME: `{name}` is reserved and cannot be used for a type declaration"
            ),
        )
    }

    /// Create a mutability error. A consuming parameter keeps its mode, so
    /// its suggestion is `consume var`; a `consume self` receiver has no
    /// `var` form, so its value moves into a `var` local instead.
    #[must_use]
    pub fn mutability_error(
        span: Span,
        name: &str,
        ownership: crate::ParameterOwnership,
        receiver: bool,
    ) -> Self {
        let suggestion = match (ownership, receiver) {
            (crate::ParameterOwnership::Borrow, _) => {
                format!("consider changing this to `var {name}`")
            }
            (crate::ParameterOwnership::Consume, false) => {
                format!("consider changing this to `consume var {name}`")
            }
            (crate::ParameterOwnership::Consume, true) => format!(
                "move the consumed receiver into a local and assign through it: \
                 `var owned = {name};`"
            ),
        };
        Self::new(
            TypeErrorKind::MutabilityError,
            span,
            format!("cannot assign to immutable variable `{name}`"),
        )
        .with_suggestion(suggestion)
    }

    /// Create a mutability error for an assignment to an immutable actor
    /// state field outside `init() { }`.
    ///
    /// `decl_span` is the field's declaration site; the note anchors the
    /// diagnostic there so the fix (declare the field with `var`) lands on
    /// the right line.
    #[must_use]
    pub fn immutable_field_assignment(span: Span, name: &str, decl_span: Span) -> Self {
        Self::new(
            TypeErrorKind::MutabilityError,
            span,
            format!("cannot assign to immutable field `{name}` outside `init`"),
        )
        .with_note(
            decl_span,
            format!("field `{name}` is declared immutable here"),
        )
        .with_suggestion(format!("declare the field with `var`: `var {name}: ...`"))
    }

    /// Create a return type mismatch error.
    #[must_use]
    pub fn return_type_mismatch(span: Span, expected: &Ty, actual: &Ty) -> Self {
        Self::new(
            TypeErrorKind::ReturnTypeMismatch,
            span,
            format!(
                "return type mismatch: expected `{}`, found `{}`",
                expected.user_facing(),
                actual.user_facing()
            ),
        )
    }

    /// Create a use-after-move error.
    #[must_use]
    pub fn use_after_move(span: Span, name: &str, moved_at: &Span) -> Self {
        Self::new(
            TypeErrorKind::UseAfterMove,
            span,
            format!("use of moved value `{name}`"),
        )
        .with_note(moved_at.clone(), "value was moved here")
    }

    /// Create an unresolved-import error.
    #[must_use]
    pub fn unresolved_import(span: Span, module_path: &str, detail: &str) -> Self {
        Self::new(
            TypeErrorKind::UnresolvedImport,
            span,
            format!("cannot resolve import `{module_path}`: {detail}"),
        )
    }

    /// Create an `E_VISIBILITY_PRIVATE` error: cross-module access of a
    /// `private` symbol.
    ///
    /// - `acc_span` — the span at the access site (primary underline).
    /// - `decl_span` — the span of the symbol's declaration (secondary note).
    /// - `source_module` — the module being checked (for diagnostic routing).
    #[must_use]
    pub fn visibility_violation_private(
        acc_span: Span,
        symbol: &str,
        decl_module: &str,
        acc_module: &str,
        decl_span: Span,
        source_module: Option<String>,
    ) -> Self {
        Self::private_access_at(
            acc_span,
            symbol,
            decl_module,
            acc_module,
            decl_span,
            decl_module,
            source_module,
        )
    }

    /// Report a private member whose declaration may live in a directory-module peer.
    pub(crate) fn private_access_at(
        acc_span: Span,
        symbol: &str,
        decl_module: &str,
        acc_module: &str,
        decl_span: Span,
        decl_file: &str,
        source_module: Option<String>,
    ) -> Self {
        let mut err = Self::new(
            TypeErrorKind::VisibilityViolationPrivate {
                symbol: symbol.to_string(),
                decl_module: decl_module.to_string(),
                acc_module: acc_module.to_string(),
            },
            acc_span,
            format!("`{symbol}` is private to module `{decl_module}`, so it cannot be used here"),
        )
        .with_suggestion("mark the declaration `pub` to use it from other modules")
        .with_note_source(
            decl_span,
            "declared private here",
            Some(decl_file.to_owned()),
        );
        if let Some(m) = source_module {
            err = err.with_source_module(m);
        }
        err
    }

    /// Create an `E_VISIBILITY_PACKAGE` error: cross-package access of a
    /// `package`-visible symbol.
    ///
    /// - `acc_span` — the span at the access site (primary underline).
    /// - `decl_span` — the span of the symbol's declaration (secondary note).
    /// - `source_module` — the module being checked (for diagnostic routing).
    #[must_use]
    pub fn visibility_violation_package(
        acc_span: Span,
        symbol: &str,
        decl_module: &str,
        acc_module: &str,
        decl_span: Span,
        source_module: Option<String>,
    ) -> Self {
        // Package = parent directory of the declaring module.
        let decl_package = decl_module
            .rsplit_once('.')
            .map_or("(root)", |(parent, _)| parent);
        let mut err = Self::new(
            TypeErrorKind::VisibilityViolationPackage {
                symbol: symbol.to_string(),
                decl_module: decl_module.to_string(),
                decl_package: decl_package.to_string(),
                acc_module: acc_module.to_string(),
            },
            acc_span,
            format!("`{symbol}` is visible only inside its own package, so it cannot be used here"),
        )
        .with_suggestion("mark the declaration `pub` to use it from other packages")
        .with_note_source(
            decl_span,
            "declared package-visible here",
            Some(decl_module.to_owned()),
        );
        if let Some(m) = source_module {
            err = err.with_source_module(m);
        }
        err
    }

    /// Construct the visibility-violation diagnostic for a non-`pub` symbol
    /// accessed across a module/package boundary, dispatching on `vis`.
    ///
    /// Shared by every reference-site enforcement path (function calls,
    /// module-qualified method calls, and type references) so the
    /// `Private` → [`visibility_violation_private`] /
    /// `Package` → [`visibility_violation_package`] mapping lives in one place.
    ///
    /// # Panics
    ///
    /// Panics on [`Visibility::Pub`]: callers only reach this after
    /// `access_allowed` has rejected the reference, which never happens for a
    /// `pub` symbol.
    ///
    /// [`visibility_violation_private`]: Self::visibility_violation_private
    /// [`visibility_violation_package`]: Self::visibility_violation_package
    /// [`Visibility::Pub`]: hew_parser::ast::Visibility::Pub
    #[must_use]
    pub fn visibility_violation(
        vis: hew_parser::ast::Visibility,
        acc_span: Span,
        symbol: &str,
        decl_module: &str,
        acc_module: &str,
        decl_span: Span,
        source_module: Option<String>,
    ) -> Self {
        match vis {
            hew_parser::ast::Visibility::Private => Self::visibility_violation_private(
                acc_span,
                symbol,
                decl_module,
                acc_module,
                decl_span,
                source_module,
            ),
            hew_parser::ast::Visibility::Package => Self::visibility_violation_package(
                acc_span,
                symbol,
                decl_module,
                acc_module,
                decl_span,
                source_module,
            ),
            hew_parser::ast::Visibility::Pub => {
                unreachable!("visibility_violation called for a pub symbol")
            }
        }
    }

    /// Diagnose an Rc payload that can retain itself without a Weak backedge.
    #[must_use]
    pub fn strong_rc_cycle(span: Span, cycle_desc: &str) -> Self {
        Self { fixes: Vec::new(),
            severity: Severity::Warning,
            kind: TypeErrorKind::StrongRcCycle,
            span,
            message: format!("strong Rc self-reach: {cycle_desc}"),
            notes: Vec::new(),
            suggestions: vec![
                "use Weak<T> for the backedge to close promptly when the last external strong owner is released".into(),
            ],
            source_module: None,
        }
    }

    /// Create an actor reference cycle warning.
    #[must_use]
    pub fn actor_ref_cycle(span: Span, cycle_desc: &str) -> Self {
        Self {
            fixes: Vec::new(),
            severity: Severity::Warning,
            kind: TypeErrorKind::ActorRefCycle,
            span,
            message: format!("actor reference cycle detected: {cycle_desc}"),
            notes: Vec::new(),
            suggestions: vec![
                "consider using weak references or restructuring the supervision tree".to_string(),
            ],
            source_module: None,
        }
    }

    /// Create an infinitely-sized recursive value type error.
    #[must_use]
    pub fn recursive_value_type(
        span: Span,
        type_kind: &str,
        type_name: &str,
        member_desc: &str,
        referenced_type: &str,
    ) -> Self {
        Self::new(
            TypeErrorKind::RecursiveValueType {
                type_name: type_name.to_string(),
                referenced_type: referenced_type.to_string(),
            },
            span,
            format!(
                "{type_kind} `{type_name}` is infinitely sized: {member_desc} contains \
                 `{referenced_type}` by value"
            ),
        )
        .with_suggestion(if type_kind == "enum" {
            format!(
                "declare it `indirect enum {type_name}` so its recursive variants are \
                 stored behind a pointer"
            )
        } else {
            format!(
                "hold `{referenced_type}` in a heap-owning container, such as \
                 `Vec<{referenced_type}>` or `Option<Rc<{referenced_type}>>`"
            )
        })
    }

    /// Create an or-pattern binding symmetry error.
    #[must_use]
    pub fn or_pattern_binding_mismatch(
        span: Span,
        left_span: Span,
        left_names: &[String],
        right_span: Span,
        right_names: &[String],
    ) -> Self {
        let describe_names = |names: &[String]| {
            if names.is_empty() {
                "binds no names".to_string()
            } else {
                let names = names
                    .iter()
                    .map(|name| format!("`{name}`"))
                    .collect::<Vec<_>>()
                    .join(", ");
                format!("binds {names}")
            }
        };

        Self::new(
            TypeErrorKind::OrPatternBindingMismatch,
            span,
            "or-pattern branches must bind the same names",
        )
        .with_note(
            left_span,
            format!("left branch {}", describe_names(left_names)),
        )
        .with_note(
            right_span,
            format!("right branch {}", describe_names(right_names)),
        )
    }
}

impl fmt::Display for TypeError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{}", self.message)?;
        for suggestion in help_lines(&self.suggestions) {
            write!(f, "\n  help: {suggestion}")?;
        }
        Ok(())
    }
}

impl std::error::Error for TypeError {}

/// The specific supervisor-declaration check that failed.
///
/// Every arm corresponds to exactly one `E_SUPERVISOR_*` diagnostic code and
/// maps to a distinct `TypeErrorKind::as_kind_str()` value, so JSON `code` and
/// LSP `data.kind` consumers can differentiate the supervisor diagnostics
/// without parsing the inline message prefix. Adding a new supervisor
/// diagnostic means adding an arm here; the exhaustive (catch-all-free) match
/// in `as_kind_str` then forces a matching kind string, so a new diagnostic
/// cannot silently collapse into an existing one.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SupervisorErrorKind {
    /// `E_SUPERVISOR_UNKNOWN_CHILD_ACTOR`: a child type does not resolve to a
    /// declaration in the supervisor's lexical scope.
    UnknownChildActor,
    /// `E_SUPERVISOR_CHILD_NOT_SUPERVISABLE`: a child type resolves to a
    /// declaration that is neither an actor nor a nested supervisor.
    ChildNotSupervisable,
    /// The set's member keys cannot be replayed.
    SetAffineKey,
    /// A size expression must have type `i64`.
    SetSizeType,
    /// A size is invalid or the initial count exceeds the set limit.
    SetSizeRange,
    /// `E_SUPERVISOR_INTENSITY_RESTARTS`: a negative or out-of-range
    /// `intensity:` restart budget.
    IntensityRestarts,
    /// `E_SUPERVISOR_INTENSITY_WINDOW`: the `intensity:` window is not a
    /// positive duration.
    IntensityWindow,
    /// `E_SUPERVISOR_SELF_SUPERVISION`: a supervisor declares itself as a child.
    SelfSupervision,
    /// `E_SUPERVISOR_CYCLE`: the supervisor child graph contains a cycle.
    SupervisionCycle,
    /// A children set names a supervisor.
    SetOfSupervisors,
    /// A restart delay configuration must use the ordinary stdlib policy value.
    BackoffType,
    /// A `restart: temporary` child declares `backoff:`, which it never uses.
    TemporaryBackoff,
    /// `E_SUPERVISOR_DUPLICATE_CHILD`: two children share a name.
    DuplicateChild,
    /// `E_SUPERVISOR_WIRED_TO_UNKNOWN_SIBLING`: a `wired_to` value names a child
    /// that is not declared in this supervisor.
    WiredToUnknownSibling,
    /// `E_SUPERVISOR_WIRED_TO_TYPE_MISMATCH`: a `wired_to` key has no matching
    /// init parameter, or the parameter type is not the sibling's own
    /// actor-handle type.
    WiredToTypeMismatch,
    /// `E_SUPERVISOR_WIRED_CYCLE`: the `wired_to` dependency graph has a cycle.
    WiredCycle,
    /// A warning: `stop: none` where `none` names a declaration that is not a
    /// value, such as a function. The clause sets no limit.
    StopNoneNamesNoValue,
}

impl SupervisorErrorKind {
    /// Every supervisor error variant, in declaration order.
    pub const ALL: &'static [Self] = &[
        Self::UnknownChildActor,
        Self::ChildNotSupervisable,
        Self::SetAffineKey,
        Self::SetSizeType,
        Self::SetSizeRange,
        Self::IntensityRestarts,
        Self::IntensityWindow,
        Self::SelfSupervision,
        Self::SupervisionCycle,
        Self::SetOfSupervisors,
        Self::BackoffType,
        Self::TemporaryBackoff,
        Self::DuplicateChild,
        Self::WiredToUnknownSibling,
        Self::WiredToTypeMismatch,
        Self::WiredCycle,
        Self::StopNoneNamesNoValue,
    ];

    /// The distinct machine-readable kind string for this supervisor
    /// diagnostic, surfaced through `TypeErrorKind::as_kind_str()`.
    #[must_use]
    pub fn as_kind_str(self) -> &'static str {
        match self {
            Self::UnknownChildActor => "E_SUPERVISOR_UNKNOWN_CHILD_ACTOR",
            Self::ChildNotSupervisable => "E_SUPERVISOR_CHILD_NOT_SUPERVISABLE",
            Self::SetAffineKey => "E_SUPERVISOR_SET_AFFINE_KEY",
            Self::SetSizeType => "E_SUPERVISOR_SET_SIZE_TYPE",
            Self::SetSizeRange => "E_SUPERVISOR_SET_SIZE_RANGE",
            Self::IntensityRestarts => "E_SUPERVISOR_INTENSITY_RESTARTS",
            Self::IntensityWindow => "E_SUPERVISOR_INTENSITY_WINDOW",
            Self::SelfSupervision => "E_SUPERVISOR_SELF_SUPERVISION",
            Self::SupervisionCycle => "E_SUPERVISOR_CYCLE",
            Self::SetOfSupervisors => "E_SUPERVISOR_SET_OF_SUPERVISORS",
            Self::BackoffType => "E_SUPERVISOR_BACKOFF_TYPE",
            Self::TemporaryBackoff => "E_SUPERVISOR_TEMPORARY_BACKOFF",
            Self::DuplicateChild => "E_SUPERVISOR_DUPLICATE_CHILD",
            Self::WiredToUnknownSibling => "E_SUPERVISOR_WIRED_TO_UNKNOWN_SIBLING",
            Self::WiredToTypeMismatch => "E_SUPERVISOR_WIRED_TO_TYPE_MISMATCH",
            Self::WiredCycle => "E_SUPERVISOR_WIRED_CYCLE",
            Self::StopNoneNamesNoValue => "E_SUPERVISOR_STOP_NONE",
        }
    }

    /// One-line reference description for generated diagnostic documentation.
    #[must_use]
    pub const fn doc_summary(self) -> &'static str {
        match self {
            Self::UnknownChildActor => {
                "Supervisor child type does not resolve to a declaration in scope."
            }
            Self::ChildNotSupervisable => {
                "Supervisor child type is neither an actor nor a nested supervisor."
            }
            Self::SetAffineKey => "A restartable children set requires copyable keys.",
            Self::SetSizeType => "A children set's `count:` and `max:` must be `i64` expressions.",
            Self::SetSizeRange => "Children set sizes must be between 0 and 2147483647, with `count` at most `max` when both are given.",
            Self::IntensityRestarts => {
                "Supervisor `intensity:` restart budget is negative or out of range."
            }
            Self::IntensityWindow => {
                "Supervisor `intensity:` window must be greater than 0ns."
            }
            Self::SelfSupervision => "A supervisor declares itself as a child.",
            Self::SupervisionCycle => "The supervisor child graph contains a cycle.",
            Self::SetOfSupervisors => {
                "A children set names a supervisor instead of an actor."
            }
            Self::BackoffType => {
                "Supervisor restart `backoff:` value does not have the standard-library backoff policy type."
            }
            Self::TemporaryBackoff => {
                "Supervisor `restart: temporary` child declares `backoff:`, which is never used."
            }
            Self::DuplicateChild => "Two supervisor children declare the same name.",
            Self::WiredToUnknownSibling => {
                "Supervisor `wired_to` clause names a sibling child not declared in this supervisor."
            }
            Self::WiredToTypeMismatch => {
                "Supervisor `wired_to` key does not match a field or init parameter, or disagrees with the sibling actor type."
            }
            Self::WiredCycle => "Supervisor `wired_to` sibling dependency graph contains a cycle.",
            Self::StopNoneNamesNoValue => {
                "Supervisor `stop: none` refers to a declaration that is not a value."
            }
        }
    }
}

/// The failed ownership, lifetime or effect proof for an actor method call.
#[derive(Clone, Debug, PartialEq, Eq, serde::Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum ActorMethodRefusal {
    OutsideActor,
    Stored,
    Returned,
    Sent,
    Escapes,
    EnclosingEscape,
    Generator,
    LambdaActor,
    Fork,
    Select,
    MethodWrites,
    MethodSuspends,
    StateChanged,
    CallSuspends,
    CallbackSuspends,
    CallbackWrites,
    DeferredIterator,
    SnapshotUnavailable { field: String },
}

impl fmt::Display for ActorMethodRefusal {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(match self {
            Self::OutsideActor => "this method belongs to another actor; send a message instead",
            Self::Stored => "the closure is stored",
            Self::Returned => "the closure is returned from its enclosing body",
            Self::Sent => "the closure is sent to another execution context",
            Self::Escapes => "the callback may escape the call or its lazy iterator",
            Self::EnclosingEscape => "the enclosing closure is stored or may escape",
            Self::Generator => "a generator can retain the callback across a yield",
            Self::LambdaActor => "a lambda actor runs on its own turn",
            Self::Fork => "a forked task runs separately from the actor",
            Self::Select => "a select source runs separately from the actor",
            Self::MethodWrites => "the method changes actor state",
            Self::MethodSuspends => "the method may suspend",
            Self::StateChanged => "actor state may change before the callback finishes",
            Self::CallSuspends => "the call may suspend before the callback finishes",
            Self::CallbackSuspends => "the callback may suspend before it finishes",
            Self::CallbackWrites => "the callback changes a captured actor field",
            Self::DeferredIterator => "the iterator is consumed when the scope exits",
            Self::SnapshotUnavailable { field } => {
                return write!(
                    f,
                    "actor field `{field}` has no independent snapshot for this method"
                )
            }
        })
    }
}

/// The specific kind of type error.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum TypeErrorKind {
    /// Type mismatch between expected and actual types
    Mismatch {
        /// Expected type
        expected: String,
        /// Actual type found
        actual: String,
    },
    /// Variable not found in scope
    UndefinedVariable,
    /// Type not found in scope
    UndefinedType,
    /// Function not found in scope
    UndefinedFunction,
    /// Field not found on type
    UndefinedField,
    /// Method not found on type
    UndefinedMethod,
    /// A record or struct-variant initializer leaves out a declared field.
    MissingField,
    /// An operator is applied to a type that does not support it.
    InvalidOperator,
    /// An equality or ordering comparison on a type that has no implementation for it.
    NotComparable,
    /// `[]` on a value that cannot be indexed that way.
    NotIndexable,
    /// A constant index that is outside a fixed-size value.
    IndexOutOfRange,
    /// Integer or duration division or remainder by a compile-time zero divisor.
    DivisionByZero,
    /// Constant shift count is negative or at least the bit width of the left operand.
    ShiftOverflow,
    /// Constant duration is invalid for a deadline or timer construct.
    InvalidDuration,
    /// Constant argument violates a panicking precondition of a standard-library call.
    InvalidStdlibArgument,
    /// `for` over a value that cannot be iterated.
    NotIterable,
    /// `break` or `continue` outside a loop.
    BreakOutsideLoop,
    /// `break @label` or `continue @label` names no enclosing loop.
    UnknownLoopLabel,
    /// Control flow tries to leave a `defer` body.
    DeferEscape,
    /// `?` or `handle` on a value that is not a `Result` or `Option`.
    TryOperand,
    /// A record literal or pattern names the same field twice.
    DuplicateField,
    /// A record pattern leaves out fields without `..`.
    PatternMissingFields,
    /// A `for` loop pattern that can fail to match.
    RefutableFor,
    /// A range or literal pattern that cannot match the scrutinee.
    RangePattern,
    /// The program entry function has parameters or an unsupported return type.
    MainSignature,
    /// `await` on something that is not a task.
    InvalidAwait,
    /// `.clone()` on a type that has no clone operation.
    NotCloneable,
    /// A fixed-size array literal or repeat does not have the declared length.
    ArrayLength,
    /// A trait-bounded method call resolves to multiple distinct declaring
    /// traits after supertrait expansion and dedup, so static dispatch
    /// cannot pick one without qualification. Distinct from
    /// `UndefinedMethod`: the method is found in multiple traits, not
    /// missing.
    AmbiguousTraitMethod,
    /// An unqualified type name is exported by more than one imported module
    /// (e.g. both `std::net::smtp` and `std::net::websocket` export `Conn`),
    /// so the reference cannot bind to a single definition without a module
    /// qualifier. Distinct from `UndefinedType` (no def) and
    /// `DuplicateDefinition` (two defs in one module): the name resolves to
    /// several valid defs across modules.
    AmbiguousType,
    /// A bare variant expression: rejected since v0.6.0 in favour of the
    /// contextual (`.Variant`) or owner-qualified (`Type.Variant`) spelling.
    /// Always an error.
    BareVariantExpr,
    /// A bare variant pattern: rejected since v0.6.0 in favour of the
    /// contextual (`.Variant`) spelling.
    BareVariantPattern,
    /// A leading-dot variant expression or pattern had no expected nominal
    /// type from which its owner could be selected.
    ContextVariantNoType,
    /// The expected nominal spelling for a leading-dot variant resolves to
    /// more than one imported declaration owner.
    ContextVariantAmbiguous,
    /// One import declaration attempts to publish a binding already claimed
    /// by another import in the same source file.
    ImportBindingCollision,
    /// An explicit import attempts to replace an always-in-scope prelude name.
    ImportPreludeCollision,
    /// A source declaration attempts to replace an always-in-scope prelude name.
    PreludeDeclCollision,
    /// The selected standard-library source lacks a declaration the prelude
    /// requires, so the std the compilation was given is incomplete.
    MalformedStdSource,
    /// A module path was used where a runtime value expression was required.
    ModuleUsedAsValue,
    /// A type path was used where a runtime value expression was required.
    TypeUsedAsValue,
    /// Resolution selected a lexical path root, but the requested member does
    /// not exist on that root. Resolution does not retry another namespace.
    PathMemberNotFound,
    /// A qualified associated value resolves to more than one applicable item.
    AssocItemAmbiguous,
    /// A resolved path member exists, but not in the syntactic namespace the
    /// expression requires.
    PathKindMismatch,
    /// Value cannot be sent to another actor
    InvalidSend,
    /// A type checker invariant failed.
    CheckerInvariant,
    /// A collection operation needs a copy of an element that cannot be copied.
    ElementNoCopy,
    /// A collection operation would release a linear element implicitly.
    LinearElementRelease,
    /// An identity comparison requires handles.
    IsValueType,
    /// A collection or stream cannot hold the specified element type.
    CollectionElement,
    /// A vector membership test cannot compare the element type.
    ElementEquality,
    /// A reference-counted value needs a concrete payload that can be released.
    RcPayload,
    /// A numeric literal or constant does not fit the required type.
    LiteralOutOfRange,
    /// A spread appears in a byte buffer or fixed-size array literal.
    LiteralSpread,
    /// A range with a missing bound appears outside a slice.
    OpenRange,
    /// A match uses a nested destructure or record shorthand.
    DestructurePattern,
    /// Code tried to read or construct the private fields of a timestamp.
    TimestampFields,
    /// A `where` clause constrains something other than a type parameter or its associated type.
    WhereSubject,
    /// A trait object has invalid or conflicting bounds.
    DynBound,
    /// A type alias or associated type depends on its own definition.
    RecursiveAlias,
    /// A handwritten `Drop` implementation cannot run during cleanup.
    DropImpl,
    /// A foreign declaration uses an unsupported ABI or a type with no C representation.
    ExternAbi,
    /// A function cannot be exported to C as requested.
    HostExport,
    /// An offloaded extern function needs independently copyable arguments and results.
    OffloadSignature,
    /// A blocking extern function must borrow one opaque resource.
    BlockingOnSignature,
    /// A name in a macro template is undefined where the macro is declared.
    MacroUnboundName,
    /// A public macro refers to a private item.
    MacroPrivateReference,
    /// The package manifest is unreadable or invalid.
    PackageManifest,
    /// An attribute has invalid arguments or conflicts with another attribute.
    AttributeArgument,
    /// This operation requires an actor handle or a supported actor view or interface.
    ActorRequired,
    /// A delivery view needs a positional target and named options.
    DeliveryArguments,
    /// Actor messages and delivery views hide their fields.
    DeliveryFields,
    /// A returned message or request supports only retry and redirection.
    MessageRecovery,
    /// A redirection target cannot handle the original request.
    RequestTarget,
    /// A chain of completion calls waits on its own actor turn.
    CompletionCycle,
    /// A one-way submission calls a handler that returns a value.
    MailboxReply,
    /// A mailbox key must name a suitable parameter of a one-way handler.
    CoalesceKey,
    /// An actor or supervisor declares the same hook more than once.
    DuplicateHook,
    /// An interceptor must take one call and return its outcome.
    InterceptSignature,
    /// A lifecycle hook has the wrong signature for its event.
    HookSignature,
    /// A periodic handler must be a plain receive function without parameters or a return type.
    EverySignature,
    /// A receive function declares its own type parameters.
    GenericHandler,
    /// Actor initialization can finish or call a method before a field has a value.
    ActorFieldUninitialized,
    /// Actor initialization assigns a field on only some paths.
    ActorFieldConditionalInit,
    /// A peer service lacks the required wire handlers.
    ServiceWire,
    /// An interface declaration or its use by an actor is invalid.
    ServiceInterface,
    /// An actor lacks a matching receive handler for its service interface.
    ServiceHandler,
    /// An enum variant has a numeric tag outside a wire schema.
    WireVariantTag,
    /// A skipped field must have an optional type.
    SerialSkip,
    /// Two fields or variants share a serialization key.
    SerialKeyCollision,
    /// This operation must be called directly or through a closure.
    DirectCallRequired,
    /// Explicit type arguments must select a function declaration.
    CallableTypeArguments,
    /// Propagating absence requires an Option return type.
    OptionPropagation,
    /// An inferred failing closure would wrap its result in another Result with the same error.
    NestedResult,
    /// A method or generator can wait where a dynamic trait method cannot.
    DynSlotSuspends,
    /// An optional chain calls a method that mutates its receiver.
    OptionalChainMutates,
    /// An optional chain starts with a Result.
    OptionalChainResult,
    /// An optional chain needs an Option receiver.
    OptionalChainNotOption,
    /// A built-in macro has the wrong arguments.
    MacroArguments,
    /// A macro name does not resolve to a declaration.
    UnknownMacro,
    /// The compiler cannot locate a macro invocation in its source file.
    SourceLocation,
    /// A compile-time input could not be read.
    IncludeNotFound,
    /// A compile-time input path leaves the package.
    IncludeOutsidePackage,
    /// An included text file contains invalid UTF-8.
    IncludeNotUtf8,
    /// An embedded value needs a concrete type.
    EmbedNeedsType,
    /// The requested type cannot be decoded as data at compile time.
    EmbedType,
    /// An embedded key needs an equality operation unavailable at compile time.
    EmbedKey,
    /// An embedded file has an unsupported extension.
    EmbedFormat,
    /// An embedded file cannot be decoded as the requested type.
    EmbedDecode,
    /// An obsolete actor operation has a replacement.
    RetiredActorBuiltin,
    /// A link's partition policy must be a labelled `LinkPartition` variant.
    LinkPartition,
    /// A spawn expression must name an actor, supervisor or declared set of children.
    SpawnTarget,
    /// A spawn argument sets a field initialized by the actor.
    ActorFieldDeferred,
    /// A lambda actor cannot return an actor handle.
    LambdaSelfEscape,
    /// A fork needs a call, a batch of calls or a block.
    ForkOperand,
    /// A task handle would leave its scope.
    TaskEscape,
    /// A select needs a source or timer arm and waits for its sources itself.
    SelectArm,
    /// A select source conflicts with a borrow held by another source.
    SelectBorrow,
    /// A mailbox declaration has a bound outside its allowed range.
    MailboxBound,
    /// This operation requires an actor context.
    ActorContextRequired,
    /// A sender may tighten admission only with .Reject.
    SenderAdmission,
    /// A one-shot timer can target only the current actor.
    TimerTarget,
    /// A timer cannot request `.Wait`.
    TimerWait,
    /// Strings do not support scalar or range assignment.
    StringIndexAssign,
    /// Distinct closures cannot share the required callable shape.
    ClosureShapeMismatch,
    /// Binary operands have incompatible types for the selected operator.
    BinaryOperandTypes,
    /// Range bounds have no common integer type.
    RangeBoundTypes,
    /// An actor attempted to wait for its own terminal release.
    ActorWaitsOnSelf,
    /// A `shutdown` call wrote a positional, unknown or repeated argument;
    /// it takes only `within:` and `code:`, each at most once.
    ShutdownArgument,
    /// A selected test root cannot be invoked by the test dispatcher.
    TestSignature,
    /// An actor spawn omitted a required state field or `init` parameter.
    MissingActorSpawnArgument,
    /// A spawn named a key that is neither a spawn-supplied state field nor
    /// an `init` (or supervisor) parameter.
    SpawnArgUnknown,
    /// A spawn named the same key more than once.
    SpawnArgDuplicate,
    /// A module constant initializer failed target-typed integer evaluation.
    ConstInitializer,
    /// A `#[wire]` field marked `optional` does not resolve to `Option<T>`.
    ///
    /// This is an admission rule, rather than an encode/decode rule: wire
    /// codecs may only rely on absence semantics after the field's Hew type
    /// proves it can represent `None`.
    WireOptionalFieldRequiresOption,
    /// A distributed service cannot fit in the bounded offer.
    WireServiceContract,
    /// A supervisor-declaration check failed. `subkind` names the specific
    /// `E_SUPERVISOR_*` diagnostic so JSON `code` / LSP `data.kind` consumers
    /// can differentiate the supervisor family instead of collapsing every
    /// supervisor error onto one generic kind.
    SupervisorError {
        /// The specific supervisor check that failed.
        subkind: SupervisorErrorKind,
    },
    /// Execution-context reader used outside an actor handler context
    ContextReaderOutsideHandler,
    /// An actor method was called outside its turn or from a callback that
    /// cannot safely read its state. The diagnostic identifies the escape,
    /// state change or suspension responsible.
    ///
    /// Envelope code: `E_ACTOR_METHOD_OUTSIDE`.
    ActorMethodOutsideActor {
        reason: ActorMethodRefusal,
    },
    /// Wrong number of arguments
    ArityMismatch,
    /// Generic bounds not satisfied
    BoundsNotSatisfied,
    /// Cannot infer type
    InferenceFailed,
    /// Match expression is not exhaustive
    NonExhaustiveMatch,
    /// Name defined multiple times
    DuplicateDefinition,
    /// A declaration reuses a compiler-emitted primitive or structural type name.
    ReservedTypeName,
    /// Assigning to immutable variable
    MutabilityError,
    LocalUninitialized,
    LocalConditionalInit,
    /// Return statement type doesn't match function signature
    ReturnTypeMismatch,
    /// Value used after it was moved to an actor
    UseAfterMove,
    /// A linear value was used after its unique consume operation.
    UseAfterConsume,
    /// A delivery token escaped its owning interceptor protocol.
    InterceptEscape,
    /// A delivery interceptor waits outside its continuation.
    InterceptWait,
    /// An attempt to construct or mutate a trace snapshot or inspect its opaque identifiers.
    TraceContext,
    /// A metadata key was not declared by a constant constructor.
    MetaKey,
    /// A single metadata scope assigned the same declaration twice.
    MetaDuplicate,
    /// A metadata value is incompatible with its wire schema.
    MetaSchema,
    /// Mutation of borrowed storage requires an independent clone or owner.
    OwnMutateBorrowed,
    /// A linear value written where a type that would release it on drop is
    /// expected.
    OwnLinearErasure,
    /// A `#[resource]` / `#[opaque]` type's `close` method borrows its
    /// receiver instead of consuming it. A borrowing `close` runs the
    /// implicit scope-exit release a second time when called explicitly.
    ResourceCloseMustConsume,
    /// A `#[resource]` type declares no inherent `close` method.
    ResourceMissingClose,
    /// A `#[resource]` type's inherent `close` method returns a non-unit type.
    ResourceCloseMustReturnUnit,
    /// A generic `#[opaque]` type carries `#[resource]`, which has no
    /// per-instance release ABI.
    ResourceGenericUnsupported,
    /// A lambda actor handle was called with `.send(msg)`.
    LambdaActorSend,
    /// A `close` method or `#[on(abandon)]` action may suspend.
    ResourceCloseSuspends,
    /// Code that promised not to wait may suspend.
    NowaitSuspends,
    /// A trait impl supplies a reserved `close` method.
    ResourceTraitClose,
    /// A method called by the runtime may suspend.
    RuntimeHookSuspends,
    /// A `#[linear]` type marks no inherent method `#[on(abandon)]`.
    LinearMissingAbandon,
    /// A `#[linear]` type marks more than one method `#[on(abandon)]`.
    LinearDuplicateAbandon,
    /// An `#[on(abandon)]` method is not `fn name(consume self)` returning unit.
    AbandonSignature,
    /// `#[on(abandon)]` sits somewhere other than an inherent method of a
    /// `#[linear]` type.
    AbandonNotLinear,
    /// `#[linear]` marks an enum or an `#[opaque]` type; an abandonment
    /// action releases only a record.
    LinearNotRecord,
    /// A `#[resource]`/`#[linear]` value parameter of an `extern` fn or a
    /// bodyless trait method signature does not say `consume`.
    BoundaryResourceMustConsume,
    /// Yield used outside a generator function
    YieldOutsideGenerator,
    /// A `gen fn` return-type annotation spells the generator handle
    /// (`Generator<Y, R>`) instead of the yield type `Y` (HEW-SPEC-2026
    /// §4.12). The compiler synthesizes the handle wrapper itself; naming it
    /// in the annotation says the body yields handles, not `Y` values.
    GenReturnSpelling,
    /// A statement-position `Result` whose error is discarded implicitly.
    /// Deliberate discard is written as `let _ = ...`.
    ResultDropped,
    /// A failure edge (`?` or `return error`) whose error type is neither the
    /// function's error type, erasable into its `dyn` error type, nor covered
    /// by a declared `impl From<E> for F`.
    ErrorNoConversion,
    /// A failure exit (`return error`, or `?` on a `Result`) in a body with
    /// no failure edge. A failure leaves only through a declared `fails E`;
    /// a `-> Result<T, E>` return is a value its body produces.
    NoFailureEdge,
    /// An `impl From<S> for T` that the failure-edge rule cannot use: the
    /// identity conversion, a `dyn` target, or a bare type-parameter source.
    FromInvalid,
    /// A block-like form used as a statement that produces a value other than
    /// `()`. The statement ends at its `}` and the value would be dropped
    /// silently; parenthesize it to use the value, or discard it with
    /// `let _ =`.
    BlockStatementValue,
    /// Actor types form a reference cycle via actor-handle fields
    ActorRefCycle,
    /// A payload type can reach itself through strong Rc storage.
    StrongRcCycle,
    /// A value-typed enum/record/struct contains itself by value, directly or
    /// through another inline value type, making its layout infinitely sized.
    RecursiveValueType {
        /// Recursive type being rejected.
        type_name: String,
        /// Value type reached by the reported field/variant edge.
        referenced_type: String,
    },
    /// Variable defined but never used
    UnusedVariable,
    /// Variable declared `var` but never reassigned
    UnusedMut,
    /// Code style suggestion (e.g., `while true` → `loop`)
    StyleSuggestion,
    /// Imported module never referenced
    UnusedImport,
    /// `is TypeName` where the static LHS type already equals the RHS type
    /// pattern, so the comparison is a compile-time tautology that lowers
    /// to `true` and silently dead-codes the `else` branch.
    RedundantIs,
    /// Code after a `return`, `break`, or `continue` is never executed
    UnreachableCode,
    /// A variable binding shadows a binding from an outer scope
    Shadowing,
    /// A local binding reuses the name of an actor field or a module constant,
    /// which bare names would then make ambiguous.
    ForbiddenShadowing,
    /// Impl block violates the orphan rule: neither the type nor the trait is local
    OrphanImpl,
    /// An impl for a type that cannot have one yet, such as a tuple
    ImplReceiver,
    /// A written impl of `Send` or `Sync`, which the compiler derives
    DerivedPredicateImpl,
    /// An impl whose receiver is a bare type parameter
    BlanketImpl,
    /// A trait that is, directly or through others, its own supertrait
    SupertraitCycle,
    /// Feature is not available on the selected compilation target
    PlatformLimitation,
    /// A declaration whose members reach it at a growing instantiation, so
    /// §1.1's member walk has no finite fixpoint and the type has no class.
    /// The refusal is stated rather than left as a missing `type_facts` row.
    ClassRecursion,
    /// Polymorphic recursion or a generic instantiation chain exceeded the
    /// finite specialization hop, instance, or type-complexity budget.
    SpecializationLimit,
    /// An index or slice needs a vector element representation unavailable on this backend.
    VecElementLimit,
    /// The lambda actor has no callable binding for its own handle.
    LambdaActorCallLimit,
    /// A lambda actor would own its own handle.
    RecursiveLambdaActor,
    /// A `machine` declaration breaks a state-machine rule: a transition
    /// that does not produce its target, a jump out of its block, an impure
    /// evaluator, or a malformed hierarchy.
    MachineDeclaration,
    /// Import cannot be resolved: module not found or failed to parse
    UnresolvedImport,
    /// A foreign view cannot be owned by a child task.
    ForkBorrowCapture {
        binding: String,
    },
    /// An immutable foreign boundary view appeared outside an extern signature.
    BorrowTypeOutsideExternSignature,
    /// A value passed through the `...` of a C variadic extern has no C
    /// variadic representation.
    VariadicArgument,
    /// Branches of an or-pattern bind different names.
    OrPatternBindingMismatch,
    /// User wrote `Task<T>` in a source type position (annotation, return type,
    /// parameter type, struct field). `Task<T>` is a compiler-internal type; it
    /// cannot be named in user source. Bindings of this type are inferred from
    /// `let name = fork expr` context only.
    TaskNotNameable,
    /// A retired actor-handle spelling (`LocalPid<A>`, `Pid<A>`,
    /// `LambdaPid<M, R>`) was written in a type position. An actor is the type
    /// of its handle, so the actor's own name is the only spelling.
    ///
    /// Envelope code: `E_ACTOR_HANDLE_TYPE`.
    ActorHandleTypeNotNameable,
    /// An operation that requires an `unsafe { ... }` block was performed
    /// outside of one.  The `operation` field names the specific unsafe
    /// construct (e.g. `"raw pointer dereference"`, `"extern fn call"`).
    ///
    /// Envelope code: `E_UNSAFE_REQUIRED`.
    UnsafeOperationRequiresBlock {
        /// Short identifier for the unsafe operation, e.g. `"raw pointer dereference"`.
        operation: String,
    },
    /// A raw-pointer operation was used inside `unsafe { ... }` but the
    /// compiler does not lower it to HIR/MIR/codegen.  Emitted so
    /// users get a deterministic, source-located rejection instead of a
    /// later "unsupported expression" failure deep in lowering.
    ///
    /// Envelope code: `E_RAW_POINTER_OP`.
    RawPointerOpNotLowered {
        /// Short identifier for the raw-pointer operation, e.g.
        /// `"raw pointer dereference"`.
        operation: String,
    },
    /// A trait is used in `dyn` position but violates the v0.5 object-safety
    /// predicate.  Object safety in v0.5 rejects traits with generic methods
    /// (`fn foo<U>(self, u: U)`) and traits with `Self`-returning methods
    /// (`fn clone(self) -> Self`) at every `T → dyn Trait` coercion site.
    ///
    /// Envelope code: `E_TRAIT_NOT_OBJECT_SAFE`.
    TraitNotObjectSafe {
        /// Trait whose dyn-coercion was rejected.
        trait_name: String,
        /// Method name that broke object safety.
        method_name: String,
        /// Short reason: `"generic method"` or `"Self-returning method"`.
        reason: &'static str,
    },
    /// A trait object omits required associated-type bindings.
    ///
    /// Rust-aligned object safety requires every associated type declared by a
    /// trait to be fully projected in `dyn Trait` position, e.g.
    /// `dyn Iterator<Item = int>` instead of bare `dyn Iterator`.
    ///
    /// Envelope code: `E_MISSING_ASSOC_TYPE_BINDING`.
    MissingAssocTypeBinding {
        /// Trait whose dyn-object projection was incomplete.
        trait_name: String,
        /// Associated type names missing from the projection.
        missing: Vec<String>,
    },
    /// A closure implicitly captured a non-`Copy` binding by value.
    ///
    /// Closure captures are independent values; non-clone values must be captured
    /// with an explicit `move |...|` closure so the source binding is consumed
    /// at a visible source span.
    ClosureExplicitMoveRequired {
        /// Captured binding name.
        name: String,
        /// User-facing type of the captured binding.
        ty: String,
    },
    /// A regular fn-closure attempted to capture a lambda-actor handle
    /// (`actor(M) -> R`) from an enclosing scope and call it with call syntax.
    ///
    /// Lambda-actor handles have no materialization protocol through a closure
    /// capture env: the handle's release is owned by its spawning-scope slot,
    /// not by an env-loaded copy, so a captured copy would release the wrapper
    /// twice. Until a full env-materialization protocol exists, fn-closure
    /// capture of lambda handles is refused at the checker boundary.
    ///
    /// Envelope code: `E_CLOSURE_CAPTURES_LAMBDA_HANDLE`.
    ClosureCapturesDuplexHandle {
        /// Name of the captured binding.
        name: String,
    },
    /// A dyn associated-type binding could not be projected from the concrete impl.
    ///
    /// Envelope code: `E_ASSOC_TYPE_PROJECTION`.
    AssocTypeProjectionFailed {
        /// Concrete type being coerced into a dyn trait object.
        type_name: String,
        /// Trait whose associated type projection failed.
        trait_name: String,
        /// Associated type name that failed to project.
        assoc_name: String,
    },
    /// An `extern "rt"` function declaration names a symbol that is not in
    /// the `stable` section of `scripts/runtime-export-classification.toml`.
    ///
    /// `extern "rt"` is the user-facing surface for runtime functions that
    /// the Hew compiler validates at check time. Only symbols in the `stable`
    /// classification are legal `extern "rt"` targets; `non-declarable` symbols are
    /// scheduler/lifecycle-only and must not be named in user code.
    ///
    /// Envelope code: `E_EXTERN_RT_SYMBOL`.
    ExternRtSymbolUnclassified {
        /// The symbol name from the `extern "rt"` declaration.
        symbol_name: String,
        /// Actionable hint for the user.
        hint: String,
    },
    /// Two source extern declarations bind the same concrete C symbol with
    /// different parameter/result types, variadic shape, or ownership modes.
    ///
    /// Envelope code: `E_CONFLICTING_EXTERN`.
    ConflictingExternDeclaration {
        /// The concrete linker symbol named by both declarations.
        symbol_name: String,
    },
    /// A `gen { }` generator block whose body contains no `yield` expression.
    ///
    /// The checker infers the yield type from `yield` expressions inside the
    /// body via unification.  When no `yield` is present the yield type-variable
    /// remains unbound, so the generator's element type cannot be determined.
    ///
    /// Envelope code: `E_EMPTY_GENERATOR`.
    EmptyGenerator,
    /// A closure referenced its own let-binding name inside its body.
    ///
    /// By-value capture cannot capture a value before construction without
    /// cycles. Recursive closures require a fixed-point surface that v0.5
    /// intentionally does not expose; use a named function instead.
    ///
    /// Envelope code: `E_CLOSURE_RECURSIVE`.
    ClosureRecursive {
        /// The name of the binding the closure attempted to capture recursively.
        name: String,
    },
    /// A constructor or struct-variant match arm contains a payload subpattern
    /// that is not a plain binding (`x`) or wildcard (`_`).
    ///
    /// The v0.5 payload subpattern surface is binding/wildcard-only.  Literal
    /// tests (`Shape::Line(1)`), nested constructors (`Shape::Line(Other::Foo)`),
    /// tuple/struct destructures inside a payload, and or-patterns inside a
    /// payload are not yet lowered.  Accepting them silently would produce an
    /// incorrect wildcard match, so the checker rejects them.
    ///
    /// Envelope code: `E_PAYLOAD_SUBPATTERN`.
    UnsupportedPayloadSubpattern {
        /// Variant constructor whose payload subpattern was rejected.
        variant_name: String,
        /// Short human-readable label for the rejected subpattern kind,
        /// e.g. `"literal"`, `"nested constructor"`, `"tuple"`, `"struct"`,
        /// or `"or-pattern"`.
        kind_label: String,
    },
    /// A `re"..."` regex literal (in expression or pattern position) contains
    /// an invalid regex pattern rejected by the `regex` crate.
    ///
    /// The checker validates every regex literal at compile time using the
    /// same engine the runtime uses, so syntactically invalid patterns are
    /// a hard error before any code is emitted.
    ///
    /// Envelope code: `E_INVALID_REGEX`.
    InvalidRegexLiteral {
        /// The offending pattern string (as it appears in source, after
        /// delimiter normalization).
        pattern: String,
        /// The error message from `regex::Regex::new`.
        error: String,
    },
    /// A regex pattern in a match arm is used against a non-`string`
    /// scrutinee.  Regex matching is defined only over `string` values.
    ///
    /// Envelope code: `E_REGEX_NOT_STRING`.
    RegexPatternNotString {
        /// User-facing representation of the actual scrutinee type.
        actual_ty: String,
    },
    /// A `#[extern_symbol("…")]` template is malformed or cannot expand
    /// for the receiver's representation.
    ///
    /// The grammar is deliberately narrow (literal runs of
    /// `[A-Za-z0-9_]` interleaved with `{T}` placeholders); see the
    /// `extern_symbol` module for the full spec. `reason` is the
    /// short, deterministic string from
    /// `TemplateError::reason()` or the receiver-specific expansion failure.
    ///
    /// Envelope code: `E_EXTERN_SYMBOL_TEMPLATE`.
    InvalidExternSymbolTemplate {
        /// Short deterministic reason; safe to pin in tests.
        reason: String,
    },
    /// An impl-block method's declared signature does not match the trait
    /// method's signature after substituting `Self` with the impl target type
    /// and the trait's type parameters with the impl-supplied type arguments.
    ///
    /// Emitted at the impl method's declaration span so the diagnostic fires
    /// locally where the user wrote the wrong shape, instead of cascading
    /// downstream as a confusing "type does not satisfy trait" at a call site.
    ///
    /// Envelope code: `E_TRAIT_IMPL_SIGNATURE`.
    TraitImplSignatureMismatch {
        /// Trait whose method declaration was violated.
        trait_name: String,
        /// Method name whose impl-side signature diverges from the trait.
        method_name: String,
        /// Short label for the kind of divergence: `"arity"`, `"parameter"`,
        /// or `"return type"`. Used by tests to pin diagnostic precision.
        detail: &'static str,
    },
    /// An `impl <Trait> for <Type>` omits one or more REQUIRED (bodyless) trait
    /// methods. The required method set is resolved through the trait's
    /// owner-qualified identity, so a same-name trait collision cannot leak a
    /// neighbour's method set into the comparison. Fail-closed: an impl missing
    /// a required method is rejected at the impl site rather than accepted and
    /// surfacing later as a confusing call-site failure.
    ///
    /// Envelope code: `E_TRAIT_IMPL_MISSING_METHOD`.
    TraitImplMissingMethods {
        /// Trait whose required method(s) the impl failed to provide.
        trait_name: String,
        /// The impl target type.
        type_name: String,
        /// Sorted names of the required methods that are missing.
        methods: Vec<String>,
    },
    /// An `impl <Trait> for <Type>` declares one or more methods that the trait
    /// does not declare. The known method set is resolved through the trait's
    /// owner-qualified identity. Fail-closed: an extraneous method is a
    /// contract error rejected at the impl site.
    ///
    /// Envelope code: `E_TRAIT_IMPL_EXTRA_METHOD`.
    TraitImplExtraMethods {
        /// Trait the impl is for.
        trait_name: String,
        /// The impl target type.
        type_name: String,
        /// Sorted names of the impl methods that are not on the trait.
        methods: Vec<String>,
    },
    /// Distinct source impls claim the same resolved trait and impl head,
    /// including positional trait arguments and alpha-equivalent impl binders.
    /// Explicit source may still override implicit prelude implementations.
    /// Builtin receivers additionally reject different `Self` shapes for one
    /// constructor and trait, because their dispatch side tables cannot
    /// represent multiple applicability proofs. This does not change the
    /// accepted generic/concrete specializations of user-record impls.
    ///
    /// Envelope code: `E_CONFLICTING_IMPL`.
    ConflictingTraitImpl {
        /// Trait being implemented more than once for the same constructor.
        trait_name: String,
        /// The type constructor (e.g. `Vec`, `HashMap`, or a user record name)
        /// that already has an impl of this trait.
        type_name: String,
    },
    /// A refutable pattern was used in a `let` binding.
    ///
    /// `let` bindings have no failure arm, so only irrefutable patterns
    /// (plain identifiers, wildcards, product-type records/structs, and
    /// tuples) are legal. Enum variants, literal patterns, and or-patterns
    /// are refutable and must be used in `if let` or `match` instead.
    ///
    /// Envelope code: `E_REFUTABLE_LET`.
    RefutableLetPattern {
        /// Human-readable name of the rejected pattern kind,
        /// e.g. `"enum variant pattern"`, `"literal pattern"`, or `"or-pattern"`.
        kind_label: String,
    },
    /// A `let … else { … }` clause whose else block does not diverge.
    ///
    /// The else block of a let-else runs when the refutable pattern fails to
    /// match. Because control must not fall through to the binding (there is
    /// no value bound on the failure path), the else block MUST diverge —
    /// `return`, `break`, `continue`, a `!`-typed call, or any block whose
    /// type is `Ty::Never`. A non-diverging else block would let execution
    /// reach code that reads an unbound binder, so it is rejected.
    ///
    /// Envelope code: `E_LET_ELSE_FALLTHROUGH`.
    LetElseDoesNotDiverge,
    /// A named call argument matches no parameter of the resolved callee.
    NamedArgUnknown,
    /// A call supplies one parameter twice, by name or by name after position.
    NamedArgDuplicate,
    /// A call that names arguments leaves parameters unsupplied.
    NamedArgMissing,
    /// A callee whose parameters carry no names (a function value, a tuple
    /// constructor or a positional builtin) received a named argument.
    NamedArgUnnamedCallee,
    /// An impl method renames a parameter its trait declares.
    ImplParamNameMismatch,
    /// A function carrying `#[intrinsic("…")]` was declared outside the
    /// designated stdlib-floor modules.
    ///
    /// The `#[intrinsic]` surface is compiler-internal-only: user-declarable
    /// intrinsics would leak unsafe/aliasing primitives onto the surface. Any
    /// module not on the floor allowlist, including the root module, is
    /// rejected.
    ///
    /// Envelope code: `E_INTRINSIC_OUTSIDE_FLOOR`.
    IntrinsicOutsideFloor {
        /// The intrinsic catalog key from the `#[intrinsic("…")]` attribute.
        intrinsic_key: String,
        /// The module path where the declaration appeared (`"(root)"` for the
        /// user's root module).
        module: String,
    },
    /// A `#[intrinsic("…")]` attribute was placed on an impl-block method
    /// rather than a top-level free function.
    ///
    /// `#[intrinsic]` is valid **only** on top-level free
    /// functions inside a stdlib-floor module. Impl methods, trait-impl
    /// methods, and actor methods are never intrinsics — the compiler wires
    /// intrinsics to standalone catalog entries, not to method dispatch
    /// slots. Fail-closed: a method-shaped declaration is rejected even if
    /// it appears inside an allowlisted floor module, and is never inserted
    /// into `intrinsic_declarations`.
    ///
    /// Envelope code: `E_INTRINSIC_ON_METHOD`.
    IntrinsicOnMethod {
        /// The intrinsic catalog key from the `#[intrinsic("…")]` attribute.
        intrinsic_key: String,
        /// The fully-qualified method key (`"Type::method"`) that carried
        /// the attribute. Used by tests to pin diagnostic precision.
        method_key: String,
    },
    /// A canonical stdlib intrinsic declaration does not match the semantic
    /// runtime contract selected by its exact intrinsic key.
    ///
    /// The declaration is never admitted into `intrinsic_declarations`, so a
    /// stale or malformed compiler-owned source signature cannot reach HIR as
    /// a runtime call with different argument or result types.
    ///
    /// Envelope code: `E_INTRINSIC_SIGNATURE_MISMATCH`.
    IntrinsicSignatureMismatch {
        /// The closed intrinsic catalogue key.
        intrinsic_key: String,
    },
    /// A compiler-internal substrate attribute (e.g. `#[lang_item]`,
    /// `#[intrinsic]`, `#[runtime_capability]`, `#[runtime]`) was used outside
    /// the canonical standard library (`std/`).
    ///
    /// Per HEW-SPEC-2026 §12.6, substrate attributes outside `std/` report
    /// `E_UNKNOWN_ATTRIBUTE` in the same way an invented attribute name does.
    ///
    /// Envelope code: `E_UNKNOWN_ATTRIBUTE`.
    UnknownAttribute {
        /// The attribute name (without `#[...]`).
        name: String,
    },
    /// A struct-init expression attempted to directly construct an `#[opaque]`
    /// handle type.
    ///
    /// Opaque handles are pointer-shaped runtime resources (e.g. `Deque`,
    /// `net.Listener`) with no user-visible fields. They carry no constructible
    /// record layout — the type is lowered to a bare pointer in codegen, and
    /// the field-order table has no entry for it. Attempting to construct one
    /// with `Handle {}` syntax reaches the MIR lowering path and trips a
    /// misleading `E_NOT_YET_IMPLEMENTED` note. This error is emitted at the
    /// checker layer to replace that downstream noise with a clean, actionable
    /// diagnostic.
    ///
    /// Envelope code: `E_OPAQUE_CONSTRUCT`.
    OpaqueDirectConstruct {
        /// The resolved type name of the opaque handle (e.g. `"Deque"`,
        /// `"net.Listener"`).
        type_name: String,
    },
    /// An `#[opaque]` handle type was used as a receive-fn (actor message)
    /// parameter, directly or nested inside a record/enum/tuple payload.
    ///
    /// Actor message payloads are CBOR-serialized to cross the mailbox
    /// dispatch boundary, but opaque handles are pointer-shaped runtime
    /// resources (e.g. `net.Listener`, `net.Connection`) with no record
    /// layout, so they cannot be serialized. Without this checker-layer
    /// diagnostic the failure surfaces late as a raw codegen-front
    /// `wire CBOR serialize: named type ... is not a registered record
    /// layout` message that names an internal wire detail instead of the
    /// offending parameter. The handle should be opened/constructed locally
    /// inside the handler instead of being sent as a message.
    ///
    /// Envelope code: `E_OPAQUE_MESSAGE_PAYLOAD`.
    OpaqueMessagePayload {
        /// The resolved name of the opaque handle type reached at or within
        /// the parameter (e.g. `"Listener"`, `"net.Connection"`).
        type_name: String,
        /// The `actor::handler` key the offending parameter belongs to.
        handler: String,
    },
    /// A cross-module or cross-package reference to a `private` symbol.
    ///
    /// `private` symbols are accessible only within the module that declares
    /// them.  Referencing one from a different module is a hard error that
    /// prevents compilation.
    ///
    /// Envelope code: `E_VISIBILITY_PRIVATE`.
    VisibilityViolationPrivate {
        /// The name of the symbol that was referenced illegally.
        symbol: String,
        /// The dotted module path where the symbol is declared.
        decl_module: String,
        /// The dotted module path from which the illegal access was made.
        acc_module: String,
    },
    /// A cross-package reference to a `package`-visible symbol.
    ///
    /// `package` symbols are accessible anywhere within the same package
    /// (modules sharing the same parent-directory path).  Referencing one
    /// from outside its package is a hard error.
    ///
    /// Envelope code: `E_VISIBILITY_PACKAGE`.
    VisibilityViolationPackage {
        /// The name of the symbol that was referenced illegally.
        symbol: String,
        /// The dotted module path where the symbol is declared.
        decl_module: String,
        /// The dotted package path the symbol belongs to (parent of `decl_module`).
        decl_package: String,
        /// The dotted module path from which the illegal access was made.
        acc_module: String,
    },
    /// A finding from the semantic lint pass ([`crate::check::Checker::run_lints`]).
    ///
    /// Carries the originating [`LintId`] so suppression, `--Werror`, and the
    /// docs site can key off the specific lint. The reporting severity is
    /// decided by the configured [`crate::check::LintLevel`] (`Warn` →
    /// [`Severity::Warning`], `Deny` → [`Severity::Error`]); `Allow` lints are
    /// never emitted.
    Lint(LintId),
}

impl TypeErrorKind {
    /// Return the stable string key for this error kind.
    ///
    /// These keys are part of the LSP/WASM diagnostic protocol and must not
    /// change without a corresponding update to editor integrations.
    #[must_use]
    #[expect(
        clippy::too_many_lines,
        reason = "the exhaustive diagnostic protocol mapping stays centralized"
    )]
    pub fn as_kind_str(&self) -> &'static str {
        match self {
            Self::Mismatch { .. } => "E_TYPE_MISMATCH",
            Self::UndefinedVariable => "E_UNDEFINED_VARIABLE",
            Self::UndefinedType => "E_UNDEFINED_TYPE",
            Self::UndefinedFunction => "E_UNDEFINED_FUNCTION",
            Self::UndefinedField => "E_UNDEFINED_FIELD",
            Self::UndefinedMethod => "E_UNDEFINED_METHOD",
            Self::MissingField => "E_MISSING_FIELD",
            Self::InvalidOperator => "E_INVALID_OPERATOR",
            Self::NotComparable => "E_NOT_COMPARABLE",
            Self::NotIndexable => "E_NOT_INDEXABLE",
            Self::IndexOutOfRange => "E_INDEX_OUT_OF_RANGE",
            Self::DivisionByZero => "E_DIVISION_BY_ZERO",
            Self::ShiftOverflow => "E_SHIFT_OVERFLOW",
            Self::InvalidDuration => "E_INVALID_DURATION",
            Self::InvalidStdlibArgument => "E_INVALID_STDLIB_ARG",
            Self::NotIterable => "E_NOT_ITERABLE",
            Self::BreakOutsideLoop => "E_BREAK_OUTSIDE_LOOP",
            Self::UnknownLoopLabel => "E_UNKNOWN_LOOP_LABEL",
            Self::DeferEscape => "E_DEFER_ESCAPE",
            Self::TryOperand => "E_TRY_OPERAND",
            Self::DuplicateField => "E_DUPLICATE_FIELD",
            Self::PatternMissingFields => "E_PATTERN_MISSING_FIELDS",
            Self::RefutableFor => "E_REFUTABLE_FOR",
            Self::RangePattern => "E_RANGE_PATTERN",
            Self::MainSignature => "E_MAIN_SIGNATURE",
            Self::InvalidAwait => "E_INVALID_AWAIT",
            Self::NotCloneable => "E_NOT_CLONEABLE",
            Self::ArrayLength => "E_ARRAY_LENGTH",
            Self::AmbiguousTraitMethod => "E_AMBIGUOUS_METHOD",
            Self::AmbiguousType => "E_AMBIGUOUS_NAME",
            Self::BareVariantExpr => "E_BARE_VARIANT_EXPR",
            Self::BareVariantPattern => "E_BARE_VARIANT_PATTERN",
            Self::ContextVariantNoType => "E_CONTEXT_VARIANT_NO_TYPE",
            Self::ContextVariantAmbiguous => "E_CONTEXT_VARIANT_AMBIGUOUS",
            Self::ImportBindingCollision => "E_IMPORT_BINDING_COLLISION",
            Self::ImportPreludeCollision => "E_IMPORT_PRELUDE_COLLISION",
            Self::PreludeDeclCollision => "E_PRELUDE_DECL_COLLISION",
            Self::MalformedStdSource => "E_MALFORMED_STD_SOURCE",
            Self::ModuleUsedAsValue => "E_MODULE_USED_AS_VALUE",
            Self::TypeUsedAsValue => "E_TYPE_USED_AS_VALUE",
            Self::PathMemberNotFound => "E_PATH_MEMBER_NOT_FOUND",
            Self::AssocItemAmbiguous => "E_ASSOC_ITEM_AMBIGUOUS",
            Self::PathKindMismatch => "E_PATH_KIND_MISMATCH",
            Self::InvalidSend => "E_NOT_SEND",
            Self::CheckerInvariant => "CheckerInvariant",
            Self::ElementNoCopy => "E_ELEMENT_NO_COPY",
            Self::LinearElementRelease => "E_OWN_ELEMENT_RELEASE",
            Self::IsValueType => "E_IS_VALUE_TYPE",
            Self::CollectionElement => "E_COLLECTION_ELEMENT",
            Self::ElementEquality => "E_ELEMENT_EQUALITY",
            Self::RcPayload => "E_RC_PAYLOAD",
            Self::LiteralOutOfRange => "E_LITERAL_OUT_OF_RANGE",
            Self::LiteralSpread => "E_LITERAL_SPREAD",
            Self::OpenRange => "E_OPEN_RANGE",
            Self::DestructurePattern => "E_DESTRUCTURE_PATTERN",
            Self::TimestampFields => "E_TIMESTAMP_FIELDS",
            Self::WhereSubject => "E_WHERE_SUBJECT",
            Self::DynBound => "E_DYN_BOUND",
            Self::RecursiveAlias => "E_RECURSIVE_ALIAS",
            Self::DropImpl => "E_DROP_IMPL",
            Self::ExternAbi => "E_EXTERN_ABI",
            Self::HostExport => "E_HOST_EXPORT",
            Self::OffloadSignature => "E_OFFLOAD_SIGNATURE",
            Self::BlockingOnSignature => "E_BLOCKING_ON_SIGNATURE",
            Self::MacroUnboundName => "E_MACRO_UNBOUND_NAME",
            Self::MacroPrivateReference => "E_MACRO_PRIVATE_REFERENCE",
            Self::PackageManifest => "E_PACKAGE_MANIFEST",
            Self::AttributeArgument => "E_ATTRIBUTE_ARGUMENT",
            Self::ActorRequired => "E_ACTOR_REQUIRED",
            Self::DeliveryArguments => "E_DELIVERY_ARGUMENTS",
            Self::DeliveryFields => "E_DELIVERY_FIELDS",
            Self::MessageRecovery => "E_MESSAGE_RECOVERY",
            Self::RequestTarget => "E_REQUEST_TARGET",
            Self::CompletionCycle => "E_COMPLETION_CYCLE",
            Self::MailboxReply => "E_MAILBOX_REPLY",
            Self::CoalesceKey => "E_COALESCE_KEY",
            Self::DuplicateHook => "E_DUPLICATE_HOOK",
            Self::InterceptSignature => "E_INTERCEPT_SIGNATURE",
            Self::HookSignature => "E_HOOK_SIGNATURE",
            Self::EverySignature => "E_EVERY_SIGNATURE",
            Self::GenericHandler => "E_GENERIC_HANDLER",
            Self::ActorFieldUninitialized => "E_ACTOR_FIELD_UNINITIALIZED",
            Self::ActorFieldConditionalInit => "E_ACTOR_FIELD_CONDITIONAL_INIT",
            Self::ServiceWire => "E_SERVICE_WIRE",
            Self::ServiceInterface => "E_SERVICE_INTERFACE",
            Self::ServiceHandler => "E_SERVICE_HANDLER",
            Self::WireVariantTag => "E_WIRE_VARIANT_TAG",
            Self::SerialSkip => "E_SERIAL_SKIP",
            Self::SerialKeyCollision => "E_SERIAL_KEY_COLLISION",
            Self::DirectCallRequired => "E_DIRECT_CALL_REQUIRED",
            Self::CallableTypeArguments => "E_CALLABLE_TYPE_ARGUMENTS",
            Self::OptionPropagation => "E_OPTION_PROPAGATION",
            Self::NestedResult => "E_NESTED_RESULT",
            Self::DynSlotSuspends => "E_DYN_SLOT_SUSPENDS",
            Self::OptionalChainMutates => "E_OPTIONAL_CHAIN_MUTATES",
            Self::OptionalChainResult => "E_OPTIONAL_CHAIN_RESULT",
            Self::OptionalChainNotOption => "E_OPTIONAL_CHAIN_NOT_OPTION",
            Self::MacroArguments => "E_MACRO_ARGUMENTS",
            Self::UnknownMacro => "E_UNKNOWN_MACRO",
            Self::SourceLocation => "E_SOURCE_LOCATION",
            Self::IncludeNotFound => "E_INCLUDE_NOT_FOUND",
            Self::IncludeOutsidePackage => "E_INCLUDE_OUTSIDE_PACKAGE",
            Self::IncludeNotUtf8 => "E_INCLUDE_NOT_UTF8",
            Self::EmbedNeedsType => "E_EMBED_NEEDS_TYPE",
            Self::EmbedType => "E_EMBED_TYPE",
            Self::EmbedKey => "E_EMBED_KEY",
            Self::EmbedFormat => "E_EMBED_FORMAT",
            Self::EmbedDecode => "E_EMBED_DECODE",
            Self::RetiredActorBuiltin => "E_RETIRED_ACTOR_BUILTIN",
            Self::LinkPartition => "E_LINK_PARTITION",
            Self::SpawnTarget => "E_SPAWN_TARGET",
            Self::ActorFieldDeferred => "E_ACTOR_FIELD_DEFERRED",
            Self::LambdaSelfEscape => "E_LAMBDA_SELF_ESCAPE",
            Self::ForkOperand => "E_FORK_OPERAND",
            Self::TaskEscape => "E_TASK_ESCAPE",
            Self::SelectArm => "E_SELECT_ARM",
            Self::SelectBorrow => "E_SELECT_BORROW",
            Self::TimerTarget => "E_TIMER_TARGET",
            Self::MailboxBound => "E_MAILBOX_BOUND",
            Self::ActorContextRequired => "E_ACTOR_CONTEXT_REQUIRED",
            Self::SenderAdmission => "E_SENDER_ADMISSION",
            Self::TimerWait => "E_TIMER_WAIT",
            Self::StringIndexAssign => "E_STRING_INDEX_ASSIGN",
            Self::ClosureShapeMismatch => "E_CLOSURE_SHAPE_MISMATCH",
            Self::BinaryOperandTypes => "E_BINARY_OPERAND_TYPES",
            Self::RangeBoundTypes => "E_RANGE_BOUND_TYPES",
            Self::ActorWaitsOnSelf => "E_ACTOR_WAITS_ON_SELF",
            Self::ShutdownArgument => "E_SHUTDOWN_ARG",
            Self::TestSignature => "E_TEST_SIGNATURE",
            Self::MissingActorSpawnArgument => "E_SPAWN_ARG_MISSING",
            Self::SpawnArgUnknown => "E_SPAWN_ARG_UNKNOWN",
            Self::SpawnArgDuplicate => "E_SPAWN_ARG_DUPLICATE",
            Self::ConstInitializer => "E_CONST_INITIALIZER",
            Self::WireServiceContract => "E_WIRE_SERVICE_CONTRACT",
            Self::WireOptionalFieldRequiresOption => "E_WIRE_OPTIONAL_REQUIRES_OPTION",
            Self::SupervisorError { subkind } => subkind.as_kind_str(),
            Self::ContextReaderOutsideHandler => "E_CONTEXT_READER_OUTSIDE_HANDLER",
            Self::ActorMethodOutsideActor { .. } => "E_ACTOR_METHOD_OUTSIDE",
            Self::ArityMismatch => "E_ARGUMENT_COUNT",
            Self::BoundsNotSatisfied => "E_TRAIT_BOUND",
            Self::InferenceFailed => "E_TYPE_ANNOTATION_NEEDED",
            Self::NonExhaustiveMatch => "E_NON_EXHAUSTIVE_MATCH",
            Self::DuplicateDefinition => "E_DUPLICATE_DEFINITION",
            Self::ReservedTypeName => "E_RESERVED_TYPE_NAME",
            Self::MutabilityError => "E_NOT_MUTABLE",
            Self::LocalUninitialized => "E_LOCAL_UNINITIALIZED",
            Self::LocalConditionalInit => "E_LOCAL_CONDITIONAL_INIT",
            Self::ReturnTypeMismatch => "E_RETURN_TYPE_MISMATCH",
            Self::UseAfterMove => "E_OWN_USE_AFTER_MOVE",
            Self::UseAfterConsume => "E_USE_AFTER_CONSUME",
            Self::InterceptEscape => "E_INTERCEPT_ESCAPE",
            Self::InterceptWait => "E_INTERCEPT_WAIT",
            Self::TraceContext => "E_TRACE_CONTEXT",
            Self::MetaKey => "E_META_KEY",
            Self::MetaDuplicate => "E_META_DUPLICATE",
            Self::MetaSchema => "E_META_SCHEMA",
            Self::OwnMutateBorrowed => "E_OWN_MUTATE_BORROWED",
            Self::OwnLinearErasure => "E_OWN_LINEAR_ERASURE",
            Self::ResourceCloseMustConsume => "E_RESOURCE_CLOSE_MUST_CONSUME",
            Self::ResourceMissingClose => "E_RESOURCE_MISSING_CLOSE",
            Self::ResourceCloseMustReturnUnit => "E_RESOURCE_CLOSE_MUST_RETURN_UNIT",
            Self::ResourceGenericUnsupported => "E_RESOURCE_GENERIC_UNSUPPORTED",
            Self::LambdaActorSend => "E_LAMBDA_ACTOR_SEND",
            Self::ResourceCloseSuspends => "E_RESOURCE_CLOSE_SUSPENDS",
            Self::NowaitSuspends => "E_NOWAIT_SUSPENDS",
            Self::ResourceTraitClose => "E_RESOURCE_TRAIT_CLOSE",
            Self::RuntimeHookSuspends => "E_RUNTIME_HOOK_SUSPENDS",
            Self::LinearMissingAbandon => "E_LINEAR_MISSING_ABANDON",
            Self::LinearDuplicateAbandon => "E_LINEAR_DUPLICATE_ABANDON",
            Self::AbandonSignature => "E_ABANDON_SIGNATURE",
            Self::AbandonNotLinear => "E_ABANDON_NOT_LINEAR",
            Self::LinearNotRecord => "E_LINEAR_NOT_RECORD",
            Self::BoundaryResourceMustConsume => "E_BOUNDARY_RESOURCE_MUST_CONSUME",
            Self::YieldOutsideGenerator => "E_YIELD_OUTSIDE_GENERATOR",
            Self::GenReturnSpelling => "E_GEN_RETURN_SPELLING",
            Self::ResultDropped => "E_RESULT_DROPPED",
            Self::ErrorNoConversion => "E_ERROR_NO_CONVERSION",
            Self::NoFailureEdge => "E_NO_FAILURE_EDGE",
            Self::FromInvalid => "E_FROM_INVALID",
            Self::BlockStatementValue => "E_BLOCK_STATEMENT_VALUE",
            Self::ActorRefCycle => "E_ACTOR_REF_CYCLE",
            Self::StrongRcCycle => "E_RC_CYCLE",
            Self::RecursiveValueType { .. } => "E_RECURSIVE_TYPE",
            Self::UnusedVariable => "UnusedVariable",
            Self::UnusedMut => "UnusedMut",
            Self::StyleSuggestion => "StyleSuggestion",
            Self::UnusedImport => "UnusedImport",
            Self::RedundantIs => "RedundantIs",
            Self::UnreachableCode => "UnreachableCode",
            Self::Shadowing => "Shadowing",
            Self::ForbiddenShadowing => "E_FORBIDDEN_SHADOWING",
            Self::OrphanImpl => "E_ORPHAN_IMPL",
            Self::ImplReceiver => "E_IMPL_RECEIVER",
            Self::DerivedPredicateImpl => "E_DERIVED_PREDICATE_IMPL",
            Self::BlanketImpl => "E_BLANKET_IMPL",
            Self::SupertraitCycle => "E_SUPERTRAIT_CYCLE",
            Self::PlatformLimitation => "E_TARGET_UNSUPPORTED",
            Self::ClassRecursion => "E_LIMIT_CLASS_RECURSION",
            Self::SpecializationLimit => "E_LIMIT_SPECIALIZATION",
            Self::VecElementLimit => "E_LIMIT_VEC_ELEMENT",
            Self::LambdaActorCallLimit => "E_LIMIT_LAMBDA_ACTOR_CALL",
            Self::RecursiveLambdaActor => "E_RECURSIVE_LAMBDA_ACTOR",
            Self::MachineDeclaration => "E_MACHINE_DECLARATION",
            Self::UnresolvedImport => "E_UNRESOLVED_IMPORT",
            Self::ForkBorrowCapture { .. } => "E_FORK_BORROW_CAPTURE",
            Self::BorrowTypeOutsideExternSignature => "E_BORROW_OUTSIDE_EXTERN",
            Self::VariadicArgument => "E_VARIADIC_ARGUMENT",
            Self::OrPatternBindingMismatch => "E_OR_PATTERN_BINDINGS",
            Self::TaskNotNameable => "E_TASK_TYPE",
            Self::ActorHandleTypeNotNameable => "E_ACTOR_HANDLE_TYPE",
            Self::UnsafeOperationRequiresBlock { .. } => "E_UNSAFE_REQUIRED",
            Self::RawPointerOpNotLowered { .. } => "E_RAW_POINTER_OP",
            Self::TraitNotObjectSafe { .. } => "E_TRAIT_NOT_OBJECT_SAFE",
            Self::MissingAssocTypeBinding { .. } => "E_MISSING_ASSOC_TYPE_BINDING",
            Self::ClosureExplicitMoveRequired { .. } => "E_CLOSURE_MOVE_REQUIRED",
            Self::ClosureCapturesDuplexHandle { .. } => "E_CLOSURE_CAPTURES_LAMBDA_HANDLE",
            Self::AssocTypeProjectionFailed { .. } => "E_ASSOC_TYPE_PROJECTION",
            Self::ExternRtSymbolUnclassified { .. } => "E_EXTERN_RT_SYMBOL",
            Self::ConflictingExternDeclaration { .. } => "E_CONFLICTING_EXTERN",
            Self::EmptyGenerator => "E_EMPTY_GENERATOR",
            Self::ClosureRecursive { .. } => "E_CLOSURE_RECURSIVE",
            Self::UnsupportedPayloadSubpattern { .. } => "E_PAYLOAD_SUBPATTERN",
            Self::InvalidRegexLiteral { .. } => "E_INVALID_REGEX",
            Self::RegexPatternNotString { .. } => "E_REGEX_NOT_STRING",
            Self::InvalidExternSymbolTemplate { .. } => "E_EXTERN_SYMBOL_TEMPLATE",
            Self::TraitImplSignatureMismatch { .. } => "E_TRAIT_IMPL_SIGNATURE",
            Self::TraitImplMissingMethods { .. } => "E_TRAIT_IMPL_MISSING_METHOD",
            Self::TraitImplExtraMethods { .. } => "E_TRAIT_IMPL_EXTRA_METHOD",
            Self::ConflictingTraitImpl { .. } => "E_CONFLICTING_IMPL",
            Self::IntrinsicOutsideFloor { .. } => "E_INTRINSIC_OUTSIDE_FLOOR",
            Self::IntrinsicOnMethod { .. } => "E_INTRINSIC_ON_METHOD",
            Self::IntrinsicSignatureMismatch { .. } => "E_INTRINSIC_SIGNATURE_MISMATCH",
            Self::UnknownAttribute { .. } => "E_UNKNOWN_ATTRIBUTE",
            Self::RefutableLetPattern { .. } => "E_REFUTABLE_LET",
            Self::LetElseDoesNotDiverge => "E_LET_ELSE_FALLTHROUGH",
            Self::NamedArgUnknown => "E_NAMED_ARG_UNKNOWN",
            Self::NamedArgDuplicate => "E_NAMED_ARG_DUPLICATE",
            Self::NamedArgMissing => "E_NAMED_ARG_MISSING",
            Self::NamedArgUnnamedCallee => "E_NAMED_ARG_UNNAMED_CALLEE",
            Self::ImplParamNameMismatch => "E_IMPL_PARAM_NAME_MISMATCH",
            Self::OpaqueDirectConstruct { .. } => "E_OPAQUE_CONSTRUCT",
            Self::OpaqueMessagePayload { .. } => "E_OPAQUE_MESSAGE_PAYLOAD",
            Self::VisibilityViolationPrivate { .. } => "E_VISIBILITY_PRIVATE",
            Self::VisibilityViolationPackage { .. } => "E_VISIBILITY_PACKAGE",
            Self::Lint(id) => id.as_str(),
        }
    }

    /// Broken checker invariants are internal faults. Specialization-budget
    /// refusals and unsupported raw-pointer operations report on the
    /// [`DiagChannel::Limitation`] channel.
    #[must_use]
    pub const fn channel(&self) -> DiagChannel {
        match self {
            Self::CheckerInvariant => DiagChannel::Internal,
            Self::LambdaActorCallLimit
            | Self::VecElementLimit
            | Self::SpecializationLimit
            | Self::RawPointerOpNotLowered { .. } => DiagChannel::Limitation,
            _ => DiagChannel::User,
        }
    }

    /// One-line reference description for generated diagnostic documentation.
    #[must_use]
    #[expect(
        clippy::too_many_lines,
        reason = "exhaustive per-variant documentation keeps generated tables single-sourced"
    )]
    pub fn doc_summary(&self) -> &'static str {
        match self {
            Self::Mismatch { .. } => "Expression type does not match the expected type.",
            Self::UndefinedVariable => "Variable name is not defined in the current lexical scope.",
            Self::UndefinedType => "Type name is not defined in scope.",
            Self::UndefinedFunction => "Function name is not defined in scope.",
            Self::UndefinedField => "Named field does not exist on the receiver type.",
            Self::UndefinedMethod => "Named method does not exist on the receiver type.",
            Self::MissingField => "Record or struct-variant initializer leaves out a declared field.",
            Self::InvalidOperator => "An operator is applied to operand types it does not support.",
            Self::NotComparable => "Equality or ordering comparison on a type with no `Eq` or `PartialOrd` implementation.",
            Self::NotIndexable => "`[]` is used on a value that does not support indexing.",
            Self::IndexOutOfRange => "A constant index is negative or outside the bounds of a fixed-size value.",
            Self::DivisionByZero => "Integer or duration division or remainder by a compile-time zero divisor.",
            Self::ShiftOverflow => "Constant shift count is negative or at least the target integer bit width.",
            Self::InvalidDuration => "Constant duration is invalid for a scope deadline, select timeout or actor timer.",
            Self::InvalidStdlibArgument => "Constant argument violates an unconditionally-trapping standard-library precondition.",
            Self::NotIterable => "`for` loop over a value that cannot be iterated.",
            Self::BreakOutsideLoop => "`break` or `continue` is used outside a loop.",
            Self::UnknownLoopLabel => "`break` or `continue` names a label that no enclosing loop has.",
            Self::DeferEscape => "`return`, `break`, `continue` or `?` tries to leave a `defer` body.",
            Self::TryOperand => "`?` or `handle` is applied to a value that is not a `Result` or `Option`.",
            Self::DuplicateField => "A record literal or record pattern names the same field more than once.",
            Self::PatternMissingFields => "A record pattern leaves out fields and does not end with `..`.",
            Self::RefutableFor => "A `for` loop binds its elements with a pattern that can fail to match.",
            Self::RangePattern => "A range or literal pattern cannot match values of the scrutinee type.",
            Self::MainSignature => "`main` takes parameters or returns something other than `()`, an integer or `Result<(), E>`.",
            Self::InvalidAwait => "`await` is applied to something that is not a task.",
            Self::NotCloneable => "`.clone()` was called on a type that has no clone operation.",
            Self::ArrayLength => "Fixed-size array literal does not have the declared length.",
            Self::AmbiguousTraitMethod => {
                "Trait-bounded method call matches multiple declaring traits without qualification."
            }
            Self::AmbiguousType => {
                "Unqualified type name is exported by more than one imported module."
            }
            Self::BareVariantExpr => {
                "Bare enum variant in expression position; use `.Variant` or `Enum.Variant`."
            }
            Self::BareVariantPattern => {
                "Bare enum variant in pattern position; use `.Variant` or `Enum.Variant`."
            }
            Self::ContextVariantNoType => {
                "Leading-dot `.Variant` expression or pattern has no expected enum type."
            }
            Self::ContextVariantAmbiguous => {
                "Leading-dot `.Variant` expected type resolves to multiple imported owners."
            }
            Self::ImportBindingCollision => {
                "Import declaration binds a name already claimed by another import in this file."
            }
            Self::ImportPreludeCollision => {
                "Explicit import attempts to shadow an always-in-scope prelude name."
            }
            Self::PreludeDeclCollision => {
                "Source declaration attempts to shadow an always-in-scope prelude name."
            }
            Self::MalformedStdSource => {
                "Selected standard-library source lacks a declaration required by the prelude."
            }
            Self::ModuleUsedAsValue => {
                "Module path appeared where a runtime value expression was required."
            }
            Self::TypeUsedAsValue => {
                "Type path appeared where a runtime value expression was required."
            }
            Self::PathMemberNotFound => "Requested member does not exist on the resolved path root.",
            Self::AssocItemAmbiguous => {
                "Qualified associated item resolves to more than one candidate."
            }
            Self::PathKindMismatch => {
                "Resolved path member belongs to a different syntactic namespace than required."
            }
            Self::InvalidSend => {
                "Non-`Send` value cannot cross an actor, task, or generator transfer boundary."
            }
            Self::CheckerInvariant => "A type checker invariant failed.",
            Self::ElementNoCopy => "A collection operation needs a copy of an element that cannot be copied.",
            Self::LinearElementRelease => "A collection operation would release a linear element implicitly.",
            Self::IsValueType => "An identity comparison requires handles.",
            Self::CollectionElement => "A collection or stream cannot hold the specified element type.",
            Self::ElementEquality => "A vector membership test cannot compare the element type.",
            Self::RcPayload => "A reference-counted value needs a concrete payload that can be released.",
            Self::LiteralOutOfRange => "A numeric literal or constant does not fit the required type.",
            Self::LiteralSpread => "A spread appears in a byte buffer or fixed-size array literal.",
            Self::OpenRange => "A range with a missing bound appears outside a slice.",
            Self::DestructurePattern => "A match uses a nested destructure or record shorthand.",
            Self::TimestampFields => "Code tried to read or construct the private fields of a timestamp.",
            Self::WhereSubject => "A `where` clause constrains something other than a type parameter or its associated type.",
            Self::DynBound => "A trait object has invalid or conflicting bounds.",
            Self::RecursiveAlias => "A type alias or associated type depends on its own definition.",
            Self::DropImpl => "A handwritten `Drop` implementation cannot run during cleanup.",
            Self::ExternAbi => "A foreign declaration uses an unsupported ABI or a type with no C representation.",
            Self::HostExport => "A function cannot be exported to C as requested.",
            Self::OffloadSignature => "An offloaded extern function needs independently copyable arguments and results.",
            Self::BlockingOnSignature => "A blocking extern function must borrow one opaque resource.",
            Self::MacroUnboundName => "A name in a macro template is undefined where the macro is declared.",
            Self::MacroPrivateReference => "A public macro refers to a private item.",
            Self::PackageManifest => "The package manifest is unreadable or invalid.",
            Self::AttributeArgument => "An attribute has invalid arguments or conflicts with another attribute.",
            Self::ActorRequired => "This operation requires an actor handle or a supported actor view or interface.",
            Self::DeliveryArguments => "A delivery view needs a positional target and named options.",
            Self::DeliveryFields => "Actor messages and delivery views hide their fields.",
            Self::MessageRecovery => "A returned message or request supports only retry and redirection.",
            Self::RequestTarget => "A redirection target cannot handle the original request.",
            Self::CompletionCycle => "A chain of completion calls waits on its own actor turn.",
            Self::MailboxReply => "A one-way submission calls a handler that returns a value.",
            Self::CoalesceKey => "A mailbox key must name a suitable parameter of a one-way handler.",
            Self::DuplicateHook => "An actor or supervisor declares the same hook more than once.",
            Self::InterceptSignature => "An interceptor must take one call and return its outcome.",
            Self::HookSignature => "A lifecycle hook has the wrong signature for its event.",
            Self::EverySignature => "A periodic handler must be a plain receive function without parameters or a return type.",
            Self::GenericHandler => "A receive function declares its own type parameters.",
            Self::ActorFieldUninitialized => "Actor initialization can finish or call a method before a field has a value.",
            Self::ActorFieldConditionalInit => "Actor initialization assigns a field on only some paths.",
            Self::ServiceWire => "A peer service lacks the required wire handlers.",
            Self::ServiceInterface => "An interface declaration or its use by an actor is invalid.",
            Self::ServiceHandler => "An actor lacks a matching receive handler for its service interface.",
            Self::WireVariantTag => "An enum variant has a numeric tag outside a wire schema.",
            Self::SerialSkip => "A skipped field must have an optional type.",
            Self::SerialKeyCollision => "Two fields or variants share a serialization key.",
            Self::DirectCallRequired => "This operation must be called directly or through a closure.",
            Self::CallableTypeArguments => "Explicit type arguments must select a function declaration.",
            Self::OptionPropagation => "Propagating absence requires an Option return type.",
            Self::NestedResult => "An inferred failing closure would wrap its result in another Result with the same error.",
            Self::DynSlotSuspends => "A method or generator can wait where a dynamic trait method cannot.",
            Self::OptionalChainMutates => "An optional chain calls a method that mutates its receiver.",
            Self::OptionalChainResult => "An optional chain starts with a Result.",
            Self::OptionalChainNotOption => "An optional chain needs an Option receiver.",
            Self::MacroArguments => "A built-in macro has the wrong arguments.",
            Self::UnknownMacro => "A macro name does not resolve to a declaration.",
            Self::SourceLocation => "The compiler cannot locate a macro invocation in its source file.",
            Self::IncludeNotFound => "A compile-time input could not be read.",
            Self::IncludeOutsidePackage => "A compile-time input path leaves the package.",
            Self::IncludeNotUtf8 => "An included text file contains invalid UTF-8.",
            Self::EmbedNeedsType => "An embedded value needs a concrete type.",
            Self::EmbedType => "The requested type cannot be decoded as data at compile time.",
            Self::EmbedKey => "An embedded key needs an equality operation unavailable at compile time.",
            Self::EmbedFormat => "An embedded file has an unsupported extension.",
            Self::EmbedDecode => "An embedded file cannot be decoded as the requested type.",
            Self::RetiredActorBuiltin => "An obsolete actor operation has a replacement.",
            Self::LinkPartition => "A link's partition policy must be a labelled `LinkPartition` variant.",
            Self::SpawnTarget => "A spawn expression must name an actor, supervisor or declared set of children.",
            Self::ActorFieldDeferred => "A spawn argument sets a field initialized by the actor.",
            Self::LambdaSelfEscape => "A lambda actor cannot return an actor handle.",
            Self::ForkOperand => "A fork needs a call, a batch of calls or a block.",
            Self::TaskEscape => "A task handle would leave its scope.",
            Self::SelectArm => "A select needs a source or timer arm and waits for its sources itself.",
            Self::SelectBorrow => "A select source conflicts with a borrow held by another source.",
            Self::TimerTarget => "One-shot timer can target only the current actor.",
            Self::MailboxBound => "A mailbox declaration has a bound outside its allowed range.",
            Self::ActorContextRequired => "This operation requires an actor context.",
            Self::SenderAdmission => "A sender may tighten admission only with .Reject.",
            Self::TimerWait => "A timer cannot request `.Wait`.",
            Self::StringIndexAssign => "`string` values do not support scalar or range index assignment.",
            Self::ClosureShapeMismatch => {
                "Distinct closures cannot share the required callable signature or capability shape."
            }
            Self::BinaryOperandTypes => {
                "Binary operator received operand types without a valid overload."
            }
            Self::RangeBoundTypes => "Range bounds do not share a common integer type.",
            Self::ActorWaitsOnSelf => "Actor attempted to wait for its own terminal release.",
            Self::ShutdownArgument => {
                "`shutdown` accepts only `within:` and `code:` named arguments, each at most once."
            }
            Self::TestSignature => "Selected `#[test]` function does not match the test entry contract.",
            Self::MissingActorSpawnArgument => {
                "`spawn` omitted a required actor state field or `init` parameter."
            }
            Self::SpawnArgUnknown => {
                "`spawn` named a key that is neither an actor field nor an `init` parameter."
            }
            Self::SpawnArgDuplicate => "`spawn` supplied the same key more than once.",
            Self::ConstInitializer => {
                "Module `const` initializer uses an unsupported expression, forms a dependency cycle, or fails compile-time evaluation."
            }
            Self::WireServiceContract => {
                "A service descriptor names two payload types alike or does not fit a bounded offer."
            }
            Self::WireOptionalFieldRequiresOption => {
                "`#[wire]` field marked `optional` must have type `Option<T>`."
            }
            Self::SupervisorError { subkind } => subkind.doc_summary(),
            Self::ContextReaderOutsideHandler => {
                "Execution-context reader was called outside an actor receive handler."
            }
            Self::ActorMethodOutsideActor { .. } => {
                "Actor method was called outside its actor turn or from a callback that cannot read actor state."
            }
            Self::ArityMismatch => "Call supplied the wrong number of arguments.",
            Self::BoundsNotSatisfied => "Type argument does not satisfy the required trait bounds.",
            Self::InferenceFailed => "Type could not be inferred; add an explicit type annotation.",
            Self::NonExhaustiveMatch => "`match` expression does not cover all possible values.",
            Self::DuplicateDefinition => "Declaration name is defined more than once in this scope.",
            Self::ReservedTypeName => {
                "Declaration reuses a compiler-reserved primitive or structural type name."
            }
            Self::MutabilityError => "Attempted to mutate an immutable binding or place.",
            Self::LocalUninitialized => "Local binding was read before initialization.",
            Self::LocalConditionalInit => {
                "Local binding is initialized on only some control-flow paths before use."
            }
            Self::ReturnTypeMismatch => {
                "Returned value type does not match the enclosing function's return type."
            }
            Self::UseAfterMove => "Owned value was used after being moved.",
            Self::UseAfterConsume => "Linear value was used after being consumed.",
            Self::InterceptEscape => "Actor interceptor `Call` or `Outcome` token escaped its protocol.",
            Self::TraceContext => "Trace contexts are read-only and their identifiers are opaque.",
            Self::MetaKey => "Metadata requires a constant declared with `MetaKey.new()`.",
            Self::MetaDuplicate => "A metadata scope binds the same key twice.",
            Self::MetaSchema => {
                "A metadata key needs a value type that is `Send`, wire-encodable and free of two payload types with one name."
            }
            Self::InterceptWait => "An interceptor may wait only through `call.proceed()`.",
            Self::OwnMutateBorrowed => {
                "Mutating a borrowed place requires ownership or an independent copy."
            }
            Self::OwnLinearErasure => {
                "A linear value was erased into a type whose drop would release it."
            }
            Self::ResourceCloseMustConsume => {
                "`#[resource]` or `#[opaque]` `close` method must take `consume self`."
            }
            Self::ResourceMissingClose => {
                "`#[resource]` type has no inherent `close` method."
            }
            Self::ResourceCloseMustReturnUnit => {
                "`#[resource]` type's inherent `close` method declares a non-unit return type."
            }
            Self::ResourceGenericUnsupported => {
                "Generic `#[opaque]` type declares `#[resource]` without a per-instance release ABI."
            }
            Self::LambdaActorSend => "A lambda actor handle was called with `.send(msg)`.",
            Self::ResourceCloseSuspends => "A `close` method or `#[on(abandon)]` action may suspend.",
            Self::NowaitSuspends => {
                "A `#[nowait]` function, or a callback that must not wait, may suspend."
            }
            Self::ResourceTraitClose => "A trait impl supplies a reserved `close` method.",
            Self::RuntimeHookSuspends => "A method called by the runtime may suspend.",
            Self::LinearMissingAbandon => {
                "`#[linear]` type marks no inherent method `#[on(abandon)]`."
            }
            Self::LinearDuplicateAbandon => {
                "`#[linear]` type marks more than one method `#[on(abandon)]`."
            }
            Self::AbandonSignature => {
                "`#[on(abandon)]` method is not `fn name(consume self)` with no other parameters and a unit return."
            }
            Self::AbandonNotLinear => {
                "`#[on(abandon)]` is not on an inherent method of a `#[linear]` type."
            }
            Self::LinearNotRecord => "`#[linear]` marks an enum or an `#[opaque]` type; only a record can be linear.",
            Self::BoundaryResourceMustConsume => {
                "`#[resource]` or `#[linear]` value parameter on an `extern` fn or bodyless trait method must say `consume`."
            }
            Self::YieldOutsideGenerator => "`yield` appeared outside a generator body.",
            Self::GenReturnSpelling => {
                "`gen fn` return type spelled `Generator<Y, R>` instead of the yield type `Y`."
            }
            Self::ResultDropped => {
                "Statement-position `Result` error was discarded implicitly; handle it or bind `let _ =`."
            }
            Self::ErrorNoConversion => {
                "Failure-edge error type cannot convert into the enclosing `fails` error type."
            }
            Self::NoFailureEdge => {
                "`return error` or `?` appeared in a body without a declared `fails` clause."
            }
            Self::FromInvalid => {
                "`impl From<S> for T` violates failure-conversion rules (identity, `dyn` target, or bare type parameter)."
            }
            Self::BlockStatementValue => {
                "Value-producing block expression was used as a statement without `let _ =` or parentheses."
            }
            Self::ActorRefCycle => "Actor declarations form a strong actor-handle reference cycle.",
            Self::StrongRcCycle => "Type declaration can reach itself through strong `Rc<T>` storage.",
            Self::RecursiveValueType { .. } => {
                "Inline value type contains itself directly or indirectly, giving an infinite layout."
            }
            Self::UnusedVariable => "Declared binding is never read.",
            Self::UnusedMut => "Mutable `var` binding is never reassigned.",
            Self::StyleSuggestion => "Style warning suggesting a clearer idiomatic Hew construct.",
            Self::UnusedImport => "An imported module or an individual name in a selective import is unused.",
            Self::RedundantIs => "`is` check is statically known to be tautological.",
            Self::UnreachableCode => "Code following a diverging expression or statement is unreachable.",
            Self::Shadowing => "Binding shadows an existing binding in an enclosing scope.",
            Self::ForbiddenShadowing => {
                "Local binding reuses the name of an actor field or module constant."
            }
            Self::OrphanImpl => "Trait `impl` violates the orphan rule: neither trait nor type is local.",
            Self::ImplReceiver => {
                "An `impl` was written for a type that cannot have one yet, such as a tuple."
            }
            Self::DerivedPredicateImpl => {
                "`Send`, `Sync` or `Num` was implemented by hand; the compiler decides them."
            }
            Self::BlanketImpl => "An inherent impl targets a bare type parameter.",
            Self::SupertraitCycle => "A trait is, directly or through others, its own supertrait.",
            Self::PlatformLimitation => {
                "Feature is unavailable or restricted on the selected compilation target."
            }
            Self::ClassRecursion => {
                "Type reaches itself at a growing instantiation, so no finite value class can be decided."
            }
            Self::LambdaActorCallLimit => "The compiler cannot lower a call to a lambda actor from its own body.",
            Self::VecElementLimit => "The compiler cannot index or slice a vector of this element type.",
            Self::RecursiveLambdaActor => "A lambda actor refers to its own handle.",
            Self::SpecializationLimit => {
                "Polymorphic recursion or generic instantiation exceeded the finite hop, instance, or type-complexity budget."
            }
            Self::MachineDeclaration => {
                "A `machine` declaration breaks one of the rules for state machines."
            }
            Self::UnresolvedImport => "Import path could not be resolved to a module or symbol.",
            Self::ForkBorrowCapture { .. } => {
                "`fork` body attempted to capture a borrowed function parameter."
            }
            Self::BorrowTypeOutsideExternSignature => {
                "Immutable foreign borrow view `&T` appeared outside an `extern` signature."
            }
            Self::VariadicArgument => {
                "A value passed through `...` of a variadic `extern` function is not a C scalar or pointer."
            }
            Self::OrPatternBindingMismatch => {
                "Alternatives in an or-pattern do not bind the same set of variable names."
            }
            Self::TaskNotNameable => "`Task<T>` is compiler-internal and cannot be written in source.",
            Self::ActorHandleTypeNotNameable => {
                "Retired actor-handle wrapper (`LocalPid`, `Pid`, `LambdaPid`) used in type position; name the actor directly."
            }
            Self::UnsafeOperationRequiresBlock { .. } => {
                "Operation requires an enclosing `unsafe { ... }` block."
            }
            Self::RawPointerOpNotLowered { .. } => {
                "Raw-pointer operation inside `unsafe` is not lowered by this compiler."
            }
            Self::TraitNotObjectSafe { .. } => {
                "Trait violates object-safety rules for `dyn Trait` coercion."
            }
            Self::MissingAssocTypeBinding { .. } => {
                "`dyn Trait` object type omits a required associated-type binding."
            }
            Self::ClosureExplicitMoveRequired { .. } => {
                "Closure capturing a non-`Copy` binding by value requires an explicit `move` closure."
            }
            Self::ClosureCapturesDuplexHandle { .. } => {
                "Closure attempted to capture a lambda-actor handle across its environment."
            }
            Self::AssocTypeProjectionFailed { .. } => {
                "Associated type could not be projected from the concrete trait implementation."
            }
            Self::ExternRtSymbolUnclassified { .. } => {
                "`extern \"rt\"` declaration names a runtime symbol outside the stable allowlist."
            }
            Self::ConflictingExternDeclaration { .. } => {
                "Two `extern` declarations bind the same C symbol with incompatible signatures."
            }
            Self::EmptyGenerator => "`gen { ... }` block contains no `yield` expression.",
            Self::ClosureRecursive { .. } => {
                "Closure referenced its own `let` binding inside its body; use a named function."
            }
            Self::UnsupportedPayloadSubpattern { .. } => {
                "Variant payload subpattern uses a nested form not admitted in this position."
            }
            Self::InvalidRegexLiteral { .. } => "`re\"...\"` literal contains an invalid regular expression.",
            Self::RegexPatternNotString { .. } => {
                "Regex pattern matched against a non-`string` scrutinee."
            }
            Self::InvalidExternSymbolTemplate { .. } => {
                "`#[extern_symbol(\"...\")]` template failed grammar validation."
            }
            Self::TraitImplSignatureMismatch { .. } => {
                "Trait `impl` method signature disagrees with the trait declaration."
            }
            Self::TraitImplMissingMethods { .. } => {
                "Trait `impl` omits one or more required trait methods."
            }
            Self::TraitImplExtraMethods { .. } => {
                "Trait `impl` declares methods not defined on the trait."
            }
            Self::ConflictingTraitImpl { .. } => {
                "Distinct `impl` blocks claim the same trait and receiver head."
            }
            Self::IntrinsicOutsideFloor { .. } => {
                "`#[intrinsic(\"...\")]` was declared outside an allowlisted standard-library module."
            }
            Self::IntrinsicOnMethod { .. } => {
                "`#[intrinsic(\"...\")]` is permitted only on top-level free functions, not methods."
            }
            Self::IntrinsicSignatureMismatch { .. } => {
                "`#[intrinsic(\"...\")]` declaration signature disagrees with the runtime contract."
            }
            Self::UnknownAttribute { .. } => "An attribute is unknown or appears in the wrong place.",
            Self::RefutableLetPattern { .. } => {
                "Refutable pattern used in a `let` binding without `else`; use `if let`, `let ... else`, or `match`."
            }
            Self::LetElseDoesNotDiverge => {
                "`let ... else { ... }` fallback block does not diverge on all paths."
            }
            Self::NamedArgUnknown => "Named call argument matches no parameter of the callee.",
            Self::NamedArgDuplicate => "Call supplied the same parameter more than once.",
            Self::NamedArgMissing => "Call using named arguments omitted a required parameter.",
            Self::NamedArgUnnamedCallee => {
                "Named argument passed to a positional callee whose parameters carry no names."
            }
            Self::ImplParamNameMismatch => {
                "Trait `impl` method renamed a parameter declared by the trait."
            }
            Self::OpaqueDirectConstruct { .. } => {
                "Attempted to construct an `#[opaque]` handle directly with record syntax."
            }
            Self::OpaqueMessagePayload { .. } => {
                "`#[opaque]` handle cannot appear in an actor message payload."
            }
            Self::VisibilityViolationPrivate { .. } => {
                "Cross-module reference to a `private` item."
            }
            Self::VisibilityViolationPackage { .. } => {
                "Cross-package reference to a `package`-visible item."
            }
            Self::Lint(id) => id.doc_summary(),
        }
    }

    /// Construct one representative value for every [`TypeErrorKind`] variant
    /// (including every [`SupervisorErrorKind`] and [`LintId`]) for exhaustive
    /// property checks and generated diagnostic documentation.
    #[must_use]
    #[expect(
        clippy::too_many_lines,
        reason = "exhaustively lists every TypeErrorKind variant for totality checks and doc generation"
    )]
    pub fn all_sample_variants() -> Vec<Self> {
        let mut variants = vec![
            Self::Mismatch {
                expected: "i64".into(),
                actual: "string".into(),
            },
            Self::UndefinedVariable,
            Self::UndefinedType,
            Self::UndefinedFunction,
            Self::UndefinedField,
            Self::UndefinedMethod,
            Self::MissingField,
            Self::InvalidOperator,
            Self::NotComparable,
            Self::NotIndexable,
            Self::IndexOutOfRange,
            Self::DivisionByZero,
            Self::ShiftOverflow,
            Self::InvalidDuration,
            Self::InvalidStdlibArgument,
            Self::NotIterable,
            Self::BreakOutsideLoop,
            Self::UnknownLoopLabel,
            Self::DeferEscape,
            Self::TryOperand,
            Self::DuplicateField,
            Self::PatternMissingFields,
            Self::RefutableFor,
            Self::RangePattern,
            Self::MainSignature,
            Self::InvalidAwait,
            Self::NotCloneable,
            Self::ArrayLength,
            Self::AmbiguousTraitMethod,
            Self::AmbiguousType,
            Self::BareVariantExpr,
            Self::BareVariantPattern,
            Self::ContextVariantNoType,
            Self::ContextVariantAmbiguous,
            Self::ImportBindingCollision,
            Self::ImportPreludeCollision,
            Self::PreludeDeclCollision,
            Self::MalformedStdSource,
            Self::ModuleUsedAsValue,
            Self::TypeUsedAsValue,
            Self::PathMemberNotFound,
            Self::AssocItemAmbiguous,
            Self::PathKindMismatch,
            Self::InvalidSend,
            Self::CheckerInvariant,
            Self::ElementNoCopy,
            Self::LinearElementRelease,
            Self::IsValueType,
            Self::CollectionElement,
            Self::ElementEquality,
            Self::RcPayload,
            Self::LiteralOutOfRange,
            Self::LiteralSpread,
            Self::OpenRange,
            Self::DestructurePattern,
            Self::TimestampFields,
            Self::WhereSubject,
            Self::DynBound,
            Self::RecursiveAlias,
            Self::DropImpl,
            Self::ExternAbi,
            Self::HostExport,
            Self::OffloadSignature,
            Self::BlockingOnSignature,
            Self::MacroUnboundName,
            Self::MacroPrivateReference,
            Self::PackageManifest,
            Self::AttributeArgument,
            Self::ActorRequired,
            Self::DeliveryArguments,
            Self::DeliveryFields,
            Self::MessageRecovery,
            Self::RequestTarget,
            Self::CompletionCycle,
            Self::MailboxReply,
            Self::CoalesceKey,
            Self::DuplicateHook,
            Self::InterceptSignature,
            Self::HookSignature,
            Self::EverySignature,
            Self::GenericHandler,
            Self::ActorFieldUninitialized,
            Self::ActorFieldConditionalInit,
            Self::ServiceWire,
            Self::ServiceInterface,
            Self::ServiceHandler,
            Self::WireVariantTag,
            Self::SerialSkip,
            Self::SerialKeyCollision,
            Self::DirectCallRequired,
            Self::CallableTypeArguments,
            Self::OptionPropagation,
            Self::NestedResult,
            Self::DynSlotSuspends,
            Self::OptionalChainMutates,
            Self::OptionalChainResult,
            Self::OptionalChainNotOption,
            Self::MacroArguments,
            Self::UnknownMacro,
            Self::SourceLocation,
            Self::IncludeNotFound,
            Self::IncludeOutsidePackage,
            Self::IncludeNotUtf8,
            Self::EmbedNeedsType,
            Self::EmbedType,
            Self::EmbedKey,
            Self::EmbedFormat,
            Self::EmbedDecode,
            Self::RetiredActorBuiltin,
            Self::LinkPartition,
            Self::SpawnTarget,
            Self::ActorFieldDeferred,
            Self::LambdaSelfEscape,
            Self::ForkOperand,
            Self::TaskEscape,
            Self::SelectArm,
            Self::SelectBorrow,
            Self::TimerTarget,
            Self::MailboxBound,
            Self::ActorContextRequired,
            Self::SenderAdmission,
            Self::TimerWait,
            Self::StringIndexAssign,
            Self::ClosureShapeMismatch,
            Self::BinaryOperandTypes,
            Self::RangeBoundTypes,
            Self::ActorWaitsOnSelf,
            Self::ShutdownArgument,
            Self::TestSignature,
            Self::MissingActorSpawnArgument,
            Self::SpawnArgUnknown,
            Self::SpawnArgDuplicate,
            Self::ConstInitializer,
            Self::WireServiceContract,
            Self::WireOptionalFieldRequiresOption,
        ];
        variants.extend(
            SupervisorErrorKind::ALL
                .iter()
                .copied()
                .map(|subkind| Self::SupervisorError { subkind }),
        );
        variants.extend([
            Self::ContextReaderOutsideHandler,
            Self::ActorMethodOutsideActor {
                reason: ActorMethodRefusal::OutsideActor,
            },
            Self::ArityMismatch,
            Self::BoundsNotSatisfied,
            Self::InferenceFailed,
            Self::NonExhaustiveMatch,
            Self::DuplicateDefinition,
            Self::ReservedTypeName,
            Self::MutabilityError,
            Self::LocalUninitialized,
            Self::LocalConditionalInit,
            Self::ReturnTypeMismatch,
            Self::UseAfterMove,
            Self::UseAfterConsume,
            Self::InterceptEscape,
            Self::InterceptWait,
            Self::TraceContext,
            Self::MetaKey,
            Self::MetaDuplicate,
            Self::MetaSchema,
            Self::OwnMutateBorrowed,
            Self::OwnLinearErasure,
            Self::ResourceCloseMustConsume,
            Self::ResourceMissingClose,
            Self::ResourceCloseMustReturnUnit,
            Self::ResourceGenericUnsupported,
            Self::LambdaActorSend,
            Self::ResourceCloseSuspends,
            Self::NowaitSuspends,
            Self::ResourceTraitClose,
            Self::RuntimeHookSuspends,
            Self::LinearMissingAbandon,
            Self::LinearDuplicateAbandon,
            Self::AbandonSignature,
            Self::AbandonNotLinear,
            Self::LinearNotRecord,
            Self::BoundaryResourceMustConsume,
            Self::YieldOutsideGenerator,
            Self::GenReturnSpelling,
            Self::ResultDropped,
            Self::ErrorNoConversion,
            Self::NoFailureEdge,
            Self::FromInvalid,
            Self::BlockStatementValue,
            Self::ActorRefCycle,
            Self::StrongRcCycle,
            Self::RecursiveValueType {
                type_name: "Node".into(),
                referenced_type: "Node".into(),
            },
            Self::UnusedVariable,
            Self::UnusedMut,
            Self::StyleSuggestion,
            Self::UnusedImport,
            Self::RedundantIs,
            Self::UnreachableCode,
            Self::Shadowing,
            Self::ForbiddenShadowing,
            Self::OrphanImpl,
            Self::ImplReceiver,
            Self::DerivedPredicateImpl,
            Self::BlanketImpl,
            Self::SupertraitCycle,
            Self::PlatformLimitation,
            Self::ClassRecursion,
            Self::SpecializationLimit,
            Self::VecElementLimit,
            Self::LambdaActorCallLimit,
            Self::RecursiveLambdaActor,
            Self::MachineDeclaration,
            Self::UnresolvedImport,
            Self::ForkBorrowCapture {
                binding: "x".into(),
            },
            Self::BorrowTypeOutsideExternSignature,
            Self::VariadicArgument,
            Self::OrPatternBindingMismatch,
            Self::TaskNotNameable,
            Self::ActorHandleTypeNotNameable,
            Self::UnsafeOperationRequiresBlock {
                operation: "extern fn call".into(),
            },
            Self::RawPointerOpNotLowered {
                operation: "raw pointer dereference".into(),
            },
            Self::TraitNotObjectSafe {
                trait_name: "T".into(),
                method_name: "m".into(),
                reason: "generic method",
            },
            Self::MissingAssocTypeBinding {
                trait_name: "Iterator".into(),
                missing: vec!["Item".into()],
            },
            Self::ClosureExplicitMoveRequired {
                name: "x".into(),
                ty: "Handle".into(),
            },
            Self::ClosureCapturesDuplexHandle { name: "h".into() },
            Self::AssocTypeProjectionFailed {
                type_name: "T".into(),
                trait_name: "Iterator".into(),
                assoc_name: "Item".into(),
            },
            Self::ExternRtSymbolUnclassified {
                symbol_name: "hew_internal".into(),
                hint: "not stable".into(),
            },
            Self::ConflictingExternDeclaration {
                symbol_name: "foo".into(),
            },
            Self::EmptyGenerator,
            Self::ClosureRecursive { name: "f".into() },
            Self::UnsupportedPayloadSubpattern {
                variant_name: "Some".into(),
                kind_label: "literal".into(),
            },
            Self::InvalidRegexLiteral {
                pattern: "[".into(),
                error: "unclosed".into(),
            },
            Self::RegexPatternNotString {
                actual_ty: "i64".into(),
            },
            Self::InvalidExternSymbolTemplate {
                reason: "empty".into(),
            },
            Self::TraitImplSignatureMismatch {
                trait_name: "Show".into(),
                method_name: "show".into(),
                detail: "arity",
            },
            Self::TraitImplMissingMethods {
                trait_name: "Show".into(),
                type_name: "Point".into(),
                methods: vec!["show".into()],
            },
            Self::TraitImplExtraMethods {
                trait_name: "Show".into(),
                type_name: "Point".into(),
                methods: vec!["extra".into()],
            },
            Self::ConflictingTraitImpl {
                trait_name: "Show".into(),
                type_name: "Point".into(),
            },
            Self::IntrinsicOutsideFloor {
                intrinsic_key: "alloc".into(),
                module: "(root)".into(),
            },
            Self::IntrinsicOnMethod {
                intrinsic_key: "alloc".into(),
                method_key: "T::m".into(),
            },
            Self::IntrinsicSignatureMismatch {
                intrinsic_key: "alloc".into(),
            },
            Self::UnknownAttribute {
                name: "lang_item".into(),
            },
            Self::RefutableLetPattern {
                kind_label: "literal".into(),
            },
            Self::LetElseDoesNotDiverge,
            Self::NamedArgUnknown,
            Self::NamedArgDuplicate,
            Self::NamedArgMissing,
            Self::NamedArgUnnamedCallee,
            Self::ImplParamNameMismatch,
            Self::OpaqueDirectConstruct {
                type_name: "Handle".into(),
            },
            Self::OpaqueMessagePayload {
                type_name: "Handle".into(),
                handler: "Worker::run".into(),
            },
            Self::VisibilityViolationPrivate {
                symbol: "secret".into(),
                decl_module: "m".into(),
                acc_module: "root".into(),
            },
            Self::VisibilityViolationPackage {
                symbol: "pkg_item".into(),
                decl_module: "a.b".into(),
                decl_package: "a".into(),
                acc_module: "c".into(),
            },
        ]);
        variants.extend(LintId::ALL.iter().copied().map(Self::Lint));
        variants
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_error_with_suggestions() {
        let err =
            TypeError::inference_failed(0..5, "variable").with_suggestion("use let x: i32 = ...");
        // `inference_failed` seeds its own suggestion; `with_suggestion` appends
        // after it — a dropped or reordered suggestion fails this exact pin.
        assert_eq!(
            err.suggestions,
            vec![
                "consider adding a type annotation".to_string(),
                "use let x: i32 = ...".to_string(),
            ]
        );
    }

    #[test]
    fn find_similar_wants_a_letter_in_common() {
        assert!(find_similar("x", ["a", "b"]).is_empty());
        assert_eq!(find_similar("x", ["xs"]), ["xs"]);
        assert_eq!(find_similar("PI", ["pi", "e"]), ["pi"]);
    }

    #[test]
    fn find_similar_breaks_distance_ties_by_spelling() {
        // Candidates arrive from hash containers in arbitrary order; equally
        // close suggestions must still come out the same way every time.
        let forward = find_similar("colour", ["colours", "colourx", "coloura"]);
        let reverse = find_similar("colour", ["coloura", "colourx", "colours"]);
        assert_eq!(forward, ["coloura", "colours", "colourx"]);
        assert_eq!(reverse, forward);
    }

    #[test]
    fn test_error_with_notes_and_error_trait() {
        let err = TypeError::duplicate_definition(10..20, "foo", 0..5)
            .with_note(0..5, "second note".to_string());
        assert_eq!(err.notes.len(), 2);
        assert_eq!(err.notes[1].1, "second note");
        let dyn_err: &dyn std::error::Error = &err;
        assert!(dyn_err.to_string().contains("foo"));
    }

    #[test]
    fn test_find_similar() {
        let names = ["count", "counter", "total", "value", "result"];
        let similar = find_similar("cont", names.iter().copied());
        // "count" is distance 1 from "cont" (insert 'u'→'n' swap)
        assert!(similar.contains(&"count".to_string()), "got: {similar:?}");
    }

    #[test]
    fn test_find_similar_no_match() {
        let names = ["alpha", "beta", "gamma"];
        let similar = find_similar("zzz", names.iter().copied());
        assert!(similar.is_empty(), "got: {similar:?}");
    }

    #[test]
    fn common_std_modules_name_existing_modules() {
        let std_root = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("../std");
        for (short, path) in COMMON_STD_MODULES {
            let relative = path
                .strip_prefix("std.")
                .expect("std path")
                .replace('.', "/");
            let file = std_root.join(format!("{relative}.hew"));
            let directory = std_root.join(&relative).join(format!("{short}.hew"));
            assert!(
                file.is_file() || directory.is_file(),
                "{path} is not a standard-library module"
            );
            assert_eq!(
                path.rsplit('.').next(),
                Some(*short),
                "{path} binds `{short}`"
            );
        }
    }

    #[test]
    fn help_lines_group_spellings_and_keep_prose() {
        let lines = help_lines(&[
            "count".to_string(),
            "counter".to_string(),
            "declare the field with `var`".to_string(),
        ]);
        assert_eq!(
            lines,
            [
                "did you mean `count` or `counter`?",
                "declare the field with `var`"
            ]
        );
    }

    #[test]
    fn did_you_mean_quotes_and_joins_spellings() {
        assert_eq!(did_you_mean(&[]), None);
        assert_eq!(
            did_you_mean(&["count".to_string()]).as_deref(),
            Some("did you mean `count`?")
        );
        assert_eq!(
            did_you_mean(&["a".to_string(), "b".to_string(), "c".to_string()]).as_deref(),
            Some("did you mean `a`, `b` or `c`?")
        );
    }

    #[test]
    fn test_find_similar_returns_sorted_by_distance() {
        // Target "println" (len 7) → threshold = max(1, 7/3) = 2
        // "printl" dist 1, "printlns" dist 1, "eprintln" dist 1, "print" dist 2
        let names = ["print", "printl", "printlns", "eprintln", "random"];
        let similar = find_similar("println", names.iter().copied());
        // 4 candidates match (dist ≤ 2), but truncate(3) keeps only 3.
        // Sorted by distance, then spelling:
        //   dist-1: "eprintln", "printl", "printlns"  →  all 3 slots filled
        assert_eq!(
            similar,
            vec!["eprintln", "printl", "printlns"],
            "should return closest matches sorted by distance"
        );
    }

    #[test]
    fn test_find_similar_excludes_exact_match() {
        // find_similar filters out the exact match — we only want *similar* names
        let names = ["foo", "bar", "baz"];
        let similar = find_similar("foo", names.iter().copied());
        assert!(
            !similar.contains(&"foo".to_string()),
            "exact match should be excluded"
        );
    }

    #[test]
    fn test_find_similar_max_three_results() {
        let names = ["ab", "ac", "ad", "ae", "af"];
        let similar = find_similar("aa", names.iter().copied());
        assert!(
            similar.len() <= 3,
            "should cap at 3 results, got {}",
            similar.len()
        );
    }

    // ── Constructor Display output tests ─────────────────────────────

    #[test]
    fn test_mismatch_display() {
        let err = TypeError::mismatch(0..10, &Ty::I32, &Ty::Bool);
        assert_eq!(err.to_string(), "expected `i32`, found `bool`");
        assert_eq!(
            err.kind,
            TypeErrorKind::Mismatch {
                expected: "i32".to_string(),
                actual: "bool".to_string(),
            }
        );
        assert_eq!(err.severity, Severity::Error);
        assert_eq!(err.span, (0..10));
    }

    #[test]
    fn test_mismatch_display_uses_explicit_width() {
        let err = TypeError::mismatch(0..10, &Ty::I64, &Ty::option(Ty::I64));
        assert_eq!(err.to_string(), "expected `i64`, found `Option<i64>`");
        assert_eq!(
            err.kind,
            TypeErrorKind::Mismatch {
                expected: "i64".to_string(),
                actual: "Option<i64>".to_string(),
            }
        );
    }

    #[test]
    fn test_undefined_function_display() {
        let err = TypeError::undefined_function(3..8, "greet");
        assert_eq!(
            err.to_string(),
            "cannot find function `greet` in this scope"
        );
        assert_eq!(err.kind, TypeErrorKind::UndefinedFunction);
    }

    #[test]
    fn test_undefined_field_display() {
        let err =
            TypeError::undefined_field(10..20, &Ty::named_for_test("Point", vec![]), "colour");
        assert_eq!(err.to_string(), "no field `colour` on type `Point`");
        assert_eq!(err.kind, TypeErrorKind::UndefinedField);
    }

    #[test]
    fn test_invalid_operation_display() {
        let err = TypeError::invalid_operation(0..3, "+", &Ty::Bool);
        assert_eq!(err.to_string(), "cannot apply `+` to type `bool`");
        assert_eq!(err.kind, TypeErrorKind::InvalidOperator);
    }

    #[test]
    fn test_inference_failed_display_with_context() {
        let err = TypeError::inference_failed(0..5, "variable `x`");
        assert_eq!(
            err.to_string(),
            "cannot infer type for variable `x`\n  help: consider adding a type annotation"
        );
        assert_eq!(err.kind, TypeErrorKind::InferenceFailed);
        // Built-in suggestion from the constructor
        assert!(err
            .suggestions
            .contains(&"consider adding a type annotation".to_string()));
    }

    #[test]
    fn test_inference_failed_display_empty_context() {
        let err = TypeError::inference_failed(0..5, "");
        assert_eq!(
            err.to_string(),
            "cannot infer type\n  help: consider adding a type annotation"
        );
    }

    #[test]
    fn test_non_exhaustive_match_display() {
        let err = TypeError::non_exhaustive_match(0..20, &["Red".to_string(), "Blue".to_string()]);
        assert_eq!(err.to_string(), "non-exhaustive match: missing Red, Blue");
        assert_eq!(err.kind, TypeErrorKind::NonExhaustiveMatch);
    }

    #[test]
    fn test_non_exhaustive_match_empty_patterns() {
        let err = TypeError::non_exhaustive_match(0..10, &[]);
        assert_eq!(
            err.to_string(),
            "non-exhaustive match: missing some patterns"
        );
    }

    #[test]
    fn test_non_exhaustive_match_warning_detail() {
        let err = TypeError::non_exhaustive_match_detail(
            0..10,
            Severity::Warning,
            "consider adding a wildcard `_` arm",
        );
        assert_eq!(
            err.to_string(),
            "non-exhaustive match: consider adding a wildcard `_` arm"
        );
        assert_eq!(err.severity, Severity::Warning);
        assert_eq!(err.kind, TypeErrorKind::NonExhaustiveMatch);
    }

    #[test]
    fn test_duplicate_definition_display() {
        let err = TypeError::duplicate_definition(10..20, "foo", 0..5);
        assert_eq!(err.to_string(), "`foo` is defined multiple times");
        assert_eq!(err.kind, TypeErrorKind::DuplicateDefinition);
        assert_eq!(err.notes.len(), 1);
        assert_eq!(err.notes[0].0, (0..5));
        assert_eq!(err.notes[0].1, "previous definition here");
    }

    #[test]
    fn test_mutability_error_display() {
        let err =
            TypeError::mutability_error(0..10, "count", crate::ParameterOwnership::Borrow, false);
        assert_eq!(
            err.to_string(),
            "cannot assign to immutable variable `count`\n  help: consider changing this to `var count`"
        );
        assert_eq!(err.kind, TypeErrorKind::MutabilityError);
        assert!(err
            .suggestions
            .contains(&"consider changing this to `var count`".to_string()));
    }

    #[test]
    fn test_return_type_mismatch_display() {
        let err = TypeError::return_type_mismatch(0..10, &Ty::String, &Ty::I32);
        assert_eq!(
            err.to_string(),
            "return type mismatch: expected `string`, found `i32`"
        );
        assert_eq!(err.kind, TypeErrorKind::ReturnTypeMismatch);
    }

    #[test]
    fn test_return_type_mismatch_display_uses_explicit_width() {
        let err = TypeError::return_type_mismatch(0..10, &Ty::I64, &Ty::option(Ty::I64));
        assert_eq!(
            err.to_string(),
            "return type mismatch: expected `i64`, found `Option<i64>`"
        );
    }

    #[test]
    fn test_use_after_move_display() {
        let err = TypeError::use_after_move(20..25, "data", &(5..10));
        assert_eq!(err.to_string(), "use of moved value `data`");
        assert_eq!(err.kind, TypeErrorKind::UseAfterMove);
        assert_eq!(err.notes.len(), 1);
        assert_eq!(err.notes[0].0, (5..10));
        assert_eq!(err.notes[0].1, "value was moved here");
    }

    #[test]
    fn test_actor_ref_cycle_display() {
        let err = TypeError::actor_ref_cycle(0..30, "A -> B -> A");
        assert_eq!(
            err.to_string(),
            "actor reference cycle detected: A -> B -> A\n  help: consider using weak references or restructuring the supervision tree"
        );
        assert_eq!(err.severity, Severity::Warning);
        assert_eq!(err.kind, TypeErrorKind::ActorRefCycle);
    }

    // ── Display formatting with multiple suggestions ─────────────────

    #[test]
    fn test_display_multiple_suggestions() {
        let err = TypeError::new(TypeErrorKind::UndefinedVariable, 0..5, "not found")
            .with_suggestion("did you mean `x`?")
            .with_suggestion("did you mean `y`?");
        let output = err.to_string();
        assert_eq!(
            output,
            "not found\n  help: did you mean `x`?\n  help: did you mean `y`?"
        );
    }

    // ── Constructor with generic types ───────────────────────────────

    #[test]
    fn test_mismatch_with_complex_types() {
        let expected = Ty::Function {
            capabilities: crate::CallableCapabilities::default(),
            params: vec![
                crate::CallableParameter::borrowed(Ty::I32),
                crate::CallableParameter::borrowed(Ty::Bool),
            ],
            ret: Box::new(Ty::String),
        };
        let actual = Ty::Tuple(vec![Ty::I32, Ty::Bool]);
        let err = TypeError::mismatch(0..20, &expected, &actual);
        assert!(err
            .to_string()
            .contains("expected `fn(i32, bool) -> string`"));
        assert!(err.to_string().contains("found `(i32, bool)`"));
    }

    #[test]
    fn test_undefined_field_on_generic_type() {
        let ty = Ty::named_for_test("HashMap", vec![Ty::String, Ty::I32]);
        let err = TypeError::undefined_field(0..10, &ty, "colour");
        assert_eq!(
            err.to_string(),
            "no field `colour` on type `HashMap<string, i32>`"
        );
    }

    #[test]
    fn dot_resolution_diagnostic_codes_are_stable() {
        let cases = [
            (TypeErrorKind::BareVariantExpr, "E_BARE_VARIANT_EXPR"),
            (TypeErrorKind::BareVariantPattern, "E_BARE_VARIANT_PATTERN"),
            (
                TypeErrorKind::ContextVariantNoType,
                "E_CONTEXT_VARIANT_NO_TYPE",
            ),
            (
                TypeErrorKind::ContextVariantAmbiguous,
                "E_CONTEXT_VARIANT_AMBIGUOUS",
            ),
            (
                TypeErrorKind::ImportBindingCollision,
                "E_IMPORT_BINDING_COLLISION",
            ),
            (
                TypeErrorKind::ImportPreludeCollision,
                "E_IMPORT_PRELUDE_COLLISION",
            ),
            (
                TypeErrorKind::PreludeDeclCollision,
                "E_PRELUDE_DECL_COLLISION",
            ),
            (TypeErrorKind::MalformedStdSource, "E_MALFORMED_STD_SOURCE"),
            (TypeErrorKind::ModuleUsedAsValue, "E_MODULE_USED_AS_VALUE"),
            (TypeErrorKind::TypeUsedAsValue, "E_TYPE_USED_AS_VALUE"),
            (TypeErrorKind::PathMemberNotFound, "E_PATH_MEMBER_NOT_FOUND"),
            (TypeErrorKind::AssocItemAmbiguous, "E_ASSOC_ITEM_AMBIGUOUS"),
            (TypeErrorKind::PathKindMismatch, "E_PATH_KIND_MISMATCH"),
            (
                TypeErrorKind::ResourceCloseMustConsume,
                "E_RESOURCE_CLOSE_MUST_CONSUME",
            ),
            (
                TypeErrorKind::ResourceMissingClose,
                "E_RESOURCE_MISSING_CLOSE",
            ),
            (
                TypeErrorKind::ResourceCloseMustReturnUnit,
                "E_RESOURCE_CLOSE_MUST_RETURN_UNIT",
            ),
            (
                TypeErrorKind::ResourceGenericUnsupported,
                "E_RESOURCE_GENERIC_UNSUPPORTED",
            ),
            (TypeErrorKind::LambdaActorSend, "E_LAMBDA_ACTOR_SEND"),
            (
                TypeErrorKind::ResourceCloseSuspends,
                "E_RESOURCE_CLOSE_SUSPENDS",
            ),
            (TypeErrorKind::NowaitSuspends, "E_NOWAIT_SUSPENDS"),
            (TypeErrorKind::ResourceTraitClose, "E_RESOURCE_TRAIT_CLOSE"),
            (
                TypeErrorKind::RuntimeHookSuspends,
                "E_RUNTIME_HOOK_SUSPENDS",
            ),
            (
                TypeErrorKind::LinearMissingAbandon,
                "E_LINEAR_MISSING_ABANDON",
            ),
            (
                TypeErrorKind::LinearDuplicateAbandon,
                "E_LINEAR_DUPLICATE_ABANDON",
            ),
            (TypeErrorKind::AbandonSignature, "E_ABANDON_SIGNATURE"),
            (TypeErrorKind::AbandonNotLinear, "E_ABANDON_NOT_LINEAR"),
            (TypeErrorKind::LinearNotRecord, "E_LINEAR_NOT_RECORD"),
        ];

        for (kind, expected) in cases {
            assert_eq!(kind.as_kind_str(), expected);
        }
    }

    /// Every inventoried supervisor subkind keeps its distinct public code
    /// when wrapped by the checker.
    #[test]
    fn test_supervisor_subkind_kind_strings_are_distinct() {
        use rustc_hash::FxHashSet as HashSet;

        let all = SupervisorErrorKind::ALL;
        let via_subkind: HashSet<&'static str> = all.iter().map(|s| s.as_kind_str()).collect();
        assert_eq!(
            via_subkind.len(),
            all.len(),
            "supervisor subkind kind strings must be pairwise distinct"
        );

        // The wrapped-in-TypeErrorKind path must agree with the subkind path.
        for &subkind in all {
            let wrapped = TypeErrorKind::SupervisorError { subkind };
            assert_eq!(wrapped.as_kind_str(), subkind.as_kind_str());
            assert!(
                wrapped.as_kind_str().starts_with("E_SUPERVISOR_"),
                "supervisor kind string should be E_SUPERVISOR_-prefixed: {}",
                wrapped.as_kind_str()
            );
        }
    }

    #[test]
    fn every_type_error_kind_has_canonical_code_channel_and_doc_summary() {
        use rustc_hash::FxHashSet as HashSet;

        let mut channel_names = HashSet::default();
        let mut channel_json = HashSet::default();
        let mut channel_exits = HashSet::default();
        for &channel in DiagChannel::ALL {
            assert!(channel_names.insert(channel.name()));
            assert!(channel_json.insert(channel.as_json_str()));
            assert!(channel_exits.insert(channel.exit_code()));
            assert!(!channel.doc_meaning().trim().is_empty());
        }

        assert_eq!(
            TypeErrorKind::CheckerInvariant.channel(),
            DiagChannel::Internal
        );
        let variants = TypeErrorKind::all_sample_variants();
        let mut codes = HashSet::default();
        let mut const_initializer_count = 0usize;
        for kind in &variants {
            let code = kind.as_kind_str();
            assert!(!code.is_empty(), "empty code for {kind:?}");
            assert!(
                !code.chars().any(char::is_whitespace) && !code.contains('{'),
                "type error code must be a clean canonical token: {code:?}"
            );
            assert!(
                codes.insert(code),
                "duplicate TypeErrorKind code {code:?} for {kind:?}"
            );
            assert!(
                DiagChannel::ALL.contains(&kind.channel()),
                "channel for {code} must be in DiagChannel::ALL"
            );
            assert!(
                !kind.doc_summary().trim().is_empty(),
                "missing doc summary for {code}"
            );
            if code == "E_CONST_INITIALIZER" {
                const_initializer_count += 1;
                assert!(matches!(kind, TypeErrorKind::ConstInitializer));
            }
        }
        assert_eq!(
            const_initializer_count, 1,
            "E_CONST_INITIALIZER must have exactly one checker producer"
        );
        assert_eq!(
            TypeErrorKind::SpecializationLimit.as_kind_str(),
            "E_LIMIT_SPECIALIZATION"
        );
        assert_eq!(
            TypeErrorKind::SpecializationLimit.channel(),
            DiagChannel::Limitation
        );
    }
}
