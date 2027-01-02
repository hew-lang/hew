use hew_parser::ast::Span;
use hew_types::error::DiagChannel;
use hew_types::ResolvedTy;

use crate::ids::{BindingId, HirNodeId, ResolvedRef, SiteId};

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct HirDiagnostic {
    pub kind: HirDiagnosticKind,
    pub span: Span,
    pub note: String,
    /// Dotted source module that owns this diagnostic's span.
    ///
    /// Matches `TypeError::source_module`: `None` means the root source file,
    /// `Some("a.b")` means the non-root module with that dotted `ModuleId`.
    pub source_module: Option<String>,
    /// Additional source locations referenced by this diagnostic.
    /// Each entry is `(span, label)` — e.g. the entry/exit block site for
    /// effect-parity diagnostics. Empty for most diagnostics. Secondary
    /// spans currently share the primary diagnostic's `source_module`.
    pub secondary_spans: Vec<(Span, String)>,
}

impl HirDiagnostic {
    #[must_use]
    pub fn new(kind: HirDiagnosticKind, span: Span, note: impl Into<String>) -> Self {
        Self {
            kind,
            span,
            note: note.into(),
            source_module: None,
            secondary_spans: Vec::new(),
        }
    }

    /// Attach a source-module attribution and return `self` (builder pattern).
    #[must_use]
    pub fn with_source_module(mut self, source_module: Option<String>) -> Self {
        self.source_module = source_module;
        self
    }

    /// Attach secondary spans and return `self` (builder pattern).
    #[must_use]
    pub fn with_secondary_spans(mut self, spans: Vec<(Span, String)>) -> Self {
        self.secondary_spans = spans;
        self
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum HirDiagnosticKind {
    UnresolvedSymbol {
        name: String,
    },
    ImportMissing {
        module: String,
        name: String,
    },
    UnresolvedBuiltinOverload {
        name: String,
        arg_ty: ResolvedTy,
    },
    UnresolvedInferenceVar,
    DuplicateBindingId {
        id: BindingId,
    },
    DuplicateSiteId {
        id: SiteId,
    },
    DuplicateNodeId {
        id: HirNodeId,
    },
    DanglingRef {
        resolved: ResolvedRef,
    },
    ReturnTypeMismatch {
        expected: ResolvedTy,
        actual: ResolvedTy,
    },
    /// A tuple pattern has a different number of elements than its value.
    TuplePatternArityMismatch {
        expected: usize,
        actual: usize,
    },
    /// A tuple pattern was applied to a value that is not a tuple.
    TuplePatternNonTupleValue,
    /// An enum variant constructor was written with syntax for a different
    /// variant payload shape.
    EnumVariantConstructorShapeMismatch {
        variant: String,
    },
    /// An enum struct-variant constructor omitted a declared field.
    EnumVariantConstructorMissingField {
        variant: String,
        field: String,
    },
    /// An enum struct-variant constructor named a field it does not declare.
    EnumVariantConstructorUnknownField {
        variant: String,
        field: String,
    },
    /// An enum tuple-variant constructor received the wrong number of arguments.
    EnumVariantConstructorArityMismatch {
        variant: String,
        expected: usize,
        actual: usize,
    },
    /// The checker proved that an opaque nominal is independently owned and
    /// closeable, but its source declaration has no implicit
    /// foreign destructor. Such a value would leak on exceptional
    /// exits, so HIR refuses to admit the declaration.
    CloseableOpaqueMustBeResource {
        resource_type: String,
        producer: String,
        release: String,
    },
    /// A checker candidate did not resolve to exactly one inherent unit close
    /// that forwards its receiver to the contracted consuming release.
    OpaqueResourceCloseMismatch {
        resource_type: String,
        expected_release: String,
        detail: String,
    },
    /// Checker lifecycle derivation found incompatible ownership contracts.
    /// No candidate is admitted and HIR keeps the conflict fatal rather than
    /// allowing the opaque declaration to fall back to a raw handle.
    OpaqueResourceLifecycleConflict {
        resource_type: String,
        producer: String,
        release: String,
        detail: String,
    },
    /// `await` was applied to an expression that does not have type
    /// `Task<T>`. Only task handles produced by `fork name = call(...)` are
    /// awaitable.
    AwaitNonTask {
        found_ty: ResolvedTy,
    },
    /// A `Task<T>` handle (inferred or explicit) was used in a `return`
    /// expression, causing it to escape the `scope{}` body. Task handles are
    /// scope-body-scoped; await them inside the body with `await name`.
    TaskCannotEscape,
    /// Two or more arm body expressions disagree on type. The `select`
    /// expression's static type is the unique common arm-body type; if
    /// arms disagree the construct is rejected (per HEW-SPEC-2026
    /// §4.11.1 "All arm result expressions must have the same type T").
    SelectArmTypeMismatch {
        arm_index: usize,
        expected: ResolvedTy,
        actual: ResolvedTy,
    },
    /// A `select` expression contains two or more `after` arms. The
    /// timer arm is degenerate (no source binding, single deadline) and
    /// is permitted at most once; multiple deadlines would have no
    /// meaningful join semantics.
    SelectMultipleAfterArms,
    /// A method call has neither a `method_call_rewrites` nor a
    /// `resolved_calls` entry. HIR never infers the target from the receiver
    /// type, and user mistakes are reported by the checker first, so this
    /// signals a broken checker/HIR contract rather than a user error.
    MethodCallNoRewrite {
        /// The method name the user wrote (e.g. `send`).
        method: String,
    },
    /// An `impl` block shape HIR does not lower, such as an inherent impl on
    /// a builtin nominal.
    ImplBlockShapeNotLowered {
        /// A short descriptor of the unsupported impl shape — used in the
        /// rendered diagnostic, e.g. `"impl on builtin nominal `Vec`"` or
        /// `"impl with where-clause"`.
        shape: String,
    },
    /// A method call on a `dyn Trait` receiver has no
    /// `dyn_trait_method_calls` entry.
    TraitObjectMethodNoSideTableEntry {
        /// The method name the user wrote.
        method: String,
    },
    /// A receive handler has no checker-produced actor-state guard fact.
    /// HIR lowering consumes the checker contract fail-closed rather than
    /// inferring lock requirements from syntax downstream.
    ActorStateGuardMissing {
        /// Receive handler name.
        handler: String,
    },
    /// A lambda actor's body names the binding that holds its own handle.
    /// The handle would then live in the state it addresses, so the actor
    /// owns the only way to reach itself. A recursive actor gets a name and
    /// is spawned, which keeps the handle and the state separate.
    RecursiveLambdaActorHandle {
        /// The captured binding that names the lambda's own handle.
        name: String,
    },
    /// An `expr_types` entry failed `ResolvedTy::from_ty`: the checker left an
    /// inference variable, a `Ty::Error` or an unmaterialized numeric literal.
    CheckerBoundaryViolation {
        /// The expression name or description at the failing site (e.g. the
        /// callee name for a call expression).
        name: String,
        /// Human-readable description of the `BoundaryError` discriminant.
        reason: String,
    },
    /// `CheckerBoundaryViolation` for a generic call's `call_type_args`.
    MonomorphisationCallTypeArgsViolation {
        /// Callee name at the offending site.
        callee: String,
        /// Human-readable description of the `BoundaryError`.
        reason: String,
    },

    /// A function declared with `#[intrinsic("key")]` names an intrinsic
    /// key that does not appear in `stdlib_catalog`. Fail-closed: the
    /// compiler never silently drops a typed declaration — if the key is
    /// wrong the author must fix the declaration or update the catalog.
    UnknownIntrinsic {
        /// The function name that carried the attribute.
        fn_name: String,
        /// The intrinsic key that was not found in the catalog.
        intrinsic_key: String,
    },
    /// The target has no actor/supervisor runtime ABI. Native `x86_64`/`aarch64`
    /// workers and the WASI cooperative driver provide the checked ABI;
    /// other architectures are rejected before linking.
    TargetCoroutineUnsupported {
        /// Target architecture name (e.g. `"riscv64"`).
        target_arch: String,
        /// User-visible construct name (e.g. `"actor decl"`, `"task spawn"`).
        construct: String,
    },
    /// A unary operator reached HIR with checker-authoritative types that the
    /// MIR/codegen substrate does not support. This is a fail-closed boundary
    /// diagnostic rather than a fallback to `Unit` or a downstream panic.
    UnaryOperatorUnsupportedInMir {
        /// Source-form operator (`"!"`, `"-"`, or `"~"`).
        op: String,
        /// Checker-resolved operand type.
        operand_ty: String,
        /// Checker-resolved result type.
        result_ty: String,
    },
    /// A call to an `Item` callee outside the module's callable set (catalog,
    /// user and extern functions, instances, runtime bridges). Registration
    /// keeps callees inside that set, so this indicates checker/HIR drift.
    CallableUnsupportedInMir {
        /// The unresolved callee name as it appeared at the call site.
        name: String,
    },
    /// A call whose callee is an unresolved binding of function or closure
    /// type. Closure bindings (`let f = |x| x + 1; f(2)`) resolve to
    /// `Binding(_)` and do not reach this.
    IndirectCallUnsupported {
        /// User-visible callee description (e.g. `"unresolved binding `foo`"`).
        callee: String,
        /// Rendered callee type for the diagnostic message.
        callee_ty: String,
    },
    /// `.clone()` on a value with no known copy path; a clone is never
    /// allowed to be a silent no-op.
    CloneNotYetSupported {
        /// Human-readable rendering of the receiver's type.
        receiver_ty: String,
    },
}

impl HirDiagnosticKind {
    /// Keep the typed evidence for the verifier and compiler debugging.
    /// Every failed contract is one HIR invariant on the diagnostic surface.
    #[must_use]
    pub const fn code(&self) -> &'static str {
        match self {
            Self::TargetCoroutineUnsupported { .. } => "E_LIMIT_TARGET_COROUTINE",
            _ => "HirInvariant",
        }
    }

    #[must_use]
    pub const fn channel(&self) -> DiagChannel {
        match self {
            Self::TargetCoroutineUnsupported { .. } => DiagChannel::Limitation,
            _ => DiagChannel::Internal,
        }
    }

    #[must_use]
    pub const fn doc_summary(&self) -> &'static str {
        match self {
            Self::TargetCoroutineUnsupported { .. } => {
                "The target cannot run this concurrent operation."
            }
            _ => "Checked source and its resolved HIR disagree.",
        }
    }

    /// One example for each distinct diagnostic code.
    #[must_use]
    pub fn all_sample_variants() -> Vec<Self> {
        vec![
            Self::CheckerBoundaryViolation {
                name: "call".into(),
                reason: "missing target".into(),
            },
            Self::TargetCoroutineUnsupported {
                target_arch: "Other".into(),
                construct: "actor".into(),
            },
        ]
    }
}
