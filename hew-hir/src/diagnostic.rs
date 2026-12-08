use hew_parser::ast::Span;
use hew_types::error::DiagChannel;
use hew_types::ResolvedTy;

use crate::ids::{BindingId, HirNodeId, ResolvedRef, SiteId};

/// Which kind of imported item carried a body that failed to lower because
/// of a missing same-module dependency. Used by
/// [`HirDiagnosticKind::ImportedBodyMissingPrivateHelper`] so consumers can
/// distinguish imported impl-method bodies from imported free-function
/// bodies without splitting the diagnostic variant.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum ImportedItemKind {
    /// The body came from an imported `impl` block's method.
    ImplMethod,
    /// The body came from an imported `pub fn` free function.
    FreeFn,
}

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
    /// A target-typed integer module-constant initializer is semantically
    /// invalid. Stop before artifact emission.
    ConstIntegerEvaluation {
        /// Stable semantic class: `arithmetic-overflow`, `division-by-zero`,
        /// `out-of-range`, or `unresolved-reference`.
        class: String,
    },
    ConstDependencyCycle {
        name: String,
    },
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
    /// `#[resource]` type has no inherent method named `close` declared with
    /// `consume self`. The implicit-drop contract for `#[resource]` types
    /// requires this method; missing it is a fail-closed compile error.
    ResourceMissingClose {
        name: String,
    },
    /// `#[linear]` type has no inherent `consume self` methods. A
    /// linear type with no consuming methods cannot be exhausted on an
    /// exit path, which would make `MirCheck::MustConsume` unable to fire
    /// — caught here as a structural error.
    LinearNoConsumingMethods {
        name: String,
    },
    /// An opaque resource carries type parameters without a per-instance release ABI.
    ResourceGenericUnsupported {
        name: String,
    },
    /// `#[resource]` type's `close` method declares a return type other
    /// than unit. In v0.5 the implicit-drop contract dispatches `close`
    /// on every scope-exit path (return, early-return, branch, trap,
    /// cancel, actor exit) — propagating an error or value from that
    /// dispatch has no defined semantics on a non-return exit. Users
    /// who need fallible cleanup compose it through `defer` instead.
    /// (W3.030 Q-β-C ratification.)
    ResourceCloseMustReturnUnit {
        /// Type name whose `close` returns non-unit.
        name: String,
        /// User-facing rendering of the offending return type.
        return_ty: String,
    },
    /// The checker proved that an opaque nominal is independently owned and
    /// closeable, but its source declaration still requests the inert
    /// `#[opaque] -> BitCopy` class. Such a value would leak on exceptional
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
    /// allowing the opaque declaration to fall back to `BitCopy`.
    OpaqueResourceLifecycleConflict {
        resource_type: String,
        producer: String,
        release: String,
        detail: String,
    },
    /// `await` appeared outside a `scope{}` body or `select` arm. In v0.5,
    /// `await` is a statement-only form inside `scope{}` bodies. Future
    /// versions additionally permit it inside `select` arm source expressions.
    AwaitOutOfPosition,
    /// `await` was applied to an expression that does not have type
    /// `Task<T>`. Only task handles produced by `fork name = call(...)` are
    /// awaitable.
    AwaitNonTask {
        found_ty: ResolvedTy,
    },
    /// The right-hand side of a `fork name = expr` binding was not a call
    /// expression. Per the specification, the child form requires a call so
    /// the compiler can spawn a task.
    ForkChildNotACall,
    /// The user wrote `Task<T>` as a type annotation in source code. In v0.5,
    /// `Task<T>` is a compiler-internal value class with no surface syntax;
    /// use `fork name = call(...)` to create a task handle instead.
    TaskNotNameable,
    /// A `Task<T>` handle (inferred or explicit) was used in a `return`
    /// expression, causing it to escape the `scope{}` body. Task handles are
    /// scope-body-scoped; await them inside the body with `await name`.
    TaskCannotEscape,
    /// A `select` arm's source expression is not a supported select form.
    SelectArmNotSealedForm {
        /// Short description of the offending source shape, e.g.
        /// `"literal"`, `"binary expression"`, `"identifier"`. The shape
        /// is recorded for the diagnostic note; no structural data is
        /// preserved from the rejected expression.
        source_shape: String,
    },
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
    /// A `select` arm names a `next(...)` call with an arity other
    /// than one. The sealed stream form is `next(<stream-expr>)` —
    /// exactly one argument.
    SelectStreamNextArity {
        arg_count: usize,
    },
    /// A direct `emit(E)` cycle was detected: a transition's `on E` arm
    /// contains `emit E`, which would immediately re-trigger the same handler.
    MachineEmitCycle {
        machine_name: String,
        event_name: String,
    },
    /// A transition body `emit`s an event that is not listed in the machine's
    /// `emits { … }` Mealy-output manifest. When the manifest is present it is
    /// an exhaustive allowlist of permitted outputs; emitting anything else is
    /// rejected so the declared output vocabulary stays auditable.
    MachineEmitNotInManifest {
        machine_name: String,
        event_name: String,
    },
    /// A method call expression has no entry in `TypeCheckOutput.method_call_rewrites`
    /// AND no entry in `TypeCheckOutput.resolved_calls` for its span. Fail-closed
    /// per the `checker-output-boundary` invariant: HIR lowering never re-infers
    /// a runtime symbol from the receiver type; every lowerable method call must
    /// be backed by a checker-produced rewrite entry (legacy path) or a
    /// `ResolvedImplCall` (Stage C resolver-authority path, e.g. `HashMap` /
    /// `HashSet` after the W4.001 DI-017 cutover).
    ///
    /// Post-Stage-C3 this diagnostic should be a boundary-violation signal only:
    /// user-reachable `HashMap`/`HashSet` mistakes now surface as resolver-side
    /// `TypeErrorKind::BoundsNotSatisfied` BEFORE lowering. Reaching this arm in
    /// production traffic indicates the checker / HIR boundary contract was
    /// broken — a regression worth investigating, not a missing user feature.
    MethodCallNoRewrite {
        /// The method name the user wrote (e.g. `send`).
        method: String,
    },
    /// An `impl` block whose shape the V0b lowering arm does not yet handle
    /// (e.g. impl on a builtin nominal, where-clauses, default methods,
    /// blanket impls). Fail-closed per the mission tenet: surface a named
    /// diagnostic rather than dropping the block via the generic
    /// `NotYetImplemented` catch-all.
    ImplBlockShapeNotLowered {
        /// A short descriptor of the unsupported impl shape — used in the
        /// rendered diagnostic, e.g. `"impl on builtin nominal `Vec`"` or
        /// `"impl with where-clause"`.
        shape: String,
    },
    /// A method-call expression whose receiver typed as `Ty::TraitObject`
    /// has no entry in `TypeCheckOutput.dyn_trait_method_calls` for its
    /// span. Fail-closed per `checker-output-boundary`: HIR lowering
    /// never re-derives the trait/slot resolution. Surfaces compile-time,
    /// not as a runtime panic.
    TraitObjectMethodNoSideTableEntry {
        /// The method name the user wrote.
        method: String,
    },
    /// A `T → dyn Trait` coercion site has no entry in
    /// `TypeCheckOutput.dyn_trait_coercions` for the argument expression
    /// span — yet the destination type is `Ty::TraitObject`. Fail-closed
    /// per `checker-output-boundary`: HIR/MIR never construct a fat
    /// pointer without checker-authority resolution of the impl-fn keys.
    TraitObjectCoercionMissing {
        /// Trait name targeted by the coercion (e.g. `"Display"`).
        trait_name: String,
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
    /// A checker-owned `expr_types` entry failed the `ResolvedTy::from_ty`
    /// boundary conversion.  This means the checker left an unresolved
    /// inference variable, a `Ty::Error` placeholder, or an unmaterialized
    /// numeric literal in the side-table — all of which are fail-closed per
    /// the `checker-output-boundary` invariant.  Never silently substitute
    /// `Unit`; surface this diagnostic instead so the error is visible.
    CheckerBoundaryViolation {
        /// The expression name or description at the failing site (e.g. the
        /// callee name for a call expression).
        name: String,
        /// Human-readable description of the `BoundaryError` discriminant.
        reason: String,
    },
    /// A generic-function call's recorded `call_type_args` failed the
    /// `ResolvedTy::from_ty` boundary conversion. Same shape as
    /// `CheckerBoundaryViolation` but specific to the monomorphisation
    /// side-table so the diagnostic message can point at the registry
    /// path. Fail-closed per `checker-authority` (P0) — never silently
    /// drop a poisoned `call_type_args` entry.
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
    /// An imported item body (either an `impl` block's method body or a
    /// `pub fn` free-function body) calls a private helper function defined
    /// in the same module as the item. Private functions are not exported
    /// across module boundaries, so the body cannot be lowered. The
    /// dependency chain must be resolved (e.g. by making the helper `pub`,
    /// moving the logic inline, or restructuring the module) before
    /// cross-module dispatch on this item will work.
    ///
    /// Emitted instead of a bare `UnresolvedSymbol` so the diagnostic
    /// identifies the root cause at the module boundary.
    ImportedBodyMissingPrivateHelper {
        /// Short name of the module that owns the item (e.g. `"shapes"`).
        module: String,
        /// Name of the private function that the body calls.
        helper_fn: String,
        /// Which kind of imported item carried the body that referenced the
        /// missing helper. Lets diagnostic consumers tell impl-method gaps
        /// apart from free-function gaps without restoring a separate kind.
        item_kind: ImportedItemKind,
    },
    /// An imported `pub fn` free-function body calls another `pub fn` from
    /// the same imported module by its bare (unqualified) identifier. The
    /// bare name does not resolve in the importer scope — only the
    /// `module.callee` mangled spelling does — so the body cannot be
    /// lowered as-written. The author should rewrite the call as
    /// `module.callee(..)` (the `suggested_qualified` form) or wait for the
    /// full imported-body dependency closure (Stage 2 of W4.018) to land.
    ///
    /// Emitted instead of a bare `UnresolvedSymbol` so the diagnostic
    /// identifies the root cause at the module boundary and points at the
    /// repair form.
    ImportedFreeFnBodyUnresolvedBareCall {
        /// Short name of the module that owns the free-function body
        /// (e.g. `"path"`).
        module: String,
        /// The bare callee identifier that failed to resolve (e.g. `"basename"`).
        callee: String,
        /// The mangled qualified spelling the author should rewrite to
        /// (e.g. `"path.basename"`).
        suggested_qualified: String,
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
    /// Spawned task/fork callee has non-unit signature. The spawned
    /// function must have zero args and unit return type because task result
    /// propagation is not yet wired. Fail-closed per FC-P1-A1 audit.
    TaskSpawnSignatureUnsupported {
        /// Site identifier for error reporting.
        site: SiteId,
    },
    /// Spawned task/fork callee is not a direct module function or supported
    /// closure. The spawned expression must be a direct function call or
    /// zero-arg unit closure. Fail-closed per FC-P1-A1 audit.
    TaskSpawnCalleeUnsupported {
        /// Site identifier for error reporting.
        site: SiteId,
    },
    /// Deadline has non-empty body. The `after(...)` deadline must have an
    /// empty body in v0.5; deadline body execution is not yet wired.
    /// Fail-closed per FC-P1-A1 audit.
    DeadlineBodyUnsupported {
        /// Site identifier for error reporting.
        site: SiteId,
    },
    /// Dead code: nested-supervisor field access (`root.sub`, including
    /// chained `root.sub.worker`) now lowers end-to-end through the
    /// `hew_supervisor_nested_get` ABI call and never constructs this
    /// variant (`check_supervisor_child_accessor_gates`'s `ChildKind::Static`
    /// arm no longer gates it). Retained as a [`HirDiagnosticSeverity::Fatal`]
    /// variant for compatibility with existing callers.
    NestedSupervisorAccessorUnsupported {
        /// Outer supervisor type name (e.g. `"RootSupervisor"`).
        supervisor: String,
        /// Nested-supervisor child name being accessed (e.g. `"sub"`).
        child: String,
        /// Inner supervisor type name (e.g. `"SubSupervisor"`).
        nested_supervisor: String,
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
    /// Call expression resolves to an item that has no MIR body and no
    /// runtime-ABI lowering. Lifted from MIR
    /// per the FC-P1-B audit so the diagnostic surfaces during HIR lowering
    /// instead of after the MIR producer has already begun emitting
    /// instructions for the surrounding function.
    ///
    /// Fires when a `HirExprKind::Call` callee is
    /// `BindingRef { resolved: ResolvedRef::Item(_), name }` and `name`
    /// is not in the module's callable set
    /// (stdlib catalog + monomorphic + generic user functions + extern fns +
    /// monomorphisation mangled names + recognised runtime-ABI bridges
    /// such as `supervisor_stop`). In practice this is
    /// defense-in-depth: source registration and the catalogue keep
    /// `Item`-resolved callees inside that set. A surface program that
    /// reaches this gate is one where the producer-bridge between checker
    /// and MIR has drifted.
    CallableUnsupportedInMir {
        /// The unresolved callee name as it appeared at the call site.
        name: String,
    },
    /// Call expression with an indirect / higher-order / unresolved callee
    /// whose static type is callable (`ResolvedTy::Function` or
    /// `ResolvedTy::Closure`) but for which no MIR dispatch path exists.
    /// Lifted from MIR per the FC-P1-B audit.
    ///
    /// Predicate (intentionally narrow to avoid blocking valid programs
    /// such as closure-binding invocations `let f = |x| x + 1; f(2)`):
    /// callee is `BindingRef { resolved: ResolvedRef::Unresolved, .. }`
    /// and `callee.ty` is `Function` / `Closure`. Valid closure-binding
    /// calls reach `BindingRef { resolved: Binding(_), .. }` and are
    /// lowered by MIR's `CallClosure` arm, so they do not trip this gate.
    IndirectCallUnsupported {
        /// User-visible callee description (e.g. `"unresolved binding `foo`"`).
        callee: String,
        /// Rendered callee type for the diagnostic message.
        callee_ty: String,
    },
    /// `Vec<T>` scalar index (`xs[i]`) with an element type that the runtime
    /// ABI does not (yet) implement a `hew_vec_get_T` for. Fail-closed per
    /// slepp A222 / A228: surface the unsupported case at compile time
    /// instead of letting MIR emit `NotYetImplemented` and codegen drop the
    /// expression. Supported scalar element types are `bool`, `char`, `i32`,
    /// `u32`, `i64`, `u64`, `f64`, `String` (retained/header-aware owner via
    /// `hew_vec_get_str`, balanced by the caller's scope-exit `hew_string_drop`),
    /// and any user-defined `Named` type (records, enums, `Duplex`,
    /// `ActorFn`, etc., dispatched via `hew_vec_get_ptr` /
    /// `hew_vec_get_layout` / `hew_vec_get_owned`).
    VecIndexElementTypeUnsupported {
        /// User-facing rendering of the unsupported element type
        /// (e.g. `"i8"`, `"f32"`, `"u16"`).
        element_ty: String,
    },
    /// `Vec<T>` range-slice (`xs[a..b]`, `xs[..b]`, `xs[a..]`, `xs[..]`,
    /// `xs[a..=b]`) with an element type that the runtime ABI does not
    /// (yet) implement a `hew_vec_slice_range_T` for. Fail-closed per
    /// slepp A222 / A228. Supported range-slice element types are `i32`,
    /// `u32`, `i64`, `u64`, `f64`, `String`, and any user-defined `Named`
    /// type (dispatched via `hew_vec_slice_range_ptr`).
    VecSliceElementTypeUnsupported {
        /// User-facing rendering of the unsupported element type
        /// (e.g. `"bool"`, `"char"`, `"f32"`).
        element_ty: String,
    },
    /// `.clone()` called on a value whose runtime copy path is not wired
    /// to the HIR/MIR pipeline.
    ///
    /// Fail-closed per the no-silent-stub invariant (M-COW P0):
    /// `.clone()` must NEVER be a silent no-op. `String`, `Vec`, `HashMap`,
    /// `HashSet`, and records (via `RecordCloneInplace`/`CopyCloneNoop`) all
    /// have wired copy paths and are resolved by the checker before this
    /// gate is reached. This diagnostic is the fail-closed backstop for the
    /// remaining unresolved cases — e.g. a type with no known clone method
    /// at all.
    CloneNotYetSupported {
        /// Human-readable rendering of the receiver's type.
        receiver_ty: String,
    },
}

/// Severity classification governing whether a diagnostic fails
/// [`crate::LowerOutput::into_result`].
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum HirDiagnosticSeverity {
    /// Fail-closed: [`crate::LowerOutput::into_result`] returns `Err`.
    Fatal,
    /// Recorded in [`crate::LowerOutput::diagnostics`] without tripping
    /// [`crate::LowerOutput::into_result`] by itself.
    NonFatal,
}

impl HirDiagnosticKind {
    /// Whether this diagnostic kind is fail-closed at
    /// [`crate::LowerOutput::into_result`].
    ///
    /// This match is intentionally exhaustive (no wildcard arm) so every new
    /// [`HirDiagnosticKind`] variant must be explicitly classified here rather
    /// than silently falling through.
    #[must_use]
    pub const fn severity(&self) -> HirDiagnosticSeverity {
        match self {
            Self::CheckerBoundaryViolation { .. }
            | Self::MonomorphisationCallTypeArgsViolation { .. }
            | Self::ImportedBodyMissingPrivateHelper { .. }
            | Self::ImportedFreeFnBodyUnresolvedBareCall { .. }
            | Self::TargetCoroutineUnsupported { .. }
            | Self::TaskSpawnSignatureUnsupported { .. }
            | Self::TaskSpawnCalleeUnsupported { .. }
            | Self::DeadlineBodyUnsupported { .. }
            | Self::NestedSupervisorAccessorUnsupported { .. }
            | Self::CallableUnsupportedInMir { .. }
            | Self::IndirectCallUnsupported { .. }
            | Self::VecIndexElementTypeUnsupported { .. }
            | Self::VecSliceElementTypeUnsupported { .. }
            | Self::CloneNotYetSupported { .. } => HirDiagnosticSeverity::Fatal,

            Self::ConstIntegerEvaluation { .. }
            | Self::ConstDependencyCycle { .. }
            | Self::UnresolvedSymbol { .. }
            | Self::ImportMissing { .. }
            | Self::UnresolvedBuiltinOverload { .. }
            | Self::UnresolvedInferenceVar
            | Self::DuplicateBindingId { .. }
            | Self::DuplicateSiteId { .. }
            | Self::DuplicateNodeId { .. }
            | Self::DanglingRef { .. }
            | Self::ReturnTypeMismatch { .. }
            | Self::TuplePatternArityMismatch { .. }
            | Self::TuplePatternNonTupleValue
            | Self::EnumVariantConstructorShapeMismatch { .. }
            | Self::EnumVariantConstructorMissingField { .. }
            | Self::EnumVariantConstructorUnknownField { .. }
            | Self::EnumVariantConstructorArityMismatch { .. }
            | Self::ResourceMissingClose { .. }
            | Self::LinearNoConsumingMethods { .. }
            | Self::ResourceGenericUnsupported { .. }
            | Self::ResourceCloseMustReturnUnit { .. }
            | Self::CloseableOpaqueMustBeResource { .. }
            | Self::OpaqueResourceCloseMismatch { .. }
            | Self::OpaqueResourceLifecycleConflict { .. }
            | Self::AwaitOutOfPosition
            | Self::AwaitNonTask { .. }
            | Self::ForkChildNotACall
            | Self::TaskNotNameable
            | Self::TaskCannotEscape
            | Self::SelectArmNotSealedForm { .. }
            | Self::SelectArmTypeMismatch { .. }
            | Self::SelectMultipleAfterArms
            | Self::SelectStreamNextArity { .. }
            | Self::MachineEmitCycle { .. }
            | Self::MachineEmitNotInManifest { .. }
            | Self::MethodCallNoRewrite { .. }
            | Self::ImplBlockShapeNotLowered { .. }
            | Self::TraitObjectMethodNoSideTableEntry { .. }
            | Self::TraitObjectCoercionMissing { .. }
            | Self::ActorStateGuardMissing { .. }
            | Self::RecursiveLambdaActorHandle { .. }
            | Self::UnknownIntrinsic { .. }
            | Self::UnaryOperatorUnsupportedInMir { .. } => HirDiagnosticSeverity::NonFatal,
        }
    }

    /// Which of the three diagnostic channels this kind reports on.
    ///
    /// Internal: the checker/HIR boundary contract was violated — two
    /// compiler facts disagree, never a fault in the user's program.
    /// Every other variant is a user-authored
    /// contract violation (`#[resource]`/`#[linear]`/`await` misuse, an
    /// arity mismatch, an unresolved symbol, ...) and stays User.
    ///
    /// This is the single authority for HIR diagnostic channel classification;
    /// every surface calls it rather than re-deriving the split.
    #[must_use]
    pub const fn channel(&self) -> DiagChannel {
        match self {
            Self::CheckerBoundaryViolation { .. }
            | Self::MonomorphisationCallTypeArgsViolation { .. } => DiagChannel::Internal,

            Self::ConstIntegerEvaluation { .. }
            | Self::ConstDependencyCycle { .. }
            | Self::UnresolvedSymbol { .. }
            | Self::ImportMissing { .. }
            | Self::UnresolvedBuiltinOverload { .. }
            | Self::UnresolvedInferenceVar
            | Self::DuplicateBindingId { .. }
            | Self::DuplicateSiteId { .. }
            | Self::DuplicateNodeId { .. }
            | Self::DanglingRef { .. }
            | Self::ReturnTypeMismatch { .. }
            | Self::TuplePatternArityMismatch { .. }
            | Self::TuplePatternNonTupleValue
            | Self::EnumVariantConstructorShapeMismatch { .. }
            | Self::EnumVariantConstructorMissingField { .. }
            | Self::EnumVariantConstructorUnknownField { .. }
            | Self::EnumVariantConstructorArityMismatch { .. }
            | Self::ResourceMissingClose { .. }
            | Self::LinearNoConsumingMethods { .. }
            | Self::ResourceGenericUnsupported { .. }
            | Self::ResourceCloseMustReturnUnit { .. }
            | Self::CloseableOpaqueMustBeResource { .. }
            | Self::OpaqueResourceCloseMismatch { .. }
            | Self::OpaqueResourceLifecycleConflict { .. }
            | Self::AwaitOutOfPosition
            | Self::AwaitNonTask { .. }
            | Self::ForkChildNotACall
            | Self::TaskNotNameable
            | Self::TaskCannotEscape
            | Self::SelectArmNotSealedForm { .. }
            | Self::SelectArmTypeMismatch { .. }
            | Self::SelectMultipleAfterArms
            | Self::SelectStreamNextArity { .. }
            | Self::MachineEmitCycle { .. }
            | Self::MachineEmitNotInManifest { .. }
            | Self::MethodCallNoRewrite { .. }
            | Self::ImplBlockShapeNotLowered { .. }
            | Self::TraitObjectMethodNoSideTableEntry { .. }
            | Self::TraitObjectCoercionMissing { .. }
            | Self::ActorStateGuardMissing { .. }
            | Self::RecursiveLambdaActorHandle { .. }
            | Self::UnknownIntrinsic { .. }
            | Self::ImportedBodyMissingPrivateHelper { .. }
            | Self::ImportedFreeFnBodyUnresolvedBareCall { .. }
            | Self::TargetCoroutineUnsupported { .. }
            | Self::TaskSpawnSignatureUnsupported { .. }
            | Self::TaskSpawnCalleeUnsupported { .. }
            | Self::DeadlineBodyUnsupported { .. }
            | Self::NestedSupervisorAccessorUnsupported { .. }
            | Self::UnaryOperatorUnsupportedInMir { .. }
            | Self::CallableUnsupportedInMir { .. }
            | Self::IndirectCallUnsupported { .. }
            | Self::VecIndexElementTypeUnsupported { .. }
            | Self::VecSliceElementTypeUnsupported { .. }
            | Self::CloneNotYetSupported { .. } => DiagChannel::User,
        }
    }

    /// Canonical, exhaustive public diagnostic code for this HIR diagnostic kind.
    ///
    /// One unique code per variant, shared by CLI text, CLI `--format=json`,
    /// LSP, WASM playground, WASM sandbox, live frontend, and generated
    /// diagnostic documentation. Explicit literals keep public codes decoupled
    /// from internal Rust variant renames.
    #[must_use]
    pub const fn code(&self) -> &'static str {
        match self {
            Self::ConstIntegerEvaluation { .. } => "ConstIntegerEvaluation",
            Self::ConstDependencyCycle { .. } => "ConstDependencyCycle",
            Self::UnresolvedSymbol { .. } => "UnresolvedSymbol",
            Self::ImportMissing { .. } => "ImportMissing",
            Self::UnresolvedBuiltinOverload { .. } => "UnresolvedBuiltinOverload",
            Self::UnresolvedInferenceVar => "UnresolvedInferenceVar",
            Self::DuplicateBindingId { .. } => "DuplicateBindingId",
            Self::DuplicateSiteId { .. } => "DuplicateSiteId",
            Self::DuplicateNodeId { .. } => "DuplicateNodeId",
            Self::DanglingRef { .. } => "DanglingRef",
            Self::ReturnTypeMismatch { .. } => "ReturnTypeMismatch",
            Self::TuplePatternArityMismatch { .. } => "TuplePatternArityMismatch",
            Self::TuplePatternNonTupleValue => "TuplePatternNonTupleValue",
            Self::EnumVariantConstructorShapeMismatch { .. } => {
                "EnumVariantConstructorShapeMismatch"
            }
            Self::EnumVariantConstructorMissingField { .. } => "EnumVariantConstructorMissingField",
            Self::EnumVariantConstructorUnknownField { .. } => "EnumVariantConstructorUnknownField",
            Self::EnumVariantConstructorArityMismatch { .. } => {
                "EnumVariantConstructorArityMismatch"
            }
            Self::ResourceMissingClose { .. } => "ResourceMissingClose",
            Self::LinearNoConsumingMethods { .. } => "LinearNoConsumingMethods",
            Self::ResourceGenericUnsupported { .. } => "ResourceGenericUnsupported",
            Self::ResourceCloseMustReturnUnit { .. } => "ResourceCloseMustReturnUnit",
            Self::CloseableOpaqueMustBeResource { .. } => "CloseableOpaqueMustBeResource",
            Self::OpaqueResourceCloseMismatch { .. } => "OpaqueResourceCloseMismatch",
            Self::OpaqueResourceLifecycleConflict { .. } => "OpaqueResourceLifecycleConflict",
            Self::AwaitOutOfPosition => "AwaitOutOfPosition",
            Self::AwaitNonTask { .. } => "AwaitNonTask",
            Self::ForkChildNotACall => "ForkChildNotACall",
            Self::TaskNotNameable => "TaskNotNameable",
            Self::TaskCannotEscape => "TaskCannotEscape",
            Self::SelectArmNotSealedForm { .. } => "SelectArmNotSealedForm",
            Self::SelectArmTypeMismatch { .. } => "SelectArmTypeMismatch",
            Self::SelectMultipleAfterArms => "SelectMultipleAfterArms",
            Self::SelectStreamNextArity { .. } => "SelectStreamNextArity",
            Self::MachineEmitCycle { .. } => "MachineEmitCycle",
            Self::MachineEmitNotInManifest { .. } => "MachineEmitNotInManifest",
            Self::MethodCallNoRewrite { .. } => "MethodCallNoRewrite",
            Self::ImplBlockShapeNotLowered { .. } => "ImplBlockShapeNotLowered",
            Self::TraitObjectMethodNoSideTableEntry { .. } => "TraitObjectMethodNoSideTableEntry",
            Self::TraitObjectCoercionMissing { .. } => "TraitObjectCoercionMissing",
            Self::ActorStateGuardMissing { .. } => "ActorStateGuardMissing",
            Self::RecursiveLambdaActorHandle { .. } => "E_RECURSIVE_LAMBDA_ACTOR",
            Self::CheckerBoundaryViolation { .. } => "CheckerBoundaryViolation",
            Self::MonomorphisationCallTypeArgsViolation { .. } => {
                "MonomorphisationCallTypeArgsViolation"
            }
            Self::UnknownIntrinsic { .. } => "UnknownIntrinsic",
            Self::ImportedBodyMissingPrivateHelper { .. } => "ImportedBodyMissingPrivateHelper",
            Self::ImportedFreeFnBodyUnresolvedBareCall { .. } => {
                "ImportedFreeFnBodyUnresolvedBareCall"
            }
            Self::TargetCoroutineUnsupported { .. } => "TargetCoroutineUnsupported",
            Self::TaskSpawnSignatureUnsupported { .. } => "TaskSpawnSignatureUnsupported",
            Self::TaskSpawnCalleeUnsupported { .. } => "TaskSpawnCalleeUnsupported",
            Self::DeadlineBodyUnsupported { .. } => "DeadlineBodyUnsupported",
            Self::NestedSupervisorAccessorUnsupported { .. } => {
                "NestedSupervisorAccessorUnsupported"
            }
            Self::UnaryOperatorUnsupportedInMir { .. } => "UnaryOperatorUnsupportedInMir",
            Self::CallableUnsupportedInMir { .. } => "CallableUnsupportedInMir",
            Self::IndirectCallUnsupported { .. } => "IndirectCallUnsupported",
            Self::VecIndexElementTypeUnsupported { .. } => "VecIndexElementTypeUnsupported",
            Self::VecSliceElementTypeUnsupported { .. } => "VecSliceElementTypeUnsupported",
            Self::CloneNotYetSupported { .. } => "CloneNotYetSupported",
        }
    }

    /// One-line reference description for generated diagnostic documentation.
    #[must_use]
    #[expect(
        clippy::too_many_lines,
        reason = "exhaustive per-variant documentation keeps generated tables single-sourced"
    )]
    pub const fn doc_summary(&self) -> &'static str {
        match self {
            Self::ConstIntegerEvaluation { .. } => {
                "Target-typed integer module-constant initializer failed evaluation (overflow, division by zero, out of range, or unresolved reference)."
            }
            Self::ConstDependencyCycle { .. } => {
                "Module-constant declarations form a dependency cycle."
            }
            Self::UnresolvedSymbol { .. } => {
                "Identifier or declaration reference has no resolved binding in HIR."
            }
            Self::ImportMissing { .. } => {
                "Imported module symbol is missing from the resolved module table."
            }
            Self::UnresolvedBuiltinOverload { .. } => {
                "Builtin call has no registered monomorphic overload for the given argument type."
            }
            Self::UnresolvedInferenceVar => {
                "Unresolved inference variable survived past type checking into HIR."
            }
            Self::DuplicateBindingId { .. } => "Duplicate HIR binding identifier detected.",
            Self::DuplicateSiteId { .. } => "Duplicate HIR site identifier detected.",
            Self::DuplicateNodeId { .. } => "Duplicate HIR node identifier detected.",
            Self::DanglingRef { .. } => "HIR reference points to an unknown binding or item.",
            Self::ReturnTypeMismatch { .. } => {
                "Returned expression type disagrees with the enclosing function return type in HIR."
            }
            Self::TuplePatternArityMismatch { .. } => {
                "Tuple pattern element count does not match the tuple value arity."
            }
            Self::TuplePatternNonTupleValue => {
                "Tuple pattern was applied to a value that is not a tuple."
            }
            Self::EnumVariantConstructorShapeMismatch { .. } => {
                "Enum variant constructor syntax does not match the declared variant payload shape."
            }
            Self::EnumVariantConstructorMissingField { .. } => {
                "Enum struct-variant constructor omitted a declared field."
            }
            Self::EnumVariantConstructorUnknownField { .. } => {
                "Enum struct-variant constructor named a field the variant does not declare."
            }
            Self::EnumVariantConstructorArityMismatch { .. } => {
                "Enum tuple-variant constructor received the wrong number of arguments."
            }
            Self::ResourceMissingClose { .. } => {
                "`#[resource]` type has no inherent `close(consume self)` method."
            }
            Self::LinearNoConsumingMethods { .. } => {
                "`#[linear]` type has no inherent `consume self` method."
            }
            Self::ResourceGenericUnsupported { .. } => {
                "Opaque `#[resource]` declaration carries type parameters without a per-instance release ABI."
            }
            Self::ResourceCloseMustReturnUnit { .. } => {
                "`#[resource]` type's `close` method declares a non-unit return type."
            }
            Self::CloseableOpaqueMustBeResource { .. } => {
                "Owned closeable opaque type is declared without `#[resource]`."
            }
            Self::OpaqueResourceCloseMismatch { .. } => {
                "Opaque resource `close` method does not forward its receiver to the contracted release function."
            }
            Self::OpaqueResourceLifecycleConflict { .. } => {
                "Opaque resource declaration has conflicting ownership lifecycle contracts."
            }
            Self::AwaitOutOfPosition => "`await` appeared outside a `scope` body or `select` arm.",
            Self::AwaitNonTask { .. } => "`await` was applied to an expression that is not a `Task<T>`.",
            Self::ForkChildNotACall => "Right-hand side of `fork name = expr` is not a call expression.",
            Self::TaskNotNameable => "`Task<T>` cannot be written as an explicit source type annotation.",
            Self::TaskCannotEscape => "`Task<T>` handle cannot escape its enclosing `scope` body via `return`.",
            Self::SelectArmNotSealedForm { .. } => {
                "`select` arm source expression is not one of the supported select forms."
            }
            Self::SelectArmTypeMismatch { .. } => {
                "`select` arm body expressions do not share a single common result type."
            }
            Self::SelectMultipleAfterArms => "`select` expression declares more than one `after` arm.",
            Self::SelectStreamNextArity { .. } => {
                "`select` stream `next(...)` arm must receive exactly one argument."
            }
            Self::MachineEmitCycle { .. } => {
                "Machine transition `on E` arm directly emits `E`, creating an immediate cycle."
            }
            Self::MachineEmitNotInManifest { .. } => {
                "Machine transition emits an event not listed in its `emits` manifest."
            }
            Self::MethodCallNoRewrite { .. } => {
                "Method call reached HIR without a checker-resolved rewrite or impl target."
            }
            Self::ImplBlockShapeNotLowered { .. } => {
                "`impl` block uses a shape not lowered by HIR."
            }
            Self::TraitObjectMethodNoSideTableEntry { .. } => {
                "Trait-object method call has no checker-resolved dispatch entry."
            }
            Self::TraitObjectCoercionMissing { .. } => {
                "`T` to `dyn Trait` coercion site has no checker-resolved vtable entry."
            }
            Self::ActorStateGuardMissing { .. } => {
                "Actor receive handler lacks its checker-produced state-guard fact."
            }
            Self::RecursiveLambdaActorHandle { .. } => {
                "Lambda actor body names the binding holding its own handle; declare a named actor instead."
            }
            Self::CheckerBoundaryViolation { .. } => {
                "Checker expression type table contained an unresolved inference variable, error placeholder, or unmaterialized literal at the HIR boundary."
            }
            Self::MonomorphisationCallTypeArgsViolation { .. } => {
                "Generic call-site type arguments failed conversion at the checker-to-HIR boundary."
            }
            Self::UnknownIntrinsic { .. } => {
                "`#[intrinsic(\"...\")]` names a key absent from the standard-library intrinsic catalogue."
            }
            Self::ImportedBodyMissingPrivateHelper { .. } => {
                "Imported item body calls a private helper function defined in its originating module."
            }
            Self::ImportedFreeFnBodyUnresolvedBareCall { .. } => {
                "Imported free-function body calls a same-module function by an unqualified name."
            }
            Self::TargetCoroutineUnsupported { .. } => {
                "Target architecture lacks the actor/supervisor coroutine runtime ABI for this construct."
            }
            Self::TaskSpawnSignatureUnsupported { .. } => {
                "Spawned task callee has a non-unit or argument-taking signature."
            }
            Self::TaskSpawnCalleeUnsupported { .. } => {
                "Spawned task expression is neither a direct function call nor a supported closure."
            }
            Self::DeadlineBodyUnsupported { .. } => {
                "`after(...)` deadline declares a non-empty body."
            }
            Self::NestedSupervisorAccessorUnsupported { .. } => {
                "Legacy diagnostic retained for unsupported nested-supervisor child access."
            }
            Self::UnaryOperatorUnsupportedInMir { .. } => {
                "Unary operator reached HIR with operand/result types unsupported by MIR lowering."
            }
            Self::CallableUnsupportedInMir { .. } => {
                "Direct call resolves to an item with no lowerable MIR body or runtime ABI."
            }
            Self::IndirectCallUnsupported { .. } => {
                "Indirect call targets an unresolved callable binding without a dispatch path."
            }
            Self::VecIndexElementTypeUnsupported { .. } => {
                "`Vec<T>` indexing uses an element type without a runtime index ABI."
            }
            Self::VecSliceElementTypeUnsupported { .. } => {
                "`Vec<T>` range slicing uses an element type without a runtime slice ABI."
            }
            Self::CloneNotYetSupported { .. } => {
                "`.clone()` was called on a type without a wired runtime copy path."
            }
        }
    }

    /// Construct one representative value for every [`HirDiagnosticKind`]
    /// variant, in declaration order, for exhaustive property tests and
    /// generated diagnostic reference tables.
    #[must_use]
    #[expect(
        clippy::too_many_lines,
        reason = "exhaustively lists every HirDiagnosticKind variant for totality checks and doc generation"
    )]
    pub fn all_sample_variants() -> Vec<Self> {
        vec![
            Self::ConstIntegerEvaluation {
                class: "arithmetic-overflow".into(),
            },
            Self::ConstDependencyCycle { name: "A".into() },
            Self::UnresolvedSymbol { name: "x".into() },
            Self::ImportMissing {
                module: "m".into(),
                name: "x".into(),
            },
            Self::UnresolvedBuiltinOverload {
                name: "println".into(),
                arg_ty: ResolvedTy::Unit,
            },
            Self::UnresolvedInferenceVar,
            Self::DuplicateBindingId { id: BindingId(1) },
            Self::DuplicateSiteId { id: SiteId(1) },
            Self::DuplicateNodeId { id: HirNodeId(1) },
            Self::DanglingRef {
                resolved: ResolvedRef::Unresolved,
            },
            Self::ReturnTypeMismatch {
                expected: ResolvedTy::I64,
                actual: ResolvedTy::Bool,
            },
            Self::TuplePatternArityMismatch {
                expected: 2,
                actual: 3,
            },
            Self::TuplePatternNonTupleValue,
            Self::EnumVariantConstructorShapeMismatch {
                variant: "V".into(),
            },
            Self::EnumVariantConstructorMissingField {
                variant: "V".into(),
                field: "f".into(),
            },
            Self::EnumVariantConstructorUnknownField {
                variant: "V".into(),
                field: "f".into(),
            },
            Self::EnumVariantConstructorArityMismatch {
                variant: "V".into(),
                expected: 1,
                actual: 2,
            },
            Self::ResourceMissingClose { name: "R".into() },
            Self::LinearNoConsumingMethods { name: "L".into() },
            Self::ResourceGenericUnsupported { name: "R".into() },
            Self::ResourceCloseMustReturnUnit {
                name: "R".into(),
                return_ty: "i64".into(),
            },
            Self::CloseableOpaqueMustBeResource {
                resource_type: "R".into(),
                producer: "p".into(),
                release: "r".into(),
            },
            Self::OpaqueResourceCloseMismatch {
                resource_type: "R".into(),
                expected_release: "r".into(),
                detail: "d".into(),
            },
            Self::OpaqueResourceLifecycleConflict {
                resource_type: "R".into(),
                producer: "p".into(),
                release: "r".into(),
                detail: "d".into(),
            },
            Self::AwaitOutOfPosition,
            Self::AwaitNonTask {
                found_ty: ResolvedTy::I64,
            },
            Self::ForkChildNotACall,
            Self::TaskNotNameable,
            Self::TaskCannotEscape,
            Self::SelectArmNotSealedForm {
                source_shape: "literal".into(),
            },
            Self::SelectArmTypeMismatch {
                arm_index: 1,
                expected: ResolvedTy::I64,
                actual: ResolvedTy::Bool,
            },
            Self::SelectMultipleAfterArms,
            Self::SelectStreamNextArity { arg_count: 2 },
            Self::MachineEmitCycle {
                machine_name: "M".into(),
                event_name: "E".into(),
            },
            Self::MachineEmitNotInManifest {
                machine_name: "M".into(),
                event_name: "E".into(),
            },
            Self::MethodCallNoRewrite {
                method: "send".into(),
            },
            Self::ImplBlockShapeNotLowered {
                shape: "blanket".into(),
            },
            Self::TraitObjectMethodNoSideTableEntry { method: "m".into() },
            Self::TraitObjectCoercionMissing {
                trait_name: "Display".into(),
            },
            Self::ActorStateGuardMissing {
                handler: "h".into(),
            },
            Self::RecursiveLambdaActorHandle { name: "a".into() },
            Self::CheckerBoundaryViolation {
                name: "x".into(),
                reason: "leaked var".into(),
            },
            Self::MonomorphisationCallTypeArgsViolation {
                callee: "f".into(),
                reason: "ty error".into(),
            },
            Self::UnknownIntrinsic {
                fn_name: "f".into(),
                intrinsic_key: "k".into(),
            },
            Self::ImportedBodyMissingPrivateHelper {
                module: "m".into(),
                helper_fn: "h".into(),
                item_kind: ImportedItemKind::FreeFn,
            },
            Self::ImportedFreeFnBodyUnresolvedBareCall {
                module: "m".into(),
                callee: "c".into(),
                suggested_qualified: "m.c".into(),
            },
            Self::TargetCoroutineUnsupported {
                target_arch: "riscv64".into(),
                construct: "actor".into(),
            },
            Self::TaskSpawnSignatureUnsupported { site: SiteId(1) },
            Self::TaskSpawnCalleeUnsupported { site: SiteId(2) },
            Self::DeadlineBodyUnsupported { site: SiteId(3) },
            Self::NestedSupervisorAccessorUnsupported {
                supervisor: "Root".into(),
                child: "sub".into(),
                nested_supervisor: "Sub".into(),
            },
            Self::UnaryOperatorUnsupportedInMir {
                op: "!".into(),
                operand_ty: "string".into(),
                result_ty: "bool".into(),
            },
            Self::CallableUnsupportedInMir { name: "f".into() },
            Self::IndirectCallUnsupported {
                callee: "f".into(),
                callee_ty: "fn()".into(),
            },
            Self::VecIndexElementTypeUnsupported {
                element_ty: "i8".into(),
            },
            Self::VecSliceElementTypeUnsupported {
                element_ty: "f32".into(),
            },
            Self::CloneNotYetSupported {
                receiver_ty: "Foo".into(),
            },
        ]
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn fatal_diagnostic_kinds_report_fatal_severity() {
        let fatal_kinds = [
            HirDiagnosticKind::CheckerBoundaryViolation {
                name: "x".into(),
                reason: "leaked var".into(),
            },
            HirDiagnosticKind::MonomorphisationCallTypeArgsViolation {
                callee: "f".into(),
                reason: "ty error".into(),
            },
            HirDiagnosticKind::ImportedBodyMissingPrivateHelper {
                module: "m".into(),
                helper_fn: "h".into(),
                item_kind: ImportedItemKind::FreeFn,
            },
            HirDiagnosticKind::ImportedFreeFnBodyUnresolvedBareCall {
                module: "m".into(),
                callee: "c".into(),
                suggested_qualified: "m.c".into(),
            },
            HirDiagnosticKind::TargetCoroutineUnsupported {
                target_arch: "riscv64".into(),
                construct: "actor".into(),
            },
            HirDiagnosticKind::TaskSpawnSignatureUnsupported { site: SiteId(1) },
            HirDiagnosticKind::TaskSpawnCalleeUnsupported { site: SiteId(2) },
            HirDiagnosticKind::DeadlineBodyUnsupported { site: SiteId(3) },
            HirDiagnosticKind::NestedSupervisorAccessorUnsupported {
                supervisor: "Root".into(),
                child: "sub".into(),
                nested_supervisor: "Sub".into(),
            },
            HirDiagnosticKind::CallableUnsupportedInMir { name: "f".into() },
            HirDiagnosticKind::IndirectCallUnsupported {
                callee: "f".into(),
                callee_ty: "fn()".into(),
            },
            HirDiagnosticKind::VecIndexElementTypeUnsupported {
                element_ty: "i8".into(),
            },
            HirDiagnosticKind::VecSliceElementTypeUnsupported {
                element_ty: "f32".into(),
            },
            HirDiagnosticKind::CloneNotYetSupported {
                receiver_ty: "Foo".into(),
            },
        ];

        for kind in &fatal_kinds {
            assert_eq!(
                kind.severity(),
                HirDiagnosticSeverity::Fatal,
                "expected Fatal severity for {kind:?}"
            );
        }
    }

    #[test]
    #[expect(
        clippy::too_many_lines,
        reason = "exhaustively exercises every NonFatal HirDiagnosticKind variant"
    )]
    fn non_fatal_diagnostic_kinds_report_non_fatal_severity() {
        let non_fatal_kinds = [
            HirDiagnosticKind::ConstIntegerEvaluation {
                class: "arithmetic-overflow".into(),
            },
            HirDiagnosticKind::ConstDependencyCycle { name: "A".into() },
            HirDiagnosticKind::UnresolvedSymbol { name: "x".into() },
            HirDiagnosticKind::ImportMissing {
                module: "m".into(),
                name: "x".into(),
            },
            HirDiagnosticKind::UnresolvedBuiltinOverload {
                name: "println".into(),
                arg_ty: ResolvedTy::Unit,
            },
            HirDiagnosticKind::UnresolvedInferenceVar,
            HirDiagnosticKind::DuplicateBindingId { id: BindingId(1) },
            HirDiagnosticKind::DuplicateSiteId { id: SiteId(1) },
            HirDiagnosticKind::DuplicateNodeId { id: HirNodeId(1) },
            HirDiagnosticKind::DanglingRef {
                resolved: ResolvedRef::Unresolved,
            },
            HirDiagnosticKind::ReturnTypeMismatch {
                expected: ResolvedTy::I64,
                actual: ResolvedTy::Bool,
            },
            HirDiagnosticKind::TuplePatternArityMismatch {
                expected: 2,
                actual: 3,
            },
            HirDiagnosticKind::TuplePatternNonTupleValue,
            HirDiagnosticKind::EnumVariantConstructorShapeMismatch {
                variant: "V".into(),
            },
            HirDiagnosticKind::EnumVariantConstructorMissingField {
                variant: "V".into(),
                field: "f".into(),
            },
            HirDiagnosticKind::EnumVariantConstructorUnknownField {
                variant: "V".into(),
                field: "f".into(),
            },
            HirDiagnosticKind::EnumVariantConstructorArityMismatch {
                variant: "V".into(),
                expected: 1,
                actual: 2,
            },
            HirDiagnosticKind::ResourceMissingClose { name: "R".into() },
            HirDiagnosticKind::LinearNoConsumingMethods { name: "L".into() },
            HirDiagnosticKind::ResourceGenericUnsupported { name: "R".into() },
            HirDiagnosticKind::ResourceCloseMustReturnUnit {
                name: "R".into(),
                return_ty: "i64".into(),
            },
            HirDiagnosticKind::CloseableOpaqueMustBeResource {
                resource_type: "R".into(),
                producer: "p".into(),
                release: "r".into(),
            },
            HirDiagnosticKind::OpaqueResourceCloseMismatch {
                resource_type: "R".into(),
                expected_release: "r".into(),
                detail: "d".into(),
            },
            HirDiagnosticKind::OpaqueResourceLifecycleConflict {
                resource_type: "R".into(),
                producer: "p".into(),
                release: "r".into(),
                detail: "d".into(),
            },
            HirDiagnosticKind::AwaitOutOfPosition,
            HirDiagnosticKind::AwaitNonTask {
                found_ty: ResolvedTy::I64,
            },
            HirDiagnosticKind::ForkChildNotACall,
            HirDiagnosticKind::TaskNotNameable,
            HirDiagnosticKind::TaskCannotEscape,
            HirDiagnosticKind::SelectArmNotSealedForm {
                source_shape: "literal".into(),
            },
            HirDiagnosticKind::SelectArmTypeMismatch {
                arm_index: 1,
                expected: ResolvedTy::I64,
                actual: ResolvedTy::Bool,
            },
            HirDiagnosticKind::SelectMultipleAfterArms,
            HirDiagnosticKind::SelectStreamNextArity { arg_count: 2 },
            HirDiagnosticKind::MachineEmitCycle {
                machine_name: "M".into(),
                event_name: "E".into(),
            },
            HirDiagnosticKind::MachineEmitNotInManifest {
                machine_name: "M".into(),
                event_name: "E".into(),
            },
            HirDiagnosticKind::MethodCallNoRewrite {
                method: "send".into(),
            },
            HirDiagnosticKind::ImplBlockShapeNotLowered {
                shape: "blanket".into(),
            },
            HirDiagnosticKind::TraitObjectMethodNoSideTableEntry { method: "m".into() },
            HirDiagnosticKind::TraitObjectCoercionMissing {
                trait_name: "Display".into(),
            },
            HirDiagnosticKind::ActorStateGuardMissing {
                handler: "h".into(),
            },
            HirDiagnosticKind::RecursiveLambdaActorHandle { name: "a".into() },
            HirDiagnosticKind::UnknownIntrinsic {
                fn_name: "f".into(),
                intrinsic_key: "k".into(),
            },
            HirDiagnosticKind::UnaryOperatorUnsupportedInMir {
                op: "!".into(),
                operand_ty: "string".into(),
                result_ty: "bool".into(),
            },
        ];

        for kind in &non_fatal_kinds {
            assert_eq!(
                kind.severity(),
                HirDiagnosticSeverity::NonFatal,
                "expected NonFatal severity for {kind:?}"
            );
        }
    }

    #[test]
    fn every_hir_diagnostic_kind_has_unique_canonical_code_and_summary() {
        let samples = HirDiagnosticKind::all_sample_variants();
        let mut seen_discriminants = std::collections::HashSet::new();
        let mut seen_codes = std::collections::HashSet::new();
        for kind in &samples {
            assert!(
                seen_discriminants.insert(std::mem::discriminant(kind)),
                "duplicate variant in all_sample_variants: {kind:?}"
            );
            let code = kind.code();
            assert!(!code.is_empty(), "empty code for {kind:?}");
            assert_ne!(code, "E_HIR", "phantom catch-all E_HIR must not be emitted");
            assert_ne!(
                code, "E_CONST_INITIALIZER",
                "E_CONST_INITIALIZER is owned solely by hew-types"
            );
            assert!(
                seen_codes.insert(code),
                "duplicate HIR diagnostic code `{code}` for {kind:?}"
            );
            assert!(
                !kind.doc_summary().trim().is_empty(),
                "empty doc summary for {kind:?}"
            );
            let _channel: DiagChannel = kind.channel();
        }
    }
}
