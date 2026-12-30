use crate::env::{TypeBindingId, TypeEnv};
use crate::error::TypeError;
use crate::lowering_facts::LoweringFact;
use crate::module_registry::ModuleRegistry;
use crate::resolved_ty::ResolvedTy;
use crate::traits::TraitRegistry;
use crate::ty::{Substitution, Ty, TypeVar};
use crate::type_facts::{TypeFactContext, TypeFacts, TypeInstanceKey};
use crate::{BuiltinType, WasmUnsupportedFeature};
use hew_parser::ast::{Ident, Symbol};
use hew_parser::ast::{ImportSpec, Literal, Span, Spanned, TraitMethod, TypeExpr, Visibility};
use std::collections::{BTreeMap, BTreeSet, HashMap, HashSet};

/// A user-written import declaration the unused-import lint reports on.
#[derive(Debug, Clone)]
pub(super) struct ReportableImport {
    pub(super) site: super::scope::ImportSite,
    pub(super) span: Span,
    /// The module binding the diagnostic names (`json` for `import std.encoding.json`).
    pub(super) name: String,
    pub(super) source_module: Option<String>,
}

/// A lexical import binding is owned by one source file, even when several
/// files are assembled into the same directory module.
pub type ImportBindingKey = (Option<String>, u32, String);

use std::path::PathBuf;

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum ExecutionContextReader {
    ActorId,
    Supervisor,
    TraceSpan,
}

impl ExecutionContextReader {
    #[must_use]
    pub fn from_surface_name(name: &str) -> Option<Self> {
        match name {
            "@actor_id" => Some(Self::ActorId),
            "@supervisor" => Some(Self::Supervisor),
            "@trace_span" => Some(Self::TraceSpan),
            _ => None,
        }
    }

    #[must_use]
    pub fn surface_name(self) -> &'static str {
        match self {
            Self::ActorId => "@actor_id",
            Self::Supervisor => "@supervisor",
            Self::TraceSpan => "@trace_span",
        }
    }

    #[must_use]
    pub fn ty(self) -> Ty {
        match self {
            Self::ActorId | Self::TraceSpan => Ty::U64,
            Self::Supervisor => Ty::Pointer {
                is_mutable: true,
                pointee: Box::new(Ty::Unit),
            },
        }
    }
}

/// One key a `spawn` accepts: a state field or an `init` or supervisor
/// parameter.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) struct SpawnKey {
    pub(super) name: Symbol,
    /// False for a defaulted field or parameter, which a spawn may omit.
    pub(super) required: bool,
}

/// One checker-derived lifecycle for a qualified closeable opaque nominal.
///
/// The fact is derived exclusively by joining generated producer contracts to
/// exact source extern declarations and their consuming release declaration.
/// Downstream stages may consume it; they must not rebuild it from names.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct OpaqueResourceLifecycleCandidate {
    /// Canonical identity of the opaque nominal declaration.
    pub resource_declaration: crate::DefId,
    pub resource_type: String,
    pub owner_module: String,
    /// Canonical identity of the inherent consuming `close` declaration.
    pub close_declaration: crate::DefId,
    /// Canonical identity of the source extern release declaration.
    pub release_declaration: crate::DefId,
    pub release_symbol: String,
    /// Exact source/contract parameter position consumed by the release.
    /// HIR validates receiver forwarding from this fact rather than searching
    /// a signature by nominal spelling.
    pub release_param_index: usize,
    pub discharge_depth: crate::ffi_contracts::ReleaseDischargeDepth,
    pub result_ownership: crate::ffi_contracts::ExternResultOwnership,
    pub result_retention: crate::ffi_contracts::ExternResultRetention,
    pub producer_symbols: BTreeSet<String>,
    /// Canonical source declarations whose contracts produce this resource.
    pub producer_declarations: BTreeSet<crate::DefId>,
    /// Source modules that declare compatible producer externs.
    ///
    /// This is provenance only: membership never authorizes a release
    /// declaration, which remains pinned to `owner_module`.
    pub producer_modules: BTreeSet<String>,
}

/// Why an otherwise provenance-matched producer failed lifecycle admission.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum OpaqueResourceLifecycleConflictKind {
    ProducerResultMismatch {
        actual: String,
    },
    ReleaseDeclarationMissing,
    CloseDeclarationMissing,
    ReleaseSignatureMismatch {
        detail: String,
    },
    MultipleProducerLifecycle {
        established: String,
        conflicting: String,
    },
}

/// Structured conflict retained for source diagnostics.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct OpaqueResourceLifecycleConflict {
    pub resource_type: String,
    pub producer_symbol: String,
    pub release_symbol: String,
    pub kind: OpaqueResourceLifecycleConflictKind,
}

/// Checker-authoritative candidate graph for closeable opaque lifecycles.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct OpaqueResourceCandidateGraph {
    pub candidates: BTreeMap<crate::DefId, OpaqueResourceLifecycleCandidate>,
    pub conflicts: Vec<OpaqueResourceLifecycleConflict>,
}

#[derive(Debug, Clone)]
pub(super) struct SourceExternDeclaration {
    pub(super) plain_c: bool,
    pub(super) declaration: crate::DefId,
    pub(super) symbol: String,
    /// Declarative endpoint template, when `symbol` has no call-independent
    /// expansion. Candidate derivation matches this only against the closed
    /// set of canonical ABI tokens; call authorization still requires the
    /// exact resolved expansion.
    pub(super) symbol_template: Option<crate::extern_symbol::ExternSymbolTemplate>,
    pub(super) declaring_module: Option<String>,
    /// File-local lexical scope that supplied this declaration's imports.
    pub(super) declaring_file: u32,
    /// Exact direct module-graph targets imported by the declaring module.
    ///
    /// These are resolved graph identities, not source spellings. They allow
    /// result provenance to cross one acyclic import edge without treating a
    /// qualified lookalike or transitive dependency as authority.
    pub(super) direct_import_modules: BTreeSet<String>,
}

/// Resource parameter and optional hook, before signature resolution.
pub(super) type BlockingOnArgs = Result<(String, Option<String>), &'static str>;

/// Answers a trait selection snapshot keeps. Only answers that no enclosing
/// proof's provisional result decided are kept.
#[derive(Debug, Clone, Default)]
pub(super) struct TraitMethodSelections {
    /// By declaring trait, method, receiver and trait arguments.
    pub(super) methods: HashMap<
        (crate::DefId, crate::DefId, ResolvedTy, Vec<ResolvedTy>),
        Option<crate::type_facts::SelectedTraitMethod>,
    >,
}

/// Whether a settled type satisfies a bound, and whether the answer
/// outlives the root proof that found it.
#[derive(Debug, Clone)]
pub(super) struct ConformanceAnswer {
    pub(super) holds: bool,
    /// Kept by a selection snapshot across its queries; otherwise dropped
    /// when the next root proof starts.
    pub(super) lasting: bool,
    /// What the proof took for granted, owed again by each use of the answer.
    pub(super) assumed: Vec<AssumedFact>,
}

/// A fact about a type that names parameters, which a proof relies on and
/// only an instance can decide.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(super) enum AssumedFact {
    /// The type has a copy operation.
    Clone(Ty),
    /// The type's own impl of `supertrait`, which `declaring` lists, applies.
    Supertrait {
        declaring: crate::DefId,
        supertrait: super::TraitRef,
        ty: Ty,
    },
}

/// A pool function awaiting signature validation, which
/// runs once every declared type has its class facts.
#[derive(Debug, Clone)]
pub(super) struct PendingOffload {
    pub(super) blocking_on: Option<BlockingOnArgs>,
    pub(super) declaration: crate::DefId,
    pub(super) span: Span,
    pub(super) source_module: Option<String>,
    pub(super) variadic: bool,
    pub(super) consumes: bool,
}

/// One `#[extern_symbol]` method's declared C-boundary signature.
#[derive(Debug, Clone, PartialEq)]
pub struct ExternMethodSignature {
    /// The linker endpoint the attribute names.
    pub endpoint: String,
    pub params: Vec<crate::CallableParameter<Ty>>,
    pub result: Ty,
    /// Dotted module path the declaration came from, when it has one.
    pub declaring_module: Option<String>,
}

/// Exact source declaration and linker endpoint selected for one open-set
/// `#[extern_symbol]` method call.
///
/// The endpoint is for ABI/contract lookup; the signature key is independently
/// retained for positional/named formal ownership modes. Keeping both prevents
/// an expanded symbol from being (incorrectly) used as a source declaration
/// lookup key.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ExternMethodCallIdentity {
    pub endpoint: String,
    pub signature_key: String,
    pub declaring_module: Option<String>,
    /// True only when the declaration came from compiler-embedded stdlib
    /// source. Non-resource owned results require this origin proof; opaque
    /// resource methods use the stricter qualified lifecycle graph instead.
    pub trusted_compiled_stdlib: bool,
}

/// Integer process-exit representation selected for a source entry function.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum EntryIntegerType {
    I8,
    I16,
    I32,
    I64,
    U8,
    U16,
    U32,
    U64,
    Isize,
    Usize,
}

impl EntryIntegerType {
    pub(super) fn from_ty(ty: &Ty) -> Option<Self> {
        match ty {
            Ty::I8 => Some(Self::I8),
            Ty::I16 => Some(Self::I16),
            Ty::I32 => Some(Self::I32),
            Ty::I64 => Some(Self::I64),
            Ty::U8 => Some(Self::U8),
            Ty::U16 => Some(Self::U16),
            Ty::U32 => Some(Self::U32),
            Ty::U64 => Some(Self::U64),
            Ty::Isize => Some(Self::Isize),
            Ty::Usize => Some(Self::Usize),
            _ => None,
        }
    }
}

/// `Display::fmt` realization selected for a `Result` entry error.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum EntryDisplayTarget {
    /// A concrete implementation resolved from the error type.
    Declared {
        declaration: crate::DefId,
        instance: EntryCallableInstance,
    },
    /// The error type is erased to a trait object, so the entry renders it
    /// through the vtable slot the coercion site published. The receiver is
    /// borrowed: `Display::fmt` declares a by-value named receiver, which is
    /// a read at the semantic call boundary.
    DynSlot { slot: u32, method: crate::DefId },
}

/// Complete callable realization selected for an entry-boundary dependency.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum EntryCallableInstance {
    Declared,
    Generic { type_args: Vec<ResolvedTy> },
}

/// Closed process-exit action selected by the checker.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum EntryExitAction {
    Unit,
    Integer(EntryIntegerType),
    Result {
        result_ty: ResolvedTy,
        error_ty: ResolvedTy,
        display: EntryDisplayTarget,
    },
}

/// A checked, argument-free receiver call made implicitly by a `for` loop.
/// Its identity is independent of source method-call spans.
#[derive(Debug, Clone)]
pub struct CheckedForMethod {
    pub target: crate::check::dispatch::CallTarget,
    pub receiver_parameter: Option<crate::ParamHead>,
    pub trait_args: Vec<Ty>,
    /// The selected direct impl's arguments in declaration order.
    pub impl_args: Vec<Ty>,
    pub requires_mutable_receiver: bool,
    pub consumes_receiver: bool,
    pub receiver_update: ReceiverUpdate,
    pub return_type: Ty,
}

/// The item type and iteration strategy selected for a source loop node.
#[derive(Debug, Clone)]
pub struct CheckedForLoop {
    pub item_type: Ty,
    pub kind: CheckedForLoopKind,
}

#[derive(Debug, Clone)]
pub enum CheckedForLoopKind {
    Range,
    Sequence {
        length: crate::RuntimeCallFamily,
        borrowed: bool,
        /// The loop borrows the receiver of a direct `Vec.iter()` call.
        iter_receiver: bool,
    },
    Stream,
    Generator,
    Iterator(Box<CheckedIteratorLoop>),
    Diverges,
}

impl CheckedForLoopKind {
    pub(super) fn sequence(
        item: Ty,
        length: crate::RuntimeCallFamily,
        borrowed: bool,
    ) -> (Ty, Self) {
        (
            item,
            Self::Sequence {
                length,
                borrowed,
                iter_receiver: false,
            },
        )
    }
}

/// The ordinary trait calls a checked iterable requires.
#[derive(Debug, Clone)]
pub struct CheckedIteratorLoop {
    pub into_iter: Option<CheckedForMethod>,
    pub next: CheckedForMethod,
    pub cursor_type: Ty,
}

/// Typed process-entry exit plan keyed by the selected source declaration.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct EntryExitPlan {
    pub entry: crate::DefId,
    pub action: EntryExitAction,
}

/// Checked arguments supplied by the test dispatcher, before exit conversion.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TestEntryPlan {
    pub benchmark: bool,
    pub entry: crate::DefId,
    pub action: EntryExitAction,
    pub arguments: Vec<ResolvedTy>,
}

/// Source-selected constructor for the shared Result return representation.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ResultReturnKind {
    Success,
    Error,
}

/// How an error crosses one failure edge (`?` or `return error`), chosen by
/// the checker in rule order: the same type passes through, a
/// trait object target erases, a declared `impl From<E> for F` converts, an
/// enum with exactly one variant carrying `E` alone wraps it, and a binder
/// bounded `F: From<E>` converts through its bound.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ErrorConversion {
    Same,
    Erase(Box<DynCoercion>),
    /// Call the selected `From.from` impl method on the error payload.
    From {
        method: crate::DefId,
    },
    /// Call `From.from` on the error payload with the binder `F` of a bound
    /// `F: From<E>` as `Self`; each instantiation of `F` supplies the impl.
    Binder(BinderTraitCall),
    /// Construct the target enum's one variant whose sole payload is the
    /// error, by declaration index.
    Variant {
        index: u32,
    },
}

/// A static call a generic binder's bound selects, with the binder as
/// `Self`: `T.make(n)` under `T: Make`, or the `F.from(e)` a failure edge
/// makes under `F: From<E>`. Each monomorphization calls the impl its
/// instantiation of the binder provides.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct BinderTraitCall {
    /// `CallTarget::StaticTraitMethod` naming the declaring trait and method.
    pub target: crate::check::dispatch::CallTarget,
    /// The binder that is `Self` at the call.
    pub self_param: crate::ParamHead,
    /// The declaring trait's arguments at the call (`Low` in
    /// `F: From<Low>`), which select among a type's impls of a generic
    /// trait. Empty when the trait takes none or the method comes from a
    /// supertrait the bound does not spell.
    pub trait_args: Vec<Ty>,
}

/// One declared `impl From<Source> for Target`.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct FromImpl {
    pub target: Ty,
    pub source: Ty,
    /// The impl's own type parameters, in the order its method takes them.
    pub params: Vec<crate::ParamHead>,
    pub method: crate::DefId,
}

/// Checked source for one select arm, stored in source-arm order.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum CheckedSelectSource {
    /// Preparation borrows this handle; only its winning edge consumes it.
    TaskAwait {
        operand: SpanKey,
    },
    ActorAsk {
        call: SpanKey,
    },
    Call {
        call: SpanKey,
    },
    /// Observe the connection and invoke its checked method only on a win.
    ConnectionReceive {
        call: SpanKey,
    },
    StreamReceive {
        call: SpanKey,
    },
}

/// What the later arguments of a call do with a place that the call takes.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum LaterArguments {
    Ignore,
    Read,
    /// They store a new value, so the call keeps the one it was given.
    Replace,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum PreparedAccess {
    /// An affine argument whose owner must survive later arguments.
    Argument,
    /// A place the call takes. When a later argument reads it, the call
    /// evaluates the place after its other arguments. `closure` is the capture
    /// boundary around the call: a closure in an argument keeps what it reads.
    Moved {
        later: LaterArguments,
        closure: Option<usize>,
    },
    Task,
    Shared,
    Exclusive,
}

/// A place borrowed while evaluating later arguments or selection sources.
#[derive(Debug, Clone)]
pub(super) struct PreparedInput {
    pub binding: TypeBindingId,
    pub path: Vec<String>,
    pub span: Span,
    pub access: PreparedAccess,
}

/// How one `for` loop binds each `Vec<T>` element.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum VecIterationMode {
    /// Each iteration owns an independent copy of the element.
    Clone,
    /// Each iteration reads a loan of the slot the vector still owns.
    Borrow,
}

/// Result of type-checking a program.
#[derive(Debug, Clone, Default)]
pub struct TypeCheckOutput {
    /// Language pointer width (`isize`/`usize`) used for this program's type
    /// checking and constant evaluation.
    pub pointer_width: crate::PointerWidth,
    /// Explicit C entry points and declared value layouts in this compilation.
    pub c_abi: crate::c_abi::SourceCAbi,
    /// File discriminators for the exact normalized graph admitted by this check.
    /// Every span-key producer and checked consumer shares this allocation.
    pub file_span_indices: std::sync::Arc<hew_parser::module::FileSpanIndices>,
    /// Embedded declarations available to lowering without another parse.
    pub embedded_prelude: std::sync::Arc<super::EmbeddedPrelude>,
    /// Full canonical builtin source selected for this compilation. Registration,
    /// effect checking and HIR must share its exact declaration occurrences.
    /// Present after program preparation; absent only in unprepared fixtures.
    pub selected_builtin_items: Option<std::sync::Arc<Vec<Spanned<hew_parser::ast::Item>>>>,
    /// Module-graph modules whose resolved source is the canonical std below
    /// the std roots this compilation was given. Lowering consumes this
    /// instead of judging source provenance itself.
    pub canonical_std_modules: HashSet<hew_parser::module::ModulePath>,
    pub input_references: HashMap<SpanKey, crate::compile_time::InputReference>,
    pub inputs: Vec<crate::compile_time::CompilationInput>,
    pub compile_time_values: HashMap<SpanKey, crate::compile_time::ConstantValue>,
    /// Evaluated module constants, keyed by declaration `DefId` and evaluated
    /// once by the checker in dependency order with sealed types.
    pub typed_constants: HashMap<crate::DefId, crate::compile_time::TypedConstant>,
    pub metadata_keys: HashMap<crate::DefId, crate::actor_delivery::MetaKey>,
    /// Ordinary checked program produced by machine normalization, when present.
    pub normalized_program: Option<std::sync::Arc<super::machine_normalize::NormalizedProgram>>,
    pub select_sources: HashMap<SpanKey, Vec<CheckedSelectSource>>,
    pub task_scope_results: HashSet<SpanKey>,
    pub task_result_lifetimes: HashSet<SpanKey>,
    /// Checked local recovery semantics; HIR must consume this fact.
    pub recovery_kinds: HashMap<SpanKey, RecoveryKind>,
    /// The parameter slot of each source argument, for every call whose
    /// named arguments bind in an order other than the one written. A call
    /// absent here binds its arguments to parameters in source order.
    pub call_argument_slots: HashMap<SpanKey, Vec<usize>>,
    /// Calls whose final bound slot is an operation option.
    pub io_timeouts: HashSet<SpanKey>,
    pub call_default_arguments: HashMap<SpanKey, Vec<CheckedDefaultArgument>>,
    /// Where each key of a checked `spawn` or supervisor child takes its
    /// value, keyed by the spawn expression or child declaration. One slot
    /// per key the target accepts, in declaration order: an actor's state
    /// fields that `init` does not initialize, then its `init` parameters; a
    /// supervisor's header parameters.
    pub spawn_argument_slots: HashMap<SpanKey, Vec<SpawnSlot>>,
    /// Wiring arguments appended to written init values, in checked argument order.
    pub supervisor_wiring: HashMap<SpanKey, Vec<(String, usize)>>,
    /// Dependency-first declaration indices, with declaration-order ties.
    pub supervisor_startup_order: HashMap<SpanKey, Vec<usize>>,
    /// Constant restart limits, including the default, keyed by declaration.
    pub supervisor_restart_budgets: HashMap<crate::DefId, SupervisorRestartBudget>,
    pub expr_types: HashMap<SpanKey, Ty>,
    /// Final checked types of authored lexical bindings, including unused
    /// declarations and destructured components. Keys are the same identities
    /// carried by `Resolution::Local`; readers never infer a declaration's
    /// type from whichever use happens to be available.
    pub resolved_binding_types: HashMap<TypeBindingId, ResolvedTy>,
    /// Interpolation operands checked for `Display` rendering. The value
    /// preserves alias identity for HIR dispatch, and the sites carry implicit
    /// trait-slot demand into callable planning.
    pub interpolation_display_types: HashMap<SpanKey, Ty>,
    /// Compared operands of an `assert` whose type has no structural
    /// rendering; the failure report names the type instead of the value.
    pub unrendered_assertion_operands: HashSet<SpanKey>,
    /// Each `stop: none` the checker read as no limit, keyed by the word's
    /// span; elsewhere `none` names the value that bounds the stop.
    pub unbounded_stops: HashSet<SpanKey>,
    /// `==`/`!=`/`<`/`<=`/`>`/`>=` binary expressions whose operand type has
    /// a user-provided `impl` overriding the derived comparison. See
    /// [`UserComparisonDispatch`].
    pub user_comparison_dispatch: HashMap<SpanKey, UserComparisonDispatch>,
    /// Arithmetic calls keyed by prefix, unary expression or assignment span.
    pub arithmetic_dispatch: HashMap<SpanKey, ArithmeticDispatch>,
    /// Explicit widening targets for numeric binary and index operands.
    pub numeric_operand_coercions: HashMap<SpanKey, Ty>,
    /// Declared C-boundary signatures for `#[extern_symbol]` methods, keyed by
    /// the source declaration identity a `CallTarget::Extern` carries.
    ///
    /// An `#[extern_symbol]` method declares its boundary signature with its
    /// own Hew parameters and return type, exactly as an `extern` block
    /// declares one. Publishing it here keeps that single authority: no later
    /// stage re-derives a signature per endpoint spelling.
    pub extern_method_signatures: HashMap<(crate::DefId, String), ExternMethodSignature>,
    /// Spans of `self.field` projections the checker resolved to the enclosing
    /// actor's own state field.
    ///
    /// An actor's state fields are ordinary bindings under their bare names for
    /// the whole body; `self.count` is that same binding spelled through the
    /// receiver. Deciding which spelling a projection is happens once, here,
    /// while the actor's fields and the enclosing scope are both in hand. Every
    /// lowerer reads this set rather than re-deriving the answer from a mirror
    /// of the field names, so the two spellings cannot drift apart in one
    /// backend and not another.
    pub actor_self_state_fields: HashSet<SpanKey>,
    /// Arguments and receivers that a call takes but a later argument of the
    /// same call reads. The call evaluates them after its other arguments.
    pub moves_after_arguments: HashSet<SpanKey>,
    /// Type-annotation spans of actor state fields that `init` initializes.
    /// Their storage is uninitialized until init's first store.
    pub actor_deferred_field_decls: HashSet<SpanKey>,
    /// Assignment target spans that initialize a local or actor state seat.
    pub first_stores: HashSet<SpanKey>,
    /// Iteration strategy keyed by the complete `Stmt::For` span.
    pub for_loop_plans: HashMap<SpanKey, CheckedForLoop>,
    /// Spans of `xs[i]` reads over a `Vec<T>` whose element has no clone, so
    /// the read is a loan of the slot the vector still owns.
    pub borrowed_element_index_reads: HashSet<SpanKey>,
    /// Spans of `get` calls whose element has no semantic clone, so `Some`
    /// carries a loan of the slot the collection still owns.
    pub borrowed_element_option_reads: HashSet<SpanKey>,
    /// The **typed** checker→HIR handoff side-table.
    ///
    /// Carries the post-substitution, post-literal-defaulting [`ResolvedTy`]
    /// for every accepted expression span whose type is *concrete*. The value
    /// type `ResolvedTy` makes the four checker-internal states (`Ty::Var`,
    /// `Ty::Error`, unmaterialized `Ty::IntLiteral`/`Ty::FloatLiteral`)
    /// unrepresentable by construction, so an entry here is provably clean.
    ///
    /// **Totality contract:** populated at the `check_program` boundary by
    /// running [`ResolvedTy::from_ty`] over every surviving `expr_types` entry
    /// (after `validate_checker_output_contract` has pruned/diagnosed leaked
    /// inference and error types). The map is therefore *total over concrete
    /// accepted spans*. The only spans legitimately absent are pre-monomorphi-
    /// zation generic bodies whose type is a *covered* inference var (a type
    /// parameter `validate_expr_output_contract` retained because its
    /// unresolved vars are a subset of the tracked holes); monomorphization
    /// resolves those later. There is no "no entry → guess" third state for a
    /// concrete accepted expression.
    ///
    /// HIR lowering reads this map as its primary expression-type source; the
    /// `Ty`-typed `expr_types` map remains only for analysis and LSP readers.
    pub resolved_expr_types: HashMap<SpanKey, ResolvedTy>,
    /// Expressions whose flow-refined producer set crosses a declared
    /// Generator view, for example a factory return or a projected field.
    /// Lowering must retain the declared ABI of those slots.
    pub generator_views: HashSet<SpanKey>,
    /// Resolved source annotations, keyed by their defining file and span.
    pub declaration_type_parameters:
        HashMap<crate::DefId, (crate::ModuleId, Vec<Span>, Vec<crate::ParamHead>)>,
    pub associated_type_schemas: super::AssociatedTypeSchemas,
    pub resolved_annotation_types: HashMap<SpanKey, ResolvedTy>,
    /// The one authority for a substituted type's ownership and capability
    /// facts, keyed structurally by
    /// [`TypeInstanceKey`].
    ///
    /// SIR rules 5 and 6, `TargetLayout`, glue emission and collection
    /// descriptors read this table; nothing downstream re-derives a class, a
    /// clone kind or a send verdict from a type's spelling.
    ///
    /// Populated from every concrete accepted expression type, closed under the
    /// type's own components so an element's row exists whenever its
    /// collection's does. A type §1.1 refuses gets **no row**: absence is a
    /// refusal the consumer fails closed on, never a licence to guess.
    pub type_facts: BTreeMap<TypeInstanceKey, TypeFacts>,
    /// Declaration context used by the shared concrete type-fact service.
    ///
    /// This is retained separately from the row projection because SIR may
    /// synthesize a concrete structural instance that no source expression
    /// spelled. It never carries an alternate `Send`, `Hash`, or `Eq` verdict.
    pub type_fact_context: TypeFactContext,
    /// RHS spans of accepted `lhs is TypeName` type patterns.
    ///
    /// The parser still represents the RHS as an identifier expression; this
    /// checker-owned table tells downstream tooling/lowering not to resolve that
    /// identifier through the value namespace.
    pub is_type_patterns: HashMap<SpanKey, Ty>,
    pub method_call_receiver_kinds: HashMap<SpanKey, MethodCallReceiverKind>,
    /// Affine `close` calls that discharge the receiver's release obligation
    /// without making its closed handle bits unreadable.
    pub method_call_discharges_receiver: HashSet<SpanKey>,
    /// Calls written `Trait.method(value, ...)`, whose first argument is the
    /// receiver of the method call every other table records.
    pub trait_qualified_calls: HashSet<SpanKey>,
    /// Checker-owned `#[resource]` close authority: maps each validated
    /// `#[resource]` nominal to its exact inherent `fn close(consume self)`
    /// declaration. Downstream stages read this by identity instead of
    /// scanning for `"close"`.
    pub resource_close: HashMap<crate::NominalId, crate::DefId>,
    /// Checker-owned `#[linear]` abandonment authority: maps each validated
    /// user `#[linear]` nominal to its one inherent `#[on(abandon)]` method.
    /// HIR admits it as the release lifecycle that runs on every implicit
    /// release; normal exits still need an explicit consuming call.
    pub linear_abandon: HashMap<crate::NominalId, crate::DefId>,
    /// Qualified closeable opaque lifecycles derived from the single generated
    /// FFI ownership contract and exact source extern provenance.
    pub opaque_resource_candidates: OpaqueResourceCandidateGraph,
    /// Checker-owned lowering metadata keyed by the lowering site's source span.
    ///
    /// Populated for erased runtime types whose lowering must not guess from
    /// codegen argument types. Missing entry means the checker could not produce a
    /// concrete lowering fact and downstream codegen must fail closed.
    pub lowering_facts: HashMap<SpanKey, LoweringFact>,
    /// Checker-owned actor receive-handler state guard policy keyed by the
    /// receive declaration span.
    ///
    /// Every receive handler is `Exclusive` in v0.5. The table is still
    /// checker-owned so HIR/MIR/codegen consume a produced fact instead of
    /// rediscovering actor-state safety from syntax downstream.
    pub actor_handler_state_guards: HashMap<SpanKey, ActorStateGuard>,
    /// Checker-owned method-call lowering decisions keyed by the method call span.
    ///
    /// Populated during type checking for both receiver-based runtime rewrites
    /// and module-qualified stdlib direct-call rewrites so serialization can
    /// consume a single authoritative contract instead of re-resolving C
    /// symbols from receiver types or the module registry.
    pub method_call_rewrites: HashMap<SpanKey, MethodCallRewrite>,
    /// Checker-owned width-conversion method lowering decisions keyed by
    /// method-call span.
    ///
    /// Populated for accepted `.wrapping_as_<W>()` and `.saturating_as_<W>()`
    /// calls. HIR consumes this to emit `HirExprKind::NumericCast` (wrapping)
    /// or `HirExprKind::SaturatingWidthCast` (saturating) without re-matching
    /// method-name strings downstream.
    pub width_cast_lowerings: HashMap<SpanKey, WidthCastLowering>,
    /// Checker-owned exact numeric conversion lowering decisions keyed by
    /// method-call span.
    ///
    /// Populated for accepted `.try_to_<W>()` calls. HIR consumes this to emit
    /// a dedicated fallible cast node without re-matching method names or
    /// reclassifying numeric source/target pairs.
    pub try_width_cast_lowerings: HashMap<SpanKey, TryWidthCastLowering>,
    /// Checker-owned actor mailbox dispatch decisions keyed by the method call span.
    ///
    /// Populated only when a method call resolves to an actor `receive fn`.
    /// HIR lowering consumes this side table before the generic method-call
    /// rewrite bridge and never reclassifies the receiver type downstream.
    pub actor_method_dispatch: HashMap<SpanKey, ActorMethodKind>,
    pub actor_delivery_calls: HashMap<SpanKey, crate::actor_delivery::ActorDeliveryCall>,
    /// Checker-owned machine method dispatch decisions keyed by the method call span.
    ///
    /// Populated for every accepted `.step()` / `.state_name()` call on a
    /// machine-typed receiver.  The checker consults it to treat such a call
    /// as already dispatched; HIR lowering does not read it.
    pub machine_method_dispatch: HashMap<SpanKey, MachineMethodKind>,
    /// Function tail expressions the checker Ok-wraps to satisfy an explicit
    /// `-> Result<Ok, Err>` return, keyed by the tail expression's span. A
    /// `Result`-returning function whose tail yields the `Ok` payload type
    /// (e.g. `fn f() -> Result<User, E> { db.find(id)? }`, where `db.find(id)?`
    /// is typed `User`) is coerced to `Ok(tail)` here so the body type-checks.
    /// The coercion is type-directed and strictly tail-only: it fires only at
    /// the function tail and the if/match arm tails that flow to it, and only
    /// when the tail type unifies with the `Ok` payload but NOT with the full
    /// `Result` (so a tail already typed `Result<Ok, Err>` is returned
    /// directly — no double-wrap). HIR lowering consumes this set to wrap the
    /// lowered tail in a synthetic `Ok(..)` variant constructor.
    pub tail_ok_coercions: HashSet<SpanKey>,
    /// `yield` expressions of a failing generator (`gen fn f() -> Y fails E`)
    /// whose value is the success payload: HIR yields it as `Ok(value)`.
    pub yield_ok_coercions: HashSet<SpanKey>,
    /// Function spans of the generators that fail through an edge. Each item
    /// is a `Result<Y, E>`; `return error` and a failing `?` yield the error as
    /// the last item and complete the generator.
    pub failing_generators: HashSet<SpanKey>,
    /// Explicit Result constructor selected at a `fails` return boundary.
    pub result_return_coercions: HashMap<SpanKey, ResultReturnKind>,
    /// Checker-resolved assignment target classification keyed by the target
    /// expression span. Missing entry means the checker rejected the target.
    pub assign_target_kinds: HashMap<SpanKey, AssignTargetKind>,
    /// Checker-resolved assignment target type-shape metadata keyed by the
    /// target expression span.  Populated alongside `assign_target_kinds` for
    /// every accepted assignment.  LLVM lowering consumes this fail-closed to
    /// determine signedness of compound-assignment arithmetic instead of
    /// re-deriving it from the AST.
    pub assign_target_shapes: HashMap<SpanKey, AssignTargetShape>,
    /// Storage protocols for checked indexed projections.
    pub indexed_place_operations: HashMap<SpanKey, WritableIndex>,
    pub errors: Vec<TypeError>,
    pub warnings: Vec<TypeError>,
    /// Canonical record names (unqualified, matching the codegen thunk naming
    /// convention) that appear as `clone` call sites in user code and are NOT
    /// already seeded via actor-state or owned-Vec paths.
    ///
    /// Populated by the checker when it accepts a `RecordCloneInplace` rewrite.
    /// Codegen consumes this via `IrPipeline::user_clone_record_seeds` to seed
    /// `emit_state_clone_drop_synthesis` so the
    /// `__hew_record_clone_inplace_<R>` body is emitted for records first
    /// cloned at user-code call sites.
    ///
    /// Duplicates are harmless (the seed collector deduplicates).
    pub user_clone_record_seeds: Vec<String>,
    pub type_defs: HashMap<crate::NominalId, TypeDef>,
    /// Fully expanded alias targets keyed by their source declaration.
    pub resolved_type_aliases: HashMap<crate::DefId, TypeAliasDef>,
    /// The compile's declaration table: the single module and declaration
    /// identity authority. Root, import, and alias routes converge before
    /// later stages look up an exact declaration occurrence; every `DefId` in
    /// this output indexes it.
    pub defs: std::sync::Arc<crate::DefTable>,
    /// The semantic scopes used to resolve this compilation's source names.
    pub scopes: std::sync::Arc<super::scope::Scopes>,
    /// Source file whose facts an editor view presents at span index zero.
    pub focused_file: Option<crate::ModuleId>,
    /// Original span index of the viewed file, used by import binding keys.
    pub focused_file_index: u32,
    /// Every path segment the checker resolved, keyed by the segment's span:
    /// the identity `Scope::resolve` answered. HIR and tooling read it rather
    /// than resolving a spelling again.
    pub resolutions: HashMap<SpanKey, super::scope::Resolution>,
    /// Exact import declarations used by lexical resolution, macro expansion
    /// or an implementation provider, including public impl surfaces.
    pub used_imports: HashSet<super::scope::ImportSite>,
    /// The field each shorthand initializer label (`Point { x }`) names, keyed
    /// by the label's token. That token is also the value expression, whose
    /// binding `resolutions` holds; tooling reads both for one occurrence.
    pub shorthand_field_labels: HashMap<SpanKey, (crate::NominalId, u32)>,
    /// The callable whose parameter each argument label (`area(side: 2)`)
    /// names, with the parameter's declared name, keyed by the label's token.
    pub argument_labels: HashMap<SpanKey, (crate::DefId, String)>,
    /// The authored declaration a compiler-generated machine variant stands
    /// for, in its declaring file: the `state`, compound or `events` entry
    /// whose name it carries. The variant's own occurrence is generated.
    pub authored_declarations: HashMap<crate::DefId, Span>,
    /// The compilation's hygiene contexts.
    pub contexts: super::scope::SyntaxContexts,
    /// The checker-selected process entry and its complete exit contract.
    pub entry_exit_plan: Option<EntryExitPlan>,
    /// Ordered checker-selected test entries and their complete exit contracts.
    pub test_entry_plans: Vec<TestEntryPlan>,
    /// The compile's single-owner extern contract table:
    /// one C symbol resolves under exactly one [`crate::extern_table::ExternContract`],
    /// minted at the first declaration; later declarations must agree and
    /// adopt the established contract. Also the `unsafe`-gating declaration
    /// index (replaces the former `unsafe_functions` side registry).
    pub extern_contracts: crate::extern_table::ExternTable,
    /// Function signatures keyed by declaration identity.
    pub fn_sigs: HashMap<crate::DefId, FnSig>,
    /// Source-declared methods by receiver declaration and owner.
    pub dispatch: super::dispatch_table::DispatchTable,
    /// Checker-selected target for every ordinary direct or indirect call
    /// expression. HIR carries this fact on `HirExprKind::Call` verbatim.
    pub suspension_effects: super::effects::SuspensionEffects,
    pub direct_call_targets: HashMap<SpanKey, crate::check::dispatch::CallTarget>,
    /// Execution selected for each source free-function declaration. This
    /// distinguishes ordinary bodies from compiler-owned documentation stubs
    /// even when the declaration is used as a value rather than called.
    pub source_function_targets: HashMap<crate::DefId, crate::check::dispatch::CallTarget>,
    /// Checked impl bodies keyed by their declaration. Each signature is
    /// finalized by the checker, and callees retain selected declaration IDs.
    /// Imported-body lowering consumes this fact instead of scanning names.
    pub imported_impl_body_facts: HashMap<crate::DefId, ImportedImplBodyFact>,
    /// Exact possible callees for an accepted indirect call. Unknown origins
    /// remain explicit even when other branches have known candidates.
    pub indirect_call_candidates: HashMap<SpanKey, IndirectCallCandidates>,
    /// Exact actual-to-formal callable flow at each checked direct call.
    pub callable_argument_flows: HashMap<SpanKey, Vec<CallableArgumentFlow>>,
    /// Positional actual values at generic static-trait and indirect callable
    /// dispatch sites, before the contextual target is selected.
    pub generic_trait_call_arguments: HashMap<SpanKey, Vec<CallableDispatchActual>>,
    /// Binder identities of each checked callable body, in parameter order.
    pub callable_formals: HashMap<super::effects::EffectBody, Vec<TypeBindingId>>,
    /// Exact field writes of an authored aggregate constructor.
    pub aggregate_field_candidates: HashMap<SpanKey, Vec<CallableFieldFlow>>,
    /// Entry and backedge origins for checker-bound loop inputs.
    pub loop_value_candidates: HashMap<(SpanKey, TypeBindingId), IndirectCallCandidates>,
    /// Symbolic return origins of checker-owned function bodies.
    pub callable_return_candidates: HashMap<super::effects::EffectBody, IndirectCallCandidates>,
    /// Mutable receiver origins at every checked return or failure edge.
    pub callable_receiver_outputs: HashMap<super::effects::EffectBody, IndirectCallCandidates>,
    /// Canonical trait and trait-method declaration identities, keyed by the
    /// owner-qualified canonical path `Trait::method`. Impl methods publish
    /// their resolved pair separately through `ImplMethodProvenance`.
    pub trait_method_ids: HashMap<String, (crate::DefId, crate::DefId)>,
    /// Default bodies retain declaration identity and their checked source scope.
    pub trait_defaults: HashMap<crate::DefId, Vec<ResolvedTraitDefault>>,
    /// Exact inherent and trait-impl methods whose first receiver transfers
    /// into a terminal body.
    pub consuming_methods: HashSet<crate::DefId>,
    /// Root-scope value bindings declared by the program itself.
    ///
    /// Populated at the same checker registration sites that publish root
    /// functions, extern functions, and constants. HIR uses this authority to
    /// prevent a selected imported function from rewriting a same-named local
    /// value after the checker has resolved the local declaration.
    pub root_value_bindings: HashSet<String>,
    /// Struct type names whose fields directly or transitively contain opaque
    /// handle values. Used to enforce owned-handle accessor restrictions and
    /// to thread proven-safe field-drop metadata into codegen.
    pub handle_bearing_structs: HashSet<crate::NominalId>,
    /// Actor type names that participate in reference cycles.
    pub cycle_capable_actors: HashSet<String>,
    /// Module short names for user (non-stdlib) imports that have resolved items.
    pub user_modules: HashSet<String>,
    /// Inferred type arguments for generic function calls that lack explicit
    /// type annotations.  Keyed by the call expression's span.
    pub call_type_args: HashMap<SpanKey, Vec<Ty>>,
    /// Concrete invocation views selected when quantified values meet monomorphic types.
    pub callable_value_specializations: HashMap<SpanKey, Vec<ResolvedTy>>,
    /// Inferred or explicit type arguments for record / enum-struct-variant
    /// initializer sites on user-defined generic types.  Keyed by the
    /// initializer expression's span.
    ///
    /// Populated for every accepted `StructInit` against a user `TypeDef` whose
    /// `type_params` is non-empty.  Monomorphic record inits produce no entry.
    ///
    /// Entries are emitted unconditionally at the call site (args may still
    /// carry a `Ty::Var` when an outer annotation such as
    /// `let b: Box<int> = Box { value: 1 }` makes them concrete only after
    /// `check_struct_init` returns).  The fail-closed contract (no `Ty::Var`
    /// crosses into HIR) is *established*, not re-asserted, by
    /// `validate_record_init_type_args_output_contract` (`admissibility.rs`)
    /// at the output boundary, after `subst.resolve` and
    /// `materialize_literal_defaults` have settled.
    ///
    /// The downstream HIR monomorphization registry reads this map to build
    /// per-instantiation record layouts.  Until that consumer lands the
    /// side-table is dormant.
    pub record_init_type_args: HashMap<SpanKey, Vec<Ty>>,
    /// Diagnostic-only escape-analysis hints produced by the stack-hint walker.
    ///
    /// One entry per `let` / `var` binding whose right-hand side resolves to a
    /// known heap allocation class (`Vec`, `String`, `HashMap`, `HashSet`,
    /// `Rc`, closure environment). The CLI surfaces these behind `--show-stack-hints` as
    /// `info[HEW-PERF-001]` lines; missing or empty means the walker found no
    /// heap allocations to consider.
    ///
    /// Intentionally noisy: the walker emits a hint for every non-`Stack`
    /// allocation class without escape filtering, so hint accuracy is not a
    /// stable contract.
    pub stack_hints: Vec<StackHint>,
    /// Compile-time slot assignment for supervisor child accesses.
    ///
    /// Keyed by the `SpanKey` of the field-access expression (e.g. the span of
    /// `app.cache` in `app.cache.query(req)`). Populated during type-checking
    /// of field-access expressions whose object resolves to `S`'s own
    /// actor-handle type, where `S` is a known supervisor type.
    ///
    /// Slots identify declarations in source order, including empty sets.
    /// Missing entry means the checker could not resolve the child (e.g. unknown
    /// field); MIR lowering must fail closed on a missing entry.
    pub supervisor_child_slots: HashMap<SpanKey, ChildSlot>,
    /// Checked children operations, keyed by the method-call expression.
    pub children_sites: HashMap<SpanKey, ChildrenOp>,
    /// Per-call-site `T → dyn Trait` coercion metadata used by the MIR
    /// trait-object lowering and the LLVM vtable emitter.
    ///
    /// Keyed by the `SpanKey` of the argument expression coerced into a
    /// trait-object position. Each entry names the trait the coercion targets,
    /// the resolved concrete `Self` type at that site, and the per-impl
    /// method resolution that codegen will turn into vtable slots. Object
    /// safety is enforced at insertion time: traits with generic methods or
    /// `Self`-returning methods produce a [`TypeErrorKind::TraitNotObjectSafe`]
    /// diagnostic and no entry is inserted for that site.
    ///
    pub dyn_trait_coercions: HashMap<SpanKey, DynCoercion>,
    /// Every structural trait satisfaction the checker admitted.
    pub structural_witnesses: Vec<StructuralWitness>,
    /// The conversion chosen at each failure edge, keyed by the span of the
    /// `?` or `return error` expression.
    pub error_conversions: HashMap<SpanKey, ErrorConversion>,
    /// Per-method-call-site resolution for `obj.method()` where `obj` has
    /// resolved type `Ty::TraitObject`. Each entry pins the originating trait,
    /// the method name, and the 0-based layout slot.
    ///
    /// Populated alongside [`MethodCallReceiverKind::TraitObject`] at every
    /// accepted method-call on a trait-object receiver. Downstream HIR / MIR
    /// lowering consume this fail-closed: a method-call whose receiver typed
    /// as a trait object but whose span is absent from this map is a HIR
    /// diagnostic, not a runtime panic.
    pub dyn_trait_method_calls: HashMap<SpanKey, DynMethodCall>,
    /// The layout of every trait object a coercion or dispatch names, keyed
    /// by its canonical type: the one slot list.
    pub trait_object_layouts: std::collections::BTreeMap<ResolvedTy, super::TraitObjectLayout>,
    /// Checker-authoritative closure capture facts keyed by the closure literal span.
    ///
    /// The checker records the exact lexical binding for every captured name before
    /// HIR/MIR lowering. Downstream stages must consume this ledger rather than
    /// rediscovering capture legality from expression shape.
    pub closure_capture_facts: HashMap<SpanKey, Vec<ClosureCaptureFact>>,
    pub generator_capture_facts: HashMap<super::effects::EffectBody, Vec<ClosureCaptureFact>>,
    /// Checker-authoritative per-closure escape classification.
    ///
    /// The checker uses the rule to validate actor callbacks. Host admission
    /// reads the literal spans to identify closure bodies.
    pub closure_escape_facts: HashMap<SpanKey, ClosureEscapeFact>,
    /// Per-actor protocol descriptor — the stable name → `msg_id` mapping
    /// for every `receive fn`. Keyed by actor type name.
    ///
    /// Populated after handler signatures resolve. An actor whose handler
    /// names collide under the default `SipHash-1-3` → low-32-bits hash
    /// gets a `TypeErrorKind::ActorProtocolCollision` diagnostic and is
    /// **absent** from this map: HIR/MIR/codegen must treat a missing
    /// entry for an actor that declared `receive fn`s as fail-closed (the
    /// program does not compile when collisions are present, but the
    /// side-table itself also refuses to advertise a broken protocol).
    ///
    /// This is the canonical source of truth: there is no fallback
    /// `enumerate()` path. Downstream stages route `msg_id` derivation
    /// through this side-table — see `hew_mir::lower` where the actor
    /// layout is constructed.
    pub actor_protocol_descriptors: HashMap<String, crate::actor_protocol::ActorProtocolDescriptor>,
    /// Resolver-minted identities for every lambda actor, keyed by its site.
    /// HIR synthesizes one actor declaration per entry.
    pub lambda_actor_declarations:
        HashMap<crate::actor_protocol::LambdaActorSite, crate::actor_protocol::LambdaActorIdentity>,
    /// Intrinsic-declaration side-table: function name → intrinsic key.
    ///
    /// Populated for every `#[intrinsic("key")] pub fn name(...)` declaration
    /// seen during type-checking. HIR lowering consults this table when it
    /// encounters a function item: if the name is present here, the body stub
    /// is skipped and the function is treated as a compiler-intrinsic with the
    /// given key. HIR validates the key against the known intrinsic catalog and
    /// fails closed with `HirDiagnosticKind::UnknownIntrinsic` if the key is
    /// absent.
    ///
    /// Catalog `CompilerIntrinsic` rows without a Hew-side declaration are
    /// still migrating to `#[intrinsic]`; once all have, this table is the
    /// complete intrinsic registry and those catalog rows can go.
    pub intrinsic_declarations: HashMap<String, String>,
    /// Per-arm pattern resolution keyed by the arm's pattern span.
    ///
    /// Populated by the checker during `check_match_stmt` and `check_match_expr`
    /// for every arm whose top-level pattern is accepted.  HIR lowering must
    /// consult this table fail-closed: a match arm that is present in the AST
    /// but absent from this map means the checker accepted it without recording
    /// resolution context, which is a HIR diagnostic (analogous to
    /// `MethodCallNoRewrite`).
    ///
    /// Or-patterns publish one entry per leaf span; the enclosing or-node is not
    /// itself classified.
    ///
    /// WHEN-OBSOLETE: never; this table is the checker's authoritative
    /// output for match semantics downstream.
    pub pattern_resolutions: HashMap<SpanKey, ArmResolution>,
    /// Trait default bodies whose `where Self: ..` clause this impl's receiver
    /// does not satisfy. The method cannot be called on that receiver, so HIR
    /// lowers no body for it.
    pub unavailable_default_bodies: HashSet<crate::DefId>,
    /// Canonical declaration-order field plans for every accepted record-shaped
    /// pattern. Omitted fields under `..` are materialized as wildcard entries,
    /// so downstream consumers never need to distinguish rest syntax from `_`.
    pub pattern_plans: HashMap<SpanKey, PatternPlan>,
    pub variant_constructor_plans: HashMap<SpanKey, VariantConstructorPlan>,
    /// Compiler-recognized lang-item registry built from `#[lang_item("…")]`
    /// attributes on traits and trait methods during trait registration.
    /// HIR lowering consults this table to discover the trait/method names
    /// for f-string `Display` dispatch instead of hard-coding `"Display"` /
    /// `"fmt"` symbols. See [`crate::LangItemRegistry`].
    pub lang_items: crate::LangItemRegistry,
    /// Checker-authored method dispatch, keyed by call span. HIR and checker
    /// analyzes consume resolved targets and their lifecycle facts.
    pub resolved_calls: HashMap<SpanKey, crate::check::dispatch::ResolvedCall>,
    /// Checker-authoritative imported type identities for HIR lowering.
    ///
    /// Maps `(module, source spelling)` to the canonical qualified source
    /// identity. Named/glob imports use their bare binding; canonical lifecycle
    /// whole-module imports additionally publish the exact qualified spelling
    /// (`f.CrashNotification`).
    ///
    /// Example: `import hew::aliassrc::{ Payload as Tag }` in module `None`
    /// (root program) → `(None, "Tag") → "aliassrc.Payload"`.
    ///
    /// Keyed by importer so a binding introduced in one module cannot overwrite
    /// a same-named binding from another module.
    ///
    /// HIR `lower_type` consults this table in `resolve_named_type_ref` as a
    /// **fallback** for bare bindings (so a local `type U` still wins), while
    /// checker-proven qualified lifecycle spellings are consumed before HIR
    /// classifies them as ordinary user nominals.
    pub import_type_name_aliases: HashMap<ImportBindingKey, String>,
    /// Exact declaring owner for each lexical whole-module import binding.
    ///
    /// Unlike `import_type_name_aliases`, this table covers qualified source
    /// spellings such as `lmonobox.Box`: HIR must translate that lexical prefix
    /// to the checker's canonical owner (`hew.lmonobox.Box`) before a generic
    /// type argument can reach layout registration or unification.
    pub module_import_bindings: HashMap<ImportBindingKey, String>,
    /// Exact declaring owner for each bare constant binding an import published
    /// into a file's scope, keyed by that file.
    ///
    /// A named import (`import lib.{ LIB_K };`) binds `LIB_K` only in the file
    /// that wrote it, whichever file that is: a root program, a package module,
    /// or a file the root pulled in with `import "sub.hew";`. HIR resolves a
    /// bare constant reference through this table so it reads the same scope the
    /// checker admitted the reference under, rather than re-deriving import
    /// scope from the AST.
    pub published_bare_const_owners: HashMap<ImportBindingKey, BTreeSet<String>>,
    /// Exact declaring owner for each bare function binding an import published
    /// into a file's scope, keyed by that file.
    ///
    /// The companion of [`TypeCheckOutput::published_bare_const_owners`] for
    /// functions: HIR maps the owner to the module-qualified symbol it emitted
    /// the body under, so a bare call in a spliced file reaches the same
    /// declaration the checker resolved it to.
    pub import_fn_name_aliases: HashMap<ImportBindingKey, String>,
}

/// Checker-owned capture record for one binding referenced by a closure body.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ClosureCaptureFact {
    /// A method-only field input is always a snapshot, even in a move closure.
    pub(crate) implicit_actor_method: Option<crate::DefId>,
    /// Checker-local identity of the captured lexical binding.
    pub binding_id: TypeBindingId,
    pub value_candidates: IndirectCallCandidates,
    /// Surface name used at the capture site.
    pub name: String,
    /// Fully resolved captured type at checker-output time.
    pub ty: Ty,
    /// How construction acquires this environment field.
    pub acquisition: crate::ClosureCaptureAcquisition,
    /// Whether this private field is writable during invocation.
    pub access: crate::ClosureCaptureAccess,
    /// Whether invocation can consume an owner from this field.
    pub consumption: crate::ClosureCaptureConsumption,
    /// Where the body takes this field, when it does.
    pub taken: Option<crate::env::CaptureTakeSite>,
    /// Whether the captured type satisfies the actor/task boundary marker.
    pub is_send: bool,
    /// Whether the captured type satisfies the `Sync` marker. Populated by
    /// the same `TraitRegistry::is_sync` query that the rest of the checker uses.
    pub is_sync: bool,
    /// Source span of this use inside the closure body.
    pub use_span: Span,
    /// Definition span of the captured binding when user-authored.
    pub def_span: Option<Span>,
}

/// Escape classification for one closure literal.
///
/// Conservative by default: a closure is `Escapes` unless the classifier
/// can positively prove `NeverInvoked`, `Local` or `Forked`.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum ClosureEscapeKind {
    /// The introducing let binding has no use in its remaining lexical scope,
    /// including nested closure bodies. Its body cannot be invoked.
    NeverInvoked,
    /// All use-sites are direct calls within the closure's introducing
    /// lexical scope; the environment never outlives that scope.
    Local,
    /// The closure (or its introducing binding) is returned, stored,
    /// sent through a channel, passed to a higher-order callee whose
    /// escape attribute is not provable, or used in a shape the
    /// classifier cannot prove safe. Conservative default.
    Escapes,
    /// The closure is the body of (or referenced by) a `fork { ... }`
    /// child task inside an enclosing `scope { ... }` block.
    Forked,
}

/// Which inference rule fired to produce a [`ClosureEscapeKind`].
///
/// `NeverInvoked`, `Local` and `Forked` carry their positive rule;
/// `Escapes` carries the conservative-default rule that rejected
/// `Local`/`Forked`. The rule remains part of the checker-owned fact so
/// downstream consumers can inspect why the closure may escape.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum ClosureEscapeRule {
    /// The bound closure name is absent from every later expression in its
    /// introducing block and nested closure bodies.
    NoUsesInScope,
    /// Every use of the closure-bound name is a direct call `f(args)`.
    DirectCallOnly,
    /// The callee invokes this callback within the enclosing call.
    BoundedByCall { start: usize, end: usize },
    /// Closure literal sits directly inside a `fork { ... }` body, OR
    /// the closure-bound name is invoked inside such a body.
    InsideForkBlock,
    /// Closure (or its bound name) appears in a return statement / tail
    /// position of the enclosing function body.
    Returned,
    /// Closure (or its bound name) is passed as an argument to a call,
    /// method-call, struct-init, or other higher-order context whose
    /// escape attribute is not provable.
    PassedToHigherOrder,
    /// Closure value is the tail expression of a block, propagating out.
    EscapesViaBlockValue,
    /// Closure (or its bound name) is stored in a `let`/`var` whose
    /// binding outlives the closure's introducing scope (e.g. assigned
    /// to a field, sent through a channel, used by a sibling closure
    /// classified `Escapes`).
    StoredOrSent,
    /// The callback value is delivered as a message.
    Sent,
    /// Closure has no statically resolvable introducing `let f = ...`
    /// binding (anonymous literal in a non-fork position).
    NoStaticBinding,
}

/// Per-closure escape classification, keyed in
/// [`TypeCheckOutput::closure_escape_facts`] by the closure literal's span.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct ClosureEscapeFact {
    /// Conservative escape classification (see [`ClosureEscapeKind`]).
    pub kind: ClosureEscapeKind,
    /// Which classification rule produced `kind`.
    pub rule: ClosureEscapeRule,
}

/// One exact source of a value tracked through lexical bindings and calls.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum CallableCandidate {
    /// The current actor handle, tied to the body that established its identity.
    ActorSelf(super::effects::EffectBody),
    /// An authored callable declaration, including one in an imported module.
    Declaration(crate::DefId),
    /// A closure literal in the checked source module.
    Closure(SpanKey),
    GeneratorBlock(SpanKey),
    /// The lazy value constructed by a named generator declaration.
    Generator(crate::DefId),
    /// Exact constructor invocation; its checked expression type owns the
    /// concrete producer substitutions even after a mutable value is erased.
    GeneratorCall(SpanKey),
    Erasure {
        site: SpanKey,
        value: Box<IndirectCallCandidates>,
    },
    TaskProducer(SpanKey),
    TaskResult(Box<CallableCandidate>),
    Sequence(Vec<IndirectCallCandidates>),
    /// Any one element yielded by iteration, with the remaining projections
    /// applied separately to each possible element.
    SequenceItem(Box<Self>),
    Element {
        receiver: Box<CallableCandidate>,
        index: usize,
    },
    /// A checker-bound formal supplied by a caller at the selected call site.
    Formal(TypeBindingId),
    /// Value reaching a loop head from entry or a checked back edge.
    LoopInput {
        site: SpanKey,
        binding: TypeBindingId,
    },
    /// Intermediate value origin: an authored aggregate constructor.
    Aggregate(SpanKey),
    /// Receiver value handed back by a checked mutable method call.
    CallWriteback(SpanKey),
    /// Intermediate value origin: the result of a selected call.
    CallResult(SpanKey),
    /// Intermediate value origin: a checker-selected field of a receiver.
    Field {
        receiver: Box<Self>,
        owner: crate::NominalId,
        index: u32,
    },
    /// Conservative summary of any descendant reachable through projections,
    /// awaits, erasures, or sequences once candidate nesting reaches
    /// `MAX_PROJECTION_DEPTH`.
    AnyMember(Box<Self>),
}

/// One checker-selected field write in a record initializer.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct CallableFieldFlow {
    pub owner: crate::NominalId,
    pub index: u32,
    pub candidates: IndirectCallCandidates,
}

/// One checked actual-to-formal edge at a selected direct call.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct CallableArgumentFlow {
    pub callee: crate::DefId,
    pub formal: TypeBindingId,
    pub candidates: IndirectCallCandidates,
}

/// One authored actual at a generic static-trait call, indexed by the
/// selected concrete implementation's parameter slot.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct CallableDispatchActual {
    pub slot: usize,
    pub candidates: IndirectCallCandidates,
}

/// Exact checked facts needed to decide whether an imported impl body can be
/// lowered in another module. Source names do not participate in eligibility.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ImportedImplBodyFact {
    pub receiver: Option<crate::NominalId>,
    pub params: Vec<ResolvedTy>,
    pub return_type: ResolvedTy,
    /// Direct declaration calls selected inside this method body. A caller is
    /// skipped only when one of these exact identities cannot emit a body.
    pub callees: Vec<crate::DefId>,
}

#[derive(Debug, Clone)]
pub(super) enum PendingCallableTarget {
    Declaration(crate::DefId),
    Indirect(IndirectCallCandidates),
}

#[derive(Debug, Clone)]
pub(super) struct PendingCallableArguments {
    pub(super) callee: PendingCallableTarget,
    pub(super) receiver: Option<IndirectCallCandidates>,
    /// Complete actuals in parameter order, including omitted provider results.
    pub(super) arguments: Vec<IndirectCallCandidates>,
}

/// Possible indirect callees and whether an opaque source may also arrive.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct IndirectCallCandidates {
    pub known: Vec<CallableCandidate>,
    pub may_be_unknown: bool,
}

/// The deepest nesting depth a callable provenance records before widening to
/// [`CallableCandidate::AnyMember`].
const MAX_PROJECTION_DEPTH: usize = 32;

impl CallableCandidate {
    /// Bounded nesting depth across recursive provenance wrappers (`Field`,
    /// `Element`, `TaskResult`, `Erasure`, `Sequence`, `AnyMember`), stopping
    /// once `limit` is reached so deep trees stay O(1)-bounded.
    fn nesting_depth_capped(&self, limit: usize) -> usize {
        if limit == 0 {
            return 0;
        }
        match self {
            Self::AnyMember(_) => MAX_PROJECTION_DEPTH.min(limit),
            Self::Field { receiver, .. }
            | Self::Element { receiver, .. }
            | Self::SequenceItem(receiver)
            | Self::TaskResult(receiver) => 1 + receiver.nesting_depth_capped(limit - 1),
            Self::Erasure { value, .. } => 1 + value.max_nesting_depth_capped(limit - 1),
            Self::Sequence(items) => {
                let child_limit = limit - 1;
                let mut max_child = 0;
                for item in items {
                    max_child = max_child.max(item.max_nesting_depth_capped(child_limit));
                    if max_child >= child_limit {
                        break;
                    }
                }
                1 + max_child
            }
            Self::ActorSelf(_)
            | Self::Declaration(_)
            | Self::Closure(_)
            | Self::GeneratorBlock(_)
            | Self::Generator(_)
            | Self::GeneratorCall(_)
            | Self::TaskProducer(_)
            | Self::Formal(_)
            | Self::LoopInput { .. }
            | Self::Aggregate(_)
            | Self::CallWriteback(_)
            | Self::CallResult(_) => 0,
        }
    }

    /// Collapse recursive wrappers down to non-recursive leaf origins wrapped in
    /// [`Self::AnyMember`], preserving reachability through arbitrary members.
    fn widen_to_any_member(&self, out: &mut IndirectCallCandidates) {
        match self {
            Self::AnyMember(_) => out.push_unique(self.clone()),
            Self::Field { receiver, .. }
            | Self::Element { receiver, .. }
            | Self::SequenceItem(receiver)
            | Self::TaskResult(receiver) => receiver.widen_to_any_member(out),
            Self::Erasure { value, .. } => value.widen_into(out),
            Self::Sequence(items) => {
                for item in items {
                    item.widen_into(out);
                }
            }
            Self::ActorSelf(_)
            | Self::Declaration(_)
            | Self::Closure(_)
            | Self::GeneratorBlock(_)
            | Self::Generator(_)
            | Self::GeneratorCall(_)
            | Self::TaskProducer(_)
            | Self::Formal(_)
            | Self::LoopInput { .. }
            | Self::Aggregate(_)
            | Self::CallWriteback(_)
            | Self::CallResult(_) => {
                out.push_unique(Self::AnyMember(Box::new(self.clone())));
            }
        }
    }
}

impl IndirectCallCandidates {
    #[must_use]
    pub fn unknown() -> Self {
        Self {
            known: Vec::new(),
            may_be_unknown: true,
        }
    }

    pub(super) fn single(candidate: CallableCandidate) -> Self {
        Self {
            known: vec![candidate],
            may_be_unknown: false,
        }
    }

    fn push_unique(&mut self, candidate: CallableCandidate) {
        if !self.known.contains(&candidate) {
            self.known.push(candidate);
        }
    }

    fn max_nesting_depth_capped(&self, limit: usize) -> usize {
        let mut max_depth = 0;
        for candidate in &self.known {
            max_depth = max_depth.max(candidate.nesting_depth_capped(limit));
            if max_depth >= limit {
                break;
            }
        }
        max_depth
    }

    fn widen_into(&self, out: &mut Self) {
        out.may_be_unknown |= self.may_be_unknown;
        for candidate in &self.known {
            candidate.widen_to_any_member(out);
        }
    }

    fn widen_all(&self) -> Self {
        let mut widened = Self::unknown();
        self.widen_into(&mut widened);
        widened
    }

    pub(super) fn erased(self, site: SpanKey) -> Self {
        if self.max_nesting_depth_capped(MAX_PROJECTION_DEPTH) < MAX_PROJECTION_DEPTH {
            Self::single(CallableCandidate::Erasure {
                site,
                value: Box::new(self),
            })
        } else {
            self.widen_all()
        }
    }

    pub(super) fn sequence(values: Vec<Self>) -> Self {
        if values
            .iter()
            .any(|item| item.max_nesting_depth_capped(MAX_PROJECTION_DEPTH) >= MAX_PROJECTION_DEPTH)
        {
            let mut widened = Self::unknown();
            for item in values {
                item.widen_into(&mut widened);
            }
            widened
        } else {
            Self::single(CallableCandidate::Sequence(values))
        }
    }

    pub(super) fn sequence_item(&self) -> Self {
        self.project(|receiver| CallableCandidate::SequenceItem(Box::new(receiver)))
    }

    pub(super) fn task_results(self) -> Self {
        self.project(|candidate| CallableCandidate::TaskResult(Box::new(candidate)))
    }

    /// Select a checked record field or positional member from each possible source.
    pub(super) fn project_member(&self, owner: Option<crate::NominalId>, index: usize) -> Self {
        self.project(|receiver| match owner {
            Some(owner) => CallableCandidate::Field {
                receiver: Box::new(receiver),
                owner,
                index: u32::try_from(index).expect("checked field index"),
            },
            None => CallableCandidate::Element {
                receiver: Box::new(receiver),
                index,
            },
        })
    }

    /// Wrap each source in one more projection. A source already
    /// [`MAX_PROJECTION_DEPTH`] levels deep widens to [`CallableCandidate::AnyMember`]
    /// at its leaf origin with `may_be_unknown = true` so deep chains stay
    /// bounded while preserving conservative descendant escape tracking.
    pub(super) fn project(&self, wrap: impl Fn(CallableCandidate) -> CallableCandidate) -> Self {
        let mut projected = Self {
            known: Vec::new(),
            may_be_unknown: self.may_be_unknown,
        };
        for receiver in &self.known {
            if receiver.nesting_depth_capped(MAX_PROJECTION_DEPTH) < MAX_PROJECTION_DEPTH {
                projected.push_unique(wrap(receiver.clone()));
            } else {
                projected.may_be_unknown = true;
                receiver.widen_to_any_member(&mut projected);
            }
        }
        projected
    }

    pub(crate) fn join(&mut self, other: Self) {
        for candidate in other.known {
            self.push_unique(candidate);
        }
        self.may_be_unknown |= other.may_be_unknown;
    }
}

/// Checker-resolved `T → dyn Trait` erasure at one site.
///
/// The slot list is the target's layout
/// (`TypeCheckOutput::trait_object_layouts[target]`); each slot is filled by
/// the implementation a static call of the slot's method on `concrete_type`
/// reaches, so the erasure carries no table of its own.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct DynCoercion {
    /// The canonical trait-object type the value is erased into.
    pub target: ResolvedTy,
    /// Resolved concrete `Self` type at the coercion site.
    pub concrete_type: Ty,
}

/// An inherent method that satisfies a trait method structurally: with
/// `impl Widget { fn name(self) }` and no `impl Named for Widget`, `Widget`
/// fills `Named.name` with its own `name`. Static and `dyn` dispatch reach
/// the inherent declaration through this fact; a nominal impl of the trait
/// takes precedence.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct StructuralWitness {
    pub declaring_trait: crate::DefId,
    pub self_type: crate::ReceiverInstance,
    pub trait_args: Vec<ResolvedTy>,
    /// The trait method declaration.
    pub method: crate::DefId,
    /// The method declaration that fills it: an inherent method, or another
    /// trait's impl method with the same signature.
    pub inherent: crate::DefId,
}

/// Checker-resolved metadata for a method call on a `dyn Trait` receiver.
///
/// Populated by the checker at every accepted `obj.method(args)` where
/// `obj`'s resolved type is [`Ty::TraitObject`]. The MIR producer reads
/// this side-table to emit `Instr::CallTraitMethod` with a pre-computed
/// vtable slot; HIR lowering reads it to choose `HirExprKind::CallDynMethod`
/// over the `method_call_rewrites` direct-call path.
///
/// `slot` is the 0-based position in the trait object's layout; physical
/// MIR alone places it past the runtime table's prefix.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct DynMethodCall {
    /// Full checker-selected dispatch identity.  HIR carries this verbatim;
    /// it must not rebuild a declaration id from the diagnostic spellings
    /// below.
    pub target: crate::check::dispatch::CallTarget,
    /// Originating trait name (resolved from the receiver's `Ty::TraitObject`
    /// bound that defined the called method).
    pub trait_name: String,
    /// Trait method name as declared in the trait body.
    pub method_name: String,
    /// The 0-based slot: `TraitObjectLayout::slot_of` the target method.
    pub slot: u32,
    /// The slot's declared effect, read from the trait object's layout.
    pub effect: super::SlotEffect,
    /// Caller-side method signature after substituting trait type
    /// parameters and associated-type bindings from the receiver's
    /// `Ty::TraitObject` bound (e.g. `Self::Item -> int`). The receiver
    /// parameter has been filtered out — this is the calling-side shape
    /// MIR / codegen consume to derive the erased indirect-call type
    /// (drop `params[0]` (Self), prepend a single `ptr` data argument).
    /// Mirrors the shape stored on
    /// [`DynVtableEntry::signature`] for the corresponding `(trait,
    /// method)` slot at the coercion site.
    pub signature: FnSig,
}

pub use hew_parser::ast::ChildKind;

/// The declaration selected by a supervisor field or member start.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ChildSlot {
    pub kind: ChildKind,
    /// Index in the supervisor's declaration table.
    pub index: u32,
    /// Declared actor type of the child (e.g. `"CacheActor"`).
    pub child_ty: String,
    /// Binding name of the child as declared in the supervisor (e.g. `"cache"`
    /// for `child cache: CacheActor`). Authoritative source for diagnostics
    /// — distinguishes two children of the same supervisor that happen to
    /// share an actor type (e.g. `worker_a: Worker` + `worker_b: Worker`).
    pub child_name: String,
    /// Outer supervisor type name owning this slot (e.g. `"RootSupervisor"`).
    /// Authoritative — paired with `child_name` to identify the exact slot.
    pub supervisor: String,
}

/// An operation on a set or a sealed refusal.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ChildrenOp {
    Len,
    Retry,
}

/// A folded bound is stored directly. Each `None` requires the corresponding
/// checked expression to run at construction against the supervisor config.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct SupervisorRestartBudget {
    pub max_restarts: Option<i64>,
    pub window_ns: Option<i64>,
}

impl SupervisorRestartBudget {
    /// Default restart budget when a supervisor omits `intensity:`: `10 within 5s`.
    pub const DEFAULT: Self = Self {
        max_restarts: Some(10),
        window_ns: Some(5_000_000_000),
    };
}

/// One directed edge in the whole-program supervisor child graph, recorded
/// during `check_supervisor` and verified for cycles after all modules and root
/// supervisor declarations have been checked.
#[derive(Debug, Clone)]
pub(super) struct SupervisorChildEdge {
    pub(super) target: crate::DefId,
    pub(super) span: Span,
    pub(super) source_module: Option<String>,
}

/// A supervisor's child declarations, in source order.
#[derive(Debug, Clone)]
pub(super) struct SupervisorChild {
    pub(super) kind: ChildKind,
    pub(super) name: String,
    pub(super) ty: Ty,
    pub(super) wiring: Vec<(String, usize)>,
}

// ── Pattern-resolution side table ────────────────────────────────────────────

/// Checker-resolved classification of one match arm's top-level pattern.
///
/// Populated by the checker during `check_match_stmt` / `check_match_expr` for
/// every accepted non-or arm and every accepted or-pattern leaf.
///
/// This is the top-level kind only — sub-patterns (e.g. the inner pattern of
/// `Some(x)`) are not recorded separately; per-arm is the granularity HIR
/// match-arm lowering consumes.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum PatternKind {
    /// `_`
    Wildcard,
    /// A literal value (`1`, `"hello"`, `true`, …).
    Literal,
    /// A plain lowercase identifier that introduces a binding (e.g. `x`).
    Binding,
    /// An uppercase or path-qualified identifier or `Constructor(…)` form that
    /// resolves to a variant/constructor (e.g. `None`, `Some(x)`, `Err(e)`,
    /// `Shape::Circle { r }`).  Includes built-in `Option`/`Result` variants.
    VariantCtor,
    /// A struct-pattern with named fields that is NOT an enum struct-variant
    /// (i.e. the matched type is a plain struct/record, not an enum).
    StructPattern,
    /// A tuple pattern `(a, b, …)` including the empty-tuple unit pattern `()`.
    TuplePattern,
    /// Engine indices in match record field order, empty for a bare pattern.
    Regex { group_indices: Vec<u32> },
}

/// What a literal subpattern tests its slot for: one value, or an integer or
/// `char` range.
#[derive(Debug, Clone, PartialEq)]
pub enum LiteralTest {
    Equal(Literal),
    Range {
        start: Literal,
        end: Literal,
        inclusive: bool,
    },
}

impl LiteralTest {
    /// The test a literal or range subpattern makes, or `None` for any other
    /// pattern.
    #[must_use]
    pub fn of_pattern(pattern: &hew_parser::ast::Pattern) -> Option<Self> {
        match pattern {
            hew_parser::ast::Pattern::Literal(literal) => Some(Self::Equal(literal.clone())),
            hew_parser::ast::Pattern::Range {
                start,
                end,
                inclusive,
            } => Some(Self::Range {
                start: start.0.clone(),
                end: end.0.clone(),
                inclusive: *inclusive,
            }),
            _ => None,
        }
    }

    /// The subpattern this test was written as, spanned at `span`.
    #[must_use]
    pub fn to_pattern(&self, span: &Span) -> hew_parser::ast::Pattern {
        match self {
            Self::Equal(literal) => hew_parser::ast::Pattern::Literal(literal.clone()),
            Self::Range {
                start,
                end,
                inclusive,
            } => hew_parser::ast::Pattern::Range {
                start: (start.clone(), span.clone()),
                end: (end.clone(), span.clone()),
                inclusive: *inclusive,
            },
        }
    }
}

/// Canonical checker classification of one record-pattern field.
#[derive(Debug, Clone, PartialEq)]
pub enum PlanSub {
    Binding(Ident),
    Wildcard,
    Literal(LiteralTest),
    Nested(SpanKey),
}

/// One declaration-order field in a [`PatternPlan`].
#[derive(Debug, Clone, PartialEq)]
pub struct PlanField {
    pub name: String,
    pub decl_idx: u32,
    pub ty: Ty,
    pub sub: PlanSub,
    pub span: Span,
}

/// Checker-authored normal form for a record-shaped pattern.
#[derive(Debug, Clone, PartialEq)]
pub struct PatternPlan {
    pub fields: Vec<PlanField>,
}

/// A complete declaration-order constructor plan for a variant with internal fields.
#[derive(Debug, Clone, PartialEq)]
pub struct VariantConstructorPlan {
    pub variant: VariantMatch,
    pub fields: Vec<VariantConstructorField>,
}

#[derive(Debug, Clone, PartialEq)]
pub struct VariantConstructorField {
    pub name: String,
    pub ty: Ty,
    pub value: VariantConstructorValue,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum VariantConstructorValue {
    /// Index into the initializer's authored field expressions.
    Source(usize),
    EmptyOption,
}

/// Checker-resolved identity of the matched enum variant.
///
/// Keyed by the arm's pattern span and consumed by match-arm HIR lowering to
/// emit `MachineVariantCtor` / `EnumVariantCtor` etc. without re-resolving.
#[derive(Debug, Clone, PartialEq, Eq, Hash, serde::Serialize, serde::Deserialize)]
pub struct VariantMatch {
    /// Canonical name of the type definition that owns this variant.
    /// For built-in `Option`/`Result` this is `"Option"` / `"Result"`.
    pub type_name: String,
    /// Unqualified variant name (e.g. `"Some"`, `"None"`, `"Ok"`, `"Err"`,
    /// `"Counting"` for a user enum).
    pub variant_name: String,
}

/// Checker-resolved payload binding for one positional or named payload slot
/// within a constructor or struct pattern.
///
/// For `Some(x)`: one entry, `field_idx = 0`, `binding_name = "x"`.
/// For `Counter::Counting { value }`: one entry, `field_idx = 0` (position in
/// the variant's field list), `binding_name = "value"`.
/// For `_` sub-patterns inside a constructor: no entry is emitted for that
/// slot (the binder doesn't introduce a name into scope).
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PayloadBinding {
    /// 0-based index of this payload slot within the variant's field list.
    pub field_idx: usize,
    /// Surface name the binding introduces in the arm body scope.
    pub binding_name: String,
    /// Exact definition occurrence recorded when the checker bound this name.
    /// Captures and lowered lexical bindings must refer to this same occurrence.
    pub def_span: Option<Span>,
    /// Fully resolved type of the payload at this position.
    ///
    /// Carries a `Ty::Var` while inference is in flight; resolved to a
    /// concrete type at the `check_program` output boundary via
    /// `Substitution::resolve`.
    pub ty: Ty,
}

/// A literal test against a checker-instantiated variant payload field.
#[derive(Debug, Clone, PartialEq)]
pub struct PayloadLiteralPattern {
    pub field_idx: usize,
    pub literal: LiteralTest,
    pub ty: Ty,
}

/// Checker-resolved nested constructor subpattern occupying one payload slot
/// of an enclosing constructor pattern.
///
/// For `Err(IoError::NotFound)`: one entry on the `Err` arm with
/// `field_idx = 0`, `payload_ty = IoError`, `variant_match = NotFound`, no
/// bindings, no nested children.
/// For `Ok(Ok(v))` on `Result<Result<i64, E1>, E2>`: one entry with
/// `field_idx = 0`, `payload_ty = Result<i64, E1>`, `variant_match = Ok`,
/// and `bindings = [v @ inner slot 0]`.
///
/// `bindings` and `nested` index into THIS nested variant's payload list,
/// not the enclosing one. The structure is recursive so arbitrary
/// constructor-nesting depth flows through one shape. Literal predicates use
/// the instantiated field types at each level.
#[derive(Debug, Clone, PartialEq)]
pub struct PayloadVariantPattern {
    /// 0-based slot of this subpattern within the ENCLOSING variant's
    /// payload list.
    pub field_idx: usize,
    /// Checker-resolved enum type of that payload slot (the type the nested
    /// tag check runs against).
    pub payload_ty: Ty,
    /// Resolved identity of the nested variant being matched.
    pub variant_match: VariantMatch,
    /// Bindings introduced from THIS nested variant's payload slots.
    pub bindings: Vec<PayloadBinding>,
    /// Literal tests within THIS variant, before bindings or guard evaluation.
    pub literals: Vec<PayloadLiteralPattern>,
    /// Deeper nested constructor subpatterns within this variant's payload.
    pub nested: Vec<PayloadVariantPattern>,
}

/// Checker-resolved summary of one match arm's pattern.
/// Keyed by the arm pattern's module-qualified span in the
/// `TypeCheckOutput::pattern_resolutions` side table.
#[derive(Debug, Clone, PartialEq)]
pub struct ArmResolution {
    /// High-level pattern classification.
    pub pattern_kind: PatternKind,
    /// For constructor / variant patterns: which type-def the ctor belongs to
    /// and which variant.  `None` for `Wildcard`, `Literal`, `Binding`,
    /// `StructPattern` on a plain record, and `TuplePattern`.
    pub variant_match: Option<VariantMatch>,
    /// Ordered payload bindings introduced by this arm's pattern.
    ///
    /// Empty for `Wildcard`, `Literal`, identifier `Binding` (the binding
    /// itself is expressed via the environment, not here), `None` / unit
    /// variants, and struct/tuple patterns that destructure to wildcards only.
    pub payload_bindings: Vec<PayloadBinding>,
    /// Nested constructor subpatterns occupying one slot of this arm's
    /// pattern: a constructor payload (the `IoError::NotFound` in
    /// `Err(IoError::NotFound)`), a tuple element (the `.Some(n)` in
    /// `(.Some(n), m)`) or a plain record field (`Point { x: .Some(n) }`).
    ///
    /// `field_idx` indexes the enclosing shape's slots — payload slots for a
    /// `VariantCtor` arm, declaration-order fields for `StructPattern`, and
    /// element positions for `TuplePattern`.
    pub payload_variant_patterns: Vec<PayloadVariantPattern>,
    /// How this arm reads the place its scrutinee names.
    pub scrutinee_read: ScrutineeRead,
}

/// How a pattern arm reads its scrutinee.
///
/// A `match`, `if let`, `while let` or `let … else` over an enum held in a
/// place this body owns borrows the place to test it. Only an arm that binds
/// a payload by value takes the place, and only on that arm's path, so a
/// cursor loop and a wildcard inspection leave the place full. A payload whose
/// type is a type parameter is listed as taken; lowering copies it instead
/// for an instantiation whose payload has a copy.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ScrutineeRead {
    /// The scrutinee is a value the match reads whole: a temporary, a value
    /// with a copy, or a loan.
    Value,
    /// The match borrows the scrutinee's place, and this arm leaves it there.
    Borrow,
    /// The match borrows the scrutinee's place, and this arm takes it once
    /// selected.
    Take,
}

impl TypeCheckOutput {
    /// The type definitions, read by declaration.
    #[must_use]
    pub fn types(&self) -> TypeDefView<'_> {
        TypeDefView::new(&self.defs, &self.type_defs, &self.associated_type_schemas)
    }

    /// Source scope for editor queries, defaulting to the root file.
    #[must_use]
    pub fn viewed_source(&self) -> Option<crate::ModuleId> {
        self.focused_file.or_else(|| self.defs.root_module())
    }

    /// What a dotted name denotes in the viewed source file: an item it
    /// declares or imports, a module, or a member of one.
    #[must_use]
    pub fn visible_name(&self, path: &str) -> Option<super::scope::Resolution> {
        let segments: Vec<_> = path.split('.').collect();
        self.scopes
            .lookup_type_path(self.viewed_source()?, &segments)
    }

    /// Resolve a type name in the viewed source file.
    #[must_use]
    pub fn visible_type_head(&self, path: &str) -> Option<crate::TypeHead> {
        match self.visible_name(path)? {
            super::scope::Resolution::Nominal(id) => {
                Some(crate::TypeHead::of_declaration(&self.defs, id))
            }
            super::scope::Resolution::Builtin(builtin) => Some(crate::TypeHead::Builtin(builtin)),
            _ => None,
        }
    }

    /// Read the checked signature of a source method on this receiver.
    #[must_use]
    pub fn dispatched_method_sig(&self, receiver: &Ty, name: Symbol) -> Option<FnSig> {
        let head = receiver.head()?;
        let instance = crate::ResolvedTy::from_ty(receiver)
            .ok()
            .and_then(|ty| ty.impl_receiver_instance());
        let Some(declaration) = self.dispatch.inherent_method(head, instance.as_ref(), name) else {
            return self
                .type_fact_context
                .trait_selection
                .as_ref()?
                .lock()
                .ok()?
                .checked_method_sig(receiver, name.as_str());
        };
        let signature = self.fn_sigs.get(&declaration)?.clone();
        let type_params = self
            .types()
            .of(head)
            .map_or(&[][..], |def| &def.type_params);
        let Ty::Named { args, .. } = receiver else {
            return Some(signature);
        };
        Some(crate::method_resolution::instantiate_named_method_sig(
            signature,
            type_params,
            args,
        ))
    }

    /// Find a fixture definition by its declared path.
    #[cfg(any(test, feature = "test"))]
    #[doc(hidden)]
    #[must_use]
    pub fn type_def_at_path(&self, path: &str) -> Option<&TypeDef> {
        let nominal = self
            .type_defs
            .keys()
            .find(|id| self.defs.path(id.declaration()) == path)?;
        self.type_defs.get(nominal)
    }

    /// The function signatures, read by declaration.
    #[must_use]
    pub fn sigs(&self) -> FnSigView<'_> {
        FnSigView::new(&self.defs, &self.fn_sigs, &self.dispatch)
    }

    /// Resolve a callable spelling in the viewed source file.
    #[must_use]
    pub fn visible_callable_signature(&self, path: &str) -> Option<&FnSig> {
        use super::scope::Resolution;

        #[cfg(any(test, feature = "test"))]
        if self.viewed_source().is_none() {
            return self.sigs().test_entry(path);
        }
        let segments: Vec<_> = path.split('.').flat_map(|part| part.split("::")).collect();
        let file = self.viewed_source()?;
        let declaration = match self.scopes.lookup_type_path(file, &segments) {
            Some(Resolution::Def(id) | Resolution::Member(id)) => Some(id),
            Some(Resolution::Nominal(id)) => Some(id.declaration()),
            _ => None,
        };
        declaration
            .and_then(|id| self.fn_sigs.get(&id))
            .or_else(|| {
                let (receiver, name) = path.rsplit_once("::")?;
                let head = self.visible_type_head(receiver)?;
                let id = self
                    .dispatch
                    .inherent_method(head, None, Symbol::intern(name))?;
                self.fn_sigs.get(&id)
            })
            .or_else(|| {
                let id = self.defs.lookup_builtin_callable(Symbol::intern(path))?;
                self.fn_sigs.get(&id)
            })
    }

    /// Record an expression's checker type, keeping the `Ty`-typed
    /// `expr_types` side-table and the typed `resolved_expr_types` handoff
    /// map in sync.
    ///
    /// Mirrors the `check_program` boundary's totality contract: a *concrete*
    /// type populates both maps (via the single authorized
    /// [`ResolvedTy::from_ty`] conversion); a non-concrete type (a leaked
    /// inference var, an error placeholder, or an unmaterialized literal)
    /// populates only `expr_types`, leaving the typed map correctly absent.
    ///
    /// Use this from tests/fixtures that hand-build a `TypeCheckOutput` so the
    /// two maps never drift — a direct `expr_types.insert` would leave the
    /// typed handoff under-populated and trip the HIR totality shadow assert.
    pub fn insert_expr_type(&mut self, span: SpanKey, ty: Ty) {
        if let Ok(resolved) = ResolvedTy::from_ty(&ty) {
            self.resolved_expr_types.insert(span.clone(), resolved);
        }
        self.expr_types.insert(span, ty);
    }
}

/// Classification of a binding's right-hand-side allocation shape.
///
/// Drives the `HEW-PERF-001` diagnostic. Variants cover the genuine heap
/// categories visible in the codegen layer (closure envs, Vec/HashMap/HashSet
/// bodies, Rc, String). `Stack` is the no-hint fallthrough — bindings whose
/// RHS is already stack-shaped (primitives, by-value structs) are not
/// surfaced.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum AllocationClass {
    /// RHS resolves to `Vec<T>`.
    Vec,
    /// RHS resolves to `String`.
    String,
    /// RHS resolves to `HashMap<K, V>`.
    HashMap,
    /// RHS resolves to `HashSet<T>`.
    HashSet,
    /// RHS resolves to `Rc<T>`.
    Rc,
    /// RHS is a closure literal whose environment is heap-allocated today.
    ClosureEnv,
    /// Already stack-shaped — no hint should be emitted.
    Stack,
    /// Walker could not classify the RHS expression form. Conservative
    /// silence: no hint emitted.
    Indeterminate,
}

/// One diagnostic-only stack-allocation hint.
///
/// Produced by the stack-hint walker for every binding whose RHS classifies as
/// a heap allocation. The CLI consumes these via `--show-stack-hints`.
///
/// `span_key` is byte-position-keyed (matches `SpanKey`'s contract) so future
/// phases can correlate hints back to the originating expression even after
/// AST-level rewrites.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct StackHint {
    /// Source span of the binding's defining `let` / `var` statement.
    pub span_key: SpanKey,
    /// Identifier the user wrote (`let f = ...` → `"f"`). For tuple / struct
    /// destructuring patterns where no single name applies, this is empty;
    /// callers may still render the hint at the span location.
    pub binding_name: String,
    /// Allocation class assigned to the binding's RHS.
    pub alloc_class: AllocationClass,
}

/// Checker-owned actor-state guard policy for a dispatchable actor handler.
#[repr(u8)]
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum ActorStateGuard {
    /// Handler receives exclusive mutable access to actor state for its body.
    Exclusive,
}

/// The storage protocol of one checked projection. Reads keep their own
/// borrow or copy policy. A writable slot instead transfers its payload.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum WritableIndex {
    Vector,
    Array,
    Map,
    Bytes,
}

impl WritableIndex {
    /// Opening checks the index and detaches a shared backing before taking
    /// the element. Refill consumes the same backing and physical position.
    /// A byte has no owner and can be replaced directly.
    #[must_use]
    pub fn slot(self) -> Option<(crate::RuntimeCallFamily, crate::RuntimeCallFamily)> {
        use crate::runtime_call::{ArrayValueOp, MapValueOp, VecValueOp};
        use crate::RuntimeCallFamily::{Array, Map, Vector};
        Some(match self {
            Self::Vector => (Vector(VecValueOp::OpenSlot), Vector(VecValueOp::RefillSlot)),
            Self::Array => (
                Array(ArrayValueOp::OpenSlot),
                Array(ArrayValueOp::RefillSlot),
            ),
            Self::Map => (Map(MapValueOp::OpenSlot), Map(MapValueOp::RefillSlot)),
            Self::Bytes => return None,
        })
    }
}

/// Checker-owned classification of an assignment target.
///
/// Populated once during `check_stmt` for `Stmt::Assign` and threaded through
/// the serialization boundary so LLVM lowering can consume it fail-closed
/// instead of re-examining the AST expression kind.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum AssignTargetKind {
    /// `name = rhs` — target resolved to a mutable local variable in scope.
    LocalVar,
    /// `field = rhs` — bare field name inside an actor body targeting actor state.
    ActorField,
    /// `expr.field = rhs` — target is a struct/actor field access.
    FieldAccess,
    /// `expr[idx] = rhs` — target is an indexed collection element.
    Index,
}

/// Checker-side record of one actor state field while its actor is being
/// checked.
///
/// Carries the declared mutability (`var` = mutable; `let` and bare
/// declarations = immutable, matching the parser's `FieldDecl::is_mutable`)
/// and the declaration site so the immutable-field assignment diagnostic can
/// point back at the field declaration.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(super) struct ActorFieldInfo {
    /// Field name as declared in the actor body.
    pub name: String,
    /// `true` when declared with `var`; `false` for `let` and bare fields.
    pub is_mutable: bool,
    /// Span of the field's type annotation (the declaration line).
    pub decl_span: Span,
    /// Exact authored spelling that would make the field mutable.
    pub mutable_fix: Option<hew_parser::diagnostic::DiagnosticFix>,
    /// `init` owns the field's first store: no default, assigned in
    /// the init body. A spawn cannot name it.
    pub deferred: bool,
}

/// A compound write borrows the old value in its open slot. A plain
/// index may still become part of a writable projection when its
/// enclosing assignment or mutable method is resolved.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum IndexContext {
    Read,
    Write,
    ReadWrite,
}

/// Checker-owned type-shape annotation for an assignment target.
///
/// Populated alongside [`AssignTargetKind`] for every `Stmt::Assign` accepted
/// by the checker.  Missing entry means the checker rejected the target; LLVM
/// lowering must fail closed on both maps.
///
/// This captures the information codegen needs for compound-assignment arithmetic
/// signedness so it does not need to re-derive it from the AST or from the
/// `expr_types` side-table (which may be absent when a resolved type is
/// unavailable at lowering time).
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct AssignTargetShape {
    /// `true` when the assignment target has an unsigned integer type
    /// (`u8` / `u16` / `u32` / `u64`).  `false` for signed integers, floats,
    /// booleans, and all non-numeric types.
    pub is_unsigned: bool,
}

/// Span used as map key (byte offsets + module index).
///
/// `module_idx` is 0 for the root compilation unit and N for the N-th
/// non-root module in topological order.  Without it, two source files that
/// both have an expression at the same byte offset collide in the flat
/// `expr_types` map, causing the type-checker's annotation for one file to
/// overwrite the other's — the root cause of cross-module span-key collisions
/// (std/fs.hew + std/path.hew unary-minus and `StringLit` defects).
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord, Hash, Default)]
pub struct SpanKey {
    pub start: usize,
    pub end: usize,
    /// 0 = root compilation unit; N = N-th non-root module (1-based topo order).
    pub module_idx: u32,
}

impl SpanKey {
    /// Construct a key for a span in module `module_idx` (0 = root).
    #[must_use]
    pub fn in_module(s: &Span, module_idx: u32) -> Self {
        Self {
            start: s.start,
            end: s.end,
            module_idx,
        }
    }
}

/// The value one spawn key takes.
#[derive(Debug, Clone)]
pub enum SpawnSlot {
    /// The value written at this index of the spawn's key list.
    Written(usize),
    /// The state field's declared default; the spawn omits the key.
    Default,
    /// An omitted constructor parameter checked as an ordinary provider call.
    ArgumentDefault(CheckedDefaultArgument),
}

#[derive(Debug, Clone)]
pub(in crate::check) struct ChainValueContext {
    pub(in crate::check) ty: Ty,
    pub(in crate::check) place: Option<(hew_parser::ast::Ident, crate::env::PlacePath)>,
    pub(in crate::check) consumed: bool,
}

/// Semantic authority for one checked `handle` or `??` expression.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum RecoveryKind {
    Option,
    OptionalChain {
        flatten: bool,
        consumes_receiver: bool,
    },
    Result,
    Scope {
        failure_ty: crate::resolved_ty::ResolvedTy,
    },
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum MethodCallReceiverKind {
    /// The receiver spelling resolved to a lexical value binding. This fact
    /// prevents later lowering from reclassifying the spelling as a module.
    LexicalBinding {
        binding_name: String,
    },
    /// The receiver spelling resolved to an imported module binding.
    ModuleBinding {
        module_name: String,
    },
    /// The receiver spelling resolved to an exact enum declaration and the
    /// dotted member selected one of that declaration's tuple variants. HIR
    /// consumes this identity to lower `Type.Variant(args)` without treating
    /// `Type` as a runtime receiver or rediscovering an owner from its leaf.
    EnumConstructorPath {
        head: crate::TypeHead,
    },
    NamedTypeInstance {
        head: crate::TypeHead,
    },
    ActorInstance {
        head: crate::TypeHead,
    },
    HandleInstance {
        type_name: String,
    },
    TraitObject {
        trait_name: String,
    },
    StreamInstance {
        element_kind: String,
    },
    /// Receiver is a primitive (`int`, `bool`, `char`, ...) or compiler-builtin
    /// generic (`Vec`, `HashMap`, `HashSet`, `Bytes`) that resolved to a
    /// user-defined `impl Trait for <kind>` body via the
    /// `primitive_trait_impls` side table.  The `canonical_receiver` field is
    /// the key used to look up the impl (see
    /// `Checker::canonical_primitive_or_builtin_key`); the `trait_name` is the
    /// trait whose method body the call dispatched to.
    PrimitiveTraitImpl {
        trait_name: String,
        canonical_receiver: String,
    },
}

/// Closed checker-owned identity for the `Rc<T>`/`Weak<T>` intrinsic surface.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum RcIntrinsicOp {
    New,
    Clone,
    GetCopy,
    Set,
    Downgrade,
    StrongCount,
    WeakCount,
    IsUnique,
    WeakClone,
    WeakUpgrade,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum MethodCallRewrite {
    /// Typed Rc/Weak intrinsic selected by the checker. `payload_ty` is the
    /// concrete `T` from the receiver or constructor result; downstream stages
    /// must dispatch on `op`, never on a method or runtime-symbol string.
    RcIntrinsic {
        op: RcIntrinsicOp,
        payload_ty: crate::resolved_ty::ResolvedTy,
    },
    /// Rewrite a receiver-based method call to a runtime function and inject
    /// the receiver as the first argument.
    ///
    /// `descriptor` is the typed cross-layer identity for closed
    /// runtime/builtin calls the checker resolves with first-class family
    /// knowledge — populated by the closed-set builtin rewrite recorder (and a
    /// few explicit-construction sites) for the symbols the
    /// [`crate::runtime_call::RuntimeCallFamily`] catalog enumerates. It is
    /// `None` for every open-set string: user-trait method keys like `i64::fmt`
    /// AND every `#[extern_symbol]` FFI method — including stdlib `duration` /
    /// `instant` bindings — *even when that method's raw
    /// symbol collides with a catalog name* (e.g. `hew_duration_hours`). An
    /// `#[extern_symbol]` method is open-set by mechanism: its family is only
    /// recoverable by reverse-parsing the symbol string, which the
    /// `checker-output-boundary` forbids, so it never carries a typed
    /// descriptor. When `Some`, consumers should dispatch on
    /// `descriptor.family()` rather than re-matching `c_symbol`; the `c_symbol`
    /// field remains the concrete linker-edge identifier.
    ///
    /// `consumes_receiver` carries the selected method's receiver ownership
    /// contract. HIR uses it to lower the receiver's transfer intent, including
    /// preservation when the checker proves a discarded result retains the
    /// receiver's identity.
    RewriteToFunction {
        /// Canonical callee identity selected by checking.  `c_symbol` remains
        /// an ABI/linker payload only; later phases must dispatch on this
        /// structured target rather than reverse-parsing its spelling.
        target: crate::check::dispatch::CallTarget,
        c_symbol: String,
        descriptor: Option<crate::runtime_call::RuntimeCallDescriptor>,
        /// Present only for open-set `#[extern_symbol]` methods. Carries both
        /// declaration identity and the exact expanded endpoint.
        extern_identity: Option<ExternMethodCallIdentity>,
        consumes_receiver: bool,
        /// Checked source receiver contract. HIR carries writeback explicitly;
        /// an emitted body symbol is not a key for rediscovering this fact.
        requires_mutable_receiver: bool,
        receiver_update: ReceiverUpdate,
    },
    /// Rewrite a module-qualified stdlib call directly to a runtime function
    /// without injecting the receiver/module identifier as an argument.
    ///
    /// `c_symbol` here remains an honest open-set string: module-qualified
    /// rewrites can reach user-module pass-throughs whose symbols are not
    /// (and cannot be) enumerated by the typed runtime-call catalog. This
    /// is the sole legitimate open-set checker-side symbol and is
    /// intentionally NOT
    /// fronted by a typed descriptor — do not attempt to type it away.
    RewriteModuleQualifiedToFunction {
        /// Checker-selected source declaration or typed runtime endpoint.
        target: crate::check::dispatch::CallTarget,
        c_symbol: String,
    },
    /// Lower a `math.abs/min/max` call to `CallTarget::NumericMath`; SIR
    /// selects the operation from the substituted operand type.
    GenericMathIntrinsic { op: MathGenericOp },
    /// Builtin `Generator<Y, R>::next()` consumption. HIR emits a dedicated
    /// `HirExprKind::GeneratorNext`; MIR lowers it to `Instr::GeneratorNext`,
    /// which codegen turns into a `hew_gen_next(ctx, &out_size)` runtime call
    /// whose returned heap pointer is unboxed into `Option<yield_ty>` (null →
    /// `None`; else load the payload, build `Some`, free the heap pointer).
    /// The receiver is borrowed — the generator handle stays live and is freed
    /// by `hew_gen_free` on its own scope-exit drop, not by this call.
    GeneratorNext {
        yield_ty: crate::resolved_ty::ResolvedTy,
    },
    /// Builtin `Vec<T>` higher-order pipeline call (`map` / `filter` /
    /// `reduce` / `fold`, spec §3.8.6). HIR expands the call site into a counted
    /// loop over the receiver — bind the receiver and the closure argument
    /// once, then per element call the closure and collect (`map`),
    /// conditionally push the element (`filter`), or fold into a mutable
    /// accumulator (`reduce` / `fold`). No runtime symbol exists for these; the
    /// loop reuses the established Vec substrate (`hew_vec_len`, the
    /// element getter family, and the `hew_vec_push_*` family), so every
    /// element-type ABI rule and drop discipline is inherited rather than
    /// re-derived.
    BuiltinVecHigherOrder {
        op: VecHigherOrderOp,
        /// Snapshot of a place receiver for this pipeline's own element type.
        source_clone: Box<crate::ResolvedCall>,
        /// Receiver element type.
        elem_ty: crate::resolved_ty::ResolvedTy,
        /// `Map`: the mapped element type; `Filter`: equals `elem_ty`;
        /// `Reduce` / `Fold`: the accumulator type.
        out_ty: crate::resolved_ty::ResolvedTy,
    },
    /// `Vec::from(array_or_vec)` reuses the one canonical array/Vec HIR
    /// construction path. The checker records this marker so HIR does not
    /// treat the static convenience spelling as an unresolved ordinary call.
    VecFrom,
    /// `receiver.field(args)` where `field` is a record field of function
    /// type: dispatches as a field-load + closure call, not a method lookup.
    /// HIR expands the call site into a synthetic let binding the field's
    /// pair value (a borrow — the record keeps env ownership) followed by a
    /// closure call on that binding. `field_ty` is the checker-resolved
    /// function type of the field; its return type is the call's type.
    RecordFnFieldCall {
        field_ty: crate::resolved_ty::ResolvedTy,
    },
    /// A `std.encoding.{cbor,json,yaml,toml,msgpack}` `encode`/`decode` call.
    /// `value_ty` is the checker-resolved data type: the argument of an
    /// encode, the `Ok` payload of a decode. HIR lowers the call to one
    /// codec walk over the checked serial plan of `value_ty`.
    Codec {
        codec: Codec,
        value_ty: crate::resolved_ty::ResolvedTy,
    },
    /// User-record `clone` call: `clone p` or `p.clone()` where `p` has a
    /// user-defined record type that passed `record_clone_admissibility`. HIR
    /// lowers this to a call to the synthesized
    /// `__hew_record_clone_inplace_<record_name>` thunk (non-consuming read of
    /// the source). `record_name` is the canonical (unqualified) name used by
    /// the codegen thunk naming convention.
    RecordCloneInplace { record_name: String },
    /// `clone x` or `x.clone()` where `x` has a Copy/BitCopy type (`i64`,
    /// `bool`, `char`, etc.). The checker emits a non-fatal `RedundantClone`
    /// warning and returns the operand type unchanged. HIR lowers this as a
    /// plain read (no extra copy is needed — `BitCopy` semantics already copy).
    CopyCloneNoop,
    /// `T.make(n)`: an associated function a bound on the binder `T`
    /// declares, called with `T` as `Self` and no receiver. HIR emits a
    /// receiver-less `CallTraitMethodStatic`.
    BinderStaticCall(BinderTraitCall),
    /// Static trait dispatch: the method was resolved from the bounds on a
    /// generic type parameter. HIR emits `CallTraitMethodStatic`; MIR
    /// resolves the concrete callee at monomorphization time.
    StaticTraitDispatch {
        /// Checker-selected canonical trait-method identity.  HIR preserves
        /// this exact verdict through monomorphization.
        target: crate::check::dispatch::CallTarget,
        /// The type-parameter name on the enclosing function that carries the bound
        /// (e.g. "T" in `fn foo<T: Show>(x: T)`). Used by MIR to look up the
        /// concrete type from the monomorphization substitution map.
        receiver_type_param: crate::ParamHead,
        trait_args: Vec<Ty>,
        /// Checker-owned receiver ABI bit from the declaring trait signature.
        requires_mutable_receiver: bool,
        /// Checker-owned receiver ownership bit from the declaring trait.
        consumes_receiver: bool,
    },
}

/// A checked operator slot. A concrete receiver also names its implementation
/// for effect checking. A generic receiver selects that body at instantiation.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct ArithmeticDispatch {
    pub declaring_trait: crate::DefId,
    pub method: crate::DefId,
    pub implementation: Option<crate::DefId>,
    pub scaling: bool,
    pub reversed: bool,
}

/// A `==`/`!=`/`<`/`<=`/`>`/`>=` binary expression whose operand type has a
/// user-provided `impl` of the corresponding derived marker trait
/// (`Eq`, or `Ord`/`PartialOrd`) that must be dispatched to instead of the
/// compiler's structural default: a user impl overrides the derived
/// implementation. HIR lowering consults
/// [`crate::TypeCheckOutput::user_comparison_dispatch`] at `Expr::Binary`
/// and emits a call to the resolved impl method — `<type>::eq` for `Eq`,
/// negated for `!=`, or the exact ordering predicate — rather than the
/// structural comparison codegen path.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum UserComparisonDispatch {
    /// Dispatch `==`/`!=` to the selected `Eq::eq` implementation.
    Eq { method: crate::DefId },
    /// Dispatch one ordering predicate to its exact selected implementation.
    Ordering { method: crate::DefId },
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum MathGenericOp {
    Abs,
    Min,
    Max,
    /// Whether a candidate replaces a running minimum: IEEE 754-2019
    /// `minimumNumber` for floats, the caller's `<` answer otherwise.
    ReplacesMin,
    /// As `ReplacesMin`, for a running maximum and `maximumNumber`.
    ReplacesMax,
}

/// A codec format: the `hew_codec::Format` the runtime's `hew_ser_new` and
/// `hew_de_new` select by [`CodecFormat::code`].
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub enum CodecFormat {
    Cbor,
    Json,
    Yaml,
    Toml,
    Msgpack,
}

impl CodecFormat {
    /// The runtime format code (`hew-runtime/src/codec.rs`, `format`).
    #[must_use]
    pub fn code(self) -> u64 {
        match self {
            Self::Cbor => 0,
            Self::Json => 1,
            Self::Yaml => 2,
            Self::Toml => 3,
            Self::Msgpack => 4,
        }
    }

    /// Text formats read and write `string`; binary formats `bytes`.
    #[must_use]
    pub fn is_text(self) -> bool {
        matches!(self, Self::Json | Self::Yaml | Self::Toml)
    }
}

/// One codec operation: a format and a direction. An encode produces the
/// format's document (`string` or `bytes`); a decode produces
/// `Result<T, wire.DecodeError>`.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub struct Codec {
    pub format: CodecFormat,
    pub direction: CodecDirection,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub enum CodecDirection {
    Encode,
    Decode,
    /// Encode into the outgoing lexical metadata scope.
    MetaSet(crate::actor_delivery::MetaKey),
    /// Decode a key from the sealed incoming delivery.
    MetaGet(crate::actor_delivery::MetaKey),
    /// Read one runner-supplied property argument through the typed decode walk.
    TestInput,
}

impl Codec {
    #[must_use]
    pub fn is_serialize(self) -> bool {
        matches!(
            self.direction,
            CodecDirection::Encode | CodecDirection::MetaSet(_)
        )
    }

    /// The same boundary is verified before and after physical lowering.
    #[must_use]
    pub fn accepts_input(self, root: &crate::ResolvedTy, input: &crate::ResolvedTy) -> bool {
        match self.direction {
            CodecDirection::MetaGet(_) => {
                self.format == CodecFormat::Cbor
                    && matches!(input, ResolvedTy::Named { head, .. } if *head == crate::KnownDecl::Call.head())
            }
            CodecDirection::MetaSet(_) => self.format == CodecFormat::Cbor && root == input,
            CodecDirection::Encode => root == input,
            _ => self.document_ty() == *input,
        }
    }

    #[must_use]
    pub fn accepts_output(self, root: &crate::ResolvedTy, output: &crate::ResolvedTy) -> bool {
        use crate::TypeHead;
        match self.direction {
            CodecDirection::MetaGet(_) => {
                *output == ResolvedTy::named_builtin(BuiltinType::Option, vec![root.clone()])
            }
            CodecDirection::MetaSet(_) => *output == ResolvedTy::Bytes,
            CodecDirection::Encode => self.document_ty() == *output,
            CodecDirection::TestInput => root == output,
            CodecDirection::Decode => {
                matches!(output, ResolvedTy::Named { head: TypeHead::Builtin(BuiltinType::Result), args, .. } if args.first() == Some(root))
            }
        }
    }

    /// The document type: `string` for text formats, `bytes` otherwise.
    #[must_use]
    pub fn document_ty(self) -> crate::resolved_ty::ResolvedTy {
        if self.direction == CodecDirection::TestInput {
            crate::resolved_ty::ResolvedTy::I64
        } else if self.format.is_text() {
            crate::resolved_ty::ResolvedTy::String
        } else {
            crate::resolved_ty::ResolvedTy::Bytes
        }
    }
}

/// Which `Vec<T>` pipeline method a
/// [`MethodCallRewrite::BuiltinVecHigherOrder`] expands.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum VecHigherOrderOp {
    /// `v.map(f)` — `Vec<T> → Vec<U>` via `f: fn(T) -> U`.
    Map,
    /// `v.filter(p)` — `Vec<T> → Vec<T>` keeping elements where
    /// `p: fn(T) -> bool` holds.
    Filter,
    /// `v.reduce(f, init)` — `Vec<T> → A` via `f: fn(A, T) -> A` seeded
    /// with `init: A`.
    Reduce,
    /// `v.fold(init, f)` — the same accumulation with seed-first arguments.
    Fold,
}

/// Discriminator for width-conversion method lowering.
///
/// `Wrapping` → bit-truncate/extend (semantics: modular wrap, same as `as`-cast).
/// `Saturating` → clamp to `[W::MIN, W::MAX]` before narrowing.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum WidthCastKind {
    Wrapping,
    Saturating,
}

/// Checker-owned lowering record for `.wrapping_as_<W>()` and `.saturating_as_<W>()`.
///
/// Keyed by the method-call span in [`TypeCheckOutput::width_cast_lowerings`].
/// HIR consumes this to emit `HirExprKind::NumericCast` (wrapping) or
/// `HirExprKind::SaturatingWidthCast` (saturating) instead of falling
/// through to `MethodCallNoRewrite`.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct WidthCastLowering {
    /// The source integer type (receiver type at the call site).
    pub from_ty: Ty,
    /// The target integer type (parsed from the method-name suffix).
    pub to_ty: Ty,
    /// Whether this is a wrapping or saturating conversion.
    pub kind: WidthCastKind,
    /// Integer bounds from the requested compilation target; `None` for floats.
    pub from_range: Option<(i128, i128)>,
    /// Integer bounds from the requested compilation target; `None` for floats.
    pub to_range: Option<(i128, i128)>,
}

/// Discriminator for `.try_to_<W>()` exact numeric conversions.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum TryConversionKind {
    IntToInt,
    FloatToInt,
    IntToFloat,
    FloatToFloat,
}

/// Checker-owned lowering record for `.try_to_<W>()`.
///
/// Keyed by the method-call span in [`TypeCheckOutput::try_width_cast_lowerings`].
/// HIR consumes this to emit `HirExprKind::TryWidthCast` instead of falling
/// through to `MethodCallNoRewrite`.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TryWidthCastLowering {
    /// The source numeric type at the call site.
    pub from_ty: Ty,
    /// The target numeric type parsed from the method-name suffix.
    pub to_ty: Ty,
    /// Numeric source/target class selected by the checker.
    pub kind: TryConversionKind,
    /// Integer bounds from the requested compilation target; `None` for floats.
    pub from_range: Option<(i128, i128)>,
    /// Integer bounds from the requested compilation target; `None` for floats.
    pub to_range: Option<(i128, i128)>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ActorMethodKind {
    /// Construct an owned description without submitting it to the mailbox.
    /// `method` is the receive handler's declaration, or a lambda actor's
    /// `call` protocol row.
    Message {
        method: crate::DefId,
        admission: crate::actor_delivery::Admission,
        policy: crate::actor_delivery::SendPolicy,
    },
    /// A completion call: dispatch to an actor receive handler and wait for
    /// its outcome. `policy` is how the call's own admission behaves when the
    /// destination mailbox is full — wait for a bare handle, whatever the
    /// `policy(..)` view carries when the call goes through one.
    Ask {
        method: crate::DefId,
        reply_ty: Ty,
        policy: crate::actor_delivery::SendPolicy,
    },
    /// Dispatch to a `receive gen fn` handler: a per-call, channel-backed
    /// `Stream<T>` whose producer runs inside the actor. The carried `Ty` is
    /// the stream's element type (the handler's declared `-> T`), recorded
    /// wherever `receive_generator_methods` names the method — HIR/MIR
    /// consume this fact directly rather than re-deriving stream-producer-ness
    /// from `is_generator` or return-type shape (`type-info-survival`).
    StreamProducer(crate::DefId, Ty),
}

impl ActorMethodKind {
    /// The handler's declaration, or a lambda actor's `call` protocol row.
    #[must_use]
    pub fn method(&self) -> crate::DefId {
        match self {
            Self::Message { method, .. }
            | Self::Ask { method, .. }
            | Self::StreamProducer(method, _) => *method,
        }
    }
}

/// Checker-authoritative machine method dispatch discriminator.
///
/// Keyed by the method-call span in `machine_method_dispatch`.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum MachineMethodKind {
    /// `.step(event: NameEvent) -> ()` — mutates the machine value in place.
    ///
    /// `machine_name` is the unqualified machine type name (e.g. `"TrafficLight"`).
    Step { machine_name: String },
    /// `.state_name() -> String` — returns the current state tag as a string.
    ///
    /// `machine_name` is the unqualified machine type name (e.g. `"TrafficLight"`).
    StateName { machine_name: String },
    /// `.take_emits(event: NameEvent) -> i64` — removes every queued emit
    /// matching (this machine's type id, the argument's event tag) from the
    /// thread-local emit queue and returns the count removed.
    ///
    /// `machine_name` is the unqualified machine type name (e.g. `"TrafficLight"`).
    TakeEmits { machine_name: String },
}

#[derive(Debug, Clone)]
pub(super) struct PendingLoweringFact {
    pub(super) hashset_element_ty: Ty,
    pub(super) source_module: Option<String>,
}

/// Declaration, bounds and diagnostic origin of an expression elaborated after
/// numeric inference. The body owns effects even when it is a nested closure.
#[derive(Debug, Clone)]
pub(super) struct ElaborationScope {
    module: Option<String>,
    index: u32,
    source: Option<std::path::PathBuf>,
    declaration: Option<crate::DefId>,
    bounds: Vec<ParamBounds>,
    body: Option<crate::ty::EffectBody>,
    inferred_edge: bool,
}

impl ElaborationScope {
    pub(super) fn capture(checker: &Checker) -> Self {
        Self {
            module: checker.current_module.clone(),
            index: checker.current_module_idx,
            source: checker.current_item_source.clone(),
            declaration: checker.checking_declaration,
            bounds: checker.current_type_param_bounds.clone(),
            body: checker.effect_graph.current_body.clone(),
            inferred_edge: checker.failure_edge_inferred,
        }
    }

    fn swap(&mut self, checker: &mut Checker) {
        use std::mem::swap;
        swap(&mut self.module, &mut checker.current_module);
        swap(&mut self.index, &mut checker.current_module_idx);
        swap(&mut self.source, &mut checker.current_item_source);
        swap(&mut self.declaration, &mut checker.checking_declaration);
        swap(&mut self.bounds, &mut checker.current_type_param_bounds);
        swap(&mut self.body, &mut checker.effect_graph.current_body);
        swap(&mut self.inferred_edge, &mut checker.failure_edge_inferred);
    }

    pub(super) fn with_checker(mut self, checker: &mut Checker, check: impl FnOnce(&mut Checker)) {
        self.swap(checker);
        let errors = checker.errors.len();
        let warnings = checker.warnings.len();
        check(checker);
        let source = checker.current_diagnostic_source_module();
        for diag in checker.errors[errors..]
            .iter_mut()
            .chain(&mut checker.warnings[warnings..])
        {
            if diag.source_module.is_none() || diag.source_module == checker.current_module {
                diag.source_module.clone_from(&source);
            }
        }
        self.swap(checker);
    }
}

/// A `HashMap` key/value admission check deferred until after all inference
/// has settled and every declaration is registered. Recorded by
/// `validate_hashmap_key_value_types`; drained by
/// `finalize_hashmap_admission` in `check_program`.
#[derive(Debug, Clone)]
pub(super) struct DeferredHashMapAdmission {
    pub(super) span: Span,
    pub(super) key_ty: Ty,
    pub(super) val_ty: Ty,
    pub(super) source_module: Option<String>,
    /// Declared bounds for every type parameter in scope at the record site.
    /// Carried verbatim into `finalize_hashmap_admission`'s replayed scope so
    /// a bare key type parameter's bounds (e.g. `K: Hash + Eq`) survive to the
    /// deferred check and decide admission there — the scope is the one
    /// authority; there is no separate abstract-key flag.
    pub(super) type_param_bounds: ParamBounds,
}

/// A map value or set element copy obligation deferred until inference and
/// the enclosing receiver mode are settled.
/// Copying projections, cloning and snapshot iteration share this obligation.
/// Drained with the collection admission checks.
#[derive(Debug, Clone)]
pub(super) struct DeferredCollectionValueCopy {
    /// The callable whose body copies the value.
    pub(super) owner: Option<crate::DefId>,
    pub(super) type_param_bounds: ParamBounds,
    pub(super) span: Span,
    pub(super) val_ty: Ty,
    pub(super) collection: BuiltinType,
    pub(super) operation: String,
    pub(super) source_module: Option<String>,
}

/// A `HashSet` element admission check deferred until after all inference has
/// settled.  Recorded when `validate_hashset_element_type` encounters a
/// `Ty::Var` element (type still in-flight); drained by
/// `finalize_hashset_admission` in `check_program`.
#[derive(Debug, Clone)]
pub(super) struct DeferredHashSetAdmission {
    pub(super) span: Span,
    pub(super) elem_ty: Ty,
    pub(super) source_module: Option<String>,
}

/// A `Vec` element admission check deferred until after all inference has
/// settled. Recorded when `validate_vec_element_type` encounters an element
/// type that still contains an unresolved inference variable; drained by
/// `finalize_vec_admission` in `check_program`.
#[derive(Debug, Clone)]
pub(super) struct DeferredVecAdmission {
    pub(super) span: Span,
    pub(super) elem_ty: Ty,
    pub(super) source_module: Option<String>,
}

/// A built-in value-container clone whose receiver still contains an
/// inference variable at the call site.
///
/// Source-order checking is not execution order: a clone in the first branch
/// visited by the checker can execute after another branch has populated the
/// same container. The receiver must therefore be rechecked for transitive
/// affine payloads after inference has settled.
#[derive(Debug, Clone)]
pub(super) struct DeferredBuiltinCloneAdmission {
    pub(super) span: Span,
    pub(super) receiver_ty: Ty,
    pub(super) source_module: Option<String>,
}

/// An associated type bound by a specific impl receiver and trait application.
#[derive(Debug, Clone)]
pub(super) struct ImplAssociatedType {
    pub(super) ty: Ty,
    pub(super) receiver: Ty,
    pub(super) trait_args: Vec<Ty>,
    pub(super) parameters: Vec<crate::ParamHead>,
}

impl ImplAssociatedType {
    pub(super) fn instantiate(&self, receiver: &Ty, trait_args: Option<&[Ty]>) -> Option<Ty> {
        let variables: Vec<_> = self
            .parameters
            .iter()
            .map(|_| crate::ty::TypeVar::fresh())
            .collect();
        let fresh: HashMap<_, _> = self
            .parameters
            .iter()
            .copied()
            .zip(variables.iter().copied().map(Ty::Var))
            .collect();
        let pattern = self.receiver.substitute_type_params_parallel(&fresh);
        let mut inference = crate::ty::Substitution::new();
        let declared_receiver = match receiver {
            Ty::Generator {
                yields, returns, ..
            } => Ty::generator((**yields).clone(), (**returns).clone()),
            other => other.clone(),
        };
        crate::unify::unify_exact(&mut inference, &pattern, &declared_receiver).ok()?;
        if let Some(args) = trait_args {
            if self.trait_args.len() != args.len() {
                return None;
            }
            for (pattern, actual) in self.trait_args.iter().zip(args) {
                let pattern = pattern.substitute_type_params_parallel(&fresh);
                crate::unify::unify_exact(&mut inference, &pattern, actual).ok()?;
            }
        }
        let instantiated = inference.resolve(&self.ty.substitute_type_params_parallel(&fresh));
        // Keep binders left open by the impl head abstract instead of
        // publishing the temporary variables used to match the impl.
        Some(
            variables
                .into_iter()
                .zip(&self.parameters)
                .fold(instantiated, |ty, (variable, parameter)| {
                    ty.substitute(variable, &Ty::param(*parameter))
                }),
        )
    }
}

/// A type demand in the existing generic instantiation graph.
/// Concrete demands are checked after registration and inference; abstract
/// demands use the same type facts after call-site substitution.
#[derive(Debug, Clone)]
pub(super) struct GenericRequirement {
    pub(super) kind: GenericRequirementKind,
    pub(super) ty: Ty,
    pub(super) owner_type_params: Vec<crate::ParamHead>,
    /// The owner's binders whose written bounds promise `Clone`. A call that
    /// supplies one with no `Clone` is refused for that bound.
    pub(super) clone_params: Vec<crate::ParamHead>,
    pub(super) span: Span,
    pub(super) source_module: Option<String>,
}

impl GenericRequirement {
    /// Every type an instance must fix before the requirement can be decided.
    pub(super) fn types(&self) -> Vec<&Ty> {
        std::iter::once(&self.ty)
            .chain(self.kind.trait_types())
            .collect()
    }
}

impl GenericRequirementKind {
    /// The types that the kind itself names, besides the constrained one.
    pub(super) fn trait_types(&self) -> Vec<&Ty> {
        match self {
            Self::Supertrait { supertrait, .. } => supertrait
                .args
                .iter()
                .chain(supertrait.assoc.iter().map(|(_, ty)| ty))
                .collect(),
            _ => Vec::new(),
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub(super) enum GenericRequirementKind {
    /// `Clone` for a type that has it when its parameters do. A written impl
    /// can satisfy the bound of a parameter without giving a type that holds
    /// one a copy, so each instance proves it again.
    Clone,
    Eq,
    /// An ordering operator whose operand type inference had not settled, and
    /// the bounds in force there.
    Ordering(hew_parser::ast::BinaryOp, ParamBounds),
    MachinePayload(Box<super::machine_normalize::PayloadField>),
    CaptureSnapshot {
        root: String,
        method: Option<crate::DefId>,
    },
    /// A closure that can run again takes this type out of its capture `name`.
    /// `bounded` says a `Clone` bound already promises a copy, so an instance
    /// that fails the bound is refused there.
    CaptureCopy {
        name: String,
        bounded: bool,
    },
    /// The collection operation `operation` copies each of the `part` of its
    /// receiver, whose type this is. `bounded` is as for `CaptureCopy`.
    ElementCopy {
        operation: String,
        part: &'static str,
        bounded: bool,
    },
    ResourceClose,
    /// A value of this type is rendered with `:?` or as a failed `assert`
    /// operand, so each instance needs a structural rendering.
    StructuralRender,
    /// The operand of a structural actor builtin, still an inference variable
    /// where the call was checked: a closure parameter passed to `monitor`,
    /// `link`, `stop` and the like.
    ActorOperand(super::calls::ActorOperand),
    /// An import or offer whose actor is supplied by a generic caller.
    Service(crate::runtime_call::ServiceOp),
    /// A type satisfies a bound whose trait reaches `supertrait`, which
    /// `declaring` lists, and has an impl of `supertrait` of its own that may
    /// apply only conditionally.
    Supertrait {
        declaring: crate::DefId,
        supertrait: TraitRef,
    },
}

/// How an application's callee names the body that runs.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum Dispatch {
    /// The callee is the body.
    Direct,
    /// The callee is a trait method. The receiver and trait arguments in the
    /// substitution select its body once they are concrete.
    Trait,
}

/// A closure body taking a `ty` out of the capture `binding`, where a type
/// parameter decides whether a copy stays behind.
#[derive(Debug, Clone)]
pub(super) struct CaptureTake {
    pub(super) binding: crate::env::TypeBindingId,
    pub(super) ty: Ty,
    pub(super) span: Span,
    pub(super) site: Option<crate::env::CaptureTakeSite>,
}

/// Where a name an arm bound out of a kept enum comes from.
#[derive(Debug, Clone)]
pub(super) struct LentPayload {
    /// The capture, state field or other lent name the arm matched.
    pub(super) owner: crate::env::TypeBindingId,
    /// The matched part of the owner and the arm it is lent to, when the owner
    /// tracks moves out of it.
    pub(super) place: Option<(crate::env::PlacePath, crate::env::LentArmId)>,
    pub(super) ty: Ty,
    /// The arm leaves that bind the name.
    pub(super) leaves: Vec<SpanKey>,
}

/// One generic function call site, recorded so type obligations
/// can be discharged per instantiation.
///
#[derive(Debug, Clone)]
pub(super) struct GenericFnInstantiationSite {
    pub(super) caller: Option<crate::DefId>,
    pub(super) caller_type_params: Vec<crate::ParamHead>,
    pub(super) callee: crate::DefId,
    pub(super) dispatch: Dispatch,
    /// Partial, binder-keyed binding of the callee's type parameters, captured in
    /// the CALLER's terms: inside a generic caller the values may still name the
    /// caller's own parameters, which is what lets
    /// [`Checker::finalize_generic_requirements`] walk generic → generic call
    /// edges from a concrete root instead of stopping at the first hop.
    pub(super) substitution: HashMap<crate::ParamHead, Ty>,
    pub(super) span: Span,
    pub(super) source_module: Option<String>,
}

/// Selected callable and receiver arguments at a generic application site.
#[derive(Clone, Copy)]
pub(super) enum GenericCallee<'a> {
    /// A free or module-qualified function.
    Function { declaration: crate::DefId },
    Method {
        declaration: Option<crate::DefId>,
        type_name: &'a str,
        method: &'a str,
        receiver: MethodReceiver<'a>,
    },
}

#[derive(Clone, Copy)]
pub(super) enum MethodReceiver<'a> {
    /// Nominal arguments for signatures already instantiated on the receiver.
    TypeArguments(&'a [Ty]),
    /// Impl binders opened by trait selection, in declaration order.
    ImplArguments(&'a [Ty]),
}

/// One generic → generic call edge, carrying a partial, binder-keyed
/// substitution in the enclosing generic function's own terms.
///
/// Binder-keyed rather than positional: an impl method's `fn_sigs` type-parameter
/// list interleaves method-level and impl-level parameters (the impl's are
/// appended after the method's during registration), and the two are pinned by
/// different sources at the call site. Binding by identity lets each source
/// contribute what it knows without any positional assumption, and a parameter
/// no source pinned simply stays abstract — which the walk then treats as
/// undischarged rather than silently mis-binding.
#[derive(Debug, Clone)]
pub(super) struct GenericCallEdge {
    pub(super) callee: crate::DefId,
    pub(super) dispatch: Dispatch,
    pub(super) substitution: HashMap<crate::ParamHead, Ty>,
    /// The start and end of the call in its caller's source, when one is
    /// written there.
    pub(super) call: Option<(usize, usize)>,
    /// The call names none of its caller's parameters, so it is an application
    /// of its own. Its caller only counts the instances it reaches.
    pub(super) counted: bool,
}

/// The dependency prefix of a checkpoint's generic requirement discharge.
///
/// A root records its requirements and instantiation sites after the
/// dependencies' own, and no dependency calls a root function, so the root
/// discharges only its own entries against the dependencies' generic demands
/// and call edges.
#[derive(Debug, Default)]
pub(super) struct GenericRequirementMemo {
    /// Dependency demands per owner and dependency instantiation sites, by
    /// the place that recorded them. Finalization itself records demands
    /// after a root's, so a root's entries are not a positional suffix.
    pub(super) requirements: HashMap<Option<crate::DefId>, Vec<GenericRequirementSite>>,
    pub(super) sites: HashSet<GenericInstantiationSiteKey>,
    /// Dependency demands that stay generic, and the call edges reaching them.
    pub(super) generic: HashMap<Option<crate::DefId>, Vec<GenericRequirement>>,
    pub(super) edges: HashMap<crate::DefId, Vec<GenericCallEdge>>,
    /// Receivers the dependency discharge proved for each close method.
    pub(super) checked_receivers: Vec<(crate::DefId, HashSet<crate::ResolvedTy>)>,
}

/// Where a generic requirement was recorded, independent of its inferred type.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(super) struct GenericRequirementSite {
    kind: GenericRequirementKind,
    span: Span,
    source_module: Option<String>,
}

impl GenericRequirementSite {
    pub(super) fn of(requirement: &GenericRequirement) -> Self {
        Self {
            kind: requirement.kind.clone(),
            span: requirement.span.clone(),
            source_module: requirement.source_module.clone(),
        }
    }
}

/// A generic application's callee, enclosing declaration and span.
pub(super) type GenericInstantiationSiteKey = (crate::DefId, Option<crate::DefId>, usize, usize);

impl GenericFnInstantiationSite {
    pub(super) fn key(&self) -> GenericInstantiationSiteKey {
        (self.callee, self.caller, self.span.start, self.span.end)
    }
}

/// One instantiation queued for type-requirement discharge.
#[derive(Debug, Clone)]
pub(super) struct PendingInstantiation {
    pub(super) callee: crate::DefId,
    pub(super) substitution: HashMap<crate::ParamHead, Ty>,
    /// Span and module of the CONCRETE application the diagnostic points at —
    /// carried unchanged along every edge so a nested obligation still reports
    /// where the program pinned the type arguments.
    pub(super) report_span: Span,
    pub(super) report_module: Option<String>,
    /// Reached from an impl that inherits a default rather than from a call,
    /// so it bounds the instances and demands nothing of them.
    pub(super) inherited: bool,
    /// Callee declarations from the concrete root to here, so a chain that
    /// outruns a specialization bound can be named in the diagnostic.
    pub(super) chain: Vec<crate::DefId>,
}

impl PendingLoweringFact {
    pub(super) fn hashset(hashset_element_ty: Ty, source_module: Option<String>) -> Self {
        Self {
            hashset_element_ty,
            source_module,
        }
    }
}

/// The type definitions of one compilation, read by the declaration a type
/// head names.
#[derive(Debug, Clone, Copy)]
pub struct TypeDefView<'a> {
    pub defs: &'a crate::DefTable,
    pub type_defs: &'a HashMap<crate::NominalId, TypeDef>,
    associated_types: &'a super::AssociatedTypeSchemas,
}

impl<'a> TypeDefView<'a> {
    #[must_use]
    pub fn new(
        defs: &'a crate::DefTable,
        type_defs: &'a HashMap<crate::NominalId, TypeDef>,
        associated_types: &'a super::AssociatedTypeSchemas,
    ) -> Self {
        Self {
            defs,
            type_defs,
            associated_types,
        }
    }

    /// The type of a definition's member at one instance.
    #[must_use]
    pub(crate) fn member(self, ty: &Ty, type_params: &[crate::ParamHead], args: &[Ty]) -> Ty {
        let bindings = type_params
            .iter()
            .copied()
            .zip(args.iter().cloned())
            .collect();
        self.associated_types.instantiate_stored(ty, &bindings)
    }

    /// The definition of the declaration `head` names.
    #[must_use]
    pub fn of(self, head: crate::TypeHead) -> Option<&'a TypeDef> {
        self.type_defs.get(&head.declaration(self.defs)?)
    }

    /// The definition of the named type `ty`.
    #[must_use]
    pub fn of_ty(self, ty: &Ty) -> Option<&'a TypeDef> {
        self.of(ty.head()?)
    }

    /// A view over hand-built fixture definitions, keyed by
    /// [`crate::NominalId::for_test`] identities.
    #[cfg(any(test, feature = "test"))]
    #[doc(hidden)]
    #[must_use]
    pub fn for_test(type_defs: &'a HashMap<crate::NominalId, TypeDef>) -> Self {
        static TABLE: std::sync::OnceLock<(crate::DefTable, super::AssociatedTypeSchemas)> =
            std::sync::OnceLock::new();
        let (defs, associated_types) = TABLE.get_or_init(Default::default);
        Self {
            defs,
            type_defs,
            associated_types,
        }
    }
}

/// The function signatures of one compilation, read by declaration.
#[derive(Debug, Clone, Copy)]
pub struct FnSigView<'a> {
    pub sigs: &'a HashMap<crate::DefId, FnSig>,
    defs: &'a crate::DefTable,
    pub(crate) dispatch: &'a super::dispatch_table::DispatchTable,
}

impl<'a> FnSigView<'a> {
    #[must_use]
    pub fn new(
        defs: &'a crate::DefTable,
        sigs: &'a HashMap<crate::DefId, FnSig>,
        dispatch: &'a super::dispatch_table::DispatchTable,
    ) -> Self {
        Self {
            sigs,
            defs,
            dispatch,
        }
    }

    /// The signature of a declaration.
    #[must_use]
    pub fn of(self, declaration: crate::DefId) -> Option<&'a FnSig> {
        self.sigs.get(&declaration)
    }

    /// Find a declaration by its presentation in a test fixture: its path, a
    /// compiler callable's name, or `Receiver::method` for an impl method.
    #[cfg(any(test, feature = "test"))]
    #[doc(hidden)]
    #[must_use]
    pub fn test_declaration(self, path: &str) -> Option<crate::DefId> {
        self.defs
            .builtin_callables()
            .find_map(|(name, id)| (name.as_str() == path).then_some(id))
            .filter(|id| self.sigs.contains_key(id))
            .or_else(|| {
                self.sigs.iter().find_map(|(id, signature)| {
                    let method = signature.impl_method.as_ref();
                    let named = method
                        .and_then(|method| Some((method.receiver?, method)))
                        .is_some_and(|(receiver, method)| {
                            path.strip_prefix(self.defs.path(receiver))
                                .and_then(|rest| rest.strip_prefix("::"))
                                == Some(method.name.as_str())
                        });
                    let declared =
                        !self.defs.is_builtin_callable(*id) && self.defs.path(*id) == path;
                    (named || declared).then_some(*id)
                })
            })
    }

    /// Find a signature by its presentation in a test fixture.
    #[cfg(any(test, feature = "test"))]
    #[doc(hidden)]
    #[must_use]
    pub fn test_entry(self, path: &str) -> Option<&'a FnSig> {
        self.of(self.test_declaration(path)?)
    }

    #[cfg(any(test, feature = "test"))]
    #[must_use]
    pub fn contains(self, key: &str) -> bool {
        self.test_entry(key).is_some()
    }

    /// Every spelled key with its signature.
    pub fn entries(self) -> impl Iterator<Item = (&'a str, &'a FnSig)> + 'a {
        self.sigs
            .iter()
            .filter(move |(id, _)| !self.defs.is_builtin_callable(**id))
            .map(move |(id, sig)| (self.defs.path(*id), sig))
            .chain(
                self.builtin_entries()
                    .map(|(name, sig)| (name.as_str(), sig)),
            )
    }

    /// Compiler callable names with their declaration signatures.
    pub fn builtin_entries(self) -> impl Iterator<Item = (Symbol, &'a FnSig)> + 'a {
        self.defs
            .builtin_callables()
            .filter_map(move |(name, id)| Some((name, self.of(id)?)))
    }
}

#[cfg(any(test, feature = "test"))]
impl<Q: AsRef<str> + ?Sized> std::ops::Index<&Q> for FnSigView<'_> {
    type Output = FnSig;

    /// The signature a key spells.
    ///
    /// # Panics
    ///
    /// When no signature answers to the key.
    fn index(&self, key: &Q) -> &FnSig {
        let key = key.as_ref();
        self.test_entry(key)
            .unwrap_or_else(|| panic!("no signature answers to `{key}`"))
    }
}

/// Hand-built signatures keyed by fixture declarations, for tests of the
/// functions that read a [`FnSigView`].
#[cfg(any(test, feature = "test"))]
#[doc(hidden)]
#[derive(Debug, Default)]
pub struct FnSigFixture {
    sigs: HashMap<crate::DefId, FnSig>,
    defs: crate::DefTable,
}

#[cfg(any(test, feature = "test"))]
impl FnSigFixture {
    #[must_use]
    pub fn new(sigs: impl IntoIterator<Item = (String, FnSig)>) -> Self {
        let mut fixture = Self::default();
        for (key, sig) in sigs {
            let declaration = fixture.defs.mint_for_test(key);
            fixture.sigs.insert(declaration, sig);
        }
        fixture
    }

    #[must_use]
    pub fn view(&self) -> FnSigView<'_> {
        static NO_DISPATCH: std::sync::LazyLock<super::dispatch_table::DispatchTable> =
            std::sync::LazyLock::new(super::dispatch_table::DispatchTable::default);
        FnSigView::new(&self.defs, &self.sigs, &NO_DISPATCH)
    }

    /// The signature tables of a hand-built
    /// [`TypeCheckOutput`].
    #[must_use]
    pub fn into_parts(
        self,
    ) -> (
        HashMap<crate::DefId, FnSig>,
        std::sync::Arc<crate::DefTable>,
    ) {
        (self.sigs, std::sync::Arc::new(self.defs))
    }
}

#[derive(Debug, Clone)]
pub struct TypeDef {
    pub kind: TypeDefKind,
    pub name: String,
    pub type_params: Vec<crate::ParamHead>,
    pub bounds: ParamBounds,
    pub fields: HashMap<String, Ty>,
    /// Field names in **declaration order** (source order as written by the user).
    ///
    /// This is the canonical ordering used by codegen (MIR `RecordLayout.field_tys`,
    /// HIR `RecordLayout.fields`) and by hash-thunk emitters (C-3+).  Layout
    /// computations that must agree with the binary ABI — such as
    /// `compute_copy_record_layout` — walk this Vec rather than sorting
    /// `fields.keys()` alphabetically.
    ///
    /// Populated in `registration.rs` for `record`, `type`/struct, `actor`, and
    /// `wire` declarations.  Left empty (`vec![]`) for synthetic / builtin `TypeDef`s
    /// that have no user-visible field ordering (pure-method types, enum companions,
    /// machine types, etc.) and for `TypeDef`s whose field set is already empty.
    pub field_order: Vec<String>,
    pub variants: HashMap<String, VariantDef>,
    /// Indexed internal payload initializers, retained with their variant owner.
    pub implicit_variant_fields: HashMap<String, Vec<hew_parser::ast::ImplicitVariantField>>,
    pub methods: HashMap<String, FnSig>,
    pub doc_comment: Option<String>,
    pub is_indirect: bool,
}

#[derive(Debug, Clone)]
pub struct TypeAliasDef {
    pub declaration: crate::DefId,
    pub type_params: Vec<crate::ParamHead>,
    pub target: Ty,
    pub source_module: Option<String>,
    pub file_index: u32,
}

impl TypeAliasDef {
    pub(crate) fn instantiate(&self, args: &[Ty]) -> Option<Ty> {
        if self.type_params.len() != args.len() {
            return None;
        }
        let substitutions = self
            .type_params
            .iter()
            .copied()
            .zip(args.iter().cloned())
            .collect();
        Some(self.target.substitute_type_params_parallel(&substitutions))
    }
}

#[derive(Debug, Clone)]
pub struct ResolvedTraitDefault {
    pub trait_id: crate::DefId,
    pub method_id: crate::DefId,
    pub method: TraitMethod,
    pub source_module: Option<String>,
    pub file_index: u32,
}

#[derive(Debug, Clone)]
pub(super) struct TraitInfo {
    pub(super) source_module: Option<String>,
    pub(super) file_index: u32,
    pub(super) methods: Vec<TraitMethod>,
    pub(super) associated_types: Vec<TraitAssociatedTypeInfo>,
    pub(super) type_params: Vec<crate::ParamHead>,
    /// Bounds declared on the trait's own type parameters
    /// (`trait K<T: Display>`). The trait's bodies rely on them, and every
    /// impl's trait arguments must satisfy them.
    pub(super) bounds: ParamBounds,
}

#[derive(Debug, Clone)]
pub(super) struct TraitAssociatedTypeInfo {
    pub(super) name: String,
    /// Trait bounds declared on this associated type (`type Out: Display`),
    /// resolved where the trait declares them. Enforced at impl registration:
    /// an impl's `type Out = X` must supply an `X` satisfying every bound.
    pub(super) bounds: Vec<TraitRef>,
    pub(super) default: Option<Spanned<TypeExpr>>,
    /// Span of the `type Bar` declaration in the trait body.
    pub(super) span: Span,
}

#[derive(Debug, Clone)]
pub(super) struct ImplAliasScope {
    pub(super) span: Span,
    pub(super) entries: HashMap<String, ImplAliasEntry>,
    pub(super) missing_reported: HashSet<String>,
    pub(super) report_missing: bool,
}

#[derive(Debug, Clone)]
pub(super) struct ImplAliasEntry {
    pub(super) expr: Spanned<TypeExpr>,
    pub(super) resolved: Option<Ty>,
    pub(super) resolving: bool,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum VariantDef {
    Unit,
    Tuple(Vec<Ty>),
    Struct(Vec<(String, Ty)>),
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum TypeDefKind {
    Struct,
    Enum,
    Actor,
    Supervisor,
    Machine,
    /// Immutable value-type record declared with the `record` keyword.
    ///
    /// Named-field form: `type Point { x: int, y: int }`.
    /// Tuple form: `record UserId(int)` — constructor registered as `fn_sig`;
    /// fields map is empty (no `.0`/`.1` access; positional destructuring only).
    Record,
}

/// How a mutable method acquires the caller's receiver before evaluation.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub enum ReceiverUpdate {
    /// Transfer the receiver to the method and replace it on normal return.
    #[default]
    Replace,
    /// Evaluate an independent copy; retain the original until normal return.
    Staged,
}

/// Declaration provenance retained on an impl method's resolved signature.
/// Signatures keep return and receiver-ownership facts; this identifies the
/// declaring method and nominal independently of lexical import spellings.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ImplMethodProvenance {
    pub declaration: crate::DefId,
    /// The exact trait declaration and method implemented by this body.
    pub trait_method: Option<(crate::DefId, crate::DefId)>,
    /// Nominal declaration, absent for primitive receiver types.
    pub receiver: Option<crate::DefId>,
    /// Resolved impl receiver arguments and the binders they instantiate.
    pub receiver_args: Vec<Ty>,
    pub receiver_parameters: Vec<crate::ParamHead>,
    pub name: String,
    pub is_inherent: bool,
    pub span: Span,
    /// The written `#[on(kind)]` attribute: its kind and span.
    pub on_hook: Option<(String, Span)>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
#[allow(
    clippy::struct_excessive_bools,
    reason = "FnSig is the canonical fn-signature record; each bool encodes \
              a distinct cross-cutting attribute (mutable/consuming receiver) \
              that downstream passes need to query individually — collapsing into \
              an enum would force per-flag enum-variant matches at every read site"
)]
pub struct FnSig {
    /// The installed standard library declares this operation deadline-aware.
    pub io_timeout: bool,
    /// A written return hole is owned by the function body and shared by its callers.
    pub inferred_return: bool,
    /// Declaration-owned computations for omitted arguments, aligned with `params`.
    pub param_defaults: Vec<Option<DefaultArgumentProvider>>,
    pub impl_method: Option<ImplMethodProvenance>,
    pub type_params: Vec<crate::ParamHead>,
    /// The trait bounds on `type_params`, associated-type bindings included.
    pub bounds: ParamBounds,
    /// Bounds the enclosing impl places on the receiver's type arguments
    /// (`impl<T, E: Display> Result<T, E>`), instantiated for one receiver.
    /// A call enforces them where it is checked.
    pub receiver_obligations: Vec<ReceiverObligation>,
    /// For a trait default an impl inherits, the receiver and the trait that
    /// declares the default: its body assumes the receiver satisfies that
    /// trait's supertraits, so each call proves them of the receiver.
    pub default_supertraits: Option<ReceiverObligation>,
    pub param_names: Vec<String>,
    pub params: Vec<crate::CallableParameter<Ty>>,
    pub return_type: Ty,
    pub doc_comment: Option<String>,
    /// Structured `#[extern_symbol("…")]` attribute attached to the
    /// declaration that produced this signature, if any.
    ///
    /// Populated by the registration pass at FnSig-ingest time from
    /// the `attributes` slot on [`hew_parser::ast::ExternFnDecl`] /
    /// [`hew_parser::ast::FnDecl`] when the parser recorded an
    /// `extern_symbol` attribute. The parser's attachment validation
    /// already rejects the attribute at invalid positions (free fn,
    /// actor, trait fn, type-decl method), so reaching this field
    /// means the declaration is a valid attachment site (`extern "C"`
    /// fn or `impl` method).
    ///
    /// This field records the parsed template for source-derived FFI dispatch.
    ///
    /// `None` for every signature that does not carry the attribute.
    pub extern_symbol: Option<crate::extern_symbol::ExternSymbolSpec>,
    /// `true` iff this signature was declared with a mutable receiver
    /// (`fn next(var self)`).
    ///
    /// Populated by the registration pass when the first parameter is a
    /// receiver (`Param::is_receiver`, published from the `self` token) AND `param.is_mutable` is
    /// set. Consumed by the method-dispatch site to enforce that the call
    /// receiver is a `var`-bound binding (mirrors the precedent in
    /// `methods.rs::step`).
    ///
    /// Default `false` for every signature without a receiver, for
    /// signatures whose receiver was declared by-value, and for free
    /// functions whose first parameter happens to be named `self`.
    pub requires_mutable_receiver: bool,
    /// `true` for an associated function: declared in a type body, impl or
    /// trait without a `self` receiver. It is called through its type
    /// (`Point.origin()`); a dot call on a value never reaches it.
    pub associated: bool,
    pub receiver_update: ReceiverUpdate,
    /// `true` iff this signature was declared with a `consume self` receiver
    /// (the terminal single-consume surface: `fn build(consume self) -> T`, a
    /// `#[linear]` type's consuming method).
    ///
    /// Populated by the registration pass from [`hew_parser::ast::FnDecl`]'s
    /// `consumes_self` flag. This is the single authority for whether a
    /// selected method call consumes its receiver (marking the receiver moved
    /// and setting `consumes_receiver` on the call rewrite). Distinct from
    /// `requires_mutable_receiver` — a consuming receiver is an ownership-move
    /// (`by-value self`), never an in-place mutation (`var self`); the two are
    /// mutually exclusive on a single receiver.
    ///
    /// Default `false` for every signature without a consuming receiver.
    pub consumes_receiver: bool,
    /// `true` iff this `fn_sig` was registered for a builtin enum variant
    /// (e.g. `LookupError::NotFound`, `SendError::Timeout`).
    ///
    /// When a user-declared enum variant shares the same bare name as a
    /// builtin variant, `fn_sigs` can only hold one entry for that bare
    /// name.  Marking the builtin entry lets the resolution pass prefer any
    /// locally-declared user variant that shadows it (local-shadows-global
    /// rule — local-shadows-global).
    ///
    /// Default `false` for every non-builtin-variant signature.
    pub is_builtin_variant: bool,
    /// `true` for a C variadic `extern` declaration (`fn printf(fmt: *const
    /// u8, ...) -> i32;`). A call supplies `params` and then any number of
    /// C scalar or pointer arguments, which take C's default argument
    /// promotions.
    pub variadic: bool,
}

/// An ordinary function body checked in the parameter declaration's scope.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct DefaultArgumentProvider {
    pub declaration: crate::DefId,
    /// Arguments in the signature's binder context, not the caller's names.
    pub type_args: Vec<Ty>,
    pub associated: bool,
}

/// One omitted argument, checked as an ordinary call to its provider.
#[derive(Debug, Clone)]
pub struct CheckedDefaultArgument {
    pub slot: usize,
    pub target: super::CallTarget,
    pub span: Span,
}

/// One impl-level bound on a receiver type argument: `param` of the impl is
/// instantiated to `arg` for this receiver and must satisfy `bound`.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ReceiverObligation {
    pub param: crate::ParamHead,
    pub arg: Ty,
    pub bound: TraitRef,
}

impl Default for FnSig {
    fn default() -> Self {
        Self {
            io_timeout: false,
            inferred_return: false,
            param_defaults: Vec::new(),
            impl_method: None,
            type_params: vec![],
            bounds: ParamBounds::default(),
            receiver_obligations: vec![],
            default_supertraits: None,
            param_names: vec![],
            params: vec![],
            return_type: Ty::Unit,
            doc_comment: None,
            extern_symbol: None,
            requires_mutable_receiver: false,
            associated: false,
            receiver_update: ReceiverUpdate::Replace,
            consumes_receiver: false,
            is_builtin_variant: false,
            variadic: false,
        }
    }
}

/// The target and trait arguments of one declared `impl Trait<Args> for Target`, with
/// the impl's own binders they may mention.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(super) struct TraitImplArgs {
    /// An impl can supply conformance without writing a single method.
    pub(super) provider: Option<crate::ModuleId>,
    /// The impl's target as written, binders included.
    pub(super) target: Ty,
    pub(super) args: Vec<Ty>,
    pub(super) params: Vec<crate::ParamHead>,
    /// Trait method slot to the body defined by this impl.
    pub(super) methods: HashMap<crate::type_facts::ImplMethodSlot, crate::DefId>,
    /// Bounds declared by the impl, independent of any method's constraints.
    pub(super) bounds: ParamBounds,
}

/// What to write when an operator trait refuses an `instant`: its operators mix
/// types, and those traits return the type of their operands.
pub(super) const INSTANT_OPERATOR_HELP: &str =
    "write the operator where the type is `instant`: `instant - instant` gives a `duration`, \
     and `instant + duration` and `instant - duration` give an `instant`";

impl TraitImplArgs {
    pub(super) fn overlaps(&self, other: &Self) -> bool {
        if self.args.len() != other.args.len() {
            return false;
        }
        let fresh = |head: &Self| {
            let parameters = head
                .params
                .iter()
                .copied()
                .map(|parameter| (parameter, Ty::Var(TypeVar::fresh())))
                .collect();
            std::iter::once(head.target.clone())
                .chain(head.args.iter().cloned())
                .map(|ty| ty.substitute_type_params_parallel(&parameters))
                .collect::<Vec<_>>()
        };
        let mut inference = Substitution::new();
        fresh(self)
            .iter()
            .zip(fresh(other))
            .all(|(left, right)| crate::unify::unify_exact(&mut inference, left, &right).is_ok())
    }

    pub(super) fn same_head(&self, other: &Self) -> bool {
        if self.params.len() != other.params.len() {
            return false;
        }
        let substitutions = self
            .params
            .iter()
            .copied()
            .zip(other.params.iter().copied().map(Ty::param))
            .collect();
        self.target.substitute_type_params_parallel(&substitutions) == other.target
            && self
                .args
                .iter()
                .map(|arg| arg.substitute_type_params_parallel(&substitutions))
                .eq(other.args.iter().cloned())
    }
}

/// Implicit prelude implementations remain overridable by explicit source.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum SourceImplOrigin {
    Prelude,
    Source,
}

/// Source provenance for impl admission, separate from conformance and dispatch.
#[derive(Debug, Clone)]
pub(super) struct SourceImplDeclaration {
    pub(super) declaration: crate::DefId,
    pub(super) origin: SourceImplOrigin,
    pub(super) head: TraitImplArgs,
    pub(super) methods: HashMap<Symbol, Span>,
    pub(super) source_module: Option<String>,
}

#[derive(Debug, Clone)]
pub(super) struct PrimitiveTraitMethod {
    pub(super) receiver: Ty,
    pub(super) signature: FnSig,
    pub(super) origin: SourceImplOrigin,
}

/// A trait a generic binder is bounded by, resolved once where the bound is
/// written: `F: From<Low>`, `I: Iterator<Item = A>`, `T: Send`.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct TraitRef {
    /// The declared trait, or the sourceless row of a compiler predicate.
    pub trait_id: crate::DefId,
    /// Positional trait arguments (`Low` in `From<Low>`).
    pub args: Vec<Ty>,
    /// Associated-type bindings (`Item = A`), in written order.
    pub assoc: Vec<(Symbol, Ty)>,
}

impl TraitRef {
    /// A bound naming `trait_id` with no arguments or bindings.
    #[must_use]
    pub fn bare(trait_id: crate::DefId) -> Self {
        Self {
            trait_id,
            args: Vec::new(),
            assoc: Vec::new(),
        }
    }

    pub(super) fn from_object_bound(bound: &crate::TraitObjectBound) -> Option<Self> {
        Some(Self {
            trait_id: bound.trait_id?,
            args: bound.args.clone(),
            assoc: bound
                .assoc_bindings
                .iter()
                .map(|(name, ty)| (Symbol::intern(name), ty.clone()))
                .collect(),
        })
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum TraitProofKind {
    DeclaredImpl,
    Conformance,
}

/// The trait bounds of generic binders, by binder.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct ParamBounds(Vec<(crate::TypeParamId, TraitRef)>);

impl ParamBounds {
    /// Bound `param` by `bound`, once.
    pub fn push(&mut self, param: crate::TypeParamId, bound: TraitRef) {
        if !self
            .0
            .iter()
            .any(|(existing, known)| *existing == param && *known == bound)
        {
            self.0.push((param, bound));
        }
    }

    /// Add every bound of `other`.
    pub fn extend(&mut self, other: &Self) {
        for (param, bound) in &other.0 {
            self.push(*param, bound.clone());
        }
    }

    /// The bounds on `param`, in written order.
    pub fn of(&self, param: crate::TypeParamId) -> impl Iterator<Item = &TraitRef> {
        self.0
            .iter()
            .filter(move |(owner, _)| *owner == param)
            .map(|(_, bound)| bound)
    }

    #[must_use]
    pub fn is_empty(&self) -> bool {
        self.0.is_empty()
    }

    pub fn iter(&self) -> impl Iterator<Item = &(crate::TypeParamId, TraitRef)> {
        self.0.iter()
    }

    /// Keep only the bounds `keep` accepts.
    pub fn retain(&mut self, mut keep: impl FnMut(crate::TypeParamId, &TraitRef) -> bool) {
        self.0.retain(|(param, bound)| keep(*param, bound));
    }

    /// Apply `map` to every bound's types.
    #[must_use]
    pub fn map_types(&self, map: impl Fn(&Ty) -> Ty) -> Self {
        Self(
            self.0
                .iter()
                .map(|(param, bound)| {
                    (
                        *param,
                        TraitRef {
                            trait_id: bound.trait_id,
                            args: bound.args.iter().map(&map).collect(),
                            assoc: bound
                                .assoc
                                .iter()
                                .map(|(name, ty)| (*name, map(ty)))
                                .collect(),
                        },
                    )
                })
                .collect(),
        )
    }
}

#[derive(Debug, Clone)]
pub(super) struct DeferredInferenceHole {
    pub(super) span: Span,
    pub(super) context: String,
    pub(super) hole_vars: Vec<TypeVar>,
    /// Diagnostic routing token captured while the source item was active.
    pub(super) source_module: Option<String>,
}

/// A negation whose operand type was still an inference variable when the
/// expression was checked; an unsigned resolution is refused after inference.
#[derive(Debug, Clone)]
pub(super) struct DeferredNegateCheck {
    pub(super) span: Span,
    pub(super) operand: Ty,
    /// Diagnostic routing token captured while the source item was active.
    pub(super) source_module: Option<String>,
}

/// A range whose bound types were still inference variables when the range
/// was checked; the first bound to settle on a non-integer is refused after
/// inference.
#[derive(Debug, Clone)]
pub(super) struct DeferredRangeBoundCheck {
    pub(super) bounds: Vec<(Ty, Span)>,
    /// Diagnostic routing token captured while the source item was active.
    pub(super) source_module: Option<String>,
}

#[derive(Debug, Clone)]
pub(super) struct DeferredCastCheck {
    pub(super) span: Span,
    pub(super) actual: Ty,
    pub(super) target: Ty,
    pub(super) target_hole_vars: Vec<TypeVar>,
    /// Diagnostic routing token captured while the source item was active.
    pub(super) source_module: Option<String>,
}

/// An `is` value comparison whose operand types were still inference
/// variables when the expression was checked.
///
/// A closure's parameter types are fresh variables while its body is checked
/// and only settle when a call site unifies them, so `|a, b| a is b` cannot be
/// decided in place. The obligation is re-run once inference has settled
/// (`Checker::report_unresolved_inference_holes`), which is what keeps
/// `is_identity_capable` the total authority for the allowance set instead of
/// letting an inferred operand fall through to the codegen front's span-less
/// backstop.
#[derive(Debug, Clone)]
pub(super) struct DeferredIsCheck {
    pub(super) span: Span,
    pub(super) lhs_span: Span,
    pub(super) lhs_ty: Ty,
    pub(super) rhs_span: Span,
    pub(super) rhs_ty: Ty,
    /// Diagnostic routing token captured while the source item was active.
    pub(super) source_module: Option<String>,
}

#[derive(Debug, Clone)]
pub(super) struct DeferredMonomorphicSite {
    pub(super) span: Span,
    pub(super) context: String,
    pub(super) ty: Ty,
    pub(super) more_specific_hole_vars: Vec<TypeVar>,
    /// Diagnostic routing token captured while the source item was active.
    pub(super) source_module: Option<String>,
}

/// A format module `encode`/`decode` call whose value type was still unsettled
/// when the call was checked. It is recorded, or refused, once inference and
/// literal defaulting settle.
#[derive(Debug, Clone)]
pub(super) struct DeferredWireCodec {
    pub(super) key: SpanKey,
    pub(super) span: Span,
    pub(super) source_module: Option<String>,
    pub(super) codec: Codec,
    pub(super) value_ty: Ty,
}

#[derive(Debug, Clone)]
pub(super) struct DeferredBoundCheck {
    /// The callable whose body makes the call, which owes what the bound
    /// leaves for each instantiation.
    pub(super) owner: Option<crate::DefId>,
    pub(super) type_param: crate::ParamHead,
    pub(super) bounds: Vec<TraitRef>,
    pub(super) type_arg: Ty,
    pub(super) span: Span,
    pub(super) module_idx: u32,
    pub(super) source_module: Option<String>,
    pub(super) send_operands: Vec<super::effects::SendOperand>,
    /// The bounds in force at the call, so a type argument that settles to
    /// the caller's own binder is checked against the caller's bounds.
    pub(super) scope_bounds: ParamBounds,
    /// The method whose impl-level bound this is, named in the diagnostic.
    pub(super) required_by: Option<String>,
}

/// Result of resolving a bare actor reference (`spawn Account { ... }`, or the
/// bare name carried by `Account`'s own actor-handle type) against the
/// local-first identity policy.
///
/// The declaration selected for a bare spawn target, or the candidate
/// modules needed for an ambiguity diagnostic.
#[derive(Debug, Clone)]
pub(super) enum BareActorResolution {
    Resolved(crate::NominalId),
    Ambiguous(Vec<String>),
    Unknown,
}

/// The main type checker.
#[derive(Debug)]
#[expect(
    clippy::struct_excessive_bools,
    reason = "checker state flags are independent booleans"
)]
pub struct Checker {
    /// The current admitted graph epoch; replaced only before graph registration.
    pub(super) file_span_indices: std::sync::Arc<hew_parser::module::FileSpanIndices>,
    pub(super) expansions: std::sync::Arc<hew_parser::macro_syntax::ExpansionMap>,
    pub(super) input_references: HashMap<SpanKey, crate::compile_time::InputReference>,
    pub(super) input_provider: Option<std::sync::Arc<dyn crate::compile_time::InputProvider>>,
    pub(super) compile_time_values: HashMap<SpanKey, crate::compile_time::ConstantValue>,
    /// Exact declarations whose values require an explicit disposition.
    pub(super) must_use_types: HashSet<crate::DefId>,
    pub(super) env: TypeEnv,
    pub(super) subst: Substitution,
    pub(super) registry: TraitRegistry,
    pub(super) module_registry: ModuleRegistry,
    pub(super) errors: Vec<TypeError>,
    pub(super) warnings: Vec<TypeError>,
    /// Checker-side accumulator for [`TypeCheckOutput::user_clone_record_seeds`].
    pub(super) user_clone_record_seeds: Vec<String>,
    pub(super) expr_types: HashMap<SpanKey, Ty>,
    pub(super) binding_types: HashMap<TypeBindingId, (Ty, Option<String>)>,
    pub(super) annotation_types: HashMap<SpanKey, (Ty, Option<String>)>,
    pub(super) interpolation_display_types: HashMap<SpanKey, Ty>,
    pub(super) unrendered_assertion_operands: HashSet<SpanKey>,
    /// Declaration instances already proven to render under `:?`, so each
    /// is walked once per check however many paths reach it.
    pub(super) structurally_rendered: HashSet<Ty>,
    /// Declaration instances the structural render walk has entered.
    pub(super) structural_render_visits: usize,
    /// Checker-side accumulator for [`TypeCheckOutput::unbounded_stops`].
    pub(super) unbounded_stops: HashSet<SpanKey>,
    /// Checker-side accumulator for
    /// [`TypeCheckOutput::user_comparison_dispatch`].
    pub(super) user_comparison_dispatch: HashMap<SpanKey, UserComparisonDispatch>,
    pub(super) arithmetic_dispatch: HashMap<SpanKey, ArithmeticDispatch>,
    pub(super) numeric_operand_coercions: HashMap<SpanKey, Ty>,
    /// Declaring provenance for attributed methods, keyed by the selected
    /// source declaration so lexical and canonical aliases share one fact.
    pub(super) extern_method_origins: HashMap<crate::DefId, (Option<String>, bool)>,
    /// Declared C-boundary signatures for the `#[extern_symbol]` methods this
    /// unit dispatched, keyed by source declaration identity.
    pub(super) extern_method_signatures: HashMap<(crate::DefId, String), ExternMethodSignature>,
    /// Origin override used only while registering compiler-embedded stdlib
    /// source; unlike `current_module`, it never changes lookup keys.
    pub(super) registration_origin_module: Option<String>,
    /// Exact module owners whose source path was selected by the canonical
    /// stdlib search-path authority for this check. A `std.*` spelling alone
    /// is not trusted: user packages may use the same path.
    pub(super) canonical_std_module_sources: HashSet<String>,
    /// Physical files the frontend read verbatim from the embedded std.
    pub(super) embedded_std_files: HashSet<std::path::PathBuf>,
    /// Graph modules whose resolved source is the canonical std below the
    /// compilation's std roots; published to lowering as
    /// [`TypeCheckOutput::canonical_std_modules`].
    pub(super) canonical_std_graph_modules: HashSet<hew_parser::module::ModulePath>,
    /// Whether the module currently being registered comes from a canonical
    /// `std/` source file. Never true for the root module or user modules, even
    /// if a user module spells itself `std.*`.
    pub(super) current_module_is_canonical_std: bool,
    /// Source files assembled into each module of this check's graph.
    ///
    /// A directory module owns its primary file plus every peer `.hew` file in
    /// that directory, so importing both `std.net.http.codec` and its
    /// `request` peer registers one declaration under two owners. This map
    /// is what lets a consumer prove that relation from the graph rather than
    /// guessing it from the two owner spellings.
    pub(super) module_source_paths: HashMap<String, Vec<std::path::PathBuf>>,
    /// Per-item defining source file for each graph module (parallel to the
    /// module's items), captured from `ModuleGraph::item_sources` at
    /// `check_program` entry. Item spans are file-relative byte offsets with
    /// no file identity, so this table is the sole sound authority for "which
    /// file declared item N of directory module M".
    pub(super) module_item_sources: HashMap<String, Vec<std::path::PathBuf>>,
    /// Defining source file of the item currently being registered or checked.
    /// Per-item attribution wins for directory modules; their primary source
    /// is the fail-closed fallback when no item table was recorded. `None` for
    /// root items and source-less hand-built graphs.
    pub(super) current_item_source: Option<std::path::PathBuf>,
    /// Source-order discriminator used only for source-less AST inventories
    /// whose top-level declarations all carry the synthetic `0..0` span.
    pub(super) current_item_ordinal: usize,
    /// Exact source occurrence selected as process entry by a file frontend.
    pub(super) entry_selection: Option<crate::DeclarationOccurrence>,
    /// Explicit test mode, with selected root functions in discovery order.
    pub(super) test_entry_selections: Option<Vec<crate::DeclarationOccurrence>>,
    /// Source module whose tests a file frontend selected before graph rewriting.
    pub(super) test_entry_module: Option<hew_parser::module::ModulePath>,
    /// Type names declared per source FILE (populated during type
    /// collection from per-item attribution). This is the lexical authority
    /// behind extern-signature nominal identity: a bare name in an extern
    /// signature declared in the item's own file — or in exactly one sibling
    /// file of its module — resolves to that FILE's minted identity, so the
    /// same declaration reached through peer assembly and through a direct
    /// submodule import compares equal by identity.
    pub(super) file_type_decls: HashMap<std::path::PathBuf, HashSet<String>>,
    /// Canonical stdlib owners compiled as the root source unit itself. This
    /// is narrower than `canonical_std_module_sources`, which also contains
    /// imported stdlib modules in an ordinary user program.
    pub(super) canonical_std_root_sources: HashSet<String>,
    /// Protected-prelude declarations already rejected in this check, keyed by
    /// their declaring module and source name. Module-graph pre-registration
    /// and later import publication can encounter the same declaration; this
    /// keeps that one source error from being emitted twice.
    pub(super) protected_prelude_declaration_collisions: HashSet<(Option<String>, String)>,
    /// Checker-side accumulator for
    /// [`TypeCheckOutput::actor_self_state_fields`].
    pub(super) actor_self_state_fields: HashSet<SpanKey>,
    /// [`TypeCheckOutput::moves_after_arguments`].
    pub(super) moves_after_arguments: HashSet<SpanKey>,
    /// See [`TypeCheckOutput::actor_deferred_field_decls`].
    pub(super) actor_deferred_field_decls: HashSet<SpanKey>,
    /// See [`TypeCheckOutput::first_stores`].
    pub(super) first_stores: HashSet<SpanKey>,
    /// Deferred field names per actor identity, in declaration order,
    /// decided at registration from the init body's assignment targets.
    pub(super) actor_deferred_fields: HashMap<String, Vec<String>>,
    /// Whether the body being checked is an actor `init`, where a `return`
    /// must leave every deferred field initialized.
    pub(super) checking_actor_init: bool,
    pub(super) for_loop_plans: HashMap<SpanKey, CheckedForLoop>,
    /// See [`TypeCheckOutput::borrowed_element_index_reads`].
    pub(super) borrowed_element_index_reads: HashSet<SpanKey>,
    /// See [`TypeCheckOutput::borrowed_element_option_reads`].
    pub(super) borrowed_element_option_reads: HashSet<SpanKey>,
    pub(super) is_type_patterns: HashMap<SpanKey, Ty>,
    pub(super) expr_type_source_modules: HashMap<SpanKey, Option<String>>,
    pub(super) method_call_receiver_kinds: HashMap<SpanKey, MethodCallReceiverKind>,
    pub(super) method_call_discharges_receiver: HashSet<SpanKey>,
    /// See [`TypeCheckOutput::trait_qualified_calls`].
    pub(super) trait_qualified_calls: HashSet<SpanKey>,
    /// Checker-owned `#[resource]` close authority (`NominalId -> DefId`).
    pub(super) resource_close: HashMap<crate::NominalId, crate::DefId>,
    /// Checker-owned `#[linear]` abandonment authority (`NominalId -> DefId`).
    pub(super) linear_abandon: HashMap<crate::NominalId, crate::DefId>,
    /// Source extern declarations retained until the output boundary, where
    /// they are joined to the generated FFI ownership graph.
    pub(super) source_extern_declarations: Vec<SourceExternDeclaration>,
    pub(super) pending_offloads: Vec<PendingOffload>,
    /// Direct resolved import targets for the module whose declarations are
    /// currently being registered. Cleared between module-graph nodes.
    pub(super) current_module_direct_imports: BTreeSet<String>,
    /// Direct resolved import EDGES (target module, import spec) for the
    /// module whose declarations are currently being registered. The spec is
    /// what decides which names an import binds bare — an aliased item
    /// import binds only its alias. Cleared between module-graph nodes.
    pub(super) current_module_direct_import_bindings: Vec<(String, Option<ImportSpec>)>,
    /// Receive-handler actor-state guard policy produced by checker.
    /// Mirrors [`TypeCheckOutput::actor_handler_state_guards`].
    pub(super) actor_handler_state_guards: HashMap<SpanKey, ActorStateGuard>,
    pub(super) pending_lowering_facts: BTreeMap<SpanKey, PendingLoweringFact>,
    /// `HashMap` key/value admission checks deferred until after inference
    /// completes.  Keyed by span to suppress duplicates from repeated
    /// traversals of the same site (annotation + method call on the same map).
    pub(super) deferred_hashmap_admission: BTreeMap<SpanKey, DeferredHashMapAdmission>,
    /// See [`DeferredCollectionValueCopy`].
    pub(super) deferred_collection_value_copy: BTreeMap<SpanKey, DeferredCollectionValueCopy>,
    /// `HashSet` element admission checks deferred until after inference
    /// completes.  Keyed by span to suppress duplicates from repeated
    /// traversals of the same site (annotation + method call on the same set).
    pub(super) deferred_hashset_admission: BTreeMap<SpanKey, DeferredHashSetAdmission>,
    /// `Vec` element admission checks deferred until after inference
    /// completes. Keyed by span to suppress duplicates from repeated traversals
    /// of the same site.
    pub(super) deferred_vec_admission: BTreeMap<SpanKey, DeferredVecAdmission>,
    /// Built-in value-container clone checks deferred until after inference.
    /// Keyed by clone call-site span.
    pub(super) deferred_builtin_clone_admission: BTreeMap<SpanKey, DeferredBuiltinCloneAdmission>,
    /// Dedup set for [`Checker::reject_shadowing_method_type_params`], keyed by
    /// the DECLARATION's identity: owner key, declaration span, parameter name.
    ///
    /// Deliberately not keyed by the registering module. An inherited trait
    /// default is re-registered under each implementing module, so a
    /// registering-module key emitted the same diagnostic once per module — the
    /// second copy landing at unrelated lines in the implementor's file.
    pub(super) shadowed_method_type_param_reports: HashSet<(String, usize, usize, String)>,
    /// Type demands grouped by owning function; None covers expressions
    /// outside a function. Resolved once concretely or through generic calls.
    pub(super) generic_requirements: HashMap<Option<crate::DefId>, Vec<GenericRequirement>>,
    /// Every generic function call site observed while checking bodies, in
    /// source order. Consumed alongside `generic_requirements`.
    pub(super) generic_fn_instantiation_sites: Vec<GenericFnInstantiationSite>,
    /// The generic functions on a call chain whose instances grow past a
    /// specialization bound. The program is refused for each.
    pub(super) unbounded_instantiations: super::expressions::UnboundedInstantiations,
    /// Channel method call rewrites deferred until after inference completes.
    /// Keyed by call-site span so repeated traversal of the same site is
    /// idempotent (last write wins, which is fine since the inner type is the
    /// same variable every time).
    pub(super) method_call_rewrites: HashMap<SpanKey, MethodCallRewrite>,
    /// Text keys, tags and flags of every data record and enum.
    pub(super) serial_layouts: HashMap<crate::NominalId, crate::data_shape::SerialLayout>,
    /// Checker-side accumulator for [`TypeCheckOutput::resolved_calls`].
    pub(super) resolved_calls: HashMap<SpanKey, crate::check::dispatch::ResolvedCall>,
    /// Each wrapping or saturating integer conversion: its receiver's type,
    /// its target and its kind.
    pub(super) width_casts: HashMap<SpanKey, (Ty, Ty, WidthCastKind)>,
    /// Each exact numeric conversion: its receiver's type and its target.
    pub(super) try_width_casts: HashMap<SpanKey, (Ty, Ty)>,
    pub(super) actor_method_dispatch: HashMap<SpanKey, ActorMethodKind>,
    pub(super) actor_delivery_calls: HashMap<SpanKey, crate::actor_delivery::ActorDeliveryCall>,
    /// Machine method dispatch side-table. Mirrors [`TypeCheckOutput::machine_method_dispatch`].
    pub(super) machine_method_dispatch: HashMap<SpanKey, MachineMethodKind>,
    /// Function-tail Ok-coercion sites. Mirrors
    /// [`TypeCheckOutput::tail_ok_coercions`].
    pub(super) tail_ok_coercions: HashSet<SpanKey>,
    pub(super) yield_ok_coercions: HashSet<SpanKey>,
    pub(super) failing_generators: HashSet<SpanKey>,
    pub(super) result_return_coercions: HashMap<SpanKey, ResultReturnKind>,
    /// Value spans of the shorthand fields (`Config { port }`) in the named
    /// field lists enclosing the expression being checked, so an unbound
    /// shorthand name reports as a shorthand. Pushed and truncated by
    /// `synthesize` / `check_against` around each field list.
    pub(super) field_shorthand_values: Vec<Span>,
    pub(super) assign_target_kinds: HashMap<SpanKey, AssignTargetKind>,
    pub(super) assign_target_shapes: HashMap<SpanKey, AssignTargetShape>,
    pub(super) indexed_place_operations: HashMap<SpanKey, WritableIndex>,
    /// Diagnostic-only stack-allocation hints accumulated by `classify_stack_hints`.
    /// Surfaced through `TypeCheckOutput::stack_hints` and consumed by the CLI's
    /// `--show-stack-hints` printer. See [`StackHint`].
    pub(super) stack_hints: Vec<StackHint>,
    pub(super) type_defs: HashMap<crate::NominalId, TypeDef>,
    /// Function signatures keyed by declaration identity.
    pub(super) fn_sigs: HashMap<crate::DefId, FnSig>,
    /// Closed runtime call families published by compiler builtin
    /// registration.  This is deliberately distinct from `fn_sigs`: a
    /// signature name is an open-set source lookup key, whereas this table is
    /// the checker-owned executable authority for compiler-provided builtins.
    pub(super) builtin_call_targets: HashMap<String, super::CallTarget>,
    /// Exact import bindings for free functions. Values retain the source
    /// declaration identity (`owner.OriginalName`), so an aliased import never
    /// causes the call-target boundary to manufacture `owner.Alias`.
    pub(super) import_fn_name_aliases: HashMap<ImportBindingKey, String>,
    /// Every source declaration published into a bare free-function binding.
    /// The single-valued signature table is only a compatibility lookup index;
    /// call resolution must reject a binding with more than one exact owner.
    pub(super) published_bare_function_owners: HashMap<ImportBindingKey, BTreeSet<String>>,
    /// Every source declaration published into a bare constant binding.  Like
    /// functions, constants share an env slot for legacy lookup, so this exact
    /// owner set is the ambiguity authority at identifier use sites.
    pub(super) published_bare_const_owners: HashMap<ImportBindingKey, BTreeSet<String>>,
    /// Constants a file import published, keyed by their bare spelling and
    /// valued by the owner-qualified source identities. The value environment
    /// is one flat scope, so defining the bare binding makes it resolvable
    /// program-wide; this is the export record the use-time scope gate reads to
    /// refuse it in a file that did not write the import. Module-path imports
    /// need no entry: they never define the bare spelling at all.
    pub(super) file_import_const_exports: HashMap<String, BTreeSet<String>>,
    /// Per-call target facts for ordinary `Expr::Call` expressions.
    pub(super) recovery_kinds: HashMap<SpanKey, RecoveryKind>,
    pub(super) chain_values: Vec<ChainValueContext>,
    /// Contextual result types, scoped to the exact call being checked.
    pub(super) call_result_expectations: Vec<(SpanKey, Ty)>,
    /// Type comparisons awaiting substitutions from this call's arguments.
    pub(super) deferred_argument_projections: Option<Vec<super::coerce::DeferredProjectionCheck>>,
    pub(super) probing_projection_arguments: bool,
    /// See [`TypeCheckOutput::call_argument_slots`].
    pub(super) call_argument_slots: HashMap<SpanKey, Vec<usize>>,
    /// Calls whose final bound slot is an operation option.
    pub(super) io_timeouts: HashSet<SpanKey>,
    pub(super) call_default_arguments: HashMap<SpanKey, Vec<CheckedDefaultArgument>>,
    pub(super) next_default_span: usize,
    /// See [`TypeCheckOutput::spawn_argument_slots`].
    pub(super) spawn_argument_slots: HashMap<SpanKey, Vec<SpawnSlot>>,
    pub(super) supervisor_wiring: HashMap<SpanKey, Vec<(String, usize)>>,
    pub(super) supervisor_startup_order: HashMap<SpanKey, Vec<usize>>,
    /// Checker-side accumulator for [`TypeCheckOutput::supervisor_restart_budgets`].
    pub(super) supervisor_restart_budgets: HashMap<crate::DefId, SupervisorRestartBudget>,
    /// Directed supervisor-to-supervisor child edges keyed by parent supervisor
    /// declaration [`DefId`], checked for cycles once all supervisor declarations
    /// have resolved their children.
    pub(super) supervisor_child_edges:
        std::collections::BTreeMap<crate::DefId, Vec<SupervisorChildEdge>>,
    /// Calls whose named arguments a callee rule has bound or refused. A
    /// call with named arguments outside this set reached a callee that
    /// takes positional arguments only.
    pub(super) named_argument_calls: HashSet<SpanKey>,
    /// See [`TypeCheckOutput::argument_labels`].
    pub(super) argument_labels: HashMap<SpanKey, (crate::DefId, String)>,
    pub(super) effect_graph: super::effects::EffectGraph,
    pub(super) direct_call_targets: HashMap<SpanKey, crate::check::dispatch::CallTarget>,
    pub(super) indirect_call_candidates: HashMap<SpanKey, IndirectCallCandidates>,
    pub(super) expression_value_candidates: HashMap<SpanKey, IndirectCallCandidates>,
    pub(super) callable_formals: HashMap<super::effects::EffectBody, Vec<TypeBindingId>>,
    pub(super) generic_trait_call_arguments: HashMap<SpanKey, Vec<CallableDispatchActual>>,
    pub(super) pending_callable_arguments: HashMap<SpanKey, PendingCallableArguments>,
    pub(super) aggregate_field_candidates: HashMap<SpanKey, Vec<CallableFieldFlow>>,
    pub(super) loop_value_candidates: HashMap<(SpanKey, TypeBindingId), IndirectCallCandidates>,
    pub(super) callable_return_candidates:
        HashMap<super::effects::EffectBody, IndirectCallCandidates>,
    pub(super) callable_receiver_outputs:
        HashMap<super::effects::EffectBody, IndirectCallCandidates>,
    /// Checker-owned canonical declaration ids for trait methods. Keys are
    /// owner-qualified source spellings, never linker symbols.
    pub(super) trait_method_ids: HashMap<String, (crate::DefId, crate::DefId)>,
    /// Declaration identities for impl methods, keyed by the checker-selected
    /// dispatch symbol. These are allocated while registering the source impl
    /// and selected at the call site; receiver monomorphizations must not mint
    /// new declaration identities.
    pub(super) impl_method_declaration_ids: HashMap<String, crate::DefId>,
    pub(super) consuming_methods: HashSet<crate::DefId>,
    pub(super) root_value_bindings: HashSet<String>,
    pub(super) handle_bearing_structs: HashSet<crate::NominalId>,
    /// Names of every user-declared `#[opaque]` type in this module.
    /// Populated by `register_type_decl` whenever `td.is_opaque` is true.
    /// Consumed by `record_clone_admissibility` to detect opaque fields in
    /// record types the user attempts to clone — these are ALWAYS non-cloneable
    /// because a shallow copy aliases the runtime handle.
    pub(super) c_abi: crate::c_abi::SourceCAbi,
    /// Openness follows the declaration through imports and aliases.
    pub(super) open_enums: HashSet<crate::NominalId>,
    pub(super) opaque_type_ids: HashSet<crate::NominalId>,
    /// Set on every type registration; cleared once `ensure_handle_bearing_fresh`
    /// runs the fixpoint refresh. Converts O(N²) per-registration rescans to a
    /// single pass before the first lookup — see `ensure_handle_bearing_fresh`.
    pub(super) handle_bearing_dirty: bool,
    /// Incremented inside `refresh_handle_bearing_structs` to let tests verify
    /// the deferred-refresh optimization holds (should be O(1) across N
    /// registrations, not O(N)).
    pub(super) refresh_call_count: usize,
    /// Receive handlers declared `receive gen fn`.
    pub(super) receive_generator_methods: HashSet<crate::DefId>,
    /// Receive fns declared `-> R fails E`. The declaration is the only
    /// authority for whether a handler's `Result`-shaped reply is a declared
    /// failure (which a completion call reports as `ActorError.Failed`) or an
    /// ordinary `Result` value the handler happens to return.
    pub(super) receive_fails_methods: BTreeSet<crate::DefId>,
    /// Handlers submitted one way through a mailbox view. Their
    /// declared failure becomes the actor's own fault, so the checker must
    /// prove the error renders before the program is published.
    pub(super) view_submitted_fails_methods: HashMap<crate::DefId, std::ops::Range<usize>>,
    /// Completion calls made from inside a receive fn body, as
    /// `(caller handler, callee handler, call span)`. A cycle among these is a
    /// deadlock every participant waits in, so it is reported once the whole
    /// program has been checked.
    pub(super) completion_call_edges: Vec<(crate::DefId, crate::DefId, Span)>,
    /// Handlers declared with `receive fn` (including generator receives).
    /// The actor-mailbox boundary admits only these, never the actor's
    /// private `methods`.
    pub(super) actor_receive_methods: HashSet<crate::DefId>,
    pub(super) type_def_inference_holes: HashMap<String, Vec<TypeVar>>,
    pub(super) fn_sig_inference_holes: HashMap<crate::DefId, Vec<TypeVar>>,
    pub(super) deferred_inference_holes: Vec<DeferredInferenceHole>,
    pub(super) deferred_call_returns: Vec<super::return_inference::CallReturn>,
    pub(super) deferred_cast_checks: Vec<DeferredCastCheck>,
    pub(super) deferred_negate_checks: Vec<DeferredNegateCheck>,
    pub(super) deferred_range_bound_checks: Vec<DeferredRangeBoundCheck>,
    /// `is` obligations recorded while an operand type was still an
    /// inference variable, keyed by the `is` expression so a body checked more
    /// than once records one obligation.
    pub(super) deferred_is_checks: BTreeMap<SpanKey, DeferredIsCheck>,
    pub(super) deferred_monomorphic_sites: Vec<DeferredMonomorphicSite>,
    /// Inference variables an error has already told the program to settle.
    pub(super) reported_inference_vars: HashSet<TypeVar>,
    /// Tracks the span and originating module where each function was first defined
    /// (for duplicate detection and dead-code source attribution).
    ///
    /// Keyed like `fn_sigs`, by the canonical declaration identity
    /// (`{module}.{name}`, root included via the minted root identity), so
    /// declaration-authority probes never miss on key shape. The stored
    /// module (`None` = root) is only for diagnostics and display.
    pub(super) fn_def_spans: HashMap<String, (Span, Option<String>)>,
    /// Declared visibility for each function, keyed by the same registry key used
    /// in `fn_def_spans`.
    /// Populated alongside `fn_def_spans` during `collect_function_item` and when
    /// cross-module functions are registered in the import-surface passes.
    /// Keyed like `fn_sigs` and `fn_def_spans`.
    pub(super) fn_visibility: HashMap<String, Visibility>,
    /// Root free functions declared `#[test]`. The test harness enters them
    /// directly, so they are dead-code roots exactly as `main` is.
    pub(super) test_fn_names: HashSet<String>,
    /// Tracks the span where each top-level type/trait namespace name was first defined.
    pub(super) type_def_spans: HashMap<String, Span>,
    /// Declared visibility for each top-level type/trait/enum/record/alias/const/
    /// actor/machine, keyed by the qualified registry identity (`{module}.{Name}` or
    /// bare for root).  Populated during both the own-module and cross-module
    /// registration passes so the enforcement check can answer "who declared this
    /// and with what visibility" at every reference site.
    pub(super) type_visibility: HashMap<String, (Visibility, Option<String>)>,
    /// Per-module type-name uniqueness ledger. Keyed by `(defining-module, name)`
    /// so two different modules may each declare a `pub type` with the same bare
    /// name (e.g. `json.Value` and `toml.Value`) without colliding, while a
    /// second declaration of the same name *within one module* is still a
    /// `duplicate_definition` error. `None` is the root/flat-file namespace (the
    /// user's own program and flat file imports share one module). Builtins are
    /// registered without going through this gate and stay globally visible.
    pub(super) type_namespace_owners: HashMap<(Option<String>, hew_parser::ast::Ident), Span>,
    /// Tracks public top-level names introduced by prior flat file imports into
    /// one importing file, so a later flat import there rejects the collision
    /// instead of silently overwriting it.
    pub(super) flat_file_import_pub_spans: HashMap<ImportBindingKey, Span>,
    /// Canonical source paths for flat file imports already registered into one
    /// importing file, so repeated imports there stay idempotent.
    pub(super) registered_flat_file_import_sources: HashSet<(Option<String>, u32, PathBuf)>,
    /// Tracks stdlib Hew modules whose public Hew items have already been registered.
    /// Uses the canonical entry source path when available, and falls back to the
    /// module path for callers that only populate `resolved_items`.
    pub(super) registered_stdlib_hew_sources: HashSet<String>,
    pub(super) generic_ctx: Vec<HashMap<String, Ty>>,
    /// Parallel stack to `generic_ctx`: bounds declared on each generic type
    /// parameter in the current scope (fn, impl, receive-fn), plus concrete
    /// associated-type bindings from those bounds (e.g. `Item = i64` for
    /// `<I: Iterator<Item = i64>>`). Pushed/popped alongside `generic_ctx` by
    /// signature registration; consulted by the resolver when it encounters
    /// `T::Bar` projections to find which trait declares `Bar` and whether a
    /// where-clause binding should collapse the projection immediately.
    ///
    /// Why a separate stack rather than enriching `generic_ctx`: `generic_ctx`
    /// maps name → `Ty` and is consumed by many call sites that only care
    /// about substitution. Keeping them apart
    /// avoids invalidating every existing reader.
    pub(super) current_type_param_bounds: Vec<ParamBounds>,
    /// Const-generic parameters declared on each machine, keyed by
    /// machine name. Populated during [`register_machine_decl`] from
    /// `MachineDecl::const_params`. Used at instantiation sites
    /// for arity matching and
    /// to recover declaration-time default values when a call site
    /// omits a const-arg.
    ///
    /// Each entry stores the parameter declarations in source-declared
    /// order (the same order they appear in the `<...>` list, with
    /// type params preceding const params per the parser convention).
    pub(super) machine_const_params: HashMap<String, Vec<MachineConstParamDecl>>,
    /// Dedup set for declaration-level generic type bounds. Keyed by
    /// `(type_name, resolved_type_args, span_key)`: type annotations,
    /// constructor synthesis, and expected-type coercion may all observe the
    /// same nominal instantiation, but the reference site should emit one
    /// `BoundsNotSatisfied` diagnostic.
    pub(super) reported_type_def_bound_violations: HashSet<(crate::NominalId, Vec<Ty>, SpanKey)>,
    /// Spans that already carry the retired-actor-handle-spelling refusal. A
    /// signature is resolved more than once, and one written type earns one
    /// diagnostic.
    pub(super) reported_actor_handle_type_spans: HashSet<SpanKey>,
    /// `(trait_name, span_key)`: a `dyn Trait` annotation is resolved once
    /// during registration and again at its use, so the unknown-trait refusal
    /// reports each written spelling once.
    pub(super) reported_unknown_dyn_traits: HashSet<(String, SpanKey)>,
    /// Names a selective import asked for that its module does not have,
    /// with the importing module.
    pub(super) refused_import_names: HashSet<(Option<String>, String)>,
    pub(super) diagnostic_sites: super::advice::DiagnosticSites,
    /// The span of the `impl` target being resolved, with the `Trait for `
    /// before it.
    pub(super) impl_target: Option<(Span, String)>,
    /// The type, state and event names of the program's machines, when a
    /// refused one keeps all of them from being declared.
    pub(super) undeclared_machine_names: HashSet<String>,
    pub(super) current_return_type: Option<Ty>,
    /// The exits collected while a closure's result type is inferred; its
    /// failure edge opens at its first `Result` `?` or `return error`.
    pub(super) inferred_lambda: Option<super::callables::InferredLambda>,
    /// The error type `E` of the enclosing callable's declared failure edge
    /// (`fails E`), or `None` in a body without one. The one authority for
    /// whether `return error` and a `Result` `?` may leave the body.
    pub(super) current_failure_edge: Option<Ty>,
    /// Whether `current_failure_edge` was inferred from a closure's failure
    /// exits rather than declared.
    pub(super) failure_edge_inferred: bool,
    pub(super) in_generator: bool,
    /// The expansion context the implied Display impls of a re-prepared
    /// program name `Display` in; `None` on a program without them.
    pub(super) implied_display_context: Option<hew_parser::ast::SyntaxContext>,
    /// Set to `true` for the duration of synthesizing the inner expression of
    /// `Expr::Await(inner)`.  Enables `check_named_method_fallback` to
    /// distinguish an actor ask under `await` (valid) from an actor ask without
    /// Only these operand calls are explicitly awaited or forked.
    pub(super) suspension_operands: HashSet<SpanKey>,
    pub(super) prepared_inputs: Vec<PreparedInput>,
    pub(super) loop_depth: u32,
    /// Loop and label floors of a currently checked deferred body.
    pub(super) deferred_body: Option<(u32, usize)>,
    /// Labels of enclosing loops, for validating `break @label` / `continue @label`.
    pub(super) loop_labels: Vec<String>,
    pub(super) modules: HashSet<String>,
    pub(super) known_types: HashSet<String>,
    pub(super) type_aliases: BTreeMap<crate::DefId, TypeAliasDef>,
    /// Source-declared methods by receiver declaration and owner.
    pub(super) dispatch: super::dispatch_table::DispatchTable,
    /// The impl method whose body is being checked, so its own signature is
    /// read rather than the last one filed under its `Type::method` spelling.
    pub(super) checking_declaration: Option<crate::DefId>,
    /// The body each closure literal is written in.
    pub(super) enclosing_bodies: HashMap<crate::DefId, crate::DefId>,
    /// Trait declarations by declaration identity.
    pub(super) trait_defs: HashMap<crate::DefId, TraitInfo>,
    /// The direct super-traits of each trait, resolved where the trait
    /// declares them.
    pub(super) trait_super: HashMap<crate::DefId, Vec<TraitRef>>,
    /// Declared trait impls: the receiver with its type arguments erased and
    /// the trait, to the trait arguments of each impl.
    pub(super) trait_impls: BTreeMap<(ResolvedTy, crate::DefId), Vec<TraitImplArgs>>,
    /// Settled declaration authority shared by effect solving and IR consumers.
    pub(super) trait_selection: Option<crate::type_facts::TraitSelection>,
    /// Trait method selections a selection snapshot has answered. Only a
    /// snapshot keeps them: the checker that admits the program still changes.
    pub(super) trait_method_selections: Option<TraitMethodSelections>,
    /// Ordinary trait obligations currently being proven, with applied arguments.
    pub(super) active_trait_proofs: Vec<(TraitProofKind, Ty, TraitRef)>,
    /// Conformance answers for types without inference variables, by receiver
    /// and bound. A type can repeat a member many times.
    pub(super) conformance: HashMap<(Ty, TraitRef), ConformanceAnswer>,
    /// Closed types that have value equality or hashing. Proving one copies
    /// every declaration, and each call on a map or set asks again. Kept once
    /// every impl is registered, because an impl can change an answer.
    pub(super) proven_capabilities: std::sync::Mutex<HashSet<(ResolvedTy, crate::ValueCapability)>>,
    /// How many proofs have answered with a provisional default, for a cycle
    /// or the query budget. An answer computed while this changed is not kept.
    pub(super) provisional_trait_proofs: usize,
    /// Abort remaining candidates after this root proof exhausts its budget.
    pub(super) trait_proof_limit_reached: bool,
    /// What the bound being proved takes for granted; see
    /// `prove_at_instances`.
    pub(super) assumed_facts: Option<Vec<AssumedFact>>,
    /// The call or application whose proofs run now, where a proof that
    /// exhausts its budget is reported.
    pub(super) trait_proof_site: Option<Span>,
    pub(super) source_impl_declarations:
        HashMap<(ResolvedTy, Option<crate::DefId>), Vec<SourceImplDeclaration>>,
    pub(super) rejected_impl_declarations: HashSet<crate::DefId>,
    /// Bound sites already reported with an invalid subject or trait shape.
    pub(super) reported_unknown_bounds: HashSet<SpanKey>,
    /// Method names provided by each trait impl block, keyed like
    /// `trait_impls`. This preserves provenance that is lost when impl
    /// methods are flattened onto the type's receiver-method table.
    pub(super) trait_impl_method_names: HashMap<(ResolvedTy, crate::DefId), HashSet<Symbol>>,
    /// Resolver-minted implementation method identities keyed by the exact
    /// implemented type, trait, and method selected during type checking.
    pub(super) impl_method_binders: HashMap<crate::DefId, crate::type_facts::ImplMethodBinders>,
    /// Bounds each impl block declares on its own type parameters.
    pub(super) impl_bounds: HashMap<crate::DefId, ParamBounds>,
    /// Trait impls keyed by canonical receiver kind for primitives and
    /// compiler-builtin generics (e.g. `int`, `bool`, `String`, `Vec`,
    /// `HashMap`, `HashSet`, `Bytes`).  Method dispatch on these receivers
    /// has no `type_defs` entry to hang user-impl methods off, so the side
    /// table is the only place those signatures live.
    ///
    /// Outer key: (`canonical_primitive_or_builtin_name`, `trait_name`).
    /// Inner: method name → resolved `FnSig` (receiver already filtered).
    pub(super) primitive_trait_impls:
        HashMap<(String, crate::DefId), HashMap<String, Vec<PrimitiveTraitMethod>>>,
    /// The one declaration table for child access, wiring and member starts.
    pub(super) supervisor_children: HashMap<String, Vec<SupervisorChild>>,
    /// Side-table populated during field-access type-checking for supervisor children.
    ///
    /// Keyed by the `SpanKey` of the field-access expression. Moved into
    /// `TypeCheckOutput::supervisor_child_slots` at the end of `check_program`.
    pub(super) supervisor_child_slots: HashMap<SpanKey, ChildSlot>,
    /// Resolved children operations, published in the type-check output.
    pub(super) children_sites: HashMap<SpanKey, ChildrenOp>,
    /// Side-table populated during `T → dyn Trait` coercion checking.
    ///
    /// Keyed by the `SpanKey` of the call-site argument expression. Moved
    /// into `TypeCheckOutput::dyn_trait_coercions` at the end of
    /// `check_program`.
    pub(super) dyn_trait_coercions: HashMap<SpanKey, DynCoercion>,
    /// Structural satisfactions, published as
    /// `TypeCheckOutput::structural_witnesses`.
    pub(super) structural_witnesses: Vec<StructuralWitness>,
    /// Layouts recorded by [`Checker::dyn_layout`], published through
    /// `TypeCheckOutput::trait_object_layouts`.
    pub(super) trait_object_layouts:
        HashMap<Vec<crate::ty::TraitObjectBound>, super::TraitObjectLayout>,
    /// Failure-edge conversions, moved into
    /// `TypeCheckOutput::error_conversions`.
    pub(super) error_conversions: HashMap<SpanKey, ErrorConversion>,
    /// Every declared `impl From<Source> for Target`, in registration order.
    pub(super) from_impls: Vec<FromImpl>,
    pub(super) deferred_literal_conversions: BTreeMap<
        (SpanKey, super::coerce::ConversionSite),
        super::coerce::DeferredLiteralConversion,
    >,
    /// Arguments passed through the `...` of a C variadic extern, checked
    /// once numeric inference has settled their types.
    pub(super) deferred_variadic_arguments:
        BTreeMap<SpanKey, super::calls::DeferredVariadicArgument>,
    /// Side-table populated during method-call type-checking on a `dyn Trait`
    /// receiver. Keyed by the `SpanKey` of the method-call expression. Moved
    /// into `TypeCheckOutput::dyn_trait_method_calls` at the end of
    /// `check_program`.
    pub(super) dyn_trait_method_calls: HashMap<SpanKey, DynMethodCall>,
    /// Binding-accurate closure capture facts keyed by closure literal span.
    pub(super) closure_capture_facts: HashMap<SpanKey, Vec<ClosureCaptureFact>>,
    pub(super) generator_capture_facts:
        HashMap<super::effects::EffectBody, Vec<ClosureCaptureFact>>,
    /// Erased generator slots whose exact sources settle at the end of checking.
    pub(super) generator_frame_sources:
        HashMap<super::effects::EffectBody, Vec<(usize, IndirectCallCandidates)>>,
    /// The values alive at each generator's suspensions, for diagnostics.
    /// Refusals of a closure for a generator it captures, by error span,
    /// with the generator's type. The frame that explains each one is known
    /// once every body is checked.
    pub(super) refused_generator_captures: Vec<(Span, Ty)>,
    pub(super) generator_alive_values:
        HashMap<super::effects::EffectBody, Vec<super::generator_send::HeldValue>>,
    /// What the generator body being checked can hold at its suspensions.
    pub(super) generator_frame: Option<super::generator_send::GeneratorFrameScan>,
    pub(super) select_sources: HashMap<SpanKey, Vec<CheckedSelectSource>>,
    pub(super) task_lifetimes: super::task_lifetimes::TaskLifetimes,
    /// Per-closure escape classification keyed by closure literal span.
    /// Moved into `TypeCheckOutput::closure_escape_facts` at `check_program` exit.
    pub(super) closure_escape_facts: HashMap<SpanKey, ClosureEscapeFact>,
    /// Declaration-owned actor init and supervisor constructor signatures.
    /// Shared by keyed argument checking, defaults and supervisor wiring.
    pub(super) constructor_signatures: HashMap<crate::DefId, FnSig>,
    /// The keys a `spawn` of each actor or supervisor accepts, keyed by the
    /// declaration identity, in slot order. An actor's keys are its state
    /// fields that `init` does not initialize, then its `init` parameters; a
    /// field or parameter with a default is optional. A supervisor's keys
    /// are its header parameters.
    pub(super) actor_spawn_args: HashMap<String, Vec<SpawnKey>>,
    /// When set, records the scope depth at which a lambda was entered.
    /// Variable lookups from scopes below this depth are captures.
    pub(super) lambda_capture_depth: Option<usize>,
    /// The receiver binding of the `var self` method being checked.
    pub(super) var_self_receiver: Option<String>,
    /// The machine whose generated body is being checked. Its state names are
    /// written bare inside it (§3.11.3); everywhere else they follow the
    /// variant spelling rule.
    pub(super) machine_body_owner: Option<String>,
    /// Captured variable types accumulated during lambda body checking.
    pub(super) lambda_captures: Vec<Ty>,
    /// Binding-accurate capture facts accumulated during lambda body checking.
    pub(super) lambda_capture_facts: Vec<ClosureCaptureFact>,
    /// Takes out of a capture in the current closure body whose type leaves
    /// a copy behind in only some instances.
    pub(super) capture_takes: Vec<CaptureTake>,
    /// Names an arm bound out of a captured enum, which keeps them until the
    /// arm gives one away.
    pub(super) lent_payloads: HashMap<crate::env::TypeBindingId, LentPayload>,
    /// User-written import declarations for unused-import detection; `Scope`
    /// records which of them a resolution went through.
    pub(super) reportable_imports: Vec<ReportableImport>,
    /// Compiler-assumed core of the implicit prelude, captured before user
    /// declarations or imports are registered. Ordinary prelude bindings are
    /// intentionally absent so user declarations may shadow them.
    pub(super) protected_prelude_bindings: HashMap<String, String>,
    /// First import declaration that reserved each file-local binding.
    pub(super) import_binding_spans: HashMap<ImportBindingKey, (Span, Option<String>, String)>,
    /// Module short names for user (non-stdlib) imports.
    pub(super) user_modules: HashSet<String>,
    /// Qualified callable names (`module.name`) that are intentionally exported
    /// through a module surface. Keeps module-qualified calls from resolving
    /// against private helper signatures that exist only for body checking/codegen.
    pub(super) module_fn_exports: HashSet<String>,
    /// Per-imported-module set of exported type/actor names. Mirrors the
    /// `module_fn_exports` precedent but for `module.Type` references. Drives
    /// the pre-dispatch in `check_field_access` for module-qualified value
    /// constructors (`m.Type::Variant`) so the diagnostic surface can name the
    /// failure precisely (e.g. `module 'm' has no exported type 'T'`) instead of
    /// leaking through to the bare-identifier "undefined variable" fallback.
    pub(super) module_type_exports: HashMap<String, HashSet<String>>,
    /// Canonical full source module for each lexical whole-module binding.
    ///
    /// For `import std::failure as f`, `(current_module, "f")` maps to
    /// `"std.failure"`.  Qualified lifecycle types use this table to preserve
    /// their canonical source identity instead of treating the alias spelling
    /// (`f.CrashNotification`) as a distinct nominal type.  The key is scoped
    /// to the importer, so an alias imported by a sibling cannot authorize the
    /// current module.
    pub(super) module_import_bindings: HashMap<ImportBindingKey, String>,
    /// Lifecycle identities authorized for one lexical import binding.
    ///
    /// Entries are `(importing_module, binding, canonical_identity)`, for
    /// example `(None, "f", "std.failure.CrashNotification")`. Unlike ordinary
    /// type visibility and import tables, this authority is written only after
    /// the import target's exact source path has been proven to be the shipped
    /// `std.failure` or `std.link_monitor` source.
    pub(super) canonical_lifecycle_import_authority: HashSet<(Option<String>, String, String)>,
    /// Qualified type names (`module.Type`) for which a visibility-violation
    /// diagnostic has already been emitted in the current check pass.  Prevents
    /// duplicate `E_VISIBILITY` errors when the same private/package type appears in
    /// multiple positions (e.g. both a parameter and the return type of one fn).
    pub(super) reported_type_visibility_violations: HashSet<crate::DefId>,
    /// `(resolved_name, span)` pairs for which an `unknown type` diagnostic has
    /// already been emitted, so a named type that resolves to nothing is reported
    /// exactly once even though signature resolution (`collect_functions`) and
    /// body resolution (`resolve_param_binding_ty`) both visit the same parameter
    /// annotation.
    pub(super) reported_undefined_named_types: HashSet<(String, SpanKey)>,
    /// Borrow-type spans already rejected during ordinary annotation resolution.
    pub(super) reported_borrow_types_outside_extern: HashSet<SpanKey>,
    /// `gen fn` return-type spans already rejected as
    /// `E_GEN_RETURN_SPELLING`, so the mis-spelling is reported exactly once
    /// even though a function's signature is rebuilt by more than one
    /// registration pass (own-module registration and import registration
    /// both visit the same return-type annotation).
    pub(super) reported_gen_return_spellings: HashSet<SpanKey>,
    /// `false` until registration has processed every declaration and `impl`
    /// block. Bound admissibility checks (`Eq` bounds, `HashMap` key
    /// capabilities, `HashSet` element capabilities) defer until this is `true`
    /// so forward-declared types and trait impls are complete before validating.
    pub(super) impls_registered: bool,
    /// Every type-parameter name declared anywhere in the program — on type /
    /// record / trait / impl / machine / actor declarations and on every
    /// generic method or free function. The undefined-named-type guard treats
    /// a name in this set as resolvable at SECONDARY re-resolution sites: the
    /// resolver intentionally leaves a generic type parameter opaque
    /// (`Ty::named`) and re-resolves it during signature rebuilds, receiver
    /// probes and trait-conformance comparison without re-pushing its scope, so
    /// a scope-local check alone false-positives there. This set is a uniform
    /// fallback for those sites only — the PRIMARY resolution of an item's own
    /// signature suppresses it (see `scope_local_type_params_only`)
    /// so an out-of-scope generic name is still reported. Populated once, after
    /// `collect_types`, before the guard is armed.
    pub(super) declared_type_param_names: HashSet<String>,
    /// When `true`, the undefined-named-type guard proves a type-parameter name
    /// resolvable ONLY through the in-scope tables (`current_type_param_bounds`
    /// and the current function's registered signature params), ignoring the
    /// program-wide `declared_type_param_names` fallback. Set (via
    /// `enter_primary_sig_scope` / `exit_primary_sig_scope`) around the PRIMARY
    /// resolution of EVERY item signature — free functions, actor methods and
    /// receive fns, impl methods, and trait method
    /// signatures — where the item's own type-param scope is reliably
    /// reconstructed (its bounds frame is pushed before the annotations resolve,
    /// and the enclosing container's generics are pushed by the enter helper).
    /// The program-wide set is too broad to prove a SOURCE annotation valid
    /// there: `fn id<T>(x: T)` declares `T`, but `fn bad(x: T)` does not, and
    /// `bad`'s `T` must be reported as unknown rather than silently exempted by
    /// `id`'s unrelated `T` — the same leak otherwise reaches actor / trait /
    /// type / impl method signatures, which would only abort downstream as
    /// `E_MIR: unknown type` at the MIR boundary. Left `false` (the default) at
    /// every secondary re-resolution site, which still relies on the
    /// program-wide fallback.
    pub(super) scope_local_type_params_only: bool,
    /// Every NOMINAL type name declared anywhere in the program and its
    /// `module_graph` — type / type-alias / record / trait / actor / supervisor /
    /// machine declarations (plus the synthesized `<Machine>Event` companion).
    /// The undefined-named-type guard treats a name in this set as resolvable.
    ///
    /// The guard runs after the root module's `collect_types`, but signatures of
    /// imported `module_graph` modules are registered in a LATER pass where that
    /// module's own traits/types are not in the active `trait_defs` / `known_types`
    /// (those carry the root module's declarations) nor yet in the module-scoped
    /// `local_*` sets. A bare `TlsHandler` actor-handle type inside an
    /// imported `std::net` would therefore false-positive against the per-pass tables.
    /// Consulting this program-wide set makes any declared nominal type resolve
    /// uniformly regardless of which pass is running. A genuinely undefined type
    /// (`Bogus`) is declared nowhere, so it is still caught; cross-module import
    /// VISIBILITY (is the name imported into this scope) is a separate check that
    /// this diagnostic does not own. Populated once, after `collect_types`,
    /// before the guard is armed.
    pub(super) declared_nominal_type_names: HashSet<String>,
    /// Maps (`owner_module`, `unqualified_name`) to the module short name the name
    /// was imported from.  Used to mark the owning import as used when an
    /// unqualified function/type is referenced.
    ///
    /// Single-valued: with two opt-ins of the same bare name it retains only the
    /// last writer. For deciding *whether* a bare reference is ambiguous, use
    /// `published_bare_type_owners` instead, which keeps the full set.
    pub(super) unqualified_to_module: HashMap<ImportBindingKey, String>,
    /// Maps (`importer_module`, `bare_type_binding`) to the full set of SOURCE
    /// identities (`owner.OriginalName`) published under that bare binding into
    /// the importer's scope (via a named / glob / aliased opt-in, or a prelude
    /// bootstrap surface).
    ///
    /// The value is the SOURCE identity, not merely the owner module, so an
    /// aliased import (`import m::{ T as U }`) records `U -> { "m.T" }`: a use of
    /// bare `U` resolves to the type `m` exports under `T`, never a phantom
    /// `m.U`.
    ///
    /// Drives the use-time ambiguity decision: a bare reference is ambiguous only
    /// when more than one source identity is published under the binding — a
    /// plain `import` that exported but did not publish the name does not
    /// contribute, so it cannot poison an explicit named import of the same bare
    /// name from another module.
    pub(super) published_bare_type_owners:
        HashMap<ImportBindingKey, std::collections::BTreeSet<String>>,
    /// Call graph: maps caller function name → set of callee function names.
    ///
    /// Every endpoint passes through `record_call_edge`, which resolves the
    /// same canonical identity used by `fn_def_spans`. Bare builtin and extern
    /// callees have no declaration span and never participate in findings.
    pub(super) call_graph: HashMap<String, HashSet<String>>,
    /// Name of the function currently being checked (for call graph tracking).
    pub(super) current_function: Option<String>,
    /// Whether we are currently inside a for-loop binding. Loop variables are
    /// exempt from the shadowing lints, except over an actor state field —
    /// see `check_shadowing`.
    pub(super) in_for_binding: bool,
    /// Only the outer method call in a loop header can lend its receiver
    /// directly to that loop. Nested calls still construct real cursors.
    pub(super) direct_for_iterable: Option<SpanKey>,
    /// Record-pattern normal forms accumulated while checking.
    pub(super) pending_pattern_plans: HashMap<SpanKey, PatternPlan>,
    /// Invalid record patterns never publish a plan; this set prevents recovery
    /// binding from re-running the same field diagnostics.
    pub(super) invalid_pattern_plan_spans: HashSet<SpanKey>,
    /// Whether we are currently inside an actor receive function body.
    /// Used to warn about blocking calls that can starve the scheduler.
    pub(super) in_receive_fn: bool,
    /// Whether execution-context surface readers may resolve in the current body.
    ///
    /// Set for actor dispatch handlers and lifecycle hooks; cleared for nested
    /// lambdas so `@actor_id`-style readers cannot silently capture a dispatch
    /// context across an unmodelled closure boundary.
    pub(super) in_actor_handler_context: bool,
    /// Whether we are currently inside a lambda-actor body (`actor |...| { ... }`).
    ///
    /// Set to `true` when `check_lambda` is called from `SpawnLambdaActor`;
    /// cleared when that same `check_lambda` invocation saves/restores state.
    /// Distinct from `in_actor_handler_context` (which is for `receive fn` bodies
    /// inside named actors). Used by `check_call` to permit recursive self-sends
    /// (a Duplex capture called from within its own actor body) while rejecting
    /// fn-closure captures of Duplex handles.
    pub(super) in_lambda_actor_body: bool,
    /// Whether we are currently inside an unsafe block.
    pub(super) in_unsafe: bool,
    /// Nesting depth of `scope { }` structured-concurrency blocks in the
    /// expression currently being checked. `fork name = call(...)` child
    /// bindings are only valid at depth > 0; the counter is cleared for
    /// nested lambda bodies because a closure body does not inherit the
    /// lexical task scope it was written inside (it may run after the
    /// scope has joined).
    pub(super) task_scope_depth: u32,
    /// The module currently being processed (enables per-module scoping in future).
    pub(super) current_module: Option<String>,
    /// The compile's identity interner. Minted once in
    /// `check_program` from the module graph before any registration pass;
    /// moved into [`TypeCheckOutput::defs`] at publication. The root
    /// compilation unit's canonical identity (when it has a source) lives
    /// here — `defs.root_module_path()` — and is the authority the
    /// fn-sig mint chokepoint (`canonical_fn_owner`) resolves through.
    pub(super) defs: crate::DefTable,
    /// The spelling boundary: every module, file and prelude scope.
    pub(super) scopes: super::scope::Scopes,
    /// The table the next `check_program` mints into instead of a fresh one;
    /// used by incremental/session seeding and dependency checkpoints.
    pub(super) seed_defs: Option<crate::DefTable>,
    pub(super) session_type_seed: Option<std::sync::Arc<crate::session::SessionTypeSeed>>,
    /// The compile's single-owner extern contract table.
    /// The ONE authority for extern symbol identity and `unsafe` gating:
    /// contracts are minted at `register_extern_block`, contract-less extern
    /// declarations (registry imports, layout-witness builtins) register as
    /// declaration-only entries. Moved into
    /// [`TypeCheckOutput::extern_contracts`] at publication.
    pub(super) extern_table: crate::extern_table::ExternTable,
    /// Next synthetic occurrence ordinal for source-less extern declarations,
    /// per declaring module.
    ///
    /// Registry presentation metadata and the codegen-intercepted layout
    /// witnesses are two INDEPENDENT inventories that both declare into the
    /// same module with a synthetic `0..0` span. Each counting from its own
    /// zero made their occurrences collide, and a collision resolves to the
    /// established declaration — so the witness rows silently adopted the
    /// registry rows' endpoints. One allocator per module keeps every
    /// source-less extern declaration on its own occurrence.
    pub(super) contractless_extern_occurrences: std::collections::HashMap<crate::ModuleId, usize>,
    /// Declaration paths whose cross-file collision has already been reported.
    /// One item is inventoried through more than one route (the module-graph
    /// walk, the root surface, import registration), and a refused path is
    /// refused on every one of them.
    pub(super) reported_declaration_collisions: std::collections::HashSet<String>,
    /// Bare or root-qualified names a nominal is also reachable by, keyed to
    /// the occurrence that claims them. These are namespace claims, not
    /// declaration spellings: the identity table never resolves them, and
    /// they exist so two declarations sharing one namespace name are reported
    /// as a duplicate definition.
    pub(super) nominal_namespace_claims: HashMap<String, crate::def_table::DeclarationOccurrence>,
    /// Each generated machine variant's identity and declaring file, keyed by
    /// the variant's span, which `NormalizedProgram::authored_variants` keys.
    pub(super) machine_variant_ids: HashMap<Span, (crate::DefId, crate::ModuleId)>,
    /// Bare record/type-decl names that genuinely collide across modules
    /// (2+ distinct declaring package/file-import modules share the bare name,
    /// after re-export subsumption). Mirrors the HIR/MIR authoritative
    /// collision notion (`imported_type_name_collides` / `collided_type_names`)
    /// so the checker owner-qualifies an imported actor's colliding receive-fn
    /// return record to its declaring module identity — and ONLY a colliding
    /// record (a name unique to one module keeps its bare identity, so no
    /// stdlib `http.Response`/`xml.Node` over-qualification).
    pub(super) cross_module_colliding_record_names: HashSet<String>,
    /// 1-based index of the non-root module currently being type-checked.
    /// 0 = root; N = N-th non-root module in topo order. Combined with
    /// `SpanKey.module_idx` to prevent byte-offset collisions across files.
    pub(super) current_module_idx: u32,
    /// Tracks which types are defined locally (in the current compilation unit).
    pub(super) local_type_defs: HashSet<String>,
    /// Tracks source-authored type definitions that can shadow builtin names.
    pub(super) source_type_defs: HashSet<String>,
    /// The current impl block's target: its registry spelling and the type
    /// its written target resolves to through `Scope` (`Self`).
    pub(super) current_self_type: Option<(String, Ty)>,
    /// The actor type currently being checked (for `this` keyword resolution).
    pub(super) current_actor_type: Option<Ty>,
    pub(super) callback_lifetimes: super::callback_lifetimes::CallbackLifetimes,
    pub(super) actor_callbacks: super::actor_callbacks::ActorCallbacks,
    /// Handler-local checker bindings that name one authored actor field.
    pub(super) actor_field_binding_ids: HashMap<TypeBindingId, (crate::NominalId, u32)>,
    /// State fields of the current actor: name, declared mutability, and
    /// declaration site. Drives the purity checks on bare field assignment
    /// and the immutable-field assignment diagnostic (a `let` or bare field
    /// may only be assigned inside `init`; handlers and methods must declare
    /// the field with `var` to write it).
    pub(super) current_actor_fields: Vec<ActorFieldInfo>,
    /// State fields of the current actor that some handler, method or hook
    /// consumes, with that body's name and first consume site. The
    /// seat is empty from the consume until its replacement is stored, so a
    /// fault in between leaves nothing for `#[on(crash)]` to read.
    pub(super) actor_consumed_state: HashMap<String, (String, Span)>,
    /// While checking an `#[on(crash)]` body: the hook's bindings of those
    /// consumed fields, keyed by binding identity so a parameter or local that
    /// shadows a field is never mistaken for it.
    pub(super) crash_hook_consumed_fields: HashMap<TypeBindingId, String>,
    /// Nesting depth of "this expression is the BASE of a projection, not a
    /// whole-value use".
    ///
    /// Reading `h.sock` reads `h` too, but only as the address the projection
    /// starts from — it does not hand anyone the whole aggregate. Without the
    /// distinction the partially-moved-root rule would reject every sibling
    /// access after a field transfer, which is exactly the precision the rule
    /// exists to preserve.
    pub(super) place_base_depth: usize,
    /// Nesting depth of "this expression is an assignment TARGET place".
    ///
    /// A target is written, not read: it neither consumes the old value nor
    /// requires one to still be there. Combined with `place_base_depth == 0`
    /// it identifies the OUTERMOST target place, which is exactly the place a
    /// plain `=` re-initializes.
    pub(super) place_write_depth: usize,
    /// How each arm leaf over a borrowed scrutinee place reads it, keyed by
    /// the leaf's pattern span until its resolution is recorded.
    pub(super) pattern_reads: HashMap<SpanKey, ScrutineeRead>,
    /// The place the pattern about to be bound destructures, when the source
    /// is a place at all (`match booking { … }`, `let Booking { … } = booking`).
    ///
    /// A pattern binder takes its field out of that place exactly as
    /// `let t = booking.ticket` does, so the same partial-move bookkeeping has
    /// to see it. Set immediately before [`bind_pattern`] and consumed by the
    /// pattern node it describes: an aggregate subpattern re-sets it for its
    /// own fields, and every other pattern shape drops it, because a variant
    /// payload or a temporary scrutinee is not a field of a caller's place.
    pub(super) pattern_place: Option<(hew_parser::ast::Ident, crate::env::PlacePath)>,
    /// The first pattern bound since the scrutinee that takes a value kept
    /// whole, such as a resource, apart.
    pub(super) opened_owner: Option<Span>,
    /// Actor protocol descriptors (`receive fn` → stable hash-derived `msg_id`),
    /// built once before body checking so the active-mode
    /// `Actor`'s own actor-handle type → `TlsHandler`'s coercion can confirm an
    /// actor's `receive fn`s structurally satisfy a handler trait. Moved into
    /// `TypeCheckOutput::actor_protocol_descriptors` at the end of
    /// `check_program` (no rebuild — see `actor_satisfies_handler_trait`).
    pub(super) actor_protocol_descriptors:
        HashMap<String, crate::actor_protocol::ActorProtocolDescriptor>,
    pub(super) lambda_actor_declarations:
        HashMap<crate::actor_protocol::LambdaActorSite, crate::actor_protocol::LambdaActorIdentity>,
    /// The trait method whose default body is being checked: its lambda
    /// actors take one identity per impl that inherits the default.
    pub(super) checking_trait_default: Option<crate::DefId>,
    /// The formal slot and span of each argument of the call whose bounds
    /// are being enforced.
    pub(super) bound_argument_spans: Vec<(usize, Span)>,
    pub(super) unavailable_default_bodies: HashSet<crate::DefId>,
    pub(super) impl_alias_scopes: Vec<ImplAliasScope>,
    /// When set, the resolver is inside a trait-body context that gives
    /// meaning to `Self::Bar` as a projection into this trait's associated
    /// types. Used to materialize a deferred `Ty::AssocType { base: Self,
    /// trait_name, assoc_name }` when no impl scope is active (e.g.
    /// registering a trait method signature). The carrier is collapsed at
    /// call sites where `Self` is substituted by a concrete type.
    pub(super) current_trait_for_self_projection: Option<crate::DefId>,
    /// Whether WASM32 capability gates (diagnostics and rejections) are enabled.
    ///
    /// Independent of [`Self::pointer_width`]: `wasm_target` governs only
    /// wasm32 capability gates, not the width of `isize`/`usize`.
    pub(super) wasm_target: bool,
    pub(super) sandbox_target: bool,
    /// Language pointer width governing `isize` and `usize`.
    pub(super) pointer_width: crate::PointerWidth,
    /// Whether the program under check is a synthetic `hew eval` REPL fragment.
    ///
    /// When `true`, the whole-program completeness lints (`DeadCode`,
    /// `UnusedImport`, `UnusedVariable`, `UnusedMut`) are suppressed: a binding,
    /// helper, or import that looks unused in one accumulated fragment is
    /// routinely referenced by a later REPL input, so emitting those warnings
    /// is noise rather than signal. Set only by the eval paths.
    pub(super) repl_fragment: bool,
    /// Whether the checker is currently type-checking a stdlib (or built-in
    /// library) source body.
    ///
    /// When `true`, scope-level diagnostic lints (`UnusedVariable`,
    /// `UnusedMut`) emitted by `emit_scope_warnings` are suppressed: they
    /// describe implementation details of the standard library that the user
    /// cannot act on and should not see.  Set transiently in `check_program`
    /// for each non-root module whose path starts with `"std"`, `"hew"`, or
    /// `"ecosystem"`, and cleared once that module's items have been checked.
    /// Distinct from `repl_fragment` (which suppresses all completeness lints
    /// across the whole program): `is_stdlib_source` is scoped per-module so
    /// user code in the same compilation unit still receives its own warnings.
    pub(super) is_stdlib_source: bool,
    /// Set to `true` while `register_stdlib_hew_items` is processing a stdlib
    /// type declaration. Enum-variant `fn_sig` entries inserted in this state carry
    /// `is_builtin_variant: true`, enabling the local-shadows-global rule: if a
    /// user-declared enum in `local_type_defs` has a variant with the same bare
    /// name, body-checking (`check_identifier`) prefers the user's declaration.
    pub(super) in_stdlib_registration: bool,
    /// Allows test fixtures to redeclare prelude traits/types (`Iterator`,
    /// `Display`, `Option`, `Result`) in the root module.
    pub(crate) allow_prelude_redeclaration: bool,
    /// The compilation's one builtin AST, including nested builtin checking.
    pub(super) embedded_prelude: std::sync::Arc<super::EmbeddedPrelude>,
    pub(super) selected_builtin_items: Option<std::sync::Arc<Vec<Spanned<hew_parser::ast::Item>>>>,
    /// Canonical receiver stdlib modules (`std.string`, `std.io`, `std.option`,
    /// `std.result`) selected from the program's module graph so on-disk `HEW_STD`
    /// edits share exact declaration spans and ordinals with `collect_declarations`.
    pub(super) selected_receiver_modules:
        HashMap<&'static str, std::sync::Arc<super::registration::CachedStdlibReceiverModule>>,
    /// Whether this checker has completed its first `check_program` entry.
    /// Caller-seeded configuration remains available to the first program;
    /// every later program starts from structurally fresh program-owned state.
    pub(super) has_checked_program: bool,
    /// Dependency-only finalization shared by roots forked from one checkpoint.
    pub(super) finalization_memo: super::dependency_analysis::FinalizationMemo,
    /// Tracks (span, feature) pairs we've already rejected as errors for WASM.
    pub(super) wasm_reject_spans: HashSet<(SpanKey, WasmUnsupportedFeature)>,
    /// Tracks slice annotation spans we've already rejected so repeated
    /// resolution passes don't emit duplicate diagnostics.
    /// Method rewrites recorded while a type they carry was open.
    pub(super) open_rewrites: Vec<super::literals::OpenRewrite>,
    pub(super) literal_inference: super::literals::LiteralInference,
    /// Literals whose types were open when they were checked.
    pub(super) deferred_literal_patterns: Vec<super::patterns::DeferredLiteralPattern>,
    pub(super) open_literals: Vec<super::literals::OpenLiteral>,
    /// Source constant types, owned by their declarations independently of
    /// lexical aliases and shared with any inference uses.
    pub(super) source_constants: HashMap<crate::DefId, Ty>,
    /// Evaluated module constants, keyed by declaration `DefId`.
    pub(super) typed_constants: HashMap<crate::DefId, crate::compile_time::TypedConstant>,
    pub(super) in_metadata_scope: bool,
    pub(super) metadata_keys: HashMap<crate::DefId, crate::actor_delivery::MetaKey>,
    /// Initializers awaiting type inference or a dependency's value.
    /// Insertion order preserves the dependency walk.
    pub(super) deferred_constants:
        indexmap::IndexMap<crate::DefId, super::constants::DeferredConstant>,
    pub(super) deferred_mailbox_bounds: Vec<super::items::DeferredMailboxBounds>,
    pub(super) deferred_supervisor_bounds: Vec<super::items::DeferredSupervisorBounds>,
    /// Constants currently on the dependency-evaluation stack (cycle detection).
    pub(super) evaluating_constants: Vec<crate::DefId>,
    /// Constants whose initializers have already been checked.
    pub(super) checked_constants: HashSet<crate::DefId>,
    /// Constants that failed checking/evaluation (cycle, overflow, or error).
    pub(super) failed_constants: HashSet<crate::DefId>,
    /// Inferred type arguments for generic function calls that omit explicit
    /// type annotations.  Populated in `check_call` after argument unification.
    pub(super) call_type_args: HashMap<SpanKey, Vec<Ty>>,
    pub(super) callable_value_specializations: BTreeMap<SpanKey, Vec<Ty>>,
    /// Inferred or explicit type arguments for record / enum-struct-variant
    /// initializer sites on user-defined generic types. Populated by
    /// `record_concrete_record_init_type_args` at each emission site.
    ///
    /// Entries are emitted unconditionally (args may still carry a `Ty::Var`
    /// when a coercion arm resolves them only after `check_struct_init`
    /// returns). The fail-closed contract (no `Ty::Var` crosses into HIR) is
    /// enforced at the output boundary by
    /// `validate_record_init_type_args_output_contract` in `admissibility.rs`.
    pub(super) record_init_type_args: HashMap<SpanKey, Vec<Ty>>,
    /// Builtin `Ok`/`Err` constructor calls whose output type may need
    /// checked-output fallback when one side remains unconstrained.
    pub(super) builtin_result_output_type_args: HashMap<SpanKey, (Ty, Ty)>,
    /// Trait-bound checks deferred until inference/defaulting settles.
    pub(super) deferred_bound_checks: Vec<DeferredBoundCheck>,
    pub(super) qualified_projection_checks: Vec<super::resolution::QualifiedProjectionCheck>,
    /// Wire facade calls awaiting a settled value type.
    pub(super) deferred_wire_codecs: Vec<DeferredWireCodec>,
    /// Intrinsic declarations seen during registration: fn name → intrinsic key.
    ///
    /// Populated in `register_fn` for functions with `#[intrinsic("key")]`.
    /// Moved into `TypeCheckOutput::intrinsic_declarations` at `check_program` exit.
    ///
    /// The `E_INTRINSIC_OUTSIDE_FLOOR` gate restricts declarations to
    /// stdlib-floor modules, so every key is already a module-qualified
    /// `std.*` path.
    pub(super) intrinsic_declarations: HashMap<String, String>,
    /// Per-arm pattern resolutions accumulated during match checking.
    ///
    /// Mirrors [`TypeCheckOutput::pattern_resolutions`]; keyed by the arm's
    /// pattern span.  `Ty` values may carry inference variables at insertion
    /// time; `Substitution::resolve` is applied at the `check_program` output
    /// boundary before the map is moved into `TypeCheckOutput`.
    pub(super) pending_pattern_resolutions: HashMap<SpanKey, ArmResolution>,
    pub(super) variant_constructor_plans: HashMap<SpanKey, VariantConstructorPlan>,
    /// Lang-item registry accumulated during trait registration.
    ///
    /// Mirrors [`TypeCheckOutput::lang_items`]. Populated in the
    /// `Item::Trait(td)` arm of `register_top_level` (registration.rs) by
    /// walking `TraitDecl.lang_item` and each `TraitItem::Method.lang_item`
    /// attribute. Duplicate keys raise a `duplicate_definition` error so
    /// the registry remains one-binding-per-key. Moved into the output at
    /// `check_program` exit.
    pub(super) lang_items: crate::LangItemRegistry,
    /// Spans of previously registered lang-item keys, for duplicate-key
    /// diagnostics. Keyed by lang-item string.
    pub(super) lang_item_spans: HashMap<String, Span>,
    /// When a `let name = |...| ...` is being synthesized, holds `name` so that
    /// `synthesize_identifier` can detect a recursive self-reference inside the
    /// closure body and emit `ClosureRecursive` instead of `UndefinedVariable`.
    ///
    /// WHY: by-value closure capture cannot capture a value before construction,
    ///      so recursive self-reference via the let-binding is unsupported in v0.5.
    /// WHEN OBSOLETE: if a `let rec` or fixed-point surface is ratified.
    /// REAL SOLUTION: a proper `letrec`/`fix`-point binder in the type checker.
    pub(super) pending_let_closure_name: Option<String>,
    /// Canonical builtin `Result`/`Option` receiver method signatures, snapshotted
    /// from the compiled-in `std/result.hew` / `std/option.hew` impl blocks at
    /// builtin-registration time, keyed by `(builtin discriminant, method name)`.
    ///
    /// The builtin `Result<T, E>` / `Option<T>` nominals register their methods
    /// (`is_ok`, `unwrap`, …) into `fn_sigs` under the bare keys
    /// `Result::<method>` / `Option::<method>`. A user package may declare its own
    /// `pub type Result` with colliding methods, which land under the SAME bare
    /// keys and clobber the stdlib entries by registration order — so `fn_sigs`
    /// can no longer name the canonical builtin surface for a builtin receiver.
    ///
    /// This table is populated ONLY from the stdlib source and is never written
    /// by user-impl registration, so it is the origin-based source of truth for
    /// dispatch on a builtin `Result`/`Option` receiver. Each entry pairs the
    /// impl's own type parameters with the method signature, so call sites
    /// instantiate the impl parameters from the receiver's type arguments and
    /// leave method-level parameters (`map<U>`) generic.
    pub(super) builtin_result_option_method_sigs:
        HashMap<(crate::BuiltinType, String), (Vec<crate::ParamHead>, FnSig)>,
    /// Canonical runtime-backed `Vec<T>` method signatures parsed from the
    /// compiled-in `std/builtins.hew` inherent impl, paired with the impl's
    /// type parameters. Kept origin-separated from user `Vec` declarations so
    /// builtin dispatch cannot be shadowed.
    pub(super) builtin_vec_method_sigs: HashMap<String, (Vec<crate::ParamHead>, FnSig)>,
    /// Resolved reporting level for every semantic lint (see [`super::run_lints`]).
    ///
    /// Defaults to [`super::LintLevels::from_defaults`]; the CLI layer threads
    /// `--warn` / `--allow` / `--deny` through [`Checker::set_lint_levels`]
    /// before [`Checker::check_program`] runs the lint sweep.
    pub(super) lint_levels: super::LintLevels,
    /// Per-module source text for in-source lint suppression (see
    /// [`super::LintSources`]).
    ///
    /// Empty by default; the CLI installs the program's source(s) through
    /// [`Checker::set_lint_sources`] before [`Checker::check_program`] so the
    /// lint sweep can resolve `// hew:allow(...)` directives.
    pub(super) lint_sources: super::LintSources,
    /// Import type aliases: maps `(importer_module, alias)` → canonical
    /// qualified source identity, for every `import m::{ T as U }` where the
    /// binding name (`U`) differs from the original name (`T`).
    ///
    /// Keyed per-module so aliases from different modules cannot collide
    /// (flat-string keying caused last-write-wins cross-module pollution).
    /// Moved into [`TypeCheckOutput::import_type_name_aliases`] at
    /// `check_program` exit.
    pub(super) import_type_name_aliases: HashMap<ImportBindingKey, String>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) struct IntegerTypeInfo {
    pub(super) width: u8,
    pub(super) signed: bool,
}

/// Known compile-time numeric literal value (for later coercion checks).
#[derive(Debug, Clone)]
pub(super) enum ConstValue {
    /// Exact mathematical value in the `i128` literal carrier.
    Integer(i128),
    Float(f64),
}

/// Resolved declaration of a machine const-generic parameter.
///
/// Mirrors `hew_parser::ast::ConstParam` at the checker layer so the
/// side table (`machine_const_params` on [`Checker`]) does not pin a
/// downstream subsystem to the parser AST shape. The default value
/// is stored as `u64` because only `usize` is admitted.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct MachineConstParamDecl {
    pub name: String,
    /// Only `usize` today; kept as a kind so widening is non-breaking.
    pub ty: MachineConstParamTy,
    /// `None` when the parameter has no `= value` clause.
    pub default: Option<u64>,
}

/// Resolved const-param element type.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum MachineConstParamTy {
    Usize,
}

/// Constexpr-evaluated machine const-argument value at an
/// instantiation site, produced by
/// [`Checker::validate_const_param_arg`].
///
/// Parallel to `hew_hir::mono::ConstValue` (defined in
/// `hew-hir/src/mono/mangle.rs`) so the checker can resolve const-
/// args without taking a dependency on `hew-hir`. Lowering
/// converts this into the HIR variant when populating
/// `MachineMonoKey::const_args`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum MachineConstArgValue {
    /// `usize` const-argument.
    Usize(u64),
}

impl Checker {
    #[must_use]
    #[allow(
        clippy::too_many_lines,
        reason = "initializes every checker field; splitting would scatter defaults"
    )]
    /// Allocate or return the file span index for a compiler-embedded or
    /// non-graph stdlib module so its spans never collide with the root file.
    pub(in crate::check) fn allocate_embedded_file_index(&mut self, dotted_module: &str) -> u32 {
        std::sync::Arc::make_mut(&mut self.file_span_indices)
            .allocate_embedded_module_index(dotted_module)
    }

    pub(super) fn allows_prelude_redeclaration(&self) -> bool {
        self.allow_prelude_redeclaration
    }

    /// Allow the root compilation unit in a unit or integration test to
    /// redeclare protected prelude bindings.
    #[cfg(any(test, feature = "test"))]
    pub fn set_allow_prelude_redeclaration_for_test(&mut self, allow: bool) {
        self.allow_prelude_redeclaration = allow;
    }

    #[must_use]
    #[expect(
        clippy::too_many_lines,
        reason = "initializes all Checker state fields"
    )]
    pub fn new(module_registry: ModuleRegistry) -> Self {
        Self {
            file_span_indices: std::sync::Arc::default(),
            expansions: std::sync::Arc::default(),
            input_provider: None,
            input_references: HashMap::new(),
            compile_time_values: HashMap::new(),
            env: TypeEnv::new(),
            subst: Substitution::new(),
            registry: TraitRegistry::new(),
            module_registry,
            errors: Vec::new(),
            warnings: Vec::new(),
            user_clone_record_seeds: Vec::new(),
            expr_types: HashMap::new(),
            binding_types: HashMap::new(),
            annotation_types: HashMap::new(),
            interpolation_display_types: HashMap::new(),
            unrendered_assertion_operands: HashSet::new(),
            structurally_rendered: HashSet::new(),
            structural_render_visits: 0,
            unbounded_stops: HashSet::new(),
            user_comparison_dispatch: HashMap::new(),
            arithmetic_dispatch: HashMap::new(),
            numeric_operand_coercions: HashMap::new(),
            extern_method_origins: HashMap::new(),
            extern_method_signatures: HashMap::new(),
            registration_origin_module: None,
            canonical_std_module_sources: HashSet::new(),
            embedded_std_files: HashSet::new(),
            canonical_std_graph_modules: HashSet::new(),
            current_module_is_canonical_std: false,
            module_source_paths: HashMap::new(),
            module_item_sources: HashMap::new(),
            current_item_source: None,
            current_item_ordinal: 0,
            entry_selection: None,
            test_entry_selections: None,
            test_entry_module: None,
            file_type_decls: HashMap::new(),
            canonical_std_root_sources: HashSet::new(),
            protected_prelude_declaration_collisions: HashSet::new(),
            actor_self_state_fields: HashSet::new(),
            moves_after_arguments: HashSet::new(),
            actor_deferred_field_decls: HashSet::new(),
            first_stores: HashSet::new(),
            actor_deferred_fields: HashMap::new(),
            checking_actor_init: false,
            for_loop_plans: HashMap::new(),
            borrowed_element_index_reads: HashSet::new(),
            borrowed_element_option_reads: HashSet::new(),
            is_type_patterns: HashMap::new(),
            expr_type_source_modules: HashMap::new(),
            method_call_receiver_kinds: HashMap::new(),
            method_call_discharges_receiver: HashSet::new(),
            trait_qualified_calls: HashSet::new(),
            resource_close: HashMap::new(),
            linear_abandon: HashMap::new(),
            source_extern_declarations: Vec::new(),
            pending_offloads: Vec::new(),
            current_module_direct_imports: BTreeSet::new(),
            current_module_direct_import_bindings: Vec::new(),
            actor_handler_state_guards: HashMap::new(),
            pending_lowering_facts: BTreeMap::new(),
            deferred_hashmap_admission: BTreeMap::new(),
            deferred_collection_value_copy: BTreeMap::new(),
            deferred_hashset_admission: BTreeMap::new(),
            deferred_vec_admission: BTreeMap::new(),
            deferred_builtin_clone_admission: BTreeMap::new(),
            shadowed_method_type_param_reports: HashSet::new(),
            generic_requirements: HashMap::new(),
            generic_fn_instantiation_sites: Vec::new(),
            unbounded_instantiations: super::expressions::UnboundedInstantiations::default(),
            method_call_rewrites: HashMap::new(),
            serial_layouts: HashMap::new(),
            resolved_calls: HashMap::new(),
            width_casts: HashMap::new(),
            try_width_casts: HashMap::new(),
            actor_method_dispatch: HashMap::new(),
            actor_delivery_calls: HashMap::new(),
            machine_method_dispatch: HashMap::new(),
            tail_ok_coercions: HashSet::new(),
            yield_ok_coercions: HashSet::new(),
            failing_generators: HashSet::new(),
            result_return_coercions: HashMap::new(),
            field_shorthand_values: Vec::new(),
            assign_target_kinds: HashMap::new(),
            assign_target_shapes: HashMap::new(),
            indexed_place_operations: HashMap::new(),
            stack_hints: Vec::new(),
            type_defs: HashMap::new(),
            fn_sigs: HashMap::new(),
            builtin_call_targets: HashMap::new(),
            import_fn_name_aliases: HashMap::new(),
            published_bare_function_owners: HashMap::new(),
            published_bare_const_owners: HashMap::new(),
            file_import_const_exports: HashMap::new(),
            recovery_kinds: HashMap::new(),
            chain_values: Vec::new(),
            call_result_expectations: Vec::new(),
            deferred_argument_projections: None,
            probing_projection_arguments: false,
            call_argument_slots: HashMap::new(),
            io_timeouts: HashSet::new(),
            call_default_arguments: HashMap::new(),
            next_default_span: 0,
            spawn_argument_slots: HashMap::new(),
            supervisor_wiring: HashMap::new(),
            supervisor_startup_order: HashMap::new(),
            supervisor_restart_budgets: HashMap::new(),
            supervisor_child_edges: std::collections::BTreeMap::new(),
            named_argument_calls: HashSet::new(),
            argument_labels: HashMap::new(),
            effect_graph: super::effects::EffectGraph::default(),
            direct_call_targets: HashMap::new(),
            indirect_call_candidates: HashMap::new(),
            expression_value_candidates: HashMap::new(),
            callable_formals: HashMap::new(),
            generic_trait_call_arguments: HashMap::new(),
            pending_callable_arguments: HashMap::new(),
            aggregate_field_candidates: HashMap::new(),
            loop_value_candidates: HashMap::new(),
            callable_return_candidates: HashMap::new(),
            callable_receiver_outputs: HashMap::new(),
            trait_method_ids: HashMap::new(),
            impl_method_declaration_ids: HashMap::new(),
            consuming_methods: HashSet::new(),
            root_value_bindings: HashSet::new(),
            handle_bearing_structs: HashSet::new(),
            c_abi: crate::c_abi::SourceCAbi::default(),
            open_enums: HashSet::new(),
            opaque_type_ids: HashSet::new(),
            handle_bearing_dirty: false,
            refresh_call_count: 0,
            receive_generator_methods: HashSet::new(),
            receive_fails_methods: BTreeSet::new(),
            view_submitted_fails_methods: HashMap::new(),
            completion_call_edges: Vec::new(),
            actor_receive_methods: HashSet::new(),
            type_def_inference_holes: HashMap::new(),
            fn_sig_inference_holes: HashMap::new(),
            deferred_inference_holes: Vec::new(),
            deferred_call_returns: Vec::new(),
            deferred_cast_checks: Vec::new(),
            deferred_negate_checks: Vec::new(),
            deferred_range_bound_checks: Vec::new(),
            deferred_is_checks: BTreeMap::new(),
            deferred_monomorphic_sites: Vec::new(),
            reported_inference_vars: HashSet::new(),
            fn_def_spans: HashMap::new(),
            fn_visibility: HashMap::new(),
            test_fn_names: HashSet::new(),
            type_def_spans: HashMap::new(),
            type_visibility: HashMap::new(),
            type_namespace_owners: HashMap::new(),
            flat_file_import_pub_spans: HashMap::new(),
            registered_flat_file_import_sources: HashSet::new(),
            registered_stdlib_hew_sources: HashSet::new(),
            generic_ctx: Vec::new(),
            current_type_param_bounds: Vec::new(),
            machine_const_params: HashMap::new(),
            reported_type_def_bound_violations: HashSet::new(),
            reported_actor_handle_type_spans: HashSet::new(),
            reported_unknown_dyn_traits: HashSet::new(),
            refused_import_names: HashSet::new(),
            diagnostic_sites: super::advice::DiagnosticSites::default(),
            impl_target: None,
            undeclared_machine_names: HashSet::new(),
            current_return_type: None,
            inferred_lambda: None,
            current_failure_edge: None,
            failure_edge_inferred: false,
            in_generator: false,
            implied_display_context: None,
            suspension_operands: HashSet::new(),
            prepared_inputs: Vec::new(),
            loop_depth: 0,
            deferred_body: None,
            loop_labels: Vec::new(),
            modules: HashSet::new(),
            known_types: HashSet::new(),
            type_aliases: BTreeMap::new(),
            dispatch: super::dispatch_table::DispatchTable::default(),
            checking_declaration: None,
            enclosing_bodies: HashMap::new(),
            trait_defs: HashMap::new(),
            trait_super: HashMap::new(),
            trait_impls: BTreeMap::new(),
            trait_selection: None,
            trait_method_selections: None,
            active_trait_proofs: Vec::new(),
            conformance: HashMap::new(),
            proven_capabilities: std::sync::Mutex::default(),
            provisional_trait_proofs: 0,
            trait_proof_limit_reached: false,
            assumed_facts: None,
            trait_proof_site: None,
            source_impl_declarations: HashMap::new(),
            rejected_impl_declarations: HashSet::new(),
            reported_unknown_bounds: HashSet::new(),
            trait_impl_method_names: HashMap::new(),
            impl_method_binders: HashMap::new(),
            impl_bounds: HashMap::new(),
            primitive_trait_impls: HashMap::new(),
            supervisor_children: HashMap::new(),
            supervisor_child_slots: HashMap::new(),
            children_sites: HashMap::new(),
            dyn_trait_coercions: HashMap::new(),
            structural_witnesses: Vec::new(),
            trait_object_layouts: HashMap::new(),
            error_conversions: HashMap::new(),
            from_impls: Vec::new(),
            deferred_literal_conversions: BTreeMap::new(),
            deferred_variadic_arguments: BTreeMap::new(),
            dyn_trait_method_calls: HashMap::new(),
            closure_capture_facts: HashMap::new(),
            generator_capture_facts: HashMap::new(),
            generator_frame_sources: HashMap::new(),
            generator_alive_values: HashMap::new(),
            refused_generator_captures: Vec::new(),
            generator_frame: None,
            select_sources: HashMap::new(),
            task_lifetimes: super::task_lifetimes::TaskLifetimes::default(),
            closure_escape_facts: HashMap::new(),
            constructor_signatures: HashMap::new(),
            actor_spawn_args: HashMap::new(),
            lambda_capture_depth: None,
            var_self_receiver: None,
            machine_body_owner: None,
            lambda_captures: Vec::new(),
            lambda_capture_facts: Vec::new(),
            capture_takes: Vec::new(),
            lent_payloads: HashMap::new(),
            reportable_imports: Vec::new(),
            protected_prelude_bindings: HashMap::new(),
            import_binding_spans: HashMap::new(),
            user_modules: HashSet::new(),
            module_fn_exports: HashSet::new(),
            module_type_exports: HashMap::new(),
            module_import_bindings: HashMap::new(),
            canonical_lifecycle_import_authority: HashSet::new(),
            reported_type_visibility_violations: HashSet::new(),
            reported_undefined_named_types: HashSet::new(),
            reported_borrow_types_outside_extern: HashSet::new(),
            reported_gen_return_spellings: HashSet::new(),
            impls_registered: false,
            declared_type_param_names: HashSet::new(),
            scope_local_type_params_only: false,
            declared_nominal_type_names: HashSet::new(),
            unqualified_to_module: HashMap::new(),
            published_bare_type_owners: HashMap::new(),
            call_graph: HashMap::new(),
            current_function: None,
            in_for_binding: false,
            direct_for_iterable: None,
            pending_pattern_plans: HashMap::new(),
            invalid_pattern_plan_spans: HashSet::new(),
            in_receive_fn: false,
            in_actor_handler_context: false,
            in_lambda_actor_body: false,
            in_unsafe: false,
            task_scope_depth: 0,
            current_module: None,
            defs: crate::DefTable::new(),
            scopes: super::scope::Scopes::new(),
            seed_defs: None,
            session_type_seed: None,
            extern_table: crate::extern_table::ExternTable::new(),
            contractless_extern_occurrences: std::collections::HashMap::new(),
            reported_declaration_collisions: std::collections::HashSet::new(),
            nominal_namespace_claims: HashMap::new(),
            machine_variant_ids: HashMap::new(),
            cross_module_colliding_record_names: HashSet::new(),
            current_module_idx: 0,
            local_type_defs: HashSet::new(),
            source_type_defs: HashSet::new(),
            current_self_type: None,
            current_actor_type: None,
            actor_field_binding_ids: HashMap::new(),
            actor_callbacks: super::actor_callbacks::ActorCallbacks::default(),
            callback_lifetimes: super::callback_lifetimes::CallbackLifetimes::default(),
            current_actor_fields: Vec::new(),
            actor_consumed_state: HashMap::new(),
            crash_hook_consumed_fields: HashMap::new(),
            place_base_depth: 0,
            place_write_depth: 0,
            pattern_reads: HashMap::new(),
            pattern_place: None,
            opened_owner: None,
            actor_protocol_descriptors: HashMap::new(),
            lambda_actor_declarations: HashMap::new(),
            checking_trait_default: None,
            bound_argument_spans: Vec::new(),
            unavailable_default_bodies: HashSet::new(),
            impl_alias_scopes: Vec::new(),
            current_trait_for_self_projection: None,
            wasm_target: false,
            sandbox_target: false,
            pointer_width: crate::PointerWidth::Bits64,
            repl_fragment: false,
            is_stdlib_source: false,
            in_stdlib_registration: false,
            allow_prelude_redeclaration: false,
            embedded_prelude: std::sync::Arc::default(),
            selected_builtin_items: None,
            selected_receiver_modules: HashMap::new(),
            must_use_types: HashSet::new(),
            has_checked_program: false,
            finalization_memo: super::dependency_analysis::FinalizationMemo::default(),
            wasm_reject_spans: HashSet::new(),
            open_rewrites: Vec::new(),
            literal_inference: super::literals::LiteralInference::default(),
            deferred_literal_patterns: Vec::new(),
            open_literals: Vec::new(),
            source_constants: HashMap::new(),
            typed_constants: HashMap::new(),
            in_metadata_scope: false,
            metadata_keys: HashMap::new(),
            deferred_constants: indexmap::IndexMap::new(),
            deferred_mailbox_bounds: Vec::new(),
            deferred_supervisor_bounds: Vec::new(),
            evaluating_constants: Vec::new(),
            checked_constants: HashSet::new(),
            failed_constants: HashSet::new(),
            call_type_args: HashMap::new(),
            callable_value_specializations: BTreeMap::new(),
            record_init_type_args: HashMap::new(),
            builtin_result_output_type_args: HashMap::new(),
            deferred_bound_checks: Vec::new(),
            qualified_projection_checks: Vec::new(),
            deferred_wire_codecs: Vec::new(),
            intrinsic_declarations: HashMap::new(),
            pending_let_closure_name: None,
            pending_pattern_resolutions: HashMap::new(),
            variant_constructor_plans: HashMap::new(),
            lang_items: crate::LangItemRegistry::new(),
            lang_item_spans: HashMap::new(),
            builtin_result_option_method_sigs: HashMap::new(),
            builtin_vec_method_sigs: HashMap::new(),
            lint_levels: super::LintLevels::from_defaults(),
            lint_sources: super::LintSources::new(),
            import_type_name_aliases: HashMap::new(),
        }
    }

    /// Refuse distributed operations before generating interpreter bytecode.
    pub fn enable_sandbox_target(&mut self) {
        self.sandbox_target = true;
    }

    /// Enable WASM32 capability gates (validation errors and warnings).
    ///
    /// This controls capability gates only; call [`Self::set_pointer_width`]
    /// to select the width of `isize` and `usize`.
    pub fn enable_wasm_target(&mut self) {
        self.wasm_target = true;
    }

    /// Set the language pointer width governing `isize` and `usize`.
    ///
    /// Controls integer range checks, literal fitting, constant evaluation,
    /// and numeric width casts for `isize`/`usize`. Independent of
    /// [`Self::enable_wasm_target`], which governs only wasm32 capability
    /// gates.
    pub fn set_pointer_width(&mut self, width: crate::PointerWidth) {
        self.pointer_width = width;
    }

    /// Override the per-lint reporting levels for the semantic lint sweep.
    ///
    /// The integration seam for the CLI: a front end parses `--warn` /
    /// `--allow` / `--deny` (and any in-source overrides) into a
    /// [`super::LintLevels`] and installs it here before
    /// [`Checker::check_program`]. When left unset the checker uses
    /// [`super::LintLevels::from_defaults`].
    pub fn set_lint_levels(&mut self, levels: super::LintLevels) {
        self.lint_levels = levels;
    }

    /// Install the program's source text for in-source lint suppression.
    ///
    /// The checker only carries byte-offset spans, so the front end hands it
    /// the source(s) here — keyed by module — before [`Checker::check_program`].
    /// The lint sweep then resolves `// hew:allow(...)` directives against the
    /// source owning each finding's span. When left unset, no in-source
    /// suppression is applied (CLI `--allow` still works).
    pub fn set_lint_sources(&mut self, sources: super::LintSources) {
        self.lint_sources = sources;
    }

    /// Language pointer width in bits (`32` or `64`), as configured via
    /// [`Self::set_pointer_width`].
    ///
    /// Derived from the compilation session's target rather than host
    /// `cfg!(target_pointer_width)` or `wasm_target`, keeping `isize`/`usize`
    /// classification, literal-fit ranges, and constant evaluation consistent
    /// across cross-compilation and the 64-bit browser VM.
    #[must_use]
    pub(super) fn pointer_width(&self) -> u8 {
        self.pointer_width.bits()
    }

    /// Mark the program under check as a synthetic `hew eval` REPL fragment,
    /// suppressing the whole-program completeness lints. See
    /// [`Checker::repl_fragment`].
    pub fn set_repl_fragment(&mut self) {
        self.repl_fragment = true;
    }

    /// Mark the checker as currently processing a stdlib or built-in library
    /// source body, suppressing scope-level lints (`UnusedVariable`,
    /// `UnusedMut`) for those bodies.
    ///
    /// Set transiently by `check_program` around each non-root module whose
    /// path starts with `"std"`, `"hew"`, or `"ecosystem"`.  Cleared after
    /// that module's items have been checked.  Distinct from
    /// [`set_repl_fragment`](Self::set_repl_fragment) which suppresses ALL
    /// completeness lints across the whole program; this flag is scoped
    /// per-module so the user's own code in the same compilation unit still
    /// receives its warnings.
    pub fn set_stdlib_source(&mut self) {
        self.is_stdlib_source = true;
    }

    /// Extract the module registry after type checking is done.
    ///
    /// This transfers ownership of the registry (with its cached module data)
    /// so it can be passed to the enricher.
    #[must_use]
    pub fn into_module_registry(self) -> ModuleRegistry {
        self.module_registry
    }

    /// Borrow the module registry (for read-only access after checking).
    #[must_use]
    pub fn module_registry(&self) -> &ModuleRegistry {
        &self.module_registry
    }
}

impl Default for Checker {
    fn default() -> Self {
        Self::new(ModuleRegistry::new(vec![]))
    }
}

#[cfg(test)]
mod tests {
    use super::{CallableCandidate, IndirectCallCandidates, SpanKey, MAX_PROJECTION_DEPTH};
    use crate::env::TypeBindingId;
    use crate::DefTable;

    #[test]
    fn mixed_candidate_wrappers_stay_depth_bounded_on_small_stack() {
        std::thread::Builder::new()
            .stack_size(1024 * 1024)
            .spawn(|| {
                let owner = DefTable::new().mint_nominal_for_test("Node");
                let site = SpanKey::in_module(&(0..1), 0);
                let formal = TypeBindingId(1);
                let mut current = IndirectCallCandidates::single(CallableCandidate::Formal(formal));

                for step in 0..5_000 {
                    current = match step % 5 {
                        0 => current.project_member(Some(owner), step),
                        1 => current.project_member(None, step),
                        2 => current.task_results(),
                        3 => current.erased(site.clone()),
                        _ => IndirectCallCandidates::sequence(vec![current]),
                    };
                    assert!(
                        current.max_nesting_depth_capped(MAX_PROJECTION_DEPTH + 1)
                            <= MAX_PROJECTION_DEPTH
                    );
                }

                assert!(current.may_be_unknown);
                assert_eq!(
                    current.known,
                    vec![CallableCandidate::AnyMember(Box::new(
                        CallableCandidate::Formal(formal),
                    ))]
                );
            })
            .expect("spawn")
            .join()
            .expect("5000-step candidate wrapping overflowed small stack");
    }
}
