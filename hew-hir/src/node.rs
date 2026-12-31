use rustc_hash::{FxHashMap as HashMap, FxHashSet as HashSet};
use std::sync::Arc;

use hew_parser::ast::{BinaryOp, Span, UnaryOp};
use hew_types::RcIntrinsicOp;
use hew_types::TryConversionKind;
use hew_types::{
    ChildSlot, DefId, ExecutionContextReader, ImplId, MethodTargetFamily, ResolvedTy, TyPattern,
    VariantMatch,
};

use crate::ids::{BindingId, HirNodeId, ItemId, ResolvedRef, ScopeId, SiteId};
use crate::value_class::{ResourceMarker, TypeClassTable};
use crate::IntentKind;

/// Checked spawn input binding after default provider calls have been lowered.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum HirSpawnSlot {
    Written(usize),
    Default,
    /// Index in the operand list, evaluated after field defaults, not with
    /// written inputs. The expression is an ordinary checked provider call.
    ArgumentDefault(usize),
}

/// Lexical boundaries that pattern lowering flattens into ordinary control flow.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct HirPatternScopes {
    /// A taking `let ... else` introduces its names after the initializer succeeds.
    pub continuations: HashMap<SiteId, ScopeId>,
    /// Each copy of a condition chain's `else` leaves the first binding arm.
    pub fallthroughs: HashMap<SiteId, ScopeId>,
}

#[derive(Debug, Clone, PartialEq)]
pub struct HirModule {
    /// Structural analysis shared by immutable library functions.
    pub function_proofs: crate::verify::FunctionProofs,
    pub pattern_scopes: HirPatternScopes,
    /// Start of the callable-local binding range available to synthesized
    /// bodies that embed expressions from this module.
    pub first_synthetic_binding: BindingId,
    /// One compiler-generated interactive entry and its persistent bindings.
    /// The entry's source parameters describe retained values; SIR lowers them
    /// as session-owned places, not value transfers at invocation entry.
    pub session_entry: Option<HirSessionEntry>,
    /// Authored origins of generated spans, shared with checker diagnostics.
    /// HIR node spans and checked-site identities retain their semantic keys.
    pub source_origins: Arc<hew_types::check::SourceSpanOrigins>,
    /// Original checker identities for lowered source expressions.
    pub checked_sites: HashMap<SiteId, hew_types::SpanKey>,
    /// The last bound operand at each of these sites is a checked duration.
    pub io_timeouts: HashSet<SiteId>,
    /// Checker-selected storage protocols for indexed writable paths.
    pub indexed_place_operations: HashMap<SiteId, hew_types::WritableIndex>,
    pub items: Vec<HirItem>,
    /// Source-module attribution for non-root top-level HIR items, keyed by
    /// item id. Diagnostics emitted while verifying one of these items inherit
    /// the same dotted module key used by `HirDiagnostic::source_module`.
    pub diagnostic_source_modules: HashMap<ItemId, String>,
    /// The file span index (`hew_parser::module::FileSpanIndices`) each item
    /// with a body was lowered from: 0 for the root file. Every site and scope
    /// inside the item indexes that file.
    pub item_files: HashMap<ItemId, u32>,
    /// The concrete or generic `Self` of each impl method body, keyed by item
    /// id: the receiver a person names the method by (`i64` in `i64.describe`).
    pub item_receivers: HashMap<ItemId, ResolvedTy>,
    /// Function items whose bodies provably index the root file's source:
    /// those lowered from module index 0, excluding trait default bodies
    /// whose trait lives in another file, which index that file's source.
    ///
    /// A positive record: presence makes a caret against the root source
    /// safe, absence degrades to a bare diagnostic line. It is never inferred
    /// from absence in `diagnostic_source_modules`, so a missing entry there
    /// cannot produce a false root caret.
    pub root_item_ids: HashSet<ItemId>,
    /// Checker-selected process entry and its complete typed exit contract.
    /// Downstream layers join on the plan's declaration identity and execute
    /// its action without rediscovering either fact.
    pub entry_exit_plan: Option<hew_types::EntryExitPlan>,
    /// Checker-selected test entries in dispatcher ordinal order. Each entry
    /// retains its own typed process-exit action.
    pub test_entry_plans: Vec<hew_types::TestEntryPlan>,
    /// The checker's layout of every trait object the program names, keyed
    /// by its canonical type: the one slot list dispatch and tables read.
    pub trait_object_layouts:
        Arc<std::collections::BTreeMap<ResolvedTy, hew_types::TraitObjectLayout>>,
    /// Declared type markers and resource lifecycle metadata, keyed by type
    /// name: `(marker, close_method_name)`, where the close method is set only
    /// for `@resource` types. Ownership classification comes from the
    /// checker's `TypeFacts`, not from this table.
    pub type_classes: TypeClassTable,
    /// Type arguments observed at generic calls and function values.
    /// Keyed by the `SiteId` of the `HirExpr`: `Call` identifies an invocation;
    /// `BindingRef` with `ResolvedRef::Item` identifies a function value.
    /// Both retain the generic declaration as their origin. Static trait
    /// calls (including mutable receiver calls) record the method's arguments
    /// here; SIR binds the selected impl's parameters from the receiver and
    /// prepends them when it requests the concrete method instance.
    ///
    /// Inside a generic body the recorded arguments may name the enclosing
    /// function's type parameters; SIR substitutes them when it requests the
    /// concrete callee.
    pub call_site_type_args: HashMap<SiteId, Vec<ResolvedTy>>,
    /// Supervisor child accessor sites, translated from the checker's
    /// span-keyed `supervisor_child_slots`. The declaration determines whether
    /// the projection produces a singleton or a children set.
    pub supervisor_child_slots: HashMap<SiteId, ChildSlot>,
    /// Distinct regex patterns used in match arms, deduplicated by pattern
    /// string. Each entry's `literal_id` is its index here, which later layers
    /// use directly as the global-slot reference.
    pub regex_literals: Vec<HirRegexLiteral>,
    /// The compilation's declaration table: every `DefId` in the module
    /// indexes it, and it is the only renderer of a declaration path.
    pub defs: Arc<hew_types::DefTable>,
}

#[derive(Debug, Clone, PartialEq)]
pub struct HirSessionEntry {
    pub declaration: DefId,
    pub bindings: Vec<HirSessionBinding>,
}

#[derive(Debug, Clone, PartialEq)]
pub struct HirSessionBinding {
    pub binding: HirBinding,
    pub slot: u32,
    pub retained: bool,
    pub contents: hew_types::session::SessionContents,
}

#[derive(Debug, Clone, PartialEq)]
pub enum HirItem {
    Function(Arc<HirFn>),
    TypeDecl(HirTypeDecl),
    Record(HirRecordDecl),
    Actor(HirActorDecl),
    Supervisor(HirSupervisorDecl),
    /// The impl's structural metadata (trait/self pair, associated types).
    /// Its methods are also emitted as separate [`HirItem::Function`] items
    /// under qualified names (`<self_type_name>::<method>`).
    Impl(HirImplBlock),
    /// One function of an `extern` block. It has no body: the symbol is
    /// satisfied at link time by the runtime or a stdlib static library.
    ExternFn(HirExternFn),
    /// A module-level `const`. References keep this item's identity and
    /// materialize the value in SIR.
    Const(HirConst),
}

#[derive(Debug, Clone, PartialEq)]
pub struct HirConst {
    pub id: ItemId,
    pub node: HirNodeId,
    pub declaration: DefId,
    pub name: String,
    pub ty: ResolvedTy,
    /// Constant-folded initializer value.
    pub value: HirExpr,
    pub span: Span,
}

/// The module an `extern` block was declared in, recorded positively for
/// diagnostics and attribution. Inferring it from absence in
/// `HirModule::diagnostic_source_modules` would conflate a root extern with a
/// std extern whose attribution was lost, and there is deliberately no
/// `Unknown` variant, so every construction site must decide.
///
/// It plays no part in string-return ownership: `string`, `bytes` and `Vec<T>`
/// cross an `extern` boundary as the runtime's own carriers.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ExternProvenance {
    /// The root compilation unit (module index 0).
    Root,
    /// A named module's dotted path (`std.io`, `subpkg.helper`).
    Module(String),
}

impl ExternProvenance {
    /// Whether this provenance names a standard-library module, recognized by
    /// its `std` path prefix.
    #[must_use]
    pub fn is_stdlib(&self) -> bool {
        match self {
            Self::Root => false,
            Self::Module(name) => {
                name == "std" || name.starts_with("std.") || name.starts_with("std::")
            }
        }
    }
}

/// The source spelling of one `extern` parameter.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct HirExternParamSite {
    pub name: String,
    /// The type annotation as the declaring file spells it.
    pub ty: String,
    /// From the name through the type.
    pub span: Span,
}

/// Lowered extern function declaration — see [`HirItem::ExternFn`].
#[derive(Debug, Clone, PartialEq)]
pub struct HirExternFn {
    pub failure_domain: hew_types::CallableFailureDomain,
    pub id: ItemId,
    pub node: HirNodeId,
    /// Checker-owned source declaration identity.  `name` is the C/linker
    /// endpoint and can be shared by declarations from distinct modules.
    pub declaration: DefId,
    pub name: String,
    /// The checked foreign ABI: `"C"` or the stable runtime boundary `"rt"`.
    pub abi: String,
    /// Parameter types and ownership in declaration order. Names are dropped
    /// because extern functions have no body or parameter binding scope.
    pub params: Vec<hew_types::CallableParameter<ResolvedTy>>,
    pub return_ty: ResolvedTy,
    pub provenance: ExternProvenance,
    /// Typed runtime authority declared on this stdlib extern, if any.
    pub runtime_capability: Option<hew_types::ExternRuntimeCapability>,
    /// The checker validated `#[offload]` on this declaration: a call parks
    /// its task while the C function runs on the blocking pool.
    pub offload: Option<hew_types::extern_table::OffloadKind>,
    /// A C variadic declaration (`fn printf(fmt: *const u8, ...) -> i32;`):
    /// a call passes `params` and then its further arguments, already given
    /// C's default argument promotions by the checker.
    pub is_variadic: bool,
    pub span: Span,
    /// Each declared parameter as written, for diagnostics that point at one.
    /// Empty for a declaration synthesized from an `#[extern_symbol]` method,
    /// which has no `extern` block to point into.
    pub param_sites: Vec<HirExternParamSite>,
    /// Source span of the declared return type, when the declaration has one.
    pub return_site: Option<Span>,
}

/// See [`HirItem::Impl`].
#[derive(Debug, Clone, PartialEq)]
pub struct HirImplBlock {
    pub id: ItemId,
    pub node: HirNodeId,
    /// Checker-owned declaration identity of the implemented trait; `None`
    /// for inherent impls or unresolved trait bounds.
    pub trait_id: Option<hew_types::DefId>,
    pub is_inherent: bool,
    /// Display name of the implemented trait, e.g. `Some("Iterator")`, derived
    /// from [`Self::trait_id`]; `None` for inherent impls or unresolved traits.
    pub trait_name: Option<String>,
    /// User nominal target, e.g. `"VecIter"`. Builtin nominals are rejected
    /// at lowering time with `ImplBlockShapeNotLowered`.
    pub self_type_name: String,
    /// Checker-owned receiver type head of the impl target, as a receiver of
    /// that type dispatches through it (`ResolvedTy::impl_receiver_instance`).
    /// `None` when the target cannot anchor trait dispatch.
    pub self_type: Option<hew_types::ReceiverHead>,
    /// Outer type parameters on the impl, e.g. `["T"]` for
    /// `impl<T> Iterator for VecIter<T>`.
    pub type_params: Vec<hew_types::ParamHead>,
    /// Associated-type bindings declared on the impl
    /// (e.g. `type Item = T;` → `("Item", ResolvedTy::TypeParam("T"))`).
    pub type_aliases: Vec<(String, ResolvedTy)>,
    /// Surface method names (e.g. `"show"`), parallel to `method_item_ids`.
    /// The emitted `HirFn` owns each physical symbol.
    pub method_names: Vec<String>,
    /// Declaring trait for each method in `method_names`, parallel to
    /// `method_item_ids`. For an inline supertrait method in `impl Sub for T`,
    /// this records the supertrait that declared the method, not `Sub`.
    pub method_declaring_traits: Vec<String>,
    /// Checker-published implementation-method declaration identities,
    /// parallel to `method_names`. Direct `CallTarget::ImplMethod` calls use
    /// this identity to project to the emitted impl-method symbol.
    pub method_ids: Vec<Option<hew_types::DefId>>,
    /// Exact HIR item identities of the emitted impl-method bodies, parallel
    /// to `method_names`.
    pub method_item_ids: Vec<ItemId>,
    pub span: hew_parser::ast::Span,
}

impl HirImplBlock {
    /// Physical symbol of a uniquely named method. Colliding implementations
    /// add a declaration-owned suffix in HIR.
    #[must_use]
    pub fn method_symbol(self_type_name: &str, method_name: &str) -> String {
        format!("{self_type_name}::{method_name}")
    }
}

// ── Actor declarations ───────────────────────────────────────────────────────

#[derive(Debug, Clone, PartialEq)]
pub struct HirActorDecl {
    pub id: ItemId,
    pub node: HirNodeId,
    /// Exact checker-owned actor declaration identity.
    pub declaration: DefId,
    pub name: String,
    /// Defining module, `None` for the root file. Imported actors keep it even
    /// when a file-path import flattens their items, so two same-named actors
    /// from different modules get distinct layout keys and symbols.
    pub defining_module: Option<String>,
    /// Generic type parameters declared on the actor (`actor Worker<T>`).
    ///
    /// SIR uses these names to specialize the actor's state and member bodies
    /// for each demanded closed handle type. Generic origins remain templates;
    /// only their concrete instances reach physical lowering.
    pub type_params: Vec<hew_types::ParamHead>,
    /// State fields in source order, which the runtime layout follows.
    pub state_fields: Vec<HirField>,
    pub init: Option<HirActorInit>,
    /// Present only when the mailbox needs construction operands.
    pub mailbox_bounds: Option<Box<HirMailboxBounds>>,
    pub receive_handlers: Vec<HirActorReceiveFn>,
    /// Plain methods on the actor (not lifecycle hooks). MIR emits one
    /// `{Actor}__fn__{name}` callable per entry, entered from the actor's own
    /// handlers, hooks, `init`, and sibling methods; the body reads and writes
    /// state through the same field instructions a handler uses.
    pub methods: Vec<HirActorMethod>,
    /// `#[on(...)]` lifecycle hooks; the checker has already enforced
    /// uniqueness per kind.
    pub lifecycle_hooks: Vec<HirLifecycleHook>,
    /// Per-actor owned managed-payload budget in bytes, lowered from the
    /// declaration's parsed `#[max_heap]` attribute. `None` means no
    /// annotation (unbounded); `Some(N)` is a budget of `N` bytes, and
    /// `Some(0)` admits no managed payload. Codegen passes it to the spawn
    /// options.
    pub max_heap_bytes: Option<u64>,
    /// `#[background]`: the actor's turns, waits and timers are not work
    /// (HEW-SPEC-2026 §5.9.1).
    pub is_background: bool,
    /// `actor isolated`: no shared-heap captures are admitted at spawn sites.
    pub is_isolated: bool,
    /// The actor may participate in a reference cycle (checker's
    /// `cycle_capable_actors`).
    pub cycle_capable: bool,
    /// Stable name → `msg_id` mapping for every `receive fn`, plus signature
    /// metadata. Every accepted actor has one, even without handlers.
    pub protocol_descriptor: hew_types::ActorProtocolDescriptor,
    /// `Some(actor(M) -> R)` when this declaration was synthesized from an
    /// `actor |msg| { .. }` expression rather than written in source.
    ///
    /// A lambda actor is an ordinary actor with one handler and its captures
    /// as state; only its handle spelling differs, because the checker types
    /// the expression as the `ActorFn` handle `actor(M) -> R` rather than the
    /// actor's own type. SIR resolves an `ActorFn` target to the declaration
    /// answering to it.
    pub lambda_handle_ty: Option<Box<ResolvedTy>>,
    pub span: Span,
}

#[derive(Debug, Clone, PartialEq)]
pub struct HirMailboxBounds {
    /// One slot per spawn input. Mutable state has no mailbox binding.
    pub inputs: Vec<Option<BindingId>>,
    pub capacity: HirExpr,
    pub waiters: Option<HirExpr>,
}

impl HirActorDecl {
    /// Dotted qualified identity key for this actor: `bank.Account` for an
    /// actor exported by package module `bank`, the bare `Account` for a
    /// root-program actor (`defining_module == None`).
    ///
    /// Matches the checker's qualified `type_defs` keys; native symbols derive
    /// from it through [`crate::mangle_dotted_name`].
    #[must_use]
    pub fn qualified_name(&self) -> String {
        match &self.defining_module {
            Some(module_short) => format!("{module_short}.{}", self.name),
            None => self.name.clone(),
        }
    }
}

#[derive(Debug, Clone, PartialEq)]
pub struct HirActorInit {
    pub declaration: DefId,
    /// State bindings in declaration order, distinct from init parameters.
    pub state_bindings: Vec<HirBinding>,
    pub params: Vec<HirBinding>,
    pub body: HirBlock,
    pub span: Span,
}

#[derive(Debug, Clone, PartialEq)]
pub struct HirActorReceiveFn {
    pub declaration: DefId,
    /// Exact body bindings for the enclosing actor's declaration-order fields.
    pub state_bindings: Vec<HirBinding>,
    pub name: String,
    pub is_generator: bool,
    pub params: Vec<HirBinding>,
    /// For ordinary receive handlers this is the handler return type. For
    /// generator receive handlers this remains the declared yield element type;
    /// the body itself lowers with unit expectation.
    pub return_ty: ResolvedTy,
    pub body: HirBlock,
    /// Compiler-inserted actor-state guard required around this receive body.
    pub state_guard: HirActorStateGuard,
    /// `#[every(<duration>)]` period in nanoseconds.
    pub every_ns: Option<i64>,
    pub span: Span,
}

/// Actor-state guard policy carried by dispatchable actor HIR nodes.
///
/// Only the checker produces these. Consumers match exhaustively, so a new
/// variant (such as `Shared` for read-only handlers) fails to compile until
/// each consumer decides its guard.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum HirActorStateGuard {
    /// Generated dispatch acquires exclusive actor-state access for the body.
    Exclusive,
}

/// Lowered plain method on an actor (not a lifecycle hook).
#[derive(Debug, Clone, PartialEq)]
pub struct HirActorMethod {
    /// The transitive fields required from the live state receiver. Synthesized
    /// bodies without a source contract borrow the complete state.
    pub state_inputs: Option<Vec<u32>>,
    pub declaration: DefId,
    /// The method's own type parameters. SIR requests one body per argument
    /// list its calls select.
    pub type_params: Vec<hew_types::ParamHead>,
    pub state_bindings: Vec<HirBinding>,
    pub name: String,
    pub params: Vec<HirBinding>,
    pub return_ty: ResolvedTy,
    pub body: HirBlock,
    /// Source span of the `fn` declaration (from the parser's
    /// `FnDecl.fn_span`).
    pub span: Span,
}

/// An `#[on(<kind>)]` lifecycle hook; the checker has already validated `kind`.
#[derive(Debug, Clone, PartialEq)]
pub struct HirLifecycleHook {
    pub declaration: DefId,
    pub state_bindings: Vec<HirBinding>,
    pub kind: HirLifecycleHookKind,
    pub name: String,
    pub params: Vec<HirBinding>,
    pub return_ty: ResolvedTy,
    pub body: HirBlock,
    pub span: Span,
}

/// The lifecycle-hook kinds recognized by HEW-SPEC-2026 §9.1.2.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum HirLifecycleHookKind {
    /// `#[on(start)]` — runs once after the actor is spawned and its
    /// `init` block has completed. At most one per actor.
    Start,
    /// `#[on(stop)]` — runs during actor shutdown. May appear multiple
    /// times per actor; runs in lexical declaration order.
    Stop,
    /// `#[on(crash)]` — runs when the actor body traps. Takes the stdlib
    /// crash-info payload parameter and returns the stdlib crash action enum.
    Crash,
    /// `#[on(link)]` — runs when an actor this actor is linked to exits.
    /// Takes the stdlib `CrashNotification` and returns `()`, on this actor's
    /// own dispatch via `HewSysMsg::Exit` delivery.
    Link,
    /// `#[on(down)]` — receives a typed monitor terminal notification.
    Down,
}

// ── Machine declarations ─────────────────────────────────────────────────────

/// Where a machine-level trait bound was written. Enforcement ignores it; it
/// exists so diagnostics can point at a `where` predicate.
#[derive(Debug, Clone, PartialEq)]
pub enum WhereOrigin {
    /// `type Holder<T: Resource>`
    Inline,
    /// `type Holder<T> where T: Resource`, carrying the span of the
    /// predicate's left-hand type.
    WhereClause(Span),
}

/// A `record` declaration. Tuple-form records have empty `fields`; their
/// payload is in `positional_field_tys`.
#[derive(Debug, Clone, PartialEq)]
pub struct HirRecordDecl {
    pub id: ItemId,
    pub node: HirNodeId,
    /// Exact checker-owned record declaration identity.
    pub declaration: DefId,
    pub name: String,
    /// Exporting package module, `None` for the root program; see
    /// [`HirActorDecl::defining_module`].
    pub defining_module: Option<String>,
    pub type_params: Vec<hew_types::ParamHead>,
    /// Payload of a tuple-form record (`record Pair(i64, string)`), kept apart
    /// from [`Self::fields`] so tuple records gain no named-field access.
    pub positional_field_tys: Vec<ResolvedTy>,
    pub fields: Vec<HirField>,
    pub span: Span,
}

impl HirRecordDecl {
    /// Dotted qualified identity key, as [`HirActorDecl::qualified_name`].
    #[must_use]
    pub fn qualified_name(&self) -> String {
        match &self.defining_module {
            Some(module_short) => format!("{module_short}.{}", self.name),
            None => self.name.clone(),
        }
    }
}

// ── Supervisor declarations ──────────────────────────────────────────────────

/// A checked supervisor limit, folded or evaluated at construction.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SupervisorBound<T> {
    Fixed(i64),
    Evaluated(T),
}

#[derive(Debug, Clone, PartialEq)]
pub struct HirSupervisorDecl {
    /// Owning supervisor handle supplied to each incarnation constructor.
    pub owner: HirBinding,
    pub startup_order: Vec<usize>,
    /// Stateless interceptor instantiated inside each declared child turn.
    pub interceptor: Option<HirFn>,
    pub id: ItemId,
    pub node: HirNodeId,
    /// Exact checker-owned supervisor declaration identity.
    pub declaration: DefId,
    /// Exact source-owned identity projected by the later bootstrap adapter.
    pub bootstrap_declaration: DefId,
    pub name: String,
    pub type_params: Vec<hew_types::ParamHead>,
    /// Construction-time config parameters (`supervisor App(config: T)`), in
    /// scope for child init arguments and passed to the bootstrap body.
    pub params: Vec<HirBinding>,
    pub strategy: Option<HirSupervisorStrategy>,
    /// Defaulted by the checker (`10 within 5s`).
    pub max_restarts: SupervisorBound<Box<HirExpr>>,
    pub window_ns: SupervisorBound<Box<HirExpr>>,
    /// Checked policy expression, evaluated once against construction config.
    pub backoff: Option<Box<HirExpr>>,
    pub children: Vec<HirSupervisorChild>,
    pub span: Span,
}

/// One singleton or children set within a supervisor declaration.
#[derive(Debug, Clone, PartialEq)]
pub struct HirSupervisorChild {
    pub name: String,
    /// Checked wiring: init argument index and sibling declaration index.
    pub wiring: Vec<(usize, usize)>,
    /// Complete checked child handle, including any supervisor type parameters.
    pub ty: ResolvedTy,
    pub restart_policy: Option<HirRestartPolicy>,
    pub is_set: bool,
    /// Position among all sibling declarations.
    pub slot_index: u32,
    pub init_args: Vec<(String, HirExpr)>,
    /// The checker's binding of the child's keys, as on
    /// [`HirExprKind::Spawn`].
    pub init_slots: Vec<HirSpawnSlot>,
    /// Presence of a count distinguishes a set with an initial template.
    pub count: Option<HirExpr>,
    pub max: Option<HirExpr>,
    /// Per-child graceful-stop deadline from the `stop:` clause.
    /// `None` means the supervisor default applies.
    pub stop: Option<HirExpr>,
    /// Per-child restart delay from the `backoff:` clause, evaluated once
    /// against construction config. `None` inherits the supervisor's policy.
    pub backoff: Option<HirExpr>,
    /// A registered site for the whole child declaration, blamed by
    /// diagnostics with no narrower expression (a missing required field)
    /// instead of a sentinel.
    pub site: SiteId,
    pub span: Span,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum HirSupervisorStrategy {
    OneForOne,
    OneForAll,
    RestForOne,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum HirRestartPolicy {
    Permanent,
    Transient,
    Temporary,
}

/// Semantic declaration kind, including enums with no inhabited variants.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum HirTypeDeclKind {
    Struct,
    Enum,
}

#[derive(Debug, Clone, PartialEq)]
pub struct HirTypeDecl {
    pub kind: HirTypeDeclKind,
    pub id: ItemId,
    pub node: HirNodeId,
    /// Checker-owned canonical declaration identity. This is the semantic key
    /// for lifecycle and dispatch tables; `name` is presentation/layout text.
    pub declaration: DefId,
    pub name: String,
    /// Defining module; see [`HirActorDecl::defining_module`].
    pub defining_module: Option<String>,
    pub marker: ResourceMarker,
    /// `#[opaque]`: a pointer-width runtime handle. Separate from `marker`
    /// because `BitCopy` also covers non-opaque substrate records.
    pub is_opaque: bool,
    /// `indirect enum`: values are pointers to a heap-allocated tagged union,
    /// which keeps recursive enums finite in size.
    pub is_indirect: bool,
    /// The physical enum has one more case than source lookup exposes.
    pub open_wire: bool,
    pub type_params: Vec<hew_types::ParamHead>,
    /// Struct fields in declaration order; empty for enums.
    pub fields: Vec<HirField>,
    /// Variants in tag order; empty for structs.
    pub variants: Vec<HirVariant>,
    pub span: Span,
}

impl HirTypeDecl {
    /// Dotted qualified identity key, as [`HirActorDecl::qualified_name`].
    #[must_use]
    pub fn qualified_name(&self, defs: &hew_types::DefTable) -> String {
        defs.path(self.declaration).to_string()
    }
}

/// One enum variant with resolved payload types. Its tag is its position in
/// `HirTypeDecl::variants`.
#[derive(Debug, Clone, PartialEq)]
pub struct HirVariant {
    pub name: String,
    pub kind: HirVariantKind,
}

/// Layout flattens tuple and struct payloads into one positional list; struct
/// field names are kept for diagnostics and struct-literal validation.
#[derive(Debug, Clone, PartialEq)]
pub enum HirVariantKind {
    Unit,
    Tuple(Vec<ResolvedTy>),
    Struct(Vec<(String, ResolvedTy)>),
}

impl HirVariant {
    /// Positional payload types in declaration order.
    #[must_use]
    pub fn field_tys(&self) -> Vec<ResolvedTy> {
        match &self.kind {
            HirVariantKind::Unit => Vec::new(),
            HirVariantKind::Tuple(tys) => tys.clone(),
            HirVariantKind::Struct(fields) => fields.iter().map(|(_, ty)| ty.clone()).collect(),
        }
    }

    /// Payload field names parallel to [`field_tys`]; tuple variants get
    /// `0`, `1`, … (used for debug-info member names).
    ///
    /// [`field_tys`]: HirVariant::field_tys
    #[must_use]
    pub fn field_names(&self) -> Vec<String> {
        match &self.kind {
            HirVariantKind::Unit => Vec::new(),
            HirVariantKind::Tuple(tys) => (0..tys.len()).map(|i| i.to_string()).collect(),
            HirVariantKind::Struct(fields) => fields.iter().map(|(n, _)| n.clone()).collect(),
        }
    }

    #[must_use]
    pub fn is_unit(&self) -> bool {
        matches!(self.kind, HirVariantKind::Unit)
    }
}

#[derive(Debug, Clone, PartialEq)]
pub struct HirField {
    pub name: String,
    pub ty: ResolvedTy,
    pub default: Option<HirExpr>,
    /// For actor state, the surface `var` versus `let`. Elsewhere the
    /// context's writability: machine state is mutable, while record, type
    /// and event fields are not, since the binding root governs their writes.
    pub is_mutable: bool,
    /// An actor state field that `init` initializes: it has no default, a
    /// spawn cannot supply it, and its storage is uninitialized until init's
    /// first store.
    pub deferred: bool,
    pub span: Span,
}

#[derive(Debug, Clone, PartialEq)]
pub struct HirFn {
    pub failure_domain: hew_types::CallableFailureDomain,
    pub id: ItemId,
    pub node: HirNodeId,
    /// Semantic identity of the source declaration. `name` is only a linker
    /// symbol; never reconstruct an owner from it.
    pub declaration: DefId,
    pub name: String,
    pub type_params: Vec<hew_types::ParamHead>,
    pub params: Vec<HirBinding>,
    /// Exact receiver binding transferred into a recognized `var self` body
    /// and returned in the second field of its `(result, Self)` result.
    /// This internal transfer is independent of source `consume` spelling.
    pub var_self_receiver: Option<BindingId>,
    /// Checker-selected consuming inherent receiver. Its surviving linear
    /// obligation is finished at normal return; returning it transfers it.
    pub terminal_receiver: Option<BindingId>,
    /// For ordinary functions this is the declared return type. For generator
    /// functions (`is_generator`) this remains the declared `-> T` yield element
    /// type; the body itself lowers with unit expectation and produces a
    /// `Generator<Yield, Return>` value.
    pub return_ty: ResolvedTy,
    pub body: HirBlock,
    pub span: Span,
    /// `gen fn`: `yield` produces `return_ty` elements and the call builds a
    /// generator value.
    pub is_generator: bool,
    /// The catalog key of a `#[intrinsic("key")]` declaration (the `mem.*`
    /// family). Its source body is a placeholder; codegen synthesizes the real
    /// body from the key and rejects a key it does not recognize.
    pub intrinsic_id: Option<String>,
}

/// Whether a local binding was authored in source or synthesized by lowering.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub enum BindingOrigin {
    #[default]
    Authored,
    Synthetic,
    LiteralBuilder,
}

#[derive(Debug, Clone, PartialEq)]
pub struct HirBinding {
    pub id: BindingId,
    pub name: String,
    pub ty: ResolvedTy,
    pub mutable: bool,
    pub span: Span,
    /// A `consume` parameter (`fn sink(consume c: Conn)`): the callee owns it
    /// and the call site moves the argument. Compiler-generated transfer
    /// bindings set it when the checker requires moving their initializer.
    pub is_consume: bool,
    pub origin: BindingOrigin,
}

#[derive(Debug, Clone, PartialEq)]
pub struct HirBlock {
    pub node: HirNodeId,
    pub scope: ScopeId,
    pub statements: Vec<HirStmt>,
    pub tail: Option<Box<HirExpr>>,
    pub ty: ResolvedTy,
    pub span: Span,
    /// Source site and closing-delimiter span for lexical exit cleanup
    /// (implicit closes and task scope joins). `None` for synthetic blocks
    /// without an authored closing delimiter.
    pub exit: Option<(SiteId, Span)>,
    /// This block is what follows a lending `let ... else` in its enclosing
    /// block. The source opens no scope there: the enclosing block's defers
    /// run before anything this one declares is released.
    pub continues: bool,
}

#[derive(Debug, Clone, PartialEq)]
pub struct HirStmt {
    pub node: HirNodeId,
    pub kind: HirStmtKind,
    pub span: Span,
}

/// One ordered field of an irrefutable aggregate destructure.
///
/// `binding` is `None` for a wildcard field (`Booking { ticket: _, .. }`).
/// A wildcard names nothing and therefore takes nothing out of the source: it
/// is the fact that lets SIR leave that field in place, and the checker leave
/// it usable. Every field of the aggregate is listed either way, so the
/// selector order stays the aggregate's declaration order.
#[derive(Debug, Clone, PartialEq)]
pub struct HirDestructureField {
    pub selector: HirDestructureSelector,
    pub binding: Option<HirBinding>,
    /// This binding carries a nested pattern's projection rather than naming
    /// a source value. It traverses the existing field place when available.
    pub nested: bool,
}

/// Typed aggregate field identity selected by an irrefutable pattern.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum HirDestructureSelector {
    Tuple(u32),
    Record(String),
}

/// The operator selected for a compound write through an indexed place.
/// The old value comes from the open slot, not a second target expression.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct HirCompoundOp {
    pub op: BinaryOp,
    pub dispatch: Option<hew_types::ArithmeticDispatch>,
}

#[derive(Debug, Clone, PartialEq)]
pub enum HirStmtKind {
    Let(HirBinding, Option<HirExpr>),
    /// Bind every ordered field of one tuple or record value as a single
    /// typed operation. Ownership is deliberately absent here; SIR decides
    /// whether the source must first be copied before consuming a destructure.
    Destructure {
        value: HirExpr,
        fields: Vec<HirDestructureField>,
    },
    Assign {
        /// For an indexed compound write the target is evaluated once.
        /// The value is the right operand, with no second read of the path.
        compound: Option<HirCompoundOp>,
        target: HirExpr,
        value: Box<HirExpr>,
        /// The target is a deferred actor state field receiving its first
        /// value in `init`: the store destroys nothing. Decided by the checker.
        first_store: bool,
    },
    Expr(HirExpr),
    Return {
        value: Option<HirExpr>,
        /// Source site of the `return` statement for early-exit cleanup attribution.
        site: Option<SiteId>,
    },
    /// `defer <body>`, run at every exit of `scope_id` in LIFO order. Bindings
    /// are read at execution time, so mutable variables show their final
    /// value.
    Defer {
        body: Box<HirExpr>,
        scope_id: ScopeId,
        failure_only: bool,
    },
}

/// What is `Self` at a [`HirExprKind::CallTraitMethodStatic`].
#[derive(Debug, Clone, PartialEq)]
pub enum StaticTraitSelf {
    /// `item.show()`: the receiver value, passed first; its type is `Self`.
    Receiver(Box<HirExpr>),
    /// `T.make(n)`, or the `F.from(e)` a failure edge makes: no receiver;
    /// this type is `Self`.
    Type(ResolvedTy),
}

impl StaticTraitSelf {
    #[must_use]
    pub fn receiver(&self) -> Option<&HirExpr> {
        match self {
            Self::Receiver(receiver) => Some(receiver),
            Self::Type(_) => None,
        }
    }

    pub fn receiver_mut(&mut self) -> Option<&mut HirExpr> {
        match self {
            Self::Receiver(receiver) => Some(receiver),
            Self::Type(_) => None,
        }
    }

    #[must_use]
    pub fn self_ty(&self) -> &ResolvedTy {
        match self {
            Self::Receiver(receiver) => &receiver.ty,
            Self::Type(ty) => ty,
        }
    }
}

/// One typed expression.
///
/// A postfix chain (`a.b().c[0]?`), an optional-chain run or a `??` run is
/// one node level per link, and lowering puts the previous link in a call's
/// arguments, a match's scrutinee or an arm's body as often as in a receiver
/// field. So a chain is as deep as its source is long: the node drops by
/// draining all expression children into a worklist, and clones, compares and prints
/// through the stack-growth helper.
pub struct HirExpr {
    pub node: HirNodeId,
    pub site: SiteId,
    pub ty: ResolvedTy,
    pub intent: IntentKind,
    pub kind: HirExprKind,
    pub span: Span,
}

impl HirExpr {
    /// Take this node's fields out, leaving it an empty leaf that drops
    /// without work.
    #[must_use]
    pub fn into_parts(mut self) -> (HirExprKind, ResolvedTy) {
        let kind = std::mem::replace(&mut self.kind, HirExprKind::Unsupported(String::new()));
        let ty = std::mem::replace(&mut self.ty, ResolvedTy::Unit);
        (kind, ty)
    }

    /// A leaf left behind where a drained child was.
    pub(crate) fn vacant() -> Self {
        Self {
            node: HirNodeId(0),
            site: SiteId(0),
            ty: ResolvedTy::Unit,
            intent: IntentKind::Read,
            kind: HirExprKind::Unsupported(String::new()),
            span: 0..0,
        }
    }
}

impl HirExprKind {
    /// Move every expression child into the drop worklist. Lowering can put a
    /// flat source chain inside generated blocks, intrinsics and adapters, so
    /// the owning node exhaustively accounts for its children.
    #[expect(
        clippy::too_many_lines,
        reason = "every HIR expression edge has one exhaustive drop decision"
    )]
    fn drain_children(&mut self, pending: &mut Vec<HirExpr>) {
        fn take(child: &mut HirExpr, pending: &mut Vec<HirExpr>) {
            if !matches!(child.kind, HirExprKind::Unsupported(_)) {
                pending.push(std::mem::replace(child, HirExpr::vacant()));
            }
        }
        fn optional(child: &mut Option<Box<HirExpr>>, pending: &mut Vec<HirExpr>) {
            pending.extend(child.take().map(|child| *child));
        }
        fn block(block: &mut HirBlock, pending: &mut Vec<HirExpr>) {
            optional(&mut block.tail, pending);
            for statement in std::mem::take(&mut block.statements) {
                match statement.kind {
                    HirStmtKind::Let(_, value) | HirStmtKind::Return { value, .. } => {
                        pending.extend(value);
                    }
                    HirStmtKind::Expr(value) | HirStmtKind::Destructure { value, .. } => {
                        pending.push(value);
                    }
                    HirStmtKind::Assign { target, value, .. } => {
                        pending.push(target);
                        pending.push(*value);
                    }
                    HirStmtKind::Defer { body, .. } => pending.push(*body),
                }
            }
        }
        match self {
            Self::Call {
                callee: receiver,
                args,
                ..
            }
            | Self::ActorMessage { receiver, args, .. }
            | Self::ActorDelivery { receiver, args, .. }
            | Self::ActorAsk { receiver, args, .. }
            | Self::ActorGenStream { receiver, args, .. }
            | Self::CallDynMethod { receiver, args, .. }
            | Self::VarSelfMethodCall { receiver, args, .. }
            | Self::ResolvedImplCall { receiver, args, .. } => {
                take(receiver, pending);
                pending.append(args);
            }
            Self::CallTraitMethodStatic { receiver, args, .. } => {
                if let StaticTraitSelf::Receiver(receiver) = receiver {
                    take(receiver, pending);
                }
                pending.append(args);
            }
            Self::Binary { first, steps } => {
                take(first, pending);
                pending.extend(std::mem::take(steps).into_iter().map(|step| step.right));
            }
            Self::RcIntrinsic {
                receiver, value, ..
            } => {
                optional(receiver, pending);
                optional(value, pending);
            }
            Self::Match { scrutinee, arms } => {
                take(scrutinee, pending);
                for arm in std::mem::take(arms) {
                    pending.push(arm.body);
                    pending.extend(arm.guard);
                }
            }
            Self::Index {
                container: left,
                index: right,
            }
            | Self::BorrowedIndex {
                container: left,
                index: right,
            }
            | Self::IdentityCompare { left, right }
            | Self::RangeValue {
                start: left,
                end: right,
                ..
            }
            | Self::ScopeRecovery {
                scope: left,
                handler: right,
                ..
            } => {
                take(left, pending);
                take(right, pending);
            }
            Self::FieldAccess { object: child, .. }
            | Self::TupleIndex { tuple: child, .. }
            | Self::NumericCast { value: child, .. }
            | Self::SaturatingWidthCast { value: child, .. }
            | Self::TryWidthCast { value: child, .. }
            | Self::CoerceToDynTrait { value: child, .. }
            | Self::AwaitTask { operand: child, .. }
            | Self::GeneratorNext {
                receiver: child, ..
            }
            | Self::SettleCursor { cursor: child }
            | Self::WireCodec { operand: child, .. }
            | Self::RecordCloneCall { src: child, .. }
            | Self::CallableSpecialize { source: child, .. }
            | Self::Unary { operand: child, .. }
            | Self::Closure { body: child, .. }
            | Self::ArrayRepeat { value: child }
            | Self::SubsumedValue { source: child } => take(child, pending),
            Self::Slice {
                container,
                start,
                end,
            } => {
                take(container, pending);
                optional(start, pending);
                optional(end, pending);
            }
            Self::RangeAdapt { range, adapter } => {
                take(range, pending);
                if let HirRangeAdapter::Step(step) = adapter {
                    take(step, pending);
                }
            }
            Self::Yield { value, .. } | Self::Return { value, .. } => {
                optional(value, pending);
            }
            Self::With { bindings, body, .. } => {
                pending.extend(std::mem::take(bindings).into_iter().map(|(_, value)| value));
                block(body, pending);
            }
            Self::Block(body)
            | Self::CollectionLiteralBlock(body)
            | Self::Scope { body, .. }
            | Self::ForkBlock { body, .. }
            | Self::GenBlock { body, .. }
            | Self::Loop { body, .. } => block(body, pending),
            Self::While {
                condition: value,
                body,
                ..
            }
            | Self::ScopeDeadline {
                duration: value,
                body,
                ..
            } => {
                take(value, pending);
                block(body, pending);
            }
            Self::ForRange {
                range, body, walks, ..
            } => {
                take(range, pending);
                block(body, pending);
                optional(walks, pending);
            }
            Self::If {
                condition,
                then_expr,
                else_expr,
            } => {
                take(condition, pending);
                take(then_expr, pending);
                optional(else_expr, pending);
            }
            Self::StructInit { fields, base, .. } => {
                pending.extend(std::mem::take(fields).into_iter().map(|(_, value)| value));
                optional(base, pending);
            }
            Self::ChildrenOperation { receiver, .. } => take(receiver, pending),
            Self::StartMember { owner, args, .. } => {
                take(owner, pending);
                pending.extend(std::mem::take(args).into_iter().map(|(_, value)| value));
            }
            Self::Spawn { args, .. } => {
                pending.extend(std::mem::take(args).into_iter().map(|(_, value)| value));
            }
            Self::MachineVariantCtor { payload, .. } => {
                pending.extend(payload.take().into_iter().flatten().map(|(_, value)| value));
            }
            Self::TupleLiteral { elements } | Self::ArrayLiteral { elements } => {
                pending.append(elements);
            }
            Self::Select(select) => {
                for arm in std::mem::take(&mut select.arms) {
                    pending.push(arm.body);
                    let (HirSelectArmKind::StreamNext { stream: value }
                    | HirSelectArmKind::ConnectionReceive { call: value }
                    | HirSelectArmKind::Call { call: value }
                    | HirSelectArmKind::TaskAwait { task: value }
                    | HirSelectArmKind::AfterTimer { duration: value }) = arm.kind;
                    pending.push(*value);
                }
            }
            Self::Interpolation { segments } => {
                for segment in std::mem::take(segments) {
                    if let HirInterpolationSegment::Append { value, .. } = segment {
                        pending.push(*value);
                    }
                }
            }
            Self::Literal(_)
            | Self::RegexLiteralRef { .. }
            | Self::BindingRef { .. }
            | Self::ContextReader { .. }
            | Self::ActorSelf
            | Self::Break { .. }
            | Self::Continue { .. }
            | Self::Unsupported(_) => {}
        }
    }
}

impl Drop for HirExpr {
    fn drop(&mut self) {
        let mut pending = Vec::new();
        self.kind.drain_children(&mut pending);
        while let Some(mut expr) = pending.pop() {
            expr.kind.drain_children(&mut pending);
        }
    }
}

impl Clone for HirExpr {
    fn clone(&self) -> Self {
        hew_parser::stack::ensure_sufficient_stack(|| Self {
            node: self.node,
            site: self.site,
            ty: self.ty.clone(),
            intent: self.intent,
            kind: self.kind.clone(),
            span: self.span.clone(),
        })
    }
}

impl PartialEq for HirExpr {
    fn eq(&self, other: &Self) -> bool {
        hew_parser::stack::ensure_sufficient_stack(|| {
            self.node == other.node
                && self.site == other.site
                && self.ty == other.ty
                && self.intent == other.intent
                && self.kind == other.kind
                && self.span == other.span
        })
    }
}

impl std::fmt::Debug for HirExpr {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        hew_parser::stack::ensure_sufficient_stack(|| {
            f.debug_struct("HirExpr")
                .field("node", &self.node)
                .field("site", &self.site)
                .field("ty", &self.ty)
                .field("intent", &self.intent)
                .field("kind", &self.kind)
                .field("span", &self.span)
                .finish()
        })
    }
}

/// One step of a [`HirExprKind::Binary`] chain.
#[derive(Debug, Clone, PartialEq)]
pub struct HirBinaryStep {
    /// The checked trait call, absent for built-in operations.
    pub dispatch: Option<hew_types::ArithmeticDispatch>,
    pub op: BinaryOp,
    pub right: HirExpr,
    /// The value this step produces for the next step to read. `None` on
    /// the last step, whose value is the enclosing expression.
    pub result: Option<HirBinaryResult>,
}

/// The checked value of an intermediate step of a binary chain. It is read
/// once, by the next step.
#[derive(Debug, Clone, PartialEq)]
pub struct HirBinaryResult {
    pub node: HirNodeId,
    pub site: SiteId,
    pub ty: ResolvedTy,
    pub span: Span,
}

impl HirExprKind {
    /// The operands of a binary chain, in evaluation order.
    pub fn binary_operands<'a>(
        first: &'a HirExpr,
        steps: &'a [HirBinaryStep],
    ) -> impl Iterator<Item = &'a HirExpr> {
        std::iter::once(first).chain(steps.iter().map(|step| &step.right))
    }

    /// The operands of a binary chain, mutably, in evaluation order.
    pub fn binary_operands_mut<'a>(
        first: &'a mut HirExpr,
        steps: &'a mut [HirBinaryStep],
    ) -> impl Iterator<Item = &'a mut HirExpr> {
        std::iter::once(first).chain(steps.iter_mut().map(|step| &mut step.right))
    }

    /// `(left, op, right)` when this is a one-step binary expression.
    #[must_use]
    pub fn as_binary_pair(&self) -> Option<(&HirExpr, BinaryOp, &HirExpr)> {
        match self {
            HirExprKind::Binary { first, steps } => match steps.as_slice() {
                [step] => Some((first, step.op, &step.right)),
                _ => None,
            },
            _ => None,
        }
    }

    /// A one-step binary expression.
    #[must_use]
    pub fn binary(left: HirExpr, op: BinaryOp, right: HirExpr) -> HirExprKind {
        HirExprKind::Binary {
            first: Box::new(left),
            steps: vec![HirBinaryStep {
                dispatch: None,
                op,
                right,
                result: None,
            }],
        }
    }
}

#[derive(Debug, Clone, PartialEq)]
pub enum HirVarSelfMethodTarget {
    /// The declaration identity lives in the sibling `call_target` field.
    /// This marker carries no linker spelling, preventing var-self lowering
    /// from re-selecting an impl method by `Type::method` text.
    Direct,
    /// Reached through a generic bound. The trait-method identity lives in
    /// the sibling `call_target`; the implementation is selected once the
    /// receiver parameter is substituted.
    StaticTrait {
        /// Type-parameter name that carries the bound (e.g. "T").
        receiver_type_param: hew_types::ParamHead,
        trait_args: Vec<ResolvedTy>,
    },
}

/// The checker proved that a scope result retains no child of that scope.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct HirTaskScopeResult {
    checked: (),
}

impl HirTaskScopeResult {
    pub(crate) const fn checked() -> Self {
        Self { checked: () }
    }
}

/// One f-string segment.
#[derive(Debug, Clone, PartialEq)]
pub enum HirInterpolationSegment {
    /// Constant text, appended without materializing a string.
    Literal(String),
    /// A value appended by an accumulator `family` that either renders it in
    /// place or copies a rendered string.
    Append {
        family: hew_types::RuntimeCallFamily,
        value: Box<HirExpr>,
    },
}

impl HirInterpolationSegment {
    /// The evaluated expression of an appended segment.
    #[must_use]
    pub fn value(&self) -> Option<&HirExpr> {
        match self {
            Self::Literal(_) => None,
            Self::Append { value, .. } => Some(value),
        }
    }

    pub fn value_mut(&mut self) -> Option<&mut HirExpr> {
        match self {
            Self::Literal(_) => None,
            Self::Append { value, .. } => Some(value),
        }
    }
}

#[derive(Debug, Clone, PartialEq)]
pub enum HirExprKind {
    Literal(HirLiteral),
    /// Compiler-known Rc/Weak ownership operation. Strong operands are payload
    /// pointers and weak operands are allocation-header pointers; `op` carries
    /// that distinction through every later lowering boundary.
    RcIntrinsic {
        op: RcIntrinsicOp,
        payload_ty: ResolvedTy,
        receiver: Option<Box<HirExpr>>,
        value: Option<Box<HirExpr>>,
        result_ty: ResolvedTy,
    },
    /// A standalone regex literal (`let r = re"hello";`), typed
    /// `std.text.regex.Pattern`. Match-arm regex patterns lower to
    /// `HirMatchArmPredicate::Regex` instead. Resolve item-local indices
    /// with [`HirModule::regex_slot`] when emitting a complete program.
    RegexLiteralRef {
        literal_id: u32,
        pattern: String,
        captures: Vec<String>,
    },
    BindingRef {
        name: String,
        resolved: ResolvedRef,
    },
    ContextReader {
        reader: ExecutionContextReader,
    },
    /// A left-associative run of binary operators: `first`, then each step
    /// applied to the value so far. The last step's value is this
    /// expression; every earlier step's value carries its own facts.
    Binary {
        first: Box<HirExpr>,
        steps: Vec<HirBinaryStep>,
    },
    /// `!`, `-` or `~`; `operand_ty` selects the instruction.
    Unary {
        op: UnaryOp,
        operand: Box<HirExpr>,
        operand_ty: ResolvedTy,
    },
    /// A numeric `as` cast.
    NumericCast {
        value: Box<HirExpr>,
        from_ty: ResolvedTy,
        to_ty: ResolvedTy,
    },
    /// `.saturating_as_<W>()`: clamp to `W`'s range, then narrow.
    SaturatingWidthCast {
        value: Box<HirExpr>,
        from_ty: ResolvedTy,
        to_ty: ResolvedTy,
        /// Target-resolved integer bounds selected by the checker.
        from_range: Option<(i128, i128)>,
        to_range: Option<(i128, i128)>,
    },
    /// `.try_to_<W>() -> Option<W>`, with the conversion `kind` chosen by the
    /// checker.
    TryWidthCast {
        value: Box<HirExpr>,
        from_ty: ResolvedTy,
        to_ty: ResolvedTy,
        kind: TryConversionKind,
        /// Target-resolved integer bounds selected by the checker.
        from_range: Option<(i128, i128)>,
        to_range: Option<(i128, i128)>,
    },
    TupleLiteral {
        elements: Vec<HirExpr>,
    },
    /// A checked fixed-size value; the exact element type and length remain in `ty`.
    ArrayLiteral {
        elements: Vec<HirExpr>,
    },
    /// Evaluate the seed once; the checked result type supplies the repeat length.
    ArrayRepeat {
        value: Box<HirExpr>,
    },
    Call {
        /// Checker-selected direct, runtime, or indirect call target. The
        /// callee expression remains the evaluation payload, never the
        /// authority used to reconstruct this identity.
        target: hew_types::CallTarget,
        callee: Box<HirExpr>,
        /// Arguments in parameter order.
        args: Vec<HirExpr>,
        /// The index into `args` of each argument in the order the source
        /// evaluates them; empty when that is parameter order.
        evaluation_order: Vec<usize>,
    },
    /// `spawn Actor { key: value, .. }` — named-actor spawn. The checker owns
    /// the result type (`Actor`'s own actor-handle type) and the binding of
    /// keys to slots; HIR carries the written values in source order.
    Spawn {
        actor_name: String,
        args: Vec<(String, HirExpr)>,
        /// The checker's binding: one slot per key the target accepts, in
        /// declaration order, naming the written value or the default.
        slots: Vec<HirSpawnSlot>,
    },
    /// Checked start against a supervisor declaration, with keys in evaluation order.
    StartMember {
        owner: Box<HirExpr>,
        child: u32,
        args: Vec<(String, HirExpr)>,
        slots: Vec<HirSpawnSlot>,
    },
    ChildrenOperation {
        operation: hew_types::ChildrenOp,
        receiver: Box<HirExpr>,
    },
    /// Owned message construction; this does not enqueue or suspend.
    ActorMessage {
        receiver: Box<HirExpr>,
        /// Exact checker-selected receive handler declaration.
        handler: DefId,
        /// Arguments in parameter order.
        args: Vec<HirExpr>,
        /// The index into `args` of each argument in the order the source
        /// evaluates them; empty when that is parameter order.
        evaluation_order: Vec<usize>,
        policy: hew_types::actor_delivery::SendPolicy,
    },
    /// Checker-selected policy, destination change or submission operation.
    ActorDelivery {
        receiver: Box<HirExpr>,
        args: Vec<HirExpr>,
        operation: hew_types::actor_delivery::ActorDeliveryCall,
    },
    /// Request/reply call to an actor's receive handler.
    ActorAsk {
        receiver: Box<HirExpr>,
        /// Exact checker-selected receive handler or lambda protocol declaration.
        handler: DefId,
        /// Arguments in parameter order.
        args: Vec<HirExpr>,
        /// The index into `args` of each argument in the order the source
        /// evaluates them; empty when that is parameter order.
        evaluation_order: Vec<usize>,
        reply_ty: ResolvedTy,
        /// How this call's own admission behaves when the destination mailbox
        /// is full: `Wait` for a bare handle, whatever the `policy(..)` view
        /// carries when the call goes through one.
        policy: hew_types::actor_delivery::SendPolicy,
    },
    /// A `receive gen fn` call, typed `Stream<T>`. It builds a bounded channel,
    /// sends the actor a start message carrying `args` and the sink half, and
    /// evaluates to the stream half without awaiting.
    ActorGenStream {
        receiver: Box<HirExpr>,
        /// Exact checker-selected generator receive handler declaration.
        handler: DefId,
        /// Arguments in parameter order.
        args: Vec<HirExpr>,
        /// The index into `args` of each argument in the order the source
        /// evaluates them; empty when that is parameter order.
        evaluation_order: Vec<usize>,
    },
    /// Bare `self` inside an actor: the actor's own borrowed handle, from
    /// `hew_actor_self()`.
    ActorSelf,
    Block(HirBlock),
    /// Compiler-synthesized collection literal (`Vec`, `bytes`, `HashSet`,
    /// `HashMap`) lowered as one evaluation so element temporaries survive
    /// until the enclosing evaluation ends in reverse creation order.
    CollectionLiteralBlock(HirBlock),
    If {
        condition: Box<HirExpr>,
        then_expr: Box<HirExpr>,
        else_expr: Option<Box<HirExpr>>,
    },
    StructInit {
        name: String,
        type_args: Vec<ResolvedTy>,
        fields: Vec<(String, HirExpr)>,
        /// `..base` of a functional update: the source of every field not
        /// written in `fields`.
        base: Option<Box<HirExpr>>,
    },
    FieldAccess {
        object: Box<HirExpr>,
        field: String,
    },
    /// Declaration-bound actor metadata evaluated once, in written order.
    With {
        /// Private immutable delivery snapshot, captured like any other local.
        snapshot: HirBinding,
        bindings: Vec<(hew_types::actor_delivery::MetaKey, HirExpr)>,
        body: HirBlock,
    },
    /// A value-producing lexical lifetime boundary for child tasks.
    /// Normal exits join children before publishing the body's result.
    Scope {
        body: HirBlock,
        result_lifetime: HirTaskScopeResult,
    },
    /// `fork { ... }` inside a scope: an anonymous child task body.
    ForkBlock {
        body: HirBlock,
        task_ty: ResolvedTy,
        result_lifetime: HirTaskScopeResult,
        /// Free variables transferred into the scope-owned task environment.
        /// Non-Copy fields use `Move`; borrowed captures are rejected before
        /// HIR lowering.
        captures: Vec<HirClosureCapture>,
    },
    /// A value-producing lexical child scope with a checked duration budget.
    ScopeDeadline {
        duration: Box<HirExpr>,
        body: HirBlock,
        result_lifetime: HirTaskScopeResult,
    },
    /// Recover this scope's own deadline or logical fault after child drain and
    /// lexical cleanup. Parent cancellation bypasses the handler.
    ScopeRecovery {
        scope: Box<HirExpr>,
        error: HirBinding,
        handler: Box<HirExpr>,
    },
    /// Consume a task expression and produce its child result.
    AwaitTask {
        operand: Box<HirExpr>,
        /// The `T` from `Task<T>`.
        output_ty: ResolvedTy,
    },
    /// `select { ... }`, whose type is the common arm-body type. The four
    /// arm forms are exhaustive per HEW-SPEC-2026 §4.11.1.
    Select(HirSelect),
    /// `|...| ...` or `move |...| ...`, with the checker's captures resolved
    /// to HIR bindings and field types.
    Closure {
        params: Vec<HirBinding>,
        ret_ty: ResolvedTy,
        body: Box<HirExpr>,
        captures: Vec<HirClosureCapture>,
        /// The checker's conservative escape classification.
        escape_kind: hew_types::ClosureEscapeKind,
    },
    /// `gen { ... }`, or the body of a `gen fn`. `captures` are the body's
    /// free variables (a `gen fn`'s own parameters, or a block's outer
    /// locals), copied into the generator's environment.
    GenBlock {
        body: HirBlock,
        yield_ty: ResolvedTy,
        return_ty: ResolvedTy,
        captures: Vec<HirGenCapture>,
    },
    /// `yield` inside a generator body.
    ///
    /// `yield_ty` is the enclosing generator's checker-inferred Yield
    /// parameter, not the expression's own result type (`yield` evaluates to
    /// unit in the body).
    Yield {
        value: Option<Box<HirExpr>>,
        yield_ty: ResolvedTy,
    },
    /// `t.0`, also produced by tuple `let` destructuring.
    TupleIndex {
        tuple: Box<HirExpr>,
        index: usize,
    },
    /// `xs[i]` on a `Vec<T>`, bounds-checked.
    Index {
        container: Box<HirExpr>,
        index: Box<HirExpr>,
    },
    /// `xs[i]` where the checker decided the element is a loan of the slot
    /// the container still owns. The result carries no ownership obligation
    /// and cannot outlive the container's loan.
    BorrowedIndex {
        container: Box<HirExpr>,
        index: Box<HirExpr>,
    },
    /// A range slice of a `string`, `bytes` or `Vec<T>`, producing a fresh
    /// copy of `[start, end)`. `xs[a..=b]` is rewritten to `xs[a..b + 1]` so
    /// the added `Binary` carries the overflow trap. An open `end` selects the
    /// container's open-ended runtime operation so the container is evaluated
    /// once.
    Slice {
        container: Box<HirExpr>,
        start: Option<Box<HirExpr>>,
        end: Option<Box<HirExpr>>,
    },
    /// `lhs is rhs`: identity comparison of handles or machines.
    IdentityCompare {
        left: Box<HirExpr>,
        right: Box<HirExpr>,
    },
    /// Wrap a concrete value in a `dyn Trait` fat pointer at an accepted
    /// `T → dyn Trait` coercion (`TypeCheckOutput::dyn_trait_coercions`).
    /// The expression's type is the trait object; its layout names the slots
    /// and SIR fills each with the implementation a static call of the slot's
    /// method on `concrete_type` reaches.
    CoerceToDynTrait {
        value: Box<HirExpr>,
        concrete_type: ResolvedTy,
    },
    /// A method call through a `dyn Trait` vtable. `slot` is the checker's
    /// vtable index (see `DynMethodCall::slot`).
    CallDynMethod {
        receiver: Box<HirExpr>,
        /// Checker-selected vtable target. The trait and method spellings
        /// below remain diagnostic payload; dispatch authority is this value.
        target: hew_types::CallTarget,
        trait_name: String,
        method_name: String,
        slot: u32,
        /// Arguments in parameter order.
        args: Vec<HirExpr>,
        /// The index into `args` of each argument in the order the source
        /// evaluates them; empty when that is parameter order.
        evaluation_order: Vec<usize>,
        ret_ty: ResolvedTy,
        /// The method signature with the trait object's type arguments and
        /// associated types substituted, receiver excluded; see
        /// [`hew_types::DynMethodCall::signature`].
        signature: Box<hew_types::FnSig>,
    },
    /// A trait method called through a generic bound. It becomes a direct
    /// call once the receiver type is substituted; until then the impl is
    /// unknown, which is why `ResolvedImplCall` cannot carry it.
    CallTraitMethodStatic {
        /// The receiver value, or the type that is `Self` when the call has
        /// none (`T.make(n)`).
        receiver: StaticTraitSelf,
        /// The declaring trait's arguments at the call (`Low` under
        /// `F: From<Low>`), substituted with the enclosing instance; they
        /// select among a type's impls of a generic trait.
        trait_args: Vec<ResolvedTy>,
        /// The declaring trait method; the impl is chosen after substitution.
        target: hew_types::CallTarget,
        /// Type-parameter name that carries the bound (e.g. "T").
        receiver_type_param: hew_types::ParamHead,
        /// Arguments in parameter order, after the receiver when there is one.
        args: Vec<HirExpr>,
        /// The index into `args` of each argument in the order the source
        /// evaluates them; empty when that is parameter order.
        evaluation_order: Vec<usize>,
        ret_ty: ResolvedTy,
    },
    /// A call of a method that requires a mutable receiver. The callee returns
    /// `(result, Self)`: the receiver is moved in, field 1 is stored back into
    /// the receiver's place, and field 0 is the expression's value.
    VarSelfMethodCall {
        receiver: Box<HirExpr>,
        /// Checked receiver acquisition; staging requires an independent copy.
        receiver_update: hew_types::ReceiverUpdate,
        /// Structured direct or static-trait target carried from checking.
        call_target: hew_types::CallTarget,
        target: HirVarSelfMethodTarget,
        /// Arguments in parameter order.
        args: Vec<HirExpr>,
        /// The index into `args` of each argument in the order the source
        /// evaluates them; empty when that is parameter order.
        evaluation_order: Vec<usize>,
        ret_ty: ResolvedTy,
        receiver_ty: ResolvedTy,
    },
    /// A builtin generic method (`HashMap`, `HashSet`, `Vec`) resolved by the
    /// checker's impl registry ([`hew_types::ResolvedCall`]), carried
    /// verbatim. It calls the runtime's layout-descriptor exports.
    ResolvedImplCall {
        receiver: Box<HirExpr>,
        target: hew_types::CallTarget,
        /// The satisfying impl in the checker's `ImplRegistry`; for
        /// attribution only, since dispatch reads `target_family`.
        impl_id: ImplId,
        method_name: String,
        /// Runtime export the call links against (for example
        /// `hew_hashmap_insert_layout`). Only a linker label: routing reads
        /// [`target_family`].
        target_symbol: String,
        target_family: MethodTargetFamily,
        /// Type arguments in first-occurrence order of the `TyPattern::Var`s
        /// in `ImplDef::self_pattern`.
        type_args: Vec<TyPattern>,
        /// Arguments without the receiver.
        args: Vec<HirExpr>,
        ret_ty: ResolvedTy,
    },
    /// `Generator<Y, R>.next() -> Option<Y>`, borrowing the generator.
    GeneratorNext {
        receiver: Box<HirExpr>,
        yield_ty: ResolvedTy,
    },
    /// The cursor a `for` loop owns, at the end its `next` reported.
    ///
    /// The cursor is taken. A stream, a generator and a `Vec` cursor hold
    /// nothing at their end, and a value with no linear obligation holds
    /// nothing a release could lose, so each is released here. Another linear
    /// cursor stays live: its `None` proves nothing about what it still holds,
    /// and its owner must consume it. Semantic lowering decides per concrete
    /// instance, since a generic body names its cursor by a type parameter.
    SettleCursor {
        cursor: Box<HirExpr>,
    },
    /// Checked binary or text wire codec call for one exact value type.
    ///
    /// All directions borrow their operand. `value_ty` is the exact checked
    /// value encoded or decoded, including generic collection arguments.
    ///
    /// SIR resolves the serial plan from the checker layout table. An encode
    /// produces the format's document. A decode produces
    /// `Result<value_ty, wire.DecodeError>` for any malformed input and
    /// propagates callback faults through ordinary cleanup.
    WireCodec {
        codec: hew_types::Codec,
        operand: Box<HirExpr>,
        value_ty: ResolvedTy,
    },
    /// `clone p` or `p.clone()` on a user record. `src` is borrowed; the copy
    /// is a bitwise copy whose owned fields `clone_fn_sym` then overwrites in
    /// place with deep clones, trapping on a non-zero return.
    RecordCloneCall {
        src: Box<HirExpr>,
        clone_fn_sym: String,
        record_name: String,
    },
    /// A checker-selected concrete invocation view over one generic environment.
    CallableSpecialize {
        source: Box<HirExpr>,
        type_args: Vec<ResolvedTy>,
    },
    /// Transparent source-expression wrapper retained by lowering rewrites.
    SubsumedValue {
        source: Box<HirExpr>,
    },
    /// An f-string of two or more segments, evaluated left to right and
    /// appended onto one owned accumulator string.
    Interpolation {
        segments: Vec<HirInterpolationSegment>,
    },
    /// Constructs a machine state (`Green`, `SynReceived { remote_port }`) or
    /// an enum unit variant (`Red`).
    ///
    /// Unlike a record `StructInit`, HIR resolves this itself: state and
    /// variant names are not in the checker's type scope, so the result type
    /// is the tagged union named by `machine_name`. `state_idx` is the
    /// variant's declaration-order tag. Tuple-variant payload names are the
    /// synthetic `"0"`, `"1"`, …, and layout indexes by position.
    MachineVariantCtor {
        machine_name: String,
        state_idx: usize,
        payload: Option<Vec<(String, HirExpr)>>,
    },
    While {
        label: Option<String>,
        condition: Box<HirExpr>,
        body: HirBlock,
    },
    /// Construct one bounded integer-range value from its checked bounds.
    RangeValue {
        start: Box<HirExpr>,
        end: Box<HirExpr>,
        inclusive: bool,
    },
    RangeAdapt {
        range: Box<HirExpr>,
        adapter: HirRangeAdapter,
    },
    /// Iterate one range value with the checker's exact element width.
    ForRange {
        label: Option<String>,
        binding: HirBinding,
        /// Evaluated once before the loop.
        range: Box<HirExpr>,
        body: HirBlock,
        /// The collection place a `for x in place` walk lends elements with
        /// no clone from. The loop holds it, so its body cannot mutate or
        /// drain it.
        walks: Option<Box<HirExpr>>,
    },
    /// Exhaustiveness is checked before HIR; lowering still ends the arm
    /// chain with a trap as a fail-closed guard.
    Match {
        scrutinee: Box<HirExpr>,
        /// Arms in source order.
        arms: Vec<HirMatchArm>,
    },
    Break {
        label: Option<String>,
    },
    /// `return [expr]` in expression position; `Never`-typed.
    Return {
        value: Option<Box<HirExpr>>,
        failure: bool,
    },
    Continue {
        label: Option<String>,
    },
    Loop {
        label: Option<String>,
        body: HirBlock,
    },
    Unsupported(String),
}

impl HirModule {
    /// Shared bodies number their literals independently. Resolve the dense
    /// program slot after interning the union of all reached patterns.
    #[must_use]
    pub fn regex_slot(&self, local: u32, pattern: &str) -> Option<u32> {
        self.regex_literals
            .get(local as usize)
            .filter(|entry| entry.pattern == pattern)
            .or_else(|| {
                self.regex_literals
                    .iter()
                    .find(|entry| entry.pattern == pattern)
            })
            .map(|entry| entry.literal_id)
    }
}

/// One distinct regex pattern, compiled into one module slot.
#[derive(Debug, Clone, PartialEq)]
pub struct HirRegexLiteral {
    pub literal_id: u32,
    pub pattern: String,
}

/// The predicate of one `HirMatchArm`. A predicate a backend cannot lower
/// must fail closed with a diagnostic.
#[derive(Debug, Clone, PartialEq)]
pub enum HirMatchArmPredicate {
    Wildcard,
    /// `x => ...`: binds the whole scrutinee.
    Binding {
        binding_id: BindingId,
        name: String,
        ty: ResolvedTy,
    },
    /// A constructor arm; `variant_idx` is the declaration-order tag.
    EnumVariant {
        variant_match: VariantMatch,
        variant_idx: u32,
    },
    /// A scalar literal arm (`0`, `true`, `'a'`); `ty` is the scrutinee type,
    /// which integer literals are coerced to.
    Literal {
        lit: HirLiteral,
        ty: ResolvedTy,
    },
    /// A top-level integer or `char` range arm (`1..=5`, `'a'..='z'`,
    /// `0..10`), with both bounds at the scrutinee type `ty`.
    Range {
        start: HirLiteral,
        end: HirLiteral,
        inclusive: bool,
        ty: ResolvedTy,
    },
    /// `Point { x, y }`. `ty` is for verification; projection uses the
    /// scrutinee's type.
    RecordProject {
        ty: ResolvedTy,
    },
    /// `(a, b)`
    TupleProject {
        arity: u32,
    },
    /// Engine indices follow the checked match record's field order.
    Regex {
        literal_id: u32,
        pattern: String,
        group_indices: Vec<u32>,
    },
}

/// Literal test on one slot of a matched shape, evaluated before bindings and
/// the arm body.
#[derive(Debug, Clone, PartialEq)]
pub struct HirPayloadPredicate {
    /// 0-based payload slot within the matched variant.
    pub field_idx: u32,
    pub test: HirLiteralTest,
    pub ty: ResolvedTy,
}

/// What a literal subpattern tests its slot for.
#[derive(Debug, Clone, PartialEq)]
pub enum HirLiteralTest {
    /// The slot equals this literal.
    Equal(HirLiteral),
    /// The slot lies from `start` up to `end`, including `end` when
    /// `inclusive`. Only integer and `char` slots carry a range.
    Range {
        start: HirLiteral,
        end: HirLiteral,
        inclusive: bool,
    },
}

/// Nested constructor subpattern check on one slot of a match arm's shape:
/// a variant payload slot (the `IoError::NotFound` in
/// `Err(IoError::NotFound)`, the inner `Ok(v)` in `Ok(Ok(v))`), a record
/// field (`Point { x: .Some(n) }`) or a tuple element (`(.Some(n), m)`).
///
/// SIR tests the nested tag, then its instantiated literal predicates and
/// recursive children before selecting the arm. Candidate bindings preserve
/// the payload owners while a literal or guard can still fall through; only
/// the selected arm acquires those bindings for its body.
#[derive(Debug, Clone, PartialEq)]
pub struct HirPayloadVariantPredicate {
    /// 0-based slot within the ENCLOSING shape: a variant payload position,
    /// a declaration-order record field, or a tuple element.
    pub field_idx: u32,
    /// Resolved enum type of that slot.
    pub payload_ty: ResolvedTy,
    /// Checker-resolved identity of the nested variant.
    pub variant_match: VariantMatch,
    /// Declaration-order tag index of the nested variant within
    /// `payload_ty`'s layout (same registry the outer arm's
    /// `HirMatchArmPredicate::EnumVariant::variant_idx` uses).
    pub variant_idx: u32,
    /// Bindings into THIS nested variant's payload slots.
    pub bindings: Vec<HirMatchArmBinding>,
    /// Literal tests against this variant's instantiated payload fields.
    pub literals: Vec<HirPayloadPredicate>,
    /// Deeper nested constructor subpatterns.
    pub nested: Vec<HirPayloadVariantPredicate>,
}

#[derive(Debug, Clone, PartialEq)]
pub struct HirMatchArm {
    /// Lexical scope introduced for the arm's pattern bindings, guard, and
    /// body. `None` when the arm introduces no bindings and needs no synthetic
    /// scope.
    pub scope: Option<ScopeId>,
    pub predicate: HirMatchArmPredicate,
    /// Payload or projected-field bindings introduced by this arm's pattern.
    pub bindings: Vec<HirMatchArmBinding>,
    /// Literal checks for constructor payload or record/tuple project fields,
    /// evaluated before bindings and the arm body.
    pub payload_predicates: Vec<HirPayloadPredicate>,
    /// Nested constructor checks for constructor payload slots, record fields
    /// or tuple elements, evaluated after `payload_predicates` and before
    /// bindings/guard/body.
    pub payload_variant_predicates: Vec<HirPayloadVariantPredicate>,
    /// Nested aggregate projections introduced by the pattern. A candidate
    /// probes these without taking ownership before its guard; the selected
    /// arm then binds their owned values before evaluating its body.
    pub pattern_bindings: Vec<HirStmt>,
    /// `Pattern if <guard>`; a false guard falls through to the next arm.
    pub guard: Option<HirExpr>,
    pub body: HirExpr,
    /// The selected arm takes the scrutinee's place: the match borrowed the
    /// place to test it, and this arm binds a payload by value. The checker
    /// decides it from the pattern's binding modes; lowering copies instead
    /// for an instantiation whose bound payloads have a copy.
    pub takes_scrutinee: bool,
    pub span: std::ops::Range<usize>,
}

/// One integer-range iterator adapter, retained in source order.
#[derive(Debug, Clone, PartialEq)]
pub enum HirRangeAdapter {
    Reverse,
    Step(Box<HirExpr>),
}

/// One named payload binding introduced by a constructor-pattern match arm.
#[derive(Debug, Clone, PartialEq)]
pub struct HirMatchArmBinding {
    /// Definition occurrence retained when a pattern binding escapes its arm.
    pub span: Span,
    pub binding: BindingId,
    /// Index into the variant's `field_tys`.
    pub field_idx: u32,
    pub name: String,
    pub ty: ResolvedTy,
    pub origin: BindingOrigin,
}

/// One checker-resolved capture used to synthesize an ordinary lambda actor.
/// Strong captures become owning state fields; the recursive self capture is
/// weak so the actor does not retain itself.
#[derive(Debug, Clone, PartialEq)]
pub struct HirLambdaCapture {
    pub acquisition: hew_types::ClosureCaptureAcquisition,
    pub binding: BindingId,
    /// A `Weak` capture's name is the lambda's own `let` name.
    pub name: String,
    /// The state-field type of the synthesized actor.
    pub ty: ResolvedTy,
    pub kind: HirCaptureKind,
}

/// One captured binding inside a general closure environment.
#[derive(Debug, Clone, PartialEq)]
pub struct HirClosureCapture {
    pub binding: BindingId,
    pub name: String,
    /// Source use that requires the environment to acquire this binding.
    pub use_span: Span,
    /// Field type in the generated environment record.
    pub ty: ResolvedTy,
    pub acquisition: hew_types::ClosureCaptureAcquisition,
    pub access: hew_types::ClosureCaptureAccess,
    /// Invocation-time consumption of ownership from this field.
    pub consumption: hew_types::ClosureCaptureConsumption,
    pub is_send: bool,
    pub is_sync: bool,
}

/// Generator frames acquire the same environment fields as closures.
pub type HirGenCapture = HirClosureCapture;

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum HirCaptureKind {
    Strong,
    /// Only for the lambda's own `let` name, so a recursive lambda actor does
    /// not keep itself alive.
    Weak,
}
#[derive(Debug, Clone, PartialEq)]
pub struct HirSelect {
    pub order: HirSelectionOrder,
    pub arms: Vec<HirSelectArm>,
}

/// Ordering of already completed operations at a selection boundary.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum HirSelectionOrder {
    Source,
    Completion,
}

/// One `select` arm; `body` runs only when this arm wins. Timer arms have no
/// binding.
#[derive(Debug, Clone, PartialEq)]
pub struct HirSelectArm {
    /// Lexical scope introduced for a value-bearing arm's binding and body.
    /// `None` for timer arms, which introduce no binding.
    pub scope: Option<ScopeId>,
    pub kind: HirSelectArmKind,
    pub binding_name: Option<String>,
    pub binding_id: Option<BindingId>,
    pub body: HirExpr,
}

/// The sealed `select` arm forms.
#[derive(Debug, Clone, PartialEq)]
pub enum HirSelectArmKind {
    /// `pat from <stream>.recv()`: binds `Option<T>`, `None` once every sink
    /// has finished.
    StreamNext { stream: Box<HirExpr> },
    /// Borrow the connection now and run this receive only if selected.
    ConnectionReceive { call: Box<HirExpr> },
    /// `pat from <actor>.<method>(<args>)`: an ask; binds the complete
    /// checked `Result`.
    Call { call: Box<HirExpr> },
    /// `pat from <task>`: binds `T`. Cancellation and traps propagate per
    /// HEW-SPEC-2026 §4.11.1.
    TaskAwait { task: Box<HirExpr> },
    /// `after <duration>`
    AfterTimer { duration: Box<HirExpr> },
}

#[derive(Debug, Clone, PartialEq)]
pub enum HirLiteral {
    /// The literal's exact value; the expression's `ResolvedTy` is its type,
    /// which the checker has already admitted the value against.
    Integer(i128),
    Float(f64),
    String(String),
    Bool(bool),
    Char(char),
    Duration(i64),
    Unit,
    /// `bytes[0x41, 0x42]` or `b"AB"`, already decoded by the parser.
    Bytes(Vec<u8>),
}

#[cfg(test)]
mod chain_tests {
    use super::{HirExpr, HirExprKind, HirMatchArm, HirMatchArmPredicate};
    use crate::ids::{HirNodeId, SiteId};
    use crate::IntentKind;
    use hew_types::runtime_call::RuntimeCallFamily;
    use hew_types::{CallTarget, ResolvedTy};

    fn expr(kind: HirExprKind) -> HirExpr {
        HirExpr {
            node: HirNodeId(1),
            site: SiteId(1),
            ty: ResolvedTy::I64,
            intent: IntentKind::Read,
            kind,
            span: 0..1,
        }
    }

    fn leaf() -> HirExpr {
        expr(HirExprKind::Literal(super::HirLiteral::Integer(0)))
    }

    fn arm(body: HirExpr) -> HirMatchArm {
        HirMatchArm {
            scope: None,
            predicate: HirMatchArmPredicate::Wildcard,
            bindings: Vec::new(),
            payload_predicates: Vec::new(),
            payload_variant_predicates: Vec::new(),
            pattern_bindings: Vec::new(),
            guard: None,
            body,
            takes_scrutinee: false,
            span: 0..1,
        }
    }

    #[test]
    fn generated_blocks_and_range_adapters_drop_on_a_small_stack() {
        std::thread::Builder::new()
            .stack_size(256 * 1024)
            .spawn(|| {
                let mut spine = leaf();
                for link in 0..20_000 {
                    spine = expr(match link % 4 {
                        0 => HirExprKind::RangeAdapt {
                            range: Box::new(spine),
                            adapter: super::HirRangeAdapter::Reverse,
                        },
                        1 => HirExprKind::RangeAdapt {
                            range: Box::new(leaf()),
                            adapter: super::HirRangeAdapter::Step(Box::new(spine)),
                        },
                        2 => HirExprKind::Block(super::HirBlock {
                            node: HirNodeId(1),
                            scope: crate::ids::ScopeId(1),
                            statements: vec![super::HirStmt {
                                node: HirNodeId(1),
                                kind: super::HirStmtKind::Let(
                                    super::HirBinding {
                                        id: crate::ids::BindingId(1),
                                        name: String::new(),
                                        ty: ResolvedTy::I64,
                                        mutable: false,
                                        span: 0..1,
                                        is_consume: false,
                                        origin: super::BindingOrigin::Synthetic,
                                    },
                                    Some(spine),
                                ),
                                span: 0..1,
                            }],
                            tail: None,
                            ty: ResolvedTy::I64,
                            span: 0..1,
                            exit: None,
                            continues: false,
                        }),
                        _ => HirExprKind::Block(super::HirBlock {
                            node: HirNodeId(1),
                            scope: crate::ids::ScopeId(1),
                            statements: Vec::new(),
                            tail: Some(Box::new(spine)),
                            ty: ResolvedTy::I64,
                            span: 0..1,
                            exit: None,
                            continues: false,
                        }),
                    });
                }
                let copy = spine.clone();
                assert!(copy == spine);
                drop(copy);
                drop(spine);
            })
            .expect("spawn")
            .join()
            .expect("a generated block or range adapter chain overflowed");
    }

    #[test]
    fn rc_intrinsic_chains_drop_on_a_small_stack() {
        std::thread::Builder::new()
            .stack_size(256 * 1024)
            .spawn(|| {
                for receiver_edge in [true, false] {
                    let mut spine = leaf();
                    for _ in 0..20_000 {
                        let (receiver, value) = if receiver_edge {
                            (Some(Box::new(spine)), None)
                        } else {
                            (None, Some(Box::new(spine)))
                        };
                        spine = expr(HirExprKind::RcIntrinsic {
                            op: hew_types::RcIntrinsicOp::Clone,
                            payload_ty: ResolvedTy::I64,
                            receiver,
                            value,
                            result_ty: ResolvedTy::I64,
                        });
                    }
                    drop(spine);
                }
            })
            .expect("spawn")
            .join()
            .expect("an Rc intrinsic chain overflowed");
    }

    #[test]
    fn a_long_hir_spine_is_cloned_compared_and_dropped_on_a_small_stack() {
        // The positions lowering nests a chain through: a method call's
        // receiver argument, a try's scrutinee, an optional chain's or a
        // `??`'s arm body, a field's object, an index's container and a cast's
        // operand, 20,000 links deep.
        std::thread::Builder::new()
            .stack_size(256 * 1024)
            .spawn(|| {
                let mut spine = leaf();
                for link in 0..20_000_u32 {
                    let inner = Box::new(spine);
                    spine = expr(match link % 6 {
                        0 => HirExprKind::Call {
                            target: CallTarget::Runtime(RuntimeCallFamily::StringTrim),
                            callee: Box::new(leaf()),
                            args: vec![*inner, leaf()],
                            evaluation_order: Vec::new(),
                        },
                        1 => HirExprKind::Match {
                            scrutinee: inner,
                            arms: vec![arm(leaf())],
                        },
                        2 => HirExprKind::Match {
                            scrutinee: Box::new(leaf()),
                            arms: vec![arm(leaf()), arm(*inner)],
                        },
                        3 => HirExprKind::FieldAccess {
                            object: inner,
                            field: String::new(),
                        },
                        4 => HirExprKind::Index {
                            container: inner,
                            index: Box::new(leaf()),
                        },
                        _ => HirExprKind::NumericCast {
                            value: inner,
                            from_ty: ResolvedTy::I64,
                            to_ty: ResolvedTy::I64,
                        },
                    });
                }
                let copy = spine.clone();
                assert!(copy == spine);
                drop(copy);
                drop(spine);
            })
            .expect("spawn")
            .join()
            .expect("a long HIR spine overflowed");
    }
}
