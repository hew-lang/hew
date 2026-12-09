use std::{
    collections::{HashMap, HashSet},
    sync::Arc,
};

use hew_parser::ast::{BinaryOp, Span, UnaryOp};
use hew_types::RcIntrinsicOp;
use hew_types::TryConversionKind;
use hew_types::{
    ChildSlot, DefId, ExecutionContextReader, ImplId, MethodTargetFamily, PoolAccessor, ResolvedTy,
    TyPattern, VariantMatch,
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

#[derive(Debug, Clone, PartialEq)]
pub struct HirModule {
    /// One compiler-generated interactive entry and its persistent bindings.
    /// The entry's source parameters describe retained values; SIR lowers them
    /// as session-owned places, not value transfers at invocation entry.
    pub session_entry: Option<HirSessionEntry>,
    /// Authored origins of generated spans, shared with checker diagnostics.
    /// HIR node spans and checked-site identities retain their semantic keys.
    pub source_origins: Arc<hew_types::check::SourceSpanOrigins>,
    /// Original checker identities for lowered source expressions.
    pub checked_sites: HashMap<SiteId, hew_types::SpanKey>,
    /// Checker-selected read/replacement contracts for indexed writable paths.
    pub indexed_place_operations:
        HashMap<SiteId, (hew_types::RuntimeCallFamily, hew_types::RuntimeCallFamily)>,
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
    /// `ItemId`s of function items whose bodies PROVABLY index the root
    /// compilation unit's source text: functions lowered natively from the
    /// root file (module index 0), EXCLUDING generated trait default-method
    /// bodies (which are copied from an imported trait and index the trait's
    /// source, not the root file).
    ///
    /// This is a POSITIVE record of root membership. Codegen resolves each
    /// function's [`crate`]-external `SourceOrigin` from it: presence means a
    /// fail-closed caret against the root source is safe; absence degrades to a
    /// bare diagnostic line. Never inferred by absence-from-a-foreign-set, so a
    /// producer missing from `diagnostic_source_modules` cannot leak a false
    /// root caret — it simply is not in this set.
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
    /// The checker's structural trait satisfactions; the impl index files
    /// each where no nominal impl provides the method.
    pub structural_witnesses: Vec<hew_types::StructuralWitness>,
    /// Per-named-type classification table populated during HIR lowering from
    /// each `Item::TypeDecl` carrying a user marker and from compiler-known
    /// substrate registrations.
    /// Keyed by type name; value is `(marker, close_method_name)` where
    /// `close_method_name` is `Some(name)` for `@resource` types (the
    /// consuming method named `close`) and `None` for `@linear` and `None`-
    /// marked types. `BitCopy` substrate registrations are resolved through
    /// `lookup_type_marker`.
    ///
    /// This table carries declared markers and resource lifecycle metadata.
    /// Ownership classification comes from the checker's `TypeFacts`.
    pub type_classes: TypeClassTable,
    /// Type arguments observed at generic calls and function values.
    /// Keyed by the `SiteId` of the `HirExpr`: `Call` identifies an invocation;
    /// `BindingRef` with `ResolvedRef::Item` identifies a function value.
    /// Both retain the generic declaration as their origin. Static trait
    /// calls (including mutable receiver calls) record the method's arguments
    /// here; SIR binds the selected impl's parameters from the receiver and
    /// prepends them when it requests the concrete method instance.
    ///
    /// The recorded `ResolvedTy`s mirror the checker's `call_type_args`
    /// side-table, with one important nuance: when a call appears
    /// inside a generic function body, its recorded type arguments may
    /// reference the enclosing function's type-parameter symbols as
    /// `ResolvedTy::Named` with a parameter head. SIR substitutes these
    /// binders when requesting the concrete callee from its instance service.
    ///
    /// Empty when no generic-fn call sites exist (a fully monomorphic
    /// program).
    pub call_site_type_args: HashMap<SiteId, Vec<ResolvedTy>>,
    /// Per-field-access `SiteId` → `ChildSlot` for supervisor child accessor
    /// expressions. Populated during HIR lowering from the checker's
    /// `supervisor_child_slots` side-table (keyed by span) by translating each
    /// `SpanKey` lookup to the pre-allocated `SiteId` of the lowered
    /// `HirExprKind::FieldAccess` node.
    ///
    /// MIR lowering (S2) reads this map before the `record_field_orders` path
    /// to intercept supervisor-typed LHS and emit the correct
    /// `hew_supervisor_child_get` (Static) or `hew_supervisor_pool_route`
    /// (Pool) ABI call.
    ///
    /// LESSONS: `checker-authority` (P0), `end-to-end-before-layer-thickening` (P1).
    pub supervisor_child_slots: HashMap<SiteId, ChildSlot>,
    /// Resolved static-pool accessor sites (`sup.pool[i]` / `.get(i)` /
    /// `.len()`), keyed by the `SiteId` of the `Index`/`MethodCall` expression.
    /// MIR lowering reads this to emit `hew_supervisor_pool_child_get` /
    /// `hew_supervisor_pool_len`.
    pub pool_accessor_sites: HashMap<SiteId, PoolAccessor>,
    /// Module-level regex literal table. Each distinct compiled pattern
    /// observed in match arms (keyed by normalized pattern string — no flags
    /// in v0.5) is allocated one entry here, deduplicated by string equality.
    ///
    /// Each `HirRegexLiteral` carries the 0-based index (its own position in
    /// this `Vec`) as `literal_id`, so MIR/codegen can use the index directly
    /// as the global-slot reference without scanning the table.
    ///
    /// MIR lowering (slice 4) will emit a module-init call that compiles
    /// each entry and stores the `*HewRegex` handle in a global slot indexed
    /// by `literal_id`. Codegen (slice 5) wires the global-slot reference.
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
    Function(HirFn),
    TypeDecl(HirTypeDecl),
    Record(HirRecordDecl),
    Actor(HirActorDecl),
    Supervisor(HirSupervisorDecl),
    /// Lowered `impl [Trait for] TargetType { type X = ...; fn ... }` block.
    ///
    /// Methods are *also* emitted as separate [`HirItem::Function`] entries in
    /// the same module under qualified names (`<self_type_name>::<method>`),
    /// mirroring the pre-existing `impl Index` lowering precedent. This
    /// variant carries the structural metadata (trait/self pair, associated
    /// types) so that checker-side reasoning and future call-site rewrites
    /// can find it without re-parsing.
    Impl(HirImplBlock),
    /// Lowered `extern "<abi>" { fn name(params) -> ret; ... }` declaration.
    ///
    /// One [`HirItem::ExternFn`] is emitted per [`hew_parser::ast::ExternFnDecl`]
    /// inside the surface `Item::ExternBlock`. Distinct from [`HirItem::Function`]
    /// because extern fns have no body — the symbol is satisfied at link time by
    /// the runtime or a sibling stdlib staticlib. Downstream MIR includes the
    /// extern name in `module_fn_names` so `Expr::Call` to it dispatches as
    /// `Terminator::Call`; codegen predeclares the symbol with external linkage
    /// before user functions are declared so the `Terminator::Call` lookup
    /// resolves transparently.
    ExternFn(HirExternFn),
    /// Lowered module-level `const NAME: T = <expr>;` declaration.
    ///
    /// Folded source and checker-provided constants share the same value tree.
    /// References retain this item's identity and materialize their value in SIR.
    Const(HirConst),
}

/// Lowered module-level constant declaration — see [`HirItem::Const`].
#[derive(Debug, Clone, PartialEq)]
pub struct HirConst {
    pub id: ItemId,
    pub node: HirNodeId,
    pub declaration: DefId,
    pub name: String,
    /// Declared, checker-resolved type of the const (`i64`, `String`, ...).
    pub ty: ResolvedTy,
    /// Constant-folded initializer value.
    pub value: HirExpr,
    pub span: Span,
}

/// Total defining-module provenance for a lowered [`HirExternFn`].
///
/// This is a POSITIVE, per-item record of WHICH module the `extern` block was
/// declared in, captured from the HIR lowering context (`current_module_name`)
/// at construction time. It is diagnostic and attribution provenance, NEVER
/// inferred by ABSENCE from a side table (`HirModule::diagnostic_source_modules`),
/// which conflates a root user extern (never recorded) with a std extern whose
/// attribution was lost.
///
/// It does not classify C-ABI string-return ownership. On the final path a
/// `string`, `bytes` or `Vec<T>` crosses an `extern` boundary as the runtime's
/// own carrier in both directions, produced on the C side through `hew-cabi`;
/// there is no raw C-string adoption, so provenance decides no release recipe.
///
/// `Root` and `Module(_)` are the ONLY two ways an `extern` enters the HIR item
/// list — the root compilation unit (module index 0) or a named imported module
/// (dotted path, e.g. `std.io`, `hew.testffi`, `subpkg.helper`). There is
/// deliberately no `Unknown`/`Option` variant: every construction site MUST
/// decide, so the Rust type system makes a missing provenance a compile error
/// rather than a silent runtime guess.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ExternProvenance {
    /// The `extern` block was declared in the root compilation unit (the file
    /// the user is compiling, HIR module index 0).
    Root,
    /// The `extern` block was declared in a named module, carried as that
    /// module's dotted path (`std.io`, `std.crypto.jwt`, `hew.testffi`,
    /// `subpkg.helper`). The standard library is recognised by the `std` path
    /// prefix (see [`ExternProvenance::is_stdlib`]).
    Module(String),
}

impl ExternProvenance {
    /// Whether this provenance names a standard-library module.
    ///
    /// The standard library is recognised by the `std` dotted/`::`-scoped path
    /// prefix — the same spelling `hew-compile` resolves `std::…` imports under
    /// and `record_source_modules_for_items` stamps into
    /// `diagnostic_source_modules` (`mod_id.path.join(".")`).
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
    /// The module this `extern` block was declared in, captured from the HIR
    /// lowering context at construction. Drives C-ABI string-return ownership
    /// classification downstream as a proven fact rather than an absence
    /// inference — see [`ExternProvenance`].
    pub provenance: ExternProvenance,
    /// Typed runtime authority declared on this stdlib extern, if any.
    pub runtime_capability: Option<hew_types::ExternRuntimeCapability>,
    /// The checker validated `#[offload]` on this declaration: a call parks
    /// its task while the C function runs on the blocking pool.
    pub offload: bool,
    pub span: Span,
}

/// Lowered impl block — see [`HirItem::Impl`] for the metadata-versus-method
/// split. `type_aliases` is checker-only metadata (no runtime artifact); it
/// records each `type Item = ...;` projection on the impl.
#[derive(Debug, Clone, PartialEq)]
pub struct HirImplBlock {
    pub id: ItemId,
    pub node: HirNodeId,
    /// Checker-owned declaration identity of the implemented trait; `None`
    /// for inherent impls or unresolved trait bounds.
    pub trait_id: Option<hew_types::DefId>,
    /// `true` when the impl block carries no trait bound (`impl Foo { ... }`).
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
    pub self_type: Option<hew_types::TypeHead>,
    /// Outer type parameters on the impl, e.g. `["T"]` for
    /// `impl<T> Iterator for VecIter<T>`.
    pub type_params: Vec<hew_types::ParamHead>,
    /// The impl target's type arguments as written: `[T]` for
    /// `impl<T> Iterator for VecIter<T>`, `[ResolvedTy::I64]` for the concrete
    /// specialisation `impl Describe for Wrapper<i64>`. A concrete
    /// specialisation keys the dispatch index and method symbol on them, so
    /// `Wrapper<i64>` and `Wrapper<string>` stay distinct; a generic impl
    /// binds its parameters by matching them against the concrete `Self`.
    pub self_type_args: Vec<ResolvedTy>,
    /// The implemented trait's arguments as written (`Low` in
    /// `impl From<Low> for Wrapped`), possibly naming `type_params`.
    pub trait_args: Vec<ResolvedTy>,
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
    /// Checker-published declaring-trait identities, parallel to
    /// `method_declaring_traits`. An absent identity is never reconstructed
    /// from the diagnostic spelling and is excluded from static dispatch.
    pub method_declaring_trait_ids: Vec<Option<hew_types::DefId>>,
    /// Checker-published trait-method declaration identities, parallel to
    /// `method_names`. This is the identity selected by a
    /// `CallTarget::StaticTraitMethod`, so it keys the static impl registry.
    /// It is deliberately distinct from the implementation declaration ID
    /// below: an implementation of `Render::render` is not the declaration
    /// `Render::render` itself.
    pub method_trait_method_ids: Vec<Option<hew_types::DefId>>,
    /// Checker-published implementation-method declaration identities,
    /// parallel to `method_names`. Direct `CallTarget::ImplMethod` calls use
    /// this identity to project to the emitted impl-method symbol.
    pub method_ids: Vec<Option<hew_types::DefId>>,
    /// Exact HIR item identities of the emitted impl-method bodies, parallel
    /// to `method_names`. Static trait dispatch uses this to enter the same
    /// caller/callee ownership-summary protocol as an ordinary direct call.
    pub method_item_ids: Vec<ItemId>,
    pub span: hew_parser::ast::Span,
}

impl HirImplBlock {
    /// Build the legacy physical spelling of a uniquely named method.
    /// Colliding implementations add a declaration-owned suffix in HIR.
    #[must_use]
    pub fn method_symbol(self_type_name: &str, method_name: &str) -> String {
        format!("{self_type_name}::{method_name}")
    }
}

// ── Actor declarations ───────────────────────────────────────────────────────

/// Lowered actor declaration.
///
/// Carries the structural shape of an `actor` item — state fields, optional
/// `init() { ... }` block, receive handlers (`receive fn`), regular methods, and
/// `#[on(start|stop|crash|upgrade)]` lifecycle hooks — together with lowered
/// bodies, parameter bindings, runtime-configuration metadata lifted from the
/// parser surface, and checker side-tables (`#[max_heap(N)]` budget).
#[derive(Debug, Clone, PartialEq)]
pub struct HirActorDecl {
    pub id: ItemId,
    pub node: HirNodeId,
    /// Exact checker-owned actor declaration identity.
    pub declaration: DefId,
    pub name: String,
    /// Defining-module identity of this actor declaration.
    ///
    /// `None` means the actor is declared in the root file. `Some(module)`
    /// identifies every imported declaration, including actors whose items
    /// were flattened for a file-path import (`import "x.hew";`): flattening
    /// controls emission order and never erases nominal ownership. Package
    /// imports use the same carrier (`import bank;` → `Some("bank")`),
    /// extending the `(defining-module, name)` identity model that
    /// per-module type identity established for `pub type`s to actors.
    ///
    /// Carried so MIR layout keys and codegen symbol synthesis can tell two
    /// same-named actors from different modules apart. [`Self::qualified_name`]
    /// derives the dotted registry key; root actors qualify to their bare
    /// name, so single-module programs see byte-identical symbols.
    pub defining_module: Option<String>,
    /// Generic type parameters declared on the actor (`actor Worker<T>`).
    ///
    /// SIR uses these names to specialize the actor's state and member bodies
    /// for each demanded closed handle type. Generic origins remain templates;
    /// only their concrete instances reach physical lowering.
    pub type_params: Vec<hew_types::ParamHead>,
    /// `let <name>: <ty>;` state fields declared in the actor body. Field
    /// ordering is source order; the runtime layout follows the same order.
    pub state_fields: Vec<HirField>,
    /// `init(params) { body }` — runs once when the actor is spawned. `None`
    /// when the actor has no explicit init block.
    pub init: Option<HirActorInit>,
    /// `receive fn name(params) -> ret { body }` — message handlers. Each
    /// handler corresponds to one variant of the actor's auto-generated
    /// message enum. May carry an `#[every(<duration>)]` attribute for
    /// periodic scheduling (validated by the checker; recorded here as a
    /// structural flag plus the duration in nanoseconds).
    pub receive_handlers: Vec<HirActorReceiveFn>,
    /// Plain methods on the actor (not lifecycle hooks). MIR emits one
    /// `{Actor}__fn__{name}` callable per entry, entered from the actor's own
    /// handlers, hooks, `init`, and sibling methods; the body reads and writes
    /// state through the same field instructions a handler uses.
    pub methods: Vec<HirActorMethod>,
    /// `#[on(start|stop|crash|upgrade)]` lifecycle hooks, exhaustively
    /// bucketed by `kind`. The checker (`check_actor_methods`) enforces
    /// uniqueness rules (at most one `#[on(start)]`, etc.); HIR mirrors
    /// the post-validation shape.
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
    /// `actor isolated <name> { ... }` — true when this actor is isolated
    /// (no shared-heap captures admitted at spawn sites). Pass-through from
    /// the parser AST; codegen consumes it.
    pub is_isolated: bool,
    /// Whether this actor participates in a reference cycle, lifted from
    /// the checker's `cycle_capable_actors` side-table. Codegen consumes
    /// this to select a refcount-cycle-breaking strategy at spawn sites.
    pub cycle_capable: bool,
    /// Checker-derived protocol descriptor: the stable name → `msg_id`
    /// mapping for every `receive fn` plus signature/symbol metadata.
    ///
    /// Lifted from `TypeCheckOutput.actor_protocol_descriptors` during HIR
    /// lowering. Every accepted actor has one, including actors without handlers.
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

impl HirActorDecl {
    /// Dotted qualified identity key for this actor: `bank.Account` for an
    /// actor exported by package module `bank`, the bare `Account` for a
    /// root-program actor (`defining_module == None`).
    ///
    /// This is the registry-key form (matching the checker's qualified
    /// `type_defs` keys); native symbols derive from it through
    /// [`crate::mangle_dotted_name`], which maps the root/bare form to itself
    /// — so qualifying is a no-op for single-module programs by construction.
    #[must_use]
    pub fn qualified_name(&self) -> String {
        match &self.defining_module {
            Some(module_short) => format!("{module_short}.{}", self.name),
            None => self.name.clone(),
        }
    }
}

/// Lowered `init` block on an actor.
#[derive(Debug, Clone, PartialEq)]
pub struct HirActorInit {
    pub declaration: DefId,
    /// State bindings in declaration order, distinct from init parameters.
    pub state_bindings: Vec<HirBinding>,
    pub params: Vec<HirBinding>,
    pub body: HirBlock,
}

/// Lowered `receive fn` on an actor.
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
    /// `#[every(<duration>)]` periodic scheduling annotation. `None` if the
    /// receiver is purely message-driven; `Some(ns)` with the duration in
    /// nanoseconds when the checker has validated the attribute.
    pub every_ns: Option<i64>,
    /// Source span of the `receive fn` declaration (from the parser's
    /// `ReceiveFnDecl.span`).
    pub span: Span,
}

/// Actor-state guard policy carried by dispatchable actor HIR nodes.
///
/// This enum is intentionally closed at one variant.  The checker is the only
/// producer of `HirActorStateGuard` values; MIR lowers the variant to a
/// `requires_state_guard: bool` field on `ActorHandlerLayout` via an
/// exhaustive `match` that is a compile error if a new variant is added.
///
/// Adding a variant (e.g. `Shared` for read-only handlers) requires:
/// 1. A corresponding `match` arm in `hew_mir::lower::lower_actor_handler_layouts`
///    that maps the new policy to the correct `requires_state_guard` value.
/// 2. Checker logic to produce the new variant for the appropriate handler forms.
/// 3. A MIR acceptance test that verifies the layout propagation.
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

/// Lowered `#[on(<kind>)]` lifecycle hook on an actor. The `kind`
/// discriminator was validated upstream by the checker
/// (`resolve_on_hook_kind`); unknown / malformed kinds never reach HIR.
#[derive(Debug, Clone, PartialEq)]
pub struct HirLifecycleHook {
    pub declaration: DefId,
    pub state_bindings: Vec<HirBinding>,
    pub kind: HirLifecycleHookKind,
    pub name: String,
    pub params: Vec<HirBinding>,
    pub return_ty: ResolvedTy,
    pub body: HirBlock,
    /// Source span of the `fn` declaration (from the parser's
    /// `FnDecl.fn_span`).
    pub span: Span,
}

/// The lifecycle-hook kinds recognised by HEW-SPEC-2026 §9.1.2.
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
    /// `#[on(link)]` — runs when an actor THIS actor is linked to
    /// crashes/exits. Takes the stdlib `CrashNotification { actor_id, kind }`
    /// payload and returns `()`. Fired on the linked actor's own dispatch via
    /// the `HewSysMsg::Exit` delivery (M-7-R, Q210/A211).
    Link,
    /// `#[on(down)]` — receives a typed monitor terminal notification.
    Down,
}

// ── Machine declarations ─────────────────────────────────────────────────────

/// Provenance for a single machine-level trait bound: distinguishes
/// inline `<T: Trait>` bounds from `where T: Trait` predicates.
///
/// The checker-side bound enforcement does not branch on origin —
/// a bound is satisfied at the instantiation site iff the substituted
/// type implements the trait, regardless of where the predicate was
/// authored. Origin is preserved for downstream diagnostics that
/// want to point at the predicate's source span (e.g. "the bound on
/// `T` declared on line 12 is not satisfied"). For inline bounds the
/// span is implicit in the surrounding declaration's span; for
/// where-clause bounds the span carries the LHS type's span lifted
/// from `WherePredicate.ty`.
#[derive(Debug, Clone, PartialEq)]
pub enum WhereOrigin {
    /// The bound was authored inline in the type-parameter list,
    /// e.g. `type Holder<T: Resource>`.
    Inline,
    /// The bound was authored in a `where` clause, e.g.
    /// `type Holder<T> where T: Resource`. The carried span is the
    /// `WherePredicate.ty` span (the LHS of the predicate).
    WhereClause(Span),
}

/// Lowered `record` declaration.
///
/// Carries the record name, optional type parameters, and the field set
/// (named-form fields, resolved to `ResolvedTy`). Tuple-form records have an
/// empty `fields` vec at this HIR level — their constructor is reached via
/// `Expr::Call` → `fn_registry`, not via `StructInit`. Methods and `@resource`
/// / `@linear` markers are not permitted on records by the parser; the field
/// guard (below) rejects `@linear`-typed fields at HIR lowering time.
///
/// MIR lowering for record construction, field access, and functional-update
/// is deferred to slice A-7 (codegen-rs layer); this HIR node provides the
/// structural substrate that A-7 will consume.
#[derive(Debug, Clone, PartialEq)]
pub struct HirRecordDecl {
    pub id: ItemId,
    pub node: HirNodeId,
    /// Exact checker-owned record declaration identity.
    pub declaration: DefId,
    pub name: String,
    /// Defining-module identity of this record declaration.
    ///
    /// `None` means root-program identity (root-file or file-import records);
    /// `Some(module_short)` means a package module exports it. Carried for the
    /// same `(defining-module, name)` reason as [`HirTypeDecl::defining_module`]
    /// and [`HirActorDecl::defining_module`]: MIR layout keys and codegen
    /// symbols must tell two same-named records from different modules apart.
    /// [`Self::qualified_name`] derives the dotted registry key; root records
    /// qualify to their bare name. The decl `name` stays bare in both cases.
    pub defining_module: Option<String>,
    pub type_params: Vec<hew_types::ParamHead>,
    /// Positional payload types in declaration order for tuple-form records
    /// (`record Pair(i64, string)`). Empty for named-form records.
    ///
    /// Kept separate from [`Self::fields`] so tuple records do not acquire
    /// named-field access, while downstream layout/classification passes still
    /// receive their authoritative stored payload shape.
    pub positional_field_tys: Vec<ResolvedTy>,
    pub fields: Vec<HirField>,
    pub span: Span,
}

impl HirRecordDecl {
    /// Dotted qualified identity key for this record: `bank.Widget` for a
    /// record exported by package module `bank`, the bare `Widget` for a
    /// root-program record (`defining_module == None`).
    ///
    /// Matches the checker's qualified `type_defs` keys and mangles through
    /// [`crate::mangle_dotted_name`], which maps the bare/root form to itself
    /// — so single-module programs are byte-identical by construction.
    #[must_use]
    pub fn qualified_name(&self) -> String {
        match &self.defining_module {
            Some(module_short) => format!("{module_short}.{}", self.name),
            None => self.name.clone(),
        }
    }
}

// ── Supervisor declarations ──────────────────────────────────────────────────

/// Lowered supervisor declaration.
///
/// Carries the structural shape of a `supervisor` item — strategy, restart
/// budget, time window, and child/pool specifications. Bodies (MIR producer
/// wiring, codegen) are deferred to slices S-C/S-D. The Rust MIR producer
/// treats `HirItem::Supervisor` as a no-op tier alongside `Record`/`Actor`.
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
    /// Construction-time config parameters (`supervisor App(config: T)`). Bound
    /// in scope throughout the body so child init-arg exprs can reference them.
    /// Empty when the declaration omits the `(...)` clause. The MIR bootstrap
    /// synthesis populates `synthetic_fn.params` from these so the (codegen-real)
    /// bootstrap body / init thunk can read config-derived init args.
    pub params: Vec<HirBinding>,
    pub strategy: Option<HirSupervisorStrategy>,
    /// Checked maximum restart count within `window_secs`, owned and defaulted
    /// (`10 within 5s`) by the checker.
    pub max_restarts: u32,
    /// Checked restart window length in whole seconds (`u32`, `>= 1`), parsed
    /// once by the checker.
    pub window_secs: u32,
    /// Checked policy expression, evaluated once against construction config.
    pub backoff: Option<Box<HirExpr>>,
    pub children: Vec<HirSupervisorChild>,
    pub span: Span,
}

/// One child or pool entry within a supervisor declaration.
#[derive(Debug, Clone, PartialEq)]
pub struct HirSupervisorChild {
    pub name: String,
    /// Checked wiring: init argument index and sibling declaration index.
    pub wiring: Vec<(usize, usize)>,
    /// Complete checked child handle, including any supervisor type parameters.
    pub ty: ResolvedTy,
    pub restart_policy: Option<HirRestartPolicy>,
    /// `true` when declared with `pool name: Type`; `false` for `child name: Type`.
    pub is_pool: bool,
    /// Compile-time-assigned slot index within the child's own slot space.
    ///
    /// Static children (`is_pool = false`) are indexed into `HewSupervisor.children[]`.
    /// Pool children (`is_pool = true`) are indexed into `HewSupervisor.pool_slots[]`.
    /// Both spaces start at 0 and are disjoint.
    ///
    /// Assigned by the HIR lowering pass by counting each partition in source order.
    /// MIR lowering reads this field to emit the correct runtime ABI call.
    pub slot_index: u32,
    /// Keyed init values from the child declaration, e.g. `child w: Worker { id: 7 }`.
    ///
    /// Each entry is `(field_name, expr)`, mirroring `HirSpawnExpr.args`.
    /// Empty when the child declaration names no keys.
    /// MIR lowering reads these to build `SupervisorChildLayout.init_state_fields`
    /// so codegen can construct the per-child state template.
    ///
    /// For a pool child (`is_pool = true`), the reserved `count:` arg is split
    /// out into [`Self::pool_count`] during HIR lowering and does NOT appear
    /// here — `init_args` carries only the per-member init template, shared by
    /// all N fungible members.
    pub init_args: Vec<(String, HirExpr)>,
    /// The checker's binding of the child's keys, as on
    /// [`HirExprKind::Spawn`].
    pub init_slots: Vec<HirSpawnSlot>,
    /// Reserved pool-size expression, lowered from the `count:` named arg on a
    /// `pool name: Type { .. } count: N` declaration. `None` for a static child
    /// or a pool child that omitted `count:` (which the checker rejects). The
    /// expression yields the number of fungible members the bootstrap spawns
    /// into the pool slot. `count` is a reserved arg name on pool declarations,
    /// not a per-member init field, so it is removed from `init_args`.
    pub pool_count: Option<HirExpr>,
    /// Per-child graceful-stop deadline from the `stop:` clause.
    /// `None` means the supervisor default applies.
    pub stop: Option<HirExpr>,
    /// Per-child restart delay from the `backoff:` clause, evaluated once
    /// against construction config. `None` inherits the supervisor's policy.
    pub backoff: Option<HirExpr>,
    /// Real, verifier-registered site for this child declaration, minted from
    /// the same monotonic allocator as every other HIR site
    /// (`self.ids.site()`). MIR diagnostics that have no specific
    /// argument expression to blame (a missing required field) use this
    /// site rather than a sentinel, so the rendered caret always lands on
    /// the child declaration and never collides with an unrelated site.
    pub site: SiteId,
    /// Byte span of the child declaration (`child`/`pool` keyword through the
    /// clause's terminator), registered against `site` by
    /// `hew_hir::HirAnalysis::site_sources` so CLI rendering can resolve it.
    pub span: Span,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum HirSupervisorStrategy {
    OneForOne,
    OneForAll,
    RestForOne,
    /// Dynamic pool strategy; used with `pool` child declarations.
    SimpleOneForOne,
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

/// Lowered top-level type declaration.
///
/// Carries the `#[resource]` / `#[linear]` marker (if any), the list of
/// consuming-method names lifted from the parser body, and the field set.
/// The field set is not consumed by the v0.5 vertical-slice MIR but is
/// recorded for snapshot stability and future analysis passes.
#[derive(Debug, Clone, PartialEq)]
pub struct HirTypeDecl {
    pub kind: HirTypeDeclKind,
    pub id: ItemId,
    pub node: HirNodeId,
    /// Checker-owned canonical declaration identity. This is the semantic key
    /// for lifecycle and dispatch tables; `name` is presentation/layout text.
    pub declaration: DefId,
    pub name: String,
    /// Defining-module identity of this type declaration.
    ///
    /// `None` means the type is declared in the root file. `Some(module)`
    /// identifies every imported declaration, including types flattened for
    /// a file-path import (`import "x.hew";`). Package imports use the same
    /// carrier (`import bank;` → `Some("bank")`).
    ///
    /// Carried so MIR layout keys and codegen symbol synthesis can tell two
    /// same-named types from different modules apart — the same
    /// `(defining-module, name)` identity model [`HirActorDecl`] already uses
    /// for actors. [`Self::qualified_name`] derives the dotted registry key;
    /// root types qualify to their bare name, so single-module programs see
    /// byte-identical layouts and symbols. The decl `name` stays bare in both
    /// cases — qualification lives in the carrier, not the name.
    pub defining_module: Option<String>,
    pub marker: ResourceMarker,
    /// `#[opaque]` — this type is a pointer-width opaque runtime handle.
    /// Distinct from `marker` (which carries `BitCopy` for opaque-only
    /// handles): downstream stages (construction gate, MIR ptr-layout) need
    /// to recognise opacity specifically, since `BitCopy` is also used by
    /// non-opaque substrate records.
    pub is_opaque: bool,
    /// `indirect enum` — this enum is heap-allocated; every variable of this
    /// type holds a pointer to a heap-allocated tagged-union struct. Enables
    /// recursive data types (the enum value itself is a pointer so its size
    /// is finite even when variants reference the type recursively).
    ///
    /// Downstream stages: MIR adds the name to `opaque_handle_names` so
    /// codegen emits `ptr`-typed alloca slots and routes all
    /// `Place::EnumTag` / `Place::EnumVariant` accesses through a pointer
    /// dereference. Construction emits `hew_alloc` + write + ptr-store;
    /// drop emits `hew_dealloc` after recursively freeing sub-trees.
    pub is_indirect: bool,
    /// Source-declared generic type-parameter names, in order. Empty for
    /// non-generic type decls. SIR substitutes exact instance arguments
    /// into these parameters when deriving semantic fields and variants.
    pub type_params: Vec<hew_types::ParamHead>,
    /// Struct-form field types in declaration order. Empty for enum-kind
    /// type decls (enums have no struct fields; their variants are in
    /// `variants`).
    pub fields: Vec<HirField>,
    /// All enum variants in declaration order — unit, tuple, and struct shapes.
    /// Declared variants in tag order; empty for struct declarations.
    /// SIR instantiates their payload types for each demanded exact enum type.
    pub variants: Vec<HirVariant>,
    pub span: Span,
}

impl HirTypeDecl {
    /// Dotted qualified identity key for this type: `bank.Widget` for a type
    /// exported by package module `bank`, the bare `Widget` for a root-program
    /// type (`defining_module == None`).
    ///
    /// This is the registry-key form (matching the checker's qualified
    /// `type_defs` keys); native symbols derive from it through
    /// [`crate::mangle_dotted_name`], which maps the root/bare form to itself
    /// — so qualifying is a no-op for single-module programs by construction.
    #[must_use]
    pub fn qualified_name(&self, defs: &hew_types::DefTable) -> String {
        defs.path(self.declaration).to_string()
    }
}

/// One variant of an enum-kind `HirTypeDecl`. Mirrors the shape distinctions
/// in `hew_parser::ast::VariantKind` but with payload types fully resolved
/// against the module's type scope so MIR/codegen never re-walk the parser AST.
///
/// `tag_idx` is implicit: it is this variant's position within
/// `HirTypeDecl.variants` and matches the MIR/codegen `EnumLayout.variants`
/// ordering.
#[derive(Debug, Clone, PartialEq)]
pub struct HirVariant {
    pub name: String,
    pub kind: HirVariantKind,
}

/// Payload shape of an `HirVariant`. Unit variants carry no payload (tag
/// only); tuple variants carry positional payload types in declaration order;
/// struct variants carry `(name, ty)` pairs in declaration order.
///
/// MIR's `EnumLayout` builder flattens both `Tuple` and `Struct` into a single
/// positional `field_tys` list — variant field NAMES are MIR-irrelevant (see
/// D1 in the design notes). Names are retained here for diagnostics and for the
/// `Expr::StructInit` lowering path which validates source-declared field
/// names against the variant's declared field set before emitting payload
/// store instructions.
#[derive(Debug, Clone, PartialEq)]
pub enum HirVariantKind {
    Unit,
    Tuple(Vec<ResolvedTy>),
    Struct(Vec<(String, ResolvedTy)>),
}

impl HirVariant {
    /// Positional payload types in declaration order. Empty for `Unit`,
    /// returns the tuple element types directly for `Tuple`, and projects
    /// `(_, ty)` from each struct field for `Struct`. MIR's `EnumLayout`
    /// builder consumes this to populate `MachineVariantLayout.field_tys`.
    #[must_use]
    pub fn field_tys(&self) -> Vec<ResolvedTy> {
        match &self.kind {
            HirVariantKind::Unit => Vec::new(),
            HirVariantKind::Tuple(tys) => tys.clone(),
            HirVariantKind::Struct(fields) => fields.iter().map(|(_, ty)| ty.clone()).collect(),
        }
    }

    /// Payload field names in declaration order, parallel to [`field_tys`].
    /// Struct variants carry the source field names; tuple variants synthesize
    /// positional `0`/`1`/… names (the surface has none). Empty for `Unit`.
    /// MIR's `MachineVariantLayout.field_names` consumes this for `-g` enum
    /// payload member DIEs.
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

    /// True for `Unit` variants. Used by the ctor-arity gate in the call /
    /// struct-init lowering paths.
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
    /// Declared mutability of the field.
    ///
    /// Meaningful for `HirActorDecl::state_fields`, where it carries the
    /// surface `var` (true) vs `let`/bare (false) declaration so downstream
    /// consumers see the same mutability the checker enforced (immutable
    /// fields are assignable only inside `init() { }`). Other constructors
    /// pass the context's effective writability: machine state fields are
    /// `true` (written by transition bodies); record, type-decl, and machine
    /// event fields are `false` (writes are governed by the binding root,
    /// not the field).
    pub is_mutable: bool,
    /// An actor state field that `init` initializes (D447): it has no
    /// default, a spawn cannot supply it, and its storage is uninitialized
    /// until init's first store.
    pub deferred: bool,
    pub span: Span,
}

#[derive(Debug, Clone, PartialEq)]
pub struct HirFn {
    pub failure_domain: hew_types::CallableFailureDomain,
    pub id: ItemId,
    pub node: HirNodeId,
    /// Checker-owned identity of the source declaration this body implements.
    ///
    /// This deliberately survives alongside the emitted `name`: the latter is
    /// a linker symbol (and may be mangled for an imported module), whereas a
    /// [`DefId`] is the semantic identity that checked `CallTarget::User`
    /// edges carry.  Consumers must project from this field rather than
    /// reconstructing an owner from a presentation name.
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
    /// `true` when this function was declared `gen fn`. The body falls off the
    /// end (unit-expectation) and `yield` expressions inside it bind to the
    /// `return_ty` yield element type. Threaded HIR → MIR → codegen so the
    /// generator construction seam (`Terminator::MakeGenerator`) materializes a
    /// generator value at the call site (mirrors `HirActorReceiveFn`).
    pub is_generator: bool,
    /// When `Some(catalog_key)`, this function is a `#[intrinsic("key")]`
    /// floor declaration (W5.005 / F1b) whose source body is a bodyless
    /// placeholder. The lowered `body` (and the MIR derived from it) is NOT
    /// the source of truth — codegen synthesizes the trampoline body from
    /// the catalog key. The key is threaded HIR → MIR
    /// (`RawMirFunction::intrinsic_id`) → codegen (`lower_fn`), where a
    /// central authority dispatches it to a real lowering. Fail-closed
    /// (D343): an id codegen does not recognise is a hard `CodegenError`,
    /// never a silent empty-body no-op.
    ///
    /// Only the callable memory-intrinsic floor (`mem.*`, catalog linkage
    /// `CalleeNameDispatchOnly`) is tagged here. Numeric `math.*` intrinsics
    /// (linkage `CompilerIntrinsic`) route through builtin method-rewrites
    /// and are never emitted as a `HirItem::Function`, so they never carry
    /// an `intrinsic_id`.
    pub intrinsic_id: Option<String>,
}

#[derive(Debug, Clone, PartialEq)]
pub struct HirBinding {
    pub id: BindingId,
    pub name: String,
    pub ty: ResolvedTy,
    pub mutable: bool,
    pub span: Span,
    /// `true` when this binding is a function value parameter declared with the
    /// `consume` modifier (`fn sink(consume c: Conn)`). Pins the by-move
    /// ownership disposition for the param-ownership classifier: the param is
    /// owned by the callee (auto-dropped at callee scope-exit unless moved out)
    /// and the call site consumes the caller's argument. Compiler-generated
    /// transfer bindings also set this flag when the checker requires moving
    /// their initializer. Ordinary source `let`/match/loop binders leave it
    /// false and retain their normal value semantics.
    pub is_consume: bool,
}

#[derive(Debug, Clone, PartialEq)]
pub struct HirBlock {
    pub node: HirNodeId,
    pub scope: ScopeId,
    pub statements: Vec<HirStmt>,
    pub tail: Option<Box<HirExpr>>,
    pub ty: ResolvedTy,
    pub span: Span,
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
        target: HirExpr,
        value: Box<HirExpr>,
        /// The target is a deferred actor state field receiving its first
        /// value in `init` (D447): the store initializes empty storage and
        /// destroys nothing. Decided by the checker, never re-derived.
        first_store: bool,
    },
    Expr(HirExpr),
    Return(Option<HirExpr>),
    /// `defer <body>` — register `body` for execution at the exit of the
    /// enclosing lexical scope. Q205-B semantics: bindings are resolved by
    /// lexical reference at execution time (mutable vars observe their final
    /// value); moved/consumed bindings are a compile-time error.
    ///
    /// `scope_id` identifies the HIR scope that owns this defer — the
    /// scope whose exit triggers execution. MIR lowering collects all
    /// defers per scope and materialises them in LIFO order at every
    /// exit from that scope.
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
    fn vacant() -> Self {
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
                    HirStmtKind::Let(_, value) | HirStmtKind::Return(value) => {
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
            Self::Spawn { args, .. } => {
                pending.extend(std::mem::take(args).into_iter().map(|(_, value)| value));
            }
            Self::MachineVariantCtor { payload, .. } => {
                pending.extend(payload.take().into_iter().flatten().map(|(_, value)| value));
            }
            Self::TupleLiteral { elements }
            | Self::ArrayLiteral { elements }
            | Self::TaskRace {
                members: elements, ..
            } => pending.append(elements),
            Self::Select(select) => {
                for arm in std::mem::take(&mut select.arms) {
                    pending.push(arm.body);
                    let (HirSelectArmKind::StreamNext { stream: value }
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
    /// A reference to a compiled regex literal in the module's literal table.
    ///
    /// Produced from `Expr::RegexLiteral` when the pattern appears as a
    /// standalone expression (e.g. `let r = re"hello";`). Match-arm patterns
    /// `re"..."` are lowered directly into `HirMatchArmPredicate::Regex`
    /// without emitting a `RegexLiteralRef` node for the pattern itself;
    /// the literal table entry is still allocated via `alloc_regex_literal`.
    ///
    /// `literal_id` is the 0-based index into `HirModule::regex_literals`.
    /// Semantic lowering passes it to `RuntimeCallFamily::RegexHandle`, which
    /// clones the handle codegen compiled into that global slot.
    ///
    /// Type: `std.text.regex.Pattern`, the record `regex.new` also returns.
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
    /// Checker-authoritative unary expression (`!`, `-`, `~`).
    ///
    /// Produced only when both operand and result spans have resolved entries in
    /// `TypeCheckOutput::expr_types`. The parent [`HirExpr::ty`] carries the
    /// result type; `operand_ty` records the checker-owned operand type so MIR
    /// can select the unary instruction without re-deriving from syntax.
    Unary {
        op: UnaryOp,
        operand: Box<HirExpr>,
        operand_ty: ResolvedTy,
    },
    /// Explicit numeric `as` cast admitted by the checker.
    ///
    /// `from_ty` and `to_ty` carry the checker/HIR boundary types used by MIR
    /// and codegen to choose truncation, extension, and int/float conversion
    /// instructions. Non-numeric casts never construct this node.
    NumericCast {
        value: Box<HirExpr>,
        from_ty: ResolvedTy,
        to_ty: ResolvedTy,
    },
    /// Integer-to-integer saturating width conversion: `.saturating_as_<W>()`.
    ///
    /// Produced from a method call site recorded in
    /// `TypeCheckOutput::width_cast_lowerings` with `WidthCastKind::Saturating`.
    /// The result is clamped to `[W::MIN, W::MAX]` before the narrowing cast.
    /// Both from/to types are guaranteed integers (checker-admitted).
    SaturatingWidthCast {
        value: Box<HirExpr>,
        from_ty: ResolvedTy,
        to_ty: ResolvedTy,
        /// Target-resolved integer bounds selected by the checker.
        from_range: Option<(i128, i128)>,
        to_range: Option<(i128, i128)>,
    },
    /// Exact fallible numeric conversion: `.try_to_<W>() -> Option<W>`.
    ///
    /// Produced from a method call site recorded in
    /// `TypeCheckOutput::try_width_cast_lowerings`. The `kind` is selected by
    /// the checker so later phases do not reclassify the source/target pair.
    TryWidthCast {
        value: Box<HirExpr>,
        from_ty: ResolvedTy,
        to_ty: ResolvedTy,
        kind: TryConversionKind,
        /// Target-resolved integer bounds selected by the checker.
        from_range: Option<(i128, i128)>,
        to_range: Option<(i128, i128)>,
    },
    /// Tuple literal construction (`(1, 2)`, `(a, b, c)`).
    ///
    /// Produced from `Expr::Tuple(elems)` when the checker has populated
    /// `expr_types` for the tuple expression. The parent [`HirExpr::ty`] is
    /// the tuple type (e.g. `ResolvedTy::Tuple(vec![I64, Bool])`); each
    /// element in `elements` is a fully-lowered HIR expression whose type is
    /// already validated by the checker.
    ///
    /// MIR lowering emits `Instr::TupleConstruct` — a stack-local allocation
    /// of the tuple struct followed by per-element stores. Codegen maps the
    /// tuple type to an unnamed LLVM struct with positional fields.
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
    /// Request/reply actor receive dispatch, selected from the checker's
    /// `actor_method_dispatch` side table. `reply_ty` is checker-resolved and
    /// crosses the boundary as `ResolvedTy`.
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
    /// `receive gen fn` dispatch, selected from the checker's
    /// `actor_method_dispatch` side table (`ActorMethodKind::StreamProducer`).
    /// The expression type is `Stream<T>`, `T` the checker-resolved stream
    /// element type. MIR lowers this to per-call channel construction (a
    /// bounded pipe) plus a tell-shaped "start" message carrying `args` and
    /// the sink half to the actor's stream-producer pump; the expression
    /// value is the stream half. No `await` at the call site — the checker's
    /// ask-without-await guard already exempts generator methods.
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
    /// Bare `self` inside an actor `receive fn` — the actor's own handle.
    ///
    /// A zero-payload leaf: `Self`, the actor's own type, recorded by the
    /// checker at the `self` span rides on the wrapping
    /// `HirExpr.ty`, so this variant carries no fields. MIR lowers it via the
    /// `hew_actor_self()` runtime primitive — the same self-handle synthesis
    /// `link`/`monitor`/`unlink` already use implicitly — yielding the borrowed
    /// `*mut HewActor` the current actor runs on. A self-send (`self.go()`)
    /// flows through the existing `ActorSend` machinery once the receiver
    /// lowers to this handle.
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
        /// Functional-update base: the record value from which un-overridden
        /// fields are copied. `None` for plain construction (`R { x: 1 }`),
        /// `Some(base_expr)` for `R { x: 1, ..base }`.
        ///
        /// MIR lowering (slice A-7) will desugar this into individual field
        /// reads from the base expression for every field absent from
        /// `fields`. The HIR carries it verbatim for checker-stream coverage.
        base: Option<Box<HirExpr>>,
    },
    /// `object.field` — named-field read on a record or struct type.
    ///
    /// The checker (`check_field_access`) resolves the field type and records
    /// it in `expr_types`; this HIR node is produced only when the checker
    /// has already confirmed the field exists.
    ///
    /// MIR lowering (slice A-7) will emit the field-read instruction. For
    /// A-6 the MIR producer walks the `object` sub-expression for
    /// checker-stream coverage and defers via `NotYetImplemented`.
    FieldAccess {
        object: Box<HirExpr>,
        field: String,
    },
    /// A value-producing lexical lifetime boundary for child tasks.
    /// Normal exits join children before publishing the body's result.
    Scope {
        body: HirBlock,
        result_lifetime: HirTaskScopeResult,
    },
    /// Race owns its children and drains losers before publishing the result.
    TaskRace {
        members: Vec<HirExpr>,
        result_lifetime: HirTaskScopeResult,
    },
    /// `fork { ... }` inside a scope. The block is an anonymous child task
    /// body; later MIR slices attach a derived cancellation token and spawn it.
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
    /// Sealed `select{}` expression.
    ///
    /// The HIR shape carries the per-arm sealed-form discriminator and
    /// the per-arm body. The construct's static type (`HirExpr::ty`) is
    /// the unique common arm-body type — disagreement is rejected at
    /// lowering with `SelectArmTypeMismatch`.
    ///
    /// The four arm forms are exhaustive per HEW-SPEC-2026 §4.11.1; any
    /// other surface shape is rejected with `SelectArmNotSealedForm`
    /// during lowering.
    Select(HirSelect),
    /// General closure literal (`|...| ...` / `move |...| ...`).
    ///
    /// The checker owns capture legality and records binding-accurate capture
    /// facts keyed by the closure literal span. HIR lowers those facts into a
    /// resolved capture ledger with HIR binding ids and fully-resolved field
    /// types so MIR can materialise a concrete environment record rather than
    /// rediscovering captures from expression shape.
    Closure {
        params: Vec<HirBinding>,
        ret_ty: ResolvedTy,
        body: Box<HirExpr>,
        captures: Vec<HirClosureCapture>,
        /// Conservative escape classification recorded by the checker's
        /// `closure_escape_facts` side-table. Consumed by MIR's
        /// `ClosureEnvLayout::allocation_strategy` to dispatch between
        /// stack-allocated (`Local`), heap-boxed (`Escapes`), and
        /// scope-owned (`Forked`) environment storage.
        escape_kind: hew_types::ClosureEscapeKind,
    },
    /// `gen { ... }` generator literal.
    ///
    /// The checker owns `Generator<Yield, Return>` inference. HIR carries the
    /// lowered body plus the extracted yield/return parameters so MIR can later
    /// build the generator's `llvm.coro` lowering without re-inferring the
    /// signature.
    ///
    /// `captures` lists the body's free variables — for a `gen fn` these are
    /// the generator's own formal parameters; for a `gen { }` block they are
    /// the captured outer locals. Both are bindings that live in the enclosing
    /// MIR frame and must be threaded into the synthesised generator-body
    /// coro ramp through the runtime env channel (`Terminator::MakeGenerator`'s
    /// heap-copied env). Empty for a capture-free generator. This is the
    /// substrate-independent "which variables are free" front-half; where the
    /// env physically lives (heap-copied into the coro ramp's frame) is the
    /// MIR/codegen tail.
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
    /// Project one element out of a tuple value: `expr.<index>`.
    ///
    /// Produced by tuple-let lowering (`let (a, b) = …`) and by surface numeric
    /// field access on tuple-typed expressions (`t.0`, `t.1`). `index` is the
    /// zero-based element position.
    TupleIndex {
        /// The tuple expression being projected.
        tuple: Box<HirExpr>,
        /// Zero-based element index.
        index: usize,
    },
    /// `xs[i]` — integer-indexed element access on a `Vec<T>` container.
    ///
    /// The checker (`synthesize_index`) validates that `container` is `Vec<T>`
    /// and `index` is `i64`; the expression type is `T`. The HIR node carries
    /// the container and index sub-expressions; MIR lowering emits a
    /// bounds-check CFG (`hew_vec_len` + `IntCmp` + `Branch → Trap/cont`) and
    /// then a `CallRuntimeAbi(hew_vec_get_T)` on the success path.
    ///
    /// LESSONS: `checker-authority` (P0) — the allowance set (Vec<T> only, i64
    /// index) is validated by the checker; this node is produced only when the
    /// checker has already confirmed the shape.
    Index {
        /// The container expression (type `Vec<T>`).
        container: Box<HirExpr>,
        /// The index expression (type `i64`).
        index: Box<HirExpr>,
    },
    /// `xs[i]` where the checker decided the element is bound as a loan of
    /// the slot the container still owns (D432). The result carries no
    /// ownership obligation and cannot outlive the container's loan.
    BorrowedIndex {
        container: Box<HirExpr>,
        index: Box<HirExpr>,
    },
    /// `xs[a..b]` / `xs[..b]` / `xs[a..]` / `xs[..]` — range-slice on a
    /// `string`, `bytes` or `Vec<T>` container. The expression type is the
    /// container's (a freshly-allocated copy populated from `[start, end)`).
    ///
    /// The bounds are always exclusive: lowering rewrites `xs[a..=b]` to
    /// `xs[a..b + 1]`, so the added `Binary` carries the overflow trap and
    /// downstream stages see one range shape. Open endpoints survive into HIR
    /// and are desugared during semantic lowering: open `start` becomes the
    /// constant `0`, open `end` selects the container's own open-ended runtime
    /// operation so the container is evaluated exactly once.
    ///
    /// Produced only after the checker has confirmed the receiver is
    /// sliceable and the endpoints are integer-typed.
    Slice {
        /// The container expression.
        container: Box<HirExpr>,
        /// Lower bound (inclusive). `None` for `xs[..b]` / `xs[..]`.
        start: Option<Box<HirExpr>>,
        /// Upper bound (exclusive). `None` for `xs[a..]` / `xs[..]`.
        end: Option<Box<HirExpr>>,
    },
    /// `lhs is rhs` — identity comparison on handle-typed or machine-typed
    /// operands. The checker (D-2) validates that both operands are allowable
    /// identity-bearing types and sets the expression type to `ResolvedTy::Bool`.
    ///
    /// MIR lowering emits `Instr::IdentityCompare { dest, lhs, rhs }`, which
    /// codegen lowers to `ptrtoint` + `icmp eq` + `zext` for pointer-shaped
    /// types (LESSONS: `checker-authority` P0 — codegen reads the operand type
    /// from the HIR, never re-infers the identity rule).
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
    /// Dispatch a method call through a `dyn Trait` fat pointer's
    /// vtable. Emitted in place of an `HirExprKind::Call` whenever
    /// the receiver typed as `Ty::TraitObject` (the checker's
    /// `TypeCheckOutput::dyn_trait_method_calls` side table). SIR
    /// lowers 1:1 to `SemTerminator::DynCall`.
    ///
    /// `slot` is the pre-computed vtable index
    /// (`3 + method_decl_order` for the originating trait — see
    /// `DynMethodCall::slot`). HIR/MIR never re-derive the slot.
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
        /// Caller-side method signature after the checker substituted
        /// trait type parameters and associated-type bindings from the
        /// receiver's `Ty::TraitObject` bound (e.g. `Self::Item -> int`).
        /// Mirrors [`hew_types::DynMethodCall::signature`]; SIR reads its
        /// receiver mode from it and derives the erased boundary from the
        /// argument types, so no later stage re-resolves the trait method.
        /// Receiver parameter is already filtered out.
        ///
        /// Boxed to keep the `HirExprKind` variant under the
        /// `clippy::large_enum_variant` threshold.
        signature: Box<hew_types::FnSig>,
    },
    /// Static trait dispatch: the method was resolved at type-check time from
    /// trait bounds on a generic type parameter. Unlike `CallDynMethod` (vtable
    /// dispatch), this resolves to a direct call after monomorphization — the
    /// concrete impl function is determined from the substituted receiver type.
    ///
    /// Produced from `MethodCallRewrite::StaticTraitDispatch`. HIR
    /// monomorphisation and SIR substitute the receiver type, select the impl
    /// through `(declaring_trait, receiver nominal, method)` identities, and
    /// enter the ordinary direct-call boundary. The impl is unknown until the
    /// receiver is substituted, so `ResolvedImplCall` cannot carry this call.
    CallTraitMethodStatic {
        /// The receiver value, or the type that is `Self` when the call has
        /// none (`T.make(n)`).
        receiver: StaticTraitSelf,
        /// The declaring trait's arguments at the call (`Low` under
        /// `F: From<Low>`), substituted with the enclosing instance; they
        /// select among a type's impls of a generic trait.
        trait_args: Vec<ResolvedTy>,
        /// Checker-selected static-trait method identity. The receiver
        /// substitution may choose an impl later, but no phase may recover the
        /// declaring method by leaf-name retry.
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
    /// Var-self method dispatch using the Slice-1 dual-return ABI.
    ///
    /// The lowered callee returns `(method_result, Self)`. MIR consumes the
    /// receiver binding, calls the selected method, stores tuple field 1 back
    /// into the original binding slot, marks the binding live again for the
    /// move-checker, and yields tuple field 0 as the expression value.
    ///
    /// Produced only for method signatures whose checker-owned signature has
    /// `requires_mutable_receiver`; ordinary methods continue through `Call`
    /// / `CallTraitMethodStatic`, and builtin resolved impl calls remain in the
    /// closed `ResolvedImplCall` arm.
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
    /// Builtin-generic trait dispatch resolved at type-check time via the
    /// structured impl registry (`hew_types::check::dispatch::ImplRegistry`).
    ///
    /// Produced by `lower_method_call` when the checker's
    /// `TypeCheckOutput::resolved_calls` side-table records a
    /// [`hew_types::ResolvedCall`] for the call site.
    ///
    /// Carries the resolver's verdict verbatim: the opaque
    /// [`hew_types::ImplId`] of the satisfying impl, the method name within
    /// that impl, the concrete `type_args` resolved at the call site (as
    /// [`hew_types::TyPattern`] — the resolver's data-only descriptor type),
    /// the lowered argument list, and the checker-recorded return type.
    ///
    /// **Substrate status**: the variant is wired through every exhaustive
    /// `HirExprKind` traversal (verify, dump, capture walks, machine-mono,
    /// MIR closure-env suspend walk, etc.) so dataflow is preserved. MIR
    /// `lower_value` lowers it to a `Terminator::Call { callee:
    /// target_symbol, args: [receiver, lowered_args...], ... }` against the
    /// kernel `hew_hashmap_*_layout` / `hew_hashset_*_layout` exports
    /// declared by the C0b catalog and seeded into `module_fn_names`.
    /// This is the production path for builtin generic dispatch of
    /// HashMap/HashSet/Vec.
    ///
    /// LESSONS: `checker-authority` (P0) — `impl_id` + `target_symbol`
    /// come straight from the resolver's verdict; HIR never re-derives them.
    ResolvedImplCall {
        receiver: Box<HirExpr>,
        /// Checker-selected structured target. `target_symbol` is retained as
        /// a derived linker label for the current MIR boundary only.
        target: hew_types::CallTarget,
        /// Opaque identity of the satisfying impl in the checker's
        /// `ImplRegistry`. Carried for downstream attribution (diagnostics,
        /// drop-plan keying when Stage E lands); not consumed by today's
        /// MIR lowering, which dispatches on `target_family` directly.
        impl_id: ImplId,
        /// Method name within `ImplDef::methods` (e.g. `"insert"`).
        method_name: String,
        /// Runtime symbol name from `MethodTarget.symbol_name` (e.g.
        /// `"hew_hashmap_insert_layout"`). Stashed verbatim from the
        /// resolver's verdict and used as the **linker-edge** identifier
        /// in `Terminator::Call`. Routing decisions (`HashMap` vs
        /// `HashSet` vs Vec, push vs other Vec method) read
        /// [`target_family`] instead — the string is no longer a
        /// dispatch authority. Resolves at link time to the
        /// `#[no_mangle] pub extern "C"` export in `hew-runtime`.
        target_symbol: String,
        /// Typed cross-layer dispatch identity, copied from
        /// `MethodTarget.family`. MIR `lower_resolved_impl_call` uses
        /// this to choose the right arity gate and the right runtime
        /// rewrite without re-parsing `target_symbol`. A future commit
        /// retires `target_symbol` from the variant entirely once
        /// codegen consumes the family directly.
        target_family: MethodTargetFamily,
        /// Concrete type-arguments resolved at the call site, in
        /// first-occurrence order of `TyPattern::Var`s in
        /// `ImplDef::self_pattern`. Mirrors
        /// [`hew_types::ResolvedCall::type_args`]. Consumed by codegen-side
        /// catalog-presence checks (every K/V class the resolver accepts
        /// must have a matching `BuiltinLinkage::LayoutDescriptorSymbol`
        /// row in `stdlib_catalog`).
        type_args: Vec<TyPattern>,
        /// Lowered call arguments (without the receiver). MIR prepends
        /// the receiver as arg[0] when constructing `Terminator::Call`.
        args: Vec<HirExpr>,
        /// Checker-recorded return type for the call site. Read from
        /// `TypeCheckOutput::expr_types` at lowering time; carried here so
        /// downstream consumers do not have to plumb `expr_types` separately.
        ret_ty: ResolvedTy,
    },
    /// `Generator<Y, R>.next() -> Option<Y>`.
    ///
    /// The checker records this as a structured rewrite so frontend lowering
    /// carries the borrowed generator handle and the yield element type; MIR
    /// lowers it to `Instr::GeneratorNext` and codegen drives the coro ramp
    /// (`hew_cont_resume` + `hew_cont_done`) and unboxes the published
    /// out-pointer value into `Option<yield_ty>` (done → `None`, else load +
    /// `Some` + free the payload). The receiver is borrowed; the handle is
    /// freed by `hew_gen_coro_destroy` on its own scope-exit drop.
    GeneratorNext {
        receiver: Box<HirExpr>,
        yield_ty: ResolvedTy,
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
    /// User-code `clone p` or `p.clone()` on a user-defined record type.
    ///
    /// `src` is the non-consuming (Read) receiver. MIR lowers this to a
    /// memcpy-then-call pattern: alloca a destination on the stack, memcpy `src`
    /// bitwise into `dst`, then call `clone_fn_sym` with `(src_ptr, dst_ptr)`.
    /// The thunk overwrites owned fields in `dst` with deep clones in-place.
    /// Return value `0` = success; non-zero traps.
    ///
    /// `record_name` is the canonical unqualified record name (matches the
    /// `__hew_record_clone_inplace_<record_name>` symbol emitted by codegen).
    ///
    /// The parent [`HirExpr::ty`] is the record type — the cloned value has the
    /// same type as the source.
    ///
    /// The sandbox emitter lowers the same method to `local.set` into a fresh
    /// temporary. The VM's `cloneValue` recursively clones record and enum
    /// payloads, preserving the independent-value contract without routing
    /// through this native MIR instruction.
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
    /// Tagged-union variant constructor — shared by machine states and user-defined
    /// enum unit variants.
    ///
    /// **Machine states**: produced by HIR lowering when an `Expr::Ident` or
    /// `Expr::StructInit` names a declared state of the enclosing machine — either
    /// a bare state reference like `Green` (unit state, no payload) or a struct-init
    /// form like `SynReceived { remote_port: remote_port }` (state with payload).
    ///
    /// **User-defined enum unit variants**: produced by HIR lowering when an
    /// `Expr::Ident` resolves to a unit variant of an enum type declared with
    /// `type Colour { enum Red; Green; Blue; }`. The same tagged-union substrate
    /// (`Place::MachineTag` / `EnumLayout`) handles both surface forms.
    ///
    /// Unlike a record `StructInit`, this is HIR-side-resolved: the checker did
    /// not assign a side-table type for this site (machine state names and user
    /// enum variant names are not in the checker's record or type scope). HIR
    /// derives the result type as `ResolvedTy::Named { name: machine_name, args: [] }`
    /// because a state/variant constructor IS the tagged-union value at that variant.
    /// This is intentional deviation from the `checker-authority` pattern and is
    /// documented here to make it findable.
    ///
    /// `machine_name`: the unqualified tagged-union type name. For machine states
    ///   this is the machine type (e.g. `"TrafficLight"`). For user enum variants
    ///   this is the enum type (e.g. `"Colour"`). The MIR consumer looks up the
    ///   layout in the shared `EnumLayout` registry by this name.
    /// `state_idx`: zero-based ordinal of this variant within the tagged union.
    ///   Declaration-order index of the variant.
    ///   For user enum variants: position within `HirTypeDecl.variants` (declaration
    ///   order across unit + tuple + struct shapes — same index the
    ///   ctor-registry pre-pass assigns).
    /// `payload`: `None` for unit states/variants; `Some(fields)` for states
    ///   and variants with payload. For tuple variants the field NAMES are
    ///   synthetic `"0"`, `"1"`, ... — MIR discards them and indexes by
    ///   position (see lane-plan D1).
    ///
    /// MIR consumers: build a tagged-union value with the given tag and store payload
    /// fields via `Place::MachineTag` / `Place::MachineVariant` primitives.
    MachineVariantCtor {
        machine_name: String,
        state_idx: usize,
        payload: Option<Vec<(String, HirExpr)>>,
    },
    /// `while cond { body }` / `@label: while cond { body }` — loops until
    /// `cond` evaluates to false.
    ///
    /// The expression type is always `Unit`; a while loop never produces
    /// a value.  MIR lowering emits a header block (condition test) and
    /// a body block with a back-edge to the header.
    While {
        /// Optional source label targeted by `break @label` / `continue @label`.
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
        /// Optional source label targeted by `break @label` / `continue @label`.
        label: Option<String>,
        /// The loop-variable binding.  Immutable, scoped to each
        /// iteration; MIR lowering overwrites the backing local on every
        /// iteration rather than allocating a new one each time.
        binding: HirBinding,
        /// The checked range value, evaluated once before the loop.
        range: Box<HirExpr>,
        /// Loop body.
        body: HirBlock,
        /// The collection place a `for x in place` walk lends elements with
        /// no clone from. The loop holds it, so its body cannot mutate or
        /// drain it.
        walks: Option<Box<HirExpr>>,
    },
    /// `match scrutinee { arm; arm; ... }` — tag-dispatch over an enum-typed
    /// scrutinee. Produced exclusively from `Expr::Match` when the type
    /// checker has resolved each accepted arm's pattern via the
    /// `pattern_resolutions` side table.
    ///
    /// **Scope (v0.5 monomorphic enum substrate)**: unit-variant patterns
    /// (`Colour::Red`), payload-bearing constructor patterns over monomorphic
    /// enums (`Shape::Line(x)`, `Shape::Box { w, h }`), and wildcard arms
    /// (`_`) are lowered here. Pattern guards, literal patterns,
    /// tuple-without-ctor patterns, and or-patterns are still rejected at HIR
    /// lowering with a structured `NotYetImplemented` diagnostic. Generic
    /// Generic enum payloads are instantiated by SIR for the exact scrutinee type.
    ///
    /// **Exhaustiveness**: enforced by the type checker at
    /// `hew-types/src/check/diagnostics.rs::check_exhaustiveness`. A
    /// non-exhaustive enum match is a hard error before HIR lowering
    /// produces this node. The MIR producer additionally emits a
    /// `Terminator::Trap { kind: ExhaustivenessFallthrough }` block at the
    /// chain's tail as a fail-closed runtime guard
    /// (LESSONS `match-fail-closed`).
    Match {
        /// The matched expression. Its `ty` is the resolved enum type.
        scrutinee: Box<HirExpr>,
        /// Arms in source order. Each arm's `variant_match` is `None` for
        /// a wildcard arm or `Some(VariantMatch)` for a unit-variant arm.
        arms: Vec<HirMatchArm>,
    },
    /// Early exit from the innermost loop or the enclosing loop with the given
    /// label. Like `Return`, a `Never`-typed leaf.
    Break {
        label: Option<String>,
    },
    /// `return [expr]` in expression position — a divergent (`Never`-typed)
    /// early exit from the enclosing function. Sibling of `Break`: a Never-typed
    /// leaf that MIR seals with `Terminator::Return` (running deferred cleanup
    /// first), then starts a fresh dead cursor block for any following code.
    ///
    /// `value` carries the operand of `return <value>`; `None` is a value-less
    /// `return` (unit return). The checker has already type-checked the operand
    /// against the function's declared return type and synthesized `Never`.
    Return {
        value: Option<Box<HirExpr>>,
        failure: bool,
    },
    /// `continue;` / `continue @label;` — skip to the next iteration of the
    /// innermost enclosing loop, or of the nearest enclosing loop carrying the
    /// requested label, transferring control to that loop's continue target (the
    /// condition/bounds-check header for `while`/`while_let`, the dedicated
    /// increment block for `for`-range, or the body block for a bare `loop`).
    ///
    /// The expression type is always `Never`. Labeled forms carry
    /// `label: Some(name)` to MIR; the type checker rejects unknown labels.
    Continue {
        label: Option<String>,
    },
    /// Bare `loop { body }` / `@label: loop { body }` — an unconditional loop
    /// with no header condition.
    ///
    /// The expression type is always `Unit`; an infinite loop only ends via a
    /// `break` inside its body. MIR lowering emits a body block with an
    /// unconditional back-edge to itself and an exit block that is the target
    /// of every enclosed `break`. The continue target is the body block.
    Loop {
        /// Optional source label targeted by `break @label` / `continue @label`.
        label: Option<String>,
        body: HirBlock,
    },
    Unsupported(String),
}

/// A compiled regex literal observed in a match arm.
///
/// Each distinct regex pattern has one compiled slot in the module.
#[derive(Debug, Clone, PartialEq)]
pub struct HirRegexLiteral {
    pub literal_id: u32,
    pub pattern: String,
}

/// The predicate of one `HirMatchArm`.
///
/// `Wildcard` replaces the `None` dual in the old two-field encoding.
/// `EnumVariant` carries the data that was previously split across
/// `variant_match: Option<VariantMatch>` and `variant_idx: Option<u32>`.
/// `Literal` is the scalar literal arm for top-level i64 / bool / char matches.
/// `RecordProject` / `TupleProject` are irrefutable aggregate destructures whose
/// bindings are materialised from the scrutinee at arm-body entry.
/// `Regex` is the regex-pattern arm added for string-scrutinee matches.
///
/// MIR lowering (slice 4) dispatches on this enum; codegen (slice 5) drives
/// the predicate to the runtime ABI. Paths that are not yet wired must
/// `todo!("MIR regex predicate — slice 4")` — never silently no-op.
#[derive(Debug, Clone, PartialEq)]
pub enum HirMatchArmPredicate {
    /// `_` wildcard — matches any scrutinee value. At most one per match
    /// expression; the checker enforces this.
    Wildcard,
    /// A plain lowercase-identifier binding arm (e.g. `x => ...`).
    ///
    /// Matches any scrutinee value (like `Wildcard`) and additionally
    /// binds the entire scrutinee value to `name` in the arm body scope.
    /// `ty` is the checker-resolved scrutinee type.
    ///
    /// MIR lowering emits a `Move` from the scrutinee local to a fresh
    /// binding local before running the arm body, then registers
    /// `binding_id → local` in `binding_locals` so guard/body
    /// `BindingRef`s resolve correctly.
    Binding {
        /// Stable binding id allocated during HIR lowering. Identical in
        /// role to an `HirMatchArmBinding::binding` id; MIR registers the
        /// local under this id so guard/body refs resolve correctly.
        binding_id: BindingId,
        /// Surface binding name as written in the pattern.
        name: String,
        /// Checker-resolved scrutinee type for the binding.
        ty: ResolvedTy,
    },
    /// A unit-variant constructor arm (e.g. `Colour::Red`).
    ///
    /// `variant_match` is the checker-resolved `(type_name, variant_name)`
    /// identity. `variant_idx` is the zero-based declaration-order index
    /// within `HirTypeDecl.unit_variants`; MIR emits the tag-comparison
    /// constant directly from this field.
    EnumVariant {
        variant_match: VariantMatch,
        variant_idx: u32,
    },
    /// A top-level scalar literal pattern arm (e.g. `0`, `true`, `'a'`).
    ///
    /// Integer literal arms are coerced to the scrutinee integer type. `ty` is
    /// the checker-resolved scrutinee/comparand type so MIR can allocate the
    /// constant local at the same integer width as the scrutinee before
    /// emitting `IntCmp Eq`.
    Literal { lit: HirLiteral, ty: ResolvedTy },
    /// A top-level integer or `char` range arm (`1..=5`, `'a'..='z'`,
    /// `0..10`), with both bounds at the scrutinee type `ty`.
    Range {
        start: HirLiteral,
        end: HirLiteral,
        inclusive: bool,
        ty: ResolvedTy,
    },
    /// A plain record match-arm project pattern (e.g. `Point { x, y }`).
    ///
    /// The resolved scrutinee type is carried so HIR verification can guard the
    /// checker/HIR boundary. MIR still uses the scrutinee expression type as the
    /// source of truth for layout lookup and field projection.
    RecordProject { ty: ResolvedTy },
    /// A tuple match-arm project pattern (e.g. `(a, b)`).
    TupleProject { arity: u32 },
    /// Index in the module's compiled regex table. The arm's bindings select
    /// named group indices and carry the checked capture types.
    Regex { literal_id: u32, pattern: String },
}

/// Literal predicate applied to an aggregate slot after its enclosing
/// constructor tag or record/tuple project shape matches.
///
/// HIR records these predicates so MIR can emit the actual field comparison
/// before materialising bindings or evaluating the arm body.
#[derive(Debug, Clone, PartialEq)]
pub struct HirPayloadPredicate {
    /// 0-based payload slot within the matched variant.
    pub field_idx: u32,
    /// The value the payload slot must equal, or the range it must fall in.
    pub test: HirLiteralTest,
    /// Checker-resolved payload type for diagnostics and future MIR lowering.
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

/// One arm of an `HirExprKind::Match` expression.
///
/// `predicate` encodes the arm's matching condition as an explicit enum,
/// replacing the old two-field `(variant_match, variant_idx)` encoding.
/// Wildcard arms (`_`) use `HirMatchArmPredicate::Wildcard`; unit-variant
/// constructor arms use `HirMatchArmPredicate::EnumVariant`; regex-literal
/// arms use `HirMatchArmPredicate::Regex`.
///
/// Payload-bearing constructor patterns carry their per-field bindings in
/// `bindings`. Literal payload subpatterns carry their per-field checks in
/// `payload_predicates`; nested constructor subpatterns carry their
/// recursive checks in `payload_variant_predicates`. Both vectors are empty
/// for plain constructor shapes. Arms with a `guard` expression fire only
/// when the pattern matches AND the guard evaluates to `true`; a `false`
/// guard falls through to the next arm exactly as if the pattern had not
/// matched.
///
/// `body` is the arm's right-hand-side expression. The arm's source span
/// is preserved for diagnostics.
#[derive(Debug, Clone, PartialEq)]
pub struct HirMatchArm {
    /// Lexical scope introduced for the arm's pattern bindings, guard, and
    /// body. `None` when the arm introduces no bindings and needs no synthetic
    /// scope.
    pub scope: Option<ScopeId>,
    /// The matching predicate for this arm.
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
    /// Optional guard expression (`Pattern if <guard> => ...`).
    ///
    /// When `Some`, the arm fires only if the pattern matches AND the guard
    /// evaluates to `true`. MIR lowering emits bindings (if any), evaluates
    /// the guard, and branches: true → body block, false → fallthrough to the
    /// next arm's check block.
    ///
    /// `None` for arms without a guard (the common case).
    pub guard: Option<HirExpr>,
    /// Arm body expression. Evaluates only when this arm's predicate wins.
    pub body: HirExpr,
    /// The selected arm takes the scrutinee's place: the match borrowed the
    /// place to test it, and this arm binds a payload by value. The checker
    /// decides it from the pattern's binding modes; lowering copies instead
    /// for an instantiation whose bound payloads have a copy.
    pub takes_scrutinee: bool,
    /// Source span of the arm (pattern through body).
    pub span: std::ops::Range<usize>,
}

/// One integer-range iterator adapter, retained in source order.
#[derive(Debug, Clone, PartialEq)]
pub enum HirRangeAdapter {
    Reverse,
    Step(Box<HirExpr>),
}

/// One named payload binding introduced by a constructor-pattern match arm.
///
/// MIR's `lower_match` walks these per arm and emits
/// `Move { dest: <binding_local>, src: Place::EnumVariant { local:
/// scrutinee, variant_idx, field_idx } }` at arm-body entry, registering the
/// `binding_id → local` pair in `binding_locals` so the arm body's identifier
/// reads resolve correctly.
#[derive(Debug, Clone, PartialEq)]
pub struct HirMatchArmBinding {
    /// Definition occurrence retained when a pattern binding escapes its arm.
    pub span: Span,
    /// Fresh binding id allocated for this slot. Same shape as a `let`
    /// binding's id — references in the arm body resolve to it via
    /// `lookup`/`BindingRef`.
    pub binding: BindingId,
    /// 0-based index of the payload slot within the variant's `field_tys`
    /// list. Matches the checker's `PayloadBinding.field_idx`.
    pub field_idx: u32,
    /// Surface binding name. Retained for diagnostics and HIR dumps; MIR
    /// does not look bindings up by name.
    pub name: String,
    /// Fully resolved type of the payload slot.
    pub ty: ResolvedTy,
}

/// One checker-resolved capture used to synthesize an ordinary lambda actor.
/// Strong captures become owning state fields; the recursive self capture is
/// weak so the actor does not retain itself.
#[derive(Debug, Clone, PartialEq)]
pub struct HirLambdaCapture {
    /// The captured binding's id in the enclosing scope.
    pub binding: BindingId,
    /// The captured binding's source name. Load-bearing for the
    /// self-binding case — a `Weak` capture's name matches the
    /// lambda's own let-binding name.
    pub name: String,
    /// The captured binding's type, taken from the reference that captured
    /// it. This is the state-field type of the synthesized actor the lambda
    /// lowers to, so the capture set is a complete state declaration.
    pub ty: ResolvedTy,
    /// Capture-strength discriminator.
    pub kind: HirCaptureKind,
}

/// One captured binding inside a general closure environment.
#[derive(Debug, Clone, PartialEq)]
pub struct HirClosureCapture {
    /// The captured binding's id in the enclosing HIR scope.
    pub binding: BindingId,
    /// Surface name used at the capture site.
    pub name: String,
    /// Fully-resolved field type stored in the generated environment record.
    pub ty: ResolvedTy,
    /// Checker-selected acquisition at environment construction.
    pub acquisition: hew_types::ClosureCaptureAcquisition,
    /// Permission to mutate this private environment field.
    pub access: hew_types::ClosureCaptureAccess,
    /// Invocation-time consumption of ownership from this field.
    pub consumption: hew_types::ClosureCaptureConsumption,
    /// Whether the captured type satisfies the checker-owned Send contract.
    pub is_send: bool,
    /// Whether the captured type satisfies the checker-owned `Sync` contract.
    /// Preserved from `ClosureCaptureFact::is_sync`.
    pub is_sync: bool,
}

/// A binding captured by an ordinary generator. A `gen fn` captures its
/// parameters; a `gen { ... }` captures enclosing bindings. Carries the
/// checker-owned acquisition, access, and consumption decisions directly to
/// SIR.
#[derive(Debug, Clone, PartialEq)]
pub struct HirGenCapture {
    /// The captured binding's id in the enclosing HIR scope.
    pub binding: BindingId,
    /// Surface name used at the capture site (diagnostics + dump).
    pub name: String,
    /// Checked capture type used by SIR's ownership and environment contract.
    pub ty: ResolvedTy,
    /// Checker-selected acquisition at environment construction.
    pub acquisition: hew_types::ClosureCaptureAcquisition,
    /// Permission to mutate this private environment field.
    pub access: hew_types::ClosureCaptureAccess,
    /// Invocation-time consumption of ownership from this field.
    pub consumption: hew_types::ClosureCaptureConsumption,
    /// Whether the captured type satisfies the checker-owned Send contract.
    pub is_send: bool,
    /// Whether the captured type satisfies the checker-owned `Sync` contract.
    pub is_sync: bool,
}

/// Capture-strength selector for an `HirLambdaCapture`. Mirrors
/// the MIR-layer `CaptureKind` shape — kept HIR-local so the HIR
/// crate doesn't depend on `hew-mir`.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum HirCaptureKind {
    /// Strong capture: bumps the captured value's refcount. Default
    /// for every non-self capture.
    Strong,
    /// Weak capture: does NOT bump the captured value's refcount.
    /// Reserved for the lambda's own let-binding name (the
    /// forward-bind recursive case, §5.9 ratification 2).
    Weak,
}

/// Lowered `select{}` expression. See `HirSelectArmKind` for the four
/// sealed arm forms.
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

/// One arm of a sealed `select{}` expression. `binding_name` is `None`
/// for `AfterTimer` arms (timer arms produce no value) and `Some` for
/// the three value-bearing forms. The `body` runs only when this arm
/// wins.
///
/// `binding_id` is the [`BindingId`] HIR allocated for `binding_name`
/// when it pushed the arm-body's scope (see slice 1 — `lower_select` at
/// `lower.rs:3262`). MIR's `Terminator::Select` producer reads this id
/// to register `binding_locals[id] = <reply_dest>` before lowering the
/// arm body so the body's `BindingRef` to `binding_name` resolves to
/// the per-arm reply slot. `None` whenever `binding_name` is `None`
/// (e.g. `AfterTimer` arms; arms without an `<name> from` pattern).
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

/// The sealed arm forms recognised by HIR lowering. The variants
/// are intentionally minimal — they carry the discriminator plus the
/// expression slots a future MIR / codegen pass needs to know about.
/// The full runtime contracts for each form are documented at the
/// codegen fail-closed match arms (semantic-invariant TODO markers).
#[derive(Debug, Clone, PartialEq)]
pub enum HirSelectArmKind {
    /// `pat from <stream>.recv() => body`. The arm waits for a queued item
    /// on a pipe `Stream<T>`; the binding receives `Option<T>` (`None`
    /// once every sink finished). The element type is carried by the
    /// checker-resolved `Stream<T>` type; the winner edge materialises it
    /// through the element-layout witness.
    StreamNext { stream: Box<HirExpr> },
    /// `pat from <actor-expr>.<method>(<args>) => body`. The arm
    /// dispatches an ask to `actor.method(args)` and waits for the
    /// reply; the binding receives its complete checked `Result`.
    Call {
        /// The normalized checked call preserves exact protocol identity,
        /// argument order, admission policy, deadline and complete result.
        call: Box<HirExpr>,
    },
    /// `pat from <task-expr> => body`. The arm waits for `task`
    /// to complete; the binding receives `T`.
    /// Cancellation and trap outcomes propagate through the `select`
    /// site per HEW-SPEC-2026 §4.11.1.
    TaskAwait { task: Box<HirExpr> },
    /// `after <duration-expr> => body`. The arm fires when the
    /// deadline elapses; the body runs with no binding.
    AfterTimer { duration: Box<HirExpr> },
}

#[derive(Debug, Clone, PartialEq)]
pub enum HirLiteral {
    /// Exact mathematical value of an integer literal in the `i128` carrier
    /// (D421). The concrete Hew type is the expression's `ResolvedTy`; the
    /// checker has already admitted the value against it.
    Integer(i128),
    Float(f64),
    String(String),
    Bool(bool),
    Char(char),
    Duration(i64),
    Unit,
    /// A `bytes` literal — `bytes[0x41, 0x42]` or `b"AB"`.
    ///
    /// Produced by `Expr::ByteArrayLiteral` and `Expr::ByteStringLiteral`
    /// in HIR lowering. The byte sequence is already validated and decoded
    /// by the parser (range 0..=255 for array elements; UTF-8 decode for
    /// byte strings). MIR lowering emits `Instr::BytesLit`.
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
                                    },
                                    Some(spine),
                                ),
                                span: 0..1,
                            }],
                            tail: None,
                            ty: ResolvedTy::I64,
                            span: 0..1,
                        }),
                        _ => HirExprKind::Block(super::HirBlock {
                            node: HirNodeId(1),
                            scope: crate::ids::ScopeId(1),
                            statements: Vec::new(),
                            tail: Some(Box::new(spine)),
                            ty: ResolvedTy::I64,
                            span: 0..1,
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
