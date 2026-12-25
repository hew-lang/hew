//! AST-to-HIR lowering: `LowerCtx` and the program entry points.

#![allow(
    clippy::wildcard_imports,
    reason = "the LowerCtx impl spans these submodules, which share one namespace"
)]

use std::{
    borrow::Cow,
    collections::{HashMap, HashSet},
    sync::Arc,
};

use hew_parser::ast::{
    condition_exprs, ActorDecl, ArrayElement, AttributeArg, BinaryOp, Block, CallArg,
    CompoundAssignOp, ConditionItem, ConstDecl, Expr, FnDecl, Item, LambdaParam, Literal,
    MachineDecl, Param, Pattern, Program, ReceiveFnDecl, RecordDecl, RecordKind, RestartPolicy,
    SelectArm, Span, Spanned, Stmt, StringPart, SupervisorDecl, SupervisorStrategy, TimeoutClause,
    TraitItem, TraitMethod, TypeBodyItem, TypeDecl, TypeDeclKind, TypeExpr, UnaryOp,
};
use hew_types::builtin_enums::BuiltinMonomorphicEnumVariant;
use hew_types::check::scope::Resolution;
use hew_types::env::TypeBindingId;
use hew_types::BuiltinType;
use hew_types::{
    ActorMethodKind, ActorStateGuard, AssignTargetKind, CallTarget, ChildSlot, ClosureCaptureFact,
    ClosureEscapeFact, Codec, ExecutionContextReader, MethodCallReceiverKind, MethodCallRewrite,
    PatternKind, RcIntrinsicOp, ResolvedTraitBound, ResolvedTy, SpanKey, Ty, TypeCheckOutput,
    UserComparisonDispatch,
};

use crate::builtin_type_classes::seed_builtin_type_classes;
use crate::diagnostic::{HirDiagnostic, HirDiagnosticKind, HirDiagnosticSeverity};
use crate::ids::{BindingId, IdGen, ItemId, ResolvedRef, ScopeId, SiteId};
use crate::node::{
    ExternProvenance, HirActorDecl, HirActorInit, HirActorMethod, HirActorReceiveFn,
    HirActorStateGuard, HirBinding, HirBlock, HirCaptureKind, HirClosureCapture,
    HirDestructureField, HirDestructureSelector, HirExpr, HirExprKind, HirField, HirFn,
    HirGenCapture, HirItem, HirLambdaCapture, HirLifecycleHook, HirLifecycleHookKind, HirLiteral,
    HirLiteralTest, HirMatchArm, HirMatchArmBinding, HirMatchArmPredicate, HirModule,
    HirPayloadPredicate, HirPayloadVariantPredicate, HirRangeAdapter, HirRecordDecl,
    HirRegexLiteral, HirRestartPolicy, HirSelect, HirSelectArm, HirSelectArmKind, HirStmt,
    HirStmtKind, HirSupervisorChild, HirSupervisorDecl, HirSupervisorStrategy, HirTypeDecl,
    HirTypeDeclKind, HirVarSelfMethodTarget, HirVariant, HirVariantKind,
};
use crate::stdlib_catalog::{self, BuiltinEntry};
use crate::{IntentKind, ResourceMarker};
use hew_types::substitute_type_params;

mod actors;
mod binary_chain;
mod builders;
mod call_shape_gates;
mod call_type_args;
mod calls;
mod closures;
mod collections;
mod consts;
mod ctx;
mod dispatch;
mod divergence;
mod expr;
mod fork;
mod gates;
mod identifiers;
mod impl_plan;
mod imports;
mod items;
mod iteration;
mod literals;
mod methods;
mod patterns;
mod private_refs;
mod program;
mod recovery;
mod registry;
mod resource_lifecycles;
mod runtime_calls;
mod scope;
mod select;
mod spawn;
mod stmt;
mod substitution;
mod types;
mod var_self;
mod vec_index_gates;
mod wire;

use self::binary_chain::BinaryOperand;
use self::call_shape_gates::*;
use self::calls::*;
use self::gates::*;
use self::impl_plan::*;
use self::imports::*;
use self::patterns::*;
use self::private_refs::*;
use self::resource_lifecycles::*;
use self::vec_index_gates::*;

#[cfg(any(test, feature = "internal-test-hooks"))]
pub use self::call_shape_gates::run_call_shape_gates_for_test;
pub use self::program::lower_program;
pub use self::substitution::substitute_ty;

/// The part of the CLI's target spec that HIR target gates need.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum TargetArch {
    Aarch64,
    X86_64,
    Wasm32,
    /// Any other target (e.g. riscv64, powerpc64). Used for target gates
    /// that reject coroutine-dependent constructs on non-x86_64/aarch64.
    Other,
}

/// The type of an `if`/`else`, as the checker's `unify_branches` computes it:
/// a diverging branch does not decide it, so
/// `let x = if c { v } else { return … }` has `v`'s type.
fn if_branch_result_ty(then_ty: &ResolvedTy, else_ty: Option<&ResolvedTy>) -> ResolvedTy {
    match else_ty {
        None => ResolvedTy::Unit,
        Some(else_ty) => {
            if matches!(else_ty, ResolvedTy::Never) {
                then_ty.clone()
            } else {
                else_ty.clone()
            }
        }
    }
}

/// The source extent a block's lexical scope covers: from its first statement
/// to the end of its tail expression.
fn block_extent(block: &Block) -> std::ops::Range<usize> {
    items_extent(&block.stmts, block.trailing_expr.as_deref())
}

/// The extent of a run of statements and the tail expression after it.
fn items_extent(stmts: &[Spanned<Stmt>], tail: Option<&Spanned<Expr>>) -> std::ops::Range<usize> {
    let start = stmts
        .first()
        .map(|(_, span)| span.start)
        .or_else(|| tail.map(|expr| expr.1.start));
    let end = tail
        .map(|expr| expr.1.end)
        .or_else(|| stmts.last().map(|(_, span)| span.end));
    match (start, end) {
        (Some(start), Some(end)) if end > start => start..end,
        _ => 0..0,
    }
}

/// Whether a tail-less block diverges. Only the last statement is inspected:
/// an earlier diverging statement makes the rest unreachable, which the
/// checker has already warned about.
fn block_diverges(statements: &[HirStmt]) -> bool {
    let Some(last) = statements.last() else {
        return false;
    };
    match &last.kind {
        HirStmtKind::Return { .. } => true,
        HirStmtKind::Expr(expr) | HirStmtKind::Let(_, Some(expr)) => {
            matches!(expr.ty, ResolvedTy::Never)
        }
        _ => false,
    }
}

fn literal_to_hir(lit: &Literal) -> (HirLiteral, ResolvedTy) {
    match lit {
        Literal::Integer { value, .. } => (HirLiteral::Integer(*value), ResolvedTy::I64),
        Literal::Float(value) => (HirLiteral::Float(*value), ResolvedTy::F64),
        Literal::String(value) => (HirLiteral::String(value.clone()), ResolvedTy::String),
        Literal::Bool(value) => (HirLiteral::Bool(*value), ResolvedTy::Bool),
        Literal::Char(value) => (HirLiteral::Char(*value), ResolvedTy::Char),
        Literal::Duration(value) => (HirLiteral::Duration(*value), ResolvedTy::Duration),
    }
}

fn literal_match_supported(lit: &HirLiteral, ty: &ResolvedTy) -> bool {
    match (lit, ty) {
        (HirLiteral::Integer(_), ty) => ty.is_integer_literal_match_scrutinee(),
        (HirLiteral::Float(_), ResolvedTy::F32 | ResolvedTy::F64)
        | (HirLiteral::Bool(_), ResolvedTy::Bool)
        | (HirLiteral::Char(_), ResolvedTy::Char)
        | (HirLiteral::String(_), ResolvedTy::String)
        | (HirLiteral::Duration(_), ResolvedTy::Duration)
        | (HirLiteral::Unit, ResolvedTy::Unit) => true,
        _ => false,
    }
}

impl TargetArch {
    /// Returns the target architecture of the host running the compiler.
    /// Used for tests that don't need to test cross-compilation behaviour.
    #[must_use]
    pub fn host() -> Self {
        #[cfg(target_arch = "x86_64")]
        return TargetArch::X86_64;
        #[cfg(target_arch = "aarch64")]
        return TargetArch::Aarch64;
        #[cfg(target_arch = "wasm32")]
        return TargetArch::Wasm32;
        #[cfg(not(any(
            target_arch = "x86_64",
            target_arch = "aarch64",
            target_arch = "wasm32"
        )))]
        return TargetArch::Other;
    }
}

type ScopeBinding = (BindingId, ResolvedTy, std::ops::Range<usize>);
/// An enclosing binding a capture can name, and whether it was declared `var`.
type OuterClosureBinding = (String, bool);

#[derive(Clone, Copy)]
pub(crate) struct BuiltinEnumSpec {
    /// Canonical builtin type path used for constructor metadata.
    pub(crate) canonical_type_name: &'static str,
    pub(crate) type_params: &'static [&'static str],
    variants: BuiltinEnumVariants,
}

#[derive(Clone, Copy)]
enum BuiltinEnumVariants {
    Generic(&'static [hew_types::builtin_type::BuiltinEnumVariant]),
    Monomorphic(&'static [BuiltinMonomorphicEnumVariant]),
}

struct BuiltinEnumVariantNames {
    variants: BuiltinEnumVariants,
    index: usize,
}

impl Iterator for BuiltinEnumVariantNames {
    type Item = &'static str;

    fn next(&mut self) -> Option<Self::Item> {
        let name = match self.variants {
            BuiltinEnumVariants::Generic(variants) => {
                variants.get(self.index).map(|variant| variant.name)
            }
            BuiltinEnumVariants::Monomorphic(variants) => {
                variants.get(self.index).map(|variant| variant.name)
            }
        };
        self.index += usize::from(name.is_some());
        name
    }

    fn size_hint(&self) -> (usize, Option<usize>) {
        let remaining = match self.variants {
            BuiltinEnumVariants::Generic(variants) => variants.len(),
            BuiltinEnumVariants::Monomorphic(variants) => variants.len(),
        }
        .saturating_sub(self.index);
        (remaining, Some(remaining))
    }
}

impl ExactSizeIterator for BuiltinEnumVariantNames {}

impl BuiltinEnumSpec {
    pub(crate) fn parameter_heads(&self) -> Vec<hew_types::ParamHead> {
        if self.type_params.is_empty() {
            return Vec::new();
        }
        let builtin = hew_types::lookup_builtin_type(self.canonical_type_name)
            .expect("generic builtin enum has a typed family");
        self.type_params
            .iter()
            .enumerate()
            .map(|(index, name)| hew_types::DefTable::builtin_parameter(builtin, index, name))
            .collect()
    }

    fn variant_names(&self) -> BuiltinEnumVariantNames {
        BuiltinEnumVariantNames {
            variants: self.variants,
            index: 0,
        }
    }

    fn variant_payload(&self, index: usize) -> Vec<&'static str> {
        match self.variants {
            BuiltinEnumVariants::Generic(variants) => variants[index]
                .payload_type_args
                .iter()
                .map(|parameter| self.type_params[*parameter])
                .collect(),
            BuiltinEnumVariants::Monomorphic(_) => Vec::new(),
        }
    }
}

/// The one receive handler every synthesized lambda actor declares.
const LAMBDA_ACTOR_HANDLER: &str = "call";

const MONOMORPHIC_BUILTIN_ENUMS: &[hew_types::builtin_enums::BuiltinMonomorphicEnum] =
    hew_types::builtin_enums::monomorphic_builtin_enums();
const BUILTIN_ENUM_SPEC_COUNT: usize = 2 + MONOMORPHIC_BUILTIN_ENUMS.len();
const EMPTY_BUILTIN_ENUM_SPEC: BuiltinEnumSpec = BuiltinEnumSpec {
    canonical_type_name: "",
    type_params: &[],
    variants: BuiltinEnumVariants::Generic(&[]),
};
/// HIR registration order is observable for duplicate bare variant names:
/// later specs replace earlier entries in `machine_ctor_registry`.
const MONOMORPHIC_BUILTIN_ENUM_HIR_ORDER: &[&str] = &[
    "std.builtins.LookupError",
    "std.builtins.PublishError",
    "std.builtins.SendError",
    "std.builtins.NodeError",
    "std.builtins.LinkError",
    "std.failure.CrashAction",
    "std.failure.CrashKind",
];

const fn const_str_eq(left: &str, right: &str) -> bool {
    let left = left.as_bytes();
    let right = right.as_bytes();
    if left.len() != right.len() {
        return false;
    }
    let mut index = 0;
    while index < left.len() {
        if left[index] != right[index] {
            return false;
        }
        index += 1;
    }
    true
}

const fn monomorphic_builtin_enum(
    canonical_type_name: &str,
) -> hew_types::builtin_enums::BuiltinMonomorphicEnum {
    let mut index = 0;
    while index < MONOMORPHIC_BUILTIN_ENUMS.len() {
        let candidate = MONOMORPHIC_BUILTIN_ENUMS[index];
        if const_str_eq(candidate.canonical_name, canonical_type_name) {
            return candidate;
        }
        index += 1;
    }
    panic!("HIR builtin enum is missing from the hew-types catalog");
}

const fn hir_order_entry_count(type_name: &str) -> usize {
    let mut count = 0;
    let mut index = 0;
    while index < MONOMORPHIC_BUILTIN_ENUM_HIR_ORDER.len() {
        if const_str_eq(MONOMORPHIC_BUILTIN_ENUM_HIR_ORDER[index], type_name) {
            count += 1;
        }
        index += 1;
    }
    count
}

const fn derive_builtin_enum_specs() -> [BuiltinEnumSpec; BUILTIN_ENUM_SPEC_COUNT] {
    assert!(
        MONOMORPHIC_BUILTIN_ENUMS.len() == MONOMORPHIC_BUILTIN_ENUM_HIR_ORDER.len(),
        "monomorphic builtin enum catalog and HIR order differ in length"
    );
    let mut catalog_index = 0;
    while catalog_index < MONOMORPHIC_BUILTIN_ENUMS.len() {
        assert!(
            hir_order_entry_count(MONOMORPHIC_BUILTIN_ENUMS[catalog_index].canonical_name) == 1,
            "monomorphic builtin enum must have exactly one HIR order entry"
        );
        catalog_index += 1;
    }

    let mut specs = [EMPTY_BUILTIN_ENUM_SPEC; BUILTIN_ENUM_SPEC_COUNT];
    specs[0] = BuiltinEnumSpec {
        canonical_type_name: "Option",

        type_params: BuiltinType::Option.generic_enum().unwrap().type_params,
        variants: BuiltinEnumVariants::Generic(
            BuiltinType::Option.generic_enum().unwrap().variants,
        ),
    };
    specs[1] = BuiltinEnumSpec {
        canonical_type_name: "Result",

        type_params: BuiltinType::Result.generic_enum().unwrap().type_params,
        variants: BuiltinEnumVariants::Generic(
            BuiltinType::Result.generic_enum().unwrap().variants,
        ),
    };

    let mut index = 0;
    while index < MONOMORPHIC_BUILTIN_ENUM_HIR_ORDER.len() {
        let canonical_type_name = MONOMORPHIC_BUILTIN_ENUM_HIR_ORDER[index];
        let catalog_entry = monomorphic_builtin_enum(canonical_type_name);
        specs[index + 2] = BuiltinEnumSpec {
            canonical_type_name: catalog_entry.canonical_name,
            type_params: &[],
            variants: BuiltinEnumVariants::Monomorphic(catalog_entry.variants),
        };
        index += 1;
    }
    specs
}

const BUILTIN_ENUM_SPEC_ARRAY: [BuiltinEnumSpec; BUILTIN_ENUM_SPEC_COUNT] =
    derive_builtin_enum_specs();
pub(crate) const BUILTIN_ENUM_SPECS: &[BuiltinEnumSpec] = &BUILTIN_ENUM_SPEC_ARRAY;

fn builtin_enum_variant_names() -> impl Iterator<Item = &'static str> {
    BUILTIN_ENUM_SPECS
        .iter()
        .flat_map(BuiltinEnumSpec::variant_names)
}

pub(crate) fn builtin_enum_hir_variants(spec: &BuiltinEnumSpec) -> Vec<HirVariant> {
    if let BuiltinEnumVariants::Monomorphic(variants) = spec.variants {
        return variants
            .iter()
            .map(|variant| HirVariant {
                name: variant.name.to_string(),
                kind: if variant.payload.is_empty() {
                    HirVariantKind::Unit
                } else {
                    HirVariantKind::Tuple(
                        variant
                            .payload
                            .iter()
                            .map(|field| field.resolved_ty())
                            .collect(),
                    )
                },
            })
            .collect();
    }
    spec.variant_names()
        .enumerate()
        .map(|(index, name)| {
            let payload_params = spec.variant_payload(index);
            let kind = if payload_params.is_empty() {
                HirVariantKind::Unit
            } else {
                HirVariantKind::Tuple(
                    payload_params
                        .iter()
                        .map(|param| ResolvedTy::Named {
                            head: hew_types::TypeHead::Param(
                                spec.parameter_heads()[spec
                                    .type_params
                                    .iter()
                                    .position(|name| name == param)
                                    .expect("variant payload names a declared builtin parameter")],
                            ),
                            args: Vec::new(),
                            is_opaque: false,
                        })
                        .collect(),
                )
            };
            HirVariant {
                name: name.to_string(),
                kind,
            }
        })
        .collect()
}

#[derive(Debug, Clone, Default)]
pub struct ResolutionCtx;

/// Output of [`lower_program`]. Use [`LowerOutput::into_result`] so fatal
/// diagnostics cannot be skipped.
#[derive(Debug, Clone, PartialEq)]
pub struct LowerOutput {
    pub module: HirModule,
    pub diagnostics: Vec<HirDiagnostic>,
}

impl LowerOutput {
    /// The module, unless a diagnostic is [`HirDiagnosticSeverity::Fatal`].
    ///
    /// # Errors
    ///
    /// Returns `Err(diagnostics)` when the output contains at least one
    /// [`HirDiagnosticSeverity::Fatal`] diagnostic.
    pub fn into_result(self) -> Result<HirModule, Vec<HirDiagnostic>> {
        let has_fatal = self
            .diagnostics
            .iter()
            .any(|d| d.kind.severity() == HirDiagnosticSeverity::Fatal);
        if has_fatal {
            Err(self.diagnostics)
        } else {
            Ok(self.module)
        }
    }
}

/// Pre-collected signature of a top-level function item.
#[derive(Debug, Clone)]
struct FnEntry {
    id: ItemId,
    return_ty: ResolvedTy,
    params: Vec<hew_types::CallableParameter<ResolvedTy>>,
    type_params: Vec<hew_types::ParamHead>,
}

/// A top-level `const`, registered in the first pass so references resolve
/// regardless of source order. Initializers are folded on demand.
#[derive(Debug, Clone)]
struct ConstEntry {
    id: ItemId,
    ty: ResolvedTy,
}
#[derive(Debug)]
struct RecordEntry {
    id: ItemId,
    /// Source-declared generic type-parameter names, in order. Empty for
    /// monomorphic record/type declarations.
    type_params: Vec<hew_types::ParamHead>,
    /// Field shape as written in source — types still mention the
    /// declaration's type params verbatim (no substitution yet). The
    /// marker-admission step inspects these source fields.
    fields: Vec<(String, ResolvedTy)>,
}

/// Imported-module context for `lower_impl_block`: declarations whose bodies
/// cannot be lowered, and the planned symbol owner (with any type-argument
/// suffix).
struct ImportedImplLowering<'a> {
    skip_methods: &'a HashSet<hew_types::DefId>,
    symbol_self_name: Option<&'a str>,
}

/// The body symbol each impl declaration will emit, planned before lowering
/// so root bodies can call imported impls emitted later.
#[derive(Debug, Default)]
struct ImplBodyPlan {
    symbols: HashMap<hew_types::DefId, String>,
    /// Declarations whose executable bodies are supplied by the compiler,
    /// rather than selected from source/import traversal.
    compiler_selected: HashSet<hew_types::DefId>,
    symbol_self_names: HashMap<*const hew_parser::ast::ImplDecl, String>,
}

/// Convenience helper that defaults to the host's target architecture.
/// Used primarily in tests that don't care about cross-compilation.
#[must_use]
pub fn lower_program_host_target(
    program: &Program,
    type_check_output: &TypeCheckOutput,
    ctx: &ResolutionCtx,
) -> LowerOutput {
    lower_program(program, type_check_output, ctx, TargetArch::host())
}

/// Linker-safe internal symbol for an authored `main` that is not the selected
/// process entry. A single `$` delimiter cannot be written in Hew source and is
/// distinct from the `$$` generic-instantiation separator.
fn authored_main_callable_symbol(
    defs: &hew_types::DefTable,
    declaration: hew_types::DefId,
) -> String {
    format!(
        "__hew_callable${}",
        crate::symbol::declaration_symbol(defs, declaration)
    )
}

/// The compatibility alias (`Toggle::On`) for a tagged-union constructor.
/// It never selects an owner by itself; the use site's checked type and the
/// uniqueness count decide whether it applies.
fn tagged_union_surface_ctor_key(owner: &str, variant: &str) -> String {
    format!("{owner}::{variant}")
}

/// The user-facing companion type for a machine's events.
fn machine_event_surface_type(machine: &str) -> String {
    format!("{machine}.Event")
}

/// The binders of the trait default being materialized, bound for its impl.
/// Empty outside a trait default.
#[derive(Debug, Default)]
struct DefaultBindings {
    parameters: Vec<hew_types::ParamHead>,
    resolved: Vec<ResolvedTy>,
    checker: HashMap<hew_types::ParamHead, Ty>,
    /// Binders this impl leaves unsettled, which the body must not use.
    unsettled: Vec<hew_types::ParamHead>,
    /// The first unsettled binder the body used.
    used_unsettled: std::cell::Cell<Option<hew_types::ParamHead>>,
}

/// Lazy adapter over the checker's immutable [`hew_types::TypeFactContext`].
///
/// Programs without `Display` dispatch read [`Self::context`] directly without
/// cloning `TypeFactContext` into a [`hew_types::TypeFactService`].
#[derive(Debug)]
struct LazyDisplayFacts<'checked> {
    context: &'checked hew_types::TypeFactContext,
    service: std::cell::OnceCell<hew_types::TypeFactService>,
}

impl<'checked> LazyDisplayFacts<'checked> {
    fn new(context: &'checked hew_types::TypeFactContext) -> Self {
        Self {
            context,
            service: std::cell::OnceCell::new(),
        }
    }

    fn context(&self) -> &'checked hew_types::TypeFactContext {
        self.context
    }

    fn service(&self) -> &hew_types::TypeFactService {
        self.service.get_or_init(|| {
            hew_types::TypeFactService::new(self.context.clone(), std::collections::BTreeMap::new())
        })
    }

    fn has_explicit_display_impl(&self, source: &ResolvedTy) -> bool {
        self.service().has_explicit_display_impl(source)
    }

    fn builtin_display_plan(
        &self,
        source: &ResolvedTy,
    ) -> Option<hew_types::type_facts::BuiltinDisplayPlan> {
        self.service().builtin_display_plan(source)
    }

    fn display_method_for_checked_type(
        &self,
        value: &ResolvedTy,
        source: &ResolvedTy,
    ) -> Result<Option<(hew_types::DefId, Vec<ResolvedTy>)>, hew_types::value_class::ClassError>
    {
        self.service()
            .display_method_for_checked_type(value, source)
    }
}

#[derive(Debug)]
struct LowerCtx<'checked> {
    /// Authored origins for machine/desugaring-generated spans, if any.
    source_origins: Option<&'checked hew_types::check::SourceSpanOrigins>,
    default_bindings: DefaultBindings,
    compile_time_values: &'checked HashMap<SpanKey, hew_types::compile_time::ConstantValue>,
    typed_constants: &'checked HashMap<hew_types::DefId, hew_types::compile_time::TypedConstant>,
    metadata_snapshot: Option<BindingId>,
    metadata_keys: &'checked HashMap<hew_types::DefId, hew_types::actor_delivery::MetaKey>,
    ids: IdGen,
    checked_sites: HashMap<SiteId, SpanKey>,
    /// Binding metadata for capture analysis; keyed by the HIR binding id.
    binding_scopes: Vec<HashMap<BindingId, OuterClosureBinding>>,
    /// Checker-owned source binding identities in the current lexical scopes.
    checked_scopes: Vec<HashMap<TypeBindingId, ScopeBinding>>,
    /// Stable actor field identities mapped to this handler's physical state seats.
    checked_field_scopes: Vec<HashMap<(hew_types::NominalId, u32), ScopeBinding>>,
    checked_actor_fields: &'checked HashMap<TypeBindingId, (hew_types::NominalId, u32)>,
    /// Exact source-site resolutions; synthetic expressions have no row.
    resolutions: &'checked HashMap<SpanKey, Resolution>,
    current_actor_nominal: Option<hew_types::NominalId>,
    /// Maps a source callable's emitted symbol → pre-allocated `ItemId` +
    /// return type + param types. Compiler callables are catalogue rows.
    fn_registry: HashMap<String, FnEntry>,
    /// Exact source declaration → linker spelling and registered signature.
    /// Extern declarations can share a linker spelling across modules; ordinary
    /// function entries retain an `ItemId` seal against registry overwrites.
    source_fn_entries: HashMap<hew_types::DefId, (String, FnEntry)>,
    /// Item-keyed linker-symbol substitutions for source callables whose
    /// surface spelling is reserved by a generated process adapter.
    fn_symbol_overrides: HashMap<ItemId, String>,
    /// Same-module actor identity rewrites active while lowering imported
    /// module bodies. Keys are source-visible bare actor names; values are the
    /// fully-qualified actor-layout identities used by MIR.
    imported_actor_rewrites: Option<HashMap<String, String>>,
    /// The current imported module's consts by bare name; `const_registry`
    /// keys them qualified.
    imported_module_consts: Option<HashMap<String, ConstEntry>>,
    type_classes: crate::value_class::TypeClassTable,
    /// Checker-derived closeable-opaque candidates awaiting resolved HIR
    /// close-body admission.
    opaque_resource_candidates: &'checked hew_types::OpaqueResourceCandidateGraph,
    /// Checker-validated `#[resource]` close authority (`NominalId -> DefId`).
    resource_close: &'checked HashMap<hew_types::NominalId, hew_types::DefId>,
    /// Checker-validated `#[linear]` abandonment authority (`NominalId -> DefId`).
    linear_abandon: &'checked HashMap<hew_types::NominalId, hew_types::DefId>,
    diagnostics: Vec<HirDiagnostic>,
    /// Checker-owned function and method signatures used for iterator dispatch
    /// and concrete call instantiation.
    fn_sigs: &'checked HashMap<hew_types::DefId, hew_types::FnSig>,
    /// Checker-selected targets for ordinary calls, keyed by the call span.
    /// Missing facts lower as an explicit unsupported target; HIR never
    /// guesses from the callee spelling.
    direct_call_targets: &'checked HashMap<SpanKey, CallTarget>,
    imported_impl_body_facts:
        &'checked HashMap<hew_types::DefId, hew_types::check::ImportedImplBodyFact>,
    /// Checker declarations whose legacy physical method spelling collides.
    impl_method_symbol_collisions: HashSet<hew_types::DefId>,
    consuming_methods: &'checked HashSet<hew_types::DefId>,
    /// The symbol each emitted impl body actually got.
    impl_method_body_symbols: HashMap<hew_types::DefId, String>,
    /// Exact pre-lowering proof for impl bodies scheduled to emit.  Unlike
    /// `fn_registry`, this excludes imported methods rejected by the shared
    /// body/signature eligibility analysis.
    impl_body_plan: ImplBodyPlan,
    method_call_rewrites: &'checked HashMap<SpanKey, MethodCallRewrite>,
    /// Checker-proven affine close calls. Their receiver release obligation is
    /// discharged, but their closed handle storage remains readable.
    method_call_discharges_receiver: &'checked HashSet<SpanKey>,
    /// Check before method rewrites so width conversions lower to casts.
    width_cast_lowerings: &'checked HashMap<SpanKey, hew_types::WidthCastLowering>,
    /// Checker-owned exact numeric conversion decisions keyed by method-call
    /// expression span. HIR emits `TryWidthCast` directly from this table.
    try_width_cast_lowerings: &'checked HashMap<SpanKey, hew_types::TryWidthCastLowering>,
    /// Checker-owned actor receive dispatch decisions keyed by method-call span.
    /// HIR consumes these to choose `ActorSend` / `ActorAsk` without reclassifying
    /// receiver types.
    actor_method_dispatch: &'checked HashMap<SpanKey, ActorMethodKind>,
    actor_delivery_calls: &'checked HashMap<SpanKey, hew_types::actor_delivery::ActorDeliveryCall>,
    /// Function tails of `Result`-returning functions whose value is the `Ok`
    /// payload; lowering wraps them in `Ok(..)`.
    tail_ok_coercions: &'checked std::collections::HashSet<SpanKey>,
    /// See `TypeCheckOutput::yield_ok_coercions`.
    yield_ok_coercions: &'checked std::collections::HashSet<SpanKey>,
    /// See `TypeCheckOutput::failing_generators`.
    failing_generators: &'checked std::collections::HashSet<SpanKey>,
    /// The item contract of the failing generator whose body is
    /// being lowered; `None` in any other body, nested callables included.
    failing_generator_item: Option<recovery::FailingGenerator>,
    result_return_coercions: &'checked HashMap<SpanKey, hew_types::ResultReturnKind>,
    recovery_kinds: &'checked HashMap<SpanKey, hew_types::check::RecoveryKind>,
    chain_values: Vec<HirExpr>,
    /// Checker-bound parameter slot of each source argument, for calls whose
    /// named arguments bind out of source order.
    call_argument_slots: &'checked HashMap<SpanKey, Vec<usize>>,
    call_default_arguments:
        &'checked HashMap<SpanKey, Vec<hew_types::check::CheckedDefaultArgument>>,
    /// Checker-bound slots of each spawn and supervisor child.
    spawn_argument_slots: &'checked HashMap<SpanKey, Vec<hew_types::check::SpawnSlot>>,
    supervisor_wiring: &'checked HashMap<SpanKey, Vec<(String, usize)>>,
    supervisor_startup_order: &'checked HashMap<SpanKey, Vec<usize>>,
    supervisor_restart_budgets:
        &'checked HashMap<hew_types::DefId, hew_types::SupervisorRestartBudget>,
    checked_call_effects: &'checked HashMap<SpanKey, hew_types::check::effects::SuspensionEffect>,
    select_sources: &'checked HashMap<SpanKey, Vec<hew_types::check::CheckedSelectSource>>,
    task_scope_results: &'checked HashSet<SpanKey>,
    task_result_lifetimes: &'checked HashSet<SpanKey>,
    checked_fork_transfers: &'checked HashMap<SpanKey, hew_types::check::effects::ForkTransferFact>,
    fork_call_inputs: Option<fork::ForkCallInputs>,
    /// Index operands of a re-read place source, evaluated once into temps by
    /// `hoist_place_operands`. Keyed by the operand's span while the place's
    /// reads are lowered, so every read uses the one evaluated value.
    hoisted_place_operands: HashMap<SpanKey, HirBinding>,
    /// Checker-owned method-call receiver classifications. These facts prevent
    /// HIR from reclassifying a lexical spelling as a module and fail closed
    /// when a classified module or actor call lacks its dispatch fact.
    method_call_receiver_kinds: &'checked HashMap<SpanKey, MethodCallReceiverKind>,
    /// Any expression whose span is here is wrapped in `CoerceToDynTrait`.
    dyn_trait_coercions: &'checked HashMap<SpanKey, hew_types::DynCoercion>,
    /// Checker-selected conversion at each failure edge (`?`, `return
    /// error`), keyed by the edge's span.
    error_conversions: &'checked HashMap<SpanKey, hew_types::ErrorConversion>,
    /// Consulted before `method_call_rewrites`.
    dyn_trait_method_calls: &'checked HashMap<SpanKey, hew_types::DynMethodCall>,
    /// The checker's trait-object layouts; Display over a trait object
    /// dispatches through the closure's `fmt` slot read here.
    trait_object_layouts:
        std::sync::Arc<std::collections::BTreeMap<ResolvedTy, hew_types::TraitObjectLayout>>,
    /// Builtin generic collection calls resolved by the checker. Consulted
    /// after the other checker side tables and before `method_call_rewrites`.
    resolved_calls: &'checked HashMap<SpanKey, hew_types::ResolvedCall>,
    expr_types: &'checked HashMap<SpanKey, Ty>,
    /// Checker-authoritative closed ownership classification for each concrete
    /// type instance. HIR projects this fact but does not derive a second
    /// ownership answer from type shape.
    type_facts:
        &'checked std::collections::BTreeMap<hew_types::TypeInstanceKey, hew_types::TypeFacts>,
    /// Checked declaration metadata supplies representation facts that the
    /// source annotation and `Ty::Named` expression spelling cannot carry.
    type_declarations:
        std::collections::BTreeMap<hew_types::NominalId, hew_types::value_class::DeclaredType>,
    display_facts: LazyDisplayFacts<'checked>,
    interpolation_display_types: &'checked HashMap<SpanKey, Ty>,
    unrendered_assertion_operands: &'checked HashSet<SpanKey>,
    /// The `stop: none` words the checker read as no limit.
    unbounded_stops: &'checked HashSet<SpanKey>,
    /// Depth of `defer` bodies being lowered. A deferred body runs on every
    /// exit and may not call anything whose faults propagate, so an assertion
    /// there reports its condition without rendering operands.
    defer_body_depth: usize,
    /// `==`/`!=`/`<`/`<=`/`>`/`>=` binary expressions dispatching to a user
    /// trait impl instead of the structural default (D340). Consulted at
    /// `Expr::Binary` lowering; see [`UserComparisonDispatch`].
    user_comparison_dispatch: &'checked HashMap<SpanKey, UserComparisonDispatch>,
    arithmetic_dispatch: &'checked HashMap<SpanKey, hew_types::ArithmeticDispatch>,
    numeric_operand_coercions: &'checked HashMap<SpanKey, Ty>,
    /// `#[extern_symbol]` method signatures, each emitted as an
    /// `HirItem::ExternFn` like an `extern` block function.
    extern_method_signatures:
        HashMap<(hew_types::DefId, String), (ItemId, hew_types::ExternMethodSignature)>,
    /// Checker-resolved expression types, borrowed for the lowering transaction.
    /// Queries apply the current trait-default receiver without rewriting facts.
    resolved_expr_types: &'checked HashMap<SpanKey, ResolvedTy>,
    generator_views: &'checked HashSet<SpanKey>,
    declaration_type_parameters: &'checked HashMap<
        hew_types::DefId,
        (hew_types::ModuleId, Vec<Span>, Vec<hew_types::ParamHead>),
    >,
    resolved_annotation_types: &'checked HashMap<SpanKey, ResolvedTy>,
    associated_type_schemas: &'checked hew_types::AssociatedTypeSchemas,
    /// Checker-authoritative RHS spans for accepted `lhs is TypeName`
    /// patterns. When present, the RHS identifier is a type pattern, not a
    /// value expression to lower through lexical bindings.
    is_type_patterns: &'checked HashMap<SpanKey, Ty>,
    /// Checker-authoritative general-closure capture facts keyed by closure
    /// literal span. HIR consumes this ledger fail-closed when materializing
    /// `HirExprKind::Closure`; it does not infer capture legality from syntax.
    closure_capture_facts: &'checked HashMap<SpanKey, Vec<ClosureCaptureFact>>,
    /// Checker-authoritative escape classification keyed by closure literal
    /// span (the checker's `closure_escape_facts`). HIR threads this fact into
    /// `HirExprKind::Closure::escape_kind`.
    closure_escape_facts: &'checked HashMap<SpanKey, ClosureEscapeFact>,
    generator_capture_facts: &'checked HashMap<hew_types::ty::EffectBody, Vec<ClosureCaptureFact>>,
    resolved_binding_types: &'checked HashMap<TypeBindingId, ResolvedTy>,
    /// Stack of checker-inferred generator Yield parameters while lowering
    /// nested `gen {}` bodies. `Expr::Yield` consumes the innermost entry.
    generator_yield_tys: Vec<ResolvedTy>,
    /// Nesting depth of `scope {}` bodies.
    scope_depth: u32,
    /// The innermost lexical block, which owns any `defer` lowered now.
    current_scope_id: ScopeId,
    /// Return type of the innermost function-like body currently being lowered.
    /// Used by `Expr::PostfixTry` to synthesize `return Err(e)` / `return None`
    /// with the enclosing body's return type rather than the scrutinee type.
    current_return_type: Option<ResolvedTy>,
    /// The `let` binding an actor lambda is being assigned to, whose capture
    /// inside the body is the weak self-reference.
    current_actor_self: Option<(BindingId, String)>,
    /// `self.field` projections the checker resolved to the enclosing actor's
    /// own state.
    actor_self_state_fields: &'checked HashSet<SpanKey>,
    /// See [`hew_types::TypeCheckOutput::moves_after_arguments`].
    moves_after_arguments: &'checked HashSet<SpanKey>,
    /// Type-annotation spans of state fields that `init` initializes (D447).
    actor_deferred_field_decls: &'checked HashSet<SpanKey>,
    /// Assignment target spans that are a deferred field's first store (D447).
    first_stores: &'checked HashSet<SpanKey>,
    for_loop_plans: &'checked HashMap<SpanKey, hew_types::CheckedForLoop>,
    /// `xs[i]` spans the checker admitted as a borrowed element read (D432).
    borrowed_element_index_reads: &'checked HashSet<SpanKey>,
    /// `get` sites whose element has no semantic clone: `Some` carries a loan
    /// of the slot the collection still owns.
    borrowed_element_option_reads: &'checked HashSet<SpanKey>,
    /// Inferred type arguments of generic calls.
    call_type_args: &'checked HashMap<SpanKey, Vec<Ty>>,
    callable_value_specializations: &'checked HashMap<SpanKey, Vec<ResolvedTy>>,
    assign_target_kinds: &'checked HashMap<SpanKey, AssignTargetKind>,
    checked_indexed_place_operations: &'checked HashMap<SpanKey, hew_types::WritableIndex>,
    indexed_place_operations: HashMap<SiteId, hew_types::WritableIndex>,
    /// Checker-owned actor receive-handler guard policy keyed by receive span.
    actor_handler_state_guards: &'checked HashMap<SpanKey, ActorStateGuard>,
    cycle_capable_actors: &'checked HashSet<String>,
    /// Every accepted actor has one; a missing one fails the HIR boundary.
    actor_protocol_descriptors: HashMap<String, hew_types::ActorProtocolDescriptor>,
    /// Resolver-minted identities for each `actor |msg| { .. }` expression,
    /// keyed by its site. See `TypeCheckOutput::lambda_actor_declarations`.
    lambda_actor_declarations: &'checked HashMap<
        hew_types::actor_protocol::LambdaActorSite,
        hew_types::actor_protocol::LambdaActorIdentity,
    >,
    /// Trait default bodies the receiver's `where Self: ..` rules out.
    /// See `TypeCheckOutput::unavailable_default_bodies`.
    unavailable_default_bodies: &'checked HashSet<hew_types::DefId>,
    /// The impl body a trait default is being lowered as, if any: each one
    /// owns its copy's lambda actors.
    current_default_body: Option<hew_types::DefId>,
    /// Actor declarations synthesized from lambda actors during body
    /// lowering, appended to the module's items once lowering finishes.
    pending_lambda_actors: Vec<HirActorDecl>,
    actor_method_inputs:
        &'checked HashMap<hew_types::DefId, hew_types::check::effects::ActorMethodFields>,
    snapshot_methods: Vec<HirFn>,
    /// See [`HirModule::call_site_type_args`].
    call_site_type_args: HashMap<SiteId, Vec<ResolvedTy>>,
    /// Record shapes, collected before bodies are lowered.
    record_registry: HashMap<String, RecordEntry>,
    /// Type names in `#[extern_symbol]` method signatures, collected during
    /// impl lowering (the lowered `HirFn` loses the attribute), under both
    /// `record_registry` spellings. A zero-field record named here becomes a
    /// `BitCopy` handle.
    extern_backed_record_names: HashSet<String>,
    enum_type_params: HashMap<String, Vec<hew_types::ParamHead>>,
    /// `#[intrinsic("key")]` functions by qualified name; their bodies are
    /// placeholders and are not lowered.
    intrinsic_declarations: &'checked HashMap<String, String>,
    supervisor_child_slots_checker: &'checked HashMap<SpanKey, ChildSlot>,
    supervisor_child_slots: HashMap<SiteId, ChildSlot>,
    children_sites_checker: &'checked HashMap<SpanKey, hew_types::ChildrenOp>,
    /// See [`HirModule::regex_literals`].
    regex_literals: Vec<HirRegexLiteral>,
    /// Deduplication index for `regex_literals`: maps pattern string to its
    /// allocated `literal_id`. Lookups via `alloc_regex_literal` avoid
    /// scanning the `Vec` linearly.
    regex_literal_index: HashMap<String, u32>,
    /// Tagged-union constructors (machine states, machine events, enum
    /// variants) → `(type name, variant_idx)`. Keyed by
    /// `"<Type>::<Variant>"` always, and by the bare variant name only when it
    /// is unambiguous, so an ambiguous name falls through to ordinary binding
    /// resolution.
    machine_ctor_registry: HashMap<String, (String, usize)>,
    /// Maps module-level `const` name → pre-allocated `ItemId` + declared type.
    /// Populated in the first pass so const references resolve to a stable id
    /// regardless of source order. See [`ConstEntry`].
    const_registry: HashMap<String, ConstEntry>,
    source_const_entries: HashMap<hew_types::DefId, ConstEntry>,
    /// Variants per enum in declaration order, indexed by
    /// `machine_ctor_registry`'s `variant_idx`.
    enum_variants_by_name: HashMap<String, Vec<HirVariant>>,
    pattern_resolutions: &'checked HashMap<SpanKey, hew_types::ArmResolution>,
    /// Checker-authored canonical record-pattern plans keyed by pattern span.
    pattern_plans: &'checked HashMap<SpanKey, hew_types::PatternPlan>,
    variant_constructor_plans: &'checked HashMap<SpanKey, hew_types::VariantConstructorPlan>,
    /// F-string lowering finds the `Display` method here rather than
    /// assuming `fmt`.
    lang_items: &'checked hew_types::LangItemRegistry,
    /// Target architecture for compilation. Used by target gates to reject
    /// constructs that would panic at runtime on unsupported targets
    /// (P0.1-P0.4 fail-closed gates per slepp A222).
    target_arch: TargetArch,
    /// What `Self` means while an impl method's body is lowered.
    current_impl_self_ty: Option<ResolvedTy>,
    /// Type parameters of the function being lowered, impl parameters
    /// included. The checker spells `T` as a bare `ResolvedTy::Named`, so this
    /// is how lowering tells an abstract parameter from a type.
    current_fn_type_params: HashSet<hew_types::ParamHead>,
    /// Checker-selected trait bindings and default source bodies.
    trait_defaults: &'checked HashMap<hew_types::DefId, Vec<hew_types::ResolvedTraitDefault>>,
    /// Source-declared type names visible in the root namespace, including
    /// declarations flattened from file imports. These identities must be
    /// considered before the compiler-only `Task`, `Unit`, and
    /// `CancellationToken` fallbacks, including for generic source types.
    root_visible_source_type_short_names: HashSet<String>,
    /// Exact `{module_owner}.{type}` identities declared by non-root modules.
    /// This lets the three compiler-special spellings retain their source
    /// identity inside a declaring module and through named imports without
    /// broadening the general builtin-shadow rules.
    source_type_identities: HashSet<String>,
    /// Source declarations owned by canonical `std.*` modules, keyed with the
    /// same full owner identity as `source_type_identities`. This provenance
    /// distinguishes shipped source carriers from a user package with the same
    /// leaf module and type spelling.
    canonical_std_source_type_identities: HashSet<String>,
    /// Exact nominal definitions accepted by the checker, keyed by their
    /// nominal identity.
    checked_type_defs: &'checked HashMap<hew_types::NominalId, hew_types::check::TypeDef>,
    /// Mirrors `Checker::current_module_idx` so `mk_key` agrees with the
    /// checker's module-scoped span keys; otherwise equal byte offsets in
    /// different files collide.
    current_module_idx: u32,
    /// The span index of the file each item with a body was lowered from, the
    /// one coordinate space its sites and scopes index.
    item_files: HashMap<ItemId, u32>,
    /// The `Self` type of each impl method body, for its display name.
    item_receivers: HashMap<ItemId, ResolvedTy>,
    /// Source-order discriminator used only when a source-less AST surface
    /// gives every top-level item the synthetic `0..0` span.
    current_item_ordinal: usize,
    /// See [`HirModule::root_item_ids`].
    root_item_ids: HashSet<ItemId>,
    /// A trait default's body indexes the trait's file, not the impl's, so
    /// each one lowered from an imported trait names that module here.
    default_source_modules: HashMap<ItemId, String>,
    /// Lowering `std/builtins.hew` impls, which run at module index 0 but whose
    /// spans index that file, so they must stay out of `root_item_ids`.
    lowering_injected_items: bool,
    /// Full dotted path of the module being lowered, `None` for the root.
    /// Must match `Checker::current_module` exactly; the last segment alone
    /// would miss for nested modules.
    current_module_name: Option<String>,
    /// Exact checker-minted source module selected by the parser's per-file
    /// span index. A directory module's peer file therefore retains its own
    /// `ModuleId` even while `current_module_name` remains the assembled module
    /// spelling used for lexical resolution.
    declaration_module_by_file_index: HashMap<u32, hew_types::ModuleId>,
    /// Immutable checker declaration authority. This view cannot mint.
    defs: std::sync::Arc<hew_types::DefTable>,
    /// Exact owner identities for lexical module qualifiers. Both whole and
    /// selective module-path imports carry this fact: after
    /// `import hew::closableerr::{ Closable as C }`,
    /// `closableerr.CloseError` still resolves to
    /// `hew.closableerr.CloseError` without a leaf-name retry.
    module_import_bindings: HashMap<(Option<String>, u32, String), String>,
    /// Exact owner identities for the bare constant bindings an import
    /// published, keyed by the file that wrote the import. A file the root
    /// pulled in with `import "sub.hew";` is spliced into `program.items`, so
    /// its own `import lib.{ LIB_K };` never reaches HIR as an item; this fact
    /// is how a bare `LIB_K` in that file resolves to `lib.LIB_K` under the
    /// same scope the checker admitted it in.
    published_bare_const_owners:
        &'checked HashMap<(Option<String>, u32, String), std::collections::BTreeSet<String>>,
}

#[cfg(test)]
mod tests;

#[cfg(test)]
mod builtin_enum_catalog_identity_tests;
