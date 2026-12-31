//! Bidirectional type checker for Hew programs.

use crate::builtin_names::{builtin_named_type, builtin_named_types, BuiltinMethodRuntime};
use crate::error::{SupervisorErrorKind, TypeError, TypeErrorKind};
use crate::module_registry::ModuleError;
use crate::resolved_ty::{BoundaryError, ResolvedTy};
use crate::traits::MarkerTrait;
use crate::ty::{Ty, TypeVar};
use crate::type_facts::{TypeFactContext, TypeFactService, TypeFacts, TypeInstanceKey};
use crate::WasmUnsupportedFeature;
use hew_parser::ast::condition_exprs;
use hew_parser::ast::{
    ActorDecl, ActorInit, ArrayElement, Attribute, AttributeArg, BinaryOp, Block, CallArg,
    ConditionItem, ConstDecl, Expr, ExternBlock, ExternFnDecl, FieldDecl, FnDecl, ImplDecl,
    ImportDecl, ImportSpec, Item, LambdaParam, Literal, MachineDecl, MatchArm, Param, Pattern,
    Program, ReceiveFnDecl, RecordDecl, RecordKind, Span, Spanned, Stmt, StringPart,
    SupervisorDecl, TraitBound, TraitDecl, TraitItem, TypeBodyItem, TypeDecl, TypeDeclKind,
    TypeExpr, TypeParam, UnaryOp, VariantKind, WhereClause,
};
use hew_parser::ast::{Ident, Symbol};
use std::collections::{hash_map::Entry, BTreeMap, HashMap, HashSet};
use std::sync::OnceLock;

mod actor_callbacks;
mod actor_codec;
mod actor_delivery;
mod actor_intercept;
pub(crate) mod admissibility;
mod advice;
pub(crate) mod assertion;
mod body_demand;
mod bounds;
mod branch_join;
mod callables;
mod callback_lifetimes;
mod calls;
mod metadata;
pub use self::calls::retired_builtin_call;
pub mod cleanup_effects;
mod closure_inference;
mod coerce;
mod compile_time_checks;
pub mod const_eval;
mod constants;
mod default_arguments;
mod dependency_analysis;
mod diagnostics;
mod macro_templates;
pub use dependency_analysis::{DependencyAnalysisCache, FinalizationReuse};
pub mod dispatch;
pub mod dispatch_table;
pub use dyn_layout::{DynReceiver, DynSlot, SlotEffect, TraitObjectLayout};
mod indirect_candidates;
mod indirect_patterns;
pub use self::dispatch::{
    Bound, CallAbiHint, CallTarget, HashMapMethod, HashSetMethod, ImplDef, ImplId, ImplRegistry,
    LookupError, MethodTarget, MethodTargetFamily, ResolvedCall, RuntimeAbi, TyPattern, VecMethod,
};
mod dyn_layout;
pub mod effects;
mod error_display;
mod exhaustiveness;
mod expressions;
pub use expressions::specialization_bound_violation;
mod generic_callables;
mod generic_schema;
pub use generic_schema::AssociatedTypeSchemas;
mod c_abi;
mod generator_send;
mod generics;
mod import_lint;
mod items;
mod lints;
mod literals;
/// The one exhaustive AST walk, shared with tools that rewrite source.
pub use lints::{walk_block, walk_expr, NodeVisitor};
mod task_lifetimes;
pub use self::lints::{
    directive_suppresses, LintId, LintLevel, LintLevels, LintSources, SourceScans,
};
mod machine_control;
mod machine_effects;
mod machine_hierarchy;
mod machine_normalize;
mod machine_payloads;
#[cfg(feature = "verify-machines")]
pub use machine_normalize::machine_verification_statistics;
pub use machine_normalize::{
    normalize as normalize_machine_declarations, NormalizedProgram, SourceSpanOrigins,
};
mod methods;
mod nominal_identity;
pub(crate) use self::methods::provided_methods;
pub use self::methods::{collection_dispatch_registry_for_tests, compiler_methods};
use self::nominal_identity::NominalOrigin;
mod implicit_variant_fields;
mod patterns;
mod registration;
pub use registration::{intrinsic_floor_modules, EmbeddedPrelude};
mod regex_patterns;
mod resolution;
mod return_inference;
pub mod scope;
mod serializable;
mod statements;
mod stdlib_literals;
#[cfg(test)]
mod tests;
mod type_members;
use self::type_members::DottedTypeMemberUse;
mod types;
mod util;
mod visibility;

#[cfg(any(test, feature = "test"))]
pub use self::types::FnSigFixture;
use self::types::{
    ActorFieldInfo, DeferredBoundCheck, DeferredCastCheck, DeferredHashMapAdmission,
    DeferredHashSetAdmission, DeferredInferenceHole, DeferredMonomorphicSite, DeferredNegateCheck,
    DeferredRangeBoundCheck, DeferredVecAdmission, ImplAliasEntry, ImplAliasScope, IndexContext,
    IntegerTypeInfo, PendingLoweringFact, SourceExternDeclaration, TraitAssociatedTypeInfo,
    TraitImplArgs, TraitInfo, TraitProofKind,
};
pub use self::types::{
    ActorMethodKind, ActorStateGuard, AllocationClass, ArithmeticDispatch, ArmResolution,
    AssignTargetKind, AssignTargetShape, BinderTraitCall, CallableArgumentFlow, CallableCandidate,
    CallableDispatchActual, CallableFieldFlow, CheckedDefaultArgument, CheckedForLoop,
    CheckedForLoopKind, CheckedForMethod, CheckedIteratorLoop, CheckedSelectSource, Checker,
    ChildKind, ChildSlot, ChildrenOp, ClosureCaptureFact, ClosureEscapeFact, ClosureEscapeKind,
    ClosureEscapeRule, Codec, CodecDirection, CodecFormat, DefaultArgumentProvider, DynCoercion,
    DynMethodCall, EntryCallableInstance, EntryDisplayTarget, EntryExitAction, EntryExitPlan,
    EntryIntegerType, ErrorConversion, ExecutionContextReader, ExternMethodCallIdentity,
    ExternMethodSignature, FnSig, FnSigView, FromImpl, ImplMethodProvenance, ImportedImplBodyFact,
    IndirectCallCandidates, LiteralTest, MachineMethodKind, MathGenericOp, MethodCallReceiverKind,
    MethodCallRewrite, OpaqueResourceCandidateGraph, OpaqueResourceLifecycleCandidate,
    OpaqueResourceLifecycleConflict, OpaqueResourceLifecycleConflictKind, ParamBounds, PatternKind,
    PatternPlan, PayloadBinding, PayloadLiteralPattern, PayloadVariantPattern, PlanField, PlanSub,
    RcIntrinsicOp, ReceiverObligation, ReceiverUpdate, RecoveryKind, ResolvedTraitDefault,
    ResultReturnKind, ScrutineeRead, SpanKey, SpawnSlot, StackHint, SupervisorRestartBudget,
    TestEntryPlan, TraitRef, TryConversionKind, TryWidthCastLowering, TypeAliasDef,
    TypeCheckOutput, TypeDef, TypeDefKind, TypeDefView, UserComparisonDispatch,
    VariantConstructorField, VariantConstructorPlan, VariantConstructorValue, VariantDef,
    VariantMatch, VecHigherOrderOp, WidthCastKind, WidthCastLowering, WritableIndex,
};
use self::util::{
    collect_unresolved_inference_vars, first_infer_span_in_extern_fn,
    first_infer_span_in_type_expr, integer_fits_type, integer_type_info, integer_type_range,
    is_float_literal, is_integer_literal, lookup_scoped_item, scoped_module_item_name,
};
use crate::lowering_facts::LoweringFact;

static BUILTIN_FUNCTION_NAMES: OnceLock<HashSet<String>> = OnceLock::new();

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum TypeResolutionContext {
    Ordinary,
    ExternSignature,
}

/// How one module's nominal declarations are spelled in the identity table.
///
/// A nominal (type, trait, record, actor, supervisor, machine, const) has one
/// spelling — the one `ResolvedTy::Named` carries for it, and the one every
/// declaration-derived downstream key renders from. For the root and the
/// embedded builtins it also answers to a second name in its namespace, which is claimed for
/// collision reporting but is never a spelling of its identity.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum NominalNamespace {
    /// The root compilation unit: its nominals are BARE, and the root's own
    /// module path is the second name.
    RootBare,
    /// An ordinary graph module: its nominals are owner-qualified and no
    /// other spelling reaches them.
    Owned,
}

#[must_use]
pub fn builtin_function_names() -> &'static HashSet<String> {
    BUILTIN_FUNCTION_NAMES.get_or_init(|| {
        let mut checker = Checker::default();
        checker.register_builtins();
        let mut names: HashSet<String> = checker
            .sigs()
            .builtin_entries()
            .map(|(name, _)| name.as_str())
            .filter(|name| !name.contains('.') && !name.contains("::"))
            .map(str::to_string)
            .collect();
        for builtin in builtin_named_types() {
            for method in builtin.methods {
                match method.runtime {
                    BuiltinMethodRuntime::None => {}
                    BuiltinMethodRuntime::Fixed(symbol) => {
                        if !symbol.contains('.') && !symbol.contains("::") {
                            names.insert(symbol.to_string());
                        }
                    }
                }
            }
        }
        names
    })
}

fn value_type_kind_label(kind: TypeDefKind) -> &'static str {
    match kind {
        TypeDefKind::Enum => "enum",
        TypeDefKind::Record => "record",
        TypeDefKind::Supervisor => "supervisor",
        TypeDefKind::Struct | TypeDefKind::Actor | TypeDefKind::Machine => "type",
    }
}

fn resolve_builtin_result_output_type_args(ok_ty: Ty, err_ty: Ty) -> Option<(Ty, Ty)> {
    let ok_unresolved = ok_ty.has_inference_var();
    let err_unresolved = err_ty.has_inference_var();
    match (ok_unresolved, err_unresolved) {
        (false, false) => Some((ok_ty, err_ty)),
        (false, true) => Some((ok_ty.clone(), ok_ty)),
        (true, false) => Some((err_ty.clone(), err_ty)),
        (true, true) => None,
    }
}

fn patch_builtin_result_output_type(_ty: Ty, ok_ty: &Ty, err_ty: &Ty) -> Ty {
    Ty::result(ok_ty.clone(), err_ty.clone())
}

/// The §1.1 declaration lookup, answered from the checker's own tables.
///
/// `is_resource` / `is_linear` carry the `#[resource]` / `#[linear]` marker and
/// `type_defs` carries the field and variant types the Aggregate rule joins.
/// Both live in this crate, so the class authority reads them directly rather
/// than through a second table.
pub(crate) struct CheckerClassDeclarations<'a> {
    checker: &'a Checker,
    /// Classify a parameter bound by `Clone` as having a copy operation.
    assume_clone_bounds: bool,
}

impl CheckerClassDeclarations<'_> {
    fn is_opaque_type(&self, id: crate::NominalId) -> bool {
        self.checker.opaque_type_ids.contains(&id)
    }
}

impl crate::value_class::ClassDeclarations for CheckerClassDeclarations<'_> {
    fn builtin_declaration(&self, builtin: crate::BuiltinType) -> Option<crate::NominalId> {
        self.checker.defs.builtin_declaration(builtin)
    }

    fn generator_frame(
        &self,
        body: &crate::ty::EffectBody,
    ) -> Option<std::borrow::Cow<'_, [ResolvedTy]>> {
        let registry = &self.checker.registry;
        registry.generator_frame_types.get(body).map(|_| {
            std::borrow::Cow::Owned(
                self.checker
                    .resolved_generator_frame(registry.resident_generator_frame(body)),
            )
        })
    }

    fn declared_type(
        &self,
        id: crate::NominalId,
    ) -> Option<std::borrow::Cow<'_, crate::value_class::DeclaredType>> {
        use crate::value_class::{DeclarationMarker, DeclaredType};

        // The `#[opaque]` attribute is a declaration fact, carried for a
        // program's own declarations by the checker's set and for an imported
        // handle by the module registry.
        let is_opaque = self.is_opaque_type(id);
        let is_std_handle = is_opaque && !self.checker.registry.user_handles.contains(&id);
        let marker = if self.checker.registry.is_resource(id) {
            DeclarationMarker::Resource
        } else if self.checker.registry.is_linear(id) {
            DeclarationMarker::Linear
        } else {
            DeclarationMarker::None
        };
        let definition = self.checker.type_defs.get(&id);
        let declared = |members| {
            std::borrow::Cow::Owned(DeclaredType {
                builtin: None,
                marker,
                is_opaque,
                is_std_handle,
                is_indirect: definition.is_some_and(|def| def.is_indirect),
                type_params: definition.map_or_else(Vec::new, |def| def.type_params.clone()),
                members,
            })
        };
        let Some(definition) = definition else {
            // A marker with no field table still decides the class outright.
            return (marker != DeclarationMarker::None).then(|| declared(Vec::new()));
        };
        let mut member_tys: Vec<Ty> = Vec::new();
        if definition.kind == TypeDefKind::Record && definition.fields.is_empty() {
            if let Some(signature) = self.checker.fn_sigs.get(&id.declaration()) {
                member_tys.extend(
                    signature
                        .params
                        .iter()
                        .map(|parameter| parameter.ty.clone()),
                );
            }
        }

        if definition.field_order.is_empty() {
            let mut names: Vec<&String> = definition.fields.keys().collect();
            names.sort();
            member_tys.extend(
                names
                    .into_iter()
                    .filter_map(|n| definition.fields.get(n))
                    .cloned(),
            );
        } else {
            for field in &definition.field_order {
                if let Some(ty) = definition.fields.get(field) {
                    member_tys.push(ty.clone());
                }
            }
        }
        let mut variants: Vec<&String> = definition.variants.keys().collect();
        variants.sort();
        for variant in variants {
            match definition.variants.get(variant) {
                Some(crate::check::types::VariantDef::Unit) | None => {}
                Some(crate::check::types::VariantDef::Tuple(payload)) => {
                    member_tys.extend(payload.iter().cloned());
                }
                Some(crate::check::types::VariantDef::Struct(fields)) => {
                    member_tys.extend(fields.iter().map(|(_, ty)| ty.clone()));
                }
            }
        }

        // The decode-only open case owns the encoded tag and payload.
        if self
            .checker
            .serial_layouts
            .get(&id)
            .is_some_and(|layout| layout.open)
        {
            member_tys.push(Ty::Bytes);
        }
        let mut members = Vec::with_capacity(member_tys.len());
        for ty in member_tys {
            let ty = self.checker.normalize_for_use(&ty);
            let ty = self.checker.bind_associated_schema_type(&ty);
            // A member the boundary cannot render leaves the whole declaration
            // unclassifiable: an aggregate over the members that happened to
            // convert would be a guess. A marked declaration's class comes
            // from its marker, not its members, so it keeps its row with no
            // members instead - consumers that need the fields refuse there.
            let Ok(resolved) = ResolvedTy::from_ty(&ty.materialize_literal_defaults()) else {
                return (marker != DeclarationMarker::None).then(|| declared(Vec::new()));
            };
            let resolved = restore_member_opacity(resolved, &self.checker.defs, &|name| {
                self.is_opaque_type(name)
            });
            members.push(resolved);
        }
        // Even a fieldless handle has a declaration. Its identity and marker
        // determine ownership independently of any same-spelled builtin.
        Some(declared(members))
    }

    fn instantiate_members(
        &self,
        declaration: &crate::value_class::DeclaredType,
        arguments: &[ResolvedTy],
    ) -> Result<Vec<ResolvedTy>, crate::value_class::ClassError> {
        declaration
            .members
            .iter()
            .map(|member| {
                let member = self
                    .checker
                    .registry
                    .associated_types
                    .instantiate_resolved_member(member, &declaration.type_params, arguments)?;
                Ok(restore_member_opacity(member, &self.checker.defs, &|id| {
                    self.is_opaque_type(id)
                }))
            })
            .collect()
    }

    fn parameter_is_cloneable(&self, parameter: crate::ParamHead) -> bool {
        self.assume_clone_bounds
            && self
                .checker
                .param_carries_marker(parameter.id, crate::traits::MarkerTrait::Clone)
    }

    fn parameter_source(&self, parameter: crate::ParamHead) -> crate::ParamHead {
        self.checker
            .registry
            .associated_types
            .parameter_source(parameter)
    }
}

/// Restore a member type's opacity from its declaration authority, including
/// nominals nested inside members. `Ty` carries no opacity, so its boundary
/// conversion alone is insufficient.
pub(crate) fn restore_member_opacity(
    ty: ResolvedTy,
    defs: &crate::DefTable,
    is_opaque_type: &impl Fn(crate::NominalId) -> bool,
) -> ResolvedTy {
    let resolve = |ty| restore_member_opacity(ty, defs, is_opaque_type);
    let resolve_parameter =
        |parameter: crate::CallableParameter<ResolvedTy>| crate::CallableParameter {
            ty: resolve(parameter.ty),
            ownership: parameter.ownership,
        };
    let resolve_bound = |bound: crate::ResolvedTraitBound| crate::ResolvedTraitBound {
        trait_name: bound.trait_name,
        trait_id: bound.trait_id,
        args: bound.args.into_iter().map(resolve).collect(),
        assoc_bindings: bound
            .assoc_bindings
            .into_iter()
            .map(|(name, ty)| (name, resolve(ty)))
            .collect(),
    };
    match ty {
        ResolvedTy::GenericCallable {
            parameters,
            callable,
        } => ResolvedTy::GenericCallable {
            parameters: parameters
                .into_iter()
                .map(|parameter| crate::CallableTypeParameter {
                    parameter: parameter.parameter,
                    bounds: parameter.bounds.into_iter().map(resolve_bound).collect(),
                })
                .collect(),
            callable: Box::new(resolve(*callable)),
        },
        ResolvedTy::Named {
            head,
            args,
            is_opaque,
        } => {
            let args = args.into_iter().map(resolve).collect();
            let is_opaque = !matches!(head, crate::TypeHead::Param(_))
                && !head
                    .builtin()
                    .is_some_and(crate::BuiltinType::is_substrate_handle)
                && (is_opaque || head.declaration(defs).is_some_and(is_opaque_type));
            ResolvedTy::Named {
                head,
                args,
                is_opaque,
            }
        }
        ResolvedTy::Tuple(elements) => {
            ResolvedTy::Tuple(elements.into_iter().map(resolve).collect())
        }
        ResolvedTy::Array(element, len) => ResolvedTy::Array(Box::new(resolve(*element)), len),
        ResolvedTy::Slice(element) => ResolvedTy::Slice(Box::new(resolve(*element))),
        ResolvedTy::Function {
            capabilities,
            params,
            ret,
        } => ResolvedTy::Function {
            capabilities,
            params: params.into_iter().map(resolve_parameter).collect(),
            ret: Box::new(resolve(*ret)),
        },
        ResolvedTy::Closure {
            capabilities,
            params,
            ret,
            captures,
        } => ResolvedTy::Closure {
            capabilities,
            params: params.into_iter().map(resolve_parameter).collect(),
            ret: Box::new(resolve(*ret)),
            captures: captures.into_iter().map(resolve).collect(),
        },
        ResolvedTy::Pointer {
            is_mutable,
            pointee,
        } => ResolvedTy::Pointer {
            is_mutable,
            pointee: Box::new(resolve(*pointee)),
        },
        ResolvedTy::Borrow { pointee } => ResolvedTy::Borrow {
            pointee: Box::new(resolve(*pointee)),
        },
        ResolvedTy::TraitObject { traits } => ResolvedTy::TraitObject {
            traits: traits.into_iter().map(resolve_bound).collect(),
        },
        ResolvedTy::Task(inner) => ResolvedTy::Task(Box::new(resolve(*inner))),
        other => other,
    }
}

/// Whether a declaration walk rooted at `ty` reaches no cycle.
///
/// Walks that expand members without memoizing concrete instances, such as
/// generic demand expansion, cannot finish on a recursive nominal. This
/// answers whether those walks may start; capability selection tracks cycles.
#[expect(
    clippy::too_many_lines,
    reason = "the walk enumerates every Ty and VariantDef shape it descends through"
)]
pub(crate) fn declaration_walk_terminates(
    ty: &ResolvedTy,
    types: crate::check::types::TypeDefView<'_>,
) -> bool {
    fn nominal_heads(ty: &ResolvedTy, out: &mut Vec<crate::TypeHead>) {
        if let ResolvedTy::Named { head, .. } = ty {
            out.push(*head);
        }
        let mut components = Vec::new();
        crate::type_facts::push_type_components(ty, &mut components);
        for component in &components {
            nominal_heads(component, out);
        }
    }

    fn member_heads(ty: &Ty, out: &mut Vec<crate::TypeHead>) {
        match ty {
            Ty::GenericCallable { callable, .. } => member_heads(callable, out),
            Ty::Named { head, args } => {
                out.push(*head);
                for arg in args {
                    member_heads(arg, out);
                }
            }
            Ty::Tuple(elements) => {
                for element in elements {
                    member_heads(element, out);
                }
            }
            Ty::Array(inner, _)
            | Ty::Slice(inner)
            | Ty::Task(inner)
            | Ty::Pointer { pointee: inner, .. }
            | Ty::Borrow { pointee: inner } => member_heads(inner, out),
            Ty::Function { params, ret, .. } => {
                for param in params {
                    member_heads(&param.ty, out);
                }
                member_heads(ret, out);
            }
            Ty::Closure {
                params,
                ret,
                captures,
                ..
            } => {
                for param in params.iter().map(|parameter| &parameter.ty).chain(captures) {
                    member_heads(param, out);
                }
                member_heads(ret, out);
            }
            Ty::AssocType { base, .. } => member_heads(base, out),
            _ => {}
        }
    }

    fn visit(
        head: crate::TypeHead,
        types: crate::check::types::TypeDefView<'_>,
        stack: &mut Vec<crate::NominalId>,
        done: &mut HashSet<crate::NominalId>,
    ) -> bool {
        let Some(id) = head.declaration(types.defs) else {
            return true;
        };
        if stack.contains(&id) {
            return false;
        }
        if done.contains(&id) {
            return true;
        }
        let Some(definition) = types.type_defs.get(&id) else {
            done.insert(id);
            return true;
        };
        stack.push(id);
        let mut members = Vec::new();
        for field in definition.fields.values() {
            member_heads(field, &mut members);
        }
        for variant in definition.variants.values() {
            match variant {
                crate::check::types::VariantDef::Unit => {}
                crate::check::types::VariantDef::Tuple(payload) => {
                    for ty in payload {
                        member_heads(ty, &mut members);
                    }
                }
                crate::check::types::VariantDef::Struct(fields) => {
                    for (_, ty) in fields {
                        member_heads(ty, &mut members);
                    }
                }
            }
        }
        let terminates = members
            .iter()
            .all(|member| visit(*member, types, stack, done));
        stack.pop();
        if terminates {
            done.insert(id);
        }
        terminates
    }

    let mut roots = Vec::new();
    nominal_heads(ty, &mut roots);
    let mut stack = Vec::new();
    let mut done = HashSet::new();
    roots
        .iter()
        .all(|root| visit(*root, types, &mut stack, &mut done))
}

/// The method call `Trait.method(value, ...)` makes. Every checked fact about
/// one is recorded as for `value.method(...)`, under the same span.
#[must_use]
pub fn trait_qualified_method_call(expr: &Expr) -> Option<Expr> {
    let (method, args) = match expr {
        Expr::MethodCall { method, args, .. } => (method, args),
        Expr::Call { function, args, .. } => match &function.0 {
            Expr::FieldAccess { field, .. } => (field, args),
            _ => return None,
        },
        _ => return None,
    };
    let (receiver, args) = args.split_first()?;
    Some(Expr::MethodCall {
        receiver: hew_parser::chain::Chain::new(receiver.expr().clone()),
        method: method.clone(),
        args: args.to_vec(),
    })
}

impl Checker {
    /// Select one exact root declaration for the process entry plan.
    pub fn set_entry_selection(&mut self, selection: crate::DeclarationOccurrence) {
        self.entry_selection = Some(selection);
        self.test_entry_selections = None;
        self.test_entry_module = None;
    }

    /// Select exact root declarations for one compiled test module.
    pub fn set_test_entry_selections(&mut self, selections: Vec<crate::DeclarationOccurrence>) {
        self.test_entry_selections = Some(selections);
        self.test_entry_module = None;
        self.entry_selection = None;
    }

    /// Preserve the authored test source when a frontend uses a synthetic graph root.
    pub fn set_test_entry_module(&mut self, module: hew_parser::module::ModulePath) {
        self.test_entry_module = Some(module);
    }

    /// Build the §6.3 fact table over every concrete accepted expression type.
    ///
    /// The walk is closed under a type's own components so a `Vec<Conn>` row is
    /// always accompanied by its `Conn` row: consumers key on the exact type
    /// they hold, and glue emission descends into elements.
    /// Publish the §6.2 fact table, with the refusals §1.1 could not decide.
    ///
    /// A type §1.1 refuses gets no row, and for most refusals that is the whole
    /// statement: the type is a template parameter, or a declaration the
    /// boundary cannot render, and a consumer that misses the key fails closed.
    /// `RecursiveInstantiation` is different - it refuses a declaration the
    /// user wrote, whose members reach it at a growing instantiation - so it is
    /// stated as `E_LIMIT_CLASS_RECURSION` rather than left as an absence, once
    /// per declaration.
    fn build_type_facts(
        &mut self,
        resolved: &HashMap<SpanKey, ResolvedTy>,
    ) -> (
        TypeFactContext,
        BTreeMap<TypeInstanceKey, TypeFacts>,
        Vec<TypeError>,
    ) {
        let fact_context = self.type_fact_context();
        // Visited is tracked separately from the table: a type §1.1 refuses
        // gets no row, and keying the walk on the table alone would revisit it
        // for ever through a recursive declaration. A checkpoint root starts
        // from the dependencies' closed walk: their types and every component
        // already have their rows, and a root declares no type to change them.
        // A receiver the root's generic discharge proved can change the row of
        // a type the dependencies already reached; such a root walks them all.
        let memo_rows = self
            .finalization_memo
            .reuse()
            .filter(|memo| {
                let settled: usize = memo
                    .generics
                    .checked_receivers
                    .iter()
                    .map(|(_, receivers)| receivers.len())
                    .sum();
                let checked: usize = self
                    .impl_method_binders
                    .values()
                    .map(|binders| binders.checked_receivers.len())
                    .sum();
                settled == checked
            })
            .map(|memo| (memo.type_fact_visited.clone(), memo.type_fact_rows.clone()));
        if memo_rows.is_some() {
            self.finalization_memo
                .reused(|reused| reused.type_facts += 1);
        }
        let (mut visited, rows) = memo_rows.unwrap_or_default();
        let mut service = TypeFactService::new(fact_context, rows);
        // Each pending type carries the span of the accepted expression it came
        // from, so a refusal names a place in the user's program rather than
        // the start of the file. A component inherits its container's span.
        let mut refusals: BTreeMap<String, TypeError> = BTreeMap::new();
        let mut pending: Vec<(ResolvedTy, Span)> = resolved
            .iter()
            .filter(|(_, ty)| !visited.contains(*ty))
            .map(|(key, ty)| (ty.clone(), key.start..key.end))
            .collect();
        pending.sort_by(|left, right| {
            left.0
                .cmp(&right.0)
                .then_with(|| left.1.start.cmp(&right.1.start))
        });
        pending.dedup_by(|left, right| left.0 == right.0);
        while let Some((ty, span)) = pending.pop() {
            let key = TypeInstanceKey(ty.clone());
            if !visited.insert(key.clone()) {
                continue;
            }
            match service.require(&ty) {
                Err(crate::value_class::ClassError::RecursiveInstantiation { name }) => {
                    refusals.entry(format!("recursion:{name}")).or_insert_with(|| {
                        TypeError::new(
                            TypeErrorKind::ClassRecursion,
                            span.clone(),
                            format!(
                                "E_LIMIT_CLASS_RECURSION: `{name}` reaches itself through its own members at a growing instantiation, so it has no value class and no ownership obligation can be decided for it"
                            ),
                        )
                    });
                }
                // §1.1's `UnknownDeclaration` on a name `type_defs` actually
                // holds a definition for is a class-rule/registration
                // disagreement over a real declaration, not a legitimate
                // absence - `declared_type` found no answer for a name the
                // checker itself registered, so it must never be silent; it
                // fires in debug/test builds and is compiled out of release.
                Err(crate::value_class::ClassError::UnknownDeclaration { name })
                    if self.is_registered_nominal_path(&name) =>
                {
                    debug_assert!(
                        false,
                        "D369 totality gap: `{name}` is a declaration `type_defs` holds, \
                         but the §1.1 class rule refused it as `UnknownDeclaration` - a \
                         class-rule refusal on a user-written declaration must never be \
                         silent"
                    );
                }
                // Every other refusal is a legitimate absence a consumer
                // fails closed on: a template parameter the instance service
                // substitutes first, a name genuinely outside `type_defs`
                // (a checker-internal state), or a compiler-internal carrier
                // that is never the type of a value.
                Ok(_) | Err(_) => {}
            }
            let mut components = Vec::new();
            crate::type_facts::push_type_components(&ty, &mut components);
            pending.extend(
                components
                    .into_iter()
                    .map(|component| (component, span.clone())),
            );
        }
        let (fact_context, facts) = service.into_parts();
        if let Some(memo) = self.finalization_memo.record() {
            memo.type_fact_visited = visited;
            memo.type_fact_rows.clone_from(&facts);
        }
        (fact_context, facts, refusals.into_values().collect())
    }

    /// Retain declaration and proof state for instantiations that only become
    /// concrete in SIR. Body-local inference and diagnostics stay with the
    /// checker that admitted the program.
    fn trait_selection_checker(&self) -> Self {
        Self {
            defs: self.defs.clone(),
            subst: self.subst.clone(),
            scopes: self.scopes.clone(),
            registry: self.registry.clone(),
            type_defs: self.type_defs.clone(),
            type_aliases: self.type_aliases.clone(),
            trait_defs: self.trait_defs.clone(),
            trait_method_ids: self.trait_method_ids.clone(),
            trait_super: self.trait_super.clone(),
            trait_impls: self.trait_impls.clone(),
            lang_items: self.lang_items.clone(),
            dispatch: self.dispatch.clone(),
            fn_sigs: self.fn_sigs.clone(),
            impl_method_declaration_ids: self.impl_method_declaration_ids.clone(),
            impl_method_binders: self.impl_method_binders.clone(),
            impl_bounds: self.impl_bounds.clone(),
            active_trait_proofs: self.active_trait_proofs.clone(),
            current_type_param_bounds: self.current_type_param_bounds.clone(),
            serial_layouts: self.serial_layouts.clone(),
            trait_method_selections: Some(types::TraitMethodSelections::default()),
            ..Self::new(self.module_registry.clone())
        }
    }

    /// Capability queries during body checking need proof rows before the
    /// final handoff snapshot exists. Nested proofs inherit the active path.
    fn type_fact_context_with_selection(&self) -> TypeFactContext {
        let context = self.type_fact_context();
        if self.trait_selection.is_some() {
            return context;
        }
        context.with_trait_selection(Some(std::sync::Arc::new(std::sync::Mutex::new(
            self.trait_selection_checker(),
        ))))
    }

    /// Snapshot the declaration authority used to classify accepted types.
    fn type_fact_context(&self) -> TypeFactContext {
        let declarations = self.class_declarations();
        let identities = self.type_defs.keys().copied();
        let rendered = identities
            .filter_map(|id| {
                crate::value_class::ClassDeclarations::declared_type(&declarations, id).map(
                    |declaration| {
                        let mut declaration = declaration.into_owned();
                        declaration.builtin = self.defs.declared_builtin(id.declaration());
                        (id, declaration)
                    },
                )
            })
            .collect();
        TypeFactContext::new(rendered, self.registry.clone(), self.type_defs.clone())
            .with_defs(std::sync::Arc::new(self.defs.clone()))
            .with_aliases(
                self.type_aliases
                    .values()
                    .map(|alias| (alias.declaration, alias.clone()))
                    .collect(),
            )
            .with_serial_layouts(self.serial_layouts.clone())
            .with_generator_frames(
                self.registry
                    .generator_frame_types
                    .keys()
                    .map(|body| {
                        let frame = self.registry.resident_generator_frame(body);
                        (body.clone(), self.resolved_generator_frame(frame))
                    })
                    .collect(),
            )
            .with_impl_method_binders(self.impl_method_binders.clone())
            .with_trait_selection(self.trait_selection.clone())
            .with_display_method(
                self.lang_trait(crate::LangItem::Display)
                    .and_then(|display| self.trait_method_ids_of(display, "fmt"))
                    .map(|(_, method)| method),
            )
    }

    /// A generator frame's value types at the checker boundary. A type that
    /// cannot cross it holds no declared value the class could depend on.
    fn resolved_generator_frame(&self, frame: &[Ty]) -> Vec<ResolvedTy> {
        frame
            .iter()
            .filter_map(|ty| {
                let ty = self.normalize_for_use(ty).materialize_literal_defaults();
                ResolvedTy::from_ty(&ty).ok()
            })
            .collect()
    }

    /// The §1.1 declaration lookup backed by this checker's tables.
    pub(crate) fn class_declarations(&self) -> CheckerClassDeclarations<'_> {
        CheckerClassDeclarations {
            checker: self,
            assume_clone_bounds: false,
        }
    }

    pub(super) fn record_root_value_binding(&mut self, name: &str) {
        if self.current_module.is_none() {
            self.root_value_bindings.insert(name.to_string());
        }
    }

    /// The peer file the current item sits in, when it is not its module's
    /// entry file. A directory module assembles several files whose spans are
    /// file-relative, so a declaration identified only by its span names its
    /// peer file as well; the entry file keeps the bare span.
    pub(super) fn peer_file_tag(&self) -> Option<String> {
        let file = self.item_file_routing_token(
            self.current_module.as_deref(),
            self.current_item_source.as_ref(),
        )?;
        Some(
            std::path::Path::new(&file)
                .file_stem()?
                .to_string_lossy()
                .into_owned(),
        )
    }

    /// The canonical module identity that owns items registered/checked in the
    /// current context: the current graph module, or the ROOT
    /// unit's minted identity. This is the fn-sig mint chokepoint — root free
    /// functions key `{root_module}.{name}` exactly as they would when their
    /// module is imported (`scoped_module_item_name`'s bare-for-root behaviour
    /// is dead for the fn-sig family). `None` only for bare-by-design roots
    /// (REPL fragments, source-less roots).
    pub(super) fn canonical_fn_owner(&self) -> Option<&str> {
        self.current_module
            .as_deref()
            .or_else(|| self.defs.root_module_path())
    }

    /// Mint the declaration-table identity for a free function owned by a
    /// known lexical scope. A source-less root deliberately keeps its bare
    /// key; imported bindings are resolution facts and must never rename the
    /// declaration that shadows them.
    pub(super) fn declared_fn_identity(owner: Option<&str>, name: &str) -> String {
        owner
            .and_then(|owner| scoped_module_item_name(Some(owner), name))
            .unwrap_or_else(|| name.to_string())
    }

    /// Return the declaration-table identity for a free function.
    ///
    /// `owner` is supplied while minting a declaration or resolving a known
    /// lexical owner. Without an owner, an already-resolved signature key is
    /// re-anchored through named-import aliases or its declaration record.
    /// Actor and method identities use `::` and remain unchanged.
    pub(super) fn canonical_fn_identity(&self, owner: Option<&str>, name: &str) -> String {
        if name.contains("::") {
            return name.to_string();
        }
        if let Some(owner) = owner {
            return Self::declared_fn_identity(Some(owner), name);
        }
        if let Some((_, declaring_module)) = self.fn_def_spans.get(name) {
            return Self::declared_fn_identity(declaring_module.as_deref(), name);
        }
        if let Some(source) = self.import_fn_name_aliases.get(&(
            self.current_module.clone(),
            self.current_module_idx,
            name.to_string(),
        )) {
            return source.clone();
        }
        name.to_string()
    }

    /// The function or extern a bare callee names in the current file's
    /// scope, unless a local binding shadows it.
    pub(super) fn scoped_fn_declaration(&self, name: &str, shadowed: bool) -> Option<crate::DefId> {
        if shadowed {
            return None;
        }
        match self.current_declaration_module().and_then(|module| {
            self.scopes.item(
                self.scopes.namespace_of(module),
                Ident::from_symbol(Symbol::intern(name)),
            )
        }) {
            Some(scope::Binding::Fn(declaration)) => Some(declaration),
            _ => None,
        }
    }

    pub(super) fn named_item_declaration(
        &self,
        name: hew_parser::ast::Ident,
    ) -> Option<crate::DefId> {
        let site = self.scope_site()?;
        match self.scopes.value_head(&self.env, site, name)? {
            scope::Resolution::Def(id) | scope::Resolution::Member(id) => Some(id),
            scope::Resolution::Nominal(id) => Some(id.declaration()),
            _ => None,
        }
    }

    pub(super) fn type_declaration_identity(
        &self,
        declaration: &hew_parser::ast::TypeDecl,
    ) -> Option<crate::DefId> {
        if let hew_parser::ast::DeclarationOrigin::MachineEventType {
            machine_start,
            machine_end,
            machine_ordinal,
        } = declaration.origin
        {
            let owner =
                self.defs
                    .declaration(crate::DeclarationOccurrence::new_with_synthetic_ordinal(
                        self.current_declaration_module(),
                        &(machine_start..machine_end),
                        machine_ordinal,
                        crate::DeclarationKind::Machine,
                        0,
                    ))?;
            return self.defs.member_of_kind(
                owner,
                hew_parser::ast::sym::EVENT,
                crate::DeclarationKind::MachineEventType,
            );
        }
        self.named_item_declaration(declaration.name)
    }

    /// The callable a bare name denotes among the module's declarations, its
    /// imports and the prelude.
    pub(super) fn visible_fn_declaration(&self, ident: Ident) -> Option<crate::DefId> {
        self.visible_fn_item(ident)
            .map(|declaration| self.defs.callable(declaration))
    }

    fn visible_fn_item(&self, ident: Ident) -> Option<crate::DefId> {
        let name = ident.name.as_str();
        let has_signature = |id: &crate::DefId| self.fn_sigs.contains_key(id);
        if ident.ctx != hew_parser::ast::SyntaxContext::ROOT {
            return match self.scopes.value_head(&self.env, self.scope_site()?, ident) {
                Some(scope::Resolution::Def(id)) => Some(id).filter(has_signature),
                None => self
                    .defs
                    .lookup_builtin_callable(ident.name)
                    .filter(has_signature),
                _ => None,
            };
        }
        if let Some(declaration) = self
            .scoped_fn_declaration(name, false)
            .filter(has_signature)
        {
            return Some(declaration);
        }
        let canonical = Self::declared_fn_identity(self.canonical_fn_owner(), name);
        for key in [&canonical, name] {
            if self.fn_def_spans.contains_key(key) {
                if let Some(declaration) = self.signature_declaration(key).filter(has_signature) {
                    return Some(declaration);
                }
            }
        }
        for binding in [&canonical, name] {
            if let Some(source) = self.import_fn_name_aliases.get(&(
                self.current_module.clone(),
                self.current_module_idx,
                binding.to_string(),
            )) {
                return self.signature_declaration(source).filter(has_signature);
            }
        }
        [&canonical[..], name].iter().find_map(|key| {
            self.signature_declaration(key).filter(|id| {
                has_signature(id)
                    && !matches!(
                        self.defs.kind(*id),
                        crate::DeclarationKind::Variant | crate::DeclarationKind::MachineState
                    )
            })
        })
    }

    pub(super) fn callable_spelling(&self, id: crate::DefId) -> &str {
        if self.defs.is_builtin_callable(id) {
            self.defs.name(id).as_str()
        } else {
            self.defs.path(id)
        }
    }

    /// Record one call edge after canonicalizing both endpoints through the
    /// declaration identity authority.
    pub(super) fn record_call_edge(&mut self, target: &str) {
        let Some(source) = self.current_function.clone() else {
            return;
        };
        let source_identity = self.canonical_fn_identity(None, &source);
        let target_identity = self.canonical_fn_identity(None, target);
        self.call_graph
            .entry(source_identity)
            .or_default()
            .insert(target_identity);
    }

    /// Mint the compile's module identities before declaration inventory.
    ///
    /// One minting authority, run once at `check_program` entry: every graph
    /// module is interned under its canonical dotted identity (deduped by
    /// canonical source, so dual-import/peer-assembly spellings of one source
    /// resolve to one `ModuleId`), then the ROOT compilation unit is minted
    /// from its canonical source — reusing a graph module's identity when the
    /// root IS an importable source (root-vs-import provenance invariance).
    ///
    /// Source-less roots (synthetic stdlib floor roots from
    /// `rewrite_direct_stdlib_module_root`, unit-test programs without source
    /// paths) receive the reserved synthetic occurrence authority rather than
    /// borrowing a display-name namespace.
    fn mint_module_identities(&mut self, program: &Program) {
        self.defs = self.seed_defs.take().unwrap_or_default();
        self.defs.source_namespace = self.module_registry.source_namespace();
        let Some(module_graph) = &program.module_graph else {
            self.defs.mint_synthetic_root();
            return;
        };
        // Deterministic mint order: the topo order, root last.
        for mod_id in &module_graph.topo_order {
            if *mod_id == module_graph.root {
                continue;
            }
            let Some(module) = module_graph.modules.get(mod_id) else {
                continue;
            };
            self.module_registry
                .admit_module_sources(&module.source_paths);
            let canonical = self
                .module_registry
                .source_module_identity(mod_id, &module.source_paths);
            let minted = self
                .defs
                .mint_module(&canonical.dotted(), &module.source_paths);
            if let Some(leaf) = mod_id.segments.last() {
                self.scopes.bind_own_leaf(minted, *leaf);
            }
        }
        // Second pass — per-file identities for directory modules' peer
        // files: a peer file's declarations carry the
        // FILE's identity, so one declaration reached through peer assembly
        // and through a direct submodule import mints one owner. This runs
        // AFTER every graph module minted its primary source, so a peer
        // mint can never claim (and mis-render) another module's primary.
        for mod_id in &module_graph.topo_order {
            if *mod_id == module_graph.root {
                continue;
            }
            let Some(module) = module_graph.modules.get(mod_id) else {
                continue;
            };
            let canonical = self
                .module_registry
                .source_module_identity(mod_id, &module.source_paths)
                .dotted();
            for source in module.source_paths.iter().skip(1) {
                self.defs.mint_source_file_module(&canonical, source);
            }
        }
        let fragment_needs_root = self.repl_fragment && self.session_type_seed.is_none();
        let root = (!fragment_needs_root)
            .then(|| module_graph.modules.get(&module_graph.root))
            .flatten()
            .and_then(|root| self.defs.mint_root_module(&root.source_paths));
        if root.is_none() {
            self.defs.mint_synthetic_root();
        }
    }

    /// Mint source declaration identities before semantic registration.
    ///
    /// This is the only source-declaration mint pass. It walks the resolved
    /// module graph (including per-item defining-file provenance) so a root,
    /// file import, module import, or alias route reaches the same occurrence.
    /// Impl methods are completed at their semantic registration chokepoint,
    /// where the resolved receiver and trait identities are available.
    fn mint_source_declaration_identities(&mut self, program: &Program) {
        if let Some(graph) = &program.module_graph {
            for module_id in &graph.topo_order {
                let Some(module) = graph.modules.get(module_id) else {
                    continue;
                };
                let dotted = module_id.dotted();
                let namespace = if *module_id == graph.root {
                    NominalNamespace::RootBare
                } else {
                    NominalNamespace::Owned
                };
                let assembler = module
                    .source_paths
                    .first()
                    .and_then(|source| self.defs.module_for_source(source))
                    .or_else(|| self.defs.module_for_path(&dotted))
                    .or_else(|| {
                        (*module_id == graph.root)
                            .then(|| self.defs.root_module())
                            .flatten()
                    });
                for (item_index, (item, span)) in module.items.iter().enumerate() {
                    let source = graph
                        .item_source(module_id, item_index)
                        .or_else(|| module.source_paths.first());
                    // The file is the occurrence axis: two peer files whose
                    // items share a span must stay distinguishable.
                    let occurrence_module = source
                        .and_then(|source| self.defs.module_for_source(source))
                        .or(assembler);
                    // The render axis is the module being assembled, which is
                    // the module the checker keys by: `pkg/helpers.hew`'s
                    // `pub fn make` publishes as `pkg.make`. A peer file is
                    // never importable in its own right (E_PEER_IMPORT), so no
                    // second render of its declarations exists.
                    self.mint_item_declaration_identities(
                        occurrence_module,
                        assembler,
                        namespace,
                        item_index,
                        item,
                        span,
                    );
                }
                for (item_index, (item, span)) in module.items.iter().enumerate() {
                    let Item::Import(decl) = item else {
                        continue;
                    };
                    let file = graph
                        .item_source(module_id, item_index)
                        .or_else(|| module.source_paths.first())
                        .and_then(|source| self.defs.module_for_source(source))
                        .or(assembler);
                    if let Some(file) = file {
                        self.bind_import_in_scope(file, decl, span);
                    }
                }
            }
            // `Program::items` is the checker root surface. Some callers keep
            // the graph root's `items` empty, so it is not interchangeable
            // with `modules[root].items`. Repeated graph-root claims are
            // idempotent. Imported items never appear on this surface.
            let root = self.defs.root_module();
            for (item_index, (item, span)) in program.items.iter().enumerate() {
                self.mint_item_declaration_identities(
                    root,
                    root,
                    NominalNamespace::RootBare,
                    item_index,
                    item,
                    span,
                );
            }
            self.bind_root_imports_in_scope(program);
        } else {
            let root = self.defs.root_module();
            for (item_index, (item, span)) in program.items.iter().enumerate() {
                self.mint_item_declaration_identities(
                    root,
                    root,
                    NominalNamespace::RootBare,
                    item_index,
                    item,
                    span,
                );
            }
            self.bind_root_imports_in_scope(program);
        }
    }

    /// Bind the items of modules whose declarations an earlier run minted
    /// (the embedded builtin run checks over a fork of the compilation's
    /// table) in `namespace`, as minting would have.
    pub(super) fn declare_minted_items_in_scope(
        &mut self,
        files: &[crate::ModuleId],
        namespace: crate::ModuleId,
    ) {
        for &file in files {
            if file != namespace {
                self.scopes.join_namespace(file, namespace);
            }
        }
        let rows: Vec<_> = self
            .defs
            .ids()
            .filter(|id| {
                self.defs
                    .module(*id)
                    .is_some_and(|module| files.contains(&module))
            })
            .collect();
        for id in rows {
            let name = self.defs.name(id);
            match self.defs.owner(id) {
                Some(owner) => {
                    let resolution = scope::Resolution::of_member(&self.defs, id);
                    self.scopes.declare_member(owner, name, resolution);
                }
                None => {
                    if self
                        .scopes
                        .item(namespace, Ident::from_symbol(name))
                        .is_none()
                    {
                        if let Some(binding) = scope::Binding::of_item(&self.defs, id) {
                            self.scopes
                                .declare_item(namespace, Ident::from_symbol(name), binding);
                        }
                    }
                }
            }
        }
    }

    /// Bind a declaration of a compiler-registered prelude module in the
    /// prelude scope.
    pub(super) fn bind_prelude_item(&mut self, module: &str, name: &str) {
        let Some(module) = self.defs.module_for_path(module) else {
            return;
        };
        let name = Symbol::intern(name);
        if let Some(binding) = self
            .scopes
            .item(self.scopes.namespace_of(module), Ident::from_symbol(name))
        {
            self.scopes.bind_prelude(name, binding);
        }
    }

    /// Bind `std.builtins` in the prelude scope.
    pub(super) fn bind_builtins_prelude_in_scope(&mut self) {
        // Publish types, traits and the source functions selected by the
        // prelude manifest. Compiler-owned callables use the builtin catalog.
        // A declared trait takes precedence over an internal builtin type
        // with the same name (`Iterator`).
        if let Some(builtins) = self.defs.module_for_path("std.builtins") {
            let namespace = self.scopes.namespace_of(builtins);
            for export in crate::stdlib_authority::authority().prelude_exports() {
                if export.module == "std.builtins" {
                    if let Some(binding @ scope::Binding::Fn(_)) =
                        self.scopes.item(namespace, Ident::new(&export.name))
                    {
                        let name = export.alias.as_ref().unwrap_or(&export.name);
                        self.scopes.bind_prelude(Symbol::intern(name), binding);
                    }
                }
            }
            for (name, binding) in self.scopes.items(namespace) {
                let existing = self.scopes.prelude_binding(name);
                let publish = match binding {
                    scope::Binding::Type(_) | scope::Binding::Actor(_) => existing.is_none(),
                    scope::Binding::Trait(_) => {
                        existing.is_none() || matches!(existing, Some(scope::Binding::Builtin(_)))
                    }
                    _ => false,
                };
                if publish {
                    self.scopes.bind_prelude(name, binding);
                }
            }
        }
    }

    fn bind_root_imports_in_scope(&mut self, program: &Program) {
        let Some(root) = self.defs.root_module() else {
            return;
        };
        for (item, span) in &program.items {
            if let Item::Import(decl) = item {
                self.bind_import_in_scope(root, decl, span);
            }
        }
    }

    /// Bind one import declaration in its file's scope: a whole-module import
    /// binds the module under its alias or last segment, a selection binds
    /// each selected item under its alias or name, and a file import binds
    /// every item of the imported file.
    pub(super) fn bind_import_in_scope(
        &mut self,
        file: crate::ModuleId,
        decl: &hew_parser::ast::ImportDecl,
        span: &Span,
    ) {
        self.bind_import_to(file, decl, Some(span), None);
    }

    /// Bind an import declaration whose module registration minted `target`;
    /// without it, the module the declaration's resolved source or path
    /// names.
    pub(super) fn bind_import_to(
        &mut self,
        file: crate::ModuleId,
        decl: &hew_parser::ast::ImportDecl,
        span: Option<&Span>,
        target: Option<crate::ModuleId>,
    ) {
        if Self::is_synthetic_declaration_only_import(decl, span) {
            return;
        }
        let Some(target) = target.or_else(|| {
            decl.resolved_source_paths
                .first()
                .and_then(|source| self.defs.module_for_source(source))
                .or_else(|| self.defs.module_for_path(&decl.path.to_string()))
        }) else {
            return;
        };
        let site = scope::ImportSite::new(file, span.unwrap_or(&(0..0)));
        let namespace = self.scopes.namespace_of(target);
        if decl.publishes_file_items() {
            self.scopes.record_file_import(file, namespace);
            for (name, binding) in self.scopes.items(namespace) {
                if self.binding_is_importable(file, binding) {
                    self.scopes.bind_import(file, name, binding, site);
                }
            }
            if let Some(name) = decl
                .file_path
                .as_deref()
                .and_then(|path| std::path::Path::new(path).file_stem())
                .and_then(std::ffi::OsStr::to_str)
            {
                self.scopes.bind_import(
                    file,
                    hew_parser::ast::Symbol::intern(name),
                    scope::Binding::Module(target),
                    site,
                );
            }
            return;
        }
        // A selection also binds its module for qualified siblings. A plain
        // selection yields to a whole import or an explicit `self` selector.
        if let Some(module) = decl.module_binding() {
            if decl
                .spec
                .as_ref()
                .is_none_or(hew_parser::ast::ImportSpec::has_module_marker)
            {
                self.scopes
                    .bind_import(file, module.name, scope::Binding::Module(target), site);
            } else {
                self.scopes
                    .bind_implicit_module_import(file, module.name, target, site);
            }
        }
        if let Some(spec) = &decl.spec {
            for selected in spec.items() {
                if let Some(binding) = self
                    .scopes
                    .item(namespace, Ident::from_symbol(selected.name.name))
                {
                    let bound = selected.alias.unwrap_or(selected.name);
                    if self.binding_is_importable(file, binding) {
                        self.scopes.bind_import(file, bound.name, binding, site);
                    } else if let (Some(span), Some(declaration)) =
                        (span, Self::bound_declaration(binding))
                    {
                        self.refuse_private_import(file, declaration, bound, span);
                    }
                }
            }
        }
    }

    fn binding_is_importable(&self, file: crate::ModuleId, binding: scope::Binding) -> bool {
        Self::bound_declaration(binding)
            .is_none_or(|declaration| self.declaration_is_visible_from(declaration, file))
    }

    fn bound_declaration(binding: scope::Binding) -> Option<crate::DefId> {
        match binding.resolution() {
            scope::Resolution::Nominal(id) => Some(id.declaration()),
            scope::Resolution::Def(id) => Some(id),
            _ => None,
        }
    }

    pub(super) fn current_declaration_module(&self) -> Option<crate::ModuleId> {
        let source = self
            .current_item_source
            .as_deref()
            .and_then(|source| self.defs.module_for_source(source));
        let namespace = self
            .current_module
            .as_deref()
            .and_then(|module| self.defs.module_for_path(module))
            .or_else(|| {
                self.registration_origin_module
                    .as_deref()
                    .and_then(|module| self.defs.module_for_path(module))
            });
        namespace.map_or_else(
            || source.or_else(|| self.defs.root_module()),
            |namespace| {
                Some(
                    source
                        .filter(|file| self.scopes.namespace_of(*file) == namespace)
                        .unwrap_or(namespace),
                )
            },
        )
    }

    /// Resolve a declaration path the checker holds: its canonical render, or
    /// the other name a nominal answers to in its namespace. The published
    /// identity view carries only canonical renders.
    pub(super) fn lookup_declaration(&self, path: &str) -> Option<crate::DefId> {
        self.defs.lookup_path(path).or_else(|| {
            self.nominal_namespace_claims
                .get(path)
                .and_then(|occurrence| self.defs.declaration(*occurrence))
        })
    }

    pub(super) fn require_declaration_path(
        &mut self,
        path: &str,
        span: &std::ops::Range<usize>,
    ) -> Option<crate::DefId> {
        if let Some(declaration) = self.lookup_declaration(path) {
            return Some(declaration);
        }
        self.errors.push(TypeError::new(
            TypeErrorKind::CheckerInvariant,
            span.clone(),
            format!("checker identity table has no source declaration `{path}`. Report this compiler bug"),
        ));
        None
    }

    /// Mint the actor and receive-handler identities for one lambda actor.
    ///
    /// The `actor |msg| { .. }` expression has no source name, so its exact
    /// span is its occurrence key. Both identities are established here, in
    /// the resolver that owns declaration minting; HIR looks them up by the
    /// same site.
    ///
    /// A trait default is checked once but lowered once per impl that
    /// inherits it, each copy with its own `Self`, so a lambda actor in one
    /// gets one identity per inheriting body instead.
    pub(super) fn declare_lambda_actor(&mut self, span: &std::ops::Range<usize>) {
        let key = SpanKey::in_module(span, self.current_module_idx);
        let Some(slot) = self.checking_trait_default else {
            let path = crate::def_table::lambda_actor_declaration_path(
                self.current_module.as_deref(),
                self.peer_file_tag().as_deref(),
                span,
            );
            self.mint_lambda_actor(span, 0, path, key, None);
            return;
        };
        for (ordinal, body) in self
            .defs
            .default_impl_bodies_of(slot)
            .into_iter()
            .enumerate()
        {
            let path = crate::def_table::lambda_actor_declaration_path(
                Some(self.defs.path(body)),
                None,
                span,
            );
            self.mint_lambda_actor(span, ordinal, path, key.clone(), Some(body));
        }
    }

    fn mint_lambda_actor(
        &mut self,
        span: &std::ops::Range<usize>,
        ordinal: usize,
        actor_path: String,
        key: SpanKey,
        default_body: Option<crate::DefId>,
    ) {
        let module = self.current_declaration_module();
        let handler_path = crate::def_table::lambda_actor_handler_path(&actor_path);
        let mut minted: Vec<crate::DefId> = Vec::new();
        for (kind, name, path) in [
            (
                crate::DeclarationKind::Actor,
                Symbol::intern("actor"),
                actor_path.clone(),
            ),
            (
                crate::DeclarationKind::ActorReceive,
                Symbol::intern("call"),
                handler_path,
            ),
        ] {
            let occurrence = crate::DeclarationOccurrence::new(module, span, kind, ordinal);
            match self.defs.declare(
                occurrence,
                Ident::from_symbol(name),
                minted.first().copied(),
                path,
            ) {
                Ok(declaration) => minted.push(declaration),
                Err(error) => {
                    self.errors.push(TypeError::new(
                        TypeErrorKind::CheckerInvariant,
                        span.clone(),
                        format!(
                            "lambda actor identity conflicts with an existing declaration: {error}. Report this compiler bug"
                        ),
                    ));
                    return;
                }
            }
        }
        let [actor, handler] = <[crate::DefId; 2]>::try_from(minted)
            .expect("one actor and one handler identity per lambda actor");
        self.lambda_actor_declarations.insert(
            crate::actor_protocol::LambdaActorSite {
                span: key,
                default_body,
            },
            crate::actor_protocol::LambdaActorIdentity {
                actor,
                handler,
                path: actor_path,
            },
        );
    }

    pub(super) fn require_declaration_occurrence(
        &mut self,
        span: &std::ops::Range<usize>,
        kind: crate::DeclarationKind,
        ordinal: usize,
    ) -> Option<crate::DefId> {
        let occurrence = crate::DeclarationOccurrence::new_with_synthetic_ordinal(
            self.current_declaration_module(),
            span,
            self.current_item_ordinal,
            kind,
            ordinal,
        );
        if let Some(declaration) = self.defs.declaration(occurrence) {
            return Some(declaration);
        }
        self.errors.push(TypeError::new(
            TypeErrorKind::CheckerInvariant,
            span.clone(),
            format!(
                "checker identity table has no {kind:?} declaration at exact source occurrence. Report this compiler bug"
            ),
        ));
        None
    }

    fn selected_entry_item<'a>(
        &mut self,
        program: &'a Program,
        selected_entry: crate::DeclarationOccurrence,
        test_mode: bool,
    ) -> Option<(
        crate::DeclarationOccurrence,
        &'a FnDecl,
        &'a std::ops::Range<usize>,
    )> {
        let source_module = test_mode
            .then_some(self.test_entry_module.as_ref())
            .flatten();
        let graph = program.module_graph.as_ref();
        let (owner, items, merged) = if let Some(source_module) = source_module {
            let Some(module) = graph.and_then(|graph| graph.modules.get(source_module)) else {
                self.errors.push(TypeError::new(
                    TypeErrorKind::TestSignature,
                    selected_entry.span(),
                    "selected test source module is absent from this compilation",
                ));
                return None;
            };
            (
                self.defs.module_for_path(&source_module.dotted()),
                module.items.as_slice(),
                module.source_paths.len() > 1,
            )
        } else {
            (self.defs.root_module(), program.items.as_slice(), false)
        };
        let matched = items
            .iter()
            .enumerate()
            .find_map(|(item_index, (item, span))| {
                let Item::Function(declaration) = item else {
                    return None;
                };
                let file = source_module
                    .and_then(|id| graph?.item_source(id, item_index))
                    .and_then(|path| self.defs.module_for_source(path))
                    .or(owner);
                let occurrence = crate::DeclarationOccurrence::new_with_synthetic_ordinal(
                    file,
                    span,
                    item_index,
                    crate::DeclarationKind::Function,
                    0,
                );
                let matches = if selected_entry.module().is_some() {
                    selected_entry == occurrence
                } else if merged {
                    selected_entry == crate::DeclarationOccurrence::test_item(span, item_index)
                } else {
                    selected_entry.with_module(file) == occurrence
                };
                matches.then_some((occurrence, declaration, span))
            });
        if matched.is_none() {
            self.errors.push(TypeError::new(
                if test_mode {
                    TypeErrorKind::TestSignature
                } else {
                    TypeErrorKind::CheckerInvariant
                },
                selected_entry.span(),
                if test_mode {
                    "selected test occurrence is not a root function in this compilation"
                } else {
                    "selected process entry occurrence is not a root function in this compilation. Report this compiler bug"
                },
            ));
        }
        matched
    }

    fn classify_entry_exit_action(
        &mut self,
        return_type: Ty,
        span: &std::ops::Range<usize>,
        resolved_fn_sigs: &HashMap<crate::DefId, FnSig>,
    ) -> Option<EntryExitAction> {
        let resolved_return_type = ResolvedTy::from_ty(&return_type).ok();
        match return_type {
            Ty::Unit => Some(EntryExitAction::Unit),
            integer if EntryIntegerType::from_ty(&integer).is_some() => Some(
                EntryExitAction::Integer(EntryIntegerType::from_ty(&integer)?),
            ),
            Ty::Named {
                head: crate::TypeHead::Builtin(crate::BuiltinType::Result),
                args,
                ..
            } if matches!(args.as_slice(), [Ty::Unit, _]) => {
                let error_ty = args[1].clone();
                if !self.type_satisfies_lang_trait(&error_ty, crate::LangItem::Error) {
                    let error_name = error_ty.user_facing();
                    self.report_error_with_suggestions(
                        TypeErrorKind::BoundsNotSatisfied,
                        span,
                        format!(
                            "process entry error type `{error_name}` does not satisfy the bound `Error`"
                        ),
                        vec![format!(
                            "implement `Error` for `{error_name}`, or declare `fails dyn Error`"
                        )],
                    );
                    return None;
                }
                // An erased entry error renders through its vtable rather
                // than a concrete declaration: the slot the coercion site
                // published is the whole realization.
                if let Ty::TraitObject { traits } = &error_ty {
                    let display = self.lang_trait(crate::LangItem::Display)?;
                    let generics::DynLayoutSlot { slot, method, .. } =
                        self.dyn_layout_slot_of(traits, display, "fmt", span)?;
                    return Some(EntryExitAction::Result {
                        result_ty: resolved_return_type?,
                        error_ty: ResolvedTy::from_ty(&error_ty).ok()?,
                        display: EntryDisplayTarget::DynSlot { slot, method },
                    });
                }
                let resolved_error_ty = ResolvedTy::from_ty(&error_ty).ok()?;
                let Some(selection) = self.select_display_method(&resolved_error_ty) else {
                    self.errors.push(TypeError::new(
                        TypeErrorKind::BoundsNotSatisfied,
                        span.clone(),
                        format!(
                            "process entry error type `{}` has no resolved Display format target",
                            error_ty.user_facing()
                        ),
                    ));
                    return None;
                };
                let display_declaration = selection.declaration;
                let Some(display_signature) = resolved_fn_sigs.get(&display_declaration) else {
                    self.errors.push(TypeError::new(
                        TypeErrorKind::CheckerInvariant,
                        span.clone(),
                        format!(
                            "checker has no resolved signature for entry Display target `{}`. Report this compiler bug",
                            self.defs.display(display_declaration)
                        ),
                    ));
                    return None;
                };
                let instance = if display_signature.type_params.is_empty() {
                    EntryCallableInstance::Declared
                } else {
                    EntryCallableInstance::Generic {
                        type_args: selection.impl_arguments,
                    }
                };
                Some(EntryExitAction::Result {
                    result_ty: resolved_return_type?,
                    error_ty: resolved_error_ty,
                    display: EntryDisplayTarget::Declared {
                        declaration: display_declaration,
                        instance,
                    },
                })
            }
            unsupported => {
                self.errors.push(TypeError::new(
                    TypeErrorKind::MainSignature,
                    span.clone(),
                    format!(
                        "process entry must return `()`, an integer, or `Result<(), E>`; found `{}`",
                        unsupported.user_facing()
                    ),
                ));
                None
            }
        }
    }

    /// Record how each `fails` handler's declared error renders when it has
    /// no caller. A one-way submission through a mailbox view turns the
    /// handler's `Err(e)` into the actor's own fault, and the fault carries
    /// the error's text; a handler whose error the checker cannot render is
    /// refused at the submission rather than faulting with nothing to say.
    fn attach_receive_failure_displays(&mut self, resolved_fn_sigs: &HashMap<crate::DefId, FnSig>) {
        let mut targets: HashMap<crate::DefId, crate::actor_protocol::ReceiveFailureDisplay> =
            HashMap::new();
        for handler in self.receive_fails_methods.clone() {
            let Some(sig) = resolved_fn_sigs.get(&handler) else {
                continue;
            };
            let Some((_, error_ty)) = sig.return_type.as_result() else {
                continue;
            };
            let error_ty = self.subst.resolve(error_ty);
            if let Some(target) = self.receive_failure_display(&error_ty, resolved_fn_sigs) {
                targets.insert(handler, target);
                continue;
            }
            if let Some(span) = self.view_submitted_fails_methods.get(&handler).cloned() {
                let handler = self.defs.name(handler);
                self.report_error(
                    TypeErrorKind::BoundsNotSatisfied,
                    &span,
                    format!(
                        "`{handler}` fails with `{}`, which has no `impl Display` body to render \
                         the fault a one-way submission raises; give the error type a `Display` \
                         impl, or call `{handler}` on the actor handle to receive its failure",
                        error_ty.user_facing()
                    ),
                );
            }
        }
        for descriptor in self.actor_protocol_descriptors.values_mut() {
            for handler in &mut descriptor.handlers {
                handler.declared_failure =
                    self.receive_fails_methods.contains(&handler.declaration);
                handler.failure_display = targets.get(&handler.declaration).cloned();
            }
        }
    }

    /// The rendering for one declared failure type, or `None` when the
    /// checker cannot name one.
    fn receive_failure_display(
        &mut self,
        error_ty: &Ty,
        resolved_fn_sigs: &HashMap<crate::DefId, FnSig>,
    ) -> Option<crate::actor_protocol::ReceiveFailureDisplay> {
        if matches!(error_ty, Ty::String) {
            return Some(crate::actor_protocol::ReceiveFailureDisplay::Identity);
        }
        let receiver = ResolvedTy::from_ty(error_ty).ok()?;
        let selected = self.select_display_method(&receiver)?;
        let declaration = selected.declaration;
        let signature = resolved_fn_sigs.get(&declaration)?;
        let instance = if signature.type_params.is_empty() {
            EntryCallableInstance::Declared
        } else {
            EntryCallableInstance::Generic {
                type_args: selected.impl_arguments,
            }
        };
        Some(crate::actor_protocol::ReceiveFailureDisplay::Declared {
            declaration,
            instance,
        })
    }

    fn classify_entry_exit_plan(
        &mut self,
        program: &Program,
        resolved_fn_sigs: &HashMap<crate::DefId, FnSig>,
    ) -> Option<EntryExitPlan> {
        let (occurrence, span) =
            if let Some(selection) = self.entry_selection {
                let (occurrence, _, span) = self.selected_entry_item(program, selection, false)?;
                (occurrence, span)
            } else {
                program.items.iter().enumerate().find_map(
                    |(item_index, (item, span))| match item {
                        Item::Function(declaration)
                            if declaration.name == Ident::new("main")
                                && declaration.type_params.as_ref().is_none_or(Vec::is_empty) =>
                        {
                            Some((
                                crate::DeclarationOccurrence::new_with_synthetic_ordinal(
                                    self.defs.root_module(),
                                    span,
                                    item_index,
                                    crate::DeclarationKind::Function,
                                    0,
                                ),
                                span,
                            ))
                        }
                        _ => None,
                    },
                )?
            };
        let entry = self.defs.declaration(occurrence)?;
        if resolved_fn_sigs
            .get(&entry)
            .is_some_and(|signature| !signature.params.is_empty())
        {
            let mut error = TypeError::new(
                TypeErrorKind::MainSignature,
                span.clone(),
                format!(
                    "process entry `{}` must not take parameters",
                    self.defs.display(entry)
                ),
            );
            error = error.with_suggestion(
                "read command-line arguments with `os.args()` after `import std.os;`".to_string(),
            );
            self.errors.push(error);
            return None;
        }
        let Some(return_type) = resolved_fn_sigs
            .get(&entry)
            .map(|signature| signature.return_type.clone())
        else {
            self.errors.push(TypeError::new(
                TypeErrorKind::CheckerInvariant,
                span.clone(),
                format!(
                    "checker has no resolved signature for process entry `{}`. Report this compiler bug",
                    self.defs.display(entry)
                ),
            ));
            return None;
        };
        let action = self.classify_entry_exit_action(return_type, span, resolved_fn_sigs)?;

        Some(EntryExitPlan { entry, action })
    }

    /// Publish every selected test root in discovery order. A bad selection
    /// invalidates the whole batch so a downstream dispatcher cannot execute
    /// a partial set after checking reported a signature error.
    fn classify_test_entry_plans(
        &mut self,
        program: &Program,
        resolved_fn_sigs: &HashMap<crate::DefId, FnSig>,
    ) -> Vec<TestEntryPlan> {
        let Some(selections) = self.test_entry_selections.clone() else {
            return Vec::new();
        };
        let mut seen = HashSet::new();
        let mut plans = Vec::with_capacity(selections.len());
        let count = selections.len();
        for selection in selections {
            let Some((occurrence, declaration, span)) =
                self.selected_entry_item(program, selection, true)
            else {
                continue;
            };
            let mark = self.errors.len();
            if let Some(plan) =
                self.classify_test_entry(occurrence, declaration, span, resolved_fn_sigs, &mut seen)
            {
                plans.push(plan);
            }
            if self.test_entry_module.is_some() && self.errors.len() > mark {
                let file = occurrence
                    .module()
                    .and_then(|id| self.defs.module_source(id));
                for error in &mut self.errors[mark..] {
                    if error.source_module.is_none() {
                        error.source_module = file.map(|path| path.display().to_string());
                    }
                }
            }
        }
        if plans.len() == count {
            plans
        } else {
            Vec::new()
        }
    }

    fn classify_test_entry(
        &mut self,
        occurrence: crate::DeclarationOccurrence,
        declaration: &FnDecl,
        span: &Span,
        resolved_fn_sigs: &HashMap<crate::DefId, FnSig>,
        seen: &mut HashSet<crate::DeclarationOccurrence>,
    ) -> Option<TestEntryPlan> {
        if !seen.insert(occurrence) {
            self.errors.push(TypeError::new(
                TypeErrorKind::TestSignature,
                occurrence.span(),
                "the same test root was selected more than once",
            ));
            return None;
        }
        if declaration
            .type_params
            .as_ref()
            .is_some_and(|params| !params.is_empty())
            || declaration.where_clause.is_some()
            || declaration.is_generator
        {
            self.errors.push(TypeError::new(
                TypeErrorKind::TestSignature,
                span.clone(),
                format!(
                    "test `{}` must have no type parameters and cannot be a generator",
                    declaration.name
                ),
            ));
            return None;
        }
        let Some(entry) = self.defs.declaration(occurrence) else {
            // A duplicate has already been diagnosed at both definitions.
            if self
                .errors
                .iter()
                .any(|error| error.kind == TypeErrorKind::DuplicateDefinition)
            {
                return None;
            }
            self.errors.push(TypeError::new(
                TypeErrorKind::TestSignature,
                span.clone(),
                "selected test has no checker declaration identity",
            ));
            return None;
        };
        let Some(signature) = resolved_fn_sigs.get(&entry) else {
            self.errors.push(TypeError::new(
                TypeErrorKind::TestSignature,
                span.clone(),
                "selected test has no resolved signature",
            ));
            return None;
        };
        let error_mark = self.errors.len();
        let action =
            self.classify_entry_exit_action(signature.return_type.clone(), span, resolved_fn_sigs);
        let Some(action) = action else {
            for error in &mut self.errors[error_mark..] {
                error.kind = TypeErrorKind::TestSignature;
                error.message = error.message.replace("process entry", "test");
            }
            if self.errors.len() == error_mark {
                self.errors.push(TypeError::new(
                    TypeErrorKind::TestSignature,
                    span.clone(),
                    "test return type has no executable exit conversion",
                ));
            }
            return None;
        };
        let benchmark = declaration
            .attributes
            .iter()
            .any(|attribute| attribute.name == "bench");
        let arguments = self.classify_test_entry_arguments(signature, benchmark, span)?;
        Some(TestEntryPlan {
            benchmark,
            entry,
            action,
            arguments,
        })
    }

    fn classify_test_entry_arguments(
        &mut self,
        signature: &FnSig,
        benchmark: bool,
        span: &Span,
    ) -> Option<Vec<ResolvedTy>> {
        let arguments = signature
            .params
            .iter()
            .map(|parameter| {
                ResolvedTy::from_ty(&self.normalize_for_use(&self.subst.resolve(&parameter.ty)))
            })
            .collect::<Result<Vec<_>, _>>();
        let Ok(arguments) = arguments else {
            self.errors.push(TypeError::new(
                TypeErrorKind::TestSignature,
                span.clone(),
                "property parameters must have concrete types",
            ));
            return None;
        };
        if benchmark {
            let valid = matches!(arguments.as_slice(), [ty] if ty.nominal_instance(&self.defs)
                .is_some_and(|instance| self.defs.path(instance.nominal.declaration()) == "std.bench.Bencher"));
            if !valid {
                self.errors.push(TypeError::new(
                    TypeErrorKind::TestSignature,
                    span.clone(),
                    "benchmark must take exactly one std.bench.Bencher parameter",
                ));
                return None;
            }
        } else if let Some(ty) = arguments.iter().find(|ty| !self.is_generatable(ty)) {
            self.errors.push(TypeError::new(
                TypeErrorKind::TestSignature,
                span.clone(),
                format!(
                    "property parameter `{}` has no structural generator",
                    ty.user_facing()
                ),
            ));
            return None;
        }
        Some(arguments)
    }

    #[expect(
        clippy::too_many_lines,
        reason = "one exhaustive source-declaration inventory keeps the identity boundary closed"
    )]
    /// Inventory one parsed item's declarations under `module`.
    ///
    /// `module` is the OCCURRENCE axis: the file the item was parsed from, so
    /// two files whose items share a span stay distinguishable. `owner` is the
    /// PATH axis: the module the checker keys the declaration under. They
    /// differ for a directory module's peer files, whose items are reachable
    /// as `{assembler}.{name}` even though each file has its own identity;
    /// `owner` defaults to `module` everywhere else.
    ///
    /// The declaration path is the spelling the checker keys that declaration
    /// by, so later lookups resolve without a second render:
    /// * free and extern functions are always module-scoped
    ///   (`{module}.{name}`; the root unit's own path for root functions);
    /// * nominal declarations (types, traits, records, actors, supervisors,
    ///   machines, consts) render as [`NominalNamespace`] says, and claim
    ///   the other name they answer to in that namespace.
    fn mint_item_declaration_identities(
        &mut self,
        module: Option<crate::ModuleId>,
        owner: Option<crate::ModuleId>,
        namespace: NominalNamespace,
        item_ordinal: usize,
        item: &Item,
        span: &std::ops::Range<usize>,
    ) {
        use crate::{DeclarationKind as Kind, DeclarationOccurrence as Occurrence};

        let namespace_module = owner.or(module);
        if let (Some(file), Some(namespace_module)) = (module, namespace_module) {
            if file != namespace_module {
                self.scopes.join_namespace(file, namespace_module);
            }
        }
        let module_path = owner.or(module).and_then(|owner| {
            let path = self.defs.module_path(owner);
            (path != "#synthetic-root").then(|| path.to_string())
        });
        let occurrence_owner = module.map(|file| self.defs.module_path(file).to_string());
        let fn_path = |leaf: &str| {
            module_path
                .as_ref()
                .map_or_else(|| leaf.to_string(), |module| format!("{module}.{leaf}"))
        };
        // The primary render is the spelling `ResolvedTy::Named` carries for
        // the nominal downstream, because that is what every later
        // declaration-derived key (`HirTypeDecl::qualified_name`, the MIR
        // layout tables) renders from.
        let owner_path = |leaf: &str| match namespace {
            NominalNamespace::RootBare => leaf.to_string(),
            NominalNamespace::Owned => fn_path(leaf),
        };
        // The OTHER name the same declaration answers to. A root nominal is
        // bare but its module still owns it, and the checker's own registries
        // (`trait_defs`, `type_def_spans`, the visibility index) key it
        // `{module}.{leaf}`. The identity table keeps the one canonical render;
        // the other name is only claimed in the namespace, so a second
        // declaration answering to it is a duplicate definition.
        let nominal_alias = |leaf: &str| match namespace {
            NominalNamespace::RootBare => module_path
                .as_ref()
                .map(|module| format!("{module}.{leaf}")),
            NominalNamespace::Owned => None,
        };
        if let (Item::Import(decl), Some(file)) = (item, module) {
            self.bind_import_in_scope(file, decl, span);
        }
        let machine_event_owner = if let Item::TypeDecl(decl) = item {
            if let hew_parser::ast::DeclarationOrigin::MachineEventType {
                machine_start,
                machine_end,
                machine_ordinal,
            } = decl.origin
            {
                let machine_span = machine_start..machine_end;
                let occurrence = Occurrence::new_with_synthetic_ordinal(
                    module,
                    &machine_span,
                    machine_ordinal,
                    Kind::Machine,
                    0,
                );
                self.defs
                    .declaration(occurrence)
                    .map(|owner| (owner, format!("{}.Event", self.defs.path(owner))))
            } else {
                None
            }
        } else {
            None
        };
        // `alias` marks the other name a nominal answers to in its namespace.
        // It is claimed there for collision reporting and never becomes a
        // second spelling of the declaration's identity.
        // Declares one row and answers its identity, which a member row takes
        // as its owner.
        let mut minted_types: Vec<crate::DefId> = Vec::new();
        let item_visibility = match item {
            Item::Const(decl) => decl.visibility,
            Item::TypeDecl(decl) => decl.visibility,
            Item::TypeAlias(decl) => decl.visibility,
            Item::Trait(decl) => decl.visibility,
            Item::Function(decl) => decl.visibility,
            Item::Actor(decl) => decl.visibility,
            Item::Supervisor(decl) => decl.visibility,
            Item::Machine(decl) => decl.visibility,
            Item::Record(decl) => decl.visibility,
            Item::Macro(_)
            | Item::MacroCall(_)
            | Item::Import(_)
            | Item::Impl(_)
            | Item::ExternBlock(_) => hew_parser::ast::Visibility::Pub,
        };
        let mut declare = |kind: Kind,
                           ordinal: usize,
                           name: hew_parser::ast::Ident,
                           owner: Option<crate::DefId>,
                           path: String,
                           alias: bool|
         -> Option<crate::DefId> {
            let occurrence =
                Occurrence::new_with_synthetic_ordinal(module, span, item_ordinal, kind, ordinal);
            let mut minted = None;
            if alias && name.ctx != hew_parser::ast::SyntaxContext::ROOT {
                return None;
            }
            let collision = if alias {
                let claimant = self
                    .defs
                    .occurrence_by_path(&path)
                    .or_else(|| self.nominal_namespace_claims.get(&path).copied());
                match claimant {
                    Some(claimant) if claimant != occurrence => Some(claimant),
                    Some(_) => None,
                    None => {
                        self.nominal_namespace_claims
                            .insert(path.clone(), occurrence);
                        None
                    }
                }
            } else {
                match self.defs.declare(occurrence, name, owner, path.clone()) {
                    Ok(id) => {
                        minted = Some(id);
                        if matches!(kind, Kind::Type | Kind::Record | Kind::MachineEventType) {
                            minted_types.push(id);
                        }
                        if let Some(owner) = owner {
                            let resolution = scope::Resolution::of_member(&self.defs, id);
                            self.scopes.declare_member(owner, name.name, resolution);
                        } else {
                            self.defs.set_visibility(id, item_visibility);
                            if let (Some(namespace_module), Some(binding)) =
                                (namespace_module, scope::Binding::of_item(&self.defs, id))
                            {
                                self.scopes.declare_item(namespace_module, name, binding);
                            }
                        }
                        self.nominal_namespace_claims
                            .get(&path)
                            .copied()
                            .filter(|claimant| *claimant != occurrence)
                    }
                    // An `extern "C"` symbol is the one declaration form where
                    // two occurrences under one path are genuinely one
                    // declaration: the linker binds every call to a single
                    // implementation, the checker keys every declaration of
                    // the symbol by the same fn-sig path, and the extern table
                    // resolves the redeclaration against the established ABI
                    // contract. Peer files of one directory module routinely
                    // re-declare a runtime symbol, so binding the further
                    // occurrence is what keeps their declarations resolvable.
                    Err(crate::def_table::DeclarationIdentityError::PathAlreadyDeclared {
                        established_occurrence,
                        ..
                    }) if kind == Kind::ExternFunction => {
                        let established = self.defs.declaration(established_occurrence)?;
                        self.defs.bind_redeclaration(occurrence, established);
                        None
                    }
                    Err(crate::def_table::DeclarationIdentityError::PathAlreadyDeclared {
                        established_occurrence,
                        ..
                    }) => Some(established_occurrence),
                    Err(
                        error @ crate::def_table::DeclarationIdentityError::SecondSpelling {
                            ..
                        },
                    ) => {
                        self.errors.push(TypeError::new(
                            TypeErrorKind::CheckerInvariant,
                            span.clone(),
                            format!("internal compiler error: {error}. Report this compiler bug"),
                        ));
                        None
                    }
                }
            };
            let Some(established_occurrence) = collision else {
                return minted;
            };
            // Everything else is a redefinition. Registration reports the
            // ones it can see, which is one file at a time; a collision
            // ACROSS files that share one namespace — two peer files of a
            // directory module, or a root and the file imports flattened into
            // it — is invisible there, because each file registers on its own
            // and only the shared path collides. Report exactly that case
            // here, naming both files, so the user never sees the identity
            // table's internal "no declaration" wording instead of a
            // duplicate definition.
            let established_module = established_occurrence.module();
            if established_module == module
                || !self.reported_declaration_collisions.insert(path.clone())
            {
                return minted;
            }
            let leaf = name.to_string();
            let established_file = established_module
                .and_then(|module| self.defs.module_source(module))
                .map(|source| source.display().to_string());
            let conflicting_file = module
                .and_then(|module| self.defs.module_source(module))
                .map(|source| source.display().to_string());
            let mut error = TypeError::new(
                TypeErrorKind::DuplicateDefinition,
                span.clone(),
                format!("`{leaf}` is defined multiple times"),
            )
            .with_note_source(
                established_occurrence.span(),
                "previous definition here",
                established_file.clone(),
            );
            if let (Some(established_file), Some(conflicting_file)) =
                (&established_file, &conflicting_file)
            {
                error = error.with_suggestion(format!(
                    "`{established_file}` and `{conflicting_file}` contribute to one \
                     namespace: rename one `{leaf}`"
                ));
            }
            error.source_module = conflicting_file;
            self.errors.push(error);
            minted
        };
        match item {
            Item::Macro(_) | Item::MacroCall(_) | Item::Import(_) => {}
            Item::Impl(_) => {
                declare(
                    Kind::ImplBlock,
                    0,
                    hew_parser::ast::Ident::new("impl"),
                    None,
                    format!(
                        "{}.<impl@{}:{}>",
                        occurrence_owner.as_deref().unwrap_or("#synthetic-root"),
                        span.start,
                        span.end
                    ),
                    false,
                );
            }
            Item::Const(decl) => {
                let name = decl.name;
                declare(
                    Kind::Const,
                    0,
                    name,
                    None,
                    owner_path(name.name.as_str()),
                    false,
                );
                if let Some(alias) = nominal_alias(name.name.as_str()) {
                    declare(Kind::Const, 0, name, None, alias, true);
                }
            }
            Item::Function(decl) => {
                let name = decl.name;
                declare(
                    Kind::Function,
                    0,
                    name,
                    None,
                    fn_path(name.name.as_str()),
                    false,
                );
            }
            Item::ExternBlock(block) => {
                for (index, decl) in block.functions.iter().enumerate() {
                    let name = decl.name;
                    declare(
                        Kind::ExternFunction,
                        index,
                        name,
                        None,
                        fn_path(name.name.as_str()),
                        false,
                    );
                }
            }
            Item::TypeDecl(decl) => {
                let generated_event = matches!(
                    decl.origin,
                    hew_parser::ast::DeclarationOrigin::MachineEventType { .. }
                );
                let machine_generated = generated_event
                    || matches!(
                        decl.origin,
                        hew_parser::ast::DeclarationOrigin::MachineState
                            | hew_parser::ast::DeclarationOrigin::MachineCompanion
                    );
                let (name, path, kind, parent) = if let Some((parent, path)) = &machine_event_owner
                {
                    (
                        hew_parser::ast::Ident::new("Event"),
                        path.clone(),
                        Kind::MachineEventType,
                        Some(*parent),
                    )
                } else {
                    let name = decl.name;
                    let kind = if decl.origin == hew_parser::ast::DeclarationOrigin::MachineState {
                        Kind::Machine
                    } else {
                        Kind::Type
                    };
                    (name, owner_path(name.name.as_str()), kind, None)
                };
                if generated_event && parent.is_none() {
                    return;
                }
                let owner = declare(kind, 0, name, parent, path.clone(), false);
                if let Some(alias) = nominal_alias(decl.name.name.as_str()) {
                    declare(kind, 0, name, parent, alias, true);
                }
                // An enum's variants and a desugared machine's states are
                // members of their declaration.
                let (member_kind, member_path) = if kind == Kind::Machine {
                    (Kind::MachineState, "state")
                } else {
                    (Kind::Variant, "variant")
                };
                for (index, variant) in decl
                    .body
                    .iter()
                    .filter_map(|item| match item {
                        hew_parser::ast::TypeBodyItem::Variant(variant) => Some(variant),
                        hew_parser::ast::TypeBodyItem::Field { .. } => None,
                    })
                    .enumerate()
                {
                    let id = declare(
                        member_kind,
                        index,
                        variant.name,
                        owner,
                        format!("{path}::{member_path} {}", variant.name),
                        false,
                    );
                    if let (Some(id), Some(module), true) = (id, module, machine_generated) {
                        self.machine_variant_ids
                            .insert(variant.span.clone(), (id, module));
                    }
                }
                if let Some(owner) = owner {
                    self.defs
                        .register_record_field_visibility(owner, namespace_module, &decl.body);
                }
            }
            Item::TypeAlias(decl) => {
                let name = decl.name;
                declare(
                    Kind::TypeAlias,
                    0,
                    name,
                    None,
                    owner_path(name.name.as_str()),
                    false,
                );
                if matches!(namespace, NominalNamespace::RootBare) {
                    if let Some(alias) = nominal_alias(name.name.as_str()) {
                        declare(Kind::TypeAlias, 0, name, None, alias, true);
                    }
                }
            }
            Item::Record(decl) => {
                let name = decl.name;
                declare(
                    Kind::Record,
                    0,
                    name,
                    None,
                    owner_path(name.name.as_str()),
                    false,
                );
                if let Some(alias) = nominal_alias(name.name.as_str()) {
                    declare(Kind::Record, 0, name, None, alias, true);
                }
            }
            Item::Trait(decl) => {
                let name = decl.name;
                let path = owner_path(name.name.as_str());
                let owner = declare(Kind::Trait, 0, name, None, path.clone(), false);
                if let Some(alias) = nominal_alias(name.name.as_str()) {
                    declare(Kind::Trait, 0, name, None, alias, true);
                }
                for (index, method) in decl
                    .items
                    .iter()
                    .filter_map(|item| match item {
                        hew_parser::ast::TraitItem::Method(method) => Some(method),
                        hew_parser::ast::TraitItem::AssociatedType { .. } => None,
                    })
                    .enumerate()
                {
                    declare(
                        Kind::TraitMethod,
                        index,
                        method.name,
                        owner,
                        format!("{path}::{}", method.name),
                        false,
                    );
                }
            }
            Item::Actor(decl) => {
                let name = decl.name;
                let path = owner_path(name.name.as_str());
                let owner = declare(Kind::Actor, 0, name, None, path.clone(), false);
                if let Some(alias) = nominal_alias(name.name.as_str()) {
                    declare(Kind::Actor, 0, name, None, alias, true);
                }
                if decl.init.is_some() {
                    declare(
                        Kind::ActorInit,
                        0,
                        hew_parser::ast::Ident::new("init"),
                        owner,
                        format!("{path}::<init>"),
                        false,
                    );
                }
                for (kind, suffix, offset) in [
                    (Kind::ActorRequestType, "Request", 0),
                    (Kind::ActorResponseType, "Response", decl.receive_fns.len()),
                    (
                        Kind::ActorStreamType,
                        "<Stream>",
                        2 * decl.receive_fns.len(),
                    ),
                ] {
                    let enum_path = format!("{path}.{suffix}");
                    let enum_owner = declare(
                        kind,
                        0,
                        hew_parser::ast::Ident::new(suffix),
                        owner,
                        enum_path.clone(),
                        false,
                    );
                    for (index, receive) in decl.receive_fns.iter().enumerate() {
                        declare(
                            Kind::Variant,
                            offset + index,
                            receive.name,
                            enum_owner,
                            format!("{enum_path}::{}", receive.name),
                            false,
                        );
                    }
                }
                for (index, receive) in decl.receive_fns.iter().enumerate() {
                    declare(
                        Kind::ActorReceive,
                        index,
                        receive.name,
                        owner,
                        format!("{path}::{}", receive.name),
                        false,
                    );
                }
                for (index, method) in decl.methods.iter().enumerate() {
                    declare(
                        Kind::ActorMethod,
                        index,
                        method.name,
                        owner,
                        format!("{path}::{}", method.name),
                        false,
                    );
                }
                self.report_actor_member_collisions(module, decl);
            }
            Item::Supervisor(decl) => {
                let name = decl.name;
                let path = owner_path(name.name.as_str());
                let owner = declare(Kind::Supervisor, 0, name, None, path.clone(), false);
                if let Some(alias) = nominal_alias(name.name.as_str()) {
                    declare(Kind::Supervisor, 0, name, None, alias, true);
                }
                declare(
                    Kind::SupervisorBootstrap,
                    0,
                    hew_parser::ast::Ident::new("bootstrap"),
                    owner,
                    format!("{path}::<bootstrap>"),
                    false,
                );
                for (index, method) in decl.methods.iter().enumerate() {
                    declare(
                        Kind::SupervisorMethod,
                        index,
                        method.name,
                        owner,
                        format!("{path}::{}", method.name),
                        false,
                    );
                }
            }
            Item::Machine(decl) => {
                let name = decl.name;
                let path = owner_path(name.name.as_str());
                let owner = declare(Kind::Machine, 0, name, None, path.clone(), false);
                if let Some(alias) = nominal_alias(name.name.as_str()) {
                    declare(Kind::Machine, 0, name, None, alias, true);
                }
                // Raw machines also reach checking when normalization reports
                // an error. Their event companion still owns a declaration,
                // just as the generated enum does on the normalized path.
                declare(
                    Kind::MachineEventType,
                    0,
                    hew_parser::ast::Ident::new("Event"),
                    owner,
                    format!("{path}.Event"),
                    false,
                );
                for (index, state) in decl.states.iter().enumerate() {
                    let state_path = format!("{path}::state {}", state.name);
                    let state_owner = declare(
                        Kind::MachineState,
                        index,
                        state.name,
                        owner,
                        state_path.clone(),
                        false,
                    );
                    if state.entry.is_some() {
                        declare(
                            Kind::MachineStateEntry,
                            index,
                            hew_parser::ast::Ident::new("entry"),
                            state_owner,
                            format!("{state_path}::<entry>"),
                            false,
                        );
                    }
                    if state.exit.is_some() {
                        declare(
                            Kind::MachineStateExit,
                            index,
                            hew_parser::ast::Ident::new("exit"),
                            state_owner,
                            format!("{state_path}::<exit>"),
                            false,
                        );
                    }
                }
                for (index, event) in decl.events.iter().enumerate() {
                    declare(
                        Kind::MachineEvent,
                        index,
                        event.name,
                        owner,
                        format!("{path}::event {}", event.name),
                        false,
                    );
                }
                for (index, _) in decl.transitions.iter().enumerate() {
                    declare(
                        Kind::MachineTransition,
                        index,
                        hew_parser::ast::Ident::new("transition"),
                        owner,
                        format!("{path}::<transition#{index}>"),
                        false,
                    );
                }
            }
        }
        self.declare_item_type_parameter_scopes(module, item_ordinal, item, span);
        if let Item::Trait(decl) = item {
            if let Some(module) = module {
                let occurrence = crate::DeclarationOccurrence::new_with_synthetic_ordinal(
                    Some(module),
                    span,
                    item_ordinal,
                    crate::DeclarationKind::Trait,
                    0,
                );
                if let Some(owner) = self.defs.declaration(occurrence) {
                    self.scopes
                        .declare_receiver_parameter(module, owner, span.clone());
                    for method in decl.items.iter().filter_map(|item| match item {
                        hew_parser::ast::TraitItem::Method(method) => Some(method),
                        hew_parser::ast::TraitItem::AssociatedType { .. } => None,
                    }) {
                        if method.span.start < span.start || method.span.end > span.end {
                            self.scopes.declare_receiver_parameter(
                                module,
                                owner,
                                method.span.clone(),
                            );
                        }
                    }
                }
            }
        }
        for id in minted_types {
            if let Some(builtin) = self.declaration_builtin(id) {
                self.defs.bind_builtin_declaration(builtin, id);
            }
        }
    }

    #[expect(
        clippy::too_many_lines,
        reason = "one exhaustive declaration walk publishes lexical generic scopes under their owners"
    )]
    fn declare_item_type_parameter_scopes(
        &mut self,
        module: Option<crate::ModuleId>,
        item_ordinal: usize,
        item: &Item,
        span: &Span,
    ) {
        // A normalized declaration can keep its authored occurrence
        // while gaining physical fields with fresh annotation spans.
        // Those annotations still belong to this declaration's
        // binders, including independently spanned nested arguments.
        fn annotation_regions(ty: &Spanned<TypeExpr>, visit: &mut impl FnMut(&Span)) {
            visit(&ty.1);
            match &ty.0 {
                TypeExpr::Named { path, type_args } => {
                    for (_, span) in &path.segments {
                        visit(span);
                    }
                    for arg in type_args.iter().flatten() {
                        annotation_regions(arg, visit);
                    }
                }
                TypeExpr::Option(inner)
                | TypeExpr::Slice(inner)
                | TypeExpr::Borrow(inner)
                | TypeExpr::Array { element: inner, .. }
                | TypeExpr::Pointer { pointee: inner, .. } => {
                    annotation_regions(inner, visit);
                }
                TypeExpr::Result { ok, err }
                | TypeExpr::Fallible {
                    success: ok,
                    error: err,
                } => {
                    annotation_regions(ok, visit);
                    annotation_regions(err, visit);
                }
                TypeExpr::Tuple(types) => {
                    for ty in types {
                        annotation_regions(ty, visit);
                    }
                }
                TypeExpr::Function {
                    params,
                    return_type,
                    ..
                } => {
                    for ty in params {
                        annotation_regions(&ty.ty, visit);
                    }
                    annotation_regions(return_type, visit);
                }
                TypeExpr::ActorFn {
                    params,
                    return_type,
                } => {
                    for ty in params {
                        annotation_regions(ty, visit);
                    }
                    annotation_regions(return_type, visit);
                }
                TypeExpr::QualifiedAssocPath(path) => {
                    for ty in path.type_exprs() {
                        annotation_regions(ty, visit);
                    }
                }
                TypeExpr::TraitObject(bounds) => {
                    for bound in bounds {
                        for arg in bound.type_args.iter().flatten() {
                            annotation_regions(arg, visit);
                        }
                        for binding in &bound.assoc_type_bindings {
                            annotation_regions(&binding.ty, visit);
                        }
                    }
                }
                TypeExpr::Infer => {}
            }
        }
        use crate::{DeclarationKind as Kind, DeclarationOccurrence};
        let Some(module) = module else {
            return;
        };
        let mut declare =
            |kind, ordinal, region: &Span, parameters: &[hew_parser::ast::TypeParam]| {
                let occurrence = DeclarationOccurrence::new_with_synthetic_ordinal(
                    Some(module),
                    span,
                    item_ordinal,
                    kind,
                    ordinal,
                );
                if let Some(owner) = self.defs.declaration(occurrence) {
                    self.scopes.declare_type_parameters(
                        module,
                        owner,
                        region.clone(),
                        parameters
                            .iter()
                            .map(|param| (param.name, param.span.clone())),
                    );
                }
            };
        match item {
            Item::Function(function) => {
                let parameters = function.type_params.as_deref().unwrap_or_default();
                declare(Kind::Function, 0, span, parameters);
                if let hew_parser::ast::DeclarationOrigin::DefaultArgument {
                    body_start,
                    body_end,
                } = function.origin
                {
                    declare(Kind::Function, 0, &(body_start..body_end), parameters);
                }
            }
            Item::Impl(block) => {
                let parameters = block.type_params.as_deref().unwrap_or_default();
                declare(Kind::ImplBlock, 0, span, parameters);
                // Normalization gives generated machine methods their own spans.
                // Their enclosing impl still owns the receiver's binders.
                for method in &block.methods {
                    if method.fn_span.start < span.start || method.fn_span.end > span.end {
                        declare(Kind::ImplBlock, 0, &method.fn_span, parameters);
                    }
                }
            }
            Item::TypeDecl(decl) => {
                let kind = match decl.origin {
                    hew_parser::ast::DeclarationOrigin::MachineState => Kind::Machine,
                    hew_parser::ast::DeclarationOrigin::MachineEventType { .. } => {
                        Kind::MachineEventType
                    }
                    _ => Kind::Type,
                };
                declare(
                    kind,
                    0,
                    span,
                    decl.type_params.as_deref().unwrap_or_default(),
                );
                if let Some(parameters) = decl
                    .type_params
                    .as_deref()
                    .filter(|params| !params.is_empty())
                {
                    let mut publish = |region: &Span| {
                        if region.start < span.start || region.end > span.end {
                            declare(kind, 0, region, parameters);
                        }
                    };
                    for member in &decl.body {
                        match member {
                            TypeBodyItem::Field { ty, .. } => annotation_regions(ty, &mut publish),
                            TypeBodyItem::Variant(variant) => match &variant.kind {
                                VariantKind::Unit => {}
                                VariantKind::Tuple(types) => {
                                    for ty in types {
                                        annotation_regions(ty, &mut publish);
                                    }
                                }
                                VariantKind::Struct(fields) => {
                                    for (_, ty) in fields {
                                        annotation_regions(ty, &mut publish);
                                    }
                                }
                            },
                        }
                    }
                }
            }
            Item::Record(decl) => declare(
                Kind::Record,
                0,
                span,
                decl.type_params.as_deref().unwrap_or_default(),
            ),
            Item::TypeAlias(decl) => declare(
                Kind::TypeAlias,
                0,
                span,
                decl.type_params.as_deref().unwrap_or_default(),
            ),
            Item::Trait(decl) => {
                declare(
                    Kind::Trait,
                    0,
                    span,
                    decl.type_params.as_deref().unwrap_or_default(),
                );
                for (index, method) in decl
                    .items
                    .iter()
                    .filter_map(|item| match item {
                        hew_parser::ast::TraitItem::Method(method) => Some(method),
                        hew_parser::ast::TraitItem::AssociatedType { .. } => None,
                    })
                    .enumerate()
                {
                    declare(
                        Kind::TraitMethod,
                        index,
                        &method.span,
                        method.type_params.as_deref().unwrap_or_default(),
                    );
                    if method.span.start < span.start || method.span.end > span.end {
                        declare(
                            Kind::Trait,
                            0,
                            &method.span,
                            decl.type_params.as_deref().unwrap_or_default(),
                        );
                    }
                }
            }
            Item::Actor(decl) => {
                declare(Kind::Actor, 0, span, &decl.type_params);
                for (index, method) in decl.receive_fns.iter().enumerate() {
                    declare(
                        Kind::ActorReceive,
                        index,
                        &method.span,
                        method.type_params.as_deref().unwrap_or_default(),
                    );
                }
                for (index, method) in decl.methods.iter().enumerate() {
                    declare(
                        Kind::ActorMethod,
                        index,
                        &method.fn_span,
                        method.type_params.as_deref().unwrap_or_default(),
                    );
                    if method.fn_span.start < span.start || method.fn_span.end > span.end {
                        declare(Kind::Actor, 0, &method.fn_span, &decl.type_params);
                    }
                }
            }
            Item::Supervisor(decl) => {
                declare(Kind::Supervisor, 0, span, &decl.type_params);
                for (index, method) in decl.methods.iter().enumerate() {
                    declare(
                        Kind::SupervisorMethod,
                        index,
                        &method.fn_span,
                        method.type_params.as_deref().unwrap_or_default(),
                    );
                }
            }
            Item::Machine(decl) => declare(Kind::Machine, 0, span, &decl.type_params),
            _ => {}
        }
    }

    /// The compiler builtin a std declaration is: its shipped source row in
    /// the builtin spelling table, or a shipped encoding value. A root or user
    /// module declaration with the same spelling stays its own nominal.
    fn declaration_builtin(&self, id: crate::DefId) -> Option<crate::BuiltinType> {
        if self.defs.module(id) == self.defs.root_module() {
            return None;
        }
        let path = self.defs.path(id);
        crate::BuiltinType::from_source_declaration(path).or_else(|| {
            // An encoding value is its builtin only when declared by the
            // shipped std source of its module.
            let module = self.defs.module(id)?;
            let owner = self.defs.module_path(module);
            let builtin =
                crate::BuiltinType::from_encoding_value_source(owner, self.defs.name(id).as_str())?;
            self.defs
                .module_source(module)
                .is_some_and(|source| self.module_registry.is_std_source(source, owner))
                .then_some(builtin)
        })
    }

    /// Install compiler-owned identities and retained parameter types for the
    /// next interactive submission. Ordinary source cannot supply these facts.
    pub fn set_session_type_seed(&mut self, seed: std::sync::Arc<crate::session::SessionTypeSeed>) {
        if self.has_checked_program {
            self.reset_for_program();
            self.has_checked_program = false;
        }
        let mut defs = (*seed.definitions).clone();
        // A session retains identities, not the previous request's body selection.
        defs.std_bodies.clear();
        self.seed_defs = Some(defs);
        self.session_type_seed = Some(seed);
    }

    /// Check all declarations and bodies, then publish the finalized output.
    pub fn check_program(&mut self, program: &Program) -> TypeCheckOutput {
        if self.has_checked_program {
            self.reset_for_program();
        } else {
            self.has_checked_program = true;
        }
        let initial = self.fork_input_state();
        let mut previous = Vec::new();
        loop {
            let normalized = self.check_program_bodies(program);
            let Some(inputs) = self.revised_actor_callback_inputs() else {
                return self.finish_program(program, normalized);
            };
            if previous.contains(&inputs) {
                self.report_error(
                    TypeErrorKind::InferenceFailed,
                    &(0..0),
                    "cannot resolve the inputs of these mutually dependent actor callbacks. Annotate the callback parameters".into(),
                );
                return self.finish_program(program, normalized);
            }
            previous.push(inputs.clone());
            *self = initial.fork_input_state();
            self.actor_callbacks.inferred_inputs = inputs;
        }
    }

    fn check_program_bodies(
        &mut self,
        program: &Program,
    ) -> Option<std::sync::Arc<machine_normalize::NormalizedProgram>> {
        let preparing = crate::timing::Phase::start("declarations");
        let (normalized_program, normalization_errors) = match machine_normalize::normalize(program)
        {
            Ok(normalized) => (normalized, Vec::new()),
            Err(errors) => (None, errors),
        };
        if !normalization_errors.is_empty() {
            self.undeclared_machine_names = advice::machine_names(program);
        }
        self.errors.extend(normalization_errors.iter().cloned());
        let checked = normalized_program
            .as_ref()
            .map_or(program, |normalized| &normalized.program);
        self.prepare_program(checked, false);
        let normalized_program =
            self.prepare_implied_error_displays(checked, normalized_program.clone());
        let program = normalized_program
            .as_ref()
            .map_or(program, |normalized| &normalized.program);
        self.next_default_span = normalized_program.as_ref().map_or_else(
            || machine_normalize::next_free_span(program),
            |normalized| normalized.next_free_span(),
        );
        self.validate_macro_templates(program);
        drop(preparing);
        {
            let _phase = crate::timing::Phase::start("imported bodies");
            self.check_dependency_bodies(program);
            self.check_embedded_builtin_impl_bodies(program);
        }
        let _phase = crate::timing::Phase::start("program bodies");
        self.check_root_bodies(program);
        self.settle_body_constraints(program);
        normalized_program
    }

    /// Register generated Error rendering providers and publish the exact
    /// augmented source and origins consumed by body checking and lowering.
    fn prepare_implied_error_displays(
        &mut self,
        checked: &Program,
        normalized_program: Option<std::sync::Arc<machine_normalize::NormalizedProgram>>,
    ) -> Option<std::sync::Arc<machine_normalize::NormalizedProgram>> {
        self.next_default_span =
            self.next_default_span
                .max(normalized_program.as_ref().map_or_else(
                    || machine_normalize::next_free_span(checked),
                    |normalized| normalized.next_free_span(),
                ));
        match self.synthesize_error_displays(checked) {
            Some(displays) => {
                let normalized =
                    std::sync::Arc::new(machine_normalize::NormalizedProgram::with_error_displays(
                        normalized_program.as_deref(),
                        displays,
                    ));
                self.admit_file_span_indices(&normalized.program);
                self.implied_display_context = normalized.implied_context;
                self.mint_source_declaration_identities(&normalized.program);
                if let Some(graph) = &normalized.program.module_graph {
                    self.module_item_sources.clone_from(&graph.item_sources);
                }
                self.collect_function_signatures(
                    &normalized.program,
                    Some(&normalized.source_origins.implied_displays),
                );
                self.fill_omitted_methods();
                Some(normalized)
            }
            None => normalized_program,
        }
    }

    fn owns_embedded_builtin_bodies(&self, program: &Program) -> bool {
        !program.module_graph.as_ref().is_some_and(|graph| {
            graph
                .modules
                .get(&hew_parser::module::ModulePath::new(["std", "builtins"]))
                .is_some_and(|module| {
                    module
                        .source_paths
                        .iter()
                        .any(|source| self.module_registry.is_std_source(source, "std.builtins"))
                })
        })
    }

    /// Check embedded executable bodies only when the ordinary module walk
    /// did not own them. Declaration registration and body facts share the
    /// selected source and its original item ordinals.
    fn check_embedded_builtin_impl_bodies(&mut self, program: &Program) {
        if !self.owns_embedded_builtin_bodies(program) {
            return;
        }
        let builtin_items = self.builtin_items();
        let saved_module = self.current_module.replace("std.builtins".to_string());
        let embedded_index = self.allocate_embedded_file_index("std.builtins");
        let saved_index = std::mem::replace(&mut self.current_module_idx, embedded_index);
        let saved_ordinal = self.current_item_ordinal;
        let saved_source = self.current_item_source.take();
        let saved_stdlib = std::mem::replace(&mut self.is_stdlib_source, true);
        for (ordinal, (item, span)) in builtin_items.iter().enumerate() {
            self.current_item_ordinal = ordinal;
            if let Item::Function(function) = item {
                // Compiler-owned endpoints have documentation stubs. Ordinary
                // source helpers retain the same checked body facts as imports.
                if self
                    .named_item_declaration(function.name)
                    .is_some_and(|declaration| {
                        matches!(self.source_call_target(declaration), CallTarget::User(_))
                    })
                {
                    self.check_function(function);
                }
            }
            if let Item::Impl(implementation) = item {
                // Runtime declarations have documentation stubs, not Hew bodies.
                let mut implementation = implementation.clone();
                implementation.methods.retain(|method| {
                    !method
                        .attributes
                        .iter()
                        .any(|attribute| attribute.name == "extern_symbol")
                });
                if !implementation.methods.is_empty() {
                    self.current_item_ordinal = ordinal;
                    self.check_impl(&implementation, span, None);
                }
            }
        }
        self.current_item_ordinal = saved_ordinal;
        self.current_item_source = saved_source;
        self.is_stdlib_source = saved_stdlib;
        self.current_module_idx = saved_index;
        self.current_module = saved_module;
    }

    /// Fork the checker for another root or an isolated inference probe.
    /// Mutable inference, scope, effect and diagnostic tables remain branch-owned.
    /// Shared declaration IDs refer to the identical immutable prefix.
    #[allow(
        clippy::clone_on_copy,
        reason = "the complete sealed checkpoint forks every field explicitly"
    )]
    #[expect(
        clippy::too_many_lines,
        reason = "one explicit deep fork prevents omitted mutable checker tables"
    )]
    fn fork_input_state(&self) -> Self {
        Self {
            file_span_indices: std::sync::Arc::clone(&self.file_span_indices),
            expansions: self.expansions.clone(),
            input_provider: self.input_provider.clone(),
            input_references: self.input_references.clone(),
            compile_time_values: self.compile_time_values.clone(),
            must_use_types: self.must_use_types.clone(),
            env: self.env.clone(),
            subst: self.subst.clone(),
            registry: self.registry.clone(),
            module_registry: self.module_registry.clone(),
            errors: self.errors.clone(),
            warnings: self.warnings.clone(),
            user_clone_record_seeds: self.user_clone_record_seeds.clone(),
            expr_types: self.expr_types.clone(),
            binding_types: self.binding_types.clone(),
            annotation_types: self.annotation_types.clone(),
            interpolation_display_types: self.interpolation_display_types.clone(),
            unrendered_assertion_operands: self.unrendered_assertion_operands.clone(),
            structurally_rendered: self.structurally_rendered.clone(),
            structural_render_visits: self.structural_render_visits,
            unbounded_stops: self.unbounded_stops.clone(),
            user_comparison_dispatch: self.user_comparison_dispatch.clone(),
            arithmetic_dispatch: self.arithmetic_dispatch.clone(),
            numeric_operand_coercions: self.numeric_operand_coercions.clone(),
            extern_method_origins: self.extern_method_origins.clone(),
            extern_method_signatures: self.extern_method_signatures.clone(),
            registration_origin_module: self.registration_origin_module.clone(),
            canonical_std_module_sources: self.canonical_std_module_sources.clone(),
            embedded_std_files: self.embedded_std_files.clone(),
            canonical_std_graph_modules: self.canonical_std_graph_modules.clone(),
            current_module_is_canonical_std: self.current_module_is_canonical_std,
            module_source_paths: self.module_source_paths.clone(),
            module_item_sources: self.module_item_sources.clone(),
            current_item_source: self.current_item_source.clone(),
            current_item_ordinal: self.current_item_ordinal.clone(),
            entry_selection: self.entry_selection.clone(),
            test_entry_selections: self.test_entry_selections.clone(),
            test_entry_module: self.test_entry_module.clone(),
            file_type_decls: self.file_type_decls.clone(),
            canonical_std_root_sources: self.canonical_std_root_sources.clone(),
            protected_prelude_declaration_collisions: self
                .protected_prelude_declaration_collisions
                .clone(),
            actor_self_state_fields: self.actor_self_state_fields.clone(),
            moves_after_arguments: self.moves_after_arguments.clone(),
            actor_deferred_field_decls: self.actor_deferred_field_decls.clone(),
            first_stores: self.first_stores.clone(),
            actor_deferred_fields: self.actor_deferred_fields.clone(),
            checking_actor_init: self.checking_actor_init.clone(),
            for_loop_plans: self.for_loop_plans.clone(),
            borrowed_element_index_reads: self.borrowed_element_index_reads.clone(),
            borrowed_element_option_reads: self.borrowed_element_option_reads.clone(),
            is_type_patterns: self.is_type_patterns.clone(),
            expr_type_source_modules: self.expr_type_source_modules.clone(),
            method_call_receiver_kinds: self.method_call_receiver_kinds.clone(),
            method_call_discharges_receiver: self.method_call_discharges_receiver.clone(),
            trait_qualified_calls: self.trait_qualified_calls.clone(),
            resource_close: self.resource_close.clone(),
            linear_abandon: self.linear_abandon.clone(),
            source_extern_declarations: self.source_extern_declarations.clone(),
            pending_offloads: self.pending_offloads.clone(),
            current_module_direct_imports: self.current_module_direct_imports.clone(),
            current_module_direct_import_bindings: self
                .current_module_direct_import_bindings
                .clone(),
            actor_handler_state_guards: self.actor_handler_state_guards.clone(),
            pending_lowering_facts: self.pending_lowering_facts.clone(),
            deferred_hashmap_admission: self.deferred_hashmap_admission.clone(),
            deferred_collection_value_copy: self.deferred_collection_value_copy.clone(),
            deferred_hashset_admission: self.deferred_hashset_admission.clone(),
            deferred_vec_admission: self.deferred_vec_admission.clone(),
            deferred_builtin_clone_admission: self.deferred_builtin_clone_admission.clone(),
            shadowed_method_type_param_reports: self.shadowed_method_type_param_reports.clone(),
            generic_requirements: self.generic_requirements.clone(),
            generic_fn_instantiation_sites: self.generic_fn_instantiation_sites.clone(),
            unbounded_instantiations: self.unbounded_instantiations.clone(),
            method_call_rewrites: self.method_call_rewrites.clone(),
            serial_layouts: self.serial_layouts.clone(),
            resolved_calls: self.resolved_calls.clone(),
            width_casts: self.width_casts.clone(),
            try_width_casts: self.try_width_casts.clone(),
            actor_method_dispatch: self.actor_method_dispatch.clone(),
            actor_delivery_calls: self.actor_delivery_calls.clone(),
            machine_method_dispatch: self.machine_method_dispatch.clone(),
            tail_ok_coercions: self.tail_ok_coercions.clone(),
            result_return_coercions: self.result_return_coercions.clone(),
            field_shorthand_values: self.field_shorthand_values.clone(),
            yield_ok_coercions: self.yield_ok_coercions.clone(),
            failing_generators: self.failing_generators.clone(),
            assign_target_kinds: self.assign_target_kinds.clone(),
            assign_target_shapes: self.assign_target_shapes.clone(),
            indexed_place_operations: self.indexed_place_operations.clone(),
            stack_hints: self.stack_hints.clone(),
            type_defs: self.type_defs.clone(),
            fn_sigs: self.fn_sigs.clone(),
            builtin_call_targets: self.builtin_call_targets.clone(),
            import_fn_name_aliases: self.import_fn_name_aliases.clone(),
            published_bare_function_owners: self.published_bare_function_owners.clone(),
            published_bare_const_owners: self.published_bare_const_owners.clone(),
            file_import_const_exports: self.file_import_const_exports.clone(),
            recovery_kinds: self.recovery_kinds.clone(),
            chain_values: self.chain_values.clone(),
            call_result_expectations: self.call_result_expectations.clone(),
            deferred_argument_projections: self.deferred_argument_projections.clone(),
            probing_projection_arguments: self.probing_projection_arguments,
            call_argument_slots: self.call_argument_slots.clone(),
            io_timeouts: self.io_timeouts.clone(),
            call_default_arguments: self.call_default_arguments.clone(),
            next_default_span: self.next_default_span,
            spawn_argument_slots: self.spawn_argument_slots.clone(),
            supervisor_wiring: self.supervisor_wiring.clone(),
            supervisor_startup_order: self.supervisor_startup_order.clone(),
            supervisor_restart_budgets: self.supervisor_restart_budgets.clone(),
            supervisor_child_edges: self.supervisor_child_edges.clone(),
            named_argument_calls: self.named_argument_calls.clone(),
            argument_labels: self.argument_labels.clone(),
            effect_graph: self.effect_graph.clone(),
            direct_call_targets: self.direct_call_targets.clone(),
            indirect_call_candidates: self.indirect_call_candidates.clone(),
            expression_value_candidates: self.expression_value_candidates.clone(),
            callable_formals: self.callable_formals.clone(),
            generic_trait_call_arguments: self.generic_trait_call_arguments.clone(),
            pending_callable_arguments: self.pending_callable_arguments.clone(),
            aggregate_field_candidates: self.aggregate_field_candidates.clone(),
            loop_value_candidates: self.loop_value_candidates.clone(),
            callable_return_candidates: self.callable_return_candidates.clone(),
            callable_receiver_outputs: self.callable_receiver_outputs.clone(),
            trait_method_ids: self.trait_method_ids.clone(),
            impl_method_declaration_ids: self.impl_method_declaration_ids.clone(),
            consuming_methods: self.consuming_methods.clone(),
            root_value_bindings: self.root_value_bindings.clone(),
            handle_bearing_structs: self.handle_bearing_structs.clone(),
            c_abi: self.c_abi.clone(),
            open_enums: self.open_enums.clone(),
            opaque_type_ids: self.opaque_type_ids.clone(),
            handle_bearing_dirty: self.handle_bearing_dirty.clone(),
            refresh_call_count: self.refresh_call_count.clone(),
            receive_generator_methods: self.receive_generator_methods.clone(),
            receive_fails_methods: self.receive_fails_methods.clone(),
            view_submitted_fails_methods: self.view_submitted_fails_methods.clone(),
            completion_call_edges: self.completion_call_edges.clone(),
            actor_receive_methods: self.actor_receive_methods.clone(),
            type_def_inference_holes: self.type_def_inference_holes.clone(),
            fn_sig_inference_holes: self.fn_sig_inference_holes.clone(),
            deferred_inference_holes: self.deferred_inference_holes.clone(),
            deferred_call_returns: self.deferred_call_returns.clone(),
            deferred_cast_checks: self.deferred_cast_checks.clone(),
            deferred_negate_checks: self.deferred_negate_checks.clone(),
            deferred_range_bound_checks: self.deferred_range_bound_checks.clone(),
            deferred_is_checks: self.deferred_is_checks.clone(),
            deferred_monomorphic_sites: self.deferred_monomorphic_sites.clone(),
            reported_inference_vars: self.reported_inference_vars.clone(),
            fn_def_spans: self.fn_def_spans.clone(),
            fn_visibility: self.fn_visibility.clone(),
            test_fn_names: self.test_fn_names.clone(),
            type_def_spans: self.type_def_spans.clone(),
            type_visibility: self.type_visibility.clone(),
            type_namespace_owners: self.type_namespace_owners.clone(),
            flat_file_import_pub_spans: self.flat_file_import_pub_spans.clone(),
            registered_flat_file_import_sources: self.registered_flat_file_import_sources.clone(),
            registered_stdlib_hew_sources: self.registered_stdlib_hew_sources.clone(),
            generic_ctx: self.generic_ctx.clone(),
            current_type_param_bounds: self.current_type_param_bounds.clone(),
            machine_const_params: self.machine_const_params.clone(),
            reported_type_def_bound_violations: self.reported_type_def_bound_violations.clone(),
            reported_actor_handle_type_spans: self.reported_actor_handle_type_spans.clone(),
            reported_unknown_dyn_traits: self.reported_unknown_dyn_traits.clone(),
            refused_import_names: self.refused_import_names.clone(),
            diagnostic_sites: self.diagnostic_sites.clone(),
            impl_target: self.impl_target.clone(),
            undeclared_machine_names: self.undeclared_machine_names.clone(),
            current_return_type: self.current_return_type.clone(),
            inferred_lambda: self.inferred_lambda.clone(),
            current_failure_edge: self.current_failure_edge.clone(),
            failure_edge_inferred: self.failure_edge_inferred.clone(),
            in_generator: self.in_generator.clone(),
            suspension_operands: self.suspension_operands.clone(),
            prepared_inputs: self.prepared_inputs.clone(),
            loop_depth: self.loop_depth.clone(),
            deferred_body: self.deferred_body.clone(),
            loop_labels: self.loop_labels.clone(),
            modules: self.modules.clone(),
            known_types: self.known_types.clone(),
            type_aliases: self.type_aliases.clone(),
            dispatch: self.dispatch.clone(),
            checking_declaration: self.checking_declaration.clone(),
            enclosing_bodies: self.enclosing_bodies.clone(),
            trait_defs: self.trait_defs.clone(),
            trait_super: self.trait_super.clone(),
            trait_impls: self.trait_impls.clone(),
            trait_selection: None,
            trait_method_selections: None,
            active_trait_proofs: self.active_trait_proofs.clone(),
            conformance: self.conformance.clone(),
            proven_capabilities: std::sync::Mutex::default(),
            provisional_trait_proofs: 0,
            trait_proof_limit_reached: self.trait_proof_limit_reached,
            assumed_facts: None,
            trait_proof_site: self.trait_proof_site.clone(),
            source_impl_declarations: self.source_impl_declarations.clone(),
            rejected_impl_declarations: self.rejected_impl_declarations.clone(),
            reported_unknown_bounds: self.reported_unknown_bounds.clone(),
            trait_impl_method_names: self.trait_impl_method_names.clone(),
            impl_method_binders: self.impl_method_binders.clone(),
            impl_bounds: self.impl_bounds.clone(),
            primitive_trait_impls: self.primitive_trait_impls.clone(),
            supervisor_children: self.supervisor_children.clone(),
            supervisor_child_slots: self.supervisor_child_slots.clone(),
            children_sites: self.children_sites.clone(),
            dyn_trait_coercions: self.dyn_trait_coercions.clone(),
            omitted_methods: self.omitted_methods.clone(),
            own_method_slots: self.own_method_slots.clone(),
            trait_object_layouts: self.trait_object_layouts.clone(),
            error_conversions: self.error_conversions.clone(),
            from_impls: self.from_impls.clone(),
            deferred_literal_conversions: self.deferred_literal_conversions.clone(),
            deferred_variadic_arguments: self.deferred_variadic_arguments.clone(),
            dyn_trait_method_calls: self.dyn_trait_method_calls.clone(),
            closure_capture_facts: self.closure_capture_facts.clone(),
            generator_capture_facts: self.generator_capture_facts.clone(),
            generator_frame_sources: self.generator_frame_sources.clone(),
            generator_alive_values: self.generator_alive_values.clone(),
            refused_generator_captures: self.refused_generator_captures.clone(),
            generator_frame: self.generator_frame.clone(),
            select_sources: self.select_sources.clone(),
            task_lifetimes: self.task_lifetimes.clone(),
            closure_escape_facts: self.closure_escape_facts.clone(),
            constructor_signatures: self.constructor_signatures.clone(),
            actor_spawn_args: self.actor_spawn_args.clone(),
            lambda_capture_depth: self.lambda_capture_depth.clone(),
            var_self_receiver: self.var_self_receiver.clone(),
            machine_body_owner: self.machine_body_owner.clone(),
            lambda_captures: self.lambda_captures.clone(),
            lambda_capture_facts: self.lambda_capture_facts.clone(),
            capture_takes: self.capture_takes.clone(),
            lent_payloads: self.lent_payloads.clone(),
            reportable_imports: self.reportable_imports.clone(),
            protected_prelude_bindings: self.protected_prelude_bindings.clone(),
            import_binding_spans: self.import_binding_spans.clone(),
            user_modules: self.user_modules.clone(),
            module_fn_exports: self.module_fn_exports.clone(),
            module_type_exports: self.module_type_exports.clone(),
            module_import_bindings: self.module_import_bindings.clone(),
            canonical_lifecycle_import_authority: self.canonical_lifecycle_import_authority.clone(),
            reported_type_visibility_violations: self.reported_type_visibility_violations.clone(),
            reported_undefined_named_types: self.reported_undefined_named_types.clone(),
            reported_borrow_types_outside_extern: self.reported_borrow_types_outside_extern.clone(),
            reported_gen_return_spellings: self.reported_gen_return_spellings.clone(),
            impls_registered: self.impls_registered.clone(),
            declared_type_param_names: self.declared_type_param_names.clone(),
            scope_local_type_params_only: self.scope_local_type_params_only.clone(),
            declared_nominal_type_names: self.declared_nominal_type_names.clone(),
            unqualified_to_module: self.unqualified_to_module.clone(),
            published_bare_type_owners: self.published_bare_type_owners.clone(),
            call_graph: self.call_graph.clone(),
            current_function: self.current_function.clone(),
            in_for_binding: self.in_for_binding.clone(),
            direct_for_iterable: self.direct_for_iterable.clone(),
            pending_pattern_plans: self.pending_pattern_plans.clone(),
            invalid_pattern_plan_spans: self.invalid_pattern_plan_spans.clone(),
            in_receive_fn: self.in_receive_fn.clone(),
            in_actor_handler_context: self.in_actor_handler_context.clone(),
            in_lambda_actor_body: self.in_lambda_actor_body.clone(),
            in_unsafe: self.in_unsafe.clone(),
            task_scope_depth: self.task_scope_depth.clone(),
            current_module: self.current_module.clone(),
            defs: self.defs.clone(),
            scopes: self.scopes.clone(),
            seed_defs: self.seed_defs.clone(),
            session_type_seed: self.session_type_seed.clone(),
            extern_table: self.extern_table.clone(),
            contractless_extern_occurrences: self.contractless_extern_occurrences.clone(),
            reported_declaration_collisions: self.reported_declaration_collisions.clone(),
            nominal_namespace_claims: self.nominal_namespace_claims.clone(),
            machine_variant_ids: self.machine_variant_ids.clone(),
            cross_module_colliding_record_names: self.cross_module_colliding_record_names.clone(),
            current_module_idx: self.current_module_idx.clone(),
            local_type_defs: self.local_type_defs.clone(),
            source_type_defs: self.source_type_defs.clone(),
            current_self_type: self.current_self_type.clone(),
            current_actor_type: self.current_actor_type.clone(),
            actor_field_binding_ids: self.actor_field_binding_ids.clone(),
            actor_callbacks: self.actor_callbacks.clone(),
            callback_lifetimes: self.callback_lifetimes.clone(),
            current_actor_fields: self.current_actor_fields.clone(),
            actor_consumed_state: self.actor_consumed_state.clone(),
            crash_hook_consumed_fields: self.crash_hook_consumed_fields.clone(),
            place_base_depth: self.place_base_depth.clone(),
            place_write_depth: self.place_write_depth.clone(),
            pattern_reads: self.pattern_reads.clone(),
            pattern_place: self.pattern_place.clone(),
            opened_owner: self.opened_owner.clone(),
            actor_protocol_descriptors: self.actor_protocol_descriptors.clone(),
            lambda_actor_declarations: self.lambda_actor_declarations.clone(),
            checking_trait_default: self.checking_trait_default,
            bound_argument_spans: self.bound_argument_spans.clone(),
            unavailable_default_bodies: self.unavailable_default_bodies.clone(),
            impl_alias_scopes: self.impl_alias_scopes.clone(),
            current_trait_for_self_projection: self.current_trait_for_self_projection.clone(),
            wasm_target: self.wasm_target,
            sandbox_target: self.sandbox_target,
            pointer_width: self.pointer_width,
            repl_fragment: self.repl_fragment,
            is_stdlib_source: self.is_stdlib_source.clone(),
            in_stdlib_registration: self.in_stdlib_registration.clone(),
            allow_prelude_redeclaration: self.allow_prelude_redeclaration,
            embedded_prelude: self.embedded_prelude.clone(),
            selected_builtin_items: self.selected_builtin_items.clone(),
            selected_receiver_modules: self.selected_receiver_modules.clone(),
            has_checked_program: self.has_checked_program.clone(),
            finalization_memo: self.finalization_memo.fork(),
            wasm_reject_spans: self.wasm_reject_spans.clone(),
            open_rewrites: self.open_rewrites.clone(),
            literal_inference: self.literal_inference.clone(),
            deferred_literal_patterns: self.deferred_literal_patterns.clone(),
            open_literals: self.open_literals.clone(),
            source_constants: self.source_constants.clone(),
            typed_constants: self.typed_constants.clone(),
            in_metadata_scope: self.in_metadata_scope,
            metadata_keys: self.metadata_keys.clone(),
            deferred_constants: self.deferred_constants.clone(),
            deferred_mailbox_bounds: self.deferred_mailbox_bounds.clone(),
            deferred_supervisor_bounds: self.deferred_supervisor_bounds.clone(),
            evaluating_constants: Vec::new(),
            checked_constants: self.checked_constants.clone(),
            failed_constants: self.failed_constants.clone(),
            call_type_args: self.call_type_args.clone(),
            callable_value_specializations: self.callable_value_specializations.clone(),
            record_init_type_args: self.record_init_type_args.clone(),
            builtin_result_output_type_args: self.builtin_result_output_type_args.clone(),
            deferred_bound_checks: self.deferred_bound_checks.clone(),
            qualified_projection_checks: self.qualified_projection_checks.clone(),
            deferred_wire_codecs: self.deferred_wire_codecs.clone(),
            intrinsic_declarations: self.intrinsic_declarations.clone(),
            pending_pattern_resolutions: self.pending_pattern_resolutions.clone(),
            variant_constructor_plans: self.variant_constructor_plans.clone(),
            lang_items: self.lang_items.clone(),
            lang_item_spans: self.lang_item_spans.clone(),
            pending_let_closure_name: self.pending_let_closure_name.clone(),
            builtin_result_option_method_sigs: self.builtin_result_option_method_sigs.clone(),
            builtin_vec_method_sigs: self.builtin_vec_method_sigs.clone(),
            lint_levels: self.lint_levels.clone(),
            lint_sources: self.lint_sources.clone(),
            import_type_name_aliases: self.import_type_name_aliases.clone(),
            implied_display_context: self.implied_display_context,
        }
    }

    fn admit_file_span_indices(&mut self, program: &Program) {
        self.file_span_indices = std::sync::Arc::new(
            program
                .module_graph
                .as_ref()
                .map(hew_parser::module::ModuleGraph::file_span_indices)
                .unwrap_or_default(),
        );
    }

    fn prepare_program(&mut self, program: &Program, dependency_bootstrap: bool) {
        self.admit_file_span_indices(program);
        // Mint the compile's module identities FIRST: every
        // registration pass below resolves declaration identity through this
        // table, so it must be complete before any key is minted.
        self.mint_module_identities(program);
        self.expansions = std::sync::Arc::new(program.expansions.clone());
        if !program.expansions.contexts.rows.is_empty() {
            let mut contexts = scope::SyntaxContexts::new();
            for row in &program.expansions.contexts.rows {
                let module = self
                    .defs
                    .module_for_source(&row.definition_source)
                    .expect("macro definition source has a minted module");
                contexts.mint(row.parent, module);
            }
            *self.scopes.contexts_mut() = contexts;
        }
        self.assign_module_packages();
        // Fresh extern authority per compile: contracts are
        // minted by the registration passes below; a stale table would leak
        // symbol ownership across `check_program` runs.
        self.extern_table = crate::extern_table::ExternTable::new();
        // Record concrete stdlib source provenance once, before registration
        // manufactures any compiler-recognized carrier signatures. Module
        // spelling is not authority: only the source selected by the stdlib
        // search-path resolver may receive Stream/Sink runtime identity.
        self.canonical_std_module_sources.clear();
        self.canonical_std_graph_modules.clear();
        self.current_module_is_canonical_std = false;
        self.canonical_std_root_sources.clear();
        self.module_source_paths.clear();
        self.module_item_sources.clear();
        self.current_item_source = None;
        self.current_item_ordinal = 0;
        self.file_type_decls.clear();
        if let Some(module_graph) = &program.module_graph {
            self.module_item_sources
                .clone_from(&module_graph.item_sources);
            // `hew check std/foo.hew` rewrites the graph root to a synthetic,
            // source-less floor module and promotes the shipped file to its
            // canonical `std.foo` identity. In a normal user program the root
            // always owns source paths, so this distinguishes direct shipped
            // compilation from merely importing a stdlib module.
            let directly_checked_stdlib = !dependency_bootstrap
                && module_graph
                    .modules
                    .get(&module_graph.root)
                    .is_some_and(|root| root.source_paths.is_empty());
            for (module_id, module) in &module_graph.modules {
                let module_full_path = module_id.dotted();
                if !module.source_paths.is_empty() {
                    self.module_source_paths
                        .insert(module_full_path.clone(), module.source_paths.clone());
                }
                if module.source_paths.iter().any(|source| {
                    self.module_registry
                        .is_std_source(source, &module_full_path)
                }) {
                    self.canonical_std_module_sources.insert(module_full_path);
                    self.canonical_std_graph_modules.insert(module_id.clone());
                }
                // A shipped stdlib file can be checked directly as the graph
                // root (`hew check std/string.hew`). Its root module has no
                // dotted identity, so recover its owner from the canonical
                // source path. A user root cannot obtain this authority.
                if directly_checked_stdlib {
                    for owner in module.source_paths.iter().filter_map(|source| {
                        self.module_registry
                            .stdlib_owner(source)
                            .map(|owner| owner.dotted())
                    }) {
                        self.canonical_std_module_sources.insert(owner.clone());
                        self.canonical_std_root_sources.insert(owner);
                    }
                }
            }
        }
        self.select_builtin_items(program);
        self.mint_source_declaration_identities(program);
        self.register_builtins();
        self.register_embedded_builtin_function_signatures(program);
        self.capture_protected_prelude_bindings();
        self.bind_builtins_prelude_in_scope();
        self.reject_non_root_protected_prelude_declarations(program);
        // Builtin registration consumes the selected canonical source, using
        // embedded source only when the graph has none. Record that producer
        // so prelude traits retain their canonical owner without granting a
        // user module named `builtins` the same authority.
        self.canonical_std_module_sources
            .insert("std.builtins".to_string());
        // Compute the precise cross-module record-name collision set before any
        // registration runs, so the imported-actor registration can owner-qualify
        // a colliding receive-fn return record to its declaring module.
        self.cross_module_colliding_record_names =
            Self::compute_cross_module_colliding_record_names(program);
        self.collect_declarations(program);
        self.fill_omitted_methods();
        self.intern_member_projections();
        // Validate the full `#[resource]` close contract and `#[linear]`
        // consuming-method rule once at registration, publishing
        // `self.resource_close: NominalId -> DefId` before any body check runs.
        self.validate_and_index_resource_contracts();
        // `optional` is a wire-schema admission marker, not an implicit
        // default. Check it after declarations and aliases have reached their
        // semantic `Ty` identity.
        self.validate_wire_optional_field_admission(program);
        // Offload signatures need every member type's class facts.
        self.validate_offload_declarations();

        // Build the actor protocol descriptor side-table BEFORE body checking.
        //
        // Calls and coercions consume the checked handler protocol during body checking.
        self.intern_handler_projections(program);
        self.actor_protocol_descriptors =
            build_actor_protocol_descriptors(program, &self.defs, self.sigs(), |ty| {
                self.bind_associated_schema_type(&self.normalize_for_use(ty))
            });
        self.register_actor_intercept_types(program);
    }

    /// Mint the binder of every associated type a declared member names. A
    /// type is classified, compared and released before, and without, a body
    /// that reads the member.
    fn intern_member_projections(&mut self) {
        let mut members: Vec<_> = self
            .type_defs
            .iter()
            .flat_map(|(id, definition)| {
                let fields = definition.fields.iter().map(|(name, ty)| (name, 0, ty));
                let payloads = definition.variants.iter().flat_map(|(name, variant)| {
                    let payload: Vec<&Ty> = match variant {
                        VariantDef::Unit => Vec::new(),
                        VariantDef::Tuple(payload) => payload.iter().collect(),
                        VariantDef::Struct(fields) => fields.iter().map(|(_, ty)| ty).collect(),
                    };
                    let positions = 1..;
                    positions
                        .zip(payload)
                        .map(move |(position, ty)| (name, position, ty))
                });
                fields
                    .chain(payloads)
                    .filter(|(_, _, ty)| ty.contains_assoc_type())
                    .map(|(name, position, ty)| ((*id, name.clone(), position), ty.clone()))
            })
            .collect();
        members.sort_by(|(left, _), (right, _)| left.cmp(right));
        for (_, ty) in members {
            self.intern_associated_schema_type(&self.normalize_for_use(&ty));
        }
    }

    /// Mint the binder of every associated type a handler signature names. A
    /// protocol is published before the bodies that also name them are checked.
    fn intern_handler_projections(&mut self, program: &Program) {
        let mut types = Vec::new();
        for (actor, declaration) in collect_program_actors(program, &self.defs) {
            for handler in &declaration.receive_fns {
                let kind = crate::DeclarationKind::ActorReceive;
                let signature = self
                    .defs
                    .member_of_kind(actor, handler.name.name, kind)
                    .and_then(|handler| self.fn_sigs.get(&handler));
                if let Some(signature) = signature {
                    types.extend(
                        signature
                            .params
                            .iter()
                            .map(|parameter| parameter.ty.clone()),
                    );
                    types.push(signature.return_type.clone());
                }
            }
        }
        for ty in types {
            self.intern_associated_schema_type(&ty);
        }
    }

    fn check_dependency_bodies(&mut self, program: &Program) {
        if let Some(ref mg) = program.module_graph {
            let span_indices = std::sync::Arc::clone(&self.file_span_indices);
            for mod_id in &mg.topo_order {
                if *mod_id == mg.root {
                    continue;
                }
                if let Some(module) = mg.modules.get(mod_id) {
                    self.plan_std_bodies(module);
                    self.check_dependency_module_bodies(mod_id, module, &span_indices, None);
                }
            }
            self.current_module = None;
            // Restore to 0 so subsequent root-level checks (program.items below)
            // still use module_idx = 0 for their span keys.
            self.current_module_idx = 0;
        }
    }

    fn check_dependency_module_bodies(
        &mut self,
        mod_id: &hew_parser::module::ModulePath,
        module: &hew_parser::module::Module,
        span_indices: &hew_parser::module::FileSpanIndices,
        requests: Option<&body_demand::Requests>,
    ) {
        let module_name = mod_id.dotted();
        self.current_module = Some(module_name.clone());
        // Index per SOURCE FILE, not per module: a directory
        // module assembles its peer `.hew` files into one module
        // whose items keep file-relative spans, so a per-module
        // index lets two peers with same-offset expressions
        // overwrite each other in `expr_types`.
        self.current_module_idx = span_indices.module_base(mod_id).unwrap_or_default();
        // Keep type resolution local to this module's declarations.
        let saved_local_type_defs = std::mem::take(&mut self.local_type_defs);
        let saved_source_type_defs = std::mem::take(&mut self.source_type_defs);
        for (item, _) in module.items.iter() {
            match item {
                Item::TypeDecl(td) => {
                    self.local_type_defs.insert(td.name.to_string());
                    self.source_type_defs.insert(td.name.to_string());
                }
                Item::Machine(md) => {
                    self.local_type_defs.insert(md.name.to_string());
                    self.source_type_defs.insert(md.name.to_string());
                    let event_type_name = format!("{}.Event", md.name);
                    self.local_type_defs.insert(event_type_name.clone());
                    self.source_type_defs.insert(event_type_name);
                }
                Item::Actor(ad) => {
                    self.local_type_defs.insert(ad.name.to_string());
                    self.source_type_defs.insert(ad.name.to_string());
                }
                _ => {}
            }
        }

        // Builtin/standard-library modules (`std::`, `hew::`,
        // `ecosystem::`) ship with the compiler; scope-level lints
        // inside them (UnusedVariable, UnusedMut) are implementation
        // details the user cannot act on.  Set the flag transiently
        // so `emit_scope_warnings` suppresses them for these bodies.
        // Mirrors the stdlib-skip guard already in `run_lints`.
        //
        // Real stdlib modules are at least 2 path segments deep
        // (e.g. ["std", "iter"]).  A single-segment module named
        // ["std"] is a user file (std.hew) and must NOT be treated
        // as stdlib — it still needs its scope warnings.  This
        // matches `is_builtin_module` in hew-compile, which requires
        // "std::" / "hew::" / "ecosystem::" (the double-colon
        // guarantees 2+ segments).
        let saved_is_stdlib_source = self.is_stdlib_source;
        if mod_id.segments.len() >= 2
            && matches!(
                mod_id.segments.first().map(|segment| segment.as_str()),
                Some("std" | "hew" | "ecosystem")
            )
        {
            self.is_stdlib_source = true;
        }

        let check_dependency_item = |checker: &mut Self, item_idx: usize| {
            let (item, span) = &module.items[item_idx];
            checker.current_item_source = checker
                .module_item_sources
                .get(&module_name)
                .and_then(|sources| sources.get(item_idx))
                .or_else(|| module.source_paths.first())
                .cloned();
            checker.current_module_idx = span_indices
                .item_index(mod_id, item_idx)
                .unwrap_or(checker.current_module_idx);
            let diagnostic_source = checker
                .item_file_routing_token(Some(&module_name), checker.current_item_source.as_ref())
                .unwrap_or_else(|| module_name.clone());
            let err_before = checker.errors.len();
            let warn_before = checker.warnings.len();
            checker.check_dependency_item_body(item, span, item_idx, requests);

            // An assembled peer retains file-relative spans, so
            // tag each item's diagnostics before advancing to the
            // next file. Replace the aggregate module fallback as
            // well as an absent source, while preserving an
            // explicitly different diagnostic owner.
            for error in &mut checker.errors[err_before..] {
                if error
                    .source_module
                    .as_deref()
                    .is_none_or(|source| source == module_name)
                {
                    error.source_module = Some(diagnostic_source.clone());
                }
            }
            for warning in &mut checker.warnings[warn_before..] {
                if warning
                    .source_module
                    .as_deref()
                    .is_none_or(|source| source == module_name)
                {
                    warning.source_module = Some(diagnostic_source.clone());
                }
            }
        };
        if let Some(items) = requests {
            for &item_idx in items.keys() {
                check_dependency_item(self, item_idx);
            }
        } else {
            // Evaluate module constants in dependency order before any
            // supervisor or function body reads them.
            self.check_module_constants(mod_id, module, span_indices);
            // Resolve declared supervisor child types before any
            // module body projects a child role, matching
            // `check_root_bodies`.
            for (item_idx, (item, _)) in module.items.iter().enumerate() {
                if matches!(item, Item::Supervisor(_)) {
                    check_dependency_item(self, item_idx);
                }
            }
            for item_idx in return_inference::body_order(&module.items) {
                if !matches!(module.items[item_idx].0, Item::Supervisor(_)) {
                    check_dependency_item(self, item_idx);
                }
            }
        }
        self.current_item_source = None;
        self.current_item_ordinal = 0;

        self.is_stdlib_source = saved_is_stdlib_source;

        self.local_type_defs = saved_local_type_defs;
        self.source_type_defs = saved_source_type_defs;
    }

    fn check_root_bodies(&mut self, program: &Program) {
        // Evaluate root constants in dependency order before any supervisor or
        // function body reads them.
        self.check_root_constants(program);
        // Resolve declared child types before any function projects a child
        // role, including a child whose type arguments come from config.
        for (item, span) in program
            .items
            .iter()
            .filter(|(item, _)| matches!(item, Item::Supervisor(_)))
        {
            self.check_item(item, span);
        }
        for idx in return_inference::body_order(&program.items) {
            let (item, span) = &program.items[idx];
            if !matches!(item, Item::Supervisor(_)) {
                self.check_item(item, span);
            }
        }
    }

    #[expect(
        clippy::too_many_lines,
        reason = "one ordered finalization phase resolves and drains all deferred checker facts"
    )]
    fn finish_program(
        &mut self,
        program: &Program,
        mut normalized_program: Option<std::sync::Arc<machine_normalize::NormalizedProgram>>,
    ) -> TypeCheckOutput {
        fn ty_contains_var(ty: &Ty) -> bool {
            matches!(ty, Ty::Var(_)) || ty.any_child(&ty_contains_var)
        }

        let _phase = crate::timing::Phase::start("checked facts");
        if let Some(normalized) = normalized_program.as_mut() {
            let origins = &mut std::sync::Arc::make_mut(normalized).source_origins;
            let origins = std::sync::Arc::make_mut(origins);
            for (call, defaults) in &self.call_default_arguments {
                for default in defaults {
                    origins
                        .source_spans
                        .insert(default.span.clone(), call.start..call.end);
                }
            }
            for (spawn, slots) in &self.spawn_argument_slots {
                for slot in slots {
                    if let SpawnSlot::ArgumentDefault(default) = slot {
                        origins
                            .source_spans
                            .insert(default.span.clone(), spawn.start..spawn.end);
                    }
                }
            }
        }
        let program = normalized_program
            .as_ref()
            .map_or(program, |normalized| &normalized.program);

        self.prepare_associated_schema_parameters();
        self.finish_literal_conversions();
        self.finish_variadic_arguments();
        self.finish_deferred_constants();
        self.finish_mailbox_bounds();
        self.finish_supervisor_bounds();
        self.check_supervisor_child_cycles();

        self.emit_dead_code_warnings();

        self.report_literal_misfits();
        self.check_settled_literal_patterns();
        self.settle_open_rewrites();
        // Drain deferred trait-bound checks after inference/defaulting settles,
        // but before unresolved-hole reporting so concrete bound failures stay
        // specific and unresolved holes remain authoritative.
        self.drain_deferred_bound_checks();
        self.check_qualified_projection_obligations();
        self.drain_deferred_wire_codecs();
        self.check_compile_time_invariants(program);
        self.check_stdlib_literals(program);

        // Semantic lint sweep. Runs after inference + defaulting have settled
        // so each lint can trust fully-resolved expression types. Findings are
        // routed by their configured level: `Deny` lints become hard errors,
        // everything else a warning. Keeping `Deny` out of `self.warnings`
        // preserves the `lint_warnings_have_warning_severity` invariant (the
        // warnings channel is warning-only).
        let mut lint_out: Vec<TypeError> = Vec::new();
        self.run_lints(program, &self.lint_levels, &mut lint_out);
        for diag in lint_out {
            if diag.severity == crate::error::Severity::Error {
                self.errors.push(diag);
            } else {
                self.warnings.push(diag);
            }
        }
        let resolved_builtin_result_output_type_args: HashMap<SpanKey, (Ty, Ty)> =
            std::mem::take(&mut self.builtin_result_output_type_args)
                .into_iter()
                .filter_map(|(k, (ok_ty, err_ty))| {
                    let ok_ty = self.finalize_type_for_handoff(&ok_ty);
                    let err_ty = self.finalize_type_for_handoff(&err_ty);
                    resolve_builtin_result_output_type_args(ok_ty, err_ty).map(|args| (k, args))
                })
                .collect();

        let trait_object_layouts = self.finalize_trait_object_layouts();
        // Also resolve inferred call type args so the enrichment layer can
        // fill in explicit type annotations for the codegen.
        let mut resolved_call_type_args: HashMap<SpanKey, Vec<Ty>> =
            std::mem::take(&mut self.call_type_args)
                .into_iter()
                .map(|(k, args)| {
                    let resolved: Vec<Ty> = args
                        .iter()
                        .map(|a| self.finalize_type_for_handoff(a))
                        .collect();
                    (k, resolved)
                })
                .collect();
        self.report_unsettled_call_type_args(&resolved_call_type_args);
        self.complete_associated_schema_arguments(&mut resolved_call_type_args);

        // Same boundary resolution for record-init type args.
        // Mirrors `resolved_call_type_args` so downstream consumers see
        // fully-resolved, literal-defaulted `Ty` values.
        let mut resolved_record_init_type_args: HashMap<SpanKey, Vec<Ty>> =
            std::mem::take(&mut self.record_init_type_args)
                .into_iter()
                .map(|(k, args)| {
                    let resolved: Vec<Ty> = args
                        .iter()
                        .map(|a| self.finalize_type_for_handoff(a))
                        .collect();
                    (k, resolved)
                })
                .collect();
        // Effect and transfer checks consume capture and actor-dispatch facts
        // before those facts are moved into the checked-program handoff.
        self.report_completion_call_cycles();
        let checked_impl_body_callees = self.checked_impl_body_callees();
        self.call_type_args = resolved_call_type_args;
        self.trait_selection = Some(std::sync::Arc::new(std::sync::Mutex::new(
            self.trait_selection_checker(),
        )));
        self.inherit_default_callable_formals();
        let callable_argument_flows = self.finish_callable_argument_flows();
        self.solve_callback_arguments(&callable_argument_flows);
        self.classify_closure_escapes(program);

        // Resolve any remaining type variables in expr_types via the
        // substitution so the enrichment layer sees concrete types, then
        // materialize surviving literal kinds at the checked-output boundary.
        // A second pass is only needed when alias expansion or literal
        // defaulting exposes an associated-type projection or inference var.
        let has_type_aliases = !self.type_aliases.is_empty();
        let mut resolved_expr_types: HashMap<SpanKey, Ty> =
            HashMap::with_capacity(self.expr_types.len());
        for (k, v) in &self.expr_types {
            let mut resolved = self.finalize_type_for_handoff(v);
            if let Some((ok_ty, err_ty)) = resolved_builtin_result_output_type_args.get(k) {
                resolved = patch_builtin_result_output_type(resolved, ok_ty, err_ty);
            }
            if resolved.contains_assoc_type() || (has_type_aliases && ty_contains_var(&resolved)) {
                resolved = self.finalize_type_for_handoff(&resolved);
            }
            resolved_expr_types.insert(k.clone(), resolved);
        }

        // Refine the final table while the producer and call environments
        // are still available to the transfer and suspension checks.
        let generator_views = self.settle_generator_types(&mut resolved_expr_types);
        self.mark_unbounded_instantiations();
        let mut suspension_effects = self.finish_suspension_effects(&callable_argument_flows);
        self.finish_actor_callbacks(&mut suspension_effects);
        let mut resolved_call_type_args = std::mem::take(&mut self.call_type_args);
        self.finish_task_lifetimes(&callable_argument_flows);
        self.pending_callable_arguments.clear();
        let resolved_closure_capture_facts = std::mem::take(&mut self.closure_capture_facts)
            .into_iter()
            .map(|(k, facts)| {
                let resolved = facts
                    .into_iter()
                    .map(|mut fact| {
                        fact.ty = self.finalize_type_for_handoff(&fact.ty);
                        fact
                    })
                    .collect();
                (k, resolved)
            })
            .collect();
        let resolved_actor_method_dispatch = std::mem::take(&mut self.actor_method_dispatch)
            .into_iter()
            .map(|(k, kind)| {
                let resolved_kind = match kind {
                    message @ ActorMethodKind::Message { .. } => message,
                    ActorMethodKind::Ask {
                        method,
                        reply_ty,
                        policy,
                    } => ActorMethodKind::Ask {
                        method,
                        reply_ty: self.finalize_type_for_handoff(&reply_ty),
                        policy,
                    },
                    ActorMethodKind::StreamProducer(method, elem_ty) => {
                        ActorMethodKind::StreamProducer(
                            method,
                            self.finalize_type_for_handoff(&elem_ty),
                        )
                    }
                };
                (k, resolved_kind)
            })
            .collect();
        self.actor_method_dispatch = resolved_actor_method_dispatch;

        let ty_needs_repass = |ty: &Ty| ty.contains_assoc_type() || ty_contains_var(ty);
        let fn_sig_needs_repass = |sig: &FnSig| {
            ty_needs_repass(&sig.return_type)
                || sig.params.iter().any(|param| ty_needs_repass(&param.ty))
        };
        let type_def_needs_repass = |type_def: &TypeDef| {
            type_def.fields.values().any(ty_needs_repass)
                || type_def.variants.values().any(|variant| match variant {
                    VariantDef::Unit => false,
                    VariantDef::Tuple(fields) => fields.iter().any(ty_needs_repass),
                    VariantDef::Struct(fields) => fields.iter().any(|(_, ty)| ty_needs_repass(ty)),
                })
                || type_def.methods.values().any(fn_sig_needs_repass)
        };

        // Resolve declarations against the live declaration table. Taking
        // `type_defs` here left `canonical_nominal_name` with nothing to prove
        // an import alias against, so a package-local `cfg.Config` kept its
        // alias spelling while the expression table - finalized just above,
        // with the table populated - carried the canonical `probe.cfg.Config`.
        // Only std spellings survived, through the `canonical_std_module_sources`
        // disjunct.
        let rendering_members = if self.errors.is_empty() {
            self.type_defs
                .iter()
                .map(|(id, definition)| {
                    (
                        *id,
                        crate::type_facts::RenderingMembers::new(definition, |ty| {
                            self.subst.resolve(ty).materialize_literal_defaults()
                        }),
                    )
                })
                .collect()
        } else {
            HashMap::new()
        };
        let mut resolved_type_defs: HashMap<crate::NominalId, TypeDef> = self
            .type_defs
            .iter()
            .map(|(id, type_def)| (*id, self.resolve_type_def(type_def)))
            .collect();

        let resolved_type_aliases = self.resolved_type_aliases();
        let trait_defaults = self.resolved_trait_defaults();

        let mut resolved_fn_sigs: HashMap<crate::DefId, FnSig> = std::mem::take(&mut self.fn_sigs)
            .into_iter()
            .map(|(id, sig)| {
                let resolved = self.resolve_source_fn_sig(id, &sig);
                (id, resolved)
            })
            .collect();
        self.validate_intrinsic_function_values(&resolved_expr_types);
        self.validate_checker_output_contract(
            &mut resolved_expr_types,
            &mut resolved_type_defs,
            &mut resolved_fn_sigs,
            &mut resolved_call_type_args,
            &mut resolved_record_init_type_args,
        );
        let mut dispatch = self.dispatch.clone();
        dispatch.retain_declarations(|declaration| resolved_fn_sigs.contains_key(&declaration));
        if has_type_aliases {
            for (declaration, sig) in &mut resolved_fn_sigs {
                if fn_sig_needs_repass(sig) {
                    *sig = self.resolve_source_fn_sig(*declaration, sig);
                }
            }
            for type_def in resolved_type_defs.values_mut() {
                if type_def_needs_repass(type_def) {
                    *type_def = self.resolve_type_def(type_def);
                }
            }
        }
        let callable_value_specializations = self.finalize_callable_value_specializations();
        let test_entry_plans = self.classify_test_entry_plans(program, &resolved_fn_sigs);
        let entry_exit_plan = if self.test_entry_selections.is_some() {
            None
        } else {
            self.classify_entry_exit_plan(program, &resolved_fn_sigs)
        };
        self.attach_receive_failure_displays(&resolved_fn_sigs);
        for cycle in
            crate::cycle::detect_recursive_value_type_cycles(crate::check::TypeDefView::new(
                &self.defs,
                &resolved_type_defs,
                &self.registry.associated_types,
            ))
        {
            let span = self
                .type_def_spans
                .get(&cycle.edge.from)
                .cloned()
                .unwrap_or(0..0);
            let type_kind = resolved_type_defs
                .get(&cycle.edge.from_id)
                .map_or("type", |type_def| value_type_kind_label(type_def.kind));
            self.errors.push(TypeError::recursive_value_type(
                span,
                type_kind,
                &cycle.edge.from,
                &cycle.edge.member_desc,
                &cycle.edge.to,
            ));
        }
        // Admission consumes the complete post-substitution declarations.
        // Keep `self.type_defs` populated for post-`check_program` queries and
        // `Checker::run_lints`, while moving `self.fn_sigs` into the output.
        self.type_defs = resolved_type_defs.clone();
        self.fn_sigs = resolved_fn_sigs;
        self.finalize_builtin_clone_admission();
        let mut resolved_lowering_facts = self.finalize_lowering_facts();
        admissibility::validate_lowering_facts_output_contract(
            &mut resolved_lowering_facts,
            &resolved_expr_types,
        );
        self.finalize_hashmap_admission();
        self.finalize_hashset_admission();
        self.finalize_vec_admission();
        if let Some(normalized) = &normalized_program {
            self.check_machine_payloads(&normalized.payloads, &resolved_expr_types);
        }
        self.finalize_generic_requirements();
        // A slot whose method has no implementation at this instance was
        // assumed to wait. The unmet bound is the whole story there.
        let unmet: HashSet<_> = self
            .errors
            .iter()
            .filter(|error| error.kind == TypeErrorKind::BoundsNotSatisfied)
            .map(|error| (error.source_module.clone(), error.span.clone()))
            .collect();
        self.errors.retain(|error| {
            error.kind != TypeErrorKind::DynSlotSuspends
                || !unmet.contains(&(error.source_module.clone(), error.span.clone()))
        });
        // Different calls can instantiate the same invalid payload. Report
        // each distinct declaration error once at its authored field.
        if normalized_program
            .as_ref()
            .is_some_and(|program| !program.payloads.is_empty())
        {
            let mut reported = HashSet::new();
            self.errors.retain(|error| {
                error.kind != TypeErrorKind::MachineDeclaration
                    || reported.insert((
                        error.source_module.clone(),
                        error.span.clone(),
                        error.message.clone(),
                    ))
            });
        }

        self.report_unresolved_inference_holes(program);
        self.report_unresolved_monomorphic_sites();

        // The actor protocol descriptor map is the only msg_id authority
        // downstream; a colliding actor is absent from it, which MIR/codegen
        // treat as fail-closed. It was built before body checking (so
        // `conn.attach(this)` could read it); take it rather than rebuild, which
        // would double-emit the collision diagnostics.
        self.select_wire_actor_codecs();
        let actor_protocol_descriptors = std::mem::take(&mut self.actor_protocol_descriptors);

        // Build the typed `resolved_expr_types` handoff map. A conversion
        // failure is legitimate only for a covered generic position that
        // monomorphization resolves later; the `debug_assert!` below catches
        // any other inadmissible type that survived the output contract.
        let resolved_expr_types_typed: HashMap<SpanKey, ResolvedTy> = {
            // The totality invariant holds for *accepted* programs only: "every
            // accepted expression span has a concrete ResolvedTy, OR the program
            // was rejected." A rejected program hands off no CheckedProgram, so
            // error-recovery placeholders legitimately survive in it.
            let program_accepted = self.errors.is_empty();
            let mut typed = HashMap::with_capacity(resolved_expr_types.len());
            for (key, ty) in &resolved_expr_types {
                match ResolvedTy::from_ty(ty) {
                    Ok(resolved) => {
                        typed.insert(key.clone(), resolved);
                    }
                    Err(boundary_err) => {
                        // The span is not concrete, so it is omitted.
                        //
                        //  - `UnresolvedInference` / `UnresolvedAssocProjection`:
                        //    a covered generic position monomorphization resolves.
                        //
                        //  - `TaintedError`: expected in a rejected program. In an
                        //    accepted one it is an upstream checker bug (the
                        //    contract gate prunes leaked inference vars but not
                        //    `Ty::Error`); omitting it is fail-closed. Known
                        //    instance: `ScopeError<i64>.cancelled_count` resolves
                        //    to `Ty::Error` though it is declared `i64`.
                        //
                        //  - `UnmaterializedLiteral`: must never survive, because
                        //    `materialize_literal_defaults` ran at the boundary.
                        debug_assert!(
                            !program_accepted
                                || !matches!(
                                    boundary_err,
                                    BoundaryError::UnmaterializedLiteral { .. }
                                ),
                            "W4.047 totality gap: surviving expr_types entry at \
                             {key:?} has type {ty:?} that fails ResolvedTy::from_ty \
                             ({boundary_err}) — an unmaterialized numeric literal \
                             crossed the checker->HIR handoff (literal-defaulting \
                             totality hole)"
                        );
                    }
                }
            }
            typed
        };
        self.check_vector_reads(&resolved_expr_types_typed);

        let mut resolved_annotation_types = HashMap::new();
        let saved_module = self.current_module.clone();
        for (site, (ty, module)) in std::mem::take(&mut self.annotation_types) {
            self.current_module = module;
            let ty = self.finalize_type_for_handoff(&ty);
            if let Ok(ty) = ResolvedTy::from_ty(&ty) {
                let ty = restore_member_opacity(ty, &self.defs, &|name| {
                    self.class_declarations().is_opaque_type(name)
                });
                resolved_annotation_types.insert(site, ty);
            }
        }
        let mut resolved_binding_types = HashMap::new();
        for (binding, (ty, module)) in std::mem::take(&mut self.binding_types) {
            self.current_module = module;
            let ty = self.finalize_type_for_handoff(&ty);
            if let Ok(ty) = ResolvedTy::from_ty(&ty) {
                let ty = restore_member_opacity(ty, &self.defs, &|name| {
                    self.class_declarations().is_opaque_type(name)
                });
                resolved_binding_types.insert(binding, ty);
            }
        }
        self.current_module = saved_module;

        // The §6.3 fact table describes an accepted program. A rejected one
        // hands off no CheckedProgram, and its declaration graph may be
        // ill-formed - `type Direct { next: Direct }` has no finite value
        // layout - so the hash and eq eligibility walks it would drive have no
        // bottom. Building nothing there is the same rule the typed
        // `resolved_expr_types` handoff above states for its own totality.
        let (type_fact_context, type_facts) = if self.errors.is_empty() {
            let (context, facts, refusals) = self.build_type_facts(&resolved_expr_types_typed);
            self.errors.extend(refusals);
            (context.with_rendering_members(rendering_members), facts)
        } else {
            (TypeFactContext::default(), BTreeMap::new())
        };
        // Flush any pending dirty registration before the handle-bearing set is
        // moved out: the output layer uses it for codegen decisions, and it
        // reads the declaration table the output takes next.
        self.ensure_handle_bearing_fresh();
        // The checker keeps its table: post-check queries resolve through it.
        let defs = std::sync::Arc::new(self.defs.clone());
        let mut resolutions = self.scopes.take_resolutions();
        for (file, span, id) in self.scopes.type_parameter_declarations() {
            if let Some(span_file) = self.span_file_of(file) {
                resolutions
                    .entry(SpanKey::in_module(span, span_file))
                    .or_insert(scope::Resolution::Param(id));
            }
        }
        let mut authored_declarations = HashMap::new();
        if let Some(normalized) = &normalized_program {
            publish_authored_payloads(
                &normalized.authored_payload_spans,
                &mut resolutions,
                &mut resolved_annotation_types,
            );
            self.publish_authored_variants(
                &normalized.authored_variants,
                &mut resolutions,
                &mut authored_declarations,
            );
        }
        let shorthand_field_labels = self.scopes.take_shorthand_labels();
        let contexts = self.scopes.contexts().clone();
        let program_accepted = self.errors.is_empty();
        let for_loop_plans = std::mem::take(&mut self.for_loop_plans)
            .into_iter()
            .map(|(key, mut plan)| {
                let finalize_call = |call: &mut CheckedForMethod| {
                    call.return_type = self.finalize_type_for_handoff(&call.return_type);
                    for arguments in [&mut call.trait_args, &mut call.impl_args] {
                        for ty in arguments {
                            *ty = self.finalize_type_for_handoff(ty);
                        }
                    }
                    if let crate::CallTarget::ImplMethod(declaration) = call.target {
                        if let Some(expanded) =
                            self.expand_associated_schema_arguments(declaration, &call.impl_args)
                        {
                            call.impl_args = expanded;
                        }
                    }
                };
                plan.item_type = self.finalize_type_for_handoff(&plan.item_type);
                if let CheckedForLoopKind::Iterator(iterator) = &mut plan.kind {
                    if let Some(into_iter) = &mut iterator.into_iter {
                        finalize_call(into_iter);
                    }
                    finalize_call(&mut iterator.next);
                    iterator.cursor_type = self.finalize_type_for_handoff(&iterator.cursor_type);
                }
                (key, plan)
            })
            .collect();
        let imported_impl_body_facts = if program_accepted {
            checked_impl_body_callees
                .into_iter()
                .filter_map(|(declaration, callees)| {
                    let sig = self.fn_sigs.get(&declaration)?;
                    let params = sig
                        .params
                        .iter()
                        .map(|parameter| ResolvedTy::from_ty(&parameter.ty).ok())
                        .collect::<Option<Vec<_>>>()?;
                    let return_type = ResolvedTy::from_ty(&sig.return_type).ok()?;
                    let receiver = sig
                        .impl_method
                        .as_ref()
                        .and_then(|method| method.receiver)
                        .map(crate::NominalId::of_declaration);
                    Some((
                        declaration,
                        ImportedImplBodyFact {
                            receiver,
                            params,
                            return_type,
                            callees,
                        },
                    ))
                })
                .collect()
        } else {
            HashMap::new()
        };
        let opaque_resource_candidates = self.derive_opaque_resource_candidate_graph(&self.fn_sigs);
        let source_function_targets = if program_accepted {
            self.fn_sigs
                .keys()
                .filter(|&&declaration| {
                    self.defs.kind(declaration) == crate::DeclarationKind::Function
                        && !self.defs.is_builtin_callable(declaration)
                })
                .map(|declaration| (*declaration, self.call_target_for_callable(*declaration)))
                .collect()
        } else {
            HashMap::new()
        };
        for (source, span, name) in &self.expansions.used_imports {
            if let Some(module) = self.defs.module_for_source(source) {
                self.scopes
                    .mark_import_used(scope::ImportSite::new(module, span), *name);
            }
        }
        self.scopes.credit_impl_imports(&self.defs);
        self.credit_public_impl_provider_imports();
        let mut output = TypeCheckOutput {
            pointer_width: self.pointer_width,
            file_span_indices: std::sync::Arc::clone(&self.file_span_indices),
            embedded_prelude: self.embedded_prelude.clone(),
            selected_builtin_items: self.selected_builtin_items.clone(),
            canonical_std_modules: self.canonical_std_graph_modules.clone(),
            input_references: std::mem::take(&mut self.input_references),
            inputs: self
                .input_provider
                .as_ref()
                .map(|provider| provider.inputs())
                .unwrap_or_default(),
            compile_time_values: std::mem::take(&mut self.compile_time_values),
            typed_constants: std::mem::take(&mut self.typed_constants),
            metadata_keys: std::mem::take(&mut self.metadata_keys),
            declaration_type_parameters: self.scopes.declaration_parameter_facts(),
            associated_type_schemas: self.registry.associated_types.clone(),
            resolved_annotation_types,
            resolved_binding_types,
            normalized_program: normalized_program.clone(),
            select_sources: std::mem::take(&mut self.select_sources),
            task_scope_results: std::mem::take(&mut self.task_lifetimes.scope_results),
            task_result_lifetimes: self.task_lifetimes.checked_results(),
            suspension_effects,
            recovery_kinds: std::mem::take(&mut self.recovery_kinds),
            call_argument_slots: std::mem::take(&mut self.call_argument_slots),
            io_timeouts: std::mem::take(&mut self.io_timeouts),
            call_default_arguments: std::mem::take(&mut self.call_default_arguments),
            spawn_argument_slots: std::mem::take(&mut self.spawn_argument_slots),
            supervisor_wiring: std::mem::take(&mut self.supervisor_wiring),
            supervisor_startup_order: std::mem::take(&mut self.supervisor_startup_order),
            supervisor_restart_budgets: std::mem::take(&mut self.supervisor_restart_budgets),
            expr_types: resolved_expr_types,
            // An alias that owns a `Display` impl keeps its authored head.
            interpolation_display_types: if program_accepted {
                std::mem::take(&mut self.interpolation_display_types)
                    .into_iter()
                    .map(|(key, ty)| (key, self.subst.resolve(&ty).materialize_literal_defaults()))
                    .collect()
            } else {
                HashMap::new()
            },
            unrendered_assertion_operands: std::mem::take(&mut self.unrendered_assertion_operands),
            unbounded_stops: std::mem::take(&mut self.unbounded_stops),
            user_comparison_dispatch: std::mem::take(&mut self.user_comparison_dispatch),
            arithmetic_dispatch: std::mem::take(&mut self.arithmetic_dispatch),
            numeric_operand_coercions: std::mem::take(&mut self.numeric_operand_coercions)
                .into_iter()
                .map(|(key, ty)| (key, self.finalize_type_for_handoff(&ty)))
                .collect(),
            extern_method_signatures: std::mem::take(&mut self.extern_method_signatures),
            actor_self_state_fields: std::mem::take(&mut self.actor_self_state_fields),
            moves_after_arguments: std::mem::take(&mut self.moves_after_arguments),
            actor_deferred_field_decls: std::mem::take(&mut self.actor_deferred_field_decls),
            first_stores: std::mem::take(&mut self.first_stores),
            for_loop_plans,
            borrowed_element_index_reads: std::mem::take(&mut self.borrowed_element_index_reads),
            borrowed_element_option_reads: std::mem::take(&mut self.borrowed_element_option_reads),
            type_facts,
            type_fact_context: type_fact_context.with_defs(std::sync::Arc::clone(&defs)),
            resolved_expr_types: resolved_expr_types_typed,
            generator_views,
            is_type_patterns: std::mem::take(&mut self.is_type_patterns),
            method_call_receiver_kinds: std::mem::take(&mut self.method_call_receiver_kinds),
            trait_qualified_calls: std::mem::take(&mut self.trait_qualified_calls),
            method_call_discharges_receiver: std::mem::take(
                &mut self.method_call_discharges_receiver,
            ),
            resource_close: std::mem::take(&mut self.resource_close),
            linear_abandon: std::mem::take(&mut self.linear_abandon),
            opaque_resource_candidates,
            actor_handler_state_guards: std::mem::take(&mut self.actor_handler_state_guards),
            supervisor_child_slots: std::mem::take(&mut self.supervisor_child_slots),
            children_sites: std::mem::take(&mut self.children_sites),
            lowering_facts: resolved_lowering_facts,
            method_call_rewrites: std::mem::take(&mut self.method_call_rewrites),
            resolved_calls: std::mem::take(&mut self.resolved_calls),
            import_type_name_aliases: std::mem::take(&mut self.import_type_name_aliases),
            module_import_bindings: std::mem::take(&mut self.module_import_bindings),
            published_bare_const_owners: std::mem::take(&mut self.published_bare_const_owners),
            import_fn_name_aliases: std::mem::take(&mut self.import_fn_name_aliases),
            width_cast_lowerings: if program_accepted {
                self.width_cast_lowerings()
            } else {
                HashMap::new()
            },
            try_width_cast_lowerings: if program_accepted {
                self.try_width_cast_lowerings()
            } else {
                HashMap::new()
            },
            actor_method_dispatch: std::mem::take(&mut self.actor_method_dispatch),
            actor_delivery_calls: std::mem::take(&mut self.actor_delivery_calls),
            machine_method_dispatch: std::mem::take(&mut self.machine_method_dispatch),
            tail_ok_coercions: std::mem::take(&mut self.tail_ok_coercions),
            yield_ok_coercions: std::mem::take(&mut self.yield_ok_coercions),
            failing_generators: std::mem::take(&mut self.failing_generators),
            result_return_coercions: std::mem::take(&mut self.result_return_coercions),
            assign_target_kinds: std::mem::take(&mut self.assign_target_kinds),
            assign_target_shapes: std::mem::take(&mut self.assign_target_shapes),
            indexed_place_operations: std::mem::take(&mut self.indexed_place_operations),
            errors: {
                self.settle_errors();
                std::mem::take(&mut self.errors)
            },
            warnings: std::mem::take(&mut self.warnings),
            user_clone_record_seeds: std::mem::take(&mut self.user_clone_record_seeds),
            type_defs: resolved_type_defs,
            resolved_type_aliases,
            defs,
            resolutions,
            shorthand_field_labels,
            argument_labels: std::mem::take(&mut self.argument_labels),
            own_method_slots: std::mem::take(&mut self.own_method_slots),
            authored_declarations,
            contexts,
            c_abi: std::mem::take(&mut self.c_abi),
            entry_exit_plan,
            test_entry_plans,
            extern_contracts: std::mem::take(&mut self.extern_table),
            fn_sigs: std::mem::take(&mut self.fn_sigs),
            dispatch,
            direct_call_targets: std::mem::take(&mut self.direct_call_targets),
            source_function_targets,
            imported_impl_body_facts,
            indirect_call_candidates: std::mem::take(&mut self.indirect_call_candidates),
            callable_argument_flows,
            generic_trait_call_arguments: std::mem::take(&mut self.generic_trait_call_arguments),
            callable_formals: std::mem::take(&mut self.callable_formals),
            aggregate_field_candidates: std::mem::take(&mut self.aggregate_field_candidates),
            loop_value_candidates: std::mem::take(&mut self.loop_value_candidates),
            callable_return_candidates: std::mem::take(&mut self.callable_return_candidates),
            callable_receiver_outputs: std::mem::take(&mut self.callable_receiver_outputs),
            trait_method_ids: std::mem::take(&mut self.trait_method_ids),
            trait_defaults,
            consuming_methods: std::mem::take(&mut self.consuming_methods),
            root_value_bindings: std::mem::take(&mut self.root_value_bindings),
            handle_bearing_structs: std::mem::take(&mut self.handle_bearing_structs),
            cycle_capable_actors: HashSet::new(),
            user_modules: std::mem::take(&mut self.user_modules),
            call_type_args: resolved_call_type_args,
            callable_value_specializations,
            record_init_type_args: resolved_record_init_type_args,
            stack_hints: std::mem::take(&mut self.stack_hints),
            dyn_trait_coercions: std::mem::take(&mut self.dyn_trait_coercions),
            error_conversions: std::mem::take(&mut self.error_conversions),
            dyn_trait_method_calls: std::mem::take(&mut self.dyn_trait_method_calls),
            trait_object_layouts,
            closure_capture_facts: resolved_closure_capture_facts,
            generator_capture_facts: if program_accepted {
                std::mem::take(&mut self.generator_capture_facts)
                    .into_iter()
                    .map(|(body, mut facts)| {
                        for fact in &mut facts {
                            fact.ty = self.finalize_type_for_handoff(&fact.ty);
                        }
                        (body, facts)
                    })
                    .collect()
            } else {
                HashMap::new()
            },
            closure_escape_facts: std::mem::take(&mut self.closure_escape_facts),
            actor_protocol_descriptors,
            lambda_actor_declarations: std::mem::take(&mut self.lambda_actor_declarations),
            intrinsic_declarations: std::mem::take(&mut self.intrinsic_declarations),
            variant_constructor_plans: if program_accepted {
                std::mem::take(&mut self.variant_constructor_plans)
                    .into_iter()
                    .map(|(key, mut plan)| {
                        for field in &mut plan.fields {
                            field.ty = self.finalize_type_for_handoff(&field.ty);
                        }
                        (key, plan)
                    })
                    .collect()
            } else {
                HashMap::new()
            },
            unavailable_default_bodies: std::mem::take(&mut self.unavailable_default_bodies),
            pattern_resolutions: std::mem::take(&mut self.pending_pattern_resolutions)
                .into_iter()
                .map(|(k, mut arm)| {
                    // Resolve inference variables in every payload binding type.
                    for pb in &mut arm.payload_bindings {
                        pb.ty = self.finalize_type_for_handoff(&pb.ty);
                    }
                    for nested in &mut arm.payload_variant_patterns {
                        self.finalize_payload_variant_pattern(nested);
                    }
                    (k, arm)
                })
                .collect(),
            pattern_plans: if program_accepted {
                std::mem::take(&mut self.pending_pattern_plans)
                    .into_iter()
                    .map(|(key, mut plan)| {
                        for field in &mut plan.fields {
                            field.ty = self.finalize_type_for_handoff(&field.ty);
                        }
                        (key, plan)
                    })
                    .collect()
            } else {
                HashMap::new()
            },
            lang_items: std::mem::take(&mut self.lang_items),
            // Publish after the remaining pattern/signature finalization has
            // finished crediting lexical and implementation-provider routes.
            used_imports: HashSet::new(),
            scopes: std::sync::Arc::new(self.scopes.clone()),
            focused_file: None,
            focused_file_index: 0,
        };

        // Detect actor reference cycles and emit warnings.
        let (cycle_capable, cycles) = crate::cycle::detect_actor_ref_cycles(output.types());
        for cycle_actors in &cycles {
            let desc = cycle_actors.join(" -> ");
            let span = cycle_actors
                .iter()
                .filter_map(|name| self.type_def_spans.get(name).cloned())
                .min_by_key(|span| span.start)
                .unwrap_or(0..0);
            output
                .warnings
                .push(TypeError::actor_ref_cycle(span, &desc));
        }
        for cycle in crate::cycle::detect_strong_rc_cycles(output.types()) {
            let span = cycle
                .iter()
                .filter_map(|name| self.type_def_spans.get(name).cloned())
                .min_by_key(|span| span.start)
                .unwrap_or(0..0);
            output
                .warnings
                .push(TypeError::strong_rc_cycle(span, &cycle.join(" -> ")));
        }
        output.cycle_capable_actors = cycle_capable;
        // A checkpoint root declares no machine, and its dependencies' machines
        // were proved pure when the checkpoint was finalized.
        if output.errors.is_empty() && self.finalization_memo.reuse().is_none() {
            let machine_errors = machine_effects::validate(&output, &output.resource_close);
            output.errors.extend(machine_errors);
        }
        if let Some(normalized) = &normalized_program {
            normalized.merge_head_binding_diagnostics(&mut output.errors, &mut output.warnings);
            normalized.merge_evaluator_diagnostics(&mut output.errors);
            normalized.merge_evaluator_diagnostics(&mut output.warnings);
            for diagnostic in output.errors.iter_mut().chain(output.warnings.iter_mut()) {
                // Generated extents can map to a whole authored declaration,
                // rather than an exact editable token. Keep their prose but do
                // not publish a replacement against that coarse origin.
                diagnostic.fixes.retain(|fix| {
                    fix.edits.iter().all(|edit| {
                        normalized
                            .source_span(&(edit.span.start..edit.span.end))
                            .is_none()
                    })
                });
                if let Some(source) = normalized.source_span(&diagnostic.span) {
                    diagnostic.span = source.clone();
                    diagnostic.fixes.clear();
                }
            }
            Self::project_machine_expr_types(normalized, &mut output.expr_types);
        }

        if output.errors.is_empty() && !self.repl_fragment {
            self.emit_unused_imports(&mut output.warnings);
        }
        output.used_imports = self.scopes.take_used_imports();
        output
    }

    /// Republish machine body types at the source spans they came from.
    ///
    /// A machine is normalized into ordinary declarations before checking, so
    /// every expression inside a transition body is checked at a generated
    /// span. Editors read `expr_types` by source span, so without this
    /// projection hover and inlay hints go blank inside a machine. Source
    /// spans that already carry a type keep it, and a source span reached by
    /// two generated spans that disagree is dropped rather than resolved
    /// arbitrarily.
    fn project_machine_expr_types(
        normalized: &NormalizedProgram,
        expr_types: &mut HashMap<SpanKey, Ty>,
    ) {
        let mut projected: HashMap<SpanKey, Ty> = HashMap::new();
        let mut ambiguous: HashSet<SpanKey> = HashSet::new();
        for (key, ty) in expr_types.iter() {
            let Some(source) = normalized.source_span(&(key.start..key.end)) else {
                continue;
            };
            let source_key = SpanKey::in_module(source, key.module_idx);
            if expr_types.contains_key(&source_key) {
                continue;
            }
            match projected.entry(source_key.clone()) {
                Entry::Occupied(existing) => {
                    if existing.get() != ty {
                        ambiguous.insert(source_key);
                    }
                }
                Entry::Vacant(slot) => {
                    slot.insert(ty.clone());
                }
            }
        }
        for key in &ambiguous {
            projected.remove(key);
        }
        expr_types.extend(projected);
    }

    /// Restore the checker to the same program-owned state as a fresh instance.
    ///
    /// A checker may be reused by front ends, but every table populated while
    /// checking one program must be absent from the next program.  Rebuilding
    /// the checker is less error-prone than maintaining a second, incomplete
    /// list of registries whenever a new checker-side cache is added. The
    /// module registry preserves only parsed module data; its active modules
    /// and derived handle/drop metadata are structurally replaced.
    fn reset_for_program(&mut self) {
        let module_registry = std::mem::replace(
            &mut self.module_registry,
            crate::module_registry::ModuleRegistry::new(vec![]),
        )
        .for_new_program();
        let wasm_target = self.wasm_target;
        let sandbox_target = self.sandbox_target;
        let pointer_width = self.pointer_width;
        let repl_fragment = self.repl_fragment;
        let is_stdlib_source = self.is_stdlib_source;
        let lint_levels = self.lint_levels.clone();
        let lint_sources = self.lint_sources.clone();
        let entry_selection = self.entry_selection;
        let test_entry_selections = self.test_entry_selections.clone();

        *self = Self::new(module_registry);
        self.wasm_target = wasm_target;
        self.sandbox_target = sandbox_target;
        self.pointer_width = pointer_width;
        self.repl_fragment = repl_fragment;
        self.is_stdlib_source = is_stdlib_source;
        self.has_checked_program = true;
        self.lint_levels = lint_levels;
        self.lint_sources = lint_sources;
        self.entry_selection = entry_selection;
        self.test_entry_selections = test_entry_selections;
    }

    /// The canonical prelude is an import-only authority manifest: its imports
    /// are intentionally consumed by later user programs, not by its own body.
    fn is_canonical_prelude_manifest_import(&self, stored_module: Option<&str>) -> bool {
        stored_module == Some("std.prelude")
            || (stored_module.is_none() && self.canonical_std_root_sources.contains("std.prelude"))
    }

    /// Escape classifier. Walks the program AST after type-checking,
    /// identifies every closure literal, and records a
    /// `ClosureEscapeFact` keyed by the literal's span in
    /// `self.closure_escape_facts`. Conservative default: closures
    /// default to `Escapes` unless positively proven `Local` or
    /// `Forked`.
    fn classify_closure_escapes(&mut self, program: &Program) {
        for (item, span) in &program.items {
            self.classify_escapes_in_item(item, span, None);
        }
        // Use the same per-file span indices as body checking so actor
        // callback validation and host admission can locate each literal.
        // The root items above used index 0.
        let (module_order, span_indices) = match &program.module_graph {
            Some(mg) => (
                mg.topo_order
                    .iter()
                    .filter(|mod_id| **mod_id != mg.root)
                    .cloned()
                    .collect(),
                Some(std::sync::Arc::clone(&self.file_span_indices)),
            ),
            None => (Vec::new(), None),
        };
        for mod_id in &module_order {
            if let Some(module) = program
                .module_graph
                .as_ref()
                .and_then(|mg| mg.modules.get(mod_id))
            {
                let owner = module
                    .source_paths
                    .first()
                    .and_then(|path| self.defs.module_for_source(path));
                for (item_idx, (item, span)) in module.items.iter().enumerate() {
                    self.current_module_idx = span_indices
                        .as_ref()
                        .and_then(|indices| indices.item_index(mod_id, item_idx))
                        .unwrap_or_default();
                    self.classify_escapes_in_item(item, span, owner);
                }
            }
        }
        if program.module_graph.is_some() {
            self.current_module_idx = 0;
        }
        // The walk refines the answer for the bodies it reaches. A literal
        // anywhere else keeps the conservative one.
        for site in self.closure_capture_facts.keys() {
            self.closure_escape_facts
                .entry(site.clone())
                .or_insert(ClosureEscapeFact {
                    kind: ClosureEscapeKind::Escapes,
                    rule: ClosureEscapeRule::NoStaticBinding,
                });
        }
    }

    /// Run the semantic lint sweep over every function/method body in the
    /// program and collect findings into `out`.
    ///
    /// Read-only over checker state (`&self`): it scans each source file
    /// once, walks each item's bodies, builds a [`lints::LintCtx`] carrying the
    /// resolved-type facts, and tags each finding with the right per-file
    /// `module_idx` / `source_module`. The module walk mirrors
    /// `classify_closure_escapes` and the body-check loop in
    /// [`Checker::check_program`] (root items at index 0, then each non-root
    /// module in topo order at a 1-based index, with the same dotted module
    /// name `record_type` stamped onto its spans) so [`SpanKey`] lookups hit
    /// and diagnostics route to the correct source file. Severity routing
    /// (`Deny` → error, otherwise warning) is left to the caller.
    pub fn run_lints(&self, program: &Program, levels: &LintLevels, out: &mut Vec<TypeError>) {
        if let Some(source) = self.lint_sources.source_for(None) {
            self.lint_source(source, 0, None, levels, out);
        }
        for (item, _) in &program.items {
            self.lint_item(item, 0, None, levels, out);
        }
        let (module_order, span_indices) = match &program.module_graph {
            Some(mg) => (
                mg.topo_order
                    .iter()
                    .filter(|mod_id| **mod_id != mg.root)
                    .cloned()
                    .collect(),
                Some(std::sync::Arc::clone(&self.file_span_indices)),
            ),
            None => (Vec::new(), None),
        };
        for mod_id in &module_order {
            if let Some(module) = program
                .module_graph
                .as_ref()
                .and_then(|mg| mg.modules.get(mod_id))
            {
                // Builtin/standard-library modules (`std::`, `hew::`,
                // `ecosystem::`) ship with the compiler rather than the user's
                // project, so lint findings inside them are noise the user
                // cannot act on. Skip them; the index allocation is shared with
                // body checking, so skipping cannot shift a later module's
                // span tagging. Mirrors `is_builtin_module` in `hew-compile`.
                //
                // Real stdlib modules are at least 2 path segments deep
                // (e.g. ["std", "iter"]).  A single-segment module named
                // ["std"] is a user file (std.hew) and must still be linted.
                if mod_id.segments.len() >= 2
                    && matches!(
                        mod_id.segments.first().map(|segment| segment.as_str()),
                        Some("std" | "hew" | "ecosystem")
                    )
                {
                    continue;
                }
                let module_name = mod_id.dotted();
                let module_base = span_indices
                    .as_ref()
                    .and_then(|indices| indices.module_base(mod_id))
                    .unwrap_or_default();
                for (source_idx, source_path) in module.source_paths.iter().enumerate() {
                    let source_module = if source_idx == 0 {
                        module_name.clone()
                    } else {
                        source_path.display().to_string()
                    };
                    let module_idx = span_indices
                        .as_ref()
                        .and_then(|indices| indices.path_index(source_path))
                        .unwrap_or(module_base);
                    if let Some(source) = self.lint_sources.source_for(Some(&source_module)) {
                        self.lint_source(source, module_idx, Some(&source_module), levels, out);
                    }
                }
                for (item_idx, (item, _)) in module.items.iter().enumerate() {
                    let module_idx = span_indices
                        .as_ref()
                        .and_then(|indices| indices.item_index(mod_id, item_idx))
                        .unwrap_or(module_base);
                    let item_source = program
                        .module_graph
                        .as_ref()
                        .and_then(|mg| mg.item_source(mod_id, item_idx))
                        .or_else(|| module.source_paths.first());
                    let source_module = self
                        .item_file_routing_token(Some(&module_name), item_source)
                        .unwrap_or_else(|| module_name.clone());
                    self.lint_item(item, module_idx, Some(&source_module), levels, out);
                }
            }
        }
    }

    /// Lint a module's raw source text once, for findings that do not live in
    /// the AST body structure (such as comments).
    fn lint_source(
        &self,
        source: &str,
        module_idx: u32,
        source_module: Option<&str>,
        levels: &LintLevels,
        out: &mut Vec<TypeError>,
    ) {
        let ctx = lints::LintCtx {
            checker: self,
            subst: &self.subst,
            expr_types: &self.expr_types,
            module_idx,
            source_module,
            source: Some(source),
        };
        lints::lint_source(&ctx, levels, source, out);
    }

    /// Lint every body carried by a single top-level item (mirrors
    /// `classify_escapes_in_item`).
    fn lint_item(
        &self,
        item: &Item,
        module_idx: u32,
        source_module: Option<&str>,
        levels: &LintLevels,
        out: &mut Vec<TypeError>,
    ) {
        let ctx = lints::LintCtx {
            checker: self,
            subst: &self.subst,
            expr_types: &self.expr_types,
            module_idx,
            source_module,
            source: self.lint_sources.source_for(source_module),
        };
        match item {
            Item::Function(fn_decl) => lints::lint_block(&ctx, levels, &fn_decl.body, out),
            Item::Impl(impl_decl) => {
                for method in &impl_decl.methods {
                    lints::lint_block(&ctx, levels, &method.body, out);
                }
            }
            Item::Actor(actor) => {
                if let Some(init) = &actor.init {
                    lints::lint_block(&ctx, levels, &init.body, out);
                }
                for method in &actor.methods {
                    lints::lint_block(&ctx, levels, &method.body, out);
                }
                for rec in &actor.receive_fns {
                    lints::lint_block(&ctx, levels, &rec.body, out);
                    lints::lint_receive_fn(&ctx, levels, &rec.body, out);
                }
            }
            Item::Trait(trait_decl) => {
                for trait_item in &trait_decl.items {
                    if let TraitItem::Method(trait_method) = trait_item {
                        if let Some(body) = &trait_method.body {
                            lints::lint_block(&ctx, levels, body, out);
                        }
                    }
                }
            }
            _ => {}
        }
    }

    /// Emit a finding from a *main-pass* lint — one that runs inline during body
    /// checking rather than in the post-inference [`run_lints`] sweep — through
    /// the same level/suppression machinery the sweep uses.
    ///
    /// `module` is the module owning `span`; it locates the source text for
    /// `// hew:allow(...)` resolution and tags the diagnostic. An in-source
    /// directive is honoured first (it wins even over `Deny`), then the finding
    /// is routed by the configured [`LintLevel`]: `Allow` drops it, `Warn`
    /// pushes a warning, `Deny` pushes an error. This keeps migrated warnings
    /// (`clone_on_copy`, `dead_code`) configurable and suppressible without
    /// changing their default-`Warn` behaviour.
    fn emit_main_pass_lint(
        &mut self,
        id: LintId,
        span: &Span,
        module: Option<&str>,
        message: String,
        suggestion: String,
    ) {
        if self.lint_sources.suppressed(module, span.start, id) {
            return;
        }
        let severity = match self.lint_levels.level(id) {
            LintLevel::Allow => return,
            LintLevel::Warn => crate::error::Severity::Warning,
            LintLevel::Deny => crate::error::Severity::Error,
        };
        let fix = match id {
            LintId::CloneOnCopy => self
                .lint_sources
                .source_for(module)
                .and_then(|source| lints::edits::copy_clone(source, span)),
            _ => None,
        };
        let diag = TypeError {
            fixes: fix.into_iter().collect(),
            severity,
            kind: TypeErrorKind::Lint(id),
            span: span.clone(),
            message,
            notes: Vec::new(),
            suggestions: vec![suggestion],
            source_module: module.map(str::to_string),
        };
        if severity == crate::error::Severity::Error {
            self.errors.push(diag);
        } else {
            self.warnings.push(diag);
        }
    }

    fn classify_escapes_in_item(
        &mut self,
        item: &Item,
        span: &Span,
        owner: Option<crate::ModuleId>,
    ) {
        let deferred = |checker: &Self, span: &Span, kind| {
            owner
                .and_then(|owner| {
                    checker.defs.declaration(crate::DeclarationOccurrence::new(
                        Some(owner),
                        span,
                        kind,
                        0,
                    ))
                })
                .is_some_and(|id| {
                    matches!(
                        checker.defs.std_body(id),
                        Some(crate::def_table::StdBody::Deferred { .. })
                    )
                })
        };
        match item {
            Item::Function(fn_decl) => {
                if !deferred(self, span, crate::DeclarationKind::Function) {
                    self.classify_escapes_in_block(&fn_decl.body, false);
                }
            }
            Item::Impl(impl_decl) => {
                for method in &impl_decl.methods {
                    if !deferred(self, &method.fn_span, crate::DeclarationKind::ImplMethod) {
                        self.classify_escapes_in_block(&method.body, false);
                    }
                }
            }
            Item::Actor(actor) => {
                for field in &actor.fields {
                    if let Some((default, span)) = &field.default {
                        self.classify_escapes_in_expr(
                            default,
                            span,
                            false,
                            AnonContext::StoredInBinding,
                        );
                    }
                }
                for method in &actor.methods {
                    self.classify_escapes_in_block(&method.body, false);
                }
                for rec in &actor.receive_fns {
                    self.classify_escapes_in_block(&rec.body, false);
                }
                if let Some(init) = &actor.init {
                    self.classify_escapes_in_block(&init.body, false);
                }
            }
            Item::Trait(trait_decl) => {
                for trait_item in &trait_decl.items {
                    if let TraitItem::Method(trait_method) = trait_item {
                        if let Some(body) = &trait_method.body {
                            self.classify_escapes_in_block(body, false);
                        }
                    }
                }
            }
            _ => {}
        }
    }

    fn classify_escapes_in_block(&mut self, block: &Block, in_fork: bool) {
        // For every let-statement whose value is a closure literal
        // (lambda or lambda-actor), classify using the rest of the
        // block as the context.
        for (i, (stmt, _)) in block.stmts.iter().enumerate() {
            if let Stmt::Let {
                pattern,
                value: Some((value_expr, lambda_span)),
                ..
            } = stmt
            {
                if let Pattern::Identifier(binding_name) = &pattern.0 {
                    if matches!(
                        value_expr,
                        Expr::Lambda { .. } | Expr::SpawnLambdaActor { .. }
                    ) {
                        let fact = closure_inference::classify_closure_escape_in_block(
                            &block.stmts,
                            block.trailing_expr.as_deref(),
                            i,
                            binding_name.name.as_str(),
                            in_fork,
                        );
                        self.closure_escape_facts.insert(
                            SpanKey::in_module(lambda_span, self.current_module_idx),
                            fact,
                        );
                    }
                }
            }
        }
        // Visit consumers before their bindings, so a lazy adapter's sole
        // terminal use can bound the callback retained in its initializer.
        if let Some(tail) = &block.trailing_expr {
            self.classify_escapes_in_expr(&tail.0, &tail.1, in_fork, AnonContext::Tail);
        }
        for (stmt, span) in block.stmts.iter().rev() {
            self.classify_escapes_in_stmt(stmt, span, in_fork);
        }
    }

    #[allow(
        clippy::too_many_lines,
        reason = "Statement visitor traverses all stmt shapes; splitting \
                  by category would scatter related logic"
    )]
    fn classify_escapes_in_stmt(&mut self, stmt: &Stmt, span: &Span, in_fork: bool) {
        if matches!(
            stmt,
            Stmt::Loop { .. } | Stmt::While { .. } | Stmt::WhileLet { .. } | Stmt::For { .. }
        ) && self.has_pending_actor_callbacks()
        {
            self.actor_callbacks
                .loops
                .push(SpanKey::in_module(span, self.current_module_idx));
        }
        match stmt {
            Stmt::Let {
                pattern,
                value,
                else_block,
                ..
            } => {
                if let Some((e, span)) = value {
                    let ctx = self.stored_iterator_context(pattern);
                    self.classify_escapes_in_expr(e, span, in_fork, ctx);
                }
                if let Some(block) = else_block {
                    self.classify_escapes_in_block(block, in_fork);
                }
            }
            Stmt::Var { value, .. } => {
                if let Some((e, span)) = value {
                    // `let f = || ...` was handled at the block level.
                    // Other shapes (block expr, struct init, …) descend
                    // here. The expression-position context says "value
                    // flows into a binding" — anonymous lambdas bound
                    // to a name get `Escapes` since the binding stores
                    // the closure for later use.
                    self.classify_escapes_in_expr(e, span, in_fork, AnonContext::StoredInBinding);
                }
            }
            Stmt::Assign { target, value, .. } => {
                self.classify_escapes_in_expr(&target.0, &target.1, in_fork, AnonContext::Other);
                self.classify_escapes_in_expr(
                    &value.0,
                    &value.1,
                    in_fork,
                    AnonContext::StoredInBinding,
                );
            }
            Stmt::If {
                condition,
                then_block,
                else_block,
            } => {
                self.classify_escapes_in_expr(
                    &condition.0,
                    &condition.1,
                    in_fork,
                    AnonContext::Other,
                );
                self.classify_escapes_in_block(then_block, in_fork);
                if let Some(eb) = else_block {
                    if let Some(b) = &eb.block {
                        self.classify_escapes_in_block(b, in_fork);
                    }
                    if let Some(if_stmt) = &eb.if_stmt {
                        self.classify_escapes_in_stmt(&if_stmt.0, &if_stmt.1, in_fork);
                    }
                }
            }
            Stmt::IfLet {
                conditions,
                body,
                else_body,
            } => {
                for expr in condition_exprs(conditions) {
                    self.classify_escapes_in_expr(&expr.0, &expr.1, in_fork, AnonContext::Other);
                }
                self.classify_escapes_in_block(body, in_fork);
                if let Some(else_expr) = else_body {
                    self.classify_escapes_in_expr(
                        &else_expr.0,
                        &else_expr.1,
                        in_fork,
                        AnonContext::Other,
                    );
                }
            }
            Stmt::Match { scrutinee, arms } => {
                self.classify_escapes_in_expr(
                    &scrutinee.0,
                    &scrutinee.1,
                    in_fork,
                    AnonContext::Other,
                );
                for arm in arms {
                    if let Some((g, gs)) = &arm.guard {
                        self.classify_escapes_in_expr(g, gs, in_fork, AnonContext::Other);
                    }
                    self.classify_escapes_in_expr(
                        &arm.body.0,
                        &arm.body.1,
                        in_fork,
                        AnonContext::Other,
                    );
                }
            }
            Stmt::Loop { body, .. } => self.classify_escapes_in_block(body, in_fork),
            Stmt::For { iterable, body, .. } => {
                self.classify_escapes_in_expr(
                    &iterable.0,
                    &iterable.1,
                    in_fork,
                    AnonContext::ConsumedIterator(span.start, span.end),
                );
                self.classify_escapes_in_block(body, in_fork);
            }
            Stmt::While {
                condition, body, ..
            } => {
                self.classify_escapes_in_expr(
                    &condition.0,
                    &condition.1,
                    in_fork,
                    AnonContext::Other,
                );
                self.classify_escapes_in_block(body, in_fork);
            }
            Stmt::WhileLet {
                conditions, body, ..
            } => {
                for expr in condition_exprs(conditions) {
                    self.classify_escapes_in_expr(&expr.0, &expr.1, in_fork, AnonContext::Other);
                }
                self.classify_escapes_in_block(body, in_fork);
            }
            Stmt::Break { .. } | Stmt::Continue { .. } => {}
            Stmt::Return(opt) => {
                if let Some((e, s)) = opt {
                    self.classify_escapes_in_expr(e, s, in_fork, AnonContext::Returned);
                }
            }
            Stmt::Defer { body: boxed, .. } => {
                if self.has_pending_actor_callbacks() {
                    self.actor_callbacks
                        .deferred
                        .push(SpanKey::in_module(&boxed.1, self.current_module_idx));
                }
                self.classify_escapes_in_expr(&boxed.0, &boxed.1, in_fork, AnonContext::Other);
            }
            Stmt::Expression((e, s)) => {
                self.classify_escapes_in_expr(e, s, in_fork, AnonContext::Other);
            }
        }
    }

    /// The method call a checked `Trait.method(value, ...)` at `span` makes.
    fn as_method_call(&self, expr: &Expr, span: &Span) -> Option<Expr> {
        self.trait_qualified_calls
            .contains(&SpanKey::in_module(span, self.current_module_idx))
            .then(|| trait_qualified_method_call(expr))
            .flatten()
    }

    fn classify_escapes_in_expr(
        &mut self,
        expr: &Expr,
        expr_span: &hew_parser::ast::Span,
        in_fork: bool,
        ctx: AnonContext,
    ) {
        let method_call = self.as_method_call(expr, expr_span);
        let expr = method_call.as_ref().unwrap_or(expr);
        hew_parser::stack::ensure_sufficient_stack(|| {
            self.classify_escapes_in_expr_inner(expr, expr_span, in_fork, ctx);
        });
    }

    #[allow(
        clippy::too_many_lines,
        reason = "Expression visitor traverses the full Expr surface; \
                  arm-per-variant is the clearest form"
    )]
    fn classify_escapes_in_expr_inner(
        &mut self,
        expr: &Expr,
        expr_span: &hew_parser::ast::Span,
        in_fork: bool,
        ctx: AnonContext,
    ) {
        if matches!(expr, Expr::Ident(_)) {
            self.record_iterator_use(expr_span, ctx, in_fork);
        }
        self.record_callback_detached_regions(expr, expr_span);
        match expr {
            Expr::Lambda { body, .. } | Expr::SpawnLambdaActor { body, .. } => {
                // Anonymous closure literal — classify by parent ctx.
                // When the literal is constructed *inside* a `fork { ... }`
                // body the closure's identity is tied to the forked task's
                // lifetime; this dominates the tail/stored/other contexts
                // the block walker would otherwise apply.
                let fact = if in_fork {
                    ClosureEscapeFact {
                        kind: ClosureEscapeKind::Forked,
                        rule: ClosureEscapeRule::InsideForkBlock,
                    }
                } else {
                    match ctx {
                        AnonContext::BoundedByCall(start, end) => ClosureEscapeFact {
                            kind: ClosureEscapeKind::Local,
                            rule: ClosureEscapeRule::BoundedByCall { start, end },
                        },
                        AnonContext::InForkBody => ClosureEscapeFact {
                            kind: ClosureEscapeKind::Forked,
                            rule: ClosureEscapeRule::InsideForkBlock,
                        },
                        AnonContext::Returned => ClosureEscapeFact {
                            kind: ClosureEscapeKind::Escapes,
                            rule: ClosureEscapeRule::Returned,
                        },
                        AnonContext::Tail => ClosureEscapeFact {
                            kind: ClosureEscapeKind::Escapes,
                            rule: ClosureEscapeRule::EscapesViaBlockValue,
                        },
                        AnonContext::ConsumedIterator(..) | AnonContext::PassedToHigherOrder => {
                            ClosureEscapeFact {
                                kind: ClosureEscapeKind::Escapes,
                                rule: ClosureEscapeRule::PassedToHigherOrder,
                            }
                        }
                        AnonContext::Sent => ClosureEscapeFact {
                            kind: ClosureEscapeKind::Escapes,
                            rule: ClosureEscapeRule::Sent,
                        },
                        AnonContext::StoredInBinding => ClosureEscapeFact {
                            kind: ClosureEscapeKind::Escapes,
                            rule: ClosureEscapeRule::StoredOrSent,
                        },
                        AnonContext::Other => ClosureEscapeFact {
                            kind: ClosureEscapeKind::Escapes,
                            rule: ClosureEscapeRule::NoStaticBinding,
                        },
                    }
                };
                // Only insert if not already inserted by the let-bound
                // path (in which case the let-bound fact wins).
                self.closure_escape_facts
                    .entry(SpanKey::in_module(expr_span, self.current_module_idx))
                    .or_insert(fact);
                // Recurse into the body so nested closures inside this
                // lambda get classified too.
                self.classify_escapes_in_expr(
                    &body.0,
                    &body.1,
                    /* in_fork = */ false,
                    AnonContext::Other,
                );
            }
            Expr::ForkBlock { body } => {
                self.classify_escapes_in_block(body, /* in_fork = */ true);
            }
            Expr::ForkChild { expr, .. } => {
                self.classify_escapes_in_expr(
                    &expr.0,
                    &expr.1,
                    /* in_fork = */ true,
                    AnonContext::InForkBody,
                );
            }
            Expr::Scope { body } => {
                self.classify_escapes_in_block(body, /* in_fork = */ false);
            }
            Expr::With { bindings, body, .. } => {
                for binding in bindings {
                    self.classify_escapes_in_expr(
                        &binding.value.0,
                        &binding.value.1,
                        in_fork,
                        AnonContext::Other,
                    );
                }
                self.classify_escapes_in_block(body, in_fork);
            }
            Expr::ScopeDeadline { duration, body } => {
                self.classify_escapes_in_expr(
                    &duration.0,
                    &duration.1,
                    in_fork,
                    AnonContext::Other,
                );
                self.classify_escapes_in_block(body, in_fork);
            }
            Expr::Block(block) => self.classify_escapes_in_block(block, in_fork),
            Expr::If {
                condition,
                then_block,
                else_block,
            } => {
                self.classify_escapes_in_expr(
                    &condition.0,
                    &condition.1,
                    in_fork,
                    AnonContext::Other,
                );
                self.classify_escapes_in_expr(&then_block.0, &then_block.1, in_fork, ctx);
                if let Some(eb) = else_block {
                    self.classify_escapes_in_expr(&eb.0, &eb.1, in_fork, ctx);
                }
            }
            Expr::IfLet {
                conditions,
                body,
                else_body,
            } => {
                for expr in condition_exprs(conditions) {
                    self.classify_escapes_in_expr(&expr.0, &expr.1, in_fork, AnonContext::Other);
                }
                self.classify_escapes_in_block(body, in_fork);
                if let Some(else_expr) = else_body {
                    self.classify_escapes_in_expr(
                        &else_expr.0,
                        &else_expr.1,
                        in_fork,
                        AnonContext::Other,
                    );
                }
            }
            Expr::Match { scrutinee, arms } => {
                self.classify_escapes_in_expr(
                    &scrutinee.0,
                    &scrutinee.1,
                    in_fork,
                    AnonContext::Other,
                );
                for arm in arms {
                    if let Some((g, gs)) = &arm.guard {
                        self.classify_escapes_in_expr(g, gs, in_fork, AnonContext::Other);
                    }
                    self.classify_escapes_in_expr(&arm.body.0, &arm.body.1, in_fork, ctx);
                }
            }
            Expr::Call { function, args, .. }
            | Expr::MethodCall {
                receiver: function,
                args,
                ..
            } => {
                self.classify_call_argument_escapes(expr, expr_span, function, args, in_fork, ctx);
            }
            Expr::Spawn { target, args, .. } => {
                self.classify_escapes_in_expr(&target.0, &target.1, in_fork, AnonContext::Other);
                for (_, (e, s)) in args {
                    self.classify_escapes_in_expr(e, s, in_fork, AnonContext::Sent);
                }
            }
            Expr::StructInit { fields, base, .. } => {
                for (_, (e, s)) in fields {
                    self.classify_escapes_in_expr(e, s, in_fork, AnonContext::StoredInBinding);
                }
                if let Some(b) = base {
                    self.classify_escapes_in_expr(&b.0, &b.1, in_fork, AnonContext::Other);
                }
            }
            Expr::ContextVariant(context) => {
                if let Some(record) = &context.record {
                    for (_, (e, s)) in &record.fields {
                        self.classify_escapes_in_expr(e, s, in_fork, AnonContext::StoredInBinding);
                    }
                    if let Some(base) = &record.base {
                        self.classify_escapes_in_expr(
                            &base.0,
                            &base.1,
                            in_fork,
                            AnonContext::Other,
                        );
                    }
                }
            }
            Expr::GenericApplySuffix { target, .. } => {
                self.classify_escapes_in_expr(&target.0, &target.1, in_fork, ctx);
            }
            Expr::RecordInitSuffix {
                target,
                fields,
                base,
                ..
            } => {
                self.classify_escapes_in_expr(&target.0, &target.1, in_fork, AnonContext::Other);
                for (_, (e, s)) in fields {
                    self.classify_escapes_in_expr(e, s, in_fork, AnonContext::StoredInBinding);
                }
                if let Some(base) = base {
                    self.classify_escapes_in_expr(&base.0, &base.1, in_fork, AnonContext::Other);
                }
            }
            Expr::Tuple(items) => {
                for (e, s) in items {
                    self.classify_escapes_in_expr(e, s, in_fork, AnonContext::StoredInBinding);
                }
            }
            Expr::Array(elements) => {
                for element in elements {
                    let (operand, operand_span) = element.expr();
                    self.classify_escapes_in_expr(
                        operand,
                        operand_span,
                        in_fork,
                        AnonContext::StoredInBinding,
                    );
                }
            }
            Expr::ArrayRepeat { value, count } => {
                self.classify_escapes_in_expr(
                    &value.0,
                    &value.1,
                    in_fork,
                    AnonContext::StoredInBinding,
                );
                self.classify_escapes_in_expr(&count.0, &count.1, in_fork, AnonContext::Other);
            }
            Expr::MapLiteral { entries } => {
                for ((k, ks), (v, vs)) in entries {
                    self.classify_escapes_in_expr(k, ks, in_fork, AnonContext::StoredInBinding);
                    self.classify_escapes_in_expr(v, vs, in_fork, AnonContext::StoredInBinding);
                }
            }
            Expr::Binary { first, steps } => {
                for operand in Expr::binary_operands(first, steps) {
                    self.classify_escapes_in_expr(
                        &operand.0,
                        &operand.1,
                        in_fork,
                        AnonContext::Other,
                    );
                }
            }
            Expr::Coalesce { left, right }
            | Expr::OptionalChain {
                receiver: left,
                body: right,
            } => {
                self.classify_escapes_in_expr(&left.0, &left.1, in_fork, AnonContext::Other);
                self.classify_escapes_in_expr(&right.0, &right.1, in_fork, AnonContext::Other);
            }
            Expr::Handle {
                operand: left,
                body: right,
                ..
            } => {
                self.classify_escapes_in_expr(&left.0, &left.1, in_fork, AnonContext::Other);
                self.classify_escapes_in_expr(&right.0, &right.1, in_fork, AnonContext::Other);
            }
            Expr::Unary { operand, .. } | Expr::ReturnError(operand) | Expr::Clone(operand) => {
                self.classify_escapes_in_expr(&operand.0, &operand.1, in_fork, AnonContext::Other);
            }
            Expr::FieldAccess { object, .. } => {
                self.classify_escapes_in_expr(&object.0, &object.1, in_fork, AnonContext::Other);
            }
            Expr::Index { object, index } => {
                self.classify_escapes_in_expr(&object.0, &object.1, in_fork, AnonContext::Other);
                self.classify_escapes_in_expr(&index.0, &index.1, in_fork, AnonContext::Other);
            }
            Expr::Cast { expr, .. } => {
                self.classify_escapes_in_expr(&expr.0, &expr.1, in_fork, AnonContext::Other);
            }
            Expr::PostfixTry(inner) => {
                self.classify_escapes_in_expr(&inner.0, &inner.1, in_fork, ctx);
            }
            Expr::Range { start, end, .. } => {
                if let Some(s) = start {
                    self.classify_escapes_in_expr(&s.0, &s.1, in_fork, AnonContext::Other);
                }
                if let Some(e) = end {
                    self.classify_escapes_in_expr(&e.0, &e.1, in_fork, AnonContext::Other);
                }
            }
            Expr::Is { lhs, rhs } => {
                self.classify_escapes_in_expr(&lhs.0, &lhs.1, in_fork, AnonContext::Other);
                self.classify_escapes_in_expr(&rhs.0, &rhs.1, in_fork, AnonContext::Other);
            }
            Expr::Select { arms, timeout } => {
                for arm in arms {
                    self.classify_escapes_in_expr(
                        &arm.source.0,
                        &arm.source.1,
                        in_fork,
                        AnonContext::Other,
                    );
                    self.classify_escapes_in_expr(
                        &arm.body.0,
                        &arm.body.1,
                        in_fork,
                        AnonContext::Other,
                    );
                }
                if let Some(t) = timeout {
                    self.classify_escapes_in_expr(
                        &t.duration.0,
                        &t.duration.1,
                        in_fork,
                        AnonContext::Other,
                    );
                    self.classify_escapes_in_expr(
                        &t.body.0,
                        &t.body.1,
                        in_fork,
                        AnonContext::Other,
                    );
                }
            }
            Expr::UnsafeBlock(block) => self.classify_escapes_in_block(block, in_fork),
            // `yield <expr>` and `return <expr>` both carry the operand out of
            // the closure to a higher-order boundary; same escape context.
            Expr::Yield(opt) | Expr::Return(opt) => {
                if let Some(boxed) = opt {
                    self.classify_escapes_in_expr(
                        &boxed.0,
                        &boxed.1,
                        in_fork,
                        AnonContext::PassedToHigherOrder,
                    );
                }
            }
            Expr::Await(inner) => {
                self.classify_escapes_in_expr(&inner.0, &inner.1, in_fork, AnonContext::Other);
            }
            Expr::InterpolatedString(parts) => {
                for part in parts {
                    if let StringPart::Expr((e, s)) | StringPart::StructuralExpr((e, s)) = part {
                        self.classify_escapes_in_expr(e, s, in_fork, AnonContext::Other);
                    }
                }
            }
            Expr::MachineEmit { fields, .. } => {
                for (_, (e, s)) in fields {
                    self.classify_escapes_in_expr(e, s, in_fork, AnonContext::PassedToHigherOrder);
                }
            }
            Expr::GenBlock { body } => self.classify_escapes_in_block(body, in_fork),
            Expr::Literal(_)
            | Expr::Ident(_)
            | Expr::QualifiedAssoc(_)
            | Expr::ChainValue
            | Expr::RegexLiteral(_)
            | Expr::ByteStringLiteral(_)
            | Expr::MacroCall(_)
            | Expr::MacroInvocation { .. }
            | Expr::ByteArrayLiteral(_) => {}
        }
    }
}

/// Context label propagated to anonymous closure literals so they pick
/// up the right `ClosureEscapeFact` when no `let f = ...` binding
/// gives them a name.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum AnonContext {
    Sent,
    BoundedByCall(usize, usize),
    ConsumedIterator(usize, usize),
    /// Inside a `fork { ... }` body or `fork name = ...` child binding.
    InForkBody,
    /// In a `return expr` position.
    Returned,
    /// Tail expression of a block — escapes via block value.
    Tail,
    /// Argument to a call / method-call / spawn / yield / join.
    PassedToHigherOrder,
    /// RHS of a let/var/assign — stored in another binding.
    StoredInBinding,
    /// Anything else.
    Other,
}

/// Collect actor source occurrences through the checker's declaration table.
fn collect_program_actors<'a>(
    program: &'a Program,
    defs: &crate::DefTable,
) -> Vec<(crate::DefId, &'a ActorDecl)> {
    let mut actors = Vec::new();
    let mut collect = |items: &'a [(Item, Span)],
                       owner: &dyn Fn(usize) -> Option<crate::ModuleId>| {
        for (index, (item, span)) in items.iter().enumerate() {
            let Item::Actor(actor) = item else { continue };
            let file = owner(index);
            let occurrence = crate::DeclarationOccurrence::new_with_synthetic_ordinal(
                file,
                span,
                index,
                crate::DeclarationKind::Actor,
                0,
            );
            if let Some(id) = defs.declaration(occurrence) {
                actors.push((id, actor));
            }
        }
    };
    if let Some(graph) = &program.module_graph {
        let owner = |module: &hew_parser::module::ModulePath, index| {
            graph
                .item_source(module, index)
                .and_then(|source| defs.module_for_source(source))
                .or_else(|| defs.module_for_path(&module.dotted()))
                .or_else(|| defs.root_module())
        };
        collect(&program.items, &|i| owner(&graph.root, i));
        for (id, module) in &graph.modules {
            if *id != graph.root {
                collect(&module.items, &|i| owner(id, i));
            }
        }
    } else {
        collect(&program.items, &|_| defs.root_module());
        // Editor and embedding clients can supply resolved imports directly.
        // Use their declaration owners even without a filesystem module graph.
        let mut pending = vec![program.items.as_slice()];
        let mut seen = std::collections::HashSet::new();
        while let Some(items) = pending.pop() {
            for (item, _) in items {
                let Item::Import(import) = item else { continue };
                let Some(resolved) = import.resolved_items.as_deref() else {
                    continue;
                };
                let module = import
                    .resolved_source_paths
                    .first()
                    .and_then(|path| defs.module_for_source(path))
                    .or_else(|| defs.module_for_path(&import.path.to_string()));
                if seen.insert((module, std::ptr::from_ref(resolved))) {
                    collect(resolved, &|i| {
                        import
                            .resolved_item_source_paths
                            .get(i)
                            .and_then(|path| defs.module_for_source(path))
                            .or(module)
                    });
                    pending.push(resolved);
                }
            }
        }
    }
    actors
}

/// The handler specs of one actor's receive functions, or `None` when any
/// signature did not resolve.
fn actor_handler_specs(
    defs: &crate::DefTable,
    fn_sigs: crate::check::types::FnSigView<'_>,
    actor: crate::DefId,
    ad: &ActorDecl,
    wire_owner: &str,
    normalize: &impl Fn(&Ty) -> Ty,
) -> Option<Vec<crate::actor_protocol::ActorHandlerSpec>> {
    let mut specs: Vec<crate::actor_protocol::ActorHandlerSpec> =
        Vec::with_capacity(ad.receive_fns.len());
    let actor_identity = defs.path(actor);
    for rf in &ad.receive_fns {
        let declaration =
            defs.member_of_kind(actor, rf.name.name, crate::DeclarationKind::ActorReceive)?;
        let sig = fn_sigs.of(declaration)?;
        let param_tys = sig
            .params
            .iter()
            .map(|parameter| crate::ResolvedTy::from_ty(&normalize(&parameter.ty)))
            .collect::<Result<Vec<_>, _>>()
            .ok()?;
        let return_ty = crate::ResolvedTy::from_ty(&normalize(&sig.return_type)).ok()?;
        // Symbol mangling is owned by MIR/codegen; this stable
        // surface-derived string only makes the descriptor row
        // self-describing.
        let symbol = format!("{actor_identity}__{}", rf.name);
        specs.push(crate::actor_protocol::ActorHandlerSpec {
            declaration,
            wire_declaration: format!("{wire_owner}.{}", defs.name(declaration)),
            wire: ad.is_interface
                || rf
                    .attributes
                    .iter()
                    .any(|attribute| attribute.name == "wire"),
            name: rf.name.to_string(),
            param_tys,
            return_ty,
            symbol,
        });
    }
    Some(specs)
}

/// Build [`ActorProtocolDescriptor`]s for every actor in the program, using
/// each `receive fn`'s resolved type signature (param types + return type)
/// drawn from `fn_sigs` by handler declaration.
///
/// Unresolved signatures have already reported their error and publish no partial protocol.
fn build_actor_protocol_descriptors(
    program: &Program,
    defs: &crate::DefTable,
    fn_sigs: crate::check::types::FnSigView<'_>,
    normalize: impl Fn(&Ty) -> Ty,
) -> HashMap<String, crate::actor_protocol::ActorProtocolDescriptor> {
    use crate::actor_protocol::{CoalesceFallback, MailboxContract, OverflowContract};
    use hew_parser::ast::{MailboxDecl, OverflowFallback, OverflowPolicy};

    let mut descriptors: HashMap<String, crate::actor_protocol::ActorProtocolDescriptor> =
        HashMap::new();
    for (actor, ad) in collect_program_actors(program, defs) {
        let actor_identity = defs.path(actor).to_string();
        // A handler signature that failed to resolve already reported its
        // type error; a partial descriptor is never published.
        let wire_owner = if ad.is_interface {
            ad.wire_owner.clone()
        } else {
            let path = defs.dotted_declaration_path(actor);
            (path != ad.name.name.as_str()).then_some(path)
        };
        let public = wire_owner.as_deref().unwrap_or(ad.name.name.as_str());
        let Some(specs) = actor_handler_specs(defs, fn_sigs, actor, ad, public, &normalize) else {
            continue;
        };

        // The descriptor is a source declaration fact, so its identity is the
        // actor's full owner path. Surface aliases remain resolver bindings and
        // never become protocol identities.
        let mut descriptor = crate::actor_protocol::ActorProtocolDescriptor::from_handlers(
            actor_identity.clone(),
            &specs,
        );
        descriptor.is_interface = ad.is_interface;
        descriptor.wire_owner = wire_owner;
        descriptor.mailbox = match &ad.mailbox {
            None => descriptor.mailbox,
            Some(MailboxDecl::Unbounded) => MailboxContract::Unbounded,
            Some(MailboxDecl::Bounded { overflow, .. }) => {
                let overflow = match overflow {
                    None | Some(OverflowPolicy::Block) => OverflowContract::Block,
                    Some(OverflowPolicy::DropNew) => OverflowContract::DropNew,
                    Some(OverflowPolicy::DropOld) => OverflowContract::DropOld,
                    Some(OverflowPolicy::Fail) => OverflowContract::Fail,
                    Some(OverflowPolicy::Coalesce { fallback, .. }) => OverflowContract::Coalesce {
                        fallback: match fallback {
                            Some(OverflowFallback::DropOld) => CoalesceFallback::DropOld,
                            Some(OverflowFallback::Fail) => CoalesceFallback::Fail,
                            None | Some(OverflowFallback::DropNew) => CoalesceFallback::DropNew,
                        },
                    },
                };
                MailboxContract::Construction { overflow }
            }
        };
        descriptors.insert(actor_identity, descriptor);
    }
    descriptors
}

/// A machine's event and output payloads are checked through their generated
/// enums. Publish each copy's resolution and annotation type at the span the
/// payload was written at as well, so tooling reads the authored source.
impl Checker {
    /// Publish each authored machine state and event name at the identity of
    /// the generated variant normalization rewrote it into, and record which
    /// authored declaration that variant stands for.
    fn publish_authored_variants(
        &self,
        authored: &HashMap<Span, machine_normalize::AuthoredVariant>,
        resolutions: &mut HashMap<SpanKey, scope::Resolution>,
        declarations: &mut HashMap<crate::DefId, Span>,
    ) {
        for (variant, names) in authored {
            let Some(&(id, module)) = self.machine_variant_ids.get(variant) else {
                continue;
            };
            let Some(file) = self.span_file_of(module) else {
                continue;
            };
            declarations.insert(id, names.declaration.clone());
            let resolution = scope::Resolution::of_member(&self.defs, id);
            for span in &names.uses {
                resolutions.insert(SpanKey::in_module(span, file), resolution);
            }
            if let Some(owner) = self.defs.owner(id) {
                let machine = scope::Resolution::Nominal(crate::NominalId::of_declaration(owner));
                for span in &names.owner_uses {
                    resolutions.insert(SpanKey::in_module(span, file), machine);
                }
            }
        }
    }
}

fn publish_authored_payloads(
    authored: &HashMap<Span, Span>,
    resolutions: &mut HashMap<SpanKey, scope::Resolution>,
    annotations: &mut HashMap<SpanKey, ResolvedTy>,
) {
    let written = |key: &SpanKey| {
        authored
            .get(&(key.start..key.end))
            .map(|span| SpanKey::in_module(span, key.module_idx))
    };
    let copied: Vec<_> = resolutions
        .iter()
        .filter_map(|(key, resolution)| Some((written(key)?, *resolution)))
        .collect();
    resolutions.extend(copied);
    let copied: Vec<_> = annotations
        .iter()
        .filter_map(|(key, ty)| Some((written(key)?, ty.clone())))
        .collect();
    annotations.extend(copied);
}
