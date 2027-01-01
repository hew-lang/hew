//! Checker methods grouped by responsibility: generics eq.
//! Split from `expressions.rs`: checker methods, part 1 of 5.
#![allow(
    unused_imports,
    redundant_imports,
    clippy::wildcard_imports,
    reason = "chunk files share the parent module's import header"
)]
use super::super::branch_join::BranchArmExit;
use super::super::coerce::{cast_is_valid, common_integer_type, common_numeric_type};
#[allow(
    clippy::wildcard_imports,
    reason = "submodules mirror the legacy check namespace during the split"
)]
use super::super::*;
use super::*;
use crate::check::types::{
    DeferredIsCheck, Dispatch, GenericCallEdge, GenericCallee, GenericFnInstantiationSite,
    GenericRequirement, GenericRequirementKind, GenericRequirementMemo, GenericRequirementSite,
    PendingInstantiation,
};
use crate::env::{PlaceConflict, PlacePath};
use crate::BuiltinType;

/// A callable with the actual type of each of its binders.
type Instance = (crate::DefId, HashMap<crate::ParamHead, Ty>);
type GenericInstantiation = (crate::DefId, BTreeMap<crate::ParamHead, Ty>);
type GenericDemands = HashMap<Option<crate::DefId>, Vec<GenericRequirement>>;
type GenericEdges = HashMap<crate::DefId, Vec<GenericCallEdge>>;

/// The functions on a call chain whose instances grow past a specialization
/// bound, and the generic calls that chain was found in. The program is
/// refused for each chain.
#[derive(Debug, Clone, Default)]
pub(in crate::check) struct UnboundedInstantiations {
    pub(in crate::check) declarations: HashSet<crate::DefId>,
    edges: GenericEdges,
}

impl UnboundedInstantiations {
    pub(in crate::check) fn take_body_rows(&mut self) -> impl Fn(&mut Self) + use<> {
        take_body_rows!(self; declarations, edges)
    }
}

/// Why a trait call selects no body.
enum SelectionFailure {
    /// It selects by a type that a concrete application leaves abstract.
    Unsettled(Ty),
    /// Proving the impl needs more nested trait proofs than the compiler makes.
    ProofLimit,
}

/// The instances the program's calls reach, each with the calls it makes.
/// Applications share them, so each instance is worked out once.
struct InstanceGraph<'a> {
    edges: &'a GenericEdges,
    requirements: &'a GenericDemands,
    ids: HashMap<GenericInstantiation, usize>,
    nodes: Vec<InstanceNode>,
}

struct InstanceNode {
    instance: GenericInstantiation,
    /// The instances it calls, or the limit it meets.
    calls: Option<Result<Vec<usize>, String>>,
}

impl InstanceGraph<'_> {
    fn node(&mut self, (callee, substitution): Instance) -> usize {
        let instance = (callee, substitution.into_iter().collect());
        *self.ids.entry(instance).or_insert_with_key(|instance| {
            self.nodes.push(InstanceNode {
                instance: instance.clone(),
                calls: None,
            });
            self.nodes.len() - 1
        })
    }
}

impl PendingInstantiation {
    fn follow(&self, instance: Instance) -> Self {
        let (callee, substitution) = instance;
        let mut chain = self.chain.clone();
        chain.push(callee);
        Self {
            callee,
            substitution,
            report_span: self.report_span.clone(),
            report_module: self.report_module.clone(),
            inherited: self.inherited,
            chain,
        }
    }
}

impl Checker {
    fn generic_body_parameters(&self, declaration: crate::DefId) -> Vec<crate::ParamHead> {
        let mut parameters = self
            .fn_sigs
            .get(&declaration)
            .map_or_else(Vec::new, |sig| sig.type_params.clone());
        // A trait default is generic over the trait's parameters and `Self`,
        // which each impl binds.
        if let Some((owner, info)) = self
            .defs
            .owner(declaration)
            .and_then(|owner| Some((owner, self.trait_info(owner)?)))
        {
            parameters.push(crate::ParamHead::receiver(owner));
            parameters.extend(&info.type_params);
        }
        let actor = if self.defs.kind(declaration) == crate::DeclarationKind::Actor {
            Some(declaration)
        } else {
            self.defs
                .owner(declaration)
                .filter(|id| self.defs.kind(*id) == crate::DeclarationKind::Actor)
        };
        if let Some(actor) =
            actor.and_then(|id| self.type_defs.get(&crate::NominalId::of_declaration(id)))
        {
            for parameter in &actor.type_params {
                if !parameters.contains(parameter) {
                    parameters.push(*parameter);
                }
            }
        }
        parameters
    }

    pub(super) fn reject_unbounded_generic_ordering(
        &mut self,
        op: BinaryOp,
        left_resolved: &Ty,
        right_resolved: &Ty,
        left_span: &Span,
        right_span: &Span,
    ) {
        if !matches!(
            op,
            BinaryOp::Less | BinaryOp::LessEqual | BinaryOp::Greater | BinaryOp::GreaterEqual
        ) {
            return;
        }
        let Some(param) = Self::same_type_param(left_resolved, right_resolved) else {
            return;
        };
        if self.param_carries_trait(
            param.id,
            crate::DefTable::predicate(crate::Predicate::PartialOrd),
        ) {
            return;
        }
        let error = Self::unbounded_ordering_error(op, param, left_span.start..right_span.end);
        self.report_error(error.kind, &error.span, error.message);
    }

    fn unbounded_ordering_error(op: BinaryOp, param: crate::ParamHead, span: Span) -> TypeError {
        TypeError::new(
            TypeErrorKind::NotComparable,
            span,
            format!(
                "`{op}` requires type parameter `{}` to be bounded by `PartialOrd`",
                param.spelling
            ),
        )
    }

    pub(super) fn same_type_param(left: &Ty, right: &Ty) -> Option<crate::ParamHead> {
        let left = Self::bare_param(left)?;
        let right = Self::bare_param(right)?;
        (left == right).then_some(left)
    }

    /// Equality uses the selected Eq authority after declarations and inference
    /// settle. Ordinary numeric comparisons bypass this gate and retain IEEE
    /// float semantics; selecting aggregate Eq does not change ordering.
    pub(super) fn reject_record_comparison(
        &mut self,
        op: BinaryOp,
        left_resolved: &Ty,
        left_span: &Span,
        right_span: &Span,
        expr_span: &Span,
    ) {
        if matches!(op, BinaryOp::Equal | BinaryOp::NotEqual) {
            if self
                .select_user_comparison(left_resolved, crate::ValueCapability::Eq, expr_span)
                .is_ok_and(|selected| selected)
            {
                return;
            }
            self.record_eq_requirement(left_resolved, expr_span);
            return;
        }
        let capability = match op {
            BinaryOp::Less => crate::ValueCapability::Less,
            BinaryOp::LessEqual => crate::ValueCapability::LessEqual,
            BinaryOp::Greater => crate::ValueCapability::Greater,
            BinaryOp::GreaterEqual => crate::ValueCapability::GreaterEqual,
            _ => return,
        };
        match self.select_user_comparison(left_resolved, capability, expr_span) {
            Ok(true) => return,
            Ok(false) => {}
            Err(_) => {
                self.report_error(
                    TypeErrorKind::NotComparable,
                    expr_span,
                    format!(
                        "`{op}` has no applicable ordering implementation for `{}`",
                        left_resolved.user_facing(),
                    ),
                );
                return;
            }
        }
        let span = left_span.start..right_span.end;
        if left_resolved.has_inference_var() {
            self.record_generic_requirement(
                GenericRequirementKind::Ordering(op, self.active_param_bounds()),
                left_resolved,
                &span,
            );
            return;
        }
        // A bare type parameter is checked by `reject_unbounded_generic_ordering`.
        if matches!(left_resolved, Ty::Error | Ty::Never)
            || Self::bare_param(left_resolved).is_some()
        {
            return;
        }
        if let Some(error) = self.ordering_error(op, left_resolved, &span) {
            self.report_error_with_suggestions(
                error.kind,
                &error.span,
                error.message,
                error.suggestions,
            );
        }
    }

    /// The refusal of `op` between two values of type `ty`, when it has no
    /// ordering.
    fn ordering_error(&mut self, op: BinaryOp, ty: &Ty, span: &Span) -> Option<TypeError> {
        if self.type_has_marker(ty, MarkerTrait::PartialOrd)
            && self.component_without_ordering(ty).is_none()
        {
            return None;
        }
        let type_name = ty.user_facing().to_string();
        let user_declared = self.ty_type_def(ty).is_some_and(|definition| {
            matches!(
                definition.kind,
                TypeDefKind::Struct | TypeDefKind::Record | TypeDefKind::Enum
            )
        });
        if user_declared
            || matches!(ty, Ty::Tuple(_))
            || matches!(ty, Ty::Named { head, .. }
                if matches!(head.builtin(), Some(BuiltinType::Option | BuiltinType::Result)))
        {
            let error = TypeError::new(
                TypeErrorKind::NotComparable,
                span.clone(),
                format!(
                    "`{op}` requires `PartialOrd` for `{type_name}`; its components must \
                     support ordering or the type must provide `impl Ord` or `impl PartialOrd`"
                ),
            );
            return Some(match self.ordering_advice(ty) {
                Some(advice) => error.with_suggestion(advice),
                None => error,
            });
        }
        let error = TypeError::new(
            TypeErrorKind::NotComparable,
            span.clone(),
            format!("`{type_name}` has no ordering; `{op}` does not apply to it"),
        );
        let element_wise = matches!(ty, Ty::Array(..) | Ty::Bytes)
            || matches!(ty, Ty::Named { head, .. }
                if head.builtin().is_some_and(BuiltinType::is_collection));
        Some(if element_wise {
            error.with_suggestion("compare its elements one by one".to_string())
        } else {
            error
        })
    }

    fn select_user_comparison(
        &mut self,
        receiver: &Ty,
        capability: crate::ValueCapability,
        span: &Span,
    ) -> Result<bool, crate::value_class::ClassError> {
        if receiver.has_inference_var()
            || !matches!(
                receiver,
                Ty::Named {
                    head: crate::TypeHead::Nominal(_),
                    ..
                }
            )
        {
            return Ok(false);
        }
        let Some((method, arguments)) = self.value_method_candidate(receiver, capability)? else {
            return Ok(false);
        };
        let Some(signature) = self.fn_sigs.get(&method) else {
            return Ok(false);
        };
        if signature.type_params.len() != arguments.len() {
            return Ok(false);
        }
        let parameters = signature.type_params.clone();
        self.record_generic_application(
            GenericCallee::Function {
                declaration: method,
            },
            &parameters,
            &arguments,
            span,
        );
        let dispatch = if capability == crate::ValueCapability::Eq {
            UserComparisonDispatch::Eq { method }
        } else {
            UserComparisonDispatch::Ordering { method }
        };
        self.note_impl_import_use(method);
        self.record_user_comparison_dispatch(span, dispatch);
        Ok(true)
    }

    /// Record that the binary expression at `span` must dispatch to a user
    /// trait impl rather than the compiler's structural comparison. See
    /// [`UserComparisonDispatch`].
    pub(super) fn record_user_comparison_dispatch(
        &mut self,
        span: &Span,
        dispatch: UserComparisonDispatch,
    ) {
        self.user_comparison_dispatch
            .insert(SpanKey::in_module(span, self.current_module_idx), dispatch);
    }

    /// True when `ty` still names one of `params`.
    ///
    /// Implemented by substituting every parameter for a type that cannot occur
    /// in a checked program (`Ty::Never`) and comparing: this reuses the one
    /// substitution traversal instead of adding a second walk that could drift
    /// out of sync with it as `Ty` grows variants.
    pub(in crate::check) fn ty_mentions_type_params(ty: &Ty, params: &[crate::ParamHead]) -> bool {
        if params.is_empty() {
            return false;
        }
        let probe: HashMap<crate::ParamHead, Ty> = params
            .iter()
            .copied()
            .map(|param| (param, Ty::Never))
            .collect();
        ty.substitute_type_params_parallel(&probe) != *ty
    }

    /// Record an Eq demand in the existing instantiation obligation graph.
    /// Concrete demands are checked once declarations and inference settle;
    /// abstract demands are substituted at the graph's concrete call roots.
    pub(in crate::check) fn record_eq_requirement(&mut self, ty: &Ty, span: &Span) {
        self.record_generic_requirement(GenericRequirementKind::Eq, ty, span);
    }

    /// The body whose instantiations settle an obligation on settled `types`
    /// raised in `body`: a closure is instantiated with the body it is written
    /// in, unless its own parameters are involved.
    fn generic_obligation_body(&self, body: crate::DefId, types: &[&Ty]) -> crate::DefId {
        if !self.enclosing_bodies.contains_key(&body) {
            return body;
        }
        let schemas = &self.registry.associated_types;
        std::iter::successors(Some(body), |body| self.enclosing_bodies.get(body).copied())
            .find(|body| {
                let parameters = schemas.binders(&self.generic_body_parameters(*body));
                types
                    .iter()
                    .any(|ty| Self::ty_mentions_type_params(ty, &parameters))
            })
            .unwrap_or(body)
    }

    fn generic_obligation_owners(&self, types: &[&Ty]) -> Vec<crate::DefId> {
        // Nested closures can capture an actor parameter bound by its nominal
        // declaration. The spawn supplies its substitution for every handler.
        let actor = self
            .current_actor_type
            .as_ref()
            .and_then(|ty| self.ty_type_def(ty));
        let actor_parameters = actor.iter().flat_map(|definition| &definition.type_params);
        let mut owners = self
            .fn_sigs
            .values()
            .flat_map(|signature| &signature.type_params)
            .chain(actor_parameters)
            .filter(|parameter| {
                types
                    .iter()
                    .any(|ty| Self::ty_mentions_type_params(ty, &[**parameter]))
            })
            .filter_map(|parameter| parameter.id.declaration_owner())
            .collect::<Vec<_>>();
        owners.sort_unstable();
        owners.dedup();
        owners
    }

    pub(in crate::check) fn record_generic_requirement(
        &mut self,
        kind: GenericRequirementKind,
        ty: &Ty,
        span: &Span,
    ) {
        self.record_owned_generic_requirement(self.current_callable_declaration(), kind, ty, span);
    }

    /// Owe `Clone` for `ty` at each instantiation, when a type parameter decides
    /// whether it has one.
    pub(in crate::check) fn require_clone(&mut self, ty: &Ty, span: &Span) {
        let ty = self.subst.resolve(ty);
        if ty.has_inference_var() || ty.has_type_parameters() {
            self.record_generic_requirement(GenericRequirementKind::Clone, &ty, span);
        }
    }

    /// Owe a `.clone()` of a value of `ty` at each instantiation, when a type
    /// parameter decides whether it has one.
    pub(in crate::check) fn require_value_clone(&mut self, ty: &Ty, span: &Span) {
        self.require_element_copy("clone", CLONED_VALUE, ty, span);
    }

    /// Owe a copy of `ty` at each instantiation, when a type parameter decides
    /// whether `operation` can copy the `part` of its receiver.
    pub(in crate::check) fn require_element_copy(
        &mut self,
        operation: &str,
        part: &'static str,
        ty: &Ty,
        span: &Span,
    ) {
        let ty = self.subst.resolve(ty);
        if !ty.has_inference_var() && !ty.has_type_parameters() {
            return;
        }
        let bounded = self.promises_copy(&ty);
        self.record_generic_requirement(
            GenericRequirementKind::ElementCopy {
                operation: operation.to_string(),
                part,
                bounded,
            },
            &ty,
            span,
        );
    }

    pub(in crate::check) fn record_owned_generic_requirement(
        &mut self,
        mut owner: Option<crate::DefId>,
        kind: GenericRequirementKind,
        ty: &Ty,
        span: &Span,
    ) {
        if owner.is_some_and(|id| self.defs.kind(id) == crate::DeclarationKind::Closure) {
            let mut types = vec![ty];
            types.extend(kind.trait_types());
            let mentioned_owners = self.generic_obligation_owners(&types);
            if mentioned_owners.len() > 1 && kind == GenericRequirementKind::Eq {
                if let Ok(resolved) = ResolvedTy::from_ty(ty) {
                    let service = TypeFactService::new(
                        self.type_fact_context_with_selection(),
                        BTreeMap::new(),
                    );
                    if crate::check::declaration_walk_terminates(
                        &resolved,
                        service.context().types(),
                    ) {
                        if let Ok(Some(members)) = service.derived_eq_members(&resolved) {
                            for member in members {
                                self.record_owned_generic_requirement(
                                    owner,
                                    kind.clone(),
                                    &member.to_ty(),
                                    span,
                                );
                            }
                            return;
                        }
                    }
                }
            }
            if let [declaration] = mentioned_owners.as_slice() {
                if self.fn_sigs.contains_key(declaration)
                    || self.defs.kind(*declaration) == crate::DeclarationKind::Actor
                {
                    owner = Some(*declaration);
                }
            }
        }
        let params = owner.map_or_else(Vec::new, |id| self.generic_body_parameters(id));
        let clone = crate::DefTable::predicate(crate::Predicate::Clone);
        let clone_params = self
            .registry
            .associated_types
            .binders(&params)
            .into_iter()
            .filter(|parameter| {
                self.written_bounds_of(parameter.id)
                    .iter()
                    .any(|bound| self.bound_provides(bound.trait_id, clone))
            })
            .collect();
        // A span is file-relative: peer files of one directory module can
        // align, so the requirement names its file, not only its module.
        let source_module = self.current_diagnostic_source_module();
        let requirements = self.generic_requirements.entry(owner).or_default();
        if requirements.iter().any(|existing| {
            existing.kind == kind
                && existing.ty == *ty
                && existing.span == *span
                && existing.source_module == source_module
        }) {
            return;
        }
        requirements.push(GenericRequirement {
            kind,
            ty: ty.clone(),
            owner_type_params: params,
            clone_params,
            span: span.clone(),
            source_module,
        });
    }

    /// The single recording authority for a generic application.
    ///
    /// Calls record their application through the shared instantiated-signature
    /// checker; taking a declaration as a value records the same application
    /// when its signature is instantiated. Both consume the body's demands
    /// through this graph, including method and actor applications.
    ///
    /// Two independent sources pin the callee's parameters and BOTH are merged
    /// by binder identity: the signature instantiation (method-level parameters) and the
    /// receiver's type arguments (impl-level parameters, which
    /// `lookup_named_method_sig` has already substituted out of the signature).
    pub(in crate::check) fn record_generic_application(
        &mut self,
        callee: GenericCallee<'_>,
        sig_type_params: &[crate::ParamHead],
        sig_type_args: &[Ty],
        span: &Span,
    ) {
        let (declaration, owner_args) = match callee {
            GenericCallee::Function { declaration } => (Some(declaration), None),
            GenericCallee::Method {
                declaration,
                receiver,
                ..
            } => {
                let owner_args = match receiver {
                    super::super::types::MethodReceiver::TypeArguments(args) => Some(args),
                    super::super::types::MethodReceiver::ImplArguments(_) => None,
                };
                (declaration, owner_args)
            }
        };
        let Some((declaration, signature)) =
            declaration.and_then(|id| Some((id, self.fn_sigs.get(&id)?)))
        else {
            return;
        };
        let declared_params = signature.type_params.clone();
        if declared_params.is_empty() {
            self.record_inherited_default(declaration, span);
            return;
        }
        let bounds = signature.bounds.clone();
        let mut substitution: HashMap<crate::ParamHead, Ty> = HashMap::default();
        if sig_type_params.len() == sig_type_args.len() {
            for (param, arg) in sig_type_params.iter().zip(sig_type_args) {
                substitution.insert(*param, self.subst.resolve(arg));
            }
        }
        if let Some(owner_args) = owner_args {
            let owner_substitution = if let Some(method) = signature.impl_method.as_ref() {
                crate::method_resolution::impl_receiver_substitution(
                    &method.receiver_parameters,
                    &method.receiver_args,
                    owner_args,
                )
                .unwrap_or_default()
            } else {
                self.defs
                    .owner(declaration)
                    .map(crate::NominalId::of_declaration)
                    .and_then(|id| self.type_defs.get(&id))
                    .into_iter()
                    .flat_map(|owner| {
                        owner
                            .type_params
                            .iter()
                            .copied()
                            .zip(owner_args.iter().cloned())
                    })
                    .collect()
            };
            substitution.extend(
                owner_substitution
                    .into_iter()
                    .map(|(parameter, ty)| (parameter, self.subst.resolve(&ty))),
            );
        }

        // Publish the same complete binder substitution to call consumers.
        // Instantiated method signatures have already removed impl parameters.
        if let Some(arguments) = declared_params
            .iter()
            .map(|parameter| substitution.get(parameter).cloned())
            .collect::<Option<Vec<_>>>()
        {
            self.record_concrete_call_type_args(span, &arguments);
            if let ([actor], Some(Ok(crate::RuntimeCallFamily::Service(operation)))) = (
                arguments.as_slice(),
                self.extern_table.runtime_family(declaration),
            ) {
                self.require_service_interface(actor, operation, span);
            }
        }

        // Nothing pinned means nothing to discharge; a partially pinned
        // application still records, and the walk refuses to decide any
        // obligation whose substituted form is still abstract.
        if !declared_params
            .iter()
            .any(|param| substitution.contains_key(param))
        {
            return;
        }
        // Builtin signatures have no source body in this obligation graph.
        // Their bounds and call type arguments were handled above. One bounded
        // by `Display` renders its argument.
        if self.defs.is_builtin_callable(declaration) {
            let display = self.lang_trait(crate::LangItem::Display);
            for (parameter, ty) in &substitution {
                if bounds
                    .of(parameter.id)
                    .any(|bound| Some(bound.trait_id) == display)
                {
                    self.record_display_site(ty, span);
                }
            }
            return;
        }
        self.record_generic_instantiation_site(
            self.current_callable_declaration(),
            declaration,
            substitution,
            span,
        );
    }

    pub(in crate::check) fn record_generic_instantiation_site(
        &mut self,
        enclosing: Option<crate::DefId>,
        callee: crate::DefId,
        substitution: HashMap<crate::ParamHead, Ty>,
        span: &Span,
    ) {
        self.record_instantiation_site(enclosing, callee, Dispatch::Direct, substitution, span);
    }

    /// Record a call that reaches a trait method through `applied`, a bound on
    /// `receiver`. The implementation is known once the receiver is concrete,
    /// and it answers for what its own body demands.
    pub(in crate::check) fn record_trait_dispatch_site(
        &mut self,
        receiver: &Ty,
        applied: &TraitRef,
        slot: crate::DefId,
        method_args: &[Ty],
        span: &Span,
    ) {
        let Some(declaring) = self.defs.owner(slot) else {
            return;
        };
        let Some(applied) = self
            .applied_trait_closure(applied, Some(receiver))
            .into_iter()
            .find(|application| application.trait_id == declaring)
        else {
            return;
        };
        self.note_trait_import_use(Some(declaring), None);
        let mut substitution =
            HashMap::from_iter([(crate::ParamHead::receiver(declaring), receiver.clone())]);
        if let Some(info) = self.trait_info(declaring) {
            substitution.extend(info.type_params.iter().copied().zip(applied.args));
        }
        if let Some(signature) = self.fn_sigs.get(&slot) {
            substitution.extend(
                signature
                    .type_params
                    .iter()
                    .copied()
                    .zip(method_args.iter().cloned()),
            );
        }
        self.enforce_receiver_clauses(slot, &substitution, span);
        self.record_instantiation_site(
            self.current_callable_declaration(),
            slot,
            Dispatch::Trait,
            substitution,
            span,
        );
    }

    /// Record `declaration`, the body selected for a trait slot, at the
    /// arguments its impl was selected with.
    pub(in crate::check) fn record_selected_implementation(
        &mut self,
        declaration: crate::DefId,
        impl_arguments: impl IntoIterator<Item = Ty>,
        span: &Span,
    ) {
        self.note_impl_import_use(declaration);
        let Some(binders) = self.impl_method_binders.get(&declaration) else {
            return;
        };
        let substitution: HashMap<_, _> = binders
            .impl_params
            .iter()
            .copied()
            .zip(impl_arguments)
            .collect();
        if substitution.is_empty() {
            self.record_inherited_default(declaration, span);
            return;
        }
        self.record_generic_instantiation_site(
            self.current_callable_declaration(),
            declaration,
            substitution,
            span,
        );
    }

    /// The binders an impl supplies to the trait method `slot`: `Self` and the
    /// trait's own parameters.
    fn trait_binders(&self, slot: crate::DefId) -> Vec<crate::ParamHead> {
        let Some((owner, info)) = self
            .defs
            .owner(slot)
            .and_then(|owner| Some((owner, self.trait_info(owner)?)))
        else {
            return Vec::new();
        };
        let mut binders = vec![crate::ParamHead::receiver(owner)];
        binders.extend(&info.type_params);
        binders
    }

    /// The bounds the trait method `slot` puts on its trait's binders, as in
    /// `where Self: PartialOrd`.
    fn receiver_clauses(&self, slot: crate::DefId) -> ParamBounds {
        let mut bounds = ParamBounds::default();
        let Some(signature) = self
            .fn_sigs
            .get(&slot)
            .filter(|signature| !signature.bounds.is_empty())
        else {
            return bounds;
        };
        let supplied = self.trait_binders(slot);
        for parameter in self.registry.associated_types.binders(&supplied) {
            for bound in signature.bounds.of(parameter.id) {
                bounds.push(parameter.id, bound.clone());
            }
        }
        bounds
    }

    /// Record a use of `body` that no type parameter needs, when `body` is an
    /// inherited default. A call answers for what the default's body copies.
    fn record_inherited_default(&mut self, body: crate::DefId, span: &Span) {
        if self.defs.kind(body) == crate::DeclarationKind::DefaultImplMethod {
            self.record_generic_instantiation_site(
                self.current_callable_declaration(),
                body,
                HashMap::default(),
                span,
            );
        }
    }

    /// Prove the clauses `slot` puts on its trait's binders for a call that
    /// supplies them with `actuals`, under the bounds in scope there.
    fn enforce_receiver_clauses(
        &mut self,
        slot: crate::DefId,
        actuals: &HashMap<crate::ParamHead, Ty>,
        span: &Span,
    ) {
        let clauses = self.receiver_clauses(slot);
        if clauses.is_empty() {
            return;
        }
        let (parameters, arguments): (Vec<_>, Vec<_>) = self
            .trait_binders(slot)
            .into_iter()
            .filter_map(|parameter| Some((parameter, actuals.get(&parameter)?.clone())))
            .unzip();
        let clauses = self.instantiate_bounds(&parameters, &clauses, &arguments);
        let name = self.defs.callable_diagnostic_path(slot).into_owned();
        self.enforce_named_type_param_bounds(&parameters, &clauses, &arguments, span, Some(&name));
    }

    /// Whether a default can run for the types `pending` supplies. A type that
    /// does not meet its clauses inherits it but cannot call it, so its body
    /// asks nothing of that type.
    fn receiver_clauses_hold(&mut self, pending: &PendingInstantiation) -> bool {
        let clauses = self
            .receiver_clauses(pending.callee)
            .map_types(|ty| self.instantiate_schema_type(ty, &pending.substitution));
        if clauses.is_empty() {
            return true;
        }
        let supplied = self.trait_binders(pending.callee);
        self.registry
            .associated_types
            .binders(&supplied)
            .into_iter()
            .all(|binder| {
                let subject =
                    self.instantiate_schema_type(&Ty::param(binder), &pending.substitution);
                let subject = self.normalize_for_use(&subject);
                clauses
                    .of(binder.id)
                    .all(|bound| self.type_satisfies_bound(&subject, bound))
            })
    }

    /// Enforce bounds that an application in `module` reaches, and say whether
    /// they hold. The application can already have reported one of them.
    fn enforce_reached_bounds(
        &mut self,
        module: Option<&str>,
        enforce: impl FnOnce(&mut Self),
    ) -> bool {
        let errors = self.errors.len();
        let previous = std::mem::replace(&mut self.current_module, module.map(str::to_owned));
        enforce(self);
        self.current_module = previous;
        let reported = self.errors.split_off(errors);
        let satisfied = reported.is_empty();
        for error in reported {
            if !self.errors.contains(&error) {
                self.errors.push(error);
            }
        }
        satisfied
    }

    pub(in crate::check) fn record_instantiation_site(
        &mut self,
        enclosing: Option<crate::DefId>,
        callee: crate::DefId,
        dispatch: Dispatch,
        substitution: HashMap<crate::ParamHead, Ty>,
        span: &Span,
    ) {
        let enclosing =
            if enclosing.is_some_and(|id| self.defs.kind(id) == crate::DeclarationKind::Closure) {
                match self
                    .generic_obligation_owners(&substitution.values().collect::<Vec<_>>())
                    .as_slice()
                {
                    [owner]
                        if self.fn_sigs.contains_key(owner)
                            || self.defs.kind(*owner) == crate::DeclarationKind::Actor =>
                    {
                        Some(*owner)
                    }
                    _ => enclosing,
                }
            } else {
                enclosing
            };
        let enclosing_params =
            enclosing.map_or_else(Vec::new, |id| self.generic_body_parameters(id));
        self.generic_fn_instantiation_sites
            .push(GenericFnInstantiationSite {
                caller: enclosing,
                caller_type_params: enclosing_params,
                callee,
                dispatch,
                substitution,
                span: span.clone(),
                source_module: self.current_diagnostic_source_module(),
            });
    }

    /// Drop the application recorded for the call at `span`, which the program
    /// does not make.
    pub(in crate::check) fn forget_generic_instantiation(&mut self, span: &Span) {
        let module = self.current_diagnostic_source_module();
        self.generic_fn_instantiation_sites
            .retain(|site| site.span != *span || site.source_module != module);
    }

    /// Split the recorded applications into concrete roots and generic → generic
    /// edges.
    ///
    /// An application whose substitution still names the enclosing generic
    /// function's own parameters proves nothing on its own; it becomes an edge,
    /// reachable only once a concrete root pins those parameters.
    pub(super) fn partition_generic_instantiation_sites(
        &self,
        sites: Vec<GenericFnInstantiationSite>,
    ) -> (Vec<(Dispatch, PendingInstantiation)>, GenericEdges) {
        let mut roots = Vec::new();
        let mut edges = GenericEdges::default();
        for site in sites {
            let substitution: HashMap<crate::ParamHead, Ty> = site
                .substitution
                .iter()
                .map(|(param, ty)| {
                    (
                        *param,
                        self.subst.resolve(ty).materialize_literal_defaults(),
                    )
                })
                .collect();
            let caller = site.caller.map(|caller| {
                self.generic_obligation_body(caller, &substitution.values().collect::<Vec<_>>())
            });
            let caller_params = if caller == site.caller {
                site.caller_type_params
            } else {
                caller.map_or_else(Vec::new, |caller| self.generic_body_parameters(caller))
            };
            // The base of a nested projection is a binder of its own.
            let caller_params = self.registry.associated_types.binders(&caller_params);
            let still_abstract = substitution
                .values()
                .any(|ty| Self::ty_mentions_type_params(ty, &caller_params));
            // The default an impl for concrete types inherits runs only where
            // it is called, and that call answers for its body.
            let inheriting = caller.filter(|caller| {
                self.defs.kind(*caller) == crate::DeclarationKind::DefaultImplMethod
            });
            let rooted = !still_abstract;
            if let Some(owner) = caller {
                edges.entry(owner).or_default().push(GenericCallEdge {
                    callee: site.callee,
                    dispatch: site.dispatch,
                    substitution: substitution.clone(),
                    call: Some((site.span.start, site.span.end)),
                    counted: rooted && inheriting.is_none(),
                });
            }
            if !rooted {
                continue;
            }
            let root = PendingInstantiation {
                chain: vec![site.callee],
                callee: site.callee,
                substitution,
                report_span: site.span,
                report_module: site.source_module,
                inherited: inheriting.is_some(),
            };
            roots.push((site.dispatch, root));
        }
        // The frozen declarations already contributed callback edges.
        for (nominal, actor) in self.type_defs.local() {
            if actor.kind != TypeDefKind::Actor || actor.type_params.is_empty() {
                continue;
            }
            for (_, callback) in self
                .defs
                .declarations()
                .filter(|(_, callback)| self.defs.owner(*callback) == Some(nominal.declaration()))
            {
                edges
                    .entry(nominal.declaration())
                    .or_default()
                    .push(GenericCallEdge {
                        callee: callback,
                        dispatch: Dispatch::Direct,
                        substitution: actor
                            .type_params
                            .iter()
                            .map(|param| (*param, Ty::param(*param)))
                            .collect(),
                        call: None,
                        counted: false,
                    });
            }
        }
        (roots, edges)
    }

    /// The body `edge` runs, and its actuals, in a caller instantiated with
    /// `actuals`. `None` when a trait dispatch selects no impl, `Err` when a
    /// type it selects by is not settled.
    fn instantiate_call_edge(
        &self,
        edge: &GenericCallEdge,
        actuals: &HashMap<crate::ParamHead, Ty>,
    ) -> Result<Option<Instance>, SelectionFailure> {
        let substitution = edge
            .substitution
            .iter()
            .map(|(parameter, ty)| (*parameter, self.instantiate_schema_type(ty, actuals)))
            .collect();
        self.dispatched_instance(edge.dispatch, edge.callee, substitution)
    }

    fn dispatched_instance(
        &self,
        dispatch: Dispatch,
        callee: crate::DefId,
        substitution: HashMap<crate::ParamHead, Ty>,
    ) -> Result<Option<Instance>, SelectionFailure> {
        if dispatch == Dispatch::Direct {
            return Ok(Some((callee, substitution)));
        }
        let Some((declaring, info)) = self
            .defs
            .owner(callee)
            .and_then(|declaring| Some((declaring, self.trait_info(declaring)?)))
        else {
            return Ok(None);
        };
        let settled = |parameter: &crate::ParamHead| {
            let abstract_ty = Ty::param(*parameter);
            let ty = self.instantiate_schema_type(&abstract_ty, &substitution);
            let ty = self.project_assoc_types(&ty);
            ResolvedTy::from_ty(&ty).map_err(|_| SelectionFailure::Unsettled(ty))
        };
        let receiver = settled(&crate::ParamHead::receiver(declaring))?;
        let trait_args = info
            .type_params
            .iter()
            .map(settled)
            .collect::<Result<Vec<_>, _>>()?;
        self.selected_instance(declaring, callee, &receiver, &trait_args, &substitution)
    }

    fn selected_instance(
        &self,
        declaring: crate::DefId,
        callee: crate::DefId,
        receiver: &ResolvedTy,
        trait_args: &[ResolvedTy],
        substitution: &HashMap<crate::ParamHead, Ty>,
    ) -> Result<Option<Instance>, SelectionFailure> {
        let Some(mut selection) = self
            .trait_selection
            .as_ref()
            .and_then(|selection| selection.lock().ok())
        else {
            return Ok(None);
        };
        selection.trait_proof_limit_reached = false;
        let selected = selection.select_trait_method(declaring, callee, receiver, trait_args);
        if selected.is_none() && selection.trait_proof_limit_reached {
            return Err(SelectionFailure::ProofLimit);
        }
        drop(selection);
        let Some((selected, binders)) = selected.and_then(|selected| {
            let binders = self.impl_method_binders.get(&selected.declaration)?;
            Some((selected, binders))
        }) else {
            return Ok(None);
        };
        let method_args = self
            .fn_sigs
            .get(&callee)
            .into_iter()
            .flat_map(|signature| &signature.type_params)
            .filter_map(|parameter| substitution.get(parameter).cloned());
        let actuals = binders
            .impl_params
            .iter()
            .copied()
            .zip(selected.impl_arguments.iter().map(ResolvedTy::to_ty))
            .chain(binders.method_params.iter().copied().zip(method_args))
            .collect();
        Ok(Some((selected.declaration, actuals)))
    }

    /// Report a trait call that selects its impl by a type a concrete
    /// application leaves abstract. An earlier error, or an uninferred type
    /// that is refused where it was written, already explains one.
    fn report_unsettled_dispatch(
        &self,
        pending: &PendingInstantiation,
        failure: &SelectionFailure,
        new_errors: &mut Vec<TypeError>,
    ) {
        // An application that meets a limit is refused before this.
        let SelectionFailure::Unsettled(ty) = failure else {
            return;
        };
        if ty.contains_error()
            || ty.has_inference_var()
            || !self.errors.is_empty()
            || !new_errors.is_empty()
        {
            return;
        }
        let mut error = TypeError::new(
            TypeErrorKind::InferenceFailed,
            pending.report_span.clone(),
            format!(
                "cannot select the implementation `{}` calls: `{}` is not a settled type here",
                self.defs.callable_diagnostic_path(pending.callee),
                ty.user_facing()
            ),
        );
        error.source_module.clone_from(&pending.report_module);
        new_errors.push(error);
    }

    /// Build the diagnostic for one ineligible instantiation of a generic
    /// callee that requires Eq for `template`.
    pub(super) fn generic_structural_eq_instantiation_error(
        &self,
        template: &Ty,
        concrete: &Ty,
        pending: &PendingInstantiation,
    ) -> crate::error::TypeError {
        let inherited = self.instantiated_default(pending);
        let (callee, remedy) = if let Some((default, method)) = inherited {
            (
                default,
                format!(
                    "implement `Eq` for `{}`, or override `{method}` in the impl",
                    concrete.user_facing()
                ),
            )
        } else {
            let callee = if matches!(
                self.defs.kind(pending.callee),
                crate::DeclarationKind::Closure | crate::DeclarationKind::CallableType
            ) {
                "generic callable".to_string()
            } else {
                self.defs
                    .callable_diagnostic_path(pending.callee)
                    .into_owned()
            };
            let remedy = format!(
                "instantiate `{callee}` with a type that supports Eq, or provide an Eq implementation"
            );
            (format!("`{callee}`"), remedy)
        };
        let mut err = crate::error::TypeError::new(
            TypeErrorKind::NotComparable,
            pending.report_span.clone(),
            format!(
                "{callee} requires Eq for `{}`; this instantiation `{}` has no selected Eq implementation",
                template.user_facing(),
                concrete.user_facing(),
            ),
        )
        .with_suggestion(remedy);
        if let Some(module) = pending.report_module.clone() {
            err = err.with_source_module(module);
        }
        err
    }

    /// The trait default `pending` instantiates, named with its impl, and the
    /// method's own name.
    fn instantiated_default(&self, pending: &PendingInstantiation) -> Option<(String, Symbol)> {
        let method = pending.callee;
        let trait_id = self.defs.owner(method)?;
        let info = self.trait_info(trait_id)?;
        let receiver = pending
            .substitution
            .get(&crate::ParamHead::receiver(trait_id))?;
        let implemented = TraitRef {
            trait_id,
            args: info
                .type_params
                .iter()
                .filter_map(|parameter| pending.substitution.get(parameter).cloned())
                .collect(),
            assoc: Vec::new(),
        };
        let name = self.defs.name(method);
        Some((
            crate::type_facts::inherited_default_display(&self.defs, &implemented, name, receiver),
            name,
        ))
    }

    /// Fail-closed diagnostic for a generic instantiation that outruns the
    /// type-depth, type-node, projection-depth or instance-count
    /// specialization budget.
    pub(in crate::check) fn specialization_limit_error(
        &self,
        chain: &[crate::DefId],
        reason: &str,
        span: Span,
        source_module: Option<String>,
    ) -> crate::error::TypeError {
        let chain = chain
            .iter()
            .map(|id| self.defs.callable_diagnostic_path(*id))
            .collect::<Vec<_>>()
            .join(" → ");
        let mut err = crate::error::TypeError::new(
            TypeErrorKind::SpecializationLimit,
            span,
            format!("E_LIMIT_SPECIALIZATION: generic specialization {reason} ({chain})"),
        )
        .with_suggestion(
            "break the polymorphic recursion — give an intermediate function a concrete type \
             argument, or move the operation to a non-generic helper"
                .to_string(),
        );
        if let Some(module) = source_module {
            err = err.with_source_module(module);
        }
        err
    }

    pub(super) fn check_concrete_generic_requirements(
        &mut self,
        requirements: &HashMap<Option<crate::DefId>, Vec<GenericRequirement>>,
        service: &mut TypeFactService,
        resource_roots: &mut Vec<PendingInstantiation>,
    ) -> Vec<crate::error::TypeError> {
        let mut new_errors = Vec::new();
        let mut demands: Vec<_> = requirements.values().flatten().collect();
        demands.sort_by_key(|demand| (&demand.source_module, demand.span.start, demand.span.end));
        for requirement in demands {
            let concrete = self
                .normalize_for_use(&requirement.ty)
                .materialize_literal_defaults();
            if let Some(error) = self.settled_unbounded_ordering(requirement, &concrete) {
                new_errors.push(error);
                continue;
            }
            if concrete.contains_error()
                || concrete.has_inference_var()
                || concrete.contains_assoc_type()
                || Self::ty_mentions_type_params(&concrete, &requirement.owner_type_params)
                || requirement.kind.trait_types().into_iter().any(|ty| {
                    ty.has_inference_var()
                        || Self::ty_mentions_type_params(ty, &requirement.owner_type_params)
                })
            {
                continue;
            }
            // The operation can already refuse a receiver whose type settled
            // after the demand was recorded.
            let refused = matches!(
                requirement.kind,
                GenericRequirementKind::ElementCopy { .. } | GenericRequirementKind::Clone
            ) && self.errors.iter().any(|error| {
                error.span == requirement.span && error.source_module == requirement.source_module
            });
            if !refused {
                new_errors.extend(self.generic_requirement_error(
                    requirement,
                    &concrete,
                    service,
                    None,
                ));
            }
            resource_roots.extend(self.resource_close_pending(
                requirement,
                &concrete,
                service,
                None,
            ));
        }
        new_errors
    }

    fn missing_eq_error(concrete: &Ty, span: &Span, service: &mut TypeFactService) -> TypeError {
        let error = TypeError::new(
            TypeErrorKind::NotComparable,
            span.clone(),
            format!(
                "`{}` has no selected Eq implementation for equality comparison",
                concrete.user_facing()
            ),
        );
        match Self::component_without_eq(service, concrete) {
            Some(component) => {
                let how = "a fixed array has no `==`; compare its elements one by one";
                if component == *concrete {
                    error.with_suggestion(how.to_string())
                } else {
                    error.with_suggestion(format!(
                        "it holds a `{}`, and {how}",
                        component.user_facing()
                    ))
                }
            }
            None => error,
        }
    }

    /// The refusal of an ordering whose operand settled on a type parameter
    /// that carries no `PartialOrd` bound.
    fn settled_unbounded_ordering(
        &mut self,
        requirement: &GenericRequirement,
        settled: &Ty,
    ) -> Option<TypeError> {
        let GenericRequirementKind::Ordering(op, bounds) = &requirement.kind else {
            return None;
        };
        let param = Self::bare_param(settled)?;
        self.current_type_param_bounds.push(bounds.clone());
        let ordered = self.param_carries_trait(
            param.id,
            crate::DefTable::predicate(crate::Predicate::PartialOrd),
        );
        self.current_type_param_bounds.pop();
        (!ordered).then(|| {
            let mut error = Self::unbounded_ordering_error(*op, param, requirement.span.clone());
            error.source_module.clone_from(&requirement.source_module);
            error
        })
    }

    /// The refusal of an instance whose argument meets a bound but not the
    /// impl of the bound's supertrait its own type has.
    fn supertrait_instance_error(
        &mut self,
        requirement: &GenericRequirement,
        (declaring, supertrait): (crate::DefId, &TraitRef),
        concrete: &Ty,
        pending: Option<&PendingInstantiation>,
    ) -> Option<TypeError> {
        let span = pending.map_or(&requirement.span, |site| &site.report_span);
        let supertrait = match pending {
            Some(site) => self.instance_supertrait(requirement, supertrait, &site.substitution)?,
            None => supertrait.clone(),
        };
        let error = self.supertrait_unmet_error(declaring, &supertrait, concrete, span)?;
        Some(match pending {
            Some(_) => error.with_note_source(
                requirement.span.clone(),
                format!(
                    "in this instantiation this argument is a `{}`",
                    concrete.user_facing()
                ),
                requirement.source_module.clone(),
            ),
            None => error,
        })
    }

    fn generic_requirement_error(
        &mut self,
        requirement: &GenericRequirement,
        concrete: &Ty,
        service: &mut TypeFactService,
        pending: Option<&PendingInstantiation>,
    ) -> Option<TypeError> {
        let span = pending.map_or(&requirement.span, |site| &site.report_span);
        let module = pending.map_or(&requirement.source_module, |site| &site.report_module);
        let mut error = match &requirement.kind {
            GenericRequirementKind::MachinePayload(field) => {
                return self.machine_payload_error(
                    field,
                    &ResolvedTy::from_ty(concrete).ok()?,
                    pending.map(|call| (&call.report_span, call.report_module.as_deref())),
                );
            }
            GenericRequirementKind::Eq if !Self::selected_eq_available(service, concrete) => {
                if let Some(pending) = pending {
                    return Some(self.generic_structural_eq_instantiation_error(
                        &requirement.ty,
                        concrete,
                        pending,
                    ));
                }
                Self::missing_eq_error(concrete, span, service)
            }
            GenericRequirementKind::Ordering(op, _) => self.ordering_error(*op, concrete, span)?,
            GenericRequirementKind::CaptureSnapshot { root, method }
                if !self.capture_is_cloneable(concrete) =>
            {
                if let Some((method, owner)) =
                    method.and_then(|method| Some((method, self.actor_method_owner(method)?)))
                {
                    self.actor_method_refusal_error(
                        method,
                        owner,
                        span,
                        crate::error::ActorMethodRefusal::SnapshotUnavailable {
                            field: root.clone(),
                        },
                    )
                } else {
                    TypeError::new(TypeErrorKind::ClosureExplicitMoveRequired { name: root.clone(), ty: concrete.user_facing().to_string() }, span.clone(),
                    format!("capture `{root}` has no independent snapshot operation; use `move` to transfer it into the closure"))
                }
            }
            GenericRequirementKind::CaptureCopy { name, bounded }
                if self.place_read_transfers_ownership(concrete)
                    && !(*bounded && self.clone_refused_at_call(requirement, pending)) =>
            {
                self.capture_copy_error(requirement, name, concrete, pending, *bounded)
            }
            GenericRequirementKind::ElementCopy {
                operation,
                part,
                bounded,
            } if self.element_copy_missing(concrete, part)
                && !(*bounded && self.clone_refused_at_call(requirement, pending)) =>
            {
                self.element_copy_error(requirement, operation, part, concrete, pending, *bounded)
            }
            GenericRequirementKind::Clone
                if !self.instance_is_clone(concrete)
                    && !self.clone_refused_at_call(requirement, pending) =>
            {
                self.instance_clone_error(requirement, concrete, pending)
            }
            GenericRequirementKind::Service(operation) => {
                self.check_service_contract(concrete, *operation, span, service)?
            }
            GenericRequirementKind::StructuralRender => {
                self.instance_render_error(requirement, concrete, span, pending)?
            }
            GenericRequirementKind::Supertrait {
                declaring,
                supertrait,
            } => self.supertrait_instance_error(
                requirement,
                (*declaring, supertrait),
                concrete,
                pending,
            )?,
            GenericRequirementKind::ActorOperand(operand) => {
                let error = self.actor_operand_error(concrete, *operand, span.clone())?;
                match pending {
                    Some(_) => error.with_note_source(
                        requirement.span.clone(),
                        format!(
                            "this call passes `{}` to `{}` here",
                            concrete.user_facing(),
                            operand.callee
                        ),
                        requirement.source_module.clone(),
                    ),
                    None => error,
                }
            }
            GenericRequirementKind::Eq
            | GenericRequirementKind::Clone
            | GenericRequirementKind::CaptureSnapshot { .. }
            | GenericRequirementKind::CaptureCopy { .. }
            | GenericRequirementKind::ElementCopy { .. }
            | GenericRequirementKind::ResourceClose => return None,
        };
        error.source_module.clone_from(module);
        Some(error)
    }

    /// The refusal of an instance that renders `concrete` with `:?` where a
    /// part of it has no structural rendering.
    fn instance_render_error(
        &mut self,
        requirement: &GenericRequirement,
        concrete: &Ty,
        span: &Span,
        pending: Option<&PendingInstantiation>,
    ) -> Option<TypeError> {
        let error = self.structural_render_error(concrete, span)?;
        Some(match pending {
            Some(_) => error.with_note_source(
                requirement.span.clone(),
                format!(
                    "this instantiation renders a `{}` here",
                    concrete.user_facing()
                ),
                requirement.source_module.clone(),
            ),
            None => error,
        })
    }

    /// The refusal for an instance whose closure can run again but would leave
    /// nothing in its capture `name` for the next call.
    fn capture_copy_error(
        &self,
        requirement: &GenericRequirement,
        name: &str,
        concrete: &Ty,
        pending: Option<&PendingInstantiation>,
        bounded: bool,
    ) -> TypeError {
        let read = Self::capture_read_help(name);
        let concrete = concrete.user_facing();
        let once =
            format!("declare the closure's type `fn[once]`, so it takes `{name}` at most once");
        let Some(pending) = pending else {
            return TypeError::new(
                TypeErrorKind::BoundsNotSatisfied,
                requirement.span.clone(),
                format!(
                    "the closure takes its capture `{name}`, but `{concrete}` has no copy to \
                     leave behind for its next call"
                ),
            )
            .with_suggestion(once)
            .with_suggestion(read);
        };
        let callee = self.instantiated_body(pending);
        let mut error = TypeError::new(
            TypeErrorKind::BoundsNotSatisfied,
            pending.report_span.clone(),
            format!(
                "in this instantiation `{concrete}` has no copy, so the closure in {callee} \
                 cannot take its capture `{name}` each time it runs"
            ),
        )
        .with_note_source(
            requirement.span.clone(),
            format!("the closure takes `{name}` here"),
            requirement.source_module.clone(),
        );
        if let Some(bound) = self.clone_bound_help(requirement, pending, bounded) {
            error = error.with_suggestion(bound);
        }
        error.with_suggestion(once).with_suggestion(read)
    }

    /// The generic body an instantiation reaches. A requirement sits in the
    /// last body of the chain, which the call reaches through any generic
    /// callers before it.
    fn instantiated_body(&self, pending: &PendingInstantiation) -> String {
        if self.defs.kind(pending.callee) == crate::DeclarationKind::Closure {
            "this generic closure".to_string()
        } else {
            format!("`{}`", self.defs.callable_diagnostic_path(pending.callee))
        }
    }

    /// The `Clone` bounds that would refuse an instance with no copy at its
    /// declaration. An inferred closure parameter has no declaration to bound.
    fn clone_bound_help(
        &self,
        requirement: &GenericRequirement,
        pending: &PendingInstantiation,
        bounded: bool,
    ) -> Option<String> {
        if bounded || self.defs.kind(pending.callee) == crate::DeclarationKind::Closure {
            return None;
        }
        let bounds = requirement
            .owner_type_params
            .iter()
            .filter(|parameter| {
                !requirement.clone_params.contains(parameter)
                    && Self::ty_mentions_type_params(&requirement.ty, &[**parameter])
            })
            .map(|parameter| format!("`{}: Clone`", parameter.spelling))
            .collect::<Vec<_>>()
            .join(" and ");
        (!bounds.is_empty()).then(|| format!("bound {bounds} to accept only types with a copy"))
    }

    /// Whether an operation that copies the `part` of its receiver has nothing
    /// to copy a `concrete` with. A `.clone()` of the value itself can call a
    /// written `Clone`; a collection copies its elements structurally.
    fn element_copy_missing(&mut self, concrete: &Ty, part: &str) -> bool {
        self.parameter_clone_kind(concrete) == Some(crate::type_facts::CloneKind::None)
            && !(part == CLONED_VALUE
                && ResolvedTy::from_ty(concrete)
                    .is_ok_and(|concrete| self.select_clone_method(&concrete).is_some()))
    }

    fn instance_is_clone(&mut self, concrete: &Ty) -> bool {
        self.type_satisfies_trait(
            concrete,
            crate::DefTable::predicate(crate::Predicate::Clone),
        )
    }

    /// Whether the call that makes this instance breaks a written `Clone`
    /// bound, which is reported for the bound.
    fn clone_refused_at_call(
        &mut self,
        requirement: &GenericRequirement,
        pending: Option<&PendingInstantiation>,
    ) -> bool {
        pending.is_some_and(|pending| {
            requirement.clone_params.iter().any(|parameter| {
                let supplied =
                    self.instantiate_schema_type(&Ty::param(*parameter), &pending.substitution);
                let supplied = self.project_assoc_types(&supplied);
                !supplied.has_type_parameters() && !self.instance_is_clone(&supplied)
            })
        })
    }

    /// The refusal for an instance that needs `Clone` for a type without it.
    fn instance_clone_error(
        &self,
        requirement: &GenericRequirement,
        concrete: &Ty,
        pending: Option<&PendingInstantiation>,
    ) -> TypeError {
        let shown = concrete.user_facing();
        let Some(pending) = pending else {
            return TypeError::new(
                TypeErrorKind::BoundsNotSatisfied,
                requirement.span.clone(),
                format!("type `{shown}` does not implement trait `Clone`"),
            );
        };
        TypeError::new(
            TypeErrorKind::BoundsNotSatisfied,
            pending.report_span.clone(),
            format!(
                "in this instantiation `{shown}` does not implement `Clone`, which {} needs",
                self.instantiated_body(pending)
            ),
        )
        .with_note_source(
            requirement.span.clone(),
            format!("`{}` must be `Clone` here", requirement.ty.user_facing()),
            requirement.source_module.clone(),
        )
    }

    /// The refusal for an instance whose elements a collection operation
    /// cannot copy.
    fn element_copy_error(
        &self,
        requirement: &GenericRequirement,
        operation: &str,
        part: &str,
        concrete: &Ty,
        pending: Option<&PendingInstantiation>,
        bounded: bool,
    ) -> TypeError {
        let concrete = concrete.user_facing();
        let Some(pending) = pending else {
            return TypeError::new(
                TypeErrorKind::BoundsNotSatisfied,
                requirement.span.clone(),
                format!("`{operation}` copies the {part}, but `{concrete}` has no copy"),
            );
        };
        let callee = self.instantiated_body(pending);
        let error = TypeError::new(
            TypeErrorKind::BoundsNotSatisfied,
            pending.report_span.clone(),
            format!(
                "in this instantiation `{concrete}` has no copy, so `{operation}` in {callee} \
                 cannot copy the {part}"
            ),
        )
        .with_note_source(
            requirement.span.clone(),
            format!("`{operation}` copies the {part} here"),
            requirement.source_module.clone(),
        );
        match self.clone_bound_help(requirement, pending, bounded) {
            Some(bound) => error.with_suggestion(bound),
            None => error,
        }
    }

    /// The fixed array that leaves `ty` without `==`, found through the
    /// components structural equality compares.
    fn component_without_eq(service: &mut TypeFactService, ty: &Ty) -> Option<Ty> {
        let root = ResolvedTy::from_ty(ty).ok()?;
        // A polymorphically recursive type (`Nest(Vec<Grow<Vec<T>>>)`) has
        // no finite set of components to search.
        if !crate::check::declaration_walk_terminates(&root, service.context().types())
            || matches!(
                service.classify(&root),
                Err(crate::ClassError::RecursiveInstantiation { .. })
            )
        {
            return None;
        }
        let mut pending = vec![root];
        let mut seen = Vec::new();
        while let Some(current) = pending.pop() {
            if matches!(current, ResolvedTy::Array(..)) {
                return Some(current.to_ty());
            }
            if seen.contains(&current) {
                continue;
            }
            if let Ok(Some(members)) = service.derived_eq_members(&current) {
                pending.extend(members.into_iter().rev());
            }
            seen.push(current);
        }
        None
    }

    fn resource_close_pending(
        &mut self,
        requirement: &GenericRequirement,
        concrete: &Ty,
        service: &TypeFactService,
        pending: Option<&PendingInstantiation>,
    ) -> Vec<PendingInstantiation> {
        if requirement.kind != GenericRequirementKind::ResourceClose {
            return Vec::new();
        }
        let span = pending.map_or(&requirement.span, |site| &site.report_span);
        let module = pending.map_or(&requirement.source_module, |site| &site.report_module);
        let mut instances = Vec::new();
        for (method, receiver, arguments) in self.resource_close_instances(concrete, service) {
            if receiver.has_type_parameters() {
                continue;
            }
            let Some(signature) = self.fn_sigs.get(&method).cloned() else {
                continue;
            };
            // The bound can be required by both the resource declaration and
            // its implicit close.
            if !self.enforce_reached_bounds(module.as_deref(), |checker| {
                checker.enforce_signature_bounds(&signature, &arguments, span);
            }) {
                continue;
            }
            let Ok(receiver) = ResolvedTy::from_ty(&receiver) else {
                continue;
            };
            if let Some(binders) = self.impl_method_binders.get_mut(&method) {
                binders.checked_receivers.insert(receiver);
            }
            if signature.type_params.is_empty() {
                continue;
            }
            let callee = method;
            let mut chain = pending.map_or_else(Vec::new, |site| site.chain.clone());
            chain.push(callee);
            instances.push(PendingInstantiation {
                callee,
                substitution: signature.type_params.into_iter().zip(arguments).collect(),
                report_span: span.clone(),
                report_module: module.clone(),
                inherited: false,
                chain,
            });
        }
        instances
    }

    fn instantiate_generic_requirement(
        &self,
        requirement: &GenericRequirement,
        substitution: &HashMap<crate::ParamHead, Ty>,
    ) -> Option<Ty> {
        // Substitution can resolve an associated projection. A surviving
        // projection, inference variable or unpinned parameter is undecidable.
        let concrete =
            self.project_assoc_types(&self.instantiate_schema_type(&requirement.ty, substitution));
        (!concrete.contains_error()
            && !concrete.has_inference_var()
            && !concrete.contains_assoc_type()
            && !Self::ty_mentions_type_params(&concrete, &requirement.owner_type_params))
        .then_some(concrete)
    }

    /// The supertrait a requirement names, at the types of one instance. Its
    /// arguments can name the requiring body's parameters, as `Conv<T>` does
    /// under `fn f<T, U: Sub<T>>`; one still open is undecidable.
    fn instance_supertrait(
        &self,
        requirement: &GenericRequirement,
        supertrait: &TraitRef,
        substitution: &HashMap<crate::ParamHead, Ty>,
    ) -> Option<TraitRef> {
        let instantiate = |ty: &Ty| {
            let concrete =
                self.project_assoc_types(&self.instantiate_schema_type(ty, substitution));
            (!concrete.contains_error()
                && !concrete.has_inference_var()
                && !concrete.contains_assoc_type()
                && !Self::ty_mentions_type_params(&concrete, &requirement.owner_type_params))
            .then_some(concrete)
        };
        Some(TraitRef {
            trait_id: supertrait.trait_id,
            args: supertrait
                .args
                .iter()
                .map(instantiate)
                .collect::<Option<_>>()?,
            assoc: supertrait
                .assoc
                .iter()
                .map(|(name, ty)| Some((*name, instantiate(ty)?)))
                .collect::<Option<_>>()?,
        })
    }

    /// Prove a concrete application has a demand before walking its calls.
    /// Potential close/transfer demands can be trivial after substitution, even
    /// along a long generic call chain. A cycle back to the same instance is
    /// conservatively relevant: the discharge walk decides it.
    fn generic_instantiation_is_relevant(
        &mut self,
        root: &GenericInstantiation,
        requirements: &GenericDemands,
        edges: &GenericEdges,
        relevant: &mut HashMap<GenericInstantiation, bool>,
        service: &TypeFactService,
    ) -> bool {
        enum Visit {
            Enter(GenericInstantiation),
            Leave(GenericInstantiation),
        }
        let mut work = vec![Visit::Enter(root.clone())];
        // The path from the root to the instance being visited.
        let mut active = HashSet::default();
        while let Some(visit) = work.pop() {
            let instance = match visit {
                Visit::Enter(instance) => instance,
                Visit::Leave(instance) => {
                    active.remove(&instance);
                    relevant.insert(instance, false);
                    continue;
                }
            };
            let children = match relevant.get(&instance) {
                Some(false) => continue,
                Some(true) => None,
                None if active.contains(&instance) => None,
                None => self.demand_free_calls(&instance, requirements, edges, service),
            };
            let Some(children) = children else {
                relevant.extend(active.into_iter().map(|instance| (instance, true)));
                relevant.insert(instance, true);
                return true;
            };
            active.insert(instance.clone());
            work.push(Visit::Leave(instance));
            work.extend(children.into_iter().rev().map(Visit::Enter));
        }
        false
    }

    /// The calls `instance` makes, or `None` when its own body has a demand or
    /// a call whose target is not settled.
    fn demand_free_calls(
        &mut self,
        instance: &GenericInstantiation,
        requirements: &GenericDemands,
        edges: &GenericEdges,
        service: &TypeFactService,
    ) -> Option<Vec<GenericInstantiation>> {
        let (declaration, substitution) = instance;
        let substitution = substitution
            .iter()
            .map(|(parameter, ty)| (*parameter, ty.clone()))
            .collect();
        let demanded = requirements
            .get(&Some(*declaration))
            .into_iter()
            .flatten()
            .any(|requirement| self.requirement_is_demanded(requirement, &substitution, service));
        if demanded {
            return None;
        }
        edges
            .get(declaration)
            .into_iter()
            .flatten()
            .filter_map(|edge| self.instantiate_call_edge(edge, &substitution).transpose())
            .map(|call| {
                call.map(|(callee, actuals)| (callee, actuals.into_iter().collect()))
                    .ok()
            })
            .collect()
    }

    fn requirement_is_demanded(
        &mut self,
        requirement: &GenericRequirement,
        substitution: &HashMap<crate::ParamHead, Ty>,
        service: &TypeFactService,
    ) -> bool {
        let Some(concrete) = self.instantiate_generic_requirement(requirement, substitution) else {
            return false;
        };
        match requirement.kind {
            GenericRequirementKind::Eq
            | GenericRequirementKind::Ordering(..)
            | GenericRequirementKind::MachinePayload(_)
            | GenericRequirementKind::Service(_) => true,
            GenericRequirementKind::Supertrait { ref supertrait, .. } => self
                .instance_supertrait(requirement, supertrait, substitution)
                .is_some_and(|supertrait| !self.type_satisfies_bound(&concrete, &supertrait)),
            GenericRequirementKind::CaptureSnapshot { .. } => !self.capture_is_cloneable(&concrete),
            GenericRequirementKind::CaptureCopy { .. } => {
                self.place_read_transfers_ownership(&concrete)
            }
            GenericRequirementKind::ElementCopy { part, .. } => {
                self.element_copy_missing(&concrete, part)
            }
            GenericRequirementKind::Clone => !self.instance_is_clone(&concrete),
            GenericRequirementKind::StructuralRender => !self.renders_structurally(&concrete),
            GenericRequirementKind::ResourceClose => {
                !self.resource_close_instances(&concrete, service).is_empty()
            }
            GenericRequirementKind::ActorOperand(operand) => self
                .actor_operand_error(&concrete, operand, requirement.span.clone())
                .is_some(),
        }
    }

    /// The part of the recorded call graph that can reach an obligation. An
    /// unrelated polymorphic cycle must not become conservatively relevant
    /// merely because another module contributed a requirement. Concrete
    /// substitutions still decide relevance within the retained graph.
    /// Also returns the trait methods whose implementations can reach one.
    fn demanding_edges(
        &self,
        requirements: &GenericDemands,
        edges: &GenericEdges,
        roots: &[(Dispatch, PendingInstantiation)],
    ) -> (GenericEdges, HashSet<crate::DefId>) {
        // A trait dispatch can reach any method that could fill its slot.
        let mut fillers: HashMap<&str, Vec<crate::DefId>> = HashMap::default();
        for (declaration, signature) in &self.fn_sigs {
            if let Some(implementation) = &signature.impl_method {
                fillers
                    .entry(&implementation.name)
                    .or_default()
                    .push(*declaration);
            }
        }
        let mut callers: HashMap<crate::DefId, Vec<crate::DefId>> = HashMap::default();
        let mut dispatchers: HashMap<crate::DefId, Vec<crate::DefId>> = HashMap::default();
        for (caller, calls) in edges {
            for call in calls.iter().filter(|call| !call.counted) {
                match call.dispatch {
                    Dispatch::Direct => &mut callers,
                    Dispatch::Trait => &mut dispatchers,
                }
                .entry(call.callee)
                .or_default()
                .push(*caller);
            }
        }
        let mut reaching: HashMap<crate::DefId, Vec<crate::DefId>> = HashMap::default();
        let slots: HashSet<_> = roots
            .iter()
            .filter(|(dispatch, _)| *dispatch == Dispatch::Trait)
            .map(|(_, root)| root.callee)
            .chain(dispatchers.keys().copied())
            .collect();
        for slot in &slots {
            for filler in fillers
                .get(self.defs.name(*slot).as_str())
                .into_iter()
                .flatten()
            {
                reaching.entry(*filler).or_default().push(*slot);
            }
        }
        let mut demanded: HashSet<_> = requirements.keys().filter_map(|owner| *owner).collect();
        let mut demanded_slots = HashSet::default();
        let mut pending_owners: Vec<_> = demanded.iter().copied().collect();
        while let Some(owner) = pending_owners.pop() {
            let mut reached: Vec<_> = callers.get(&owner).into_iter().flatten().collect();
            for slot in reaching.get(&owner).into_iter().flatten() {
                if demanded_slots.insert(*slot) {
                    reached.extend(dispatchers.get(slot).into_iter().flatten());
                }
            }
            for caller in reached {
                if demanded.insert(*caller) {
                    pending_owners.push(*caller);
                }
            }
        }
        let edges = edges
            .iter()
            .filter(|(caller, _)| demanded.contains(caller))
            .map(|(caller, calls)| {
                let calls = calls
                    .iter()
                    .filter(|call| {
                        !call.counted
                            && match call.dispatch {
                                Dispatch::Direct => demanded.contains(&call.callee),
                                Dispatch::Trait => demanded_slots.contains(&call.callee),
                            }
                    })
                    .cloned()
                    .collect();
                (*caller, calls)
            })
            .collect();
        (edges, demanded_slots)
    }

    /// Discharge concrete demands and the generic type obligations reachable
    /// through the program's instantiation graph.
    ///
    /// The walk starts at applications whose substitution is concrete in the
    /// caller's terms and follows generic → generic call edges, so an obligation
    /// raised two hops down still lands on the concrete application the
    /// programmer wrote. Each demand consumes its existing semantic authority.
    pub(in crate::check) fn finalize_generic_requirements(&mut self) {
        let mut requirements: GenericDemands = std::mem::take(&mut self.generic_requirements)
            .into_iter()
            .map(|(owner, mut requirements)| (owner, requirements.take_rows()))
            .collect();
        let mut sites = self.generic_fn_instantiation_sites.take_rows();
        let recording = self.finalization_memo.is_recording().then(|| {
            (
                requirements
                    .iter()
                    .map(|(owner, demands)| {
                        (
                            *owner,
                            demands.iter().map(GenericRequirementSite::of).collect(),
                        )
                    })
                    .collect(),
                sites.iter().map(GenericFnInstantiationSite::key).collect(),
            )
        });
        let memo = self.finalization_memo.shared();
        let settled = memo.as_ref().map(|memo| &memo.generics);
        if let Some(settled) = settled {
            for (owner, demands) in &mut requirements {
                if let Some(recorded) = settled.requirements.get(owner) {
                    demands
                        .retain(|demand| !recorded.contains(&GenericRequirementSite::of(demand)));
                }
            }
            requirements.retain(|_, demands| !demands.is_empty());
            sites.retain(|site| !settled.sites.contains(&site.key()));
            for (method, receivers) in &settled.checked_receivers {
                if let Some(binders) = self.impl_method_binders.get_mut(method) {
                    binders.checked_receivers.extend(receivers.iter().cloned());
                }
            }
        }
        // With no new requirements or applications, no root can reach the
        // dependency graph. Recording still needs its complete edge index.
        if requirements.is_empty() && sites.is_empty() && recording.is_none() {
            return;
        }
        let (generic, edges) = self.discharge_generic_requirements(requirements, sites, settled);
        if let Some((recorded_requirements, recorded_sites)) = recording {
            let checked_receivers = self
                .impl_method_binders
                .iter()
                .filter(|(_, binders)| !binders.checked_receivers.is_empty())
                .map(|(method, binders)| (*method, binders.checked_receivers.clone()))
                .collect();
            if let Some(memo) = self.finalization_memo.record() {
                memo.generics = GenericRequirementMemo {
                    requirements: recorded_requirements,
                    sites: recorded_sites,
                    generic,
                    edges,
                    checked_receivers,
                };
            }
        }
    }

    /// Discharge `requirements` and `sites` on top of the library’s settled
    /// generic demands and call edges, returning the combined ones.
    fn discharge_generic_requirements(
        &mut self,
        requirements: GenericDemands,
        sites: Vec<GenericFnInstantiationSite>,
        settled: Option<&GenericRequirementMemo>,
    ) -> (GenericDemands, GenericEdges) {
        let mut generic = settled.map_or_else(HashMap::default, |settled| settled.generic.clone());
        let (mut roots, edges) = self.generic_call_graph(sites, settled);
        let mut requirements = self.settle_generic_requirements(requirements);
        let mut service =
            TypeFactService::new(self.type_fact_context_with_selection(), BTreeMap::new());
        let mut resource_roots = Vec::new();
        let mut new_errors = self.check_concrete_generic_requirements(
            &requirements,
            &mut service,
            &mut resource_roots,
        );
        requirements.retain(|_, demands| {
            demands.retain(|demand| {
                demand
                    .types()
                    .into_iter()
                    .any(|ty| Self::ty_mentions_type_params(ty, &demand.owner_type_params))
            });
            !demands.is_empty()
        });
        for (owner, demands) in requirements {
            generic.entry(owner).or_default().extend(demands);
        }
        roots.extend(
            resource_roots
                .into_iter()
                .map(|root| (Dispatch::Direct, root)),
        );
        self.refuse_unbounded_instantiations(
            &mut roots,
            &generic,
            &edges,
            &service,
            &mut new_errors,
        );
        if generic.is_empty() {
            self.errors.extend(new_errors);
            return (generic, edges);
        }
        let (demanding, demanded_slots) = self.demanding_edges(&generic, &edges, &roots);
        let mut work = Vec::new();
        for (dispatch, mut root) in roots {
            if dispatch == Dispatch::Trait {
                if !demanded_slots.contains(&root.callee) {
                    continue;
                }
                let (callee, substitution) = match self.dispatched_instance(
                    dispatch,
                    root.callee,
                    std::mem::take(&mut root.substitution),
                ) {
                    Ok(Some(instance)) => instance,
                    Ok(None) => continue,
                    Err(unsettled) => {
                        self.report_unsettled_dispatch(&root, &unsettled, &mut new_errors);
                        continue;
                    }
                };
                root.chain = vec![callee];
                root.callee = callee;
                root.substitution = substitution;
            }
            work.push(root);
        }
        self.walk_generic_instantiations(work, &generic, &demanding, &mut service, &mut new_errors);
        self.errors.extend(new_errors);
        (generic, edges)
    }

    /// Each requirement at its settled type, under the body that settles it.
    fn settle_generic_requirements(&self, requirements: GenericDemands) -> GenericDemands {
        let mut settled = GenericDemands::default();
        let mut requirements: Vec<_> = requirements.into_iter().collect();
        requirements.sort_by_key(|(owner, _)| *owner);
        for (owner, demands) in requirements {
            for mut demand in demands {
                demand.ty = self
                    .normalize_for_use(&demand.ty)
                    .materialize_literal_defaults();
                if let GenericRequirementKind::Supertrait { supertrait, .. } = &mut demand.kind {
                    let types = supertrait.assoc.iter_mut().map(|(_, ty)| ty);
                    for ty in supertrait.args.iter_mut().chain(types) {
                        *ty = self.normalize_for_use(ty).materialize_literal_defaults();
                    }
                }
                let body = owner.map(|owner| self.generic_obligation_body(owner, &demand.types()));
                if body != owner {
                    demand.owner_type_params =
                        body.map_or_else(Vec::new, |body| self.generic_body_parameters(body));
                }
                demand.owner_type_params = self
                    .registry
                    .associated_types
                    .binders(&demand.owner_type_params);
                settled.entry(body).or_default().push(demand);
            }
        }
        settled
    }

    /// The roots and call edges of `sites`, on top of the library’s edges.
    fn generic_call_graph(
        &self,
        sites: Vec<GenericFnInstantiationSite>,
        settled: Option<&GenericRequirementMemo>,
    ) -> (Vec<(Dispatch, PendingInstantiation)>, GenericEdges) {
        // Every edge stays in the memo: a root's impl can fill a slot that a
        // dependency dispatches to.
        let (roots, mut edges) = self.partition_generic_instantiation_sites(sites);
        for (caller, calls) in settled.into_iter().flat_map(|settled| &settled.edges) {
            edges
                .entry(*caller)
                .or_default()
                .extend(calls.iter().cloned());
        }
        (roots, edges)
    }

    /// Mark the functions on each call chain whose instances have no practical
    /// end, before effects are solved. Following such a chain to the type
    /// bound means classifying types of a thousand parts at every call, and
    /// [`Self::finalize_generic_requirements`] refuses the program for it.
    /// The calls of a demand that is only settled there can reach a limit
    /// this does not, never the reverse.
    pub(in crate::check) fn mark_unbounded_instantiations(&mut self) {
        let memo = self.finalization_memo.shared();
        let settled = memo.as_ref().map(|memo| &memo.generics);
        let sites: Vec<_> = self
            .generic_fn_instantiation_sites
            .iter()
            .filter(|site| settled.is_none_or(|settled| !settled.sites.contains(&site.key())))
            .cloned()
            .collect();
        if sites.is_empty() {
            self.unbounded_instantiations = UnboundedInstantiations::default();
            return;
        }
        let (roots, edges) = self.generic_call_graph(sites, settled);
        if roots.is_empty() {
            self.unbounded_instantiations = UnboundedInstantiations::default();
            return;
        }
        let empty = GenericDemands::default();
        let requirements = settled.map_or(&empty, |settled| &settled.generic);
        let service = TypeFactService::new(self.type_fact_context(), BTreeMap::new());
        let mut graph = InstanceGraph {
            edges: &edges,
            requirements,
            ids: HashMap::default(),
            nodes: Vec::new(),
        };
        let declarations: HashSet<_> = roots
            .iter()
            .filter_map(|(dispatch, root)| {
                self.instantiation_limit(*dispatch, root, &service, &mut graph)
            })
            .flat_map(|(chain, _)| chain)
            .collect();
        self.unbounded_instantiations = UnboundedInstantiations {
            edges: if declarations.is_empty() {
                GenericEdges::default()
            } else {
                edges
            },
            declarations,
        };
    }

    /// The generic instances `declaration` calls under `actuals`, when it is
    /// on a chain the program is refused for.
    /// Each is reached through the direct call written at its start and end.
    pub(in crate::check) fn unbounded_callees(
        &self,
        declaration: crate::DefId,
        actuals: &HashMap<crate::ParamHead, Ty>,
    ) -> Vec<((usize, usize), Instance)> {
        self.unbounded_instantiations
            .edges
            .get(&declaration)
            .into_iter()
            .flatten()
            // A trait call reaches the body its receiver selects.
            .filter(|edge| matches!(edge.dispatch, Dispatch::Direct))
            .filter_map(|edge| {
                let call = edge.call?;
                let instance = self.instantiate_call_edge(edge, actuals).ok().flatten()?;
                Some((call, instance))
            })
            .collect()
    }

    /// Refuse, at its call, each application whose instances have no practical
    /// end. Lowering makes every instance that is left.
    fn refuse_unbounded_instantiations(
        &self,
        roots: &mut Vec<(Dispatch, PendingInstantiation)>,
        requirements: &GenericDemands,
        edges: &GenericEdges,
        service: &TypeFactService,
        new_errors: &mut Vec<TypeError>,
    ) {
        let mut graph = InstanceGraph {
            edges,
            requirements,
            ids: HashMap::default(),
            nodes: Vec::new(),
        };
        roots.retain(|(dispatch, root)| {
            let Some((chain, reason)) =
                self.instantiation_limit(*dispatch, root, service, &mut graph)
            else {
                return true;
            };
            let reported = self.errors.iter().chain(&*new_errors).any(|error| {
                error.kind == TypeErrorKind::SpecializationLimit
                    && error.span == root.report_span
                    && error.source_module == root.report_module
            });
            if !reported {
                new_errors.push(self.specialization_limit_error(
                    &chain,
                    &reason,
                    root.report_span.clone(),
                    root.report_module.clone(),
                ));
            }
            false
        });
    }

    /// The limit that the instances `root` reaches meet, with the calls that
    /// lead to it. One chain of calls is followed to its end before the next,
    /// so recursion that grows its type arguments (`fn f<T>() { g<Vec<T>>() }`)
    /// reaches a type bound at once.
    fn instantiation_limit(
        &self,
        dispatch: Dispatch,
        root: &PendingInstantiation,
        service: &TypeFactService,
        graph: &mut InstanceGraph<'_>,
    ) -> Option<(Vec<crate::DefId>, String)> {
        let substitution = self.project_actuals(&root.substitution);
        let oversized = substitution
            .values()
            .find_map(ty_specialization_bound_violation);
        if let Some(reason) = oversized {
            return Some((vec![root.callee], reason));
        }
        let start = match self.dispatched_instance(dispatch, root.callee, substitution) {
            Ok(Some(instance)) => graph.node(instance),
            Err(SelectionFailure::ProofLimit) => {
                return Some((vec![root.callee], self.proof_limit_reason(root.callee)));
            }
            Ok(None) | Err(SelectionFailure::Unsettled(_)) => return None,
        };
        let mut seen = HashSet::default();
        // Each reached instance and the one that called it.
        let mut reached: Vec<(usize, Option<usize>)> = Vec::new();
        let mut work = vec![(start, None)];
        let (mut functions, mut actors, mut methods) = (0, 0, 0);
        while let Some((node, caller)) = work.pop() {
            if !seen.insert(node) {
                continue;
            }
            let declaration = graph.nodes[node].instance.0;
            if self.is_actor(declaration) {
                actors += 1;
            } else if self
                .defs
                .owner(declaration)
                .is_some_and(|owner| self.is_actor(owner))
            {
                methods += usize::from(self.has_own_type_parameters(declaration));
            } else {
                functions += 1;
            }
            let position = reached.len();
            reached.push((node, caller));
            let exceeded = [
                (functions, "concrete instantiations"),
                (actors, "versions of generic actors"),
                (methods, "versions of generic actor methods"),
            ]
            .into_iter()
            .find(|(count, _)| *count > MAX_INSTANTIATION_COUNT);
            let limit = if let Some((_, what)) = exceeded {
                Some(format!("exceeded {MAX_INSTANTIATION_COUNT} {what}"))
            } else {
                match self.instance_calls(node, service, graph) {
                    Ok(calls) => {
                        work.extend(calls.iter().rev().map(|call| (*call, Some(position))));
                        None
                    }
                    Err(reason) => Some(reason.clone()),
                }
            };
            if let Some(reason) = limit {
                let mut chain = Vec::new();
                let mut position = Some(position);
                while let Some((node, caller)) = position.map(|position| reached[position]) {
                    chain.push(graph.nodes[node].instance.0);
                    position = caller;
                }
                chain.reverse();
                return Some((chain, reason));
            }
        }
        None
    }

    /// Whether an actor's method takes type parameters besides the actor's.
    fn has_own_type_parameters(&self, method: crate::DefId) -> bool {
        self.fn_sigs.get(&method).is_some_and(|signature| {
            signature
                .type_params
                .iter()
                .any(|parameter| parameter.id.owner == method.into())
        })
    }

    fn is_actor(&self, declaration: crate::DefId) -> bool {
        self.defs.kind(declaration) == crate::DeclarationKind::Actor
    }

    /// The instances `node` calls, or the limit one of its calls meets.
    fn instance_calls<'a>(
        &self,
        node: usize,
        service: &TypeFactService,
        graph: &'a mut InstanceGraph<'_>,
    ) -> Result<&'a [usize], &'a String> {
        if graph.nodes[node].calls.is_none() {
            let calls = self.instantiate_calls(node, service, graph);
            graph.nodes[node].calls = Some(calls);
        }
        graph.nodes[node]
            .calls
            .as_ref()
            .expect("the calls were just recorded")
            .as_deref()
    }

    fn instantiate_calls(
        &self,
        node: usize,
        service: &TypeFactService,
        graph: &mut InstanceGraph<'_>,
    ) -> Result<Vec<usize>, String> {
        let (declaration, substitution) = graph.nodes[node].instance.clone();
        let substitution = substitution.into_iter().collect();
        let mut calls = Vec::new();
        for edge in graph.edges.get(&declaration).into_iter().flatten() {
            match self.instantiate_call_edge(edge, &substitution) {
                Ok(Some(call)) => calls.push(call),
                Err(SelectionFailure::ProofLimit) => {
                    return Err(self.proof_limit_reason(edge.callee));
                }
                Ok(None) | Err(SelectionFailure::Unsettled(_)) => {}
            }
        }
        let closes = graph
            .requirements
            .get(&Some(declaration))
            .into_iter()
            .flatten()
            .filter(|requirement| requirement.kind == GenericRequirementKind::ResourceClose);
        for requirement in closes {
            let Some(concrete) = self.instantiate_generic_requirement(requirement, &substitution)
            else {
                continue;
            };
            for (method, receiver, arguments) in self.resource_close_instances(&concrete, service) {
                let Some(signature) = self.fn_sigs.get(&method) else {
                    continue;
                };
                if !receiver.has_type_parameters() && !signature.type_params.is_empty() {
                    let actuals = signature.type_params.iter().copied().zip(arguments);
                    calls.push((method, actuals.collect()));
                }
            }
        }
        calls
            .into_iter()
            .map(|(callee, actuals)| {
                let actuals = self.project_actuals(&actuals);
                let oversized = actuals.values().find_map(ty_specialization_bound_violation);
                match oversized {
                    Some(reason) => Err(format!("{reason}: the type grows at each call")),
                    None => Ok(graph.node((callee, actuals))),
                }
            })
            .collect()
    }

    /// `actuals` with every settled projection as the type it names, which is
    /// what an instance is made for: `Pass<i64>.Item` is one `i64`.
    fn project_actuals(
        &self,
        actuals: &HashMap<crate::ParamHead, Ty>,
    ) -> HashMap<crate::ParamHead, Ty> {
        actuals
            .iter()
            .map(|(parameter, ty)| (*parameter, self.project_assoc_types(ty)))
            .collect()
    }

    fn proof_limit_reason(&self, method: crate::DefId) -> String {
        format!(
            "exceeded {MAX_TRAIT_PROOF_QUERIES} nested trait proofs to select `{}`",
            self.defs.callable_diagnostic_path(method)
        )
    }

    fn walk_generic_instantiations(
        &mut self,
        roots: Vec<PendingInstantiation>,
        requirements: &GenericDemands,
        edges: &GenericEdges,
        service: &mut TypeFactService,
        new_errors: &mut Vec<TypeError>,
    ) {
        let mut relevant = HashMap::default();
        // A call refuses each type once for a copy and once for a rendering,
        // however many places in the callee demand it.
        let mut refused: HashSet<(bool, Span, Option<String>, Ty)> = HashSet::default();
        let mut visited: HashSet<(GenericInstantiation, Span, Option<String>)> = HashSet::default();
        for root in roots {
            // The calls of an inherited default answer for its body.
            if root.inherited {
                continue;
            }
            let mut work = vec![root];
            while let Some(pending) = work.pop() {
                let instance = (
                    pending.callee,
                    pending
                        .substitution
                        .iter()
                        .map(|(parameter, ty)| (*parameter, ty.clone()))
                        .collect(),
                );
                if !self.generic_instantiation_is_relevant(
                    &instance,
                    requirements,
                    edges,
                    &mut relevant,
                    service,
                ) || !visited.insert((
                    instance,
                    pending.report_span.clone(),
                    pending.report_module.clone(),
                )) {
                    continue;
                }

                if !self.receiver_clauses_hold(&pending) {
                    continue;
                }
                let demands = requirements.get(&Some(pending.callee));
                for requirement in demands.into_iter().flatten() {
                    let Some(concrete) =
                        self.instantiate_generic_requirement(requirement, &pending.substitution)
                    else {
                        continue;
                    };
                    if let Some(error) = self.generic_requirement_error(
                        requirement,
                        &concrete,
                        service,
                        Some(&pending),
                    ) {
                        let render = requirement.kind == GenericRequirementKind::StructuralRender;
                        let repeated = (render
                            || matches!(
                                requirement.kind,
                                GenericRequirementKind::ElementCopy { .. }
                                    | GenericRequirementKind::Clone
                            ))
                            && !refused.insert((
                                render,
                                pending.report_span.clone(),
                                pending.report_module.clone(),
                                concrete.clone(),
                            ));
                        if !repeated {
                            new_errors.push(error);
                        }
                    }
                    work.extend(self.resource_close_pending(
                        requirement,
                        &concrete,
                        service,
                        Some(&pending),
                    ));
                }

                for edge in edges.get(&pending.callee).into_iter().flatten().rev() {
                    match self.instantiate_call_edge(edge, &pending.substitution) {
                        Ok(instance) => {
                            work.extend(instance.map(|instance| pending.follow(instance)));
                        }
                        Err(unsettled) => {
                            self.report_unsettled_dispatch(&pending, &unsettled, new_errors);
                        }
                    }
                }
            }
        }
    }
}

/// The `part` of a `.clone()`: the receiver itself.
const CLONED_VALUE: &str = "value";

/// The generic functions one application may reach, itself included. It bounds a
/// program whose calls fan out; recursion that never ends meets a type bound
/// first. Generic actors and the generic methods of actors count apart, and lowering
/// bounds them for the whole program.
const MAX_INSTANTIATION_COUNT: usize = 1024;
const MAX_INSTANTIATION_TYPE_DEPTH: usize = 64;
const MAX_INSTANTIATION_TYPE_NODES: usize = 1024;

/// The trait proofs that may be open at once. A proof for a nested type opens a
/// conformance query and an impl query at each level, so every type within the
/// depth bound has room.
pub(in crate::check) const MAX_TRAIT_PROOF_QUERIES: usize = 2 * (MAX_INSTANTIATION_TYPE_DEPTH + 1);

/// The bound on a type argument's depth or size that `ty` is past, if any.
#[must_use]
pub fn specialization_bound_violation(ty: &ResolvedTy) -> Option<String> {
    ty_specialization_bound_violation(&ty.to_ty())
}

#[expect(
    clippy::too_many_lines,
    reason = "exhaustive match over every Ty variant bounds specialization depth and node count"
)]
pub(in crate::check) fn ty_specialization_bound_violation(ty: &Ty) -> Option<String> {
    let mut stack = vec![(ty, 0usize)];
    let mut nodes = 0usize;
    while let Some((node, depth)) = stack.pop() {
        if depth > MAX_INSTANTIATION_TYPE_DEPTH {
            return Some(format!(
                "type depth cap ({MAX_INSTANTIATION_TYPE_DEPTH}) exceeded"
            ));
        }
        nodes += 1;
        if nodes > MAX_INSTANTIATION_TYPE_NODES {
            return Some(format!(
                "type complexity cap ({MAX_INSTANTIATION_TYPE_NODES} nodes) exceeded"
            ));
        }
        let next_depth = depth + 1;
        match node {
            Ty::I8
            | Ty::I16
            | Ty::I32
            | Ty::I64
            | Ty::U8
            | Ty::U16
            | Ty::U32
            | Ty::U64
            | Ty::Isize
            | Ty::Usize
            | Ty::F32
            | Ty::F64
            | Ty::IntLiteral { .. }
            | Ty::FloatLiteral(_)
            | Ty::Bool
            | Ty::Char
            | Ty::String
            | Ty::Bytes
            | Ty::CancellationToken
            | Ty::Duration
            | Ty::Unit
            | Ty::Never
            | Ty::Var(_)
            | Ty::Error => {}
            Ty::Tuple(elements) => {
                stack.extend(elements.iter().map(|element| (element, next_depth)));
            }
            Ty::Array(element, _) | Ty::Slice(element) | Ty::Task(element) => {
                stack.push((element, next_depth));
            }
            Ty::Pointer { pointee, .. } | Ty::Borrow { pointee } => {
                stack.push((pointee, next_depth));
            }
            Ty::Named { args, .. } => {
                stack.extend(args.iter().map(|arg| (arg, next_depth)));
            }
            Ty::Generator {
                yields,
                returns,
                producers,
            } => {
                stack.push((yields, next_depth));
                stack.push((returns, next_depth));
                for producer in producers {
                    stack.extend(producer.arguments.iter().map(|(_, ty)| (ty, next_depth)));
                }
            }
            Ty::Function { params, ret, .. } => {
                stack.extend(params.iter().map(|param| (&param.ty, next_depth)));
                stack.push((ret, next_depth));
            }
            Ty::GenericCallable {
                parameters,
                callable,
            } => {
                for parameter in parameters {
                    for bound in &parameter.bounds {
                        stack.extend(bound.args.iter().map(|arg| (arg, next_depth)));
                        stack.extend(bound.assoc_bindings.iter().map(|(_, ty)| (ty, next_depth)));
                    }
                }
                stack.push((callable, next_depth));
            }
            Ty::Closure {
                params,
                ret,
                captures,
                ..
            } => {
                stack.extend(params.iter().map(|param| (&param.ty, next_depth)));
                stack.push((ret, next_depth));
                stack.extend(captures.iter().map(|capture| (capture, next_depth)));
            }
            Ty::TraitObject { traits } => {
                for bound in traits {
                    stack.extend(bound.args.iter().map(|arg| (arg, next_depth)));
                    stack.extend(bound.assoc_bindings.iter().map(|(_, ty)| (ty, next_depth)));
                }
            }
            Ty::AssocType { base, .. } => {
                stack.push((base, next_depth));
            }
        }
    }
    None
}
