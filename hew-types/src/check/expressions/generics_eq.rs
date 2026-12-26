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
    DeferredIsCheck, GenericCallEdge, GenericCallee, GenericFnInstantiationSite,
    GenericRequirement, GenericRequirementKind, GenericRequirementMemo, GenericRequirementSite,
    PendingInstantiation,
};
use crate::env::{PlaceConflict, PlacePath};
use crate::BuiltinType;
use std::collections::VecDeque;

type GenericInstantiation = (crate::DefId, BTreeMap<crate::ParamHead, Ty>);
type GenericDemands = HashMap<Option<crate::DefId>, Vec<GenericRequirement>>;
type GenericEdges = HashMap<crate::DefId, Vec<GenericCallEdge>>;

impl PendingInstantiation {
    fn follow_call(&self, edge: &GenericCallEdge) -> Self {
        let mut chain = self.chain.clone();
        chain.push(edge.callee);
        Self {
            callee: edge.callee,
            substitution: edge
                .substitution
                .iter()
                .map(|(param, ty)| {
                    (
                        *param,
                        ty.substitute_type_params_parallel(&self.substitution),
                    )
                })
                .collect(),
            report_span: self.report_span.clone(),
            report_module: self.report_module.clone(),
            depth: self.depth + 1,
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
        // A trait method's default body is generic over its receiver and the
        // trait's own parameters.
        if let Some(owner) = self
            .defs
            .owner(declaration)
            .filter(|id| self.defs.kind(*id) == crate::DeclarationKind::Trait)
        {
            parameters.push(crate::ParamHead::receiver(owner));
            if let Some(info) = self.trait_info(owner) {
                parameters.extend(&info.type_params);
            }
        }
        parameters
    }

    /// Record a call that a bound dispatches to a trait method. The receiver
    /// stays the trait's own `Self` until an instantiation makes it concrete
    /// and [`Self::settle_callee`] selects the body that runs. Returns the
    /// identities of the declaring trait and its method.
    pub(in crate::check) fn record_bound_call(
        &mut self,
        receiver: &Ty,
        declaring: crate::DefId,
        method: &str,
        bound: &TraitRef,
        type_args: &[Ty],
        span: &Span,
    ) -> Option<(crate::DefId, crate::DefId)> {
        let ids = self.trait_method_ids_of(declaring, method)?;
        let declaration = ids.1;
        let mut substitution =
            HashMap::from([(crate::ParamHead::receiver(declaring), receiver.clone())]);
        if bound.trait_id == declaring {
            if let Some(info) = self.trait_info(declaring) {
                substitution.extend(info.type_params.iter().copied().zip(bound.args.clone()));
            }
        }
        if let Some(signature) = self.fn_sigs.get(&declaration) {
            substitution.extend(
                signature
                    .type_params
                    .iter()
                    .copied()
                    .zip(type_args.iter().cloned()),
            );
        }
        self.record_generic_instantiation_site(
            self.current_callable_declaration(),
            declaration,
            substitution,
            span,
        );
        Some(ids)
    }

    /// The checked body a call runs once its receiver is concrete, with that
    /// body's own substitution. A bound call selects its impl method, and a
    /// default body an impl inherits is the trait's own. `None` when no source
    /// body is selected, as for a compiler-provided impl.
    fn settle_callee(
        &mut self,
        callee: crate::DefId,
        substitution: HashMap<crate::ParamHead, Ty>,
    ) -> Option<(crate::DefId, HashMap<crate::ParamHead, Ty>)> {
        let slot_owner = self
            .defs
            .owner(callee)
            .filter(|id| self.defs.kind(*id) == crate::DeclarationKind::Trait);
        let (declaration, mut applied) = match slot_owner {
            Some(declaring) => {
                let receiver = substitution.get(&crate::ParamHead::receiver(declaring))?;
                let receiver = ResolvedTy::from_ty(receiver).ok()?;
                let trait_args = self
                    .trait_info(declaring)?
                    .type_params
                    .iter()
                    .map(|parameter| ResolvedTy::from_ty(substitution.get(parameter)?).ok())
                    .collect::<Option<Vec<_>>>()?;
                let selected =
                    self.select_trait_method(declaring, callee, &receiver, &trait_args)?;
                let binders = self.impl_method_binders.get(&selected.declaration)?;
                let method_args = self
                    .fn_sigs
                    .get(&callee)?
                    .type_params
                    .iter()
                    .filter_map(|parameter| substitution.get(parameter).cloned());
                let applied = binders
                    .impl_params
                    .iter()
                    .copied()
                    .zip(selected.impl_arguments.iter().map(ResolvedTy::to_ty))
                    .chain(binders.method_params.iter().copied().zip(method_args))
                    .collect::<HashMap<_, _>>();
                (selected.declaration, applied)
            }
            None => (callee, substitution),
        };
        let Some((declaring, slot)) = self.default_body_slot(declaration) else {
            return Some((declaration, applied));
        };
        let binders = self.impl_method_binders.get(&declaration)?;
        let mut inherited = vec![(
            crate::ParamHead::receiver(declaring),
            binders.receiver.substitute_type_params_parallel(&applied),
        )];
        if let Some(bound) = &binders.implemented_trait {
            inherited.extend(
                self.trait_info(declaring)?
                    .type_params
                    .iter()
                    .copied()
                    .zip(bound.args.iter())
                    .map(|(parameter, ty)| {
                        (parameter, ty.substitute_type_params_parallel(&applied))
                    }),
            );
        }
        applied.extend(inherited);
        Some((slot, applied))
    }

    /// The trait and method whose default body an impl inherits as
    /// `declaration`.
    fn default_body_slot(&self, declaration: crate::DefId) -> Option<(crate::DefId, crate::DefId)> {
        if self.defs.kind(declaration) != crate::DeclarationKind::DefaultImplMethod {
            return None;
        }
        self.fn_sigs
            .get(&declaration)?
            .impl_method
            .as_ref()?
            .trait_method
    }

    /// The bodies a recorded callee can run: itself, the trait default an impl
    /// inherits, and every impl method that fills a trait slot.
    fn callee_bodies(&self) -> HashMap<crate::DefId, Vec<crate::DefId>> {
        let mut bodies: HashMap<crate::DefId, Vec<crate::DefId>> = HashMap::new();
        for body in self.impl_method_binders.keys() {
            if let Some((_, slot)) = self.default_body_slot(*body) {
                bodies.entry(*body).or_default().push(slot);
            }
        }
        for row in self.trait_impls.values().flatten() {
            for (slot, method) in &row.methods {
                if let crate::type_facts::ImplMethodSlot::Declared(slot) = slot {
                    bodies.entry(*slot).or_default().push(*method);
                }
            }
        }
        bodies
    }

    fn dispatches_through_bound(&self, callee: crate::DefId) -> bool {
        self.defs
            .owner(callee)
            .is_some_and(|owner| self.defs.kind(owner) == crate::DeclarationKind::Trait)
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
        if ty.has_inference_var() || self.generic_obligation_owners(&[&ty]).is_empty() {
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
            let mentioned_owners = self.generic_obligation_owners(&[ty]);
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
        // An inherited default body is generic over its receiver.
        let inherits_default = self.default_body_slot(declaration).is_some();
        if declared_params.is_empty() && !inherits_default {
            return;
        }
        let mut substitution: HashMap<crate::ParamHead, Ty> = HashMap::new();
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
        if !inherits_default
            && !declared_params
                .iter()
                .any(|param| substitution.contains_key(param))
        {
            return;
        }
        // Builtin signatures have no source body in this obligation graph.
        // Their bounds and call type arguments were handled above.
        if self.defs.is_builtin_callable(declaration) {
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
        actor_callbacks: bool,
    ) -> (
        Vec<PendingInstantiation>,
        HashMap<crate::DefId, Vec<GenericCallEdge>>,
    ) {
        let mut roots: Vec<PendingInstantiation> = Vec::new();
        let mut edges: HashMap<crate::DefId, Vec<GenericCallEdge>> = HashMap::new();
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
            let still_abstract = substitution
                .values()
                .any(|ty| Self::ty_mentions_type_params(ty, &site.caller_type_params));
            if still_abstract {
                if let Some(owner) = site.caller {
                    edges.entry(owner).or_default().push(GenericCallEdge {
                        callee: site.callee,
                        substitution,
                    });
                }
                continue;
            }
            roots.push(PendingInstantiation {
                chain: vec![site.callee],
                callee: site.callee,
                substitution,
                report_span: site.span,
                report_module: site.source_module,
                depth: 0,
            });
        }
        // A checkpoint root declares no actor; its dependencies' callback
        // edges are already settled.
        for (nominal, actor) in self.type_defs.iter().filter(|_| actor_callbacks) {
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
                        substitution: actor
                            .type_params
                            .iter()
                            .map(|param| (*param, Ty::param(*param)))
                            .collect(),
                    });
            }
        }
        (roots, edges)
    }

    /// Build the diagnostic for one ineligible instantiation of a generic
    /// callee that requires Eq for `template`.
    pub(super) fn generic_structural_eq_instantiation_error(
        &self,
        template: &Ty,
        concrete: &Ty,
        pending: &PendingInstantiation,
    ) -> crate::error::TypeError {
        let callee = if matches!(
            self.defs.kind(pending.callee),
            crate::DeclarationKind::Closure | crate::DeclarationKind::CallableType
        ) {
            std::borrow::Cow::Borrowed("generic callable")
        } else {
            self.defs.callable_diagnostic_path(pending.callee)
        };
        let mut err = crate::error::TypeError::new(
            TypeErrorKind::NotComparable,
            pending.report_span.clone(),
            format!(
                "`{callee}` requires Eq for `{}`; this instantiation `{}` has no selected Eq implementation",
                template.user_facing(),
                concrete.user_facing(),
            ),
        )
        .with_suggestion(format!(
            "instantiate `{callee}` with a type that supports Eq, or provide an Eq implementation"
        ));
        if let Some(module) = pending.report_module.clone() {
            err = err.with_source_module(module);
        }
        err
    }

    /// Fail-closed diagnostic for an instantiation chain that outruns the hop
    /// budget.
    ///
    /// Dropping the obligation here would hand the un-analyzed instantiation to
    /// codegen — the very thing this pass exists to prevent — so the budget
    /// refuses the program and names the chain that hit it.
    pub(super) fn generic_structural_eq_depth_error(
        &self,
        pending: &PendingInstantiation,
        budget: u32,
    ) -> crate::error::TypeError {
        let chain = pending
            .chain
            .iter()
            .map(|id| self.defs.callable_diagnostic_path(*id))
            .collect::<Vec<_>>()
            .join(" → ");
        let mut err = crate::error::TypeError::new(
            TypeErrorKind::SpecializationLimit,
            pending.report_span.clone(),
            format!(
                "E_LIMIT_SPECIALIZATION: type obligations for this instantiation could not be \
                 discharged: the generic instantiation chain exceeded {budget} hops \
                 ({chain}). The checker refuses rather than hand an unanalysed \
                 instantiation to codegen.",
            ),
        )
        .with_suggestion(
            "break the generic call chain — give an intermediate function a concrete type \
             argument, or move the operation to a non-generic helper"
                .to_string(),
        );
        if let Some(module) = pending.report_module.clone() {
            err = err.with_source_module(module);
        }
        err
    }

    /// Fail-closed diagnostic for a generic instantiation that outruns the
    /// type-depth, type-node, or instance-count specialization budget.
    pub(super) fn generic_specialization_limit_error(
        &self,
        pending: &PendingInstantiation,
        reason: &str,
    ) -> crate::error::TypeError {
        let chain = pending
            .chain
            .iter()
            .map(|id| self.defs.callable_diagnostic_path(*id))
            .collect::<Vec<_>>()
            .join(" → ");
        let mut err = crate::error::TypeError::new(
            TypeErrorKind::SpecializationLimit,
            pending.report_span.clone(),
            format!(
                "E_LIMIT_SPECIALIZATION: generic specialization {reason} ({chain}); \
                 refuse unbounded specialization.",
            ),
        )
        .with_suggestion(
            "break the polymorphic recursion — give an intermediate function a concrete type \
             argument, or move the operation to a non-generic helper"
                .to_string(),
        );
        if let Some(module) = pending.report_module.clone() {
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
            {
                continue;
            }
            if let Some(error) =
                self.generic_requirement_error(requirement, &concrete, service, None)
            {
                new_errors.push(error);
            }
            resource_roots.extend(self.resource_close_pending(requirement, &concrete, None));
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
                    && (!bounded
                        || self.type_satisfies_trait(
                            concrete,
                            crate::DefTable::predicate(crate::Predicate::Clone),
                        )) =>
            {
                self.capture_copy_error(requirement, name, concrete, pending, *bounded)
            }
            GenericRequirementKind::ElementCopy {
                operation,
                part,
                bounded,
            } if self.instance_lacks_copy(concrete, *bounded) => {
                self.element_copy_error(requirement, operation, part, concrete, pending, *bounded)
            }
            GenericRequirementKind::Service(operation) => {
                self.check_service_contract(concrete, *operation, span, service)?
            }
            GenericRequirementKind::Supertrait { bound, supertrait } => {
                let error = self.supertrait_unmet_error(*bound, *supertrait, concrete, span)?;
                match pending {
                    Some(_) => error.with_note_source(
                        requirement.span.clone(),
                        format!(
                            "in this instantiation this argument is a `{}`",
                            concrete.user_facing()
                        ),
                        requirement.source_module.clone(),
                    ),
                    None => error,
                }
            }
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
            | GenericRequirementKind::CaptureSnapshot { .. }
            | GenericRequirementKind::CaptureCopy { .. }
            | GenericRequirementKind::ElementCopy { .. }
            | GenericRequirementKind::ResourceClose => return None,
        };
        error.source_module.clone_from(module);
        Some(error)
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
            .filter(|parameter| Self::ty_mentions_type_params(&requirement.ty, &[**parameter]))
            .map(|parameter| format!("`{}: Clone`", parameter.spelling))
            .collect::<Vec<_>>()
            .join(" and ");
        Some(format!("bound {bounds} to accept only types with a copy"))
    }

    /// Whether `concrete` has no copy and no `Clone` bound reports it.
    fn instance_lacks_copy(&mut self, concrete: &Ty, bounded: bool) -> bool {
        self.parameter_clone_kind(concrete) == Some(crate::type_facts::CloneKind::None)
            && (!bounded
                || self.type_satisfies_trait(
                    concrete,
                    crate::DefTable::predicate(crate::Predicate::Clone),
                ))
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
        if !crate::check::declaration_walk_terminates(&root, service.context().types()) {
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
        pending: Option<&PendingInstantiation>,
    ) -> Vec<PendingInstantiation> {
        if requirement.kind != GenericRequirementKind::ResourceClose {
            return Vec::new();
        }
        let span = pending.map_or(&requirement.span, |site| &site.report_span);
        let module = pending.map_or(&requirement.source_module, |site| &site.report_module);
        let mut instances = Vec::new();
        for (method, receiver, arguments) in self.resource_close_instances(concrete) {
            if receiver.has_type_parameters() {
                continue;
            }
            let Some(signature) = self.fn_sigs.get(&method).cloned() else {
                continue;
            };
            let errors = self.errors.len();
            let previous_module = std::mem::replace(&mut self.current_module, module.clone());
            self.enforce_signature_bounds(&signature, &arguments, span);
            self.current_module = previous_module;
            if self.errors.len() != errors {
                // The application can already have reported the bound required
                // by both the resource declaration and its implicit close.
                for error in self.errors.split_off(errors) {
                    if !self.errors.contains(&error) {
                        self.errors.push(error);
                    }
                }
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
                depth: pending.map_or(0, |site| site.depth + 1),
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
            self.project_assoc_types(&requirement.ty.substitute_type_params_parallel(substitution));
        (!concrete.contains_error()
            && !concrete.has_inference_var()
            && !concrete.contains_assoc_type()
            && !Self::ty_mentions_type_params(&concrete, &requirement.owner_type_params))
        .then_some(concrete)
    }

    /// Whether an instance at `concrete` may owe anything for `requirement`.
    fn requirement_is_demanded(&mut self, requirement: &GenericRequirement, concrete: &Ty) -> bool {
        match requirement.kind {
            GenericRequirementKind::Eq
            | GenericRequirementKind::Ordering(..)
            | GenericRequirementKind::MachinePayload(_)
            | GenericRequirementKind::Service(_) => true,
            GenericRequirementKind::Supertrait { supertrait, .. } => {
                !self.type_satisfies_bound(concrete, &TraitRef::bare(supertrait))
            }
            GenericRequirementKind::CaptureSnapshot { .. } => !self.capture_is_cloneable(concrete),
            GenericRequirementKind::CaptureCopy { .. } => {
                self.place_read_transfers_ownership(concrete)
            }
            GenericRequirementKind::ElementCopy { bounded, .. } => {
                self.instance_lacks_copy(concrete, bounded)
            }
            GenericRequirementKind::ResourceClose => {
                !self.resource_close_instances(concrete).is_empty()
            }
            GenericRequirementKind::ActorOperand(operand) => self
                .actor_operand_error(concrete, operand, requirement.span.clone())
                .is_some(),
        }
    }

    /// Prove a concrete application has a demand before charging its forward
    /// walk against the instantiation budget. Potential close/transfer demands
    /// can be trivial after substitution, even along a long generic call chain.
    /// A repeated declaration is conservatively relevant: only the bounded
    /// discharge walk decides a recursive application's obligations.
    fn generic_instantiation_is_relevant(
        &mut self,
        root: &GenericInstantiation,
        requirements: &HashMap<Option<crate::DefId>, Vec<GenericRequirement>>,
        edges: &HashMap<crate::DefId, Vec<GenericCallEdge>>,
        relevant: &mut HashMap<GenericInstantiation, bool>,
    ) -> bool {
        enum Visit {
            Enter(GenericInstantiation),
            Leave(GenericInstantiation, Vec<GenericInstantiation>),
        }
        let mut work = vec![Visit::Enter(root.clone())];
        let mut active = HashSet::new();
        let mut visited = 0usize;
        while let Some(visit) = work.pop() {
            match visit {
                Visit::Enter(instance) => {
                    if relevant.contains_key(&instance) {
                        continue;
                    }
                    visited += 1;
                    if visited > MAX_INSTANTIATION_COUNT
                        || instance
                            .1
                            .iter()
                            .any(|(_, ty)| ty_specialization_bound_violation(ty).is_some())
                    {
                        relevant.insert(instance, true);
                        continue;
                    }
                    if active.contains(&instance.0) {
                        relevant.insert(instance, true);
                        continue;
                    }
                    let substitution = instance
                        .1
                        .iter()
                        .map(|(parameter, ty)| (*parameter, ty.clone()))
                        .collect();
                    let demanded = requirements
                        .get(&Some(instance.0))
                        .into_iter()
                        .flatten()
                        .any(|requirement| {
                            let Some(concrete) =
                                self.instantiate_generic_requirement(requirement, &substitution)
                            else {
                                return false;
                            };
                            self.requirement_is_demanded(requirement, &concrete)
                        });
                    if demanded {
                        relevant.insert(instance, true);
                        continue;
                    }
                    let children: Vec<GenericInstantiation> = edges
                        .get(&instance.0)
                        .into_iter()
                        .flatten()
                        .filter_map(|edge| {
                            let applied = edge
                                .substitution
                                .iter()
                                .map(|(parameter, ty)| {
                                    (
                                        *parameter,
                                        ty.substitute_type_params_parallel(&substitution),
                                    )
                                })
                                .collect();
                            let (callee, applied) = self.settle_callee(edge.callee, applied)?;
                            Some((callee, applied.into_iter().collect()))
                        })
                        .collect();
                    active.insert(instance.0);
                    work.push(Visit::Leave(instance, children.clone()));
                    work.extend(children.into_iter().rev().map(Visit::Enter));
                }
                Visit::Leave(instance, children) => {
                    active.remove(&instance.0);
                    let demanded = children.iter().any(|child| relevant[child]);
                    relevant.insert(instance, demanded);
                }
            }
        }
        relevant[root]
    }

    /// Retain the part of the recorded call graph that can reach an obligation.
    /// An unrelated polymorphic cycle must not become conservatively relevant
    /// merely because another module contributed a requirement. Concrete
    /// substitutions still decide relevance within the retained graph.
    ///
    /// A checkpoint also keeps every bound call: a later root can implement
    /// the trait with a body that owes a demand.
    fn retain_generic_requirement_edges(
        &self,
        requirements: &HashMap<Option<crate::DefId>, Vec<GenericRequirement>>,
        edges: &mut HashMap<crate::DefId, Vec<GenericCallEdge>>,
        checkpoint: bool,
    ) {
        let bodies = self.callee_bodies();
        let reached = |callee: crate::DefId| {
            std::iter::once(callee).chain(bodies.get(&callee).into_iter().flatten().copied())
        };
        let open = |callee: crate::DefId| checkpoint && self.dispatches_through_bound(callee);
        let mut callers: HashMap<crate::DefId, Vec<crate::DefId>> = HashMap::new();
        let mut demanded: HashSet<_> = requirements.keys().filter_map(|owner| *owner).collect();
        for (caller, calls) in edges.iter() {
            for call in calls {
                for body in reached(call.callee) {
                    callers.entry(body).or_default().push(*caller);
                }
                if open(call.callee) {
                    demanded.insert(*caller);
                }
            }
        }
        let mut pending_owners: Vec<_> = demanded.iter().copied().collect();
        while let Some(owner) = pending_owners.pop() {
            for caller in callers.get(&owner).into_iter().flatten() {
                if demanded.insert(*caller) {
                    pending_owners.push(*caller);
                }
            }
        }
        edges.retain(|caller, calls| {
            calls.retain(|call| {
                open(call.callee) || reached(call.callee).any(|body| demanded.contains(&body))
            });
            demanded.contains(caller)
        });
    }

    /// Discharge concrete demands and the generic type obligations reachable
    /// through the program's instantiation graph.
    ///
    /// The walk starts at applications whose substitution is concrete in the
    /// caller's terms and follows generic → generic call edges, so an obligation
    /// raised two hops down still lands on the concrete application the
    /// programmer wrote. Each demand consumes its existing semantic authority.
    pub(in crate::check) fn finalize_generic_requirements(&mut self) {
        let mut requirements = std::mem::take(&mut self.generic_requirements);
        let mut sites = std::mem::take(&mut self.generic_fn_instantiation_sites);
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
        if settled.is_some() {
            self.finalization_memo
                .reused(|reused| reused.generic_requirements += 1);
        }
        let (generic, edges) =
            self.discharge_generic_requirements(requirements, sites, settled, recording.is_some());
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

    /// Discharge `requirements` and `sites` on top of a checkpoint's settled
    /// generic demands and call edges, returning the combined ones.
    fn discharge_generic_requirements(
        &mut self,
        mut requirements: GenericDemands,
        sites: Vec<GenericFnInstantiationSite>,
        settled: Option<&GenericRequirementMemo>,
        checkpoint: bool,
    ) -> (GenericDemands, GenericEdges) {
        let mut generic = settled.map_or_else(HashMap::new, |settled| settled.generic.clone());
        let settled_edges = settled.map_or_else(HashMap::new, |settled| settled.edges.clone());
        for requirement in requirements.values_mut().flatten() {
            requirement.ty = self
                .normalize_for_use(&requirement.ty)
                .materialize_literal_defaults();
        }
        if requirements.is_empty() && generic.is_empty() && !checkpoint {
            return (generic, settled_edges);
        }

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
                Self::ty_mentions_type_params(&demand.ty, &demand.owner_type_params)
            });
            !demands.is_empty()
        });
        for (owner, demands) in requirements {
            generic.entry(owner).or_default().extend(demands);
        }
        if generic.is_empty() && !checkpoint {
            self.errors.extend(new_errors);
            return (generic, settled_edges);
        }
        let (roots, mut edges) =
            self.partition_generic_instantiation_sites(sites, settled.is_none());
        for (caller, calls) in settled_edges {
            edges.entry(caller).or_default().extend(calls);
        }
        self.retain_generic_requirement_edges(&generic, &mut edges, checkpoint);
        let mut work: VecDeque<PendingInstantiation> = roots.into();
        work.extend(resource_roots);
        self.walk_generic_instantiations(work, &generic, &edges, &mut service, &mut new_errors);
        self.errors.extend(new_errors);
        (generic, edges)
    }

    fn walk_generic_instantiations(
        &mut self,
        mut work: VecDeque<PendingInstantiation>,
        requirements: &GenericDemands,
        edges: &GenericEdges,
        service: &mut TypeFactService,
        new_errors: &mut Vec<TypeError>,
    ) {
        // Polymorphic recursion (`fn f<T>() { g<Vec<T>>() }`)
        // generates an unbounded instantiation chain. Exceeding it is reported,
        // never skipped — see `generic_structural_eq_depth_error`.
        const MAX_INSTANTIATION_DEPTH: u32 = 64;

        let mut relevant = HashMap::new();
        // One bound settles every copy a call owes for a type, so a call
        // reports the first operation that lacks it.
        let mut refused_copies: HashSet<(Span, Option<String>, Ty)> = HashSet::new();
        let mut visited_sites: HashMap<GenericInstantiation, HashSet<(Span, Option<String>)>> =
            HashMap::new();
        while let Some(mut pending) = work.pop_front() {
            let Some((callee, substitution)) =
                self.settle_callee(pending.callee, std::mem::take(&mut pending.substitution))
            else {
                continue;
            };
            pending.callee = callee;
            pending.substitution = substitution;
            if let Some(reason) = pending
                .substitution
                .values()
                .find_map(ty_specialization_bound_violation)
            {
                if pending.depth > MAX_INSTANTIATION_DEPTH {
                    new_errors.push(
                        self.generic_structural_eq_depth_error(&pending, MAX_INSTANTIATION_DEPTH),
                    );
                } else {
                    new_errors.push(self.generic_specialization_limit_error(&pending, &reason));
                }
                continue;
            }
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
            ) {
                continue;
            }
            // Charge each instance once and keep its module-local diagnostic sites.
            if !visited_sites
                .entry(instance)
                .or_default()
                .insert((pending.report_span.clone(), pending.report_module.clone()))
            {
                continue;
            }
            if visited_sites.len() > MAX_INSTANTIATION_COUNT {
                new_errors.push(self.generic_specialization_limit_error(
                    &pending,
                    &format!("exceeded {MAX_INSTANTIATION_COUNT} concrete instantiations"),
                ));
                break;
            }
            if pending.depth > MAX_INSTANTIATION_DEPTH {
                new_errors.push(
                    self.generic_structural_eq_depth_error(&pending, MAX_INSTANTIATION_DEPTH),
                );
                continue;
            }

            for requirement in requirements
                .get(&Some(pending.callee))
                .into_iter()
                .flatten()
            {
                let Some(concrete) =
                    self.instantiate_generic_requirement(requirement, &pending.substitution)
                else {
                    continue;
                };
                if let Some(error) =
                    self.generic_requirement_error(requirement, &concrete, service, Some(&pending))
                {
                    let repeated =
                        matches!(requirement.kind, GenericRequirementKind::ElementCopy { .. })
                            && !refused_copies.insert((
                                pending.report_span.clone(),
                                pending.report_module.clone(),
                                concrete.clone(),
                            ));
                    if !repeated {
                        new_errors.push(error);
                    }
                }
                work.extend(self.resource_close_pending(requirement, &concrete, Some(&pending)));
            }

            work.extend(
                edges
                    .get(&pending.callee)
                    .into_iter()
                    .flatten()
                    .map(|edge| pending.follow_call(edge)),
            );
        }
    }
}

const MAX_INSTANTIATION_COUNT: usize = 1024;
const MAX_INSTANTIATION_TYPE_DEPTH: usize = 64;
const MAX_INSTANTIATION_TYPE_NODES: usize = 1024;

#[expect(
    clippy::too_many_lines,
    reason = "exhaustive match over every Ty variant bounds specialization depth and node count"
)]
fn ty_specialization_bound_violation(ty: &Ty) -> Option<String> {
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
