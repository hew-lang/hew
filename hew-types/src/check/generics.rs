use super::effects::{SendOperand, SendProjection};
use super::types::{AssumedFact, GenericRequirementKind, MethodReceiver};
#[allow(
    clippy::wildcard_imports,
    reason = "submodules mirror the legacy check namespace during the split"
)]
use super::*;
use crate::method_resolution::lookup_method_sig as shared_lookup_method_sig;

/// One method of a trait object's dispatch layout.
#[derive(Clone, Debug)]
pub(super) struct DynLayoutSlot {
    /// Published vtable slot index.
    pub slot: u32,
    /// The trait in the layout's closure that declares this method.
    pub trait_id: crate::DefId,
    /// The trait as diagnostics render it.
    pub trait_spelling: String,
    pub method_name: String,
    pub declaring_trait: crate::DefId,
    /// The trait method declaration this slot dispatches.
    pub method: crate::DefId,
    /// The written bound whose closure first reaches this method; its type
    /// arguments and associated-type bindings substitute the signature.
    pub bound: usize,
    pub receiver: super::DynReceiver,
    pub effect: super::SlotEffect,
}

/// How a method takes its receiver, as the program writes it.
fn receiver_mode(signature: &FnSig) -> &'static str {
    if signature.associated {
        "no receiver"
    } else if signature.consumes_receiver {
        "consume self"
    } else if signature.requires_mutable_receiver {
        "var self"
    } else {
        "self"
    }
}

fn collect_send_operands(
    formal: &Ty,
    param: crate::ParamHead,
    index: usize,
    projection: &mut Vec<SendProjection>,
    operands: &mut Vec<SendOperand>,
) {
    match formal {
        Ty::Named {
            head: crate::TypeHead::Param(id),
            args,
        } if *id == param && args.is_empty() => {
            operands.push(SendOperand::ParameterFromEnd {
                index,
                projection: projection.clone(),
            });
        }
        Ty::Named {
            head: crate::TypeHead::Builtin(crate::BuiltinType::Vec | crate::BuiltinType::Option),
            args,
        } => {
            for ty in args {
                collect_send_operands(ty, param, index, projection, operands);
            }
        }
        Ty::Tuple(fields) => {
            for (field, ty) in fields.iter().enumerate() {
                projection.push(SendProjection::TupleField(field));
                collect_send_operands(ty, param, index, projection, operands);
                projection.pop();
            }
        }
        Ty::Function { ret, .. } | Ty::Closure { ret, .. } => {
            projection.push(SendProjection::CallableReturn);
            collect_send_operands(ret, param, index, projection, operands);
            projection.pop();
        }
        // No value projection is known for this constructor. Its Send status
        // cannot establish the bound on the type argument.
        _ if formal.mentions_type_param(param) && !operands.contains(&SendOperand::Type) => {
            operands.push(SendOperand::Type);
        }
        _ => {}
    }
}

impl Checker {
    pub(super) fn apply_trait_object_bound_substitutions(
        &self,
        sig: &mut FnSig,
        bound: &crate::ty::TraitObjectBound,
    ) {
        let Some(trait_id) = bound.trait_id else {
            return;
        };
        let applied = self.applied_trait_closure(
            &TraitRef {
                trait_id,
                args: bound.args.clone(),
                assoc: Vec::new(),
            },
            None,
        );
        let mut substitutions: HashMap<_, _> = applied
            .iter()
            .flat_map(|bound| {
                self.trait_info(bound.trait_id)
                    .into_iter()
                    .flat_map(|info| info.type_params.iter().copied())
                    .zip(bound.args.iter().cloned())
            })
            .collect();
        let owners: Vec<_> = self.trait_closure(trait_id).into_iter().collect();
        for parameter in &mut sig.params {
            *parameter = parameter
                .map(|ty| substitute_trait_object_bound(ty, &owners, bound, &substitutions));
        }
        sig.return_type =
            substitute_trait_object_bound(&sig.return_type, &owners, bound, &substitutions);
        // Providers are ordinary generic functions with an explicit receiver
        // type argument. Keep that substitution separate from the method's
        // associated-type binding projection, which matches declaration Self.
        for applied_bound in &applied {
            substitutions.insert(
                crate::ParamHead::receiver(applied_bound.trait_id),
                Ty::TraitObject {
                    traits: vec![bound.clone()],
                },
            );
        }
        for provider in sig.param_defaults.iter_mut().flatten() {
            for argument in &mut provider.type_args {
                *argument = substitute_trait_object_bound(argument, &owners, bound, &substitutions);
            }
        }
    }

    pub(super) fn freshen_inner(&self, ty: &Ty, mapping: &mut HashMap<u32, Ty>) -> Ty {
        match ty {
            Ty::Var(v) => {
                let resolved = self.subst.resolve(ty);
                if resolved == *ty {
                    // Unresolved — map to a consistent fresh var
                    mapping
                        .entry(v.0)
                        .or_insert_with(|| Ty::Var(TypeVar::fresh()))
                        .clone()
                } else {
                    // Already resolved — use the concrete type
                    resolved
                }
            }
            _ => ty.map_children(&mut |child| self.freshen_inner(child, mapping)),
        }
    }

    pub(super) fn instantiate_fn_sig_for_call(
        &mut self,
        sig: &FnSig,
        type_args: Option<&[Spanned<TypeExpr>]>,
        span: &Span,
    ) -> (Vec<Ty>, Ty, Vec<Ty>) {
        self.instantiate_fn_sig_for_receiver_call(sig, type_args, span, &[])
    }

    pub(super) fn instantiate_fn_sig_for_receiver_call(
        &mut self,
        sig: &FnSig,
        type_args: Option<&[Spanned<TypeExpr>]>,
        span: &Span,
        receiver_type_args: &[Ty],
    ) -> (Vec<Ty>, Ty, Vec<Ty>) {
        self.instantiate_fn_sig_for_method_call(
            sig,
            type_args,
            span,
            MethodReceiver::TypeArguments(receiver_type_args),
        )
    }

    pub(super) fn instantiate_fn_sig_for_method_call(
        &mut self,
        sig: &FnSig,
        type_args: Option<&[Spanned<TypeExpr>]>,
        span: &Span,
        receiver: MethodReceiver<'_>,
    ) -> (Vec<Ty>, Ty, Vec<Ty>) {
        let (receiver_type_args, impl_arguments) = match receiver {
            MethodReceiver::TypeArguments(args) => (args, &[][..]),
            MethodReceiver::ImplArguments(args) => (&[][..], args),
        };
        let mut params: Vec<_> = sig
            .params
            .iter()
            .map(|parameter| parameter.ty.clone())
            .collect();
        let mut ret = self.subst.resolve(&sig.return_type);
        let mut resolved_type_args = Vec::new();

        let authored_count = sig.type_params.len() - impl_arguments.len();
        if let Some(type_args) =
            type_args.filter(|args| args.len() != authored_count || authored_count == 0)
        {
            let message = crate::error::type_argument_count_message(
                "this function",
                authored_count,
                type_args.len(),
            );
            self.report_error(TypeErrorKind::ArityMismatch, span, message);
        }

        if !sig.type_params.is_empty() {
            resolved_type_args.extend_from_slice(impl_arguments);
            resolved_type_args.extend(
                type_args
                    .into_iter()
                    .flatten()
                    .take(authored_count)
                    .map(|type_arg| self.resolve_type_expr(type_arg)),
            );
            while resolved_type_args.len() < sig.type_params.len() {
                resolved_type_args.push(Ty::Var(TypeVar::fresh()));
            }
            {
                let subst_map: HashMap<crate::ParamHead, Ty> = sig
                    .type_params
                    .iter()
                    .zip(resolved_type_args.iter())
                    .map(|(tp, ta)| (*tp, ta.clone()))
                    .collect();
                params = params
                    .iter()
                    .map(|param| param.substitute_type_params_parallel(&subst_map))
                    .collect();
                ret = ret.substitute_type_params_parallel(&subst_map);
            }
            // Collapse any `Ty::AssocType` carriers whose `base` has now
            // become concrete (e.g. `I::Item` with `I → Counter` and the
            // impl `Counter: Iterator { type Item = i32 }`). Carriers whose
            // base is still abstract pass through unchanged.
            params = params.iter().map(|p| self.project_assoc_types(p)).collect();
            ret = self.project_assoc_types(&ret);
        }

        // For each call, freshen any unresolved type variables in the signature
        // to make generic builtins like println work with different types each call.
        // Use a shared mapping so params and return type share the same fresh vars.
        let mut mapping: HashMap<u32, Ty> = HashMap::new();
        // Receiver arguments already belong to the caller's inference graph.
        // Freshening them would detach `factory().expect(...)` from later
        // constraints on the extracted value.
        let mut receiver_vars = HashSet::new();
        for argument in receiver_type_args.iter().chain(impl_arguments) {
            collect_unresolved_inference_vars(&self.subst.resolve(argument), &mut receiver_vars);
        }
        // A quantified callable generalizes only its own binders. Any free
        // inference variable belongs to its captured environment or an outer
        // monomorphic slot, and must remain shared across invocations.
        if sig.type_params.first().is_some_and(|parameter| {
            parameter.id.declaration_owner().is_some_and(|owner| {
                matches!(
                    self.defs.kind(owner),
                    crate::DeclarationKind::Closure | crate::DeclarationKind::CallableType
                )
            })
        }) {
            for ty in sig
                .params
                .iter()
                .map(|parameter| &parameter.ty)
                .chain(std::iter::once(&sig.return_type))
            {
                collect_unresolved_inference_vars(&self.subst.resolve(ty), &mut receiver_vars);
            }
        }
        mapping.extend(receiver_vars.into_iter().map(|var| (var.0, Ty::Var(var))));

        let freshened_params = params
            .iter()
            .map(|param| self.freshen_inner(param, &mut mapping))
            .collect();
        let freshened_ret = self.freshen_inner(&ret, &mut mapping);

        // Link original type-arg variables to their freshened counterparts so
        // that unification on the freshened params propagates back, allowing
        // enforce_type_param_bounds to resolve concrete types from the args.
        for ta in &resolved_type_args {
            if let Ty::Var(v) = ta {
                if let Some(fresh_ty) = mapping.get(&v.0).filter(|fresh| *fresh != ta) {
                    self.subst.insert(*v, fresh_ty).expect(
                        "freshening an unresolved type variable must not create a substitution cycle",
                    );
                }
            }
        }

        let freshened_ret = self.inferred_call_result(
            sig,
            freshened_ret,
            &resolved_type_args,
            match receiver {
                MethodReceiver::TypeArguments(args) => Some(args),
                MethodReceiver::ImplArguments(_) => None,
            },
            span,
        );
        (freshened_params, freshened_ret, resolved_type_args)
    }

    #[cfg(test)]
    pub(super) fn enforce_type_param_bounds(&mut self, sig: &FnSig, type_args: &[Ty], span: &Span) {
        self.enforce_signature_bounds(sig, type_args, span);
    }

    /// Enforce a signature's bounds on one application's type arguments. A
    /// bound's own arguments and associated-type bindings name the
    /// signature's binders, so they are instantiated with the same arguments.
    pub(super) fn enforce_signature_bounds(&mut self, sig: &FnSig, type_args: &[Ty], span: &Span) {
        let bounds = self.instantiate_bounds(&sig.type_params, &sig.bounds, type_args);
        self.enforce_application_bounds(
            &sig.type_params,
            &bounds,
            type_args,
            span,
            None,
            &sig.params,
        );
    }

    /// Enforce the impl-level bounds on a method call's receiver
    /// (`impl<T, E: Display> Result<T, E>` bounds `E` for `expect`), naming
    /// the method in the diagnostic.
    pub(super) fn enforce_receiver_obligations(
        &mut self,
        sig: &FnSig,
        type_args: &[Ty],
        method: &str,
        owner: &str,
        span: &Span,
    ) {
        let origin = format!("{owner}::{method}");
        // An obligation may name the signature's remaining binders, such as
        // the impl's `T` in a default's `Self = W<T>`; this call fixes them.
        let subst_map: HashMap<crate::ParamHead, Ty> = sig
            .type_params
            .iter()
            .zip(type_args)
            .map(|(parameter, argument)| (*parameter, self.subst.resolve(argument)))
            .collect();
        for obligation in &sig.receiver_obligations {
            let mut bounds = ParamBounds::default();
            bounds.push(obligation.param.id, obligation.bound.clone());
            let bounds = bounds.map_types(|ty| ty.substitute_type_params_parallel(&subst_map));
            let arg = obligation.arg.substitute_type_params_parallel(&subst_map);
            self.enforce_named_type_param_bounds(
                &[obligation.param],
                &bounds,
                std::slice::from_ref(&arg),
                span,
                Some(&origin),
            );
        }
        if let Some(obligation) = &sig.default_supertraits {
            let receiver = obligation.arg.substitute_type_params_parallel(&subst_map);
            let receiver = self.subst.resolve(&receiver);
            let mut bound = obligation.bound.clone();
            for argument in &mut bound.args {
                *argument = self
                    .subst
                    .resolve(&argument.substitute_type_params_parallel(&subst_map));
            }
            self.require_bound_supertraits(&bound, &receiver, span);
        }
    }

    pub(super) fn instantiate_bounds(
        &self,
        type_params: &[crate::ParamHead],
        bounds: &ParamBounds,
        type_args: &[Ty],
    ) -> ParamBounds {
        let subst_map: HashMap<crate::ParamHead, Ty> = type_params
            .iter()
            .zip(type_args.iter())
            .map(|(tp, ta)| (*tp, self.subst.resolve(ta)))
            .collect();
        bounds.map_types(|ty| ty.substitute_type_params_parallel(&subst_map))
    }

    pub(super) fn enforce_head_instantiation_bounds(
        &mut self,
        head: crate::TypeHead,
        type_args: &[Ty],
        span: &Span,
    ) {
        if let Some(nominal) = head.declaration(&self.defs) {
            self.enforce_nominal_instantiation_bounds(nominal, type_args, span);
        }
    }

    /// Enforce the bounds of this nominal declaration on its inferred arguments.
    pub(super) fn enforce_nominal_instantiation_bounds(
        &mut self,
        nominal: crate::NominalId,
        type_args: &[Ty],
        span: &Span,
    ) {
        if type_args.is_empty() {
            return;
        }
        let Some(type_def) = self.type_defs.get(&nominal).cloned() else {
            return;
        };
        if type_def.kind == TypeDefKind::Actor {
            self.record_generic_instantiation_site(
                self.current_callable_declaration(),
                nominal.declaration(),
                type_def
                    .type_params
                    .iter()
                    .copied()
                    .zip(type_args.iter().cloned())
                    .collect(),
                span,
            );
        }
        if type_def.bounds.is_empty() {
            return;
        }
        let resolved_args: Vec<Ty> = type_args
            .iter()
            .map(|arg| self.subst.resolve(arg))
            .collect();
        let dedup_key = (
            nominal,
            resolved_args,
            SpanKey::in_module(span, self.current_module_idx),
        );
        if !self.reported_type_def_bound_violations.insert(dedup_key) {
            return;
        }
        let bounds = self.instantiate_bounds(&type_def.type_params, &type_def.bounds, type_args);
        self.enforce_named_type_param_bounds(&type_def.type_params, &bounds, type_args, span, None);
    }

    /// Bound enforcement over a binder list and its bounds, for a call's or
    /// an instantiation's type arguments.
    pub(super) fn enforce_named_type_param_bounds(
        &mut self,
        type_params: &[crate::ParamHead],
        bounds: &ParamBounds,
        type_args: &[Ty],
        span: &Span,
        required_by: Option<&str>,
    ) {
        self.enforce_application_bounds(type_params, bounds, type_args, span, required_by, &[]);
    }

    fn enforce_application_bounds(
        &mut self,
        type_params: &[crate::ParamHead],
        bounds: &ParamBounds,
        type_args: &[Ty],
        span: &Span,
        required_by: Option<&str>,
        params: &[crate::CallableParameter<Ty>],
    ) {
        for param in self.registry.associated_types.binders(type_params) {
            let param_bounds: Vec<TraitRef> = bounds.of(param.id).cloned().collect();
            if param_bounds.is_empty() {
                continue;
            }
            let type_arg = (type_args.len() >= type_params.len()).then(|| {
                let substitutions = type_params
                    .iter()
                    .copied()
                    .zip(type_args.iter().cloned())
                    .collect();
                self.instantiate_schema_type(&Ty::param(param), &substitutions)
            });
            let Some(type_arg) = type_arg else {
                continue;
            };
            let mut send_operands = Vec::new();
            if param_bounds
                .iter()
                .any(|bound| self.trait_marker(bound.trait_id) == Some(MarkerTrait::Send))
            {
                for (index, formal) in params.iter().rev().enumerate() {
                    collect_send_operands(
                        &self.normalize_for_use(&formal.ty),
                        param,
                        index,
                        &mut Vec::new(),
                        &mut send_operands,
                    );
                }
                if send_operands.is_empty() {
                    send_operands.push(SendOperand::Type);
                }
            }
            let resolved_arg = self.normalize_for_use(&type_arg);
            // Skip bound enforcement for unresolved inference variables: the type
            // is not yet known, so we cannot evaluate the bound.  The parallel
            // output-boundary prune in `validate_call_type_args_output_contract`
            // (admissibility.rs) ensures that any `call_type_args` entry still
            // carrying an inference var after inference settles is excluded from
            // the codegen output, preventing unresolved holes from reaching the
            // codegen backend. `drain_deferred_bound_checks` revisits the
            // deferred entry once post-inference defaulting settles.
            if resolved_arg.has_inference_var()
                || (!self.impls_registered
                    && param_bounds
                        .iter()
                        .any(|bound| self.trait_marker(bound.trait_id) == Some(MarkerTrait::Eq)))
            {
                self.deferred_bound_checks.push(DeferredBoundCheck {
                    owner: self.current_callable_declaration(),
                    type_param: param,
                    bounds: param_bounds,
                    type_arg: type_arg.clone(),
                    span: span.clone(),
                    module_idx: self.current_module_idx,
                    source_module: self.current_module.clone(),
                    send_operands,
                    scope_bounds: self.active_param_bounds(),
                    required_by: required_by.map(str::to_owned),
                });
                continue;
            }
            // Pin a type param that appears only as the associated-type slot of
            // another param's bound (`where I: Iterator<Item = A>`, with `A`
            // absent from every value parameter and the return type). The base
            // param `I` is concrete here, so the projection `I::Item` is known;
            // unifying it into the still-unbound binding target resolves `A` so
            // the call's resolved type args become fully concrete and the
            // monomorphization registry can mint a key for it.
            self.pin_bound_only_trait_arguments(&param_bounds, &resolved_arg);
            self.pin_projection_only_assoc_bindings(&param_bounds, &resolved_arg);
            // A literal's type can still settle on a narrower width, so its
            // bounds are decided with it.
            if resolved_arg.contains_open_literal() {
                self.deferred_bound_checks.push(DeferredBoundCheck {
                    owner: self.current_callable_declaration(),
                    type_param: param,
                    bounds: param_bounds,
                    type_arg,
                    span: span.clone(),
                    module_idx: self.current_module_idx,
                    source_module: self.current_module.clone(),
                    send_operands,
                    scope_bounds: self.active_param_bounds(),
                    required_by: required_by.map(str::to_owned),
                });
                continue;
            }
            let argument = self.bound_argument_span(params, param, span);
            self.report_unsatisfied_type_param_bounds(
                param,
                &param_bounds,
                &resolved_arg,
                (span, &argument),
                required_by,
                &send_operands,
            );
        }
    }

    /// The argument whose type `param` came from, where the call names one.
    fn bound_argument_span(
        &self,
        params: &[crate::CallableParameter<Ty>],
        param: crate::ParamHead,
        call: &Span,
    ) -> Span {
        params
            .iter()
            .position(|formal| Self::ty_mentions_type_params(&formal.ty, &[param]))
            .and_then(|slot| {
                self.bound_argument_spans
                    .iter()
                    .find(|(known, _)| *known == slot)
                    .map(|(_, argument)| argument.clone())
            })
            .unwrap_or_else(|| call.clone())
    }

    pub(super) fn drain_deferred_bound_checks(&mut self) {
        for entry in std::mem::take(&mut self.deferred_bound_checks) {
            let resolved_arg = self
                .subst
                .resolve(&entry.type_arg)
                .materialize_literal_defaults();
            if resolved_arg.has_inference_var() {
                continue;
            }
            let module_idx = std::mem::replace(&mut self.current_module_idx, entry.module_idx);
            let source_module = std::mem::replace(&mut self.current_module, entry.source_module);
            let owner = std::mem::replace(&mut self.checking_declaration, entry.owner);
            self.current_type_param_bounds.push(entry.scope_bounds);
            self.pin_bound_only_trait_arguments(&entry.bounds, &resolved_arg);
            self.report_unsatisfied_type_param_bounds(
                entry.type_param,
                &entry.bounds,
                &resolved_arg,
                (&entry.span, &entry.span),
                entry.required_by.as_deref(),
                &entry.send_operands,
            );
            self.current_type_param_bounds.pop();
            self.checking_declaration = owner;
            self.current_module_idx = module_idx;
            self.current_module = source_module;
        }
    }

    fn missing_bound_message(
        param: crate::ParamHead,
        bound_display: &str,
        resolved_arg: &Ty,
        required_by: Option<&str>,
    ) -> String {
        match required_by {
            Some(origin) => format!(
                "`{origin}` requires `{}: {bound_display}`, but type `{}` does not implement `{bound_display}`",
                param.spelling,
                resolved_arg.user_facing(),
            ),
            None => format!(
                "type `{}` does not implement trait `{bound_display}` required by `{}`",
                resolved_arg.user_facing(),
                param.spelling
            ),
        }
    }

    fn report_unsatisfied_type_param_bounds(
        &mut self,
        param: crate::ParamHead,
        bounds: &[TraitRef],
        resolved_arg: &Ty,
        (span, argument): (&Span, &Span),
        required_by: Option<&str>,
        send_operands: &[SendOperand],
    ) {
        for bound in bounds {
            let marker = self.trait_marker(bound.trait_id);
            // A composite over abstract parameters has no concrete selection
            // yet. Carry its Eq demand through the same instantiation graph as
            // an ordinary comparison. Bare parameters still need their declared
            // bound in the active scope.
            if marker == Some(MarkerTrait::Eq)
                && !matches!(resolved_arg, Ty::Named { args, head: crate::TypeHead::Nominal(_) | crate::TypeHead::Param(_), .. } if args.is_empty())
                && resolved_arg.has_type_parameters()
            {
                self.record_eq_requirement(resolved_arg, span);
                continue;
            }
            if marker == Some(MarkerTrait::Send) && resolved_arg.contains_generator() {
                self.record_send_obligation(resolved_arg, span, send_operands);
                continue;
            }
            self.trait_proof_limit_reached = false;
            let satisfied = self.at_proof_site(span, |checker| {
                checker.prove_at_instances(span, |checker| {
                    checker.type_satisfies_bound(resolved_arg, bound)
                })
            });
            if !satisfied && self.trait_proof_limit_reached {
                continue;
            }
            if satisfied {
                if marker == Some(MarkerTrait::Send) {
                    self.record_send_obligation(resolved_arg, span, send_operands);
                }
                self.prove_supertrait_clone(bound.trait_id, resolved_arg, span);
                self.report_missing_dispatchable_supertrait_impls(
                    param,
                    bound.trait_id,
                    resolved_arg,
                    span,
                );
                self.require_bound_supertraits(bound, resolved_arg, argument);
                self.report_unsatisfied_assoc_type_bindings(param, bound, resolved_arg, span);
                continue;
            }
            if marker == Some(MarkerTrait::Display)
                && required_by.is_none()
                && self.report_uncalled_display_argument(argument, resolved_arg)
            {
                continue;
            }
            let bound_display = self.trait_ref_display(bound);
            let mut msg =
                Self::missing_bound_message(param, &bound_display, resolved_arg, required_by);
            // A Display bound fails because nothing renders the type, so name
            // the impl the program is missing rather than its absent methods.
            // `!` is the type of an expression that never produces a value;
            // no impl can be written for it, and the use never runs.
            let (reason, advice) = self.instant_bound_advice(resolved_arg, bound);
            msg.push_str(&reason);
            let mut suggestions = if !advice.is_empty() {
                advice
            } else if matches!(resolved_arg, Ty::Never) {
                vec![
                    "this value comes from an expression that always leaves, through `return`, \
                     `break`, `continue` or a panic, so this use never runs; give the binding a \
                     type or remove the use"
                        .to_string(),
                ]
            } else if marker == Some(MarkerTrait::Display)
                && self.is_regex_match_object(resolved_arg)
            {
                vec!["render the named fields of the regex match object individually".to_owned()]
            } else if Self::is_abstract_leaf(resolved_arg) {
                vec![Self::add_bound_advice(resolved_arg, &bound_display)]
            } else if required_by.is_some() && marker == Some(MarkerTrait::Display) {
                vec![self.display_clause_advice(resolved_arg, bound)]
            } else if marker == Some(MarkerTrait::Display) {
                vec![self.printing_advice(resolved_arg)]
            } else if marker == Some(MarkerTrait::Serializable) {
                let explanation = self.not_serializable_explanation(resolved_arg);
                if explanation.is_some() {
                    msg = format!("E_NOT_SERIALIZABLE: {msg}");
                }
                explanation.into_iter().collect()
            } else if let Some(advice) =
                matches!(marker, Some(MarkerTrait::Ord | MarkerTrait::PartialOrd))
                    .then(|| self.ordering_advice(resolved_arg))
                    .flatten()
            {
                vec![advice]
            } else {
                self.diagnose_bound_failure_suggestions(resolved_arg, bound)
            };
            if marker == Some(MarkerTrait::Send) {
                self.explain_written_generator(resolved_arg, &mut msg, &mut suggestions);
            }
            let on_alias = self.alias_impls_of_bound(resolved_arg, bound);
            if !on_alias.is_empty() {
                suggestions = on_alias;
            }
            self.report_error_with_suggestions(
                TypeErrorKind::BoundsNotSatisfied,
                span,
                msg,
                suggestions,
            );
        }
    }

    /// A type satisfies a bound through its impl of the bound's trait, which
    /// is accepted whenever the type has an impl of each supertrait at all.
    /// The callee relies on the supertraits too, so each one the type
    /// implements itself must apply to it: now for a concrete type, and at
    /// each instance for one that names the caller's parameters.
    pub(super) fn require_bound_supertraits(&mut self, bound: &TraitRef, ty: &Ty, span: &Span) {
        for (declaring, supertrait) in self.declared_supertraits(bound, ty) {
            if crate::DefTable::as_predicate(supertrait.trait_id).is_some()
                || !self.has_trait_impl(ty, supertrait.trait_id)
            {
                continue;
            }
            if ty.has_type_parameters() || supertrait.args.iter().any(Ty::has_type_parameters) {
                self.record_generic_requirement(
                    GenericRequirementKind::Supertrait {
                        declaring,
                        supertrait,
                    },
                    ty,
                    span,
                );
            } else if let Some(error) =
                self.supertrait_unmet_error(declaring, &supertrait, ty, span)
            {
                self.errors.push(error);
            }
        }
    }

    /// Whether each supertrait `bound` reaches that `ty` has an impl of its
    /// own applies to it, as an impl condition needs: under
    /// `impl<U: Shown> Display for Holder<U>`, `Holder<Wrap<Plain>>` is not
    /// `Display` when `Wrap<Plain>` is not. An instance decides one that names
    /// parameters.
    pub(super) fn declared_supertraits_apply(&mut self, ty: &Ty, bound: &TraitRef) -> bool {
        self.inapplicable_supertrait(ty, bound).is_none()
    }

    /// The first supertrait for which `declared_supertraits_apply` fails.
    pub(super) fn inapplicable_supertrait(
        &mut self,
        ty: &Ty,
        bound: &TraitRef,
    ) -> Option<TraitRef> {
        if ty.has_inference_var() {
            return None;
        }
        self.declared_supertraits(bound, ty)
            .into_iter()
            .find_map(|(declaring, supertrait)| {
                if crate::DefTable::as_predicate(supertrait.trait_id).is_some()
                    || !self.has_trait_impl(ty, supertrait.trait_id)
                {
                    return None;
                }
                if ty.has_type_parameters() || supertrait.args.iter().any(Ty::has_type_parameters) {
                    self.assume(AssumedFact::Supertrait {
                        declaring,
                        supertrait,
                        ty: ty.clone(),
                    });
                    return None;
                }
                (!self.type_satisfies_bound(ty, &supertrait)).then_some(supertrait)
            })
    }

    /// A trait's name qualified by its module, as a type from another module
    /// is: two modules can each declare a `Shown`. A standard trait keeps its
    /// short name.
    fn qualified_trait_name(&self, trait_id: crate::DefId) -> String {
        let path = self.defs.path(trait_id);
        if path.starts_with("std.") {
            self.defs.display(trait_id).to_string()
        } else {
            path.to_string()
        }
    }

    /// Each strict supertrait `bound` reaches for `ty`, with its arguments,
    /// and the trait that lists it.
    fn declared_supertraits(&self, bound: &TraitRef, ty: &Ty) -> Vec<(crate::DefId, TraitRef)> {
        let mut found: Vec<(crate::DefId, TraitRef)> = Vec::new();
        for applied in self.applied_trait_closure(bound, Some(ty)) {
            let parents: Vec<crate::DefId> = self
                .trait_super
                .get(&applied.trait_id)
                .into_iter()
                .flatten()
                .map(|parent| parent.trait_id)
                .collect();
            for parent in self.applied_trait_closure(&applied, Some(ty)) {
                if parents.contains(&parent.trait_id)
                    && !found.iter().any(|(_, known)| *known == parent)
                {
                    found.push((applied.trait_id, parent));
                }
            }
        }
        found
    }

    /// The refusal of a concrete `ty` that satisfies a bound reaching
    /// `supertrait`, which `declaring` lists, but not the impl of
    /// `supertrait` it has.
    pub(super) fn supertrait_unmet_error(
        &mut self,
        declaring: crate::DefId,
        supertrait: &TraitRef,
        ty: &Ty,
        span: &Span,
    ) -> Option<TypeError> {
        if self.type_satisfies_bound(ty, supertrait) {
            return None;
        }
        let shown = ty.user_facing();
        let declaring = self.qualified_trait_name(declaring);
        let supertrait = {
            let short = self.trait_ref_display(supertrait);
            let name = self.defs.display(supertrait.trait_id).to_string();
            short.replacen(&name, &self.qualified_trait_name(supertrait.trait_id), 1)
        };
        Some(
            TypeError::new(
                TypeErrorKind::BoundsNotSatisfied,
                span.clone(),
                format!(
                    "type `{shown}` does not implement `{supertrait}`, which `{declaring}` \
                     requires: `{shown}: {supertrait}` holds only conditionally"
                ),
            )
            .with_suggestion(format!(
                "use a type whose `{supertrait}` impl applies, or bound the impl of \
                 `{declaring}` so that `{shown}: {supertrait}` holds wherever it applies"
            )),
        )
    }

    /// Prove the `Clone` that `declared` extends. An impl of `declared` can
    /// cover a type at arguments that leave the type without a copy.
    fn prove_supertrait_clone(&mut self, declared: crate::DefId, ty: &Ty, span: &Span) {
        let clone = crate::DefTable::predicate(crate::Predicate::Clone);
        if declared == clone || !self.bound_provides(declared, clone) {
            return;
        }
        if ty.has_type_parameters() {
            self.require_clone(ty, span);
        } else if !self.type_satisfies_trait(ty, clone) {
            let shown = ty.user_facing();
            self.report_error(
                TypeErrorKind::BoundsNotSatisfied,
                span,
                format!(
                    "type `{shown}` implements `{}` but not its declared supertrait `Clone`",
                    self.defs.display(declared)
                ),
            );
        }
    }

    pub(super) fn add_bound_advice(leaf: &Ty, bound: &str) -> String {
        format!("add the bound `{}: {bound}`", leaf.user_facing())
    }

    /// How to give `ty` the `Display` that a call's clause requires.
    fn display_clause_advice(&mut self, ty: &Ty, bound: &TraitRef) -> String {
        // An impl that covers the type can lack it only for a part.
        let part = self
            .unmet_impl_condition(ty, bound)
            .map_or_else(|| ty.clone(), |(part, _)| part);
        let bound = self.trait_ref_display(bound);
        if Self::is_abstract_leaf(&part) {
            return Self::add_bound_advice(&part, &bound);
        }
        let shown = part.user_facing();
        format!(
            "implement `{bound}` for `{shown}`, or `impl Error for {shown}` (which requires \
             `{bound}`), or use `handle`/`match` instead"
        )
    }

    fn report_missing_dispatchable_supertrait_impls(
        &mut self,
        param: crate::ParamHead,
        declared: crate::DefId,
        resolved_arg: &Ty,
        span: &Span,
    ) {
        if !self.has_trait_impl(resolved_arg, declared) {
            return;
        }
        let declared_display = self.defs.display(declared).to_string();
        for super_trait in self.trait_closure(declared).into_iter().skip(1) {
            let abstract_methods = self.abstract_method_names_declared_by_trait(super_trait);
            if abstract_methods.is_empty()
                || self.has_trait_impl(resolved_arg, super_trait)
                || self.trait_chain_impl_provides_all_declared_methods(
                    resolved_arg,
                    declared,
                    super_trait,
                    &abstract_methods,
                )
            {
                continue;
            }

            let method_label = if abstract_methods.len() == 1 {
                format!("method `{}`", abstract_methods[0])
            } else {
                format!(
                    "methods {}",
                    abstract_methods
                        .iter()
                        .map(|method| format!("`{method}`"))
                        .collect::<Vec<_>>()
                        .join(", ")
                )
            };
            let super_display = self.defs.display(super_trait).to_string();
            self.report_error(
                TypeErrorKind::BoundsNotSatisfied,
                span,
                format!(
                    "type `{}` implements `{declared_display}` but not its declared supertrait `{super_display}`; \
                     {method_label} (from `{super_display}`) is not callable for `{}` without \
                     `impl {super_display}` for `{}`",
                    resolved_arg.user_facing(),
                    param.spelling,
                    resolved_arg.user_facing(),
                ),
            );
        }
    }

    fn abstract_method_names_declared_by_trait(&self, trait_id: crate::DefId) -> Vec<String> {
        let mut methods: Vec<String> = self
            .trait_info(trait_id)
            .map(|info| {
                info.methods
                    .iter()
                    .filter(|method| method.body.is_none())
                    .map(|method| method.name.to_string())
                    .collect()
            })
            .unwrap_or_default();
        methods.sort();
        methods.dedup();
        methods
    }

    /// Whether impls of `declared` or the traits it extends, for `ty`, write
    /// every one of `methods` that `declaring` declares.
    fn trait_chain_impl_provides_all_declared_methods(
        &self,
        ty: &Ty,
        declared: crate::DefId,
        declaring: crate::DefId,
        methods: &[String],
    ) -> bool {
        let Some(key) = Self::impl_self_key(ty) else {
            return false;
        };
        self.trait_closure(declared).into_iter().any(|impl_trait| {
            self.trait_impl_method_names
                .get(&(key.clone(), impl_trait))
                .is_some_and(|provided| {
                    methods.iter().all(|method| {
                        provided.contains(&Symbol::intern(method))
                            && self.declaring_trait_of(impl_trait, method) == Some(declaring)
                    })
                })
        })
    }

    /// Resolve a type param that a call reaches only through another param's
    /// bound (`fn g<K, X: Keyed<K>>(x: X)`). `X` is known here, so the one
    /// application of `Keyed` it has says what `K` is. Several applications
    /// leave `K` open, and the call then has to name it.
    fn pin_bound_only_trait_arguments(&mut self, bounds: &[TraitRef], resolved_arg: &Ty) {
        for bound in bounds {
            if !bound
                .args
                .iter()
                .any(|argument| self.subst.resolve(argument).has_inference_var())
            {
                continue;
            }
            let applications = self.applied_bound_arguments(resolved_arg, bound);
            let [arguments] = applications.as_slice() else {
                continue;
            };
            for (expected, actual) in bound.args.iter().zip(arguments) {
                if !actual.has_inference_var() {
                    let _ = self.try_unify_with_owner_identity(expected, actual);
                }
            }
        }
    }

    /// Resolve a type param that is reachable only through another param's
    /// associated-type binding (`where I: Iterator<Item = A>`).
    ///
    /// `bounds` are the bounds declared on the base param whose concrete type
    /// is `resolved_arg`. For each binding whose target is still an unbound
    /// inference variable, project the base type's concrete associated type
    /// and unify it into the target. This pins the otherwise free param in
    /// the substitution so the call's resolved type args are fully concrete at
    /// `record_concrete_call_type_args`, which is what lets the
    /// monomorphization registry observe the instantiation.
    ///
    /// Only the unbound case unifies; a binding with a concrete target is left
    /// to `report_unsatisfied_assoc_type_bindings` to validate. The unify is
    /// best-effort — a mismatch is surfaced by the report pass, not here.
    fn pin_projection_only_assoc_bindings(&mut self, bounds: &[TraitRef], resolved_arg: &Ty) {
        for bound in bounds {
            for (assoc_name, expected_ty) in &bound.assoc {
                let expected = self.subst.resolve(expected_ty);
                if !expected.has_inference_var() {
                    continue;
                }
                if !self.type_satisfies_trait(resolved_arg, bound.trait_id) {
                    continue;
                }
                let Some(actual) = self.bound_associated_type(resolved_arg, bound, *assoc_name)
                else {
                    continue;
                };
                let actual = self.subst.resolve(&actual);
                if actual.has_inference_var() {
                    continue;
                }
                let _ = self.try_unify_with_owner_identity(&expected, &actual);
            }
        }
    }

    fn report_unsatisfied_assoc_type_bindings(
        &mut self,
        param: crate::ParamHead,
        bound: &TraitRef,
        resolved_arg: &Ty,
        span: &Span,
    ) {
        if self.bound_associated_types_agree(resolved_arg, bound) {
            return;
        }
        for (assoc_name, expected_ty) in &bound.assoc {
            let actual = self
                .bound_associated_type(resolved_arg, bound, *assoc_name)
                .map(|ty| self.normalize_for_use(&ty).materialize_literal_defaults());
            let expected = self
                .subst
                .resolve(expected_ty)
                .materialize_literal_defaults();
            if expected.has_inference_var()
                || actual
                    .as_ref()
                    .is_some_and(|ty| ty.has_inference_var() || ty == &expected)
            {
                continue;
            }
            let actual = actual.map_or_else(
                || "no binding".to_string(),
                |ty| ty.user_facing().to_string(),
            );
            self.report_error(
                TypeErrorKind::BoundsNotSatisfied,
                span,
                format!(
                    "type `{}` does not satisfy associated type binding \
                     `{}: {}<{assoc_name} = {}>`; found {actual}",
                    resolved_arg.user_facing(),
                    param.spelling,
                    self.defs.display(bound.trait_id),
                    expected.user_facing(),
                ),
            );
        }
    }

    /// Produces the suggestion lines explaining *why* a `BoundsNotSatisfied`
    /// error was raised for a `Ty::Named` type.  Called only after
    /// `type_satisfies_trait_bound` has already returned `false`.
    ///
    /// Returns an empty vec when no specific diagnosis is available (e.g. primitive
    /// types, trait-objects, or unknown traits).  A trait whose shape needs an
    /// explicit impl gets one line saying so.  Otherwise each method that keeps
    /// the type from satisfying the trait gets a line, followed by the impl that
    /// would settle the missing methods and receivers.
    #[allow(
        clippy::too_many_lines,
        reason = "each branch is a distinct failure mode with its own message"
    )]
    pub(super) fn diagnose_bound_failure_suggestions(
        &mut self,
        ty: &Ty,
        bound: &TraitRef,
    ) -> Vec<String> {
        let trait_id = bound.trait_id;
        if let Some((part, condition)) = self.unmet_impl_condition(ty, bound) {
            return vec![format!(
                "`{}` implements `{}` only when `{}: {}`",
                ty.user_facing(),
                self.trait_ref_display(bound),
                part.user_facing(),
                self.trait_ref_display(&condition),
            )];
        }
        let Ty::Named { head, .. } = ty else {
            return vec![];
        };
        if let Some(required) = self
            .applied_trait_closure(bound, Some(ty))
            .into_iter()
            .find(|item| {
                self.arithmetic_trait(item.trait_id) && !self.type_implements_trait_ref(ty, item)
            })
        {
            return vec![format!(
                "write an explicit `impl {} for {}` to supply the operator",
                self.trait_ref_display(&required),
                ty.user_facing()
            )];
        }
        let type_name = Ty::named_head(*head, Vec::new()).user_facing().to_string();
        let Some(trait_info) = self.trait_info(trait_id).cloned() else {
            return vec![];
        };
        let trait_display = self.defs.display(trait_id).to_string();

        // Associated types require an explicit impl alias scope.
        if !trait_info.associated_types.is_empty() {
            return vec![format!(
                "trait `{trait_display}` requires an explicit `impl` declaration \
                 (it declares associated types)"
            )];
        }
        // Generic methods would need per-call substitution.
        if trait_info
            .methods
            .iter()
            .any(|m| m.type_params.as_ref().is_some_and(|tp| !tp.is_empty()))
        {
            return vec![format!(
                "trait `{trait_display}` requires an explicit `impl` declaration \
                 (it has generic methods)"
            )];
        }

        // Also catches unsupported shapes deep in the super-trait chain.
        let Some(methods) = self.collect_structural_methods(trait_id) else {
            return vec![format!(
                "trait `{trait_display}` requires an explicit `impl` declaration \
                 (a super-trait declares associated types or generic methods)"
            )];
        };

        if !self.trait_has_required_method(trait_id) {
            return vec![format!(
                "trait `{trait_display}` has no required methods — add an explicit \
                 `impl {trait_display} for {type_name}` declaration"
            )];
        }

        let applied = self.applied_trait_closure(bound, Some(ty));
        let mut problems: Vec<String> = Vec::new();
        let mut unmet: Vec<crate::DefId> = Vec::new();
        let mut wrong_receivers: Vec<&String> = Vec::new();

        for method_name in &methods {
            let Some((declaring, trait_sig)) =
                self.lookup_trait_method_with_origin(trait_id, method_name)
            else {
                continue;
            };
            let declaring_display = self.defs.display(declaring).to_string();
            let substitutions = applied
                .iter()
                .find(|item| item.trait_id == declaring)
                .map(|item| self.applied_trait_substitutions(item, ty))
                .unwrap_or_default();

            let Some(type_sig) = self.structural_receiver_signature(ty, method_name) else {
                let defaulted = !self
                    .abstract_method_names_declared_by_trait(declaring)
                    .contains(method_name);
                problems.push(if defaulted {
                    format!(
                        "`{type_name}` has no `{method_name}`, which `{declaring_display}` gives \
                         a default"
                    )
                } else {
                    format!(
                        "`{type_name}` has no `{method_name}`, which `{declaring_display}` requires"
                    )
                });
                unmet.push(declaring);
                continue;
            };

            if self
                .method_declaration(ty, method_name, &type_sig)
                .is_none()
            {
                let what = if ty.as_actor_handle().is_some() {
                    "is a message handler"
                } else {
                    "is built in"
                };
                problems.push(format!(
                    "`{type_name}.{method_name}` {what}, which does not satisfy a trait"
                ));
                unmet.push(declaring);
                continue;
            }

            let (required, declared) = (receiver_mode(&trait_sig), receiver_mode(&type_sig));
            if required != declared {
                problems.push(format!(
                    "`{type_name}.{method_name}` takes `{declared}`, but `{declaring_display}` \
                     declares it with `{required}`",
                ));
                wrong_receivers.push(method_name);
                unmet.push(declaring);
            }

            if trait_sig.params.len() != type_sig.params.len() {
                problems.push(format!(
                    "`{type_name}.{method_name}` has {} parameter(s) but trait \
                     `{trait_display}` requires {} — arity mismatch",
                    type_sig.params.len(),
                    trait_sig.params.len(),
                ));
                continue;
            }

            // Return-type mismatch.
            let expected_ret = trait_sig
                .return_type
                .substitute_type_params_parallel(&substitutions);
            if expected_ret != type_sig.return_type {
                problems.push(format!(
                    "`{type_name}.{method_name}` returns `{}` but trait `{trait_display}` \
                     requires `{}` — return-type mismatch",
                    type_sig.return_type.user_facing(),
                    expected_ret.user_facing(),
                ));
            }

            // Per-parameter type mismatch.
            for (i, (trait_param, type_param)) in trait_sig
                .params
                .iter()
                .zip(type_sig.params.iter())
                .enumerate()
            {
                let expected =
                    trait_param.map(|ty| ty.substitute_type_params_parallel(&substitutions));
                if expected == *type_param {
                    continue;
                }
                if expected.ty == type_param.ty {
                    let [declared, required] =
                        [type_param, &expected].map(|parameter| match parameter.ownership {
                            crate::ParameterOwnership::Consume => "consumes",
                            crate::ParameterOwnership::Borrow => "borrows",
                        });
                    problems.push(format!(
                        "`{type_name}.{method_name}` {declared} parameter {} but trait \
                         `{trait_display}` {required} it",
                        i + 1,
                    ));
                } else {
                    problems.push(format!(
                        "`{type_name}.{method_name}` parameter {} has type `{}` but \
                         trait `{trait_display}` requires `{}` — type mismatch",
                        i + 1,
                        type_param.ty.user_facing(),
                        expected.ty.user_facing(),
                    ));
                }
            }
        }

        problems.extend(self.impls_to_write(ty, &applied, &unmet, &wrong_receivers));
        problems
    }

    /// The impls that supply what `unmet` traits still need from `ty`, and what
    /// goes in each. An impl does not see the type's own methods, so those it
    /// covers have to move into it, or be written again where another package
    /// declares them.
    fn impls_to_write(
        &self,
        ty: &Ty,
        applied: &[TraitRef],
        unmet: &[crate::DefId],
        wrong_receivers: &[&String],
    ) -> Vec<String> {
        let listed = |names: &[String]| match names {
            [] => String::new(),
            [only] => only.clone(),
            [rest @ .., last] => format!("{} and {last}", rest.join(", ")),
        };
        let root = self.defs.root_module();
        let mut lines = Vec::new();
        for item in applied {
            let abstract_methods = self.abstract_method_names_declared_by_trait(item.trait_id);
            // An impl of a trait needs one of each super-trait that requires methods.
            let inherited = !abstract_methods.is_empty()
                && !self.has_trait_impl(ty, item.trait_id)
                && unmet
                    .iter()
                    .any(|unmet| self.trait_closure(*unmet).contains(&item.trait_id));
            if !unmet.contains(&item.trait_id) && !inherited {
                continue;
            }
            let Some(info) = self.trait_info(item.trait_id) else {
                continue;
            };
            let (mut moved, mut added, mut corrected) = (Vec::new(), Vec::new(), 0);
            for name in info.methods.iter().map(|method| method.name.to_string()) {
                let editable = self
                    .inherent_impl_method_declaration(ty, &name)
                    .and_then(|declaration| self.defs.module(declaration))
                    .zip(root)
                    .is_some_and(|(module, root)| self.defs.same_package(module, root));
                if editable {
                    corrected += usize::from(wrong_receivers.contains(&&name));
                    moved.push(format!("`{name}`"));
                } else if abstract_methods.contains(&name) {
                    added.push(format!("`{name}`"));
                }
            }
            let header = format!(
                "impl {} for {}",
                self.trait_ref_display(item),
                ty.user_facing()
            );
            let receivers = match corrected {
                0 => "",
                1 => " with the trait's receiver",
                _ => " with the trait's receivers",
            };
            lines.push(match (moved.as_slice(), added.as_slice()) {
                ([], []) => format!("write `{header} {{}}`"),
                ([], _) => format!("write `{header}` with {}", listed(&added)),
                (_, []) => format!(
                    "write `{header}` and move {} into it{receivers}",
                    listed(&moved)
                ),
                _ => format!(
                    "write `{header}`, move {} into it{receivers}, and add {}",
                    listed(&moved),
                    listed(&added)
                ),
            });
        }
        lines
    }

    /// The name of every method `trait_id` and its super-traits declare, which
    /// is what a type declares to satisfy the trait without an `impl`. A
    /// default counts: only an `impl` inherits its body.
    ///
    /// Returns `None` if any trait in the chain has associated types or generic
    /// methods, which disqualifies the whole structural check.
    fn collect_structural_methods(&self, trait_id: crate::DefId) -> Option<Vec<String>> {
        let mut pending = vec![trait_id];
        let mut visited = Vec::new();
        let mut names: Vec<String> = Vec::new();
        while let Some(current) = pending.pop() {
            if visited.contains(&current) {
                continue;
            }
            visited.push(current);
            let info = self.trait_info(current)?;
            // Associated types require an explicit impl alias scope, and
            // generic methods would need per-call substitution.
            if !info.associated_types.is_empty()
                || info
                    .methods
                    .iter()
                    .any(|m| m.type_params.as_ref().is_some_and(|tp| !tp.is_empty()))
            {
                return None;
            }
            for method in &info.methods {
                let name = method.name.to_string();
                if !names.contains(&name) {
                    names.push(name);
                }
            }
            pending.extend(self.trait_supers(current));
        }
        Some(names)
    }

    /// Whether a type can satisfy `trait_id` without an `impl` at all. A trait
    /// with no required method of its own - a marker over its super-traits such
    /// as `trait Error: Display {}`, or one whose methods all carry defaults -
    /// says nothing a type's own methods could show.
    fn trait_has_required_method(&self, trait_id: crate::DefId) -> bool {
        self.trait_info(trait_id)
            .is_some_and(|info| info.methods.iter().any(|method| method.body.is_none()))
    }

    /// What the binders of `applied`'s trait mean for `receiver`: `Self` and
    /// the trait's parameters.
    fn applied_trait_substitutions(
        &self,
        applied: &TraitRef,
        receiver: &Ty,
    ) -> HashMap<crate::ParamHead, Ty> {
        let mut substitutions = HashMap::from([(
            crate::ParamHead::receiver(applied.trait_id),
            receiver.clone(),
        )]);
        if let Some(info) = self.trait_info(applied.trait_id) {
            substitutions.extend(
                info.type_params
                    .iter()
                    .copied()
                    .zip(applied.args.iter().cloned()),
            );
        }
        substitutions
    }

    /// Structural-bounds check for compositional interfaces.
    ///
    /// Returns `true` when **all** methods of the trait **and its super-trait
    /// chain**, defaults included, are present on the concrete type with
    /// compatible signatures. Across the whole chain:
    ///
    /// * **Associated-type guard** — traits that declare associated types (anywhere in
    ///   the super-trait chain) are not handled structurally; an explicit `impl` alias
    ///   scope is required.
    /// * **Generic-method guard** — traits with per-method type parameters (anywhere in
    ///   the chain) are not handled structurally; that would need per-call
    ///   substitution.
    ///
    /// Signature compatibility:
    /// * Same number of non-receiver parameters.
    /// * Each non-receiver parameter type matches after substituting `Self` → concrete type.
    /// * Return type matches after the same substitution.
    ///
    /// `dyn Trait` coercion is handled by `Checker::try_record_dyn_trait_coercion`
    /// in `coerce.rs`, which calls this structural-satisfaction predicate as
    /// part of the fallback path. Vtable static emission itself is owned by
    /// the LLVM emitter; the checker populates `TypeCheckOutput::dyn_trait_coercions`
    /// at every accepted coercion site and rejects non-object-safe traits
    /// (generic methods, `Self`-returning methods) with `E_TRAIT_NOT_OBJECT_SAFE`.
    pub(super) fn type_structurally_satisfies_bound(&mut self, ty: &Ty, bound: &TraitRef) -> bool {
        let trait_id = bound.trait_id;
        let Some(info) = self.trait_info(trait_id) else {
            return false;
        };
        if info.type_params.len() != bound.args.len() || !bound.assoc.is_empty() {
            return false;
        }
        let applied = self.applied_trait_closure(bound, Some(ty));
        // Inherited arithmetic slots require their own nominal proof too.
        if applied.iter().any(|item| {
            self.arithmetic_trait(item.trait_id)
                && (item.trait_id == trait_id || !self.type_implements_trait_ref(ty, item))
        }) {
            return false;
        }
        if !self.trait_has_required_method(trait_id) {
            return false;
        }

        // Returns None if any unsupported shape appears anywhere in the chain.
        let Some(methods) = self.collect_structural_methods(trait_id) else {
            return false;
        };

        // The concrete type, used for Self substitution in trait signatures.
        let concrete_ty = ty.clone();

        let mut fillers = Vec::new();
        for method_name in &methods {
            // Resolve the trait method's expected signature.
            // lookup_trait_method strips the receiver and walks super-traits.
            let Some((declaring, trait_sig)) =
                self.lookup_trait_method_with_origin(trait_id, method_name)
            else {
                return false;
            };

            // Look up the concrete type's method using the shared builtin-aware
            // resolver so imported stdlib stubs cannot shadow intrinsic surfaces.
            let Some(type_sig) = self.structural_receiver_signature(&concrete_ty, method_name)
            else {
                return false;
            };

            if !self.structural_method_receiver_applies(&concrete_ty, &type_sig) {
                return false;
            }
            let Some(declaration) = self.method_declaration(&concrete_ty, method_name, &type_sig)
            else {
                return false;
            };
            // The slot's method declares no type parameters of its own, so a
            // call through the trait supplies none. A method that declares
            // one cannot fill the slot.
            if self
                .impl_method_binders
                .get(&declaration)
                .is_some_and(|binders| !binders.method_params.is_empty())
            {
                return false;
            }

            // A caller through the trait gives up, lends or updates the
            // receiver as the trait says.
            if receiver_mode(&trait_sig) != receiver_mode(&type_sig) {
                return false;
            }

            // Arity check: non-receiver param counts must match.
            if trait_sig.params.len() != type_sig.params.len() {
                return false;
            }

            for applied in applied.iter().filter(|bound| bound.trait_id == declaring) {
                let substitutions = self.applied_trait_substitutions(applied, &concrete_ty);
                // Return-type check (Self → concrete type in trait side).
                let expected_ret = trait_sig
                    .return_type
                    .substitute_type_params_parallel(&substitutions);
                if expected_ret != type_sig.return_type {
                    return false;
                }

                // Per-parameter type check (Self → concrete type in trait side).
                for (trait_param, type_param) in trait_sig.params.iter().zip(type_sig.params.iter())
                {
                    let expected =
                        trait_param.map(|ty| ty.substitute_type_params_parallel(&substitutions));
                    if expected != *type_param {
                        return false;
                    }
                }
                fillers.extend(self.structural_witness(
                    &concrete_ty,
                    applied,
                    method_name,
                    &type_sig,
                ));
            }
        }

        for witness in fillers {
            if !self.structural_witnesses.contains(&witness) {
                self.structural_witnesses.push(witness);
            }
        }
        true
    }

    /// The `impl` block's declaration of `method`, which is what fills a
    /// trait's slot. A method the runtime supplies has no body to call there,
    /// and a `receive fn` has no such declaration: calling that sends a
    /// message and yields a `Result`.
    fn method_declaration(
        &self,
        receiver: &Ty,
        method: &str,
        signature: &FnSig,
    ) -> Option<crate::DefId> {
        signature
            .impl_method
            .as_ref()
            .map(|origin| origin.declaration)
            .or_else(|| self.inherent_impl_method_declaration(receiver, method))
            .filter(|declaration| {
                self.fn_sigs
                    .get(declaration)
                    .is_none_or(|signature| signature.extern_symbol.is_none())
            })
    }

    fn structural_method_receiver_applies(&mut self, receiver: &Ty, sig: &FnSig) -> bool {
        let Some(origin) = &sig.impl_method else {
            return true;
        };
        let args = receiver.impl_receiver_args();
        let Some(mut substitutions) = crate::method_resolution::impl_receiver_substitution(
            &origin.receiver_parameters,
            &origin.receiver_args,
            args,
        ) else {
            return false;
        };
        if let Some((trait_id, _)) = origin.trait_method {
            substitutions.insert(crate::ParamHead::receiver(trait_id), receiver.clone());
        }
        let Some(original) = self.fn_sigs.get(&origin.declaration).cloned() else {
            return false;
        };
        let snapshot = self.subst.snapshot();
        let bounds = original
            .bounds
            .map_types(|ty| ty.substitute_type_params_parallel(&substitutions));
        let applies = if origin.is_inherent {
            true
        } else if let Some(implemented) = self
            .impl_method_binders
            .get(&origin.declaration)
            .and_then(|binders| binders.implemented_trait.clone())
        {
            let implemented = TraitRef {
                trait_id: implemented.trait_id,
                args: implemented
                    .args
                    .iter()
                    .map(|ty| ty.substitute_type_params_parallel(&substitutions))
                    .collect(),
                assoc: implemented
                    .assoc
                    .iter()
                    .map(|(name, ty)| (*name, ty.substitute_type_params_parallel(&substitutions)))
                    .collect(),
            };
            self.type_implements_trait_ref(receiver, &implemented)
        } else {
            false
        } && bounds.iter().all(|(subject, condition)| {
            let Some(argument) = self.impl_bound_subject(*subject, &substitutions, &bounds) else {
                return true;
            };
            self.type_satisfies_bound(&argument, condition)
                && self.bound_associated_types_agree(&argument, condition)
        });
        self.subst.restore(snapshot);
        applies
    }

    #[cfg(test)]
    pub(super) fn type_structurally_satisfies(&mut self, ty: &Ty, trait_id: crate::DefId) -> bool {
        self.type_structurally_satisfies_bound(ty, &TraitRef::bare(trait_id))
    }

    fn structural_receiver_signature(&mut self, receiver: &Ty, method: &str) -> Option<FnSig> {
        match receiver {
            Ty::Named {
                head: crate::TypeHead::Nominal(head),
                args,
            } => self.lookup_named_method_sig(crate::TypeHead::Nominal(*head), args, method),
            _ => {
                shared_lookup_method_sig(&self.defs, &self.type_defs, self.sigs(), receiver, method)
            }
        }
    }

    /// Record the already-checked body and its full application for this slot.
    fn structural_witness(
        &self,
        receiver: &Ty,
        bound: &TraitRef,
        name: &str,
        signature: &FnSig,
    ) -> Option<StructuralWitness> {
        let (declaring_trait, method) = self.trait_method_ids_of(bound.trait_id, name)?;
        let inherent = self.method_declaration(receiver, name, signature)?;
        let self_type = ResolvedTy::from_ty(&receiver.materialize_literal_defaults())
            .ok()?
            .impl_receiver_instance()?;
        let trait_args = bound
            .args
            .iter()
            .map(|ty| ResolvedTy::from_ty(&ty.materialize_literal_defaults()).ok())
            .collect::<Option<_>>()?;
        Some(StructuralWitness {
            declaring_trait,
            self_type,
            trait_args,
            method,
            inherent,
        })
    }

    /// Run `f` with the lexical scope of the module that declared `trait_id`.
    fn in_trait_declaring_scope<R>(
        &mut self,
        trait_id: crate::DefId,
        f: impl FnOnce(&mut Self) -> R,
    ) -> R {
        let Some((module, file)) = self
            .trait_info(trait_id)
            .map(|info| (info.source_module.clone(), info.file_index))
        else {
            return f(self);
        };
        let saved_module = std::mem::replace(&mut self.current_module, module);
        let saved_file = std::mem::replace(&mut self.current_module_idx, file);
        // `Self` in a trait declaration is the trait's receiver binder, never
        // the impl being checked when the lookup happens.
        let saved_self = self.current_self_type.take();
        let result = f(self);
        self.current_self_type = saved_self;
        self.current_module = saved_module;
        self.current_module_idx = saved_file;
        result
    }

    /// Look up a method on a trait, walking super-traits if needed.
    /// Returns a `FnSig` with the receiver filtered out.
    pub(super) fn lookup_trait_method(
        &mut self,
        trait_id: crate::DefId,
        method: &str,
    ) -> Option<FnSig> {
        self.lookup_trait_method_inner(trait_id, method, true)
    }

    /// Look up a method on a trait, optionally keeping the receiver parameter.
    /// `skip_receiver` = true gives the form used by method-call syntax;
    /// `skip_receiver` = false gives the full signature for qualified calls.
    pub(super) fn lookup_trait_method_inner(
        &mut self,
        trait_id: crate::DefId,
        method: &str,
        skip_receiver: bool,
    ) -> Option<FnSig> {
        self.lookup_trait_method_with_origin_inner(trait_id, method, skip_receiver, &mut Vec::new())
            .map(|(_, sig)| sig)
    }

    /// Like `lookup_trait_method` but returns the *declaring* trait alongside
    /// the signature. The declaring trait is the trait whose `trait_defs` entry
    /// directly contains the method (not a supertrait walk result).
    ///
    /// Used by static trait dispatch to distinguish a method declared in trait A
    /// but reached through bound B (where `trait B: A`).
    pub(super) fn lookup_trait_method_with_origin(
        &mut self,
        trait_id: crate::DefId,
        method: &str,
    ) -> Option<(crate::DefId, FnSig)> {
        self.lookup_trait_method_with_origin_inner(trait_id, method, true, &mut Vec::new())
    }

    /// The dispatch layout of a whole trait-object type: every method of
    /// every bound and of the bounds' supertraits, one entry per trait method
    /// declaration.
    ///
    /// Supertraits come before the traits that extend them (post-order
    /// depth-first, bounds in written order), so `dyn Error` publishes
    /// `Display.fmt` first. A method reached through two bounds, such as a
    /// shared supertrait's, occupies one slot. Two traits that each declare
    /// a method of the same name keep separate slots; a call by that name is
    /// ambiguous.
    ///
    /// This is the one slot numbering: the coercion site fills the vtable in
    /// this order and every dispatch site reads its slot from the same list.
    /// A published slot index is the 0-based position; physical MIR alone
    /// places it past the runtime table's prefix.
    ///
    /// A method without a declaration identity cannot be told apart from
    /// another trait's method of the same name, so it is reported at `span`
    /// and no layout is returned.
    pub(super) fn dyn_layout(
        &mut self,
        traits: &[crate::ty::TraitObjectBound],
        span: &Span,
    ) -> Option<Vec<DynLayoutSlot>> {
        let mut layout = Vec::new();
        let mut closure = Vec::new();
        let mut visited = std::collections::HashSet::new();
        for (bound, trait_object_bound) in traits.iter().enumerate() {
            let Some(trait_id) = trait_object_bound.trait_id else {
                continue;
            };
            let pushed = self.push_dyn_layout_trait(
                trait_id,
                bound,
                &mut visited,
                &mut closure,
                &mut layout,
            );
            if let Err(unidentified) = pushed {
                self.report_error(
                    TypeErrorKind::CheckerInvariant,
                    span,
                    format!(
                        "trait method `{unidentified}` has no declaration identity, so \
                         `{}` cannot dispatch it. Report this compiler bug",
                        Ty::TraitObject {
                            traits: traits.to_vec()
                        }
                        .user_facing()
                    ),
                );
                return None;
            }
        }
        if let Err((kind, message)) = self.record_trait_object_layout(traits, closure, &layout) {
            self.report_error(kind, span, message);
            return None;
        }
        Some(layout)
    }

    fn push_dyn_layout_trait(
        &self,
        trait_id: crate::DefId,
        bound: usize,
        visited: &mut std::collections::HashSet<crate::DefId>,
        closure: &mut Vec<crate::DefId>,
        layout: &mut Vec<DynLayoutSlot>,
    ) -> Result<(), String> {
        if !visited.insert(trait_id) {
            return Ok(());
        }
        for super_trait in self.trait_supers(trait_id) {
            self.push_dyn_layout_trait(super_trait, bound, visited, closure, layout)?;
        }
        closure.push(trait_id);
        let Some(info) = self.trait_info(trait_id) else {
            return Ok(());
        };
        let spelling = self.defs.display(trait_id);
        for method in &info.methods {
            let (declaring_trait, method_id) = self
                .trait_method_ids_of(trait_id, method.name.name.as_str())
                .ok_or_else(|| format!("{spelling}.{}", method.name))?;
            if layout.iter().any(|slot| slot.method == method_id) {
                continue;
            }
            let position = u32::try_from(layout.len()).expect("trait-object layout exceeds u32");
            layout.push(DynLayoutSlot {
                slot: position,
                trait_id,
                trait_spelling: spelling.to_string(),
                method_name: method.name.to_string(),
                declaring_trait,
                method: method_id,
                bound,
                receiver: if method.consumes_self {
                    super::DynReceiver::Consume
                } else if method.params.first().is_some_and(|param| param.is_mutable) {
                    super::DynReceiver::BorrowMut
                } else {
                    super::DynReceiver::Borrow
                },
                effect: if method.suspends {
                    super::SlotEffect::Suspends
                } else {
                    super::SlotEffect::Plain
                },
            });
        }
        Ok(())
    }

    /// The layout slot of one trait method declaration, for a dispatch the
    /// language fixes to that method (`Display.fmt` on the entry exit path,
    /// `Index.at` for `[]`). A miss is reported at `span`.
    pub(super) fn dyn_layout_slot_of(
        &mut self,
        traits: &[crate::ty::TraitObjectBound],
        trait_id: crate::DefId,
        method: &str,
        span: &Span,
    ) -> Option<DynLayoutSlot> {
        let method_id = self
            .trait_method_ids_of(trait_id, method)
            .map(|(_, method_id)| method_id);
        let slot = self
            .dyn_layout(traits, span)?
            .into_iter()
            .find(|slot| Some(&slot.method) == method_id.as_ref());
        if slot.is_none() {
            self.report_error(
                TypeErrorKind::BoundsNotSatisfied,
                span,
                format!(
                    "`{}` has no vtable slot for `{}.{method}`",
                    Ty::TraitObject {
                        traits: traits.to_vec()
                    }
                    .user_facing(),
                    self.defs.display(trait_id)
                ),
            );
        }
        slot
    }

    /// Walk `trait_id` and ALL of its (transitive) supertraits, collecting
    /// every trait that DIRECTLY declares a method named `method`. The
    /// returned `Vec` is sorted + deduplicated so repeated bound paths
    /// collapse to a stable set.
    ///
    /// This is the supertrait-aware companion to
    /// `lookup_trait_method_with_origin`, which returns only the first
    /// declaring trait it encounters. Used by the static-dispatch path to
    /// detect supertrait-redeclaration ambiguity: if the same
    /// method name is directly declared by both a trait and one of its
    /// supertraits, a bound `T: SubTrait` reaches the method via two
    /// distinct declaring traits and the call site is ambiguous.
    pub(super) fn collect_all_declaring_traits_for_method(
        &self,
        trait_id: crate::DefId,
        method: &str,
    ) -> Vec<crate::DefId> {
        let mut out: Vec<crate::DefId> = self
            .trait_closure(trait_id)
            .into_iter()
            .filter(|candidate| {
                self.trait_info(*candidate)
                    .is_some_and(|info| info.methods.iter().any(|m| m.name.name.as_str() == method))
            })
            .collect();
        out.sort();
        out.dedup();
        out
    }

    /// `visited` holds the traits already searched, so a cyclic supertrait
    /// hierarchy ends the search instead of recursing without bound.
    fn lookup_trait_method_with_origin_inner(
        &mut self,
        trait_id: crate::DefId,
        method: &str,
        skip_receiver: bool,
        visited: &mut Vec<crate::DefId>,
    ) -> Option<(crate::DefId, FnSig)> {
        if visited.contains(&trait_id) {
            return None;
        }
        visited.push(trait_id);
        // Check the trait's own methods first (direct declaration).
        if let Some(signature) = self.trait_own_method_signature(trait_id, method, skip_receiver) {
            return Some((trait_id, signature));
        }
        // Walk super-traits — propagate origin unchanged from the recursion.
        for super_trait in self.trait_supers(trait_id).collect::<Vec<_>>() {
            if let Some(result) = self.lookup_trait_method_with_origin_inner(
                super_trait,
                method,
                skip_receiver,
                visited,
            ) {
                return Some(result);
            }
        }
        None
    }

    /// The signature of `method` as `trait_id` itself declares it.
    fn trait_own_method_signature(
        &mut self,
        trait_id: crate::DefId,
        method: &str,
        skip_receiver: bool,
    ) -> Option<FnSig> {
        let found_method = self.trait_info(trait_id).and_then(|info| {
            info.methods
                .iter()
                .find(|m| m.name.name.as_str() == method)
                .cloned()
        });
        if let Some(m) = found_method {
            if let Some((_, declaration)) = self.trait_method_ids_of(trait_id, method) {
                if let Some(mut signature) = self.fn_sigs.get(&declaration).cloned() {
                    if !skip_receiver && m.params.first().is_some_and(|param| param.is_receiver) {
                        signature.params.insert(
                            0,
                            crate::CallableParameter {
                                ty: Ty::param(crate::ParamHead::receiver(trait_id)),
                                ownership: crate::ParameterOwnership::from_consume(m.consumes_self),
                            },
                        );
                        signature.param_names.insert(0, "self".to_string());
                        signature.param_defaults.insert(0, None);
                    }
                    return Some(signature);
                }
            }
            let skip = if skip_receiver {
                usize::from(m.params.first().is_some_and(|p| p.is_receiver))
            } else {
                0
            };
            // Activate `Self::Bar` projection so the resolver materializes
            // a `Ty::AssocType` carrier for the trait method's signature.
            let prev_trait_self = self.current_trait_for_self_projection.replace(trait_id);
            // The declaration's types and bounds name what its own module sees.
            let (params, return_type, type_params, bounds) =
                self.in_trait_declaring_scope(trait_id, |checker| {
                    let params: Vec<Ty> = m
                        .params
                        .iter()
                        .skip(skip)
                        .map(|p| checker.resolve_type_expr(&p.ty))
                        .collect();
                    let return_type = m
                        .return_type
                        .as_ref()
                        .map_or(Ty::Unit, |annotation| checker.resolve_type_expr(annotation));
                    let type_params = checker.source_parameter_heads(
                        m.type_params.as_deref().unwrap_or_default(),
                        &m.span,
                    );
                    let bounds = checker.collect_type_param_bounds(
                        m.type_params.as_ref(),
                        m.where_clause.as_ref(),
                        &mut Vec::new(),
                    );
                    (params, return_type, type_params, bounds)
                });
            self.current_trait_for_self_projection = prev_trait_self;
            let param_names: Vec<String> = m
                .params
                .iter()
                .skip(skip)
                .map(|p| p.name.to_string())
                .collect();
            // Propagate `requires_mutable_receiver` from the
            // trait declaration's receiver parameter so the dyn-trait and
            // static-dispatch gates, and any other consumer that reads the
            // substituted `FnSig`, see the flag.
            let requires_mutable_receiver = m
                .params
                .first()
                .is_some_and(|p| p.is_receiver && p.is_mutable);
            return Some(FnSig {
                type_params,
                bounds,
                param_names,
                params: params
                    .into_iter()
                    .zip(m.params.iter().skip(skip))
                    .map(|(ty, parameter)| crate::CallableParameter {
                        ty,
                        ownership: crate::ParameterOwnership::from_consume(parameter.is_consume),
                    })
                    .collect(),
                return_type,
                requires_mutable_receiver,
                consumes_receiver: m.consumes_self,
                associated: !m.params.first().is_some_and(|p| p.is_receiver),
                ..FnSig::default()
            });
        }
        None
    }

    /// The trait and method declarations `trait_id` reaches `method` by.
    pub(in crate::check) fn trait_method_ids_of(
        &self,
        trait_id: crate::DefId,
        method: &str,
    ) -> Option<(crate::DefId, crate::DefId)> {
        self.trait_method_ids_for_key(self.defs.path(trait_id), method)
    }
}

/// Replace a trait's associated types and parameters with the ones a trait
/// object names. The object's own types belong to the code that wrote it, where
/// `Self.Item` can be the enclosing trait's, so they are never rewritten.
fn substitute_trait_object_bound(
    ty: &Ty,
    owners: &[crate::DefId],
    bound: &crate::ty::TraitObjectBound,
    parameters: &HashMap<crate::ParamHead, Ty>,
) -> Ty {
    match ty {
        Ty::AssocType {
            base,
            trait_id,
            assoc_name,
            ..
        } if owners.contains(trait_id)
            && Checker::bare_param(base).is_some_and(crate::ParamHead::is_receiver) =>
        {
            bound
                .assoc_bindings
                .iter()
                .find(|(name, _)| name == assoc_name.as_ref())
                .map_or_else(|| ty.clone(), |(_, binding)| binding.clone())
        }
        Ty::Named {
            head: crate::TypeHead::Param(parameter),
            args,
        } if args.is_empty() => parameters.get(parameter).unwrap_or(ty).clone(),
        _ => ty.map_children_pub(&|child| {
            substitute_trait_object_bound(child, owners, bound, parameters)
        }),
    }
}

// ── machine const-generic arg validation ────────────────────────────────

impl Checker {
    /// Validate a single const-generic argument at a machine
    /// instantiation site.
    ///
    /// Routes the argument expression through the constexpr sub-engine
    /// (`super::const_eval::eval_const_expr`). On success
    /// returns `Some(MachineConstArgValue::Usize(n))`; on failure emits
    /// a typed diagnostic against `self.errors` and returns `None`.
    ///
    /// The `decl_param` argument carries the declaration-side parameter
    /// shape so the function can reject width mismatches (only `usize` is
    /// supported; the parameter lets widening extend without re-threading
    /// callers).
    ///
    /// No source instantiation reaches this helper yet. Revisit the internal
    /// diagnostics when the checker starts accepting machine const arguments.
    #[allow(dead_code, reason = "not yet wired into machine instantiation")]
    pub(super) fn validate_const_param_arg(
        &mut self,
        arg: &Spanned<Expr>,
        decl_param: &super::types::MachineConstParamDecl,
        env: &super::const_eval::ConstEnv,
    ) -> Option<super::types::MachineConstArgValue> {
        match decl_param.ty {
            super::types::MachineConstParamTy::Usize => {}
        }
        match super::const_eval::eval_const_expr(arg, env) {
            Ok(value) => Some(super::types::MachineConstArgValue::Usize(value)),
            // `eval_const_expr` is the machine-`usize` compatibility wrapper
            // and maps these target-typed classes to `Overflow` before they
            // reach this call site. Keep an explicit defensive arm so a future
            // wrapper regression still fails closed with the established
            // const-generic diagnostic rather than changing the machine domain.
            Err(
                super::const_eval::ConstEvalError::Overflow
                | super::const_eval::ConstEvalError::ArithmeticOverflow
                | super::const_eval::ConstEvalError::DivisionByZero
                | super::const_eval::ConstEvalError::OutOfRange,
            ) => {
                self.errors.push(crate::error::TypeError::new(
                    crate::error::TypeErrorKind::CheckerInvariant,
                    arg.1.clone(),
                    format!(
                        "const argument for `{}` overflows usize or uses a negative value. Report this compiler bug",
                        decl_param.name
                    ),
                ));
                None
            }
            Err(super::const_eval::ConstEvalError::UnknownConst(name)) => {
                self.errors.push(crate::error::TypeError::new(
                    crate::error::TypeErrorKind::UndefinedVariable,
                    arg.1.clone(),
                    format!(
                        "const argument for `{}` references unknown const `{}`",
                        decl_param.name, name
                    ),
                ));
                None
            }
            Err(super::const_eval::ConstEvalError::NotConstant) => {
                self.errors.push(crate::error::TypeError::new(
                    crate::error::TypeErrorKind::CheckerInvariant,
                    arg.1.clone(),
                    format!(
                        "const argument for `{}` must be a compile-time integer expression. Report this compiler bug",
                        decl_param.name
                    ),
                ));
                None
            }
        }
    }
}

#[cfg(test)]
mod send_operand_tests {
    use super::{collect_send_operands, SendOperand, SendProjection, Ty};
    use crate::{BuiltinType, ParamHead};

    #[test]
    fn homogeneous_containers_preserve_their_element_operand() {
        let parameter = ParamHead::for_test("T");
        for container in [BuiltinType::Option, BuiltinType::Vec] {
            let mut operands = Vec::new();
            collect_send_operands(
                &Ty::builtin_named(container, vec![Ty::param(parameter)]),
                parameter,
                0,
                &mut Vec::new(),
                &mut operands,
            );
            assert_eq!(
                operands,
                [SendOperand::ParameterFromEnd {
                    index: 0,
                    projection: Vec::new()
                }]
            );
        }
    }

    #[test]
    fn an_opaque_wrapper_cannot_supply_operand_evidence_for_its_type_argument() {
        let parameter = ParamHead::for_test("T");
        let binder = Ty::param(parameter);
        for wrapper in [
            Ty::builtin_named(BuiltinType::Result, vec![Ty::I64, binder.clone()]),
            Ty::user_for_test("Wrapper", vec![binder.clone()]),
            Ty::Array(Box::new(binder.clone()), 2),
            Ty::Slice(Box::new(binder.clone())),
        ] {
            let mut operands = Vec::new();
            collect_send_operands(
                &Ty::Tuple(vec![wrapper, binder.clone()]),
                parameter,
                0,
                &mut Vec::new(),
                &mut operands,
            );
            assert_eq!(
                operands,
                [
                    SendOperand::Type,
                    SendOperand::ParameterFromEnd {
                        index: 0,
                        projection: vec![SendProjection::TupleField(1)],
                    },
                ],
            );
        }
    }
}
