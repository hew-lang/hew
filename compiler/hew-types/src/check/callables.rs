//! Binding-resolved callable construction and invocation contracts.

use super::types::{LaterArguments, PreparedAccess};
use super::{
    Checker, ClosureCaptureFact, Expr, FnSig, HashMap, MarkerTrait, ResolvedTy, ScrutineeRead,
    Span, Spanned, Ty, TypeDefKind, TypeError, TypeErrorKind,
};
use crate::env::TypeEnv;
use crate::{
    CallableCallMode, CallableCapabilities, ClosureCaptureAccess, ClosureCaptureAcquisition,
    ClosureCaptureConsumption,
};
use hew_parser::ast::Ident;

/// The expressions whose value a block or branch can produce.
fn branch_results(expr: &Expr) -> Vec<&Spanned<Expr>> {
    match expr {
        Expr::Block(block) => block.trailing_expr.as_deref().into_iter().collect(),
        Expr::UnsafeBlock(block) => block.trailing_expr.as_deref().into_iter().collect(),
        Expr::If {
            then_block,
            else_block: Some(other),
            ..
        } => vec![&**then_block, &**other],
        Expr::IfLet {
            body,
            else_body: Some(other),
            ..
        } => body
            .trailing_expr
            .as_deref()
            .into_iter()
            .chain([&**other])
            .collect(),
        Expr::Match { arms, .. } => arms.iter().map(|arm| &arm.body).collect(),
        _ => Vec::new(),
    }
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum SnapshotSupport {
    Proven,
    CheckInstance,
    Unavailable,
}

/// Every construct that acquires a binding or operand across a boundary.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum CaptureConstruct {
    Closure,
    MoveClosure,
    ForkOperand { is_place: bool },
    SelectSource { shared: bool },
    ActorSend,
    Generator,
}

impl Checker {
    /// Check structural actor operands after destination and later-call
    /// inference have settled a function value's concrete signature.
    pub(super) fn validate_intrinsic_function_values(
        &mut self,
        types: &HashMap<super::SpanKey, Ty>,
    ) {
        // `direct_call_targets` is a published lookup table; visit it in
        // source order so the refusals below come out deterministically.
        let mut targets: Vec<_> = self.direct_call_targets.iter().collect();
        targets.sort_unstable_by_key(|(key, _)| *key);
        for (key, target) in targets {
            let Some((_, parameters, _)) = types.get(key).and_then(Ty::callable_signature) else {
                continue;
            };
            let operand = match target {
                super::CallTarget::Builtin { endpoint } => {
                    crate::actor_delivery::ActorDeliveryCall::lifecycle_builtin(endpoint)
                        .as_ref()
                        .and_then(super::calls::ActorOperand::lifecycle)
                }
                _ => None,
            }
            .or_else(|| Self::actor_call_operand(target));
            let Some(operand) = operand else {
                continue;
            };
            let name = operand.callee;
            let ty = parameters.get(operand.slot).map(|parameter| &parameter.ty);
            let valid = ty.is_some_and(|ty| {
                if operand.allows_view {
                    ty.addresses_local_actor()
                } else {
                    ty.as_local_actor_ref().is_some()
                }
            });
            let supervisor =
                ty.filter(|ty| valid && operand.observes_exit && self.is_supervisor_handle(ty));
            let mut error = match supervisor {
                Some(ty) => super::calls::supervisor_observation_error(ty, name, key.start..key.end),
                None if valid => continue,
                None => TypeError::new(TypeErrorKind::ActorRequired, key.start..key.end,
                    format!("`{name}` as a function value requires a concrete actor operand. Select an actor parameter type or wrap a direct call in a closure")),
            };
            if let Some(module) = self.expr_type_source_modules.get(key).cloned().flatten() {
                error = error.with_source_module(module);
            }
            self.errors.push(error);
        }
    }

    /// A compiler operation selected per call site has no body to take the
    /// address of: a facade codec by its value type, `shutdown` by its
    /// written labels.
    fn refuse_call_site_operation_value(
        &mut self,
        signature_key: &str,
        target: &super::CallTarget,
        span: &Span,
    ) -> bool {
        let (message, suggestion) = if self.codec_intrinsic(signature_key).is_some() {
            (
                format!("`{signature_key}` is a compiler codec and cannot be used as a value"),
                "call it directly, or wrap the call in a closure",
            )
        } else if matches!(
            target,
            super::CallTarget::Runtime(crate::RuntimeCallFamily::ProcessShutdown { .. })
        ) {
            (
                "`shutdown` takes labelled arguments and cannot be used as a value".to_string(),
                "wrap the call in a closure such as `|| shutdown(within: 5s)`",
            )
        } else {
            return false;
        };
        self.report_error_with_suggestions(
            TypeErrorKind::DirectCallRequired,
            span,
            message,
            vec![suggestion.to_string()],
        );
        true
    }

    /// A function value has one parameter list and C's `...` has none, so
    /// only a direct call can pass and promote variadic arguments.
    fn refuse_variadic_function_value(&mut self, name: &str, span: &Span) {
        self.report_error_with_suggestions(
            TypeErrorKind::DirectCallRequired,
            span,
            format!("variadic extern function `{name}` cannot be used as a value"),
            vec![
                "call it directly, or wrap a call with the arguments you need in a closure"
                    .to_string(),
            ],
        );
    }

    fn record_function_value_application(
        &mut self,
        declaration: crate::DefId,
        parameters: &[crate::ParamHead],
        arguments: &[Ty],
        span: &Span,
    ) {
        self.record_generic_application(
            super::types::GenericCallee::Function { declaration },
            parameters,
            arguments,
            span,
        );
        self.record_concrete_call_type_args(span, arguments);
        if !arguments.is_empty() {
            self.effect_graph.value_uses.insert(
                super::SpanKey::in_module(span, self.current_module_idx),
                declaration,
            );
        }
    }

    /// Instantiate a declaration used as a value through the same signature,
    /// bound and identity authorities as a direct call. Inference can settle
    /// from the destination type or a later invocation of the local binding.
    pub(super) fn instantiate_function_value(
        &mut self,
        declaration: crate::DefId,
        type_args: Option<&[Spanned<hew_parser::ast::TypeExpr>]>,
        span: &Span,
        receiver_args: Option<&[Ty]>,
    ) -> Ty {
        let signature_key = self.callable_spelling(declaration).to_string();
        let target = self.call_target_for_callable(declaration);
        if self.refuse_call_site_operation_value(&signature_key, &target, span) {
            return Ty::Error;
        }
        // Reifying an extern as a callable performs the same authority check
        // as invoking it. An unsafe block may wrap that checked operation in
        // an ordinary callable, as an authored closure can.
        self.require_unsafe(Some(declaration), &signature_key, span);
        self.report_wasm_callable_limit(declaration, span);
        let lifecycle = match &target {
            super::CallTarget::Builtin { endpoint } => {
                crate::actor_delivery::ActorDeliveryCall::lifecycle_builtin(endpoint)
            }
            _ => None,
        };
        let mut sig = self
            .fn_sigs
            .get(&declaration)
            .cloned()
            .unwrap_or_else(|| panic!("function value `{signature_key}` has a signature"));
        // Structural actor builtins prove their operand after contextual
        // inference. Each value needs its own inference variable, as each
        // direct lifecycle or observation call already has.
        if lifecycle.is_some() || Self::actor_call_operand(&target).is_some() {
            for parameter in &mut sig.params {
                if matches!(parameter.ty, Ty::Var(_)) {
                    parameter.ty = Ty::Var(crate::ty::TypeVar::fresh());
                }
            }
        }
        if sig.variadic {
            self.refuse_variadic_function_value(&signature_key, span);
            return Ty::Error;
        }
        if sig.consumes_receiver {
            self.report_error_with_suggestions(
                TypeErrorKind::DirectCallRequired,
                span,
                "a consuming receiver method requires an explicit receiver invocation".to_string(),
                vec![
                    "call the method on its receiver or wrap the call in a consuming closure"
                        .to_string(),
                ],
            );
            return Ty::Error;
        }
        let declaration_params = sig.type_params.clone();
        let Some((sig, mut arguments)) =
            self.instantiate_function_value_receiver(sig, receiver_args, &signature_key, span)
        else {
            return Ty::Error;
        };
        let (params, ret, method_arguments) =
            self.instantiate_fn_sig_for_receiver_call(&sig, type_args, span, &arguments);
        let params = params
            .into_iter()
            .zip(&sig.params)
            .map(|(ty, parameter)| crate::CallableParameter {
                ty,
                ownership: parameter.ownership,
            })
            .collect();
        self.enforce_signature_bounds(&sig, &method_arguments, span);
        arguments.extend(method_arguments);
        self.record_function_value_application(declaration, &declaration_params, &arguments, span);
        let key = super::SpanKey::in_module(span, self.current_module_idx);
        if let Some(operation) = &lifecycle {
            self.actor_delivery_calls
                .insert(key.clone(), operation.clone());
        }
        self.function_values.insert(key, declaration);
        self.record_direct_call_target(span, target.clone());
        // A declaration with a checked body keeps its identity so calls through
        // the value inherit the body's effect; every other target has a static
        // contract and is already a plain function type.
        match target {
            super::CallTarget::User(id) | super::CallTarget::ImplMethod(id) => Ty::Closure {
                capabilities: CallableCapabilities::FUNCTION_ITEM,
                params,
                ret: Box::new(ret),
                captures: Vec::new(),
                identity: super::effects::EffectBody::Declaration(id),
            },
            target => Ty::Function {
                capabilities: CallableCapabilities {
                    wait: crate::CallableWait::inferred(
                        self.extern_table.is_offload(declaration)
                            || self.effect_graph.builtin_suspensions.contains(&target)
                            || lifecycle.is_some_and(|operation| operation.lifecycle_suspends())
                            || matches!(
                                target,
                                super::CallTarget::Runtime(
                                    crate::RuntimeCallFamily::ActorLink
                                        | crate::RuntimeCallFamily::ActorMonitor
                                )
                            )
                            || matches!(&target, super::CallTarget::Runtime(family)
                            if family.is_async_suspending().is_some()),
                    ),
                    ..CallableCapabilities::FUNCTION_ITEM
                },
                params,
                ret: Box::new(self.extern_table.call_result(declaration, ret)),
            },
        }
    }

    /// Resolve the enclosing impl independently of the associated function's
    /// own parameters. Both groups belong to the emitted monomorphization.
    fn instantiate_function_value_receiver(
        &mut self,
        mut sig: FnSig,
        receiver_args: Option<&[Ty]>,
        signature_key: &str,
        span: &Span,
    ) -> Option<(FnSig, Vec<Ty>)> {
        let mut arguments = Vec::new();
        if let Some(method) = sig.impl_method.as_ref().filter(|_| sig.associated) {
            let owner = match receiver_args {
                Some(args) => {
                    let Some(owner) = crate::method_resolution::impl_receiver_substitution(
                        &method.receiver_parameters,
                        &method.receiver_args,
                        args,
                    ) else {
                        self.report_error(
                            TypeErrorKind::CallableTypeArguments,
                            span,
                            format!("the supplied type arguments do not select `{signature_key}`. Use the receiver types declared by the impl"),
                        );
                        return None;
                    };
                    owner
                }
                None => method
                    .receiver_parameters
                    .iter()
                    .map(|parameter| (*parameter, Ty::Var(crate::ty::TypeVar::fresh())))
                    .collect(),
            };
            arguments.extend(
                method
                    .receiver_parameters
                    .iter()
                    .map(|parameter| owner[parameter].clone()),
            );
            let method_name = method.name.clone();
            let receiver_name = method.receiver.map(|id| self.defs.path(id).to_string());
            // An inferred return may still be stored as the declaration's
            // inference variable when the owner becomes concrete.
            sig.return_type = self.subst.resolve(&sig.return_type);
            sig = crate::method_resolution::apply_method_receiver_substitution(sig, &owner);
            if let Some(receiver_name) = receiver_name {
                self.enforce_receiver_obligations(&sig, &[], &method_name, &receiver_name, span);
            }
        }
        Some((sig, arguments))
    }

    /// Whether a value of this type has exactly one owner, so reading it out
    /// of a place is a transfer rather than a copy. The single class-fact
    /// authority SIR's own take/copy decision reads.
    pub(super) fn place_read_transfers_ownership(&self, ty: &Ty) -> bool {
        self.clone_kind(ty) == Some(crate::type_facts::CloneKind::None)
    }

    /// How a `ty` is copied, or `None` when that depends on a type parameter
    /// or the type is unresolved.
    fn clone_kind(&self, ty: &Ty) -> Option<crate::type_facts::CloneKind> {
        let resolved = ResolvedTy::from_ty(&ty.materialize_literal_defaults()).ok()?;
        let declarations = self.class_declarations();
        let context = crate::value_class::ClassContext::new(&declarations);
        crate::value_class::classify_ty(&resolved, &context)
            .ok()
            .map(|(_, clone)| clone)
    }

    /// Record a value transfer using the shared clone classification.
    /// SIR authors the actual transfer; the checker uses the same class facts
    /// to determine capture capabilities and reject later source uses.
    pub(super) fn record_value_transfer(&mut self, expr: &Expr, span: &Span) {
        let key = super::SpanKey::in_module(span, self.current_module_idx);
        self.note_generator_value_taken(&key);
        let Some(ty) = self.expr_types.get(&key).map(|ty| self.subst.resolve(ty)) else {
            return;
        };
        self.record_typed_value_transfer(expr, span, &ty);
    }

    /// Projected callable receivers already have a resolved type even when
    /// their field access was resolved directly rather than synthesized alone.
    fn record_typed_value_transfer(&mut self, expr: &Expr, span: &Span, ty: &Ty) {
        if self.place_read_transfers_ownership(ty) || self.close_receiver_handle_transfer(expr) {
            self.mark_expr_moved(expr, span);
        }
        self.consume_captured_operand(expr, span, ty);
    }

    /// Record that this closure body takes a `ty` out of the capture `expr`
    /// names.
    pub(super) fn consume_captured_operand(&mut self, expr: &Expr, span: &Span, ty: &Ty) {
        let binding = self
            .expr_place(expr)
            .and_then(|(root, _)| self.env.lookup_ref(root))
            .map(|binding| binding.id);
        if let Some(binding) = binding {
            self.consume_capture(binding, ty, span);
        }
    }

    /// The one check for a closure body that takes a value out of a capture.
    /// Every form that does asks it: a transferred operand, a pattern, a
    /// recovery, a spawn key and a record update.
    ///
    /// A type with no copy leaves nothing for another call, so the closure
    /// gives the capture up. A type parameter decides that for each instance,
    /// which [`Self::settle_capture_takes`] handles once the body is checked.
    ///
    /// A name an arm bound out of a captured enum stays in the capture until
    /// the body takes it, so reading it leaves the closure repeatable.
    fn consume_capture(&mut self, binding: crate::env::TypeBindingId, ty: &Ty, span: &Span) {
        if !self.is_kept_place(binding) {
            return;
        }
        let ty = self.subst.resolve(ty);
        let clone = self.clone_kind(&ty);
        if clone.is_some_and(|clone| clone != crate::type_facts::CloneKind::None) {
            return;
        }
        if clone.is_some() {
            self.take_capture(binding, span);
        } else {
            let site = self.capture_take_site(binding, span);
            let binding = self.give_up_payload(binding, span);
            if self.is_capture_binding(binding) {
                self.capture_takes.push(super::types::CaptureTake {
                    binding,
                    ty,
                    span: span.clone(),
                    site,
                });
            }
        }
    }

    /// Give up `binding`'s value whatever its type leaves behind.
    fn take_capture(&mut self, binding: crate::env::TypeBindingId, span: &Span) {
        let site = self.capture_take_site(binding, span);
        let binding = self.give_up_payload(binding, span);
        self.env.mark_capture_consumed(binding);
        if let Some(site) = site {
            self.env.note_capture_take(binding, site);
        }
    }

    /// The name `binding` that a closure body takes at `span`.
    fn capture_take_site(
        &mut self,
        binding: crate::env::TypeBindingId,
        span: &Span,
    ) -> Option<crate::env::CaptureTakeSite> {
        let (name, ty) = self.env.named_binding(binding)?;
        let ty = self.subst.resolve(&ty);
        let clone = crate::DefTable::predicate(crate::Predicate::Clone);
        let cloneable = self.type_implements_trait_ref(&ty, &super::types::TraitRef::bare(clone));
        Some(crate::env::CaptureTakeSite {
            name,
            ty,
            span: span.clone(),
            cloneable,
        })
    }

    /// Whether `binding` outlives this body: a capture, an actor state field,
    /// or a name an arm bound out of an enum in one. The body takes it only
    /// where it gives it away.
    pub(super) fn is_kept_place(&self, binding: crate::env::TypeBindingId) -> bool {
        self.is_kept_by_closure(binding) || self.actor_field_binding_ids.contains_key(&binding)
    }

    /// Whether the environment holds `binding`, or an arm lent it. A body owns
    /// its actor's state fields as it does its locals.
    fn is_kept_by_closure(&self, binding: crate::env::TypeBindingId) -> bool {
        self.is_capture_binding(binding) || self.lent_payloads.contains_key(&binding)
    }

    /// Take the enum an arm bound `binding` out of, since the body gives
    /// `binding` away: the arm owns the payload, and every owner up to the
    /// capture is moved. Returns the binding at the end of that chain, which
    /// is `binding` itself when no arm lent it.
    fn give_up_payload(
        &mut self,
        mut binding: crate::env::TypeBindingId,
        span: &Span,
    ) -> crate::env::TypeBindingId {
        // Every owner up the chain is emptied by the move of this one value.
        let site = self.capture_take_site(binding, span);
        // A nested closure owns the names it captured.
        while !self.is_capture_binding(binding) {
            let Some(lent) = self.lent_payloads.get(&binding).cloned() else {
                break;
            };
            self.take_lending_arm(&lent, site.clone());
            binding = lent.owner;
        }
        binding
    }

    /// The arm that lends out of `lent` owns the payload instead, since its body
    /// gives part of it away at `site`.
    fn take_lending_arm(
        &mut self,
        lent: &super::types::LentPayload,
        site: Option<crate::env::CaptureTakeSite>,
    ) {
        for leaf in &lent.leaves {
            if let Some(read) = self.pattern_reads.get_mut(leaf) {
                *read = ScrutineeRead::Take;
            }
            if let Some(arm) = self.pending_pattern_resolutions.get_mut(leaf) {
                if arm.scrutinee_read == ScrutineeRead::Borrow {
                    arm.scrutinee_read = ScrutineeRead::Take;
                }
            }
        }
        if let (Some((path, arm)), Some(site)) = (&lent.place, site) {
            if self.place_read_transfers_ownership(&lent.ty) {
                self.env.take_lent_place(lent.owner, path, *arm, site);
            }
        }
    }

    /// Changing the place `root.path` at `span` ends what an arm reads out of
    /// it, so an arm whose names hold a value with no copy takes it first.
    pub(super) fn take_changed_place(&mut self, root: Ident, path: &[String], span: &Span) {
        let Some(binding) = self.env.lookup_ref(root) else {
            return;
        };
        let owner = binding.id;
        for lent in self.env.places_lent_here(binding) {
            if crate::env::place_conflict(&lent.path, path).is_none() {
                continue;
            }
            let holder = self
                .lent_payloads
                .iter()
                .filter(|(_, payload)| payload.owner == owner)
                .filter(|(_, payload)| {
                    payload
                        .place
                        .as_ref()
                        .is_some_and(|(_, arm)| *arm == lent.arm)
                })
                .filter_map(|(name, _)| self.env.binding_by_id(*name))
                .filter(|binding| self.binder_may_own(&binding.ty))
                .min_by_key(|binding| binding.id.0)
                .map(|binding| binding.id);
            if let Some(holder) = holder {
                self.take_capture(holder, span);
            }
        }
    }

    /// Mark the place `path` of `owner` moved; an empty path is the whole.
    pub(super) fn move_owned_place(
        &mut self,
        owner: crate::env::TypeBindingId,
        path: crate::env::PlacePath,
        span: &Span,
    ) {
        self.give_up_payload(owner, span);
        self.env.move_by_id(owner, path, span.clone());
    }

    pub(super) fn give_up_payload_named(&mut self, root: Ident, span: &Span) {
        if let Some(binding) = self.env.lookup_ref(root).map(|binding| binding.id) {
            self.give_up_payload(binding, span);
        }
    }

    /// Settle the takes whose copy a type parameter decides. A closure that
    /// runs at most once gives its captures up and needs no copy. One that can
    /// run again owes a copy at each instantiation of the enclosing body.
    pub(super) fn settle_capture_takes(
        &mut self,
        captures: &mut [ClosureCaptureFact],
        takes: Vec<super::types::CaptureTake>,
        runs_once: bool,
        owner: Option<crate::DefId>,
    ) {
        let once = runs_once
            || captures
                .iter()
                .any(|fact| fact.consumption == ClosureCaptureConsumption::Consumed)
            || takes
                .iter()
                .any(|take| self.place_read_transfers_ownership(&self.subst.resolve(&take.ty)));
        let mut owed: Vec<(crate::env::TypeBindingId, Ty)> = Vec::new();
        for take in takes {
            let Some(fact) = captures
                .iter_mut()
                .find(|fact| fact.binding_id == take.binding)
            else {
                continue;
            };
            if once {
                fact.consumption = ClosureCaptureConsumption::Consumed;
                fact.taken = fact.taken.take().or(take.site);
                continue;
            }
            let demand = (take.binding, take.ty);
            if owed.contains(&demand) {
                continue;
            }
            let bounded = self.promises_copy(&demand.1);
            self.record_owned_generic_requirement(
                owner,
                super::types::GenericRequirementKind::CaptureCopy {
                    name: fact.name.clone(),
                    bounded,
                },
                &demand.1,
                &take.span,
            );
            owed.push(demand);
        }
    }

    /// Aliases of affine loans keep the original owner in the binding flow.
    pub(super) fn reads_affine_loan(&self, expr: &Expr, span: &Span) -> bool {
        let key = super::SpanKey::in_module(span, self.current_module_idx);
        let Some(ty) = self.expr_types.get(&key).map(|ty| self.subst.resolve(ty)) else {
            return false;
        };
        if !self.place_read_transfers_ownership(&ty) {
            return false;
        }
        if self.borrowed_element_index_reads.contains(&key)
            || self.borrowed_element_option_reads.contains(&key)
        {
            return true;
        }
        // A callable join produces a value with the common invocation and
        // copy guarantees. Inheriting a parameter loan from one arm would
        // suppress the joined value's own move on a consuming invocation.
        if matches!(
            expr,
            Expr::If { .. } | Expr::IfLet { .. } | Expr::Match { .. }
        ) && ty.callable_signature().is_some()
        {
            return false;
        }
        // A write through an alias still requires ownership on every path.
        let loan = |value: &Spanned<Expr>| {
            hew_parser::stack::ensure_sufficient_stack(|| {
                self.reads_affine_loan(&value.0, &value.1)
            })
        };
        let Some((root, path)) = self.expr_place(expr) else {
            return match expr {
                Expr::FieldAccess { object, .. } => loan(object),
                _ => branch_results(expr).into_iter().any(loan),
            };
        };
        let Some(binding) = self.env.lookup_ref(root) else {
            return false;
        };
        !self.tracks_place_transfer(root, &path)
            || path.first().is_some_and(|field| {
                crate::ResolvedTy::from_ty(&self.subst.resolve(&binding.ty))
                    .is_ok_and(|ty| crate::actor_protocol::is_interceptor_view(&ty, field))
            })
    }

    /// Bind a pattern against its scrutinee. A loan stays in its owner and
    /// lends its contents to the binders, whose reads leave the owner intact.
    ///
    /// An enum held in a place is borrowed to test it: the pattern's own
    /// variant node takes the place only when it binds a payload by value.
    pub(super) fn bind_scrutinee_pattern(
        &mut self,
        pattern: &Spanned<hew_parser::ast::Pattern>,
        ty: &Ty,
        is_mutable: bool,
        place: Option<(hew_parser::ast::Ident, crate::env::PlacePath)>,
        loan: bool,
    ) {
        if place.is_some() && self.borrows_variant_place(ty) {
            self.mark_arm_reads(&pattern.0, &pattern.1, ScrutineeRead::Borrow);
        }
        // A binder over a kept place takes its own part out of it; what the
        // pattern leaves out stays. A machine step matches a staged copy. An
        // enum lends its payload until the arm gives it away.
        let kept = place
            .as_ref()
            .and_then(|(root, _)| self.env.lookup_ref(*root))
            .map(|binding| binding.id)
            .filter(|binding| self.is_kept_place(*binding))
            .filter(|_| !self.is_machine_ty(ty));
        let lent = kept
            .filter(|_| self.is_variant_ty(&self.subst.resolve(ty)))
            .and_then(|owner| {
                let (root, path) = place.clone()?;
                let path = self.tracks_partial_transfer(root, &path).then_some(path);
                Some(super::types::LentPayload {
                    owner,
                    place: path.map(|path| (path.clone(), self.env.lend_place(owner, path))),
                    ty: self.subst.resolve(ty),
                    leaves: self.arm_leaves(&pattern.0, &pattern.1),
                })
            });
        // An actor state field binds a tuple or record as a local does.
        let capture = kept.filter(|kept| lent.is_some() || self.is_kept_by_closure(*kept));
        let borrowed_place = capture.is_none()
            && place
                .as_ref()
                .is_some_and(|(root, path)| !self.owns_scrutinee_place(*root, path));
        let before: rustc_hash::FxHashSet<_> = if loan || borrowed_place || capture.is_some() {
            self.env
                .current_scope_bindings()
                .map(|(_, id)| id)
                .collect()
        } else {
            rustc_hash::FxHashSet::default()
        };
        self.pattern_place = if loan || borrowed_place || lent.is_some() {
            None
        } else {
            place
        };
        let outer = self.opened_owner.take();
        self.bind_pattern(&pattern.0, ty, is_mutable, &pattern.1);
        // The scrutinee itself is taken before any arm (`record_scrutinee_take`).
        let opened =
            std::mem::replace(&mut self.opened_owner, outer).filter(|opened| *opened != pattern.1);
        self.pattern_place = None;
        if let Some(owner) = capture {
            let bound: Vec<_> = self
                .env
                .current_scope_bindings()
                .filter(|(_, id)| !before.contains(id))
                .filter_map(|(_, id)| self.env.binding_by_id(id))
                .map(|binding| {
                    let span = binding
                        .def_span
                        .clone()
                        .unwrap_or_else(|| pattern.1.clone());
                    (binding.id, binding.ty.clone(), span)
                })
                .collect();
            for (name, ty, span) in bound {
                match &lent {
                    Some(lent) => {
                        self.lent_payloads.insert(name, lent.clone());
                    }
                    None => self.consume_capture(owner, &ty, &span),
                }
            }
            if let Some(opened) = opened {
                if let Some(lent) = &lent {
                    let site = self.capture_take_site(owner, &opened);
                    self.take_lending_arm(lent, site);
                }
                self.take_capture(owner, &opened);
            }
        }
        if !loan && !borrowed_place {
            return;
        }
        let loans: Vec<_> = self
            .env
            .current_scope_bindings()
            .filter(|(_, id)| !before.contains(id))
            .filter(|(_, id)| {
                self.env.binding_by_id(*id).is_some_and(|binding| {
                    self.place_read_transfers_ownership(&self.subst.resolve(&binding.ty))
                })
            })
            .map(|(name, _)| name)
            .collect();
        for name in loans {
            self.env.set_borrowed_value(name, true);
        }
    }

    /// Whether a pattern that opens a `ty` takes the whole value: it has no
    /// copy, its fields are not places of their own, and it is not an enum. A
    /// machine with no copy is refused where a step stages it, naming the
    /// payload at fault; its generated step matches the staged copy.
    pub(super) fn pattern_takes_whole(&self, ty: &Ty) -> bool {
        self.place_read_transfers_ownership(ty)
            && !self.has_independent_fields(ty)
            && !self.is_variant_ty(ty)
            && !self.is_machine_ty(ty)
    }

    /// A pattern over a value kept whole that is not an enum - a resource or
    /// another record whose fields are not places of their own - takes the
    /// value out of the place it names once, before any arm, since the
    /// pattern takes it apart. A tuple or plain record is read in place and
    /// gives up only the fields its binders take, and an enum is borrowed to
    /// test it (`bind_scrutinee_pattern`). A scrutinee read through a loan
    /// gives up nothing: a collection element, a borrowed parameter or
    /// receiver, an actor state field or a closure capture. Nor does one no
    /// arm looks into: `_` leaves the value where it is.
    pub(super) fn record_scrutinee_take<'pattern>(
        &mut self,
        scrutinee: &Spanned<Expr>,
        ty: &Ty,
        loan: bool,
        patterns: impl IntoIterator<Item = &'pattern Spanned<hew_parser::ast::Pattern>>,
    ) {
        if loan
            || patterns
                .into_iter()
                .all(|(pattern, _)| matches!(pattern, hew_parser::ast::Pattern::Wildcard))
        {
            return;
        }
        let Some((root, path)) = self.expr_place(&scrutinee.0) else {
            return;
        };
        let ty = self.subst.resolve(ty);
        if !self.pattern_takes_whole(&ty) {
            return;
        }
        // A closure that takes a capture owns it: a later use of the capture,
        // in the next pass of a loop too, finds it moved.
        let kept = self
            .env
            .lookup_ref(root)
            .map(|binding| binding.id)
            .filter(|binding| self.is_kept_place(*binding));
        if let Some(binding) = kept {
            self.consume_capture(binding, &ty, &scrutinee.1);
        } else if !self.owns_scrutinee_place(root, &path) {
            return;
        }
        if path.is_empty() {
            self.move_binding(root, &scrutinee.1);
        } else {
            self.move_place(root, path, &scrutinee.1);
        }
    }

    /// Whether `ty` is an enum: `Option`, `Result` or a declared enum. A
    /// machine is not one: a step matches the staged copy it works on.
    pub(super) fn is_variant_ty(&self, ty: &Ty) -> bool {
        ty.as_option().is_some()
            || ty.as_result().is_some()
            || (!self.is_machine_ty(ty)
                && self
                    .ty_type_def(ty)
                    .is_some_and(|definition| definition.kind == TypeDefKind::Enum))
    }

    fn is_machine_ty(&self, ty: &Ty) -> bool {
        ty.head()
            .and_then(crate::TypeHead::nominal)
            .is_some_and(|nominal| {
                self.defs.kind(nominal.declaration()) == crate::DeclarationKind::Machine
            })
    }

    /// Whether a match over an enum in a place borrows that place: when
    /// reading it could transfer ownership, in this body or in an
    /// instantiation of it. An enum with a copy is read whole as before.
    fn borrows_variant_place(&self, ty: &Ty) -> bool {
        let ty = self.subst.resolve(ty);
        self.is_variant_ty(&ty)
            && (self.place_read_transfers_ownership(&ty) || ty.has_type_parameters())
    }

    /// Whether a value of `ty` bound out of a payload may own it: it has no
    /// copy here, or in some instantiation of this body.
    pub(super) fn binder_may_own(&self, ty: &Ty) -> bool {
        let ty = self.subst.resolve(ty);
        self.place_read_transfers_ownership(&ty) || ty.has_type_parameters()
    }

    /// Whether this body owns the place `root.path` names, so an arm may take
    /// it: not a borrowed receiver or parameter or a closure capture. Over
    /// those the arm's names read through the loan. An actor state field is
    /// owned by its handler like a local; a take leaves it empty
    /// until the arm refills it.
    pub(super) fn owns_scrutinee_place(
        &self,
        root: hew_parser::ast::Ident,
        path: &[String],
    ) -> bool {
        let Some(binding) = self.env.lookup_ref(root) else {
            return false;
        };
        let borrowed_receiver = binding.is_receiver()
            && !binding.is_mutable
            && binding.parameter_ownership == crate::env::ParameterOwnership::Borrow;
        !(borrowed_receiver
            || self.is_kept_by_closure(binding.id)
            || self.env.place_borrows_parameter(root, path))
    }

    /// Record how each arm leaf of `pattern` reads a borrowed scrutinee. An
    /// or-pattern's alternatives are the leaves, each lowered as its own arm.
    /// A take only upgrades a leaf already borrowing: a node that is not an
    /// arm leaf has no read of its own.
    pub(super) fn mark_arm_reads(
        &mut self,
        pattern: &hew_parser::ast::Pattern,
        span: &Span,
        read: ScrutineeRead,
    ) {
        for key in self.arm_leaves(pattern, span) {
            if read == ScrutineeRead::Take {
                if let Some(leaf) = self.pattern_reads.get_mut(&key) {
                    *leaf = read;
                }
            } else {
                self.pattern_reads.insert(key, read);
            }
        }
    }

    fn arm_leaves(&self, pattern: &hew_parser::ast::Pattern, span: &Span) -> Vec<super::SpanKey> {
        if let hew_parser::ast::Pattern::Or(alternatives) = pattern {
            return alternatives
                .iter()
                .flat_map(|(alternative, span)| self.arm_leaves(alternative, span))
                .collect();
        }
        vec![super::SpanKey::in_module(span, self.current_module_idx)]
    }

    /// A pattern binder takes one field out of the place it destructures.
    /// Same class facts and same refusals as the projected `let` that spells
    /// the transfer out (`let t = booking.ticket`), so the two agree on what
    /// is still owned after the pattern binds.
    pub(super) fn record_pattern_place_transfer(
        &mut self,
        root: hew_parser::ast::Ident,
        path: crate::env::PlacePath,
        ty: &Ty,
        span: &Span,
    ) {
        if !self.place_read_transfers_ownership(ty)
            || !self.tracks_place_transfer(root, &path)
            || !self.tracks_partial_transfer(root, &path)
        {
            return;
        }
        // A binder over the whole scrutinee (`whole => ...`) takes the root
        // itself, not a strict sub-place of it.
        if path.is_empty() {
            self.move_binding(root, span);
        } else {
            self.move_place(root, path, span);
        }
    }

    /// Infer the result of a closure without a declared or expected return.
    /// Its failure edge opens at the first `?` on a `Result` or `return
    /// error`; then the joined exits are the success and the closure returns
    /// `Result<success, E>`. A closure that never opens one returns its exits'
    /// join, so a `?` on an `Option` propagates absence.
    pub(super) fn infer_lambda_result(&mut self, body: &Spanned<Expr>) -> Ty {
        let inferred = Ty::Var(crate::ty::TypeVar::fresh());
        self.current_return_type = Some(inferred.clone());
        self.inferred_lambda = Some(InferredLambda::default());
        let tail = self.synthesize(&body.0, &body.1);
        let InferredLambda {
            mut returns,
            option_tries,
        } = self
            .inferred_lambda
            .take()
            .expect("inferred lambda return context");
        let tail_produces = !matches!(self.subst.resolve(&tail), Ty::Never | Ty::Error);
        returns.push((tail, body.1.clone()));
        let mut result = Ty::Never;
        let mut refused_exit = false;
        for (ty, _) in &returns {
            let ty = self.subst.resolve(ty);
            refused_exit |= matches!(ty, Ty::Error);
            if matches!(ty, Ty::Never | Ty::Error) {
                continue;
            }
            if result == Ty::Never {
                result = ty;
            } else if (result == Ty::Unit) != (ty == Ty::Unit) {
                self.expect_type(&result, &ty, &body.1);
            } else {
                result = self.unify_branches(&result, &ty, &body.1);
            }
        }
        if result != Ty::Never {
            self.expect_type(&inferred, &result, &body.1);
        }
        let Some(error) = self.current_failure_edge.clone() else {
            // An exit already refused is not one that never produces a value.
            return if result == Ty::Never {
                if refused_exit {
                    Ty::Error
                } else {
                    result
                }
            } else {
                self.subst.resolve(&inferred)
            };
        };
        // The closure fails: every `return v` and the produced tail are its
        // success, and absence has no exit to leave through.
        for span in option_tries {
            self.report_option_try_on_failing_closure(&span);
        }
        returns.pop();
        for (_, span) in returns {
            self.result_return_coercions.insert(
                super::SpanKey::in_module(&span, self.current_module_idx),
                super::ResultReturnKind::Success,
            );
        }
        if tail_produces {
            self.tail_ok_coercions
                .insert(super::SpanKey::in_module(&body.1, self.current_module_idx));
        }
        // An exit already refused leaves nothing to infer the success from.
        let success = match self.subst.resolve(&inferred) {
            Ty::Var(_) if refused_exit => Ty::Error,
            success => success,
        };
        self.refuse_nested_failure_success(&success, &error, tail_exit_span(body));
        Ty::result(success, self.subst.resolve(&error))
    }

    /// A failing closure whose success would be a `Result` carrying the edge's
    /// own error almost always meant to propagate that `Result`, not to
    /// return it as data.
    fn refuse_nested_failure_success(&mut self, success: &Ty, error: &Ty, span: &Span) {
        let Some((_, inner_error)) = success.as_result() else {
            return;
        };
        let error = self.subst.resolve(error);
        if self.subst.resolve(inner_error) != error || matches!(error, Ty::Var(_) | Ty::Error) {
            return;
        }
        let success = success.user_facing();
        let error = error.user_facing();
        self.report_error_with_suggestions(
            TypeErrorKind::NestedResult,
            span,
            format!(
                "this closure fails with `{error}`, so its `{success}` result would be \
                 returned as data inside another `Result`"
            ),
            vec![
                "propagate it with `?` on the result".to_string(),
                format!("or keep it as data by annotating the closure with `-> {success} fails {error}`"),
            ],
        );
    }

    /// `?` on an `Option` in a closure that fails through an edge: absence
    /// has no `Option` return to leave through.
    pub(super) fn report_option_try_on_failing_closure(&mut self, span: &Span) {
        self.report_error_with_suggestions(
            TypeErrorKind::OptionPropagation,
            span,
            "`?` cannot propagate absence here: this closure fails through a failure \
             edge inferred from its `?` on a `Result` or `return error`"
                .to_string(),
            vec!["handle the absence here with `??` or `match`, or use `ok_or` with the closure's error type before `?`"
                .to_string()],
        );
    }

    pub(super) fn finish_closure_captures(
        &mut self,
        facts: Vec<ClosureCaptureFact>,
        body: &TypeEnv,
        is_move: bool,
        span: &Span,
        is_fork_body: bool,
        capture_owner: Option<crate::DefId>,
    ) -> Vec<ClosureCaptureFact> {
        // Acquisition depends on whether the source names a field anywhere in
        // the closure. Preserve the descriptor order of the first use.
        let mut fields: indexmap::IndexMap<_, ClosureCaptureFact> = indexmap::IndexMap::new();
        for fact in facts {
            match fields.entry(fact.binding_id) {
                indexmap::map::Entry::Vacant(slot) => {
                    slot.insert(fact);
                }
                indexmap::map::Entry::Occupied(mut slot)
                    if slot.get().implicit_actor_method.is_some()
                        && fact.implicit_actor_method.is_none() =>
                {
                    slot.insert(fact);
                }
                indexmap::map::Entry::Occupied(_) => {}
            }
        }
        let mut captures = Vec::with_capacity(fields.len());
        for mut fact in fields.into_values() {
            fact.value_candidates = self
                .env
                .value_candidates(fact.binding_id)
                .cloned()
                .unwrap_or_else(super::IndirectCallCandidates::unknown);
            fact.ty = self.subst.resolve(&fact.ty);
            let construct = if is_fork_body {
                CaptureConstruct::ForkOperand { is_place: true }
            } else if is_move {
                CaptureConstruct::MoveClosure
            } else {
                CaptureConstruct::Closure
            };
            fact.acquisition =
                self.capture_acquisition(construct, &fact.ty, fact.implicit_actor_method.is_some());
            let moving = fact.acquisition == ClosureCaptureAcquisition::Move;
            fact.access = if body
                .binding_by_id(fact.binding_id)
                .is_some_and(|binding| binding.mutation != crate::env::MutationState::Unwritten)
            {
                ClosureCaptureAccess::Var
            } else {
                ClosureCaptureAccess::Read
            };
            fact.value_candidates.may_be_unknown |= fact.access == ClosureCaptureAccess::Var;
            fact.consumption = if body.binding_by_id(fact.binding_id).is_some_and(|binding| {
                binding.capture_consumption == ClosureCaptureConsumption::Consumed
            }) {
                ClosureCaptureConsumption::Consumed
            } else {
                ClosureCaptureConsumption::Retained
            };
            fact.taken = body
                .binding_by_id(fact.binding_id)
                .and_then(|binding| binding.capture_take.clone());
            fact.is_send = self.type_is_send(&fact.ty);
            fact.is_sync = self.registry.is_sync(&fact.ty);
            let snapshot = self.capture_snapshot_support(&fact.ty);
            // Acquiring the capture, by move or by snapshot, is its use in the
            // enclosing body; the body's own reads ran in the closure's
            // environment, outside the enclosing loops and deferred bodies.
            self.env.note_use_by_id(
                fact.binding_id,
                &[],
                span,
                crate::env::PlaceUse::Read {
                    projection_base: false,
                },
            );
            if self
                .diagnostic_sites
                .actor_handles
                .contains(&fact.binding_id)
            {
                self.report_error(TypeErrorKind::RecursiveLambdaActor, &fact.use_span,
                    format!("a lambda actor cannot capture its own handle `{}`. Declare a named actor and spawn it instead", fact.name));
            } else if moving {
                self.mark_expr_moved(&Expr::Ident(Ident::new(&fact.name)), span);
                // An enclosing closure gives this capture up where the inner
                // one takes it.
                if let Some(taken) = fact.taken.clone() {
                    self.env.note_capture_take(fact.binding_id, taken);
                }
            } else if self
                .env
                .binding_by_id(fact.binding_id)
                .is_some_and(|binding| binding.is_moved)
            {
                // The read already reported the consume. There is no owner to transfer.
            } else if fact.ty.has_inference_var() || snapshot == SnapshotSupport::CheckInstance {
                self.record_owned_generic_requirement(
                    capture_owner,
                    super::types::GenericRequirementKind::CaptureSnapshot {
                        root: fact.name.clone(),
                        method: fact.implicit_actor_method,
                    },
                    &fact.ty,
                    &fact.use_span,
                );
            } else if snapshot == SnapshotSupport::Unavailable && !matches!(fact.ty, Ty::Error) {
                if fact.implicit_actor_method.is_some() {
                    self.missing_callback_snapshot(&fact.use_span, &fact.name);
                } else {
                    self.report_unsnapshotable_capture(&fact);
                }
            }
            captures.push(fact);
        }
        captures
    }

    fn report_unsnapshotable_capture(&mut self, fact: &ClosureCaptureFact) {
        // `move` transfers an owner into the closure, so a borrowed
        // parameter needs one first. Name both steps rather than
        // sending the programmer back for a second diagnostic.
        let mut suggestions = vec![format!(
            "write `move ||` to transfer `{}` into the closure",
            fact.name
        )];
        if self
            .env
            .place_borrows_parameter(Ident::new(&fact.name), &[])
        {
            suggestions.push(format!(
                "`{}` is a borrowed parameter with no owner to move; declare it `consume {}: {}`",
                fact.name,
                fact.name,
                fact.ty.user_facing()
            ));
        }
        self.report_error_with_suggestions(
            TypeErrorKind::ClosureExplicitMoveRequired {
                name: fact.name.clone(),
                ty: fact.ty.user_facing().to_string(),
            },
            &fact.use_span,
            format!("capture `{}` has no independent snapshot operation; use `move` to transfer it into the closure", fact.name),
            suggestions,
        );
    }

    pub(super) fn closure_capabilities(
        &self,
        captures: &[ClosureCaptureFact],
    ) -> CallableCapabilities {
        let call = if captures
            .iter()
            .any(|fact| fact.consumption == ClosureCaptureConsumption::Consumed)
        {
            CallableCallMode::Once
        } else if captures
            .iter()
            .any(|fact| fact.access == ClosureCaptureAccess::Var)
        {
            CallableCallMode::Var
        } else {
            CallableCallMode::Read
        };
        CallableCapabilities {
            call,
            clone: captures
                .iter()
                .all(|fact| match self.capture_snapshot_support(&fact.ty) {
                    SnapshotSupport::Proven => true,
                    // A checked snapshot owes this proof at each instantiation.
                    // A move still admits an affine instance without copying it.
                    SnapshotSupport::CheckInstance => {
                        fact.acquisition == ClosureCaptureAcquisition::Snapshot
                    }
                    SnapshotSupport::Unavailable => false,
                }),
            send: captures.iter().all(|fact| fact.is_send),
            wait: crate::CallableWait::Omitted,
        }
    }
    /// Single checker authority for how a capture or boundary operand acquires
    /// its value across all six constructs (`closure`, `move` closure, `fork`
    /// operand, `select` source, actor send, and `gen` generator).
    ///
    /// Generic captures move unless their construct can prove a snapshot.
    /// An actor message snapshots ordinary values and transfers affine owners.
    pub(super) fn capture_acquisition(
        &self,
        construct: CaptureConstruct,
        ty: &Ty,
        implicit_actor_method: bool,
    ) -> ClosureCaptureAcquisition {
        let ty = self.subst.resolve(ty);
        match construct {
            CaptureConstruct::Closure => ClosureCaptureAcquisition::Snapshot,
            CaptureConstruct::MoveClosure => {
                if implicit_actor_method || self.type_has_marker(&ty, MarkerTrait::Copy) {
                    ClosureCaptureAcquisition::Snapshot
                } else {
                    ClosureCaptureAcquisition::Move
                }
            }
            CaptureConstruct::ForkOperand { is_place } => {
                if is_place
                    && !matches!(ty, Ty::Borrow { .. })
                    && (self.type_has_marker(&ty, MarkerTrait::Copy)
                        || self.parameter_has_independent_clone(&ty))
                {
                    ClosureCaptureAcquisition::Snapshot
                } else {
                    ClosureCaptureAcquisition::Move
                }
            }
            CaptureConstruct::SelectSource { shared } => {
                if shared
                    || (!matches!(ty, Ty::Borrow { .. })
                        && (self.type_has_marker(&ty, MarkerTrait::Copy)
                            || self.parameter_has_independent_clone(&ty)))
                {
                    ClosureCaptureAcquisition::Snapshot
                } else {
                    ClosureCaptureAcquisition::Move
                }
            }
            CaptureConstruct::ActorSend => {
                if self.ty_contains_affine_actor_transfer(&ty) {
                    ClosureCaptureAcquisition::Move
                } else {
                    ClosureCaptureAcquisition::Snapshot
                }
            }
            CaptureConstruct::Generator => {
                if !matches!(ty, Ty::Borrow { .. })
                    && (self.type_has_marker(&ty, MarkerTrait::Copy)
                        || self.parameter_has_independent_clone(&ty))
                {
                    ClosureCaptureAcquisition::Snapshot
                } else {
                    ClosureCaptureAcquisition::Move
                }
            }
        }
    }

    pub(super) fn parameter_has_independent_clone(&self, ty: &Ty) -> bool {
        self.parameter_clone_kind(ty)
            .is_some_and(|clone| clone != crate::type_facts::CloneKind::None)
    }

    pub(super) fn parameter_clone_kind(&self, ty: &Ty) -> Option<crate::type_facts::CloneKind> {
        let resolved = self.resolved_value_type(ty)?;
        let declarations = self.class_declarations();
        let context = crate::value_class::ClassContext::new(&declarations);
        crate::value_class::classify_ty(&resolved, &context)
            .ok()
            .map(|(_, clone)| clone)
    }

    /// Whether `ty` has a copy operation at every instance its `Clone` bounds
    /// admit.
    pub(super) fn has_declared_clone(&self, ty: &Ty) -> bool {
        let Some(resolved) = self.resolved_value_type(ty) else {
            return false;
        };
        let declarations = super::CheckerClassDeclarations {
            checker: self,
            assume_clone_bounds: true,
        };
        let context = crate::value_class::ClassContext::new(&declarations);
        crate::value_class::classify_ty(&resolved, &context)
            .is_ok_and(|(_, clone)| clone != crate::type_facts::CloneKind::None)
    }

    /// Private writes require either a replaced place or an independent entry
    /// copy. An unresolved generic type does not prove absence of Clone.
    pub(super) fn reject_borrowed_mutation(
        &mut self,
        root: hew_parser::ast::Ident,
        path: &[String],
        span: &Span,
    ) {
        if self.reject_prepared_input_change(root, path, span) {
            return;
        }
        if self.is_current_closure_capture(root) {
            return;
        }
        let Some(binding) = self.env.lookup_ref(root) else {
            return;
        };
        // A mutable binding can be rebound, but it cannot write through a
        // loan. Projections share the root's loan until it is replaced.
        if binding.borrowed_value {
            self.report_error_with_suggestions(
                TypeErrorKind::OwnMutateBorrowed,
                span,
                format!("cannot mutate through `{root}` because it borrows its value"),
                vec![format!(
                    "transfer an owned value into `{root}` before mutating it"
                )],
            );
            return;
        }
        if !self.env.place_borrows_parameter(root, path)
            || self.parameter_clone_kind(&binding.ty) != Some(crate::type_facts::CloneKind::None)
        {
            return;
        }
        self.report_error_with_suggestions(
            TypeErrorKind::OwnMutateBorrowed,
            span,
            format!("cannot mutate through borrowed parameter `{root}`: its type has no independent clone"),
            vec![format!("add `consume` to parameter `{root}` to transfer ownership")],
        );
    }

    pub(super) fn capture_is_cloneable(&self, ty: &Ty) -> bool {
        self.capture_snapshot_support(ty) == SnapshotSupport::Proven
    }

    /// Whether `ty`, or a bound on the parameters it names, promises a copy.
    pub(super) fn promises_copy(&self, ty: &Ty) -> bool {
        self.capture_snapshot_support(ty) != SnapshotSupport::Unavailable
    }

    fn capture_snapshot_support(&self, ty: &Ty) -> SnapshotSupport {
        use crate::value_class::{ClassContext, ClassError, ValueClass};
        // Copying an actor handle copies its identity, even when an associated
        // type in the actor's state parameters is still abstract.
        if ty.head().is_some_and(crate::TypeHead::is_actor) {
            return if self.registry.implements_marker(ty, MarkerTrait::Copy) {
                SnapshotSupport::Proven
            } else {
                SnapshotSupport::Unavailable
            };
        }
        let Some(resolved) = self.resolved_value_type(ty) else {
            return SnapshotSupport::Unavailable;
        };
        let declarations = self.class_declarations();
        match ValueClass::of_ty(&resolved, &ClassContext::new(&declarations)) {
            Ok(
                ValueClass::BitCopy
                | ValueClass::CowValue
                | ValueClass::PersistentShare
                | ValueClass::View,
            ) if self.registry.implements_marker(ty, MarkerTrait::Copy)
                || self.registry.implements_marker(ty, MarkerTrait::Clone) =>
            {
                SnapshotSupport::Proven
            }
            // A Clone bound promises a clone operation. An affine handle may
            // implement Clone via retain, which is insufficient for an
            // independent snapshot. Check the concrete class at each use.
            // A machine holds only data, so a `Machine` bound promises a copy.
            Err(ClassError::TypeParam { .. })
                if self.type_has_marker(ty, MarkerTrait::Clone)
                    || self.type_has_marker(ty, MarkerTrait::Copy)
                    || self.active_bounds_for_type(ty).iter().any(|bound| {
                        self.lang_trait(crate::LangItem::Machine) == Some(bound.trait_id)
                    }) =>
            {
                SnapshotSupport::CheckInstance
            }
            _ => SnapshotSupport::Unavailable,
        }
    }

    /// The capture that a call of the closure `callable` gives up, or `None`
    /// for a callable that can already be called again.
    pub(super) fn call_once_capture(&self, callable: &Ty) -> Option<&ClosureCaptureFact> {
        let callable = self.subst.resolve(callable);
        let (capabilities, _, _) = callable.callable_signature()?;
        if capabilities.call != CallableCallMode::Once {
            return None;
        }
        let Ty::Closure {
            identity: super::effects::EffectBody::Closure(key),
            ..
        } = callable.callable_body()
        else {
            return None;
        };
        self.closure_capture_facts.get(key)?.iter().find(|capture| {
            capture.consumption == ClosureCaptureConsumption::Consumed
                && self.place_read_transfers_ownership(&self.subst.resolve(&capture.ty))
        })
    }

    /// Point `error` at the move that lets a closure run only once, and say
    /// how to call it again.
    pub(super) fn explain_call_once(
        &self,
        mut error: TypeError,
        capture: &ClosureCaptureFact,
    ) -> TypeError {
        let name = &capture.name;
        let ty = self.subst.resolve(&capture.ty);
        let mut read = Self::capture_read_help(name);
        if let Some(taken) = &capture.taken {
            let taken_ty = self.subst.resolve(&taken.ty);
            error = error.with_note(
                taken.span.clone(),
                if taken.name == *name {
                    format!("the closure takes its capture `{name}` here")
                } else {
                    format!(
                        "the closure moves `{}` out of its capture `{name}` here",
                        taken.name
                    )
                },
            );
            let place = &taken.name;
            read = if taken.cloneable {
                let field = self.read_field_example(place, &taken_ty);
                let comma = if field.is_empty() { "," } else { "" };
                format!(
                    "read `{place}` in place{field}{comma} pass it to a function that borrows it, \
                     or copy it with `{place}.clone()`"
                )
            } else {
                self.read_in_place_help(place, &taken_ty)
            };
        }
        error.with_suggestion(format!(
            "the closure takes its capture `{name}` of type `{}`, so it can be called only once; \
             to call it again, {read}",
            ty.user_facing(),
        ))
    }

    /// How to use `place` where it is, without moving it.
    pub(super) fn read_in_place_help(&self, place: &str, ty: &Ty) -> String {
        let field = self.read_field_example(place, ty);
        format!("read `{place}` in place{field} or pass it to a function that borrows it")
    }

    fn read_field_example(&self, place: &str, ty: &Ty) -> String {
        self.copied_field(ty)
            .map_or_else(String::new, |field| format!(", as in `{place}.{field}`,"))
    }

    /// The first field of the record `ty` that this module can read and that a
    /// read copies.
    fn copied_field(&self, ty: &Ty) -> Option<String> {
        let Ty::Named { head, .. } = ty else {
            return None;
        };
        let nominal = head.nominal()?;
        let definition = self.type_defs.get(&nominal)?;
        let accessor = self
            .scope_site()
            .map(|site| self.scopes.namespace_of(site.file));
        definition
            .field_order
            .iter()
            .find(|field| {
                self.defs
                    .inaccessible_record_field(nominal, field, accessor)
                    .is_none()
                    && definition
                        .fields
                        .get(*field)
                        .and_then(|ty| self.clone_kind(ty))
                        .is_some_and(|clone| clone != crate::type_facts::CloneKind::None)
            })
            .cloned()
    }

    /// How a closure body uses its capture `name` without taking it.
    pub(super) fn capture_read_help(name: &str) -> String {
        format!("read `{name}` in place or pass it to a function that borrows it")
    }

    pub(super) fn check_callable_receiver(&mut self, ty: &Ty, callee: &Spanned<Expr>) {
        let normalized = self.normalize_for_use(ty);
        let Some((capabilities, _, _)) = normalized.callable_signature() else {
            return;
        };
        let place = self.expr_place(&callee.0);
        if let Some((root, path)) = &place {
            let moved = self
                .env
                .lookup_ref(*root)
                .filter(|binding| binding.is_moved)
                .map(|binding| binding.moved_at.clone());
            if let Some(moved_at) = moved {
                // Reading the callee reported an earlier move. A move by one of
                // the call's own arguments shows only here.
                let reported = self.errors.iter().any(|error| {
                    error.span == callee.1
                        && matches!(
                            error.kind,
                            TypeErrorKind::UseAfterMove | TypeErrorKind::UseAfterConsume
                        )
                });
                if !reported {
                    let mut error = self.use_after_move_error(
                        root.name.as_str(),
                        &normalized,
                        &callee.1,
                        moved_at.as_ref(),
                    );
                    if let Some(moved_at) = moved_at {
                        error = error.with_note(moved_at, "value was consumed here");
                    }
                    self.errors.push(error);
                }
            } else {
                self.report_place_use_after_move(*root, path, &callee.1);
            }
        }
        match capabilities.call {
            CallableCallMode::Read => {}
            CallableCallMode::Var => {
                let writable = place.as_ref().is_some_and(|(root, _)| {
                    self.env
                        .lookup_ref(*root)
                        .is_some_and(|binding| binding.is_mutable)
                });
                if writable {
                    if !capabilities.clone {
                        if let Some((root, path)) = &place {
                            if !self.is_current_closure_capture(*root)
                                && self.env.place_borrows_parameter(*root, path)
                            {
                                self.report_error_with_suggestions(TypeErrorKind::OwnMutateBorrowed, &callee.1,
                                format!("cannot invoke this mutable callable through borrowed parameter `{root}`: its type does not guarantee an independent clone"),
                                vec![format!("add `consume` to parameter `{root}` to transfer ownership"),
                                    "require `fn[var, clone]` so the callee can mutate an independent copy".to_string()]);
                                return;
                            }
                        }
                    }
                    if let Some((root, _)) = place {
                        self.env.discount_mutation_receiver_read(root);
                        self.mark_binding_written(root, &callee.1);
                    }
                } else {
                    let error = TypeError::new(
                        TypeErrorKind::MutabilityError,
                        callee.1.clone(),
                        "this callable requires a mutable place; bind it with `var` before calling",
                    );
                    self.errors.push(error);
                }
            }
            CallableCallMode::Once => {
                if capabilities.clone {
                    self.record_typed_value_transfer(&callee.0, &callee.1, &normalized);
                } else {
                    self.mark_expr_moved(&callee.0, &callee.1);
                }
            }
        }
    }

    pub(super) fn record_declared_argument_consumption(
        &mut self,
        sig: &super::FnSig,
        index: usize,
        expr: &Expr,
        span: &Span,
    ) {
        if let Some(parameter) = sig.params.get(index) {
            self.record_argument_consumption(parameter.ownership, expr, span);
        }
    }

    /// Lowering can snapshot a cloneable argument before evaluating the next
    /// one. An affine place, including a receiver, must stay live until invocation.
    pub(super) fn prepare_argument_loan(&mut self, expr: &Expr, span: &Span) -> bool {
        if let Some((root, path)) = self.expr_place(expr) {
            self.prepare_affine_place(root, path, span, PreparedAccess::Argument);
            return true;
        }
        let borrowed = self.reads_affine_loan(expr, span);
        if borrowed {
            self.prepare_element_loans(expr, span);
        }
        borrowed
    }

    /// Hold the collections that an argument borrows an element from.
    fn prepare_element_loans(&mut self, expr: &Expr, argument: &Span) {
        let lender = match expr {
            Expr::FieldAccess { object, .. } | Expr::Index { object, .. } => &**object,
            Expr::MethodCall { receiver, .. } => &**receiver,
            _ => {
                for result in branch_results(expr) {
                    self.prepare_element_loans(&result.0, argument);
                }
                return;
            }
        };
        if let Some((root, path)) = self.expr_place(&lender.0) {
            if let Some(binding) = self.env.lookup_ref(root).map(|binding| binding.id) {
                self.prepared_inputs.push(super::types::PreparedInput {
                    binding,
                    path,
                    span: argument.clone(),
                    access: PreparedAccess::Argument,
                });
            }
        } else {
            self.prepare_element_loans(&lender.0, argument);
        }
    }

    fn prepare_affine_place(
        &mut self,
        root: hew_parser::ast::Ident,
        path: Vec<String>,
        span: &Span,
        access: PreparedAccess,
    ) {
        let key = super::SpanKey::in_module(span, self.current_module_idx);
        let affine = self
            .expr_types
            .get(&key)
            .is_some_and(|ty| self.place_read_transfers_ownership(&self.subst.resolve(ty)));
        let Some(binding) = self.env.lookup_ref(root).map(|binding| binding.id) else {
            return;
        };
        if affine {
            self.prepared_inputs.push(super::types::PreparedInput {
                binding,
                path,
                span: span.clone(),
                access,
            });
        }
    }

    /// The call takes this place once its other arguments are evaluated, so
    /// they may still read it.
    pub(super) fn prepare_moved_argument(&mut self, expr: &Expr, span: &Span) {
        if let Some((root, path)) = self.expr_place(expr) {
            self.prepare_affine_place(
                root,
                path,
                span,
                PreparedAccess::Moved {
                    later: LaterArguments::Ignore,
                    closure: self.lambda_capture_depth,
                },
            );
        }
    }

    /// Whether a read of `path` in `binding` comes from a later argument of
    /// the call that takes it, at `moved_at` once that move is recorded.
    pub(super) fn reads_moved_argument(
        &mut self,
        root: hew_parser::ast::Ident,
        path: &[String],
        moved_at: Option<&Span>,
    ) -> bool {
        let Some(binding) = self.env.lookup_ref(root).map(|binding| binding.id) else {
            return false;
        };
        let current = self.lambda_capture_depth;
        let mut found = false;
        for input in &mut self.prepared_inputs {
            if let PreparedAccess::Moved { later, closure } = &mut input.access {
                if *closure == current
                    && *later != LaterArguments::Replace
                    && input.binding == binding
                    && (path.starts_with(&input.path) || input.path.starts_with(path))
                    && moved_at.is_none_or(|moved_at| *moved_at == input.span)
                {
                    *later = LaterArguments::Read;
                    found = true;
                }
            }
        }
        found
    }

    /// The call is ready: end its input loans and record which moves waited.
    /// An owner that the call takes cannot also be on loan to it.
    pub(super) fn settle_prepared_inputs(&mut self, depth: usize) {
        let inputs = self.prepared_inputs.split_off(depth);
        for (index, input) in inputs.iter().enumerate() {
            if !matches!(
                input.access,
                PreparedAccess::Moved {
                    later: LaterArguments::Read,
                    ..
                }
            ) {
                continue;
            }
            let key = super::SpanKey::in_module(&input.span, self.current_module_idx);
            if let Some(loan) = inputs[index + 1..].iter().find(|loan| {
                loan.access == PreparedAccess::Argument
                    && loan.binding == input.binding
                    && (loan.path.starts_with(&input.path) || input.path.starts_with(&loan.path))
            }) {
                let name = self
                    .env
                    .binding_name_by_id(input.binding)
                    .map(|(name, binding)| (name.name.as_str().to_string(), binding.ty.clone()));
                if let Some((name, ty)) = name {
                    let error = self
                        .use_after_move_error(&name, &ty, &loan.span, Some(&input.span))
                        .with_note(input.span.clone(), "value was consumed here");
                    self.errors.push(error);
                }
            }
            self.moves_after_arguments.insert(key);
        }
    }

    pub(super) fn record_argument_consumption(
        &mut self,
        ownership: crate::ParameterOwnership,
        expr: &Expr,
        span: &Span,
    ) {
        if ownership != crate::ParameterOwnership::Consume {
            if !self.prepare_argument_loan(expr, span) {
                let key = super::SpanKey::in_module(span, self.current_module_idx);
                if let Some(ty) = self.expr_types.get(&key).cloned() {
                    self.record_expression_cleanup_effect(expr, span, &ty);
                }
            }
            return;
        }
        if self
            .expr_types
            .get(&super::SpanKey::in_module(span, self.current_module_idx))
            .is_some_and(|ty| self.normalize_for_use(ty).contains_interceptor_token())
        {
            self.report_error(
                super::TypeErrorKind::InterceptEscape,
                span,
                "Call and Outcome cannot be consumed by another source callable".to_string(),
            );
        }
        self.record_value_transfer(expr, span);
        self.prepare_moved_argument(expr, span);
    }

    pub(super) fn is_current_closure_capture(&self, root: hew_parser::ast::Ident) -> bool {
        self.lambda_capture_depth.is_some_and(|capture_depth| {
            self.env
                .lookup_ref_with_depth(root)
                .is_some_and(|(depth, _)| depth < capture_depth)
        })
    }

    pub(super) fn is_capture_binding(&self, binding: crate::env::TypeBindingId) -> bool {
        self.lambda_capture_depth.is_some_and(|capture_depth| {
            self.env
                .binding_depth(binding)
                .is_some_and(|depth| depth < capture_depth)
        })
    }

    /// Flow bookkeeping records a move only for an owning place. SIR decides
    /// whether a use through a loan is legal after concrete substitution.
    pub(super) fn tracks_place_transfer(
        &self,
        root: hew_parser::ast::Ident,
        path: &[String],
    ) -> bool {
        self.is_current_closure_capture(root)
            || (!self.env.place_borrows_parameter(root, path)
                && self.env.lookup_ref(root).is_some_and(|binding| {
                    !(binding.borrowed_value
                        || (binding.is_receiver()
                            && !binding.is_mutable
                            && binding.parameter_ownership
                                == crate::env::ParameterOwnership::Borrow))
                }))
    }

    pub(super) fn reject_prepared_input_change(
        &mut self,
        root: hew_parser::ast::Ident,
        path: &[String],
        span: &Span,
    ) -> bool {
        self.reject_prepared_input_access(root, path, span, false)
    }

    pub(super) fn reject_prepared_input_access(
        &mut self,
        root: hew_parser::ast::Ident,
        path: &[String],
        span: &Span,
        read: bool,
    ) -> bool {
        let Some(binding) = self.env.lookup_ref(root) else {
            return false;
        };
        let (binding, ty) = (binding.id, binding.ty.clone());
        if !read {
            for input in &mut self.prepared_inputs {
                if let PreparedAccess::Moved { later, .. } = &mut input.access {
                    if input.binding == binding && *later == LaterArguments::Ignore {
                        *later = LaterArguments::Replace;
                    }
                }
            }
        }
        let origin = self
            .prepared_inputs
            .iter()
            .find(|loan| {
                loan.binding == binding
                    && (path.starts_with(&loan.path) || loan.path.starts_with(path))
                    && !matches!(
                        loan.access,
                        PreparedAccess::Moved { later, .. } if later != LaterArguments::Read
                    )
                    && (!read || loan.access == PreparedAccess::Exclusive)
            })
            .map(|loan| (loan.span.clone(), loan.access));
        let Some((origin, access)) = origin else {
            return false;
        };
        if matches!(access, PreparedAccess::Moved { .. }) {
            let error = self
                .use_after_move_error(root.name.as_str(), &ty, span, Some(&origin))
                .with_note(origin, "value was consumed here");
            self.errors.push(error);
            return true;
        }
        self.report_error_with_note(
            match access {
                PreparedAccess::Shared | PreparedAccess::Exclusive => TypeErrorKind::SelectBorrow,
                _ => TypeErrorKind::OwnMutateBorrowed,
            },
            span,
            if access == PreparedAccess::Argument {
                format!(
                    "cannot move or change `{}` while an earlier argument borrows it. Finish the change before the call",
                    Self::render_place(root, path)
                )
            } else if access == PreparedAccess::Task {
                format!(
                    "cannot change prepared task `{}` while other selection sources are evaluated. Wait until the selection finishes",
                    Self::render_place(root, path)
                )
            } else {
                format!(
                    "cannot access `{}` while a prepared call holds an {} loan. Finish this access before the `select` or use an independent value",
                    Self::render_place(root, path),
                    if access == PreparedAccess::Exclusive {
                        "exclusive"
                    } else {
                        "input"
                    }
                )
            },
            &origin,
            if access == PreparedAccess::Argument {
                "this borrow must remain valid until the call returns".into()
            } else if access == PreparedAccess::Task {
                "selection borrows this task until its winning branch is chosen".into()
            } else {
                "the prepared call retains this loan until cancellation and cleanup finish".into()
            },
        );
        true
    }

    pub(super) fn callable_erasure_loses_obligation(&self, expected: &Ty, actual: &Ty) -> bool {
        match (expected.callable_body(), actual.callable_body()) {
            (Ty::Function { .. }, Ty::Closure { .. }) => {
                let Ok(actual) = ResolvedTy::from_ty(actual) else {
                    return false;
                };
                let declarations = self.class_declarations();
                let context = crate::value_class::ClassContext::new(&declarations);
                matches!(
                    crate::value_class::ValueClass::of_ty(&actual, &context),
                    Ok(crate::value_class::ValueClass::Linear)
                )
            }
            (Ty::Named { args: expected, .. }, Ty::Named { args: actual, .. })
            | (Ty::Tuple(expected), Ty::Tuple(actual)) => expected
                .iter()
                .zip(actual)
                .any(|(expected, actual)| self.callable_erasure_loses_obligation(expected, actual)),
            (Ty::Array(expected, _), Ty::Array(actual, _)) => {
                self.callable_erasure_loses_obligation(expected, actual)
            }
            _ => false,
        }
    }

    pub(super) fn reject_callable_erasure(
        &mut self,
        expected: &Ty,
        actual: &Ty,
        span: &Span,
    ) -> bool {
        if !self.callable_erasure_loses_obligation(expected, actual) {
            return false;
        }
        let message = match (ResolvedTy::from_ty(actual), ResolvedTy::from_ty(expected)) {
            (Ok(source), Ok(target)) => crate::linear_erasure_message(&source, &target),
            _ => "a closure that captures a linear value cannot become a plain function type, \
                  whose drop would release it without a consuming call"
                .to_string(),
        };
        self.report_error(TypeErrorKind::OwnLinearErasure, span, message);
        true
    }

    pub(super) fn check_method_callable_place(
        &mut self,
        receiver: &Spanned<Expr>,
        method: &str,
        span: &Span,
    ) {
        let key = super::SpanKey::in_module(span, self.current_module_idx);
        if let Some(super::MethodCallRewrite::RecordFnFieldCall { field_ty }) =
            self.method_call_rewrites.get(&key).cloned()
        {
            let field = (Ident::new(method), span.clone());
            self.record_field_resolution(receiver, &field);
            let callable_ty = field_ty.to_ty();
            if callable_ty.callable_signature().is_some() {
                let candidates = self.callable_field_candidates(receiver, &field);
                self.indirect_call_candidates.insert(key, candidates);
            }
            let callee = (
                Expr::FieldAccess {
                    object: hew_parser::chain::Chain::new(receiver.clone()),
                    field,
                },
                span.clone(),
            );
            self.check_callable_receiver(&callable_ty, &callee);
        } else if let Some((root, path)) = self.expr_place(&receiver.0) {
            if self
                .env
                .place_move_conflict(root, &path)
                .is_some_and(|(kind, _, _)| kind == crate::env::PlaceConflict::WholeOfPartial)
            {
                self.report_place_use_after_move(root, &path, &receiver.1);
            }
        }
    }

    fn join_callable_type_list(&mut self, left: &[Ty], right: &[Ty]) -> Option<Vec<Ty>> {
        if left.len() != right.len() {
            return None;
        }
        left.iter()
            .zip(right)
            .map(|(left, right)| self.join_callable_types(left, right))
            .collect()
    }

    /// The one type two callable-bearing values share, erasing distinct
    /// closures to their written callable type; anything else must coerce.
    pub(super) fn join_callable_values(&mut self, left: &Ty, right: &Ty, span: &Span) -> Ty {
        let snapshot = self.subst.snapshot();
        if let Some(joined) = self.join_callable_types(left, right) {
            self.expect_type(&joined, left, span);
            self.expect_type(&joined, right, span);
            return joined;
        }
        self.subst.restore(snapshot);
        self.expect_type(left, right, span);
        self.subst.resolve(left)
    }

    fn join_quantified_callables(&mut self, left: &Ty, right: &Ty) -> Option<Ty> {
        let (
            Ty::GenericCallable {
                parameters: left_params,
                callable: left_body,
            },
            Ty::GenericCallable {
                parameters: right_params,
                callable: right_body,
            },
        ) = (left, right)
        else {
            return None;
        };
        if left_params.len() != right_params.len() {
            return None;
        }
        let alpha: HashMap<_, _> = right_params
            .iter()
            .zip(left_params)
            .map(|(right, left)| (right.parameter, Ty::param(left.parameter)))
            .collect();
        let right_body = right_body.substitute_type_params_parallel(&alpha);
        let callable = self.join_callable_types(left_body, &right_body)?;
        let parameters = left_params
            .iter()
            .zip(right_params)
            .map(|(left, right)| {
                let mut parameter = left.clone();
                for bound in &right.bounds {
                    let bound = crate::TraitObjectBound {
                        trait_name: bound.trait_name.clone(),
                        trait_id: bound.trait_id,
                        args: bound
                            .args
                            .iter()
                            .map(|ty| ty.substitute_type_params_parallel(&alpha))
                            .collect(),
                        assoc_bindings: bound
                            .assoc_bindings
                            .iter()
                            .map(|(name, ty)| {
                                (name.clone(), ty.substitute_type_params_parallel(&alpha))
                            })
                            .collect(),
                    };
                    if !parameter.bounds.contains(&bound) {
                        parameter.bounds.push(bound);
                    }
                }
                crate::TraitObjectBound::sort_canonical(&mut parameter.bounds);
                parameter
            })
            .collect();
        Some(Ty::GenericCallable {
            parameters,
            callable: Box::new(callable),
        })
    }

    pub(super) fn join_callable_types(&mut self, left: &Ty, right: &Ty) -> Option<Ty> {
        if left == right {
            return Some(left.clone());
        }
        match (left, right) {
            (Ty::GenericCallable { .. }, Ty::GenericCallable { .. }) => {
                self.join_quantified_callables(left, right)
            }
            (
                Ty::Function {
                    capabilities: lc,
                    params: lp,
                    ret: lr,
                }
                | Ty::Closure {
                    capabilities: lc,
                    params: lp,
                    ret: lr,
                    ..
                },
                Ty::Function {
                    capabilities: rc,
                    params: rp,
                    ret: rr,
                }
                | Ty::Closure {
                    capabilities: rc,
                    params: rp,
                    ret: rr,
                    ..
                },
            ) => {
                if lp.len() != rp.len() {
                    return None;
                }
                let mut trial = self.subst.clone();
                for (left, right) in lp.iter().zip(rp) {
                    (left.ownership == right.ownership).then_some(())?;
                    Self::try_unify_invariant(&mut trial, &left.ty, &right.ty).then_some(())?;
                }
                Self::try_unify_invariant(&mut trial, lr, rr).then_some(())?;
                let capabilities = CallableCapabilities {
                    call: lc.call.max(rc.call),
                    clone: lc.clone && rc.clone,
                    send: lc.send && rc.send,
                    wait: lc.wait.join(rc.wait),
                };
                let params = lp
                    .iter()
                    .map(|parameter| parameter.map(|ty| trial.resolve(ty)))
                    .collect();
                let ret = Box::new(trial.resolve(lr));
                let joined = match (left, right) {
                    (
                        Ty::Closure { identity, .. },
                        Ty::Closure {
                            identity: right_identity,
                            ..
                        },
                    ) if identity == right_identity => trial.resolve(left),
                    _ => Ty::Function {
                        capabilities,
                        params,
                        ret,
                    },
                };
                if self.callable_erasure_loses_obligation(&joined, left)
                    || self.callable_erasure_loses_obligation(&joined, right)
                {
                    return None;
                }
                self.subst = trial;
                Some(joined)
            }
            (Ty::Tuple(left), Ty::Tuple(right)) => {
                self.join_callable_type_list(left, right).map(Ty::Tuple)
            }
            (
                Ty::Named {
                    head: left_head,
                    args: left,
                },
                Ty::Named {
                    head: right_head,
                    args: right,
                },
            ) if left_head == right_head && left.len() == right.len() => Some(Ty::Named {
                head: *left_head,
                args: self.join_callable_type_list(left, right)?,
            }),
            (Ty::Array(left, left_len), Ty::Array(right, right_len)) if left_len == right_len => {
                self.join_callable_types(left, right)
                    .map(|ty| Ty::Array(Box::new(ty), *left_len))
            }
            _ if self.same_type_joining_literals(left, right) => Some(self.subst.resolve(left)),
            _ => None,
        }
    }
}

/// The exits a closure body spells outside any nested callable that may
/// leave through a failure edge: `return error` and the postfix `?`. Only
/// a closure checked against an expected `Result` decides from them; a `?`
/// may be on an `Option`, so an inferred closure opens its edge from types.
#[derive(Debug, Clone, Copy, Default)]
pub(super) struct FailureExits {
    pub return_error: bool,
    pub try_operator: bool,
}

impl FailureExits {
    pub(super) fn of(body: &Spanned<Expr>) -> Self {
        let mut exits = Self::default();
        super::lints::walk_expr(&body.0, &body.1, &mut exits);
        exits
    }

    pub(super) fn any(self) -> bool {
        self.return_error || self.try_operator
    }
}

impl super::lints::NodeVisitor for FailureExits {
    fn visit_expr(&mut self, expr: &Expr, _span: &Span) {
        self.return_error |= matches!(expr, Expr::ReturnError(_));
        self.try_operator |= matches!(expr, Expr::PostfixTry(_));
    }

    fn enters_nested_callables(&self) -> bool {
        false
    }
}

/// The exits of a closure whose result is being inferred: its `return v`
/// values and sites, and the `?` on an `Option` seen before it may open a
/// failure edge.
#[derive(Debug, Clone, Default)]
pub(super) struct InferredLambda {
    returns: Vec<(Ty, Span)>,
    option_tries: Vec<Span>,
}

impl InferredLambda {
    pub(super) fn push_return(&mut self, ty: Ty, span: Span) {
        self.returns.push((ty, span));
    }

    pub(super) fn push_option_try(&mut self, span: Span) {
        self.option_tries.push(span);
    }
}

/// The span of a closure body's produced value: a block's trailing
/// expression, or the whole body.
fn tail_exit_span(body: &Spanned<Expr>) -> &Span {
    match &body.0 {
        Expr::Block(block) => block.trailing_expr.as_ref().map_or(&body.1, |tail| &tail.1),
        _ => &body.1,
    }
}

impl Checker {
    /// Open an inferred closure's failure edge at its first `Result` `?` or
    /// `return error`, and give the edge in force.
    pub(super) fn failure_edge_or_open(&mut self) -> Option<Ty> {
        if self.current_failure_edge.is_none() && self.inferred_lambda.is_some() {
            self.current_failure_edge = Some(Ty::Var(crate::ty::TypeVar::fresh()));
            self.failure_edge_inferred = true;
        }
        self.current_failure_edge.clone()
    }

    /// The `Result` a closure checked against an expected `Result` fails
    /// through, when its body spells a failure exit. Any `?` on an `Option`
    /// in it is refused: the closure returns a `Result`.
    pub(super) fn expected_lambda_failure_return(
        &mut self,
        expected_ret: &Ty,
        exits: FailureExits,
    ) -> Option<Ty> {
        let resolved = self.subst.resolve(expected_ret);
        (resolved.as_result().is_some() && exits.any()).then_some(resolved)
    }

    /// Check a closure body that fails through `result`'s error type: the
    /// body produces the success value and its exits leave through the edge.
    pub(super) fn check_expected_failing_lambda(
        &mut self,
        body: &Spanned<Expr>,
        result: &Ty,
    ) -> Ty {
        let (success, error) = result
            .as_result()
            .map(|(success, error)| (success.clone(), error.clone()))
            .expect("a failing closure returns a Result");
        self.failure_edge_inferred = matches!(self.subst.resolve(&error), Ty::Var(_));
        self.current_return_type = Some(result.clone());
        self.current_failure_edge = Some(error);
        self.check_failing_lambda_body(body, &success);
        self.subst.resolve(result)
    }

    /// Check a failing closure's body against its success type. The whole
    /// body is the closure's tail, so a value it produces is wrapped as the
    /// success; a diverging body needs no wrap.
    pub(super) fn check_failing_lambda_body(&mut self, body: &Spanned<Expr>, success: &Ty) {
        let actual = self.check_against(&body.0, &body.1, success);
        if !matches!(self.subst.resolve(&actual), Ty::Never | Ty::Error) {
            self.tail_ok_coercions
                .insert(super::SpanKey::in_module(&body.1, self.current_module_idx));
        }
    }
}
