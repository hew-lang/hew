//! Message construction and submission share a checked protocol and policy.

use super::{
    scoped_module_item_name, ActorMethodKind, CallArg, CallTarget, Checker, Expr, Span, SpanKey,
    Spanned, Ty, TypeErrorKind,
};
use crate::actor_delivery::{self as delivery, ActorDeliveryCall, SendPolicy};

impl Checker {
    /// `mailbox(..)` and `policy(..)` are the two delivery views: one submits,
    /// one completes. Both are compiler builtins unless the program declares
    /// its own binding of that name.
    pub(super) fn actor_delivery_view_builtin(&self, expr: &Expr) -> Option<&'static str> {
        let Expr::Ident(name) = expr else {
            return None;
        };
        let view = ["mailbox", "policy"]
            .into_iter()
            .find(|view| *view == name.name.as_str())?;
        (self.env.lookup_ref(*name).is_none()
            && self.enclosing_actor_method(*name).is_none()
            && !self.fn_def_spans.contains_key(name.name.as_str())
            && !scoped_module_item_name(self.canonical_fn_owner(), name.name.as_str())
                .is_some_and(|owner| self.fn_def_spans.contains_key(&owner))
            && matches!(self.builtin_call_targets.get(name.name.as_str()), Some(CallTarget::Builtin { endpoint }) if endpoint == view))
        .then_some(view)
    }

    /// The admission a delivery view takes when its call site states none.
    ///
    /// The destination's `mailbox` declaration is the one authority: a
    /// declared `fail` refuses a full queue, so its senders refuse too;
    /// every other declaration - `block`, `drop_new`, `drop_old`,
    /// `coalesce`, and no declaration at all - parks for a slot. A
    /// discarding declaration resolves a full queue itself, so the sender's
    /// slot only answers what happens when it did not, and parking is the
    /// answer. Both views derive alike, and both admit these two.
    fn declared_admission(&self, target: &Ty) -> SendPolicy {
        let declared = target.as_local_actor_ref().and_then(|actor| match actor {
            Ty::Named { head, .. } => self
                .actor_protocol_descriptors
                .get(head.registry_key())
                .map(|protocol| protocol.mailbox.overflow()),
            _ => None,
        });
        match declared {
            Some(crate::actor_protocol::OverflowContract::Fail) => SendPolicy::Reject,
            _ => SendPolicy::Wait,
        }
    }

    /// The destination and the optional admission override a view is written
    /// with. Anything else is refused here, so the view body sees one shape.
    fn delivery_view_args<'a>(
        &mut self,
        view: &str,
        args: &'a [CallArg],
        span: &Span,
    ) -> Option<(&'a Spanned<Expr>, Option<&'a Spanned<Expr>>)> {
        match args {
            [CallArg::Positional(target)] => Some((target, None)),
            [CallArg::Positional(target), CallArg::Named { name, value }] => {
                self.named_argument_calls
                    .insert(SpanKey::in_module(span, self.current_module_idx));
                let (name, label) = name;
                if name.name.as_str() == "on_full" {
                    Some((target, Some(value)))
                } else {
                    self.report_error(
                        TypeErrorKind::InvalidOperation,
                        label,
                        "the delivery view option is named `on_full`".to_string(),
                    );
                    None
                }
            }
            _ => {
                self.report_error(TypeErrorKind::InvalidOperation, span,
                    format!("a delivery view requires `{view}(actor)`, or `{view}(actor, on_full: .Reject|.Wait|.DropNewest)` to override the destination's declared admission"));
                None
            }
        }
    }

    pub(super) fn check_actor_delivery_view(
        &mut self,
        view: &str,
        args: &[CallArg],
        span: &Span,
    ) -> Ty {
        if args.iter().any(|arg| {
            arg.name()
                .is_some_and(|name| matches!(name.name.as_str(), "after" | "overdue"))
        }) {
            return self.check_actor_timer_view(view, args, span);
        }
        let completes = view == "policy";
        let Some((target, on_full)) = self.delivery_view_args(view, args, span) else {
            return Ty::Error;
        };
        let target_ty = self.synthesize(&target.0, &target.1);
        let target_ty = self.subst.resolve(&target_ty);
        let target_ty = delivery::sender_parts(&target_ty)
            .or_else(|| delivery::policy_view_parts(&target_ty))
            .map_or(&target_ty, |(target, _)| target)
            .clone();
        // A lambda actor's handle carries its protocol rather than an actor
        // nominal, but it addresses an actor the same way, so it takes the
        // same two views.
        if !target_ty.addresses_local_actor() {
            self.report_error(
                TypeErrorKind::InvalidOperation,
                &target.1,
                format!("a delivery view requires an actor value, found `{target_ty}`"),
            );
            return Ty::Error;
        }
        // Without an explicit `on_full`, the destination's own `mailbox`
        // declaration chooses: a declared `fail` refuses a full queue, and
        // every other declaration - including none at all - parks for a slot.
        let Some(value) = on_full else {
            let policy = self.declared_admission(&target_ty);
            self.actor_delivery_calls.insert(
                SpanKey::in_module(span, self.current_module_idx),
                ActorDeliveryCall::Policy { policy },
            );
            self.record_submission_suspension(span, false);
            return if completes {
                delivery::policy_view_type(target_ty, policy)
            } else {
                delivery::sender_type(target_ty, policy)
            };
        };
        let on_full_ty = delivery::nominal(crate::KnownDecl::OnFull, Vec::new());
        self.check_against(&value.0, &value.1, &on_full_ty);
        let policy = match &value.0 {
            Expr::ContextVariant(variant) if variant.record.is_none() => {
                match variant.name.name.as_str() {
                    "Reject" => Some(SendPolicy::Reject),
                    "Wait" => Some(SendPolicy::Wait),
                    "DropNewest" => Some(SendPolicy::DropNewest),
                    _ => None,
                }
            }
            _ => None,
        };
        let Some(policy) = policy else {
            self.report_error(
                TypeErrorKind::InvalidOperation,
                &value.1,
                "a delivery view's `on_full` must be a constant `OnFull` variant".to_string(),
            );
            return Ty::Error;
        };
        // A completion call waits for its own handler, so it cannot discard or
        // displace its own request and still have an outcome to report.
        if completes && policy == SendPolicy::DropNewest {
            self.report_error(
                TypeErrorKind::InvalidOperation,
                &value.1,
                "a completion view admits `.Wait` and `.Reject` only; a call cannot wait for a \
                 request it discards. Use `.Reject` to refuse a full mailbox, or `mailbox(..)` \
                 for a submission that may be discarded"
                    .to_string(),
            );
            return Ty::Error;
        }
        self.actor_delivery_calls.insert(
            SpanKey::in_module(span, self.current_module_idx),
            ActorDeliveryCall::Policy { policy },
        );
        self.record_submission_suspension(span, false);
        if completes {
            delivery::policy_view_type(target_ty, policy)
        } else {
            delivery::sender_type(target_ty, policy)
        }
    }

    #[expect(
        clippy::too_many_lines,
        reason = "one checked timer view validates its owner and ordered timing options"
    )]
    fn check_actor_timer_view(&mut self, view: &str, args: &[CallArg], span: &Span) -> Ty {
        let Some(CallArg::Positional(target)) = args.first() else {
            self.report_error(
                TypeErrorKind::TimerTarget,
                span,
                "a timer requires mailbox(self, after: duration)".into(),
            );
            return Ty::Error;
        };
        if view != "mailbox"
            || self.current_actor_type.is_none()
            || !matches!(&target.0, Expr::Ident(name) if name.name.as_str() == "self")
        {
            self.report_error(
                TypeErrorKind::TimerTarget,
                &target.1,
                "an actor-owned timer must target self through mailbox(self, after: duration)"
                    .into(),
            );
            return Ty::Error;
        }
        let target_ty = self.synthesize(&target.0, &target.1);
        let target_ty = self.subst.resolve(&target_ty);
        let mut after = None;
        let mut overdue = None;
        let mut on_full = None;
        for (index, arg) in args.iter().enumerate().skip(1) {
            let CallArg::Named {
                name: (name, label),
                value,
            } = arg
            else {
                self.report_error(
                    TypeErrorKind::InvalidOperation,
                    &arg.expr().1,
                    "timer options must be named after, overdue or on_full".into(),
                );
                return Ty::Error;
            };
            let slot = match name.name.as_str() {
                "after" => &mut after,
                "overdue" => &mut overdue,
                "on_full" => &mut on_full,
                _ => {
                    self.report_error(
                        TypeErrorKind::InvalidOperation,
                        label,
                        "timer options are after, overdue and on_full".into(),
                    );
                    return Ty::Error;
                }
            };
            if slot.replace(index).is_some() {
                self.report_error(
                    TypeErrorKind::InvalidOperation,
                    label,
                    "a timer option cannot be repeated".into(),
                );
                return Ty::Error;
            }
            if name.name.as_str() != "on_full" {
                self.check_against(&value.0, &value.1, &Ty::Duration);
            }
        }
        let Some(after) = after else {
            self.report_error(
                TypeErrorKind::InvalidOperation,
                span,
                "a one-shot timer requires after: duration".into(),
            );
            return Ty::Error;
        };
        let mut policy = SendPolicy::DropNewest;
        if let Some(index) = on_full {
            let value = args[index].expr();
            self.check_against(
                &value.0,
                &value.1,
                &delivery::nominal(crate::KnownDecl::OnFull, Vec::new()),
            );
            policy = match &value.0 {
                Expr::ContextVariant(variant) if variant.record.is_none() => {
                    match variant.name.name.as_str() {
                        "Reject" => SendPolicy::Reject,
                        "DropNewest" => SendPolicy::DropNewest,
                        "Wait" => {
                            self.report_error(TypeErrorKind::TimerWait, &value.1, "a timer cannot wait for mailbox capacity; use .Reject or .DropNewest".into());
                            return Ty::Error;
                        }
                        _ => return Ty::Error,
                    }
                }
                _ => {
                    self.report_error(
                        TypeErrorKind::InvalidOperation,
                        &value.1,
                        "a timer's on_full must be a constant OnFull variant".into(),
                    );
                    return Ty::Error;
                }
            };
        }
        let key = SpanKey::in_module(span, self.current_module_idx);
        self.named_argument_calls.insert(key.clone());
        self.actor_delivery_calls.insert(
            key,
            ActorDeliveryCall::TimerView {
                policy,
                after,
                overdue,
            },
        );
        self.record_submission_suspension(span, false);
        delivery::timer_view_type(target_ty, policy)
    }

    pub(super) fn check_actor_delivery_method(
        &mut self,
        receiver: &Spanned<Expr>,
        ty: &Ty,
        method: &str,
        args: &[CallArg],
        span: &Span,
    ) -> Option<Ty> {
        if let Some(result) = self.check_interceptor_method(receiver, ty, method, args, span) {
            return Some(result);
        }
        if let Some((target, _)) = delivery::sender_parts(ty)
            .or_else(|| delivery::timer_view_parts(ty))
            .or_else(|| delivery::policy_view_parts(ty))
        {
            // A lambda actor answers to `view(msg)` and nothing else: it
            // declares no named handler a method call could select.
            let Some(actor) = target.as_local_actor_ref().cloned() else {
                for arg in args {
                    let (expr, sp) = arg.expr();
                    self.synthesize(expr, sp);
                }
                self.report_error(
                    TypeErrorKind::InvalidOperation,
                    span,
                    format!(
                        "a lambda actor has no method `{method}`; call the view \
                         itself: `view(message)`"
                    ),
                );
                return Some(Ty::Error);
            };
            return Some(self.check_named_method_fallback(
                &actor,
                method,
                args,
                span,
                &actor.user_facing().to_string(),
            ));
        }
        let message_ty = delivery::recoverable_message(ty)?;
        let (target, payload, old_policy) = delivery::message_parts(message_ty)?;
        if let Some((protocol, params, success, failure)) = delivery::request_parts(payload) {
            return Some(self.check_request_recovery(
                receiver,
                message_ty,
                target,
                old_policy,
                protocol.id.declaration(),
                params,
                success,
                failure,
                method,
                args,
                span,
            ));
        }
        // A returned message has exactly two moves left: resubmit it as it
        // stands, or readdress it to a compatible actor and resubmit. Both
        // yield the same delivery outcome an ordinary call does.
        if method == "retry" && args.is_empty() {
            self.mark_expr_moved(&receiver.0, &receiver.1);
            let admission = self.submission_admission(old_policy, false);
            self.actor_delivery_calls.insert(
                SpanKey::in_module(span, self.current_module_idx),
                ActorDeliveryCall::Submit {
                    policy: old_policy,
                    admission,
                },
            );
            self.record_submission_suspension(span, admission.may_suspend());
            return Some(delivery::result_type(ty.clone()));
        }
        if method != "to" || args.len() != 1 || args[0].name().is_some() {
            self.report_error(
                TypeErrorKind::InvalidOperation,
                span,
                "a returned message supports `.retry()` and `.to(actor)`".to_string(),
            );
            return Some(Ty::Error);
        }
        let destination = args[0].expr();
        let dest_ty = self.synthesize(&destination.0, &destination.1);
        let dest_ty = self.subst.resolve(&dest_ty);
        let readdressed = delivery::readdressed_message(target, payload, old_policy, &dest_ty);
        self.expect_type(target, readdressed.actor, &destination.1);
        self.mark_expr_moved(&receiver.0, &receiver.1);
        let admission = self.submission_admission(readdressed.policy, false);
        self.actor_delivery_calls.insert(
            SpanKey::in_module(span, self.current_module_idx),
            ActorDeliveryCall::Readdress {
                admission,
                policy: readdressed.policy,
                target_is_view: readdressed.through_view,
            },
        );
        self.record_submission_suspension(span, admission.may_suspend());
        Some(readdressed.result)
    }

    pub(super) fn submission_admission(
        &self,
        policy: SendPolicy,
        local_only: bool,
    ) -> delivery::Admission {
        if policy.may_suspend() {
            delivery::Admission::Acknowledged
        } else if self.in_interceptor_body() {
            delivery::Admission::Immediate
        } else if local_only {
            delivery::Admission::Local
        } else {
            delivery::Admission::Acknowledged
        }
    }

    #[expect(
        clippy::too_many_lines,
        reason = "one receive boundary records admission and completion"
    )]
    pub(super) fn finish_actor_receive_call(
        &mut self,
        receiver: &Spanned<Expr>,
        span: &Span,
        result: Ty,
    ) -> Ty {
        let key = SpanKey::in_module(span, self.current_module_idx);
        // A lambda actor's dispatch is complete when it is recorded: it names
        // no `receive fn` this pass could resolve arguments against.
        if matches!(self.actor_method_dispatch.get(&key),
            Some(ActorMethodKind::Ask { method, .. } | ActorMethodKind::Message { method, .. })
                if self.is_lambda_actor_method(*method))
        {
            return result;
        }
        let (method, reply_ty) = match self.actor_method_dispatch.get(&key).cloned() {
            Some(ActorMethodKind::Message { method, .. }) => (method, None),
            Some(ActorMethodKind::Ask {
                method, reply_ty, ..
            }) => (method, Some(reply_ty)),
            _ => return result,
        };
        let Some(receiver_ty) = self
            .expr_types
            .get(&SpanKey::in_module(&receiver.1, self.current_module_idx))
        else {
            return Ty::Error;
        };
        let receiver_ty = self.subst.resolve(receiver_ty);
        let timer_view = delivery::timer_view_parts(&receiver_ty);
        let submitting_view = delivery::sender_parts(&receiver_ty).or(timer_view);
        let (target, policy) = submitting_view.unwrap_or((&receiver_ty, SendPolicy::Reject));
        let through_view = submitting_view.is_some();
        // Private actor methods share the caller's state seat. Deferred closure
        // and generator bodies have their own effect identity and do not inherit it.
        let owns_actor_turn = self.in_actor_handler_context
            || (self.current_actor_type.is_some()
                && matches!(
                    self.effect_graph.current_body,
                    Some(super::effects::EffectBody::Declaration(_))
                ));
        let origins = self.callable_candidates_for_expr(&receiver.0, &receiver.1);
        let targets_self = !origins.may_be_unknown
            && matches!(origins.known.as_slice(), [super::CallableCandidate::ActorSelf(body)]
                if self.effect_graph.current_body.as_ref() == Some(body));
        if !through_view
            && owns_actor_turn
            && targets_self
            && !self.suspension_operands.contains(&key)
        {
            self.report_error(
                TypeErrorKind::InvalidOperation,
                span,
                "a completion call to self waits for the actor turn that is already running; \
                 use mailbox(self, on_full: .Reject) for a one-way submission"
                    .into(),
            );
        }
        // A `policy(..)` view completes like a bare handle; only its admission
        // behaviour differs, so it selects the call's own policy.
        let completion_policy = delivery::policy_view_parts(&receiver_ty)
            .map_or(SendPolicy::Wait, |(_, policy)| policy);
        // The envelope stores the declared protocol after argument coercion,
        // not a closure's concrete environment or a literal's narrower type.
        let protocol_target =
            delivery::policy_view_parts(target).map_or(target, |(target, _)| target);
        let Some((payload, _)) = self.request_signature(method, protocol_target) else {
            return Ty::Error;
        };
        // A `fails` handler whose success is unit owes the caller no value, so
        // a mailbox view may submit it one way. Its declared failure then has
        // no caller to answer and becomes the actor's own fault; the fault
        // text comes from the error's rendering, so record the site for the
        // checker's later renderability proof.
        let fails_one_way = matches!(&reply_ty, Some(ty)
            if self.receive_fails_methods.contains(&method)
                && matches!(ty.as_result(), Some((success, _)) if matches!(self.subst.resolve(success), Ty::Unit)));
        if through_view && fails_one_way {
            self.view_submitted_fails_methods
                .insert(method, span.clone());
        }
        if let Some(reply_ty) = reply_ty {
            if through_view {
                if !fails_one_way {
                    self.reject_replying_handler_through_view(method, span);
                    return Ty::Error;
                }
            } else {
                let completion = self.completion_request_type(
                    method,
                    &reply_ty,
                    &receiver_ty,
                    completion_policy,
                    &payload,
                );
                self.record_completion_call_edge(method, targets_self, span);
                self.actor_method_dispatch.insert(
                    key,
                    ActorMethodKind::Ask {
                        method,
                        reply_ty,
                        policy: completion_policy,
                    },
                );
                self.record_submission_suspension(span, true);
                return completion;
            }
        }
        if !through_view {
            // The call on an actor handle is a completion call: it waits for
            // the handler to finish and yields its unit reply, exactly as a
            // value-returning handler yields its own.
            let completion = self.completion_request_type(
                method,
                &Ty::Unit,
                &receiver_ty,
                completion_policy,
                &payload,
            );
            self.record_completion_call_edge(method, targets_self, span);
            self.actor_method_dispatch.insert(
                key,
                ActorMethodKind::Ask {
                    method,
                    reply_ty: Ty::Unit,
                    policy: completion_policy,
                },
            );
            self.record_submission_suspension(span, true);
            return completion;
        }
        // A wire handler can require the destination's acknowledgement
        // even when the mailbox policy never waits for room.
        let local_only = target
            .actor_handle_identity()
            .and_then(|(head, _)| {
                self.actor_protocol_descriptors
                    .get(self.defs.path(head.id.declaration()))
            })
            .and_then(|protocol| protocol.handlers.iter().find(|h| h.declaration == method))
            .is_some_and(|handler| !handler.wire);
        let admission = self.submission_admission(policy, local_only);
        self.actor_method_dispatch.insert(
            key,
            ActorMethodKind::Message {
                method,
                policy,
                admission,
            },
        );
        if timer_view.is_some() {
            self.record_submission_suspension(span, false);
            return delivery::nominal(crate::KnownDecl::Timer, Vec::new());
        }
        self.record_submission_suspension(span, admission.may_suspend());
        delivery::result_type(delivery::message_type(
            target.clone(),
            Ty::Tuple(payload),
            policy,
        ))
    }

    /// Record one handler-to-handler completion call. A completion call waits
    /// for the callee's handler to finish, so a cycle among these edges is a
    /// deadlock: every actor in the ring is blocked on the next.
    ///
    /// The edges are per actor type, so a call from one actor to another of
    /// its own type is a ring only when the target is `self`. Through any
    /// other handle it may reach a different instance — a chain of `Stage`s
    /// whose last one has no successor — and is left to the runtime's
    /// wait-cycle detection.
    fn record_completion_call_edge(
        &mut self,
        callee: crate::DefId,
        targets_self: bool,
        span: &Span,
    ) {
        if !self.in_receive_fn {
            return;
        }
        let Some(super::effects::EffectBody::Declaration(enclosing)) =
            self.effect_graph.current_body
        else {
            return;
        };
        if !self.actor_receive_methods.contains(&enclosing) {
            return;
        }
        if !targets_self && self.defs.owner(enclosing) == self.defs.owner(callee) {
            return;
        }
        self.completion_call_edges
            .push((enclosing, callee, span.clone()));
    }

    /// Whether a dispatched method is a lambda actor's `call` protocol rather
    /// than a declared receive handler.
    pub(super) fn is_lambda_actor_method(&self, method: crate::DefId) -> bool {
        self.defs.kind(method) == crate::DeclarationKind::RequestProtocol
    }

    /// The protocol row every lambda actor's `call` is dispatched through.
    pub(super) fn lambda_actor_method(&mut self) -> crate::DefId {
        self.defs.lambda_actor_protocol()
    }

    /// Report every completion-call cycle a handle resolves statically. This
    /// sees only calls whose target actor the checker knows at the call site;
    /// a ring formed through a handle passed at runtime still deadlocks and is
    /// left to the runtime's own wait-cycle detection.
    pub(super) fn report_completion_call_cycles(&mut self) {
        use std::collections::{BTreeMap, BTreeSet};
        let mut edges: BTreeMap<crate::DefId, Vec<(crate::DefId, &Span)>> = BTreeMap::new();
        for (caller, callee, span) in &self.completion_call_edges {
            edges.entry(*caller).or_default().push((*callee, span));
        }
        let mut reported: BTreeSet<Vec<crate::DefId>> = BTreeSet::new();
        let mut findings = Vec::new();
        for start in edges.keys().copied() {
            let mut path: Vec<(crate::DefId, &Span)> = vec![(start, edges[&start][0].1)];
            walk(start, &edges, &mut path, &mut findings, &mut reported);
            path.pop();
        }
        for (ring, span) in findings {
            let path = ring
                .iter()
                .map(|handler| self.defs.path(*handler).replace("::", "."))
                .collect::<Vec<_>>()
                .join(" -> ");
            self.report_error(
                TypeErrorKind::InvalidOperation,
                &span,
                format!(
                    "completion calls form a cycle: {path}. Every handler in the ring waits for \
                     the next, so none can finish; make one leg a `mailbox(..)` submission or \
                     `fork` it"
                ),
            );
        }
    }

    /// A mailbox view submits and nothing more, so a handler that owes the
    /// caller a value cannot be called through one.
    fn reject_replying_handler_through_view(&mut self, method: crate::DefId, span: &Span) {
        let handler = self.defs.name(method);
        self.report_error(
            TypeErrorKind::InvalidOperation,
            span,
            format!(
                "`{handler}` returns a value, so it cannot be called through a mailbox view, \
                 which only submits; call it on the actor handle to wait for the reply, or \
                 `fork target.{handler}(..)` to run it concurrently"
            ),
        );
    }

    /// The result of a completion call: the handler's success value, or an
    /// `ActorError` carrying the handler's declared failure. A handler without
    /// a `fails` clause can never produce `Failed`, so its error parameter is
    /// the uninhabited `Never`.
    pub(super) fn completion_call_type(&mut self, method: crate::DefId, reply_ty: &Ty) -> Ty {
        let (success, failure) = match reply_ty.as_result() {
            Some((success, failure)) if self.receive_fails_methods.contains(&method) => {
                (success.clone(), failure.clone())
            }
            _ => (reply_ty.clone(), Ty::never_type()),
        };
        Ty::result(success, Ty::actor_error(failure))
    }

    pub(super) fn completion_request_type(
        &mut self,
        method: crate::DefId,
        reply: &Ty,
        receiver: &Ty,
        policy: SendPolicy,
        params: &[Ty],
    ) -> Ty {
        let completion = self.completion_call_type(method, reply);
        if policy != SendPolicy::Reject {
            return completion;
        }
        let request_head = self.register_request_protocol(method);
        let (success, error) = completion.as_result().unwrap();
        let Ty::Named { args, .. } = error else {
            unreachable!()
        };
        let failure = args[0].clone();
        let target = delivery::policy_view_parts(receiver).map_or(receiver, |(target, _)| target);
        let params = if self.is_lambda_actor_method(method) {
            params.to_vec()
        } else {
            let Some((params, _)) = self.request_signature(method, target) else {
                return Ty::Error;
            };
            params
        };
        let request = delivery::message_type(
            target.clone(),
            delivery::request_type(
                request_head,
                Ty::Tuple(params),
                success.clone(),
                failure.clone(),
            ),
            policy,
        );
        Ty::result(
            success.clone(),
            Ty::actor_error_with_request(failure, request),
        )
    }

    /// Specialize the declaration's protocol, never the argument expression's
    /// pre-coercion type, before sealing the runtime wrapper.
    fn request_signature(&self, method: crate::DefId, target: &Ty) -> Option<(Vec<Ty>, Ty)> {
        let signature = self.fn_sigs.get(&method)?;
        let Ty::Named { head, args } = target.as_local_actor_ref()? else {
            return None;
        };
        let declaration = self.head_type_def(*head)?;
        let substitutions = declaration
            .type_params
            .iter()
            .copied()
            .zip(args.iter().cloned())
            .collect::<std::collections::HashMap<_, _>>();
        let resolve = |ty: &Ty| {
            self.subst
                .resolve(&ty.substitute_type_params_parallel(&substitutions))
        };
        Some((
            signature
                .params
                .iter()
                .map(|parameter| resolve(&parameter.ty))
                .collect(),
            resolve(&signature.return_type),
        ))
    }

    /// A protocol witness has no runtime fields. Its identity is the checked
    /// receive declaration; its parameters preserve the concrete signature.
    /// Register it here so later specialization consumes checker facts even
    /// when the request has crossed a binding or generic function boundary.
    fn register_request_protocol(&mut self, id: crate::DefId) -> crate::NominalHead {
        let name = self.defs.path(id).to_string();
        self.type_defs
            .entry(crate::NominalId::from_minted_declaration(id))
            .or_insert_with(|| super::TypeDef {
                kind: super::TypeDefKind::Struct,
                name: name.clone(),
                type_params: ["Params", "Reply", "Failure"]
                    .iter()
                    .enumerate()
                    .map(|(index, name)| {
                        crate::ParamHead::new(
                            crate::TypeParamId::new(id, index),
                            hew_parser::ast::Symbol::intern(name),
                        )
                    })
                    .collect(),
                bounds: super::ParamBounds::default(),
                fields: std::collections::HashMap::new(),
                field_order: Vec::new(),
                variants: std::collections::HashMap::new(),
                implicit_variant_fields: std::collections::HashMap::default(),
                methods: std::collections::HashMap::new(),
                doc_comment: None,
                is_indirect: false,
            });
        crate::NominalHead::new(crate::NominalId::from_minted_declaration(id), &name)
    }

    #[allow(
        clippy::too_many_arguments,
        reason = "the sealed protocol supplies the complete recovery contract"
    )]
    fn check_request_recovery(
        &mut self,
        receiver: &Spanned<Expr>,
        message: &Ty,
        target: &Ty,
        policy: SendPolicy,
        handler: crate::DefId,
        params: &Ty,
        success: &Ty,
        failure: &Ty,
        method: &str,
        args: &[CallArg],
        span: &Span,
    ) -> Ty {
        let redirect = match (method, args) {
            ("retry", []) => false,
            ("to", [arg]) if arg.name().is_none() => true,
            _ => {
                self.report_error(
                    TypeErrorKind::InvalidOperation,
                    span,
                    "a returned request supports `.retry()` and `.to(actor)`".into(),
                );
                return Ty::Error;
            }
        };
        let mut destination = target.clone();
        let mut destination_method = handler;
        if redirect {
            let argument = args[0].expr();
            let ty = self.synthesize(&argument.0, &argument.1);
            destination = self.subst.resolve(&ty);
            if self.is_lambda_actor_method(handler) {
                self.expect_type(target, &destination, &argument.1);
            } else {
                let Some(Ty::Named { head, .. }) = destination.as_local_actor_ref() else {
                    self.report_error(
                        TypeErrorKind::InvalidOperation,
                        &argument.1,
                        "request redirection requires a compatible actor handle".into(),
                    );
                    return Ty::Error;
                };
                let handler_name = self.defs.name(handler);
                let redirected = self.actor_member(
                    *head,
                    handler_name.as_str(),
                    crate::DeclarationKind::ActorReceive,
                );
                let signature = redirected
                    .and_then(|redirected| self.request_signature(redirected, &destination));
                let compatible =
                    redirected
                        .zip(signature)
                        .is_some_and(|(redirected, (parameters, reply))| {
                            Ty::Tuple(parameters) == *params
                                && self.completion_call_type(redirected, &reply)
                                    == Ty::result(success.clone(), Ty::actor_error(failure.clone()))
                        });
                let Some(redirected) = redirected.filter(|_| compatible) else {
                    self.report_error(TypeErrorKind::InvalidOperation, &argument.1,
                    format!("request for `{}` cannot be redirected to `{}::{handler_name}`: the handler name, parameters and reply must agree",
                        self.defs.path(handler),
                        self.defs.path(head.nominal().map_or(handler, crate::NominalId::declaration))));
                    return Ty::Error;
                };
                destination_method = redirected;
            }
        }
        self.mark_expr_moved(&receiver.0, &receiver.1);
        let destination_head = self.register_request_protocol(destination_method);
        self.actor_delivery_calls.insert(
            SpanKey::in_module(span, self.current_module_idx),
            ActorDeliveryCall::Resume {
                policy,
                source_method: handler,
                method: destination_method,
                redirect,
            },
        );
        self.record_submission_suspension(span, true);
        if redirect {
            delivery::redirected_request(
                destination,
                destination_head,
                params,
                success,
                failure,
                policy,
            )
        } else {
            delivery::request_result(success, failure, message.clone())
        }
    }

    pub(super) fn reject_sealed_delivery_access(&mut self, ty: &Ty, span: &Span) -> bool {
        match delivery::sealed_fields(ty) {
            Some(delivery::SealedFields::ActorIdentity | delivery::SealedFields::TraceIdentity)
                if self.current_module.as_deref() == Some("std.builtins") =>
            {
                false
            }
            Some(
                delivery::SealedFields::InterceptorToken | delivery::SealedFields::ActorIdentity,
            ) => {
                self.report_error(
                    TypeErrorKind::InterceptEscape,
                    span,
                    "interceptor token fields and actor identity construction are sealed"
                        .to_string(),
                );
                true
            }
            Some(delivery::SealedFields::TraceIdentity) => {
                self.report_error(TypeErrorKind::TraceContext, span,
                    "trace and span identifiers are opaque. Compare them directly or format them with Display".into());
                true
            }
            Some(delivery::SealedFields::MetadataKey) => {
                self.report_error(
                    TypeErrorKind::MetaKey,
                    span,
                    "metadata key fields are sealed. Declare a constant with `MetaKey.new()`"
                        .into(),
                );
                true
            }
            Some(delivery::SealedFields::Delivery) => {
                self.report_error(TypeErrorKind::InvalidOperation, span,
                    "actor message and view fields are sealed; use receive calls, `mailbox`, `policy`, `.retry` and `.to`".to_string());
                true
            }
            None => false,
        }
    }
}

/// Depth-first walk of the completion-call graph, reporting the first time it
/// re-enters a handler already on the current path.
fn walk<'a>(
    node: crate::DefId,
    edges: &std::collections::BTreeMap<crate::DefId, Vec<(crate::DefId, &'a Span)>>,
    path: &mut Vec<(crate::DefId, &'a Span)>,
    findings: &mut Vec<(Vec<crate::DefId>, Span)>,
    reported: &mut std::collections::BTreeSet<Vec<crate::DefId>>,
) {
    for (callee, span) in edges.get(&node).into_iter().flatten() {
        if let Some(entry) = path.iter().position(|(handler, _)| handler == callee) {
            let mut ring: Vec<crate::DefId> =
                path[entry..].iter().map(|(handler, _)| *handler).collect();
            ring.push(*callee);
            let mut key = ring.clone();
            key.sort();
            key.dedup();
            if reported.insert(key) {
                findings.push((ring, (*span).clone()));
            }
            continue;
        }
        path.push((*callee, span));
        walk(*callee, edges, path, findings, reported);
        path.pop();
    }
}
