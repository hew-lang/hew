#[allow(
    clippy::wildcard_imports,
    reason = "submodules mirror the legacy check namespace during the split"
)]
use super::*;

#[derive(Clone, Debug)]
pub(super) struct DeferredProjectionCheck {
    expected: Ty,
    actual: Ty,
    span: Span,
}

fn has_pending_projection(ty: &Ty) -> bool {
    (matches!(ty, Ty::AssocType { .. }) && ty.has_inference_var())
        || ty.any_child(&has_pending_projection)
}

pub(super) fn numeric_mismatch(actual: &Ty, expected: &Ty, span: &Span) -> TypeError {
    let from = actual.user_facing().to_string();
    let to = expected.user_facing().to_string();
    TypeError::new(
        TypeErrorKind::Mismatch {
            actual: from.clone(),
            expected: to.clone(),
        },
        span.clone(),
        format!("cannot implicitly convert `{from}` to `{to}`; use an explicit `as {to}` cast"),
    )
}

/// Resolve the common integer type for two operands, or `None` when they cannot
/// implicitly combine.
///
/// `ptr_width` (32 on `wasm32`, 64 native) is forwarded to
/// [`integer_type_info`]; it is only consulted for diagnostics / width queries
/// and never changes the fixed-width outcome.
///
/// Platform-sized `Isize`/`Usize` are handled by exact-type arms, NOT by the
/// fixed-width "pick the wider" rule. On a 64-bit target `isize` is 64-bit
/// signed exactly like `i64`, but Hew keeps them distinct: `isize` combines
/// only with `isize` (and an open literal), `usize` only with `usize`. Falling
/// into the width comparison would wrongly admit `isize op i64` — implicit
/// cross-width/cross-platform coercion stays a checker error (explicit `as`
/// required).
pub(super) fn common_integer_type(a: &Ty, b: &Ty, ptr_width: u8) -> Option<Ty> {
    match (a, b) {
        (Ty::IntLiteral { .. }, Ty::IntLiteral { .. }) => return Some(a.clone()),
        (Ty::IntLiteral { .. }, ty) | (ty, Ty::IntLiteral { .. })
            if integer_type_info(ty, ptr_width).is_some() =>
        {
            return Some(ty.clone());
        }
        // Platform-sized integers combine only with themselves: `isize` with
        // `isize`, `usize` with `usize`. Any other partner (including the
        // same-width fixed type `i64`/`u64`) is rejected here so the
        // width-comparison fallthrough below cannot silently fuse them.
        (Ty::Isize, Ty::Isize) => return Some(Ty::Isize),
        (Ty::Usize, Ty::Usize) => return Some(Ty::Usize),
        (Ty::Isize | Ty::Usize, _) | (_, Ty::Isize | Ty::Usize) => return None,
        _ => {}
    }
    let a_info = integer_type_info(a, ptr_width)?;
    let b_info = integer_type_info(b, ptr_width)?;
    if a_info.signed != b_info.signed {
        return None;
    }
    if a_info.width >= b_info.width {
        Some(a.clone())
    } else {
        Some(b.clone())
    }
}

/// Resolve the common numeric type for two operands or branch values, or
/// `None` when they cannot combine. Integers follow [`common_integer_type`];
/// floats meet at the wider float; an integer meets a float only when one side
/// is still an open literal.
pub(super) fn common_numeric_type(a: &Ty, b: &Ty, ptr_width: u8) -> Option<Ty> {
    let concrete_mix = |int: &Ty, float: &Ty| {
        integer_type_info(int, ptr_width).is_some() && float.is_float() && !float.is_float_literal()
    };
    if concrete_mix(a, b) || concrete_mix(b, a) {
        return None;
    }
    if a.is_float() && b.is_float() {
        if *a == Ty::F64 || *b == Ty::F64 {
            Some(Ty::F64)
        } else if *a == Ty::F32 || *b == Ty::F32 {
            Some(Ty::F32)
        } else {
            Some(a.clone())
        }
    } else if a.is_float() && b.is_integer() {
        Some(a.clone())
    } else if a.is_integer() && b.is_float() {
        Some(b.clone())
    } else {
        common_integer_type(a, b, ptr_width)
    }
}

pub(super) fn cast_is_valid(actual: &Ty, target: &Ty) -> bool {
    // An expression or type that failed to check already has its own error.
    if matches!(actual, Ty::Error) || matches!(target, Ty::Error) {
        return true;
    }
    crate::resolved_ty::ExplicitCastClass::can_cast(
        crate::resolved_ty::ExplicitCastClass::of_ty(actual),
        crate::resolved_ty::ExplicitCastClass::of_ty(target),
    )
}

impl Checker {
    fn dyn_assoc_bindings_complete(
        trait_info: &TraitInfo,
        bound: &crate::ty::TraitObjectBound,
    ) -> bool {
        let missing_assoc: Vec<String> = trait_info
            .associated_types
            .iter()
            .filter(|assoc| {
                !bound
                    .assoc_bindings
                    .iter()
                    .any(|(assoc_name, _)| assoc_name == &assoc.name)
            })
            .map(|assoc| assoc.name.clone())
            .collect();
        if !missing_assoc.is_empty() {
            // Resolver-produced trait-object bounds already emitted the typed
            // MissingAssocTypeBinding diagnostic. The coercion phase gates on
            // the same invariant without re-reporting it.
            return false;
        }
        true
    }

    fn validate_dyn_assoc_binding_projections(
        &mut self,
        trait_name: &str,
        bound: &TraitRef,
        concrete_type: &Ty,
        span: &Span,
    ) -> bool {
        for (assoc_name, binding_ty) in &bound.assoc {
            let Some(projected) = self
                .bound_associated_type(concrete_type, bound, *assoc_name)
                // `W.Item` is a type of its own while `W` is a parameter. Any
                // other projection found no impl to answer it.
                .map(|ty| self.intern_associated_schema_type(&ty))
                .filter(|ty| !matches!(ty, Ty::AssocType { .. }))
            else {
                self.report_error(
                    TypeErrorKind::AssocTypeProjectionFailed {
                        type_name: concrete_type.user_facing().to_string(),
                        trait_name: trait_name.to_string(),
                        assoc_name: assoc_name.to_string(),
                    },
                    span,
                    format!(
                        "could not project associated type `<{} as {trait_name}>.{assoc_name}` while checking `dyn {trait_name}<{assoc_name} = {}>`; ensure the impl for `{}` defines `type {assoc_name} = ...`",
                        concrete_type.user_facing(),
                        binding_ty.user_facing(),
                        concrete_type.user_facing()
                    ),
                );
                return false;
            };
            if projected != self.intern_associated_schema_type(binding_ty) {
                self.report_error(
                    TypeErrorKind::Mismatch {
                        expected: projected.user_facing().to_string(),
                        actual: binding_ty.user_facing().to_string(),
                    },
                    span,
                    format!(
                        "`dyn {trait_name}<{assoc_name} = {}>` does not match `{}`'s impl binding `{trait_name}.{assoc_name} = {}`",
                        binding_ty.user_facing(),
                        concrete_type.user_facing(),
                        projected.user_facing()
                    ),
                );
                return false;
            }
        }
        true
    }

    fn validate_dyn_object_safety(
        &mut self,
        trait_name: &str,
        trait_info: &TraitInfo,
        span: &Span,
    ) -> bool {
        for method in &trait_info.methods {
            if !method.params.first().is_some_and(|param| param.is_receiver) {
                self.report_error_with_suggestions(
                    TypeErrorKind::TraitNotObjectSafe {
                        trait_name: trait_name.to_string(),
                        method_name: method.name.to_string(),
                        reason: "associated function",
                    },
                    span,
                    format!(
                        "trait `{trait_name}` is not object-safe: `{}` has no `self` receiver",
                        method.name
                    ),
                    vec!["add a `self` receiver".to_string()],
                );
                return false;
            }
            if method.type_params.as_ref().is_some_and(|tp| !tp.is_empty()) {
                self.report_error(
                    TypeErrorKind::TraitNotObjectSafe {
                        trait_name: trait_name.to_string(),
                        method_name: method.name.to_string(),
                        reason: "generic method",
                    },
                    span,
                    format!(
                        "trait `{}` is not object-safe: method `{}` has generic parameters; \
                         remove the type parameters or avoid `dyn {}` here",
                        trait_name, method.name, trait_name
                    ),
                );
                return false;
            }
            if let Some(ret) = method.return_type.as_ref() {
                if type_expr_mentions_self(&ret.0) {
                    self.report_error(
                        TypeErrorKind::TraitNotObjectSafe {
                            trait_name: trait_name.to_string(),
                            method_name: method.name.to_string(),
                            reason: "Self-returning method",
                        },
                        span,
                        format!(
                            "trait `{}` is not object-safe: method `{}` returns `Self`; \
                             v0.5 dyn-dispatch cannot recover the concrete type",
                            trait_name, method.name
                        ),
                    );
                    return false;
                }
            }
        }
        true
    }

    /// Does the concrete actor type `actor_name` satisfy the handler trait
    /// `trait_name` by virtue of its `receive fn`s?
    ///
    /// Active-mode handler traits (`TlsHandler`, `WebSocketHandler`)
    /// are satisfied *structurally by an actor's receive functions*, not by an
    /// explicit `impl Trait for Actor` block: the actor declares
    /// `receive fn on_data(bytes)` / `receive fn on_close()` and the runtime
    /// delivers reactor events to those handlers as mailbox messages. There is
    /// no method-receiver, no vtable, and no `impl` — so
    /// `type_implements_trait` does not recognize the relationship. This predicate closes that gap, which is
    /// exactly why the pre-existing `WebSocketHandler` attach pattern had no
    /// working caller.
    ///
    /// The actor satisfies the trait when, for every trait method, the actor
    /// has a `receive fn` of the same name whose parameter types match the
    /// trait method's parameter types. The actor's protocol descriptor (built
    /// once the receive-fn signatures are known) is the authority for the
    /// handler set and their parameter types.
    pub(super) fn actor_satisfies_handler_trait(
        &mut self,
        actor_name: &str,
        trait_id: crate::DefId,
    ) -> bool {
        let Some(trait_info) = self.trait_info(trait_id).cloned() else {
            return false;
        };
        // A trait with no methods is never "satisfied" implicitly.
        if trait_info.methods.is_empty() {
            return false;
        }
        let Some(descriptor) = self.actor_protocol_descriptors.get(actor_name).cloned() else {
            return false;
        };
        for method in &trait_info.methods {
            let Some(handler) = descriptor
                .handlers
                .iter()
                .find(|h| h.name == method.name.name.as_str())
            else {
                return false;
            };
            let Some(trait_sig) = self.lookup_trait_method(trait_id, method.name.name.as_str())
            else {
                return false;
            };
            if trait_sig.params.len() != handler.param_tys.len() {
                return false;
            }
            for (trait_param, handler_param) in
                trait_sig.params.iter().zip(handler.param_tys.iter())
            {
                if trait_param.ty != handler_param.to_ty() {
                    return false;
                }
            }
        }
        true
    }

    /// Is `trait_name` an active-mode *handler* trait — one whose methods take
    /// no `self` receiver and are therefore satisfied structurally by an actor's
    /// `receive fn`s (e.g. `TlsHandler`, `WebSocketHandler`), rather than
    /// by a vtable-dispatched `impl`?
    ///
    /// The parser names every receiver parameter `self` (and types it `Self`),
    /// so a trait method with no first parameter named `self` is a non-receiver
    /// (handler-shaped) method. A trait is handler-style when it declares at
    /// least one method and EVERY method is non-receiver. The empty-method case
    /// is not handler-style (it can never be satisfied by receive fns; the
    /// conservative empty-trait rule applies).
    ///
    /// This gate is what keeps the `Actor`'s own actor-handle type →
    /// `Handler`'s coercion honest: for a handler trait, only the structural receive-fn
    /// satisfaction is lowerable, so an explicit `impl` must not admit the
    /// coercion.
    pub(super) fn trait_is_handler_style(&self, trait_id: crate::DefId) -> bool {
        let Some(trait_info) = self.trait_info(trait_id) else {
            return false;
        };
        if trait_info.methods.is_empty() {
            return false;
        }
        trait_info.methods.iter().all(|method| {
            method
                .params
                .first()
                .is_none_or(|first| first.name.name != hew_parser::ast::sym::SELF_VALUE)
        })
    }

    /// Whether an expression is a numeric literal or a constant of a default
    /// width, whose written value decides which contextual types it takes.
    pub(super) fn is_coercible_numeric(&mut self, expr: &Expr, span: &Span) -> bool {
        is_integer_literal(expr)
            || is_float_literal(expr)
            || self.numeric_constant(expr, span).is_some()
    }

    /// Unify two branch types (if/else, if-let/else).
    ///
    /// - If one branch diverges (`Never`), returns the other branch's type.
    /// - If either branch is `Unit`, the expression evaluates to `Unit`.
    /// - Otherwise, unifies the two types and returns the then-branch type.
    pub(super) fn unify_branches(&mut self, then_ty: &Ty, else_ty: &Ty, span: &Span) -> Ty {
        if matches!(then_ty, Ty::Never) {
            return else_ty.clone();
        }
        if matches!(else_ty, Ty::Never) {
            return then_ty.clone();
        }
        if *then_ty == Ty::Unit || *else_ty == Ty::Unit {
            return Ty::Unit;
        }
        let then_resolved = self.subst.resolve(then_ty);
        let else_resolved = self.subst.resolve(else_ty);
        if let (Some((ay, ar)), Some((by, br))) =
            (then_resolved.as_generator(), else_resolved.as_generator())
        {
            self.expect_type(ay, by, span);
            self.expect_type(ar, br, span);
            let yields = self.subst.resolve(ay);
            let returns = self.subst.resolve(ar);
            return match (&then_resolved, &else_resolved) {
                (Ty::Generator { producers: a, .. }, Ty::Generator { producers: b, .. }) => {
                    let mut producers = a.clone();
                    for producer in b {
                        if !producers.contains(producer) {
                            producers.push(producer.clone());
                        }
                    }
                    Ty::Generator {
                        yields: Box::new(yields),
                        returns: Box::new(returns),
                        producers,
                    }
                }
                _ => Ty::generator(yields, returns),
            };
        }
        // A literal branch takes the other branch's type, and two concrete
        // numeric types join only when equal, as `match` arms and bindings do.
        match (
            then_resolved.is_numeric_literal(),
            else_resolved.is_numeric_literal(),
        ) {
            (true, false) if else_resolved.is_numeric() => {
                self.expect_type(&else_resolved, &then_resolved, span);
                return self.subst.resolve(&else_resolved);
            }
            (false, true) if then_resolved.is_numeric() => {
                self.expect_type(&then_resolved, &else_resolved, span);
                return self.subst.resolve(&then_resolved);
            }
            _ => {}
        }
        if then_resolved.is_numeric_literal() && else_resolved.is_numeric_literal() {
            if let Some(common_ty) =
                common_numeric_type(&then_resolved, &else_resolved, self.pointer_width())
            {
                for branch in [&then_resolved, &else_resolved] {
                    if branch.is_numeric_literal() {
                        self.expect_type(&common_ty, branch, span);
                    }
                }
                return self.subst.resolve(&common_ty);
            }
        }
        if then_resolved.contains_callable() || else_resolved.contains_callable() {
            return self.join_callable_values(&then_resolved, &else_resolved, span);
        }
        self.expect_type(then_ty, else_ty, span);
        self.subst.resolve(then_ty)
    }

    /// Run a non-diagnostic unification probe without bypassing nominal-owner
    /// identity. Callers that use unification for inference, coercion trials,
    /// or associated-type projection must route through this helper; raw
    /// suffix unification has no lexical/import context and cannot distinguish
    /// a legal alias from a same-leaf foreign owner.
    pub(super) fn try_unify_with_owner_identity(&mut self, expected: &Ty, actual: &Ty) -> bool {
        let expected_resolved = self.normalize_for_use(expected);
        let actual_resolved = self.normalize_for_use(actual);
        if self.callable_erasure_loses_obligation(&expected_resolved, &actual_resolved) {
            return false;
        }
        self.relate_in_scope(&expected_resolved, &actual_resolved)
    }

    /// Run invariant unification against an isolated substitution.
    ///
    /// Callable joins use a trial substitution spanning every parameter and
    /// the return type. A failed relation restores the trial to its state at
    /// entry, so this helper is safe for other speculative invariant probes.
    pub(super) fn try_unify_invariant(
        subst: &mut crate::ty::Substitution,
        expected: &Ty,
        actual: &Ty,
    ) -> bool {
        let expected_resolved = subst.resolve(expected);
        let actual_resolved = subst.resolve(actual);
        let snapshot = subst.snapshot();
        if crate::unify::unify(subst, &expected_resolved, &actual_resolved).is_ok() {
            true
        } else {
            subst.restore(snapshot);
            false
        }
    }

    /// Ordinary unification needs the declaration's `Num` evidence when an
    /// open integer meets a parameter, even inside an invariant aggregate.
    pub(super) fn relate_in_scope(&mut self, expected: &Ty, actual: &Ty) -> bool {
        self.relate_under_bounds(expected, actual, &|_, _| false)
    }

    fn relate_under_bounds(
        &mut self,
        expected: &Ty,
        actual: &Ty,
        defer_width: &dyn Fn(&Ty, &Ty) -> bool,
    ) -> bool {
        if (expected.contains_open_literal() && actual.has_type_parameters())
            || (actual.contains_open_literal() && expected.has_type_parameters())
        {
            let mut trial = self.subst.snapshot();
            if crate::unify::coerce_in_scope(
                &mut trial,
                expected,
                actual,
                &|ty| self.is_numeric_parameter(ty),
                defer_width,
            )
            .is_ok()
            {
                self.subst = trial;
                return true;
            }
            return false;
        }
        crate::unify::coerce_in_scope(&mut self.subst, expected, actual, &|_| false, defer_width)
            .is_ok()
    }

    /// A scalar width discovered anywhere in an aggregate belongs to the
    /// expression that required it. Publish its constraints only when the
    /// complete structural and callable relation succeeds.
    fn coerce_with_obligations(&mut self, expected: &Ty, actual: &Ty, span: &Span) -> bool {
        let requirements = std::cell::RefCell::new(Vec::new());
        let coerced = self.relate_under_bounds(expected, actual, &|literal, width| {
            requirements
                .borrow_mut()
                .push((literal.clone(), width.clone()));
            true
        });
        if coerced {
            for (literal, width) in requirements.into_inner() {
                self.require_literal_width(literal, width, span);
            }
            self.record_suspension_obligations(expected, actual, span);
        }
        coerced
    }

    /// Retain receiver inference from ordinary tuple elements so the complete
    /// tuple relation can be retried after its projections settle.
    fn infer_tuple_projection_inputs(&mut self, expected: &Ty, actual: &Ty) -> bool {
        if !has_pending_projection(expected) && !has_pending_projection(actual) {
            return self.try_unify_with_owner_identity(expected, actual);
        }
        if let (Ty::Tuple(expected), Ty::Tuple(actual)) = (expected, actual) {
            return expected.len() == actual.len()
                && expected.iter().zip(actual).all(|(expected, actual)| {
                    self.infer_tuple_projection_inputs(expected, actual)
                });
        }
        true
    }

    /// Offer the impls that would let `actual` become the trait object, on the
    /// mismatch just reported.
    fn offer_missing_impls(&mut self, expected: &Ty, actual: &Ty) {
        let Some((actual, unmet)) = self.unmet_object_bound(expected, actual) else {
            return;
        };
        let fix = self.impl_fix(&actual, &unmet);
        if let Some(error) = self.errors.last_mut() {
            error.fixes.extend(fix);
        }
    }

    /// Two closure literals never share a type; a binding that holds either
    /// needs the written callable type.
    fn report_type_mismatch(&mut self, expected: &Ty, actual: &Ty, span: &Span) {
        if let (Some((target, required, _)), Some((source, supplied, _))) =
            (expected.callable_signature(), actual.callable_signature())
        {
            // Explicitly suspending values fail coercion before effect solving.
            if target.wait == crate::CallableWait::Nowait
                && source.wait == crate::CallableWait::Suspends
                && self
                    .effect_graph
                    .filter_arguments
                    .contains(&SpanKey::in_module(span, self.current_module_idx))
            {
                self.report_error(
                    TypeErrorKind::Mismatch {
                        expected: expected.user_facing().to_string(),
                        actual: actual.user_facing().to_string(),
                    },
                    span,
                    super::effects::FILTER_WAIT_ADVICE.to_owned(),
                );
                return;
            }
            if let Some(slot) = required.iter().zip(supplied).position(|(expected, actual)| {
                matches!((expected.ty.callable_signature(), actual.ty.callable_signature()),
                    (Some((a, _, _)), Some((b, _, _))) if a.wait == crate::CallableWait::Parameter && b.wait == crate::CallableWait::Nowait)
            }) {
                self.report_error(
                    TypeErrorKind::Mismatch {
                        expected: "transparent callback".into(),
                        actual: "non-waiting callback".into(),
                    },
                    span,
                    format!("parameter {} must accept a waiting callback (`fn` or `fn[suspends]`), but the supplied function requires a non-waiting callback", slot + 1),
                );
                return;
            }
        }
        let (expected_label, actual_label) = disambiguate_mismatch_labels(expected, actual);
        let kind = TypeErrorKind::Mismatch {
            expected: expected_label.clone(),
            actual: actual_label.clone(),
        };
        if self.report_uncalled_function(kind.clone(), span, actual, Some(expected)) {
            return;
        }
        if matches!((expected, actual), (Ty::Closure { .. }, Ty::Closure { .. })) {
            self.report_error_with_suggestions(
                TypeErrorKind::ClosureShapeMismatch,
                span,
                "type mismatch: closures require compatible callable shapes".to_string(),
                vec!["use closures with matching parameter and return types".to_string()],
            );
        } else if expected.is_shared_trait_object()
            && *actual != Ty::Error
            && !self
                .type_satisfies_trait(actual, crate::DefTable::predicate(crate::Predicate::Clone))
        {
            self.report_error_with_suggestions(
                kind,
                span,
                format!("`{actual_label}` cannot become `{expected_label}` because it does not implement `Clone`"),
                vec!["omit `+ Clone` to transfer a single owner, or box a cloneable value".to_string()],
            );
        } else if *expected != Ty::Error && *actual != Ty::Error {
            let help = self
                .mismatch_help(expected, actual)
                .or_else(|| self.unmet_object_bound_help(expected, actual));
            self.report_error_with_spelling_suggestions(
                kind,
                span,
                None,
                format!("type mismatch: expected `{expected_label}`, found `{actual_label}`"),
                Vec::new(),
                help.into_iter().collect(),
            );
            self.offer_missing_impls(expected, actual);
            let repeatable = self
                .subst
                .resolve(expected)
                .callable_signature()
                .is_some_and(|(required, _, _)| required.call != crate::CallableCallMode::Once);
            if repeatable {
                if let Some(mut error) = self.errors.pop() {
                    if let Some(capture) = self.call_once_capture(actual) {
                        error = self.explain_call_once(error, capture);
                    }
                    self.errors.push(error);
                }
            }
            self.prioritize_closure_contract(expected, actual);
            // A closure called too often still settles the result its caller
            // infers, so the mismatch is the only error.
            if let (Some((_, _, expected)), Some((found, _, actual))) =
                (expected.callable_signature(), actual.callable_signature())
            {
                if found.call == crate::CallableCallMode::Once {
                    let _ = crate::unify::unify(&mut self.subst, expected, actual);
                }
            }
        }
    }

    /// A binding can be checked before the call which constrains its
    /// parameter types. Put the contract before errors inside that closure,
    /// preserving unrelated errors and other calls in their original order.
    fn prioritize_closure_contract(&mut self, expected: &Ty, actual: &Ty) {
        let Ty::Closure {
            identity: effects::EffectBody::Closure(site),
            params,
            ..
        } = actual
        else {
            return;
        };
        let Some((_, required, _)) = expected.callable_signature() else {
            return;
        };
        if site.module_idx != self.current_module_idx
            || !required.iter().zip(params).any(|(a, b)| a.ty != b.ty)
        {
            return;
        }
        let Some((contract, previous)) = self.errors.split_last_mut() else {
            return;
        };
        let Some(first) = previous.iter().position(|error| {
            error.source_module == contract.source_module
                && error.span.start >= site.start
                && error.span.end <= site.end
                && matches!(error.kind, TypeErrorKind::Mismatch { .. })
        }) else {
            return;
        };
        self.errors[first..].rotate_right(1);
    }

    /// Explain a missing request type or how to extract an expected payload.
    fn mismatch_help(&self, expected: &Ty, actual: &Ty) -> Option<String> {
        let expected = self.subst.resolve(expected);
        let actual = self.subst.resolve(actual);
        if let Ty::Task(result) = &actual {
            if **result == expected {
                return Some(format!(
                    "use `await` on the task to get its `{}` result",
                    result.user_facing()
                ));
            }
        }
        if let Some((ok, error)) = actual.as_result() {
            let missing_request = matches!(
                expected.as_result(),
                Some((_, Ty::Named { head, args }))
                    if *head == crate::KnownDecl::ActorError.head()
                        && args.get(1) == Some(&Ty::never_type())
            );
            if missing_request && completion_request(error).is_some() {
                return Some(format!(
                    "use `{}` to infer the sealed request returned if admission is refused",
                    error.user_facing()
                ));
            }
            if self.subst.resolve(ok) != expected {
                return None;
            }
            let actor_call = matches!(
                self.subst.resolve(error),
                Ty::Named { head, .. } if head == crate::KnownDecl::ActorError.head()
            );
            let what = if actor_call {
                "an actor call returns a `Result`, because the actor may fail before it replies"
            } else {
                "this is a `Result`"
            };
            return Some(format!(
                "{what}; get the value with `match`, `?`, or `.expect(\"reason\")`"
            ));
        }
        let Some(payload) = actual.as_option() else {
            return super::advice::conversion_help(&expected, &actual).map(str::to_string);
        };
        (self.subst.resolve(payload) == expected).then(|| {
            "this is an `Option`; get the value with `match`, `?`, `??` with a default, \
             or `.expect(\"reason\")`"
                .to_string()
        })
    }

    /// Which trait of a `dyn` target the value does not satisfy.
    fn unmet_object_bound(&mut self, expected: &Ty, actual: &Ty) -> Option<(Ty, TraitRef)> {
        let Ty::TraitObject { traits } = self.subst.resolve(expected) else {
            return None;
        };
        let actual = self.subst.resolve(actual);
        let unmet = traits
            .iter()
            .filter_map(TraitRef::from_object_bound)
            .find(|bound| !self.type_satisfies_bound(&actual, bound))?;
        Some((actual, unmet))
    }

    /// Say why the value does not satisfy a `dyn` target.
    fn unmet_object_bound_help(&mut self, expected: &Ty, actual: &Ty) -> Option<String> {
        let (actual, unmet) = self.unmet_object_bound(expected, actual)?;
        let lines = self.diagnose_bound_failure_suggestions(&actual, &unmet);
        (!lines.is_empty()).then(|| lines.join("; "))
    }

    /// A closure that is not `Send` only through generators it captures
    /// whose frames depend on the enclosing function's type parameters,
    /// supplied where a `send` callable is required. Each instance of the
    /// enclosing function decides it, so the closure is owed a `Send` proof
    /// per instance and passes here as `send`. A generator inside a captured
    /// tuple or closure is not decided this way: lowering reads the `Send` of
    /// each capture, and only a generator's is computed per instance.
    fn defer_generic_generator_callback(
        &mut self,
        expected: &Ty,
        actual: &Ty,
        span: &Span,
    ) -> Option<Ty> {
        let (required, _, _) = expected.callable_signature()?;
        let (provided, _, _) = actual.callable_signature()?;
        if !required.send || provided.send {
            return None;
        }
        let Ty::Closure {
            identity: super::effects::EffectBody::Closure(key),
            capabilities,
            params,
            ret,
            captures,
            ..
        } = actual
        else {
            return None;
        };
        let decided_per_instance = self.closure_capture_facts.get(key).is_some_and(|facts| {
            let mut local = facts.iter().filter(|capture| !capture.is_send).peekable();
            local.peek().is_some()
                && local.all(|capture| {
                    capture.ty.as_generator().is_some() && capture.ty.has_type_parameters()
                })
        });
        if !decided_per_instance {
            return None;
        }
        self.record_send_obligation(actual, span, &[super::effects::SendOperand::Transfer]);
        Some(Ty::Closure {
            capabilities: crate::CallableCapabilities {
                send: true,
                ..*capabilities
            },
            params: params.clone(),
            ret: ret.clone(),
            captures: captures.clone(),
            identity: super::effects::EffectBody::Closure(key.clone()),
        })
    }

    fn reject_local_callback(&mut self, expected: &Ty, actual: &Ty, span: &Span) -> bool {
        let Some((required, _, _)) = expected.callable_signature() else {
            return false;
        };
        let Some((provided, _, _)) = actual.callable_signature() else {
            return false;
        };
        if !required.send || provided.send {
            return false;
        }
        let capture = match actual.callable_body() {
            Ty::Closure {
                identity: super::effects::EffectBody::Closure(key),
                ..
            } => self
                .closure_capture_facts
                .get(key)
                .and_then(|captures| captures.iter().find(|capture| !capture.is_send)),
            _ => None,
        };
        let reason = capture.map_or_else(
            || {
                format!(
                    "the supplied callable `{}` does not guarantee Send",
                    actual.user_facing()
                )
            },
            |capture| {
                format!(
                    "capture `{}` of type `{}` is not Send",
                    capture.name,
                    capture.ty.user_facing()
                )
            },
        );
        let generator = capture
            .filter(|capture| capture.ty.contains_generator())
            .map(|capture| capture.ty.clone());
        self.report_error(
            TypeErrorKind::InvalidSend,
            span,
            format!("cannot supply `{}`: {reason}", expected.user_facing()),
        );
        if let Some(generator) = generator {
            self.refused_generator_captures
                .push((span.clone(), generator));
        }
        true
    }

    pub(super) fn expect_type(&mut self, expected: &Ty, actual: &Ty, span: &Span) {
        // Re-project any `Ty::AssocType` carriers whose `base` has become
        // concrete via prior substitution. Carriers with still-abstract
        // bases pass through unchanged and may collapse on a later call.
        let expected_projected = self.normalize_for_use(expected);
        let actual_projected = self.normalize_for_use(actual);
        let expected = &expected_projected;
        let deferred = self.defer_generic_generator_callback(expected, &actual_projected, span);
        let actual = deferred.as_ref().unwrap_or(&actual_projected);
        if self.reject_local_callback(expected, actual, span) {
            return;
        }
        if self.specialize_callable_value(expected, actual, span) {
            return;
        }
        if self.reject_callable_erasure(expected, actual, span) {
            return;
        }
        // Snapshot substitution so partial bindings are rolled back on failure
        let snapshot = self.relation_snapshot(expected, actual);
        if self.coerce_with_obligations(expected, actual, span) {
            self.record_generic_callable_coercion(actual, expected, span);
            return;
        }
        // Restore substitution to avoid partial corruption
        if let Some(snapshot) = snapshot {
            self.subst.restore(snapshot);
        }
        // A later argument can establish the receiver or the trait arguments
        // of a projection. Keep the comparison while checking each expression
        // and recording its ownership effects in source order.
        if self.deferred_argument_projections.is_some()
            && (has_pending_projection(expected) || has_pending_projection(actual))
        {
            if matches!((expected, actual), (Ty::Tuple(_), Ty::Tuple(_))) {
                let snapshot = self.subst.snapshot();
                if !self.infer_tuple_projection_inputs(expected, actual) {
                    self.subst.restore(snapshot);
                }
            }
            self.deferred_argument_projections
                .as_mut()
                .expect("the argument projection queue is active")
                .push(DeferredProjectionCheck {
                    expected: expected.clone(),
                    actual: actual.clone(),
                    span: span.clone(),
                });
            return;
        }
        let expected_resolved = self.subst.resolve(expected);
        let actual_resolved = self.subst.resolve(actual);
        // Allow concrete type → dyn Trait coercion when the type implements all traits.
        // Records a `DynCoercion` side-table entry for the downstream MIR and LLVM
        // vtable emitters, and rejects non-object-safe traits at the coercion site
        // with `E_TRAIT_NOT_OBJECT_SAFE` (v0.5 predicate: no generic methods, no
        // `Self`-returning methods).
        if let Ty::TraitObject { traits } = &expected_resolved {
            if self.defer_literal_conversion(
                ConversionSite::Dyn,
                &actual_resolved,
                &expected_resolved,
                span,
            ) || self.try_record_dyn_trait_coercion(traits, &actual_resolved, span)
            {
                return;
            }
        }
        // Actor-handle narrowing `C` → `T` when `C: T`.
        //
        // The active-mode `conn.attach(this)` surface needs a concrete
        // actor handle (`EchoConn`) to satisfy an extern that takes the
        // handler-trait handle (`TlsHandler`). An actor handle is an
        // opaque actor-ref pointer (`*mut HewActor`); its nominal
        // identity is purely a compile-time tag used for
        // `.send`/`.ask` message typing and (for handler traits) for
        // msg_id synthesis. Narrowing a concrete-actor pid to a
        // handler-trait pid is therefore pointer-identical at runtime — no
        // vtable, no side-table entry, no representation change. Accept it
        // in the type system only. Unlike `dyn Trait`, dispatch into the
        // handler does NOT go through a vtable: the reactor delivers
        // `on_data`/`on_close` as ordinary mailbox messages keyed by the
        // concrete actor's hash-derived `msg_id`s (synthesized at the
        // `attach` call site), so the trait erasure carries no runtime
        // payload here.
        if let (Some(expected_inner), Some(actual_inner)) = (
            expected_resolved.as_actor_handle(),
            actual_resolved.as_actor_handle(),
        ) {
            if let (
                Ty::Named {
                    head: trait_head, ..
                },
                Ty::Named {
                    head: concrete_head,
                    ..
                },
            ) = (expected_inner, actual_inner)
            {
                let trait_id = trait_head
                    .nominal()
                    .map(crate::NominalId::declaration)
                    .filter(|id| self.trait_info(*id).is_some());
                let concrete_name = concrete_head.registry_key();
                // Only a true trait-implementation narrowing is admitted.
                // Identical inner names would have unified above; reaching
                // here with equal names means a generic-arg mismatch that
                // must not be silently coerced.
                //
                // Satisfaction depends on the KIND of trait:
                //  - Handler trait (active-mode: methods take no `self`
                //    receiver, satisfied structurally by an actor's
                //    `receive fn`s): the ONLY lowerable path is
                //    `actor_satisfies_handler_trait`. `attach` codegen
                //    synthesizes the `on_data`/`on_close` `msg_id`s from the
                //    actor's receive-fn protocol descriptor; an explicit
                //    `impl TlsHandler for X {}` with no matching
                //    `receive fn`s carries nothing codegen can lower, so
                //    gating on `type_implements_trait` would admit a
                //    coercion that later fails closed with a late
                //    `E_CODEGEN`. Reject it here with an honest type error.
                //  - Ordinary (receiver-method) trait: an impl is the
                //    satisfaction authority.
                if let Some(trait_id) = trait_id {
                    let satisfied = if self.trait_is_handler_style(trait_id) {
                        self.actor_satisfies_handler_trait(concrete_name, trait_id)
                    } else {
                        self.type_implements_trait(actual_inner, trait_id)
                            || self.actor_satisfies_handler_trait(concrete_name, trait_id)
                    };
                    if satisfied {
                        return;
                    }
                }
            }
        }
        if (expected_resolved.is_numeric() || self.is_numeric_parameter(&expected_resolved))
            && (actual_resolved.is_numeric() || self.is_numeric_parameter(&actual_resolved))
        {
            let mut error = numeric_mismatch(&actual_resolved, &expected_resolved, span);
            error.source_module = self.current_diagnostic_source_module();
            self.errors.push(error);
            return;
        }
        self.report_type_mismatch(&expected_resolved, &actual_resolved, span);
        self.suggest_success_value_repair(&expected_resolved, &actual_resolved);
        self.suggest_result_value_repair(&expected_resolved, &actual_resolved, span);
    }

    pub(super) fn finish_argument_projection_checks(&mut self) {
        let mut checks = self
            .deferred_argument_projections
            .take()
            .unwrap_or_default();
        // A comparison that can now project may settle variables used in
        // other queued comparisons. Retry those before diagnosing a mismatch.
        loop {
            let count = checks.len();
            checks.retain(|check| {
                let expected = self.normalize_for_use(&check.expected);
                let actual = self.normalize_for_use(&check.actual);
                if has_pending_projection(&expected) || has_pending_projection(&actual) {
                    return true;
                }
                self.expect_type(&expected, &actual, &check.span);
                false
            });
            if checks.is_empty() || checks.len() == count {
                break;
            }
        }
        for check in checks {
            self.expect_type(&check.expected, &check.actual, &check.span);
        }
    }

    fn suggest_result_value_repair(&mut self, expected: &Ty, actual: &Ty, span: &Span) {
        let key = SpanKey::in_module(span, self.current_module_idx);
        if !self.direct_call_targets.contains_key(&key)
            && !self.resolved_calls.contains_key(&key)
            && !self.dyn_trait_method_calls.contains_key(&key)
            && !self.method_call_rewrites.contains_key(&key)
        {
            return;
        }
        let Some((success, failure)) = actual.as_result() else {
            return;
        };
        if *success != expected.materialize_literal_defaults() {
            return;
        }
        let propagates = self
            .current_failure_edge
            .as_ref()
            .is_some_and(|edge| self.normalize_for_use(edge) == *failure);
        if let Some(error) = self.errors.last_mut() {
            error.suggestions.push(if propagates {
                "propagate the failure with `?`, or recover with `handle`, `match` or `.expect(...)`".to_string()
            } else {
                "recover with `handle` or `match`, or use `.expect(...)` when failure should stop the program".to_string()
            });
        }
    }

    /// A success value where a `Result` is expected: a value return builds
    /// the `Result` itself, and a failure edge returns the value.
    fn suggest_success_value_repair(&mut self, expected: &Ty, actual: &Ty) {
        let Some((success, _)) = expected.as_result() else {
            return;
        };
        if actual.materialize_literal_defaults() != *success {
            return;
        }
        if let Some(error) = self.errors.last_mut() {
            error
                .suggestions
                .push("build the `Result`: `.Ok(value)`".to_string());
        }
    }

    /// Validate one trait bound used in `dyn` position against the concrete
    /// type being erased.
    ///
    /// Returns `None` when the trait is not registered, its
    /// associated types are unbound, the concrete type does not implement it,
    /// or a trait in its closure is not object-safe; the object-safety and
    /// projection checks report their own diagnostics.
    fn validate_dyn_trait_bound(
        &mut self,
        bound: &crate::ty::TraitObjectBound,
        concrete_type: &Ty,
        span: &Span,
    ) -> Option<()> {
        // Resolve the trait declaration; an unregistered trait can never be
        // object-safe (and the caller's type-implements check would already
        // have rejected it).
        let trait_id = bound.trait_id?;
        if let Some(predicate) = crate::DefTable::as_predicate(trait_id) {
            if !predicate.is_object_bound()
                || !bound.args.is_empty()
                || !bound.assoc_bindings.is_empty()
            {
                return None;
            }
            // Clone requires a concrete copy recipe. A resource may have
            // entirely copyable fields and still have only one owner.
            let satisfied = if predicate == crate::Predicate::Clone {
                let clone = TraitRef::from_object_bound(bound)?;
                self.prove_at_instances(span, |checker| {
                    checker.type_satisfies_bound(concrete_type, &clone)
                })
            } else {
                self.type_has_marker(
                    concrete_type,
                    crate::traits::MarkerTrait::of_predicate(predicate),
                )
            };
            return satisfied.then_some(());
        }
        let trait_info = self.trait_info(trait_id).cloned()?;
        if !Self::dyn_assoc_bindings_complete(&trait_info, bound) {
            return None;
        }

        // Object-safety predicate (v0.5):
        //   1. No generic methods.
        //   2. No `Self`-returning methods.
        // Both are rejected with `E_TRAIT_NOT_OBJECT_SAFE`.
        // Every trait whose methods reach the vtable must be object safe,
        // including the supertraits whose slots this bound publishes.
        let layout = self.dyn_layout(std::slice::from_ref(bound), span)?;
        let declaring: Vec<crate::DefId> = {
            let mut seen = rustc_hash::FxHashSet::default();
            std::iter::once(trait_id)
                .chain(layout.into_iter().map(|slot| slot.trait_id))
                .filter(|id| seen.insert(*id))
                .collect()
        };
        for declaring_id in declaring {
            let Some(info) = self.trait_info(declaring_id).cloned() else {
                continue;
            };
            let key = self.defs.path(declaring_id).to_string();
            if !self.validate_dyn_object_safety(&key, &info, span) {
                return None;
            }
        }

        let predicate = TraitRef::from_object_bound(bound)?;
        let nominal_impl = self.prove_at_instances(span, |checker| {
            checker.type_implements_trait_ref(concrete_type, &predicate)
        });
        if !nominal_impl {
            return None;
        }
        if !self.validate_dyn_assoc_binding_projections(
            &bound.trait_name,
            &predicate,
            concrete_type,
            span,
        ) {
            return None;
        }
        Some(())
    }

    /// Validate and record a `T → dyn Trait` coercion at `span`.  Walks every
    /// trait bound in the target trait-object type; if all bounds are
    /// satisfied and object-safe, inserts the (possibly multi-bound)
    /// [`DynCoercion`] into `dyn_trait_coercions` and returns `true`.
    ///
    /// Returns `false` when any bound is unsatisfied (caller falls through to
    /// the regular type-mismatch diagnostic) or when any bound failed
    /// object-safety (the diagnostic has already been emitted; returning
    /// `true` here would mask the error, returning `false` falls through to
    /// the mismatch diagnostic — the caller's outer `if expected != Error
    /// ...` guard suppresses the second emission when warranted).
    fn try_record_dyn_trait_coercion(
        &mut self,
        traits: &[crate::ty::TraitObjectBound],
        concrete_type: &Ty,
        span: &Span,
    ) -> bool {
        let coercion = self.at_proof_site(span, |checker| {
            checker.build_dyn_trait_coercion(traits, concrete_type, span)
        });
        let Some(coercion) = coercion else {
            return false;
        };
        self.dyn_trait_coercions
            .insert(SpanKey::in_module(span, self.current_module_idx), coercion);
        true
    }

    /// Record that the coercion at `span` puts the impl method `declaration`
    /// in a trait object's table, with the impl's type arguments there.
    fn record_erased_method(
        &mut self,
        declaration: crate::DefId,
        arguments: &HashMap<crate::ParamHead, Ty>,
        span: &Span,
    ) {
        let erased = (self.effect_graph.current_body.clone(), arguments.clone());
        let entries = self
            .effect_graph
            .erased_methods
            .entry((
                SpanKey::in_module(span, self.current_module_idx),
                declaration,
            ))
            .or_default();
        if !entries.contains(&erased) {
            entries.push(erased);
        }
    }

    /// Build the [`DynCoercion`] erasing `concrete_type` into `dyn traits`, or
    /// `None` when a bound is unsatisfied or not object-safe.
    fn build_dyn_trait_coercion(
        &mut self,
        traits: &[crate::ty::TraitObjectBound],
        concrete_type: &Ty,
        span: &Span,
    ) -> Option<DynCoercion> {
        if concrete_type.canonical_lowering_name().is_none()
            && !matches!(
                concrete_type,
                Ty::Named { .. } | Ty::Generator { .. } | Ty::Tuple(_) | Ty::Array(..)
            )
        {
            return None;
        }
        // Bail if any bound is unsatisfied or not object-safe.
        for bound in traits {
            self.validate_dyn_trait_bound(bound, concrete_type, span)?;
        }
        // The object can call each supertrait's methods, so their impls must
        // apply to the type. A refusal leaves the coercion standing.
        for bound in traits {
            if let Some(bound) = TraitRef::from_object_bound(bound) {
                self.require_bound_supertraits(&bound, concrete_type, span);
            }
        }

        // Fill the slot-effect obligations with the same concrete selections
        // that SIR queries when it builds a vtable.
        let layout = self.dyn_layout(traits, span)?;
        let mut fillers = Vec::new();
        let object = Ty::TraitObject {
            traits: traits.to_vec(),
        };
        if let Ok(receiver) = ResolvedTy::from_ty(
            &self
                .intern_associated_schema_type(concrete_type)
                .materialize_literal_defaults(),
        ) {
            for slot in layout {
                let written = TraitRef::from_object_bound(&traits[slot.bound])?;
                let Some(application) = self
                    .applied_trait_closure(&written, Some(concrete_type))
                    .into_iter()
                    .find(|application| application.trait_id == slot.declaring_trait)
                else {
                    continue;
                };
                let Some(trait_args) = application
                    .args
                    .iter()
                    .map(|ty| {
                        let ty = self.intern_associated_schema_type(&self.normalize_for_use(ty));
                        ResolvedTy::from_ty(&ty.materialize_literal_defaults()).ok()
                    })
                    .collect::<Option<Vec<_>>>()
                else {
                    continue;
                };
                // The table leaves out a method the object cannot call. An
                // instance of a generic body can still fill the slot.
                let callable = self
                    .unmet_dyn_clause(
                        &object,
                        slot.declaring_trait,
                        &application.args,
                        slot.method,
                    )
                    .is_none();
                if !callable && !object.has_type_parameters() {
                    continue;
                }
                if let Some(selection) = self.select_trait_method(
                    slot.declaring_trait,
                    slot.method,
                    &receiver,
                    &trait_args,
                ) {
                    // The vtable builds every other slot, called or not.
                    self.record_selected_implementation(
                        selection.declaration,
                        selection.impl_arguments.iter().map(ResolvedTy::to_ty),
                        span,
                    );
                    // The object's table holds this body, so it is
                    // instantiated here whether or not a call reaches it.
                    let substitution = self.selected_impl_substitution(&selection);
                    // The table holds the body whether or not a call reaches
                    // it, so the body's own clauses must hold of this type, as
                    // must the slot's wherever the object can call it.
                    // A refusal is reported here; the coercion itself stands so
                    // no second mismatch is reported for it.
                    if !self.dyn_slot_clauses_hold(
                        selection.declaration,
                        &application,
                        concrete_type,
                        &substitution,
                        callable,
                        span,
                    ) {
                        continue;
                    }
                    self.record_erased_method(selection.declaration, &substitution, span);
                    self.record_generic_instantiation_site(
                        self.current_callable_declaration(),
                        selection.declaration,
                        substitution.clone(),
                        span,
                    );
                    fillers.push((slot.method, selection.declaration, substitution));
                }
            }
        }
        self.record_dyn_slot_obligations(traits, fillers, concrete_type, span);
        let target = self.dyn_coercion_target(traits, span)?;
        Some(DynCoercion {
            target,
            concrete_type: concrete_type.clone(),
        })
    }
}

impl Checker {
    /// The arguments a selected impl method's own parameters take.
    fn selected_impl_substitution(
        &self,
        selection: &crate::type_facts::SelectedTraitMethod,
    ) -> HashMap<crate::ParamHead, Ty> {
        self.impl_method_binders
            .get(&selection.declaration)
            .map(|binders| {
                binders
                    .impl_params
                    .iter()
                    .copied()
                    .zip(selection.impl_arguments.iter().map(ResolvedTy::to_ty))
                    .collect()
            })
            .unwrap_or_default()
    }

    /// Prove the clauses of the method `body` for `concrete`, which is coerced
    /// at `span` to a trait object whose `applied` table holds `body`.
    ///
    /// A trait impl's method carries its trait declaration's clauses as
    /// receiver obligations. A method from anywhere else that fills the slot,
    /// an inherent method or another trait's impl, carries only its own, so the
    /// slot trait's are added here. The slot trait's clauses are left out when
    /// the object is not `callable` for this method: no call reaches the body.
    fn dyn_slot_clauses_hold(
        &mut self,
        body: crate::DefId,
        applied: &TraitRef,
        concrete: &Ty,
        substitution: &HashMap<crate::ParamHead, Ty>,
        callable: bool,
        span: &Span,
    ) -> bool {
        let Some(signature) = self.fn_sigs.get(&body) else {
            return true;
        };
        let mut obligations = signature.receiver_obligations.clone();
        let method = signature.impl_method.as_ref().map_or_else(
            || self.defs.name(body).to_string(),
            |implementation| implementation.name.clone(),
        );
        let from_slot_trait = self
            .impl_method_binders
            .get(&body)
            .and_then(|binders| binders.implemented_trait.as_ref())
            .is_some_and(|implemented| implemented.trait_id == applied.trait_id);
        if from_slot_trait {
            if !callable {
                return true;
            }
        } else if callable {
            obligations.extend(self.written_method_trait_obligations(applied, concrete, &method));
        }
        for obligation in obligations {
            let subject = obligation.arg.substitute_type_params_parallel(substitution);
            let subject = self.normalize_for_use(&subject);
            let mut bound = obligation.bound.clone();
            for argument in &mut bound.args {
                *argument = argument.substitute_type_params_parallel(substitution);
            }
            if self.type_satisfies_bound(&subject, &bound) {
                continue;
            }
            self.report_error(
                TypeErrorKind::BoundsNotSatisfied,
                span,
                format!(
                    "`{}` cannot be a trait object here: its method `{method}` requires `{}: {}`, \
                     which `{}` does not implement",
                    concrete.user_facing(),
                    obligation.param.spelling,
                    self.trait_ref_display(&bound),
                    subject.user_facing(),
                ),
            );
            return false;
        }
        true
    }
}

/// The two places an error leaves a function.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub(super) enum FailureEdge {
    /// A postfix `?` on a `Result`.
    Try,
    /// `return error e`.
    ReturnError,
}

/// A single expression can propagate an error and erase its success value.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub(super) enum ConversionSite {
    Dyn,
    Failure(FailureEdge),
}

#[derive(Debug, Clone)]
pub(super) struct DeferredLiteralConversion {
    source: Ty,
    target: Ty,
    scope: super::types::ElaborationScope,
}

impl FailureEdge {
    fn spelling(self) -> &'static str {
        match self {
            Self::Try => "`?`",
            Self::ReturnError => "`return error`",
        }
    }
}

impl Checker {
    fn defer_literal_conversion(
        &mut self,
        kind: ConversionSite,
        source: &Ty,
        target: &Ty,
        span: &Span,
    ) -> bool {
        let key = (SpanKey::in_module(span, self.current_module_idx), kind);
        // A collection or generic return can still hold an inference variable
        // that will be bound to a literal by a later use.
        if !source.contains_open_literal() && !source.has_inference_var() {
            self.deferred_literal_conversions.remove(&key);
            return false;
        }
        self.deferred_literal_conversions.insert(
            key,
            DeferredLiteralConversion {
                source: source.clone(),
                target: target.clone(),
                scope: super::types::ElaborationScope::capture(self),
            },
        );
        true
    }

    pub(super) fn has_dyn_erasure(&self, site: &SpanKey) -> bool {
        self.dyn_trait_coercions.contains_key(site)
            || self
                .deferred_literal_conversions
                .contains_key(&(site.clone(), ConversionSite::Dyn))
    }

    /// The target shape was already checked at the expression. Select its
    /// conversion with the settled source type before solving slot effects.
    pub(super) fn finish_literal_conversions(&mut self) {
        for ((site, kind), pending) in std::mem::take(&mut self.deferred_literal_conversions) {
            pending.scope.with_checker(self, |checker| {
                let start = checker.errors.len();
                let span = site.start..site.end;
                let source = checker
                    .normalize_for_use(&pending.source)
                    .materialize_literal_defaults();
                let target = checker
                    .normalize_for_use(&pending.target)
                    .materialize_literal_defaults();
                match kind {
                    ConversionSite::Dyn => {
                        if let Ty::TraitObject { traits } = &target {
                            if !checker.try_record_dyn_trait_coercion(traits, &source, &span)
                                && checker.errors.len() == start
                            {
                                checker.report_type_mismatch(&target, &source, &span);
                            }
                        }
                    }
                    ConversionSite::Failure(edge) => {
                        if !checker.same_error_type(&source, &target, &span) {
                            checker.convert_distinct_error(edge, &source, &target, &span);
                        }
                    }
                }
            });
        }
    }

    /// Publish `impl From<Source> for receiver` when `owner` is the prelude
    /// `From` trait. Registration may visit one impl through several routes;
    /// the method identity keeps a single row.
    pub(super) fn record_from_impl(
        &mut self,
        owner: super::dispatch_table::MethodOwner,
        bound: &TraitBound,
        receiver: &Ty,
        params: &[crate::ParamHead],
        method: crate::DefId,
    ) {
        let from_trait = self
            .lang_items
            .get(crate::LangItem::From.key())
            .and_then(|binding| binding.trait_id);
        if from_trait.is_none()
            || Some(owner) != from_trait.map(super::dispatch_table::MethodOwner::Trait)
        {
            return;
        }
        let [source] = bound.type_args.as_deref().unwrap_or_default() else {
            return;
        };
        if self.from_impls.iter().any(|row| row.method == method) {
            return;
        }
        let source = self.resolve_type_expr(source);
        self.from_impls.push(FromImpl {
            target: receiver.clone(),
            source,
            params: params.to_vec(),
            method,
        });
    }

    /// The declared `impl From<source> for target`, if any. A generic impl
    /// (`impl<E> From<Wrap<E>> for F`) matches with its parameters opened to
    /// fresh variables. Coherence admits at most one impl per pair, so the
    /// first match is the only one.
    ///
    /// Returns the impl method and the impl's type arguments at this edge.
    fn declared_from_impl(&mut self, target: &Ty, source: &Ty) -> Option<(crate::DefId, Vec<Ty>)> {
        let rows = self.from_impls.clone();
        rows.into_iter().find_map(|row| {
            let opened = std::cell::RefCell::new(HashMap::default());
            let row_target = open_type_params(&row.target, &opened);
            let row_source = open_type_params(&row.source, &opened);
            let snapshot = self.subst.snapshot();
            let matched = self.try_unify_with_owner_identity(&row_target, target)
                && self.try_unify_with_owner_identity(&row_source, source);
            let opened = opened.into_inner();
            let type_args = row
                .params
                .iter()
                .map(|param| {
                    opened
                        .get(param)
                        .map_or_else(|| Ty::param(*param), |ty| self.subst.resolve(ty))
                })
                .collect();
            self.subst.restore(snapshot);
            matched.then_some((row.method, type_args))
        })
    }

    /// Choose how `source` crosses a failure edge into the enclosing error
    /// type `target` and record the choice at `span`. The first rule that
    /// holds wins: the same type, erasure into a trait object, or a declared
    /// `From`. Returns `false` after reporting `E_ERROR_NO_CONVERSION`.
    pub(super) fn select_error_conversion(
        &mut self,
        edge: FailureEdge,
        source: &Ty,
        target: &Ty,
        span: &Span,
    ) -> bool {
        let source = self.subst.resolve(source);
        let target = self.subst.resolve(target);
        self.same_error_type(&source, &target, span)
            || self.defer_literal_conversion(ConversionSite::Failure(edge), &source, &target, span)
            || self.convert_distinct_error(edge, &source, &target, span)
    }

    fn same_error_type(&mut self, source: &Ty, target: &Ty, span: &Span) -> bool {
        if matches!(source, Ty::Error) || matches!(target, Ty::Error) {
            return true;
        }
        let snapshot = self.subst.snapshot();
        if self.try_unify_with_owner_identity(target, source) {
            self.error_conversions.insert(
                SpanKey::in_module(span, self.current_module_idx),
                ErrorConversion::Same,
            );
            return true;
        }
        self.subst.restore(snapshot);
        false
    }

    fn convert_distinct_error(
        &mut self,
        edge: FailureEdge,
        source: &Ty,
        target: &Ty,
        span: &Span,
    ) -> bool {
        let conversion = if let Ty::TraitObject { traits } = target {
            self.build_dyn_trait_coercion(traits, source, span)
                .map(|coercion| ErrorConversion::Erase(Box::new(coercion)))
        } else {
            self.declared_from_impl(target, source)
                .map(|(method, type_args)| {
                    self.record_concrete_call_type_args(span, &type_args);
                    ErrorConversion::From { method }
                })
        };
        // An enum with exactly one variant carrying the error alone wraps it;
        // two such variants have no single meaning and refuse.
        let conversion = match conversion {
            Some(conversion) => Some(conversion),
            None => match self.single_payload_variant(target, source) {
                Ok(index) => index.map(|index| ErrorConversion::Variant { index }),
                Err(candidates) => {
                    self.report_ambiguous_variant_conversion(
                        edge,
                        source,
                        target,
                        &candidates,
                        span,
                    );
                    return false;
                }
            },
        };
        // A binder bounded `F: From<E>` converts through the bound; each
        // instantiation of `F` supplies the impl.
        let conversion = conversion.or_else(|| {
            Self::bare_param(target)
                .and_then(|param| self.binder_from_conversion(param, source))
                .map(ErrorConversion::Binder)
        });
        if let Some(conversion) = conversion {
            self.error_conversions.insert(
                SpanKey::in_module(span, self.current_module_idx),
                conversion,
            );
            return true;
        }
        self.report_error_no_conversion(edge, source, target, span);
        false
    }

    /// The declaration index of the one variant of enum `target` whose sole
    /// payload is exactly `source`, or every candidate when more than one
    /// variant carries it. A payload that is one of the enum's own type
    /// parameters never matches: the conversion is read from the declaration.
    fn single_payload_variant(&self, target: &Ty, source: &Ty) -> Result<Option<u32>, Vec<String>> {
        let Ty::Named { head, args } = target else {
            return Ok(None);
        };
        let Some(nominal) = head.nominal() else {
            return Ok(None);
        };
        let Some(definition) = self.head_type_def(*head) else {
            return Ok(None);
        };
        if definition.kind != TypeDefKind::Enum {
            return Ok(None);
        }
        let source = self
            .normalize_for_use(source)
            .materialize_literal_defaults();
        let mut candidates: Vec<(String, u32)> = self
            .defs
            .members_of_kind(nominal.declaration(), crate::DeclarationKind::Variant)
            .filter_map(|variant| {
                let name = self.defs.name(variant);
                let ordinal = self.defs.site(variant)?.ordinal();
                match definition.variants.get(name.as_str())? {
                    VariantDef::Tuple(payloads) => match payloads.as_slice() {
                        [payload] if Self::bare_param(payload).is_none() => {
                            let payload = self.instantiate_type_def_member(
                                payload,
                                &definition.type_params,
                                args,
                            );
                            (self.normalize_for_use(&payload) == source)
                                .then(|| (name.to_string(), ordinal))
                        }
                        _ => None,
                    },
                    VariantDef::Unit | VariantDef::Struct(_) => None,
                }
            })
            .collect();
        candidates.sort_by_key(|(_, ordinal)| *ordinal);
        match candidates.as_slice() {
            [] => Ok(None),
            [(_, ordinal)] => Ok(Some(*ordinal)),
            _ => Err(candidates.into_iter().map(|(name, _)| name).collect()),
        }
    }

    fn report_ambiguous_variant_conversion(
        &mut self,
        edge: FailureEdge,
        source: &Ty,
        target: &Ty,
        candidates: &[String],
        span: &Span,
    ) {
        let edge_name = edge.spelling();
        let source_name = source.user_facing().to_string();
        let target_name = target.user_facing().to_string();
        let code = TypeErrorKind::ErrorNoConversion.as_kind_str();
        let variants = candidates
            .iter()
            .map(|name| format!("`{name}`"))
            .collect::<Vec<_>>()
            .join(" and ");
        let carry = if candidates.len() == 2 {
            "both carry"
        } else {
            "all carry"
        };
        self.report_error_with_suggestions(
            TypeErrorKind::ErrorNoConversion,
            span,
            format!(
                "{code}: {edge_name} cannot choose a variant of `{target_name}`: \
                 {variants} {carry} `{source_name}`"
            ),
            vec![format!(
                "declare which one: `impl From<{source_name}> for {target_name} \
                 {{ fn from(value: {source_name}) -> {target_name} {{ ... }} }}`"
            )],
        );
    }

    /// The repair a contextual `Result` constructor needs in a body that
    /// fails through its edge: the body produces the success value itself.
    pub(super) fn context_variant_edge_hint(&self) -> Vec<String> {
        if self.current_failure_edge.is_none() {
            return Vec::new();
        }
        vec![
            "this body fails through its failure edge, so it produces the success value \
              itself: write `v` for `.Ok(v)` and `return error e` for `.Err(e)`"
                .to_string(),
        ]
    }

    /// A failure exit in a body with no failure edge. The fix-it
    /// declares the edge the body needs: a `-> Result<T, E>` value return
    /// becomes `-> T fails E`, any other return `T` gains `fails E` with the
    /// exit's own error type. A `gen {}` block has no edge to declare.
    pub(super) fn report_no_failure_edge(&mut self, edge: FailureEdge, error: &Ty, span: &Span) {
        let edge_name = edge.spelling();
        let code = TypeErrorKind::NoFailureEdge.as_kind_str();
        let recover = "recover here: `value handle e { ... }` or `match` on the `Result`";
        if matches!(
            self.effect_graph.current_body,
            Some(super::effects::EffectBody::GeneratorBlock(_))
        ) {
            let suggestion = match edge {
                FailureEdge::Try => recover.to_string(),
                FailureEdge::ReturnError => {
                    "move the generator into a `gen fn ... -> T fails E`, whose \
                     `return error` ends it with a failure"
                        .to_string()
                }
            };
            self.report_error_with_suggestions(
                TypeErrorKind::NoFailureEdge,
                span,
                format!(
                    "{code}: {edge_name} leaves through a failure edge, and a `gen {{}}` block \
                     has none"
                ),
                vec![suggestion],
            );
            return;
        }
        let error = self.subst.resolve(error).materialize_literal_defaults();
        let declared = self
            .current_return_type
            .as_ref()
            .map(|ret| self.subst.resolve(ret));
        let (success, failure, value_result) = match &declared {
            Some(ret) if self.in_generator => (
                ret.as_generator()
                    .map_or(Ty::Unit, |(yields, _)| yields.clone()),
                error.clone(),
                false,
            ),
            Some(ret) => match ret.as_result() {
                Some((success, failure)) => (success.clone(), failure.clone(), true),
                None => (ret.clone(), error.clone(), false),
            },
            None => (Ty::Unit, error.clone(), false),
        };
        // A declared error the exit does not carry would not compile under
        // the suggested edge; the exit's own error does.
        let keeps_declared_error = self.subst.resolve(&failure) == error;
        let edge_error = if keeps_declared_error {
            &failure
        } else {
            &error
        };
        let clause = fails_clause(&success, edge_error);
        let message = if value_result {
            format!(
                "{code}: {edge_name} leaves through a failure edge, but this body returns \
                 `{}` as a value",
                declared
                    .as_ref()
                    .map_or_else(String::new, |ret| ret.user_facing().to_string())
            )
        } else {
            format!("{code}: {edge_name} leaves through a failure edge, which this body does not declare")
        };
        let contextual_closure = matches!(
            self.effect_graph.current_body,
            Some(super::effects::EffectBody::Closure(_))
        ) && self.inferred_lambda.is_none();
        let mut suggestions = if contextual_closure {
            Vec::new()
        } else {
            vec![format!(
                "declare the edge: `{clause}`; the body then produces the success value itself"
            )]
        };
        if !keeps_declared_error && !contextual_closure {
            suggestions.push(format!(
                "or keep `{}` and give the exit a `{}`: `{}`",
                failure.user_facing(),
                failure.user_facing(),
                fails_clause(&success, &failure)
            ));
        }
        if edge == FailureEdge::Try {
            suggestions.push(if suggestions.is_empty() {
                recover.to_string()
            } else {
                format!("or {recover}")
            });
        }
        self.report_error_with_suggestions(
            TypeErrorKind::NoFailureEdge,
            span,
            message,
            suggestions,
        );
    }

    fn report_error_no_conversion(
        &mut self,
        edge: FailureEdge,
        source: &Ty,
        target: &Ty,
        span: &Span,
    ) {
        let edge_name = edge.spelling();
        let source_name = source.user_facing().to_string();
        let target_name = target.user_facing().to_string();
        let code = TypeErrorKind::ErrorNoConversion.as_kind_str();
        let (message, mut suggestions) = if matches!(target, Ty::TraitObject { .. }) {
            (
                format!("{code}: {edge_name} cannot erase `{source_name}` into `{target_name}`"),
                vec![format!(
                    "implement `Display` and `Error` for `{source_name}` so it can be erased"
                )],
            )
        } else {
            let convert_here = match edge {
                FailureEdge::Try => {
                    format!("or convert here: `.map_err(|e| <a {target_name}>)?`")
                }
                FailureEdge::ReturnError => {
                    format!(
                        "or convert here: `return error <a {target_name} built from the value>`"
                    )
                }
            };
            (
                format!("{code}: {edge_name} cannot convert `{source_name}` into `{target_name}`"),
                vec![
                    format!(
                        "declare the conversion: `impl From<{source_name}> for {target_name} \
                         {{ fn from(value: {source_name}) -> {target_name} {{ ... }} }}`"
                    ),
                    convert_here,
                    "or compose errors: declare the function `fails dyn Error`".to_string(),
                ],
            )
        };
        if self.failure_edge_inferred {
            suggestions.push(format!(
                "the closure fails with `{target_name}`, inferred from its first failure exit; \
                 declare `-> T fails E` on the closure to choose its error type"
            ));
        }
        self.report_error_with_suggestions(
            TypeErrorKind::ErrorNoConversion,
            span,
            message,
            suggestions,
        );
    }
}

/// `ty` with each generic binder replaced by one fresh variable, shared
/// through `opened` so a binder that appears twice stays one variable.
pub(super) fn open_type_params(
    ty: &Ty,
    opened: &std::cell::RefCell<HashMap<crate::ParamHead, Ty>>,
) -> Ty {
    if let Ty::Named {
        head: crate::TypeHead::Param(parameter),
        args,
    } = ty
    {
        if args.is_empty() {
            return opened
                .borrow_mut()
                .entry(*parameter)
                .or_insert_with(|| Ty::Var(TypeVar::fresh()))
                .clone();
        }
    }
    ty.map_children_pub(&|child| open_type_params(child, opened))
}

/// Conservative AST predicate: does this type expression mention `Self`
/// anywhere? Used by the object-safety check to reject `Self`-returning
/// trait methods at `dyn Trait` coercion sites.
fn type_expr_mentions_self(expr: &TypeExpr) -> bool {
    match expr {
        TypeExpr::Named {
            path: named_path,
            type_args,
        } => {
            let name = &named_path.to_string();
            if name == "Self" {
                return true;
            }
            type_args
                .as_ref()
                .is_some_and(|args| args.iter().any(|a| type_expr_mentions_self(&a.0)))
        }
        TypeExpr::QualifiedAssocPath(path) => {
            path.type_exprs().any(|(ty, _)| type_expr_mentions_self(ty))
        }
        TypeExpr::Result { ok, err }
        | TypeExpr::Fallible {
            success: ok,
            error: err,
        } => type_expr_mentions_self(&ok.0) || type_expr_mentions_self(&err.0),
        TypeExpr::Option(inner) | TypeExpr::Slice(inner) | TypeExpr::Borrow(inner) => {
            type_expr_mentions_self(&inner.0)
        }
        TypeExpr::Tuple(elems) => elems.iter().any(|e| type_expr_mentions_self(&e.0)),
        TypeExpr::Array { element, .. } => type_expr_mentions_self(&element.0),
        TypeExpr::Function {
            params,
            return_type,
            ..
        } => {
            params.iter().any(|p| type_expr_mentions_self(&p.ty.0))
                || type_expr_mentions_self(&return_type.0)
        }
        TypeExpr::ActorFn {
            params,
            return_type,
        } => {
            params.iter().any(|p| type_expr_mentions_self(&p.0))
                || type_expr_mentions_self(&return_type.0)
        }
        TypeExpr::Pointer { pointee, .. } => type_expr_mentions_self(&pointee.0),
        TypeExpr::TraitObject(bounds) => bounds.iter().any(|b| {
            b.type_args
                .as_ref()
                .is_some_and(|args| args.iter().any(|a| type_expr_mentions_self(&a.0)))
                || b.assoc_type_bindings
                    .iter()
                    .any(|binding| type_expr_mentions_self(&binding.ty.0))
        }),
        TypeExpr::Infer => false,
    }
}

fn completion_request(
    error: &Ty,
) -> Option<(crate::NominalHead, crate::actor_delivery::SendPolicy)> {
    let Ty::Named { head, args } = error else {
        return None;
    };
    if *head != crate::KnownDecl::ActorError.head() {
        return None;
    }
    let (_, payload, policy) = crate::actor_delivery::message_parts(args.get(1)?)?;
    let (method, ..) = crate::actor_delivery::request_parts(payload)?;
    Some((method, policy))
}

/// Render a mismatched pair so the two sides can be told apart.
///
/// A builtin the catalog presents under a bare spelling - the channel endpoints
/// `Sender` and `Receiver` - can collide with a user declaration of the same
/// name, and the plain rendering then repeats one spelling on both sides. When
/// the two render alike, name the substrate side by the module that declares it.
fn disambiguate_mismatch_labels(expected: &Ty, actual: &Ty) -> (String, String) {
    let expected_label = expected.user_facing().to_string();
    let actual_label = actual.user_facing().to_string();
    if expected_label != actual_label {
        return (expected_label, actual_label);
    }
    // The source spelling hides the sealed request behind an inference
    // hole. Name its handler when the two holes stand for different calls.
    let request = |ty: &Ty| {
        let (method, policy) = completion_request(ty.as_result().map_or(ty, |(_, error)| error))?;
        let view = match policy {
            crate::actor_delivery::SendPolicy::Declared => "declared",
            crate::actor_delivery::SendPolicy::Reject => "rejecting",
        };
        Some(format!("{view} request for {}", method.spelling))
    };
    if let (Some(left), Some(right)) = (request(expected), request(actual)) {
        if left != right {
            return (left, right);
        }
    }
    let qualify = |ty: &Ty, label: &str| {
        let Ty::Named {
            head: crate::TypeHead::Builtin(kind),
            ..
        } = ty
        else {
            return label.to_string();
        };
        kind.source_declaration_path()
            .map_or_else(|| label.to_string(), |owner| format!("{owner}.{label}"))
    };
    (
        qualify(expected, &expected_label),
        qualify(actual, &actual_label),
    )
}

/// The return clause `-> T fails E` for a success `T` and error `E`, or
/// `fails E` for a unit success. A function-typed success is parenthesized:
/// `fails` would otherwise bind to its own return.
pub(super) fn fails_clause(success: &Ty, error: &Ty) -> String {
    let error = error.user_facing();
    match success {
        Ty::Unit => format!("fails {error}"),
        Ty::Function { .. } | Ty::Closure { .. } => {
            format!("-> ({}) fails {error}", success.user_facing())
        }
        _ => format!("-> {} fails {error}", success.user_facing()),
    }
}

#[cfg(test)]
mod tests {
    use super::cast_is_valid;
    use crate::{ResolvedTy, Ty};

    #[test]
    fn explicit_cast_matrix_matches_between_ty_and_resolved_ty() {
        let primitives = [
            ResolvedTy::I8,
            ResolvedTy::I16,
            ResolvedTy::I32,
            ResolvedTy::I64,
            ResolvedTy::U8,
            ResolvedTy::U16,
            ResolvedTy::U32,
            ResolvedTy::U64,
            ResolvedTy::Isize,
            ResolvedTy::Usize,
            ResolvedTy::F32,
            ResolvedTy::F64,
            ResolvedTy::Bool,
            ResolvedTy::Char,
            ResolvedTy::String,
            ResolvedTy::Bytes,
            ResolvedTy::CancellationToken,
            ResolvedTy::Duration,
            ResolvedTy::Unit,
            ResolvedTy::Never,
        ];

        for source in &primitives {
            let source_ty = source.to_ty();
            for target in &primitives {
                let target_ty = target.to_ty();
                assert_eq!(
                    cast_is_valid(&source_ty, &target_ty),
                    source.can_explicitly_numeric_cast_to(target),
                    "cast matrix drift for `{source} as {target}`"
                );
            }
        }

        // Open numeric literals exist only in checker `Ty`; verify their rules
        // stay consistent with concrete numeric endpoints.
        let int_lit = Ty::int_literal();
        let float_lit = Ty::float_literal();
        assert!(cast_is_valid(&int_lit, &Ty::I64));
        assert!(cast_is_valid(&int_lit, &Ty::F64));
        assert!(cast_is_valid(&int_lit, &Ty::Bool));
        assert!(cast_is_valid(&Ty::Bool, &int_lit));
        assert!(!cast_is_valid(&Ty::Char, &int_lit));
        assert!(cast_is_valid(&float_lit, &Ty::I64));
        assert!(cast_is_valid(&float_lit, &Ty::F32));
        assert!(!cast_is_valid(&float_lit, &Ty::Bool));
        assert!(!cast_is_valid(&Ty::Bool, &float_lit));
    }
}
