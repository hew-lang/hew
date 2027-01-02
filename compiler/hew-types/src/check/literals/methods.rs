//! Argument and result types of an open method participate in numeric inference.
//! The method target and its call obligations are published only after solving.
use super::super::types::ElaborationScope;
use super::super::{
    CallArg, Checker, Expr, FnSig, HashMap, Span, SpanKey, Spanned, Symbol, Ty, TypeErrorKind,
    TypeExpr, TypeVar,
};
use super::solve::Member;
use crate::RuntimeCallFamily;

#[derive(Clone, Debug)]
pub(in crate::check) enum MethodForm {
    Dot {
        name_span: Option<Span>,
        type_args: Option<Vec<Spanned<TypeExpr>>>,
        /// The trait `Trait.method(value)` names.
        required_trait: Option<crate::DefId>,
    },
    Index(crate::DefId),
}

impl MethodForm {
    pub(in crate::check) fn dot(
        name_span: Option<&Span>,
        type_args: Option<&[Spanned<TypeExpr>]>,
        required_trait: Option<crate::DefId>,
    ) -> Self {
        Self::Dot {
            name_span: name_span.cloned(),
            type_args: type_args.map(<[_]>::to_vec),
            required_trait,
        }
    }
    fn required_trait(&self) -> Option<crate::DefId> {
        match self {
            Self::Dot { required_trait, .. } => *required_trait,
            Self::Index(trait_id) => Some(*trait_id),
        }
    }
}

#[derive(Clone, Debug)]
struct Method {
    places: crate::env::TypeEnv,
    receiver: Spanned<Expr>,
    ty: Ty,
    name: String,
    args: Vec<CallArg>,
    form: MethodForm,
    arguments: Vec<Ty>,
    result: Ty,
}

#[derive(Clone, Debug)]
enum Pending {
    Call(Box<Method>),
    Field {
        receiver: Ty,
        name: String,
        name_span: Option<Span>,
        result: Ty,
    },
    Runtime(Ty, RuntimeCallFamily),
    Iteration {
        receiver: Ty,
        iterator: crate::DefId,
        into_iterator: crate::DefId,
        item: Ty,
    },
    Extern {
        owner: String,
        name: String,
        sig: Box<FnSig>,
        receiver: Ty,
    },
}

#[derive(Clone, Debug, Default)]
pub(in crate::check) struct DeferredMethods {
    pending: Vec<(ElaborationScope, Span, Pending)>,
    checked: HashMap<SpanKey, Ty>,
}

impl Checker {
    fn pending_numeric_method(&mut self, span: &Span, operation: Pending) {
        let scope = ElaborationScope::capture(self);
        self.literal_inference
            .methods
            .pending
            .push((scope, span.clone(), operation));
    }

    pub(in crate::check) fn checked_numeric_argument(&self, span: &Span) -> Option<Ty> {
        self.literal_inference
            .methods
            .checked
            .get(&SpanKey::in_module(span, self.current_module_idx))
            .cloned()
    }

    fn relate_unresolved_member(
        &mut self,
        receiver: &Ty,
        result: &Ty,
        member: Member,
        span: &Span,
    ) {
        let site = self.numeric_site(span);
        self.literal_inference
            .relations
            .push(super::Relation::Member {
                receiver: receiver.clone(),
                member,
                result: result.clone(),
                site,
            });
    }

    pub(in crate::check) fn defer_numeric_field(
        &mut self,
        receiver: &Ty,
        name: &str,
        name_span: Option<&Span>,
        span: &Span,
    ) -> Ty {
        let result = Ty::Var(TypeVar::fresh());
        self.relate_unresolved_member(receiver, &result, Member::Field(name.to_owned()), span);
        self.pending_numeric_method(
            span,
            Pending::Field {
                receiver: receiver.clone(),
                name: name.to_owned(),
                name_span: name_span.cloned(),
                result: result.clone(),
            },
        );
        result
    }

    pub(in crate::check) fn defer_numeric_extern(
        &mut self,
        owner: &str,
        name: &str,
        sig: &FnSig,
        receiver: &Ty,
        span: &Span,
    ) {
        self.pending_numeric_method(
            span,
            Pending::Extern {
                owner: owner.to_owned(),
                name: name.to_owned(),
                sig: Box::new(sig.clone()),
                receiver: receiver.clone(),
            },
        );
    }

    pub(in crate::check) fn record_numeric_runtime_rewrite(
        &mut self,
        receiver: &Ty,
        span: &Span,
        family: RuntimeCallFamily,
    ) {
        if receiver.is_numeric_literal() {
            self.pending_numeric_method(span, Pending::Runtime(receiver.clone(), family));
        } else {
            self.record_runtime_method_family_rewrite(span, family);
        }
    }

    fn instantiate_method_positions(
        &mut self,
        signatures: &mut [(Ty, FnSig)],
        form: &MethodForm,
    ) -> Vec<Ty> {
        let mut generic_args = match form {
            MethodForm::Dot {
                type_args: Some(args),
                ..
            } => args.iter().map(|arg| self.resolve_type_expr(arg)).collect(),
            _ => Vec::new(),
        };
        for (_, sig) in signatures {
            while generic_args.len() < sig.type_params.len() {
                generic_args.push(Ty::Var(TypeVar::fresh()));
            }
            let parameters: HashMap<_, _> = sig
                .type_params
                .iter()
                .copied()
                .zip(generic_args.iter().cloned())
                .collect();
            if !parameters.is_empty() {
                for param in &mut sig.params {
                    param.ty = param.ty.substitute_type_params_parallel(&parameters);
                }
                sig.return_type = sig.return_type.substitute_type_params_parallel(&parameters);
            }
        }
        generic_args
    }

    pub(in crate::check) fn defer_numeric_method(
        &mut self,
        receiver: &Spanned<Expr>,
        ty: &Ty,
        name: &str,
        args: &[CallArg],
        form: MethodForm,
        span: &Span,
    ) -> Ty {
        let mut signatures = self.numeric_method_signatures(ty, name, form.required_trait());
        let generic_args = self.instantiate_method_positions(&mut signatures, &form);
        // The width decides whether the method writes its receiver. A binding
        // that allows it is marked written while its scope is open; one that
        // does not is refused once the method is known.
        let writable = self
            .assignment_root_binding_name(&receiver.0)
            .and_then(|root| self.env.lookup_ref(root))
            .is_some_and(|binding| binding.is_mutable);
        if writable
            && signatures
                .iter()
                .any(|(_, sig)| sig.requires_mutable_receiver)
        {
            self.check_mutable_method_receiver(receiver, &format!("method `{name}`"), span);
        }
        if args.iter().any(|arg| arg.name().is_some()) {
            self.named_argument_calls
                .insert(SpanKey::in_module(span, self.current_module_idx));
        }
        let places = self.env.call_places(
            std::iter::once(receiver)
                .chain(args.iter().map(CallArg::expr))
                .filter_map(|expr| self.assignment_root_binding_name(&expr.0)),
        );
        let prepared_depth = self.prepared_inputs.len();
        let mut arguments = Vec::with_capacity(args.len());
        let member = |parameter| Member::Method {
            name: name.to_owned(),
            required: form.required_trait(),
            arguments: generic_args.clone(),
            parameter,
        };
        for position in args.iter().enumerate() {
            arguments.push(self.defer_method_argument(
                ty,
                &signatures,
                |parameter| member(Some(parameter)),
                position,
                span,
            ));
        }
        self.settle_prepared_inputs(prepared_depth);
        let choices: Vec<_> = signatures
            .iter()
            .map(|(rx, sig)| (rx.clone(), self.project_assoc_types(&sig.return_type)))
            .collect();
        let result = self.numeric_method_position(ty, &choices, span);
        if signatures.is_empty() && matches!(ty, Ty::Var(_)) {
            self.relate_unresolved_member(ty, &result, member(None), span);
        }

        self.pending_numeric_method(
            span,
            Pending::Call(Box::new(Method {
                places,
                receiver: receiver.clone(),
                ty: ty.clone(),
                name: name.to_owned(),
                args: args.to_vec(),
                form,
                arguments,
                result: result.clone(),
            })),
        );
        result
    }

    /// Check one argument of a deferred call against the position it fills in
    /// every candidate, and return its type.
    fn defer_method_argument(
        &mut self,
        ty: &Ty,
        signatures: &[(Ty, FnSig)],
        member: impl FnOnce((usize, Option<String>)) -> Member,
        (i, arg): (usize, &CallArg),
        span: &Span,
    ) -> Ty {
        let parameters: Vec<_> = signatures
            .iter()
            .filter_map(|(rx, sig)| {
                let slot = arg.name().map_or(Some(i), |label| {
                    Self::named_parameter_slot(&sig.param_names, label.name.as_str())
                })?;
                sig.params
                    .get(slot)
                    .map(|p| (rx.clone(), self.project_assoc_types(&p.ty), p.ownership))
            })
            .collect();
        let choices: Vec<_> = parameters
            .iter()
            .map(|(rx, ty, _)| (rx.clone(), ty.clone()))
            .collect();
        let (expr, site) = arg.expr();
        let expected = self.numeric_method_position(ty, &choices, span);
        let actual = if choices.is_empty() {
            self.synthesize(expr, site)
        } else {
            self.check_against(expr, site, &expected)
        };
        if let Some((_, _, mode)) = parameters.first() {
            if parameters.iter().all(|(_, _, other)| other == mode) {
                self.record_argument_consumption(*mode, expr, site);
            }
        }
        if signatures.is_empty()
            && matches!(ty, Ty::Var(_))
            && (matches!(actual, Ty::Var(_)) || actual.is_numeric_literal())
        {
            self.relate_unresolved_member(
                ty,
                &actual,
                member((i, arg.name().map(|id| id.name.as_str().to_owned()))),
                site,
            );
        }
        actual
    }

    fn numeric_receiver_instances(&self, open: &Ty, method: &str) -> Vec<Ty> {
        if open.is_numeric_literal() {
            [
                Ty::I8,
                Ty::U8,
                Ty::I16,
                Ty::U16,
                Ty::I32,
                Ty::U32,
                Ty::I64,
                Ty::U64,
                Ty::Isize,
                Ty::Usize,
                Ty::F32,
                Ty::F64,
            ]
            .into_iter()
            .filter(|ty| !open.is_float_literal() || ty.is_float())
            .collect()
        } else if let Some((head, _)) = self.dispatch_receiver(open) {
            self.dispatch
                .instances(head, Symbol::intern(method))
                .filter_map(|instance| {
                    let (receiver, _) = super::probe_method_receiver(open, instance)?;
                    Some(receiver.materialize_literal_defaults())
                })
                .collect()
        } else {
            Vec::new()
        }
    }

    pub(in crate::check) fn defer_numeric_iteration(
        &mut self,
        receiver: &Ty,
        iterator: crate::DefId,
        into_iterator: crate::DefId,
        span: &Span,
    ) -> Option<Ty> {
        let mut instances = self.numeric_receiver_instances(receiver, "into_iter");
        for rx in self.numeric_receiver_instances(receiver, "next") {
            if !instances.contains(&rx) {
                instances.push(rx);
            }
        }
        let choices: Vec<_> = instances
            .into_iter()
            .filter_map(|rx| {
                self.iterator_method_plan(&rx, iterator, into_iterator, span)
                    .map(|plan| (rx, plan.item_type))
            })
            .collect();
        if choices.is_empty() {
            return None;
        }
        let item = self.numeric_method_position(receiver, &choices, span);
        self.pending_numeric_method(
            span,
            Pending::Iteration {
                receiver: receiver.clone(),
                iterator,
                into_iterator,
                item: item.clone(),
            },
        );
        Some(item)
    }

    fn numeric_method_signatures(
        &mut self,
        open: &Ty,
        method: &str,
        qualified: Option<crate::DefId>,
    ) -> Vec<(Ty, FnSig)> {
        let receivers = self.numeric_receiver_instances(open, method);
        let mut signatures = Vec::new();
        for candidate in receivers {
            let mut sig = if candidate.is_numeric() {
                // Candidates are concrete, so inspecting an impl cannot bind an open receiver.
                self.select_primitive_trait_method(&candidate, method, qualified)
                    .ok()
                    .flatten()
                    .map(|(_, sig, _)| sig)
                    .or_else(|| match self.select_method(&candidate, method) {
                        super::super::dispatch_table::MethodSelection::Unique(
                            _,
                            declaration,
                            impl_arguments,
                        ) if qualified.is_none() => self.selected_dot_method_sig(
                            &candidate,
                            declaration,
                            impl_arguments.as_deref(),
                        ),
                        _ => None,
                    })
            } else {
                let selection = if let Some(trait_id) = qualified {
                    self.select_trait_method_by_name(&candidate, trait_id, method)
                } else {
                    self.select_method(&candidate, method)
                };
                match selection {
                    super::super::dispatch_table::MethodSelection::Unique(
                        _,
                        declaration,
                        impl_arguments,
                    ) => self.selected_dot_method_sig(
                        &candidate,
                        declaration,
                        impl_arguments.as_deref(),
                    ),
                    _ => None,
                }
            };
            if sig.is_none() {
                let blanket = self.blanket_methods(&candidate, Symbol::intern(method), qualified);
                if let [(_, declaration, impl_arguments)] = blanket.as_slice() {
                    // A parameter the receiver leaves open (`U` in
                    // `impl<T, U: From<T>> Convert<U> for T`) is the same at
                    // every width, so the call supplies it once.
                    sig = self.fn_sigs.get(declaration).cloned().map(|sig| {
                        let fixed = sig
                            .type_params
                            .iter()
                            .copied()
                            .zip(impl_arguments.iter().cloned())
                            .filter(|(_, argument)| !matches!(argument, Ty::Var(_)))
                            .collect();
                        crate::method_resolution::apply_method_receiver_substitution(sig, &fixed)
                    });
                }
            }
            // With no source impl, cloning a numeric scalar copies its value
            // at the receiver's width. The settled dispatch emits the lint.
            if sig.is_none() && candidate.is_numeric() && method == "clone" && qualified.is_none() {
                sig = Some(FnSig {
                    return_type: open.clone(),
                    ..FnSig::default()
                });
            }
            if sig.is_none() && candidate == Ty::F64 && qualified.is_none() {
                sig = super::super::methods::float_method(method).map(|(_, return_type)| FnSig {
                    return_type,
                    ..FnSig::default()
                });
            }
            if let Some(s) = sig.as_mut() {
                self.relate_literal_self(open, &candidate, s);
            }
            if let Some(sig) = sig {
                signatures.push((candidate, sig));
            }
        }
        signatures
    }

    fn numeric_method_position(&mut self, receiver: &Ty, choices: &[(Ty, Ty)], span: &Span) -> Ty {
        let Some((_, first)) = choices.first() else {
            return Ty::Var(TypeVar::fresh());
        };
        if choices
            .iter()
            .all(|(_, ty)| ty.is_numeric() && !ty.is_numeric_literal())
        {
            return self.dependent_method_position(receiver, choices, span);
        }
        if choices.iter().all(|(_, ty)| ty == first) {
            return first.clone();
        }
        // Nested uses of the method's output have the same receiver dependency.
        let mut columns = Vec::new();
        first.for_each_child(&mut |_| columns.push(Vec::new()));
        if !columns.is_empty()
            && choices.iter().all(|(_, ty)| {
                ty.map_children(&mut |_| Ty::Unit) == first.map_children(&mut |_| Ty::Unit)
            })
        {
            for (rx, ty) in choices {
                let mut i = 0;
                ty.for_each_child(&mut |child| {
                    columns[i].push((rx.clone(), child.clone()));
                    i += 1;
                });
            }
            let mut columns = columns.iter();
            return first.map_children(&mut |_| {
                self.numeric_method_position(receiver, columns.next().unwrap(), span)
            });
        }
        self.dependent_method_position(receiver, choices, span)
    }

    pub(super) fn finish_numeric_methods(&mut self) {
        for (scope, span, pending) in std::mem::take(&mut self.literal_inference.methods.pending) {
            scope.with_checker(self, |checker| match pending {
                Pending::Field {
                    receiver,
                    name,
                    name_span,
                    result,
                } => {
                    let selected = checker
                        .subst
                        .resolve(&receiver)
                        .materialize_literal_defaults();
                    let actual = checker.field_of_resolved_value(
                        &selected,
                        &name,
                        name_span.as_ref(),
                        &span,
                    );
                    checker.expect_type(&result, &actual, &span);
                }
                Pending::Call(call) => checker.finish_numeric_call(*call, &span),
                Pending::Iteration {
                    receiver,
                    iterator,
                    into_iterator,
                    item,
                } => {
                    let selected = checker
                        .subst
                        .resolve(&receiver)
                        .materialize_literal_defaults();
                    if let Some(actual) =
                        checker.record_iterator_plan(&selected, iterator, into_iterator, &span)
                    {
                        checker.expect_type(&item, &actual, &span);
                    } else {
                        checker.report_error(
                            TypeErrorKind::NotIterable,
                            &span,
                            format!("cannot iterate over `{}`", selected.user_facing()),
                        );
                        checker.expect_type(&item, &Ty::Error, &span);
                    }
                }
                Pending::Runtime(ty, family) => {
                    let selected = checker.subst.resolve(&ty).materialize_literal_defaults();
                    let Some(width) = super::super::methods::int_method_width(&selected) else {
                        checker.report_error(
                            TypeErrorKind::UndefinedMethod,
                            &span,
                            format!(
                                "this method requires an integer width; `{}` has no integer width",
                                selected.user_facing()
                            ),
                        );
                        return;
                    };
                    let family = match family {
                        RuntimeCallFamily::IntArith(op, _) => {
                            RuntimeCallFamily::IntArith(op, width)
                        }
                        RuntimeCallFamily::IntMethod(op, _) => {
                            RuntimeCallFamily::IntMethod(op, width)
                        }
                        _ => family,
                    };
                    checker.record_runtime_method_family_rewrite(&span, family);
                }
                Pending::Extern {
                    owner,
                    name,
                    sig,
                    receiver,
                } => {
                    let rx = checker
                        .subst
                        .resolve(&receiver)
                        .materialize_literal_defaults();
                    if let Ty::Named { args, .. } = &rx {
                        checker.record_named_extern_symbol_rewrite_if_any(
                            &owner, args, &name, &sig, &span, &rx,
                        );
                    }
                }
            });
        }
    }

    fn finish_numeric_call(&mut self, call: Method, span: &Span) {
        let env = std::mem::replace(&mut self.env, call.places);
        let receiver = self.subst.resolve(&call.ty).materialize_literal_defaults();
        self.literal_inference.methods.checked.insert(
            SpanKey::in_module(&call.receiver.1, self.current_module_idx),
            receiver.clone(),
        );
        for (arg, ty) in call.args.iter().zip(call.arguments) {
            self.literal_inference.methods.checked.insert(
                SpanKey::in_module(&arg.expr().1, self.current_module_idx),
                self.subst.resolve(&ty).materialize_literal_defaults(),
            );
        }
        self.call_result_expectations.push((
            SpanKey::in_module(span, self.current_module_idx),
            self.subst.resolve(&call.result),
        ));
        let result = match call.form {
            MethodForm::Index(trait_id) => self
                .check_named_index(&receiver, call.args[0].expr(), trait_id, span)
                .unwrap_or_else(|| {
                    self.report_error(
                        TypeErrorKind::NotIndexable,
                        span,
                        format!("cannot index into `{}`", receiver.user_facing()),
                    );
                    Ty::Error
                }),
            MethodForm::Dot {
                name_span,
                type_args,
                required_trait,
            } => {
                let result = self.dispatch_typed_method(
                    &call.receiver,
                    receiver.clone(),
                    required_trait,
                    &call.name,
                    name_span.as_ref(),
                    type_args.as_deref(),
                    &call.args,
                    span,
                    &mut false,
                );
                self.check_builtin_impl_receiver_mutability(&call.receiver, &call.name, span);
                self.check_trait_method_visible(&call.name, span);
                result
            }
        };
        // The body recorded this call's effect before its target was known.
        if self.selected_callable_target(span).is_some() {
            self.record_invocation_effect(
                span,
                Some(receiver),
                None,
                format!("{}(...)", call.name),
            );
        }
        self.env = env;
        self.call_result_expectations.pop();
        self.literal_inference.methods.checked.clear();
        // A refused call settles its result as an error so the refusal is the
        // only diagnostic; an unbound result would reach the output boundary.
        self.expect_type(&call.result, &result, span);
    }
}
