#[allow(
    clippy::wildcard_imports,
    reason = "submodules mirror the legacy check namespace during the split"
)]
use super::*;
use crate::check::types::GenericCallee;
use crate::error::ActorMethodRefusal;

/// Migration guidance for a builtin retained solely to diagnose old source.
#[must_use]
pub fn retired_builtin_call(name: &str) -> Option<&'static str> {
    match name {
        "supervisor_stop" => {
            Some("use `stop(supervisor)`; call `stopped(supervisor)` when release must be awaited")
        }
        "close" => Some("use `stop(actor)` for actor shutdown, or `value.close()` for a resource"),
        "closed" => Some("use `stopped(actor)` to await actor release"),
        "supervisor_child" => Some("access the declared child role, such as `supervisor.worker`"),
        _ => None,
    }
}

/// An argument passed through the `...` of a C variadic extern, waiting for
/// numeric inference to settle its type.
#[derive(Debug, Clone)]
pub(super) struct DeferredVariadicArgument {
    ty: Ty,
    span: Span,
    callee: String,
    scope: super::types::ElaborationScope,
}

pub(super) enum SignatureArgApplication<'a> {
    PositionalOnly {
        arity_context: String,
    },
    FunctionLike {
        param_names: &'a [String],
        arity_context: String,
    },
}

/// Suggest the module-qualified spelling for a bare name that a stdlib
/// intrinsic declares. The math functions live in `std.math` and have no bare
/// spelling, so `sqrt(x)` is offered `math.sqrt` with its import. The
/// intrinsic key is the authority; there is no table of retired names.
fn module_qualified_intrinsic_spellings(name: &str) -> Vec<String> {
    use strum::IntoEnumIterator;

    crate::stdlib_authority::Intrinsic::iter()
        .filter_map(|intrinsic| {
            let key = intrinsic.key();
            let (module, leaf) = key.split_once('.')?;
            (leaf == name).then(|| format!("`{name}` is `{key}`; add `import std.{module}`"))
        })
        .collect()
}

pub(super) struct AppliedCallSignature {
    pub(super) params: Vec<Ty>,
    pub(super) return_type: Ty,
    /// The arguments bound to the signature's own type parameters.
    pub(super) type_args: Vec<Ty>,
}

#[derive(Clone, Copy)]
enum CallCallee<'a> {
    Expr(&'a Spanned<Expr>),
    Named {
        name: &'a str,
        span: &'a Span,
        declaration: Option<crate::DefId>,
    },
}

impl<'a> CallCallee<'a> {
    fn expr(self) -> Option<&'a Spanned<Expr>> {
        match self {
            Self::Expr(expr) => Some(expr),
            Self::Named { .. } => None,
        }
    }

    fn span(self) -> &'a Span {
        match self {
            Self::Expr(expr) => &expr.1,
            Self::Named { span, .. } => span,
        }
    }
}

/// The source spelling of a variant owner in a qualified fix-it: the
/// declaration's leaf name, which is how the enum is written where it is in
/// scope (`Parcel.Filled`, not `left.render.Parcel.Filled`).
pub(super) fn variant_owner_spelling(type_name: &str) -> &str {
    type_name
        .rsplit_once('.')
        .map_or(type_name, |(_, leaf)| leaf)
}

pub(super) struct VariantConstructor {
    pub(super) owner: crate::NominalId,
    pub(super) expected_params: Vec<Ty>,
    pub(super) type_params: Vec<crate::ParamHead>,
    bare_qualifier: Option<Symbol>,
}

/// The refusal of `link`, `unlink` or `monitor` on a supervisor handle: they
/// subscribe to an actor's exit, and a supervisor's own end is not one they
/// report.
pub(super) fn supervisor_observation_error(ty: &Ty, callee: &str, span: Span) -> TypeError {
    let mut error = TypeError::new(
        TypeErrorKind::InvalidOperation,
        span,
        format!(
            "`{callee}` takes an actor, and `{}` is a supervisor",
            ty.user_facing()
        ),
    );
    error
        .suggestions
        .push("observe one of its child roles, or wait for the tree with `stopped`".to_string());
    error
}

/// The actor operand of a structural actor builtin.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(super) struct ActorOperand {
    /// The argument that carries the actor.
    pub(super) slot: usize,
    /// The builtin's name, for its diagnostics.
    pub(super) callee: &'static str,
    /// Whether any value addressing a local actor qualifies, a supervisor
    /// included: the lifecycle requests and waits.
    pub(super) allows_view: bool,
    /// Whether the builtin subscribes to the actor's exit: a link or monitor.
    pub(super) observes_exit: bool,
}

impl ActorOperand {
    /// The operand of a lifecycle request or wait: `stop`, `terminate`,
    /// `stopped` or `restarted`.
    pub(super) fn lifecycle(call: &crate::actor_delivery::ActorDeliveryCall) -> Option<Self> {
        use crate::actor_delivery::ActorDeliveryCall as Call;
        let callee = match call {
            Call::Stop => "stop",
            Call::Terminate => "terminate",
            Call::AwaitStopped => "stopped",
            Call::AwaitRestarted => "restarted",
            _ => return None,
        };
        Some(Self {
            slot: 0,
            callee,
            allows_view: true,
            observes_exit: false,
        })
    }
}

impl Checker {
    pub(super) fn lookup_variant_constructor(&self, func_name: &str) -> Option<VariantConstructor> {
        if let Some(pos) = func_name.rfind("::") {
            let type_prefix = &func_name[..pos];
            let variant_name = &func_name[pos + 2..];
            // A constructor written inside its declaring package module uses
            // the bare lexical prefix (`Parcel::Filled`), but the declaration
            // is keyed under its full owner (`left.render.Parcel`). Resolve
            // that owner before consulting the compatibility bare entry.
            let lookup = |owner: crate::NominalId| {
                let td = self.type_defs.get(&owner)?;
                let expected_params = match td.variants.get(variant_name)? {
                    VariantDef::Unit => Vec::new(),
                    VariantDef::Tuple(params) => params.clone(),
                    VariantDef::Struct(_) => return None,
                };
                Some(VariantConstructor {
                    owner,
                    expected_params,
                    type_params: td.type_params.clone(),
                    bare_qualifier: None,
                })
            };
            self.nominal_in_scope(Ident::new(type_prefix))
                .or_else(|| self.nominal_at_path(type_prefix))
                .or_else(|| {
                    let canonical = self.canonical_nominal_name(type_prefix)?;
                    self.nominal_at_path(&canonical)
                })
                .and_then(lookup)
                .or_else(|| {
                    let canonical = self.import_type_name_aliases.get(&(
                        self.current_module.clone(),
                        self.current_module_idx,
                        type_prefix.to_string(),
                    ))?;
                    self.nominal_at_path(canonical).and_then(lookup)
                })
        } else {
            if self.scope_site().is_some_and(|site| {
                self.scopes
                    .value_head(&self.env, site, hew_parser::ast::Ident::new(func_name))
                    .is_some()
            }) {
                return None;
            }
            let (id, td, spelling) = self.bare_variant_owner(func_name, |_, variant| {
                matches!(variant, VariantDef::Unit | VariantDef::Tuple(_))
            })?;
            let params = match &td.variants[func_name] {
                VariantDef::Unit => Vec::new(),
                VariantDef::Tuple(params) => params.clone(),
                VariantDef::Struct(_) => unreachable!("named payloads use struct construction"),
            };
            Some(VariantConstructor {
                owner: id,
                expected_params: params,
                type_params: td.type_params.clone(),
                bare_qualifier: Some(spelling),
            })
        }
    }

    pub(super) fn expected_constructor_type_args(
        &self,
        expected: &Ty,
        owner: crate::NominalId,
        arity: usize,
    ) -> Option<Vec<Ty>> {
        match expected {
            Ty::Named { head, args }
                if head.declaration(&self.defs) == Some(owner) && args.len() == arity =>
            {
                Some(args.clone())
            }
            _ => None,
        }
    }

    /// Rebuild a constructor result from the already-resolved expected
    /// nominal, changing only its inferred arguments. The expected type owns
    /// both declaration identity and builtin discrimination; consulting its
    /// display spelling again would lose renamed builtin presentations or
    /// retag a same-spelling source declaration.
    pub(super) fn variant_nominal_from_expected(expected: &Ty, args: Vec<Ty>) -> Option<Ty> {
        let Ty::Named { head, .. } = expected else {
            return None;
        };
        Some(Ty::Named { head: *head, args })
    }

    fn lower_turbofish_elem(
        &mut self,
        constructor_name: &str,
        expected_arity: usize,
        supplied_args: &[Spanned<TypeExpr>],
        span: &Span,
    ) -> Option<Vec<Ty>> {
        if supplied_args.len() != expected_arity {
            self.report_error(
                TypeErrorKind::ArityMismatch,
                span,
                crate::error::type_argument_count_message(
                    &format!("`{constructor_name}`"),
                    expected_arity,
                    supplied_args.len(),
                ),
            );
            return None;
        }

        Some(
            supplied_args
                .iter()
                .map(|type_arg| self.resolve_type_expr(type_arg))
                .collect(),
        )
    }

    fn lower_turbofish_collection_constructor(
        &mut self,
        constructor_name: &str,
        builtin: crate::BuiltinType,
        expected_arity: usize,
        supplied_args: &[Spanned<TypeExpr>],
        span: &Span,
    ) -> Option<Ty> {
        let lowered =
            self.lower_turbofish_elem(constructor_name, expected_arity, supplied_args, span)?;
        let resolved_args: Vec<Ty> = lowered.iter().map(|ty| self.subst.resolve(ty)).collect();
        let result_ty = Ty::Named {
            head: crate::TypeHead::Builtin(builtin),
            args: resolved_args,
        };
        match builtin {
            crate::BuiltinType::HashMap => {
                self.validate_concrete_hashmap_type(&result_ty, span);
                self.record_direct_call_target(
                    span,
                    CallTarget::Runtime(crate::runtime_call::RuntimeCallFamily::HashMapNew),
                );
            }
            crate::BuiltinType::HashSet => {
                self.validate_concrete_hashset_type(&result_ty, span);
                self.record_direct_call_target(
                    span,
                    CallTarget::Runtime(crate::runtime_call::RuntimeCallFamily::HashSetNew),
                );
            }
            crate::BuiltinType::Vec => {
                self.validate_concrete_vec_type(&result_ty, span);
                self.record_direct_call_target(
                    span,
                    CallTarget::Runtime(crate::runtime_call::RuntimeCallFamily::VecNew),
                );
            }
            _ => {}
        }
        self.record_type(span, &result_ty);
        Some(result_ty)
    }

    /// Record the resolved type arguments for a generic function call site so
    /// HIR/MIR can mangle and dispatch the monomorphized symbol.
    ///
    /// Snapshot through `subst.resolve` and store **unconditionally**, even when
    /// an argument still carries a `Ty::Var`. A return-type-polymorphic call
    /// (`let s: Stack<i64> = new_stack()` / `Stack::new()`) determines its type
    /// parameters from the *expected return type*, which `check_against` only
    /// unifies in *after* `synthesize` already ran this recording inside
    /// `apply_instantiated_call_signature_with_assoc`, so dropping the entry
    /// while `T` is still an inference var would starve monomorphization.
    ///
    /// Discipline mirrors [`Self::record_concrete_record_init_type_args`]: the
    /// snapshot stores the substitution representative, so a later binding of
    /// that var propagates at the `check_program` output boundary (where every
    /// entry is re-resolved through `subst.resolve` + `materialize_literal_defaults`).
    /// The fail-closed invariant (no `Ty::Var` crosses into HIR) is preserved —
    /// [`Self::validate_call_type_args_output_contract`] prunes any entry that is
    /// still partial after inference settles, exactly as it did before; it is
    /// just enforced at the output boundary rather than at emission, parallel to
    /// how `expr_types` works.
    pub(super) fn record_concrete_call_type_args(&mut self, span: &Span, type_args: &[Ty]) {
        if type_args.is_empty() {
            return;
        }
        let snapshot: Vec<Ty> = type_args.iter().map(|ty| self.subst.resolve(ty)).collect();
        self.call_type_args
            .insert(SpanKey::in_module(span, self.current_module_idx), snapshot);
    }

    /// Record the resolved type arguments for a record (or enum-struct-variant)
    /// initializer site on a user-defined generic type.
    ///
    /// Mirrors [`record_concrete_call_type_args`] for the record-init
    /// monomorphization surface, with one structural difference: a
    /// record-init's type args may only become fully concrete *after*
    /// `check_struct_init` returns — via an outer annotation
    /// (`let x: Box<int> = Box { value: 1 }`) or an enclosing return-type
    /// unification.  Eagerly rejecting at emission time when an arg still
    /// carries a `Ty::Var` would drop entries the post-inference boundary
    /// resolve in `check_program` would have made fully concrete.
    ///
    /// Discipline: snapshot through `subst.resolve` here so later updates to
    /// the substitution propagate at the boundary; rely on
    /// [`Self::validate_record_init_type_args_output_contract`] to prune
    /// entries that are still partial after `materialize_literal_defaults`
    /// settles.  The fail-closed invariant (no `Ty::Var` crosses into HIR)
    /// is preserved — it is just enforced at the output boundary rather
    /// than at emission, parallel to how `expr_types` works.
    pub(super) fn record_concrete_record_init_type_args(&mut self, span: &Span, type_args: &[Ty]) {
        if type_args.is_empty() {
            return;
        }
        let snapshot: Vec<Ty> = type_args.iter().map(|ty| self.subst.resolve(ty)).collect();
        self.record_init_type_args
            .insert(SpanKey::in_module(span, self.current_module_idx), snapshot);
    }

    fn record_builtin_result_output_type_args(&mut self, span: &Span, ok_ty: &Ty, err_ty: &Ty) {
        self.builtin_result_output_type_args.insert(
            SpanKey::in_module(span, self.current_module_idx),
            (ok_ty.clone(), err_ty.clone()),
        );
    }

    /// Bind each call argument to a parameter slot. Positional arguments fill
    /// the leading parameters; a named argument fills the parameter it names.
    /// Every parameter must be supplied exactly once. Returns the slot of each
    /// argument that found one, and records the slots when they differ from
    /// the source order so later stages bind by parameter and still evaluate
    /// in source order.
    pub(super) fn bind_call_arguments(
        &mut self,
        args: &[CallArg],
        param_names: &[String],
        param_count: usize,
        defaults: &[Option<super::types::DefaultArgumentProvider>],
        arity_context: &str,
        span: &Span,
    ) -> Vec<Option<usize>> {
        let key = SpanKey::in_module(span, self.current_module_idx);
        let positional = || {
            (0..args.len())
                .map(|index| (index < param_count).then_some(index))
                .collect()
        };
        if defaults.iter().all(Option::is_none) && args.iter().all(|arg| arg.name().is_none()) {
            self.check_arity(args, param_count, arity_context, span);
            return positional();
        }
        // A signature registered without its declaration carries no names.
        if param_names.len() != param_count {
            self.refuse_named_arguments(args, arity_context, span);
            return vec![None; args.len()];
        }
        self.named_argument_calls.insert(key.clone());
        let mut supplied = vec![false; param_names.len()];
        let mut slots = Vec::with_capacity(args.len());
        let mut bound = true;
        for (index, arg) in args.iter().enumerate() {
            let slot = match arg.label() {
                None if index < param_names.len() => Some(index),
                None => {
                    self.report_error(
                        TypeErrorKind::ArityMismatch,
                        &arg.expr().1,
                        format!(
                            "{arity_context} takes {} but {} {} supplied",
                            crate::error::count_of(param_names.len(), "argument"),
                            args.len(),
                            crate::error::was_were(args.len())
                        ),
                    );
                    None
                }
                Some(written @ (name, label)) => {
                    match Self::named_parameter_slot(param_names, name.name.as_str()) {
                        Some(slot) if supplied[slot] => {
                            let how = if slot < index && args[slot].name().is_none() {
                                "positionally"
                            } else {
                                "by name"
                            };
                            self.report_error(
                                TypeErrorKind::NamedArgDuplicate,
                                label,
                                format!("argument `{name}` is already supplied {how}"),
                            );
                            None
                        }
                        Some(slot) => Some(slot),
                        None => {
                            self.report_unknown_label(
                                TypeErrorKind::NamedArgUnknown,
                                written,
                                param_names,
                                args,
                                format!("unknown named argument `{name}`"),
                            );
                            None
                        }
                    }
                }
            };
            match slot {
                Some(slot) => supplied[slot] = true,
                None => bound = false,
            }
            slots.push(slot);
        }
        let missing = param_names
            .iter()
            .zip(&supplied)
            .enumerate()
            .filter(|(slot, (_, supplied))| {
                !**supplied && defaults.get(*slot).is_none_or(Option::is_none)
            })
            .map(|(_, (name, _))| format!("`{name}`"))
            .collect::<Vec<_>>();
        if bound && !missing.is_empty() {
            self.report_error(
                TypeErrorKind::NamedArgMissing,
                span,
                format!("this call does not supply {}", missing.join(", ")),
            );
            bound = false;
        }
        let in_order = slots
            .iter()
            .enumerate()
            .all(|(index, slot)| *slot == Some(index));
        if bound && !in_order {
            self.call_argument_slots
                .insert(key, slots.iter().copied().map(Option::unwrap).collect());
        }
        slots
    }

    /// Refuse a label that names no parameter, offering each parameter the
    /// call leaves open as a replacement for the written label.
    fn report_unknown_label(
        &mut self,
        kind: TypeErrorKind,
        (name, label): &Spanned<Ident>,
        param_names: &[String],
        args: &[CallArg],
        message: String,
    ) {
        let positional = args.iter().filter(|arg| arg.name().is_none()).count();
        let labelled: Vec<_> = args
            .iter()
            .filter_map(CallArg::name)
            .filter_map(|name| Self::named_parameter_slot(param_names, name.name.as_str()))
            .collect();
        let open = param_names
            .iter()
            .enumerate()
            .skip(positional)
            .filter(|(slot, _)| !labelled.contains(slot))
            .map(|(_, param)| param.as_str());
        let similar = crate::error::find_similar(name.name.as_str(), open);
        self.report_error_with_suggestions_at(kind, label, Some(label), message, similar);
    }

    /// The parameter a call label names. An unused parameter `_depth` is
    /// labelled `depth`, which keeps an impl's call sites aligned with its
    /// trait.
    pub(super) fn named_parameter_slot(param_names: &[String], name: &str) -> Option<usize> {
        param_names
            .iter()
            .position(|param| param == name)
            .or_else(|| {
                param_names
                    .iter()
                    .position(|param| param.strip_prefix('_') == Some(name))
            })
    }

    /// Refuse named arguments on a callee whose parameters carry no names
    /// for a call to bind: a function value, a tuple constructor or a
    /// positional builtin. Returns whether any argument was named; the caller
    /// then types the arguments without binding them.
    pub(super) fn refuse_named_arguments(
        &mut self,
        args: &[CallArg],
        callee: &str,
        span: &Span,
    ) -> bool {
        let Some((_, label)) = args.iter().find_map(CallArg::label) else {
            return false;
        };
        self.named_argument_calls
            .insert(SpanKey::in_module(span, self.current_module_idx));
        self.report_error(
            TypeErrorKind::NamedArgUnnamedCallee,
            label,
            format!("{callee} takes positional arguments only"),
        );
        true
    }

    /// Type every argument of a refused call on its own, so the refusal does
    /// not cascade into positional mismatches.
    pub(in crate::check) fn synthesize_call_arguments(&mut self, args: &[CallArg]) {
        for arg in args {
            let (expr, sp) = arg.expr();
            self.synthesize(expr, sp);
        }
    }

    /// How a diagnostic names the callee of a call expression.
    pub(super) fn callee_label(function: &Spanned<Expr>) -> String {
        match &function.0 {
            Expr::Ident(name) => format!("`{name}`"),
            Expr::ContextVariant(context) => format!("`.{}`", context.name),
            _ => "this callee".to_string(),
        }
    }

    /// A call whose named arguments no callee rule bound or refused reached a
    /// callee without parameter names; refuse it rather than bind by position.
    pub(super) fn finish_named_arguments(
        &mut self,
        args: &[CallArg],
        callee: impl FnOnce() -> String,
        result: &Ty,
        span: &Span,
    ) {
        let key = SpanKey::in_module(span, self.current_module_idx);
        // An unresolved callee has already been reported.
        if self.named_argument_calls.contains(&key) || matches!(result, Ty::Error) {
            return;
        }
        if let Some((_, label)) = args.iter().find_map(CallArg::label) {
            self.named_argument_calls.insert(key);
            self.report_error(
                TypeErrorKind::NamedArgUnnamedCallee,
                label,
                format!("{} takes positional arguments only", callee()),
            );
        }
    }

    /// `shutdown(within: d, code: c)`: the call writes any of the signature's
    /// parameters by label, each at most once. The written shape is the
    /// runtime family; its operands are the written arguments in parameter
    /// order.
    fn check_shutdown_request(
        &mut self,
        sig: &FnSig,
        type_args: Option<&[Spanned<TypeExpr>]>,
        args: &[CallArg],
        span: &Span,
    ) -> Ty {
        let key = SpanKey::in_module(span, self.current_module_idx);
        self.named_argument_calls.insert(key.clone());
        let mut refused = false;
        if let Some(type_args) = type_args {
            let at = type_args.first().map_or(span, |arg| &arg.1);
            self.report_error(
                TypeErrorKind::InvalidOperation,
                at,
                "`shutdown` takes no type arguments".to_string(),
            );
            refused = true;
        }
        let parameters: Vec<_> = sig
            .param_names
            .iter()
            .zip(&sig.params)
            .map(|(name, param)| format!("`{name}: {}`", param.ty.user_facing()))
            .collect();
        let prepared_depth = self.prepared_inputs.len();
        let mut written = vec![false; sig.params.len()];
        let mut slots = Vec::with_capacity(args.len());
        for arg in args {
            let (expr, arg_span) = arg.expr();
            let Some(written_label @ (name, label)) = arg.label() else {
                self.report_error_with_suggestions(
                    TypeErrorKind::ShutdownArgument,
                    arg_span,
                    "E_SHUTDOWN_ARG: `shutdown` takes labelled arguments only".to_string(),
                    vec![format!("label the argument: {}", parameters.join(" or "))],
                );
                self.synthesize(expr, arg_span);
                refused = true;
                continue;
            };
            let Some(slot) = Self::named_parameter_slot(&sig.param_names, name.name.as_str())
            else {
                self.report_unknown_label(
                    TypeErrorKind::ShutdownArgument,
                    written_label,
                    &sig.param_names,
                    args,
                    format!(
                        "E_SHUTDOWN_ARG: `shutdown` has no argument `{name}`; it takes {}",
                        parameters.join(" and ")
                    ),
                );
                self.synthesize(expr, arg_span);
                refused = true;
                continue;
            };
            self.check_against(expr, arg_span, &sig.params[slot].ty);
            self.record_declared_argument_consumption(sig, slot, expr, arg_span);
            if std::mem::replace(&mut written[slot], true) {
                self.report_error(
                    TypeErrorKind::ShutdownArgument,
                    label,
                    format!("E_SHUTDOWN_ARG: `shutdown` argument `{name}` is already supplied"),
                );
                refused = true;
                continue;
            }
            slots.push(slot);
        }
        self.settle_prepared_inputs(prepared_depth);
        if refused {
            return Ty::Error;
        }
        // Operands follow the parameter order; evaluation follows the source.
        if !slots.is_sorted() {
            let operands = slots
                .iter()
                .map(|slot| slots.iter().filter(|other| *other < slot).count())
                .collect();
            self.call_argument_slots.insert(key, operands);
        }
        let [within, code] = written[..] else {
            unreachable!("a shutdown request has two parameters");
        };
        self.record_direct_call_target(
            span,
            CallTarget::Runtime(crate::runtime_call::RuntimeCallFamily::ProcessShutdown {
                within,
                code,
            }),
        );
        sig.return_type.clone()
    }

    /// Whether `target` is the `link` builtin.
    fn is_link_target(target: &CallTarget) -> bool {
        let family = match target {
            CallTarget::Runtime(family) => Some(*family),
            CallTarget::Builtin { endpoint } => {
                crate::runtime_call::RuntimeCallFamily::from_c_symbol(endpoint)
            }
            _ => None,
        };
        family == Some(crate::runtime_call::RuntimeCallFamily::ActorLink)
    }

    /// The signature of `link(actor, on_partition: choice)`. The builtin is
    /// registered with its one-parameter signature and gains its optional
    /// partition choice at the call, as `assert` gains its message.
    fn link_with_partition(mut sig: FnSig) -> FnSig {
        sig.params.push(crate::CallableParameter::borrowed(
            crate::actor_delivery::nominal(crate::KnownDecl::LinkPartition, Vec::new()),
        ));
        sig.param_names = vec!["actor".to_string(), "on_partition".to_string()];
        sig
    }

    /// The partition choice of a `link` is labelled and written as one of
    /// `LinkPartition`'s variants, so the link it makes is known where it is
    /// made.
    fn check_link_partition_argument(&mut self, arg: &CallArg) {
        let (expr, arg_span) = arg.expr();
        // Another label is already refused as an unknown argument.
        if arg
            .label()
            .is_some_and(|(name, _)| name.name.as_str() != "on_partition")
        {
            return;
        }
        let labelled = arg.label().is_some();
        let written = match expr {
            Expr::FieldAccess { object, .. } => {
                matches!(&object.0, Expr::Ident(owner) if owner.name.as_str() == "LinkPartition")
            }
            Expr::ContextVariant(variant) => variant.record.is_none(),
            _ => false,
        };
        if labelled && written {
            return;
        }
        self.report_error_with_suggestions(
            TypeErrorKind::InvalidOperation,
            arg_span,
            "`link` takes its partition choice as `on_partition:` naming a `LinkPartition` \
             variant"
                .to_string(),
            vec![
                "write `on_partition: LinkPartition.Unlink` or `on_partition: LinkPartition.Crash`"
                    .to_string(),
            ],
        );
    }

    /// Whether parameter `i` of a built-in method is a collection index, the
    /// `i64` named `index` in its standard-library declaration. An index
    /// widens a narrower signed integer, as `x[i]` does.
    pub(super) fn is_index_parameter(sig: &FnSig, i: usize) -> bool {
        sig.extern_symbol.is_some()
            && sig.param_names.get(i).is_some_and(|name| name == "index")
            && sig.params.get(i).is_some_and(|param| param.ty == Ty::I64)
    }

    /// Check argument `i` against its parameter type; an index widens.
    fn check_positional_argument(&mut self, sig: &FnSig, i: usize, arg: (&Expr, &Span), ty: &Ty) {
        if Self::is_index_parameter(sig, i) {
            self.check_numeric_index(arg.0, arg.1);
        } else {
            self.check_against(arg.0, arg.1, ty);
        }
    }

    /// Check the arguments of a call to a C variadic extern.
    ///
    /// The declared parameters take their arguments positionally, as C does;
    /// every further argument passes through `...`. Its type is settled only
    /// after numeric inference, so its C representation and default
    /// argument promotion are decided in [`Self::finish_variadic_arguments`].
    fn apply_variadic_call_arguments(
        &mut self,
        sig: &FnSig,
        params: &[Ty],
        args: &[CallArg],
        arity_context: &str,
        span: &Span,
    ) {
        if self.refuse_named_arguments(args, arity_context, span) {
            self.synthesize_call_arguments(args);
            return;
        }
        if args.len() < params.len() {
            self.report_error(
                TypeErrorKind::ArityMismatch,
                span,
                format!(
                    "{arity_context} takes at least {} but {} {} supplied",
                    crate::error::count_of(params.len(), "argument"),
                    args.len(),
                    crate::error::was_were(args.len())
                ),
            );
        }
        for (i, arg) in args.iter().enumerate() {
            let (expr, sp) = arg.expr();
            if let Some(param_ty) = params.get(i) {
                self.check_positional_argument(sig, i, (expr, sp), param_ty);
                self.record_declared_argument_consumption(sig, i, expr, sp);
                continue;
            }
            let ty = self.synthesize(expr, sp);
            self.deferred_variadic_arguments.insert(
                SpanKey::in_module(sp, self.current_module_idx),
                DeferredVariadicArgument {
                    ty,
                    span: sp.clone(),
                    callee: arity_context.to_string(),
                    scope: super::types::ElaborationScope::capture(self),
                },
            );
        }
    }

    /// Give each argument passed through `...` its C representation.
    ///
    /// Only C scalars and pointers have one: integers, floating-point
    /// numbers, `bool`, raw pointers and `#[opaque]` handles. C's default
    /// argument promotions apply, so a `bool` or an integer narrower than
    /// `int` widens to `i32` and an `f32` to `f64`; the widening is published
    /// as an ordinary numeric conversion of the argument.
    pub(super) fn finish_variadic_arguments(&mut self) {
        for (key, pending) in std::mem::take(&mut self.deferred_variadic_arguments) {
            let DeferredVariadicArgument {
                ty,
                span,
                callee,
                scope,
            } = pending;
            scope.with_checker(self, |checker| {
                let ty = checker
                    .normalize_for_use(&ty)
                    .materialize_literal_defaults();
                let promoted =
                    match &ty {
                        Ty::Bool | Ty::I8 | Ty::I16 | Ty::U8 | Ty::U16 => Some(Ty::I32),
                        Ty::F32 => Some(Ty::F64),
                        Ty::I32
                        | Ty::I64
                        | Ty::U32
                        | Ty::U64
                        | Ty::Isize
                        | Ty::Usize
                        | Ty::F64
                        | Ty::Pointer { .. }
                        | Ty::Error => None,
                        Ty::Named { head, .. } if checker.is_user_opaque_type(*head) => None,
                        other => {
                            let hint = match other {
                            Ty::Char => "pass the character's code point, converted with `as u32`",
                            Ty::String => {
                                "a `string` is not a C string; pass a NUL-terminated `*const u8`"
                            }
                            _ => "pass an integer, a floating-point number, a raw pointer or an \
                                  `#[opaque]` handle",
                        };
                            checker.report_error_with_suggestions(
                                TypeErrorKind::VariadicArgument,
                                &span,
                                format!(
                                    "{callee} cannot take `{}` through `...`: only C scalars and \
                                 pointers can be passed as variadic arguments",
                                    other.user_facing()
                                ),
                                vec![hint.to_string()],
                            );
                            None
                        }
                    };
                if let Some(promoted) = promoted {
                    checker.numeric_operand_coercions.insert(key, promoted);
                }
            });
        }
    }

    /// Find inference variables in the inputs of any remaining projection.
    fn collect_projection_inputs(ty: &Ty, vars: &mut HashSet<TypeVar>) {
        if matches!(ty, Ty::AssocType { .. }) {
            collect_unresolved_inference_vars(ty, vars);
        } else {
            ty.for_each_child(&mut |child| Self::collect_projection_inputs(child, vars));
        }
    }

    fn infer_argument_projection_inputs(
        &mut self,
        args: &[CallArg],
        slots: impl Iterator<Item = Option<usize>> + Clone,
        params: &[Ty],
    ) {
        if self.probing_projection_arguments {
            return;
        }
        let mut variables = HashSet::new();
        for slot in slots.clone().take(args.len()).flatten() {
            let param = &params[slot];
            if param.has_inference_var() {
                Self::collect_projection_inputs(&self.normalize_for_use(param), &mut variables);
            }
        }
        if variables.is_empty() {
            return;
        }

        // Later arguments can establish the expected type of an earlier one.
        // Collect type evidence in isolation so the real argument walk can
        // check every expression and record ownership and effects in source order.
        let mut probe = self.fork_input_state();
        probe.probing_projection_arguments = true;
        for (arg, slot) in args.iter().zip(slots) {
            if let Some(slot) = slot {
                let (expr, span) = arg.expr();
                probe.check_against(expr, span, &params[slot]);
            }
        }
        probe.finish_argument_projection_checks();
        for var in variables {
            let inferred = probe
                .normalize_preserving_aliases(&Ty::Var(var))
                .materialize_literal_defaults();
            if !inferred.has_inference_var() && !inferred.contains_error() {
                self.subst
                    .insert(var, &inferred)
                    .expect("the probe resolved this variable");
            }
        }
    }

    #[expect(
        clippy::too_many_arguments,
        reason = "call application needs the signature, source args, span, arity mode, and the callee identity that makes generic obligations discoverable"
    )]
    #[expect(
        clippy::too_many_lines,
        reason = "call application keeps inference, argument ownership, and its checked signature together"
    )]
    pub(super) fn apply_instantiated_call_signature_with_assoc(
        &mut self,
        sig: &FnSig,
        type_args: Option<&[Spanned<TypeExpr>]>,
        args: &[CallArg],
        span: &Span,
        arg_application: SignatureArgApplication<'_>,
        record_call_type_args: bool,
        callee: Option<GenericCallee<'_>>,
    ) -> AppliedCallSignature {
        if let Some(method) = &sig.impl_method {
            self.check_declaration_visible(method.declaration, span);
        }
        let receiver = match &callee {
            Some(GenericCallee::Method { receiver, .. }) => *receiver,
            _ => super::types::MethodReceiver::TypeArguments(&[]),
        };
        let (mut freshened_params, mut freshened_ret, resolved_type_args) =
            self.instantiate_fn_sig_for_method_call(sig, type_args, span, receiver);
        let declaration = match &callee {
            Some(GenericCallee::Function { declaration }) => Some(*declaration),
            Some(GenericCallee::Method { declaration, .. }) => {
                declaration.or_else(|| sig.impl_method.as_ref().map(|m| m.declaration))
            }
            None => None,
        };
        let offload = declaration.is_some_and(|id| self.extern_table.is_offload(id));
        if let Some(id) = declaration {
            freshened_ret = self.extern_table.call_result(id, freshened_ret);
        }
        // Bind an operation option in a separate final slot. It is never a
        // parameter of the source callable or part of the foreign ABI.
        let mut names;
        let arg_application = match arg_application {
            SignatureArgApplication::FunctionLike {
                param_names,
                arity_context,
            } if args
                .iter()
                .any(|a| a.name().is_some_and(|n| n.name.as_str() == "timeout"))
                && !param_names.iter().any(|n| n == "timeout")
                && (offload || sig.io_timeout) =>
            {
                self.io_timeouts
                    .insert(SpanKey::in_module(span, self.current_module_idx));
                names = param_names.to_vec();
                names.push("timeout".into());
                freshened_params.push(Ty::Duration);
                SignatureArgApplication::FunctionLike {
                    param_names: &names,
                    arity_context,
                }
            }
            application => application,
        };

        // A contextual result constrains fresh generic parameters before
        // arguments are checked. Otherwise a literal argument is published at
        // its default width while this same instance later adopts the result's
        // width. Failed relations remain for the ordinary result diagnostic.
        if !sig.type_params.is_empty() {
            let key = SpanKey::in_module(span, self.current_module_idx);
            if let Some(expected) = self
                .call_result_expectations
                .last()
                .filter(|(site, _)| *site == key)
                .map(|(_, ty)| ty.clone())
            {
                let expected = self.normalize_for_use(&expected);
                let snapshot = self.subst.snapshot();
                if crate::unify::unify(&mut self.subst, &expected, &freshened_ret).is_err() {
                    self.subst.restore(snapshot);
                }
            }
        }

        let prepared_depth = self.prepared_inputs.len();
        let enclosing_projections = self.deferred_argument_projections.replace(Vec::new());
        let mut argument_spans = Vec::new();
        match arg_application {
            SignatureArgApplication::PositionalOnly { arity_context }
            | SignatureArgApplication::FunctionLike { arity_context, .. }
                if sig.variadic =>
            {
                self.apply_variadic_call_arguments(
                    sig,
                    &freshened_params,
                    args,
                    &arity_context,
                    span,
                );
            }
            SignatureArgApplication::PositionalOnly { arity_context } => {
                if self.refuse_named_arguments(args, &arity_context, span) {
                    self.synthesize_call_arguments(args);
                } else {
                    self.check_arity(args, freshened_params.len(), &arity_context, span);
                    let slots = (0..freshened_params.len()).map(Some);
                    self.infer_argument_projection_inputs(args, slots, &freshened_params);
                    for (i, arg) in args.iter().enumerate() {
                        if let Some(param_ty) = freshened_params.get(i) {
                            let (expr, sp) = arg.expr();
                            argument_spans.push((i, sp.clone()));
                            self.check_positional_argument(sig, i, (expr, sp), param_ty);
                            self.record_declared_argument_consumption(sig, i, expr, sp);
                        }
                    }
                }
            }
            SignatureArgApplication::FunctionLike {
                param_names,
                arity_context,
            } => {
                let slots = self.bind_call_arguments(
                    args,
                    param_names,
                    freshened_params.len(),
                    &sig.param_defaults,
                    &arity_context,
                    span,
                );
                self.infer_argument_projection_inputs(
                    args,
                    slots.iter().copied(),
                    &freshened_params,
                );
                for (i, arg) in args.iter().enumerate() {
                    let (expr, sp) = arg.expr();
                    match slots.get(i).copied().flatten() {
                        Some(slot) => {
                            argument_spans.push((slot, sp.clone()));
                            self.check_against(expr, sp, &freshened_params[slot]);
                            self.record_declared_argument_consumption(sig, slot, expr, sp);
                        }
                        None => {
                            self.synthesize(expr, sp);
                        }
                    }
                }
                self.check_default_arguments(
                    sig,
                    &slots,
                    &resolved_type_args,
                    &freshened_params,
                    span,
                );
            }
        }

        self.settle_prepared_inputs(prepared_depth);
        self.finish_argument_projection_checks();
        self.deferred_argument_projections = enclosing_projections;

        self.reject_interceptor_return(&freshened_ret, span);
        let enclosing_arguments = std::mem::replace(&mut self.bound_argument_spans, argument_spans);
        self.enforce_signature_bounds(sig, &resolved_type_args, span);
        self.bound_argument_spans = enclosing_arguments;
        if let Some(GenericCallee::Function { declaration }) = &callee {
            self.note_display_builtin_call(*declaration, &resolved_type_args);
        }
        if let Some(GenericCallee::Method {
            type_name, method, ..
        }) = &callee
        {
            self.enforce_receiver_obligations(sig, &resolved_type_args, method, type_name, span);
        }

        if record_call_type_args && !sig.type_params.is_empty() {
            self.record_concrete_call_type_args(span, &resolved_type_args);
        }

        // THE recording point for generic applications. Every application shape
        // funnels through here, so structural-equality obligations are observed
        // for methods and trait-impl methods exactly as they are for free
        // functions.
        if let Some(mut callee) = callee {
            if let GenericCallee::Method { declaration, .. } = &mut callee {
                if declaration.is_none() {
                    *declaration = sig.impl_method.as_ref().map(|method| method.declaration);
                }
            }
            self.record_generic_application(callee, &sig.type_params, &resolved_type_args, span);
        }

        AppliedCallSignature {
            params: freshened_params,
            return_type: freshened_ret,
            type_args: resolved_type_args,
        }
    }

    pub(super) fn check_call_against_expected_constructor(
        &mut self,
        func: &Spanned<Expr>,
        type_args: Option<&[Spanned<TypeExpr>]>,
        args: &[CallArg],
        expected: &Ty,
        span: &Span,
    ) -> Option<Ty> {
        self.check_call_against_expected_constructor_callee(
            CallCallee::Expr(func),
            type_args,
            args,
            expected,
            span,
        )
    }

    pub(in crate::check) fn check_call_against_expected_constructor_named(
        &mut self,
        func_name: &str,
        func_span: &Span,
        type_args: Option<&[Spanned<TypeExpr>]>,
        args: &[CallArg],
        expected: &Ty,
        span: &Span,
    ) -> Option<Ty> {
        self.check_call_against_expected_constructor_callee(
            CallCallee::Named {
                name: func_name,
                span: func_span,
                declaration: None,
            },
            type_args,
            args,
            expected,
            span,
        )
    }

    #[expect(
        clippy::too_many_lines,
        reason = "expected-type constructor checking shares variant, Option/Result, and Vec.new context"
    )]
    fn check_call_against_expected_constructor_callee(
        &mut self,
        callee: CallCallee<'_>,
        type_args: Option<&[Spanned<TypeExpr>]>,
        args: &[CallArg],
        expected: &Ty,
        span: &Span,
    ) -> Option<Ty> {
        if let Some(func) = callee.expr() {
            self.record_callee_path_resolution(&func.0, &func.1);
            if matches!(&func.0, Expr::Ident(name) if self.innermost_callee(*name).0.is_some()) {
                return None;
            }
        }
        if let Some(Expr::ContextVariant(context)) = callee.expr().map(|func| &func.0) {
            if let Some(result) = self.dispatch_context_builtin_variant(
                expected,
                context,
                &super::type_members::DottedTypeMemberUse::Call {
                    args,
                    expected: Some(expected),
                    span,
                },
            ) {
                self.record_construct_call(span);
                return Some(result);
            }
        }
        // Resolve the function name first so we can route turbofish for
        // `Vec.new` before the blanket early-return for other constructors.
        let mut contextual_name = None;
        let mut contextual_name_span = Span::default();
        let func_name = match callee {
            CallCallee::Named { name, .. } => name.to_string(),
            CallCallee::Expr(func) => match &func.0 {
                Expr::Ident(name) => name.to_string(),
                Expr::ContextVariant(context) => {
                    let Some(owner) = self.context_variant_expected_owner(expected, span) else {
                        for arg in args {
                            let (expr, arg_span) = arg.expr();
                            self.synthesize(expr, arg_span);
                        }
                        return Some(Ty::Error);
                    };
                    contextual_name = Some(context.name);
                    contextual_name_span = context.name_span.clone();
                    format!("{owner}::{}", context.name)
                }
                Expr::FieldAccess { object, field } => {
                    let Expr::Ident(obj_name) = &object.0 else {
                        return None;
                    };
                    format!("{obj_name}::{}", field.0)
                }
                _ => return None,
            },
        };

        let constructor_family =
            crate::runtime_call::RuntimeCallFamily::from_checker_signature(func_name.as_str());
        // Constructors with explicit type args that are not covered here fall
        // through to the generic call resolver.
        if type_args.is_some()
            && !matches!(
                constructor_family,
                Some(
                    crate::runtime_call::RuntimeCallFamily::VecNew
                        | crate::runtime_call::RuntimeCallFamily::HashMapNew
                        | crate::runtime_call::RuntimeCallFamily::HashSetNew
                )
            )
        {
            return None;
        }

        let resolved_expected = self.subst.resolve(expected);

        if let Some(context_ident) = contextual_name {
            let context_name = context_ident.name.as_str();
            match self.context_variant_definition(&resolved_expected, context_name) {
                Some(VariantDef::Tuple(_)) => {}
                Some(_) => {
                    for arg in args {
                        let (expr, arg_span) = arg.expr();
                        self.synthesize(expr, arg_span);
                    }
                    self.report_error(
                        TypeErrorKind::PathKindMismatch,
                        span,
                        format!(
                            "E_PATH_KIND_MISMATCH: variant `{func_name}` is not a tuple constructor"
                        ),
                    );
                    return Some(Ty::Error);
                }
                None => {
                    for arg in args {
                        let (expr, arg_span) = arg.expr();
                        self.synthesize(expr, arg_span);
                    }
                    let advice = self.variant_advice(&resolved_expected, context_name);
                    self.report_error_with_suggestions(
                        TypeErrorKind::PathMemberNotFound,
                        span,
                        format!(
                            "type `{}` has no variant `{context_name}`",
                            resolved_expected.user_facing()
                        ),
                        advice,
                    );
                    return Some(Ty::Error);
                }
            }
            self.record_context_variant_resolution(
                &resolved_expected,
                context_ident.name,
                &contextual_name_span,
            );
        }

        if let Some(targs) = type_args {
            match constructor_family {
                Some(crate::runtime_call::RuntimeCallFamily::HashMapNew) => {
                    self.check_arity(args, 0, "`HashMap.new`", span);
                    let Some(result_ty) = self.lower_turbofish_collection_constructor(
                        "HashMap",
                        crate::BuiltinType::HashMap,
                        2,
                        targs,
                        span,
                    ) else {
                        self.record_type(span, &Ty::Error);
                        return Some(Ty::Error);
                    };
                    return Some(result_ty);
                }
                Some(crate::runtime_call::RuntimeCallFamily::HashSetNew) => {
                    self.check_arity(args, 0, "`HashSet.new`", span);
                    let Some(result_ty) = self.lower_turbofish_collection_constructor(
                        "HashSet",
                        crate::BuiltinType::HashSet,
                        1,
                        targs,
                        span,
                    ) else {
                        self.record_type(span, &Ty::Error);
                        return Some(Ty::Error);
                    };
                    return Some(result_ty);
                }
                _ => {}
            }
        }

        // Expected-type path for the map and set constructors, mirroring the
        // `Vec.new()` block below. `var m: HashMap<K, V> = HashMap.new()` and a
        // record-literal field initializer (`labels: HashMap.new()`) carry no
        // turbofish, so without this branch the call falls through to the
        // builtin catalog and reaches SIR as an opaque `HashMap::new` endpoint
        // with no ownership contract. The callee identity is one runtime family
        // whatever `K`/`V` turn out to be, so the target is recorded even when a
        // type argument is still an inference variable — the same reason
        // `Vec.new()` records eagerly.
        if let Some((builtin, name, arity)) = match constructor_family {
            Some(crate::runtime_call::RuntimeCallFamily::HashMapNew) => {
                Some((crate::BuiltinType::HashMap, "HashMap", 2))
            }
            Some(crate::runtime_call::RuntimeCallFamily::HashSetNew) => {
                Some((crate::BuiltinType::HashSet, "HashSet", 1))
            }
            _ => None,
        } {
            self.check_arity(args, 0, &format!("`{name}.new`"), span);
            let Ty::Named {
                head,
                args: expected_args,
            } = &resolved_expected
            else {
                return None;
            };
            if *head != crate::TypeHead::Builtin(builtin) || expected_args.len() != arity {
                return None;
            }
            let resolved_args: Vec<Ty> = expected_args
                .iter()
                .map(|arg| self.subst.resolve(arg))
                .collect();
            if resolved_args.iter().any(|arg| matches!(arg, Ty::Error)) {
                self.record_type(span, &Ty::Error);
                return Some(Ty::Error);
            }
            let result_ty = Ty::Named {
                head: crate::TypeHead::Builtin(builtin),
                args: resolved_args.clone(),
            };
            if !resolved_args.iter().any(|arg| matches!(arg, Ty::Var(_))) {
                match builtin {
                    crate::BuiltinType::HashMap => {
                        self.validate_concrete_hashmap_type(&result_ty, span);
                    }
                    _ => {
                        self.validate_concrete_hashset_type(&result_ty, span);
                    }
                }
            }
            self.record_type(span, &result_ty);
            self.record_direct_call_target(
                span,
                CallTarget::Runtime(
                    constructor_family.expect("matched a canonical collection constructor"),
                ),
            );
            return Some(result_ty);
        }

        if constructor_family == Some(crate::runtime_call::RuntimeCallFamily::VecNew) {
            self.check_arity(args, 0, "`Vec.new`", span);

            // Determine element type. Turbofish (`Vec::<T>::new()` or
            // `Vec::new::<T>()`) takes priority over the expected-type
            // annotation path (`let v: Vec<T> = Vec::new()`).
            let elem_ty: Ty = if let Some(targs) = type_args {
                let Some(mut lowered) = self.lower_turbofish_elem("Vec", 1, targs, span) else {
                    self.record_type(span, &Ty::Error);
                    return Some(Ty::Error);
                };
                lowered.remove(0)
            } else {
                // Expected-type path: infer element type from the surrounding
                // `Vec<T>` annotation.
                let Ty::Named {
                    head,
                    args: vec_args,
                } = &resolved_expected
                else {
                    return None;
                };
                if *head != crate::TypeHead::Builtin(crate::BuiltinType::Vec) || vec_args.len() != 1
                {
                    return None;
                }
                self.subst.resolve(&vec_args[0])
            };

            if matches!(elem_ty, Ty::Var(_)) {
                // Element type still unresolved — return a Vec<Var> or the
                // expected type as-is (both are valid deferred placeholders).
                let result_ty = if type_args.is_some() {
                    Ty::Named {
                        head: crate::TypeHead::Builtin(crate::BuiltinType::Vec),
                        args: vec![elem_ty],
                    }
                } else {
                    resolved_expected.clone()
                };
                self.record_type(span, &result_ty);
                // The ELEMENT type is deferred here; the CALLEE identity is not.
                // `Vec::new` resolves to one runtime family whatever `T` turns
                // out to be, and HIR treats an ordinary call that reaches
                // lowering without a `direct_call_targets` entry as a hard
                // boundary violation. Deferring the fact alongside the element
                // type is what made a generic record-literal field initializer
                // (`Bag { items: Vec::new() }`, `T` seeded from the field) fail
                // closed at the HIR boundary while its annotated sibling
                // (`let b: Bag<i64> = …`) compiled.
                self.record_direct_call_target(
                    span,
                    CallTarget::Runtime(crate::runtime_call::RuntimeCallFamily::VecNew),
                );
                return Some(result_ty);
            }
            if matches!(elem_ty, Ty::Error) {
                self.record_type(span, &Ty::Error);
                return Some(Ty::Error);
            }
            if crate::vec_authority::classify_element(&elem_ty, self.type_def_view())
                == Some(crate::vec_authority::VecElementToken::Layout)
                && matches!(elem_ty, Ty::Named { .. })
                // An element that still carries an unresolved type parameter
                // (`Option<T>`, `W<T>`) cannot have its Copy-vs-owned verdict
                // decided on the generic spine — the abstract `T` reads
                // non-Copy AND non-owned-admissible for a builtin nominal, which
                // would falsely reject `Vec<Option<T>>::new()`. Admit here and
                // let the per-monomorphization resolver classify the substituted
                // element (fail-closed there if genuinely unsupported) — the
                // same deferral the element-typed method resolution takes.
                && !Self::vec_element_contains_abstract_type_param(&elem_ty)
            {
                // The element's value class decides: a `BitCopy` element takes
                // the plain layout family, every other class the owned-element
                // descriptor whose clone and destroy actions come from the same
                // class row. Only a type the class rule refuses outright has no
                // element ABI at all.
                if let Some((kind, reason)) = self.element_admission_refusal(&elem_ty) {
                    self.report_error(
                        kind,
                        span,
                        format!(
                            "`{}` cannot be a `Vec` element: {reason}",
                            elem_ty.user_facing()
                        ),
                    );
                    self.record_type(span, &Ty::Error);
                    return Some(Ty::Error);
                }
            }
            // Construct and record the result type. Turbofish builds Vec<elem_ty>
            // directly; the expected-type path returns resolved_expected (which
            // already has the correct Vec<T> shape).
            let result_ty = if type_args.is_some() {
                Ty::Named {
                    head: crate::TypeHead::Builtin(crate::BuiltinType::Vec),
                    args: vec![self.subst.resolve(&elem_ty)],
                }
            } else {
                resolved_expected.clone()
            };
            self.record_type(span, &result_ty);
            self.record_direct_call_target(
                span,
                CallTarget::Runtime(crate::runtime_call::RuntimeCallFamily::VecNew),
            );
            return Some(result_ty);
        }

        let Ok(canonical_lifecycle) =
            self.canonicalize_source_lifecycle_value_path(func_name.as_str(), span)
        else {
            return Some(Ty::Error);
        };
        let constructor_name = canonical_lifecycle.as_deref().unwrap_or(func_name.as_str());
        if let Some(VariantConstructor {
            owner,
            expected_params,
            type_params,
            ..
        }) = self.lookup_variant_constructor(constructor_name)
        {
            if contextual_name.is_none() && !func_name.as_str().contains("::") {
                self.report_bare_variant_expr(func_name.as_str(), &format!(".{func_name}"), span);
            }
            let mut inferred_args =
                self.expected_constructor_type_args(&resolved_expected, owner, type_params.len())?;
            self.check_arity(args, expected_params.len(), "this function", span);
            {
                let subst_map: HashMap<crate::ParamHead, Ty> = type_params
                    .iter()
                    .zip(inferred_args.iter())
                    .map(|(p, a)| (*p, a.clone()))
                    .collect();
                for (i, arg) in args.iter().enumerate() {
                    if let Some(param_ty) = expected_params.get(i) {
                        let (expr, arg_span) = arg.expr();
                        let expected_ty = param_ty.substitute_type_params_parallel(&subst_map);
                        if owner == crate::KnownDecl::Visibility.nominal() {
                            self.effect_graph
                                .filter_arguments
                                .insert(SpanKey::in_module(arg_span, self.current_module_idx));
                        }
                        self.check_against(expr, arg_span, &expected_ty);
                        self.record_value_transfer(expr, arg_span);
                    }
                }
            }
            let resolved_args: Vec<Ty> = inferred_args
                .drain(..)
                .map(|ty| self.subst.resolve(&ty))
                .collect();
            self.enforce_nominal_instantiation_bounds(owner, &resolved_args, span);
            let result_ty = Self::variant_nominal_from_expected(&resolved_expected, resolved_args)
                .expect("constructor expected-type match requires a named nominal");
            self.record_construct_call(span);
            self.record_type(span, &result_ty);
            return Some(result_ty);
        }

        if let Some(context_name) = contextual_name {
            for arg in args {
                let (expr, arg_span) = arg.expr();
                self.synthesize(expr, arg_span);
            }
            self.report_error(
                TypeErrorKind::PathMemberNotFound,
                span,
                format!(
                    "E_PATH_MEMBER_NOT_FOUND: expected type `{}` has no tuple variant `{context_name}`",
                    resolved_expected.user_facing()
                ),
            );
            return Some(Ty::Error);
        }

        let result = self.check_builtin_variant_against_expected(
            func_name.as_str(),
            args,
            &resolved_expected,
            span,
        )?;
        self.record_construct_call(span);
        // Only the bare source spelling reaches here: dotted heads check their
        // builtin constructor directly.
        self.report_bare_variant_expr(func_name.as_str(), &format!(".{func_name}"), span);
        Some(result)
    }

    /// Check a builtin `Some`/`Ok`/`Err` constructor call against an expected
    /// `Option`/`Result` type. `None` when `name` is not one of them or the
    /// expected type does not select its builtin owner.
    pub(super) fn check_builtin_variant_against_expected(
        &mut self,
        name: &str,
        args: &[CallArg],
        resolved_expected: &Ty,
        span: &Span,
    ) -> Option<Ty> {
        match name {
            "Some" => {
                let inner_ty = resolved_expected.as_option()?.clone();
                self.check_arity(args, 1, "`Some`", span);
                if let Some(arg) = args.first() {
                    let (expr, arg_span) = arg.expr();
                    self.check_against(expr, arg_span, &inner_ty);
                    self.record_value_transfer(expr, arg_span);
                }
                let result_ty = Ty::option(self.subst.resolve(&inner_ty));
                self.record_type(span, &result_ty);
                Some(result_ty)
            }
            "Ok" => {
                let (ok_ty, err_ty) = resolved_expected.as_result()?;
                self.check_arity(args, 1, "`Ok`", span);
                if let Some(arg) = args.first() {
                    let (expr, arg_span) = arg.expr();
                    self.check_against(expr, arg_span, ok_ty);
                    self.record_value_transfer(expr, arg_span);
                }
                self.record_builtin_result_output_type_args(span, ok_ty, err_ty);
                let result_ty = Ty::result(self.subst.resolve(ok_ty), self.subst.resolve(err_ty));
                self.record_type(span, &result_ty);
                Some(result_ty)
            }
            "Err" => {
                let (ok_ty, err_ty) = resolved_expected.as_result()?;
                self.check_arity(args, 1, "`Err`", span);
                if let Some(arg) = args.first() {
                    let (expr, arg_span) = arg.expr();
                    self.check_against(expr, arg_span, err_ty);
                    self.record_value_transfer(expr, arg_span);
                }
                self.record_builtin_result_output_type_args(span, ok_ty, err_ty);
                let result_ty = Ty::result(self.subst.resolve(ok_ty), self.subst.resolve(err_ty));
                self.record_type(span, &result_ty);
                Some(result_ty)
            }
            _ => None,
        }
    }

    /// Check a builtin `Some`/`None`/`Ok`/`Err` constructor call with no
    /// expected type selecting its payload. `None` for any other name.
    pub(super) fn check_builtin_variant_call(
        &mut self,
        name: &str,
        args: &[CallArg],
        span: &Span,
    ) -> Option<Ty> {
        match name {
            "Some" => {
                self.check_arity(args, 1, "`Some`", span);
                let t = Ty::Var(TypeVar::fresh());
                if let Some(arg) = args.first() {
                    let (expr, sp) = arg.expr();
                    self.check_against(expr, sp, &t);
                }
                Some(Ty::option(t))
            }
            "None" => {
                self.check_arity(args, 0, "`None`", span);
                Some(Ty::option(Ty::Var(TypeVar::fresh())))
            }
            "Ok" => {
                self.check_arity(args, 1, "`Ok`", span);
                let ok_ty = Ty::Var(TypeVar::fresh());
                let err_ty = Ty::Var(TypeVar::fresh());
                if let Some(arg) = args.first() {
                    let (expr, sp) = arg.expr();
                    self.check_against(expr, sp, &ok_ty);
                }
                self.record_builtin_result_output_type_args(span, &ok_ty, &err_ty);
                Some(Ty::result(ok_ty, err_ty))
            }
            "Err" => {
                self.check_arity(args, 1, "`Err`", span);
                let ok_ty = Ty::Var(TypeVar::fresh());
                let err_ty = Ty::Var(TypeVar::fresh());
                if let Some(arg) = args.first() {
                    let (expr, sp) = arg.expr();
                    self.check_against(expr, sp, &err_ty);
                }
                self.record_builtin_result_output_type_args(span, &ok_ty, &err_ty);
                Some(Ty::result(ok_ty, err_ty))
            }
            _ => None,
        }
    }

    /// Check the resolved declaration so aliases and first-class references
    /// have the same platform support as direct calls.
    pub(super) fn report_wasm_callable_limit(&mut self, callable: crate::DefId, span: &Span) {
        if !self.wasm_target && !self.sandbox_target {
            return;
        }
        match self.call_target_for_callable(callable) {
            // The `Node::*` distributed cluster API (`Node::start`,
            // `Node::connect`, `Node::identity_key`, `Node::publish`,
            // `Node::lookup`, …) lowers to the native mesh transport
            // (`hew_node_api_*`), which is not compiled for wasm32. Reject at
            // check time so the call fails closed with a structured diagnostic
            // instead of compiling to a wasm module that imports an undefined
            // `env::hew_node_api_*` symbol and traps at instantiation.
            CallTarget::Runtime(family)
                if family.runtime_capability()
                    == Some(crate::runtime_call::RuntimeCapability::Node) =>
            {
                self.reject_wasm_feature(span, WasmUnsupportedFeature::Distributed);
            }
            _ => {}
        }
    }

    /// Check a positional record constructor in the selected module namespace.
    /// Its signature lives on the record declaration.
    pub(super) fn try_check_module_record_constructor(
        &mut self,
        module: crate::ModuleId,
        member: Ident,
        type_args: Option<&[Spanned<TypeExpr>]>,
        args: &[CallArg],
        span: &Span,
    ) -> Option<Ty> {
        let declaration = self.nominal_in_module(module, member)?.declaration();
        if self.defs.kind(declaration) != crate::DeclarationKind::Record {
            return None;
        }
        let sig = self.fn_sigs.get(&declaration)?.clone();
        if !self.check_declaration_visible(declaration, span) {
            self.synthesize_call_arguments(args);
            return Some(Ty::Error);
        }
        let applied = self.apply_instantiated_call_signature_with_assoc(
            &sig,
            type_args,
            args,
            span,
            SignatureArgApplication::PositionalOnly {
                arity_context: format!("constructor `{member}`"),
            },
            true,
            Some(GenericCallee::Function { declaration }),
        );
        self.record_construct_call(span);
        let target = CallTarget::RecordConstructor(declaration);
        self.record_method_call_rewrite(
            span,
            MethodCallRewrite::RewriteModuleQualifiedToFunction {
                target: target.clone(),
                c_symbol: self.defs.path(declaration).to_string(),
            },
        );
        self.record_direct_call_target(span, target);
        Some(applied.return_type)
    }

    /// Resolve a namespaced module-qualified call `module::fn(args)` against an
    /// imported module's free functions, mirroring the dot-form dispatch in
    /// `check_method_call`.
    ///
    /// Returns `Some(ret_ty)` when the call names a known module and the
    /// `module.fn` registry key resolves (including a reported `Ty::Error` for
    /// a visibility violation), and `None` when `func_name` is not a
    /// module-qualified call, the module is unknown, or no `module.fn` key
    /// exists — leaving the existing `undefined function` diagnostic to fire.
    fn try_check_namespaced_module_call(
        &mut self,
        func_name: &str,
        type_args: Option<&[Spanned<TypeExpr>]>,
        args: &[CallArg],
        span: &Span,
    ) -> Option<Ty> {
        let (module_name, method) = func_name.split_once("::")?;
        if method.contains("::") {
            return None;
        }
        if !self.module_binding_in_current_file(Ident::new(module_name)) {
            return None;
        }
        // The parsed qualifier is only a lexical binding. Resolve it through
        // the import table before consulting declaration/export authority so
        // nested modules and aliases retain their exact source identity.
        let canonical_owner = self.canonical_module_import_owner(Ident::new(module_name));
        let key = self.canonical_fn_identity(Some(&canonical_owner), method);
        let module = self.defs.module_for_path(&canonical_owner)?;
        let member = Ident::new(method);
        let Some(declaration) = self.fn_in_module(module, member) else {
            let result =
                self.try_check_module_record_constructor(module, member, type_args, args, span)?;
            self.resolve_import_use(Ident::new(module_name));
            return Some(result);
        };
        let sig = self.fn_sigs.get(&declaration)?.clone();
        if self.module_binding_in_current_file(Ident::new(module_name)) {
            self.resolve_import_use(Ident::new(module_name));
        }
        // Export gate: only `pub` functions are reachable across the module
        // boundary, mirroring the dot-form path. A `package fn` accessible
        // within the same package falls through to the success branch.
        if !self.module_fn_exports.contains(&key) {
            if let Some(&vis) = self.fn_visibility.get(&key) {
                let decl_module_owned = self.fn_def_spans.get(&key).and_then(|(_, m)| m.clone());
                let decl_span_owned = self
                    .fn_def_spans
                    .get(&key)
                    .map_or_else(|| span.clone(), |(s, _)| s.clone());
                let acc_module_owned = self.current_module.clone();
                if !self.visibility_access_allowed(
                    decl_module_owned.as_deref(),
                    acc_module_owned.as_deref(),
                    vis,
                ) {
                    for arg in args {
                        let (expr, sp) = arg.expr();
                        self.synthesize(expr, sp);
                    }
                    let acc_module_str =
                        acc_module_owned.as_deref().unwrap_or("(root)").to_string();
                    let mut err = TypeError::visibility_violation(
                        vis,
                        span.clone(),
                        method,
                        decl_module_owned.as_deref().unwrap_or("(root)"),
                        &acc_module_str,
                        decl_span_owned,
                        acc_module_owned,
                    );
                    self.note_declaring_file(&mut err, declaration);
                    self.errors.push(err);
                    return Some(Ty::Error);
                }
                // access_allowed: `package fn` reachable from this package.
            } else {
                return None;
            }
        }
        self.require_unsafe(Some(declaration), &key, span);
        self.reject_wasm_native_only_module_function(module_name, method, span);
        if let Some(result) =
            self.check_documented_callable_call(declaration, span, type_args, args, span)
        {
            return Some(result);
        }
        self.record_call_edge(&key);
        self.record_module_qualified_stdlib_call_rewrite_if_any(module_name, method, span);
        self.record_module_qualified_user_call_rewrite_if_any(module_name, method, span);
        let applied_sig = self.apply_instantiated_call_signature_with_assoc(
            &sig,
            type_args,
            args,
            span,
            SignatureArgApplication::FunctionLike {
                param_names: &sig.param_names,
                arity_context: "this function".to_string(),
            },
            true,
            Some(GenericCallee::Function { declaration }),
        );
        self.record_generic_wire_codec_rewrite(
            &key,
            &applied_sig.params,
            &applied_sig.return_type,
            span,
        );

        // A module-qualified call has one canonical target shared by its
        // rewrite and its ordinary-call fact.  The signature key above may be
        // a lexical compatibility alias, so never mint a second identity from
        // it after the module resolver already selected the source owner.
        let rewrite_target = self
            .method_call_rewrites
            .get(&SpanKey::in_module(span, self.current_module_idx))
            .and_then(|rewrite| match rewrite {
                crate::MethodCallRewrite::RewriteModuleQualifiedToFunction { target, .. } => {
                    Some(target.clone())
                }
                _ => None,
            });
        self.record_direct_call_target(
            span,
            rewrite_target.unwrap_or_else(|| self.call_target_for_callable(declaration)),
        );
        Some(applied_sig.return_type)
    }

    /// Check a module-qualified call of a declaration that documents a compiler
    /// callable as that callable's own call.
    pub(super) fn check_documented_callable_call(
        &mut self,
        declaration: crate::DefId,
        callee_span: &Span,
        type_args: Option<&[Spanned<TypeExpr>]>,
        args: &[CallArg],
        span: &Span,
    ) -> Option<Ty> {
        let callable = self.defs.callable(declaration);
        if callable == declaration {
            return None;
        }
        let name = self.defs.name(callable);
        let result = self.check_call_named(
            name.as_str(),
            callee_span,
            Some(callable),
            type_args,
            args,
            span,
        );
        let key = SpanKey::in_module(span, self.current_module_idx);
        if let Some(target) = self.direct_call_targets.get(&key).cloned() {
            self.record_method_call_rewrite(
                span,
                MethodCallRewrite::RewriteModuleQualifiedToFunction {
                    target,
                    c_symbol: name.to_string(),
                },
            );
        }
        Some(result)
    }

    /// Credit a selected impl provider and refuse compiler-internal memory operations.
    pub(super) fn check_source_call_target(&mut self, span: &Span, target: &CallTarget) {
        use crate::stdlib_authority::Intrinsic;

        let retired_name = match target {
            CallTarget::Runtime(crate::RuntimeCallFamily::SupervisorStop) => {
                Some("supervisor_stop")
            }
            CallTarget::Builtin { endpoint } if endpoint.as_str() != "supervisor_stop" => {
                Some(endpoint.as_str())
            }
            _ => None,
        };
        if let Some((name, replacement)) = retired_name
            .and_then(|name| retired_builtin_call(name).map(|replacement| (name, replacement)))
        {
            self.report_error_with_suggestions(
                TypeErrorKind::InvalidOperation,
                span,
                format!("`{name}` was replaced by declared actor lifecycle and child operations"),
                vec![replacement.to_string()],
            );
            return;
        }
        if matches!(
            target,
            CallTarget::Runtime(
                crate::RuntimeCallFamily::ActorLink | crate::RuntimeCallFamily::ActorMonitor
            )
        ) && self.checking_declaration.is_some()
            && self.checking_declaration == self.entry_function()
        {
            self.report_error(TypeErrorKind::InvalidOperation, span,
                "E_ACTOR_CONTEXT_REQUIRED: actor observation requires an actor context; main cannot receive actor notifications".to_string());
            return;
        }
        if let CallTarget::User(declaration) | CallTarget::ImplMethod(declaration) = target {
            self.note_impl_import_use(*declaration);
        }
        let intrinsic = match target {
            CallTarget::Builtin { endpoint } => Intrinsic::from_key(endpoint),
            CallTarget::User(declaration) => self
                .intrinsic_declarations
                .get(self.defs.path(*declaration))
                .and_then(|key| Intrinsic::from_key(key)),
            _ => None,
        };
        if let Some(
            intrinsic @ (Intrinsic::MemAlloc
            | Intrinsic::MemRealloc
            | Intrinsic::MemDealloc
            | Intrinsic::MemPtrOffset
            | Intrinsic::MemPtrCopy),
        ) = intrinsic
        {
            if self.errors.iter().any(|error| {
                error.span == *span
                    && error.source_module == self.current_module
                    && matches!(error.kind, TypeErrorKind::IntrinsicOutsideFloor { .. })
            }) {
                return;
            }
            self.report_error(
                    TypeErrorKind::IntrinsicOutsideFloor {
                        intrinsic_key: intrinsic.key().to_string(),
                        module: self.current_module.clone().unwrap_or_else(|| "(root)".into()),
                    },
                    span,
                    "E_INTRINSIC_OUTSIDE_FLOOR: raw memory primitives are compiler-internal and cannot be called from source".into(),
                );
        }
    }

    /// Publish the canonical target of an admitted ordinary call.  This is the
    /// authority boundary for `HirExprKind::Call`; lowerings never recover it
    /// from a callee name or a linker symbol.
    pub(super) fn record_direct_call_target(&mut self, span: &Span, target: CallTarget) {
        self.check_source_call_target(span, &target);
        let key = SpanKey::in_module(span, self.current_module_idx);
        self.record_expression_owner(&key);
        self.direct_call_targets.insert(key, target);
    }

    /// Recover a compiler intrinsic only through the exact declaration mapping
    /// produced during canonical-floor registration.  The source spelling may
    /// be an imported module alias or a named-import alias, but both paths
    /// retain the declaring key; never infer an intrinsic from a callee leaf.
    pub(super) fn intrinsic_key_for_signature(&self, signature_key: &str) -> Option<&str> {
        self.intrinsic_declarations
            .get(signature_key)
            .or_else(|| {
                let (surface_module, source_leaf) = signature_key.rsplit_once('.')?;
                let source_module = self.module_import_bindings.get(&(
                    self.current_module.clone(),
                    self.current_module_idx,
                    surface_module.to_string(),
                ))?;
                self.intrinsic_declarations
                    .get(&format!("{source_module}.{source_leaf}"))
            })
            .or_else(|| {
                let source_key = self.import_fn_name_aliases.get(&(
                    self.current_module.clone(),
                    self.current_module_idx,
                    signature_key.to_string(),
                ))?;
                self.intrinsic_declarations.get(source_key)
            })
            .map(String::as_str)
    }

    pub(super) fn intrinsic_runtime_target_for_signature(
        &self,
        signature_key: &str,
    ) -> Option<crate::runtime_call::RuntimeCallFamily> {
        let intrinsic_key = self.intrinsic_key_for_signature(signature_key)?;

        // `abs`/`min`/`max` are a single source/catalog identity with a
        // closed overload chosen from the resolved operand type. Their
        // `GenericMathIntrinsic` rewrite carries that type-directed choice;
        // never freeze one of the overloads here.
        if matches!(
            intrinsic_key,
            "math.abs" | "math.min" | "math.max" | "math.replaces_min" | "math.replaces_max"
        ) {
            return None;
        }
        if let Some(family) =
            crate::runtime_call::RuntimeCallFamily::from_catalog_endpoint(intrinsic_key)
        {
            return Some(family);
        }
        let math_symbol = intrinsic_key.strip_prefix("math.")?;
        match crate::runtime_call::RuntimeCallFamily::from_c_symbol(math_symbol) {
            Some(family @ crate::runtime_call::RuntimeCallFamily::MathIntrinsic(_)) => Some(family),
            _ => None,
        }
    }

    /// Return the type-directed generic math operation carried by an exact
    /// intrinsic declaration. This preserves source/alias authority while HIR
    /// selects its closed i64/f64 runtime discriminator from checked types.
    pub(super) fn intrinsic_math_generic_op_for_signature(
        &self,
        signature_key: &str,
    ) -> Option<crate::MathGenericOp> {
        let intrinsic_key = self.intrinsic_key_for_signature(signature_key)?;
        match intrinsic_key {
            "math.abs" => Some(crate::MathGenericOp::Abs),
            "math.min" => Some(crate::MathGenericOp::Min),
            "math.max" => Some(crate::MathGenericOp::Max),
            "math.replaces_min" => Some(crate::MathGenericOp::ReplacesMin),
            "math.replaces_max" => Some(crate::MathGenericOp::ReplacesMax),
            _ => None,
        }
    }

    /// The enclosing actor's helper a bare callee names, and whether a local
    /// binding hides every item of that spelling instead. A helper spelled like
    /// a field is refused where it is declared, and its calls still name it.
    pub(super) fn innermost_callee(&self, ident: Ident) -> (Option<crate::DefId>, bool) {
        let helper = self.enclosing_actor_method(ident);
        let local = self
            .env
            .lookup_ref_with_depth(ident)
            .filter(|(depth, _)| *depth > 0);
        let hides_helper = local
            .is_some_and(|(_, binding)| !self.actor_field_binding_ids.contains_key(&binding.id));
        if helper.is_some() && !hides_helper {
            return (helper, false);
        }
        let hides_items =
            local.is_some() && (helper.is_some() || self.visible_fn_declaration(ident).is_some());
        (None, hides_items)
    }

    /// The helper a bare name denotes in the enclosing actor's bodies. A field
    /// default runs before the state exists, so no member is in scope there.
    pub(super) fn enclosing_actor_method(&self, ident: Ident) -> Option<crate::DefId> {
        let actor = self.current_actor_type.as_ref()?.head()?;
        let construction = actor.nominal()?.declaration();
        if self.effect_graph.current_body == Some(effects::EffectBody::Declaration(construction)) {
            return None;
        }
        let member = self.actor_member(
            actor,
            ident.name.as_str(),
            crate::DeclarationKind::ActorMethod,
        )?;
        (self.defs.ident(member) == ident && self.fn_def_spans.contains_key(self.defs.path(member)))
            .then_some(member)
    }

    /// A forked call or a `select` source runs apart from the actor's turn, so
    /// it cannot call the actor's own methods. Return
    /// true on refusal so the caller can avoid a second source diagnostic.
    pub(super) fn refuse_concurrent_actor_method(
        &mut self,
        call: &Span,
        reason: ActorMethodRefusal,
    ) -> bool {
        let key = SpanKey::in_module(call, self.current_module_idx);
        let Some(CallTarget::User(declaration)) = self.call_target(&key) else {
            return false;
        };
        let declaration = *declaration;
        let Some(owner) = self.actor_method_owner(declaration) else {
            return false;
        };
        self.report_actor_method_outside(declaration, owner, call, reason);
        true
    }

    pub(super) fn report_actor_method_outside(
        &mut self,
        method: crate::DefId,
        owner: crate::DefId,
        span: &Span,
        reason: ActorMethodRefusal,
    ) {
        let mut error = self.actor_method_refusal_error(method, owner, span, reason);
        error.source_module.clone_from(&self.current_module);
        self.errors.push(error);
    }

    pub(super) fn actor_method_refusal_error(
        &self,
        method: crate::DefId,
        owner: crate::DefId,
        span: &Span,
        reason: ActorMethodRefusal,
    ) -> TypeError {
        let leaf = self.defs.name(method);
        let actor = self.defs.path(owner);
        let message = format!(
            "E_ACTOR_METHOD_OUTSIDE: cannot call actor method `{actor}.{leaf}` here: {reason}"
        );
        let suggestion = match &reason {
            ActorMethodRefusal::OutsideActor => None,
            ActorMethodRefusal::MethodWrites | ActorMethodRefusal::MethodSuspends | ActorMethodRefusal::SnapshotUnavailable { .. } =>
                Some(format!("process each input on the actor's turn and call `{leaf}` directly")),
            ActorMethodRefusal::CallbackWrites =>
                Some(format!("call `{leaf}` directly on the actor's turn before updating the field")),
            ActorMethodRefusal::StateChanged | ActorMethodRefusal::CallSuspends | ActorMethodRefusal::CallbackSuspends | ActorMethodRefusal::DeferredIterator =>
                Some("finish the callback on the actor's turn before changing state, suspending or deferring work".to_owned()),
            _ => Some("pass the required field values into the callback, or send a message to the owning actor".to_owned()),
        };
        let mut error = TypeError::new(
            TypeErrorKind::ActorMethodOutsideActor { reason },
            span.clone(),
            message,
        );
        error.suggestions.extend(suggestion);
        error
    }

    fn current_actor_declaration(&self) -> Option<crate::DefId> {
        self.current_actor_type
            .as_ref()
            .and_then(Ty::head)
            .and_then(crate::TypeHead::nominal)
            .map(crate::NominalId::declaration)
    }

    /// The owning actor of a callable method, excluding runtime lifecycle hooks.
    pub(super) fn actor_method_owner(&self, declaration: crate::DefId) -> Option<crate::DefId> {
        if self.defs.kind(declaration) != crate::DeclarationKind::ActorMethod
            || !self.fn_def_spans.contains_key(self.defs.path(declaration))
        {
            return None;
        }
        self.defs.owner(declaration)
    }

    pub(super) fn source_call_target(&self, declaration: crate::DefId) -> CallTarget {
        if let Some(target) = self.builtin_call_target(declaration) {
            return target;
        }
        self.declared_call_target(declaration)
            .unwrap_or(CallTarget::User(declaration))
    }

    /// The target a record or extern declaration publishes by its identity
    /// alone; `None` for a declaration the signature ladder classifies.
    pub(super) fn declared_call_target(&self, declaration: crate::DefId) -> Option<CallTarget> {
        if self.defs.kind(declaration) == crate::DeclarationKind::Record {
            return Some(CallTarget::RecordConstructor(declaration));
        }
        let extern_decl = self.extern_table.declaration(declaration)?;
        if let Some(target) = self.bound_std_runtime_target(declaration) {
            return Some(target);
        }
        if extern_decl.symbol.is_empty() {
            return Some(CallTarget::Unsupported {
                reason: format!(
                    "generic extern declaration `{}` has no monomorphic endpoint",
                    self.defs.path(declaration)
                ),
            });
        }
        // Provenance is per DECLARATION: `trusted_compiled_stdlib` derives
        // from the declaring module of the declaration used at the call site,
        // never from whichever declaration minted the symbol's ABI contract.
        Some(CallTarget::Extern {
            declaration,
            endpoint: extern_decl.symbol.clone(),
            trusted_compiled_stdlib: extern_decl
                .declaring_module
                .as_deref()
                .is_some_and(|module| self.canonical_std_module_sources.contains(module)),
        })
    }

    fn user_call_target_for_declared_fn(&self, signature_key: &str) -> Option<CallTarget> {
        let (_, declaring_module) = self.fn_def_spans.get(signature_key)?;
        let declaration = declaring_module.as_ref().map_or_else(
            || signature_key.to_string(),
            |module| {
                let name = signature_key.rsplit('.').next().unwrap_or(signature_key);
                format!("{module}.{name}")
            },
        );
        self.lookup_declaration(&declaration)
            .map(|declaration| self.source_call_target(declaration))
    }

    fn bound_std_runtime_target(&self, declaration: crate::DefId) -> Option<CallTarget> {
        Some(match self.extern_table.runtime_family(declaration)? {
            Ok(family) => CallTarget::Runtime(family),
            Err(()) => CallTarget::Unsupported {
                reason: format!(
                    "invalid standard-library runtime signature for `{}`",
                    self.defs.path(declaration)
                ),
            },
        })
    }

    /// The registered endpoint of a compiler callable, by any declaration of
    /// it.
    fn builtin_call_target(&self, declaration: crate::DefId) -> Option<CallTarget> {
        let callable = self.defs.callable(declaration);
        if !self.defs.is_builtin_callable(callable) {
            return None;
        }
        self.builtin_call_targets
            .get(self.defs.name(callable).as_str())
            .cloned()
    }

    pub(super) fn call_target_for_signature(&self, signature_key: &str) -> CallTarget {
        self.classify_callable(signature_key, self.signature_declaration(signature_key))
    }

    pub(super) fn call_target_for_callable(&self, declaration: crate::DefId) -> CallTarget {
        self.classify_callable(self.callable_spelling(declaration), Some(declaration))
    }

    fn signature_call_target(
        &self,
        signature_key: &str,
        declaration: Option<crate::DefId>,
    ) -> Option<CallTarget> {
        // Extern declarations are source declarations too and may therefore
        // also have an fn_def_spans entry. Classify them first: their exact
        // declaration identity is semantic authority, while the validated ABI
        // symbol is the executable endpoint. Treating them as ordinary User
        // calls loses that endpoint and leaves MIR without a symbol mapping.
        // The identity table is the one name-resolution authority: a
        // declaration is reachable under several spellings (a peer file that
        // is also importable in its own right publishes both `pkg.f` and
        // `pkg.file.f`), and the extern table is keyed by the identity, not by
        // a spelling. Resolve the key first, then read the extern row.
        if let Some(target) =
            declaration.and_then(|declaration| self.declared_call_target(declaration))
        {
            return Some(target);
        }
        if let Some(family) = self.intrinsic_runtime_target_for_signature(signature_key) {
            return Some(CallTarget::Runtime(family));
        }
        // Associated runtime methods use the same checked declaration and
        // provenance contract as receiver methods. No synthetic callee spelling
        // is needed merely because a method has no receiver.
        if let Some(sig) = declaration.and_then(|id| self.fn_sigs.get(&id)) {
            if let Some(method) = sig.impl_method.as_ref() {
                if sig.associated {
                    if let Some(target) = self.bound_std_runtime_target(method.declaration) {
                        return Some(target);
                    }
                }
                return Some(CallTarget::ImplMethod(method.declaration));
            }
        }
        None
    }

    pub(super) fn classify_callable(
        &self,
        signature_key: &str,
        declaration: Option<crate::DefId>,
    ) -> CallTarget {
        if let Some(target) = declaration.and_then(|id| self.builtin_call_target(id)) {
            return target;
        }
        if let Some(target) = self.signature_call_target(signature_key, declaration) {
            return target;
        }
        if let Some(declaration) = self.impl_method_declaration_ids.get(signature_key) {
            return CallTarget::ImplMethod(*declaration);
        }
        if let Some(target) = self.user_call_target_for_declared_fn(signature_key) {
            return target;
        }
        // A whole-module import may expose a source declaration through an
        // arbitrary local binding (`import left::render as left_render`).  The
        // signature registry deliberately keeps that surface key
        // (`left_render.identity`) for checking, but it is not a declaration
        // identity.  Re-anchor it through the exact importer binding before
        // publishing a call target.  In particular, never recover ownership
        // by stripping the module leaf: two nested modules can share both the
        // leaf and every exported function name.
        if let Some((surface_module, source_leaf)) = signature_key.rsplit_once('.') {
            if let Some(source_module) = self.module_import_bindings.get(&(
                self.current_module.clone(),
                self.current_module_idx,
                surface_module.to_string(),
            )) {
                let declaration = format!("{source_module}.{source_leaf}");
                // Reaching this branch means the checker has already admitted
                // the signature under `signature_key`; the binding supplies
                // the missing declaration owner even when the signature was
                // populated by an earlier graph-registration pass that did
                // not retain a second `fn_def_spans` compatibility entry.
                if let Some(declaration) = self.lookup_declaration(&declaration) {
                    return self.source_call_target(declaration);
                }
                return CallTarget::Unsupported {
                    reason: format!(
                        "checker identity table has no imported declaration `{declaration}`"
                    ),
                };
            }
        }
        // A bare spelling that reaches this rung re-anchors
        // through the CANONICAL owner (current module, or the root unit's
        // minted identity) — `fn_def_spans` is canonically keyed, so the
        // bare-for-root probe would silently miss. The publication render is
        // the declared-fn helper's (root declarations publish bare leaves).
        if let Some(target) = scoped_module_item_name(self.canonical_fn_owner(), signature_key)
            .and_then(|source_key| self.user_call_target_for_declared_fn(&source_key))
        {
            return target;
        }
        if let Some(source_key) = self.import_fn_name_aliases.get(&(
            self.current_module.clone(),
            self.current_module_idx,
            signature_key.to_string(),
        )) {
            return self.lookup_declaration(source_key).map_or_else(
                || CallTarget::Unsupported {
                    reason: format!(
                        "checker identity table has no imported declaration `{source_key}`"
                    ),
                },
                |declaration| self.source_call_target(declaration),
            );
        }
        if let Some(family) = crate::runtime_call::RuntimeCallFamily::from_c_symbol(signature_key) {
            return CallTarget::Runtime(family);
        }
        CallTarget::Unsupported {
            reason: format!(
                "checker admitted `{signature_key}` without a source declaration or runtime family"
            ),
        }
    }

    pub(super) fn check_call(
        &mut self,
        func: &Spanned<Expr>,
        type_args: Option<&[Spanned<TypeExpr>]>,
        args: &[CallArg],
        span: &Span,
    ) -> Ty {
        self.check_call_callee(CallCallee::Expr(func), type_args, args, span)
    }

    pub(in crate::check) fn check_call_named(
        &mut self,
        func_name: &str,
        func_span: &Span,
        declaration: Option<crate::DefId>,
        type_args: Option<&[Spanned<TypeExpr>]>,
        args: &[CallArg],
        span: &Span,
    ) -> Ty {
        self.check_call_callee(
            CallCallee::Named {
                name: func_name,
                span: func_span,
                declaration,
            },
            type_args,
            args,
            span,
        )
    }

    fn resolve_callee_trait_qualifier(
        &mut self,
        expr: Option<&Spanned<Expr>>,
    ) -> Option<(crate::DefId, String, String)> {
        let expr = expr?;
        let (path, method) = match &expr.0 {
            Expr::FieldAccess { object, field } => {
                let mut segments = Vec::new();
                let mut cursor = object.as_ref();
                loop {
                    match &cursor.0 {
                        Expr::Ident(ident) => {
                            segments.push((*ident, cursor.1.clone()));
                            break;
                        }
                        Expr::FieldAccess { object, field } => {
                            segments.push((field.0, field.1.clone()));
                            cursor = object.as_ref();
                        }
                        _ => return None,
                    }
                }
                segments.reverse();
                (hew_parser::ast::Path { segments }, field.0.name.to_string())
            }
            Expr::Ident(ident) => {
                let (trait_name, method_name) = ident.name.as_str().split_once("::")?;
                (
                    hew_parser::ast::Path::single(Ident::new(trait_name), expr.1.clone()),
                    method_name.to_string(),
                )
            }
            _ => return None,
        };
        let trait_id = self
            .resolve_trait_path(&path)
            .filter(|trait_id| self.trait_info(*trait_id).is_some())?;
        Some((trait_id, path.to_string(), method))
    }

    #[expect(
        clippy::too_many_lines,
        reason = "call checking covers many builtin and method signatures"
    )]
    fn check_call_callee(
        &mut self,
        callee: CallCallee<'_>,
        type_args: Option<&[Spanned<TypeExpr>]>,
        args: &[CallArg],
        span: &Span,
    ) -> Ty {
        // The prelude owns the public signatures and typed results. Only its
        // adapter may request the current invocation from the actor boundary.
        if matches!(callee.expr().map(|f| &f.0), Some(Expr::Ident(name)) if name.name.as_str() == "__mailbox_limits")
            && self.checking_canonical_stdlib_source("std.builtins")
        {
            if !self.check_arity(args, 3, "__mailbox_limits", span) {
                self.synthesize_call_arguments(args);
                return Ty::Error;
            }
            for arg in args {
                let (value, position) = arg.expr();
                self.check_against(value, position, &Ty::I64);
            }
            self.actor_delivery_calls.insert(
                SpanKey::in_module(span, self.current_module_idx),
                crate::actor_delivery::ActorDeliveryCall::MailboxLimits,
            );
            self.record_submission_suspension(span, false);
            return Ty::I64;
        }
        if let Some(view) = callee
            .expr()
            .and_then(|func| self.actor_delivery_view_builtin(&func.0))
        {
            return self.check_actor_delivery_view(view, args, span);
        }
        if let Some(Expr::ContextVariant(context)) = callee.expr().map(|func| &func.0) {
            for arg in args {
                let (expr, arg_span) = arg.expr();
                self.synthesize(expr, arg_span);
            }
            self.report_error_with_suggestions(
                TypeErrorKind::ContextVariantNoType,
                span,
                format!(
                    "E_CONTEXT_VARIANT_NO_TYPE: contextual variant `.{}` requires an expected enum or machine type",
                    context.name
                ),
                self.context_variant_edge_hint(),
            );
            return Ty::Error;
        }
        // A bare callee names its innermost binding: a local, the enclosing
        // actor's helper, a module declaration or import, then the prelude.
        let callee_ident = match callee.expr().map(|func| &func.0) {
            Some(Expr::Ident(ident)) => Some(*ident),
            _ => None,
        };
        let (actor_helper, lexical_shadow_of_item) =
            callee_ident.map_or((None, false), |ident| self.innermost_callee(ident));
        let shadows_module_items = actor_helper.is_some() || lexical_shadow_of_item;
        let func_name = match callee {
            CallCallee::Named { name, .. } => name.to_string(),
            CallCallee::Expr(func) => match &func.0 {
                Expr::Ident(name) => name.to_string(),
                Expr::FieldAccess { object, field } => {
                    if let Expr::Ident(obj_name) = &object.0 {
                        // When the object identifier names a live value binding,
                        // the callee is a field access on a value — not a
                        // module-qualified or type-namespaced name. Synthesize the
                        // field type and delegate to the indirect-call path so that
                        // `(rec.f)(args)` where `f: fn(A)->B` reaches
                        // `check_call_with_type` instead of failing with
                        // "undefined function `rec::f`".
                        //
                        // The `env.lookup_ref` guard keeps type and module
                        // identifiers on the existing name-building path
                        // (`(Vec.new)(args)` → `"Vec::new"`) because type/module
                        // names are not registered as value bindings.
                        if self.env.lookup_ref(*obj_name).is_some() {
                            let receiver_ty = self
                                .env
                                .lookup_ref(*obj_name)
                                .map(|binding| self.subst.resolve(&binding.ty));
                            let has_method = receiver_ty
                                .as_ref()
                                .and_then(|ty| match ty {
                                    Ty::Named { head, args } => self.lookup_named_method_sig(
                                        *head,
                                        args,
                                        field.0.name.as_str(),
                                    ),
                                    _ => None,
                                })
                                .is_some();
                            if type_args.is_some() && has_method {
                                return self.check_method_call_with_type_args(
                                    object,
                                    field.0.name.as_str(),
                                    Some(&field.1),
                                    type_args,
                                    args,
                                    span,
                                );
                            }
                            let field_ty = self.synthesize(&func.0, &func.1);
                            let resolved = self.subst.resolve(&field_ty);
                            return self
                                .check_call_with_type(&resolved, func, type_args, args, span);
                        }
                        format!("{obj_name}::{}", field.0)
                    } else {
                        if type_args.is_some() {
                            return self.check_method_call_with_type_args(
                                object,
                                field.0.name.as_str(),
                                Some(&field.1),
                                type_args,
                                args,
                                span,
                            );
                        }
                        let func_ty = self.synthesize(&func.0, &func.1);
                        return self.check_call_with_type(&func_ty, func, type_args, args, span);
                    }
                }
                _ => {
                    let func_ty = self.synthesize(&func.0, &func.1);
                    return self.check_call_with_type(&func_ty, func, type_args, args, span);
                }
            },
        };

        let names_module_item = callee_ident.is_some() && !shadows_module_items;
        if names_module_item && self.report_bare_function_import_ambiguity(&func_name, span) {
            return Ty::Error;
        }

        let hygienic_declaration = callee_ident
            .filter(|ident| {
                !shadows_module_items && ident.ctx != hew_parser::ast::SyntaxContext::ROOT
            })
            .and_then(|ident| self.named_item_declaration(ident))
            .map(|id| self.defs.callable(id))
            .filter(|id| self.fn_sigs.contains_key(id));
        let resolved_declaration = match callee {
            CallCallee::Named { declaration, .. } => declaration,
            CallCallee::Expr(_) => actor_helper.or(hygienic_declaration),
        };
        let visible_declaration = if shadows_module_items {
            None
        } else {
            let ident = callee_ident.unwrap_or_else(|| Ident::new(func_name.as_str()));
            self.visible_fn_declaration(ident)
        };
        let callee_declaration = resolved_declaration
            .or(visible_declaration)
            .or_else(|| self.scoped_fn_declaration(&func_name, shadows_module_items));
        self.require_unsafe(callee_declaration, &func_name, span);
        if let Some(callable) = callee_declaration {
            self.report_wasm_callable_limit(callable, span);
        }
        if names_module_item {
            if let Some(source_identity) = self
                .import_fn_name_aliases
                .get(&(
                    self.current_module.clone(),
                    self.current_module_idx,
                    func_name.clone(),
                ))
                .cloned()
            {
                self.reject_wasm_native_only_function_identity(&source_identity, span);
            }
        }

        // Check if name is a user-defined enum variant constructor first.
        // Separate lookup (immutable borrow) from processing (mutable borrow)
        // to avoid cloning the entire type_defs map.
        //
        // Handle both unqualified (`Circle(5)`) and qualified (`Shape::Circle(5)`) forms.
        let Ok(canonical_lifecycle) =
            self.canonicalize_source_lifecycle_value_path(&func_name, span)
        else {
            return Ty::Error;
        };
        let constructor_name = canonical_lifecycle.as_deref().unwrap_or(&func_name);
        let names_function = actor_helper.is_some()
            || resolved_declaration.is_some_and(|id| self.defs.is_builtin_callable(id));
        let constructor_match = (!names_function)
            .then(|| self.lookup_variant_constructor(constructor_name))
            .flatten();
        if let Some(VariantConstructor {
            owner,
            expected_params,
            type_params,
            bare_qualifier,
        }) = constructor_match
        {
            let member = constructor_name
                .rsplit("::")
                .next()
                .unwrap_or(constructor_name);
            if self.type_defs.get(&owner).is_some_and(|definition| {
                matches!(definition.variants.get(member), Some(VariantDef::Unit))
            }) {
                self.report_error(
                    TypeErrorKind::PathKindMismatch,
                    span,
                    format!(
                        "unit variant `{constructor_name}` is a value; remove the call parentheses"
                    ),
                );
                return Ty::Error;
            }
            if let Some(owner) = bare_qualifier {
                self.report_bare_variant_expr(&func_name, &format!("{owner}.{func_name}"), span);
            }
            // A selectively-imported enum/struct type used only as a variant
            // constructor (`Status::Ok(m)`) never reached the unused-import
            // credit below `check_struct_init` covers for record literals —
            // this call-form constructor is its own resolution path. Credit
            // the lexical binding the same way, via the resolved owner.
            if let Some(func) = callee.expr() {
                self.note_import_use_of_expr_head(&func.0);
            }
            let type_param_count = type_params.len();
            if type_param_count == 0 {
                if let Some(type_args_provided) = type_args {
                    if !type_args_provided.is_empty() {
                        self.report_error(
                            TypeErrorKind::ArityMismatch,
                            span,
                            crate::error::type_argument_count_message(
                                "this constructor",
                                0,
                                type_args_provided.len(),
                            ),
                        );
                    }
                }
            }
            let mut inferred_args = Vec::new();
            if type_param_count > 0 {
                if let Some(type_args_provided) = type_args {
                    if type_args_provided.len() != type_param_count {
                        self.report_error(
                            TypeErrorKind::ArityMismatch,
                            span,
                            crate::error::type_argument_count_message(
                                "this constructor",
                                type_param_count,
                                type_args_provided.len(),
                            ),
                        );
                    }
                    inferred_args = type_args_provided
                        .iter()
                        .take(type_param_count)
                        .map(|type_arg| self.resolve_type_expr(type_arg))
                        .collect();
                }
                while inferred_args.len() < type_param_count {
                    inferred_args.push(Ty::Var(TypeVar::fresh()));
                }
            }
            self.check_arity(args, expected_params.len(), "this function", span);
            {
                let subst_map: HashMap<crate::ParamHead, Ty> = type_params
                    .iter()
                    .zip(inferred_args.iter())
                    .map(|(p, a)| (*p, a.clone()))
                    .collect();
                for (i, arg) in args.iter().enumerate() {
                    if let Some(param_ty) = expected_params.get(i) {
                        let (expr, span) = arg.expr();
                        let expected_ty = if subst_map.is_empty() {
                            param_ty.clone()
                        } else {
                            param_ty.substitute_type_params_parallel(&subst_map)
                        };
                        if owner == crate::KnownDecl::Visibility.nominal() {
                            self.effect_graph
                                .filter_arguments
                                .insert(SpanKey::in_module(span, self.current_module_idx));
                        }
                        self.check_against(expr, span, &expected_ty);
                        self.record_value_transfer(expr, span);
                    }
                }
            }
            let resolved_args: Vec<Ty> = inferred_args
                .iter()
                .map(|ty| self.subst.resolve(ty))
                .collect();
            self.enforce_nominal_instantiation_bounds(owner, &resolved_args, span);
            let result_ty = self.variant_nominal_ty(owner, resolved_args);
            self.record_construct_call(span);
            return result_ty;
        }

        // Observing an actor needs a mailbox to deliver to; the entry
        // function has none. A source binding of the name is the callee before
        // any builtin of that spelling.
        let source_owned = shadows_module_items || self.declares_function(&func_name);
        let observes_an_actor = !source_owned
            && matches!(
                self.call_target_for_signature(&func_name),
                CallTarget::Runtime(
                    crate::runtime_call::RuntimeCallFamily::ActorLink
                        | crate::runtime_call::RuntimeCallFamily::ActorMonitor
                )
            );
        if observes_an_actor
            && self.checking_declaration.is_some()
            && self.checking_declaration == self.entry_function()
        {
            self.report_error(
                TypeErrorKind::InvalidOperation,
                span,
                format!("E_ACTOR_CONTEXT_REQUIRED: `{func_name}` requires an actor context; main cannot receive actor notifications"),
            );
            // The arguments are still ordinary uses of their bindings.
            for arg in args {
                let (expr, arg_span) = arg.expr();
                self.synthesize(expr, arg_span);
            }
            return Ty::Error;
        }

        // Handle polymorphic constructors with fresh linked type vars
        match func_name.as_str() {
            _ if shadows_module_items => {}
            // Turbofish constructor `Vec::<T>::new()` or `Vec::new::<T>()`.
            // Guard: only intercept when type_args are supplied; the no-turbofish
            // path falls through to the `fn_sigs` lookup which returns Vec<TypeVar>
            // and lets the call site unify the element type normally.
            name if type_args.is_some()
                && crate::runtime_call::RuntimeCallFamily::from_checker_signature(name)
                    == Some(crate::runtime_call::RuntimeCallFamily::VecNew) =>
            {
                self.check_arity(args, 0, "`Vec.new`", span);
                let targs = type_args.expect("guarded by `is_some()` above");
                let Some(mut lowered) = self.lower_turbofish_elem("Vec", 1, targs, span) else {
                    return Ty::Error;
                };
                let elem_ty = lowered.remove(0);
                let resolved_elem = self.subst.resolve(&elem_ty);
                // Inherit the layout+Copy guard from check_call_against_expected_constructor.
                if crate::vec_authority::classify_element(&resolved_elem, self.type_def_view())
                    == Some(crate::vec_authority::VecElementToken::Layout)
                    && matches!(resolved_elem, Ty::Named { .. })
                {
                    // Same single authority as the expected-type constructor
                    // path above: the element's value class.
                    if let Some((kind, reason)) = self.element_admission_refusal(&resolved_elem) {
                        self.report_error(
                            kind,
                            span,
                            format!(
                                "`{}` cannot be a `Vec` element: {reason}",
                                resolved_elem.user_facing()
                            ),
                        );
                        return Ty::Error;
                    }
                }
                let result_ty = Ty::Named {
                    head: crate::TypeHead::Builtin(crate::BuiltinType::Vec),
                    args: vec![resolved_elem],
                };
                self.record_type(span, &result_ty);
                self.record_direct_call_target(
                    span,
                    CallTarget::Runtime(crate::runtime_call::RuntimeCallFamily::VecNew),
                );
                return result_ty;
            }
            name if type_args.is_some()
                && crate::runtime_call::RuntimeCallFamily::from_checker_signature(name)
                    == Some(crate::runtime_call::RuntimeCallFamily::HashMapNew) =>
            {
                self.check_arity(args, 0, "`HashMap.new`", span);
                let targs = type_args.expect("guarded by `is_some()` above");
                let Some(result_ty) = self.lower_turbofish_collection_constructor(
                    "HashMap",
                    crate::BuiltinType::HashMap,
                    2,
                    targs,
                    span,
                ) else {
                    return Ty::Error;
                };
                return result_ty;
            }
            name if type_args.is_some()
                && crate::runtime_call::RuntimeCallFamily::from_checker_signature(name)
                    == Some(crate::runtime_call::RuntimeCallFamily::HashSetNew) =>
            {
                self.check_arity(args, 0, "`HashSet.new`", span);
                let targs = type_args.expect("guarded by `is_some()` above");
                let Some(result_ty) = self.lower_turbofish_collection_constructor(
                    "HashSet",
                    crate::BuiltinType::HashSet,
                    1,
                    targs,
                    span,
                ) else {
                    return Ty::Error;
                };
                return result_ty;
            }
            // The bare source spelling: refused on the same footing as a user
            // enum. Dotted heads check their builtin constructor directly.
            "Some" | "None" | "Ok" | "Err" => {
                let owner = if matches!(func_name.as_str(), "Some" | "None") {
                    "Option"
                } else {
                    "Result"
                };
                self.report_bare_variant_expr(&func_name, &format!("{owner}.{func_name}"), span);
                let result = self
                    .check_builtin_variant_call(&func_name, args, span)
                    .expect("builtin variant constructor names are matched above");
                self.record_construct_call(span);
                return result;
            }
            // Lifecycle requests and waits are distinct checked operations.
            // A source declaration with the same name owns its call site.
            "stop" | "terminate" | "stopped" | "restarted" if !source_owned => {
                if !self.check_arity(args, 1, &format!("`{func_name}`"), span) {
                    return Ty::Error;
                }
                let (expr, sp) = args[0].expr();
                let actor_ty = self.synthesize(expr, sp);
                let resolved = self.subst.resolve(&actor_ty).materialize_literal_defaults();
                if func_name == "stopped"
                    && matches!(expr, Expr::Ident(name) if name.name.as_str() == "self")
                {
                    self.report_error(
                        TypeErrorKind::ActorWaitsOnSelf,
                        span,
                        "E_ACTOR_WAITS_ON_SELF: an actor cannot wait for its own release"
                            .to_string(),
                    );
                    return Ty::Error;
                }
                let operation =
                    crate::actor_delivery::ActorDeliveryCall::lifecycle_builtin(&func_name)
                        .expect("lifecycle spelling matched above");
                let operand = ActorOperand::lifecycle(&operation)
                    .expect("a lifecycle builtin has an actor operand");
                if !self.require_actor_operand(&resolved, operand, span) {
                    return Ty::Error;
                }
                self.record_submission_suspension(span, operation.lifecycle_suspends());
                self.actor_delivery_calls
                    .insert(SpanKey::in_module(span, self.current_module_idx), operation);
                // `stopped` answers how the actor ended; the requests and the
                // restart wait answer nothing. A program without
                // `std.link_monitor`, which every compiled program loads,
                // has no `DownReason` to answer with.
                let end = crate::TypeHead::Builtin(crate::BuiltinType::DownReason);
                return if func_name == "stopped" && self.head_type_def(end).is_some() {
                    Ty::named_head(end, Vec::new())
                } else {
                    Ty::Unit
                };
            }
            "bytes::from" => {
                self.check_arity(args, 1, "`bytes.from`", span);
                if let Some(arg) = args.first() {
                    let (expr, sp) = arg.expr();
                    self.synthesize(expr, sp);
                }
                return Ty::Bytes;
            }
            name if crate::has_builtin_associated_item_identity(
                name,
                crate::BuiltinType::Vec,
                "from",
            ) =>
            {
                self.check_arity(args, 1, "`Vec.from`", span);
                let elem = Ty::Var(TypeVar::fresh());
                if let Some(arg) = args.first() {
                    let (expr, sp) = arg.expr();
                    let arr_ty = self.synthesize(expr, sp);
                    match self.subst.resolve(&arr_ty) {
                        // The parser's `[a, b]` surface is represented as a
                        // temporary Array during some checker paths and as
                        // the already-desugared `Vec<T>` in others. Both
                        // forms feed the same HIR identity lowering below.
                        Ty::Array(inner, _) => self.expect_type(&elem, &inner, span),
                        Ty::Named {
                            head: crate::TypeHead::Builtin(crate::BuiltinType::Vec),
                            args,
                            ..
                        } if args.len() == 1 => self.expect_type(&elem, &args[0], span),
                        other => {
                            self.report_error(
                                TypeErrorKind::InvalidOperation,
                                span,
                                format!(
                                    "`Vec.from` accepts an array or Vec source; `{}` is not supported",
                                    other.user_facing()
                                ),
                            );
                            return Ty::Error;
                        }
                    }
                }
                self.record_method_call_rewrite(span, MethodCallRewrite::VecFrom);
                return self.make_vec_type(elem, span);
            }
            "supervisor_child" if !source_owned => {
                let target = self.call_target_for_signature(&func_name);
                self.check_source_call_target(span, &target);
                for argument in args {
                    let (expr, span) = argument.expr();
                    self.synthesize(expr, span);
                }
                return Ty::Error;
            }
            _ => {}
        }

        // UFCS-style trait-qualified call against a primitive or builtin
        // generic receiver: `Display::fmt(x)` where `x: int`.  The trait
        // method sig in `fn_sigs` has the receiver param stripped (because
        // it was registered through `register_fn_sig_with_name` with a
        // `Trait::method` key), so the existing path at the `fn_sigs`
        // lookup below would mis-arity the call (0 expected vs 1 supplied).
        // Intercept here and route through the side table populated for
        // primitive / builtin-generic receivers; this preserves the
        // receiver param on the resolved sig so arity matches and the
        // first arg is type-checked against the canonical receiver.
        let resolved_trait = self.resolve_callee_trait_qualifier(callee.expr());
        if let Some((trait_id, _, method_name)) = resolved_trait.as_ref() {
            if let Some(ret_ty) =
                self.try_dispatch_ufcs_primitive_trait_method(*trait_id, method_name, args, span)
            {
                return ret_ty;
            }
        }

        let declaration = resolved_declaration.or(visible_declaration);
        let resolved_fn_name = declaration.map_or_else(
            || func_name.clone(),
            |id| self.callable_spelling(id).to_string(),
        );
        let actor_method = declaration.and_then(|id| Some((id, self.actor_method_owner(id)?)));
        if let Some((method, owner)) = actor_method {
            if self.current_actor_declaration() != Some(owner) {
                self.report_actor_method_outside(
                    method,
                    owner,
                    span,
                    ActorMethodRefusal::OutsideActor,
                );
            } else if self.checking_actor_init {
                // A method reads the whole state, so `init` may call one only
                // once every deferred field holds a value.
                self.require_deferred_fields_initialized_for_call(&resolved_fn_name, span);
            }
        }
        // A refused call keeps its signature's result type, so its uses report
        // nothing of their own.
        if let Some((declaration, sig)) =
            declaration.and_then(|id| Some((id, self.fn_sigs.get(&id)?.clone())))
        {
            // Visibility enforcement: check that the caller's module is allowed
            // to reference this function.  We only check when the resolved key
            // is module-qualified (contains '.') because bare calls have no
            // cross-module boundary.  Root programs (current_module == None)
            // are subject to the same check: a root caller referencing
            // `module.private_fn()` is a cross-module access and must be
            // rejected.  access_allowed handles the None caller correctly.
            if resolved_fn_name.contains('.') && !resolved_fn_name.contains("::") {
                if let Some(&vis) = self.fn_visibility.get(&resolved_fn_name) {
                    let decl_module = self
                        .fn_def_spans
                        .get(&resolved_fn_name)
                        .and_then(|(_, m)| m.as_deref());
                    let acc_module = self.current_module.as_deref();
                    if !self.visibility_access_allowed(decl_module, acc_module, vis) {
                        // Extract just the function name (last segment after '.').
                        let symbol = crate::short_name(&resolved_fn_name);
                        let decl_span = self
                            .fn_def_spans
                            .get(&resolved_fn_name)
                            .map_or_else(|| span.clone(), |(s, _)| s.clone());
                        let err = TypeError::visibility_violation(
                            vis,
                            span.clone(),
                            symbol,
                            decl_module.unwrap_or("(root)"),
                            acc_module.unwrap_or("(root)"),
                            decl_span,
                            self.current_module.clone(),
                        );
                        self.errors.push(err);
                        return Ty::Error;
                    }
                }
            }

            self.record_call_edge(&resolved_fn_name);
            // Mark the originating module as used for unqualified imports
            if let Some(ident) = callee_ident.filter(|_| names_module_item) {
                if self.unqualified_to_module.contains_key(&(
                    self.current_module.clone(),
                    self.current_module_idx,
                    func_name.clone(),
                )) {
                    self.resolve_import_use(ident);
                }
            }
            // `assert` takes one optional parameter, the failure message.
            let target = hygienic_declaration.map_or_else(
                || self.classify_callable(&resolved_fn_name, Some(declaration)),
                |id| {
                    // A rendered name can be shared by distinct expansions.
                    self.signature_call_target(self.callable_spelling(id), Some(id))
                        .unwrap_or_else(|| self.source_call_target(id))
                },
            );
            if matches!(
                target,
                CallTarget::Runtime(crate::runtime_call::RuntimeCallFamily::ProcessShutdown { .. })
            ) {
                return self.check_shutdown_request(&sig, type_args, args, span);
            }
            let assertion = target
                == CallTarget::Builtin {
                    endpoint: crate::stdlib_catalog_identity::ASSERT.to_string(),
                };
            let link_partition = args.len() == 2 && Self::is_link_target(&target);
            let sig = if assertion && args.len() == 2 {
                crate::check::assertion::with_message(sig)
            } else if link_partition {
                Self::link_with_partition(sig)
            } else {
                sig
            };
            let applied_sig = self.apply_instantiated_call_signature_with_assoc(
                &sig,
                type_args,
                args,
                span,
                SignatureArgApplication::FunctionLike {
                    param_names: &sig.param_names,
                    arity_context: "this function".to_string(),
                },
                // Record the resolved type arguments at every generic call
                // site — whether the args were inferred (from an argument or
                // the expected return type), or supplied via explicit turbofish
                // (`id<i64>(5)`). `record_concrete_call_type_args` snapshots the
                // args (deferring any still-`Ty::Var` to the output-boundary
                // re-resolve + fail-closed prune), so recording is always safe.
                // HIR and MIR consume this side-table to emit and dispatch the
                // monomorphized symbol; skipping these sites starved that
                // pipeline and tripped the NYI function-call lowering arm.
                true,
                Some(GenericCallee::Function { declaration }),
            );
            // The method reads its inputs after its arguments are evaluated.
            // A consuming argument can itself have moved a state field out.
            if let Some((method, _)) = actor_method {
                if self.lambda_capture_depth.is_some() {
                    self.check_callback_method_call(method, span);
                } else {
                    self.check_direct_actor_state_inputs(method, span);
                }
            }
            if assertion {
                self.record_unrendered_assertion_operands(args);
            }
            if link_partition {
                self.check_link_partition_argument(&args[1]);
            }
            if matches!(
                &target,
                CallTarget::Builtin { endpoint }
                    if crate::stdlib_authority::OverloadGroup::from_key(endpoint)
                        == Some(crate::stdlib_authority::OverloadGroup::ToString)
            ) {
                if let Some(value) = args.first().map(CallArg::expr) {
                    if let Some(ty) = self.callee_value_type(value) {
                        self.record_rendering_effect(&value.1, &ty);
                    }
                }
            }

            // A codec imported by name (`import std.encoding.json.{encode}`)
            // is the same compiler operation as `json.encode(..)`.
            self.record_generic_wire_codec_rewrite(
                &resolved_fn_name,
                &applied_sig.params,
                &applied_sig.return_type,
                span,
            );

            if let CallTarget::Runtime(crate::RuntimeCallFamily::Service(
                op @ (crate::runtime_call::ServiceOp::Lookup
                | crate::runtime_call::ServiceOp::Publish),
            )) = target
            {
                if let Some(actor) = self
                    .call_type_args
                    .get(&SpanKey::in_module(span, self.current_module_idx))
                    .and_then(|args| args.first())
                    .cloned()
                {
                    self.require_service_interface(&actor, op, span);
                }
            }
            let target = self.check_actor_call_operand(target, args);
            if matches!(
                target,
                CallTarget::Runtime(crate::RuntimeCallFamily::Service(
                    crate::runtime_call::ServiceOp::Lookup
                ))
            ) {
                if type_args.is_none() {
                    self.report_error(
                        TypeErrorKind::InvalidOperation,
                        span,
                        "Node.lookup requires an actor type. Use Node.lookup<A>(name)".to_string(),
                    );
                }
                self.check_lookup_type(&applied_sig.return_type, span);
            }
            if matches!(
                &target,
                CallTarget::Runtime(crate::runtime_call::RuntimeCallFamily::RcNew)
            ) {
                if let (Some(payload_ty), Some(arg)) = (applied_sig.params.first(), args.first()) {
                    let (_, arg_span) = arg.expr();
                    let resolved_payload = self
                        .subst
                        .resolve(payload_ty)
                        .materialize_literal_defaults();
                    self.validate_rc_payload_type(&resolved_payload, arg_span);
                    let payload_ty = payload_ty.clone();
                    self.record_typed_rewrite(span, &[payload_ty], |types| {
                        let [payload_ty] = types.try_into().expect("one payload type");
                        MethodCallRewrite::RcIntrinsic {
                            op: RcIntrinsicOp::New,
                            payload_ty,
                        }
                    });
                }
            }

            // A dotted static call with method-level type arguments (for
            // example `Node.lookup<Worker>(name)`) parses as an ordinary call
            // whose callee is a `FieldAccess`, rather than as `MethodCall`.
            // Publish the same exact checker-selected executable target that
            // the method-call path carries so HIR never has to reconstruct it
            // from the dotted spelling.
            //
            // A bare sibling call inside an actor body (`helper()`) resolves to
            // the same `{actor}::{name}` declaration the dotted spelling does,
            // and carries the same rewrite for the same reason: the callee's
            // source spelling is not its registry key, so HIR must be told the
            // key rather than retry the leaf. Publishing it here is what makes
            // both spellings one shape downstream.
            if callee.expr().is_some_and(|func| {
                matches!(
                    &func.0,
                    Expr::FieldAccess { object, .. }
                        if matches!(object.0, Expr::Ident(_))
                )
            }) || self.actor_method_owner(declaration).is_some()
            {
                self.record_method_call_rewrite(
                    span,
                    MethodCallRewrite::RewriteModuleQualifiedToFunction {
                        target: target.clone(),
                        c_symbol: resolved_fn_name.clone(),
                    },
                );
            }
            if let CallTarget::User(declaration) = &target {
                if let Some(op) =
                    self.intrinsic_math_generic_op_for_signature(self.defs.path(*declaration))
                {
                    self.record_method_call_rewrite(
                        span,
                        MethodCallRewrite::GenericMathIntrinsic { op },
                    );
                }
            }
            self.record_direct_call_target(span, target);
            return applied_sig.return_type;
        }

        // Then check if it's a variable with a function type (e.g., lambda parameters)
        if let Some(func) = callee.expr() {
            if let Some((binding_depth, binding)) = self
                .env
                .lookup_with_depth(match &func.0 {
                    Expr::Ident(name) => *name,
                    _ => Ident::new(&func_name),
                })
                .map(|(depth, binding)| (depth, binding.clone()))
            {
                let recursive_actor_receiver = self.in_lambda_actor_body
                && Some(&binding.value_candidates).is_some_and(|origins| {
                    !origins.may_be_unknown
                        && matches!(origins.known.as_slice(), [super::types::CallableCandidate::Closure(site)]
                            if self.effect_graph.current_body.as_ref()
                                == Some(&super::effects::EffectBody::Closure(site.clone())))
                });
                if recursive_actor_receiver {
                    if let Expr::Ident(name) = &func.0 {
                        // The actor's recursive receiver denotes its current turn,
                        // not an owned capture from the enclosing environment.
                        self.record_local_resolution(*name, &func.1);
                    }
                } else {
                    self.synthesize(&func.0, &func.1);
                }
                let func_ty = binding.ty.clone();
                // Explicit fail-closed gate: a regular fn-closure must not capture a
                // lambda-actor handle (`actor(M) -> R`) and call it with call syntax.
                //
                // Authority: checker (this site). MIR has a defence-in-depth guard at
                // `materialize_closure_env` that names this site as authoritative. The
                // rejection is deliberate: there is no env-materialization protocol for
                // lambda-actor handles yet — the handle's release is owned by its
                // spawning-scope slot, not by an env-loaded copy, so emitting the
                // capture would release the runtime wrapper twice.
                //
                // When this restriction is lifted (full env-materialization protocol
                // for lambda-actor captures), remove this guard AND the MIR assert in
                // `materialize_closure_env`.
                let resolved_func_ty = self.subst.resolve(&func_ty);
                if matches!(
                    &resolved_func_ty,
                    Ty::Named {
                        head: crate::TypeHead::Builtin(crate::BuiltinType::ActorFn),
                        ..
                    }
                ) {
                    if let Some(capture_depth) = self.lambda_capture_depth {
                        // Allow the lambda-actor body to call its own handle
                        // recursively (self-send pattern). Regular fn-closures must not
                        // capture lambda-actor handles — no env-materialization protocol exists yet.
                        if binding_depth < capture_depth && !self.in_lambda_actor_body {
                            self.report_error(
                                TypeErrorKind::ClosureCapturesDuplexHandle {
                                    name: func_name.clone(),
                                },
                                span,
                                format!(
                                    "E_CLOSURE_CAPTURES_LAMBDA_HANDLE: a closure cannot capture \
                                 lambda actor handle `{func_name}`; call the handle directly \
                                 from the enclosing scope, or spawn a named actor that forwards \
                                 to it"
                                ),
                            );
                            return Ty::Error;
                        }
                    }
                }

                let ret = self.check_call_with_type(&func_ty, func, type_args, args, span);
                return ret;
            }
        }

        // Qualified trait method call: e.g. `Measurable::measure(item)`.
        // If the function name has the form `TraitName::method` and TraitName
        // is a known trait, resolve the method from the trait definition.
        if let Some((trait_id, trait_name, method_name)) = resolved_trait.as_ref() {
            // Use the full signature (receiver included) for qualified calls.
            if let Some(sig) = self.lookup_trait_method_inner(*trait_id, method_name, false) {
                // The trait sig includes all non-receiver params.
                // For qualified calls the first positional arg is the receiver.
                if self.refuse_named_arguments(args, &format!("`{func_name}`"), span) {
                    self.synthesize_call_arguments(args);
                    return sig.return_type;
                }
                self.check_arity(args, sig.params.len(), &format!("`{func_name}`"), span);
                for (i, arg) in args.iter().enumerate() {
                    if let Some(param_ty) = sig.params.get(i) {
                        let (expr, sp) = arg.expr();
                        self.check_against(expr, sp, &param_ty.ty);
                    }
                }
                return sig.return_type;
            }
            self.report_error(
                TypeErrorKind::UndefinedMethod,
                span,
                format!("no method `{method_name}` in trait `{trait_name}`"),
            );
            return Ty::Error;
        }

        // Namespaced module-qualified call: `module::fn(args)` parses as a
        // `FieldAccess` callee and arrives here as `func_name = "module::fn"`.
        // The dot form `module.fn(args)` already resolves through the
        // method-call path (`check_method_call`) under the `module.fn`
        // registry key. Route the namespaced form through the same dispatch so
        // an imported generic free function (e.g. `iter::map`) resolves to the
        // same signature, records the same module-qualified rewrite for HIR,
        // and applies the associated-type binding pins. The dot key is the
        // canonical registry identity for both surfaces.
        if resolved_trait.is_none() {
            if let Some(ret) =
                self.try_check_namespaced_module_call(&func_name, type_args, args, span)
            {
                return ret;
            }
        }

        // Detect recursive closure self-reference in call position: if we are
        // inside a lambda body and the callee name matches the pending let-binding,
        // emit ClosureRecursive rather than UndefinedFunction.
        if self.lambda_capture_depth.is_some()
            && self
                .pending_let_closure_name
                .as_deref()
                .is_some_and(|pending| pending == func_name.as_str())
        {
            self.report_error(
                TypeErrorKind::ClosureRecursive {
                    name: func_name.clone(),
                },
                span,
                format!(
                    "closure cannot call itself via binding \
                     `{func_name}` — recursive closures require a fixed-point surface \
                     that is not available in this version; use a named function instead"
                ),
            );
            return Ty::Error;
        }
        // An import binding published into ANOTHER file's namespace is a key
        // this file cannot write, so it is never a fix. Its declaration is
        // still offered, which is what names the module to import.
        let foreign_bindings: HashSet<&str> = self
            .import_fn_name_aliases
            .keys()
            .filter(|(module, index, _)| {
                (module.as_deref(), *index)
                    != (self.current_module.as_deref(), self.current_module_idx)
            })
            .map(|(_, _, binding)| binding.as_str())
            .collect();
        let local_names: Vec<&str> = self.env.all_names().map(Symbol::as_str).collect();
        let scoped_functions: Vec<&str> = self
            .current_declaration_module()
            .into_iter()
            .flat_map(|module| self.scopes.items(self.scopes.namespace_of(module)))
            .filter_map(|(name, binding)| {
                matches!(binding, scope::Binding::Fn(_)).then_some(name.as_str())
            })
            .collect();
        let similar = crate::error::find_similar(
            &func_name,
            self.sigs()
                .entries()
                .map(|(key, _)| key)
                .filter(|key| !foreign_bindings.contains(key))
                .chain(scoped_functions)
                .chain(local_names.iter().copied()),
        );
        let mut help = module_qualified_intrinsic_spellings(&func_name);
        if help.is_empty() {
            help = self.unqualified_name_advice(&func_name);
        }
        if help.is_empty() {
            help.extend(advice::foreign_function_advice(&func_name).map(str::to_string));
        }
        let similar = if help.is_empty() { similar } else { Vec::new() };
        self.report_error_with_spelling_suggestions(
            TypeErrorKind::UndefinedFunction,
            span,
            Some(callee.span()),
            format!("undefined function `{func_name}`"),
            similar,
            help,
        );
        Ty::Error
    }

    /// Validate the actor operand after signature application has checked its
    /// expression once. Re-synthesizing a constructor repeats affine transfers.
    fn check_actor_call_operand(&mut self, target: CallTarget, args: &[CallArg]) -> CallTarget {
        let Some(operand) = Self::actor_call_operand(&target) else {
            return target;
        };
        let Some(arg) = args.get(operand.slot) else {
            return target;
        };
        let (_, span) = arg.expr();
        let key = SpanKey::in_module(span, self.current_module_idx);
        let Some(ty) = self.expr_types.get(&key) else {
            return target;
        };
        let resolved = self.subst.resolve(ty).materialize_literal_defaults();
        if matches!(
            target,
            CallTarget::Runtime(
                crate::RuntimeCallFamily::ActorLink | crate::RuntimeCallFamily::ActorMonitor
            )
        ) {
            self.record_submission_suspension(span, true);
        }
        self.require_actor_operand(&resolved, operand, span);
        target
    }

    /// `Node.lookup<A>` produces a handle, so `A` must be an actor type.
    fn check_lookup_type(&mut self, return_type: &Ty, span: &Span) {
        let Ty::Named { args, .. } = self.subst.resolve(return_type) else {
            return;
        };
        let Some(actor) = args.first() else {
            return;
        };
        let operand = ActorOperand {
            slot: 0,
            callee: "Node.lookup",
            allows_view: false,
            observes_exit: false,
        };
        self.require_actor_operand(&actor.clone(), operand, span);
    }

    /// Judge a structural actor builtin's operand, returning whether it is
    /// accepted. An operand still an inference variable, such as a closure
    /// parameter, becomes a generic requirement: a closure that generalizes
    /// over it stays generic and each instantiation is judged with the actor
    /// it passes, and one that does not is judged once inference settles.
    pub(super) fn require_actor_operand(
        &mut self,
        ty: &Ty,
        operand: ActorOperand,
        span: &Span,
    ) -> bool {
        if matches!(ty, Ty::Var(_))
            || (ty.has_type_parameters()
                && matches!(operand.callee, "Node.publish" | "Node.lookup"))
        {
            // A defer body is checked again at each exit, each time with a
            // fresh variable: one requirement stands for the operand.
            let module = self.current_diagnostic_source_module();
            for requirements in self.generic_requirements.values_mut() {
                requirements.retain(|requirement| {
                    requirement.kind != super::types::GenericRequirementKind::ActorOperand(operand)
                        || requirement.span != *span
                        || requirement.source_module != module
                });
            }
            self.record_generic_requirement(
                super::types::GenericRequirementKind::ActorOperand(operand),
                ty,
                span,
            );
            return true;
        }
        let Some(mut error) = self.actor_operand_error(ty, operand, span.clone()) else {
            return true;
        };
        error.source_module.clone_from(&self.current_module);
        self.errors.push(error);
        false
    }

    pub(super) fn actor_call_operand(target: &CallTarget) -> Option<ActorOperand> {
        use crate::runtime_call::RuntimeCallFamily as F;
        let family = match &target {
            CallTarget::Runtime(family) => Some(*family),
            CallTarget::Builtin { endpoint } => F::from_c_symbol(endpoint),
            _ => None,
        };
        let (slot, callee, observes_exit) = match family? {
            F::ActorLink => (0, "link", true),
            F::ActorUnlink => (0, "unlink", true),
            F::ActorMonitor => (0, "monitor", true),
            F::Service(crate::runtime_call::ServiceOp::Publish) => (1, "Node.publish", false),
            _ => return None,
        };
        Some(ActorOperand {
            slot,
            callee,
            allows_view: false,
            observes_exit,
        })
    }

    /// Whether `ty` is the handle of a supervisor, a root tree or a nested
    /// supervisor role, rather than of an actor.
    pub(super) fn is_supervisor_handle(&self, ty: &Ty) -> bool {
        ty.actor_handle_identity().is_some_and(|(head, _)| {
            self.head_type_def(crate::TypeHead::Actor(head))
                .is_some_and(|definition| definition.kind == TypeDefKind::Supervisor)
        })
    }

    /// Why `ty` cannot be the actor operand of a structural actor builtin, if
    /// it cannot: it addresses no local actor, it is not an actor's own handle
    /// where the builtin needs one, or it is a supervisor's and the builtin
    /// observes an actor's exit.
    ///
    /// An actor is the type of its handle, so these builtins carry a free
    /// variable in their registered signature and prove the operand here
    /// against the checked fact instead of against a wrapper type.
    pub(super) fn actor_operand_error(
        &self,
        ty: &Ty,
        operand: ActorOperand,
        span: Span,
    ) -> Option<TypeError> {
        if matches!(ty, Ty::Error) {
            return None;
        }
        if operand.allows_view {
            return (!ty.addresses_local_actor()).then(|| {
                TypeError::new(
                    TypeErrorKind::InvalidOperation,
                    span,
                    format!(
                        "`{}` expects an actor value, found `{}`",
                        operand.callee,
                        ty.user_facing()
                    ),
                )
            });
        }
        if ty.as_local_actor_ref().is_none() {
            return Some(TypeError::new(
                TypeErrorKind::InvalidOperation,
                span,
                format!(
                    "`{}` expects an actor handle; `{}` is not one",
                    operand.callee,
                    ty.user_facing()
                ),
            ));
        }
        if matches!(operand.callee, "Node.publish" | "Node.lookup") && self.is_supervisor_handle(ty)
        {
            return Some(TypeError::new(
                TypeErrorKind::InvalidOperation,
                span,
                format!(
                    "`{}` expects an actor handle, found a supervisor",
                    operand.callee
                ),
            ));
        }
        (operand.observes_exit && self.is_supervisor_handle(ty))
            .then(|| supervisor_observation_error(ty, operand.callee, span))
    }

    /// Whether a source declaration owns `name` in the current scope.
    ///
    /// `fn_def_spans` holds declaration sites, which only source items
    /// produce, so a hit means the programmer declared the name and the
    /// builtin of that spelling does not apply.
    fn declares_function(&self, name: &str) -> bool {
        self.visible_fn_declaration(Ident::new(name))
            .is_some_and(|id| self.fn_def_spans.contains_key(self.defs.path(id)))
    }

    /// Reject a bare function binding published by more than one imported
    /// owner before the legacy `fn_sigs` slot can select its last writer.
    fn report_bare_function_import_ambiguity(&mut self, name: &str, span: &Span) -> bool {
        if name.contains('.') || name.contains("::") {
            return false;
        }
        // The local-declaration probe resolves through the
        // CANONICAL owner — root declarations live under `{root}.{name}` in
        // `fn_def_spans` now.
        let current_local = scoped_module_item_name(self.canonical_fn_owner(), name)
            .is_some_and(|qualified| self.fn_def_spans.contains_key(&qualified));
        if current_local
            || (self.current_module.is_none() && self.root_value_bindings.contains(name))
        {
            return false;
        }
        let Some(owners) = self.published_bare_function_owners.get(&(
            self.current_module.clone(),
            self.current_module_idx,
            name.to_string(),
        )) else {
            return false;
        };
        if owners.len() < 2 {
            return false;
        }
        let candidates: Vec<String> = owners.iter().cloned().collect();
        self.report_error_with_suggestions(
            TypeErrorKind::AmbiguousType,
            span,
            format!(
                "ambiguous function `{name}`: published by {} imported modules",
                candidates.len()
            ),
            candidates
                .iter()
                .map(|candidate| format!("qualify the call, e.g. `{candidate}(...)`"))
                .collect(),
        );
        true
    }

    pub(super) fn check_call_with_type(
        &mut self,
        func_ty: &Ty,
        func: &Spanned<Expr>,
        type_args: Option<&[Spanned<TypeExpr>]>,
        args: &[CallArg],
        span: &Span,
    ) -> Ty {
        self.record_direct_call_target(span, CallTarget::IndirectFunctionValue);
        self.record_indirect_call_candidates(span, func);
        let resolved = self.normalize_for_use(func_ty);
        if let Some(sig) = Self::generic_callable_signature(&resolved) {
            let owner = self.generic_callable_owner(&resolved);
            let applied = self.apply_instantiated_call_signature_with_assoc(
                &sig,
                type_args,
                args,
                span,
                SignatureArgApplication::PositionalOnly {
                    arity_context: "this function".into(),
                },
                true,
                owner.map(|declaration| GenericCallee::Function { declaration }),
            );
            self.reject_interceptor_return(&applied.return_type, span);
            self.check_callable_receiver(func_ty, func);
            return applied.return_type;
        }

        match resolved {
            Ty::Function { params, ret, .. } | Ty::Closure { params, ret, .. } => {
                if self.refuse_named_arguments(args, "a function value", span) {
                    self.synthesize_call_arguments(args);
                    return *ret;
                }
                let prepared_depth = self.prepared_inputs.len();
                self.check_arity(args, params.len(), "this function", span);
                for (i, arg) in args.iter().enumerate() {
                    if let Some(param) = params.get(i) {
                        let (expr, sp) = arg.expr();
                        self.check_against(expr, sp, &param.ty);
                        self.record_argument_consumption(param.ownership, expr, sp);
                    }
                }
                self.settle_prepared_inputs(prepared_depth);
                self.reject_interceptor_return(&ret, span);
                self.check_callable_receiver(func_ty, func);
                *ret
            }
            Ty::Unit => {
                self.check_arity(args, 0, "this function", span);
                Ty::Unit
            }
            // actor(Msg) -> Reply: lambda-actor handle — call-syntax dispatch.
            //
            // Both unit and value replies carry the same completion envelope.
            //
            // Exactly one argument required (the message). The message type must match
            // the handle's message type (M). The message must be Send (crosses actor boundary).
            Ty::Named {
                args: ref type_args,
                head: crate::TypeHead::Builtin(crate::BuiltinType::ActorFn),
                ..
            } if type_args.len() == 2 => {
                self.check_lambda_actor_call(&resolved, type_args, args, span, None)
            }
            // A delivery view over a lambda handle: `mailbox(handle, ..)` and
            // `policy(handle, ..)` carry the same `(msg)` call surface the
            // handle has, and decide only how the submission is admitted.
            Ty::Named {
                head: crate::TypeHead::Nominal(_) | crate::TypeHead::Param(_),
                ..
            } if crate::actor_delivery::sender_parts(&resolved)
                .or_else(|| crate::actor_delivery::policy_view_parts(&resolved))
                .is_some_and(|(target, _)| target.as_actor_fn().is_some()) =>
            {
                let one_way = crate::actor_delivery::sender_parts(&resolved).is_some();
                let (target, policy) = crate::actor_delivery::sender_parts(&resolved)
                    .or_else(|| crate::actor_delivery::policy_view_parts(&resolved))
                    .expect("checked view protocol");
                let target = target.clone();
                let Ty::Named {
                    args: type_args, ..
                } = &target
                else {
                    unreachable!("a lambda view target is an `actor(M) -> R` handle")
                };
                let type_args = type_args.clone();
                self.check_lambda_actor_call(
                    &target,
                    &type_args,
                    args,
                    span,
                    Some((policy, one_way)),
                )
            }
            _ => {
                // Synthesize args even when the callee type is already an error/var so that
                // independent argument diagnostics are not cascade-suppressed.  This mirrors
                // what check_method_call's (Ty::Error, _) arm does.
                for arg in args {
                    let (expr, sp) = arg.expr();
                    self.synthesize(expr, sp);
                }
                if matches!(resolved, Ty::Var(_)) {
                    self.report_unsettled_callee(func);
                } else if !matches!(resolved, Ty::Error) {
                    // Don't cascade errors from already-failed expressions.
                    self.report_error(
                        TypeErrorKind::Mismatch {
                            expected: "function".to_string(),
                            actual: resolved.user_facing().to_string(),
                        },
                        span,
                        format!("cannot call value of type `{}`", resolved.user_facing()),
                    );
                }
                Ty::Error
            }
        }
    }

    /// Nothing has settled the callee's type, and a call does not choose
    /// between a function and a closure type, so ask for an annotation.
    fn report_unsettled_callee(&mut self, func: &Spanned<Expr>) {
        let subject = match &func.0 {
            Expr::Ident(ident)
                if self
                    .env
                    .lookup_ref(*ident)
                    .is_some_and(crate::env::Binding::is_param) =>
            {
                format!("parameter `{}`", ident.name)
            }
            Expr::Ident(ident) => format!("`{}`", ident.name),
            _ => "this callee".to_string(),
        };
        self.report_error_with_suggestions(
            TypeErrorKind::InferenceFailed,
            &func.1,
            format!("cannot infer the type of {subject}; annotate it"),
            vec!["give it a function type, such as `fn(i64) -> i64`".to_string()],
        );
    }

    /// Type-check `handle(msg)` on a lambda-actor handle, or the same call
    /// through one of its delivery views.
    ///
    /// A bare handle and a `policy(..)` view both complete: they wait for the
    /// handler and yield `Result<R, ActorError<Never, Req>>`. A `mailbox(..)` view submits
    /// one way, so it yields the delivery envelope and refuses a lambda that
    /// owes its caller a reply.
    pub(super) fn check_lambda_actor_call(
        &mut self,
        target: &Ty,
        type_args: &[Ty],
        args: &[CallArg],
        span: &Span,
        view: Option<(crate::actor_delivery::SendPolicy, bool)>,
    ) -> Ty {
        let msg_ty = type_args[0].clone();
        let reply_ty = type_args[1].clone();
        // A multi-param lambda actor carries a Tuple message type
        // (`actor |a: i64, b: string| { .. }` -> `actor((i64, string)) -> R`).
        // Its call surface is the N-arg form `handle(a, b)`: each call
        // argument checks against its tuple component and each crosses
        // the actor boundary independently (per-arg Send enforcement).
        // Every other shape — including a single literal-tuple argument
        // for a single-tuple-param lambda — stays on the one-message
        // path below.
        let multi_component_tys: Option<Vec<Ty>> = match &msg_ty {
            Ty::Tuple(parts)
                if (parts.is_empty() || parts.len() > 1) && parts.len() == args.len() =>
            {
                Some(parts.clone())
            }
            _ => None,
        };
        let payload = if let Some(parts) = multi_component_tys {
            for (arg, part) in args.iter().zip(parts.iter()) {
                let (expr, sp) = arg.expr();
                let actual = self.check_against(expr, sp, part);
                self.record_task_actor_transfer(expr, sp);
                self.enforce_lambda_actor_message_send(&actual, sp);
            }
            parts
        } else {
            // Arity: exactly one call argument (the message).
            self.check_arity(args, 1, "lambda actor handle", span);
            if let Some(arg) = args.first() {
                let (expr, sp) = arg.expr();
                let actual = self.check_against(expr, sp, &msg_ty);
                self.record_task_actor_transfer(expr, sp);
                self.enforce_lambda_actor_message_send(&actual, sp);
            }
            vec![msg_ty]
        };
        let method = self.lambda_actor_method();
        let key = SpanKey::in_module(span, self.current_module_idx);
        let (policy, one_way) =
            view.unwrap_or((crate::actor_delivery::SendPolicy::Declared, false));
        if !one_way {
            let completion =
                self.completion_request_type(method, &reply_ty, target, policy, &payload);
            self.actor_method_dispatch.insert(
                key,
                ActorMethodKind::Ask {
                    method,
                    reply_ty: reply_ty.clone(),
                    policy,
                },
            );
            self.record_submission_suspension(span, true);
            return completion;
        }
        // A mailbox view submits and nothing more, so a lambda that answers
        // its caller cannot be called through one.
        if !matches!(self.subst.resolve(&reply_ty), Ty::Unit) {
            self.report_error(
                TypeErrorKind::InvalidOperation,
                span,
                "this lambda actor returns a value, so it cannot be called through a \
                 mailbox view, which only submits; call the handle to wait for the reply, \
                 or `fork` the call to run it concurrently"
                    .to_string(),
            );
            return Ty::Error;
        }
        let payload = Ty::Tuple(payload);
        let admission = self.submission_admission(target, policy, Some(method), &payload);
        self.actor_method_dispatch.insert(
            key,
            ActorMethodKind::Message {
                method,
                policy,
                admission,
            },
        );
        self.record_submission_suspension(span, admission.may_suspend());
        crate::actor_delivery::result_type(crate::actor_delivery::message_type(
            target.clone(),
            payload,
            policy,
        ))
    }

    /// A lambda actor call crosses an actor boundary, so its message must be
    /// `Send` (`E_DUPLEX_NON_SEND`).
    fn enforce_lambda_actor_message_send(&mut self, actual: &Ty, sp: &Span) {
        if matches!(actual, Ty::Error | Ty::Var(_)) || self.type_is_send(actual) {
            return;
        }
        self.report_non_send(
            actual,
            sp,
            format!(
                "E_DUPLEX_NON_SEND: message type `{}` is not Send; lambda actor calls cross \
                 an actor boundary",
                actual.user_facing()
            ),
        );
    }

    #[expect(
        clippy::too_many_lines,
        reason = "classify the selected operation and its typed preparation inputs together"
    )]
    pub(super) fn synthesize_select_source(
        &mut self,
        expr: &Expr,
        span: &Span,
    ) -> (Ty, Option<CheckedSelectSource>) {
        // `await` is never written on a select arm source: the `select` is what
        // waits (spec 4.11). Keep synthesizing the inner operand so the arm's
        // other diagnostics still report, but refuse the spelling.
        let (operand, operand_span) = match expr {
            Expr::Await(inner) => {
                self.report_error(
                    TypeErrorKind::InvalidOperation,
                    span,
                    "a select arm source never writes `await` - the `select` is \
                     what waits; delete `await`"
                        .to_string(),
                );
                (&inner.0, &inner.1)
            }
            _ => (expr, span),
        };
        let key = SpanKey::in_module(operand_span, self.current_module_idx);
        self.suspension_operands.insert(key.clone());
        // Synthesize the operand without executing the ordinary await's
        // ownership transition. Select prepares every handle before choosing.
        let ty = self.synthesize(operand, operand_span);
        if ty == Ty::Error
            || self.refuse_concurrent_actor_method(operand_span, ActorMethodRefusal::Select)
        {
            return (Ty::Error, None);
        }
        let ty = self.subst.resolve(&ty);
        if let Ty::Task(result) = &ty {
            return (
                (**result).clone(),
                Some(CheckedSelectSource::TaskAwait { operand: key }),
            );
        }
        if matches!(
            self.actor_method_dispatch.get(&key),
            Some(ActorMethodKind::Ask { .. })
        ) {
            return (ty, Some(CheckedSelectSource::ActorAsk { call: key }));
        }
        let target = self
            .direct_call_targets
            .get(&key)
            .or_else(|| self.resolved_calls.get(&key).map(|call| &call.target))
            .or_else(|| match self.method_call_rewrites.get(&key) {
                Some(MethodCallRewrite::RewriteToFunction { target, .. }) => Some(target),
                _ => None,
            });
        if matches!(
            target,
            Some(CallTarget::Runtime(
                crate::runtime_call::RuntimeCallFamily::StreamNextLayout
            ))
        ) {
            return (ty, Some(CheckedSelectSource::StreamReceive { call: key }));
        }
        if matches!(
            self.selected_callable_target(operand_span),
            Some(
                CallTarget::User(_)
                    | CallTarget::ImplMethod(_)
                    | CallTarget::StaticTraitMethod { .. }
                    | CallTarget::IndirectFunctionValue
                    | CallTarget::DynamicVtable { .. }
            )
        ) {
            let declaration = self.selected_callable_declaration_at(&key);
            let signature = self
                .dyn_trait_method_calls
                .get(&key)
                .map(|call| call.signature.clone())
                .or_else(|| declaration.and_then(|id| self.fn_sigs.get(&id)).cloned());
            let argument_slots = self.call_argument_slots.get(&key).cloned();
            match operand {
                Expr::MethodCall {
                    receiver,
                    method,
                    args,
                } => {
                    if matches!(
                        self.method_call_rewrites.get(&key),
                        Some(MethodCallRewrite::RecordFnFieldCall { .. })
                    ) {
                        if let Some(ty) =
                            self.record_fn_field_type(receiver, method.0.name.as_str())
                        {
                            let mode = ty
                                .callable_signature()
                                .map_or(crate::CallableCallMode::Once, |(caps, _, _)| caps.call);
                            let shared = mode == crate::CallableCallMode::Read;
                            if mode != crate::CallableCallMode::Once {
                                self.record_select_input_loan(
                                    &Expr::FieldAccess {
                                        object: receiver.clone(),
                                        field: method.clone(),
                                    },
                                    operand_span,
                                    &ty,
                                    !shared,
                                );
                            }
                            let candidates = self.callable_field_candidates(receiver, method);
                            self.check_select_call_transfer_typed(
                                operand_span,
                                ty,
                                candidates,
                                shared,
                            );
                        }
                    } else if !matches!(
                        self.method_call_receiver_kinds.get(&key),
                        Some(
                            super::MethodCallReceiverKind::ModuleBinding { .. }
                                | super::MethodCallReceiverKind::EnumConstructorPath { .. }
                        )
                    ) {
                        let shared = signature.as_ref().is_none_or(|sig| {
                            !sig.consumes_receiver && !sig.requires_mutable_receiver
                        });
                        let loan = signature
                            .as_ref()
                            .filter(|sig| !sig.consumes_receiver)
                            .map(|sig| sig.requires_mutable_receiver);
                        self.check_select_call_transfer(&receiver.0, &receiver.1, shared, loan);
                    }
                    let offset = usize::from(
                        !self.dyn_trait_method_calls.contains_key(&key)
                            && signature.as_ref().is_some_and(|sig| !sig.associated),
                    );
                    for (index, arg) in args.iter().enumerate() {
                        let slot = argument_slots
                            .as_ref()
                            .and_then(|slots| slots.get(index))
                            .copied()
                            .unwrap_or(index);
                        let shared = signature
                            .as_ref()
                            .and_then(|sig| sig.params.get(slot + offset))
                            .map(|parameter| parameter.ownership)
                            .is_none_or(|mode| mode != crate::env::ParameterOwnership::Consume);
                        let (expr, span) = arg.expr();
                        self.check_select_call_transfer(
                            expr,
                            span,
                            shared,
                            shared.then_some(false),
                        );
                    }
                }
                Expr::Call { function, args, .. } => {
                    if declaration.is_none() {
                        let mode = self
                            .callee_value_type(function)
                            .and_then(|ty| ty.callable_signature().map(|(caps, _, _)| caps.call))
                            .unwrap_or(crate::CallableCallMode::Once);
                        let shared = mode == crate::CallableCallMode::Read;
                        let loan = (mode != crate::CallableCallMode::Once).then_some(!shared);
                        self.check_select_call_transfer(&function.0, &function.1, shared, loan);
                    }
                    for (index, arg) in args.iter().enumerate() {
                        let slot = argument_slots
                            .as_ref()
                            .and_then(|slots| slots.get(index))
                            .copied()
                            .unwrap_or(index);
                        let shared = signature
                            .as_ref()
                            .and_then(|sig| sig.params.get(slot))
                            .map(|parameter| parameter.ownership)
                            .is_none_or(|mode| mode != crate::env::ParameterOwnership::Consume);
                        let (expr, span) = arg.expr();
                        self.check_select_call_transfer(
                            expr,
                            span,
                            shared,
                            shared.then_some(false),
                        );
                    }
                }
                _ => {}
            }
            // A direct socket receive is a borrow of the same input that
            // split() exposes. Only the winner may start the actual call.
            if let Expr::MethodCall {
                receiver,
                method,
                args,
            } = operand
            {
                if (args.is_empty() || self.io_timeouts.contains(&key))
                    && method.0.name.as_str() == "recv"
                    && self.callee_value_type(receiver).is_some_and(|ty| {
                        self.subst.resolve(&ty).head()
                            == Some(crate::KnownDecl::NetConnection.head())
                    })
                {
                    return (
                        ty,
                        Some(CheckedSelectSource::ConnectionReceive { call: key }),
                    );
                }
            }
            self.check_select_call_transfer(operand, operand_span, false, None);
            return (ty, Some(CheckedSelectSource::Call { call: key }));
        }
        self.report_error(
            TypeErrorKind::InvalidOperation,
            span,
            "a select arm source is a task, an actor call, or a stream \
             receive: `name from source => body`"
                .to_string(),
        );
        (Ty::Error, None)
    }
}
