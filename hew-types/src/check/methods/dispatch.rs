//! Checker methods grouped by responsibility: dispatch.
//! Split from `methods.rs`: checker methods, part 1 of 5.
#![allow(
    unused_imports,
    redundant_imports,
    clippy::wildcard_imports,
    reason = "chunk files share the parent module's import header"
)]
#[allow(
    clippy::wildcard_imports,
    reason = "submodules mirror the legacy check namespace during the split"
)]
use super::super::*;
use super::*;
use crate::builtin_names::BuiltinNamedType;
use crate::check::calls::{AppliedCallSignature, SignatureArgApplication};
use crate::check::dispatch::resolve_method_call;
use crate::check::literals::methods::MethodForm;
use crate::check::types::GenericCallee;
use crate::check::types::{BareActorResolution, DeferredBuiltinCloneAdmission, DeferredWireCodec};
use crate::method_resolution::{
    collect_method_sigs_for_receiver, instantiate_stdlib_method_sig, lookup_builtin_method_sig,
    lookup_named_method_sig as shared_lookup_named_method_sig,
};
use crate::runtime_call::{FloatMethodOp, IntArithKind, IntBitOp, IntMethodWidth};
use crate::stdlib::{STD_NET_CONNECTION, STD_NET_LISTENER};
use crate::BuiltinType;

/// The methods `check_rc_method` and `check_weak_method` answer themselves.
const RC_METHODS: &[&str] = &[
    "clone",
    "get",
    "set",
    "downgrade",
    "strong_count",
    "weak_count",
    "is_unique",
];
const WEAK_METHODS: &[&str] = &["clone", "upgrade"];

impl Checker {
    /// A dot call reaches only a method declared with a `self` receiver. An
    /// associated function is refused here and called through its type.
    pub(super) fn refuse_associated_dot_call(
        &mut self,
        sig: &FnSig,
        owner: &str,
        method: &str,
        args: &[CallArg],
        span: &Span,
    ) -> bool {
        if !sig.associated {
            return false;
        }
        for arg in args {
            let (expr, arg_span) = arg.expr();
            self.synthesize(expr, arg_span);
        }
        self.report_error_with_suggestions(
            TypeErrorKind::UndefinedMethod,
            span,
            format!(
                "`{method}` is an associated function of `{owner}`, not a method; \
                 call it as `{owner}.{method}(..)`"
            ),
            vec!["add a `self` receiver".to_string()],
        );
        true
    }

    /// Mutable methods write back to the receiver's place. Record projections
    /// share their root's mutability, just as they do for field assignment.
    pub(in crate::check) fn check_mutable_method_receiver(
        &mut self,
        receiver: &Spanned<Expr>,
        description: &str,
        span: &Span,
    ) {
        let mut root = &receiver.0;
        while let Expr::FieldAccess { object, .. } | Expr::Index { object, .. } = root {
            root = &object.0;
        }
        if matches!(root, Expr::ChainValue) {
            self.report_error(TypeErrorKind::InvalidOperation, span,
                "E_OPTIONAL_CHAIN_MUTATES: `?.` cannot mutate its payload; match on the Option and mutate the bound value".to_string());
            return;
        }
        self.reject_invalid_writable_projection(receiver);
        let place = self.expr_place(&receiver.0).or_else(|| {
            self.assignment_root_binding_name(&receiver.0)
                .map(|root| (root, Vec::new()))
        });
        let root = place.as_ref().map(|(root, _)| *root);
        if !root
            .and_then(|root| self.env.lookup_ref(root))
            .is_some_and(|binding| binding.is_mutable)
        {
            let label =
                root.map_or_else(|| "this expression".to_string(), |root| format!("`{root}`"));
            let declaration = root
                .and_then(|root| self.env.lookup_ref(root))
                .and_then(|binding| binding.def_span.clone());
            let fix = root
                .and_then(|root| self.env.lookup_ref(root))
                .and_then(|binding| binding.declaration.as_ref())
                .and_then(crate::env::BindingDeclaration::mutable_fix);
            let error_index = self.errors.len();
            self.report_error(
                TypeErrorKind::MutabilityError,
                span,
                format!("{description} requires a mutable binding receiver; {label} is not declared with `var`"),
            );
            if let Some(error) = self.errors.get_mut(error_index) {
                error.fixes.extend(fix);
            }
            if let (Some(declaration), Some(error)) =
                (declaration, self.errors.get_mut(error_index))
            {
                error.notes.push((
                    declaration,
                    "immutable binding declared here; use `var` to allow mutation".to_string(),
                    error.source_module.clone(),
                ));
            }
        } else if let Some((root, path)) = place {
            self.env.discount_mutation_receiver_read(root);
            self.take_changed_place(root, &path, &receiver.1);
            self.mark_binding_written(root, span);
            self.replace_place_value_candidates(
                receiver,
                IndirectCallCandidates::single(CallableCandidate::CallWriteback(
                    SpanKey::in_module(span, self.current_module_idx),
                )),
            );
            self.reject_borrowed_mutation(root, &path, span);
        }
    }

    pub(in crate::check) fn check_method_call(
        &mut self,
        receiver: &Spanned<Expr>,
        method: &str,
        method_span: Option<&Span>,
        args: &[CallArg],
        span: &Span,
    ) -> Ty {
        self.check_method_call_with_type_args(receiver, method, method_span, None, args, span)
    }

    pub(in crate::check) fn check_method_call_with_type_args(
        &mut self,
        receiver: &Spanned<Expr>,
        method: &str,
        method_span: Option<&Span>,
        explicit_type_args: Option<&[Spanned<TypeExpr>]>,
        args: &[CallArg],
        span: &Span,
    ) -> Ty {
        self.check_method_call_with_receiver_type(
            (receiver, None),
            None,
            method,
            method_span,
            explicit_type_args,
            args,
            span,
        )
    }

    /// Finish a method link whose receiver was synthesized by the spine walk.
    pub(in crate::check) fn check_method_call_after_receiver(
        &mut self,
        receiver: &Spanned<Expr>,
        receiver_ty: Ty,
        method: &str,
        method_span: Option<&Span>,
        args: &[CallArg],
        span: &Span,
    ) -> Ty {
        self.check_method_call_with_receiver_type(
            (receiver, Some(receiver_ty)),
            None,
            method,
            method_span,
            None,
            args,
            span,
        )
    }

    /// Check `Trait.method(value, ...)`: the call `value.method(...)` makes,
    /// answered by the method `trait_id` declares and no other.
    pub(in crate::check) fn check_trait_qualified_call(
        &mut self,
        trait_id: crate::DefId,
        method: &str,
        explicit_type_args: Option<&[Spanned<TypeExpr>]>,
        args: &[CallArg],
        span: &Span,
    ) -> Ty {
        let trait_name = self.defs.display(trait_id).into_owned();
        let call = format!("`{trait_name}.{method}`");
        let Some((declaring, signature)) = self.lookup_trait_method_with_origin(trait_id, method)
        else {
            self.synthesize_call_arguments(args);
            self.report_error(
                TypeErrorKind::UndefinedMethod,
                span,
                format!("no method `{method}` in trait `{trait_name}`"),
            );
            return Ty::Error;
        };
        if signature.associated {
            self.synthesize_call_arguments(args);
            self.report_error(
                TypeErrorKind::UndefinedMethod,
                span,
                format!(
                    "{call} takes no receiver, so a value cannot select its impl; call it on a \
                     type that implements `{trait_name}`"
                ),
            );
            return Ty::Error;
        }
        let Some((receiver, rest)) = args.split_first() else {
            self.check_arity(args, signature.params.len() + 1, &call, span);
            return Ty::Error;
        };
        if self.refuse_named_arguments(std::slice::from_ref(receiver), &call, span) {
            self.synthesize_call_arguments(args);
            return Ty::Error;
        }
        let receiver = receiver.expr();
        let receiver_ty = self.synthesize(&receiver.0, &receiver.1);
        if self.subst.resolve(&receiver_ty).contains_error() {
            self.synthesize_call_arguments(rest);
            return Ty::Error;
        }
        let resolved = self.method_receiver_type(&receiver_ty, method, span);
        let implemented = match &resolved {
            // The operand's width is still open; selecting it finds the impl.
            Ty::Var(_) => true,
            _ if resolved.is_numeric_literal() => true,
            Ty::TraitObject { traits } => traits.iter().any(|bound| {
                bound
                    .trait_id
                    .is_some_and(|id| self.trait_closure(id).contains(&declaring))
            }),
            _ if self.bound_parameter(&resolved).is_some() => self
                .active_bounds_for_type(&resolved)
                .iter()
                .any(|bound| self.trait_closure(bound.trait_id).contains(&declaring)),
            _ => !matches!(
                self.select_trait_method_by_name(&resolved, declaring, method),
                crate::check::dispatch_table::MethodSelection::Missing
            ),
        };
        if !implemented {
            self.synthesize_call_arguments(rest);
            self.report_error(
                TypeErrorKind::BoundsNotSatisfied,
                span,
                format!(
                    "{call} needs a value whose type implements `{}`; `{}` does not",
                    self.defs.display(declaring),
                    resolved.user_facing()
                ),
            );
            return Ty::Error;
        }
        self.trait_qualified_calls
            .insert(SpanKey::in_module(span, self.current_module_idx));
        self.check_method_call_with_receiver_type(
            (receiver, Some(receiver_ty)),
            Some(declaring),
            method,
            None,
            explicit_type_args,
            rest,
            span,
        )
    }

    #[expect(
        clippy::too_many_arguments,
        reason = "one entry point for the dot, spine and trait-qualified forms"
    )]
    fn check_method_call_with_receiver_type(
        &mut self,
        receiver: (&Spanned<Expr>, Option<Ty>),
        required_trait: Option<crate::DefId>,
        method: &str,
        method_span: Option<&Span>,
        explicit_type_args: Option<&[Spanned<TypeExpr>]>,
        args: &[CallArg],
        span: &Span,
    ) -> Ty {
        let (receiver, receiver_ty) = receiver;
        let mut receiver_transfer_recorded = false;
        let result = self.at_proof_site(span, |checker| {
            checker.check_method_call_inner(
                (receiver, receiver_ty),
                required_trait,
                method,
                method_span,
                explicit_type_args,
                args,
                span,
                &mut receiver_transfer_recorded,
            )
        });
        let key = SpanKey::in_module(span, self.current_module_idx);
        // `Trait.method(value)` checked the call on its value.
        if required_trait.is_none() && self.trait_qualified_calls.contains(&key) {
            return result;
        }
        self.check_trait_method_visible(method, span);
        let result = self.finish_actor_receive_call(receiver, span, result);
        self.check_method_callable_place(receiver, method, span);
        let (rewrite_consumes_receiver, runtime_release) = match self.method_call_rewrites.get(&key)
        {
            Some(MethodCallRewrite::RewriteToFunction {
                consumes_receiver: true,
                descriptor,
                ..
            }) => (true, descriptor.is_some()),
            _ => (false, false),
        };
        let runtime_rewrite_updates_receiver = matches!(
            self.method_call_rewrites.get(&key),
            Some(MethodCallRewrite::RewriteToFunction {
                descriptor: Some(descriptor),
                ..
            }) if matches!(
                descriptor.family().semantic_contract().map(|contract| contract.result),
                Some(
                    crate::runtime_call::RuntimeResultEffect::UpdatedReceiver(_)
                        | crate::runtime_call::RuntimeResultEffect::UpdatedReceiverAndValue(_)
                )
            )
        );
        let collection_updates_receiver = self
            .resolved_calls
            .get(&key)
            .and_then(|call| match call.target {
                CallTarget::RuntimeCollection(crate::MethodTargetFamily::Vec(method)) => {
                    crate::VecValueOp::from_method(method).map(crate::RuntimeCallFamily::Vector)
                }
                CallTarget::RuntimeCollection(crate::MethodTargetFamily::HashMap(method)) => {
                    crate::runtime_call::MapValueOp::from_method(method)
                        .map(crate::RuntimeCallFamily::Map)
                }
                CallTarget::RuntimeCollection(crate::MethodTargetFamily::HashSet(method)) => {
                    crate::runtime_call::SetValueOp::from_method(method)
                        .map(crate::RuntimeCallFamily::Set)
                }
                _ => None,
            })
            .is_some_and(|family| {
                matches!(
                    family.semantic_contract().map(|contract| contract.result),
                    Some(
                        crate::RuntimeResultEffect::UpdatedReceiver(_)
                            | crate::RuntimeResultEffect::UpdatedReceiverAndValue(_)
                    )
                )
            });
        if runtime_rewrite_updates_receiver || collection_updates_receiver {
            self.check_mutable_method_receiver(
                receiver,
                &format!("collection method `{method}`"),
                span,
            );
        }

        self.check_builtin_impl_receiver_mutability(receiver, method, span);

        if rewrite_consumes_receiver {
            if runtime_release {
                if let Expr::Ident(name) = &receiver.0 {
                    // The typed consumption decision overrides a surface Copy
                    // derivation. In particular, a lambda-actor handle is an
                    // opaque wrapper, but release still consumes its sole runtime
                    // handle and any later receiver use is invalid.
                    self.move_binding(*name, &receiver.1);
                }
            } else if !receiver_transfer_recorded {
                self.record_value_transfer(&receiver.0, &receiver.1);
            }
        }

        result
    }

    pub(in crate::check) fn check_dotted_type_member_call_against_expected(
        &mut self,
        receiver: &Spanned<Expr>,
        method: &str,
        args: &[CallArg],
        expected: &Ty,
        span: &Span,
    ) -> Option<Ty> {
        let head = self.resolve_dotted_type_head(receiver, method)?;
        let result = self.dispatch_dotted_type_member(
            &head,
            method,
            &DottedTypeMemberUse::Call {
                args,
                expected: Some(expected),
                span,
            },
        )?;
        self.note_import_use_of_expr_head(&receiver.0);

        Some(result)
    }

    #[allow(
        clippy::too_many_lines,
        clippy::too_many_arguments,
        reason = "the checker dispatches the complete method-call surface"
    )]
    pub(super) fn check_method_call_inner(
        &mut self,
        receiver: (&Spanned<Expr>, Option<Ty>),
        required_trait: Option<crate::DefId>,
        method: &str,
        method_span: Option<&Span>,
        explicit_type_args: Option<&[Spanned<TypeExpr>]>,
        args: &[CallArg],
        span: &Span,
        receiver_transfer_recorded: &mut bool,
    ) -> Ty {
        let (receiver, receiver_ty) = receiver;
        if let Some(param) = self.binder_call_head(receiver) {
            return self.check_binder_associated_call(param, method, args, span);
        }
        let dotted_type_head = self.resolve_dotted_type_head(receiver, method);
        if let Some(head) = dotted_type_head.as_ref() {
            if let Some(result) = self.dispatch_dotted_type_member(
                head,
                method,
                &DottedTypeMemberUse::Call {
                    args,
                    expected: None,
                    span,
                },
            ) {
                self.note_import_use_of_expr_head(&receiver.0);
                return result;
            }
            if self
                .defs
                .module_for_path(&head.canonical_type)
                .and_then(|module| self.fn_in_module(module, Ident::new(method)))
                .is_none_or(|id| !self.fn_sigs.contains_key(&id))
            {
                for arg in args {
                    let (expr, arg_span) = arg.expr();
                    self.synthesize(expr, arg_span);
                }
                let receiver_ty = head.receiver_type(Vec::new());
                if method == "new" && receiver_ty.head() == Some(crate::KnownDecl::MetaKey.head()) {
                    self.report_error(
                        TypeErrorKind::MetaKey,
                        span,
                        "`MetaKey.new()` can only initialize a `MetaKey<T>` constant".into(),
                    );
                    return Ty::Error;
                }
                let candidates = crate::method_resolution::collect_method_sigs_for_receiver(
                    &self.defs,
                    &self.type_defs,
                    self.sigs(),
                    &receiver_ty,
                );
                let similar = crate::error::find_similar(
                    method,
                    candidates
                        .iter()
                        .filter(|(_, signature)| signature.associated)
                        .map(|(name, _)| name.as_str()),
                );
                self.report_error_with_suggestions_at(
                    TypeErrorKind::UndefinedFunction,
                    span,
                    method_span,
                    format!(
                        "no associated function `{method}` on `{}`",
                        head.canonical_type
                    ),
                    similar,
                );

                return Ty::Error;
            }
        }
        // Module-qualified calls: e.g. http.listen(addr) → lookup "http.listen" in fn_sigs
        if let Expr::Ident(name) = &receiver.0 {
            let receiver_is_binding = self.env.lookup_ref(*name).is_some();
            // The shared type-head resolver already selected every
            // declaration-proven nominal above. Preserve that classification
            // while deciding whether an unresolved head is a module call.
            let receiver_is_known_type = dotted_type_head.is_some();
            let receiver_shadows_module = receiver_is_binding
                && self.module_import_bindings.contains_key(&(
                    self.current_module.clone(),
                    self.current_module_idx,
                    name.to_string(),
                ));
            if receiver_shadows_module {
                self.record_method_call_receiver_kind(
                    span,
                    MethodCallReceiverKind::LexicalBinding {
                        binding_name: name.to_string(),
                    },
                );
            }
            // `name` is a lexical import binding (`string`, or an explicit
            // module alias). Declaration and export registries are keyed by the
            // exact source owner, so resolve the binding before every authority
            // lookup. Never recover the owner from the final path segment: two
            // nested stdlib modules may share both a leaf and a function name.
            let canonical_owner = self.canonical_module_import_owner(*name);
            let key = self.canonical_fn_identity(Some(&canonical_owner), method);
            let module = self.defs.module_for_path(&canonical_owner);
            let member = Ident::new(method);
            let declaration = module.and_then(|module| self.fn_in_module(module, member));
            let looks_like_module_call = !receiver_is_binding
                && !receiver_is_known_type
                && (self.module_binding_in_current_file(*name)
                    || self.module_fn_exports.contains(&key)
                    || declaration.is_some_and(|id| self.fn_sigs.contains_key(&id)));
            if looks_like_module_call {
                self.record_method_call_receiver_kind(
                    span,
                    MethodCallReceiverKind::ModuleBinding {
                        module_name: canonical_owner.clone(),
                    },
                );
                if self.module_binding_in_current_file(*name) {
                    self.resolve_import_use(*name);
                    if let Some(result) =
                        module.filter(|_| declaration.is_none()).and_then(|module| {
                            self.try_check_module_record_constructor(
                                module,
                                member,
                                explicit_type_args,
                                args,
                                span,
                            )
                        })
                    {
                        return result;
                    }
                }
                // Cross-module enum variant construction: e.g. `fs.IoError::TimedOut(0)`.
                // method contains "::" → treat as a qualified variant constructor rather than a
                // module function. Mirrors the lookup in check_call (calls.rs:407-465).
                if method.contains("::") {
                    let lifecycle_surface = format!("{name}.{method}");
                    let Ok(canonical_lifecycle) =
                        self.canonicalize_source_lifecycle_value_path(&lifecycle_surface, span)
                    else {
                        return Ty::Error;
                    };
                    let constructor_surface = canonical_lifecycle.as_deref().unwrap_or(method);
                    let constructor_match = self.lookup_variant_constructor(constructor_surface);
                    if let Some(crate::check::calls::VariantConstructor {
                        owner,
                        expected_params,
                        type_params,
                        ..
                    }) = constructor_match
                    {
                        let type_param_count = type_params.len();
                        let mut inferred_args = Vec::new();
                        while inferred_args.len() < type_param_count {
                            inferred_args.push(Ty::Var(TypeVar::fresh()));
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
                                    let (expr, sp) = arg.expr();
                                    let expected_ty = if subst_map.is_empty() {
                                        param_ty.clone()
                                    } else {
                                        param_ty.substitute_type_params_parallel(&subst_map)
                                    };
                                    self.check_against(expr, sp, &expected_ty);
                                }
                            }
                        }
                        let resolved_args: Vec<Ty> = inferred_args
                            .iter()
                            .map(|ty| self.subst.resolve(ty))
                            .collect();
                        return self.variant_nominal_ty(owner, resolved_args);
                    }
                }
                if !self.module_fn_exports.contains(&key) {
                    // The function is not a `pub` export.  Determine why:
                    //   • no fn_visibility entry → truly unknown symbol
                    //   • fn_visibility entry, access denied → E_VISIBILITY
                    //   • fn_visibility entry, access allowed → `package fn` accessed
                    //     from within the same package; fall through to the success path.
                    if let Some(&vis) = self.fn_visibility.get(&key) {
                        // Materialize owned copies so the &self borrow from fn_def_spans
                        // is released before calling synthesize (&mut self).
                        let decl_module_owned =
                            self.fn_def_spans.get(&key).and_then(|(_, m)| m.clone());
                        let decl_span_owned = self
                            .fn_def_spans
                            .get(&key)
                            .map_or_else(|| span.clone(), |(s, _)| s.clone());
                        let acc_module_owned = self.current_module.clone();
                        let decl_module = decl_module_owned.as_deref();
                        if !self.visibility_access_allowed(
                            decl_module,
                            acc_module_owned.as_deref(),
                            vis,
                        ) {
                            // Access denied — synthesize args for error recovery and reject.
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
                                decl_module.unwrap_or("(root)"),
                                &acc_module_str,
                                decl_span_owned,
                                acc_module_owned,
                            );
                            if let Some(declaration) = self.lookup_declaration(&key) {
                                self.note_declaring_file(&mut err, declaration);
                            }
                            self.errors.push(err);
                            return Ty::Error;
                        }
                        // access_allowed returned true: `package fn` accessible from this
                        // package — fall through to the success path below.
                    } else {
                        // No visibility record: the function is genuinely unknown.
                        for arg in args {
                            let (expr, sp) = arg.expr();
                            self.synthesize(expr, sp);
                        }
                        let kind = if self
                            .resolve_module_type(name.name.as_str(), method)
                            .is_some()
                        {
                            TypeErrorKind::PathKindMismatch
                        } else {
                            TypeErrorKind::PathMemberNotFound
                        };
                        let similar = self.similar_module_members(name.name.as_str(), method);
                        self.report_error_with_suggestions_at(
                            kind,
                            span,
                            method_span,
                            format!("no function `{method}` in module `{name}`"),
                            similar,
                        );
                        return Ty::Error;
                    }
                }
                self.require_unsafe(declaration, &key, span);
                // Call and value-position references share the manifest's
                // canonical member/module capability selection.
                self.reject_wasm_native_only_module_function(name.name.as_str(), method, span);
                if let Some(result) = declaration.and_then(|id| {
                    self.check_documented_callable_call(
                        id,
                        method_span.unwrap_or(span),
                        None,
                        args,
                        span,
                    )
                }) {
                    return result;
                }
                if let Some((declaration, sig)) =
                    declaration.and_then(|id| Some((id, self.fn_sigs.get(&id)?.clone())))
                {
                    self.record_call_edge(&key);
                    self.record_module_qualified_stdlib_call_rewrite_if_any(
                        &canonical_owner,
                        method,
                        span,
                    );
                    self.record_module_qualified_user_call_rewrite_if_any(
                        &canonical_owner,
                        method,
                        span,
                    );
                    let applied_sig = self.apply_instantiated_call_signature_with_assoc(
                        &sig,
                        None,
                        args,
                        span,
                        SignatureArgApplication::FunctionLike {
                            param_names: &sig.param_names,
                            arity_context: "this function".to_string(),
                        },
                        true,
                        Some(GenericCallee::Function { declaration }),
                    );
                    if self.record_generic_wire_codec_rewrite(
                        &key,
                        &applied_sig.params,
                        &applied_sig.return_type,
                        span,
                    ) {
                        return applied_sig.return_type;
                    }
                    if let Some(op) = self.intrinsic_math_generic_op_for_signature(&key) {
                        self.record_method_call_rewrite(
                            span,
                            MethodCallRewrite::GenericMathIntrinsic { op },
                        );
                    }
                    return applied_sig.return_type;
                }
                for arg in args {
                    let (expr, sp) = arg.expr();
                    self.synthesize(expr, sp);
                }
                self.report_error(
                    TypeErrorKind::PathMemberNotFound,
                    span,
                    format!("no function `{method}` in module `{name}`"),
                );
                return Ty::Error;
            }

            // Static method calls on type names: e.g. Point.new(1, 2)
            // Look up "TypeName.method" in fn_sigs (registered by wire types
            // etc.). The surface spelling resolves to its canonical
            // declaration identity first: the wire codec surface
            // registers under `{module}.{Name}.{method}` only, so the bare
            // binding an import published (or an `as`-alias) must consult the
            // canonical key of ITS owner. The surface key remains the lookup
            // for root-canonical (bare) declarations and any non-wire dotted
            // signature registered under its own spelling.
            let canonical_static_owner = self
                .canonical_nominal_name(name.name.as_str())
                .unwrap_or_else(|| name.to_string());
            let static_key = format!("{canonical_static_owner}.{method}");
            // A local value can have the same spelling as a module whose
            // function has this dotted key. Its instance method must reach
            // receiver synthesis and the method-rewrite authority below.
            let static_sig = if receiver_is_binding {
                None
            } else {
                [&canonical_static_owner, name.name.as_str()]
                    .into_iter()
                    .find_map(|owner| {
                        let module = self.defs.module_for_path(owner)?;
                        let declaration = self.fn_in_module(module, Ident::new(method))?;
                        self.fn_sigs.get(&declaration).cloned()
                    })
            };
            if let Some(sig) = static_sig {
                self.check_arity(args, sig.params.len(), &format!("`{static_key}`"), span);
                for (i, arg) in args.iter().enumerate() {
                    if let Some(param_ty) = sig.params.get(i) {
                        let (expr, sp) = arg.expr();
                        self.check_against(expr, sp, &param_ty.ty);
                    }
                }
                let impl_key = format!("{name}::{method}");
                if let Some(declaration) = self.impl_method_declaration_ids.get(&impl_key).copied()
                {
                    let target = CallTarget::ImplMethod(declaration);
                    self.record_method_call_rewrite(
                        span,
                        MethodCallRewrite::RewriteModuleQualifiedToFunction {
                            target: target.clone(),
                            c_symbol: impl_key.clone(),
                        },
                    );
                    self.record_direct_call_target(span, target);
                }
                return sig.return_type;
            }
            // A primitive type name (`bytes.from(v)`) is a type head with no
            // such associated function, not a value receiver.
            // The same applies to compiler namespaces. A missing associated
            // function must not turn the head into an unrelated bare variant.
            if !receiver_is_binding
                && (crate::ty::is_reserved_type_name(name.name.as_str())
                    || self.builtin_call_targets.keys().any(|key| {
                        key.split_once("::")
                            .is_some_and(|(head, _)| head == name.name.as_str())
                    }))
            {
                for arg in args {
                    let (expr, sp) = arg.expr();
                    self.synthesize(expr, sp);
                }
                self.report_error(
                    TypeErrorKind::UndefinedFunction,
                    span,
                    format!("no associated function `{method}` on `{name}`"),
                );
                return Ty::Error;
            }
        }

        let receiver_ty = receiver_ty.unwrap_or_else(|| {
            self.place_base_depth += 1;
            let ty = self.synthesize(&receiver.0, &receiver.1);
            self.place_base_depth -= 1;
            ty
        });
        let receiver_ty = self.subst.resolve(&receiver_ty);
        let receiver_ty = if receiver_ty.is_numeric_literal() {
            self.numeric_operation(&[(&receiver_ty, &receiver.1)], false, span)
        } else {
            receiver_ty
        };
        if !receiver_ty.is_numeric_literal() && self.width_dependent_receiver(&receiver_ty, method)
        {
            return self.defer_numeric_method(
                receiver,
                &receiver_ty,
                method,
                args,
                MethodForm::dot(method_span, explicit_type_args, required_trait),
                span,
            );
        }
        self.dispatch_typed_method(
            receiver,
            receiver_ty,
            required_trait,
            method,
            method_span,
            explicit_type_args,
            args,
            span,
            receiver_transfer_recorded,
        )
    }

    #[allow(
        clippy::too_many_lines,
        clippy::too_many_arguments,
        reason = "dispatches the resolved receiver and its source arguments"
    )]
    pub(in crate::check) fn dispatch_typed_method(
        &mut self,
        receiver: &Spanned<Expr>,
        receiver_ty: Ty,
        required_trait: Option<crate::DefId>,
        method: &str,
        method_span: Option<&Span>,
        explicit_type_args: Option<&[Spanned<TypeExpr>]>,
        args: &[CallArg],
        span: &Span,
        receiver_transfer_recorded: &mut bool,
    ) -> Ty {
        let name = Symbol::intern(method);
        if self.dispatch.blanket_traits(name).next().is_none() {
            return self.dispatch_own_method(
                receiver,
                receiver_ty,
                required_trait,
                method,
                method_span,
                explicit_type_args,
                args,
                span,
                receiver_transfer_recorded,
            );
        }
        // A literal stays open: the call's result can still fix its width.
        let resolved = self.normalize_preserving_aliases(&receiver_ty);
        let mut blanket = self.blanket_methods(&resolved, name, required_trait);
        if !blanket.is_empty() {
            let settled = self.method_receiver_type(&resolved, method, span);
            let own = self.own_trait_methods(&settled, method, required_trait);
            let mut methods: Vec<_> = blanket
                .iter()
                .map(|(trait_id, declaration, _)| (*trait_id, *declaration))
                .collect();
            methods.extend(
                own.iter()
                    .filter(|own| !blanket.iter().any(|(trait_id, ..)| *trait_id == own.0)),
            );
            self.prefer_visible_traits(&mut methods);
            if !own.is_empty() && methods.len() > 1 {
                self.synthesize_call_arguments(args);
                self.report_ambiguous_method(&resolved, method, &methods, span);
                return Ty::Error;
            }
            blanket
                .retain(|(_, declaration, _)| methods.iter().any(|(_, kept)| kept == declaration));
        }
        // The type's own surface, its built-in methods included, comes first.
        let errors = self.errors.len();
        let result = self.dispatch_own_method(
            receiver,
            receiver_ty.clone(),
            required_trait,
            method,
            method_span,
            explicit_type_args,
            args,
            span,
            receiver_transfer_recorded,
        );
        let missing = self.errors[errors..]
            .iter()
            .any(|error| error.kind == TypeErrorKind::UndefinedMethod && error.span == *span);
        if !missing {
            return result;
        }
        if blanket.is_empty() {
            if let Some((refusal, help)) = self.conditional_method_refusal(&resolved, method) {
                self.errors.truncate(errors);
                self.report_error_with_suggestions(
                    TypeErrorKind::BoundsNotSatisfied,
                    span,
                    refusal,
                    vec![help],
                );
            } else if !resolved.is_structural_impl_receiver() {
                let help = self.unimported_trait_methods(&resolved, method);
                if let Some(error) = self.errors.get_mut(errors) {
                    for line in help {
                        if !error.suggestions.contains(&line) {
                            error.suggestions.push(line);
                        }
                    }
                }
            }
            return result;
        }
        self.errors.truncate(errors);
        if let [(trait_id, declaration, impl_arguments)] = blanket.as_slice() {
            return self
                .call_trait_impl_method(
                    (&resolved, &resolved),
                    (*trait_id, *declaration, impl_arguments),
                    method,
                    explicit_type_args,
                    args,
                    span,
                )
                .unwrap_or(Ty::Error);
        }
        let methods: Vec<_> = blanket
            .iter()
            .map(|(trait_id, declaration, _)| (*trait_id, *declaration))
            .collect();
        self.report_ambiguous_method(&resolved, method, &methods, span);
        Ty::Error
    }

    /// The methods blanket impls give `receiver` under this name. A dot call
    /// sees only the traits in its file's reach, as on a tuple.
    pub(in crate::check) fn blanket_methods(
        &mut self,
        receiver: &Ty,
        name: Symbol,
        required_trait: Option<crate::DefId>,
    ) -> Vec<(crate::DefId, crate::DefId, Vec<Ty>)> {
        use crate::check::dispatch_table::MethodSelection;
        let mut traits: Vec<_> = self
            .dispatch
            .blanket_traits(name)
            .filter(|trait_id| {
                required_trait.map_or_else(
                    || self.trait_in_reach(*trait_id),
                    |required| required == *trait_id,
                )
            })
            .collect();
        traits.sort_unstable();
        traits.dedup();
        traits
            .into_iter()
            .filter_map(|trait_id| {
                match self.select_trait_method_by_name(receiver, trait_id, name.as_str()) {
                    MethodSelection::Unique(_, declaration, Some(arguments)) => {
                        Some((trait_id, declaration, arguments))
                    }
                    _ => None,
                }
            })
            .collect()
    }

    /// The trait methods of this name that impls for the receiver's own type
    /// give it; none when an inherent method answers first.
    fn own_trait_methods(
        &mut self,
        receiver: &Ty,
        method: &str,
        required_trait: Option<crate::DefId>,
    ) -> Vec<(crate::DefId, crate::DefId)> {
        use crate::check::dispatch_table::{MethodOwner, MethodSelection};
        if required_trait.is_some() {
            return Vec::new();
        }
        match self.select_method(receiver, method) {
            MethodSelection::Unique(MethodOwner::Trait(trait_id), declaration, _) => {
                vec![(trait_id, declaration)]
            }
            MethodSelection::Ambiguous(methods) => methods,
            MethodSelection::Unique(MethodOwner::Inherent, ..) => Vec::new(),
            MethodSelection::Missing => {
                match self.select_primitive_trait_method(receiver, method, None) {
                    Ok(Some((trait_id, signature, _))) => signature
                        .impl_method
                        .map(|origin| (trait_id, origin.declaration))
                        .into_iter()
                        .collect(),
                    Ok(None) => Vec::new(),
                    Err(methods) => methods,
                }
            }
        }
    }

    #[allow(
        clippy::too_many_lines,
        clippy::too_many_arguments,
        reason = "dispatches the resolved receiver and its source arguments"
    )]
    fn dispatch_own_method(
        &mut self,
        receiver: &Spanned<Expr>,
        receiver_ty: Ty,
        required_trait: Option<crate::DefId>,
        method: &str,
        method_span: Option<&Span>,
        explicit_type_args: Option<&[Spanned<TypeExpr>]>,
        args: &[CallArg],
        span: &Span,
        receiver_transfer_recorded: &mut bool,
    ) -> Ty {
        let dispatch_receiver = self.method_receiver_type(&receiver_ty, method, span);
        // Resolve projections before lookup without erasing an alias's own impl.
        let resolved = self.project_assoc_types(&dispatch_receiver);
        let resolved = self
            .register_projection_bound_subject(&resolved)
            .map_or(resolved, Ty::param);
        let target = self.method_alias_target(&resolved, method, required_trait);
        // An open literal must keep its inference variable, so only an alias
        // replaces the receiver that the impl lookups below see.
        let impl_receiver = target.clone().unwrap_or_else(|| receiver_ty.clone());
        let resolved = target.unwrap_or(resolved);
        if required_trait.is_some() && Self::canonical_primitive_or_builtin_key(&resolved).is_some()
        {
            if let Some(result) = self.dispatch_primitive_trait_with_types(
                &impl_receiver,
                method,
                required_trait,
                explicit_type_args,
                args,
                span,
            ) {
                return result;
            }
        }
        if let Some(result) =
            self.check_actor_delivery_method(receiver, &resolved, method, args, span)
        {
            return result;
        }

        if let Ty::Named {
            head: crate::TypeHead::Builtin(builtin),
            args: types,
        } = &resolved
        {
            let operation = match (builtin, method, types.as_slice()) {
                (BuiltinType::Children, "len", [_]) => Some((crate::ChildrenOp::Len, Ty::I64)),
                (BuiltinType::StartKeys, "retry", [member]) => {
                    self.mark_expr_moved(&receiver.0, &receiver.1);
                    self.mark_body_suspends("supervised member retry", span);
                    Some((crate::ChildrenOp::Retry, Ty::start_result(member.clone())))
                }
                _ => None,
            };
            if let Some((operation, result)) = operation {
                self.check_arity(args, 0, method, span);
                self.children_sites
                    .insert(SpanKey::in_module(span, self.current_module_idx), operation);
                self.record_construct_call(span);
                return result;
            }
        }
        self.reject_wasm_native_method(&resolved, method, span);
        // Structural clone admission is member-wise for tuples and built-in
        // value enums and ranges. Collection clones keep their runtime rewrites,
        // but pass through the same affine/member gate first.
        if method == "clone"
            && args.is_empty()
            && matches!(
                &resolved,
                Ty::Tuple(_)
                    | Ty::Array(_, _)
                    | Ty::GenericCallable { .. }
                    | Ty::Function { .. }
                    | Ty::Closure { .. }
                    | Ty::Named {
                        head: crate::TypeHead::Builtin(_) | crate::TypeHead::Actor(_),
                        ..
                    }
            )
        {
            let is_structural_value = matches!(
                &resolved,
                Ty::Tuple(_)
                    | Ty::Array(_, _)
                    | Ty::GenericCallable { .. }
                    | Ty::Function { .. }
                    | Ty::Closure { .. }
                    | Ty::Named {
                        head: crate::TypeHead::Builtin(
                            BuiltinType::Option | BuiltinType::Result | BuiltinType::Range,
                        ),
                        ..
                    }
            );
            if resolved.has_inference_var()
                && matches!(
                    &resolved,
                    Ty::Named {
                        head: crate::TypeHead::Builtin(BuiltinType::Vec | BuiltinType::HashMap),
                        ..
                    }
                )
            {
                self.deferred_builtin_clone_admission
                    .entry(SpanKey::in_module(span, self.current_module_idx))
                    .or_insert_with(|| DeferredBuiltinCloneAdmission {
                        span: span.clone(),
                        receiver_ty: resolved.clone(),
                        source_module: self.current_module.clone(),
                    });
            }
            if let Some(blocker) = self.structural_clone_blocker(&resolved) {
                let receiver_name = resolved.user_facing().to_string();
                let rejected = match blocker {
                    CloneCapabilityBlocker::Affine {
                        type_name,
                        marker,
                        member,
                    } => {
                        self.report_affine_record_clone_error(
                            &receiver_name,
                            &type_name,
                            marker,
                            &member,
                            span,
                        );
                        true
                    }
                    CloneCapabilityBlocker::Opaque { type_name, member } if is_structural_value => {
                        self.report_error(
                            TypeErrorKind::NotCloneable,
                            span,
                            format!(
                                "type `{receiver_name}` cannot be cloned because member `{member}` \
                                 contains opaque value `{type_name}`"
                            ),
                        );
                        true
                    }
                    CloneCapabilityBlocker::Missing { member, member_ty }
                        if is_structural_value =>
                    {
                        self.report_error(
                            TypeErrorKind::NotCloneable,
                            span,
                            format!(
                                "type `{receiver_name}` cannot be cloned because member `{member}` \
                                 of type `{}` has no Clone capability",
                                member_ty.user_facing()
                            ),
                        );
                        true
                    }
                    CloneCapabilityBlocker::Opaque { .. }
                    | CloneCapabilityBlocker::Missing { .. } => false,
                };
                if rejected {
                    return Ty::Error;
                }
            }
            if is_structural_value {
                self.require_value_clone(&resolved, span);
                self.record_method_call_rewrite(
                    span,
                    MethodCallRewrite::RecordCloneInplace {
                        record_name: resolved.user_facing().to_string(),
                    },
                );
                return resolved;
            }
        }

        // A trait impl on one of these is reached through the declared-method
        // arm, once the type's own methods have had their say.
        let own_method = match resolved.head().and_then(crate::TypeHead::builtin) {
            Some(BuiltinType::Rc) => RC_METHODS.contains(&method),
            Some(BuiltinType::Weak) => WEAK_METHODS.contains(&method),
            _ => false,
        };
        let trait_method = match resolved.head().and_then(crate::TypeHead::builtin) {
            Some(BuiltinType::Rc | BuiltinType::Weak) => {
                required_trait.is_some()
                    || !own_method
                        && matches!(
                            self.select_method(&resolved, method),
                            crate::check::dispatch_table::MethodSelection::Ambiguous(_)
                                | crate::check::dispatch_table::MethodSelection::Unique(
                                    crate::check::dispatch_table::MethodOwner::Trait(_),
                                    ..
                                )
                        )
            }
            _ => false,
        };
        match (&resolved, method) {
            (Ty::Array(_, _), "len") => {
                self.check_arity(args, 0, "fixed array len", span);
                self.record_runtime_method_family_rewrite(
                    span,
                    crate::RuntimeCallFamily::Array(crate::runtime_call::ArrayValueOp::Len),
                );
                Ty::I64
            }
            (
                Ty::Named {
                    head: crate::TypeHead::Builtin(BuiltinType::Vec),
                    args: type_args,
                },
                "iter",
            ) if type_args.first().is_some_and(|ty| {
                // A direct loop over affine callables borrows the vector's
                // slots. No independent iterator escapes to own a snapshot.
                let loan = self.direct_for_iterable.as_ref()
                    == Some(&SpanKey::in_module(span, self.current_module_idx))
                    && self.subst.resolve(ty).callable_signature().is_some()
                    && self.vec_iteration_element_mode(ty, span)
                        == Some(crate::check::types::VecIterationMode::Borrow);
                !loan && self.reject_vec_snapshot(method, ty, span)
            }) =>
            {
                Ty::Error
            }
            // Vec methods
            (
                Ty::Named {
                    head: crate::TypeHead::Builtin(BuiltinType::Vec),
                    args: type_args,
                    ..
                },
                _,
            ) if !matches!(method, "iter" | "into_iter") => {
                self.check_vec_method(type_args, &receiver_ty, &resolved, method, args, span)
            }
            // HashMap methods
            (
                Ty::Named {
                    head: crate::TypeHead::Builtin(BuiltinType::HashMap),
                    args: type_args,
                    ..
                },
                _,
            ) => self.check_hashmap_method(receiver, type_args, method, args, span),
            // HashSet methods
            (
                Ty::Named {
                    head: crate::TypeHead::Builtin(BuiltinType::HashSet),
                    args: type_args,
                    ..
                },
                _,
            ) => {
                // Preserve the receiver's original inference vars so a later non-literal insert
                // can refine an earlier open literal element before we validate lowerability.
                let original_type_args = match &receiver_ty {
                    Ty::Named {
                        head: crate::TypeHead::Builtin(BuiltinType::HashSet),
                        args,
                        ..
                    } => args.as_slice(),
                    _ => type_args,
                };
                self.check_hashset_method(receiver, original_type_args, method, args, span)
            }
            // Rc<T> methods
            (
                Ty::Named {
                    head: crate::TypeHead::Builtin(BuiltinType::Rc),
                    args: type_args,
                    ..
                },
                _,
            ) if !trait_method => self.check_rc_method(type_args, method, args, span),
            // Weak<T> methods
            (
                Ty::Named {
                    head: crate::TypeHead::Builtin(BuiltinType::Weak),
                    args: type_args,
                    ..
                },
                _,
            ) if !trait_method => self.check_weak_method(type_args, method, args, span),
            // instant receiver methods (`.elapsed()`, `.duration_since()`) are
            // declared in the `impl instant` block in `std/builtins.hew` with
            // monomorphic `#[extern_symbol(hew_instant_*)]` annotations, mirroring
            // the `Ty::Duration` arm below. `instant` is i64-backed at the MIR
            // boundary, so the receiver lowers as a bare `i64` nanos timestamp.
            (
                Ty::Named {
                    head: crate::TypeHead::Builtin(BuiltinType::Instant),
                    ..
                },
                _,
            ) => {
                if let Some(ret_ty) = self.dispatch_monomorphic_extern_symbol_method(
                    "instant",
                    &[],
                    method,
                    args,
                    span,
                    &receiver_ty,
                ) {
                    return ret_ty;
                }
                for arg in args {
                    let (expr, sp) = arg.expr();
                    self.synthesize(expr, sp);
                }
                self.report_error(
                    TypeErrorKind::UndefinedMethod,
                    span,
                    format!("no method `{method}` on `instant`"),
                );
                Ty::Error
            }
            // bytes methods are declared in `std/io.hew` with monomorphic
            // `#[extern_symbol]` annotations over the current Vec<i32>-backed
            // bytes ABI.
            (Ty::Bytes, _) => {
                if let Some(ret_ty) = self.dispatch_monomorphic_extern_symbol_method(
                    "bytes",
                    &[],
                    method,
                    args,
                    span,
                    &Ty::Bytes,
                ) {
                    return ret_ty;
                }
                self.check_primitive_receiver_method_fallback(
                    &Ty::Bytes,
                    "`bytes`",
                    method,
                    args,
                    span,
                )
            }
            // Duration methods use the same source-body fallback as other
            // primitives after checking declarative runtime operations.
            (Ty::Duration, _) => {
                if let Some(ret_ty) = self.dispatch_monomorphic_extern_symbol_method(
                    "duration",
                    &[],
                    method,
                    args,
                    span,
                    &Ty::Duration,
                ) {
                    return ret_ty;
                }
                self.check_primitive_receiver_method_fallback(
                    &Ty::Duration,
                    "`duration`",
                    method,
                    args,
                    span,
                )
            }
            (Ty::Char, _) => {
                if let Some(result) = self.dispatch_monomorphic_extern_symbol_method(
                    "char",
                    &[],
                    method,
                    args,
                    span,
                    &Ty::Char,
                ) {
                    return result;
                }
                self.check_primitive_receiver_method_fallback(&Ty::Char, "char", method, args, span)
            }
            (resolved, "try_to_char") if resolved.is_integer() => {
                if receiver_ty.is_numeric_literal() {
                    self.require_integer_class(&receiver_ty, &receiver.1);
                    return self.defer_numeric_method(
                        receiver,
                        &receiver_ty,
                        method,
                        args,
                        MethodForm::dot(method_span, explicit_type_args, required_trait),
                        span,
                    );
                }
                let name =
                    Self::dispatch_primitive_pattern_name(resolved).expect("integer receiver");
                if let Some(result) = self.dispatch_monomorphic_extern_symbol_method(
                    name,
                    &[],
                    method,
                    args,
                    span,
                    resolved,
                ) {
                    return result;
                }
                self.check_primitive_receiver_method_fallback(resolved, name, method, args, span)
            }
            // Exact fallible numeric conversion: `.try_to_<W>() -> Option<W>`.
            (resolved, method) if resolved.is_numeric() && method.starts_with("try_to_") => {
                let suffix = &method["try_to_".len()..];
                let target_opt: Option<Ty> = match suffix {
                    "i8" => Some(Ty::I8),
                    "i16" => Some(Ty::I16),
                    "i32" => Some(Ty::I32),
                    "i64" => Some(Ty::I64),
                    "isize" => Some(Ty::Isize),
                    "u8" => Some(Ty::U8),
                    "u16" => Some(Ty::U16),
                    "u32" => Some(Ty::U32),
                    "u64" => Some(Ty::U64),
                    "usize" => Some(Ty::Usize),
                    "f32" => Some(Ty::F32),
                    "f64" => Some(Ty::F64),
                    _ => None,
                };
                if let Some(target) = target_opt {
                    if !self.check_arity(args, 0, method, span) {
                        for arg in args {
                            let (expr, sp) = arg.expr();
                            self.synthesize(expr, sp);
                        }
                        return Ty::Error;
                    }
                    self.try_width_casts.insert(
                        SpanKey::in_module(span, self.current_module_idx),
                        (receiver_ty.clone(), target.clone()),
                    );
                    Ty::option(target)
                } else if receiver_ty.is_numeric_literal() {
                    // Name the receiver's settled width in the refusal.
                    self.defer_numeric_method(
                        receiver,
                        &receiver_ty,
                        method,
                        args,
                        MethodForm::dot(method_span, explicit_type_args, required_trait),
                        span,
                    )
                } else {
                    for arg in args {
                        let (expr, sp) = arg.expr();
                        self.synthesize(expr, sp);
                    }
                    let receiver_name = resolved.user_facing();
                    self.report_error(
                        TypeErrorKind::UndefinedMethod,
                        span,
                        format!(
                            "no method `{method}` on `{receiver_name}`; supported targets: \
                             i8, i16, i32, i64, isize, u8, u16, u32, u64, usize, f32, f64",
                        ),
                    );
                    Ty::Error
                }
            }
            // Explicit-wrap width reinterpretation: `.wrapping_as_<W>() -> W`.
            //
            // Admitted for all integer-to-integer pairs (any width, any sign).
            // Truncates / sign-extends / zero-extends bits per LLVM trunc/sext/zext.
            //
            // Guard: `wrapping_as_` must be checked BEFORE the arithmetic `wrapping_*`
            // arm so the suffix "as_<W>" does not fall through to the op-name matcher.
            (resolved, method) if resolved.is_integer() && method.starts_with("wrapping_as_") => {
                self.require_integer_class(&receiver_ty, &receiver.1);
                let suffix = &method["wrapping_as_".len()..];
                let target_opt: Option<Ty> = match suffix {
                    "i8" => Some(Ty::I8),
                    "i16" => Some(Ty::I16),
                    "i32" => Some(Ty::I32),
                    "i64" => Some(Ty::I64),
                    "isize" => Some(Ty::Isize),
                    "u8" => Some(Ty::U8),
                    "u16" => Some(Ty::U16),
                    "u32" => Some(Ty::U32),
                    "u64" => Some(Ty::U64),
                    "usize" => Some(Ty::Usize),
                    _ => None,
                };
                if let Some(target) = target_opt {
                    if !self.check_arity(args, 0, method, span) {
                        for arg in args {
                            let (expr, sp) = arg.expr();
                            self.synthesize(expr, sp);
                        }
                        return Ty::Error;
                    }
                    self.width_casts.insert(
                        SpanKey::in_module(span, self.current_module_idx),
                        (receiver_ty.clone(), target.clone(), WidthCastKind::Wrapping),
                    );
                    target
                } else if receiver_ty.is_numeric_literal() {
                    // Name the receiver's settled width in the refusal.
                    self.defer_numeric_method(
                        receiver,
                        &receiver_ty,
                        method,
                        args,
                        MethodForm::dot(method_span, explicit_type_args, required_trait),
                        span,
                    )
                } else {
                    for arg in args {
                        let (expr, sp) = arg.expr();
                        self.synthesize(expr, sp);
                    }
                    let receiver_name = resolved.user_facing();
                    self.report_error(
                        TypeErrorKind::UndefinedMethod,
                        span,
                        format!(
                            "no method `{method}` on `{receiver_name}`; supported targets: \
                             i8, i16, i32, i64, isize, u8, u16, u32, u64, usize",
                        ),
                    );
                    Ty::Error
                }
            }
            // Saturating-clamp width conversion: `.saturating_as_<W>() -> W`.
            //
            // Admitted for all integer-to-integer pairs (any width, any sign).
            // Returns W::MAX on positive overflow, W::MIN on negative overflow.
            //
            // Guard: `saturating_as_` must be checked BEFORE the arithmetic `saturating_*`
            // arm so the suffix "as_<W>" does not fall through to the op-name matcher.
            (resolved, method) if resolved.is_integer() && method.starts_with("saturating_as_") => {
                self.require_integer_class(&receiver_ty, &receiver.1);
                let suffix = &method["saturating_as_".len()..];
                let target_opt: Option<Ty> = match suffix {
                    "i8" => Some(Ty::I8),
                    "i16" => Some(Ty::I16),
                    "i32" => Some(Ty::I32),
                    "i64" => Some(Ty::I64),
                    "isize" => Some(Ty::Isize),
                    "u8" => Some(Ty::U8),
                    "u16" => Some(Ty::U16),
                    "u32" => Some(Ty::U32),
                    "u64" => Some(Ty::U64),
                    "usize" => Some(Ty::Usize),
                    _ => None,
                };
                if let Some(target) = target_opt {
                    if !self.check_arity(args, 0, method, span) {
                        for arg in args {
                            let (expr, sp) = arg.expr();
                            self.synthesize(expr, sp);
                        }
                        return Ty::Error;
                    }
                    self.width_casts.insert(
                        SpanKey::in_module(span, self.current_module_idx),
                        (
                            receiver_ty.clone(),
                            target.clone(),
                            WidthCastKind::Saturating,
                        ),
                    );
                    target
                } else if receiver_ty.is_numeric_literal() {
                    // Name the receiver's settled width in the refusal.
                    self.defer_numeric_method(
                        receiver,
                        &receiver_ty,
                        method,
                        args,
                        MethodForm::dot(method_span, explicit_type_args, required_trait),
                        span,
                    )
                } else {
                    for arg in args {
                        let (expr, sp) = arg.expr();
                        self.synthesize(expr, sp);
                    }
                    let receiver_name = resolved.user_facing();
                    self.report_error(
                        TypeErrorKind::UndefinedMethod,
                        span,
                        format!(
                            "no method `{method}` on `{receiver_name}`; supported targets: \
                             i8, i16, i32, i64, isize, u8, u16, u32, u64, usize",
                        ),
                    );
                    Ty::Error
                }
            }
            // `f64` bit/classification methods. `abs` reuses the existing
            // `MathIntrinsic::AbsF64` family (the same `llvm.fabs` `math.abs`
            // already calls); the rest are new `RuntimeCallFamily::FloatMethod`
            // rows. Scoped to `f64`: `RuntimeValueKind` has no `F32` kind yet.
            (resolved, method)
                if resolved.materialize_literal_defaults() == Ty::F64
                    && matches!(
                        method,
                        "to_bits"
                            | "is_nan"
                            | "is_finite"
                            | "is_infinite"
                            | "is_sign_negative"
                            | "abs"
                    ) =>
            {
                if receiver_ty.is_numeric_literal() {
                    return self.defer_numeric_method(
                        receiver,
                        &receiver_ty,
                        method,
                        args,
                        MethodForm::dot(method_span, explicit_type_args, required_trait),
                        span,
                    );
                }
                for arg in args {
                    let (expr, sp) = arg.expr();
                    self.synthesize(expr, sp);
                }
                self.check_arity(args, 0, &format!("`{method}`"), span);
                let (family, ret_ty) = match method {
                    "to_bits" => (
                        crate::runtime_call::RuntimeCallFamily::FloatMethod(FloatMethodOp::ToBits),
                        Ty::U64,
                    ),
                    "is_nan" => (
                        crate::runtime_call::RuntimeCallFamily::FloatMethod(FloatMethodOp::IsNan),
                        Ty::Bool,
                    ),
                    "is_finite" => (
                        crate::runtime_call::RuntimeCallFamily::FloatMethod(
                            FloatMethodOp::IsFinite,
                        ),
                        Ty::Bool,
                    ),
                    "is_infinite" => (
                        crate::runtime_call::RuntimeCallFamily::FloatMethod(
                            FloatMethodOp::IsInfinite,
                        ),
                        Ty::Bool,
                    ),
                    "is_sign_negative" => (
                        crate::runtime_call::RuntimeCallFamily::FloatMethod(
                            FloatMethodOp::IsSignNegative,
                        ),
                        Ty::Bool,
                    ),
                    "abs" => (
                        crate::runtime_call::RuntimeCallFamily::MathIntrinsic(
                            crate::runtime_call::MathIntrinsic::AbsF64,
                        ),
                        Ty::F64,
                    ),
                    _ => unreachable!("method matched the guard above"),
                };
                self.record_runtime_method_family_rewrite(span, family);
                ret_ty
            }
            // Integer bit-manipulation methods: each lowers to one LLVM
            // intrinsic (ctpop/ctlz/cttz/bswap/bitreverse/fshl/fshr) carried
            // as `RuntimeCallFamily::IntMethod`, at every integer width Hew
            // has. The selected width identifies the intrinsic; a method returning
            // the receiver's width keeps its inference identity.
            (resolved, method)
                if resolved.is_integer()
                    && matches!(
                        method,
                        "count_ones"
                            | "count_zeros"
                            | "leading_zeros"
                            | "trailing_zeros"
                            | "swap_bytes"
                            | "reverse_bits"
                            | "rotate_left"
                            | "rotate_right"
                    ) =>
            {
                self.require_integer_class(&receiver_ty, &receiver.1);
                let Some(width) = int_method_width(resolved) else {
                    for arg in args {
                        let (expr, sp) = arg.expr();
                        self.synthesize(expr, sp);
                    }
                    self.report_error(
                        TypeErrorKind::UndefinedMethod,
                        span,
                        format!(
                            "no method `{method}` on `{}`; bit-manipulation methods need a \
                             concrete integer width",
                            resolved.user_facing()
                        ),
                    );
                    return Ty::Error;
                };
                let op = match method {
                    "count_ones" => IntBitOp::CountOnes,
                    "count_zeros" => IntBitOp::CountZeros,
                    "leading_zeros" => IntBitOp::LeadingZeros,
                    "trailing_zeros" => IntBitOp::TrailingZeros,
                    "swap_bytes" => IntBitOp::SwapBytes,
                    "reverse_bits" => IntBitOp::ReverseBits,
                    "rotate_left" => IntBitOp::RotateLeft,
                    "rotate_right" => IntBitOp::RotateRight,
                    _ => unreachable!("method matched the guard above"),
                };
                let is_rotate = matches!(op, IntBitOp::RotateLeft | IntBitOp::RotateRight);
                self.check_arity(args, usize::from(is_rotate), &format!("`{method}`"), span);
                if is_rotate {
                    if let Some(arg) = args.first() {
                        let (expr, sp) = arg.expr();
                        self.check_against(expr, sp, &Ty::U32);
                    }
                } else {
                    for arg in args {
                        let (expr, sp) = arg.expr();
                        self.synthesize(expr, sp);
                    }
                }
                let ret_ty = match op {
                    IntBitOp::CountOnes
                    | IntBitOp::CountZeros
                    | IntBitOp::LeadingZeros
                    | IntBitOp::TrailingZeros => Ty::U32,
                    IntBitOp::SwapBytes
                    | IntBitOp::ReverseBits
                    | IntBitOp::RotateLeft
                    | IntBitOp::RotateRight => self.integer_result(&receiver_ty),
                };
                self.record_numeric_runtime_rewrite(
                    &receiver_ty,
                    span,
                    crate::runtime_call::RuntimeCallFamily::IntMethod(op, width),
                );
                ret_ty
            }
            // Numeric opt-out arithmetic methods: .wrapping_*, .checked_*, .saturating_*
            // for every integer width. Floats are excluded (is_integer() ≠ is_numeric()).
            // Only add/sub/mul are in scope here; div/mod/shift are separate slices.
            // Every one of these rewrites to `RuntimeCallFamily::IntArith`:
            // wrapping is a plain, non-trapping LLVM add/sub/mul; saturating add/sub
            // is `llvm.{s,u}{add,sub}.sat`; saturating multiply is built from
            // `llvm.{s,u}mul.with.overflow` plus a saturating select (no direct
            // LLVM intrinsic exists for it); checked add/sub/mul is the matching
            // `.with.overflow` intrinsic delivered as `Option<T>`.
            //
            // Note: `.wrapping_as_<W>` and `.saturating_as_<W>` (width-conversion
            // family) are handled by the arms above; those arms must appear first so
            // the `_as_` suffix does not reach this arm's op-name matcher.
            (resolved, method)
                if resolved.is_integer()
                    && (method.starts_with("wrapping_")
                        || method.starts_with("checked_")
                        || method.starts_with("saturating_")) =>
            {
                self.require_integer_class(&receiver_ty, &receiver.1);
                let is_wrapping = method.starts_with("wrapping_");
                let is_checked = method.starts_with("checked_");
                let op_name = if is_wrapping {
                    &method["wrapping_".len()..]
                } else if is_checked {
                    &method["checked_".len()..]
                } else {
                    &method["saturating_".len()..]
                };
                let kind = match (is_wrapping, is_checked, op_name) {
                    (true, _, "add") => Some(IntArithKind::WrappingAdd),
                    (true, _, "sub") => Some(IntArithKind::WrappingSub),
                    (true, _, "mul") => Some(IntArithKind::WrappingMul),
                    (false, false, "add") => Some(IntArithKind::SaturatingAdd),
                    (false, false, "sub") => Some(IntArithKind::SaturatingSub),
                    (false, false, "mul") => Some(IntArithKind::SaturatingMul),
                    (false, true, "add") => Some(IntArithKind::CheckedAdd),
                    (false, true, "sub") => Some(IntArithKind::CheckedSub),
                    (false, true, "mul") => Some(IntArithKind::CheckedMul),
                    _ => None,
                };
                // Name the receiver's settled width in the refusal.
                if kind.is_none() && receiver_ty.is_numeric_literal() {
                    return self.defer_numeric_method(
                        receiver,
                        &receiver_ty,
                        method,
                        args,
                        MethodForm::dot(method_span, explicit_type_args, required_trait),
                        span,
                    );
                }
                let (Some(kind), Some(width)) = (kind, int_method_width(resolved)) else {
                    for arg in args {
                        let (expr, sp) = arg.expr();
                        self.synthesize(expr, sp);
                    }
                    let reason = if kind.is_none() {
                        "only add, sub, mul are supported in this family".to_string()
                    } else {
                        "needs a concrete integer width".to_string()
                    };
                    self.report_error(
                        TypeErrorKind::UndefinedMethod,
                        span,
                        format!(
                            "no method `{method}` on `{}`; {reason}",
                            resolved.user_facing()
                        ),
                    );
                    return Ty::Error;
                };
                self.check_arity(args, 1, &format!("`{method}`"), span);
                let operand_ty = self.integer_result(&receiver_ty);
                if let Some(arg) = args.first() {
                    let (expr, sp) = arg.expr();
                    self.check_against(expr, sp, &operand_ty);
                }
                self.record_numeric_runtime_rewrite(
                    &receiver_ty,
                    span,
                    crate::runtime_call::RuntimeCallFamily::IntArith(kind, width),
                );
                if is_checked {
                    Ty::option(operand_ty)
                } else {
                    operand_ty
                }
            }
            // Local actor-reference methods first check the concrete reference
            // type's own impl, then fall through to actor receive-fn dispatch.
            //
            // Named receive handlers share one actor dispatch path.
            (resolved, _) if resolved.as_local_actor_ref().is_some() => {
                let actor_ref_builtin = crate::BuiltinType::ActorHandle;
                // A user handler named `send` is actor dispatch; otherwise
                // `send` resolves through the reference type's own method.
                let has_user_send_handler = method == "send"
                    && matches!(resolved.as_local_actor_ref(), Some(Ty::Named { head, .. })
                        if self.actor_member(*head, method, crate::DeclarationKind::ActorReceive).is_some());
                // Only an authored `receive fn send` admits this call; reject a
                // missing handler here before HIR needs a dispatch target.
                if method == "send"
                    && !has_user_send_handler
                    && !self.checking_canonical_stdlib_source("std.builtins")
                {
                    for arg in args {
                        let (expr, sp) = arg.expr();
                        self.synthesize(expr, sp);
                    }
                    let actor_hint = resolved
                        .as_local_actor_ref()
                        .and_then(|inner| {
                            if let Ty::Named { head, .. } = inner {
                                Some(head.registry_key().to_string())
                            } else {
                                None
                            }
                        })
                        .unwrap_or_else(|| "this actor".to_string());
                    self.report_error(
                        TypeErrorKind::UndefinedMethod,
                        span,
                        format!(
                            "no `send` handler on `{actor_hint}` — declare \
                             `receive fn send(...)` to accept it, or call a \
                             named handler: `ref.method_name(payload)`"
                        ),
                    );
                    return Ty::Error;
                }
                // Try the actor handle's own methods first.
                if !has_user_send_handler {
                    if let Ty::Named {
                        args: receiver_args,
                        ..
                    } = resolved
                    {
                        if let Some(sig) = self.lookup_named_method_sig(
                            crate::TypeHead::Builtin(actor_ref_builtin),
                            receiver_args,
                            method,
                        ) {
                            let applied_sig = self.apply_instantiated_call_signature_with_assoc(
                                &sig,
                                None,
                                args,
                                span,
                                SignatureArgApplication::PositionalOnly {
                                    arity_context: format!("method `{method}`"),
                                },
                                true,
                                Some(GenericCallee::Method {
                                    declaration: None,
                                    type_name: actor_ref_builtin.canonical_name(),
                                    method,
                                    receiver: crate::check::types::MethodReceiver::TypeArguments(
                                        receiver_args,
                                    ),
                                }),
                            );
                            if method == "send"
                                && !self.checking_canonical_stdlib_source("std.builtins")
                            {
                                self.enforce_actor_method_send_args(args);
                            }
                            return applied_sig.return_type;
                        }
                    }
                }
                // Fall through to actor receive-fn dispatch on the inner type.
                let inner = resolved.as_local_actor_ref().unwrap();
                if let Ty::Named {
                    head,
                    args: actor_type_args,
                } = inner
                {
                    let handler =
                        self.actor_member(*head, method, crate::DeclarationKind::ActorReceive);
                    // A private actor `fn` has no mailbox-handler shape; MIR has
                    // no `ActorHandlerLayout` row for it. Refuse it here,
                    // fail-closed.
                    if handler.is_none()
                        && self
                            .actor_member(*head, method, crate::DeclarationKind::ActorMethod)
                            .is_some()
                    {
                        for arg in args {
                            let (expr, sp) = arg.expr();
                            self.synthesize(expr, sp);
                        }
                        self.report_error(
                            TypeErrorKind::UndefinedMethod,
                            span,
                            format!(
                                "`{method}` is an internal actor method, not a message \
                                 handler — declare it `receive fn` to expose it"
                            ),
                        );
                        return Ty::Error;
                    }
                    let actor_identity = head
                        .nominal()
                        .map(|actor| self.defs.path(actor.declaration()).to_string());
                    if let (Some(handler), Some(actor_identity)) = (handler, actor_identity) {
                        if let Some(sig) = self.selected_method_sig(inner, handler) {
                            // Route through the one application authority rather
                            // than checking args against `sig.params` directly: a
                            // generic `receive fn keep<T>(..)` needs its type
                            // parameters freshened and inferred from the arguments,
                            // and its instantiation recorded so structural-equality
                            // obligations raised in the handler body are discharged.
                            // Without both, a generic handler reports `expected T`
                            // at every call site.
                            let applied_sig = self.apply_instantiated_call_signature_with_assoc(
                                &sig,
                                None,
                                args,
                                span,
                                SignatureArgApplication::FunctionLike {
                                    param_names: &sig.param_names,
                                    arity_context: format!("method `{method}`"),
                                },
                                true,
                                Some(GenericCallee::Method {
                                    declaration: Some(handler),
                                    type_name: &actor_identity,
                                    method,
                                    receiver: crate::check::types::MethodReceiver::TypeArguments(
                                        actor_type_args,
                                    ),
                                }),
                            );
                            // Every argument crosses the mailbox boundary. This is
                            // the funnel-compatible pairing (it reads the per-arg
                            // types the application just published) used by the bare
                            // actor-instance dispatch arm.
                            self.enforce_actor_method_send_args(args);
                            self.record_method_call_receiver_kind(
                                span,
                                MethodCallReceiverKind::ActorInstance { head: *head },
                            );
                            let call_ty = self.record_actor_method_dispatch(
                                span,
                                handler,
                                applied_sig.return_type.clone(),
                            );
                            return call_ty;
                        }
                    }
                }
                for arg in args {
                    let (expr, sp) = arg.expr();
                    self.synthesize(expr, sp);
                }
                self.report_error_with_suggestions_at(
                    TypeErrorKind::UndefinedMethod,
                    span,
                    method_span,
                    format!("no method `{method}` on `{}`", resolved.user_facing()),
                    self.similar_methods(resolved, method),
                );
                Ty::Error
            }
            (
                Ty::Named {
                    head: crate::TypeHead::Builtin(BuiltinType::ActorFn),
                    args: types,
                },
                _,
            ) => {
                for arg in args {
                    let (expr, sp) = arg.expr();
                    self.synthesize(expr, sp);
                }
                let kind = if method == "send" {
                    TypeErrorKind::LambdaActorSend
                } else {
                    TypeErrorKind::UndefinedMethod
                };
                let submission = if matches!(types.as_slice(), [_, Ty::Unit]) {
                    " or `mailbox(handle)(msg)` for one-way submission"
                } else {
                    ""
                };
                self.report_error(
                    kind,
                    span,
                    format!("a lambda actor handle has no method `{method}`. Use `handle(msg)` for completion{submission}"),
                );
                Ty::Error
            }
            // String methods are declared in `std/string.hew` with
            // monomorphic `#[extern_symbol]` annotations.
            (Ty::String, _) => self.dispatch_string_method(method, args, span),
            // Generator methods route through the Iterator contract:
            // .next() returns Option<yielded type>.
            (generator, "next") if generator.as_generator().is_some() => {
                let yield_ty = generator.as_generator().expect("generator guard").0.clone();
                // Record the consumption rewrite so HIR lowering emits the
                // dedicated `GeneratorNext` node (codegen drives `hew_gen_next`
                // and unboxes the result into `Option<yield_ty>`). Without this
                // entry, HIR rejects the call with `MethodCallNoRewrite`.
                //
                self.record_typed_rewrite(span, std::slice::from_ref(&yield_ty), |types| {
                    let [yield_ty] = types.try_into().expect("one yield type");
                    MethodCallRewrite::GeneratorNext { yield_ty }
                });
                Ty::option(yield_ty)
            }
            // Stream<T> methods
            (
                Ty::Named {
                    head: crate::TypeHead::Builtin(BuiltinType::Stream),
                    args: type_args,
                    ..
                },
                _,
            ) if lookup_builtin_method_sig(&resolved, method).is_some() => {
                self.check_stream_method(type_args, method, args, span)
            }
            // Sink<T> methods
            (
                Ty::Named {
                    head: crate::TypeHead::Builtin(BuiltinType::Sink),
                    args: type_args,
                    ..
                },
                _,
            ) if lookup_builtin_method_sig(&resolved, method).is_some() => {
                let inner = Self::stream_element_type(type_args);
                // Pipe sends use the same owned-element witness as receives.
                // Admission waits until inference has resolved the element.
                let resolved_inner = self.subst.resolve(&inner);
                if !matches!(resolved_inner, Ty::Var(_)) {
                    if let Some((kind, reason)) = self.element_admission_refusal(&resolved_inner) {
                        self.report_error(
                            kind,
                            span,
                            format!("`Sink<{}>` is not supported: {reason}", inner.user_facing()),
                        );
                        return Ty::Error;
                    }
                }
                let receiver_ty = Ty::sink(inner.clone());
                match method {
                    // `send` parks on a full pipe and reports `SendError.Closed`
                    // once the reader is gone; `try_send` never parks and adds
                    // `SendError.Full`. Both carry every describable element
                    // through the layout witness; the element identity rides
                    // the checked value type, never the symbol.
                    "send" | "try_send" => {
                        let Some(sig) = self.require_builtin_method_sig(
                            span,
                            &receiver_ty,
                            BuiltinNamedType::Sink.canonical_name(),
                            method,
                        ) else {
                            return Ty::Error;
                        };
                        if let Some(arg) = args.first() {
                            let (expr, sp) = arg.expr();
                            if let Some(param_ty) = sig.params.first() {
                                self.check_against(expr, sp, &param_ty.ty);
                                // The pipe acquires the element on every result edge.
                                // A generic body may reuse it only when its bounds
                                // prove a copy operation for every instantiation.
                                if matches!(
                                    self.element_value_facts(&param_ty.ty),
                                    Err(crate::value_class::ClassError::TypeParam { .. })
                                ) && !self.type_has_marker(&param_ty.ty, MarkerTrait::Clone)
                                {
                                    self.mark_expr_moved(expr, sp);
                                } else {
                                    self.record_value_transfer(expr, sp);
                                }
                            }
                        }
                        let Some(c_symbol) = self.require_builtin_runtime_symbol(
                            span,
                            BuiltinNamedType::Sink.canonical_name(),
                            method,
                            crate::stdlib::resolve_stream_method(
                                BuiltinNamedType::Sink.canonical_name(),
                                method,
                            ),
                        ) else {
                            return Ty::Error;
                        };
                        self.record_runtime_method_call_rewrite(span, c_symbol);
                        sig.return_type
                    }
                    // `clone` adds a producer handle on the same pipe; `finish`
                    // publishes EOF and keeps the handle; `close` finishes and
                    // releases it.
                    "clone" | "finish" | "close" => {
                        let Some(c_symbol) = self.require_builtin_runtime_symbol(
                            span,
                            BuiltinNamedType::Sink.canonical_name(),
                            method,
                            crate::stdlib::resolve_stream_method(
                                BuiltinNamedType::Sink.canonical_name(),
                                method,
                            ),
                        ) else {
                            return Ty::Error;
                        };
                        self.record_runtime_method_call_rewrite(span, c_symbol);
                        let Some(sig) = self.require_builtin_method_sig(
                            span,
                            &receiver_ty,
                            BuiltinNamedType::Sink.canonical_name(),
                            method,
                        ) else {
                            return Ty::Error;
                        };
                        sig.return_type
                    }
                    _ => {
                        for arg in args {
                            let (expr, sp) = arg.expr();
                            self.synthesize(expr, sp);
                        }
                        self.report_error_with_suggestions_at(
                            TypeErrorKind::UndefinedMethod,
                            span,
                            method_span,
                            format!("no method `{method}` on `{}`", resolved.user_facing()),
                            self.similar_methods(&receiver_ty, method),
                        );
                        Ty::Error
                    }
                }
            }
            // Range<T> iterator adapters: `.rev()` (descending iteration) and
            // `.step_by(k)` (strided iteration).  Both return `Range<T>` so they
            // compose (`(0..=10).rev().step_by(3)`) and feed the for-loop's
            // `Range<T>` element-type extraction unchanged.  Crucially the
            // returned type reuses the receiver's element `T` (not a fresh var),
            // so integer-literal defaulting still resolves
            // an unconstrained `(0..n).rev()` exactly as a bare range would.
            (
                Ty::Named {
                    head: crate::TypeHead::Builtin(BuiltinType::Range),
                    args: range_args,
                    ..
                },
                "rev" | "step_by",
            ) => {
                let elem_ty = range_args.first().cloned().unwrap_or(Ty::I64);
                let range_ty = Ty::range(elem_ty.clone());
                if method == "rev" {
                    self.check_arity(args, 0, "`Range.rev`", span);
                } else {
                    self.check_arity(args, 1, "`Range.step_by`", span);
                    if let Some(arg) = args.first() {
                        let (expr, sp) = arg.expr();
                        // The stride is counted in the range's element type so a
                        // `for i in (0u32..10).step_by(2)` strides in `u32`.
                        let _step_ty = self.check_against(expr, sp, &elem_ty);
                        // Fail-closed: reject a statically-known non-positive
                        // step at compile time.  A zero step would spin forever
                        // and a negative step is meaningless for an unsigned
                        // stride magnitude; `.rev()` is the descending form.
                        // A non-literal step is validated at runtime (MIR traps
                        // on a zero step before entering the loop).
                        if let Some(value) = Self::literal_integer_value(expr) {
                            if value <= 0 {
                                self.report_error(
                                    TypeErrorKind::InvalidOperation,
                                    span,
                                    format!(
                                        "`step_by` requires a positive step; `{value}` is not \
                                         allowed (use `.rev()` for descending iteration)"
                                    ),
                                );
                            }
                        }
                    }
                }
                // These value transformations are not callable bodies. Carry
                // their checked operation so HIR and effect analysis share
                // the same selection, including through imported impls.
                self.record_construct_call(span);
                self.record_direct_call_target(
                    span,
                    crate::CallTarget::RangeAdapter(if method == "rev" {
                        crate::range_value::RangeAdapter::Reverse
                    } else {
                        crate::range_value::RangeAdapter::Step
                    }),
                );
                range_ty
            }
            // User-defined struct/actor methods from type_defs
            (
                Ty::Named {
                    head,
                    args: type_args,
                },
                _,
            ) => {
                let name = head.registry_key();
                let builtin = &head.builtin();
                let canonical_receiver_name = self
                    .canonical_nominal_name(name)
                    .unwrap_or_else(|| name.to_string());
                // Builtin `Result<T, E>` / `Option<T>` receivers (e.g. the
                // `Result<T, AskError>` wrapper an actor ask produces) resolve
                // their methods against the origin-based stdlib snapshot ONLY,
                // never the user `type_defs`/`fn_sigs`. A user package that
                // declares its own `type Result`/`type Option` registers its
                // methods under the same bare `Result::<method>` keys in
                // `fn_sigs`; resolving a builtin receiver through
                // `lookup_named_method_sig` would return whichever collided last
                // by registration order — e.g. a user `fn is_ok(self) -> i64`
                // shadowing the builtin `bool`-returning `is_ok`, producing an
                // ill-typed call codegen-front rejects. Confining the lookup to
                // `builtin_result_option_method_sigs` selects the canonical
                // builtin method (and its `extern_symbol` rewrite) for ALL
                // methods; any method absent from the builtin surface yields
                // `None` and falls through to the `no method on
                // Result<...>`/`Option<...>` diagnostic below.
                // R1: a source method is selected through the dispatch table
                // by the receiver's declaration and the method's owner.
                let receiver_named = Ty::Named {
                    head: *head,
                    args: type_args.clone(),
                };
                let selection = match builtin {
                    _ if required_trait.is_some() => self.select_trait_method_by_name(
                        &receiver_named,
                        required_trait.expect("checked by the guard"),
                        method,
                    ),
                    Some(b @ (BuiltinType::Result | BuiltinType::Option))
                        if self
                            .lookup_builtin_result_option_method_sig(*b, type_args, method)
                            .is_some() =>
                    {
                        crate::check::dispatch_table::MethodSelection::Missing
                    }
                    _ => self.select_method(&receiver_named, method),
                };
                let mut selected_declaration = None;
                let mut impl_arguments = None;
                let sig = match (builtin, selection) {
                    (_, crate::check::dispatch_table::MethodSelection::Ambiguous(traits)) => {
                        for arg in args {
                            let (expr, arg_span) = arg.expr();
                            self.synthesize(expr, arg_span);
                        }
                        self.report_ambiguous_method(&receiver_named, method, &traits, span);
                        return Ty::Error;
                    }
                    (
                        _,
                        crate::check::dispatch_table::MethodSelection::Unique(
                            _,
                            declaration,
                            bindings,
                        ),
                    ) => {
                        selected_declaration = Some(declaration);
                        impl_arguments = bindings;
                        self.selected_source_call_sig(
                            &receiver_named,
                            declaration,
                            impl_arguments.as_deref(),
                        )
                    }
                    (Some(b @ (BuiltinType::Result | BuiltinType::Option)), _) => {
                        self.lookup_builtin_result_option_method_sig(*b, type_args, method)
                    }
                    _ => self.lookup_named_method_sig(*head, type_args, method),
                };
                if let Some(sig) = sig {
                    if self.refuse_associated_dot_call(&sig, name, method, args, span) {
                        return Ty::Error;
                    }
                    if sig.requires_mutable_receiver {
                        self.check_mutable_method_receiver(
                            receiver,
                            &format!("method `{method}` on `{name}`"),
                            span,
                        );
                    }
                    let actor_handler = self
                        .head_type_def(*head)
                        .is_some_and(|td| td.kind == TypeDefKind::Actor)
                        .then(|| {
                            self.actor_member(*head, method, crate::DeclarationKind::ActorReceive)
                        })
                        .flatten();
                    let prepared_depth = self.prepared_inputs.len();
                    if !args.is_empty() {
                        if sig.consumes_receiver {
                            self.prepare_moved_argument(&receiver.0, &receiver.1);
                        } else {
                            self.prepare_argument_loan(&receiver.0, &receiver.1);
                        }
                    }
                    let applied_sig = self.apply_instantiated_call_signature_with_assoc(
                        &sig,
                        explicit_type_args,
                        args,
                        span,
                        SignatureArgApplication::FunctionLike {
                            param_names: &sig.param_names,
                            arity_context: format!("method `{method}`"),
                        },
                        true,
                        Some(GenericCallee::Method {
                            declaration: selected_declaration,
                            type_name: &canonical_receiver_name,
                            method,
                            receiver: impl_arguments.as_deref().map_or(
                                crate::check::types::MethodReceiver::TypeArguments(type_args),
                                crate::check::types::MethodReceiver::ImplArguments,
                            ),
                        }),
                    );
                    self.settle_prepared_inputs(prepared_depth);
                    // Actor receive-method dispatch on a bare actor-typed
                    // receiver — e.g. an actor field holding a reference
                    // (`let out: W; out.put(arg)`) or a `let target: Printer`
                    // binding. `lookup_named_method_sig` finds the signature in
                    // `fn_sigs` keyed `{Actor}::{method}`, but a value of bare
                    // actor type `W` is still an actor handle, not a struct: the
                    // call must cross the mailbox boundary exactly like the
                    // actor-handle arm above. Route it through
                    // the same send/ask dispatch machinery instead of falling
                    // through to the synchronous `W::method(self, ...)`
                    // `RewriteToFunction` path (which HIR cannot lower — there is
                    // no standalone callable body for a receive handler, so it
                    // surfaces as `IndirectCallUnsupported`). Non-receive
                    // `methods {}` declared on the same actor (also keyed
                    // `{Actor}::{method}` in `fn_sigs`) are NOT in
                    // `actor_receive_methods`, so they stay on the direct path.
                    if let Some(handler) = actor_handler {
                        self.record_method_call_receiver_kind(
                            span,
                            MethodCallReceiverKind::ActorInstance { head: *head },
                        );
                        // Every arg crosses the mailbox boundary; record the
                        // per-arg alias-vs-copy decision so the fail-closed
                        // codegen consumer does not have to guess.
                        self.enforce_actor_method_send_args(args);
                        // Record the dispatch discriminator (Fire vs Ask). This
                        // also marks the span as already-rewritten below, so the
                        // synchronous `RewriteToFunction` path is skipped and the
                        // call lowers to `ActorSend` / `ActorAsk` in HIR.
                        let call_ty = self.record_actor_method_dispatch(
                            span,
                            handler,
                            applied_sig.return_type.clone(),
                        );
                        return call_ty;
                    }
                    self.record_method_call_receiver_kind(
                        span,
                        MethodCallReceiverKind::NamedTypeInstance { head: *head },
                    );
                    // Machine method dispatch: `.step()` and `.state_name()` on a
                    // machine-typed receiver are recorded in the checker-owned
                    // `machine_method_dispatch` side-table, which marks the call
                    // as dispatched for the missing-rewrite check below.
                    //
                    // `.step()` additionally requires a mutable binding receiver:
                    // the internal `<Name>__step` helper returns a new machine
                    // value that must be stored back into the binding.
                    // R-value and immutable-binding receivers are rejected here
                    // with a typed diagnostic.
                    if self
                        .head_type_def(*head)
                        .is_some_and(|td| td.kind == TypeDefKind::Machine)
                    {
                        match method {
                            "step" => {
                                // Enforce mutable-binding receiver requirement.
                                // A bare identifier receiver is the common case;
                                // r-value and non-identifier receivers are also
                                // rejected because store-back cannot
                                // target them.
                                let receiver_binding_name = match &receiver.0 {
                                    Expr::Ident(n) => Some(*n),
                                    _ => None,
                                };
                                let receiver_is_mutable = receiver_binding_name
                                    .and_then(|ident| self.env.lookup_ref(ident))
                                    .is_some_and(|b| b.is_mutable);
                                if !receiver_is_mutable {
                                    let receiver_name = if let Some(n) = &receiver_binding_name {
                                        format!("`{n}`")
                                    } else {
                                        "this expression".to_string()
                                    };
                                    self.report_error(
                                        TypeErrorKind::MutabilityError,
                                        span,
                                        format!(
                                            "`.step()` requires a mutable binding receiver; \
                                             {receiver_name} is not declared with `var`"
                                        ),
                                    );
                                } else if let Some(n) = &receiver_binding_name {
                                    // `.step()` semantically reassigns the binding via the
                                    // synthesized store-back primitive. Mark the
                                    // binding as written so the unused-mut analysis does
                                    // not flag `var lc = ...; lc.step(...)` as a
                                    // never-reassigned mutable binding.
                                    self.env.discount_mutation_receiver_read(*n);
                                    self.mark_binding_written(*n, span);
                                    self.replace_place_value_candidates(
                                        receiver,
                                        IndirectCallCandidates::unknown(),
                                    );
                                    self.reject_borrowed_mutation(*n, &[], span);
                                }
                                self.machine_method_dispatch.insert(
                                    SpanKey::in_module(span, self.current_module_idx),
                                    MachineMethodKind::Step {
                                        machine_name: canonical_receiver_name.clone(),
                                    },
                                );
                            }
                            "state_name" => {
                                self.machine_method_dispatch.insert(
                                    SpanKey::in_module(span, self.current_module_idx),
                                    MachineMethodKind::StateName {
                                        machine_name: canonical_receiver_name.clone(),
                                    },
                                );
                            }
                            "take_emits" => {
                                self.machine_method_dispatch.insert(
                                    SpanKey::in_module(span, self.current_module_idx),
                                    MachineMethodKind::TakeEmits {
                                        machine_name: canonical_receiver_name.clone(),
                                    },
                                );
                            }
                            _ => {}
                        }
                    }
                    // A terminal consuming method moves its receiver, so record
                    // the per-call-site flag for HIR/codegen AND mark the receiver
                    // expression moved (a later use surfaces `UseAfterMove`).
                    // A resource's canonical close additionally records a
                    // one-time discharge: lowering uses it to suppress the
                    // scope-exit implicit drop on the consumed path, and the
                    // checker uses it to report a second close with the
                    // specific double-close diagnostic. Discharging the
                    // obligation is a consequence of the move, never a
                    // substitute for it — close-then-use is use-after-move.
                    // Two surfaces qualify:
                    //   1. a `#[resource]` type's inherent `fn close(consume self)` — the
                    //      implicit-drop dispatch target, which when called
                    //      explicitly also moves the receiver so the scope-exit
                    //      implicit drop is suppressed on the consumed path (no
                    //      double-close).
                    //   2. any `fn m(consume self)` inherent method — the
                    //      terminal single-consume surface (a builder's
                    //      `build(consume self)`, a `#[linear]` type's consuming
                    //      method). The resolved sig carries the consume fact.
                    let selected_def = selected_declaration
                        .or_else(|| sig.impl_method.as_ref().map(|origin| origin.declaration));
                    let discharges_resource = self.method_discharges_resource(
                        resolved.head().expect("named receiver has a head"),
                        selected_def,
                        method,
                        &sig,
                    );
                    let consumes_receiver = sig.consumes_receiver || discharges_resource;
                    if consumes_receiver {
                        *receiver_transfer_recorded = true;
                        let resolved_recv = self.subst.resolve(&receiver_ty);
                        if discharges_resource {
                            self.method_call_discharges_receiver
                                .insert(SpanKey::in_module(span, self.current_module_idx));
                            if let Expr::Ident(receiver_name) = &receiver.0 {
                                if !self.reject_prepared_input_change(
                                    *receiver_name,
                                    &[],
                                    &receiver.1,
                                    TypeErrorKind::OwnMutateBorrowed,
                                ) && self.tracks_place_transfer(*receiver_name, &[])
                                {
                                    self.env.note_use(
                                        *receiver_name,
                                        &[],
                                        &receiver.1,
                                        crate::env::PlaceUse::Release,
                                    );
                                    self.give_up_payload_named(*receiver_name, &receiver.1);
                                    match self.env.mark_released(*receiver_name, receiver.1.clone())
                                    {
                                        Some(Some(prior)) => {
                                            let error = self.closed_twice_error(
                                                *receiver_name,
                                                &receiver.1,
                                                prior,
                                            );
                                            self.errors.push(error);
                                        }
                                        // First discharge: the close consumes its
                                        // receiver, so the move lands with it and any
                                        // later use is use-after-move. Marked directly
                                        // (not via `mark_expr_moved_if_non_copy`)
                                        // because the released flag was just set by
                                        // this very call and must not read as a prior
                                        // consumption of the receiver.
                                        Some(None)
                                            if !self.registry.implements_marker(
                                                &resolved_recv,
                                                MarkerTrait::Copy,
                                            ) =>
                                        {
                                            self.move_binding(*receiver_name, &receiver.1);
                                        }
                                        Some(None) | None => {}
                                    }
                                }
                            } else {
                                self.mark_expr_moved_if_non_copy(
                                    &receiver.0,
                                    &receiver.1,
                                    &resolved_recv,
                                );
                            }
                        } else {
                            self.record_value_transfer(&receiver.0, &receiver.1);
                        }
                    }
                    self.record_handle_method_call_rewrite_if_any(
                        &resolved,
                        method,
                        selected_def,
                        args,
                        span,
                    );
                    self.record_named_extern_symbol_rewrite_if_any(
                        &canonical_receiver_name,
                        type_args,
                        method,
                        &sig,
                        span,
                        &self.subst.resolve(&receiver_ty),
                    );
                    // User-defined methods on named types (both
                    // inherent `impl Type { fn m(...) }` and trait `impl T for
                    // Type { fn m(...) }`) must record a `RewriteToFunction`
                    // entry naming the qualified `Type::method` symbol so HIR
                    // lowering can emit a direct `Call` (with the receiver
                    // injected as the first argument) instead of falling
                    // through to `MethodCallNoRewrite`. The qualified symbol
                    // is the same key that `hew-hir`'s pre-pass seeds into
                    // `fn_registry` (`HirImplBlock::method_symbol`), so
                    // resolution succeeds without further wiring.
                    //
                    // Skipped when an earlier helper above already recorded a
                    // rewrite (handle methods, monomorphic-extern symbols), or
                    // when a dedicated dispatch side-table already claimed the
                    // call (machine `step`/`state_name`/`take_emits`, actor
                    // send/ask, dyn-trait, resolved-impl call kernel).
                    let span_key = SpanKey::in_module(span, self.current_module_idx);
                    let already_rewritten = self.method_call_rewrites.contains_key(&span_key)
                        || self.machine_method_dispatch.contains_key(&span_key)
                        || self.actor_method_dispatch.contains_key(&span_key)
                        || self.dyn_trait_method_calls.contains_key(&span_key)
                        || self.resolved_calls.contains_key(&span_key);
                    if !already_rewritten {
                        // The resolved receiver owner is executable dispatch
                        // authority. Registration publishes this exact key;
                        // never retry through the receiver's final segment.
                        // The receiver's resolved nominal owner is executable
                        // dispatch authority. The declaration map is keyed by
                        // that exact source identity even when compatibility
                        // `fn_sigs` aliases retain a shorter presentation.
                        // Never retry through either the type or method leaf.
                        let method_owner = canonical_receiver_name.as_str();
                        let method_key = format!("{method_owner}::{method}");
                        if selected_declaration.is_some()
                            || self.impl_method_declaration_ids.contains_key(&method_key)
                            || (!type_args.is_empty() && {
                                // Concrete-specialized-impl check: the
                                // type_args may resolve to a mangled key even
                                // when the bare key is absent (e.g. after the
                                // first concrete impl was registered and the bare
                                // key was clobbered by the second).
                                let resolved_args: Option<Vec<ResolvedTy>> = type_args
                                    .iter()
                                    .map(|ty| ResolvedTy::from_ty(&self.subst.resolve(ty)).ok())
                                    .collect();
                                resolved_args
                                    .as_ref()
                                    .and_then(|args| {
                                        crate::resolved_ty::mangle_impl_self_name(
                                            method_owner,
                                            args,
                                        )
                                    })
                                    .is_some_and(|m| {
                                        self.impl_method_declaration_ids
                                            .contains_key(&format!("{m}::{method}"))
                                    })
                            })
                        {
                            // For concrete-specialized impls, use the mangled
                            // c_symbol so HIR looks up the right `fn_registry`
                            // entry.  Falls back to the bare key for all other
                            // cases (generic impls, inherent methods, etc.).
                            let dispatch_key = if type_args.is_empty() {
                                method_key.clone()
                            } else {
                                let resolved_args: Option<Vec<ResolvedTy>> = type_args
                                    .iter()
                                    .map(|ty| ResolvedTy::from_ty(&self.subst.resolve(ty)).ok())
                                    .collect();
                                resolved_args
                                    .as_ref()
                                    .and_then(|args| {
                                        crate::resolved_ty::mangle_impl_self_name(
                                            method_owner,
                                            args,
                                        )
                                    })
                                    .filter(|m| {
                                        self.impl_method_declaration_ids
                                            .contains_key(&format!("{m}::{method}"))
                                    })
                                    .map_or_else(
                                        || method_key.clone(),
                                        |m| format!("{m}::{method}"),
                                    )
                            };
                            // A builtin Option/Result receiver resolved its
                            // signature from the std snapshot, which carries its
                            // declaration; the bare `Result::<method>` key can
                            // name a same-spelled user method instead.
                            let declaration = match *builtin {
                                _ if selected_declaration.is_some() => selected_declaration,
                                Some(BuiltinType::Option | BuiltinType::Result) => sig
                                    .impl_method
                                    .as_ref()
                                    .map(|provenance| provenance.declaration),
                                _ => self
                                    .impl_method_declaration_ids
                                    .get(&dispatch_key)
                                    .or_else(|| self.impl_method_declaration_ids.get(&method_key))
                                    .copied(),
                            };
                            self.record_method_call_rewrite(
                                span,
                                MethodCallRewrite::RewriteToFunction {
                                    target: declaration
                                        .map_or_else(
                                            || CallTarget::Unsupported {
                                                reason: format!(
                                                    "impl method `{dispatch_key}` has no registered declaration identity"
                                                ),
                                            },
                                            CallTarget::impl_method,
                                        ),
                                    c_symbol: dispatch_key,
                                    // User-defined `Type::method` dispatch is
                                    // open-set; the typed runtime-call catalog
                                    // does not enumerate user method keys.
                                    descriptor: None,
                                    extern_identity: None,
                                    // A `#[resource]` type's inherent
                                    // `close(self)` is a terminal handle-release
                                    // consume — HIR lowers the receiver with
                                    // `IntentKind::Consume` so MIR marks it
                                    // `Consumed` and suppresses the duplicate
                                    // scope-exit implicit drop. The `consumes`
                                    // flag was computed above (resource close or
                                    // a consuming trait method flattened onto
                                    // this type); other inherent/trait methods
                                    // are not consuming releases.
                                    consumes_receiver,
                                    requires_mutable_receiver: sig.requires_mutable_receiver,
                                    receiver_update: sig.receiver_update,
                                },
                            );
                        }
                    }
                    return applied_sig.return_type;
                }
                // Type-parameter method dispatch: resolve from trait bounds.
                // When the receiver is a generic type parameter (e.g. `T` in
                // `fn report<T: Measurable>(item: T)`), look up the method
                // from the traits that bound that parameter.
                //
                // Algorithm (origin-aware supertrait expansion):
                // 1. For each bound, call lookup_trait_method_with_origin → (declaring_trait, sig)
                // 2. Collect all hits, deduplicate by declaring_trait
                // 3. 0 hits → UndefinedMethod, >1 distinct declaring traits → AmbiguousTraitMethod,
                //    1 → record StaticTraitDispatch rewrite
                if let Some(result) = self.check_bound_receiver_method(
                    receiver,
                    &receiver_ty,
                    method,
                    args,
                    span,
                    required_trait,
                ) {
                    return result;
                }
                // Fn-typed field call: `w.cb(args)` where `cb` is a record
                // field of function type dispatches as a field-load +
                // closure call, not a method lookup. Pre-validated (arity +
                // per-arg types against the field signature) and recorded as
                // a structured rewrite so HIR never guesses
                // (`checker-codegen-pattern-contract`). A field that exists
                // but is NOT fn-typed falls through to `UndefinedMethod`.
                if let Some(ret_ty) = self.try_record_fn_field_call(&resolved, method, args, span) {
                    if explicit_type_args.is_some() {
                        self.report_error(
                            TypeErrorKind::InvalidOperation,
                            span,
                            "explicit type arguments require a function declaration, not a value field".to_owned(),
                        );
                        return Ty::Error;
                    }
                    return ret_ty;
                }
                // `clone` on a user-defined named type: intercept before
                // `UndefinedMethod` for admissible records.
                // This arm handles the (Ty::Named { head: crate::TypeHead::Nominal(_) | crate::TypeHead::Param(_), .. }, "clone")
                // case where `try_resolve_source_method` found no `clone` in fn_sigs.
                if method == "clone" && args.is_empty() {
                    if let Ty::Named {
                        head: head @ (crate::TypeHead::Nominal(_) | crate::TypeHead::Param(_)),
                        args: type_args,
                        ..
                    } = &resolved
                    {
                        let name = head.registry_key();
                        match self.record_clone_admissibility(*head, type_args, span) {
                            RecordCloneAdmissibility::Admissible => {
                                self.require_value_clone(&resolved, span);
                                self.record_method_call_rewrite(
                                    span,
                                    MethodCallRewrite::RecordCloneInplace {
                                        record_name: name.to_string(),
                                    },
                                );
                                // Bare-seed monomorphic records only; a generic
                                // instantiation is MIR-keyed by its mono layout
                                // and seeded from the `RecordCloneInplace` walk
                                // in codegen (see the sibling clone intercept).
                                if type_args.is_empty()
                                    && !self.user_clone_record_seeds.iter().any(|seed| seed == name)
                                {
                                    self.user_clone_record_seeds.push(name.to_string());
                                }
                                return resolved;
                            }
                            RecordCloneAdmissibility::OpaqueField {
                                opaque_name,
                                member,
                            } => {
                                self.report_error(
                                    TypeErrorKind::NotCloneable,
                                    span,
                                    format!(
                                        "type `{name}` cannot be cloned because member `{member}` \
                                         contains opaque value `{opaque_name}`"
                                    ),
                                );
                                return Ty::Error;
                            }
                            RecordCloneAdmissibility::AffineValue {
                                type_name,
                                marker,
                                member,
                            } => {
                                let receiver_name = resolved.user_facing().to_string();
                                self.report_affine_record_clone_error(
                                    &receiver_name,
                                    &type_name,
                                    marker,
                                    &member,
                                    span,
                                );
                                return Ty::Error;
                            }
                            RecordCloneAdmissibility::MissingClone { member, member_ty } => {
                                self.report_error(
                                    TypeErrorKind::NotCloneable,
                                    span,
                                    format!(
                                        "type `{}` cannot be cloned because member `{member}` of \
                                         type `{}` has no Clone capability",
                                        resolved.user_facing(),
                                        member_ty.user_facing()
                                    ),
                                );
                                return Ty::Error;
                            }
                            RecordCloneAdmissibility::GenericRecord => {
                                self.report_error(
                                    TypeErrorKind::NotCloneable,
                                    span,
                                    format!(
                                        "generic record `{name}` has no clone operation; \
                                         cloning requires a monomorphic record"
                                    ),
                                );
                                return Ty::Error;
                            }
                            RecordCloneAdmissibility::AbstractParamClone => {
                                // Bare type param `x: T` with `T: Clone`; defer
                                // the concrete copy path to monomorphization. No
                                // seed: `T` names no monomorphic record layout.
                                self.require_value_clone(&resolved, span);
                                self.record_method_call_rewrite(
                                    span,
                                    MethodCallRewrite::RecordCloneInplace {
                                        record_name: name.to_string(),
                                    },
                                );
                                return resolved;
                            }
                            RecordCloneAdmissibility::EnumClone { enum_name } => {
                                // User enum: same rewrite + HIR node as a record
                                // clone; MIR demuxes by the resolved layout and
                                // emits `EnumCloneInplace`. No bare-name seed —
                                // the MIR thunk registry's `collect_enum_clone_inplace_seeds`
                                // keys the per-mono helper.
                                self.require_value_clone(&resolved, span);
                                self.record_method_call_rewrite(
                                    span,
                                    MethodCallRewrite::RecordCloneInplace {
                                        record_name: enum_name,
                                    },
                                );
                                return resolved;
                            }
                            RecordCloneAdmissibility::NotARecord => {
                                // Fall through to UndefinedMethod below.
                            }
                        }
                    }
                }
                // Synthesize args even if method unknown (for error recovery)
                for arg in args {
                    let (expr, sp) = arg.expr();
                    self.synthesize(expr, sp);
                }
                // `unwrap` said nothing about why the value had to be there;
                // point at the surfaces that do.
                let is_result = resolved.as_result().is_some();
                let unwrap = method == "unwrap" && (is_result || resolved.as_option().is_some());
                let (spellings, help) = if unwrap {
                    (
                        Vec::new(),
                        vec![
                            "use `.expect(\"reason\")` to state why the value must be there"
                                .to_string(),
                            "use `?` to propagate the failure to the caller".to_string(),
                            if is_result {
                                crate::check::advice::RESULT_RECOVERY.to_string()
                            } else {
                                "use `??` to supply a default".to_string()
                            },
                        ],
                    )
                } else {
                    (
                        self.similar_methods(&resolved, method),
                        crate::check::advice::foreign_method_advice(&resolved, method)
                            .map(str::to_string)
                            .into_iter()
                            .chain(self.alias_impls_of_method(&resolved, method))
                            .collect(),
                    )
                };
                if let Some((refusal, help)) = self.conditional_method_refusal(&resolved, method) {
                    self.report_error_with_suggestions(
                        TypeErrorKind::BoundsNotSatisfied,
                        span,
                        refusal,
                        vec![help],
                    );
                    return Ty::Error;
                }
                self.report_error_with_spelling_suggestions(
                    TypeErrorKind::UndefinedMethod,
                    span,
                    method_span,
                    format!("no method `{method}` on `{}`", resolved.user_facing()),
                    spellings,
                    help,
                );
                Ty::Error
            }
            // Trait object method dispatch: the method's slot in the whole
            // trait object's layout, the one numbering the coercion shares.
            (Ty::TraitObject { traits }, _) => {
                let Some(layout) = self.dyn_layout(traits, span) else {
                    for arg in args {
                        let (expr, sp) = arg.expr();
                        self.synthesize(expr, sp);
                    }
                    return Ty::Error;
                };
                // Every slot of that name, as the static-bound path collects
                // them for `T: A + B`.
                let mut matching: Vec<_> = layout
                    .into_iter()
                    .filter(|slot| {
                        slot.method_name == method
                            && required_trait.is_none_or(|id| slot.declaring_trait == id)
                    })
                    .collect();
                if matching.len() > 1 {
                    for arg in args {
                        let (expr, sp) = arg.expr();
                        self.synthesize(expr, sp);
                    }
                    self.report_error(
                        TypeErrorKind::AmbiguousTraitMethod,
                        span,
                        format!(
                            "ambiguous trait method `{method}` on `{}`: traits {} each declare \
                             it; call it as `Trait.{method}(value)`, naming the one you mean",
                            resolved.user_facing(),
                            matching
                                .iter()
                                .map(|slot| format!("`{}`", slot.trait_spelling))
                                .collect::<Vec<_>>()
                                .join(" and ")
                        ),
                    );
                    return Ty::Error;
                }
                if let Some(layout_slot) = matching.pop() {
                    let trait_args = self.trait_object_layouts[traits].slots
                        [layout_slot.slot as usize]
                        .trait_args
                        .clone();
                    if self.refuse_unmet_dyn_clause(&resolved, &layout_slot, &trait_args, span) {
                        self.synthesize_call_arguments(args);
                        return Ty::Error;
                    }
                    let bound = &traits[layout_slot.bound];
                    let slot = &self.trait_object_layouts[traits].slots[layout_slot.slot as usize];
                    let application = slot.application_signature();
                    let signature = slot.signature.clone();
                    self.record_method_call_receiver_kind(
                        span,
                        MethodCallReceiverKind::TraitObject {
                            trait_name: self.defs.path(layout_slot.trait_id).to_string(),
                        },
                    );
                    if application.requires_mutable_receiver {
                        self.check_mutable_method_receiver(
                            receiver,
                            &format!("method `{method}` on `dyn {}`", bound.trait_name),
                            span,
                        );
                    }
                    self.dyn_trait_method_calls.insert(
                        SpanKey::in_module(span, self.current_module_idx),
                        crate::check::types::DynMethodCall {
                            target: CallTarget::DynamicVtable {
                                declaring_trait: layout_slot.declaring_trait,
                                method: layout_slot.method,
                                slot: layout_slot.slot,
                            },
                            trait_name: bound.trait_name.clone(),
                            method_name: method.to_string(),
                            slot: layout_slot.slot,
                            signature,
                            effect: layout_slot.effect,
                        },
                    );
                    let prepared_depth = self.prepared_inputs.len();
                    // A consumed receiver moves once the arguments are
                    // evaluated, so they may still read it (§12.11).
                    if !args.is_empty() {
                        if application.consumes_receiver {
                            self.prepare_moved_argument(&receiver.0, &receiver.1);
                        } else {
                            self.prepare_argument_loan(&receiver.0, &receiver.1);
                        }
                    }
                    let applied_sig = self.apply_instantiated_call_signature_with_assoc(
                        &application,
                        None,
                        args,
                        span,
                        SignatureArgApplication::FunctionLike {
                            param_names: &application.param_names,
                            arity_context: format!("method `{method}`"),
                        },
                        true,
                        // Dynamic vtable dispatch pins no static instantiation; the concrete
                        // impl is selected at run time, so there is nothing to discharge here.
                        None,
                    );
                    self.settle_prepared_inputs(prepared_depth);
                    if application.consumes_receiver {
                        *receiver_transfer_recorded = true;
                        self.record_value_transfer(&receiver.0, &receiver.1);
                    }
                    applied_sig.return_type
                } else {
                    for arg in args {
                        let (expr, sp) = arg.expr();
                        self.synthesize(expr, sp);
                    }
                    if method == "clone" && args.is_empty() {
                        if !resolved.is_shared_trait_object() {
                            let help = resolved.shared_object_alternative().map_or_else(
                                || "Rename the user trait that shadows the built-in `Clone` predicate".to_string(),
                                |shared| format!("Use `{shared}` if the concrete type implements `Clone`"),
                            );
                            self.report_error(
                                TypeErrorKind::NotCloneable,
                                span,
                                format!(
                                    "`{}` has one owner and cannot be copied. {help}",
                                    resolved.user_facing()
                                ),
                            );
                            return Ty::Error;
                        }
                        self.require_value_clone(&resolved, span);
                        self.record_method_call_rewrite(
                            span,
                            MethodCallRewrite::RecordCloneInplace {
                                record_name: resolved.user_facing().to_string(),
                            },
                        );
                        return resolved;
                    }
                    let message = format!("no method `{method}` on `{}`", resolved.user_facing());
                    self.report_missing_method_with_shadow_note(receiver, method, span, message);
                    Ty::Error
                }
            }
            // For error types, don't report additional errors
            (Ty::Error, _) => {
                for arg in args {
                    let (expr, sp) = arg.expr();
                    self.synthesize(expr, sp);
                }
                Ty::Error
            }
            _ => {
                if receiver_ty.is_numeric_literal() {
                    return self.defer_numeric_method(
                        receiver,
                        &receiver_ty,
                        method,
                        args,
                        MethodForm::dot(method_span, explicit_type_args, required_trait),
                        span,
                    );
                }
                // Before reporting "no method on X", consult the
                // user-impl side table for primitive / compiler-builtin
                // generic receivers.  This catches `Ty::I64`, `Ty::Bool`,
                // `Ty::Char`, the integer/float width aliases, and bare
                // `Vec`/`HashMap`/`HashSet` references that fall through
                // every earlier arm.  Per-receiver-kind sites that route
                // through `check_*_method` (Vec, HashMap, HashSet, String,
                // Bytes) consult the same table at their own not-found
                // branches so dispatch is exhaustive.
                if let Some(ret_ty) = self.dispatch_primitive_trait_with_types(
                    &impl_receiver,
                    method,
                    None,
                    explicit_type_args,
                    args,
                    span,
                ) {
                    return ret_ty;
                }
                // `clone` on a Copy/BitCopy type: warn (non-fatal) and return
                // the operand type. The value is already a copy — no extra work
                // needed. HIR lowers this as a plain read via `CopyCloneNoop`.
                if method == "clone" && args.is_empty() {
                    let is_copy_ty = matches!(
                        &resolved,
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
                            | Ty::Bool
                            | Ty::Char
                    );
                    if is_copy_ty {
                        let module = self.current_module.clone();
                        self.emit_main_pass_lint(
                            LintId::CloneOnCopy,
                            span,
                            module.as_deref(),
                            format!(
                                "cloning a Copy type `{}` is redundant; \
                                 this is equivalent to a plain copy",
                                resolved.user_facing()
                            ),
                            "remove the `clone` — Copy types are duplicated automatically"
                                .to_string(),
                        );
                        self.record_method_call_rewrite(span, MethodCallRewrite::CopyCloneNoop);
                        return receiver_ty;
                    }
                }
                for arg in args {
                    let (expr, sp) = arg.expr();
                    self.synthesize(expr, sp);
                }
                let message = if resolved.is_numeric()
                    && method.starts_with("to_")
                    && matches!(
                        &method["to_".len()..],
                        "i8" | "i16"
                            | "i32"
                            | "i64"
                            | "isize"
                            | "u8"
                            | "u16"
                            | "u32"
                            | "u64"
                            | "usize"
                            | "f32"
                            | "f64"
                    ) {
                    format!(
                        "no method `.{method}()` on numeric type `{}`; use `as` for numeric casts \
                         or `.try_to_<W>()` for exact fallible conversion",
                        resolved.user_facing()
                    )
                } else {
                    format!("no method `{method}` on `{}`", resolved.user_facing())
                };
                let errors = self.errors.len();
                self.report_missing_method_with_shadow_note(receiver, method, span, message);
                let mut help = self.unimported_trait_methods(&resolved, method);
                help.extend(self.alias_impls_of_method(&resolved, method));
                if let Some(error) = self.errors.get_mut(errors) {
                    error.suggestions.extend(help);
                }
                Ty::Error
            }
        }
    }

    pub(super) fn report_missing_method_with_shadow_note(
        &mut self,
        receiver: &Spanned<Expr>,
        method: &str,
        span: &Span,
        message: String,
    ) {
        let mut error = TypeError::new(TypeErrorKind::UndefinedMethod, span.clone(), message);
        if matches!(method, "to_string" | "toString" | "to_str") {
            error = error.with_suggestion("put the value into text with `f\"{value}\"`");
        }
        error.source_module = self.current_diagnostic_source_module();
        if let Expr::Ident(binding) = &receiver.0 {
            if self.env.lookup_ref(*binding).is_some()
                && self.module_import_bindings.contains_key(&(
                    self.current_module.clone(),
                    self.current_module_idx,
                    binding.to_string(),
                ))
            {
                error = error.with_note(
                    receiver.1.clone(),
                    format!(
                        "lexical binding `{binding}` shadows the imported module; `{binding}.{method}` was resolved as a value method lookup"
                    ),
                );
            }
        }
        self.errors.push(error);
    }
}

/// An associated function a binder's bounds reach: its declaring trait, its
/// signature and the bounds of that trait that reach it.
type BinderMethod = (crate::DefId, FnSig, Vec<TraitRef>);

impl Checker {
    /// The generic binder a call head names: `T` in `T.make(n)` when `T` is
    /// no value in scope.
    pub(in crate::check) fn binder_call_head(
        &mut self,
        receiver: &Spanned<Expr>,
    ) -> Option<crate::ParamHead> {
        let Expr::Ident(name) = &receiver.0 else {
            return None;
        };
        if self.env.lookup_ref(*name).is_some() {
            return None;
        }
        let path = hew_parser::ast::Path::single(*name, receiver.1.clone());
        match self.resolve_type_path(&path)? {
            super::scope::Resolution::Param(id) => Some(crate::ParamHead::new(id, name.name)),
            _ => None,
        }
    }

    /// The associated function `method` a bound on `param` declares, with
    /// the bounds that reach it, or the refusal to report. One trait bound
    /// at several arguments (`F: From<Low> + From<Io>`) yields every such
    /// bound; the call's arguments choose between them.
    fn binder_trait_method(
        &mut self,
        param: crate::ParamHead,
        method: &str,
    ) -> Result<BinderMethod, Box<(TypeErrorKind, String)>> {
        let mut hits: Vec<BinderMethod> = Vec::new();
        for bound in self.active_bounds_of(param.id) {
            for declaring in self.collect_all_declaring_traits_for_method(bound.trait_id, method) {
                if declaring != bound.trait_id {
                    continue;
                }
                if let Some((_, _, bounds)) =
                    hits.iter_mut().find(|(known, _, _)| *known == declaring)
                {
                    // Only the declaring trait's own bounds carry arguments
                    // its signature uses.
                    if declaring == bound.trait_id && bounds[0].trait_id == declaring {
                        bounds.push(bound.clone());
                    }
                    continue;
                }
                if let Some((_, sig)) = self.lookup_trait_method_with_origin(declaring, method) {
                    hits.push((declaring, sig, vec![bound.clone()]));
                }
            }
        }
        if hits.len() > 1 {
            let mut declaring: Vec<_> = hits
                .iter()
                .map(|(id, _, _)| self.defs.display(*id).into_owned())
                .collect();
            declaring.sort_unstable();
            return Err(Box::new((
                TypeErrorKind::AmbiguousTraitMethod,
                format!(
                    "ambiguous associated function `{method}` on `{}`: declared by multiple \
                     traits ({}); qualify the call to disambiguate",
                    param.spelling,
                    declaring.join(", ")
                ),
            )));
        }
        let Some((declaring, sig, bounds)) = hits.pop() else {
            return Err(Box::new((
                TypeErrorKind::UndefinedMethod,
                format!(
                    "no associated function `{method}` in the bounds of type parameter `{}`",
                    param.spelling
                ),
            )));
        };
        if !sig.associated {
            return Err(Box::new((
                TypeErrorKind::UndefinedMethod,
                format!(
                    "`{}.{method}` takes a receiver; call it on a value of type `{}`",
                    self.defs.display(declaring),
                    param.spelling
                ),
            )));
        }
        Ok((declaring, sig, bounds))
    }

    /// Check `T.method(args)` where `T` is a generic binder: the method is
    /// an associated function a bound on `T` declares, called with `T` as
    /// `Self`. The selection is published as a `BinderStaticCall` rewrite.
    pub(in crate::check) fn check_binder_associated_call(
        &mut self,
        param: crate::ParamHead,
        method: &str,
        args: &[CallArg],
        span: &Span,
    ) -> Ty {
        let (declaring, sig, bounds) = match self.binder_trait_method(param, method) {
            Ok(selected) => selected,
            Err(refusal) => {
                let (kind, message) = *refusal;
                for arg in args {
                    let (expr, arg_span) = arg.expr();
                    self.synthesize(expr, arg_span);
                }
                self.report_error(kind, span, message);
                return Ty::Error;
            }
        };
        let callee = self.defs.path(declaring).to_string();
        let Some((applied, chosen)) = self.apply_call_over_bounds(
            &Ty::param(param),
            (param.spelling.as_str(), "bounds"),
            (declaring, sig, &bounds),
            (method, &callee),
            args,
            span,
        ) else {
            return Ty::Error;
        };
        let trait_args = if self
            .trait_info(declaring)
            .is_some_and(|info| declaring == bounds[0].trait_id && !info.type_params.is_empty())
        {
            bounds[chosen].args.clone()
        } else {
            Vec::new()
        };
        let target = self.trait_method_ids_of(declaring, method).map_or_else(
            || CallTarget::Unsupported {
                reason: format!("trait method `{callee}.{method}` has no declaration identity"),
            },
            |(declaring_trait, method)| CallTarget::static_trait(declaring_trait, method),
        );
        self.record_method_call_rewrite(
            span,
            MethodCallRewrite::BinderStaticCall(BinderTraitCall {
                target,
                self_param: param,
                trait_args,
            }),
        );
        self.project_assoc_types(&applied.return_type)
    }

    /// `Target.from(value)` where `Target` implements `From` at several
    /// sources: the argument's type chooses the impl by the rule a binder
    /// call under `F: From<A> + From<B>` uses. `candidates` are the
    /// `(trait, method)` pairs the dispatch table found; `None` when they
    /// are not all `From` impls the checker has published, which leaves the
    /// call to the ordinary refusal.
    pub(in crate::check) fn check_concrete_from_call(
        &mut self,
        receiver: &Ty,
        method: &str,
        candidates: &[(crate::DefId, crate::DefId)],
        args: &[CallArg],
        span: &Span,
    ) -> Option<Ty> {
        let from = self.lang_trait(crate::LangItem::From)?;
        let mut impls = Vec::new();
        for &(declaring, declaration) in candidates {
            if declaring != from {
                return None;
            }
            let row = self
                .from_impls
                .iter()
                .find(|row| row.method == declaration)?
                .clone();
            let opened = std::cell::RefCell::new(HashMap::new());
            let row_target = crate::check::coerce::open_type_params(&row.target, &opened);
            let row_source = crate::check::coerce::open_type_params(&row.source, &opened);
            if !self.try_unify_with_owner_identity(&row_target, receiver) {
                continue;
            }
            impls.push((row, opened.into_inner(), row_source));
        }
        if impls.is_empty() {
            return None;
        }
        let bounds: Vec<TraitRef> = impls
            .iter()
            .map(|(_, _, source)| TraitRef {
                trait_id: from,
                args: vec![source.clone()],
                assoc: Vec::new(),
            })
            .collect();
        let (_, sig) = self.lookup_trait_method_with_origin(from, method)?;
        let callee = self.defs.path(from).to_string();
        let subject = receiver.user_facing().to_string();
        let Some((applied, chosen)) = self.apply_call_over_bounds(
            receiver,
            (&subject, "impls"),
            (from, sig, &bounds),
            (method, &callee),
            args,
            span,
        ) else {
            return Some(Ty::Error);
        };
        let (row, opened, _) = &impls[chosen];
        let type_args: Vec<Ty> = row
            .params
            .iter()
            .map(|param| {
                opened
                    .get(param)
                    .map_or_else(|| Ty::param(*param), |ty| self.subst.resolve(ty))
            })
            .collect();
        self.record_concrete_call_type_args(span, &type_args);
        self.record_method_call_rewrite(
            span,
            MethodCallRewrite::RewriteModuleQualifiedToFunction {
                target: CallTarget::impl_method(row.method),
                c_symbol: self.defs.path(row.method).to_string(),
            },
        );
        Some(self.subst.resolve(&applied.return_type))
    }

    /// Instantiate the declaring trait's receiver and arguments before either
    /// an explicit call or an implicit loop call applies its signature.
    pub(in crate::check) fn instantiate_bound_method_signature(
        &self,
        self_ty: Ty,
        declaring: crate::DefId,
        mut sig: FnSig,
        bounds: &[TraitRef],
    ) -> (FnSig, Vec<crate::ParamHead>, Vec<Ty>) {
        // `Self` is the receiver; a bound's own arguments fill its trait's
        // parameters (`from(value: Source)` under `F: From<Low>`).
        let mut substitution: HashMap<crate::ParamHead, Ty> =
            HashMap::from([(crate::ParamHead::receiver(declaring), self_ty)]);
        let trait_params = if declaring == bounds[0].trait_id {
            self.trait_info(declaring)
                .map(|info| info.type_params.clone())
                .unwrap_or_default()
        } else {
            Vec::new()
        };
        let holes: Vec<Ty> = match bounds {
            [bound] => bound.args.clone(),
            _ => trait_params
                .iter()
                .map(|_| Ty::Var(crate::ty::TypeVar::fresh()))
                .collect(),
        };
        substitution.extend(trait_params.iter().copied().zip(holes.iter().cloned()));
        for provider in sig.param_defaults.iter_mut().flatten() {
            for argument in &mut provider.type_args {
                *argument = argument.substitute_type_params_parallel(&substitution);
            }
        }
        sig.params = sig
            .params
            .iter()
            .map(|parameter| parameter.map(|ty| ty.substitute_type_params_parallel(&substitution)))
            .collect();
        sig.return_type = sig
            .return_type
            .substitute_type_params_parallel(&substitution);
        (sig, trait_params, holes)
    }

    /// Apply the trait method `declaring.method` with `Self = self_ty` to a
    /// call's arguments over `bounds`, the trait at each argument list the
    /// receiver provides: `F: From<Low> + From<Io>` bounds, or the `From`
    /// impls of a concrete target. One bound supplies its arguments; several
    /// leave the trait's parameters as holes the call's arguments fill, and
    /// the filled holes choose the bound. Returns the applied signature and
    /// the index of the chosen bound, or `None` once the choice is reported.
    pub(super) fn apply_call_over_bounds(
        &mut self,
        self_ty: &Ty,
        (subject, noun): (&str, &str),
        (declaring, sig, bounds): (crate::DefId, FnSig, &[TraitRef]),
        (method, callee): (&str, &str),
        args: &[CallArg],
        span: &Span,
    ) -> Option<(AppliedCallSignature, usize)> {
        let (sig, trait_params, holes) =
            self.instantiate_bound_method_signature(self_ty.clone(), declaring, sig, bounds);
        let applied = self.apply_instantiated_call_signature_with_assoc(
            &sig,
            None,
            args,
            span,
            super::calls::SignatureArgApplication::FunctionLike {
                param_names: &sig.param_names,
                arity_context: format!("associated function `{method}`"),
            },
            true,
            Some(super::types::GenericCallee::Method {
                declaration: None,
                type_name: callee,
                method,
                receiver: crate::check::types::MethodReceiver::TypeArguments(&[]),
            }),
        );
        let chosen = if bounds.len() == 1 {
            0
        } else {
            // Application freshens the signature's open variables; link the
            // holes to their applied copies, which the arguments have filled.
            for (declared, applied) in sig.params.iter().zip(&applied.params) {
                self.try_unify_with_owner_identity(&declared.ty, applied);
            }
            if trait_params.is_empty() {
                0
            } else {
                self.select_bound(subject, noun, method, &holes, bounds, span)?
            }
        };
        if let Some((_, slot)) = self.trait_method_ids_of(declaring, method) {
            self.record_trait_dispatch_site(
                self_ty,
                &bounds[chosen],
                slot,
                &applied.type_args,
                span,
            );
        }
        Some((applied, chosen))
    }

    /// The one bound whose arguments agree with the holes a call filled,
    /// committed into the substitution. When none or several agree, the
    /// call is reported ambiguous unless an argument already failed.
    fn select_bound(
        &mut self,
        subject: &str,
        noun: &str,
        method: &str,
        holes: &[Ty],
        bounds: &[TraitRef],
        span: &Span,
    ) -> Option<usize> {
        let chosen = self.agreeing_bound(holes, bounds);
        if chosen.is_some()
            || holes
                .iter()
                .any(|hole| self.subst.resolve(hole).contains_error())
        {
            return chosen;
        }
        let mut shown: Vec<String> = bounds
            .iter()
            .map(|bound| format!("`{}`", self.trait_ref_display(bound)))
            .collect();
        shown.sort_unstable();
        self.report_error(
            TypeErrorKind::AmbiguousTraitMethod,
            span,
            format!(
                "ambiguous associated function `{method}` on `{subject}`: the arguments do not \
                 choose one of its {noun} {}",
                shown.join(", ")
            ),
        );
        None
    }

    fn agreeing_bound(&mut self, holes: &[Ty], bounds: &[TraitRef]) -> Option<usize> {
        let mut agreeing = (0..bounds.len()).filter(|&index| {
            let snapshot = self.subst.snapshot();
            let agree = bounds[index]
                .args
                .iter()
                .zip(holes)
                .all(|(arg, hole)| self.try_unify_with_owner_identity(arg, hole));
            self.subst.restore(snapshot);
            agree
        });
        let chosen = agreeing.next()?;
        if agreeing.next().is_some() {
            return None;
        }
        for (arg, hole) in bounds[chosen].args.iter().zip(holes) {
            self.try_unify_with_owner_identity(arg, hole);
        }
        Some(chosen)
    }

    /// The `From` conversion a bound on the binder `target` provides from
    /// `source` at a failure edge (`F: From<E>`), as the static call the edge
    /// makes.
    pub(in crate::check) fn binder_from_conversion(
        &mut self,
        target: crate::ParamHead,
        source: &Ty,
    ) -> Option<BinderTraitCall> {
        let from = self.lang_trait(crate::LangItem::From)?;
        let wanted = TraitRef {
            trait_id: from,
            args: vec![source.clone()],
            assoc: Vec::new(),
        };
        if !self.param_carries_bound(target.id, &wanted) {
            return None;
        }
        let method = self
            .lang_items
            .get(crate::LangItem::FromFrom.key())
            .and_then(|binding| binding.method_id)?;
        Some(BinderTraitCall {
            target: CallTarget::static_trait(from, method),
            self_param: target,
            trait_args: vec![source.clone()],
        })
    }
}
