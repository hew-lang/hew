//! Checker methods grouped by responsibility: named method resolution.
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
use crate::check::calls::SignatureArgApplication;
use crate::check::dispatch::resolve_method_call;
use crate::check::types::GenericCallee;
use crate::check::types::{BareActorResolution, DeferredBuiltinCloneAdmission, DeferredWireCodec};
use crate::method_resolution::{
    collect_method_sigs_for_receiver, instantiate_stdlib_method_sig, lookup_builtin_method_sig,
    lookup_named_method_sig as shared_lookup_named_method_sig,
};
use crate::runtime_call::{FloatMethodOp, IntArithKind, IntBitOp, IntMethodWidth};
use crate::stdlib::{STD_NET_CONNECTION, STD_NET_LISTENER};
use crate::BuiltinType;

impl Checker {
    pub(in crate::check) fn lookup_named_method_sig(
        &mut self,
        head: crate::TypeHead,
        type_args: &[Ty],
        method: &str,
    ) -> Option<FnSig> {
        let receiver = Ty::named_head(head, type_args.to_vec());
        match self.select_method(&receiver, method) {
            crate::check::dispatch_table::MethodSelection::Unique(
                _,
                declaration,
                impl_arguments,
            ) => {
                return self.selected_dot_method_sig(
                    &receiver,
                    declaration,
                    impl_arguments.as_deref(),
                );
            }
            crate::check::dispatch_table::MethodSelection::Ambiguous(_) => return None,
            crate::check::dispatch_table::MethodSelection::Missing => {}
        }
        shared_lookup_named_method_sig(
            &self.defs,
            &self.type_defs,
            self.sigs(),
            head,
            type_args,
            method,
        )
        .or_else(|| {
            let target = self
                .type_aliases
                .get(&head.nominal()?.declaration())?
                .instantiate(type_args)?;
            crate::method_resolution::lookup_method_sig(
                &self.defs,
                &self.type_defs,
                self.sigs(),
                &target,
                method,
            )
        })
        .or_else(|| {
            self.module_registry
                .resolve_handle_method_sig(head.registry_key(), method)
                .map(|(_c_symbol, params, return_type, canonical_owner)| {
                    // The registry's own projection sees only the loaded
                    // module and its imports, so a nominal that module
                    // neither declares nor imports (`stream.Sink` reached
                    // from `std.net.http`) comes back at the legacy short
                    // owner while source resolution mints the complete one.
                    // Re-resolve through the shared ladder so a method
                    // signature and the source around it name one owner
                    // (rc1-F1 stage D, registry producer).
                    FnSig {
                        params: params
                            .iter()
                            .map(|parameter| {
                                parameter.map(|ty| {
                                    self.canonicalize_registry_signature(ty, &canonical_owner, &[])
                                })
                            })
                            .collect(),
                        return_type: self.canonicalize_registry_signature(
                            &return_type,
                            &canonical_owner,
                            &[],
                        ),
                        ..FnSig::default()
                    }
                })
        })
    }

    /// The receiver declaration a dot call dispatches on and, when the
    /// receiver's arguments are known, its exact instance.
    pub(in crate::check) fn dispatch_receiver(
        &self,
        receiver: &Ty,
    ) -> Option<(crate::TypeHead, Option<crate::ReceiverInstance>)> {
        let resolved = self.subst.resolve(receiver);
        let head_only = match &resolved {
            Ty::Named { head, .. } => Ty::named_head(*head, Vec::new()),
            other => other.clone(),
        };
        let head = ResolvedTy::from_ty(&head_only)
            .ok()?
            .impl_receiver_instance()?
            .head;
        let instance = ResolvedTy::from_ty(&resolved.materialize_literal_defaults())
            .ok()
            .and_then(|ty| ty.impl_receiver_instance());
        Some((head, instance))
    }

    /// Select a dot-call method. Dispatch discovers the owners, then the
    /// impl proof tests each owner's applicable receiver patterns.
    pub(in crate::check) fn select_method(
        &mut self,
        receiver: &Ty,
        method: &str,
    ) -> crate::check::dispatch_table::MethodSelection {
        use crate::check::dispatch_table::{MethodOwner, MethodSelection};
        let Some((head, instance)) = self.dispatch_receiver(receiver) else {
            return MethodSelection::Missing;
        };
        let name = Symbol::intern(method);
        if let Some(declaration) = self.dispatch.inherent_method(head, instance.as_ref(), name) {
            return MethodSelection::Unique(MethodOwner::Inherent, declaration, None);
        }
        let mut owners: Vec<_> = self
            .dispatch
            .methods_of(head)
            .filter_map(|(entry_name, owner, _)| match owner {
                MethodOwner::Trait(trait_id) if entry_name == name => Some(trait_id),
                _ => None,
            })
            .collect();
        owners.sort_unstable();
        owners.dedup();
        let mut candidates = Vec::new();
        let mut bindings = None;
        for owner in owners {
            match self.select_trait_method_by_name(receiver, owner, method) {
                MethodSelection::Unique(_, declaration, impl_arguments) => {
                    candidates.push((owner, declaration));
                    bindings = impl_arguments;
                }
                MethodSelection::Ambiguous(methods) => candidates.extend(methods),
                MethodSelection::Missing => {}
            }
        }
        match candidates.as_slice() {
            [] => MethodSelection::Missing,
            [(owner, declaration)] => {
                MethodSelection::Unique(MethodOwner::Trait(*owner), *declaration, bindings)
            }
            _ => MethodSelection::Ambiguous(candidates),
        }
    }

    pub(in crate::check) fn select_trait_method_by_name(
        &mut self,
        receiver: &Ty,
        owner: crate::DefId,
        method: &str,
    ) -> crate::check::dispatch_table::MethodSelection {
        use crate::check::dispatch_table::{MethodOwner, MethodSelection};
        let Some(slot) = self.impl_method_slot(owner, method) else {
            return MethodSelection::Missing;
        };
        let candidates = self.impl_method_candidates(receiver, &TraitRef::bare(owner), slot);
        match candidates.as_slice() {
            [] => MethodSelection::Missing,
            [(declaration, impl_arguments)] => MethodSelection::Unique(
                MethodOwner::Trait(owner),
                *declaration,
                Some(impl_arguments.clone()),
            ),
            _ => MethodSelection::Ambiguous(
                candidates
                    .into_iter()
                    .map(|(declaration, _)| (owner, declaration))
                    .collect(),
            ),
        }
    }

    pub(in crate::check) fn checked_method_sig(
        &mut self,
        receiver: &Ty,
        method: &str,
    ) -> Option<FnSig> {
        let crate::check::dispatch_table::MethodSelection::Unique(_, declaration, impl_arguments) =
            self.select_method(receiver, method)
        else {
            return None;
        };
        self.selected_dot_method_sig(receiver, declaration, impl_arguments.as_deref())
    }

    pub(super) fn selected_source_call_sig(
        &self,
        receiver: &Ty,
        declaration: crate::DefId,
        impl_arguments: Option<&[Ty]>,
    ) -> Option<FnSig> {
        if impl_arguments.is_some() {
            self.fn_sigs.get(&declaration).cloned()
        } else {
            self.selected_method_sig(receiver, declaration)
        }
    }

    /// Instantiate a signature for callers that inspect it without applying a call.
    pub(in crate::check) fn selected_dot_method_sig(
        &self,
        receiver: &Ty,
        declaration: crate::DefId,
        impl_arguments: Option<&[Ty]>,
    ) -> Option<FnSig> {
        let Some(arguments) = impl_arguments else {
            return self.selected_method_sig(receiver, declaration);
        };
        let sig = self.fn_sigs.get(&declaration)?.clone();
        let substitutions = sig
            .type_params
            .iter()
            .copied()
            .zip(arguments.iter().cloned())
            .collect();
        Some(crate::method_resolution::apply_method_receiver_substitution(sig, &substitutions))
    }

    /// The signature of a selected source method, instantiated for the
    /// receiver's type arguments.
    pub(in crate::check) fn selected_method_sig(
        &self,
        receiver: &Ty,
        declaration: crate::DefId,
    ) -> Option<FnSig> {
        let mut sig = self.fn_sigs.get(&declaration)?.clone();
        if sig.inferred_return {
            sig.return_type = self.subst.resolve(&sig.return_type);
        }
        let Ty::Named { args, .. } = receiver else {
            return Some(sig);
        };
        let type_params = self
            .type_def_view()
            .of_ty(receiver)
            .map(|type_def| type_def.type_params.clone())
            .unwrap_or_default();
        Some(crate::method_resolution::instantiate_named_method_sig(
            sig,
            &type_params,
            args,
        ))
    }

    /// Report a dot call two traits' methods answer with no inherent method
    /// to prefer (R1).
    pub(in crate::check) fn report_ambiguous_method(
        &mut self,
        receiver: &Ty,
        method: &str,
        traits: &[(crate::DefId, crate::DefId)],
        span: &Span,
    ) {
        let names: Vec<&str> = traits
            .iter()
            .map(|(declaring, _)| self.defs.path(*declaring))
            .collect();
        if let [(first, _), rest @ ..] = traits {
            if rest.iter().all(|(declaring, _)| declaring == first) {
                let name = names[0];
                self.report_error_with_suggestions(
                    TypeErrorKind::AmbiguousTraitMethod,
                    span,
                    format!(
                        "ambiguous method `{method}` on `{}`: it implements `{name}` more than \
                         once, and a call by name cannot choose between the impls",
                        receiver.user_facing(),
                    ),
                    vec!["give the impls distinct method names".to_string()],
                );
                return;
            }
        }
        self.report_error_with_suggestions(
            TypeErrorKind::AmbiguousTraitMethod,
            span,
            format!(
                "ambiguous method `{method}` on `{}`: traits {} both provide it",
                receiver.user_facing(),
                names
                    .iter()
                    .map(|name| format!("`{name}`"))
                    .collect::<Vec<_>>()
                    .join(" and ")
            ),
            names
                .iter()
                .map(|name| format!("call it as `{name}.{method}(value)` or through a bound"))
                .collect(),
        );
    }

    /// Resolve a source method through its checked receiver and declaration.
    pub(in crate::check) fn try_resolve_source_method(
        &mut self,
        receiver_ty: &Ty,
        method: &str,
        args: &[CallArg],
        span: &Span,
    ) -> Option<Ty> {
        let (name, type_args) = match receiver_ty {
            Ty::Named { head, args } => (head.registry_key(), args.as_slice()),
            primitive => (primitive.canonical_lowering_name()?, &[][..]),
        };
        let canonical_name = self
            .canonical_nominal_name(name)
            .unwrap_or_else(|| name.to_string());
        let (sig, selected, impl_arguments) = match self.select_method(receiver_ty, method) {
            crate::check::dispatch_table::MethodSelection::Unique(
                _,
                declaration,
                impl_arguments,
            ) => {
                let sig = self.selected_source_call_sig(
                    receiver_ty,
                    declaration,
                    impl_arguments.as_deref(),
                )?;
                (sig, Some(declaration), impl_arguments)
            }
            crate::check::dispatch_table::MethodSelection::Ambiguous(traits) => {
                for arg in args {
                    let (expr, arg_span) = arg.expr();
                    self.synthesize(expr, arg_span);
                }
                self.report_ambiguous_method(receiver_ty, method, &traits, span);
                return Some(Ty::Error);
            }
            crate::check::dispatch_table::MethodSelection::Missing
                if matches!(receiver_ty, Ty::Named { .. }) =>
            {
                (
                    self.lookup_named_method_sig(receiver_ty.head()?, type_args, method)?,
                    None,
                    None,
                )
            }
            crate::check::dispatch_table::MethodSelection::Missing => return None,
        };
        if self.refuse_associated_dot_call(&sig, name, method, args, span) {
            return Some(Ty::Error);
        }
        let return_type = self
            .apply_instantiated_call_signature_with_assoc(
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
                    declaration: selected,
                    type_name: &canonical_name,
                    method,
                    receiver: impl_arguments.as_deref().map_or(
                        crate::check::types::MethodReceiver::TypeArguments(type_args),
                        crate::check::types::MethodReceiver::ImplArguments,
                    ),
                }),
            )
            .return_type;
        // The successful signature lookup and the emitted impl body must use
        // the same declaration identity.  In particular, a fielded resource
        // wrapper such as `std.text.regex.Pattern` deliberately cannot be
        // rewritten to its raw handle extern: its source impl forwards
        // `self.handle` and reconstructs wrappers where needed.  Resolve the
        // canonical, source-qualified impl key here, at the lookup boundary,
        // rather than making HIR rediscover it from a presentation name.
        match selected {
            Some(declaration) => {
                self.record_selected_method_rewrite(receiver_ty, method, declaration, &sig, span);
            }
            None => self.record_named_source_method_rewrite(receiver_ty, method, &sig, span),
        }
        Some(return_type)
    }

    /// The key a named type's source method is published under in
    /// `impl_method_declaration_ids`.  A concrete specialisation takes its own
    /// mangled receiver key; every other receiver keeps the plain one.
    pub(in crate::check) fn named_source_method_dispatch_key(
        &self,
        receiver_ty: &Ty,
        method: &str,
    ) -> Option<String> {
        let Ty::Named {
            head,
            args: type_args,
        } = receiver_ty
        else {
            return None;
        };
        let name = head.registry_key();
        let canonical_name = self
            .canonical_nominal_name(name)
            .unwrap_or_else(|| name.to_string());
        let method_key = format!("{canonical_name}::{method}");
        if type_args.is_empty() {
            return Some(method_key);
        }
        Some(
            type_args
                .iter()
                .map(|ty| ResolvedTy::from_ty(&self.subst.resolve(ty)).ok())
                .collect::<Option<Vec<_>>>()
                .as_ref()
                .and_then(|args| crate::resolved_ty::mangle_impl_self_name(&canonical_name, args))
                .map(|owner| format!("{owner}::{method}"))
                .filter(|key| self.impl_method_declaration_ids.contains_key(key))
                .unwrap_or(method_key),
        )
    }

    /// Record a direct call to the exact source implementation that supplied
    /// a named-method signature.  This is intentionally keyed only by the
    /// checker-owned declaration map: same-leaf user types and registry
    /// aliases cannot mint an imported stdlib impl dispatch.
    pub(super) fn record_named_source_method_rewrite(
        &mut self,
        receiver_ty: &Ty,
        method: &str,
        sig: &FnSig,
        span: &Span,
    ) {
        let Ty::Named { head, .. } = receiver_ty else {
            return;
        };
        let Some(dispatch_key) = self.named_source_method_dispatch_key(receiver_ty, method) else {
            return;
        };
        let Some(declaration) = self.impl_method_declaration_ids.get(&dispatch_key).copied() else {
            return;
        };
        let consumes_receiver = sig.consumes_receiver
            || self.method_discharges_resource(*head, Some(declaration), method, sig);
        self.record_method_call_rewrite(
            span,
            MethodCallRewrite::RewriteToFunction {
                target: CallTarget::impl_method(declaration),
                c_symbol: dispatch_key,
                descriptor: None,
                extern_identity: None,
                consumes_receiver,
                requires_mutable_receiver: sig.requires_mutable_receiver,
                receiver_update: sig.receiver_update,
                returns_receiver_identity: sig.returns_receiver_identity,
            },
        );
    }

    /// Record a direct call to the source method dispatch selected.
    pub(super) fn record_selected_method_rewrite(
        &mut self,
        receiver_ty: &Ty,
        method: &str,
        declaration: crate::DefId,
        sig: &FnSig,
        span: &Span,
    ) {
        let consumes_receiver = sig.consumes_receiver
            || matches!(receiver_ty, Ty::Named { head, .. }
                if self.method_discharges_resource(*head, Some(declaration), method, sig));
        self.record_method_call_rewrite(
            span,
            MethodCallRewrite::RewriteToFunction {
                target: CallTarget::impl_method(declaration),
                c_symbol: self.defs.path(declaration).to_string(),
                descriptor: None,
                extern_identity: None,
                consumes_receiver,
                requires_mutable_receiver: sig.requires_mutable_receiver,
                receiver_update: sig.receiver_update,
                returns_receiver_identity: sig.returns_receiver_identity,
            },
        );
    }

    #[allow(
        clippy::too_many_lines,
        reason = "handles all named-type method dispatch; splitting would scatter related intercepts"
    )]
    pub(in crate::check) fn check_named_method_fallback(
        &mut self,
        receiver_ty: &Ty,
        method_name: &str,
        args: &[CallArg],
        span: &Span,
        type_display_name: &str,
    ) -> Ty {
        if let Some(ty) = self.try_resolve_source_method(receiver_ty, method_name, args, span) {
            if let Ty::Named { head, .. } = receiver_ty {
                // If the receiver type is a registered actor declaration AND
                // the resolved method is a receive handler (tracked in
                // `actor_receive_methods`), this dispatch crosses the
                // actor mailbox boundary. Record the per-arg alias-vs-copy
                // decision so codegen does not have to guess. Non-receive
                // `methods` declared on the same actor (also keyed
                // `{Actor}::{name}` in `fn_sigs`) stay on the regular
                // method-call path.
                let actor_handler = self
                    .head_type_def(*head)
                    .is_some_and(|td| td.kind == TypeDefKind::Actor)
                    .then(|| {
                        self.actor_member(*head, method_name, crate::DeclarationKind::ActorReceive)
                    })
                    .flatten();
                if let Some(handler) = actor_handler {
                    self.record_method_call_receiver_kind(
                        span,
                        MethodCallReceiverKind::ActorInstance { head: *head },
                    );
                    self.enforce_actor_method_send_args(args);
                    return self.record_actor_method_dispatch(span, handler, ty.clone());
                }
                self.record_method_call_receiver_kind(
                    span,
                    MethodCallReceiverKind::NamedTypeInstance { head: *head },
                );
            }
            self.record_handle_method_call_rewrite_if_any(
                receiver_ty,
                method_name,
                None,
                args,
                span,
            );
            return ty;
        }

        // Fn-typed field call: `w.cb(args)` where `cb` is a record field of
        // function type dispatches as a field-load + closure call, not a
        // method lookup. Pre-validated here (arity + per-arg types against
        // the field's signature) and recorded as a structured rewrite so HIR
        // never guesses (`checker-codegen-pattern-contract`). A field that
        // exists but is NOT fn-typed falls through to `UndefinedMethod` —
        // the gate keeps rejecting what it claims to.
        if let Some(ret_ty) = self.try_record_fn_field_call(receiver_ty, method_name, args, span) {
            return ret_ty;
        }

        // `clone` on a user-defined record type: intercept before `UndefinedMethod`
        // and record a `RecordCloneInplace` rewrite when the record is admissible
        // (no opaque fields, not a generic record, not an enum/actor/machine).
        // Fail closed with a named diagnostic for unclonable shapes (opaque fields,
        // generic params). LESSONS: `checker-authority`, `admit-only-what-you-lower`,
        // `unclonable-leaf-fails-closed-transitively`.
        if method_name == "clone" && args.is_empty() {
            if let Ty::Named {
                head: head @ (crate::TypeHead::Nominal(_) | crate::TypeHead::Param(_)),
                args: type_args,
                ..
            } = receiver_ty
            {
                let name = head.registry_key();
                match self.record_clone_admissibility(*head, type_args, span) {
                    RecordCloneAdmissibility::Admissible => {
                        let record_ty = receiver_ty.clone();
                        self.record_method_call_rewrite(
                            span,
                            MethodCallRewrite::RecordCloneInplace {
                                record_name: name.to_string(),
                            },
                        );
                        // Seed for codegen's `emit_state_clone_drop_synthesis`.
                        // Bare-seed MONOMORPHIC records only: a generic
                        // instantiation (`type_args` present) is keyed by its
                        // monomorphised layout (`Pair$$i64$i64`) in MIR and
                        // seeded from the `RecordCloneInplace` walk in codegen
                        // (`collect_record_clone_inplace_seeds`). The bare name
                        // names no monomorphic layout, so seeding it here would
                        // register a dead key. This mirrors the MIR keying
                        // (`monomorphic_user_record_key`, `args.is_empty()`).
                        if type_args.is_empty()
                            && !self.user_clone_record_seeds.iter().any(|seed| seed == name)
                        {
                            self.user_clone_record_seeds.push(name.to_string());
                        }
                        return record_ty;
                    }
                    RecordCloneAdmissibility::OpaqueField {
                        opaque_name,
                        member,
                    } => {
                        // Synthesize args (none here) for error-recovery symmetry.
                        self.report_error(
                            TypeErrorKind::UndefinedMethod,
                            span,
                            format!(
                                "type `{name}` cannot be cloned because member `{member}` contains \
                                 opaque value `{opaque_name}`"
                            ),
                        );
                        return Ty::Error;
                    }
                    RecordCloneAdmissibility::AffineValue {
                        type_name,
                        marker,
                        member,
                    } => {
                        let receiver_name = receiver_ty.user_facing().to_string();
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
                            TypeErrorKind::UndefinedMethod,
                            span,
                            format!(
                                "type `{}` cannot be cloned because member `{member}` of type `{}` \
                                 has no Clone capability",
                                receiver_ty.user_facing(),
                                member_ty.user_facing()
                            ),
                        );
                        return Ty::Error;
                    }
                    RecordCloneAdmissibility::GenericRecord => {
                        self.report_error(
                            TypeErrorKind::UndefinedMethod,
                            span,
                            format!(
                                "generic record `{name}` has no clone operation; \
                                 cloning requires a monomorphic record"
                            ),
                        );
                        return Ty::Error;
                    }
                    RecordCloneAdmissibility::AbstractParamClone => {
                        // Bare type param `x: T` with `T: Clone`. Record the
                        // clone rewrite but DO NOT seed `user_clone_record_seeds`
                        // — `T` names no monomorphic record layout; codegen
                        // would synthesise a dead `__hew_record_clone_inplace_T`.
                        // The concrete copy path is selected per-mono in MIR
                        // (`subst_ty(T)` → value-class dispatch).
                        let param_ty = receiver_ty.clone();
                        self.record_method_call_rewrite(
                            span,
                            MethodCallRewrite::RecordCloneInplace {
                                record_name: name.to_string(),
                            },
                        );
                        return param_ty;
                    }
                    RecordCloneAdmissibility::EnumClone { enum_name } => {
                        // A user enum routes through the SAME rewrite + HIR node
                        // as a record clone; MIR demuxes record-vs-enum by the
                        // resolved monomorphised layout (`enum_clone_layout_key`)
                        // and emits `EnumCloneInplace`, lowered to
                        // `__hew_enum_clone_inplace_<E>`. No bare-name seed: the
                        // enum clone-site is seeded from the `EnumCloneInplace`
                        // walk in the MIR thunk registry (`collect_enum_clone_inplace_seeds`),
                        // keyed by the monomorphised layout, so a generic
                        // instantiation never registers a dead bare key.
                        let enum_ty = receiver_ty.clone();
                        self.record_method_call_rewrite(
                            span,
                            MethodCallRewrite::RecordCloneInplace {
                                record_name: enum_name,
                            },
                        );
                        return enum_ty;
                    }
                    RecordCloneAdmissibility::NotARecord => {
                        // Fall through to `UndefinedMethod` below for non-record
                        // Named types (actors, machines, etc.); enums are
                        // handled by the `EnumClone` arm above.
                    }
                }
            }
        }

        // Synthesize args for error recovery so independent arg diagnostics are not suppressed.
        for arg in args {
            let (expr, sp) = arg.expr();
            self.synthesize(expr, sp);
        }
        self.report_error_with_suggestions(
            TypeErrorKind::UndefinedMethod,
            span,
            format!("no method `{method_name}` on {type_display_name}"),
            self.similar_methods(receiver_ty, method_name),
        );
        Ty::Error
    }

    /// Recognise `receiver.field(args)` where `field` resolves to a record
    /// field of function/closure type. Returns the call's type (the field
    /// signature's return type) after checking arity and arguments, or
    /// `None` when the receiver is not a record, the field does not exist,
    /// or the field is not function-typed (the caller's `UndefinedMethod`
    /// fall-through then applies).
    pub(super) fn try_record_fn_field_call(
        &mut self,
        receiver_ty: &Ty,
        method_name: &str,
        args: &[CallArg],
        span: &Span,
    ) -> Option<Ty> {
        let Ty::Named {
            head: head @ (crate::TypeHead::Nominal(_) | crate::TypeHead::Param(_)),
            args: type_args,
            ..
        } = receiver_ty
        else {
            return None;
        };
        let type_def = self.head_type_def(*head)?.clone();
        let name = &type_def.name;
        let field_ty = type_def.fields.get(method_name)?;
        let field_ty =
            Self::instantiate_type_def_member(field_ty, &type_def.type_params, type_args);
        if !self.check_record_field_visible(*head, method_name, span) {
            return Some(Ty::Error);
        }
        let resolved_field = self.subst.resolve(&field_ty);
        // A record field holding a lambda-actor handle answers a call the same
        // way the handle does: `job.run(3)` is the completion call on the
        // stored handle, not an indirect function call.
        if let Ty::Named {
            args: ref type_args,
            head: crate::TypeHead::Builtin(crate::BuiltinType::ActorFn),
            ..
        } = resolved_field
        {
            if type_args.len() == 2 {
                let type_args = type_args.clone();
                let call =
                    self.check_lambda_actor_call(&resolved_field, &type_args, args, span, None);
                // The delivery receiver is the field read, so record the
                // field's exact type for the lowering that builds it.
                self.record_fn_field_rewrite(&resolved_field, span);
                return Some(call);
            }
        }
        if let Some(sig) = Self::generic_callable_signature(&resolved_field) {
            let owner = self.generic_callable_owner(&resolved_field);
            self.record_direct_call_target(span, CallTarget::IndirectFunctionValue);
            let applied = self.apply_instantiated_call_signature_with_assoc(
                &sig,
                None,
                args,
                span,
                SignatureArgApplication::PositionalOnly {
                    arity_context: format!("field `{method_name}` on `{name}`"),
                },
                true,
                owner.map(|declaration| GenericCallee::Function { declaration }),
            );
            self.record_fn_field_rewrite(&resolved_field, span);
            return Some(applied.return_type);
        }
        let (params, ret) = match &resolved_field {
            Ty::Function { params, ret, .. } | Ty::Closure { params, ret, .. } => {
                (params.clone(), (**ret).clone())
            }
            _ => return None,
        };
        self.record_direct_call_target(span, CallTarget::IndirectFunctionValue);
        if args.len() != params.len() {
            self.report_error(
                TypeErrorKind::ArityMismatch,
                span,
                format!(
                    "field `{method_name}` on `{name}` is `{}` and takes {} argument(s), \
                     but {} were supplied",
                    resolved_field.user_facing(),
                    params.len(),
                    args.len()
                ),
            );
            return Some(Ty::Error);
        }
        for (arg, param_ty) in args.iter().zip(params.iter()) {
            let (expr, sp) = arg.expr();
            self.check_against(expr, sp, &param_ty.ty);
            self.record_argument_consumption(param_ty.ownership, expr, sp);
        }
        self.record_fn_field_rewrite(&resolved_field, span);
        Some(ret)
    }

    fn record_fn_field_rewrite(&mut self, field_ty: &Ty, span: &Span) {
        self.record_typed_rewrite(span, std::slice::from_ref(field_ty), |types| {
            let [field_ty] = types.try_into().expect("one field type");
            MethodCallRewrite::RecordFnFieldCall { field_ty }
        });
    }

    /// Extract the signed value of a syntactic integer-literal expression,
    /// folding a single leading unary negation (`-2` parses as
    /// `Unary { Negate, Literal::Integer(2) }`).  Returns `None` for any
    /// non-literal expression — those are validated at runtime, never const.
    pub(in crate::check) fn literal_integer_value(expr: &Expr) -> Option<i128> {
        match expr {
            Expr::Literal(Literal::Integer { value, .. }) => Some(*value),
            Expr::Unary {
                op: UnaryOp::Negate,
                operand,
            } => match &operand.0 {
                Expr::Literal(Literal::Integer { value, .. }) => value.checked_neg(),
                _ => None,
            },
            _ => None,
        }
    }

    pub(in crate::check) fn similar_methods(
        &self,
        receiver_ty: &Ty,
        method_name: &str,
    ) -> Vec<String> {
        let methods =
            collect_method_sigs_for_receiver(&self.defs, &self.type_defs, self.sigs(), receiver_ty);
        let names = || methods.iter().map(|(name, _)| name.as_str());
        let similar = crate::error::find_similar(method_name, names());
        if !similar.is_empty() {
            return similar;
        }
        let Some(alias) = foreign_method_alias(method_name) else {
            return Vec::new();
        };
        names()
            .any(|name| name == alias)
            .then(|| alias.to_string())
            .into_iter()
            .collect()
    }

    /// Type-check a method call on `Duplex<S, R>`.
    ///
    /// Wired methods:
    ///   - `.send(msg: S)` → `Result<(), SendError>`  — verifies `S: @send`.
    ///   - `.try_send(msg: S)` → `Result<(), SendError>` — non-blocking; same
    ///     Send bound as `.send()`; returns `SendError::Full` if at capacity.
    ///   - `.recv()` → `Result<R, RecvError>`.
    ///   - `.try_recv()` → `Result<R, RecvError>` — non-blocking; returns
    ///     `RecvError::Empty` if no message is waiting.
    ///   - `.send_half()` → `SendHalf<S>`  — consuming; moves the receiver.
    ///   - `.recv_half()` → `RecvHalf<R>`  — consuming; moves the receiver.
    ///   - `.close()` → `Result<(), CloseError>`  — consuming; moves the receiver.
    ///
    /// Lambda-actor handles type as `Duplex<Msg, Reply>` underneath, so this
    /// function handles both raw-duplex and lambda-actor method calls.
    ///
    /// Unknown methods fall through to a targeted `UndefinedMethod` error.
    #[allow(
        clippy::too_many_arguments,
        clippy::too_many_lines,
        reason = "mirrors check_stream_method arity; all params are load-bearing; \
                  the match arms each encode a distinct method contract"
    )]
    /// Type-check a method call on `actor(M) -> R` — the lambda-actor handle.
    ///
    /// Wired methods (the actor surface, NOT the channel surface):
    ///   - `.send(msg: M)` → `Result<(), SendError>` (tell-shaped, R = ()) or
    ///     `Result<R, AskError>` (ask-shaped). Verifies `M: @send`. Secondary
    ///     surface to the canonical call-syntax `handle(msg)`.
    ///   - `.close()` → `()` — consuming; moves the handle. Deliberately returns
    ///     plain `()` rather than `Result<(), CloseError>` (unlike `Duplex::close`):
    ///     the lambda-actor release is unconditionally successful, and the
    ///     `CloseError` layout is not yet codegen-able.
    ///
    /// `.recv()` / `.try_recv()` / `.try_send()` / `.send_half()` / `.recv_half()`
    /// are NOT a lambda-actor surface: a lambda actor is not a channel. The caller
    /// never reads the actor's mailbox, and an actor handle cannot be split in two.
    /// These names are rejected with a targeted `UndefinedMethod` diagnostic.
    pub(in crate::check) fn check_lambda_pid_method(
        &mut self,
        type_args: &[Ty],
        receiver_ty: &Ty,
        _receiver: &Spanned<Expr>,
        method: &str,
        args: &[CallArg],
        span: &Span,
    ) -> Ty {
        // Extract M and R from the `actor(M) -> R` handle; fabricate fresh vars if malformed.
        let (m_ty, _r_ty) = if let [m, r] = type_args {
            (m.clone(), r.clone())
        } else {
            for arg in args {
                let (expr, sp) = arg.expr();
                self.synthesize(expr, sp);
            }
            self.report_error(
                TypeErrorKind::InvalidOperation,
                span,
                "internal error: actor(M) -> R handle type has wrong arity".to_string(),
            );
            return Ty::Error;
        };

        if method != "send" {
            // Synthesize args for error recovery.
            for arg in args {
                let (expr, sp) = arg.expr();
                self.synthesize(expr, sp);
            }
            self.report_error(
                TypeErrorKind::UndefinedMethod,
                span,
                format!(
                    "no method `{method}` on `{}`; \
                     a lambda actor is not a channel — supported methods: \
                     send (the canonical call surface is `handle(msg)`)",
                    receiver_ty.user_facing()
                ),
            );
            return Ty::Error;
        }
        if args.len() != 1 {
            self.report_error(
                    TypeErrorKind::ArityMismatch,
                    span,
                    format!(
                        "`send` on an actor handle expects one argument (the message), but {} were supplied",
                        args.len()
                    ),
                );
        }
        // Check the argument against M (the message type) when present so
        // the caller still gets the most specific message-type diagnostic
        // alongside any arity error.
        if let Some(arg) = args.first() {
            let (expr, sp) = arg.expr();
            let ty = self.check_against(expr, sp, &m_ty);
            // Enforce Send bound: the message crosses the actor boundary.
            let resolved = self.subst.resolve(&ty);
            self.enforce_actor_boundary_send(expr, sp, span, &resolved);
        }
        // Synthesize extra args for recovery diagnostics, but do not accept
        // them: MIR only lowers the receiver plus the first message arg.
        for arg in args.iter().skip(1) {
            let (expr, sp) = arg.expr();
            self.synthesize(expr, sp);
        }
        // `.send(msg)` is the same completion call as `handle(msg)`,
        // so it publishes the same dispatch and yields the same
        // envelope rather than a second spelling with its own
        // delivery and error type.
        self.check_lambda_actor_call(receiver_ty, type_args, args, span, None)
    }

    pub(in crate::check) fn ty_to_dispatch_pattern(&self, ty: &Ty) -> TyPattern {
        let resolved = self.subst.resolve(ty).materialize_literal_defaults();
        if let Some(name) = Self::dispatch_primitive_pattern_name(&resolved) {
            return TyPattern::Primitive(name.to_string());
        }
        match resolved {
            Ty::Tuple(items) => TyPattern::Tuple(
                items
                    .iter()
                    .map(|item| self.ty_to_dispatch_pattern(item))
                    .collect(),
            ),
            Ty::Named {
                head: crate::TypeHead::Param(parameter),
                args,
            } if args.is_empty() => TyPattern::Parameter(parameter),
            Ty::Named { head, args } => TyPattern::Named {
                head,
                args: args
                    .iter()
                    .map(|arg| self.ty_to_dispatch_pattern(arg))
                    .collect(),
            },
            other => TyPattern::Primitive(other.user_facing().to_string()),
        }
    }
}

/// The Hew name of a method other languages spell differently, such as
/// `len` for `length`.
pub(in crate::check) fn foreign_method_alias(method: &str) -> Option<&'static str> {
    Some(match method {
        "length" | "size" | "count" => "len",
        "toUpperCase" | "upper" | "uppercase" | "to_uppercase" => "to_upper",
        "toLowerCase" | "lower" | "lowercase" | "to_lowercase" => "to_lower",
        "strip" => "trim",
        "add" | "push_back" => "push",
        "includes" | "has" => "contains",
        "isEmpty" => "is_empty",
        "startsWith" => "starts_with",
        "endsWith" => "ends_with",
        "indexOf" => "find",
        _ => return None,
    })
}
