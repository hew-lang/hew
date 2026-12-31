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
    /// Tie a failed lookup to this parameter's declaration. Never choose
    /// between unrelated traits that happen to declare the same method.
    pub(super) fn advise_method_bound(
        &mut self,
        ty: &Ty,
        method: &str,
        spellings: &[String],
        help: &mut Vec<String>,
    ) -> bool {
        let Ty::Named {
            head: crate::TypeHead::Param(parameter),
            ..
        } = ty
        else {
            return false;
        };
        let Some(file) = self.current_declaration_module() else {
            return false;
        };
        let names = self
            .scopes
            .visible_names(file, |binding| matches!(binding, scope::Binding::Trait(_)));
        let mut traits = Vec::new();
        for name in names {
            let Some(scope::Resolution::Def(id)) =
                self.scopes.lookup_type_path(file, &[name.as_str()])
            else {
                continue;
            };
            let Some(info) = self.trait_info(id) else {
                continue;
            };
            for item in &info.methods {
                let declared = item.name.name.as_str();
                if declared == method {
                    traits.push(name);
                } else if spellings.iter().any(|candidate| candidate == declared)
                    && self
                        .active_bounds_of(parameter.id)
                        .iter()
                        .any(|bound| bound.trait_id == id)
                {
                    help.push(format!("trait `{name}` declares `{declared}`"));
                }
            }
        }
        if traits.is_empty() {
            return false;
        }
        let candidates = traits
            .iter()
            .map(|name| format!("`{}: {name}`", parameter.spelling))
            .collect::<Vec<_>>()
            .join(" or ");
        let advice = format!("for `{method}`, consider the bound {candidates}");
        if let Some((module, span)) = self.diagnostic_sites.unknown_bounds.get(&parameter.id) {
            if let Some(error) = self.errors.iter_mut().find(|e| {
                e.kind == TypeErrorKind::UndefinedType
                    && e.source_module == *module
                    && e.span == *span
            }) {
                if !error.suggestions.contains(&advice) {
                    error.suggestions.push(advice);
                }
                return true;
            }
        }
        help.push(advice);
        false
    }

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
            crate::check::dispatch_table::MethodSelection::Ambiguous(_)
            | crate::check::dispatch_table::MethodSelection::AmbiguousExtensions(_)
            | crate::check::dispatch_table::MethodSelection::Hidden(_) => return None,
            crate::check::dispatch_table::MethodSelection::Missing => {}
        }
        // The signature fallback also sees the unscoped type definition.
        if self.hidden_method_provider(&receiver, method).is_some() {
            return None;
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
                    // signature and the source around it name one owner.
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

    /// The type whose methods answer a call on an alias that has no such method
    /// of its own. `None` when the receiver is no alias or answers itself. An
    /// alias whose own trait methods are ambiguous answers itself, so the
    /// ambiguity is reported rather than settled by the target's methods.
    pub(in crate::check) fn method_alias_target(
        &mut self,
        receiver: &Ty,
        method: &str,
        required_trait: Option<crate::DefId>,
    ) -> Option<Ty> {
        use crate::check::dispatch_table::{MethodOwner, MethodSelection};
        let mut found = None;
        loop {
            let current = found.as_ref().unwrap_or(receiver).clone();
            let Ty::Named { head, args } = &current else {
                return found;
            };
            let Some(target) = self.alias_target_for_instance(*head, args) else {
                return found;
            };
            let answers = if let Some(required) = required_trait {
                let name = Symbol::intern(method);
                self.dispatch_receiver(&current).is_some_and(|(head, _)| {
                    self.dispatch.methods_of(head).any(|(entry, owner, _)| {
                        entry == name && owner == MethodOwner::Trait(required)
                    })
                })
            } else {
                crate::method_resolution::lookup_named_method_sig(
                    &self.defs,
                    &self.type_defs,
                    self.sigs(),
                    *head,
                    args,
                    method,
                )
                .is_some()
                    || !matches!(
                        self.select_method(&current, method),
                        MethodSelection::Missing
                    )
            };
            if answers {
                return found;
            }
            found = Some(target);
        }
    }

    /// Help for a method that only an alias of this type implements.
    pub(in crate::check) fn alias_impls_of_method(
        &mut self,
        receiver: &Ty,
        method: &str,
    ) -> Vec<String> {
        use crate::check::dispatch_table::MethodOwner;
        let name = Symbol::intern(method);
        let mut help = Vec::new();
        for (alias, alias_ty) in self.aliases_of(receiver) {
            let Some((head, _)) = self.dispatch_receiver(&alias_ty) else {
                continue;
            };
            let mut traits: Vec<_> = self
                .dispatch
                .methods_of(head)
                .filter_map(|(entry, owner, _)| match owner {
                    MethodOwner::Trait(trait_id) if entry == name => Some(trait_id),
                    _ => None,
                })
                .collect();
            traits.sort_unstable();
            traits.dedup();
            help.extend(
                traits
                    .into_iter()
                    .map(|trait_id| self.alias_impl_help(alias, trait_id, receiver)),
            );
        }
        help
    }

    /// Help for a bound that only an alias of this type satisfies.
    pub(in crate::check) fn alias_impls_of_bound(
        &mut self,
        ty: &Ty,
        bound: &TraitRef,
    ) -> Vec<String> {
        let mut help = Vec::new();
        for (alias, alias_ty) in self.aliases_of(ty) {
            if self.type_implements_trait_ref(&alias_ty, bound) {
                help.push(self.alias_impl_help(alias, bound.trait_id, ty));
            }
        }
        help
    }

    fn alias_impl_help(&self, alias: crate::DefId, trait_id: crate::DefId, ty: &Ty) -> String {
        let shown = ty.user_facing();
        format!(
            "the impl of `{}` for the alias `{}` does not apply to `{shown}`; write the impl for \
             `{shown}` instead",
            self.defs.display(trait_id),
            self.defs.display(alias),
        )
    }

    /// The aliases without parameters that this file can see and that name
    /// exactly this type.
    fn aliases_of(&self, ty: &Ty) -> Vec<(crate::DefId, Ty)> {
        let ty = self.normalize_for_use(ty).materialize_literal_defaults();
        let Some(site) = self.scope_site() else {
            return Vec::new();
        };
        self.type_aliases
            .iter()
            .filter(|(alias, definition)| {
                definition.type_params.is_empty()
                    && self.declaration_is_visible_from(**alias, site.file)
            })
            .filter_map(|(alias, _)| {
                let head =
                    self.head_of_declaration(crate::NominalId::from_minted_declaration(*alias));
                let alias_ty = Ty::named_head(head, Vec::new());
                (self.normalize_for_use(&alias_ty) == ty).then_some((*alias, alias_ty))
            })
            .collect()
    }

    /// The receiver declaration a dot call dispatches on and, when the
    /// receiver's arguments are known, its exact instance. A type parameter
    /// has none: its bounds give it its methods.
    pub(in crate::check) fn dispatch_receiver(
        &self,
        receiver: &Ty,
    ) -> Option<(crate::ReceiverHead, Option<crate::ReceiverInstance>)> {
        let resolved = self.subst.resolve(receiver);
        let head_only = match &resolved {
            Ty::Named { head, .. } => Ty::named_head(*head, Vec::new()),
            Ty::Tuple(elements) => Ty::Tuple(vec![Ty::Unit; elements.len()]),
            Ty::Array(_, length) => Ty::Array(Box::new(Ty::Unit), *length),
            other => other.clone(),
        };
        let head = ResolvedTy::from_ty(&head_only)
            .ok()?
            .impl_receiver_instance()?
            .head;
        if head == crate::ReceiverHead::Any {
            return None;
        }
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
        let hidden = match self.dispatch.select_inherent(
            head,
            instance.as_ref(),
            name,
            |id| self.missing_method_import(id).is_none(),
            |id| {
                self.current_declaration_module()
                    .is_none_or(|file| self.declaration_is_visible_from(id, file))
            },
        ) {
            Ok(selection) => return selection,
            Err(hidden) => hidden,
        };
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
        let mut bindings = HashMap::default();
        for owner in owners {
            match self.select_trait_method_by_name(receiver, owner, method) {
                MethodSelection::Unique(_, declaration, _)
                    if self.missing_method_import(declaration).is_some() => {}
                MethodSelection::Unique(_, declaration, impl_arguments) => {
                    candidates.push((owner, declaration));
                    bindings.insert(owner, impl_arguments);
                }
                MethodSelection::Ambiguous(methods) => candidates.extend(methods),
                MethodSelection::AmbiguousExtensions(_) | MethodSelection::Hidden(_) => {
                    unreachable!("qualified trait selection")
                }
                MethodSelection::Missing => {}
            }
        }
        self.prefer_visible_traits(&mut candidates);
        match candidates.as_slice() {
            [] => hidden.map_or(MethodSelection::Missing, MethodSelection::Hidden),
            [(owner, declaration)] => MethodSelection::Unique(
                MethodOwner::Trait(*owner),
                *declaration,
                bindings.remove(owner).flatten(),
            ),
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

    /// Name the importable providers in a stable order, regardless of import order.
    pub(in crate::check) fn report_ambiguous_extensions(
        &mut self,
        method: &str,
        declarations: &[crate::DefId],
        span: &Span,
    ) {
        let mut names: Vec<_> = declarations
            .iter()
            .filter_map(|&id| {
                let file = self.defs.impl_provider(id)?;
                Some(format!(
                    "`{}`",
                    self.defs.module_path(self.scopes.namespace_of(file))
                ))
            })
            .collect();
        names.sort_unstable();
        names.dedup();
        self.report_error_with_suggestions(
            TypeErrorKind::AmbiguousTraitMethod,
            span,
            format!(
                "ambiguous method `{method}` supplied by {}",
                names.join(" and ")
            ),
            vec![
                "import only the provider you want here, or call each method from a separate \
                  module that imports its provider"
                    .into(),
            ],
        );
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
            crate::check::dispatch_table::MethodSelection::AmbiguousExtensions(ids) => {
                self.synthesize_call_arguments(args);
                self.report_ambiguous_extensions(method, &ids, span);
                return Some(Ty::Error);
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
            crate::check::dispatch_table::MethodSelection::Hidden(_)
            | crate::check::dispatch_table::MethodSelection::Missing => return None,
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
    /// `impl_method_declaration_ids`.  A concrete specialization takes its own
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
                    self.enforce_actor_method_send_args(Some(handler), args);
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
        // generic params).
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
                        self.require_value_clone(receiver_ty, span);
                        self.record_method_call_rewrite(
                            span,
                            MethodCallRewrite::RecordCloneInplace {
                                record_name: name.to_string(),
                            },
                        );
                        // Seed for codegen's `emit_state_clone_drop_synthesis`.
                        // Bare-seed MONOMORPHIC records only: a generic
                        // instantiation (`type_args` present) is keyed by its
                        // monomorphized layout (`Pair$$i64$i64`) in MIR and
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
                            TypeErrorKind::NotCloneable,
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
                            TypeErrorKind::NotCloneable,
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
                        // Bare type param `x: T` with `T: Clone`. Record the
                        // clone rewrite but DO NOT seed `user_clone_record_seeds`
                        // — `T` names no monomorphic record layout; codegen
                        // would synthesize a dead `__hew_record_clone_inplace_T`.
                        // The concrete copy path is selected per-mono in MIR
                        // (`subst_ty(T)` → value-class dispatch).
                        let param_ty = receiver_ty.clone();
                        self.require_value_clone(receiver_ty, span);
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
                        // resolved monomorphized layout (`enum_clone_layout_key`)
                        // and emits `EnumCloneInplace`, lowered to
                        // `__hew_enum_clone_inplace_<E>`. No bare-name seed: the
                        // enum clone-site is seeded from the `EnumCloneInplace`
                        // walk in the MIR thunk registry (`collect_enum_clone_inplace_seeds`),
                        // keyed by the monomorphized layout, so a generic
                        // instantiation never registers a dead bare key.
                        let enum_ty = receiver_ty.clone();
                        self.require_value_clone(receiver_ty, span);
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
        if self.report_hidden_method(receiver_ty, method_name, span) {
            return Ty::Error;
        }
        let suggestions = self.similar_methods(receiver_ty, method_name);
        if let Some((refusal, help)) = self.conditional_method_refusal(receiver_ty, method_name) {
            self.report_error_with_suggestions(
                TypeErrorKind::BoundsNotSatisfied,
                span,
                refusal,
                vec![help],
            );
            return Ty::Error;
        }
        self.report_error_with_suggestions(
            TypeErrorKind::UndefinedMethod,
            span,
            format!("no method `{method_name}` on {type_display_name}"),
            suggestions,
        );
        Ty::Error
    }

    /// Recognize `receiver.field(args)` where `field` resolves to a record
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
        let field_ty = self.instantiate_type_def_member(field_ty, &type_def.type_params, type_args);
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
        let prepared_depth = self.prepared_inputs.len();
        for (arg, param_ty) in args.iter().zip(params.iter()) {
            let (expr, sp) = arg.expr();
            self.check_against(expr, sp, &param_ty.ty);
            self.record_argument_consumption(param_ty.ownership, expr, sp);
        }
        self.settle_prepared_inputs(prepared_depth);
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
        let names: Vec<String> = if let Ty::Named {
            head: crate::TypeHead::Param(parameter),
            ..
        } = receiver_ty
        {
            self.active_bounds_of(parameter.id)
                .iter()
                .filter_map(|bound| self.trait_info(bound.trait_id))
                .flat_map(|info| {
                    info.methods
                        .iter()
                        .map(|method| method.name.name.to_string())
                })
                .collect()
        } else {
            collect_method_sigs_for_receiver(&self.defs, &self.type_defs, self.sigs(), receiver_ty)
                .into_iter()
                .filter(|(_, sig)| self.method_in_scope(sig) && self.method_visible(sig))
                .map(|(name, _)| name)
                .collect()
        };
        // A name from another language says what was meant. Its spelling can
        // sit close to an unrelated method, as `set` does to `get`.
        if let Some(alias) = foreign_method_aliases(method_name)
            .iter()
            .find(|alias| names.iter().any(|name| name == **alias))
        {
            return vec![(*alias).to_string()];
        }
        crate::error::find_similar(method_name, names.iter().map(String::as_str))
    }

    pub(in crate::check) fn ty_to_dispatch_pattern(&self, ty: &Ty) -> TyPattern {
        let resolved = self
            .bind_associated_schema_type(&self.normalize_preserving_aliases(ty))
            .materialize_literal_defaults();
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

/// The Hew names, in order, of a method other languages spell differently,
/// such as `len` for `length`. A receiver answers to the first it has.
pub(in crate::check) fn foreign_method_aliases(method: &str) -> &'static [&'static str] {
    match method {
        "receive" | "recieve" => &["recv"],
        "length" | "size" | "count" => &["len"],
        "toUpperCase" | "upper" | "uppercase" | "to_uppercase" => &["to_upper"],
        "toLowerCase" | "lower" | "lowercase" | "to_lowercase" => &["to_lower"],
        "strip" => &["trim"],
        "add" | "push_back" => &["push", "insert"],
        "put" | "set" => &["insert"],
        "delete" | "erase" | "del" => &["remove"],
        "includes" | "has" | "contains" | "containsKey" | "has_key" => {
            &["contains", "contains_key"]
        }
        "isEmpty" | "empty" => &["is_empty"],
        "startsWith" => &["starts_with"],
        "endsWith" => &["ends_with"],
        "indexOf" => &["find"],
        _ => &[],
    }
}
