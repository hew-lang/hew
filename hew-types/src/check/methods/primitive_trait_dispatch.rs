//! Checker methods grouped by responsibility: primitive trait dispatch.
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

impl Checker {
    /// Resolve a method on a builtin `Result`/`Option` receiver against the
    /// canonical stdlib method surface ONLY.
    ///
    /// Dispatch on a builtin `Result<T, E>` / `Option<T>` receiver (e.g. the
    /// `Result<T, AskError>` wrapper an actor ask produces) must never consult
    /// the user `type_defs`/`fn_sigs`: a user package may declare its own
    /// `type Result`/`type Option` whose methods land under the same bare
    /// `Result::<method>` keys and shadow the stdlib entries by registration
    /// order. Resolving here against the origin-based
    /// [`Checker::builtin_result_option_method_sigs`] snapshot guarantees the
    /// builtin surface (and its `extern_symbol` rewrite) is selected for every
    /// method, not just a fixed allowlist of names. A method absent from the
    /// snapshot returns `None`, so the caller falls through to the
    /// `no method on Result<...>`/`Option<...>` diagnostic.
    pub(in crate::check) fn lookup_builtin_result_option_method_sig(
        &self,
        builtin: BuiltinType,
        type_args: &[Ty],
        method: &str,
    ) -> Option<FnSig> {
        let (impl_params, sig) = self
            .builtin_result_option_method_sigs
            .get(&(builtin, method.to_string()))?;
        Some(instantiate_stdlib_method_sig(sig, impl_params, type_args))
    }

    /// The inherent `impl T { fn method(…) }` declaration identity, which is
    /// what a direct `T.method(…)` call targets.  A trait slot filled by
    /// structural satisfaction names this same declaration.
    pub(in crate::check) fn inherent_impl_method_declaration(
        &self,
        receiver_ty: &Ty,
        method: &str,
    ) -> Option<crate::DefId> {
        let key = self.named_source_method_dispatch_key(receiver_ty, method)?;
        self.impl_method_declaration_ids.get(&key).copied()
    }

    /// The selected impl supplies the concrete signature. A trait slot written
    /// with `Self` additionally relates that position to an open receiver, so
    /// a required argument or result width participates in inference.
    pub(in crate::check) fn relate_literal_self(&self, open: &Ty, selected: &Ty, sig: &mut FnSig) {
        if !open.is_numeric_literal() {
            return;
        }
        let Some((owner, method)) = sig.impl_method.as_ref().and_then(|m| m.trait_method) else {
            return;
        };
        let Some(declared) = self.fn_sigs.get(&method) else {
            return;
        };
        let binder = crate::ParamHead::receiver(owner);
        let relate = |concrete: &mut Ty, template: &Ty| {
            if !template.mentions_type_param(binder) {
                return;
            }
            let opened = std::cell::RefCell::default();
            let pattern = super::super::coerce::open_type_params(template, &opened);
            let Some(Ty::Var(receiver)) = opened.into_inner().get(&binder).cloned() else {
                return;
            };
            let mut parameters = crate::ty::Substitution::new();
            if crate::unify::unify(&mut parameters, &pattern, concrete).is_ok()
                && parameters.resolve(&pattern) == *concrete
                && parameters.resolve(&Ty::Var(receiver)) == *selected
            {
                parameters
                    .insert(receiver, open)
                    .expect("fresh trait receiver");
                *concrete = parameters.resolve(&pattern);
            }
        };
        for (actual, formal) in sig.params.iter_mut().zip(&declared.params) {
            relate(&mut actual.ty, &formal.ty);
        }
        relate(&mut sig.return_type, &declared.return_type);
    }

    /// Stage A2: dispatch a method call on a primitive or compiler-builtin
    /// generic receiver to a user `impl Trait for <kind>` body via the
    /// `primitive_trait_impls` side table populated in Stage A1.
    ///
    /// Receiver-keyed (NOT trait-name-keyed): the lookup goes through
    /// `lookup_primitive_trait_method`, which keys on the canonical receiver
    /// kind first, so the surviving magic `dyn Display` callers
    /// (`to_string` / `len` / `stop`) cannot be
    /// hijacked by trait-name string matching.
    ///
    /// Returns `Some(return_ty)` after applying argument checks and recording
    /// the dispatch metadata for codegen, or `None` when no impl matches and
    /// the caller should emit its own "no method on X" diagnostic so existing
    /// "no method on Vec" / "no method on string" wording survives.
    pub(super) fn try_dispatch_primitive_trait_method(
        &mut self,
        receiver: &Ty,
        method: &str,
        args: &[CallArg],
        span: &Span,
    ) -> Option<Ty> {
        self.dispatch_primitive_trait_with_types(receiver, method, None, args, span)
    }

    pub(super) fn dispatch_primitive_trait_with_types(
        &mut self,
        receiver: &Ty,
        method: &str,
        type_args: Option<&[Spanned<TypeExpr>]>,
        args: &[CallArg],
        span: &Span,
    ) -> Option<Ty> {
        let open = self.subst.resolve(receiver);
        let resolved_receiver = &self.method_receiver_type(&open, method, span);
        let canonical = Checker::canonical_primitive_or_builtin_key(resolved_receiver)?;
        let (trait_id, mut sig) =
            match self.lookup_primitive_trait_method(resolved_receiver, method) {
                Ok(Some(selection)) => selection,
                Ok(None) => {
                    if self.report_primitive_trait_method_bounds(resolved_receiver, method, span) {
                        self.synthesize_call_arguments(args);
                        return Some(Ty::Error);
                    }
                    return None;
                }
                Err(traits) => {
                    self.synthesize_call_arguments(args);
                    self.report_ambiguous_method(resolved_receiver, method, &traits, span);
                    return Some(Ty::Error);
                }
            };
        self.relate_literal_self(&open, resolved_receiver, &mut sig);
        self.defer_inferred_receiver_bound(resolved_receiver, trait_id, span);
        // Bind the impl's type parameters from the concrete receiver's type
        // arguments BEFORE applying the signature, and PROVE the impl's `Self`
        // structurally matches the receiver. Without the binding a generic
        // builtin impl (`impl<E> Index for Vec<E>`) dispatched on `Vec<i64>`
        // leaves `E` (hence an `Option<E>` / `Self::Output` return) as an
        // unresolved inference var that escapes past the checker output
        // boundary — the builtin-vs-user asymmetry this fix closes. Without the
        // shape proof a constrained/concrete impl (`impl Acc for Vec<i64>`)
        // would be over-applied to a non-matching receiver (`Vec<string>`) and
        // project an authoritative-but-wrong return type (a fail-open). On a
        // non-match `instantiate_*` returns `None` and we fall through to the
        // "no method" path below, failing closed. User `Ty::Named` receivers
        // already do both via `lookup_named_method_sig`.
        let receiver_type_args = match resolved_receiver {
            Ty::Named { args, .. } => args.as_slice(),
            _ => &[],
        };
        let applied_sig = self.apply_instantiated_call_signature_with_assoc(
            &sig,
            type_args,
            args,
            span,
            SignatureArgApplication::FunctionLike {
                param_names: &sig.param_names,
                arity_context: format!("method `{method}`"),
            },
            true,
            Some(GenericCallee::Method {
                declaration: None,
                type_name: &canonical,
                method,
                owner_type_args: receiver_type_args,
            }),
        );
        let method_key = format!("{canonical}::{method}");
        let c_symbol = self.primitive_impl_symbol(&canonical, method, resolved_receiver);
        let target = self
            .impl_method_declaration_ids
            .get(&c_symbol)
            .or_else(|| self.impl_method_declaration_ids.get(&method_key))
            .copied()
            .map_or_else(
                || CallTarget::Unsupported {
                    reason: format!(
                        "primitive impl method `{c_symbol}` has no registered declaration identity"
                    ),
                },
                CallTarget::impl_method,
            );
        self.record_method_call_receiver_kind(
            span,
            MethodCallReceiverKind::PrimitiveTraitImpl {
                trait_name: self.defs.path(trait_id).to_string(),
                canonical_receiver: canonical,
            },
        );
        if matches!(target, CallTarget::ImplMethod(_)) {
            self.record_method_call_rewrite(
                span,
                MethodCallRewrite::RewriteToFunction {
                    target,
                    c_symbol,
                    // User-fn dispatch into a primitive trait impl
                    // (`i64::fmt` etc.) is open-set; the typed runtime-call
                    // catalog does not enumerate user-defined method keys.
                    descriptor: None,
                    extern_identity: None,
                    // Primitive trait-impl dispatch is a user-fn call; it never
                    // consumes the receiver as a handle release.
                    consumes_receiver: sig.consumes_receiver,
                    requires_mutable_receiver: sig.requires_mutable_receiver,
                    receiver_update: sig.receiver_update,
                    returns_receiver_identity: sig.returns_receiver_identity,
                },
            );
        }
        // Project any `Self::Output`-style associated-type carrier in the
        // return now that the impl's type params are bound to the concrete
        // receiver — `project_assoc_types` keys the concrete builtin base
        // (`<Vec<i64> as Index>::Output`) through `AssociatedTypeSchemas`.
        Some(self.project_assoc_types(&applied_sig.return_type))
    }

    fn report_primitive_trait_method_bounds(
        &mut self,
        receiver: &Ty,
        method: &str,
        span: &Span,
    ) -> bool {
        let Some(canonical) = Self::canonical_primitive_or_builtin_key(receiver) else {
            return false;
        };
        let mut candidates: Vec<_> = self
            .primitive_trait_impls
            .iter()
            .filter(|((owner, _), _)| owner == &canonical)
            .flat_map(|((_, trait_id), methods)| {
                methods
                    .get(method)
                    .into_iter()
                    .flatten()
                    .cloned()
                    .map(|entry| (*trait_id, entry))
            })
            .collect();
        candidates.sort_unstable_by_key(|(trait_id, entry)| {
            (
                self.defs.path(*trait_id),
                entry.origin == super::super::types::SourceImplOrigin::Prelude,
            )
        });
        let before = self.errors.len();
        for (trait_id, entry) in candidates {
            self.instantiate_primitive_trait_method_sig_reporting(
                entry.signature,
                &entry.receiver,
                trait_id,
                receiver,
                Some((method, span)),
            );
            if self.errors.len() > before {
                return true;
            }
        }
        false
    }

    /// The symbol a primitive impl's method is registered under.
    ///
    /// Concrete-specialised primitive impl (#2270): when the builtin receiver
    /// has non-empty type args (e.g. `Vec<i64>`) and the impl is a concrete
    /// specialisation (`impl Summable for Vec<i64>` — no generic impl type
    /// params), the HIR `fn_registry` key is the mangled form
    /// (`"Vec$$i64::total"`), not the bare `"Vec::total"`. The HIR first pass
    /// mangled the key to prevent `impl Trait for Vec<i64>` and
    /// `impl Trait for Vec<string>` from registering the same LLVM symbol.
    /// The mangled symbol lets HIR resolve it to a `ResolvedRef::Item`; generic
    /// impls and any type arg that cannot be mangled keep the bare key.
    fn primitive_impl_symbol(&self, canonical: &str, method: &str, receiver: &Ty) -> String {
        let method_key = format!("{canonical}::{method}");
        let Ty::Named { args, .. } = receiver else {
            return method_key;
        };
        let resolved_args: Option<Vec<ResolvedTy>> =
            args.iter().map(|ty| ResolvedTy::from_ty(ty).ok()).collect();
        resolved_args
            .filter(|args| !args.is_empty())
            .and_then(|args| crate::resolved_ty::mangle_impl_self_name(canonical, &args))
            .map(|mangled| format!("{mangled}::{method}"))
            .filter(|mangled| self.impl_method_declaration_ids.contains_key(mangled))
            .unwrap_or(method_key)
    }

    /// Revisit an inferred receiver once the rest of its scope settles.
    pub(in crate::check) fn defer_inferred_receiver_bound(
        &mut self,
        receiver: &Ty,
        trait_id: crate::DefId,
        span: &Span,
    ) {
        if receiver.has_inference_var() {
            self.deferred_bound_checks.push(DeferredBoundCheck {
                type_param: crate::ParamHead::receiver(trait_id),
                bounds: vec![TraitRef::bare(trait_id)],
                type_arg: receiver.clone(),
                span: span.clone(),
                module_idx: self.current_module_idx,
                source_module: self.current_module.clone(),
                send_operands: vec![super::super::effects::SendOperand::Type],
                scope_bounds: self.active_param_bounds(),
                required_by: None,
            });
        }
    }

    /// Instantiate an admitted impl only when its full receiver pattern matches.
    pub(in crate::check) fn instantiate_primitive_trait_method_sig(
        &mut self,
        sig: FnSig,
        receiver_pattern: &Ty,
        trait_id: crate::DefId,
        receiver_ty: &Ty,
    ) -> Option<FnSig> {
        self.instantiate_primitive_trait_method_sig_reporting(
            sig,
            receiver_pattern,
            trait_id,
            receiver_ty,
            None,
        )
    }

    fn instantiate_primitive_trait_method_sig_reporting(
        &mut self,
        mut sig: FnSig,
        receiver_pattern: &Ty,
        trait_id: crate::DefId,
        receiver_ty: &Ty,
        diagnostic: Option<(&str, &Span)>,
    ) -> Option<FnSig> {
        let mut subst: HashMap<crate::ParamHead, Ty> = HashMap::new();
        let subst_snapshot = self.subst.snapshot();
        // Clone out of the side table so the structural match can take `&mut
        // self` (it unifies unbound receiver vars against concrete `Self` args).
        if let Ty::Named {
            args: self_args, ..
        } = receiver_pattern
        {
            let receiver_args: Vec<Ty> = match receiver_ty {
                Ty::Named { args, .. } => args.clone(),
                Ty::Generator {
                    yields, returns, ..
                } => vec![(**yields).clone(), (**returns).clone()],
                _ => Vec::new(),
            };
            // Arity is part of the shape: an impl whose `Self` constructor takes
            // a different number of arguments than the receiver cannot apply.
            if self_args.len() != receiver_args.len() {
                return None;
            }
            let impl_params: HashSet<crate::ParamHead> = sig.type_params.iter().copied().collect();
            // Snapshot `self.subst` around the applicability probe: a multi-arg
            // `Self` (`HashMap<K, V>`) unifies each concrete arg into `self.subst`
            // as it matches, but a LATER arg may reject the impl. Without the
            // rollback an early concrete-arg unification would persist into the
            // checker's substitution past a `None` reject — binding an inference
            // var from an impl that does not actually apply. Restore on every
            // non-match so the probe is side-effect-free (hardening per the
            // A-general gate's non-blocking note).
            for (self_arg, receiver_arg) in self_args.iter().zip(receiver_args.iter()) {
                if !self.match_self_arg_param(self_arg, receiver_arg, &impl_params, &mut subst) {
                    // `Self` does not structurally match the receiver — this impl
                    // does not apply. Roll back any partial unification, then fail
                    // closed.
                    self.subst.restore(subst_snapshot);
                    return None;
                }
            }
        }
        // Receiver substitution discharges the impl's binders only after
        // their declared bounds are proven for the selected receiver.
        sig.bounds = sig.bounds.map_types(|ty| {
            ty.substitute_type_param(crate::ParamHead::receiver(trait_id), receiver_ty)
                .substitute_type_params_parallel(&subst)
        });
        for (parameter, bound) in sig.bounds.iter() {
            let Some(receiver_arg) = self.impl_bound_subject(*parameter, &subst, &sig.bounds)
            else {
                continue;
            };
            if !receiver_arg.has_inference_var()
                && (!self.type_satisfies_bound(&receiver_arg, bound)
                    || !self.bound_associated_types_agree(&receiver_arg, bound))
            {
                if let Some((method, span)) = diagnostic {
                    self.report_error(
                        TypeErrorKind::BoundsNotSatisfied,
                        span,
                        format!(
                            "method `{method}` requires `{}` to implement `{}`",
                            receiver_arg.user_facing(),
                            self.trait_ref_display(bound)
                        ),
                    );
                }
                self.subst.restore(subst_snapshot);
                return None;
            }
        }
        for param_ty in &mut sig.params {
            *param_ty = param_ty.map(|ty| {
                ty.substitute_type_param(crate::ParamHead::receiver(trait_id), receiver_ty)
                    .substitute_type_params_parallel(&subst)
            });
        }
        sig.return_type = sig
            .return_type
            .substitute_type_param(crate::ParamHead::receiver(trait_id), receiver_ty)
            .substitute_type_params_parallel(&subst);
        sig.type_params.retain(|tp| !subst.contains_key(tp));
        let remaining: HashSet<crate::TypeParamId> = sig
            .type_params
            .iter()
            .map(|parameter| parameter.id)
            .collect();
        sig.bounds.retain(|param, _| remaining.contains(&param));
        Some(sig)
    }

    /// Fallibly match a single impl `Self`-position type argument against the
    /// receiver's corresponding concrete argument, recording impl
    /// type-parameter bindings into `subst`. Returns `false` on any structural
    /// mismatch so the impl is rejected (fail closed) rather than over-applied.
    ///
    /// - A bare `Ty::Named { name, args: [] }` whose `name` is an impl type
    ///   parameter (`impl<E> … for Vec<E>` → `E`) binds to the resolved receiver
    ///   argument; a parameter appearing more than once (`HashMap<K, K>`) must
    ///   bind consistently.
    /// - A constructed nominal `Self` type (`Vec<T>` in `impl<T> Acc for
    ///   Vec<Vec<T>>`, or a concrete `Vec<i64>` / user `Point`) requires the
    ///   receiver to be the **same constructor** — identical `name`, `builtin`,
    ///   and arity — before recursing element-wise. This rejects
    ///   `Vec<Vec<T>>` ⊄ `Vec<Option<i64>>` (Vec ≠ Option) and `Vec<i64>` ⊄
    ///   `Vec<string>`.
    /// - A concrete non-`Named` leaf (`i64`, `string`, …) requires equality with
    ///   the resolved receiver argument.
    /// - In either concrete case, an unbound receiver `Ty::Var` is unified with
    ///   the fully-concrete `Self` argument, so inference can resolve the element
    ///   type when exactly one impl could apply.
    pub(super) fn match_self_arg_param(
        &mut self,
        self_arg: &Ty,
        receiver_arg: &Ty,
        impl_params: &HashSet<crate::ParamHead>,
        subst: &mut HashMap<crate::ParamHead, Ty>,
    ) -> bool {
        let receiver_resolved = self.subst.resolve(receiver_arg);
        match self_arg {
            // Bare impl type parameter: bind to the receiver arg (consistently).
            Ty::Named {
                head: crate::TypeHead::Param(param),
                args,
            } if args.is_empty() && impl_params.iter().any(|p| p == param) => {
                if let Some(existing) = subst.get(param) {
                    return *existing == receiver_resolved;
                }
                subst.insert(*param, receiver_resolved);
                true
            }
            // Constructed / concrete-nominal `Self` type: same constructor, then
            // recurse. An unbound receiver var unifies with a fully-concrete one.
            Ty::Named {
                head, args: s_args, ..
            } => {
                let s_name = head.registry_key();
                let s_builtin = head.builtin();
                if matches!(receiver_resolved, Ty::Var(_)) {
                    return !Self::ty_contains_impl_param(self_arg, impl_params)
                        && self.try_unify_with_owner_identity(&receiver_resolved, self_arg);
                }
                let Ty::Named {
                    head, args: r_args, ..
                } = &receiver_resolved
                else {
                    return false;
                };
                let r_name = head.registry_key();
                let r_builtin = head.builtin();
                if s_name != r_name || s_builtin != r_builtin || s_args.len() != r_args.len() {
                    return false;
                }
                s_args
                    .iter()
                    .zip(r_args.iter())
                    .all(|(s, r)| self.match_self_arg_param(s, r, impl_params, subst))
            }
            // Concrete non-`Named` leaf (`i64`, `string`, `bool`, …): require
            // equality, or unify an unbound receiver var with the concrete leaf.
            concrete => {
                if matches!(receiver_resolved, Ty::Var(_)) {
                    return self.try_unify_with_owner_identity(&receiver_resolved, concrete);
                }
                receiver_resolved == *concrete
            }
        }
    }

    /// Whether `ty` mentions any of the impl's type parameters anywhere in its
    /// structure. Used to gate unifying an unbound receiver var against a `Self`
    /// argument: only fully-concrete `Self` args (no impl params) may drive
    /// inference of the receiver's element type.
    pub(super) fn ty_contains_impl_param(ty: &Ty, impl_params: &HashSet<crate::ParamHead>) -> bool {
        match ty {
            Ty::Named { head, args } => {
                matches!(head, crate::TypeHead::Param(parameter) if impl_params.contains(parameter))
                    || args
                        .iter()
                        .any(|a| Self::ty_contains_impl_param(a, impl_params))
            }
            _ => false,
        }
    }

    /// Stage A3: UFCS form of [`Self::try_dispatch_primitive_trait_method`].
    ///
    /// `Display::fmt(x)` registers `Display::fmt` in `fn_sigs` with the
    /// receiver param stripped (the `Trait::method` key triggers the
    /// is-method branch in `register_fn_sig_with_name`), so the call site
    /// would mis-arity (sig.params=[] vs args=[x]).  This helper detects
    /// the trait-qualified form, synthesizes the first arg as the
    /// receiver, and consults the same side table that powers
    /// receiver-form dispatch.  The first arg is type-checked against the
    /// canonical receiver kind itself; remaining args are type-checked
    /// against the registered sig's params (already receiver-stripped at
    /// registration time).
    ///
    /// Returns `None` when the receiver is not a primitive or builtin
    /// generic, or when no impl exists for the (kind, trait, method)
    /// triple.  The caller falls through to the existing trait-qualified
    /// dispatch in `calls.rs`, which keeps emitting today's diagnostics.
    pub(in crate::check) fn try_dispatch_ufcs_primitive_trait_method(
        &mut self,
        trait_id: crate::DefId,
        method_name: &str,
        args: &[CallArg],
        span: &Span,
    ) -> Option<Ty> {
        let first_arg = args.first()?;
        // Short-circuit before synthesising first_arg: if trait_name has no
        // primitive impls registered at all, return immediately.  This
        // prevents the fallback trait-qualified path from synthesising
        // first_arg a second time when the helper was never going to handle
        // the dispatch.  Synthesis of first_arg is deferred to after this
        // guard so it only happens when there is a real chance we will own
        // the call.
        let has_primitive_impl = self
            .primitive_trait_impls
            .keys()
            .any(|(_, implemented)| *implemented == trait_id);
        if !has_primitive_impl {
            return None;
        }
        let (first_expr, first_sp) = first_arg.expr();
        // Synthesize the receiver arg's type so we can route to the
        // canonical primitive/builtin-generic key.
        let receiver_ty = self.synthesize(first_expr, first_sp);
        // `Display.fmt(42)` selects the impl of its operand's width, as the
        // method form does.
        let open_receiver = if receiver_ty.is_numeric_literal() {
            self.numeric_operation(&[(&receiver_ty, first_sp)], false, span)
        } else {
            self.subst.resolve(&receiver_ty)
        };
        if self.width_dependent_receiver(&open_receiver, method_name) {
            return Some(self.defer_numeric_method(
                first_arg.expr(),
                &open_receiver,
                method_name,
                &args[1..],
                MethodForm::Qualified {
                    trait_id,
                    dotted_symbol: None,
                },
                span,
            ));
        }
        let resolved_receiver = self.method_receiver_type(&open_receiver, method_name, span);
        let canonical = Checker::canonical_primitive_or_builtin_key(&resolved_receiver)?;
        // Lookup keyed on the canonical receiver kind + trait name +
        // method.  We call into the table directly (not the
        // walk-every-trait helper) because the trait name is known at
        // this call site and there is no ambiguity to resolve.
        let mut candidates = self
            .primitive_trait_impls
            .get(&(canonical.clone(), trait_id))
            .and_then(|methods| methods.get(method_name))
            .cloned()?;
        candidates
            .sort_by_key(|entry| entry.origin == super::super::types::SourceImplOrigin::Prelude);
        // Bind the impl's type params from the concrete receiver before
        // applying the signature, and prove `Self` matches (mirroring the
        // method-form path) so a UFCS call (`Index::get(v, i)`) on a generic
        // builtin receiver projects its `Output`/return instead of leaking an
        // unresolved inference var — and a constrained/concrete impl is not
        // over-applied. On a non-match, fall through to the trait-qualified
        // path, which fails closed.
        let mut sig = candidates.into_iter().find_map(|entry| {
            self.instantiate_primitive_trait_method_sig(
                entry.signature,
                &entry.receiver,
                trait_id,
                &resolved_receiver,
            )
        })?;
        self.relate_literal_self(&open_receiver, &resolved_receiver, &mut sig);
        // Do not add an outer check_arity here.  apply_instantiated_call_signature
        // already calls check_arity on trailing_args via PositionalOnly, matching
        // the receiver-form path at try_dispatch_primitive_trait_method.  An
        // outer check on all args (receiver + trailing) would fire a second
        // arity diagnostic for the same call — e.g. Display::fmt(x, extra)
        // would emit both "expected 1 arg" and "expected 0 trailing args".
        // Type-check remaining args against the (receiver-stripped)
        // params using the same machinery as method-form dispatch.
        let trailing_args = &args[1.min(args.len())..];
        let applied = self.apply_instantiated_call_signature_with_assoc(
            &sig,
            None,
            trailing_args,
            span,
            SignatureArgApplication::PositionalOnly {
                arity_context: format!("method `{}.{method_name}`", self.defs.display(trait_id)),
            },
            true,
            Some(GenericCallee::Method {
                declaration: None,
                type_name: &canonical,
                method: method_name,
                owner_type_args: &[],
            }),
        );
        let target = sig.impl_method.as_ref().map_or_else(
            || CallTarget::Unsupported {
                reason: "primitive trait method has no registered declaration identity".into(),
            },
            |method| CallTarget::impl_method(method.declaration),
        );
        self.record_direct_call_target(span, target);
        self.record_method_call_receiver_kind(
            span,
            MethodCallReceiverKind::PrimitiveTraitImpl {
                trait_name: self.defs.path(trait_id).to_string(),
                canonical_receiver: canonical,
            },
        );
        Some(self.project_assoc_types(&applied.return_type))
    }
}
