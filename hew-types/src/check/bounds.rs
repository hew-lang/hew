//! Trait bounds on generic binders: resolved once where they are written,
//! keyed by the binder's `TypeParamId` and the trait's `DefId`.

use super::types::{AssumedFact, GenericRequirementKind};
#[allow(
    clippy::wildcard_imports,
    reason = "submodules mirror the legacy check namespace during the split"
)]
use super::*;
use crate::check::expressions::MAX_TRAIT_PROOF_QUERIES;
use crate::type_facts::{ImplMethodSlot, SelectedTraitMethod, ValueCapability};

struct MatchedTraitImpl {
    declared: crate::DefId,
    methods: HashMap<ImplMethodSlot, crate::DefId>,
    arguments: Vec<Ty>,
    /// The arguments the impl supplies to the queried trait.
    trait_args: Vec<Ty>,
    /// The impl's self type and the inference variables standing for its
    /// parameters, used to bind `arguments` to an open-literal receiver.
    target: Ty,
    parameters: Vec<Ty>,
    refused_method: Option<crate::DefId>,
}

impl MatchedTraitImpl {
    /// The proof runs on the receiver's literal defaults, so an impl
    /// parameter bound to an open literal (`T` in `Vec<T>` for `[1, 2]`)
    /// is reported at its default width. Bind it to the literal itself so
    /// the selected body follows the width the literal finally takes.
    fn reopen_literal_arguments(&mut self, receiver: &Ty) {
        let mut scratch = crate::ty::Substitution::new();
        if crate::unify::unify(&mut scratch, &self.target, receiver).is_err() {
            return;
        }
        for (argument, parameter) in self.arguments.iter_mut().zip(&self.parameters) {
            let bound = scratch.resolve(parameter);
            if bound.contains_open_literal() {
                *argument = bound;
            }
        }
    }
}

#[derive(Clone, Copy)]
enum ImplProof {
    First,
    All,
    Capability(ValueCapability),
}

impl Checker {
    /// Resolve the bounds written on a declaration's binders, inline
    /// (`<T: Display>`) and in its where-clause (`where T: Display`).
    ///
    /// A where-clause may bound an enclosing declaration's binder (a method
    /// bounding its impl's `T`); the bound is keyed by that binder. Holes in
    /// associated-type bindings join `hole_vars`.
    pub(in crate::check) fn collect_type_param_bounds(
        &mut self,
        type_params: Option<&Vec<TypeParam>>,
        where_clause: Option<&WhereClause>,
        hole_vars: &mut Vec<TypeVar>,
    ) -> ParamBounds {
        let mut written: Vec<(crate::ParamHead, &TraitBound)> = Vec::new();
        if let Some(module) = self.current_declaration_module() {
            for param in type_params.into_iter().flatten() {
                for bound in &param.bounds {
                    let Some((_, span)) = bound.path.segments.first() else {
                        continue;
                    };
                    if let Some(id) = self.scopes.source_type_parameter(module, span, param.name) {
                        written.push((crate::ParamHead::new(id, param.name.name), bound));
                    }
                }
            }
        }
        let mut deferred_subjects = Vec::new();
        for predicate in where_clause
            .into_iter()
            .flat_map(|clause| &clause.predicates)
        {
            let TypeExpr::Named { path, type_args } = &predicate.ty.0 else {
                deferred_subjects.push(predicate);
                continue;
            };
            if type_args.as_ref().is_some_and(|args| !args.is_empty()) {
                deferred_subjects.push(predicate);
                continue;
            }
            let Some(super::scope::Resolution::Param(id)) = self.resolve_type_path(path) else {
                deferred_subjects.push(predicate);
                continue;
            };
            let Some((name, _)) = path.segments.last() else {
                continue;
            };
            for bound in &predicate.bounds {
                written.push((crate::ParamHead::new(id, name.name), bound));
            }
        }
        // Traits and arguments first; associated-type bindings may project
        // through another binder's bounds (`Item = J.Item`), so they resolve
        // with the declaration's bounds in scope.
        let mut bounds = ParamBounds::default();
        let mut resolved = Vec::new();
        for (subject, bound) in written {
            if let Some(trait_ref) = self.resolve_written_bound(subject.spelling, bound) {
                bounds.push(subject.id, trait_ref.clone());
                resolved.push((subject.id, trait_ref, bound));
            } else if let Some((_, span)) = bound.path.segments.last() {
                self.diagnostic_sites
                    .unknown_bounds
                    .insert(subject.id, (self.current_module.clone(), span.clone()));
            }
        }
        self.current_type_param_bounds.push(bounds);
        let mut with_assoc = ParamBounds::default();
        for (param, mut trait_ref, bound) in resolved {
            trait_ref.assoc = bound
                .assoc_type_bindings
                .iter()
                .map(|binding| {
                    (
                        binding.name.name,
                        self.resolve_registered_annotation_ty(&binding.ty, hole_vars),
                    )
                })
                .collect();
            with_assoc.push(param, trait_ref);
        }
        self.current_type_param_bounds.pop();
        self.current_type_param_bounds.push(with_assoc.clone());
        for predicate in deferred_subjects {
            let subject = self.resolve_registered_annotation_ty(&predicate.ty, hole_vars);
            if subject.contains_error() {
                continue;
            }
            let Some(parameter) = self.register_projection_bound_subject(&subject) else {
                self.report_unsupported_where_subject(&subject, &predicate.ty.1);
                continue;
            };
            for bound in &predicate.bounds {
                let Some(mut trait_ref) = self.resolve_written_bound(parameter.spelling, bound)
                else {
                    continue;
                };
                trait_ref.assoc = bound
                    .assoc_type_bindings
                    .iter()
                    .map(|binding| {
                        (
                            binding.name.name,
                            self.resolve_registered_annotation_ty(&binding.ty, hole_vars),
                        )
                    })
                    .collect();
                with_assoc.push(parameter.id, trait_ref);
            }
            *self
                .current_type_param_bounds
                .last_mut()
                .expect("bound scope") = with_assoc.clone();
        }
        self.current_type_param_bounds.pop();
        with_assoc
    }

    fn report_unsupported_where_subject(&mut self, subject: &Ty, span: &Span) {
        if !self
            .reported_unknown_bounds
            .insert(SpanKey::in_module(span, self.current_module_idx))
        {
            return;
        }
        self.report_error(
            TypeErrorKind::WhereSubject,
            span,
            format!(
                "invalid where-clause subject `{}`. Put the bound on a type parameter or one of its associated types",
                subject.user_facing(),
            ),
        );
    }

    /// The trait and arguments one written bound on `subject` names, or
    /// `None` after reporting a bound that names no trait or misapplies one.
    pub(in crate::check) fn resolve_written_bound(
        &mut self,
        subject: Symbol,
        bound: &TraitBound,
    ) -> Option<TraitRef> {
        let span = bound
            .path
            .segments
            .last()
            .map_or(0..0, |(_, span)| span.clone());
        let Some(trait_id) = self.resolve_trait_path(&bound.path) else {
            self.report_unknown_bound(subject, bound, &span);
            return None;
        };
        let args: Vec<Ty> = bound
            .type_args
            .iter()
            .flatten()
            .map(|arg| self.resolve_type_expr(arg))
            .collect();
        if !args.is_empty() || self.scaling_trait(trait_id) {
            let declared = self
                .trait_defs
                .get(&trait_id)
                .map_or(0, |info| info.type_params.len());
            if args.len() != declared {
                self.report_misapplied_bound(subject, bound, trait_id, declared, &span);
                return None;
            }
        }
        if self.scaling_trait(trait_id)
            && matches!(args.as_slice(), [scale] if !scale.is_numeric() && *scale != Ty::Error)
        {
            if self
                .reported_unknown_bounds
                .insert(SpanKey::in_module(&span, self.current_module_idx))
            {
                self.report_error(
                    TypeErrorKind::BoundsNotSatisfied,
                    &span,
                    format!(
                        "`{}` requires a built-in integer or float scale",
                        self.defs.display(trait_id)
                    ),
                );
            }
            return None;
        }
        Some(TraitRef {
            trait_id,
            args,
            assoc: Vec::new(),
        })
    }

    /// Report a bound path that names no trait, once per occurrence.
    fn report_unknown_bound(&mut self, subject: Symbol, bound: &TraitBound, span: &Span) {
        if !self
            .reported_unknown_bounds
            .insert(SpanKey::in_module(span, self.current_module_idx))
        {
            return;
        }
        let written = bound.path.to_string();
        let candidates: Vec<_> = self
            .trait_defs
            .keys()
            .map(|id| self.defs.display(*id))
            .collect();
        let similar =
            crate::error::find_similar(&written, candidates.iter().map(std::borrow::Cow::as_ref));
        self.report_error_with_suggestions(
            TypeErrorKind::UndefinedType,
            span,
            format!("unknown trait `{written}` in bound on `{subject}`"),
            similar,
        );
    }

    /// Report positional arguments a trait does not declare, once per
    /// occurrence. A compiler predicate (`Eq`) takes none.
    fn report_misapplied_bound(
        &mut self,
        subject: Symbol,
        bound: &TraitBound,
        trait_id: crate::DefId,
        declared: usize,
        span: &Span,
    ) {
        if !self
            .reported_unknown_bounds
            .insert(SpanKey::in_module(span, self.current_module_idx))
        {
            return;
        }
        let written = bound.path.to_string();
        let message = if declared == 0 {
            format!(
                "trait bound `{written}` on type parameter `{}` carries positional type \
                 arguments, which `{}` does not declare; use associated-type bindings \
                 (`Trait<Assoc = Ty>`) instead",
                subject,
                self.defs.display(trait_id)
            )
        } else {
            format!(
                "trait `{}` takes {declared} type arguments but the bound on `{}` supplies {}",
                self.defs.display(trait_id),
                subject,
                bound.type_args.as_ref().map_or(0, Vec::len)
            )
        };
        self.report_error(TypeErrorKind::ArityMismatch, span, message);
    }

    /// Enter another body for later selections, returning the one it replaces.
    pub(crate) fn replace_checking_declaration(
        &mut self,
        body: Option<crate::DefId>,
    ) -> Option<crate::DefId> {
        std::mem::replace(&mut self.checking_declaration, body)
    }

    /// The declaration of the callable body currently being checked.
    pub(super) fn current_callable_declaration(&self) -> Option<crate::DefId> {
        self.checking_declaration
            .or(match &self.effect_graph.current_body {
                Some(
                    crate::ty::EffectBody::Declaration(id) | crate::ty::EffectBody::Generator(id),
                ) => Some(*id),
                _ => None,
            })
    }

    /// The signature whose body is being checked.
    pub(in crate::check) fn checking_signature(&self) -> Option<&FnSig> {
        self.fn_sigs.get(&self.current_callable_declaration()?)
    }

    /// The bounds written on `param`, which every use of its declaration
    /// proves, in the order the scopes give them.
    pub(in crate::check) fn written_bounds_of(&self, param: crate::TypeParamId) -> Vec<TraitRef> {
        let mut found: Vec<TraitRef> = Vec::new();
        let frames = self.current_type_param_bounds.iter();
        let signature = self.checking_signature().map(|sig| &sig.bounds);
        // The binder's own declaration: a function's signature, or a type,
        // actor, trait or impl whose bounds hold in every body it encloses.
        let declaration = param.declaration_owner().and_then(|owner| {
            self.fn_sigs
                .get(&owner)
                .map(|sig| &sig.bounds)
                .or_else(|| {
                    self.type_defs
                        .get(&crate::NominalId::of_declaration(owner))
                        .map(|definition| &definition.bounds)
                })
                .or_else(|| self.trait_info(owner).map(|info| &info.bounds))
                .or_else(|| self.impl_bounds.get(&owner))
        });
        for bounds in frames.chain(signature).chain(declaration) {
            for bound in bounds.of(param) {
                if !found.contains(bound) {
                    found.push(bound.clone());
                }
            }
        }
        found
    }

    /// The parameter's declaration-owned bounds, plus the enclosing frames
    /// and the signature whose body is being checked.
    pub(in crate::check) fn active_bounds_of(&self, param: crate::TypeParamId) -> Vec<TraitRef> {
        let mut found: Vec<TraitRef> = Vec::new();
        // A trait's `Self` satisfies the trait at its own parameters.
        if param.is_receiver() {
            found.extend(
                param
                    .declaration_owner()
                    .map(|trait_id| self.trait_self_application(trait_id)),
            );
        }
        found.extend(self.written_bounds_of(param));
        if let Some(((base, trait_id, associated), args)) =
            self.registry.associated_types.projection_for_id(param)
        {
            for bound in
                self.declared_associated_bounds(&Ty::param(base), trait_id, args, associated)
            {
                if !found.contains(&bound) {
                    found.push(bound);
                }
            }
        }
        let self_ty = param
            .declaration_owner()
            .and_then(|owner| {
                self.scopes
                    .declaration_parameters(owner)
                    .into_iter()
                    .find(|head| head.id == param)
            })
            .map(Ty::param)
            .or_else(|| {
                self.registry.associated_types.projection_for_id(param).map(
                    |((base, trait_id, associated), args)| Ty::AssocType {
                        base: Box::new(Ty::param(base)),
                        trait_id,
                        trait_name: self.defs.path(trait_id).into(),
                        trait_args: args.into(),
                        assoc_name: associated.as_str().into(),
                    },
                )
            });
        let mut applied = Vec::new();
        for bound in found {
            for parent in self.applied_trait_closure(&bound, self_ty.as_ref()) {
                if !applied.contains(&parent) {
                    applied.push(parent);
                }
            }
        }
        applied
    }

    /// Bounds on a receiver, including a projection used before specialization
    /// has needed to intern its declaration-owned binder.
    pub(in crate::check) fn active_bounds_for_type(&self, ty: &Ty) -> Vec<TraitRef> {
        if let Some(parameter) = self.bound_parameter(ty) {
            return self.active_bounds_of(parameter.id);
        }
        let Ty::AssocType {
            base,
            trait_id,
            trait_args,
            assoc_name,
            ..
        } = ty
        else {
            return Vec::new();
        };
        self.declared_associated_bounds(base, *trait_id, trait_args, Symbol::intern(assoc_name))
            .into_iter()
            .flat_map(|bound| self.applied_trait_closure(&bound, Some(ty)))
            .collect()
    }

    fn declared_associated_bounds(
        &self,
        base: &Ty,
        trait_id: crate::DefId,
        trait_args: &[Ty],
        associated: Symbol,
    ) -> Vec<TraitRef> {
        let Some(info) = self.trait_info(trait_id) else {
            return Vec::new();
        };
        let Some(member) = info
            .associated_types
            .iter()
            .find(|member| member.name == associated.as_str())
        else {
            return Vec::new();
        };
        let mut found = Vec::new();
        let applications = if trait_args.is_empty() {
            self.active_bounds_for_type(base)
                .into_iter()
                .filter(|bound| bound.trait_id == trait_id)
                .map(|bound| bound.args)
                .collect()
        } else {
            vec![trait_args.to_vec()]
        };
        for args in applications {
            let mut substitutions: HashMap<_, _> =
                info.type_params.iter().copied().zip(args).collect();
            substitutions.insert(crate::ParamHead::receiver(trait_id), base.clone());
            for bound in &member.bounds {
                let applied = TraitRef {
                    trait_id: bound.trait_id,
                    args: bound
                        .args
                        .iter()
                        .map(|ty| ty.substitute_type_params_parallel(&substitutions))
                        .collect(),
                    assoc: bound
                        .assoc
                        .iter()
                        .map(|(name, ty)| {
                            (*name, ty.substitute_type_params_parallel(&substitutions))
                        })
                        .collect(),
                };
                if !found.contains(&applied) {
                    found.push(applied);
                }
            }
        }
        found
    }

    /// Every bound in force here, for a check replayed later in another
    /// scope.
    pub(in crate::check) fn active_param_bounds(&self) -> ParamBounds {
        let mut bounds = ParamBounds::default();
        for frame in &self.current_type_param_bounds {
            bounds.extend(frame);
        }
        if let Some(sig) = self.checking_signature() {
            bounds.extend(&sig.bounds);
        }
        bounds
    }

    /// A bound as the program wrote it, for diagnostics.
    pub(in crate::check) fn trait_ref_display(&self, bound: &TraitRef) -> String {
        let name = self.defs.display(bound.trait_id);
        let mut parts: Vec<String> = bound
            .args
            .iter()
            .map(|arg| arg.user_facing().to_string())
            .collect();
        parts.extend(
            bound
                .assoc
                .iter()
                .map(|(assoc, ty)| format!("{assoc} = {}", ty.user_facing())),
        );
        if parts.is_empty() {
            name.to_string()
        } else {
            format!("{name}<{}>", parts.join(", "))
        }
    }

    /// The trait a language item names.
    pub(in crate::check) fn lang_trait(&self, item: crate::LangItem) -> Option<crate::DefId> {
        self.lang_items
            .get(item.key())
            .and_then(|binding| binding.trait_id)
    }

    pub(in crate::check) fn arithmetic_trait(&self, id: crate::DefId) -> bool {
        crate::LangItem::ARITHMETIC
            .into_iter()
            .any(|item| self.lang_trait(item) == Some(id))
    }

    pub(in crate::check) fn scaling_trait(&self, id: crate::DefId) -> bool {
        [crate::LangItem::MulBy, crate::LangItem::DivBy]
            .into_iter()
            .any(|item| self.lang_trait(item) == Some(id))
    }

    /// The compiler marker a trait is: a predicate row, or the prelude's
    /// `Display` declaration. A declared trait of a predicate's spelling is an
    /// ordinary trait (R2).
    pub(in crate::check) fn trait_marker(&self, trait_id: crate::DefId) -> Option<MarkerTrait> {
        if let Some(predicate) = crate::DefTable::as_predicate(trait_id) {
            return Some(MarkerTrait::of_predicate(predicate));
        }
        (self.lang_trait(crate::LangItem::Display) == Some(trait_id))
            .then_some(MarkerTrait::Display)
    }

    pub(in crate::check) fn applied_trait_closure(
        &self,
        bound: &TraitRef,
        self_ty: Option<&Ty>,
    ) -> Vec<TraitRef> {
        let mut pending = vec![(bound.clone(), Vec::new())];
        let mut applied = Vec::new();
        while let Some((bound, mut path)) = pending.pop() {
            if path.contains(&bound.trait_id) || applied.contains(&bound) {
                continue;
            }
            path.push(bound.trait_id);
            let mut substitutions: HashMap<_, _> = self
                .trait_info(bound.trait_id)
                .into_iter()
                .flat_map(|info| info.type_params.iter().copied())
                .zip(bound.args.iter().cloned())
                .collect();
            if let Some(self_ty) = self_ty {
                substitutions.insert(crate::ParamHead::receiver(bound.trait_id), self_ty.clone());
            }
            for parent in self.trait_super.get(&bound.trait_id).into_iter().flatten() {
                pending.push((
                    TraitRef {
                        trait_id: parent.trait_id,
                        args: parent
                            .args
                            .iter()
                            .map(|ty| ty.substitute_type_params_parallel(&substitutions))
                            .collect(),
                        assoc: parent
                            .assoc
                            .iter()
                            .map(|(name, ty)| {
                                (*name, ty.substitute_type_params_parallel(&substitutions))
                            })
                            .collect(),
                    },
                    path.clone(),
                ));
            }
            applied.push(bound);
        }
        applied
    }

    /// Whether `child` transitively extends `parent`.
    pub(in crate::check) fn trait_extends(
        &self,
        child: crate::DefId,
        parent: crate::DefId,
    ) -> bool {
        let mut stack = self.trait_supers(child).collect::<Vec<_>>();
        let mut visited = HashSet::default();
        while let Some(current) = stack.pop() {
            if current == parent {
                return true;
            }
            if visited.insert(current) {
                stack.extend(self.trait_supers(current));
            }
        }
        false
    }

    /// `trait_id` and every trait it transitively extends.
    pub(in crate::check) fn trait_closure(&self, trait_id: crate::DefId) -> Vec<crate::DefId> {
        let mut out = vec![trait_id];
        let mut index = 0;
        while let Some(&current) = out.get(index) {
            for parent in self.trait_supers(current) {
                if !out.contains(&parent) {
                    out.push(parent);
                }
            }
            index += 1;
        }
        out
    }

    pub(in crate::check) fn associated_type_owners(
        &self,
        trait_id: crate::DefId,
        name: &str,
    ) -> Vec<crate::DefId> {
        self.trait_closure(trait_id)
            .into_iter()
            .filter(|owner| {
                self.trait_info(*owner).is_some_and(|info| {
                    info.associated_types.iter().any(|assoc| assoc.name == name)
                })
            })
            .collect()
    }

    /// Whether a bound on a binder provides `wanted`: the same trait, a trait
    /// extending it, or `Ord` for the `PartialOrd` predicate.
    pub(in crate::check) fn bound_provides(
        &self,
        bound: crate::DefId,
        wanted: crate::DefId,
    ) -> bool {
        bound == wanted
            || self.trait_extends(bound, wanted)
            || (self.trait_marker(bound) == Some(MarkerTrait::Ord)
                && self.trait_marker(wanted) == Some(MarkerTrait::PartialOrd))
    }

    /// Whether a binder in scope carries a bound providing `trait_id`.
    pub(in crate::check) fn param_carries_trait(
        &self,
        param: crate::TypeParamId,
        trait_id: crate::DefId,
    ) -> bool {
        self.active_bounds_of(param)
            .iter()
            .any(|bound| self.bound_provides(bound.trait_id, trait_id))
    }

    /// Whether a binder in scope carries a bound providing `wanted`. A bound
    /// with arguments (`From<Low>`) is provided only by a bound of the same
    /// trait whose arguments agree.
    pub(in crate::check) fn param_carries_bound(
        &mut self,
        param: crate::TypeParamId,
        wanted: &TraitRef,
    ) -> bool {
        self.bounds_provide(&self.active_bounds_of(param), wanted)
    }

    pub(super) fn bounds_provide(&mut self, bounds: &[TraitRef], wanted: &TraitRef) -> bool {
        bounds
            .iter()
            .any(|carried| self.bound_arguments_agree(carried, wanted))
    }

    fn bound_arguments_agree(&mut self, carried: &TraitRef, wanted: &TraitRef) -> bool {
        if wanted.args.is_empty() {
            return self.bound_provides(carried.trait_id, wanted.trait_id);
        }
        if carried.trait_id != wanted.trait_id || carried.args.len() != wanted.args.len() {
            return false;
        }
        let snapshot = self.subst.snapshot();
        let agree = carried
            .args
            .iter()
            .zip(&wanted.args)
            .all(|(carried, wanted)| self.try_unify_with_owner_identity(carried, wanted));
        self.subst.restore(snapshot);
        agree
    }

    /// Whether `ty` is a bare parameter or an associated projection.
    pub(in crate::check) fn is_abstract_leaf(ty: &Ty) -> bool {
        matches!(ty, Ty::Named { head: crate::TypeHead::Param(_), args } if args.is_empty())
            || matches!(ty, Ty::AssocType { .. })
    }

    /// Whether an abstract leaf, a bare parameter or an associated
    /// projection, carries `marker` through its bounds in scope.
    pub(in crate::check) fn leaf_carries_marker(&self, leaf: &Ty, marker: MarkerTrait) -> bool {
        self.active_bounds_for_type(leaf).iter().any(|bound| {
            let carried = self.trait_marker(bound.trait_id);
            // A total order is a partial one.
            carried == Some(marker)
                || (marker == MarkerTrait::PartialOrd && carried == Some(MarkerTrait::Ord))
        })
    }

    /// Whether a binder in scope carries a bound that is `marker`.
    pub(in crate::check) fn param_carries_marker(
        &self,
        param: crate::TypeParamId,
        marker: MarkerTrait,
    ) -> bool {
        self.active_bounds_of(param)
            .iter()
            .any(|bound| self.trait_marker(bound.trait_id) == Some(marker))
    }

    /// Whether an abstract type, a binder or a projection of one, declares
    /// `marker`. `None` for a type with structure or a declaration of its own.
    pub(in crate::check) fn abstract_type_carries_marker(
        &self,
        ty: &Ty,
        marker: MarkerTrait,
    ) -> Option<bool> {
        let ty = self.normalize_preserving_aliases(ty);
        (Self::bare_param(&ty).is_some() || matches!(ty, Ty::AssocType { .. })).then(|| {
            self.active_bounds_for_type(&ty)
                .iter()
                .any(|bound| self.trait_marker(bound.trait_id) == Some(marker))
        })
    }

    /// The key of every blanket impl. No impl can name `Never` as its target.
    pub(in crate::check) const BLANKET_KEY: ResolvedTy = ResolvedTy::Never;

    /// The key an impl files its conformance under: its target with the type
    /// arguments erased. A tuple keeps its arity and an array its length, and a
    /// bare parameter, which a blanket impl targets, has the one key
    /// [`Self::BLANKET_KEY`] whatever its name.
    pub(in crate::check) fn impl_self_key(ty: &Ty) -> Option<ResolvedTy> {
        let erased = match ty {
            Ty::Named {
                head: crate::TypeHead::Param(_),
                ..
            } => return Some(Self::BLANKET_KEY),
            Ty::Generator { .. } => Ty::named_head(
                crate::TypeHead::Builtin(crate::BuiltinType::Generator),
                Vec::new(),
            ),
            Ty::Named { head, .. } => Ty::named_head(*head, Vec::new()),
            Ty::Tuple(elements) => Ty::Tuple(vec![Ty::Unit; elements.len()]),
            Ty::Array(_, length) => Ty::Array(Box::new(Ty::Unit), *length),
            Ty::IntLiteral { .. } => Ty::I64,
            Ty::FloatLiteral(_) => Ty::F64,
            other => other.clone(),
        };
        ResolvedTy::from_ty(&erased).ok()
    }

    /// Record a declared `impl Trait<Args> for target`.
    pub(in crate::check) fn record_trait_impl(
        &mut self,
        target: &Ty,
        trait_ref: &TraitRef,
        params: Vec<crate::ParamHead>,
        bounds: ParamBounds,
    ) {
        self.trait_impl_row(target, trait_ref, params, bounds);
    }

    pub(in crate::check) fn trait_impl_row(
        &mut self,
        target: &Ty,
        trait_ref: &TraitRef,
        params: Vec<crate::ParamHead>,
        bounds: ParamBounds,
    ) -> Option<&mut TraitImplArgs> {
        let key = Self::impl_self_key(target)?;
        let provider = self.current_declaration_module();
        // A program's override of a prelude impl has the same head. It gets
        // its own row, so the library's bodies still find their own method.
        let defs = &self.defs;
        let shipped = |provider: Option<crate::ModuleId>| {
            provider.is_some_and(|module| defs.is_standard_library(module))
        };
        let rows = self
            .trait_impls
            .entry((key, trait_ref.trait_id))
            .or_default();
        let index = rows
            .iter()
            .position(|row| {
                shipped(row.provider) == shipped(provider)
                    && row.target == *target
                    && row.args == trait_ref.args
                    && row.params == params
                    && row.bounds == bounds
            })
            .unwrap_or_else(|| {
                let index = rows.len();
                rows.push(TraitImplArgs {
                    provider,
                    target: target.clone(),
                    args: trait_ref.args.clone(),
                    params,
                    bounds,
                    methods: HashMap::default(),
                });
                index
            });
        Some(&mut rows[index])
    }

    pub(in crate::check) fn record_trait_method_body(
        &mut self,
        target: &Ty,
        trait_ref: &TraitRef,
        params: Vec<crate::ParamHead>,
        bounds: ParamBounds,
        slot: ImplMethodSlot,
        declaration: crate::DefId,
    ) {
        if let Some(row) = self.trait_impl_row(target, trait_ref, params, bounds) {
            row.methods.insert(slot, declaration);
        }
    }

    /// Record the methods one impl block of `trait_id` for `target` writes.
    pub(in crate::check) fn record_trait_impl_methods(
        &mut self,
        target: &Ty,
        trait_id: crate::DefId,
        methods: impl IntoIterator<Item = Symbol>,
    ) {
        let Some(key) = Self::impl_self_key(target) else {
            return;
        };
        self.trait_impl_method_names
            .entry((key, trait_id))
            .or_default()
            .extend(methods);
    }

    /// Whether an impl of exactly `trait_id` is declared for `ty`'s head, or
    /// for every type.
    pub(in crate::check) fn has_trait_impl(&self, ty: &Ty, trait_id: crate::DefId) -> bool {
        self.has_blanket_impl(trait_id)
            || Self::impl_self_key(ty)
                .is_some_and(|key| self.trait_impls.contains_key(&(key, trait_id)))
    }

    /// Whether an `impl<T> Trait for T` of exactly `trait_id` is declared.
    pub(in crate::check) fn has_blanket_impl(&self, trait_id: crate::DefId) -> bool {
        self.trait_impls
            .contains_key(&(Self::BLANKET_KEY, trait_id))
    }

    /// Whether a declared impl, including its conditions, provides this trait.
    pub(in crate::check) fn type_implements_trait(
        &mut self,
        ty: &Ty,
        trait_id: crate::DefId,
    ) -> bool {
        self.type_implements_trait_ref(ty, &TraitRef::bare(trait_id))
    }

    /// Match one complete impl row: receiver, applied trait arguments and every
    /// declared condition share the same opened binders and inference snapshot.
    pub(in crate::check) fn type_implements_trait_ref(
        &mut self,
        ty: &Ty,
        bound: &TraitRef,
    ) -> bool {
        !self
            .matched_trait_impls(ty, bound, ImplProof::First)
            .is_empty()
    }

    fn matched_trait_impls(
        &mut self,
        receiver: &Ty,
        bound: &TraitRef,
        proof: ImplProof,
    ) -> Vec<MatchedTraitImpl> {
        let mut matches = self.with_trait_proof(
            TraitProofKind::DeclaredImpl,
            receiver,
            bound,
            |checker, receiver, bound| checker.prove_trait_impl_ref(receiver, bound, proof),
        );
        if receiver.contains_open_literal() {
            let receiver = self.normalize_preserving_aliases(receiver);
            for matched in &mut matches {
                matched.reopen_literal_arguments(&receiver);
            }
        }
        matches
    }

    /// Run `prove`, whose exhausted trait proofs are reported at `span`.
    pub(in crate::check) fn at_proof_site<T>(
        &mut self,
        span: &Span,
        prove: impl FnOnce(&mut Self) -> T,
    ) -> T {
        let outer = self.trait_proof_site.replace(span.clone());
        let result = prove(self);
        self.trait_proof_site = outer;
        result
    }

    fn with_trait_proof<T: Default>(
        &mut self,
        kind: TraitProofKind,
        ty: &Ty,
        bound: &TraitRef,
        prove: impl FnOnce(&mut Self, &Ty, &TraitRef) -> T,
    ) -> T {
        if self.active_trait_proofs.is_empty() {
            self.trait_proof_limit_reached = false;
        }
        if self.trait_proof_limit_reached {
            self.provisional_trait_proofs += 1;
            return T::default();
        }
        // Bound strictly growing chains as well as equal cycles.
        if self.active_trait_proofs.len() >= MAX_TRAIT_PROOF_QUERIES {
            self.provisional_trait_proofs += 1;
            self.trait_proof_limit_reached = true;
            let span = self.trait_proof_site.clone().unwrap_or_else(|| {
                self.checking_declaration
                    .and_then(|id| self.defs.site(id))
                    .map_or(0..0, crate::DeclarationOccurrence::span)
            });
            let (_, receiver, requested) = &self.active_trait_proofs[0];
            let message = format!(
                "E_LIMIT_SPECIALIZATION: proving `{}: {}` exceeded {MAX_TRAIT_PROOF_QUERIES} \
                 nested trait proofs",
                receiver.user_facing(),
                self.trait_ref_display(requested),
            );
            self.report_error_with_suggestions(
                TypeErrorKind::SpecializationLimit,
                &span,
                message,
                vec![
                    "use a type that nests less deeply, or an impl whose bounds do not need \
                      an ever larger type"
                        .to_string(),
                ],
            );
            return T::default();
        }
        let receiver = self
            .normalize_preserving_aliases(ty)
            .materialize_literal_defaults();
        let bound = TraitRef {
            trait_id: bound.trait_id,
            args: bound
                .args
                .iter()
                .map(|ty| self.normalize_for_use(ty))
                .collect(),
            assoc: bound
                .assoc
                .iter()
                .map(|(name, ty)| (*name, self.normalize_for_use(ty)))
                .collect(),
        };
        let query = (kind, receiver.clone(), bound.clone());
        if self.active_trait_proofs.contains(&query) {
            self.provisional_trait_proofs += 1;
            return T::default();
        }
        self.active_trait_proofs.push(query);
        let implemented = prove(self, &receiver, &bound);
        self.active_trait_proofs.pop();
        implemented
    }

    fn trait_preserves_generator_producers(&mut self, receiver: &Ty, bound: &TraitRef) -> bool {
        // A nominal implementation can return any generator. Its Self
        // result cannot promise the caller's narrower producer set.
        fn contains_receiver(ty: &Ty, receiver: &Ty) -> bool {
            !matches!(ty, Ty::AssocType { .. })
                && (ty == receiver || ty.any_child(&|child| contains_receiver(child, receiver)))
        }
        !self
            .applied_trait_closure(bound, Some(receiver))
            .iter()
            .any(|bound| {
                let names = self
                    .trait_info(bound.trait_id)
                    .map(|info| {
                        info.methods
                            .iter()
                            .map(|method| method.name.name)
                            .collect::<Vec<_>>()
                    })
                    .unwrap_or_default();
                names.iter().any(|name| {
                    self.lookup_trait_method_with_origin(bound.trait_id, name.as_str())
                        .is_some_and(|(declaring, method)| {
                            let intrinsic_next = self
                                .lang_items
                                .get(crate::LangItem::IteratorNext.key())
                                .is_some_and(|binding| {
                                    self.trait_method_ids_of(declaring, name.as_str())
                                        == binding.trait_id.zip(binding.method_id)
                                });
                            let mut substitutions = HashMap::from_iter([(
                                crate::ParamHead::receiver(declaring),
                                receiver.clone(),
                            )]);
                            if let Some(info) = self.trait_info(declaring) {
                                substitutions.extend(
                                    info.type_params
                                        .iter()
                                        .copied()
                                        .zip(bound.args.iter().cloned()),
                                );
                            }
                            contains_receiver(
                                &method
                                    .return_type
                                    .substitute_type_params_parallel(&substitutions),
                                receiver,
                            ) || (method.requires_mutable_receiver && !intrinsic_next)
                        })
                })
            })
    }

    /// Every impl for `key`, or for every type, of a trait that provides
    /// `required`, with the trait it implements.
    fn impls_providing(
        &self,
        key: &ResolvedTy,
        required: crate::DefId,
    ) -> Vec<(crate::DefId, TraitImplArgs)> {
        // A trait the type implements itself holds only by that impl: an
        // impl of a subtrait is accepted when an impl of the supertrait
        // exists at all, conditional or not, so it proves nothing more. Only
        // a type with no impl of its own, such as one whose `impl Error`
        // supplies its `Display`, holds through the subtrait. A compiler
        // predicate holds by derivation or by its own impl, never through a
        // subtrait: that impl is accepted only because the predicate already
        // holds.
        let direct = crate::DefTable::as_predicate(required).is_some()
            || self.trait_impls.contains_key(&(key.clone(), required))
            || self.has_blanket_impl(required);
        let mut keys = [key, &Self::BLANKET_KEY];
        keys.sort_unstable();
        let keys = if keys[0] == keys[1] {
            &keys[1..]
        } else {
            &keys[..]
        };
        keys.iter()
            .flat_map(|key| {
                self.trait_impls
                    .range(((*key).clone(), crate::DefId::FIRST)..)
                    .take_while(move |((implemented, _), _)| implemented == *key)
            })
            .filter(|((implemented, declared), _)| {
                // A blanket impl's own bounds must already supply the
                // supertraits, so it proves nothing but its own trait.
                if direct || *implemented == Self::BLANKET_KEY {
                    *declared == required
                } else {
                    self.bound_provides(*declared, required)
                }
            })
            .flat_map(|((_, declared), rows)| rows.iter().cloned().map(move |row| (*declared, row)))
            .collect()
    }

    /// A blanket impl is written for the generator itself, producers
    /// included, so its `Self` results keep them; another impl's may not.
    fn retain_impls_keeping_producers(
        &mut self,
        generator: &Ty,
        bound: &TraitRef,
        rows: &mut Vec<(crate::DefId, TraitImplArgs)>,
    ) {
        if !self.trait_preserves_generator_producers(generator, bound) {
            rows.retain(|(_, row)| matches!(row.target.head(), Some(crate::TypeHead::Param(_))));
        }
    }

    fn prove_trait_impl_ref(
        &mut self,
        receiver: &Ty,
        bound: &TraitRef,
        proof: ImplProof,
    ) -> Vec<MatchedTraitImpl> {
        let Some(key) = Self::impl_self_key(receiver) else {
            return Vec::new();
        };
        let mut rows = self.impls_providing(&key, bound.trait_id);
        if matches!(receiver, Ty::Generator { .. }) && !rows.is_empty() {
            self.retain_impls_keeping_producers(receiver, bound, &mut rows);
        }
        let mut matches = Vec::new();
        for (declared, row) in rows {
            let substitutions: HashMap<_, _> = row
                .params
                .iter()
                .copied()
                .map(|parameter| (parameter, Ty::Var(TypeVar::fresh())))
                .collect();
            let target = row.target.substitute_type_params_parallel(&substitutions);
            let declared_bound = TraitRef {
                trait_id: declared,
                args: row
                    .args
                    .iter()
                    .map(|argument| argument.substitute_type_params_parallel(&substitutions))
                    .collect(),
                assoc: Vec::new(),
            };
            // Capability dispatch calls the body, so its method-level
            // where clauses are part of the proof as well.
            let capability_method = match proof {
                ImplProof::Capability(capability) => {
                    let Some(method) = row.methods.get(&ImplMethodSlot::Value(capability)) else {
                        continue;
                    };
                    Some(*method)
                }
                _ => None,
            };
            let method_bounds = capability_method
                .and_then(|method| self.fn_sigs.get(&method).map(|sig| sig.bounds.clone()));
            let bounds = method_bounds.as_ref().unwrap_or(&row.bounds);
            for candidate in self.applied_trait_closure(&declared_bound, Some(receiver)) {
                if candidate.trait_id != bound.trait_id {
                    continue;
                }
                let snapshot = self.subst.snapshot();
                let receiver_matches = self.impl_receiver_matches(&target, receiver)
                    && (bound.args.is_empty()
                        || (candidate.args.len() == bound.args.len()
                            && candidate.args.iter().zip(&bound.args).all(
                                |(actual, expected)| self.bound_types_agree(actual, expected),
                            )));
                let applies = receiver_matches
                    && self.impl_bounds_match(
                        bounds,
                        &substitutions,
                        matches!(proof, ImplProof::All)
                            && (!receiver.has_inference_var()
                                || Self::canonical_primitive_or_builtin_key(receiver).is_some()),
                    );
                if applies || (receiver_matches && capability_method.is_some()) {
                    let arguments = row
                        .params
                        .iter()
                        .map(|parameter| {
                            self.normalize_preserving_aliases(&substitutions[parameter])
                        })
                        .collect();
                    matches.push(MatchedTraitImpl {
                        declared,
                        methods: row.methods.clone(),
                        arguments,
                        trait_args: candidate
                            .args
                            .iter()
                            .map(|argument| self.normalize_preserving_aliases(argument))
                            .collect(),
                        target: target.clone(),
                        parameters: row
                            .params
                            .iter()
                            .map(|parameter| substitutions[parameter].clone())
                            .collect(),
                        refused_method: if applies { None } else { capability_method },
                    });
                }
                self.subst.restore(snapshot);
                if applies && matches!(proof, ImplProof::First) {
                    self.note_trait_import_use(Some(declared), row.provider);
                    return matches;
                }
            }
        }
        if matches.is_empty() {
            if let Ty::Named { head, args } = receiver {
                if let Some(target) = self.alias_target_for_instance(*head, args) {
                    return self.matched_trait_impls(&target, bound, proof);
                }
            }
        }
        matches
    }

    /// Every way `receiver` supplies the arguments of `bound`'s trait that
    /// agrees with the arguments already known.
    pub(super) fn applied_bound_arguments(
        &mut self,
        receiver: &Ty,
        bound: &TraitRef,
    ) -> Vec<Vec<Ty>> {
        let receiver = self.normalize_preserving_aliases(receiver);
        let carried = match &receiver {
            Ty::TraitObject { traits } => traits
                .iter()
                .filter_map(TraitRef::from_object_bound)
                .collect(),
            _ => self.active_bounds_for_type(&receiver),
        };
        let mut found = Vec::new();
        for carried in carried {
            for applied in self.applied_trait_closure(&carried, Some(&receiver)) {
                if applied.trait_id != bound.trait_id {
                    continue;
                }
                let snapshot = self.subst.snapshot();
                if self.bound_arguments_agree(&applied, bound) {
                    found.push(applied.args);
                }
                self.subst.restore(snapshot);
            }
        }
        if found.is_empty() {
            found.extend(
                self.matched_trait_impls(&receiver, bound, ImplProof::All)
                    .into_iter()
                    .map(|matched| matched.trait_args),
            );
        }
        let mut distinct: Vec<Vec<Ty>> = Vec::new();
        for arguments in found {
            if !distinct.contains(&arguments) {
                distinct.push(arguments);
            }
        }
        distinct
    }

    /// Select body candidates from the same rows that prove conformance.
    /// An omitted application is used for dot calls, which can be ambiguous.
    pub(super) fn impl_method_candidates(
        &mut self,
        receiver: &Ty,
        bound: &TraitRef,
        slot: ImplMethodSlot,
    ) -> Vec<(crate::DefId, Vec<Ty>)> {
        let rows = self.matched_trait_impls(receiver, bound, ImplProof::All);
        self.applicable_impl_methods(bound, slot, rows)
    }

    fn in_library_body(&self) -> bool {
        self.current_callable_declaration()
            .is_some_and(|body| body.library_owner().is_some())
    }

    fn applicable_impl_methods(
        &self,
        bound: &TraitRef,
        slot: ImplMethodSlot,
        rows: Vec<MatchedTraitImpl>,
    ) -> Vec<(crate::DefId, Vec<Ty>)> {
        let mut candidates: Vec<_> = rows
            .into_iter()
            .filter(|row| row.refused_method.is_none())
            .filter_map(|row| Some((row.declared, *row.methods.get(&slot)?, row.arguments)))
            .collect();
        // An explicit impl of the declaring trait supplies its own slot.
        // A subtrait's body can fill that slot when no such impl applies.
        if candidates
            .iter()
            .any(|(declared, _, _)| *declared == bound.trait_id)
        {
            candidates.retain(|(declared, _, _)| *declared == bound.trait_id);
        }
        // An explicit source override of a prelude impl owns the body. The
        // library's own bodies keep the library's impl: every program shares
        // them, so none can depend on what one program overrides.
        let in_library = self.in_library_body();
        let owns_body = |method| {
            let authored = self.defs.module(method).is_some_and(|module| {
                self.defs.module_package(module)
                    != &crate::def_table::PackageOrigin::StandardLibrary
            });
            authored != in_library
        };
        if candidates.iter().any(|(_, method, _)| owns_body(*method)) {
            candidates.retain(|(_, method, _)| owns_body(*method));
        }
        candidates.sort_by_key(|(_, declaration, _)| *declaration);
        let mut selected = Vec::new();
        for (_, declaration, arguments) in candidates {
            if !selected.contains(&(declaration, arguments.clone())) {
                selected.push((declaration, arguments));
            }
        }
        selected
    }

    pub(crate) fn select_clone_method(
        &mut self,
        receiver: &ResolvedTy,
    ) -> Option<SelectedTraitMethod> {
        let bound = TraitRef::bare(crate::DefTable::predicate(crate::Predicate::Clone));
        let candidates =
            self.impl_method_candidates(&receiver.to_ty(), &bound, ImplMethodSlot::Clone);
        let [(declaration, arguments)] = candidates.as_slice() else {
            return None;
        };
        Some(SelectedTraitMethod {
            declaration: *declaration,
            impl_arguments: resolve_impl_arguments(arguments, receiver, &[])?,
        })
    }

    /// Whether each type parameter's bounds come from its declaration alone,
    /// with no enclosing frame or signature adding to them. A proof about a
    /// parameter then means the same wherever it is asked.
    fn binders_answer_alone(&self) -> bool {
        self.current_type_param_bounds.is_empty() && self.checking_signature().is_none()
    }

    /// Resolve one statically dispatched trait slot, including the bindings
    /// established while proving the receiver and applied trait together.
    pub(crate) fn select_trait_method(
        &mut self,
        declaring_trait: crate::DefId,
        method: crate::DefId,
        receiver: &ResolvedTy,
        trait_args: &[ResolvedTy],
    ) -> Option<crate::type_facts::SelectedTraitMethod> {
        // A selection snapshot never changes, so each answer is computed once.
        // A chain of nested receivers then proves each level once rather than
        // once per instance that reaches it.
        let key = (
            declaring_trait,
            method,
            receiver.clone(),
            trait_args.to_vec(),
            self.in_library_body(),
        );
        let closed = self.binders_answer_alone();
        if let Some(selected) = self
            .trait_method_selections
            .as_ref()
            .filter(|_| closed)
            .and_then(|memo| memo.methods.get(&key))
        {
            return selected.clone();
        }
        let provisional = self.provisional_trait_proofs;
        let selected =
            self.select_trait_method_uncached(declaring_trait, method, receiver, trait_args);
        if closed && self.provisional_trait_proofs == provisional {
            if let Some(memo) = &mut self.trait_method_selections {
                memo.methods.insert(key, selected.clone());
            }
        }
        selected
    }

    fn select_trait_method_uncached(
        &mut self,
        declaring_trait: crate::DefId,
        method: crate::DefId,
        receiver: &ResolvedTy,
        trait_args: &[ResolvedTy],
    ) -> Option<crate::type_facts::SelectedTraitMethod> {
        if self.trait_info(declaring_trait)?.type_params.len() != trait_args.len() {
            return None;
        }
        let bound = TraitRef {
            trait_id: declaring_trait,
            args: trait_args.iter().map(ResolvedTy::to_ty).collect(),
            assoc: Vec::new(),
        };
        let candidates = self.impl_method_candidates(
            &receiver.to_ty(),
            &bound,
            ImplMethodSlot::Declared(method),
        );
        let (declaration, impl_arguments) = match candidates.as_slice() {
            [(declaration, arguments)] => {
                // The type's own method takes its own block's arguments.
                let own = self
                    .impl_method_binders
                    .get(declaration)
                    .filter(|binders| binders.implemented_trait.is_none());
                let arguments = match own {
                    Some(binders) => binders
                        .receiver_arguments(&self.defs, *declaration, receiver)
                        .ok()?,
                    None => resolve_impl_arguments(arguments, receiver, trait_args)?,
                };
                (*declaration, arguments)
            }
            _ => return None,
        };
        Some(crate::type_facts::SelectedTraitMethod {
            declaration,
            impl_arguments,
        })
    }

    pub(super) fn value_method_candidate(
        &mut self,
        receiver: &Ty,
        capability: ValueCapability,
    ) -> Result<Option<(crate::DefId, Vec<Ty>)>, crate::value_class::ClassError> {
        use crate::Predicate;
        let predicates: &[_] = match capability {
            ValueCapability::Eq => &[Predicate::Eq],
            ValueCapability::Hash => &[Predicate::Hash],
            _ => &[Predicate::PartialOrd, Predicate::Ord],
        };
        let mut refused = None;
        for predicate in predicates {
            let bound = TraitRef::bare(crate::DefTable::predicate(*predicate));
            let rows =
                self.matched_trait_impls(receiver, &bound, ImplProof::Capability(capability));
            refused = refused
                .into_iter()
                .chain(rows.iter().filter_map(|row| row.refused_method))
                .min();
            let candidates =
                self.applicable_impl_methods(&bound, ImplMethodSlot::Value(capability), rows);
            match candidates.as_slice() {
                [] => {}
                [_] => return Ok(candidates.into_iter().next()),
                [(declaration, _), ..] => {
                    return Err(crate::value_class::ClassError::UnknownDeclaration {
                        name: self.defs.display(*declaration).to_string(),
                    });
                }
            }
        }
        match refused {
            Some(method) => Err(crate::value_class::ClassError::ImplConditionUnmet {
                method: self.defs.display(method).to_string(),
            }),
            None => Ok(None),
        }
    }

    pub(crate) fn select_value_method(
        &mut self,
        receiver: &ResolvedTy,
        capability: ValueCapability,
    ) -> Result<Option<SelectedTraitMethod>, crate::value_class::ClassError> {
        let Some((declaration, arguments)) =
            self.value_method_candidate(&receiver.to_ty(), capability)?
        else {
            return Ok(None);
        };
        let impl_arguments =
            resolve_impl_arguments(&arguments, receiver, &[]).ok_or_else(|| {
                crate::value_class::ClassError::UnknownDeclaration {
                    name: self.defs.display(declaration).to_string(),
                }
            })?;
        Ok(Some(SelectedTraitMethod {
            declaration,
            impl_arguments,
        }))
    }

    pub(in crate::check) fn impl_bounds_satisfied(
        &mut self,
        bounds: &ParamBounds,
        substitutions: &HashMap<crate::ParamHead, Ty>,
    ) -> bool {
        self.impl_bounds_match(bounds, substitutions, false)
    }

    fn impl_bounds_match(
        &mut self,
        bounds: &ParamBounds,
        substitutions: &HashMap<crate::ParamHead, Ty>,
        permit_open: bool,
    ) -> bool {
        let bounds = bounds.map_types(|ty| ty.substitute_type_params_parallel(substitutions));
        let matched = bounds.iter().all(|(subject, condition)| {
            self.impl_bound_subject(*subject, substitutions, &bounds)
                .is_some_and(|argument| {
                    (permit_open && argument.has_inference_var())
                        || (self.type_satisfies_bound(&argument, condition)
                            && self.bound_associated_types_agree(&argument, condition)
                            && self.declared_supertraits_apply(&argument, condition))
                })
        });
        matched
    }

    /// The condition that keeps a declared impl of `bound` from applying to
    /// `ty`: for `Pair<Z>: Display` under `impl<T: Display> Display for
    /// Pair<T>`, that is `Z: Display`. `None` when no impl covers `ty`.
    pub(in crate::check) fn unmet_impl_condition(
        &mut self,
        ty: &Ty,
        bound: &TraitRef,
    ) -> Option<(Ty, TraitRef)> {
        fn holds(ty: &Ty, part: &Ty) -> bool {
            ty.any_child(&|child| child == part || holds(child, part))
        }
        let ty = self.normalize_preserving_aliases(ty);
        let (part, condition) = self.unmet_condition_of_impl(&ty, bound)?;
        // A smaller part can have an impl with a condition of its own.
        if holds(&ty, &part) {
            if let Some(inner) = self.unmet_impl_condition(&part, &condition) {
                return Some(inner);
            }
        }
        Some((part, condition))
    }

    /// Why `ty` has no `method`, when a trait impl gives it one under a
    /// condition that `ty` does not meet: the refusal and its help.
    pub(in crate::check) fn conditional_method_refusal(
        &mut self,
        ty: &Ty,
        method: &str,
    ) -> Option<(String, String)> {
        let key = Self::impl_self_key(ty)?;
        let mut declared: Vec<_> = self
            .trait_impls
            .keys()
            .filter(|(implemented, _)| *implemented == key || *implemented == Self::BLANKET_KEY)
            .map(|(_, declared)| *declared)
            .collect();
        declared.sort_unstable();
        declared.into_iter().find_map(|declared| {
            self.lookup_trait_method_with_origin(declared, method)?;
            let (part, condition) = self.unmet_impl_condition(ty, &TraitRef::bare(declared))?;
            let refusal = format!(
                "`{method}` cannot be called on `{}`: `{}` does not implement `{}`",
                ty.user_facing(),
                part.user_facing(),
                self.trait_ref_display(&condition),
            );
            let mut help = format!(
                "`impl {}` supplies `{method}` only when `{}: {}`",
                self.defs.display(declared),
                part.user_facing(),
                self.trait_ref_display(&condition),
            );
            if part.is_instant() && self.arithmetic_trait(condition.trait_id) {
                help.push_str("; ");
                help.push_str(super::types::INSTANT_OPERATOR_HELP);
            }
            Some((refusal, help))
        })
    }

    fn unmet_condition_of_impl(
        &mut self,
        receiver: &Ty,
        bound: &TraitRef,
    ) -> Option<(Ty, TraitRef)> {
        let key = Self::impl_self_key(receiver)?;
        for (_, row) in self.impls_providing(&key, bound.trait_id) {
            let snapshot = self.subst.snapshot();
            let substitutions: HashMap<_, _> = row
                .params
                .iter()
                .map(|parameter| (*parameter, Ty::Var(TypeVar::fresh())))
                .collect();
            let target = row.target.substitute_type_params_parallel(&substitutions);
            let unmet = if self.impl_receiver_matches(&target, receiver) {
                let bounds = row
                    .bounds
                    .map_types(|ty| ty.substitute_type_params_parallel(&substitutions));
                let unmet = bounds.iter().find_map(|(subject, condition)| {
                    let argument = self.impl_bound_subject(*subject, &substitutions, &bounds)?;
                    if argument.has_inference_var() {
                        return None;
                    }
                    let unmet = if self.type_satisfies_bound(&argument, condition) {
                        self.inapplicable_supertrait(&argument, condition)?
                    } else {
                        condition.clone()
                    };
                    Some((argument, unmet))
                });
                unmet
            } else {
                None
            };
            self.subst.restore(snapshot);
            if unmet.is_some() {
                return unmet;
            }
        }
        None
    }

    pub(in crate::check) fn impl_bound_subject(
        &mut self,
        subject: crate::TypeParamId,
        substitutions: &HashMap<crate::ParamHead, Ty>,
        bounds: &ParamBounds,
    ) -> Option<Ty> {
        if let Some(argument) = substitutions
            .iter()
            .find_map(|(parameter, argument)| (parameter.id == subject).then_some(argument))
        {
            return Some(self.normalize_preserving_aliases(argument));
        }
        let ((base, trait_id, associated), args) =
            self.registry.associated_types.projection_for_id(subject)?;
        let args = args
            .iter()
            .map(|argument| self.instantiate_schema_type(argument, substitutions))
            .collect();
        let receiver = self.impl_bound_subject(base.id, substitutions, bounds)?;
        let selected = TraitRef {
            trait_id,
            args,
            assoc: Vec::new(),
        };
        let mut applications: Vec<_> = bounds
            .of(base.id)
            .flat_map(|bound| self.applied_trait_closure(bound, Some(&receiver)))
            .filter(|bound| bound.trait_id == trait_id)
            .collect();
        if !selected.args.is_empty() {
            applications.retain(|bound| self.bound_arguments_agree(bound, &selected));
        }
        let mut applications = applications.into_iter();
        let Some(application) = applications.next() else {
            return Some(self.project_associated_type(
                &receiver,
                trait_id,
                &selected.args,
                associated,
            ));
        };
        if applications.any(|other| {
            other.args.len() != application.args.len()
                || !self.bound_arguments_agree(&other, &application)
        }) {
            return None;
        }
        self.bound_associated_type(&receiver, &application, associated)
    }

    /// Probe associated equalities without committing inference from a candidate.
    pub(in crate::check) fn bound_associated_types_agree(
        &mut self,
        receiver: &Ty,
        bound: &TraitRef,
    ) -> bool {
        let snapshot = self.subst.snapshot();
        let agree = bound.assoc.iter().all(|(name, expected)| {
            self.bound_associated_type(receiver, bound, *name)
                .is_some_and(|actual| self.bound_types_agree(&actual, expected))
        });
        self.subst.restore(snapshot);
        agree
    }

    /// Resolve an associated equality through the same applied trait bound.
    /// A binder can carry several applications of one trait with different
    /// associated types.
    pub(super) fn bound_associated_type(
        &mut self,
        receiver: &Ty,
        bound: &TraitRef,
        name: Symbol,
    ) -> Option<Ty> {
        let receiver = self.normalize_preserving_aliases(receiver);
        let application = self.associated_type_application(&receiver, bound, name)?;
        if !application.args.is_empty() {
            let abstract_receiver = self.bound_parameter(&receiver).is_some()
                || matches!(receiver, Ty::AssocType { .. });
            let carried_bounds = match &receiver {
                Ty::TraitObject { traits } => traits
                    .iter()
                    .filter_map(TraitRef::from_object_bound)
                    .collect(),
                _ if abstract_receiver => self.active_bounds_for_type(&receiver),
                _ => {
                    let args: Vec<_> = application
                        .args
                        .iter()
                        .map(|arg| self.normalize_for_use(arg).materialize_literal_defaults())
                        .collect();
                    return self
                        .registry
                        .associated_types
                        .implementation(
                            &receiver.materialize_literal_defaults(),
                            application.trait_id,
                            Some(&args),
                            name,
                        )
                        .map(|ty| self.normalize_preserving_aliases(&ty));
                }
            };
            let mut matching_application = false;
            for carried in carried_bounds {
                let binding = carried.assoc.iter().find(|(assoc, _)| *assoc == name);
                let matches = if carried.trait_id == application.trait_id {
                    self.bound_arguments_agree(&carried, &application)
                } else if binding.is_some() {
                    let Some(declaring) = self
                        .associated_type_application(&receiver, &carried, name)
                        .filter(|declaring| declaring.trait_id == application.trait_id)
                    else {
                        continue;
                    };
                    self.bound_arguments_agree(&declaring, &application)
                } else {
                    continue;
                };
                if matches {
                    matching_application = true;
                    if let Some((_, ty)) = binding {
                        return Some(ty.clone());
                    }
                }
            }
            // An unbound item still equals its own projection for the
            // matching trait application.
            if !abstract_receiver || !matching_application {
                return None;
            }
        }
        Some(self.project_associated_type(&receiver, application.trait_id, &application.args, name))
    }

    /// Follow supertrait arguments to the unique application that owns an item.
    fn associated_type_application(
        &mut self,
        receiver: &Ty,
        bound: &TraitRef,
        name: Symbol,
    ) -> Option<TraitRef> {
        let owners = self.associated_type_owners(bound.trait_id, name.as_str());
        let [owner] = owners.as_slice() else {
            return None;
        };
        if *owner == bound.trait_id {
            return Some(bound.clone());
        }
        let mut applications = self
            .applied_trait_closure(bound, Some(receiver))
            .into_iter()
            .filter(|application| application.trait_id == *owner);
        let first = applications.next()?;
        applications
            .all(|other| {
                first.args.len() == other.args.len() && self.bound_arguments_agree(&other, &first)
            })
            .then_some(first)
    }

    /// Keep authored identities when opening the binders used by impl
    /// obligations; expand aliases only at concrete mismatching subterms.
    fn impl_receiver_matches(&mut self, expected: &Ty, actual: &Ty) -> bool {
        let snapshot = self.subst.snapshot();
        let matches = self.impl_receiver_matches_inner(expected, actual, &mut Vec::new());
        if !matches {
            self.subst.restore(snapshot);
        }
        matches
    }

    fn impl_receiver_matches_inner(
        &mut self,
        expected: &Ty,
        actual: &Ty,
        active_aliases: &mut Vec<(bool, Ty)>,
    ) -> bool {
        let expected = self
            .normalize_preserving_aliases(expected)
            .materialize_literal_defaults();
        let actual = self
            .normalize_preserving_aliases(actual)
            .materialize_literal_defaults();
        if let (
            Ty::Named {
                head: crate::TypeHead::Builtin(crate::BuiltinType::Generator),
                args,
            },
            Ty::Generator {
                yields, returns, ..
            },
        ) = (&expected, &actual)
        {
            return args.len() == 2
                && self.impl_receiver_matches_inner(&args[0], yields, active_aliases)
                && self.impl_receiver_matches_inner(&args[1], returns, active_aliases);
        }
        if matches!(expected, Ty::Var(_)) || matches!(actual, Ty::Var(_)) {
            return crate::unify::unify_exact(&mut self.subst, &expected, &actual).is_ok();
        }

        let mut expected_children = Vec::new();
        let expected_shape = expected.map_children(&mut |child| {
            expected_children.push(child.clone());
            Ty::Unit
        });
        let mut actual_children = Vec::new();
        let actual_shape = actual.map_children(&mut |child| {
            actual_children.push(child.clone());
            Ty::Unit
        });
        if expected_shape == actual_shape {
            return expected_children
                .iter()
                .zip(&actual_children)
                .all(|(expected, actual)| {
                    self.impl_receiver_matches_inner(expected, actual, active_aliases)
                });
        }

        let alias_target = |ty: &Ty| match ty {
            Ty::Named { head, args } => self.alias_target_for_instance(*head, args),
            _ => None,
        };
        let (alias, target, expected_alias) = if let Some(target) = alias_target(&expected) {
            (&expected, target, true)
        } else if let Some(target) = alias_target(&actual) {
            (&actual, target, false)
        } else {
            return crate::unify::unify_exact(&mut self.subst, &expected, &actual).is_ok();
        };
        let ancestors = || {
            active_aliases
                .iter()
                .filter(|(expected_side, _)| *expected_side == expected_alias)
                .map(|(_, ancestor)| ancestor)
        };
        if super::admissibility::StructuralTypeWalk::outgrows(ancestors(), alias)
            || ancestors().any(|ancestor| {
                ancestor == alias
                    || super::admissibility::StructuralTypeWalk::grows_from(ancestor, alias)
            })
        {
            return false;
        }
        active_aliases.push((expected_alias, alias.clone()));
        let matches = if expected_alias {
            self.impl_receiver_matches_inner(&target, &actual, active_aliases)
        } else {
            self.impl_receiver_matches_inner(&expected, &target, active_aliases)
        };
        active_aliases.pop();
        matches
    }

    fn bound_types_agree(&mut self, expected: &Ty, actual: &Ty) -> bool {
        let expected = self
            .normalize_for_use(expected)
            .materialize_literal_defaults();
        let actual = self
            .normalize_for_use(actual)
            .materialize_literal_defaults();
        crate::unify::unify_exact(&mut self.subst, &expected, &actual).is_ok()
    }

    /// Prove a bound with `proof` for a use at `span`, and owe what the proof
    /// takes for granted at each instantiation. A type can be taken for
    /// `Clone` because its parameters are, though a written impl can satisfy
    /// a parameter's bound without giving a type that holds the parameter a
    /// copy; and an impl condition can be met by a type whose impl of a
    /// supertrait applies only at some arguments.
    pub(in crate::check) fn prove_at_instances(
        &mut self,
        span: &Span,
        proof: impl FnOnce(&mut Self) -> bool,
    ) -> bool {
        let outer = self.assumed_facts.replace(Vec::new());
        let proven = proof(self);
        let assumed = std::mem::replace(&mut self.assumed_facts, outer);
        if proven {
            for fact in assumed.into_iter().flatten() {
                match fact {
                    AssumedFact::Clone(ty) => self.require_clone(&ty, span),
                    AssumedFact::Supertrait {
                        declaring,
                        supertrait,
                        ty,
                    } => self.record_generic_requirement(
                        GenericRequirementKind::Supertrait {
                            declaring,
                            supertrait,
                        },
                        &ty,
                        span,
                    ),
                }
            }
        }
        proven
    }

    /// Note that the proof under way takes `fact` for granted.
    pub(in crate::check) fn assume(&mut self, fact: AssumedFact) {
        if let Some(assumed) = &mut self.assumed_facts {
            if !assumed.contains(&fact) {
                assumed.push(fact);
            }
        }
    }

    /// Whether `ty` satisfies a bound: a compiler predicate by its structural
    /// rule, a declared trait by an impl, and a binder by its own bounds.
    pub(in crate::check) fn type_satisfies_bound(&mut self, ty: &Ty, bound: &TraitRef) -> bool {
        if self.bounds_provide(&self.active_bounds_for_type(ty), bound) {
            return true;
        }
        let marker = self.trait_marker(bound.trait_id);
        // An associated type inside `ty` has the capabilities its trait
        // declares for it, as a parameter has those of its bounds.
        let bound_ty;
        let ty = if marker.is_some() && ty.contains_assoc_type() {
            bound_ty = self.intern_associated_schema_type(ty);
            &bound_ty
        } else {
            ty
        };
        // An unresolved or already-errored type says nothing about Display or
        // Clone; reporting it would cascade onto the first failure.
        let unknown = matches!(self.subst.resolve(ty), Ty::Var(_) | Ty::Error);
        match marker {
            // One authority decides Display: the impl lookup f-string
            // interpolation already uses.
            Some(MarkerTrait::Display) => return unknown || self.display_impl_type(ty).is_some(),
            // `Clone` answers whether the type has a copy operation; a record
            // whose fields all clone has one, so no empty impl is demanded.
            Some(MarkerTrait::Clone) => {
                if unknown {
                    return true;
                }
                // A written impl, conditions proved under the bounds in scope.
                if self.type_implements_trait_ref(ty, bound) {
                    return true;
                }
                // Otherwise the type's own copy operation.
                let declared = self.has_declared_clone(ty);
                if declared && ty.has_type_parameters() {
                    self.assume(AssumedFact::Clone(ty.clone()));
                }
                return declared;
            }
            Some(MarkerTrait::Serializable) => return self.satisfies_serializable(ty),
            Some(MarkerTrait::Send) => return self.type_is_send(ty),
            Some(MarkerTrait::Eq) if !ty.has_type_parameters() => {
                let ty = self.normalize_for_use(ty).materialize_literal_defaults();
                return ResolvedTy::from_ty(&ty)
                    .is_ok_and(|ty| self.has_value_capability(&ty, crate::ValueCapability::Eq));
            }
            _ => {}
        }
        if matches!(marker, Some(MarkerTrait::Ord | MarkerTrait::PartialOrd)) {
            return self.type_satisfies_registered_bound(ty, bound)
                && self.component_without_ordering(ty).is_none();
        }
        if marker.is_some() {
            return self.type_satisfies_registered_bound(ty, bound);
        }
        self.prove_conformance(ty, bound)
    }

    /// Prove a declared trait bound once per settled question. One record
    /// keeps each settled conformance answer: a root proof drops what only
    /// it established, and a selection snapshot also keeps answers that no
    /// provisional result decided, so nested receivers are proven once each
    /// across its queries.
    fn prove_conformance(&mut self, ty: &Ty, bound: &TraitRef) -> bool {
        if self.active_trait_proofs.is_empty() {
            self.conformance.retain(|_, answer| answer.lasting);
        }
        let key = (
            self.subst.resolve(ty),
            TraitRef {
                trait_id: bound.trait_id,
                args: bound.args.iter().map(|ty| self.subst.resolve(ty)).collect(),
                assoc: bound
                    .assoc
                    .iter()
                    .map(|(name, ty)| (*name, self.subst.resolve(ty)))
                    .collect(),
            },
        );
        // An inference variable's binding can still change, so only a
        // settled question has one answer.
        let settled = !key.0.has_inference_var()
            && !key.1.args.iter().any(Ty::has_inference_var)
            && !key.1.assoc.iter().any(|(_, ty)| ty.has_inference_var());
        // A lasting answer must mean the same wherever it is asked, and must
        // not stand in for a proof that would owe a fact at each instance.
        let lasting = settled
            && self.trait_method_selections.is_some()
            && self.assumed_facts.is_none()
            && self.binders_answer_alone();
        if let Some(answer) = self
            .conformance
            .get(&key)
            .filter(|answer| settled && (lasting || !answer.lasting))
            .cloned()
        {
            for fact in answer.assumed {
                self.assume(fact);
            }
            return answer.holds;
        }
        let provisional = self.provisional_trait_proofs;
        // Proven with a record of its own, so that a cached answer carries
        // everything it rests on.
        let outer = self
            .assumed_facts
            .is_some()
            .then(|| self.assumed_facts.replace(Vec::new()))
            .flatten();
        let satisfied = self.with_trait_proof(
            TraitProofKind::Conformance,
            ty,
            bound,
            Self::type_satisfies_registered_bound,
        );
        let assumed = match outer {
            Some(outer) => self.assumed_facts.replace(outer).unwrap_or_default(),
            None => Vec::new(),
        };
        if lasting && self.provisional_trait_proofs == provisional {
            self.conformance.insert(
                key,
                super::types::ConformanceAnswer {
                    holds: satisfied,
                    lasting: true,
                    assumed: Vec::new(),
                },
            );
        } else if satisfied && settled {
            self.conformance
                .entry(key)
                .or_insert(super::types::ConformanceAnswer {
                    holds: true,
                    lasting: false,
                    assumed: assumed.clone(),
                });
        }
        if satisfied {
            for fact in assumed {
                self.assume(fact);
            }
        }
        satisfied
    }

    fn type_satisfies_registered_bound(&mut self, ty: &Ty, bound: &TraitRef) -> bool {
        if self.arithmetic_trait(bound.trait_id) {
            return self.type_implements_trait_ref(ty, bound);
        }
        let marker = self.trait_marker(bound.trait_id);
        if marker.is_some_and(|marker| self.type_has_marker(ty, marker)) {
            return true;
        }
        match ty {
            // `instant` is ordered, hashable and printable like the `i64` it
            // is stored in. It is not `Num`: `instant + instant` is refused.
            Ty::Named {
                head: crate::TypeHead::Builtin(crate::BuiltinType::Instant),
                ..
            } => {
                self.type_implements_trait_ref(ty, bound)
                    || marker.is_some_and(|marker| {
                        marker != MarkerTrait::Num
                            && self.registry.implements_marker(&Ty::I64, marker)
                    })
            }
            Ty::Named {
                head: crate::TypeHead::Builtin(_) | crate::TypeHead::Actor(_),
                ..
            } if marker.is_some() => {
                marker.is_some_and(|marker| self.registry.implements_marker(ty, marker))
            }
            Ty::Named { head, .. } => {
                if self.type_implements_trait_ref(ty, bound) {
                    return true;
                }
                // A binder of the enclosing declaration satisfies the bound
                // its own bounds provide.
                match head {
                    crate::TypeHead::Param(param) => self.param_carries_bound(param.id, bound),
                    _ => false,
                }
            }
            Ty::TraitObject { traits } => traits
                .iter()
                .filter_map(TraitRef::from_object_bound)
                .any(|carried| {
                    let applications = self.applied_trait_closure(&carried, Some(ty));
                    self.bounds_provide(&applications, bound)
                }),
            // Primitives: a user impl first, then the structural marker.
            _ => {
                self.type_implements_trait_ref(ty, bound)
                    || marker.is_some_and(|marker| self.registry.implements_marker(ty, marker))
            }
        }
    }

    /// Whether `ty` satisfies `trait_id` with no arguments.
    pub(in crate::check) fn type_satisfies_trait(
        &mut self,
        ty: &Ty,
        trait_id: crate::DefId,
    ) -> bool {
        self.type_satisfies_bound(ty, &TraitRef::bare(trait_id))
    }

    /// Whether `ty` satisfies the trait a language item names; `false` when
    /// the prelude declares no such trait.
    pub(in crate::check) fn type_satisfies_lang_trait(
        &mut self,
        ty: &Ty,
        item: crate::LangItem,
    ) -> bool {
        self.lang_trait(item)
            .is_some_and(|trait_id| self.type_satisfies_trait(ty, trait_id))
    }

    /// Whether `ty` satisfies the compiler's `Send` predicate: the actor
    /// boundary asks this of the predicate itself, never of a trait spelled
    /// `Send` (R2).
    pub(in crate::check) fn type_is_send(&self, ty: &Ty) -> bool {
        self.type_has_marker(ty, MarkerTrait::Send)
    }

    /// A numeric parameter has the same scalar arithmetic operations as each
    /// concrete type admitted by the closed `Num` marker.
    pub(in crate::check) fn is_numeric_parameter(&self, ty: &Ty) -> bool {
        self.bound_parameter(ty).is_some() && self.type_has_marker(ty, MarkerTrait::Num)
    }

    pub(in crate::check) fn type_has_marker(&self, ty: &Ty, requested: MarkerTrait) -> bool {
        fn bound_type(checker: &Checker, ty: &Ty) -> Ty {
            checker.bound_parameter(ty).map_or_else(
                || ty.map_children_pub(&|child| bound_type(checker, child)),
                Ty::param,
            )
        }
        let ty = bound_type(self, &self.normalize_for_use(ty));
        self.registry
            .implements_marker_with_bounds(&ty, requested, &|leaf, marker| {
                self.leaf_carries_marker(leaf, marker)
            })
    }

    /// The part of `ty` that leaves it without `<`: a type that derives no
    /// ordering and has no implementation of its own. An `indirect enum` is
    /// ordered only by an `impl`.
    pub(in crate::check) fn component_without_ordering(&mut self, ty: &Ty) -> Option<Ty> {
        let mut pending = vec![self.normalize_for_use(ty).materialize_literal_defaults()];
        let mut seen = Vec::new();
        while let Some(current) = pending.pop() {
            if seen.contains(&current) {
                continue;
            }
            let members = match &current {
                Ty::Tuple(members) => members.clone(),
                Ty::Named {
                    head:
                        crate::TypeHead::Builtin(
                            crate::BuiltinType::Option | crate::BuiltinType::Result,
                        ),
                    args,
                } => args.clone(),
                Ty::Named {
                    head: head @ crate::TypeHead::Nominal(_),
                    args,
                } => {
                    // An implementation orders the value, whatever it holds.
                    match self.value_method_candidate(&current, ValueCapability::Less) {
                        Ok(Some(_)) => continue,
                        Ok(None) => {}
                        Err(_) => return Some(current),
                    }
                    let Some(definition) = self.head_type_def(*head) else {
                        continue;
                    };
                    if definition.is_indirect
                        || !matches!(
                            definition.kind,
                            TypeDefKind::Struct | TypeDefKind::Record | TypeDefKind::Enum
                        )
                    {
                        return Some(current);
                    }
                    let arguments = definition
                        .type_params
                        .iter()
                        .copied()
                        .zip(args.iter().cloned())
                        .collect();
                    let mut members: Vec<_> = Self::structural_member_types_for_type(definition)
                        .iter()
                        .map(|member| {
                            self.normalize_for_use(
                                &member.substitute_type_params_parallel(&arguments),
                            )
                        })
                        .collect();
                    // Fields are held unordered; name the same one every time.
                    members.sort_by_cached_key(|member| member.user_facing().to_string());
                    members
                }
                _ => continue,
            };
            pending.extend(members.into_iter().rev());
            seen.push(current);
        }
        None
    }

    /// Why no ordering operator applies to `ty`, and what gives it one.
    pub(in crate::check) fn ordering_advice(&mut self, ty: &Ty) -> Option<String> {
        // A type held back by a plain member needs no advice, and one that
        // grows without end has no finite set of members to search.
        if !self.type_has_marker(ty, MarkerTrait::PartialOrd) {
            return None;
        }
        let component = self.component_without_ordering(ty)?;
        let indirect = self
            .ty_type_def(&component)
            .is_some_and(|definition| definition.is_indirect);
        let shown = component.user_facing().to_string();
        indirect.then(|| {
            format!(
                "an `indirect enum` derives no ordering; write `impl PartialOrd for {shown}`, \
                 or `impl Ord for {shown}` when every two values are ordered"
            )
        })
    }

    /// The trait a qualified associated path (`<T as Trait>.member`) names,
    /// or `None` after reporting why it names none.
    pub(in crate::check) fn resolve_qualified_trait(
        &mut self,
        path: &hew_parser::ast::Path,
        member: Ident,
        span: &Span,
    ) -> Option<crate::DefId> {
        if let Some(trait_id) = self.resolve_trait_path(path) {
            return Some(trait_id);
        }
        let written = path.to_string();
        let ambiguous = match (self.scope_site(), path.segments.as_slice()) {
            (Some(site), [(head, _)]) => {
                self.scopes.ambiguous_import(site.file, head.name).to_vec()
            }
            _ => Vec::new(),
        };
        if ambiguous.len() > 1 {
            let mut owners: Vec<String> = ambiguous
                .iter()
                .filter_map(|binding| self.binding_path(*binding))
                .collect();
            owners.sort();
            self.report_error_with_suggestions(
                TypeErrorKind::AssocItemAmbiguous,
                span,
                format!(
                    "associated item `{member}` is ambiguous because trait `{written}` has multiple imported owners"
                ),
                owners
                    .iter()
                    .map(|owner| format!("qualify the trait as `{owner}`"))
                    .collect(),
            );
        } else {
            self.report_error(
                TypeErrorKind::PathMemberNotFound,
                span,
                format!("cannot resolve trait `{written}` for associated item `{member}`"),
            );
        }
        None
    }

    /// The generic binder `ty` is, when it is a bare one.
    pub(in crate::check) fn bare_param(ty: &Ty) -> Option<crate::ParamHead> {
        match ty {
            Ty::Named {
                head: crate::TypeHead::Param(param),
                args,
            } if args.is_empty() => Some(*param),
            _ => None,
        }
    }

    /// Record the active impl block's conformance: `trait_ref` for its
    /// resolved target, and the methods the block writes.
    pub(in crate::check) fn record_trait_impl_from_decl(
        &mut self,
        id: &ImplDecl,
        trait_ref: &TraitRef,
        span: &Span,
    ) {
        let Some(target) = self.current_impl_target() else {
            return;
        };
        self.record_trait_impl_methods(
            &target,
            trait_ref.trait_id,
            id.methods.iter().map(|method| method.name.name),
        );
        let params =
            self.source_parameter_heads(id.type_params.as_deref().unwrap_or_default(), span);
        let bounds = self.collect_type_param_bounds(
            id.type_params.as_ref(),
            id.where_clause.as_ref(),
            &mut Vec::new(),
        );
        self.record_trait_impl(&target, trait_ref, params, bounds);
    }
}

/// Preserve boundary types from the matched receiver and trait application,
/// including opacity inside nested arguments.
fn resolve_impl_arguments(
    arguments: &[Ty],
    receiver: &ResolvedTy,
    trait_args: &[ResolvedTy],
) -> Option<Vec<ResolvedTy>> {
    if arguments.is_empty() {
        return Some(Vec::new());
    }
    let mut components = vec![receiver.clone()];
    components.extend_from_slice(trait_args);
    let mut concrete = HashMap::default();
    while let Some(ty) = components.pop() {
        concrete.entry(ty.to_ty()).or_insert_with(|| {
            crate::type_facts::push_type_components(&ty, &mut components);
            ty
        });
    }
    arguments
        .iter()
        .map(|ty| {
            concrete
                .get(ty)
                .cloned()
                .or_else(|| ResolvedTy::from_ty(ty).ok())
        })
        .collect()
}
