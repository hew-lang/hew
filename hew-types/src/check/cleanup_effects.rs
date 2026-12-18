//! Source-visible suspension caused by releasing owned values.

use std::collections::{HashMap, HashSet};

use hew_parser::ast::{Expr, Span, Spanned};

use super::effects::{EffectBody, EffectGraph};
use super::{Checker, SpanKey, VariantDef};
use crate::env::{Binding, BindingOrigin, InitState};
use crate::{BuiltinType, ParamHead, Ty};

#[derive(Debug, Clone)]
pub struct CleanupValue {
    ty: Ty,
    absent: Vec<Vec<String>>,
    /// A borrowed parameter owns only the places it has replaced.
    owned: Option<Vec<Vec<String>>>,
    own_close: bool,
    static_callable: bool,
    candidates: super::IndirectCallCandidates,
}

#[derive(Debug, Clone)]
pub struct CleanupEffect {
    pub owner: EffectBody,
    pub(super) site: Option<SpanKey>,
    value: CleanupValue,
    pub witness: String,
    pub captured: bool,
}

impl Checker {
    /// A pattern may bind several parts of one owned result. Their implicit
    /// releases are all consequences of the same initializer.
    pub(super) fn record_cleanup_initializer(&mut self, pattern: &Span, initializer: &Span) {
        if !self.in_interceptor_body() {
            return;
        }
        let source = SpanKey::in_module(initializer, self.current_module_idx);
        for binding in self.env.visible_bindings_from_depth(self.env.depth() - 1) {
            let Some(span) = &binding.def_span else {
                continue;
            };
            if pattern.start <= span.start && span.end <= pattern.end && span.start < source.start {
                self.effect_graph.cleanup_origins.insert(
                    SpanKey::in_module(span, self.current_module_idx),
                    source.clone(),
                );
            }
        }
    }

    /// Follow a temporary through a chain of projections and calls. Arguments
    /// are independent expressions with their own cleanup sites.
    pub(super) fn record_cleanup_receiver(&mut self, expr: &Expr, span: &Span) {
        let receiver = match expr {
            Expr::MethodCall { receiver, .. } => receiver,
            Expr::FieldAccess { object, .. } | Expr::Index { object, .. } => object,
            Expr::Call { function, .. } => function,
            _ => return,
        };
        if receiver.1.end < span.end && self.in_interceptor_body() {
            self.effect_graph.cleanup_origins.insert(
                SpanKey::in_module(&receiver.1, self.current_module_idx),
                SpanKey::in_module(span, self.current_module_idx),
            );
        }
    }

    pub(super) fn resource_close_instances(&self, ty: &Ty) -> Vec<(crate::DefId, Ty, Vec<Ty>)> {
        cleanup_targets(
            &CleanupValue {
                ty: ty.clone(),
                absent: Vec::new(),
                owned: None,
                own_close: false,
                static_callable: false,
                candidates: super::IndirectCallCandidates::unknown(),
            },
            &HashMap::new(),
            self,
            true,
        )
        .into_iter()
        .filter_map(|target| match target {
            CleanupTarget::Body {
                body: EffectBody::Declaration(method),
                receiver,
                type_args,
                ..
            } => Some((method, receiver, type_args)),
            _ => None,
        })
        .collect()
    }

    fn binding_cleanup(&self, binding: &Binding) -> Option<CleanupValue> {
        if binding.origin == BindingOrigin::Synthetic
            || self.actor_field_binding_ids.contains_key(&binding.id)
            || binding.is_moved
            || binding.released_at.is_some()
            || binding.init_state == InitState::Unassigned
            || binding.borrowed_value
        {
            return None;
        }
        let owned = (binding.is_param()
            && binding.parameter_ownership == crate::env::ParameterOwnership::Borrow)
            .then(|| binding.parameter_replacements.clone());
        if owned.as_ref().is_some_and(Vec::is_empty) {
            return None;
        }
        let own_close = self
            .resource_close_for_ty(&binding.ty)
            .is_some_and(|close| {
                self.effect_graph.current_body == Some(EffectBody::Declaration(close))
                    && binding.is_receiver()
            });
        Some(CleanupValue {
            ty: binding.ty.clone(),
            absent: binding
                .moved_places
                .iter()
                .map(|place| place.path.clone())
                .collect(),
            owned,
            own_close,
            candidates: binding.value_candidates.clone(),
            static_callable: matches!(binding.ty.callable_body(), Ty::Function { .. })
                && Self::static_callable_candidates(&binding.value_candidates),
        })
    }

    fn static_callable_candidates(candidates: &super::IndirectCallCandidates) -> bool {
        !candidates.may_be_unknown
            && !candidates.known.is_empty()
            && candidates
                .known
                .iter()
                .all(|candidate| matches!(candidate, super::CallableCandidate::Declaration(_)))
    }

    fn record_cleanup(&mut self, value: CleanupValue, span: Option<&Span>) {
        if let Some(owner) = self.effect_graph.current_body.clone() {
            self.effect_graph.releases.push(CleanupEffect {
                owner,
                site: span.map(|span| SpanKey::in_module(span, self.current_module_idx)),
                witness: format!("implicit release of {}", value.ty.user_facing()),
                value,
                captured: false,
            });
        }
    }

    pub(super) fn record_join_cleanup_effects(&mut self, bindings: &[Binding]) {
        for binding in bindings {
            if let Some(value) = self.binding_cleanup(binding) {
                self.record_cleanup(value, binding.def_span.as_ref());
            }
        }
    }

    pub(super) fn record_scope_cleanup_effects(&mut self) {
        let values: Vec<_> = self
            .env
            .current_scope_bindings()
            .filter_map(|(_, id)| self.env.binding_by_id(id))
            .filter_map(|binding| Some((self.binding_cleanup(binding)?, binding.def_span.clone())))
            .collect();
        for (value, span) in values {
            self.record_cleanup(value, span.as_ref());
        }
    }

    pub(super) fn pop_scope_with_cleanup(&mut self) {
        self.record_scope_cleanup_effects();
        self.env.pop_scope();
    }

    pub(super) fn record_return_cleanup_effects(&mut self) {
        let values: Vec<_> = self
            .env
            .visible_bindings_from_depth(self.lambda_capture_depth.unwrap_or(0))
            .filter(|binding| {
                matches!(
                    binding.origin,
                    BindingOrigin::Local
                        | BindingOrigin::Parameter
                        | BindingOrigin::ReceiverParameter
                )
            })
            .filter_map(|binding| Some((self.binding_cleanup(binding)?, binding.def_span.clone())))
            .collect();
        for (value, span) in values {
            self.record_cleanup(value, span.as_ref());
        }
    }

    pub(super) fn record_expression_cleanup_effect(&mut self, expr: &Expr, span: &Span, ty: &Ty) {
        self.record_temporary_cleanup(ty, self.callable_candidates_for_expr(expr, span), span);
    }

    pub(super) fn record_owned_cleanup_effect(&mut self, ty: &Ty, span: &Span) {
        self.record_temporary_cleanup(ty, super::IndirectCallCandidates::unknown(), span);
    }

    fn record_temporary_cleanup(
        &mut self,
        ty: &Ty,
        candidates: super::IndirectCallCandidates,
        span: &Span,
    ) {
        self.record_cleanup(
            CleanupValue {
                ty: ty.clone(),
                absent: Vec::new(),
                owned: None,
                own_close: false,
                static_callable: false,
                candidates,
            },
            Some(span),
        );
    }

    pub(super) fn record_assignment_cleanup_effect(&mut self, target: &Spanned<Expr>, ty: &Ty) {
        if let Some((root, path)) = self.expr_place(&target.0) {
            if self.env.lookup_ref(root).is_none_or(|binding| {
                binding.is_moved
                    || binding.init_state == InitState::Unassigned
                    || binding.released_at.is_some()
                    || binding.borrowed_value
                    || (binding.is_param()
                        && binding.parameter_ownership == crate::env::ParameterOwnership::Borrow
                        && !binding
                            .parameter_replacements
                            .iter()
                            .any(|owned| path.starts_with(owned)))
            }) || self.env.place_move_conflict(root, &path).is_some()
            {
                return;
            }
        }
        let static_callable = matches!(ty.callable_body(), Ty::Function { .. })
            && self.expr_place(&target.0).is_some_and(|(root, path)| {
                path.is_empty()
                    && self.env.lookup_ref(root).is_some_and(|binding| {
                        Self::static_callable_candidates(&binding.value_candidates)
                    })
            });
        self.record_cleanup(
            CleanupValue {
                ty: ty.clone(),
                absent: Vec::new(),
                owned: None,
                own_close: false,
                static_callable,
                candidates: self.callable_candidates_for_expr(&target.0, &target.1),
            },
            Some(&target.1),
        );
    }

    pub(super) fn record_once_capture_cleanup(
        &mut self,
        key: SpanKey,
        captures: &[super::ClosureCaptureFact],
    ) {
        let values = captures
            .iter()
            .map(|capture| CleanupValue {
                ty: capture.ty.clone(),
                absent: Vec::new(),
                owned: None,
                own_close: false,
                candidates: capture.value_candidates.clone(),
                static_callable: matches!(capture.ty.callable_body(), Ty::Function { .. })
                    && Self::static_callable_candidates(&capture.value_candidates),
            })
            .collect();
        self.effect_graph
            .once_releases
            .insert(EffectBody::Closure(key), values);
    }

    pub(super) fn published_cleanup_effects(&self, graph: &EffectGraph) -> Vec<CleanupEffect> {
        let mut effects = graph.releases.clone();
        for (owner, values) in &graph.once_releases {
            for value in values {
                effects.push(CleanupEffect {
                    owner: owner.clone(),
                    site: None,
                    value: value.clone(),
                    witness: "release of captured values".to_string(),
                    captured: true,
                });
            }
        }
        for effect in &mut effects {
            effect.value.ty = self.subst.resolve(&effect.value.ty);
        }
        effects
    }

    pub(super) fn cleanup_type_targets(
        &self,
        ty: &Ty,
        substitutions: &HashMap<ParamHead, Ty>,
        unknown: bool,
    ) -> Vec<CleanupTarget> {
        cleanup_targets(
            &CleanupValue::for_type(self.subst.resolve(ty)),
            substitutions,
            self,
            unknown,
        )
    }
}

impl CleanupValue {
    fn for_type(ty: Ty) -> Self {
        Self {
            ty,
            absent: Vec::new(),
            owned: None,
            own_close: false,
            static_callable: false,
            candidates: super::IndirectCallCandidates::unknown(),
        }
    }
}

/// The effect solver borrows the checker immutably for this entire snapshot.
/// Only exact type classification is retained; per-value release state is walked
/// for each query.
pub(super) struct CleanupSession<'a> {
    checker: &'a Checker,
    facts: crate::TypeFactService,
}

impl std::ops::Deref for CleanupSession<'_> {
    type Target = Checker;
    fn deref(&self) -> &Self::Target {
        self.checker
    }
}

impl<'a> CleanupSession<'a> {
    pub(super) fn new(checker: &'a Checker) -> Self {
        Self {
            checker,
            facts: crate::TypeFactService::new(
                checker.type_fact_context(),
                std::collections::BTreeMap::new(),
            ),
        }
    }

    pub(super) fn cleanup_effect_targets(
        &self,
        effect: &CleanupEffect,
        substitutions: &HashMap<ParamHead, Ty>,
        unknown: bool,
    ) -> Vec<CleanupTarget> {
        self.cleanup_value_targets(&effect.value, substitutions, unknown)
    }

    pub(super) fn cleanup_type_targets(
        &self,
        ty: &Ty,
        substitutions: &HashMap<ParamHead, Ty>,
        unknown: bool,
    ) -> Vec<CleanupTarget> {
        self.cleanup_value_targets(
            &CleanupValue {
                ty: ty.clone(),
                absent: Vec::new(),
                owned: None,
                own_close: false,
                static_callable: false,
                candidates: super::IndirectCallCandidates::unknown(),
            },
            substitutions,
            unknown,
        )
    }

    pub(super) fn cleanup_known_value_targets(
        &self,
        ty: &Ty,
        candidates: super::IndirectCallCandidates,
        substitutions: &HashMap<ParamHead, Ty>,
        unknown: bool,
    ) -> Vec<CleanupTarget> {
        self.cleanup_value_targets(
            &CleanupValue {
                ty: ty.clone(),
                absent: Vec::new(),
                owned: None,
                own_close: false,
                static_callable: false,
                candidates,
            },
            substitutions,
            unknown,
        )
    }

    pub(super) fn once_cleanup_targets(
        &self,
        body: &EffectBody,
        graph: &EffectGraph,
        substitutions: &HashMap<ParamHead, Ty>,
        unknown: bool,
    ) -> Vec<CleanupTarget> {
        graph
            .once_releases
            .get(body)
            .into_iter()
            .flatten()
            .flat_map(|value| self.cleanup_value_targets(value, substitutions, unknown))
            .collect()
    }

    fn cleanup_value_targets(
        &self,
        value: &CleanupValue,
        substitutions: &HashMap<ParamHead, Ty>,
        unknown: bool,
    ) -> Vec<CleanupTarget> {
        let mut value = value.clone();
        value.ty = self.subst.resolve(&value.ty);
        cleanup_targets(&value, substitutions, self, unknown)
    }
}

/// Executable releases selected by the same structural walk used for suspension.
#[derive(Debug, Clone)]
pub enum CleanupTarget {
    Body {
        body: EffectBody,
        type_args: Vec<Ty>,
        receiver: Ty,
        candidates: super::IndirectCallCandidates,
    },
    Callable {
        ty: Ty,
        candidates: super::IndirectCallCandidates,
    },
    Unknown(Ty),
    Suspends,
}

trait CleanupModel {
    fn trivial(&self, ty: &Ty) -> bool;
    fn resource(&self, ty: &Ty) -> bool;
    fn close(&self, ty: &Ty) -> Option<(crate::DefId, Vec<Ty>)>;
    fn definition(&self, id: crate::NominalId) -> Option<&super::TypeDef>;
}

impl CleanupModel for Checker {
    fn trivial(&self, ty: &Ty) -> bool {
        cleanup_is_trivial(ty, &self.class_declarations())
    }
    fn resource(&self, ty: &Ty) -> bool {
        (match ty {
            Ty::Named { head, .. } => head.nominal(),
            _ => None,
        })
        .is_some_and(|id| self.registry.is_resource(id))
    }
    fn close(&self, ty: &Ty) -> Option<(crate::DefId, Vec<Ty>)> {
        let close = self.resource_close_for_ty(ty)?;
        let receiver = crate::ResolvedTy::from_ty(ty).ok()?;
        let args = self
            .impl_method_binders
            .get(&close)?
            .arguments(&self.defs, close, &receiver)
            .ok()?;
        Some((close, args.iter().map(crate::ResolvedTy::to_ty).collect()))
    }
    fn definition(&self, id: crate::NominalId) -> Option<&super::TypeDef> {
        self.type_defs.get(&id)
    }
}

impl CleanupModel for CleanupSession<'_> {
    fn trivial(&self, ty: &Ty) -> bool {
        cleanup_class_is_trivial(ty, |ty| self.facts.classify(ty))
    }
    fn resource(&self, ty: &Ty) -> bool {
        self.checker.resource(ty)
    }
    fn close(&self, ty: &Ty) -> Option<(crate::DefId, Vec<Ty>)> {
        self.checker.close(ty)
    }
    fn definition(&self, id: crate::NominalId) -> Option<&super::TypeDef> {
        self.checker.definition(id)
    }
}

struct OutputCleanup<'a> {
    output: &'a super::TypeCheckOutput,
    facts: &'a crate::TypeFactService,
}

impl std::ops::Deref for OutputCleanup<'_> {
    type Target = super::TypeCheckOutput;
    fn deref(&self) -> &Self::Target {
        self.output
    }
}

impl CleanupModel for OutputCleanup<'_> {
    fn trivial(&self, ty: &Ty) -> bool {
        cleanup_class_is_trivial(ty, |ty| self.facts.classify(ty))
    }
    fn resource(&self, ty: &Ty) -> bool {
        (match ty {
            Ty::Named { head, .. } => head.nominal(),
            _ => None,
        })
        .and_then(|id| self.type_fact_context.declarations().get(&id))
        .is_some_and(|decl| decl.marker == crate::DeclarationMarker::Resource)
    }
    fn close(&self, ty: &Ty) -> Option<(crate::DefId, Vec<Ty>)> {
        let receiver = crate::ResolvedTy::from_ty(ty).ok()?;
        let nominal = match ty {
            Ty::Named { head, .. } => head.nominal()?,
            _ => return None,
        };
        let close = self.resource_close.get(&nominal).copied()?;
        let args = self
            .type_fact_context
            .impl_method_arguments(close, &receiver)?;
        Some((close, args.iter().map(crate::ResolvedTy::to_ty).collect()))
    }
    fn definition(&self, id: crate::NominalId) -> Option<&super::TypeDef> {
        self.type_defs.get(&id)
    }
}

fn cleanup_is_trivial(ty: &Ty, declarations: &impl crate::value_class::ClassDeclarations) -> bool {
    cleanup_class_is_trivial(ty, |ty| {
        crate::value_class::classify_ty(ty, &crate::value_class::ClassContext::new(declarations))
    })
}

fn cleanup_class_is_trivial(
    ty: &Ty,
    classify: impl FnOnce(
        &crate::ResolvedTy,
    ) -> Result<(crate::ValueClass, crate::CloneKind), crate::ClassError>,
) -> bool {
    crate::ResolvedTy::from_ty(ty).ok().is_some_and(|ty| {
        matches!(
            classify(&ty),
            Ok((
                crate::ValueClass::BitCopy
                    | crate::ValueClass::AffineHandle
                    | crate::ValueClass::View
                    | crate::ValueClass::Linear,
                _
            )) | Err(crate::ClassError::RecursiveInstantiation { .. })
        )
    })
}

impl super::TypeCheckOutput {
    #[must_use]
    pub fn release_targets(
        &self,
        facts: &crate::TypeFactService,
        effect: &CleanupEffect,
        substitutions: &HashMap<ParamHead, Ty>,
    ) -> Vec<CleanupTarget> {
        cleanup_targets(
            &effect.value,
            substitutions,
            &OutputCleanup {
                output: self,
                facts,
            },
            true,
        )
    }

    #[must_use]
    pub fn owned_release_targets(
        &self,
        facts: &crate::TypeFactService,
        ty: &Ty,
        substitutions: &HashMap<ParamHead, Ty>,
        candidates: &super::IndirectCallCandidates,
    ) -> Vec<CleanupTarget> {
        cleanup_targets(
            &CleanupValue {
                ty: ty.clone(),
                absent: Vec::new(),
                owned: None,
                own_close: false,
                static_callable: false,
                candidates: candidates.clone(),
            },
            substitutions,
            &OutputCleanup {
                output: self,
                facts,
            },
            true,
        )
    }
}

/// One structural cleanup place, with callable provenance already projected to it.
struct CleanupPlace {
    ty: Ty,
    path: Vec<String>,
    own_close: bool,
    /// Slice of the current depth-first path since the last heap boundary.
    inline_ancestors: std::ops::Range<usize>,
    candidates: super::IndirectCallCandidates,
}

#[allow(
    clippy::too_many_lines,
    reason = "Keep the structural cleanup walk and its ownership filters together"
)]
fn cleanup_targets(
    value: &CleanupValue,
    substitutions: &HashMap<ParamHead, Ty>,
    model: &impl CleanupModel,
    unknown: bool,
) -> Vec<CleanupTarget> {
    let mut effects = Vec::new();
    let mut pending = vec![CleanupPlace {
        ty: value.ty.substitute_type_params_parallel(substitutions),
        path: Vec::new(),
        own_close: value.own_close,
        inline_ancestors: 0..0,
        candidates: value.candidates.clone(),
    }];
    let mut seen = HashSet::new();
    let mut ancestors = Vec::new();

    while let Some(CleanupPlace {
        ty,
        path,
        own_close,
        inline_ancestors,
        candidates,
    }) = pending.pop()
    {
        // An inline containment cycle has no realizable value. Leave its layout
        // diagnostic to HIR instead of growing symbolic field projections while
        // checking cleanup effects. Heap boundaries start a new inline chain.
        // Children are popped before their siblings. Restore the parent path
        // and reuse its exact types for every child.
        ancestors.truncate(inline_ancestors.end);
        if ancestors[inline_ancestors.clone()].contains(&ty) {
            continue;
        }
        if value.absent.iter().any(|absent| path.starts_with(absent)) {
            continue;
        }
        if value.owned.as_ref().is_some_and(|owned| {
            !owned
                .iter()
                .any(|owned| path.starts_with(owned) || owned.starts_with(&path))
        }) {
            continue;
        }
        let whole = value
            .owned
            .as_ref()
            .is_none_or(|owned| owned.iter().any(|owned| path.starts_with(owned)));
        let remaining_absent: Vec<_> = value
            .absent
            .iter()
            .filter_map(|absent| absent.strip_prefix(path.as_slice()).map(<[String]>::to_vec))
            .collect();
        let remaining_owned: Vec<_> = value
            .owned
            .iter()
            .flatten()
            .filter_map(|owned| owned.strip_prefix(path.as_slice()).map(<[String]>::to_vec))
            .collect();
        if !seen.insert((
            ty.clone(),
            own_close,
            whole,
            remaining_absent,
            remaining_owned,
            candidates.clone(),
        )) {
            continue;
        }
        if model.trivial(&ty) {
            continue;
        }
        let inline = match ty.callable_body() {
            Ty::Tuple(_) => true,
            Ty::Named { head, .. } => match head.builtin() {
                Some(BuiltinType::Option | BuiltinType::Result) => true,
                None => head
                    .nominal()
                    .and_then(|id| model.definition(id))
                    .is_some_and(|definition| !definition.is_indirect),
                _ => false,
            },
            _ => false,
        };
        let child_ancestors = if inline {
            ancestors.push(ty.clone());
            inline_ancestors.start..ancestors.len()
        } else {
            ancestors.len()..ancestors.len()
        };
        let mut child = |label: String, ty: Ty, candidates| {
            let mut child_path = path.clone();
            child_path.push(label);
            pending.push(CleanupPlace {
                ty,
                path: child_path,
                own_close: false,
                inline_ancestors: child_ancestors.clone(),
                candidates,
            });
        };
        match ty.callable_body() {
            Ty::Closure { captures, .. } => {
                for (index, ty) in captures.iter().enumerate() {
                    child(
                        index.to_string(),
                        ty.clone(),
                        super::IndirectCallCandidates::unknown(),
                    );
                }
            }
            Ty::Function { .. } if whole && !value.static_callable => {
                effects.push(CleanupTarget::Callable {
                    ty: ty.clone(),
                    candidates,
                });
            }
            Ty::TraitObject { .. } | Ty::Generator { .. } if whole => {
                effects.push(CleanupTarget::Callable {
                    ty: ty.clone(),
                    candidates,
                });
            }
            Ty::Var(_) if whole && unknown => effects.push(CleanupTarget::Unknown(ty.clone())),
            Ty::Tuple(fields) => {
                for (index, ty) in fields.iter().enumerate() {
                    child(
                        index.to_string(),
                        ty.clone(),
                        candidates.project_member(None, index),
                    );
                }
            }
            Ty::Array(element, size) if *size != 0 => child(
                "[]".into(),
                (**element).clone(),
                super::IndirectCallCandidates::unknown(),
            ),
            Ty::Named { head, args } => {
                if head.is_param() && whole && unknown {
                    effects.push(CleanupTarget::Unknown(ty.clone()));
                    continue;
                }
                if whole && model.resource(&ty) && !own_close {
                    match model.close(&ty) {
                        Some((close, type_args)) => effects.push(CleanupTarget::Body {
                            body: EffectBody::Declaration(close),
                            type_args,
                            receiver: ty.clone(),
                            candidates,
                        }),
                        None => effects.push(CleanupTarget::Unknown(ty.clone())),
                    }
                    continue;
                }
                match head.builtin() {
                    Some(BuiltinType::Generator) if whole => {
                        effects.push(CleanupTarget::Callable {
                            ty: ty.clone(),
                            candidates,
                        });
                    }
                    Some(
                        BuiltinType::Task
                        | BuiltinType::ActorCall
                        | BuiltinType::Stream
                        | BuiltinType::Sink,
                    ) if whole => {
                        effects.push(CleanupTarget::Suspends);
                        for (index, ty) in args.iter().enumerate() {
                            child(
                                index.to_string(),
                                ty.clone(),
                                super::IndirectCallCandidates::unknown(),
                            );
                        }
                    }
                    Some(
                        BuiltinType::Vec
                        | BuiltinType::VecIter
                        | BuiltinType::HashMapIter
                        | BuiltinType::HashMap
                        | BuiltinType::HashSet
                        | BuiltinType::Rc
                        | BuiltinType::Option
                        | BuiltinType::Result,
                    ) => {
                        for (index, ty) in args.iter().enumerate() {
                            child(
                                index.to_string(),
                                ty.clone(),
                                super::IndirectCallCandidates::unknown(),
                            );
                        }
                    }
                    Some(_) => {}
                    None => {
                        if let Some((owner, definition)) = head.nominal().and_then(|owner| {
                            model
                                .definition(owner)
                                .map(|definition| (owner, definition))
                        }) {
                            for (label, ty) in &definition.fields {
                                let projected = definition
                                    .field_order
                                    .iter()
                                    .position(|field| field == label)
                                    .map_or_else(super::IndirectCallCandidates::unknown, |index| {
                                        candidates.project_member(Some(owner), index)
                                    });
                                child(
                                    label.clone(),
                                    Checker::instantiate_type_def_member(
                                        ty,
                                        &definition.type_params,
                                        args,
                                    ),
                                    projected,
                                );
                            }
                            for variant in definition.variants.values() {
                                match variant {
                                    VariantDef::Unit => {}
                                    VariantDef::Tuple(fields) => {
                                        for (index, ty) in fields.iter().enumerate() {
                                            child(
                                                index.to_string(),
                                                Checker::instantiate_type_def_member(
                                                    ty,
                                                    &definition.type_params,
                                                    args,
                                                ),
                                                super::IndirectCallCandidates::unknown(),
                                            );
                                        }
                                    }
                                    VariantDef::Struct(fields) => {
                                        for (label, ty) in fields {
                                            child(
                                                label.clone(),
                                                Checker::instantiate_type_def_member(
                                                    ty,
                                                    &definition.type_params,
                                                    args,
                                                ),
                                                super::IndirectCallCandidates::unknown(),
                                            );
                                        }
                                    }
                                }
                            }
                        }
                    }
                }
            }
            _ => {}
        }
    }
    effects
}
