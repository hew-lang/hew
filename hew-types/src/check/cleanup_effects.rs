//! Source-visible suspension caused by releasing owned values.

use rustc_hash::{FxHashMap as HashMap, FxHashSet as HashSet};

use hew_parser::ast::{Expr, NominalPatternPayload, Pattern, Span, Spanned};

use super::effects::{EffectBody, EffectGraph};
use super::{Checker, SpanKey, VariantDef};
use crate::env::{Binding, BindingOrigin, InitState};
use crate::{BuiltinType, ParamHead, Ty};

enum PatternDiscardSink<'a> {
    Cleanup,
    GeneratorCursors(&'a mut Vec<(Ty, super::IndirectCallCandidates)>),
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct CleanupValue {
    pub(super) ty: Ty,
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
    pub(super) value: CleanupValue,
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

    pub(super) fn resource_close_instances(
        &self,
        ty: &Ty,
        facts: &crate::TypeFactService,
    ) -> Vec<(crate::DefId, Ty, Vec<Ty>)> {
        cleanup_targets(
            &CleanupValue {
                ty: ty.clone(),
                absent: Vec::new(),
                owned: None,
                own_close: false,
                static_callable: false,
                candidates: super::IndirectCallCandidates::unknown(),
            },
            &HashMap::default(),
            &CheckedCleanup {
                checker: self,
                facts,
            },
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

    /// Record what the innermost scope releases and declared, before it goes.
    pub(super) fn prepare_scope_close(&mut self) {
        self.record_scope_cleanup_effects();
        self.note_closed_bindings();
    }

    pub(super) fn pop_scope_with_cleanup(&mut self) {
        self.prepare_scope_close();
        self.env.pop_scope();
        self.report_refused_lent_uses();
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

    pub(super) fn record_projected_temporary_cleanup(
        &mut self,
        expr: &Expr,
        span: &Span,
        ty: &Ty,
        field: &str,
    ) {
        let resolved = self.subst.resolve(ty);
        let absent = if self.has_independent_fields(&resolved) {
            vec![vec![field.to_string()]]
        } else {
            Vec::new()
        };
        self.record_cleanup(
            CleanupValue {
                ty: resolved,
                absent,
                owned: None,
                own_close: false,
                static_callable: false,
                candidates: self.callable_candidates_for_expr(expr, span),
            },
            Some(span),
        );
    }

    fn emit_pattern_discard(
        &mut self,
        sink: &mut PatternDiscardSink<'_>,
        ty: &Ty,
        candidates: super::IndirectCallCandidates,
        span: &Span,
    ) {
        match sink {
            PatternDiscardSink::Cleanup => self.record_temporary_cleanup(ty, candidates, span),
            PatternDiscardSink::GeneratorCursors(out) => out.push((ty.clone(), candidates)),
        }
    }

    /// Record only the scrutinee parts a pattern leaves unbound (`_`, `..`,
    /// or omitted variant payloads) as held across any `yield` in the arm.
    /// Bound parts are tracked through `self.env` so moving/consuming them
    /// before a `yield` clears them.
    pub(super) fn enter_generator_pattern_discards(
        &mut self,
        pattern: &Spanned<Pattern>,
        ty: &Ty,
        source: &Spanned<Expr>,
        loan: bool,
    ) {
        if loan || self.generator_frame.is_none() {
            return;
        }
        let candidates = self.callable_candidates_for_expr(&source.0, &source.1);
        let mut discards = Vec::new();
        self.record_pattern_discard_cleanups_inner(
            pattern,
            ty,
            &candidates,
            Some(source),
            &source.1,
            &mut PatternDiscardSink::GeneratorCursors(&mut discards),
        );
        self.push_generator_cursors(discards);
        self.note_generator_scrutinee_matched(&super::SpanKey::in_module(
            &source.1,
            self.current_module_idx,
        ));
    }

    /// Record implicit releases for parts of an owned temporary that a pattern
    /// discards (wildcards, omitted record fields, or payload-ignoring variant
    /// patterns) instead of binding them to a local variable.
    pub(super) fn record_pattern_discard_cleanups(
        &mut self,
        pattern: &Spanned<Pattern>,
        ty: &Ty,
        source: &Spanned<Expr>,
        loan: bool,
    ) {
        if loan || self.expr_place(&source.0).is_some() {
            return;
        }
        let candidates = self.callable_candidates_for_expr(&source.0, &source.1);
        self.record_pattern_discard_cleanups_inner(
            pattern,
            ty,
            &candidates,
            Some(source),
            &source.1,
            &mut PatternDiscardSink::Cleanup,
        );
    }

    pub(super) fn record_owned_element_pattern_discard_cleanups(
        &mut self,
        pattern: &Spanned<Pattern>,
        ty: &Ty,
        span: &Span,
        loan: bool,
        candidates: Option<&super::IndirectCallCandidates>,
    ) {
        if loan {
            return;
        }
        self.record_pattern_discard_cleanups_inner(
            pattern,
            ty,
            candidates.unwrap_or(&super::IndirectCallCandidates::unknown()),
            None,
            span,
            &mut PatternDiscardSink::Cleanup,
        );
    }

    fn record_record_pattern_discard_cleanups(
        &mut self,
        pattern_span: &Span,
        fields: &[hew_parser::ast::PatternField],
        owner: Option<crate::NominalId>,
        candidates: Option<&super::IndirectCallCandidates>,
        span: &Span,
        sink: &mut PatternDiscardSink<'_>,
    ) {
        let key = SpanKey::in_module(pattern_span, self.current_module_idx);
        let Some(plan) = self.pending_pattern_plans.get(&key).cloned() else {
            return;
        };
        for field in &plan.fields {
            let field_candidates = match (owner, candidates) {
                (Some(owner), Some(candidates)) => candidates.project_member(
                    Some(owner),
                    usize::try_from(field.decl_idx).expect("checked field index"),
                ),
                _ => super::IndirectCallCandidates::unknown(),
            };
            match &field.sub {
                super::types::PlanSub::Wildcard => {
                    self.emit_pattern_discard(sink, &field.ty, field_candidates, span);
                }
                super::types::PlanSub::Nested(_) => {
                    if let Some(sub_pat) = fields
                        .iter()
                        .find(|source| source.name.name.as_str() == field.name)
                        .and_then(|source| source.pattern.as_ref())
                    {
                        self.record_pattern_discard_cleanups_inner(
                            sub_pat,
                            &field.ty,
                            &field_candidates,
                            None,
                            span,
                            sink,
                        );
                    }
                }
                super::types::PlanSub::Binding(_) | super::types::PlanSub::Literal(_) => {}
            }
        }
    }

    fn record_tuple_variant_pattern_discard_cleanups(
        &mut self,
        payload_tys: Option<&[Ty]>,
        sub_patterns: &[Spanned<Pattern>],
        span: &Span,
        sink: &mut PatternDiscardSink<'_>,
    ) {
        let Some(payload_tys) = payload_tys else {
            return;
        };
        let unknown = super::IndirectCallCandidates::unknown();
        for (sub_pat, payload_ty) in sub_patterns.iter().zip(payload_tys.iter()) {
            self.record_pattern_discard_cleanups_inner(
                sub_pat, payload_ty, &unknown, None, span, sink,
            );
        }
    }

    fn record_tuple_pattern_discard_cleanups(
        &mut self,
        sub_patterns: &[Spanned<Pattern>],
        elem_tys: &[Ty],
        candidates: &super::IndirectCallCandidates,
        source: Option<&Spanned<Expr>>,
        span: &Span,
        sink: &mut PatternDiscardSink<'_>,
    ) {
        let source_elems = source.and_then(|(expr, _)| match expr {
            Expr::Tuple(elems) => Some(elems.as_slice()),
            _ => None,
        });
        for (index, (sub_pat, elem_ty)) in sub_patterns.iter().zip(elem_tys.iter()).enumerate() {
            let elem_source = source_elems.and_then(|elems| elems.get(index));
            let elem_span = elem_source.map_or(span, |(_, elem_span)| elem_span);
            let elem_candidates = elem_source.map_or_else(
                || candidates.project_member(None, index),
                |(expr, elem_span)| self.callable_candidates_for_expr(expr, elem_span),
            );
            self.record_pattern_discard_cleanups_inner(
                sub_pat,
                elem_ty,
                &elem_candidates,
                elem_source,
                elem_span,
                sink,
            );
        }
    }

    #[expect(
        clippy::too_many_arguments,
        reason = "shared variant pattern discard traversal for cleanup and generator Send"
    )]
    fn record_variant_pattern_discard_cleanups(
        &mut self,
        pattern_span: &Span,
        variant_name: &str,
        path: Option<&hew_parser::ast::Path>,
        payload: Option<&NominalPatternPayload>,
        resolved: &Ty,
        span: &Span,
        sink: &mut PatternDiscardSink<'_>,
    ) {
        match payload {
            Some(NominalPatternPayload::Record { fields, .. }) => {
                self.record_record_pattern_discard_cleanups(
                    pattern_span,
                    fields,
                    None,
                    None,
                    span,
                    sink,
                );
            }
            Some(NominalPatternPayload::Tuple(sub_patterns)) => {
                let payload_tys = match path {
                    Some(path) if path.segments.len() > 1 => {
                        self.lookup_variant_path_types(path, resolved, sub_patterns.len())
                    }
                    _ => self.lookup_variant_types(variant_name, resolved, sub_patterns.len()),
                };
                self.record_tuple_variant_pattern_discard_cleanups(
                    payload_tys.as_deref(),
                    sub_patterns,
                    span,
                    sink,
                );
            }
            None => {
                self.record_discarded_variant_payload_cleanups(variant_name, resolved, span, sink);
            }
        }
    }

    fn record_pattern_discard_cleanups_inner(
        &mut self,
        pattern: &Spanned<Pattern>,
        ty: &Ty,
        candidates: &super::IndirectCallCandidates,
        source: Option<&Spanned<Expr>>,
        span: &Span,
        sink: &mut PatternDiscardSink<'_>,
    ) {
        let resolved = self.normalize_for_use(ty);
        if matches!(resolved, Ty::Var(_) | Ty::Error) {
            return;
        }
        match &pattern.0 {
            Pattern::Or(alternatives) => {
                for alternative in alternatives {
                    self.record_pattern_discard_cleanups_inner(
                        alternative,
                        &resolved,
                        candidates,
                        source,
                        span,
                        sink,
                    );
                }
            }
            Pattern::Wildcard => {
                self.emit_pattern_discard(sink, &resolved, candidates.clone(), span);
            }
            Pattern::Tuple(sub_patterns) => {
                if let Ty::Tuple(elem_tys) = &resolved {
                    self.record_tuple_pattern_discard_cleanups(
                        sub_patterns,
                        elem_tys,
                        candidates,
                        source,
                        span,
                        sink,
                    );
                }
            }
            shape
                if matches!(
                    shape,
                    Pattern::RecordShorthand { .. }
                        | Pattern::NominalPath {
                            payload: Some(NominalPatternPayload::Record { .. }),
                            ..
                        }
                ) || self.destructures_record(shape, &resolved) =>
            {
                let Some(fields) = shape.record_fields() else {
                    return;
                };
                let owner = match &resolved {
                    Ty::Named { head, .. } => head.nominal(),
                    _ => None,
                };
                self.record_record_pattern_discard_cleanups(
                    &pattern.1,
                    &fields,
                    owner,
                    Some(candidates),
                    span,
                    sink,
                );
            }
            Pattern::ContextVariant(context) => self.record_variant_pattern_discard_cleanups(
                &pattern.1,
                context.name.name.as_str(),
                None,
                context.payload.as_ref(),
                &resolved,
                span,
                sink,
            ),
            Pattern::NominalPath { path, payload } => {
                if let Some(leaf) = path.segments.last() {
                    self.record_variant_pattern_discard_cleanups(
                        &pattern.1,
                        leaf.0.name.as_str(),
                        Some(path),
                        payload.as_ref(),
                        &resolved,
                        span,
                        sink,
                    );
                }
            }
            Pattern::Identifier(name)
                if self
                    .resolve_variant_match(name.name.as_str(), &resolved)
                    .is_some() =>
            {
                self.record_discarded_variant_payload_cleanups(
                    name.name.as_str(),
                    &resolved,
                    span,
                    sink,
                );
            }
            _ => {}
        }
    }

    fn record_discarded_variant_payload_cleanups(
        &mut self,
        variant_name: &str,
        scrutinee_ty: &Ty,
        span: &Span,
        sink: &mut PatternDiscardSink<'_>,
    ) {
        let short_name = variant_name.rsplit("::").next().unwrap_or(variant_name);
        if let Some(inner) = scrutinee_ty.as_option() {
            if short_name == "Some" {
                self.emit_pattern_discard(
                    sink,
                    inner,
                    super::IndirectCallCandidates::unknown(),
                    span,
                );
            }
            return;
        }
        if let Some((ok_ty, err_ty)) = scrutinee_ty.as_result() {
            match short_name {
                "Ok" => self.emit_pattern_discard(
                    sink,
                    ok_ty,
                    super::IndirectCallCandidates::unknown(),
                    span,
                ),
                "Err" => self.emit_pattern_discard(
                    sink,
                    err_ty,
                    super::IndirectCallCandidates::unknown(),
                    span,
                ),
                _ => {}
            }
            return;
        }
        if let Some(td) = self.ty_type_def(scrutinee_ty).cloned() {
            if let Some(variant) = td.variants.get(short_name) {
                let type_args = match scrutinee_ty {
                    Ty::Named { args, .. } => args.as_slice(),
                    _ => &[],
                };
                let subst_map: HashMap<ParamHead, Ty> = td
                    .type_params
                    .iter()
                    .zip(type_args.iter())
                    .map(|(p, a)| (*p, a.clone()))
                    .collect();
                let payload_tys: Vec<Ty> = match variant {
                    VariantDef::Unit => Vec::new(),
                    VariantDef::Tuple(tys) => tys.clone(),
                    VariantDef::Struct(fields) => fields.iter().map(|(_, ty)| ty.clone()).collect(),
                };
                for raw_ty in payload_tys {
                    let concrete = if subst_map.is_empty() {
                        raw_ty
                    } else {
                        self.normalize_for_use(&raw_ty.substitute_type_params_parallel(&subst_map))
                    };
                    self.emit_pattern_discard(
                        sink,
                        &concrete,
                        super::IndirectCallCandidates::unknown(),
                        span,
                    );
                }
            }
        }
    }

    /// Record implicit releases for unmatched variants dropped on the failure
    /// branch of an `if let`, `while let`, or `let ... else` over an owned
    /// temporary enum scrutinee.
    pub(super) fn record_refutable_pattern_mismatch_cleanups(
        &mut self,
        pattern: &Spanned<Pattern>,
        ty: &Ty,
        source: &Spanned<Expr>,
        loan: bool,
    ) {
        if loan || self.expr_place(&source.0).is_some() {
            return;
        }
        let resolved = self.normalize_for_use(ty);
        if self.binding_refutable_kind(&pattern.0, &resolved).is_none() {
            return;
        }
        let mut matched_variants = HashSet::default();
        Self::collect_matched_variant_names(&pattern.0, &mut matched_variants);
        if let Some(inner) = resolved.as_option() {
            if !matched_variants.contains("Some") {
                self.record_temporary_cleanup(
                    inner,
                    super::IndirectCallCandidates::unknown(),
                    &source.1,
                );
            }
            return;
        }
        if let Some((ok_ty, err_ty)) = resolved.as_result() {
            if !matched_variants.contains("Ok") {
                self.record_temporary_cleanup(
                    ok_ty,
                    super::IndirectCallCandidates::unknown(),
                    &source.1,
                );
            }
            if !matched_variants.contains("Err") {
                self.record_temporary_cleanup(
                    err_ty,
                    super::IndirectCallCandidates::unknown(),
                    &source.1,
                );
            }
            return;
        }
        if let Some(td) = self.ty_type_def(&resolved).cloned() {
            if td.kind == super::TypeDefKind::Enum {
                let variants: Vec<String> = td.variants.keys().cloned().collect();
                for name in variants {
                    if !matched_variants.contains(name.as_str()) {
                        self.record_discarded_variant_payload_cleanups(
                            &name,
                            &resolved,
                            &source.1,
                            &mut PatternDiscardSink::Cleanup,
                        );
                    }
                }
                return;
            }
        }
        self.record_expression_cleanup_effect(&source.0, &source.1, &resolved);
    }

    fn collect_matched_variant_names(pattern: &Pattern, names: &mut HashSet<String>) {
        match pattern {
            Pattern::Or(alternatives) => {
                for (alternative, _) in alternatives {
                    Self::collect_matched_variant_names(alternative, names);
                }
            }
            Pattern::ContextVariant(context) => {
                names.insert(context.name.name.as_str().to_string());
            }
            Pattern::NominalPath { path, .. } => {
                if let Some(leaf) = path.segments.last() {
                    names.insert(leaf.0.name.as_str().to_string());
                }
            }
            Pattern::Identifier(name) => {
                let short = name
                    .name
                    .as_str()
                    .rsplit("::")
                    .next()
                    .unwrap_or(name.name.as_str());
                names.insert(short.to_string());
            }
            _ => {}
        }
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
        let mut effects: Vec<_> = graph.releases.iter().cloned().collect();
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
}

/// The effect solver borrows the checker immutably for this entire snapshot,
/// so a value's release targets are walked once and kept.
pub(super) struct CleanupSession<'a> {
    checker: &'a Checker,
    facts: crate::TypeFactService,
    walked: std::cell::RefCell<HashMap<(CleanupValue, bool), Vec<CleanupTarget>>>,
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
            walked: std::cell::RefCell::default(),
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
        value.ty = self
            .subst
            .resolve(&value.ty)
            .substitute_type_params_parallel(substitutions);
        let key = (value, unknown);
        if let Some(targets) = self.walked.borrow().get(&key) {
            return targets.clone();
        }
        let model = CheckedCleanup {
            checker: self.checker,
            facts: &self.facts,
        };
        let targets = cleanup_targets(&key.0, &HashMap::default(), &model, unknown);
        self.walked.borrow_mut().insert(key, targets.clone());
        targets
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
    fn facts(&self) -> &crate::TypeFactService;
    fn resource(&self, ty: &Ty) -> bool;
    fn close(&self, ty: &Ty) -> Option<(crate::DefId, Vec<Ty>)>;
    fn definition(&self, id: crate::NominalId) -> Option<&super::TypeDef>;
    /// The type of a member of `definition` at the instance `args` select.
    fn member(&self, ty: &Ty, definition: &super::TypeDef, args: &[Ty]) -> Ty;
    /// Whether the walk reports an associated type that it can't resolve.
    fn reports_projections(&self) -> bool {
        false
    }
    fn instance(&self, ty: &Ty, substitutions: &HashMap<ParamHead, Ty>) -> Ty {
        ty.substitute_type_params_parallel(substitutions)
    }
}

/// The declarations of a checker whose bodies are all checked.
struct CheckedCleanup<'a> {
    checker: &'a Checker,
    facts: &'a crate::TypeFactService,
}

impl CleanupModel for CheckedCleanup<'_> {
    fn facts(&self) -> &crate::TypeFactService {
        self.facts
    }
    fn resource(&self, ty: &Ty) -> bool {
        (match ty {
            Ty::Named { head, .. } => head.nominal(),
            _ => None,
        })
        .is_some_and(|id| self.checker.registry.is_resource(id))
    }
    fn close(&self, ty: &Ty) -> Option<(crate::DefId, Vec<Ty>)> {
        let close = self.checker.resource_close_for_ty(ty)?;
        let receiver = crate::ResolvedTy::from_ty(ty).ok()?;
        let args = self
            .checker
            .impl_method_binders
            .get(&close)?
            .arguments(&self.checker.defs, close, &receiver)
            .ok()?;
        Some((close, args.iter().map(crate::ResolvedTy::to_ty).collect()))
    }
    fn definition(&self, id: crate::NominalId) -> Option<&super::TypeDef> {
        self.checker.type_defs.get(&id)
    }
    fn member(&self, ty: &Ty, definition: &super::TypeDef, args: &[Ty]) -> Ty {
        self.checker
            .instantiate_type_def_member(ty, &definition.type_params, args)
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
    fn facts(&self) -> &crate::TypeFactService {
        self.facts
    }
    fn resource(&self, ty: &Ty) -> bool {
        (match ty {
            Ty::Named { head, .. } => head.nominal(),
            _ => None,
        })
        .and_then(|id| self.type_fact_context.declarations().get(&id))
        .is_some_and(|decl| decl.marker == crate::DeclarationMarker::Resource)
    }
    fn reports_projections(&self) -> bool {
        true
    }
    fn instance(&self, ty: &Ty, substitutions: &HashMap<ParamHead, Ty>) -> Ty {
        self.instantiate_type(ty, substitutions)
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
    fn member(&self, ty: &Ty, definition: &super::TypeDef, args: &[Ty]) -> Ty {
        self.types().member(ty, &definition.type_params, args)
    }
}

/// Whether releasing `ty` runs no code by its class. A type refused with
/// `E_LIMIT_CLASS_RECURSION` counts, because its members have no end.
fn cleanup_is_trivial(ty: &Ty, facts: &crate::TypeFactService) -> bool {
    // An open literal settles to a scalar of its kind, and every width has
    // the same class, so it classifies at its default.
    crate::ResolvedTy::from_ty(&ty.materialize_literal_defaults()).is_ok_and(|ty| {
        matches!(
            facts.classify(&ty),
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
    /// `ty` under `substitutions`, with each associated type that they decide
    /// resolved.
    #[must_use]
    pub fn instantiate_type(&self, ty: &Ty, substitutions: &HashMap<ParamHead, Ty>) -> Ty {
        self.associated_type_schemas
            .instantiate_stored(ty, substitutions)
    }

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
    /// Declaration instances on the current depth-first path.
    depth: usize,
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
    // `close` is selected by a resolved type, and the value of a literal may
    // still have an open one here.
    let ty = model
        .instance(&value.ty, substitutions)
        .materialize_literal_defaults();
    let mut pending = vec![CleanupPlace {
        ty,
        path: Vec::new(),
        own_close: value.own_close,
        inline_ancestors: 0..0,
        depth: 0,
        candidates: value.candidates.clone(),
    }];
    let mut seen = HashSet::default();
    let mut ancestors = Vec::new();
    let mut instances: Vec<Ty> = Vec::new();
    // Whether the walk met a part whose type is not settled.
    let mut open = false;

    while let Some(CleanupPlace {
        ty,
        path,
        own_close,
        inline_ancestors,
        depth,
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
        let unreduced = whole && !own_close && remaining_absent.is_empty();
        if unreduced && model.facts().releases_silently(&ty) {
            continue;
        }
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
        if cleanup_is_trivial(&ty, model.facts()) {
            continue;
        }
        // A type with parts inference has not settled has no class yet, so
        // the walk needs the limit that refuses an endless one itself.
        instances.truncate(depth);
        if super::admissibility::StructuralTypeWalk::outgrows(instances.iter(), &ty) {
            open = true;
            break;
        }
        if matches!(&ty, Ty::Named { head, .. } if head.nominal().is_some()) {
            instances.push(ty.clone());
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
                depth: instances.len(),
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
            Ty::Var(_) if whole => {
                open = true;
                if unknown {
                    effects.push(CleanupTarget::Unknown(ty.clone()));
                }
            }
            Ty::AssocType { .. } if whole && model.reports_projections() => {
                open = true;
                if unknown {
                    effects.push(CleanupTarget::Unknown(ty.clone()));
                }
            }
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
                if head.is_param() && whole {
                    open = true;
                    if unknown {
                        effects.push(CleanupTarget::Unknown(ty.clone()));
                    }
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
                                child(label.clone(), model.member(ty, definition, args), projected);
                            }
                            for variant in definition.variants.values() {
                                match variant {
                                    VariantDef::Unit => {}
                                    VariantDef::Tuple(fields) => {
                                        for (index, ty) in fields.iter().enumerate() {
                                            child(
                                                index.to_string(),
                                                model.member(ty, definition, args),
                                                super::IndirectCallCandidates::unknown(),
                                            );
                                        }
                                    }
                                    VariantDef::Struct(fields) => {
                                        for (label, ty) in fields {
                                            child(
                                                label.clone(),
                                                model.member(ty, definition, args),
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
    // Nothing the walk reached runs code, so neither does any whole part.
    if effects.is_empty() && !open && !value.static_callable {
        model
            .facts()
            .record_silent_releases(seen.into_iter().filter_map(
                |(ty, own_close, whole, absent, ..)| {
                    (whole && !own_close && absent.is_empty()).then_some(ty)
                },
            ));
    }
    effects
}
