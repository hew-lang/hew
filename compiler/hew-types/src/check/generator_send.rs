//! Generator capture conditions and their exact value provenance.

use super::{effects, Checker, ClosureCaptureFact, HashMap, HashSet, IndirectCallCandidates, Ty};

pub(super) struct GeneratorCaptureScope {
    depth: Option<usize>,
    captures: Vec<Ty>,
    facts: Vec<ClosureCaptureFact>,
    takes: Vec<super::types::CaptureTake>,
    sources: HashMap<crate::env::TypeBindingId, IndirectCallCandidates>,
    observation: Vec<(
        crate::env::TypeBindingId,
        crate::env::MutationState,
        crate::ClosureCaptureConsumption,
    )>,
    frame: Option<GeneratorFrameScan>,
}

/// What a generator body can hold while it is suspended, in two parts.
///
/// The resident part is what one path certainly carries to a `yield`: the
/// locals not yet moved there, the cursors of the loops around it, and the
/// operands waiting on a larger expression. It decides the generator's
/// value class.
///
/// `Send` needs every value any path can carry, so it also counts whatever
/// is lexically alive at a `yield`: each binding in scope, moved or not,
/// and each temporary of a statement that has not finished. Lowering
/// releases a binding by the end of its scope and a temporary by the end
/// of its statement, so this is a superset of the frame it builds.
#[derive(Debug, Clone, Default)]
pub(crate) struct GeneratorFrameScan {
    /// The scope depth of the body's own bindings.
    floor: usize,
    /// Whether the scope below `floor` holds the generator's parameters.
    parameters: bool,
    /// Where each open expression's operands start, and whether they wait
    /// on their siblings and whether it is a task scope.
    operands: Vec<(usize, bool, bool)>,
    /// Values evaluated in the statements still running.
    seen: Vec<SeenValue>,
    /// Open task scopes, which own what their statements start.
    scopes: usize,
    /// The iterables of the `for` loops enclosing the current point.
    cursors: Vec<(Ty, IndirectCallCandidates)>,
    frame: Vec<(Ty, IndirectCallCandidates)>,
    alive: Vec<HeldValue>,
}

#[derive(Debug, Clone)]
struct SeenValue {
    ty: Ty,
    site: super::SpanKey,
    /// An operand still waiting on its siblings.
    waiting: bool,
    /// The depth of the open expression that takes this value over. Until
    /// that expression finishes, the value waits for it.
    taken_by: Option<usize>,
}

/// A value alive at a `yield`, for the diagnostic that names it.
#[derive(Debug, Clone)]
pub(crate) struct HeldValue {
    pub(crate) ty: Ty,
    candidates: IndirectCallCandidates,
    /// The binding's name. A temporary has none.
    pub(crate) name: Option<String>,
    /// The binding's value was moved away before the `yield`.
    moved: bool,
    pub(crate) suspension: super::SpanKey,
}

impl Checker {
    /// Record a value type the generator body being checked evaluates.
    pub(super) fn note_generator_value(&mut self, ty: &Ty, site: &super::SpanKey) {
        if let Some(scan) = &mut self.generator_frame {
            if !ty.is_primitive() && !matches!(ty, Ty::String | Ty::Error | Ty::Never) {
                scan.seen.push(SeenValue {
                    ty: ty.clone(),
                    site: site.clone(),
                    waiting: matches!(scan.operands.last(), Some((_, true, _))),
                    taken_by: None,
                });
            }
        }
    }

    /// The number of values evaluated so far, taken before a `yield`'s
    /// operand so that the yielded value itself is not counted as resident.
    pub(super) fn generator_values_seen(&self) -> usize {
        self.generator_frame
            .as_ref()
            .map_or(0, |scan| scan.seen.len())
    }

    /// Enter an expression whose evaluated operands wait while a later
    /// operand runs. Blocks and branches hold nothing of their own.
    pub(super) fn enter_generator_operand(&mut self, expr: &hew_parser::ast::Expr) -> bool {
        use hew_parser::ast::Expr;
        let Some(scan) = &mut self.generator_frame else {
            return false;
        };
        let holds_operands = !matches!(
            expr,
            Expr::Block(_)
                | Expr::UnsafeBlock(_)
                | Expr::If { .. }
                | Expr::IfLet { .. }
                | Expr::Match { .. }
                | Expr::Yield(_)
                | Expr::With { .. }
                | Expr::Scope { .. }
                | Expr::ScopeDeadline { .. }
        );
        let scope = matches!(expr, Expr::Scope { .. } | Expr::ScopeDeadline { .. });
        scan.scopes += usize::from(scope);
        scan.operands.push((scan.seen.len(), holds_operands, scope));
        true
    }

    pub(super) fn exit_generator_operand(&mut self, entered: bool) {
        if let (true, Some(scan)) = (entered, &mut self.generator_frame) {
            let depth = scan.operands.len();
            let (start, _, scope) = scan.operands.pop().expect("entered generator operand");
            scan.scopes -= usize::from(scope);
            // What this expression took over is now part of its own value,
            // or was released inside the callee.
            let mut index = 0;
            scan.seen.retain(|value| {
                index += 1;
                index <= start || value.taken_by != Some(depth)
            });
            // The operands no longer wait, but stay alive in their statement.
            for value in &mut scan.seen[start..] {
                value.waiting = false;
            }
        }
    }

    /// Record that the open expression takes over the value evaluated at
    /// `site`: a consuming call, a constructor or another new owner. The
    /// value stops being a temporary of its own when that expression ends.
    pub(super) fn note_generator_value_taken(&mut self, site: &super::SpanKey) {
        if let Some(scan) = &mut self.generator_frame {
            let depth = scan.operands.len();
            for value in &mut scan.seen {
                if &value.site == site && value.taken_by.is_none() {
                    value.taken_by = Some(depth);
                }
            }
        }
    }

    /// A pattern takes the scrutinee evaluated at `site` apart: the parts it
    /// binds are bindings of the arm, and the parts it leaves unbound are
    /// held as cursors while the arm runs.
    pub(super) fn note_generator_scrutinee_matched(&mut self, site: &super::SpanKey) {
        if let Some(scan) = &mut self.generator_frame {
            scan.seen.retain(|value| &value.site != site);
        }
    }

    /// Enter a statement, whose temporaries are released when it ends.
    pub(super) fn enter_generator_statement(&self) -> Option<usize> {
        self.generator_frame.as_ref().map(|scan| scan.seen.len())
    }

    /// Leave a statement. A `defer` keeps what it evaluated until its block
    /// ends, and a task scope keeps what its statements started.
    pub(super) fn exit_generator_statement(&mut self, entered: Option<usize>, keeps: bool) {
        if let (Some(start), Some(scan)) = (entered, &mut self.generator_frame) {
            if !keeps && scan.scopes == 0 {
                scan.seen.truncate(start);
            }
        }
    }

    /// Record what the frame holds at a `yield`, after its operand moved.
    /// `operand` is the site of the yielded value. A binding the operand
    /// names still counts: the move out of it is decided after checking.
    pub(super) fn note_generator_suspension(
        &mut self,
        seen: usize,
        operand: Option<&super::SpanKey>,
        suspension: &super::SpanKey,
    ) {
        let Some((floor, parameters)) = self
            .generator_frame
            .as_ref()
            .map(|scan| (scan.floor, scan.parameters))
        else {
            return;
        };
        let mut live = Vec::new();
        let mut alive = Vec::new();
        let outer = floor - usize::from(parameters);
        for (depth, name, binding) in self.env.bindings_from(outer) {
            if !binding.is_moved && depth >= floor {
                live.push((binding.ty.clone(), binding.value_candidates.clone()));
            }
            alive.push(HeldValue {
                ty: binding.ty.clone(),
                candidates: binding.value_candidates.clone(),
                name: Some(name.to_string()),
                moved: binding.is_moved,
                suspension: suspension.clone(),
            });
        }
        let Some(scan) = &mut self.generator_frame else {
            return;
        };
        scan.frame.extend(live);
        scan.frame.extend(scan.cursors.iter().cloned());
        let candidates = |key: &super::SpanKey| {
            self.expression_value_candidates
                .get(key)
                .cloned()
                .unwrap_or_else(IndirectCallCandidates::unknown)
        };
        scan.frame.extend(
            scan.seen
                .iter()
                .take(seen)
                .filter(|value| value.waiting)
                .map(|value| (value.ty.clone(), candidates(&value.site))),
        );
        scan.alive.extend(alive);
        scan.alive
            .extend(scan.cursors.iter().map(|(ty, candidates)| HeldValue {
                ty: ty.clone(),
                candidates: candidates.clone(),
                name: None,
                moved: false,
                suspension: suspension.clone(),
            }));
        // The yielded value leaves the frame; what built it stays.
        scan.alive.extend(
            scan.seen
                .iter()
                .filter(|value| Some(&value.site) != operand)
                .map(|value| HeldValue {
                    ty: value.ty.clone(),
                    candidates: candidates(&value.site),
                    name: None,
                    moved: false,
                    suspension: suspension.clone(),
                }),
        );
    }

    /// Enter or leave a `for` loop whose cursor the frame holds meanwhile.
    pub(super) fn enter_generator_cursor(&mut self, iterable: &super::Span) -> bool {
        let key = super::SpanKey::in_module(iterable, self.current_module_idx);
        let Some(ty) = self.expr_types.get(&key).cloned() else {
            return false;
        };
        let Some(scan) = &mut self.generator_frame else {
            return false;
        };
        scan.cursors.push((
            ty,
            self.expression_value_candidates
                .get(&key)
                .cloned()
                .unwrap_or_else(IndirectCallCandidates::unknown),
        ));
        true
    }

    pub(super) fn exit_generator_cursor(&mut self) {
        if let Some(scan) = &mut self.generator_frame {
            scan.cursors.pop();
        }
    }

    pub(super) fn exit_generator_cursor_if(&mut self, entered: bool) {
        if entered {
            self.exit_generator_cursor();
        }
    }

    pub(super) fn push_generator_cursors(&mut self, cursors: Vec<(Ty, IndirectCallCandidates)>) {
        if let Some(scan) = &mut self.generator_frame {
            scan.cursors.extend(cursors);
        }
    }

    pub(super) fn generator_cursor_depth(&self) -> usize {
        self.generator_frame
            .as_ref()
            .map_or(0, |scan| scan.cursors.len())
    }

    pub(super) fn truncate_generator_cursors(&mut self, depth: usize) {
        if let Some(scan) = &mut self.generator_frame {
            scan.cursors.truncate(depth);
        }
    }

    pub(super) fn split_generator_cursors(
        &mut self,
        depth: usize,
    ) -> Vec<(Ty, IndirectCallCandidates)> {
        self.generator_frame
            .as_mut()
            .map_or_else(Vec::new, |scan| scan.cursors.split_off(depth))
    }

    pub(super) fn restore_generator_cursors(&mut self, saved: Vec<(Ty, IndirectCallCandidates)>) {
        if let Some(scan) = &mut self.generator_frame {
            scan.cursors.extend(saved);
        }
    }

    /// `parameters` says the innermost scope holds the generator's own
    /// parameters, as it does for a `gen fn`.
    pub(super) fn begin_generator_captures(&mut self, parameters: bool) -> GeneratorCaptureScope {
        let sources = self
            .env
            .visible_bindings()
            .map(|binding| {
                (
                    binding.id,
                    self.env
                        .value_candidates(binding.id)
                        .cloned()
                        .unwrap_or_else(IndirectCallCandidates::unknown),
                )
            })
            .collect();
        let observation = self.env.begin_capture_observation();
        GeneratorCaptureScope {
            depth: self.lambda_capture_depth.replace(self.env.depth()),
            captures: std::mem::take(&mut self.lambda_captures),
            facts: std::mem::take(&mut self.lambda_capture_facts),
            takes: std::mem::take(&mut self.capture_takes),
            sources,
            observation,
            frame: self.generator_frame.replace(GeneratorFrameScan {
                floor: self.env.depth(),
                parameters,
                ..GeneratorFrameScan::default()
            }),
        }
    }

    /// The generic parameters a generator body's recorded frame mentions.
    pub(super) fn generator_frame_parameters(
        &self,
        body: &effects::EffectBody,
    ) -> Vec<crate::ParamHead> {
        fn collect(ty: &Ty, out: &mut Vec<crate::ParamHead>) {
            if let Ty::Named {
                head: crate::TypeHead::Param(parameter),
                ..
            } = ty
            {
                if !out.contains(parameter) {
                    out.push(*parameter);
                }
            }
            ty.for_each_child(&mut |child| collect(child, out));
        }
        let mut parameters = Vec::new();
        for ty in self
            .registry
            .generator_frame_types
            .get(body)
            .into_iter()
            .flatten()
        {
            collect(ty, &mut parameters);
        }
        parameters
    }

    fn record_generator_frame(
        &mut self,
        body: &effects::EffectBody,
        frame_scan: Option<GeneratorFrameScan>,
        captures: &[ClosureCaptureFact],
        sources: &HashMap<crate::env::TypeBindingId, IndirectCallCandidates>,
    ) {
        fn push(
            frame: &mut Vec<Ty>,
            sources: &mut Vec<(usize, IndirectCallCandidates)>,
            ty: Ty,
            candidates: IndirectCallCandidates,
        ) {
            if ty.contains_generator() && !matches!(ty, Ty::Generator { .. }) {
                sources.push((frame.len(), candidates));
            } else if frame.contains(&ty) {
                return;
            }
            frame.push(ty);
        }
        // An unstarted generator already holds its parameters and captures. An
        // associated type is held under its binder, which carries its bounds.
        let scan = frame_scan.unwrap_or_default();
        let resident: Vec<_> = scan
            .frame
            .into_iter()
            .chain(captures.iter().map(|capture| {
                (
                    capture.ty.clone(),
                    sources
                        .get(&capture.binding_id)
                        .cloned()
                        .unwrap_or_else(IndirectCallCandidates::unknown),
                )
            }))
            .map(|(ty, candidates)| (self.intern_associated_schema_type(&ty), candidates))
            .collect();
        let alive: Vec<_> = scan
            .alive
            .into_iter()
            .map(|mut value| {
                value.ty = self.intern_associated_schema_type(&value.ty);
                value
            })
            .collect();
        let frame = self
            .registry
            .generator_frame_types
            .entry(body.clone())
            .or_default();
        let sources = self
            .generator_frame_sources
            .entry(body.clone())
            .or_default();
        for (ty, candidates) in resident {
            push(frame, sources, ty, candidates);
        }
        let residents = frame.len();
        // The members only alive at a `yield` follow: they count for `Send`
        // alone.
        for value in &alive {
            push(frame, sources, value.ty.clone(), value.candidates.clone());
        }
        self.registry
            .generator_frame_residents
            .insert(body.clone(), residents);
        self.generator_alive_values.insert(body.clone(), alive);
    }

    pub(super) fn finish_generator_captures(
        &mut self,
        body: effects::EffectBody,
        previous: GeneratorCaptureScope,
        span: &super::Span,
    ) {
        let frame_scan = std::mem::replace(&mut self.generator_frame, previous.frame);
        let raw = std::mem::take(&mut self.lambda_capture_facts);
        self.record_generator_frame(&body, frame_scan, &raw, &previous.sources);
        self.lambda_captures = previous.captures;
        self.lambda_capture_facts = previous.facts;
        // A generator runs once, so no take in it needs a copy.
        self.capture_takes = previous.takes;
        self.lambda_capture_depth = previous.depth;
        let observed = self.env.finish_capture_observation(previous.observation);
        let mut seen = HashSet::default();
        let mut captures = Vec::new();
        for mut capture in raw {
            if !seen.insert(capture.binding_id) {
                continue;
            }
            capture.ty = self.intern_associated_schema_type(&capture.ty);
            capture.value_candidates = previous
                .sources
                .get(&capture.binding_id)
                .cloned()
                .unwrap_or_else(IndirectCallCandidates::unknown);
            let (body_mutation, _) = observed.get(&capture.binding_id).copied().unwrap_or((
                crate::env::MutationState::Unwritten,
                crate::ClosureCaptureConsumption::Retained,
            ));
            capture.acquisition = self.capture_acquisition(
                super::callables::CaptureConstruct::Generator,
                &capture.ty,
                capture.implicit_actor_method.is_some(),
            );
            capture.access = if body_mutation == crate::env::MutationState::Unwritten {
                crate::ClosureCaptureAccess::Read
            } else {
                crate::ClosureCaptureAccess::Var
            };
            capture.value_candidates.may_be_unknown |=
                capture.access == crate::ClosureCaptureAccess::Var;
            // A generator executes once and exclusively owns its capture frame,
            // so lowering extracts every field into the generator's entry scope.
            capture.consumption = crate::ClosureCaptureConsumption::Consumed;
            capture.is_send = self.type_is_send(&capture.ty);
            capture.is_sync = self.registry.is_sync(&capture.ty);
            // Only `gen { ... }` blocks capture bindings from an enclosing scope;
            // a `gen fn` owns its parameters inside the generator body itself, so
            // marking them moved here would suppress parameter cleanup effects.
            if matches!(body, effects::EffectBody::GeneratorBlock(_))
                && capture.acquisition == crate::ClosureCaptureAcquisition::Move
                && self.tracks_place_transfer(hew_parser::ast::Ident::new(&capture.name), &[])
            {
                self.env.note_use_by_id(
                    capture.binding_id,
                    &[],
                    span,
                    crate::env::PlaceUse::Consume,
                );
                if self
                    .env
                    .binding_by_id(capture.binding_id)
                    .is_some_and(|binding| binding.is_moved)
                {
                    // The body moved the value itself. The generator still
                    // took it from the body around it, which a closure or a
                    // task must know to run only once.
                    self.env.mark_capture_consumed(capture.binding_id);
                } else {
                    self.env.mark_moved_by_id(capture.binding_id, span.clone());
                }
            }
            if previous.depth.is_some_and(|boundary| {
                self.env
                    .lookup_with_depth(hew_parser::ast::Ident::new(&capture.name))
                    .is_some_and(|(depth, binding)| {
                        depth < boundary && binding.id == capture.binding_id
                    })
            }) {
                self.lambda_captures.push(capture.ty.clone());
                self.lambda_capture_facts.push(capture.clone());
            }
            captures.push(capture);
        }
        self.generator_capture_facts.insert(body, captures);
    }
}

impl Checker {
    /// Preserve every possible producer, including the instantiated type
    /// arguments at a factory call, through value-preserving annotations.
    /// An incomplete set cannot confer a transfer right.
    pub(super) fn generator_value_type(
        &self,
        ty: &Ty,
        candidates: &IndirectCallCandidates,
        actuals: usize,
        environments: &mut super::task_lifetimes::OriginEnvironments,
        graph: &effects::EffectGraph,
    ) -> Option<Ty> {
        use super::CallableCandidate;
        let (yields, returns) = ty.as_generator()?;
        let (origins, complete) =
            self.resolve_callable_values(candidates, actuals, environments, Some(graph));
        if !complete || origins.is_empty() {
            return None;
        }
        let mut producers = Vec::new();
        for origin in origins {
            let source = match origin.candidate {
                CallableCandidate::GeneratorCall(site)
                | CallableCandidate::GeneratorBlock(site) => {
                    self.normalize_for_use(self.expr_types.get(&site)?)
                }
                CallableCandidate::Generator(id) => self.fn_sigs.get(&id)?.return_type.clone(),
                _ => return None,
            };
            let Ty::Generator {
                producers: known, ..
            } = source
            else {
                return None;
            };
            if known.is_empty() {
                return None;
            }
            let types = environments.types(origin.actuals);
            for producer in known {
                let producer = producer.map(|arg| arg.substitute_type_params_parallel(types));
                if !producers.contains(&producer) {
                    producers.push(producer);
                }
            }
        }
        producers.sort_by(|a, b| a.body.cmp(&b.body));
        Some(Ty::Generator {
            yields: Box::new(yields.clone()),
            returns: Box::new(returns.clone()),
            producers,
        })
    }

    pub(super) fn settle_generator_types(
        &mut self,
        types: &mut HashMap<super::SpanKey, Ty>,
    ) -> HashSet<super::SpanKey> {
        let mut environments = self.generator_environments();
        let mut views = HashSet::default();
        for (body, sources) in std::mem::take(&mut self.generator_frame_sources) {
            for (index, candidates) in sources {
                let ty = &self.registry.generator_frame_types[&body][index];
                if let Some(settled) = self.project_generator_type(
                    ty,
                    &candidates,
                    &[],
                    0,
                    &mut environments,
                    &self.effect_graph,
                ) {
                    self.registry
                        .generator_frame_types
                        .get_mut(&body)
                        .expect("checked frame")[index] = settled;
                }
            }
        }
        for (site, ty) in types {
            if ty.as_generator().is_none() || matches!(ty, Ty::Generator { .. }) {
                continue;
            }
            if let Some(candidates) = self.expression_value_candidates.get(site) {
                if let Some(settled) = self.generator_value_type(
                    ty,
                    candidates,
                    0,
                    &mut environments,
                    &self.effect_graph,
                ) {
                    views.insert(site.clone());
                    *ty = self.finalize_type_for_handoff(&settled);
                }
            }
        }
        views
    }
}

impl Checker {
    /// The stream intrinsic constrains the actual frame like a generic
    /// `G: Send`. Its library signature specifies only yield and return
    /// types. A function value must preserve the same input requirement.
    pub(super) fn record_generator_stream_input(&mut self, expr: &super::Expr, span: &super::Span) {
        use super::{CallTarget, Expr, SpanKey};
        use effects::SendOperand;
        if !matches!(
            self.selected_callable_target(span),
            Some(CallTarget::Runtime(
                crate::RuntimeCallFamily::StreamFromGenerator
            ))
        ) {
            return;
        }
        let (site, operand) = match expr {
            Expr::Call { args, .. } | Expr::MethodCall { args, .. } => {
                let [argument] = args.as_slice() else { return };
                (&argument.expr().1, SendOperand::Transfer)
            }
            _ => (span, SendOperand::Type),
        };
        let key = SpanKey::in_module(site, self.current_module_idx);
        let Some(ty) = self.expr_types.get(&key) else {
            return;
        };
        let input = if operand == SendOperand::Type {
            let Some((_, [parameter], _)) = ty.callable_signature() else {
                return;
            };
            parameter.ty.clone()
        } else {
            ty.clone()
        };
        self.record_send_obligation(&input, site, &[operand]);
    }

    /// Resolve the exact value constrained by a Send bound while the call's
    /// argument environment and the selected declaration are still available.
    pub(super) fn settle_generator_obligations(
        &self,
        output: &mut effects::SuspensionEffects,
        graph: &effects::EffectGraph,
    ) {
        use effects::SendOperand;
        let mut environments = self.generator_environments();
        for (site, requirements) in &mut output.send_obligations {
            for requirement in requirements {
                if !requirement.ty.contains_generator() {
                    continue;
                }
                let (candidates, projection) = match &requirement.operand {
                    SendOperand::Transfer => (self.expression_value_candidates.get(site), &[][..]),
                    SendOperand::ParameterFromEnd { index, projection } => (
                        self.pending_callable_arguments
                            .get(site)
                            .and_then(|call| call.arguments.iter().rev().nth(*index)),
                        projection.as_slice(),
                    ),
                    SendOperand::Type => continue,
                };
                let Some(candidates) = candidates else {
                    continue;
                };
                if let Some(settled) = self.project_generator_type(
                    &requirement.ty,
                    candidates,
                    projection,
                    0,
                    &mut environments,
                    graph,
                ) {
                    requirement.ty = settled;
                }
            }
        }
    }

    fn project_generator_type(
        &self,
        ty: &Ty,
        candidates: &IndirectCallCandidates,
        projection: &[effects::SendProjection],
        actuals: usize,
        environments: &mut super::task_lifetimes::OriginEnvironments,
        graph: &effects::EffectGraph,
    ) -> Option<Ty> {
        use super::CallableCandidate;
        use effects::SendProjection;
        match projection {
            [SendProjection::TupleField(index), rest @ ..] => self.project_generator_type(
                ty,
                &candidates.project_member(None, *index),
                rest,
                actuals,
                environments,
                graph,
            ),
            [SendProjection::CallableReturn, rest @ ..] => {
                let (origins, complete) =
                    self.resolve_callable_values(candidates, actuals, environments, Some(graph));
                if !complete || origins.is_empty() {
                    return None;
                }
                let (yields, returns) = ty.as_generator()?;
                let mut producers = Vec::new();
                for origin in origins {
                    let owner = match origin.candidate {
                        CallableCandidate::Declaration(id) => effects::EffectBody::Declaration(id),
                        CallableCandidate::Closure(site) => effects::EffectBody::Closure(site),
                        _ => return None,
                    };
                    let result = self.callable_return_candidates.get(&owner)?;
                    let Ty::Generator {
                        producers: alternatives,
                        ..
                    } = self.project_generator_type(
                        ty,
                        result,
                        rest,
                        origin.actuals,
                        environments,
                        graph,
                    )?
                    else {
                        return None;
                    };
                    for producer in alternatives {
                        if !producers.contains(&producer) {
                            producers.push(producer);
                        }
                    }
                }
                producers.sort_by(|a, b| a.body.cmp(&b.body));
                Some(Ty::Generator {
                    yields: Box::new(yields.clone()),
                    returns: Box::new(returns.clone()),
                    producers,
                })
            }
            [] => {
                if let Ty::Named {
                    head:
                        crate::TypeHead::Builtin(
                            kind @ (crate::BuiltinType::Vec | crate::BuiltinType::Option),
                        ),
                    args,
                } = ty
                {
                    let [element] = args.as_slice() else {
                        return None;
                    };
                    let settled = self.project_generator_type(
                        element,
                        candidates,
                        &[],
                        actuals,
                        environments,
                        graph,
                    )?;
                    return Some(Ty::builtin_named(*kind, vec![settled]));
                }
                if let Ty::Tuple(fields) = ty {
                    return Some(Ty::Tuple(
                        fields
                            .iter()
                            .enumerate()
                            .map(|(index, field)| {
                                self.project_generator_type(
                                    field,
                                    &candidates.project_member(None, index),
                                    &[],
                                    actuals,
                                    environments,
                                    graph,
                                )
                                .unwrap_or_else(|| field.clone())
                            })
                            .collect(),
                    ));
                }
                self.generator_value_type(ty, candidates, actuals, environments, graph)
            }
        }
    }
}

impl Checker {
    pub(super) fn explain_written_generator(
        &self,
        ty: &Ty,
        message: &mut String,
        suggestions: &mut Vec<String>,
    ) {
        if self.registry.send_requires_written_generator(ty) {
            message.push_str(". A written `Generator` type is local-only");
            suggestions.clear();
            suggestions.push("keep the generator type inferred or make the parameter generic, as in `fn hand_off<G: Send>(consume g: G)`".into());
        }
    }

    pub(super) fn report_non_send(&mut self, ty: &Ty, span: &super::Span, mut message: String) {
        let mut suggestions = Vec::new();
        self.explain_written_generator(ty, &mut message, &mut suggestions);
        self.report_error_with_suggestions(
            crate::error::TypeErrorKind::InvalidSend,
            span,
            message,
            suggestions,
        );
    }

    /// Resolve a symbolic frame only in the generic instances that construct
    /// it. A written generator parameter has no such substitution.
    pub(super) fn check_generator_obligations(
        &mut self,
        output: &mut effects::SuspensionEffects,
        graph: &effects::EffectGraph,
    ) {
        let mut errors = Vec::new();
        let owners = output
            .send_obligations
            .iter()
            .filter(|(_, requirements)| {
                requirements
                    .iter()
                    .any(|req| req.ty.contains_generator() && req.ty.has_type_parameters())
            })
            .filter_map(|(site, _)| output.call_owners.get(site).cloned());
        let constructed = self.construction_contexts(graph, owners);
        for (site, requirements) in &output.send_obligations {
            let mut checked = HashSet::default();
            let mut accepted = true;
            for requirement in requirements {
                let ty = &requirement.ty;
                if !ty.contains_generator() {
                    continue;
                }
                let (mut contexts, unproven) = if ty.has_type_parameters() {
                    match output.call_owners.get(site) {
                        Some(owner) => {
                            let (contexts, unproven) = constructed.of(owner);
                            (contexts.to_vec(), unproven.cloned())
                        }
                        None => (Vec::new(), Some((effects::Unproven::Unowned, None))),
                    }
                } else {
                    (vec![(HashMap::default(), None)], None)
                };
                // An instance this cannot list is not proven Send.
                if let Some((unproven, entered)) = unproven {
                    accepted = false;
                    errors.push(self.unlisted_instance_error(site, unproven, entered));
                    // The instances listed are only the ones within the bound.
                    if unproven.cuts_instances() {
                        continue;
                    }
                }
                contexts.sort_by(|a, b| a.1.cmp(&b.1));
                for (types, boundary) in contexts {
                    let instance = ty.substitute_type_params_parallel(&types);
                    if !checked.insert(instance.clone()) || self.type_is_send(&instance) {
                        continue;
                    }
                    accepted = false;
                    let mut error = self.generator_send_error(site, &instance, boundary);
                    if instance.has_type_parameters() {
                        // Only a generic closure's parameters are left: no
                        // listed instance replaces them.
                        error = error
                            .with_note_source(
                                site.start..site.end,
                                "this is inside a generic closure, whose instances are not listed, so it is checked for every type",
                                self.expr_type_source_modules.get(site).cloned().flatten(),
                            )
                            .with_suggestion(
                                "write the generic closure as a generic function, or give its parameter a concrete type"
                                    .to_string(),
                            );
                    }
                    errors.push(error);
                }
            }
            if requirements.iter().any(|req| {
                req.ty.contains_generator() && req.operand == effects::SendOperand::Transfer
            }) {
                if let Some(fact) = output.fork_transfers.get_mut(site) {
                    fact.is_send = accepted;
                }
            }
        }
        for error in &mut errors {
            error.attribute_root_notes();
        }
        errors.sort_by_key(|error| error.span.start);
        self.errors.extend(errors);
        self.explain_refused_generator_captures();
    }

    /// The error for a generator whose constructing instances are not all
    /// known.
    fn unlisted_instance_error(
        &self,
        site: &super::SpanKey,
        unproven: effects::Unproven,
        entered: Option<(super::SpanKey, Option<String>)>,
    ) -> crate::error::TypeError {
        use crate::error::{TypeError, TypeErrorKind};
        let mut error = TypeError::new(
            TypeErrorKind::InvalidSend,
            site.start..site.end,
            format!(
                "cannot prove generator Send: its frame depends on {}",
                unproven.reason()
            ),
        );
        error.source_module = self.expr_type_source_modules.get(site).cloned().flatten();
        if let Some((call, module)) = entered {
            error = error.with_note_source(
                call.start..call.end,
                "this call builds an instance that is not checked",
                module,
            );
        }
        error
    }

    /// The error for one instance of a generator that is not `Send`, naming
    /// the value its frame holds and the `yield` it is alive at.
    fn generator_send_error(
        &self,
        site: &super::SpanKey,
        instance: &Ty,
        boundary: Option<(super::SpanKey, Option<String>)>,
    ) -> crate::error::TypeError {
        use crate::error::{TypeError, TypeErrorKind};
        let (message, origin, held) = self.generator_send_failure(instance);
        let mut error = TypeError::new(TypeErrorKind::InvalidSend, site.start..site.end, message);
        self.explain_written_generator(instance, &mut error.message, &mut error.suggestions);
        error.source_module = self.expr_type_source_modules.get(site).cloned().flatten();
        error = self.explain_held_value(error, held.as_ref());
        if let Some((call, module)) = boundary {
            error = error.with_note_source(
                call.start..call.end,
                "this builds the instance of the generator whose frame is not Send",
                module,
            );
        }
        self.note_generator_origin(error, origin.as_ref())
    }

    /// Point at the `yield` a value that is not `Send` is alive at, and say
    /// how to end its scope first.
    fn explain_held_value(
        &self,
        mut error: crate::error::TypeError,
        held: Option<&HeldValue>,
    ) -> crate::error::TypeError {
        let Some(held) = held else {
            return error;
        };
        let at = &held.suspension;
        let module = self.expr_type_source_modules.get(at).cloned().flatten();
        if let Some(name) = &held.name {
            let note = if held.moved {
                format!("`{name}` was moved earlier and is still in scope at this `yield`")
            } else {
                format!("`{name}` is in scope at this `yield`")
            };
            error = error.with_note_source(at.start..at.end, note, module);
            error.suggestions.push(format!(
                "declare and use `{name}` in an inner block, as in `{{ let {name} = ...; ... }}`, or in a helper function, so that it is out of scope before the `yield`"
            ));
        } else {
            error = error.with_note_source(
                at.start..at.end,
                "the statement that made the value has not finished at this `yield`",
                module,
            );
            error
                .suggestions
                .push("finish that statement in a block that ends before the `yield`".to_string());
        }
        error
    }

    fn note_generator_origin(
        &self,
        error: crate::error::TypeError,
        origin: Option<&effects::EffectBody>,
    ) -> crate::error::TypeError {
        match origin {
            Some(effects::EffectBody::GeneratorBlock(origin)) => error.with_note_source(
                origin.start..origin.end,
                "this generator is constructed here",
                self.expr_type_source_modules.get(origin).cloned().flatten(),
            ),
            _ => error,
        }
    }

    /// A generator inside `ty` that is not `Send`, and the closure capture
    /// that holds it when `ty` is a closure.
    fn unsendable_generator(&self, ty: &Ty) -> Option<(Ty, Option<String>)> {
        if ty.as_generator().is_some() {
            return (!self.type_is_send(ty)).then(|| (ty.clone(), None));
        }
        if let Ty::Tuple(fields) = ty {
            return fields
                .iter()
                .find_map(|field| self.unsendable_generator(&self.subst.resolve(field)));
        }
        let Ty::Closure {
            identity: effects::EffectBody::Closure(key),
            captures,
            ..
        } = ty.callable_body()
        else {
            return None;
        };
        // The closure type holds its captures as this instance has them, in
        // the order of the facts that name them.
        let facts = self.closure_capture_facts.get(key)?;
        facts.iter().enumerate().find_map(|(index, capture)| {
            let ty = self
                .subst
                .resolve(captures.get(index).unwrap_or(&capture.ty));
            self.unsendable_generator(&ty)
                .map(|(generator, inner)| (generator, inner.or_else(|| Some(capture.name.clone()))))
        })
    }

    /// Give the errors that refused a closure for a generator it captures
    /// the note and help of that generator's frame. The frames are complete
    /// only once every body is checked.
    fn explain_refused_generator_captures(&mut self) {
        for (span, ty) in std::mem::take(&mut self.refused_generator_captures) {
            let ty = self.subst.resolve(&ty);
            let (_, origin, held) = self.generator_send_failure(&ty);
            let Some(index) = self.errors.iter().position(|error| {
                error.kind == crate::error::TypeErrorKind::InvalidSend
                    && error.span == span
                    && error.notes.is_empty()
                    && error.message.starts_with("cannot supply")
            }) else {
                continue;
            };
            let error = self.errors.remove(index);
            let error = self.explain_held_value(error, held.as_ref());
            let mut error = self.note_generator_origin(error, origin.as_ref());
            error.attribute_root_notes();
            // The frame check reports the same closure at the same place
            // with the same explanation; the callback's error stands for it.
            self.errors.retain(|other| {
                other.kind != error.kind
                    || other.span != error.span
                    || other.notes != error.notes
                    || other.suggestions != error.suggestions
            });
            let index = index.min(self.errors.len());
            self.errors.insert(index, error);
        }
    }

    /// Explain a failed marker derivation using the same instantiated frame.
    fn generator_send_failure(
        &self,
        ty: &Ty,
    ) -> (String, Option<effects::EffectBody>, Option<HeldValue>) {
        let (generator, capture) = self
            .unsendable_generator(ty)
            .unwrap_or_else(|| (ty.clone(), None));
        let subject = capture.map_or_else(
            || "generator".to_string(),
            |name| format!("the generator that `{name}` holds"),
        );
        if let Ty::Generator { producers, .. } = &generator {
            for producer in producers {
                let Some(frame) = self.registry.generator_frame(producer) else {
                    continue;
                };
                let residents = self.registry.resident_generator_frame(&producer.body).len();
                for (index, (member, concrete)) in frame.enumerate() {
                    if self.type_is_send(&concrete) {
                        continue;
                    }
                    let captured = self
                        .generator_capture_facts
                        .get(&producer.body)
                        .is_some_and(|captures| {
                            captures.iter().any(|capture| &capture.ty == member)
                        });
                    let alive = self
                        .generator_alive_values
                        .get(&producer.body)
                        .into_iter()
                        .flatten();
                    // Prefer the binding that names the value.
                    let held = (!captured)
                        .then(|| {
                            let mut matching: Vec<_> =
                                alive.filter(|value| &value.ty == member).collect();
                            matching.sort_by_key(|value| value.name.is_none());
                            matching.into_iter().next()
                        })
                        .flatten();
                    let shown = concrete.user_facing();
                    let message = match held {
                        Some(HeldValue {
                            name: Some(name), ..
                        }) => format!(
                            "{subject} cannot be sent: `{name}` of type `{shown}` is in scope at a `yield` and is not proven Send"
                        ),
                        Some(_) if index >= residents => format!(
                            "{subject} cannot be sent: a temporary `{shown}` is alive at a `yield` and is not proven Send"
                        ),
                        _ => {
                            let role = if captured { "captured" } else { "retained" };
                            format!(
                                "{subject} cannot be sent: {role} `{shown}` is not proven Send"
                            )
                        }
                    };
                    return (message, Some(producer.body.clone()), held.cloned());
                }
            }
        }
        (
            format!("type `{}` does not guarantee Send", ty.user_facing()),
            None,
            None,
        )
    }
}
