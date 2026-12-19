//! Generator capture conditions and their exact value provenance.

use super::{
    effects, Checker, ClosureCaptureFact, HashMap, HashSet, IndirectCallCandidates, MarkerTrait, Ty,
};

pub(super) struct GeneratorCaptureScope {
    depth: Option<usize>,
    captures: Vec<Ty>,
    facts: Vec<ClosureCaptureFact>,
    sources: HashMap<crate::env::TypeBindingId, IndirectCallCandidates>,
    observation: Vec<(
        crate::env::TypeBindingId,
        crate::env::MutationState,
        crate::ClosureCaptureConsumption,
    )>,
    frame: Option<GeneratorFrameScan>,
}

/// The values a generator body can hold while it is suspended: the locals
/// live at each `yield`, the cursors of the loops around it, and, for a
/// `yield` inside an operand of a larger expression, every value evaluated
/// so far, since that expression's other operands wait in the frame too.
#[derive(Debug, Clone, Default)]
pub(crate) struct GeneratorFrameScan {
    /// The scope depth of the body's own bindings.
    floor: usize,
    /// How many value-consuming expressions enclose the current point.
    operands: usize,
    /// Every value type the body has evaluated so far.
    seen: Vec<Ty>,
    /// The iterables of the `for` loops enclosing the current point.
    cursors: Vec<Ty>,
    frame: Vec<Ty>,
}

impl Checker {
    /// Record a value type the generator body being checked evaluates.
    pub(super) fn note_generator_value(&mut self, ty: &Ty) {
        if let Some(scan) = &mut self.generator_frame {
            if !ty.is_primitive() && !matches!(ty, Ty::String | Ty::Error | Ty::Never) {
                scan.seen.push(ty.clone());
            }
        }
    }

    /// The number of values evaluated so far, taken before a `yield`'s
    /// operand so that the yielded value itself is not counted as held.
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
        if matches!(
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
        ) {
            return false;
        }
        scan.operands += 1;
        true
    }

    pub(super) fn exit_generator_operand(&mut self, entered: bool) {
        if let (true, Some(scan)) = (entered, &mut self.generator_frame) {
            scan.operands -= 1;
        }
    }

    /// Record what the frame holds at a `yield`, after its operand moved.
    pub(super) fn note_generator_suspension(&mut self, seen: usize) {
        let Some(floor) = self.generator_frame.as_ref().map(|scan| scan.floor) else {
            return;
        };
        let live: Vec<Ty> = self
            .env
            .unmoved_bindings_from(floor)
            .map(|binding| binding.ty.clone())
            .collect();
        let Some(scan) = &mut self.generator_frame else {
            return;
        };
        scan.frame.extend(live);
        scan.frame.extend(scan.cursors.iter().cloned());
        if scan.operands != 0 {
            scan.frame.extend(scan.seen.iter().take(seen).cloned());
        }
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
        scan.cursors.push(ty);
        true
    }

    pub(super) fn exit_generator_cursor(&mut self) {
        if let Some(scan) = &mut self.generator_frame {
            scan.cursors.pop();
        }
    }

    pub(super) fn begin_generator_captures(&mut self) -> GeneratorCaptureScope {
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
            sources,
            observation,
            frame: self.generator_frame.replace(GeneratorFrameScan {
                floor: self.env.depth(),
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
        for ty in self.generator_frame_types.get(body).into_iter().flatten() {
            collect(ty, &mut parameters);
        }
        parameters
    }

    pub(super) fn finish_generator_captures(
        &mut self,
        body: effects::EffectBody,
        previous: GeneratorCaptureScope,
        span: &super::Span,
    ) {
        let frame_scan = std::mem::replace(&mut self.generator_frame, previous.frame);
        let raw = std::mem::take(&mut self.lambda_capture_facts);
        // An unstarted generator already holds its parameters and captures.
        let mut frame_types: Vec<Ty> = Vec::new();
        for ty in frame_scan
            .into_iter()
            .flat_map(|scan| scan.frame)
            .chain(raw.iter().map(|capture| capture.ty.clone()))
        {
            let ty = self.subst.resolve(&ty);
            if !frame_types.contains(&ty) {
                frame_types.push(ty);
            }
        }
        self.generator_frame_types
            .entry(body.clone())
            .or_default()
            .extend(frame_types);
        self.lambda_captures = previous.captures;
        self.lambda_capture_facts = previous.facts;
        self.lambda_capture_depth = previous.depth;
        let observed = self.env.finish_capture_observation(previous.observation);
        let mut seen = HashSet::new();
        let mut captures = Vec::new();
        for mut capture in raw {
            if !seen.insert(capture.binding_id) {
                continue;
            }
            capture.ty = self.subst.resolve(&capture.ty);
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
            capture.is_send = self
                .registry
                .implements_marker(&capture.ty, MarkerTrait::Send);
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
                if !self
                    .env
                    .binding_by_id(capture.binding_id)
                    .is_some_and(|binding| binding.is_moved)
                {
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
