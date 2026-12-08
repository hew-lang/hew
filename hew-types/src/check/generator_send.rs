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
}

impl Checker {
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
        }
    }

    pub(super) fn finish_generator_captures(
        &mut self,
        body: effects::EffectBody,
        previous: GeneratorCaptureScope,
        span: &super::Span,
    ) {
        let raw = std::mem::take(&mut self.lambda_capture_facts);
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
