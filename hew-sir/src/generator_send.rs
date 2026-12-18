//! Conditional generator Send from checked captures and retained SIR ownership.

use std::collections::{BTreeMap, BTreeSet, HashMap, VecDeque};

use hew_types::{ResolvedTy, SendFact, TypeInstanceKey};

use crate::{
    CallableId, CheckedFunction, ClosureId, FunctionSourceOrigin, PlaceBase, SemClosure,
    SemFunction, SemModule, SirDiagnostic, SirDiagnosticKind, SirOwnershipError, SirSourceRefusal,
    SourceSite,
};

#[derive(Debug, Clone)]
pub(crate) struct GeneratorSendDemand {
    pub(crate) owner: CallableId,
    pub(crate) site: SourceSite,
    pub(crate) producers: Vec<hew_types::ty::GeneratorProducer<ResolvedTy>>,
    pub(crate) missing_frame: bool,
}

#[derive(Default)]
pub(crate) struct GeneratorSendCheck {
    pub(crate) refusals: Vec<SirSourceRefusal>,
    pub(crate) producer_sites: Vec<(ClosureId, SourceSite)>,
}

fn closures_for_producers(
    module: &SemModule,
    producers: &[hew_types::ty::GeneratorProducer<ResolvedTy>],
) -> Vec<ClosureId> {
    let mut ids = Vec::new();
    for closure in &module.closures {
        if matches!(
            &closure.generator_type,
            Some(ResolvedTy::Generator { producers: known, .. })
            if known.iter().any(|producer| producers.contains(producer))
        ) {
            ids.push(closure.id);
        }
    }
    ids
}

/// Recheck the physical contents independently of the checker’s source
/// scan. The lifetime analysis has already removed transferred operands.
fn check_frame(
    module: &SemModule,
    producer: &SemClosure,
    functions: &HashMap<CallableId, &SemFunction>,
    checked: &BTreeMap<CallableId, CheckedFunction>,
) -> Result<(), String> {
    let check = |origin: &str, ty: &ResolvedTy| {
        let send = |ty: &ResolvedTy| {
            module
                .type_facts
                .get(&TypeInstanceKey(ty.clone()))
                .map(|row| row.send)
        };
        // A factory result retains its declared ABI slot. Its exact nested
        // producers are carried by the enclosing frame's checked proof and
        // receive the same independent residency audit.
        if send(ty) == Some(SendFact::Known(true))
            || (send(ty) == Some(SendFact::DeferredToGeneratorFacts)
                && producer.generator_type.as_ref().and_then(send) == Some(SendFact::Known(true)))
        {
            Ok(())
        } else {
            Err(format!(
                "generator cannot be sent: {origin} `{}` is not proven Send",
                ty.user_facing()
            ))
        }
    };
    if producer.entries.is_empty() {
        return Err("generator Send is missing its checked body".into());
    }
    for field in &producer.fields {
        check("captured", &field.ty)?;
    }
    for entry in &producer.entries {
        let function = functions
            .get(&entry.body)
            .ok_or("generator Send is missing its checked body")?;
        let analysis = checked
            .get(&entry.body)
            .ok_or("generator Send is missing checked lifetime evidence")?;
        let values = function.value_types();
        let places: HashMap<_, _> = function
            .places
            .iter()
            .map(|place| (place.id, &place.ty))
            .collect();
        for base in analysis
            .place_lifetimes()
            .generator_residency()
            .values()
            .flatten()
        {
            // The entry's synthetic environment parameter points back at
            // this producer. Its fields were checked individually above.
            if matches!(base, PlaceBase::Value(id) if function.params.first().is_some_and(|p| p.value == *id))
            {
                continue;
            }
            let ty = match base {
                PlaceBase::Place(place) => places.get(place),
                PlaceBase::Value(value) => values.get(value),
            }
            .ok_or("generator Send is missing retained value evidence")?;
            check("retained", ty)?;
        }
    }
    Ok(())
}

pub(crate) fn check_module(
    module: &SemModule,
    checked: &BTreeMap<CallableId, CheckedFunction>,
    demands: &[GeneratorSendDemand],
) -> GeneratorSendCheck {
    if demands.is_empty() {
        return GeneratorSendCheck::default();
    }
    let closures_by_id: HashMap<ClosureId, &SemClosure> = module
        .closures
        .iter()
        .map(|closure| (closure.id, closure))
        .collect();
    let functions_by_callable: HashMap<CallableId, &SemFunction> = module
        .functions
        .iter()
        .map(|function| (function.callable, function))
        .collect();
    let refusal = |closure: Option<ClosureId>, site: &SourceSite, message| {
        let generator = closure.and_then(|id| {
            let producer = closures_by_id.get(&id)?;
            Some((producer.origin.clone()?, producer.generator_type.clone()?))
        });
        SirSourceRefusal {
            help: Vec::new(),
            kind: SirOwnershipError::InvalidGeneratorSend,
            message,
            span: Some(site.span.clone()),
            step: None,
            generator,
            source: site.source.clone(),
        }
    };
    let mut refused: BTreeSet<(Option<ClosureId>, FunctionSourceOrigin, usize, usize)> =
        BTreeSet::new();
    let mut refusals = Vec::new();
    let mut emit_refusal = |closure: Option<ClosureId>, site: &SourceSite, message: String| {
        if refused.insert((closure, site.source.clone(), site.span.start, site.span.end)) {
            refusals.push(refusal(closure, site, message));
        }
    };

    let mut pending: VecDeque<(ClosureId, SourceSite)> = VecDeque::new();
    for demand in demands {
        let mut missing = demand.missing_frame;
        for producer in &demand.producers {
            let ids = closures_for_producers(module, std::slice::from_ref(producer));
            missing |= ids.is_empty();
            pending.extend(ids.into_iter().map(|id| (id, demand.site.clone())));
        }
        if missing {
            emit_refusal(
                None,
                &demand.site,
                "cannot prove generator Send: the producer has no checked concrete frame".into(),
            );
        }
    }

    let mut verified: BTreeSet<(ClosureId, FunctionSourceOrigin, usize, usize)> = BTreeSet::new();
    let mut producer_sites = Vec::new();
    while let Some((id, site)) = pending.pop_front() {
        if !verified.insert((id, site.source.clone(), site.span.start, site.span.end)) {
            continue;
        }
        let Some(&producer) = closures_by_id.get(&id) else {
            emit_refusal(
                Some(id),
                &site,
                "generator Send is missing its concrete producer".into(),
            );
            continue;
        };
        producer_sites.push((id, site.clone()));
        if let Err(message) = check_frame(module, producer, &functions_by_callable, checked) {
            emit_refusal(Some(id), &site, message);
        }
    }
    GeneratorSendCheck {
        refusals,
        producer_sites,
    }
}

pub(crate) fn verify(
    module: &SemModule,
    checked: &BTreeMap<CallableId, CheckedFunction>,
) -> Vec<SirDiagnostic> {
    let mut demands = Vec::new();
    for closure in &module.closures {
        let Some(ResolvedTy::Generator { producers, .. }) = &closure.generator_type else {
            continue;
        };
        let owner = closure
            .entries
            .first()
            .map_or(CallableId(0), |entry| entry.body);
        for site in &closure.generator_send_sites {
            demands.push(GeneratorSendDemand {
                owner,
                site: site.clone(),
                producers: producers.clone(),
                missing_frame: false,
            });
        }
    }
    check_module(module, checked, &demands)
        .refusals
        .into_iter()
        .map(|refusal| SirDiagnostic {
            function: String::new(),
            callable: None,
            kind: SirDiagnosticKind::InvalidGeneratorSend {
                message: refusal.message,
                site: SourceSite {
                    span: refusal.span.unwrap_or(0..0),
                    source: refusal.source,
                },
            },
        })
        .collect()
}
