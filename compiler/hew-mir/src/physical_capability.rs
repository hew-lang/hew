use std::collections::{BTreeMap, BTreeSet};

use hew_types::{ResolvedTy, ValueCapability, ValueMethodPlan};

use super::{
    PhysicalAggregateId, PhysicalError, PhysicalGlueIds, PhysicalMapId, PhysicalModule,
    PhysicalSetId, PhysicalVariantId, PhysicalVectorId,
};

/// One concrete implementation of a checker-selected value operation.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum PhysicalValueMethod {
    Scalar,
    /// A node identity carrier's fixed-width words, with no padding.
    Identity,
    /// An actor reference's handle identity, the same test `is` performs.
    ActorIdentity,
    String,
    Bytes,
    Aggregate(PhysicalAggregateId),
    Variant(PhysicalVariantId),
    Vector(PhysicalVectorId),
    Map(PhysicalMapId),
    Set(PhysicalSetId),
    User(hew_sir::CallableId),
}

/// The semantic selection and its checked concrete realization.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PhysicalValueCapability {
    pub selection: hew_sir::SemValueMethodPlan,
    pub method: PhysicalValueMethod,
    /// A selected user operation can suspend directly or through a component.
    pub is_resumable: bool,
}

pub(super) fn build(
    module: &hew_sir::SemModule,
    ids: &PhysicalGlueIds,
) -> Result<BTreeMap<(ResolvedTy, ValueCapability), PhysicalValueCapability>, PhysicalError> {
    module
        .value_capabilities
        .iter()
        .map(|(key, selection)| {
            let method = match selection.callable {
                Some(callable) => PhysicalValueMethod::User(callable),
                None => derived_method(&key.0, ids)?,
            };
            Ok((
                key.clone(),
                PhysicalValueCapability {
                    selection: selection.clone(),
                    method,
                    is_resumable: false,
                },
            ))
        })
        .collect()
}

/// The bodies that place the keys of one type in maps and sets.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct KeyBodies {
    /// The `hash` and `eq` methods selected for the key and its parts.
    pub selected: BTreeSet<hew_sir::CallableId>,
    /// Those and everything they can call.
    pub reached: BTreeSet<hew_sir::CallableId>,
}

impl PhysicalModule {
    /// The bodies that hash and compare each type of key a map or set has.
    ///
    /// # Errors
    /// Returns an error when a call names no body.
    pub fn key_bodies(&self) -> Result<BTreeMap<&ResolvedTy, KeyBodies>, PhysicalError> {
        let maps = self.map_glue.iter().map(|glue| &glue.key.ty);
        let sets = self.set_glue.iter().map(|glue| &glue.element.ty);
        let mut keys = BTreeMap::new();
        for ty in maps.chain(sets) {
            if keys.contains_key(ty) {
                continue;
            }
            let mut selected = BTreeSet::new();
            for capability in [ValueCapability::Hash, ValueCapability::Eq] {
                // A type is named without its selections where no code uses it.
                if self
                    .value_capabilities
                    .contains_key(&(ty.clone(), capability))
                {
                    selected.extend(callees(self, ty, capability)?);
                }
            }
            let reached = super::suspend::reached(self, &selected)?;
            keys.insert(ty, KeyBodies { selected, reached });
        }
        Ok(keys)
    }
}

pub(super) fn callees(
    module: &PhysicalModule,
    ty: &ResolvedTy,
    capability: ValueCapability,
) -> Result<BTreeSet<hew_sir::CallableId>, PhysicalError> {
    let mut pending = vec![(ty, capability)];
    let mut seen = BTreeSet::new();
    let mut callees = BTreeSet::new();
    while let Some((ty, capability)) = pending.pop() {
        if !seen.insert((ty, capability)) {
            continue;
        }
        let selected = module
            .value_capabilities
            .get(&(ty.clone(), capability))
            .ok_or_else(|| {
                PhysicalError::new("callback call graph lacks its selected capability")
            })?;
        if let PhysicalValueMethod::User(id) = selected.method {
            callees.insert(id);
        } else {
            pending.extend(derived_demands(module, ty, selected.method, capability)?);
        }
    }
    Ok(callees)
}

fn derived_method(
    ty: &ResolvedTy,
    ids: &PhysicalGlueIds,
) -> Result<PhysicalValueMethod, PhysicalError> {
    let method = match ty {
        ResolvedTy::String => PhysicalValueMethod::String,
        ResolvedTy::Bytes => PhysicalValueMethod::Bytes,
        _ if ids.aggregates.contains_key(ty) => PhysicalValueMethod::Aggregate(ids.aggregates[ty]),
        _ if ids.variants.contains_key(ty) => PhysicalValueMethod::Variant(ids.variants[ty]),
        _ if ids.vectors.contains_key(ty) => PhysicalValueMethod::Vector(ids.vectors[ty]),
        _ if ids.maps.contains_key(ty) => PhysicalValueMethod::Map(ids.maps[ty]),
        _ if ids.sets.contains_key(ty) => PhysicalValueMethod::Set(ids.sets[ty]),
        _ if is_scalar(ty) => PhysicalValueMethod::Scalar,
        _ if hew_sir::is_identity_carrier(ty) => PhysicalValueMethod::Identity,
        _ if hew_sir::is_actor_reference(ty) => PhysicalValueMethod::ActorIdentity,
        _ => {
            return Err(PhysicalError::new(
                "selected capability has no concrete value recipe",
            ))
        }
    };
    Ok(method)
}

pub(super) fn verify(module: &PhysicalModule) -> Result<(), PhysicalError> {
    for ((ty, capability), plan) in &module.value_capabilities {
        let selected = &plan.selection.selection;
        if selected.ty() != ty || selected.capability() != *capability {
            return Err(PhysicalError::new(
                "physical value selection belongs to another type or capability",
            ));
        }
        let facts = super::semantic_type_facts(module, ty)?;
        let admitted = match capability {
            ValueCapability::Hash => facts.hash,
            ValueCapability::Eq => facts.eq,
            _ => facts.partial_ord,
        };
        if !admitted {
            return Err(PhysicalError::new(
                "physical value capability disagrees with its type facts",
            ));
        }
        if let ValueMethodPlan::User { method, type_args } = selected.plan() {
            let callable = plan.selection.callable.ok_or_else(|| {
                PhysicalError::new("physical user capability has no executable callable")
            })?;
            if plan.method != PhysicalValueMethod::User(callable) {
                return Err(PhysicalError::new(
                    "physical value capability changed its selected callable",
                ));
            }
            verify_user(module, ty, *capability, callable, *method, type_args)?;
        } else {
            if plan.selection.callable.is_some() {
                return Err(PhysicalError::new(
                    "physical derived capability carries an unselected callable",
                ));
            }
            for (component, component_capability) in
                derived_demands(module, ty, plan.method, *capability)?
            {
                if !module
                    .value_capabilities
                    .contains_key(&(component.clone(), component_capability))
                {
                    return Err(PhysicalError::new(
                        "physical derived capability lacks its selected component",
                    ));
                }
            }
        }
    }
    Ok(())
}

impl PhysicalModule {
    /// Value operations that can reach themselves through their components, so
    /// a value can nest them to any depth. Anything that reaches one of these
    /// counts too: it can join their walk. A resumable operation keeps its own
    /// frame and is left out.
    ///
    /// # Errors
    /// Refuses a derived operation whose recipe belongs to another type.
    pub fn recursive_value_operations(
        &self,
    ) -> Result<BTreeSet<(ResolvedTy, ValueCapability)>, PhysicalError> {
        let mut graph = BTreeMap::new();
        for ((ty, capability), plan) in &self.value_capabilities {
            if plan.is_resumable {
                continue;
            }
            let demands = match plan.method {
                PhysicalValueMethod::User(_) => BTreeSet::new(),
                method => derived_demands(self, ty, method, *capability)?
                    .into_iter()
                    .collect(),
            };
            graph.insert((ty, *capability), demands);
        }
        Ok(reaching_cycles(&graph)
            .into_iter()
            .map(|(ty, capability)| (ty.clone(), capability))
            .collect())
    }
}

/// The nodes from which a path never has to end.
pub(super) fn reaching_cycles<K: Ord + Copy>(graph: &BTreeMap<K, BTreeSet<K>>) -> BTreeSet<K> {
    let mut waiting = BTreeMap::new();
    let mut dependents = BTreeMap::<_, Vec<_>>::new();
    for (node, demands) in graph {
        waiting.insert(*node, demands.len());
        for demand in demands {
            dependents.entry(*demand).or_default().push(*node);
        }
    }
    // Peel off nodes whose demands all end. What is left does not.
    let mut finite: Vec<_> = waiting
        .iter()
        .filter_map(|(node, count)| (*count == 0).then_some(*node))
        .collect();
    while let Some(node) = finite.pop() {
        waiting.remove(&node);
        for dependent in dependents.remove(&node).into_iter().flatten() {
            if let Some(count) = waiting.get_mut(&dependent) {
                *count -= 1;
                if *count == 0 {
                    finite.push(dependent);
                }
            }
        }
    }
    waiting.into_keys().collect()
}

/// The selected operations a structural capability invokes: its components'
/// own, plus the key `Hash` map and set equality probes with.
fn derived_demands<'a>(
    module: &'a PhysicalModule,
    ty: &'a ResolvedTy,
    method: PhysicalValueMethod,
    capability: ValueCapability,
) -> Result<Vec<(&'a ResolvedTy, ValueCapability)>, PhysicalError> {
    let mut demands = Vec::new();
    for component in derived_components(module, ty, method)? {
        for component_capability in capability.component_capabilities() {
            demands.push((component, *component_capability));
        }
    }
    if let Some(key) = hew_sir::equality_lookup_key(ty, capability) {
        demands.push((key, ValueCapability::Hash));
    }
    Ok(demands)
}

fn derived_components<'a>(
    module: &'a PhysicalModule,
    ty: &ResolvedTy,
    method: PhysicalValueMethod,
) -> Result<Vec<&'a ResolvedTy>, PhysicalError> {
    let mismatch = || PhysicalError::new("physical derived capability uses another type's recipe");
    match method {
        PhysicalValueMethod::Scalar if is_scalar(ty) => Ok(vec![]),
        PhysicalValueMethod::Identity if hew_sir::is_identity_carrier(ty) => Ok(vec![]),
        PhysicalValueMethod::ActorIdentity if hew_sir::is_actor_reference(ty) => Ok(vec![]),
        PhysicalValueMethod::String if *ty == ResolvedTy::String => Ok(vec![]),
        PhysicalValueMethod::Bytes if *ty == ResolvedTy::Bytes => Ok(vec![]),
        PhysicalValueMethod::Aggregate(id) => {
            let glue = super::aggregate_glue(module, id)?;
            if &glue.ty != ty {
                return Err(mismatch());
            }
            Ok(glue.fields.iter().map(|field| &field.ty).collect())
        }
        PhysicalValueMethod::Variant(id) => {
            let glue = super::variant_glue(module, id)?;
            if &glue.ty != ty {
                return Err(mismatch());
            }
            Ok(glue
                .variants
                .iter()
                .flat_map(|variant| &variant.fields)
                .map(|field| &field.ty)
                .collect())
        }
        PhysicalValueMethod::Vector(id) => {
            let glue = super::vector_glue(module, id)?;
            if &glue.ty != ty {
                return Err(mismatch());
            }
            Ok(vec![&glue.element.ty])
        }
        PhysicalValueMethod::Map(id) => {
            let glue = super::map_glue(module, id)?;
            if &glue.ty != ty {
                return Err(mismatch());
            }
            Ok(vec![&glue.key.ty, &glue.value.ty])
        }
        PhysicalValueMethod::Set(id) => {
            let glue = super::set_glue(module, id)?;
            if &glue.ty != ty {
                return Err(mismatch());
            }
            Ok(vec![&glue.element.ty])
        }
        _ => Err(mismatch()),
    }
}

fn verify_user(
    module: &PhysicalModule,
    ty: &ResolvedTy,
    capability: ValueCapability,
    id: hew_sir::CallableId,
    declaration: hew_types::DefId,
    type_args: &[ResolvedTy],
) -> Result<(), PhysicalError> {
    let callable = module
        .callables
        .get(id.0 as usize)
        .filter(|callable| callable.id == id)
        .ok_or_else(|| PhysicalError::new("physical capability has no callable"))?;
    let exact_instance = match &callable.instance {
        hew_sir::CallableInstance::DirectBody { .. }
        | hew_sir::CallableInstance::ActorMember { .. }
        | hew_sir::CallableInstance::ActorInterceptEntry { .. }
        | hew_sir::CallableInstance::ActorSupervisorIntercept { .. }
        | hew_sir::CallableInstance::Closure(_)
        | hew_sir::CallableInstance::EntryAdapter
        | hew_sir::CallableInstance::SupervisorChild { .. }
        | hew_sir::CallableInstance::SupervisorIntensity { .. }
        | hew_sir::CallableInstance::SupervisorSize { .. }
        | hew_sir::CallableInstance::SupervisorMember { .. }
        | hew_sir::CallableInstance::SupervisorBackoff { .. }
        | hew_sir::CallableInstance::SupervisorStopBound { .. }
        | hew_sir::CallableInstance::ActorConstruction { .. } => false,
        hew_sir::CallableInstance::Monomorphic => type_args.is_empty(),
        hew_sir::CallableInstance::Generic(key) => {
            key.template.declaration == declaration && key.type_args == type_args
        }
    };
    if callable.declaration != declaration || !exact_instance {
        return Err(PhysicalError::new(
            "physical capability callable disagrees with its checker selection",
        ));
    }
    let (arity, return_ty) = match capability {
        ValueCapability::Hash => (1, ResolvedTy::I64),
        _ => (2, ResolvedTy::Bool),
    };
    let own = super::OwnKind::of_class(super::semantic_type_facts(module, ty)?.class);
    let passing = if own == super::OwnKind::Owned {
        hew_sir::SemParamPassing::Borrow
    } else {
        hew_sir::SemParamPassing::ReadOnly
    };
    if callable.return_ty != return_ty
        || callable.params.len() != arity
        || callable
            .params
            .iter()
            .any(|param| &param.ty != ty || param.passing != passing)
        || !module
            .functions
            .iter()
            .any(|function| function.callable == id)
    {
        return Err(PhysicalError::new(
            "physical capability callable lacks its exact signature or body",
        ));
    }
    Ok(())
}

fn is_scalar(ty: &ResolvedTy) -> bool {
    matches!(
        ty,
        ResolvedTy::Unit
            | ResolvedTy::Bool
            | ResolvedTy::Char
            | ResolvedTy::I8
            | ResolvedTy::I16
            | ResolvedTy::I32
            | ResolvedTy::I64
            | ResolvedTy::Isize
            | ResolvedTy::U8
            | ResolvedTy::U16
            | ResolvedTy::U32
            | ResolvedTy::U64
            | ResolvedTy::Usize
            | ResolvedTy::F32
            | ResolvedTy::F64
            | ResolvedTy::Duration
            | ResolvedTy::Instant
    )
}

pub(super) fn require_key(module: &PhysicalModule, ty: &ResolvedTy) -> Result<(), PhysicalError> {
    for capability in [ValueCapability::Hash, ValueCapability::Eq] {
        if !module
            .value_capabilities
            .contains_key(&(ty.clone(), capability))
        {
            return Err(PhysicalError::new(
                "collection construction lacks a selected key capability",
            ));
        }
    }
    Ok(())
}
