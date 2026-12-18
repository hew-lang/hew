//! Independent verification of vector/map/set runtime calls and actor call signatures.

use super::{
    aggregate_glue, capability, clone_action_for_type, destroy_action_for_type, map_glue, set_glue,
    variant_glue, vector_glue, ActorOperation, ArrayValueOp, BTreeMap, CallableId, MapValueOp,
    OwnKind, PhysicalAggregateId, PhysicalCallable, PhysicalError, PhysicalGlueIds, PhysicalMapId,
    PhysicalMapOp, PhysicalModule, PhysicalRuntimeAction, PhysicalRuntimeCarrier, PhysicalSetId,
    PhysicalSetOp, PhysicalValueRecipe, PhysicalVariantId, PhysicalVectorGlue, PhysicalVectorId,
    PhysicalVectorOp, ResolvedTy, RuntimeCallFamily, SemModule, SemParamPassing, SemTerminator,
    TypeInstanceKey, ValueCapability, VecValueOp,
};

/// Refill has the same vector operands as ordinary replacement but can
/// neither release the old slot nor detach. Check both directions so a
/// forged carrier cannot turn one operation into the other.
pub(crate) fn verify_slot_carrier(action: PhysicalRuntimeAction) -> Result<(), PhysicalError> {
    use PhysicalRuntimeCarrier::{Map, Vector};
    use RuntimeCallFamily as F;
    let matches = match action.carrier {
        Vector {
            operation: PhysicalVectorOp::OpenSlot { .. },
            ..
        } => matches!(
            action.family,
            F::Vector(VecValueOp::OpenSlot) | F::Array(ArrayValueOp::OpenSlot)
        ),
        Vector {
            operation: PhysicalVectorOp::RefillSlot,
            ..
        } => matches!(
            action.family,
            F::Vector(VecValueOp::RefillSlot) | F::Array(ArrayValueOp::RefillSlot)
        ),
        Map {
            operation: PhysicalMapOp::OpenSlot { .. },
            ..
        } => action.family == F::Map(MapValueOp::OpenSlot),
        Map {
            operation: PhysicalMapOp::TryOpenSlot { .. },
            ..
        } => action.family == F::Map(MapValueOp::TryOpenSlot),
        Map {
            operation: PhysicalMapOp::RefillSlot,
            ..
        } => action.family == F::Map(MapValueOp::RefillSlot),
        _ => !matches!(
            action.family,
            F::Vector(VecValueOp::OpenSlot | VecValueOp::RefillSlot)
                | F::Array(ArrayValueOp::OpenSlot | ArrayValueOp::RefillSlot)
                | F::Map(MapValueOp::OpenSlot | MapValueOp::TryOpenSlot | MapValueOp::RefillSlot)
        ),
    };
    if !matches {
        return Err(PhysicalError::new(
            "indexed slot operation has a foreign physical carrier",
        ));
    }
    Ok(())
}

/// The semantic signature already binds the pair to this receiver and its
/// exact slot payload. Check that code generation uses those same layouts.
fn verify_open_slot(
    module: &PhysicalModule,
    pair: PhysicalAggregateId,
    optional: Option<PhysicalVariantId>,
    result: &ResolvedTy,
) -> Result<(), PhysicalError> {
    let pair = aggregate_glue(module, pair)?;
    let ResolvedTy::Tuple(fields) = result else {
        return Err(PhysicalError::new(
            "slot extraction requires a receiver and a payload",
        ));
    };
    if &pair.ty != result
        || pair.own != OwnKind::Owned
        || pair.fields.len() != 2
        || !pair.fields.iter().map(|field| &field.ty).eq(fields)
    {
        return Err(PhysicalError::new(
            "slot extraction has a foreign result descriptor",
        ));
    }
    if let Some(optional) = optional {
        let descriptor = variant_glue(module, optional)?;
        let ResolvedTy::Named { args, .. } = &fields[1] else {
            return Err(PhysicalError::new(
                "optional slot extraction requires an Option",
            ));
        };
        if descriptor.ty != fields[1]
            || descriptor.is_indirect
            || descriptor.variants.len() != 2
            || !descriptor.variants[0]
                .fields
                .iter()
                .map(|field| &field.ty)
                .eq(args)
            || !descriptor.variants[1].fields.is_empty()
        {
            return Err(PhysicalError::new(
                "slot extraction has a foreign optional descriptor",
            ));
        }
    }
    Ok(())
}

/// A removal returns the receiver and the element it took.
pub(crate) fn verify_vector_pair_result(
    module: &PhysicalModule,
    tuple: PhysicalAggregateId,
    glue: &PhysicalVectorGlue,
    result: &ResolvedTy,
) -> Result<(), PhysicalError> {
    let tuple = aggregate_glue(module, tuple)?;
    if &tuple.ty != result
        || tuple.own != OwnKind::Owned
        || tuple.fields.len() != 2
        || tuple.fields[0].ty != glue.ty
        || tuple.fields.get(1) != Some(&glue.element)
    {
        return Err(PhysicalError::new(
            "physical vector removal result descriptor is not its exact (Vec<T>, value) pair",
        ));
    }
    Ok(())
}

pub(crate) fn verify_vector_call(
    module: &PhysicalModule,
    operation: PhysicalVectorOp,
    id: PhysicalVectorId,
    arguments: &[ResolvedTy],
    result: &ResolvedTy,
) -> Result<(), PhysicalError> {
    let glue = vector_glue(module, id)?;
    if matches!(
        operation,
        PhysicalVectorOp::Index
            | PhysicalVectorOp::Get { .. }
            | PhysicalVectorOp::Slice
            | PhysicalVectorOp::SliceFrom
            | PhysicalVectorOp::Append
    ) && glue.element.clone.is_none()
    {
        return Err(PhysicalError::new(
            "vector read requires an element copy recipe",
        ));
    }
    let receiver = if operation == PhysicalVectorOp::New {
        result
    } else {
        arguments
            .first()
            .ok_or_else(|| PhysicalError::new("physical vector operation lacks its receiver"))?
    };
    if receiver != &glue.ty {
        return Err(PhysicalError::new(
            "physical vector operation uses a foreign vector descriptor",
        ));
    }
    match operation {
        PhysicalVectorOp::Contains => {
            if !module
                .value_capabilities
                .contains_key(&(glue.element.ty.clone(), ValueCapability::Eq))
            {
                return Err(PhysicalError::new(
                    "vector membership lacks its selected element equality",
                ));
            }
        }
        PhysicalVectorOp::Get { result: option }
        | PhysicalVectorOp::GetBorrow { result: option } => {
            let option = variant_glue(module, option)?;
            if &option.ty != result
                || option.is_indirect
                || option.variants.len() != 2
                || option.variants[0].fields.as_slice() != [glue.element.clone()]
                || !option.variants[1].fields.is_empty()
            {
                return Err(PhysicalError::new(
                    "physical vector get result descriptor is not its exact Some(T)/None value",
                ));
            }
        }
        PhysicalVectorOp::Pop { result: tuple }
        | PhysicalVectorOp::Remove { result: tuple }
        | PhysicalVectorOp::TakeFirst { result: tuple } => {
            verify_vector_pair_result(module, tuple, glue, result)?;
        }
        PhysicalVectorOp::OpenSlot { result: pair } => {
            verify_open_slot(module, pair, None, result)?;
        }
        PhysicalVectorOp::New
        | PhysicalVectorOp::RefillSlot
        | PhysicalVectorOp::IsUnique
        | PhysicalVectorOp::Len
        | PhysicalVectorOp::Index
        | PhysicalVectorOp::Push
        | PhysicalVectorOp::Set
        | PhysicalVectorOp::Swap
        | PhysicalVectorOp::Clear
        | PhysicalVectorOp::IndexBorrow => {}
        PhysicalVectorOp::Slice | PhysicalVectorOp::SliceFrom => {
            if result != &glue.ty {
                return Err(PhysicalError::new(
                    "physical vector slice result is not its own vector type",
                ));
            }
        }
        PhysicalVectorOp::Append => {
            if arguments.get(1) != Some(&glue.ty) || result != &glue.ty {
                return Err(PhysicalError::new(
                    "physical vector append joins a foreign vector type",
                ));
            }
        }
        PhysicalVectorOp::Join => {
            if glue.element.ty != ResolvedTy::String
                || arguments.get(1) != Some(&ResolvedTy::String)
                || result != &ResolvedTy::String
            {
                return Err(PhysicalError::new(
                    "physical vector join is not its exact Vec<string> to string contract",
                ));
            }
        }
    }
    Ok(())
}

pub(crate) fn verify_optional_value(
    module: &PhysicalModule,
    id: PhysicalVariantId,
    result: &ResolvedTy,
    value: &PhysicalValueRecipe,
) -> Result<(), PhysicalError> {
    let option = variant_glue(module, id)?;
    if &option.ty != result
        || option.is_indirect
        || option.variants.len() != 2
        || option.variants[0].fields.as_slice() != [value.clone()]
        || !option.variants[1].fields.is_empty()
    {
        return Err(PhysicalError::new(
            "physical optional descriptor is not its exact Some(T)/None value",
        ));
    }
    Ok(())
}

fn verify_cursor_step(
    module: &PhysicalModule,
    option: PhysicalVariantId,
    result: &ResolvedTy,
    fields: &[&PhysicalValueRecipe],
) -> Result<(), PhysicalError> {
    let option = variant_glue(module, option)?;
    let mut payload = vec![ResolvedTy::I64];
    payload.extend(fields.iter().map(|field| field.ty.clone()));
    if &option.ty != result
        || option.is_indirect
        || option.variants.len() != 2
        || option.variants[0].fields.len() != 1
        || option.variants[0].fields[0].ty != ResolvedTy::Tuple(payload)
        || !option.variants[1].fields.is_empty()
        || fields.iter().any(|field| field.clone.is_none())
    {
        return Err(PhysicalError::new("invalid cursor item recipe"));
    }
    Ok(())
}

pub(crate) fn verify_map_call(
    module: &PhysicalModule,
    operation: PhysicalMapOp,
    id: PhysicalMapId,
    arguments: &[ResolvedTy],
    result: &ResolvedTy,
) -> Result<(), PhysicalError> {
    let glue = map_glue(module, id)?;
    let receiver = if operation == PhysicalMapOp::New {
        capability::require_key(module, &glue.key.ty)?;
        result
    } else {
        arguments
            .first()
            .ok_or_else(|| PhysicalError::new("map operation lacks its receiver"))?
    };
    if receiver != &glue.ty {
        return Err(PhysicalError::new(
            "physical map operation uses a foreign map descriptor",
        ));
    }
    match operation {
        PhysicalMapOp::Get { result: option } | PhysicalMapOp::GetBorrow { result: option } => {
            verify_optional_value(module, option, result, &glue.value)?;
        }
        PhysicalMapOp::OpenSlot { result: pair } => {
            verify_open_slot(module, pair, None, result)?;
        }
        PhysicalMapOp::TryOpenSlot {
            result: pair,
            value,
        } => {
            verify_open_slot(module, pair, Some(value), result)?;
        }
        PhysicalMapOp::Remove {
            result: pair,
            value: option,
        } => {
            let pair = aggregate_glue(module, pair)?;
            if &pair.ty != result || pair.fields.len() != 2 || pair.fields[0].ty != glue.ty {
                return Err(PhysicalError::new(
                    "map removal result is not its receiver/value pair",
                ));
            }
            verify_optional_value(module, option, &pair.fields[1].ty, &glue.value)?;
        }
        PhysicalMapOp::CursorNext { result: option } => {
            verify_cursor_step(module, option, result, &[&glue.key, &glue.value])?;
        }
        PhysicalMapOp::Entries { result: vector } => {
            let vector = vector_glue(module, vector)?;
            if &vector.ty != result
                || vector.element.ty
                    != ResolvedTy::Tuple(vec![glue.key.ty.clone(), glue.value.ty.clone()])
            {
                return Err(PhysicalError::new(
                    "map entries descriptor has the wrong key/value pair",
                ));
            }
        }
        PhysicalMapOp::New
        | PhysicalMapOp::RefillSlot
        | PhysicalMapOp::Len
        | PhysicalMapOp::Index
        | PhysicalMapOp::IndexBorrow
        | PhysicalMapOp::ContainsKey
        | PhysicalMapOp::Insert
        | PhysicalMapOp::Clear
        | PhysicalMapOp::Keys
        | PhysicalMapOp::Values => {}
    }
    Ok(())
}

pub(crate) fn verify_set_call(
    module: &PhysicalModule,
    operation: PhysicalSetOp,
    id: PhysicalSetId,
    arguments: &[ResolvedTy],
    result: &ResolvedTy,
) -> Result<(), PhysicalError> {
    let glue = set_glue(module, id)?;
    let receiver = if operation == PhysicalSetOp::New {
        capability::require_key(module, &glue.element.ty)?;
        result
    } else {
        arguments
            .first()
            .ok_or_else(|| PhysicalError::new("set operation lacks its receiver"))?
    };
    if receiver != &glue.ty {
        return Err(PhysicalError::new(
            "physical set operation uses a foreign set descriptor",
        ));
    }
    if let PhysicalSetOp::CursorNext { result: option } = operation {
        verify_cursor_step(module, option, result, &[&glue.element])?;
    }
    if let PhysicalSetOp::Insert { result: pair } | PhysicalSetOp::Remove { result: pair } =
        operation
    {
        let pair = aggregate_glue(module, pair)?;
        if &pair.ty != result
            || pair.fields.len() != 2
            || pair.fields[0].ty != glue.ty
            || pair.fields[1].ty != ResolvedTy::Bool
        {
            return Err(PhysicalError::new(
                "set update result is not its receiver/presence pair",
            ));
        }
    }
    Ok(())
}

pub(crate) fn callable_for(
    module: &PhysicalModule,
    id: CallableId,
) -> Result<&PhysicalCallable, PhysicalError> {
    module
        .callables
        .get(id.0 as usize)
        .filter(|callable| callable.id == id)
        .ok_or_else(|| PhysicalError::new(format!("unknown physical callable {}", id.0)))
}

/// Project the checked actor protocol through this module's physical callables.
///
/// # Errors
/// Refuses missing actor declarations, handlers or initializer callables.
pub fn actor_signature(
    module: &PhysicalModule,
    operation: &hew_sir::ActorOperation,
) -> Result<hew_sir::SemSignature, PhysicalError> {
    operation
        .signature(&module.defs, &module.actors, &module.supervisors, |id| {
            module
                .callables
                .iter()
                .find(|callable| callable.id == id)
                .map(|callable| {
                    (
                        &callable.instance,
                        hew_sir::SemSignature {
                            failure_domain: callable.failure_domain,
                            params: callable
                                .params
                                .iter()
                                .map(|param| hew_sir::SemAbiParam {
                                    ty: param.ty.clone(),
                                    passing: param.passing,
                                    caller_visible_projection: param.passing
                                        == SemParamPassing::BorrowMut,
                                })
                                .collect(),
                            return_ty: callable.return_ty.clone(),
                        },
                    )
                })
        })
        .map_err(PhysicalError::new)
}

pub(crate) fn actor_value_recipes(
    module: &SemModule,
    ids: &PhysicalGlueIds,
) -> Result<BTreeMap<ResolvedTy, PhysicalValueRecipe>, PhysicalError> {
    let mut types = Vec::new();
    for callable in &module.callables {
        if matches!(
            callable.instance,
            hew_sir::CallableInstance::SupervisorMember { .. }
        ) {
            types.extend(
                callable
                    .signature
                    .params
                    .iter()
                    .skip(1)
                    .map(|p| p.ty.clone()),
            );
        }
    }
    for supervisor in &module.supervisors {
        types.extend(supervisor.config.iter().cloned());
    }
    for actor in &module.actors {
        types.push(actor.state_ty.clone());
        if let Some(init) = actor.init {
            types.extend(
                module.callables[init.0 as usize]
                    .signature
                    .params
                    .iter()
                    .skip(1)
                    .map(|param| param.ty.clone()),
            );
        }
        // A rejected completion returns its addressed target with the request.
        // Include the exact handle/role instances already admitted by SIR.
        types.extend(
            module
                .type_facts
                .keys()
                .filter(|key| actor.admits_target(&key.0))
                .map(|key| key.0.clone()),
        );
        types.extend(actor.fields.iter().map(|field| field.ty.clone()));
        for handler in &actor.handlers {
            if let Some(codec) = &handler.codec {
                for plan in codec.params.iter().chain(codec.reply.iter()) {
                    plan.visit_types(&mut |ty| types.push(ty.clone()));
                }
            }
            types.extend(handler.params.iter().cloned());
            types.push(handler.return_ty.clone());
        }
    }
    // Waiting requests retain their typed payload until admission.
    types.extend(module.functions.iter().flat_map(|function| {
        function
            .blocks
            .iter()
            .filter_map(|block| match &block.terminator {
                SemTerminator::ActorCall {
                    operation: ActorOperation::Submit { message_ty, .. },
                    ..
                } => Some(message_ty.clone()),
                SemTerminator::ActorCall {
                    operation:
                        ActorOperation::StreamStart { actor, message, .. }
                        | ActorOperation::TimerSchedule { actor, message, .. },
                    ..
                } => module
                    .actor(*actor)
                    .and_then(|actor| {
                        actor
                            .handlers
                            .iter()
                            .find(|handler| handler.message_id == *message)
                    })
                    .map(|handler| ResolvedTy::Tuple(handler.params.clone())),
                _ => None,
            })
    }));
    types
        .iter()
        .map(|ty| physical_value_recipe(module, ids, ty).map(|recipe| (ty.clone(), recipe)))
        .collect::<Result<_, _>>()
}

pub(crate) fn physical_value_recipe(
    module: &SemModule,
    ids: &PhysicalGlueIds,
    ty: &ResolvedTy,
) -> Result<PhysicalValueRecipe, PhysicalError> {
    let facts = module
        .type_facts
        .get(&TypeInstanceKey(ty.clone()))
        .ok_or_else(|| {
            PhysicalError::new(format!(
                "physical field `{}` has no semantic type facts",
                ty.user_facing()
            ))
        })?;
    let own = OwnKind::of_class(facts.class);
    Ok(PhysicalValueRecipe {
        ty: ty.clone(),
        own,
        clone: clone_action_for_type(ty, facts.clone, ids)?,
        destroy: if own == OwnKind::Owned {
            destroy_action_for_type(ty, ids)
        } else {
            None
        },
    })
}
