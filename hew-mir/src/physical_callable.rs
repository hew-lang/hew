//! Physical construction, receiver and capture-storage contracts.

use super::{
    param_carrier, semantic_type_facts, storage, ArgumentTransfer, BTreeSet, CallResult,
    CallUnwind, CallableId, ClosureId, FlowState, FunctionLowerer, InitState, OwnKind,
    ParamCarrier, PhysicalCallSignature, PhysicalClosure, PhysicalError, PhysicalFunction,
    PhysicalModule, PhysicalOp, PhysicalParam, PhysicalTerminator, ResolvedTy, SemParamPassing,
    SemTerminator, StorageId, StorageOrigin,
};
use hew_types::CallableCallMode;

fn closure(module: &PhysicalModule, id: ClosureId) -> Result<&PhysicalClosure, PhysicalError> {
    module
        .closures
        .get(id.0 as usize)
        .filter(|closure| closure.id == id)
        .ok_or_else(|| PhysicalError::new("unknown physical closure identity"))
}

pub(super) fn invocation_type(
    module: &PhysicalModule,
    ty: &ResolvedTy,
    specialization: Option<hew_sir::CallableSpecializationId>,
) -> Result<ResolvedTy, PhysicalError> {
    match specialization {
        Some(id) => ty
            .instantiate_callable(
                module
                    .callable_specializations
                    .get(id.0 as usize)
                    .ok_or_else(|| {
                        PhysicalError::new("callable specialization has no argument row")
                    })?,
            )
            .ok_or_else(|| PhysicalError::new("callable specialization disagrees with its scheme")),
        None if !matches!(ty, ResolvedTy::GenericCallable { .. }) => Ok(ty.clone()),
        None => Err(PhysicalError::new(
            "generic callable requires a concrete invocation entry",
        )),
    }
}

#[allow(
    clippy::too_many_lines,
    reason = "all prepared target kinds discharge the same exact invocation boundary"
)]
pub(super) fn verify_prepared_call(
    module: &PhysicalModule,
    function: &PhysicalFunction,
    callee: &super::PhysicalInvocationCallee,
    args: &[ArgumentTransfer],
) -> Result<ResolvedTy, PhysicalError> {
    let (params, result) = match callee {
        super::PhysicalInvocationCallee::Direct(id) => {
            let body = module
                .callables
                .get(id.0 as usize)
                .filter(|body| body.id == *id)
                .ok_or_else(|| PhysicalError::new("prepared call target is absent"))?;
            if body.failure_domain != hew_types::CallableFailureDomain::HewFault
                || body.receiver_handback
            {
                return Err(PhysicalError::new(
                    "prepared direct call lacks a uniform invocation ABI",
                ));
            }
            (
                body.params
                    .iter()
                    .map(|param| (param.ty.clone(), param.passing))
                    .collect::<Vec<_>>(),
                body.return_ty.clone(),
            )
        }
        super::PhysicalInvocationCallee::Mutable {
            target,
            receiver,
            update,
            recipe,
        } => {
            super::verify_value_recipe(module, recipe)?;
            let body = module
                .callables
                .get(target.0 as usize)
                .filter(|body| body.id == *target)
                .ok_or_else(|| PhysicalError::new("prepared mutable target is absent"))?;
            let ArgumentTransfer::BorrowMut(source) = receiver else {
                return Err(PhysicalError::new(
                    "prepared mutable receiver must be an exclusive loan",
                ));
            };
            let input = storage(function, *source)?;
            let Some(parameter) = body.params.first() else {
                return Err(PhysicalError::new(
                    "prepared mutable target lacks its receiver",
                ));
            };
            let ResolvedTy::Tuple(dual) = &body.return_ty else {
                return Err(PhysicalError::new(
                    "prepared mutable target lacks its dual result",
                ));
            };
            if !body.receiver_handback
                || input.ty != parameter.ty
                || recipe.ty != input.ty
                || dual.len() != 2
                || dual[1] != input.ty
                || (*update == hew_types::ReceiverUpdate::Staged
                    && module
                        .type_facts
                        .get(&hew_types::TypeInstanceKey(input.ty.clone()))
                        .is_none_or(|facts| facts.clone == hew_types::CloneKind::None))
            {
                return Err(PhysicalError::new(
                    "prepared mutable call differs from its receiver contract",
                ));
            }
            (
                body.params[1..]
                    .iter()
                    .map(|param| (param.ty.clone(), param.passing))
                    .collect(),
                dual[0].clone(),
            )
        }
        super::PhysicalInvocationCallee::Dyn {
            access,
            receiver,
            slot,
            method,
            signature,
            is_resumable,
        } => {
            verify_dyn_boundary(
                module,
                function,
                *receiver,
                *access,
                (*slot, *method),
                signature,
            )?;
            let source = match *receiver {
                ArgumentTransfer::Borrow(source)
                | ArgumentTransfer::BorrowMut(source)
                | ArgumentTransfer::Move(source)
                | ArgumentTransfer::Clone { source, .. } => source,
            };
            let input = storage(function, source)?;
            if module
                .vtables
                .iter()
                .filter(|table| table.dyn_ty == input.ty)
                .flat_map(|table| &table.slots)
                .any(|entry| entry.slot == *slot && entry.is_resumable != *is_resumable)
            {
                return Err(PhysicalError::new(
                    "prepared dispatch completion ABI differs from its slot",
                ));
            }
            (
                signature
                    .params
                    .iter()
                    .map(|param| (param.ty.clone(), param.passing))
                    .collect(),
                signature.return_ty.clone(),
            )
        }
        super::PhysicalInvocationCallee::Indirect {
            receiver,
            specialization,
        } => {
            let source = match receiver {
                ArgumentTransfer::Borrow(source)
                | ArgumentTransfer::BorrowMut(source)
                | ArgumentTransfer::Move(source) => *source,
                ArgumentTransfer::Clone { .. } => {
                    return Err(PhysicalError::new(
                        "prepared receiver must borrow or transfer",
                    ))
                }
            };
            let receiver_slot = storage(function, source)?;
            if !matches!(
                (expected_receiver(&receiver_slot.ty)?, receiver),
                (SemParamPassing::Borrow, ArgumentTransfer::Borrow(_))
                    | (SemParamPassing::BorrowMut, ArgumentTransfer::BorrowMut(_))
                    | (SemParamPassing::Consume, ArgumentTransfer::Move(_))
            ) || receiver_slot.own == OwnKind::None
            {
                return Err(PhysicalError::new(
                    "prepared receiver differs from its invocation capability",
                ));
            }
            let ty = invocation_type(module, &receiver_slot.ty, *specialization)?;
            let signature = hew_sir::callable_value_signature(&ty, &module.type_facts)
                .map_err(PhysicalError::new)?;
            (
                signature
                    .params
                    .into_iter()
                    .map(|param| (param.ty, param.passing))
                    .collect(),
                signature.return_ty,
            )
        }
    };
    if args.len() != params.len() {
        return Err(PhysicalError::new(
            "prepared argument count differs from its signature",
        ));
    }
    for (argument, (ty, passing)) in args.iter().zip(&params) {
        let source = match (passing, argument) {
            (SemParamPassing::ReadOnly, ArgumentTransfer::Clone { source, action }) => {
                let slot = storage(function, *source)?;
                super::verify_clone_action(module, &slot.ty, slot.own, *action)?;
                *source
            }
            (SemParamPassing::Borrow, ArgumentTransfer::Borrow(source))
            | (SemParamPassing::BorrowMut, ArgumentTransfer::BorrowMut(source)) => *source,
            (SemParamPassing::Consume, ArgumentTransfer::Move(source))
                if storage(function, *source)?.own == OwnKind::Owned =>
            {
                *source
            }
            _ => {
                return Err(PhysicalError::new(
                    "prepared argument transfer differs from its parameter",
                ))
            }
        };
        if storage(function, source)?.ty != *ty {
            return Err(PhysicalError::new(
                "prepared argument type differs from its parameter",
            ));
        }
    }
    Ok(result)
}

fn expected_receiver(ty: &ResolvedTy) -> Result<SemParamPassing, PhysicalError> {
    let (_, _, capabilities) = hew_sir::callable_parts(ty).map_err(PhysicalError::new)?;
    Ok(match capabilities.call {
        CallableCallMode::Read => SemParamPassing::Borrow,
        CallableCallMode::Var => SemParamPassing::BorrowMut,
        CallableCallMode::Once => SemParamPassing::Consume,
    })
}

pub(super) fn verify_closures(module: &PhysicalModule) -> Result<(), PhysicalError> {
    for (index, closure) in module.closures.iter().enumerate() {
        if usize::try_from(closure.id.0).ok() != Some(index) {
            return Err(PhysicalError::new(
                "physical closure has noncanonical identity",
            ));
        }
        for entry in &closure.entries {
            let invocation_ty = invocation_type(module, &closure.ty, entry.specialization)?;
            let body = module
                .callables
                .get(entry.body.0 as usize)
                .filter(|body| body.id == entry.body)
                .ok_or_else(|| PhysicalError::new("physical closure lacks its exact body"))?;
            let signature = hew_sir::callable_value_signature(&invocation_ty, &module.type_facts)
                .map_err(PhysicalError::new)?;
            let params = &signature.params;
            let ret = &signature.return_ty;
            if body.instance != hew_sir::CallableInstance::Closure(closure.id)
                || body.params.len() != params.len() + 1
                || &body.return_ty != ret
                || body.params[0].ty != closure.ty
                || body.params[0].passing != expected_receiver(&closure.ty)?
                || body.params[0].carrier != ParamCarrier::Indirect
                || body.params[1..]
                    .iter()
                    .map(|param| (&param.ty, param.passing))
                    .ne(params.iter().map(|param| (&param.ty, param.passing)))
                || !module
                    .environment_glue
                    .iter()
                    .any(|glue| glue.ty == closure.ty)
            {
                return Err(PhysicalError::new(
                    "physical closure body or environment disagrees with its contract",
                ));
            }
        }
    }
    Ok(())
}

pub(super) fn verify_capture_slots(
    module: &PhysicalModule,
    function: &PhysicalFunction,
) -> Result<(), PhysicalError> {
    let captures = function
        .storage
        .iter()
        .filter_map(|slot| match slot.origin {
            StorageOrigin::Capture { environment, field } => Some((slot, environment, field)),
            _ => None,
        })
        .collect::<Vec<_>>();
    let body = &module.callables[function.callable.0 as usize];
    let hew_sir::CallableInstance::Closure(id) = body.instance else {
        return if captures.is_empty() {
            Ok(())
        } else {
            Err(PhysicalError::new(
                "capture storage belongs to a non-closure body",
            ))
        };
    };
    let closure = closure(module, id)?;
    let ResolvedTy::Closure {
        captures: fields, ..
    } = closure.ty.callable_body()
    else {
        return Err(PhysicalError::new(
            "physical closure lacks concrete capture types",
        ));
    };
    if captures.len() != fields.len() {
        return Err(PhysicalError::new(
            "physical closure must address every canonical capture",
        ));
    }
    let mut seen = BTreeSet::new();
    for (slot, environment, field) in captures {
        if function.parameters.first() != Some(&environment)
            || fields.get(field as usize) != Some(&slot.ty)
            || slot.own != OwnKind::of_class(semantic_type_facts(module, &slot.ty)?.class)
            || !seen.insert(field)
        {
            return Err(PhysicalError::new(
                "physical capture differs from its canonical receiver field",
            ));
        }
    }
    Ok(())
}

pub(super) fn verify_function_make(
    module: &PhysicalModule,
    function: &PhysicalFunction,
    dest: StorageId,
    callee: CallableId,
) -> Result<(), PhysicalError> {
    let dest = storage(function, dest)?;
    let callee = module
        .callables
        .get(callee.0 as usize)
        .filter(|row| row.id == callee)
        .ok_or_else(|| PhysicalError::new("function value lacks its exact callable"))?;
    let ResolvedTy::Function { capabilities, .. } = &dest.ty else {
        return Err(PhysicalError::new(
            "function value requires a function carrier type",
        ));
    };
    let signature = hew_sir::callable_value_signature(&dest.ty, &module.type_facts)
        .map_err(PhysicalError::new)?;
    if dest.own != OwnKind::Owned
        || capabilities.call != CallableCallMode::Read
        || !capabilities.clone
        || callee
            .params
            .iter()
            .map(|param| (&param.ty, param.passing))
            .ne(signature
                .params
                .iter()
                .map(|param| (&param.ty, param.passing)))
        || callee.return_ty != signature.return_ty
        || matches!(callee.instance, hew_sir::CallableInstance::Closure(_))
    {
        return Err(PhysicalError::new(
            "function value differs from its exact source signature",
        ));
    }
    Ok(())
}

pub(super) fn verify_closure_make(
    module: &PhysicalModule,
    function: &PhysicalFunction,
    dest: StorageId,
    id: ClosureId,
    fields: &[StorageId],
) -> Result<(), PhysicalError> {
    let closure = closure(module, id)?;
    let dest = storage(function, dest)?;
    let ResolvedTy::Closure { captures, .. } = closure.ty.callable_body() else {
        return Err(PhysicalError::new(
            "closure construction has no capture type",
        ));
    };
    if dest.ty != closure.ty || dest.own != OwnKind::Owned || fields.len() != captures.len() {
        return Err(PhysicalError::new(
            "closure construction differs from its exact environment",
        ));
    }
    let mut owned = BTreeSet::new();
    for (field, ty) in fields.iter().zip(captures) {
        let field = storage(function, *field)?;
        if &field.ty != ty
            || field.own != OwnKind::of_class(semantic_type_facts(module, ty)?.class)
            || (field.own == OwnKind::Owned && !owned.insert(field.id))
        {
            return Err(PhysicalError::new(
                "closure construction must transfer each exact capture owner once",
            ));
        }
    }
    Ok(())
}

#[allow(
    clippy::too_many_arguments,
    reason = "verifies the fields of one indirect-call terminator"
)]
pub(super) fn verify_indirect_call(
    module: &PhysicalModule,
    function: &PhysicalFunction,
    callee: ArgumentTransfer,
    targets: &hew_sir::CallableTargets,
    specialization: Option<hew_sir::CallableSpecializationId>,
    signature: &PhysicalCallSignature,
    args: &[ArgumentTransfer],
    result: Option<StorageId>,
) -> Result<(), PhysicalError> {
    if signature.failure_domain != hew_types::CallableFailureDomain::HewFault {
        return Err(PhysicalError::new(
            "indirect Hew calls require the recoverable fault ABI",
        ));
    }
    if !targets.may_be_unknown && targets.known.is_empty() {
        return Err(PhysicalError::new("closed indirect call has no target"));
    }
    for id in &targets.known {
        let target = module
            .callables
            .get(id.0 as usize)
            .filter(|target| target.id == *id)
            .ok_or_else(|| PhysicalError::new("indirect call names an absent target"))?;
        let receiver = usize::from(matches!(
            target.instance,
            hew_sir::CallableInstance::Closure(_)
        ));
        if target.params.get(receiver..) != Some(signature.params.as_slice())
            || target.return_ty != signature.return_ty
        {
            return Err(PhysicalError::new(
                "indirect target disagrees with its invocation signature",
            ));
        }
    }

    let source = match callee {
        ArgumentTransfer::Borrow(source)
        | ArgumentTransfer::BorrowMut(source)
        | ArgumentTransfer::Move(source) => source,
        ArgumentTransfer::Clone { .. } => {
            return Err(PhysicalError::new(
                "indirect receiver requires an explicit borrow or transfer",
            ))
        }
    };
    let receiver = storage(function, source)?;
    let expected = expected_receiver(&receiver.ty)?;
    if !matches!(
        (expected, callee),
        (SemParamPassing::Borrow, ArgumentTransfer::Borrow(_))
            | (SemParamPassing::BorrowMut, ArgumentTransfer::BorrowMut(_))
            | (SemParamPassing::Consume, ArgumentTransfer::Move(_))
    ) || receiver.own == OwnKind::None
        || (expected == SemParamPassing::Consume && receiver.own != OwnKind::Owned)
    {
        return Err(PhysicalError::new(
            "indirect receiver transfer differs from its invocation capability",
        ));
    }
    let invocation_ty = invocation_type(module, &receiver.ty, specialization)?;
    let semantic = hew_sir::callable_value_signature(&invocation_ty, &module.type_facts)
        .map_err(PhysicalError::new)?;
    if signature.return_ty != semantic.return_ty
        || signature.params.len() != semantic.params.len()
        || args.len() != signature.params.len()
    {
        return Err(PhysicalError::new(
            "indirect signature differs from its exact callable type",
        ));
    }
    signature.return_layout(&module.target)?;
    for ((param, semantic), arg) in signature.params.iter().zip(&semantic.params).zip(args) {
        let source = match (param.passing, *arg) {
            (SemParamPassing::ReadOnly, ArgumentTransfer::Clone { source, action }) => {
                let slot = storage(function, source)?;
                super::verify_clone_action(module, &slot.ty, slot.own, action)?;
                source
            }
            (SemParamPassing::Borrow, ArgumentTransfer::Borrow(source))
            | (SemParamPassing::BorrowMut, ArgumentTransfer::BorrowMut(source))
            | (SemParamPassing::Consume, ArgumentTransfer::Move(source)) => source,
            _ => {
                return Err(PhysicalError::new(
                    "indirect user argument has an incompatible transfer",
                ));
            }
        };
        verify_argument(module, function, param, semantic, source)?;
    }
    match (result, &signature.return_ty) {
        (None, ResolvedTy::Unit | ResolvedTy::Never) => {}
        (Some(id), ty)
            if storage(function, id)?.ty == *ty
                && !matches!(ty, ResolvedTy::Unit | ResolvedTy::Never)
                && storage(function, id)?.own
                    == OwnKind::of_class(semantic_type_facts(module, ty)?.class) => {}
        _ => {
            return Err(PhysicalError::new(
                "indirect result-out differs from its signature",
            ))
        }
    }
    Ok(())
}

fn verify_argument(
    module: &PhysicalModule,
    function: &PhysicalFunction,
    param: &PhysicalParam,
    semantic: &hew_sir::SemAbiParam,
    source: StorageId,
) -> Result<(), PhysicalError> {
    let layout = module.target.row(&param.ty)?;
    let expected_carrier = param_carrier(semantic.passing, layout);
    if param.ty != semantic.ty
        || param.passing != semantic.passing
        || param.carrier != expected_carrier
        || storage(function, source)?.ty != param.ty
    {
        return Err(PhysicalError::new(
            "indirect argument differs from its exact ABI",
        ));
    }
    Ok(())
}

pub(super) fn invalidate_captures(
    borrows: &super::BorrowDependents,
    state: &mut FlowState,
    environment: StorageId,
) {
    for slot in borrows.captures_of(environment) {
        state.slots[slot.0 as usize] = InitState::Uninitialized;
    }
}

pub(super) fn verify_capture_return(
    function: &PhysicalFunction,
    borrows: &super::BorrowDependents,
    state: &FlowState,
) -> Result<(), PhysicalError> {
    for slot in borrows.capture_slots() {
        if let StorageOrigin::Capture { environment, .. } = storage(function, *slot)?.origin {
            if storage(function, environment)?.own == OwnKind::Guaranteed
                && state.slots[slot.0 as usize] != InitState::Initialized
            {
                return Err(PhysicalError::new(
                    "borrowed closure return must restore every capture",
                ));
            }
        }
    }
    Ok(())
}

/// Realize one semantic signature's argument ABI against `target`.
pub(super) fn call_params_for_target(
    target: &super::PhysicalTarget,
    signature: &hew_sir::SemSignature,
) -> Result<Vec<PhysicalParam>, PhysicalError> {
    signature
        .params
        .iter()
        .map(|param| {
            let layout = target.row(&param.ty)?;
            Ok(PhysicalParam {
                ty: param.ty.clone(),
                passing: param.passing,
                carrier: param_carrier(param.passing, layout),
            })
        })
        .collect()
}

impl FunctionLowerer<'_> {
    /// Realize one semantic signature's argument ABI.
    pub(super) fn call_params(
        &self,
        signature: &hew_sir::SemSignature,
    ) -> Result<Vec<PhysicalParam>, PhysicalError> {
        call_params_for_target(self.target, signature)
    }

    pub(super) fn dyn_receiver(
        &self,
        receiver: &hew_sir::BoundaryOperand,
    ) -> Result<(ArgumentTransfer, super::DynAccess), PhysicalError> {
        let transfer = self.argument_transfer(receiver.operand.value, receiver.decision)?;
        let source = self.value(receiver.operand.value)?;
        let access = super::DynAccess::for_receiver(&self.storage[source.0 as usize].ty, transfer);
        Ok((transfer, access))
    }

    /// Realize a vtable dispatch: the receiver rides a pointer into the
    /// erased box, and the rest of the ABI is the slot's own signature.
    pub(super) fn lower_dyn_call(
        &self,
        call: &SemTerminator,
    ) -> Result<PhysicalTerminator, PhysicalError> {
        let SemTerminator::DynCall {
            receiver,
            slot,
            method,
            effect,
            signature,
            args,
            result,
            normal,
            unwind,
            ..
        } = call
        else {
            unreachable!()
        };
        let (receiver, access) = self.dyn_receiver(receiver)?;
        Ok(PhysicalTerminator::DynCall {
            nonwaiting_application: *effect == hew_types::check::SlotEffect::Plain
                && signature.has_transparent_callback(),
            is_resumable: self.resumable_methods.contains(method),
            receiver,
            access,
            word: crate::physical::VTABLE_PREFIX_WORDS + *slot,
            method: *method,
            signature: {
                let sig = PhysicalCallSignature {
                    failure_domain: signature.failure_domain,
                    params: self.call_params(signature)?,
                    return_ty: signature.return_ty.clone(),
                };
                sig.return_layout(self.target)?;
                sig
            },
            args: self.argument_transfers(args)?,
            result: match result {
                CallResult::Unit | CallResult::Never => None,
                CallResult::Value(value) => Some(self.value(value.id)?),
            },
            normal: normal
                .as_ref()
                .map(|edge| self.lower_edge(edge))
                .transpose()?,
            unwind: match unwind {
                CallUnwind::NotApplicable => None,
                CallUnwind::Cleanup(edge) => Some(self.lower_edge(edge)?),
            },
        })
    }

    pub(super) fn lower_indirect_call(
        &self,
        call: &SemTerminator,
    ) -> Result<PhysicalTerminator, PhysicalError> {
        let SemTerminator::IndirectCall {
            targets,
            specialization,
            callee,
            signature,
            args,
            result,
            normal,
            unwind,
            ..
        } = call
        else {
            unreachable!()
        };

        let params = self.call_params(signature)?;
        Ok(PhysicalTerminator::IndirectCall {
            targets: targets.clone(),
            specialization: *specialization,
            callee: self.argument_transfer(callee.operand.value, callee.decision)?,
            signature: {
                let sig = PhysicalCallSignature {
                    failure_domain: signature.failure_domain,
                    params,
                    return_ty: signature.return_ty.clone(),
                };
                sig.return_layout(self.target)?;
                sig
            },
            args: self.argument_transfers(args)?,
            result: match result {
                CallResult::Unit | CallResult::Never => None,
                CallResult::Value(value) => Some(self.value(value.id)?),
            },
            normal: normal
                .as_ref()
                .map(|edge| self.lower_edge(edge))
                .transpose()?,
            unwind: match unwind {
                CallUnwind::NotApplicable => None,
                CallUnwind::Cleanup(edge) => Some(self.lower_edge(edge)?),
            },
        })
    }
}

pub(super) fn verify_callable_coerce(
    module: &PhysicalModule,
    function: &PhysicalFunction,
    dest: StorageId,
    source: StorageId,
    specialization: Option<hew_sir::CallableSpecializationId>,
) -> Result<(), PhysicalError> {
    let source = storage(function, source)?;
    let dest = storage(function, dest)?;
    if source.own != OwnKind::Owned || dest.own != OwnKind::Owned {
        return Err(PhysicalError::new(
            "callable coercion must transfer an owned carrier",
        ));
    }
    let selected = specialization
        .map(|id| invocation_type(module, &source.ty, Some(id)))
        .transpose()?;
    hew_sir::verify_callable_coercion(
        selected.as_ref().unwrap_or(&source.ty),
        &dest.ty,
        &module.type_facts,
    )
    .map_err(PhysicalError::new)?;

    Ok(())
}

/// The erasure's storage agrees with the table it names on both sides.
fn verify_dyn_make(
    module: &PhysicalModule,
    function: &PhysicalFunction,
    dest: StorageId,
    vtable: super::PhysicalVtableId,
    source: StorageId,
) -> Result<(), PhysicalError> {
    let table = module
        .vtables
        .get(vtable.0 as usize)
        .filter(|table| table.id == vtable)
        .ok_or_else(|| PhysicalError::new("erasure names no realized dispatch table"))?;
    let dest = storage(function, dest)?;
    let source = storage(function, source)?;
    if dest.ty != table.dyn_ty
        || dest.own != OwnKind::Owned
        || source.ty != table.concrete_ty
        || source.own
            != OwnKind::of_ty(&table.concrete_ty, &module.type_facts).map_err(PhysicalError::new)?
    {
        return Err(PhysicalError::new(
            "physical erasure disagrees with its dispatch table's types or ownership",
        ));
    }
    Ok(())
}

/// The erased dispatch boundary agrees with every table that reaches it.
/// With no realized table there is no erasure, so the call never executes.
pub(super) fn verify_dyn_call(
    module: &PhysicalModule,
    function: &PhysicalFunction,
    receiver: (ArgumentTransfer, super::DynAccess),
    selected_method: (u32, hew_types::DefId),
    signature: &PhysicalCallSignature,
    args: &[ArgumentTransfer],
    result: Option<StorageId>,
) -> Result<(), PhysicalError> {
    if signature.failure_domain != hew_types::CallableFailureDomain::HewFault {
        return Err(PhysicalError::new(
            "indirect Hew calls require the recoverable fault ABI",
        ));
    }

    verify_dyn_boundary(
        module,
        function,
        receiver.0,
        receiver.1,
        selected_method,
        signature,
    )?;
    if args.len() != signature.params.len() {
        return Err(PhysicalError::new(
            "physical dynamic dispatch argument count differs from its signature",
        ));
    }
    for param in &signature.params {
        let layout = module.target.row(&param.ty)?;
        if param.carrier != param_carrier(param.passing, layout) {
            return Err(PhysicalError::new(
                "physical dynamic dispatch parameter carrier differs from its ABI",
            ));
        }
    }
    match (result, signature.return_layout(&module.target)?) {
        (None, None) => Ok(()),
        (Some(result), Some(_)) => {
            let result = storage(function, result)?;
            if result.ty != signature.return_ty {
                return Err(PhysicalError::new(
                    "physical dynamic dispatch result differs from its signature",
                ));
            }
            Ok(())
        }
        _ => Err(PhysicalError::new(
            "physical dynamic dispatch result presence differs from its signature",
        )),
    }
}

fn verify_dyn_boundary(
    module: &PhysicalModule,
    function: &PhysicalFunction,
    receiver: ArgumentTransfer,
    access: super::DynAccess,
    selected_method: (u32, hew_types::DefId),
    signature: &PhysicalCallSignature,
) -> Result<(), PhysicalError> {
    if signature.failure_domain != hew_types::CallableFailureDomain::HewFault
        || matches!(receiver, ArgumentTransfer::Clone { .. })
    {
        return Err(PhysicalError::new(
            "dynamic dispatch requires its recoverable borrowed or consumed boundary",
        ));
    }
    let (slot, method) = selected_method;
    let source = match receiver {
        ArgumentTransfer::Borrow(id)
        | ArgumentTransfer::BorrowMut(id)
        | ArgumentTransfer::Move(id)
        | ArgumentTransfer::Clone { source: id, .. } => id,
    };
    let receiver_storage = storage(function, source)?;
    if super::DynAccess::for_receiver(&receiver_storage.ty, receiver) != access {
        return Err(PhysicalError::new(
            "dynamic dispatch access differs from its receiver ownership",
        ));
    }
    if !matches!(receiver_storage.ty, ResolvedTy::TraitObject { .. }) {
        return Err(PhysicalError::new(
            "physical dynamic dispatch requires a trait-object receiver",
        ));
    }
    for table in module
        .vtables
        .iter()
        .filter(|table| table.dyn_ty == receiver_storage.ty)
    {
        let published = table
            .slots
            .iter()
            .find(|published| published.slot == slot)
            .ok_or_else(|| {
                PhysicalError::new(format!(
                    "realized table for `{}` publishes no slot {slot}",
                    table.concrete_ty.user_facing()
                ))
            })?;
        if published.method != method {
            return Err(PhysicalError::new(format!(
                "physical dispatch of `{}` names slot {slot}, which `{}` fills with `{}`",
                module.defs.path(method),
                table.concrete_ty.user_facing(),
                module.defs.path(published.method)
            )));
        }
        if &published.signature != signature {
            return Err(PhysicalError::new(format!(
                "physical dispatch of slot {slot} differs from the ABI `{}` was erased under",
                table.concrete_ty.user_facing()
            )));
        }
        if !matches!(
            (published.receiver, receiver),
            (SemParamPassing::Borrow, ArgumentTransfer::Borrow(_))
                | (SemParamPassing::BorrowMut, ArgumentTransfer::BorrowMut(_))
                | (SemParamPassing::Consume, ArgumentTransfer::Move(_))
        ) {
            return Err(PhysicalError::new(
                "physical dynamic receiver differs from its erased boundary",
            ));
        }
    }
    Ok(())
}

pub(super) fn verify_operation(
    module: &PhysicalModule,
    function: &PhysicalFunction,
    operation: &PhysicalOp,
) -> Result<(), PhysicalError> {
    match operation {
        PhysicalOp::FunctionMake { dest, callee } => {
            verify_function_make(module, function, *dest, *callee)
        }
        PhysicalOp::ClosureMake {
            dest,
            closure,
            fields,
        } => verify_closure_make(module, function, *dest, *closure, fields),
        PhysicalOp::CallableCoerce {
            dest,
            source,
            specialization,
        } => verify_callable_coerce(module, function, *dest, *source, *specialization),
        PhysicalOp::DynMake {
            dest,
            vtable,
            source,
        } => verify_dyn_make(module, function, *dest, *vtable, *source),
        _ => unreachable!("only callable construction operations are dispatched"),
    }
}

#[cfg(test)]
mod carrier_proptests {
    use super::*;
    use crate::physical::{
        BlockId, PhysicalDebug, PhysicalFrameRootPlan, PhysicalLayout, PhysicalRepr,
        PhysicalStorage, PhysicalTarget, ReleaseEffects, ValueId,
    };
    use proptest::prelude::*;
    use std::collections::BTreeMap;

    fn arb_passing() -> impl Strategy<Value = SemParamPassing> {
        prop_oneof![
            Just(SemParamPassing::ReadOnly),
            Just(SemParamPassing::Borrow),
            Just(SemParamPassing::BorrowMut),
            Just(SemParamPassing::Consume),
        ]
    }

    fn arb_align() -> impl Strategy<Value = u32> {
        prop_oneof![Just(1_u32), Just(2), Just(4), Just(8), Just(16)]
    }

    fn arb_layout() -> impl Strategy<Value = PhysicalLayout> {
        let leaf = prop_oneof![
            Just(PhysicalLayout {
                size: 0,
                align: 1,
                repr: PhysicalRepr::Unit,
            }),
            prop_oneof![
                Just(1_u16),
                Just(8),
                Just(16),
                Just(32),
                Just(64),
                Just(128)
            ]
            .prop_map(|bits| {
                let bytes = u64::from(bits.div_ceil(8));
                let align = u32::try_from(bytes.min(8)).unwrap_or(8).next_power_of_two();
                PhysicalLayout {
                    size: bytes,
                    align,
                    repr: PhysicalRepr::Integer { bits },
                }
            },),
            prop_oneof![Just(32_u16), Just(64)].prop_map(|bits| {
                let bytes = u64::from(bits / 8);
                PhysicalLayout {
                    size: bytes,
                    align: u32::try_from(bytes).unwrap_or(8),
                    repr: PhysicalRepr::Float { bits },
                }
            }),
            prop_oneof![Just((4_u64, 4_u32)), Just((8_u64, 8_u32))].prop_map(|(size, align)| {
                PhysicalLayout {
                    size,
                    align,
                    repr: PhysicalRepr::Pointer,
                }
            }),
        ];
        leaf.prop_recursive(3, 16, 4, |inner| {
            prop_oneof![
                (inner.clone(), 0_u32..8).prop_map(|(element, len)| PhysicalLayout {
                    size: element.size.saturating_mul(u64::from(len)),
                    align: element.align,
                    repr: PhysicalRepr::Array {
                        element: Box::new(element),
                        len,
                    },
                }),
                (inner.clone(), 1_u32..8).prop_map(|(element, len)| PhysicalLayout {
                    size: element.size.saturating_mul(u64::from(len)),
                    align: element.align,
                    repr: PhysicalRepr::Vector {
                        element: Box::new(element),
                        len,
                    },
                }),
                (prop::collection::vec(inner, 0..5), arb_align()).prop_map(|(fields, align)| {
                    let max_align = fields.iter().map(|f| f.align).max().unwrap_or(1).max(align);
                    let size: u64 = fields.iter().map(|f| f.size).sum();
                    PhysicalLayout {
                        size,
                        align: max_align,
                        repr: PhysicalRepr::Struct(fields),
                    }
                }),
            ]
        })
    }

    fn distinct_ty(index: usize) -> ResolvedTy {
        ResolvedTy::Tuple(vec![ResolvedTy::Unit; index + 1])
    }

    fn flip_carrier(carrier: ParamCarrier) -> ParamCarrier {
        match carrier {
            ParamCarrier::Direct => ParamCarrier::Indirect,
            ParamCarrier::Indirect => ParamCarrier::Direct,
        }
    }

    fn minimal_module(target: PhysicalTarget) -> PhysicalModule {
        PhysicalModule {
            c_abi: hew_types::c_abi::SourceCAbi::default(),
            coverage: hew_sir::CoveragePlan::default(),
            actors: Vec::new(),
            supervisors: Vec::new(),
            actor_recipes: BTreeMap::new(),
            managed_types: BTreeMap::new(),
            resources: Vec::new(),
            value_capabilities: BTreeMap::new(),
            target,
            closures: Vec::new(),
            callable_specializations: Vec::new(),
            vtables: Vec::new(),
            offloads: Vec::new(),
            environment_glue: Vec::new(),
            aggregate_glue: Vec::new(),
            variant_glue: Vec::new(),
            vector_glue: Vec::new(),
            map_glue: Vec::new(),
            set_glue: Vec::new(),
            shared_glue: Vec::new(),
            structural_glue: Vec::new(),
            releases: ReleaseEffects::default(),
            type_facts: BTreeMap::new(),
            callables: Vec::new(),
            functions: Vec::new(),
            entry_callable: None,
            entry_exit_plan: None,
            test_entries: Vec::new(),
            string_literals: BTreeMap::new(),
            bytes_literals: BTreeMap::new(),
            regex_patterns: Vec::new(),
            debug: PhysicalDebug::default(),
            defs: std::sync::Arc::new(hew_types::DefTable::default()),
        }
    }

    proptest! {
        #[test]
        fn call_params_and_verifier_agree_on_carrier_and_reject_flipped(
            cases in prop::collection::vec((arb_passing(), arb_layout()), 1..6)
        ) {
            let mut target = PhysicalTarget::new("x86_64-unknown-linux-gnu", "e-m:e-p:64:64");
            let mut sem_params = Vec::with_capacity(cases.len());
            let mut storage = Vec::with_capacity(cases.len());
            for (index, (passing, layout)) in cases.into_iter().enumerate() {
                let ty = distinct_ty(index);
                target.insert_layout(ty.clone(), layout);
                sem_params.push(hew_sir::SemAbiParam {
                    ty: ty.clone(),
                    passing,
                    caller_visible_projection: passing == SemParamPassing::BorrowMut,
                });
                let id = u32::try_from(index).expect("proptest param index fits u32");
                storage.push(PhysicalStorage {
                    id: StorageId(id),
                    ty,
                    own: OwnKind::None,
                    origin: StorageOrigin::Value(ValueId(id)),
                    borrow_parent: None,
                });
            }
            let signature = hew_sir::SemSignature {
                failure_domain: hew_types::CallableFailureDomain::HewFault,
                params: sem_params,
                return_ty: ResolvedTy::Unit,
            };
            let lowered = call_params_for_target(&target, &signature)
                .expect("every parameter type has a target row");
            let module = minimal_module(target);
            let function = PhysicalFunction {
                callable: CallableId(0),
                entry: BlockId(0),
                parameters: Vec::new(),
                storage,
                place_storage: BTreeMap::new(),
                frame_roots: PhysicalFrameRootPlan::default(),
                blocks: Vec::new(),
            };
            for (index, (param, semantic)) in lowered.iter().zip(&signature.params).enumerate() {
                let source = StorageId(u32::try_from(index).expect("proptest index fits u32"));
                let row = module.layout(&param.ty).expect("target row exists");
                prop_assert_eq!(param.carrier, param_carrier(semantic.passing, row));
                prop_assert!(
                    verify_argument(&module, &function, param, semantic, source).is_ok(),
                    "verifier must accept lowered carrier for {semantic:?} with {row:?}"
                );
                let mut flipped = param.clone();
                flipped.carrier = flip_carrier(param.carrier);
                prop_assert!(
                    verify_argument(&module, &function, &flipped, semantic, source).is_err(),
                    "verifier must reject flipped carrier for {semantic:?} with {row:?}"
                );
            }
        }
    }

    #[test]
    fn missing_target_row_fails_closed_in_lowering_and_verification() {
        let target = PhysicalTarget::new("x86_64-unknown-linux-gnu", "e-m:e-p:64:64");
        let sem_param = hew_sir::SemAbiParam {
            ty: ResolvedTy::I64,
            passing: SemParamPassing::ReadOnly,
            caller_visible_projection: false,
        };
        let signature = hew_sir::SemSignature {
            failure_domain: hew_types::CallableFailureDomain::HewFault,
            params: vec![sem_param.clone()],
            return_ty: ResolvedTy::Unit,
        };
        assert!(call_params_for_target(&target, &signature).is_err());

        let module = minimal_module(target);
        let function = PhysicalFunction {
            callable: CallableId(0),
            entry: BlockId(0),
            parameters: Vec::new(),
            storage: vec![PhysicalStorage {
                id: StorageId(0),
                ty: ResolvedTy::I64,
                own: OwnKind::None,
                origin: StorageOrigin::Value(ValueId(0)),
                borrow_parent: None,
            }],
            place_storage: BTreeMap::new(),
            frame_roots: PhysicalFrameRootPlan::default(),
            blocks: Vec::new(),
        };
        let param = PhysicalParam {
            ty: ResolvedTy::I64,
            passing: SemParamPassing::ReadOnly,
            carrier: ParamCarrier::Direct,
        };
        assert!(verify_argument(&module, &function, &param, &sem_param, StorageId(0)).is_err());
    }
}
