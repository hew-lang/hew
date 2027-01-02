//! Realize the checked generator contracts without inventing ownership or frames.

use super::{
    call_successors, defer, physical_value_recipe, storage, verify_value_recipe, ArgumentTransfer,
    BlockId, BuiltinType, CallResult, ClosureId, FlowState, FunctionLowerer, PhysicalError,
    PhysicalFunction, PhysicalModule, PhysicalOp, PhysicalTerminator, ResolvedTy, SemOp,
    SemTerminator,
};

impl FunctionLowerer<'_> {
    pub(super) fn lower_generator_make(
        &self,
        operation: &SemOp,
        closure: ClosureId,
        callable: &hew_sir::Operand,
    ) -> Result<PhysicalOp, PhysicalError> {
        let dest = self.one_result(operation)?;
        let (yielded, returned) = hew_sir::generator_parts(&self.storage[dest.0 as usize].ty)
            .ok_or_else(|| PhysicalError::new("generator construction has no output contract"))?;
        Ok(PhysicalOp::GeneratorMake {
            callable_slot_bytes: hew_sir::managed_callable_carrier().bytes,
            closure,
            callable: self.value(callable.value)?,
            dest,
            yielded: physical_value_recipe(self.module, self.glue_ids, yielded)?,
            returned: physical_value_recipe(self.module, self.glue_ids, returned)?,
        })
    }

    pub(super) fn lower_generator_suspend(
        &self,
        terminator: &SemTerminator,
    ) -> Result<PhysicalTerminator, PhysicalError> {
        let SemTerminator::Suspend {
            kind,
            inputs,
            result,
            resumes,
            cancel,
            unwind,
        } = terminator
        else {
            unreachable!()
        };
        let normal = self.lower_edge(&resumes[0])?;
        Ok(match kind {
            hew_sir::SuspendKind::Yield => PhysicalTerminator::GeneratorYield {
                value: self.argument_transfers(inputs)?[0],
                normal,
                cancel: self.lower_edge(cancel)?,
                unwind: self.lower_edge(unwind)?,
            },
            hew_sir::SuspendKind::GeneratorNext { may_wait } => {
                let CallResult::Value(result) = result else {
                    return Err(PhysicalError::new(
                        "generator next requires its Option result",
                    ));
                };
                PhysicalTerminator::GeneratorNext {
                    may_wait: *may_wait,
                    generator: self.argument_transfers(inputs)?[0],
                    result: self.value(result.id)?,
                    normal,
                    cancel: self.lower_edge(cancel)?,
                    unwind: self.lower_edge(unwind)?,
                }
            }
            _ => unreachable!(),
        })
    }
}

pub(super) fn verify_coerce(
    module: &PhysicalModule,
    function: &PhysicalFunction,
    dest: super::StorageId,
    source: super::StorageId,
) -> Result<(), PhysicalError> {
    let source = storage(function, source)?;
    let dest = storage(function, dest)?;
    hew_sir::verify_generator_coercion(&source.ty, &dest.ty, &module.type_facts)
        .map_err(PhysicalError::new)?;
    if source.own != hew_sir::OwnKind::Owned || dest.own != hew_sir::OwnKind::Owned {
        return Err(PhysicalError::new(
            "generator coercion must transfer an owned carrier",
        ));
    }
    let (source_yield, source_return) =
        hew_sir::generator_parts(&source.ty).expect("verified generator");
    let (target_yield, target_return) =
        hew_sir::generator_parts(&dest.ty).expect("verified generator");
    for (source, target) in [
        (&source.ty, &dest.ty),
        (source_yield, target_yield),
        (source_return, target_return),
    ] {
        // A never-produced output has no value to transfer between layouts.
        if *source != ResolvedTy::Never
            && module.target.layout(source) != module.target.layout(target)
        {
            return Err(PhysicalError::new(
                "generator coercion changes an output carrier",
            ));
        }
    }
    Ok(())
}

pub(super) fn verify_make(
    module: &PhysicalModule,
    function: &PhysicalFunction,
    operation: &PhysicalOp,
) -> Result<(), PhysicalError> {
    let PhysicalOp::GeneratorMake {
        closure,
        callable,
        dest,
        yielded,
        returned,
        callable_slot_bytes,
    } = operation
    else {
        unreachable!()
    };
    if *callable_slot_bytes != hew_sir::managed_callable_carrier().bytes {
        return Err(PhysicalError::new(
            "generator callable slot disagrees with canonical managed storage",
        ));
    }
    let producer = module
        .closures
        .get(closure.0 as usize)
        .filter(|producer| producer.id == *closure)
        .ok_or_else(|| PhysicalError::new("generator has no producer descriptor"))?;
    let (params, output, capabilities) =
        hew_sir::callable_parts(&producer.ty).map_err(PhysicalError::new)?;
    if storage(function, *callable)?.ty != producer.ty
        || producer.generator_yield.as_ref() != Some(&yielded.ty)
        || output != &returned.ty
        || !params.is_empty()
        || capabilities.call != hew_types::CallableCallMode::Once
        || hew_sir::generator_parts(&storage(function, *dest)?.ty)
            != Some((&yielded.ty, &returned.ty))
    {
        return Err(PhysicalError::new(
            "generator construction changes its exact producer contract",
        ));
    }
    verify_value_recipe(module, yielded)?;
    verify_value_recipe(module, returned)
}

pub(super) fn verify_suspend(
    module: &PhysicalModule,
    function: &PhysicalFunction,
    terminator: &PhysicalTerminator,
) -> Result<(), PhysicalError> {
    match terminator {
        PhysicalTerminator::GeneratorYield { value, .. } => {
            let ArgumentTransfer::Move(value) = value else {
                return Err(PhysicalError::new(
                    "generator yield must transfer its value",
                ));
            };
            let producer = module
                .closures
                .iter()
                .find(|producer| {
                    producer
                        .entries
                        .iter()
                        .any(|entry| entry.body == function.callable)
                })
                .ok_or_else(|| PhysicalError::new("yield has no producer body"))?;
            if producer.generator_yield.as_ref() != Some(&storage(function, *value)?.ty) {
                return Err(PhysicalError::new("yield changes its producer output type"));
            }
        }
        PhysicalTerminator::GeneratorNext {
            generator, result, ..
        } => {
            let ArgumentTransfer::BorrowMut(generator) = generator else {
                return Err(PhysicalError::new(
                    "generator next requires an exclusive receiver",
                ));
            };
            let (yielded, _) = hew_sir::generator_parts(&storage(function, *generator)?.ty)
                .ok_or_else(|| PhysicalError::new("next has no generator receiver"))?;
            if storage(function, *result)?.ty
                != ResolvedTy::named_builtin(BuiltinType::Option, vec![yielded.clone()])
            {
                return Err(PhysicalError::new("generator next changes its output type"));
            }
        }
        _ => unreachable!(),
    }
    Ok(())
}

pub(super) fn successors(
    function: &PhysicalFunction,
    borrows: &super::BorrowDependents,
    terminator: &PhysicalTerminator,
    state: FlowState,
    block: BlockId,
) -> Result<Vec<(BlockId, FlowState)>, PhysicalError> {
    let (input, result, normal, cancel, unwind) = match terminator {
        PhysicalTerminator::GeneratorYield {
            value,
            normal,
            cancel,
            unwind,
        } => (*value, None, normal, cancel, unwind),
        PhysicalTerminator::GeneratorNext {
            generator,
            result,
            normal,
            cancel,
            unwind,
            ..
        } => (*generator, Some(*result), normal, cancel, unwind),
        _ => unreachable!(),
    };
    let mut successors = call_successors(
        function,
        borrows,
        &[input],
        result,
        Some(normal),
        Some(unwind),
        state.clone(),
        block,
    )?;
    let (_, mut cancelled) = call_successors(
        function,
        borrows,
        &[input],
        result,
        Some(normal),
        Some(cancel),
        state,
        block,
    )?
    .pop()
    .expect("cancellation successor");
    cancelled.exit = defer::CANCEL;
    successors.push((cancel.target, cancelled));
    Ok(successors)
}
