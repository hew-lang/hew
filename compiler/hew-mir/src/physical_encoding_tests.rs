use super::*;
use encoding_fixture as fixture;

fn physical(semantic: &SemModule) -> PhysicalModule {
    let mut target = super::tests::target_for_inventory(semantic);
    for ty in physical_type_inventory(semantic).types() {
        if is_encoding_value(ty) {
            target.insert_layout(
                ty.clone(),
                PhysicalLayout {
                    size: 8,
                    align: 8,
                    repr: PhysicalRepr::Pointer,
                },
            );
        }
    }
    for (ty, repr) in [
        (ResolvedTy::I32, PhysicalRepr::Integer { bits: 32 }),
        (ResolvedTy::U64, PhysicalRepr::Integer { bits: 64 }),
        (ResolvedTy::F64, PhysicalRepr::Float { bits: 64 }),
    ] {
        let bytes = if ty == ResolvedTy::I32 { 4 } else { 8 };
        target.insert_layout(
            ty,
            PhysicalLayout {
                size: bytes,
                align: u32::try_from(bytes).unwrap(),
                repr,
            },
        );
    }
    lower_physical_module(semantic, target)
        .unwrap()
        .into_unverified()
}

#[test]
fn encoding_operations_lower_through_shared_ownership_contracts() {
    for family in hew_types::runtime_call::all_runtime_call_families()
        .into_iter()
        .filter(|family| matches!(family, RuntimeCallFamily::Encoding(_)))
    {
        physical(&fixture::operation(family));
    }
    physical(&fixture::copy());
    physical(&fixture::local_copy());
}

#[test]
fn encoding_recipes_reject_bitwise_copy_and_foreign_glue() {
    for action in [CloneAction::Bitwise, CloneAction::StringRetain] {
        let mut module = physical(&fixture::copy());
        let PhysicalOp::Clone { action: actual, .. } = &mut module.functions[0].blocks[0].ops[0]
        else {
            panic!("copy")
        };
        *actual = action;
        let error = verify_physical_module(&module).unwrap_err();
        assert!(error.message.contains("clone action"), "{error:?}");
    }
    let mut module = physical(&fixture::operation(RuntimeCallFamily::Encoding(
        EncodingOp::Type,
    )));
    let PhysicalOp::Destroy { action, .. } = &mut module.functions[0].blocks[1].ops[0] else {
        panic!("drop")
    };
    *action = DestroyAction::StringRelease;
    let error = verify_physical_module(&module).unwrap_err();
    assert!(error.message.contains("destroy action"), "{error:?}");
}

#[test]
fn encoding_calls_reject_scalar_contract_drift_even_at_equal_widths() {
    for (original, changed) in [
        (EncodingOp::FromInt, EncodingOp::FromU64),
        (EncodingOp::FromFloat, EncodingOp::FromInt),
        (EncodingOp::FromBool, EncodingOp::FromInt),
        (EncodingOp::GetInt, EncodingOp::GetU64),
        (EncodingOp::GetFloat, EncodingOp::GetInt),
    ] {
        let mut module = physical(&fixture::operation(RuntimeCallFamily::Encoding(original)));
        let PhysicalTerminator::RuntimeCall { action, .. } =
            &mut module.functions[0].blocks[0].terminator
        else {
            panic!("runtime call")
        };
        *action = PhysicalRuntimeAction::direct(RuntimeCallFamily::Encoding(changed));
        assert!(
            verify_physical_module(&module).is_err(),
            "{original:?} changed to {changed:?}"
        );
    }
}

#[test]
fn encoding_mutation_rejects_wrong_transfers_missing_receiver_result_and_failure_edges() {
    for op in [EncodingOp::ObjectSet, EncodingOp::ArrayPush] {
        let base = physical(&fixture::operation(RuntimeCallFamily::Encoding(op)));
        for mutation in 0..4 {
            let mut module = base.clone();
            let PhysicalTerminator::RuntimeCall {
                args,
                result,
                normal,
                failure,
                ..
            } = &mut module.functions[0].blocks[0].terminator
            else {
                panic!("runtime call")
            };
            match mutation {
                0 => {
                    let ArgumentTransfer::Move(source) = args[0] else {
                        panic!("receiver")
                    };
                    args.transfers_mut()[0] = ArgumentTransfer::Borrow(source);
                }
                1 => {
                    let last = args.transfers_mut().last_mut().unwrap();
                    let ArgumentTransfer::Move(source) = *last else {
                        panic!("child")
                    };
                    *last = ArgumentTransfer::Clone {
                        source,
                        action: CloneAction::Encoding,
                    };
                }
                2 => *result = None,
                3 => *failure = Some(normal.clone()),
                _ => unreachable!(),
            }
            assert!(
                verify_physical_module(&module).is_err(),
                "{op:?}, mutation {mutation}"
            );
        }
    }
}
