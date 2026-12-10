use super::*;
use encoding_fixture::{op, operand};

fn stream_owner() -> (SemModule, ResolvedTy) {
    let ty = ResolvedTy::Named {
        args: vec![ResolvedTy::String],
        head: hew_types::TypeHead::Builtin(BuiltinType::Stream),
        is_opaque: false,
    };
    let mut module = encoding_fixture::skeleton(vec![ty.clone()], ResolvedTy::Unit);
    module
        .resources
        .insert(ty.clone(), hew_sir::ResourceRelease::Stream);
    module.release_effects = module.derive_release_effects();
    module.functions[0].blocks = vec![hew_sir::SemBlock {
        terminator_provenance: hew_sir::Provenance::Synthesized,
        id: BlockId(0),
        args: vec![],
        ops: vec![op(0, SemOpKind::DestroyValue { value: operand(0) }, vec![])],
        terminator: SemTerminator::CleanupDispatch {
            normal: hew_sir::Edge {
                target: BlockId(1),
                args: vec![],
            },
            fault: hew_sir::Edge {
                target: BlockId(2),
                args: vec![],
            },
        },
    }];
    for (id, terminator) in [
        (1, SemTerminator::Return { value: None }),
        (2, SemTerminator::ResumeUnwind { handback: None }),
    ] {
        module.functions[0].blocks.push(hew_sir::SemBlock {
            terminator_provenance: hew_sir::Provenance::Synthesized,
            id: BlockId(id),
            args: vec![],
            ops: vec![],
            terminator,
        });
    }
    (module, ty)
}

#[test]
fn resource_physical_recipe_requires_exact_release_pointer_and_no_copy() {
    let (semantic, ty) = stream_owner();
    let mut target = super::tests::target_for_inventory(&semantic);
    target.insert_layout(
        ty.clone(),
        PhysicalLayout {
            size: 8,
            align: 8,
            repr: PhysicalRepr::Pointer,
        },
    );
    let physical = lower_physical_module(&semantic, target)
        .unwrap()
        .into_unverified();
    assert!(matches!(
        physical.functions[0].blocks[0].ops[0],
        PhysicalOp::Destroy {
            action: DestroyAction::Resource(_),
            ..
        }
    ));
    assert!(verify_clone_action(&physical, &ty, OwnKind::Owned, CloneAction::Bitwise).is_err());
    assert!(
        verify_destroy_action(&physical, &ty, OwnKind::Owned, DestroyAction::StringRelease)
            .is_err()
    );
    assert!(verify_destroy_action(
        &physical,
        &ty,
        OwnKind::Owned,
        DestroyAction::Resource(PhysicalResourceId(1))
    )
    .is_err());
    for mutation in 0..3 {
        let mut changed = physical.clone();
        match mutation {
            0 => changed.resources.clear(),
            1 => changed.resources[0].ty = ResolvedTy::String,
            2 => changed.target.insert_layout(
                ty.clone(),
                PhysicalLayout {
                    size: 8,
                    align: 8,
                    repr: PhysicalRepr::Integer { bits: 64 },
                },
            ),
            _ => unreachable!(),
        }
        assert!(
            verify_physical_module(&changed).is_err(),
            "mutation {mutation}"
        );
    }
}

#[test]
fn release_projection_requires_a_checked_resource_row() {
    let (mut semantic, ty) = stream_owner();
    let target = super::tests::target_for_inventory(&semantic);
    let physical = lower_physical_module(&semantic, target).unwrap();
    semantic.release_effects.remove(&ty).unwrap();
    let error = ReleaseEffects::project(physical.module(), &semantic.release_effects).unwrap_err();
    assert!(error
        .to_string()
        .contains("has no checked SIR release effects"));
}
