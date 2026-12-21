use super::*;

#[path = "../../hew-sir/tests/support/defer.rs"]
mod fixture;

fn module(nested: bool) -> PhysicalModule {
    let semantic = if nested {
        fixture::nested(true)
    } else {
        fixture::module(true)
    };
    lower_physical_module(&semantic, tests::target_for_inventory(&semantic))
        .unwrap()
        .into_unverified()
}

fn probe(module: &mut PhysicalModule) -> &mut PhysicalFunction {
    let callable = module
        .callables
        .iter()
        .find(|c| module.defs.path(c.declaration) == "probe")
        .unwrap()
        .id;
    module
        .functions
        .iter_mut()
        .find(|f| f.callable == callable)
        .unwrap()
}

fn block(function: &mut PhysicalFunction, id: u32) -> &mut PhysicalBlock {
    function
        .blocks
        .iter_mut()
        .find(|b| b.id == BlockId(id))
        .unwrap()
}

fn refuses(module: &PhysicalModule, expected: &str) {
    let error = verify_physical_module(module).unwrap_err();
    assert!(
        error.to_string().contains(expected),
        "expected {expected:?}: {error}"
    );
}

#[test]
fn physical_defer_verifies_optional_parks_and_rejects_reuse_and_skipped_actions() {
    let mut nested = module(true);
    for body in &mut probe(&mut nested).blocks {
        match &mut body.terminator {
            PhysicalTerminator::EnterDefer {
                defer: Some(DeferId(3)),
                park,
                ..
            }
            | PhysicalTerminator::FinishDefer {
                defer: Some(DeferId(3)),
                park,
                ..
            } => *park = FaultParkId(0),
            _ => {}
        }
    }
    refuses(&nested, "would overwrite a live park");

    let mut wrong = module(false);
    let PhysicalTerminator::FinishDefer { park, .. } = &mut block(probe(&mut wrong), 7).terminator
    else {
        unreachable!()
    };
    *park = FaultParkId(1);
    refuses(&wrong, "finishes the wrong park");

    let mut skipped = module(false);
    let next = match &block(probe(&mut skipped), 11).terminator {
        PhysicalTerminator::FinishDefer { next, .. } => next.clone(),
        _ => unreachable!(),
    };
    let PhysicalTerminator::FinishDefer {
        next: skipped_next, ..
    } = &mut block(probe(&mut skipped), 7).terminator
    else {
        unreachable!()
    };
    *skipped_next = next;
    refuses(&skipped, "trap-only cleanup lost its fault exit cause");
}

#[test]
fn physical_defer_preserves_final_storage_cleanup_and_checked_fault_origin() {
    let mut local = module(true);
    block(probe(&mut local), 18).ops.pop();
    refuses(&local, "function exit leaves local storage active");

    let mut origin = module(false);
    let PhysicalTerminator::CheckedRaiseFault { kind, .. } =
        &mut block(probe(&mut origin), 15).terminator
    else {
        unreachable!()
    };
    *kind = TrapKind::DivideByZero;
    refuses(&origin, "producing failure edge");
}

#[test]
fn physical_defer_rejects_fault_loops_and_ordinary_return_after_fault() {
    let mut stuck = module(false);
    let function = probe(&mut stuck);
    let mut edge = match &block(function, 7).terminator {
        PhysicalTerminator::FinishDefer { next, .. } => next.clone(),
        _ => unreachable!(),
    };
    edge.target = BlockId(16);
    function.blocks.push(PhysicalBlock {
        id: BlockId(16),
        arguments: vec![],
        ops: vec![],
        terminator: PhysicalTerminator::Goto(edge.clone()),
    });
    let PhysicalTerminator::Call { unwind, .. } = &mut block(function, 5).terminator else {
        unreachable!()
    };
    *unwind = Some(edge);
    refuses(&stuck, "call failure bypasses bounded cleanup");

    let mut returned = module(false);
    let function = probe(&mut returned);
    let result = function
        .storage
        .iter()
        .find(|slot| slot.origin == StorageOrigin::Value(hew_sir::ValueId(10)))
        .unwrap()
        .id;
    block(function, 14).terminator = PhysicalTerminator::Return {
        value: Some(ReturnTransfer::Borrow(result)),
    };
    refuses(&returned, "cleanup");
}

#[test]
fn physical_defer_call_failure_drains_without_assignment() {
    // A failed call's way out of a deferred body releases values and returns
    // a handed-back receiver to its seat. An assignment there is refused.
    let detour = |assign: bool| {
        let mut detoured = module(false);
        let function = probe(&mut detoured);
        let ops = block(function, 5)
            .ops
            .iter()
            .filter(|op| assign && matches!(op, PhysicalOp::Assign { .. }))
            .cloned()
            .collect();
        let PhysicalTerminator::Call { unwind, .. } = &mut block(function, 5).terminator else {
            unreachable!()
        };
        let unwind = unwind.as_mut().unwrap();
        let finish = unwind.clone();
        unwind.target = BlockId(16);
        function.blocks.push(PhysicalBlock {
            id: BlockId(16),
            arguments: vec![],
            ops,
            terminator: PhysicalTerminator::Goto(finish),
        });
        detoured
    };
    verify_physical_module(&detour(false)).unwrap();
    refuses(&detour(true), "call failure bypasses bounded cleanup");
}

#[test]
fn physical_defer_preserves_failed_result_absence() {
    let mut failed = module(false);
    let function = probe(&mut failed);
    let result = function
        .storage
        .iter()
        .find(|slot| slot.origin == StorageOrigin::Value(hew_sir::ValueId(16)))
        .unwrap()
        .id;
    let value = function
        .storage
        .iter()
        .find(|slot| slot.origin == StorageOrigin::Value(hew_sir::ValueId(17)))
        .unwrap()
        .id;
    block(function, 9).ops[0] = PhysicalOp::Transfer {
        dest: value,
        source: result,
    };
    // Block 9 joins the success and failure paths, so the read is reported
    // against the joined state.
    refuses(&failed, "not initialized on every path");
}

#[test]
fn physical_defer_keeps_the_parked_linear_cleanup_cause() {
    use hew_sir::{BoundaryDecision, SemOpKind, SemTerminator, ValueId};
    let mut semantic = local_fixture::module(local_fixture::Case::LinearTrap);
    semantic
        .string_literals
        .insert(hew_sir::StringLiteralId(0), "body".into());
    let function = local_fixture::probe(&mut semantic);
    function.blocks = vec![
        fixture::block(
            0,
            vec![
                local_fixture::alloc(),
                local_fixture::init(0),
                fixture::op(SemOpKind::RegisterDefer {
                    defer: DeferId(0),
                    scope: DeferScopeId(0),
                    dependencies: vec![hew_sir::PlaceId(0)],
                }),
                fixture::value(
                    SemOpKind::ConstStr(hew_sir::StringLiteralId(0)),
                    2,
                    ResolvedTy::String,
                    OwnKind::Owned,
                ),
            ],
            SemTerminator::Panic {
                message: fixture::boundary(ValueId(2), BoundaryDecision::Borrow),
                assertion: None,
                cleanup: fixture::edge(1),
            },
        ),
        fixture::block(
            1,
            vec![local_fixture::destroy(2)],
            SemTerminator::EnterDefer {
                defer: Some(DeferId(0)),
                park: FaultParkId(0),
                body: fixture::edge(2),
            },
        ),
        fixture::block(
            2,
            vec![local_fixture::end()],
            SemTerminator::FinishDefer {
                defer: Some(DeferId(0)),
                park: FaultParkId(0),
                next: fixture::edge(3),
            },
        ),
        fixture::block(
            3,
            vec![],
            SemTerminator::CleanupDispatch {
                normal: fixture::edge(4),
                fault: fixture::edge(5),
            },
        ),
        fixture::block(4, vec![], local_fixture::done()),
        fixture::block(5, vec![], SemTerminator::ResumeUnwind { handback: None }),
    ];
    fixture::normalize(&mut semantic);
    let mut physical = lower_physical_module(&semantic, tests::target_for_inventory(&semantic))
        .unwrap()
        .into_unverified();
    let function = probe(&mut physical);
    let PhysicalTerminator::Panic { cleanup, .. } = block(function, 0).terminator.clone() else {
        unreachable!()
    };
    block(function, 0).terminator = PhysicalTerminator::Goto(cleanup);
    block(function, 0).ops.pop();
    block(function, 1).ops.clear();
    refuses(&physical, "trap-only cleanup lost its fault exit cause");
}

fn handback() -> PhysicalModule {
    let semantic = fixture::handback();
    lower_physical_module(&semantic, tests::target_for_inventory(&semantic))
        .unwrap()
        .into_unverified()
}

#[test]
fn physical_defer_verifies_a_compiler_made_park_around_a_failing_body() {
    let parked = handback();
    verify_physical_module(&parked).unwrap();

    let mut wrong = handback();
    let finish = probe(&mut wrong)
        .blocks
        .iter_mut()
        .find(|b| {
            matches!(
                b.terminator,
                PhysicalTerminator::FinishDefer { defer: None, .. }
            )
        })
        .unwrap();
    let PhysicalTerminator::FinishDefer { park, .. } = &mut finish.terminator else {
        unreachable!()
    };
    *park = FaultParkId(1);
    refuses(&wrong, "finishes the wrong park");

    let mut escaping = handback();
    let function = probe(&mut escaping);
    let body = function
        .blocks
        .iter()
        .find_map(|b| match &b.terminator {
            PhysicalTerminator::EnterDefer {
                defer: None, body, ..
            } => Some(body.target),
            _ => None,
        })
        .unwrap();
    block(function, body.0).terminator = PhysicalTerminator::PropagateFault { handback: None };
    refuses(&escaping, "physical defer body escapes its matching finish");
}

#[test]
fn physical_defer_rejects_an_unproved_nonwaiting_call() {
    let mut physical = module(false);
    let PhysicalTerminator::Call {
        nonwaiting_application,
        ..
    } = &mut block(probe(&mut physical), 5).terminator
    else {
        unreachable!()
    };
    *nonwaiting_application = true;
    refuses(&physical, "nonwaiting application differs");
}

#[test]
fn physical_defer_refuses_waits_even_when_their_edges_stay_in_the_region() {
    use hew_types::runtime_call::{AsyncIoOp, SemaphoreOp, ServiceOp};

    let mut physical = module(false);
    let function = probe(&mut physical);
    let id = function.callable;
    let PhysicalTerminator::Call {
        unwind: Some(edge), ..
    } = block(function, 5).terminator.clone()
    else {
        unreachable!()
    };
    let result = StorageId(0);
    for wait in [
        PhysicalTerminator::NativeIo {
            operation: AsyncIoOp::StdinReadLine,
            args: vec![],
            result,
            normal: edge.clone(),
            cancel: edge.clone(),
            unwind: edge.clone(),
        },
        PhysicalTerminator::Offload {
            function: hew_sir::OffloadId(0),
            args: vec![],
            result: None,
            normal: edge.clone(),
            cancel: edge.clone(),
            unwind: edge.clone(),
        },
        PhysicalTerminator::SemaphoreAcquire {
            operation: SemaphoreOp::Acquire,
            args: vec![],
            result,
            normal: edge.clone(),
            cancel: edge.clone(),
            unwind: edge.clone(),
        },
        PhysicalTerminator::ServiceAcquire {
            actor: ActorId(0),
            operation: ServiceOp::Lookup,
            args: vec![],
            result,
            normal: edge.clone(),
            cancel: edge.clone(),
            unwind: edge.clone(),
        },
        PhysicalTerminator::ActorCall {
            operation: ActorOperation::AwaitStopped(LifecycleTarget::Actor(ActorId(0)), false),
            args: vec![],
            result: None,
            normal: edge.clone(),
            unwind: Some(edge),
        },
    ] {
        block(probe(&mut physical), 5).terminator = wait;
        let function = physical
            .functions
            .iter()
            .find(|f| f.callable == id)
            .unwrap();
        let plan = defer::verify_regions(&physical, function).unwrap();
        let error = defer::verify_calls(&physical, function, &plan).unwrap_err();
        assert!(error.message.starts_with("physical defer"), "{error}");
    }
}

#[test]
fn physical_defer_binds_the_nonwaiting_proof_to_the_callback_operand() {
    let semantic = tests::lower_source(
        "fn apply(consume f: fn[clone](i64) -> i64) -> i64 { f(2) }
         fn main() { defer println(apply(|x| x + 1)); }",
    );
    let mut physical = lower_physical_module(&semantic, tests::target_for_inventory(&semantic))
        .expect("the synchronous callback is legal in defer")
        .into_unverified();
    let args = physical
        .functions
        .iter_mut()
        .flat_map(|f| &mut f.blocks)
        .find_map(|b| match &mut b.terminator {
            PhysicalTerminator::Call {
                nonwaiting_application: true,
                args,
                ..
            } => Some(args),
            _ => None,
        })
        .expect("checked callback application");
    args[0] = ArgumentTransfer::Borrow(StorageId(u32::MAX));
    refuses(&physical, "nonwaiting application differs");
}
