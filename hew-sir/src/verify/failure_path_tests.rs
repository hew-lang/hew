use super::FailurePaths;
use crate::{
    BlockId, CallResult, Edge, Operand, Provenance, SemBlock, SemTerminator, SuspendKind,
    TaskScopeId, TaskScopeJoinMode, TrapKind, ValueId,
};

fn edge(id: u32) -> Edge {
    Edge {
        target: BlockId(id),
        args: Vec::new(),
    }
}

fn block(id: u32, terminator: SemTerminator) -> SemBlock {
    SemBlock {
        id: BlockId(id),
        args: Vec::new(),
        ops: Vec::new(),
        terminator,
        terminator_provenance: Provenance::Synthesized,
    }
}

fn branch(left: u32, right: u32) -> SemTerminator {
    SemTerminator::Branch {
        condition: Operand { value: ValueId(0) },
        then_target: edge(left),
        else_target: edge(right),
    }
}

#[test]
fn shared_cleanup_proofs_keep_trap_kinds_distinct_and_reject_cycles() {
    let overflow = TrapKind::IntegerOverflow;
    let blocks = [
        block(0, branch(1, 2)),
        block(1, SemTerminator::Goto(edge(3))),
        block(2, SemTerminator::Goto(edge(3))),
        block(3, SemTerminator::Trap { kind: overflow }),
        block(4, branch(5, 0)),
        block(5, SemTerminator::Goto(edge(4))),
        block(6, branch(0, 4)),
    ];
    let blocks = blocks.iter().map(|b| (b.id, b)).collect();
    let mut paths = FailurePaths::new(&blocks);
    // Reject the cycle first. Its unexplored sibling is a valid diamond.
    assert!(!paths.matches_exit(&edge(4), Some(overflow)));
    assert!(paths.matches_exit(&edge(0), Some(overflow)));
    assert!(!paths.matches_exit(&edge(6), Some(overflow)));
    assert!(!paths.matches_exit(&edge(0), Some(TrapKind::DivideByZero)));
    assert!(!paths.matches_exit(&edge(0), None));
}

#[test]
fn fault_dispatch_checks_only_fault_and_join_requires_every_outcome() {
    let join = |resume, cancel, unwind| SemTerminator::Suspend {
        kind: SuspendKind::Join {
            scope: TaskScopeId(0),
            mode: TaskScopeJoinMode::PropagateFault,
        },
        inputs: Vec::new(),
        result: CallResult::Unit,
        resumes: vec![edge(resume)],
        cancel: edge(cancel),
        unwind: edge(unwind),
    };
    let blocks = [
        block(
            0,
            SemTerminator::CleanupDispatch {
                normal: edge(1),
                fault: edge(2),
            },
        ),
        block(1, SemTerminator::Return { value: None }),
        block(2, SemTerminator::ResumeUnwind { handback: None }),
        block(3, join(0, 0, 0)),
        block(4, join(5, 0, 0)),
        block(
            5,
            SemTerminator::Trap {
                kind: TrapKind::HeapExceeded,
            },
        ),
        block(6, join(0, 5, 0)),
        block(7, join(0, 0, 5)),
    ];
    let blocks = blocks.iter().map(|b| (b.id, b)).collect();
    let mut paths = FailurePaths::new(&blocks);
    assert!(paths.matches_exit(&edge(3), None));
    assert!(!paths.matches_exit(&edge(0), Some(TrapKind::HeapExceeded)));
    for id in [4, 6, 7] {
        assert!(!paths.matches_exit(&edge(id), None));
    }
}

#[test]
fn a_deep_cleanup_ladder_reaches_its_exit_without_native_recursion() {
    let depth = 16_384;
    let mut blocks: Vec<_> = (0..depth)
        .map(|id| block(id, SemTerminator::Goto(edge(id + 1))))
        .collect();
    blocks.push(block(depth, SemTerminator::ResumeUnwind { handback: None }));
    let blocks = blocks.iter().map(|b| (b.id, b)).collect();
    let mut paths = FailurePaths::new(&blocks);
    for id in 0..depth {
        assert!(paths.matches_exit(&edge(id), None));
    }
}

#[test]
fn a_defer_drain_admits_releases_and_the_receiver_writeback_only() {
    use crate::{
        AggregateShapeRef, DeferId, FaultParkId, OpId, OwnKind, PlaceId, SemOp, SemOpKind, ValueDef,
    };
    use hew_types::ResolvedTy;
    let op = |kind| SemOp {
        id: OpId(0),
        kind,
        results: Vec::new(),
        provenance: Provenance::Synthesized,
    };
    let drains = |ops: Vec<SemOp>| {
        let mut failed = block(0, SemTerminator::Goto(edge(1)));
        failed.ops = ops;
        let finish = block(
            1,
            SemTerminator::FinishDefer {
                defer: Some(DeferId(0)),
                park: FaultParkId(0),
                next: edge(2),
            },
        );
        let blocks = [failed, finish];
        let blocks = blocks.iter().map(|b| (b.id, b)).collect();
        super::defer_drain_suffix(BlockId(0), &blocks, &mut std::collections::BTreeSet::new())
    };
    let receiver = Operand { value: ValueId(1) };
    // A failed `var self` call rebuilds the owner around its handed-back
    // receiver and stores it into the seat; neither step can fail.
    let rebuilt = SemOp {
        results: vec![ValueDef {
            id: ValueId(2),
            ty: ResolvedTy::Tuple(vec![ResolvedTy::I64]),
            own: OwnKind::None,
        }],
        ..op(SemOpKind::AggregateMake {
            shape: AggregateShapeRef::Tuple,
            fields: vec![receiver.clone()],
        })
    };
    let stored = op(SemOpKind::StoreInit {
        place: PlaceId(0),
        value: Operand { value: ValueId(2) },
    });
    assert!(drains(vec![rebuilt, stored]));
    // An assignment releases the value it replaces, and a copy can run user
    // code: neither belongs on a failed call's way out of a deferred body.
    assert!(!drains(vec![op(SemOpKind::StoreAssign {
        place: PlaceId(0),
        value: receiver.clone(),
    })]));
    assert!(!drains(vec![op(SemOpKind::CopyValue { source: receiver })]));
}
