//! Vector slots refilled before anything else can happen.

use super::{
    defer, BTreeMap, BTreeSet, BlockId, PhysicalFunction, PhysicalOp, PhysicalRuntimeCarrier,
    PhysicalTerminator, PhysicalVectorOp,
};

/// The blocks that open a vector slot and the blocks that refill it, where
/// only moves lie between the two. Nothing can fail, wait or release there, so
/// the vector need not be left without the element it lent.
///
/// Writable paths close in the reverse order they open, so a refill always
/// belongs to the last slot opened.
#[must_use]
pub fn direct_refills(function: &PhysicalFunction) -> BTreeSet<BlockId> {
    let vector_op = |terminator: &PhysicalTerminator| match terminator {
        PhysicalTerminator::RuntimeCall { action, normal, .. } => match action.carrier {
            PhysicalRuntimeCarrier::Vector { operation, .. } => Some((operation, normal.target)),
            _ => None,
        },
        _ => None,
    };
    // The open slot of each refill that only follows moves.
    let mut refills = BTreeMap::new();
    for block in &function.blocks {
        // A failed open goes on to refill the slot that holds its vector.
        if let Some((PhysicalVectorOp::OpenSlot { .. }, target)) = vector_op(&block.terminator) {
            refills.insert(target, block.id);
        }
    }
    if refills.is_empty() {
        return BTreeSet::new();
    }
    for block in &function.blocks {
        let moves_then_refills = block.id != function.entry
            && matches!(
                vector_op(&block.terminator),
                Some((PhysicalVectorOp::RefillSlot, _))
            )
            && block.ops.iter().all(|op| {
                matches!(
                    op,
                    PhysicalOp::AggregateDestructure { .. }
                        | PhysicalOp::AggregateMake { .. }
                        | PhysicalOp::Transfer { .. }
                )
            });
        if !moves_then_refills {
            refills.remove(&block.id);
        }
    }
    for block in &function.blocks {
        for edge in defer::edges(&block.terminator) {
            if refills
                .get(&edge.target)
                .is_some_and(|open| *open != block.id)
            {
                refills.remove(&edge.target);
            }
        }
    }
    refills
        .into_iter()
        .flat_map(|(refill, open)| [open, refill])
        .collect()
}
