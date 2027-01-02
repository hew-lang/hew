//! A writable slot is an exclusive use of the detached receiver. Its
//! position and the map's original key have exactly the same lifetime.
use rustc_hash::{FxHashMap as HashMap, FxHashSet as HashSet};

use hew_types::{runtime_call::MapValueOp, DefTable, RuntimeCallFamily, WritableIndex};

use crate::{BlockId, CfgIndex, SemBlock, SemFunction, SemOpKind, SemTerminator, ValueId};

#[derive(Clone, Copy, PartialEq, Eq)]
struct Slot {
    refill: RuntimeCallFamily,
    receiver: ValueId,
    position: ValueId,
    key: Option<ValueId>,
}

fn opening(family: RuntimeCallFamily) -> Option<RuntimeCallFamily> {
    [
        WritableIndex::Vector,
        WritableIndex::Array,
        WritableIndex::Map,
    ]
    .into_iter()
    .filter_map(WritableIndex::slot)
    .find_map(|(open, refill)| (family == open).then_some(refill))
}

fn extract(
    block: &SemBlock,
    refill: RuntimeCallFamily,
    protected: &mut HashSet<ValueId>,
) -> Result<Slot, String> {
    let ([argument], [pair, payload, ..]) = (block.args.as_slice(), block.ops.as_slice()) else {
        return Err("slot open requires an immediate receiver and payload split".into());
    };
    let [receiver, entry] = pair.results.as_slice() else {
        return Err("slot open requires a receiver and payload".into());
    };
    if !matches!(&pair.kind, SemOpKind::Destructure { aggregate, .. } if aggregate.value == argument.value)
        || !matches!(&payload.kind, SemOpKind::Destructure { aggregate, .. } if aggregate.value == entry.id)
    {
        return Err("slot open must destructure the receiver and payload exactly once".into());
    }
    let (position, key) = match payload.results.as_slice() {
        [position, _] => (position.id, None),
        [position, key, _] => (position.id, Some(key.id)),
        _ => return Err("slot open requires a resolved position and element".into()),
    };
    protected.extend([argument.value, entry.id, receiver.id, position]);
    protected.extend(key);
    Ok(Slot {
        refill,
        receiver: receiver.id,
        position,
        key,
    })
}

/// Resolve the receiver's storage and the occupied branch from the
/// checked `(map, Option<(position, key, value)>)` result.
fn update_entry(split: &SemBlock) -> Option<(crate::PlaceId, &crate::SemVariantArm)> {
    let [argument] = split.args.as_slice() else {
        return None;
    };
    let pair = split.ops.iter().find(|op| {
        matches!(&op.kind, SemOpKind::Destructure { aggregate, .. } if aggregate.value == argument.value)
    })?;
    let [receiver, entry] = pair.results.as_slice() else {
        return None;
    };
    let place = split.ops.iter().find_map(|op| match &op.kind {
        SemOpKind::StoreInit { place, value } if value.value == receiver.id => Some(*place),
        _ => None,
    })?;
    let SemTerminator::SwitchVariant {
        scrutinee, arms, ..
    } = &split.terminator
    else {
        return None;
    };
    if scrutinee.value != entry.id {
        return None;
    }
    let present = arms.iter().find(|arm| arm.fields.len() == 1)?;
    Some((place, present))
}

/// In the sealed update body, a successful extraction leaves a valid map
/// without the key. Only the `Some` path that returns from the callback
/// owes a refill. Follow the moved payload through its local bindings and
/// normal edges, including the checked copies before last-use optimization.
fn update_refill(function: &SemFunction, cfg: &CfgIndex, target: BlockId) -> Option<BlockId> {
    #[derive(Clone, Copy, PartialEq, Eq)]
    enum Origin {
        Map,
        Entry,
        Position,
        Key,
        Previous,
    }
    let fields = [Origin::Position, Origin::Key, Origin::Previous];
    if cfg.predecessors_of(target).len() != 1 {
        return None;
    }
    let (place, present) = update_entry(&function.blocks[target.0 as usize])?;
    let mut edge = &present.target;
    let mut values = HashMap::from_iter([(present.fields[0].id, Origin::Entry)]);
    let mut places = HashMap::from_iter([(place, Origin::Map)]);
    let mut transferred = false;
    for _ in 0..function.blocks.len() {
        let block = &function.blocks[edge.target.0 as usize];
        if cfg.predecessors_of(block.id).len() != 1 {
            return None;
        }
        for (arg, operand) in block.args.iter().zip(&edge.args) {
            if let Some(&origin) = values.get(&operand.value) {
                values.insert(arg.value, origin);
            }
        }
        for op in block.operations() {
            let source = match &op.kind {
                SemOpKind::Move { source } => values.get(&source.value).copied(),
                SemOpKind::StoreInit { place, value } => {
                    if let Some(&origin) = values.get(&value.value) {
                        places.insert(*place, origin);
                    }
                    None
                }
                SemOpKind::LoadTake { place } => places.remove(place),
                SemOpKind::LoadCopy { place } => places
                    .get(place)
                    .copied()
                    .filter(|origin| *origin != Origin::Map),
                SemOpKind::TupleGet { tuple, index }
                    if values.get(&tuple.value) == Some(&Origin::Entry) =>
                {
                    fields.get(*index as usize).copied()
                }
                SemOpKind::Destructure { aggregate, .. }
                    if values.get(&aggregate.value) == Some(&Origin::Entry) =>
                {
                    for (result, origin) in op.results.iter().zip(fields) {
                        values.insert(result.id, origin);
                    }
                    None
                }
                _ => None,
            };
            if let Some(origin) = source {
                values.insert(op.results.first()?.id, origin);
            }
        }
        edge = match &block.terminator {
            // Releasing the temporary entry can itself fault, for example
            // when its value contains closures. Only successful cleanup
            // continues the update. A fault leaves the key absent.
            SemTerminator::Goto(normal)
            | SemTerminator::Materialize { normal, .. }
            | SemTerminator::CleanupDispatch { normal, .. } => normal,
            SemTerminator::IndirectCall {
                args,
                normal: Some(normal),
                ..
            } if !transferred
                && values.get(&args.first()?.operand.value) == Some(&Origin::Previous) =>
            {
                transferred = true;
                normal
            }
            SemTerminator::RtCall {
                family: RuntimeCallFamily::Map(MapValueOp::RefillSlot),
                args,
                ..
            } if transferred
                && [Origin::Map, Origin::Position, Origin::Key]
                    .iter()
                    .zip(args)
                    .all(|(origin, arg)| values.get(&arg.operand.value) == Some(origin)) =>
            {
                return Some(block.id)
            }
            _ => return None,
        };
    }
    None
}

pub(super) fn verify(
    defs: &DefTable,
    function: &SemFunction,
    cfg: &CfgIndex,
) -> Result<(), String> {
    let mut opens = HashMap::default();
    let mut protected = HashSet::default();
    let mut optional = None;
    let mut has_refill = false;
    for block in &function.blocks {
        let SemTerminator::RtCall { family, normal, .. } = &block.terminator else {
            continue;
        };
        has_refill |= family.is_slot_refill();
        if *family == RuntimeCallFamily::Map(MapValueOp::TryOpenSlot) {
            if optional.is_some()
                || defs
                    .module_for_path("std.builtins")
                    .is_none_or(|module| defs.module(function.declaration) != Some(module))
            {
                return Err("optional slot extraction requires the sealed map update body".into());
            }
            optional = Some(update_refill(function, cfg, normal.target).ok_or(
                "optional slot requires its original map, position and key after the callback",
            )?);
        }
        if let Some(refill) = opening(*family) {
            if cfg.predecessors_of(normal.target).len() != 1 {
                return Err("slot open continuation has an unrelated predecessor".into());
            }
            let target = &function.blocks[normal.target.0 as usize];
            opens.insert(normal.target, extract(target, refill, &mut protected)?);
        }
    }
    if opens.is_empty() && !has_refill && optional.is_none() {
        return Ok(());
    }
    // The stack crosses every edge, including a failed child open, a
    // suspended call's cancellation and a failing receiver handback.
    let mut incoming = HashMap::from_iter([(function.entry, Vec::new())]);
    for &id in cfg.rpo() {
        let block = &function.blocks[id.0 as usize];
        let mut stack = incoming[&id].clone();
        let skip = if let Some(slot) = opens.get(&id) {
            stack.push(*slot);
            2
        } else {
            0
        };
        if block
            .operations()
            .skip(skip)
            .flat_map(|op| super::uses_in_op(function, op))
            .any(|(value, _)| protected.contains(&value))
        {
            return Err(format!("bb{} observes a held slot before refill", id.0));
        }
        let mut allowed = 0;
        if let SemTerminator::RtCall { family, args, .. } = &block.terminator {
            if family.is_slot_refill() {
                if let Some(slot) = stack.pop() {
                    let expected = [slot.receiver, slot.position].into_iter().chain(slot.key);
                    allowed = 2 + usize::from(slot.key.is_some());
                    if *family != slot.refill
                        || !expected.eq(args.iter().take(allowed).map(|arg| arg.operand.value))
                    {
                        return Err("slot refill must return the original key and position to its held receiver".into());
                    }
                } else if optional != Some(id) {
                    return Err("slot refill has no matching open".into());
                }
            }
        }
        if super::uses_in_terminator(&block.terminator)
            .into_iter()
            .skip(allowed)
            .any(|(value, _)| protected.contains(&value))
        {
            return Err(format!("bb{} passes a held slot outside its refill", id.0));
        }
        let edges = cfg.successors_of(id);
        if edges.is_empty() && !stack.is_empty() {
            return Err("a function exit leaves an indexed slot open".into());
        }
        for edge in edges {
            if let Some(target) = cfg.edge_target(*edge) {
                if incoming.entry(target).or_insert_with(|| stack.clone()) != &stack {
                    return Err("control flow disagrees about outstanding indexed slots".into());
                }
            }
        }
    }
    Ok(())
}
