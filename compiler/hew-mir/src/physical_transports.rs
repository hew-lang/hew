//! Recover the finite set of endpoint prefixes used by a native image, when possible.
//! Walk backwards from the two typed node operations. Unknown values (including
//! configuration loaded from the environment) require the full provider set.
//! Only the endpoint fields participate. Keys and admission data may be dynamic.

use super::{
    defer, storage_uses, ArgumentTransfer, BTreeMap, BTreeSet, BlockId, CallableId,
    CallableInstance, PhysicalBlock, PhysicalConst, PhysicalEdge, PhysicalFunction,
    PhysicalInvocationCallee, PhysicalModule, PhysicalOp, PhysicalRuntimeCarrier,
    PhysicalTerminator, PhysicalVectorOp, ReturnTransfer, RuntimeCallFamily, StorageId,
    VerifiedPhysicalModule,
};

type Site = (CallableId, BlockId);

#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
struct Place {
    root: StorageId,
    field: Option<u32>,
}

impl Place {
    fn new(root: StorageId) -> Self {
        Self { root, field: None }
    }

    fn resolve(self, function: &PhysicalFunction) -> Option<Self> {
        let Some(location) = function.place_storage.get(&self.root) else {
            return Some(self);
        };
        match location.path.as_slice() {
            [] => Some(self),
            [step] if self.field.is_none() => Some(Self {
                root: location.root,
                field: Some(step.field),
            }),
            _ => None,
        }
    }
}

fn source(transfer: ArgumentTransfer) -> StorageId {
    match transfer {
        ArgumentTransfer::Move(id)
        | ArgumentTransfer::Borrow(id)
        | ArgumentTransfer::BorrowMut(id)
        | ArgumentTransfer::Clone { source: id, .. } => id,
    }
}

/// A work item asks for the value before a block's terminator. Following all
/// predecessors preserves both sides of a conditional and terminates at loops.
#[derive(Default)]
struct Trace<'a> {
    blocks: BTreeMap<Site, (&'a PhysicalFunction, &'a PhysicalBlock)>,
    incoming: BTreeMap<Site, Vec<(Site, &'a PhysicalEdge)>>,
    calls: BTreeMap<CallableId, Vec<(Site, &'a [ArgumentTransfer])>>,
    returns: BTreeMap<CallableId, Vec<(Site, StorageId)>>,
    indirect: BTreeSet<CallableId>,
    pending: Vec<(Site, Place)>,
    endpoints: BTreeSet<&'a str>,
}

impl VerifiedPhysicalModule {
    /// Literal prefixes supplying node startup and explicit dials. A caller
    /// may rely on a scheme only when its entire separator is in the prefix.
    /// A dynamic source or an unsupported flow returns `None`, never a partial set.
    #[must_use]
    pub fn node_endpoint_prefixes(&self) -> Option<BTreeSet<&str>> {
        let module = self.module();
        let mut trace = Trace::default();
        trace.index(module);
        let mut visited = BTreeSet::new();
        while let Some((site, place)) = trace.pending.pop() {
            if visited.insert((site, place)) {
                trace.follow(module, site, place)?;
            }
        }
        Some(trace.endpoints)
    }
}

impl<'a> Trace<'a> {
    fn index(&mut self, module: &'a PhysicalModule) {
        for table in &module.vtables {
            self.indirect.extend(table.slots.iter().map(|s| s.callee));
        }
        for function in &module.functions {
            for block in &function.blocks {
                let site = (function.callable, block.id);
                self.blocks.insert(site, (function, block));
                for edge in defer::edges(&block.terminator) {
                    self.incoming
                        .entry((site.0, edge.target))
                        .or_default()
                        .push((site, edge));
                }
                for op in block.operations() {
                    match op {
                        PhysicalOp::FunctionMake { callee, .. }
                        | PhysicalOp::TaskInvoke {
                            callee:
                                PhysicalInvocationCallee::Direct(callee)
                                | PhysicalInvocationCallee::Mutable { target: callee, .. },
                            ..
                        } => {
                            self.indirect.insert(*callee);
                        }
                        _ => {}
                    }
                }
                match &block.terminator {
                    PhysicalTerminator::RuntimeCall { action, args, .. } => match action.family {
                        RuntimeCallFamily::NodeStart => {
                            let root = source(args[0]);
                            // Field order verified by node_result_carrier.
                            for field in [0, 3] {
                                self.pending.push((
                                    site,
                                    Place {
                                        root,
                                        field: Some(field),
                                    },
                                ));
                            }
                        }
                        RuntimeCallFamily::NodeConnect => {
                            self.pending.push((site, Place::new(source(args[0]))));
                        }
                        _ => {}
                    },
                    PhysicalTerminator::Call { callee, args, .. } => {
                        self.calls.entry(*callee).or_default().push((site, args));
                    }
                    PhysicalTerminator::Return {
                        value:
                            Some(
                                ReturnTransfer::Borrow(id)
                                | ReturnTransfer::Clone { source: id, .. }
                                | ReturnTransfer::Move(id),
                            ),
                    } => {
                        self.returns.entry(site.0).or_default().push((site, *id));
                    }
                    _ => {}
                }
            }
        }
    }

    fn follow(&mut self, module: &'a PhysicalModule, site: Site, place: Place) -> Option<()> {
        let &(function, block) = self.blocks.get(&site)?;
        let mut place = place.resolve(function)?;
        for op in block.operations().rev() {
            match op {
                PhysicalOp::Transfer { dest, source }
                | PhysicalOp::Assign { dest, source, .. }
                | PhysicalOp::Borrow { dest, source }
                | PhysicalOp::Clone { dest, source, .. } => {
                    let Some(dst) = Place::new(*dest).resolve(function) else {
                        continue;
                    };
                    if dst == place {
                        place = Place::new(*source).resolve(function)?;
                    } else if dst.root == place.root && dst.field.is_none() {
                        place = Place {
                            root: *source,
                            ..place
                        }
                        .resolve(function)?;
                    }
                }
                PhysicalOp::Const {
                    dest,
                    value: PhysicalConst::String(id),
                } if *dest == place.root => {
                    self.endpoints.insert(module.string_literals.get(id)?);
                    return Some(());
                }
                PhysicalOp::AggregateMake { dest, fields, .. } if *dest == place.root => {
                    place = Place::new(*fields.get(place.field? as usize)?).resolve(function)?;
                }
                PhysicalOp::AggregateProjectCopy {
                    dest,
                    aggregate,
                    field,
                    ..
                }
                | PhysicalOp::AggregateProjectBorrow {
                    dest,
                    aggregate,
                    field,
                    ..
                } if *dest == place.root && place.field.is_none() => {
                    place = Place {
                        root: *aggregate,
                        field: Some(*field),
                    }
                    .resolve(function)?;
                }
                _ => {
                    let mut writes = BTreeSet::new();
                    storage_uses::operation_storage(
                        op,
                        &mut BTreeSet::new(),
                        &mut writes,
                        &mut BTreeSet::new(),
                    );
                    if writes.contains(&place.root) {
                        return None;
                    }
                }
            }
        }
        if block.id == function.entry {
            // An argument with an open set of callers could be passed a runtime value.
            if self.indirect.contains(&site.0)
                || !matches!(
                    module.callables.get(function.callable.0 as usize)?.instance,
                    CallableInstance::Monomorphic | CallableInstance::Generic(_)
                )
            {
                return None;
            }
            let index = function
                .parameters
                .iter()
                .position(|id| *id == place.root)?;
            for (caller, args) in self.calls.get(&site.0)? {
                self.pending.push((
                    *caller,
                    Place {
                        root: source(*args.get(index)?),
                        ..place
                    },
                ));
            }
            return Some(());
        }

        self.predecessors(site, place)
    }

    fn predecessors(&mut self, site: Site, place: Place) -> Option<()> {
        for &(prev, edge) in self.incoming.get(&site)? {
            let mut input = place;
            if let Some((from, _)) = edge.transfers.iter().find(|(_, to)| *to == place.root) {
                input.root = *from;
            }
            let term = &self.blocks.get(&prev)?.1.terminator;
            match term {
                PhysicalTerminator::Call {
                    callee,
                    result: Some(result),
                    ..
                } if *result == input.root => {
                    for &(at, root) in self.returns.get(callee)? {
                        self.pending.push((at, Place { root, ..input }));
                    }
                }
                PhysicalTerminator::RuntimeCall {
                    action,
                    args,
                    result: Some(result),
                    ..
                } if *result == input.root => {
                    // Appending a computed host, port or filename cannot
                    // change a complete URI scheme in the first operand.
                    if matches!(
                        action.family,
                        RuntimeCallFamily::StringConcat
                            | RuntimeCallFamily::StringAppend
                            | RuntimeCallFamily::StringAppendLiteral
                            | RuntimeCallFamily::StringAppendI64
                            | RuntimeCallFamily::StringAppendU64
                            | RuntimeCallFamily::StringAppendF64
                            | RuntimeCallFamily::StringAppendBool
                    ) {
                        self.pending
                            .push((prev, Place::new(source(*args.first()?))));
                        continue;
                    }
                    let PhysicalRuntimeCarrier::Vector { operation, .. } = action.carrier else {
                        return None;
                    };
                    match operation {
                        PhysicalVectorOp::New | PhysicalVectorOp::Clear => {}
                        PhysicalVectorOp::Push
                        | PhysicalVectorOp::Append
                        | PhysicalVectorOp::Set => {
                            for arg in [args.first()?, args.last()?] {
                                self.pending.push((prev, Place::new(source(*arg))));
                            }
                        }
                        _ => return None,
                    }
                }
                PhysicalTerminator::Materialize { .. } => self.pending.push((prev, input)),
                _ => {
                    let mut writes = BTreeSet::new();
                    storage_uses::terminator_effects(
                        term,
                        &mut BTreeSet::new(),
                        &mut writes,
                        &mut BTreeSet::new(),
                    );
                    if writes.contains(&input.root) {
                        return None;
                    }
                    self.pending.push((prev, input));
                }
            }
        }
        Some(())
    }
}
