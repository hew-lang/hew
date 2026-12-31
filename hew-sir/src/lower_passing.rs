//! Infer ordinary parameter passing from resolved, concrete SIR bodies.
//! Discovery uses the declared contracts. A second lowering builds the final
//! ownership and failure edges together, before verification and place liveness.

use super::{
    var_self::ReceiverSeat, BindingTarget, Builder, CallableId, CallableInstance, CallableState,
    DefId, FaultHandback, HirModule, InstanceService, Operand, OwnKind, PreparedCallee, Provenance,
    ResolvedTy, SemCallable, SemOpKind, SemParamPassing, SemTerminator, SirLoweringError,
    TypeCheckOutput,
};
use crate::last_uses::{LastUses, Owner};
use crate::{
    BlockId, BoundaryDecision, BoundaryOperand, CallUnwind, InvocationCallee, RuntimeVariantRole,
    SemFunction, SemVariantShape, SuspendKind, ValueId,
};
use std::collections::{BTreeSet, HashMap, HashSet};

type Slot = (CallableId, usize);

#[derive(Default)]
pub(super) struct Plan {
    // A read-only var parameter can lose its private slot even if no
    // other parameter in the program needs an owning boundary.
    has_private_slots: bool,
    instances: HashMap<(DefId, Vec<ResolvedTy>), Summary>,
    /// Parameter types whose copy runs an authored `Clone`, decided once
    /// after discovery so both lowerings agree.
    authored_copies: HashSet<ResolvedTy>,
    /// State fields each actor body may leave empty when it fails.
    emptied_state: HashMap<(DefId, Vec<ResolvedTy>), Vec<u32>>,
    /// State fields that may be empty when each crash hook starts.
    emptied_before_crash: HashMap<(DefId, Vec<ResolvedTy>), Vec<u32>>,
}

impl Plan {
    pub(super) fn emptied_state(&self, body: DefId, args: &[ResolvedTy]) -> Option<&[u32]> {
        self.emptied_state
            .get(&(body, args.to_vec()))
            .map(Vec::as_slice)
    }

    pub(super) fn emptied_before_crash(&self, hook: DefId, args: &[ResolvedTy]) -> Vec<u32> {
        self.emptied_before_crash
            .get(&(hook, args.to_vec()))
            .cloned()
            .unwrap_or_default()
    }
}

#[derive(Default)]
struct Summary {
    owners: Vec<usize>,
    adapter: bool,
}

#[derive(Default)]
struct Uses {
    pending: Vec<Slot>,
    forwards: HashMap<Slot, Vec<Slot>>,
    has_private_slots: bool,
    rewritten: Vec<Slot>,
    /// Parameters whose contents reach an argument, with that argument.
    content_forwards: HashMap<Slot, Vec<(Slot, ValueId)>>,
    /// Arguments that some call is the last use of.
    finished: HashSet<(CallableId, ValueId, Slot)>,
    given: Vec<Slot>,
    given_forwards: HashMap<Slot, Vec<Slot>>,
}

/// Every slot that `edges` leads to from `seeds`, with the seeds themselves.
fn reached(
    seeds: impl IntoIterator<Item = Slot>,
    edges: &HashMap<Slot, Vec<Slot>>,
) -> HashSet<Slot> {
    let mut pending: Vec<_> = seeds.into_iter().collect();
    let mut seen = HashSet::new();
    while let Some(slot) = pending.pop() {
        if seen.insert(slot) {
            pending.extend(edges.get(&slot).into_iter().flatten().copied());
        }
    }
    seen
}

/// Where the contents of a parameter can be held inside one body.
#[derive(Clone, Copy, PartialEq, Eq, Hash)]
enum Holder {
    Value(ValueId),
    Place(crate::PlaceId),
}

/// What each owned value of one body was made from.
#[derive(Default)]
struct Origins {
    made_from: HashMap<ValueId, Vec<ValueId>>,
    loaded: HashMap<ValueId, crate::PlaceId>,
}

impl Origins {
    fn new(function: &SemFunction) -> Self {
        let mut origins = Self::default();
        let blocks: HashMap<_, _> = function.blocks.iter().map(|b| (b.id, b)).collect();
        for block in &function.blocks {
            for op in block.operations() {
                let mut operands = Vec::new();
                op.visit_operands(|_, operand| operands.push(operand.value));
                for result in &op.results {
                    if let SemOpKind::LoadCopy { place }
                    | SemOpKind::LoadTake { place }
                    | SemOpKind::LoadBorrow { place } = op.kind
                    {
                        origins.loaded.insert(result.id, place);
                    }
                    origins.record(result, &operands);
                }
            }
            let mut operands = Vec::new();
            let terminator = &block.terminator;
            terminator.visit_operands(|_, operand| operands.push(operand.value));
            terminator.visit_results(|result| origins.record(result, &operands));
            terminator.visit_successors(|edge| {
                for (arg, param) in edge.args.iter().zip(&blocks[&edge.target].args) {
                    let from = origins.made_from.entry(param.value).or_default();
                    from.push(arg.value);
                }
            });
        }
        origins
    }

    /// A number read from a collection is not made from its contents.
    fn record(&mut self, result: &crate::ValueDef, operands: &[ValueId]) {
        if result.own != OwnKind::None {
            let from = self.made_from.entry(result.id).or_default();
            from.extend_from_slice(operands);
        }
    }

    /// Whether `value` was made from the contents of `place`.
    fn reads(&self, value: ValueId, place: crate::PlaceId) -> bool {
        let mut seen = HashSet::new();
        let mut pending = vec![value];
        while let Some(value) = pending.pop() {
            if self.loaded.get(&value) == Some(&place) {
                return true;
            }
            if seen.insert(value) {
                pending.extend(self.made_from.get(&value).into_iter().flatten());
            }
        }
        false
    }
}

/// How contents move between the holders of one body.
#[derive(Default)]
struct ContentFlow {
    flows: HashMap<Holder, Vec<Holder>>,
    /// Places whose own contents are changed and written back.
    changed: HashSet<crate::PlaceId>,
    calls: HashMap<ValueId, Vec<Slot>>,
}

impl ContentFlow {
    fn new(function: &SemFunction, failure_only: &HashSet<BlockId>) -> Self {
        let mut graph = Self::default();
        for place in &function.places {
            if let crate::PlaceOrigin::Aggregate {
                base: crate::PlaceBase::Place(parent),
                ..
            } = place.origin
            {
                graph.flow(Holder::Place(parent), Holder::Place(place.id));
            }
        }
        let blocks: HashMap<_, _> = function.blocks.iter().map(|b| (b.id, b)).collect();
        let origins = Origins::new(function);
        for block in &function.blocks {
            // A copy or consuming forward that is only reachable on paths ending
            // in a failing return should not force callers to clone on the
            // normal path; the cold failure block copies the borrowed parameter.
            if failure_only.contains(&block.id) {
                continue;
            }
            for op in block.operations() {
                match &op.kind {
                    SemOpKind::StoreInit { place, value }
                    | SemOpKind::StoreAssign { place, value } => {
                        graph.flow(Holder::Value(value.value), Holder::Place(*place));
                        if !graph.changed.contains(place) && origins.reads(value.value, *place) {
                            graph.changed.insert(*place);
                        }
                    }
                    SemOpKind::LoadCopy { place }
                    | SemOpKind::LoadTake { place }
                    | SemOpKind::LoadBorrow { place } => {
                        graph.flow(Holder::Place(*place), Holder::Value(op.results[0].id));
                    }
                    SemOpKind::CopyValue { source }
                    | SemOpKind::Move { source }
                    | SemOpKind::BeginBorrow { owner: source }
                    | SemOpKind::AggregateProjectCopy {
                        aggregate: source, ..
                    }
                    | SemOpKind::AggregateProjectBorrow {
                        aggregate: source, ..
                    }
                    | SemOpKind::VariantProjectCopy { source, .. }
                    | SemOpKind::VariantProjectBorrow { source, .. }
                    | SemOpKind::VariantDestructure { source, .. } => {
                        for result in &op.results {
                            graph.flow(Holder::Value(source.value), Holder::Value(result.id));
                        }
                    }
                    SemOpKind::TaskInvoke {
                        callee: InvocationCallee::Direct(target),
                        args,
                        ..
                    } => {
                        graph.call(*target, args);
                    }
                    _ => {}
                }
            }
            if let SemTerminator::SwitchVariant {
                scrutinee, arms, ..
            } = &block.terminator
            {
                for field in arms.iter().flat_map(|arm| &arm.fields) {
                    graph.flow(Holder::Value(scrutinee.value), Holder::Value(field.id));
                }
            }
            if let SemTerminator::Call { callee, args, .. } = &block.terminator {
                graph.call(*callee, args);
            }
            block.terminator.visit_successors(|edge| {
                for (arg, param) in edge.args.iter().zip(&blocks[&edge.target].args) {
                    graph.flow(Holder::Value(arg.value), Holder::Value(param.value));
                }
            });
        }
        graph
    }

    fn flow(&mut self, from: Holder, to: Holder) {
        self.flows.entry(from).or_default().push(to);
    }

    fn call(&mut self, target: CallableId, args: &[BoundaryOperand]) {
        for (index, arg) in args.iter().enumerate() {
            let slots = self.calls.entry(arg.operand.value).or_default();
            slots.push((target, index));
        }
    }
}

/// SSA values in `function` proven to hold a `Result::Err` variant (or a dual
/// return aggregate whose field 0 holds one).
fn proven_err_values(
    function: &SemFunction,
    variant_shapes: &[SemVariantShape],
    callable: &SemCallable,
) -> HashSet<ValueId> {
    let mut err_values: HashSet<ValueId> = HashSet::new();
    let mut err_places: HashSet<crate::PlaceId> = HashSet::new();
    let mut incoming: HashMap<(BlockId, usize), Vec<ValueId>> = HashMap::new();
    let mut place_stores: HashMap<crate::PlaceId, Vec<ValueId>> = HashMap::new();
    for block in &function.blocks {
        for op in block.operations() {
            if let SemOpKind::StoreInit { place, value } | SemOpKind::StoreAssign { place, value } =
                &op.kind
            {
                place_stores.entry(*place).or_default().push(value.value);
            }
        }
        block.terminator.visit_successors(|edge| {
            for (index, arg) in edge.args.iter().enumerate() {
                incoming
                    .entry((edge.target, index))
                    .or_default()
                    .push(arg.value);
            }
        });
    }
    let dual_return = callable.signature.hands_back_receiver();
    let return_ty = &callable.signature.return_ty;

    let mut changed = true;
    while changed {
        changed = false;
        for (&place, stores) in &place_stores {
            if !err_places.contains(&place)
                && !stores.is_empty()
                && stores.iter().all(|v| err_values.contains(v))
            {
                changed |= err_places.insert(place);
            }
        }
        for block in &function.blocks {
            for (index, param) in block.args.iter().enumerate() {
                if !err_values.contains(&param.value)
                    && incoming.get(&(block.id, index)).is_some_and(|sources| {
                        !sources.is_empty() && sources.iter().all(|v| err_values.contains(v))
                    })
                {
                    changed |= err_values.insert(param.value);
                }
            }
            for op in block.operations() {
                match &op.kind {
                    SemOpKind::VariantMake { shape, variant, .. }
                        if variant_shapes
                            .get(shape.0 as usize)
                            .and_then(|desc| desc.runtime_tag(RuntimeVariantRole::ResultErr))
                            == Some(*variant) =>
                    {
                        changed |= err_values.insert(op.results[0].id);
                    }
                    SemOpKind::Move { source } | SemOpKind::CopyValue { source }
                        if err_values.contains(&source.value) =>
                    {
                        changed |= err_values.insert(op.results[0].id);
                    }
                    SemOpKind::LoadTake { place } | SemOpKind::LoadCopy { place }
                        if err_places.contains(place) =>
                    {
                        changed |= err_values.insert(op.results[0].id);
                    }
                    SemOpKind::AggregateMake { fields, .. }
                        if dual_return
                            && op.results.first().is_some_and(|r| &r.ty == return_ty)
                            && fields
                                .first()
                                .is_some_and(|field| err_values.contains(&field.value)) =>
                    {
                        changed |= err_values.insert(op.results[0].id);
                    }
                    _ => {}
                }
            }
        }
    }
    err_values
}

/// Blocks of `function` from which only a failing exit (a proven `Result::Err`
/// return, unwind, trap, diverging call or unreachable) is reachable.
///
/// Computed by well-founded backward induction from failing exits, so cycles
/// (such as loops that may run forever or exit normally) and generator yields
/// are never marked failure-only.
fn failure_only_blocks(
    function: &SemFunction,
    variant_shapes: &[SemVariantShape],
    callable: &SemCallable,
) -> HashSet<BlockId> {
    let err_values = proven_err_values(function, variant_shapes, callable);

    let mut failure_only: HashSet<BlockId> = HashSet::new();
    for block in &function.blocks {
        let is_failing_exit = match &block.terminator {
            SemTerminator::Return { value: Some(ret) } => err_values.contains(&ret.operand.value),
            SemTerminator::ResumeUnwind { .. }
            | SemTerminator::Trap { .. }
            | SemTerminator::Unreachable
            | SemTerminator::Call {
                normal: None,
                unwind: CallUnwind::NotApplicable,
                ..
            }
            | SemTerminator::IndirectCall {
                normal: None,
                unwind: CallUnwind::NotApplicable,
                ..
            }
            | SemTerminator::DynCall {
                normal: None,
                unwind: CallUnwind::NotApplicable,
                ..
            } => true,
            _ => false,
        };
        if is_failing_exit {
            failure_only.insert(block.id);
        }
    }

    let mut grew = true;
    while grew {
        grew = false;
        // Later blocks mostly follow earlier ones, so a chain settles in one pass.
        for block in function.blocks.iter().rev() {
            if failure_only.contains(&block.id) {
                continue;
            }
            if matches!(
                block.terminator,
                SemTerminator::Return { .. }
                    | SemTerminator::Suspend {
                        kind: SuspendKind::Yield,
                        ..
                    }
            ) {
                continue;
            }
            let mut has_successor = false;
            let mut all_fail = true;
            block.terminator.visit_successors(|edge| {
                has_successor = true;
                if !failure_only.contains(&edge.target) {
                    all_fail = false;
                }
            });
            if has_successor && all_fail {
                grew |= failure_only.insert(block.id);
            }
        }
    }
    failure_only
}

impl Uses {
    /// Find the arguments that callers are finished with after a call. A
    /// caller's own borrowed parameter is only as finished as its argument.
    fn collect_given(
        &mut self,
        function: &SemFunction,
        borrowed: &HashSet<Slot>,
        rewritten: &HashSet<Slot>,
        implicit: usize,
    ) {
        let mut params = HashMap::new();
        // A `var` parameter that stays borrowed is read through its own local.
        let mut private = HashMap::new();
        for (index, param) in function.params.iter().enumerate() {
            let slot = (function.callable, index);
            if borrowed.contains(&slot) {
                params.insert(param.value, slot);
                if let BindingTarget::Place(place) = function.bindings[index - implicit].target {
                    private.insert(place, slot);
                }
            }
        }
        let mut uses = None;
        for block in &function.blocks {
            let calls = block
                .operations()
                .enumerate()
                .filter_map(|(index, op)| match &op.kind {
                    SemOpKind::TaskInvoke {
                        callee: InvocationCallee::Direct(target),
                        args,
                        ..
                    } => Some((*target, args, index + 1)),
                    _ => None,
                })
                .chain(match &block.terminator {
                    SemTerminator::Call { callee, args, .. } => {
                        Some((*callee, args, block.ops.len() + 1))
                    }
                    _ => None,
                });
            for (target, args, after) in calls {
                for (index, arg) in args.iter().enumerate() {
                    if !rewritten.contains(&(target, index)) {
                        continue;
                    }
                    let uses = uses.get_or_insert_with(|| LastUses::new(function));
                    let value = arg.operand.value;
                    let contents = uses.contents(value);
                    let source = match contents.owner {
                        Owner::Value(value) => params.get(&value),
                        Owner::Place(place) => private.get(&place),
                    };
                    if source.is_none() && !uses.owns(contents.owner)
                        || !uses.finished(&contents, block, after)
                    {
                        continue;
                    }
                    self.finished
                        .insert((function.callable, value, (target, index)));
                    if let Some(&source) = source {
                        let targets = self.given_forwards.entry(source).or_default();
                        targets.push((target, index));
                    } else {
                        self.given.push((target, index));
                    }
                }
            }
        }
    }

    /// Find parameters whose contents, or some part of them, a body rewrites.
    ///
    /// Borrowing such a parameter forces a copy of the part on every call, so
    /// a caller that is finished with its value would still pay for it. Reads
    /// stay borrowed: owning would only move their retains to the caller.
    fn collect_rewrites(
        &mut self,
        function: &SemFunction,
        params: &[(ValueId, Slot)],
        ordinary: &impl Fn(&ResolvedTy) -> bool,
        failure_only: &HashSet<BlockId>,
    ) {
        let graph = ContentFlow::new(function, failure_only);
        for &(value, slot) in params {
            let mut seen = HashSet::new();
            let mut pending = vec![Holder::Value(value)];
            while let Some(holder) = pending.pop() {
                if !seen.insert(holder) {
                    continue;
                }
                match holder {
                    Holder::Value(value) => {
                        for &target in graph.calls.get(&value).into_iter().flatten() {
                            self.content_forwards
                                .entry(target)
                                .or_default()
                                .push((slot, value));
                        }
                    }
                    Holder::Place(place) => {
                        if graph.changed.contains(&place)
                            && ordinary(&function.places[place.0 as usize].ty)
                        {
                            self.rewritten.push(slot);
                        }
                    }
                }
                pending.extend(graph.flows.get(&holder).into_iter().flatten().copied());
            }
        }
    }

    /// The parameters to own: those with an owning use, and those that a body
    /// rewrites and some caller gives up.
    ///
    /// Without such a caller each call would copy the part anyway, and owning
    /// would add a retain for every other part. A recursive component without
    /// an owning use remains borrowed.
    fn owned(
        mut self,
        functions: &[SemFunction],
        borrowed: &HashSet<Slot>,
        implicit: &dyn Fn(CallableId) -> usize,
    ) -> HashSet<Slot> {
        let reaching = std::mem::take(&mut self.content_forwards);
        let forwards = |keep: &dyn Fn(CallableId, ValueId, Slot) -> bool| {
            let mut edges: HashMap<Slot, Vec<Slot>> = HashMap::new();
            for (&target, sources) in &reaching {
                for &(source, value) in sources {
                    if keep(source.0, value, target) {
                        edges.entry(target).or_default().push(source);
                    }
                }
            }
            edges
        };
        let every = forwards(&|_, _, _| true);
        let candidates = reached(self.rewritten.iter().copied(), &every);
        for function in functions {
            self.collect_given(function, borrowed, &candidates, implicit(function.callable));
        }
        // A body that needs its value after the call has to copy it there.
        let last =
            forwards(&|caller, value, target| self.finished.contains(&(caller, value, target)));
        let rewritten = reached(self.rewritten.drain(..), &last);
        // An owning use travels to every caller. A rewrite already went as far
        // as it saves a copy.
        let mut owned = reached(self.pending.iter().copied(), &self.forwards);
        let given = reached(
            owned.iter().copied().chain(self.given.drain(..)),
            &self.given_forwards,
        );
        owned.extend(
            rewritten
                .into_iter()
                .filter(|slot| borrowed.contains(slot) && given.contains(slot)),
        );
        owned
    }

    fn collect(
        &mut self,
        function: &SemFunction,
        mut params: HashMap<ValueId, Slot>,
        implicit: usize,
        failure_only: &HashSet<BlockId>,
    ) {
        let mut private = HashMap::new();
        for &slot @ (_, index) in params.values() {
            if let BindingTarget::Place(place) = function.bindings[index - implicit].target {
                private.insert(place, slot);
                self.has_private_slots = true;
            }
        }
        // A field receives its parent's origin. In particular, invoking a
        // mutable callable stored in a field requires a private aggregate.
        for place in &function.places {
            if let crate::PlaceOrigin::Aggregate {
                base: crate::PlaceBase::Place(parent),
                ..
            } = place.origin
            {
                if let Some(&slot) = private.get(&parent) {
                    private.insert(place.id, slot);
                }
            }
        }
        // Discovery's mutable borrowed parameters begin with a synthesized
        // copy. Follow their local reads instead of counting that copy as a
        // write. A mere declaration of mutability has no ownership effect.
        for op in function.blocks.iter().flat_map(crate::SemBlock::operations) {
            match op.kind {
                SemOpKind::LoadBorrow { place } => {
                    if let Some(&slot) = private.get(&place) {
                        params.insert(op.results[0].id, slot);
                    }
                }
                // A prepared call holds its receiver through a loan of the
                // parameter's own loan.
                SemOpKind::BeginBorrow { ref owner } => {
                    if let Some(&slot) = params.get(&owner.value) {
                        params.insert(op.results[0].id, slot);
                    }
                }
                SemOpKind::LoadTake { place }
                | SemOpKind::LoadCopy { place }
                | SemOpKind::StoreAssign { place, .. } => {
                    if let Some(&slot) = private.get(&place) {
                        self.pending.push(slot);
                    }
                }
                _ => {}
            }
        }
        let mut forward = |target, first: usize, args: &[BoundaryOperand]| {
            for (index, arg) in args.iter().enumerate() {
                if let Some(&source) = params.get(&arg.operand.value) {
                    self.forwards
                        .entry((target, first + index))
                        .or_default()
                        .push(source);
                }
            }
        };
        for block in &function.blocks {
            // A copy or consuming forward that is only reachable on paths ending
            // in a failing return should not force callers to clone on the
            // normal path; the cold failure block copies the borrowed parameter.
            if failure_only.contains(&block.id) {
                continue;
            }
            for op in block.operations() {
                match &op.kind {
                    SemOpKind::CopyValue { source } => {
                        if let Some(&slot) = params.get(&source.value) {
                            if op.provenance != Provenance::Synthesized
                                || !private.values().any(|&v| v == slot)
                            {
                                self.pending.push(slot);
                            }
                        }
                    }
                    // A prepared call in a `select` arm is an operation, and
                    // its receiver and arguments carry their own decisions.
                    SemOpKind::TaskInvoke { callee, args, .. } => {
                        for arg in callee.receiver().into_iter().chain(args) {
                            if arg.decision != BoundaryDecision::Borrow {
                                if let Some(&slot) = params.get(&arg.operand.value) {
                                    self.pending.push(slot);
                                }
                            }
                        }
                        match callee {
                            InvocationCallee::Direct(target) => forward(*target, 0, args),
                            // The receiver is the target's first parameter.
                            InvocationCallee::Mutable { target, .. } => forward(*target, 1, args),
                            InvocationCallee::Dyn { .. } | InvocationCallee::Indirect { .. } => {}
                        }
                    }
                    _ => {}
                }
            }
            if let SemTerminator::Call { callee, args, .. } = &block.terminator {
                forward(*callee, 0, args);
            }
            block.terminator.visit_boundary_operands(|_, arg| {
                if arg.decision != BoundaryDecision::Borrow {
                    if let Some(&slot) = params.get(&arg.operand.value) {
                        self.pending.push(slot);
                    }
                }
            });
        }
    }
}

/// The state fields some path of `function` leaves empty where it fails.
fn emptied_at_failure(
    function: &SemFunction,
    fields: &HashMap<crate::PlaceId, u32>,
    callees: &HashMap<CallableId, BTreeSet<u32>>,
) -> BTreeSet<u32> {
    let blocks: HashMap<_, _> = function.blocks.iter().map(|b| (b.id, b)).collect();
    let mut entries: HashMap<_, BTreeSet<u32>> = HashMap::new();
    let mut pending = vec![(function.entry, BTreeSet::new())];
    let mut at_failure = BTreeSet::new();
    while let Some((id, incoming)) = pending.pop() {
        let seen = entries.get(&id);
        if seen.is_some_and(|seen| incoming.is_subset(seen)) {
            continue;
        }
        let entry = entries.entry(id).or_default();
        entry.extend(incoming);
        let mut empty = entry.clone();
        let block = blocks[&id];
        for op in block.operations() {
            match op.kind {
                SemOpKind::LoadTake { place } => empty.extend(fields.get(&place)),
                SemOpKind::StoreInit { place, .. } | SemOpKind::StoreAssign { place, .. } => {
                    if let Some(field) = fields.get(&place) {
                        empty.remove(field);
                    }
                }
                _ => {}
            }
        }
        match &block.terminator {
            SemTerminator::ResumeUnwind { .. } => at_failure.extend(empty),
            SemTerminator::Call {
                callee,
                normal,
                unwind,
                ..
            } => {
                pending.extend(normal.iter().map(|edge| (edge.target, empty.clone())));
                if let crate::CallUnwind::Cleanup(edge) = unwind {
                    empty.extend(callees.get(callee).into_iter().flatten());
                    pending.push((edge.target, empty));
                }
            }
            terminator => {
                terminator.visit_successors(|edge| pending.push((edge.target, empty.clone())));
            }
        }
    }
    at_failure
}

impl<'a> InstanceService<'a> {
    pub(super) fn infer<E>(
        module: &'a HirModule,
        facts: &'a TypeCheckOutput,
        seed: impl Fn(&mut Self) -> Result<(), E>,
    ) -> Result<Self, E> {
        let mut discovery = Self::new(module, facts);
        seed(&mut discovery)?;
        discovery.lower_pending();
        if discovery.hit_limit {
            return Ok(discovery);
        }
        let plan = discovery.passing_plan();
        if plan.instances.is_empty() && !plan.has_private_slots && plan.emptied_state.is_empty() {
            return Ok(discovery);
        }
        drop(discovery);
        let mut service = Self::new(module, facts);
        service.passing = plan;
        seed(&mut service)?;
        service.lower_pending();
        Ok(service)
    }

    fn passing_plan(&self) -> Plan {
        let mut boundaries = self.callable_facts.opaque_entries.clone();
        boundaries.extend(
            self.vtables
                .iter()
                .flat_map(|v| v.slots.iter().map(|s| s.callee)),
        );
        boundaries.extend(self.value_capabilities.values().filter_map(|v| v.callable));
        boundaries.extend(self.structural_display.values().filter_map(|s| s.display));
        let mut graph = Uses::default();
        let mut borrowed = HashSet::new();
        // Copying a parameter that is not silent could be observed.
        let mut silent = crate::element_loans::SilentTypes::new(
            self.checked_facts.rows(),
            &self.aggregate_shapes,
            &self.variant_shapes,
            &self.clone_impls,
        );
        let mut authored_copies = HashSet::new();
        let implicit = |callable| usize::from(self.actor_sources.contains_key(&callable));
        for function in &self.functions {
            let header = &self.table.callables[function.callable.0 as usize];
            for op in function.blocks.iter().flat_map(crate::SemBlock::operations) {
                if let SemOpKind::FunctionMake { callable } = op.kind {
                    boundaries.insert(callable);
                }
            }
            if !matches!(
                header.instance,
                CallableInstance::Monomorphic
                    | CallableInstance::Generic(_)
                    | CallableInstance::ActorMember { .. }
            ) {
                continue;
            }
            let mut params = HashMap::new();
            let mut held = Vec::new();
            for (index, arg) in function.params.iter().enumerate() {
                let passing = header.signature.params[index].passing;
                if !self.copyable_value(&arg.ty) {
                    continue;
                }
                let slot = (function.callable, index);
                if passing == SemParamPassing::Consume {
                    held.push((arg.value, slot));
                }
                if passing != SemParamPassing::Borrow {
                    continue;
                }
                if authored_copies.contains(&arg.ty) || self.copy_runs_authored_clone(&arg.ty) {
                    authored_copies.insert(arg.ty.clone());
                    continue;
                }
                params.insert(arg.value, slot);
                borrowed.insert(slot);
                if silent.contains(&arg.ty) {
                    held.push((arg.value, slot));
                }
            }
            let failure_only = if !held.is_empty() || !params.is_empty() {
                failure_only_blocks(function, &self.variant_shapes, header)
            } else {
                HashSet::new()
            };
            graph.collect_rewrites(
                function,
                &held,
                &|ty| self.copyable_value(ty),
                &failure_only,
            );
            if !params.is_empty() {
                graph.collect(function, params, implicit(function.callable), &failure_only);
            }
        }
        let mut plan = Plan {
            has_private_slots: graph.has_private_slots,
            authored_copies,
            ..Plan::default()
        };
        let emptied = self.emptied_at_failures();
        plan.emptied_before_crash = self.by_actor_body(self.emptied_before_crash(&emptied));
        plan.emptied_state = self.by_actor_body(emptied);
        for (id, index) in graph.owned(&self.functions, &borrowed, &implicit) {
            let callable = &self.table.callables[id.0 as usize];
            let args = match &callable.instance {
                CallableInstance::Generic(key) => key.type_args.clone(),
                CallableInstance::ActorMember { .. } => {
                    self.actor_sources[&id].substitution.args.clone()
                }
                _ => Vec::new(),
            };
            let summary = plan
                .instances
                .entry((callable.declaration, args))
                .or_default();
            summary.owners.push(index);
            summary.adapter = boundaries.contains(&id) && !self.actor_sources.contains_key(&id);
        }
        plan
    }

    /// Follow each actor body's takes and stores of state fields to its failing
    /// exits. A call that fails leaves empty what its callee did, so repeat
    /// until no body learns another field; the sets only grow.
    fn emptied_at_failures(&self) -> HashMap<CallableId, BTreeSet<u32>> {
        let bodies: Vec<_> = self
            .functions
            .iter()
            .filter(|function| self.actor_sources.contains_key(&function.callable))
            .map(|function| {
                let fields: HashMap<_, _> = function
                    .places
                    .iter()
                    .filter_map(|place| match place.origin {
                        crate::PlaceOrigin::ActorState { field, .. } => Some((place.id, field)),
                        _ => None,
                    })
                    .collect();
                (function, fields)
            })
            .collect();
        let takes_state = bodies.iter().any(|(function, fields)| {
            function
                .blocks
                .iter()
                .flat_map(crate::SemBlock::operations)
                .any(|op| matches!(op.kind, SemOpKind::LoadTake { place } if fields.contains_key(&place)))
        });
        let mut emptied: HashMap<CallableId, BTreeSet<u32>> = HashMap::new();
        let mut changed = takes_state;
        while changed {
            changed = false;
            for (function, fields) in &bodies {
                let exits = emptied_at_failure(function, fields, &emptied);
                let known = emptied.entry(function.callable).or_default();
                let before = known.len();
                known.extend(exits);
                changed |= known.len() != before;
            }
        }
        emptied
    }

    /// What each actor's crash hook may find empty. A failing turn ends in the
    /// hook with the state as its body left it. A plain method counts through
    /// the bodies that call it, and no hook follows a failed stop hook.
    fn emptied_before_crash(
        &self,
        emptied: &HashMap<CallableId, BTreeSet<u32>>,
    ) -> HashMap<CallableId, BTreeSet<u32>> {
        let mut found: HashMap<_, BTreeSet<u32>> = HashMap::new();
        for (callable, fields) in emptied {
            let crate::SemCallableKind::HewActor(actor) =
                self.table.callables[callable.0 as usize].kind
            else {
                continue;
            };
            let actor = &self.actors[actor.0 as usize];
            let Some(hook) = actor.crash else {
                continue;
            };
            if hook != *callable
                && !actor.method_fields.contains_key(callable)
                && !actor.stop.contains(callable)
            {
                found.entry(hook).or_default().extend(fields);
            }
        }
        found
    }

    /// Name actor bodies the way both lowerings do.
    fn by_actor_body(
        &self,
        fields: HashMap<CallableId, BTreeSet<u32>>,
    ) -> HashMap<(DefId, Vec<ResolvedTy>), Vec<u32>> {
        let mut by_body: HashMap<_, BTreeSet<u32>> = HashMap::new();
        for (callable, fields) in fields {
            if !fields.is_empty() {
                let declaration = self.table.callables[callable.0 as usize].declaration;
                let args = self.actor_sources[&callable].substitution.args.clone();
                by_body
                    .entry((declaration, args))
                    .or_default()
                    .extend(fields);
            }
        }
        by_body
            .into_iter()
            .map(|(body, fields)| (body, fields.into_iter().collect()))
            .collect()
    }

    /// A borrowed parameter whose owner the plan may move across the call.
    /// Moving its copy changes where the copy runs, so a copy that runs an
    /// authored `Clone` keeps the declared passing.
    pub(super) fn ordinary(&self, ty: &ResolvedTy) -> bool {
        self.copyable_value(ty) && !self.passing.authored_copies.contains(ty)
    }

    fn copyable_value(&self, ty: &ResolvedTy) -> bool {
        self.checked_facts.rows().get(ty).is_some_and(|row| {
            row.class == hew_types::ValueClass::CowValue && row.clone != hew_types::CloneKind::None
        })
    }

    /// Whether copying `ty` runs an authored `Clone`, directly or through a
    /// member that copies field by field: a record or variant field, a tuple
    /// or array element, or a closure capture. A collection or shared handle
    /// retains its backing, so its copy runs no code. Discovery has admitted
    /// every shape and clone body the program reaches.
    fn copy_runs_authored_clone(&self, ty: &ResolvedTy) -> bool {
        self.copy_reaches_authored_clone(ty, &|| self.erased_callable_runs_authored_clone())
    }

    /// An erased callable copies whichever environment it holds. Only a
    /// closure the program builds can be held, so the answer is whether any
    /// of their captures runs an authored `Clone`.
    fn erased_callable_runs_authored_clone(&self) -> bool {
        self.checked_facts.rows().keys().any(|key| {
            matches!(key.0.callable_body(), ResolvedTy::Closure { .. })
                && self.copy_reaches_authored_clone(&key.0, &|| false)
        })
    }

    pub(super) fn copy_reaches_authored_clone(
        &self,
        ty: &ResolvedTy,
        erased_callable: &dyn Fn() -> bool,
    ) -> bool {
        use hew_types::CloneKind;
        let mut pending = vec![ty.clone()];
        let mut seen = HashSet::new();
        while let Some(ty) = pending.pop() {
            if !seen.insert(ty.clone()) {
                continue;
            }
            if self.clone_impls.contains_key(&ty) {
                return true;
            }
            let Some(row) = self.checked_facts.rows().get(&ty) else {
                continue;
            };
            if row.clone != CloneKind::FieldWise {
                continue;
            }
            match ty.callable_body() {
                ResolvedTy::Closure { captures, .. } => pending.extend(captures.iter().cloned()),
                ResolvedTy::Function { .. } => {
                    if erased_callable() {
                        return true;
                    }
                }
                ResolvedTy::Array(element, _) => pending.push((**element).clone()),
                _ => {
                    if let Some(id) = self.aggregate_shapes_by_type.get(&ty) {
                        pending.extend(
                            self.aggregate_shapes[id.0 as usize]
                                .fields
                                .iter()
                                .map(|field| field.ty.clone()),
                        );
                    } else if let Some(id) = self.variant_shapes_by_type.get(&ty) {
                        pending.extend(
                            self.variant_shapes[id.0 as usize]
                                .variants
                                .iter()
                                .flat_map(|variant| &variant.fields)
                                .map(|field| field.ty.clone()),
                        );
                    } else {
                        hew_types::push_type_components(&ty, &mut pending);
                    }
                }
            }
        }
        false
    }

    pub(super) fn inferred(&self, callable: &SemCallable) -> bool {
        (self.passing.has_private_slots || !self.passing.instances.is_empty())
            && matches!(
                callable.instance,
                CallableInstance::Monomorphic
                    | CallableInstance::Generic(_)
                    | CallableInstance::ActorMember { .. }
                    | CallableInstance::DirectBody { .. }
            )
    }

    pub(super) fn apply_passing(&mut self, id: CallableId, args: &[ResolvedTy]) {
        if self.passing.instances.is_empty() {
            return;
        }
        let entry = &self.table.callables[id.0 as usize];
        let Some(summary) = self
            .passing
            .instances
            .get(&(entry.declaration, args.to_vec()))
        else {
            return;
        };
        let mut body = entry.clone();
        for &index in &summary.owners {
            body.signature.params[index].passing = SemParamPassing::Consume;
        }
        if !summary.adapter {
            self.table.callables[id.0 as usize] = body;
            return;
        }
        body.id = CallableId(
            u32::try_from(self.table.callables.len()).expect("callable count exceeds u32"),
        );
        body.symbol.push_str("$direct");
        body.instance = CallableInstance::DirectBody { entry: id };
        self.direct_bodies.insert(id, body.id);
        self.table.callables.push(body);
        self.states.push(CallableState::Unreached);
        self.statuses.push(None);
    }

    pub(super) fn direct_body(&self, entry: SemCallable) -> SemCallable {
        match self.direct_bodies.get(&entry.id) {
            Some(body) => self.table.callables[body.0 as usize].clone(),
            None => entry,
        }
    }
}

impl Builder<'_, '_> {
    /// Retain only the borrowed arguments that the private body owns.
    /// Existing consume and receiver contracts pass through on both edges.
    pub(super) fn lower_passing_adapter(
        &mut self,
        target: CallableId,
    ) -> Result<Option<Operand>, SirLoweringError> {
        let signature = self.service.table.callables[target.0 as usize]
            .signature
            .clone();
        // A checked retain can fail. Leave a mutable receiver in its
        // handback slot until every other argument is ready.
        let receiver = usize::from(self.receiver_seat.is_some());
        let mut args = Vec::with_capacity(signature.params.len());
        for index in (receiver..signature.params.len()).chain(0..receiver) {
            let param = &signature.params[index];
            let binding = self.function.params[index].id;
            let value = match self.binding_target(binding)? {
                BindingTarget::Value(value) if param.passing == SemParamPassing::Consume => self
                    .emit_typed(
                        Provenance::Synthesized,
                        &param.ty,
                        SemOpKind::CopyValue {
                            source: Operand { value },
                        },
                    )?,
                BindingTarget::Value(value) => value,
                BindingTarget::Place(place) => self.emit_typed(
                    Provenance::Synthesized,
                    &param.ty,
                    if param.passing == SemParamPassing::Consume || param.caller_visible_projection
                    {
                        SemOpKind::LoadTake { place }
                    } else {
                        SemOpKind::LoadCopy { place }
                    },
                )?,
            };
            let decision = match param.passing {
                SemParamPassing::Consume => BoundaryDecision::Move,
                SemParamPassing::Borrow => BoundaryDecision::Borrow,
                SemParamPassing::BorrowMut => BoundaryDecision::BorrowMut,
                SemParamPassing::ReadOnly => BoundaryDecision::Copy,
            };
            args.push(BoundaryOperand {
                operand: Operand { value },
                decision,
            });
        }
        args.rotate_right(receiver);
        let handback = self.receiver_seat.map(|place| FaultHandback {
            ty: signature.params[0].ty.clone(),
            own: if signature.params[0].passing == SemParamPassing::Consume {
                OwnKind::Owned
            } else {
                OwnKind::None
            },
            seat: Some(ReceiverSeat::Taken(place)),
            provenance: Provenance::Synthesized,
        });
        let required = signature.return_ty != ResolvedTy::Unit;
        self.finish_user_call(
            PreparedCallee::Direct { target, site: None },
            signature,
            args,
            &[],
            &[],
            required,
            handback,
        )
        .map(|value| value.map(|value| Operand { value }))
    }
}
