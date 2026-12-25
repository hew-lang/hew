//! Infer ordinary parameter passing from resolved, concrete SIR bodies.
//! Discovery uses the declared contracts. A second lowering builds the final
//! ownership and failure edges together, before verification and place liveness.

use super::{
    var_self::ReceiverSeat, BindingTarget, Builder, CallableId, CallableInstance, CallableState,
    DefId, FaultHandback, HirModule, InstanceService, Operand, OwnKind, PreparedCallee, Provenance,
    ResolvedTy, SemCallable, SemOpKind, SemParamPassing, SemTerminator, SirLoweringError,
    TypeCheckOutput, TypeInstanceKey,
};
use crate::{BoundaryDecision, BoundaryOperand, InvocationCallee, SemFunction, ValueId};
use std::collections::{HashMap, HashSet};

type Slot = (CallableId, usize);

#[derive(Default)]
pub(super) struct Plan {
    // A read-only var parameter can lose its private slot even if no
    // other parameter in the program needs an owning boundary.
    has_private_slots: bool,
    instances: HashMap<(DefId, Vec<ResolvedTy>), Summary>,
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
    fn new(function: &SemFunction) -> Self {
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

/// What a call argument reads, to tell whether its caller needs it again.
#[derive(Clone, Copy)]
enum Root {
    Place(crate::PlaceId),
    Value(ValueId),
    /// Some part of a value.
    Part(ValueId),
}

/// Finds the arguments that a body is finished with once a call returns.
///
/// This only weighs costs. An argument taken for finished that is needed after
/// all is copied at the call.
struct LastUses<'a> {
    function: &'a SemFunction,
    blocks: HashMap<crate::BlockId, &'a crate::SemBlock>,
    sources: HashMap<ValueId, Root>,
}

impl<'a> LastUses<'a> {
    fn new(function: &'a SemFunction) -> Self {
        let mut sources = HashMap::new();
        for op in function.blocks.iter().flat_map(crate::SemBlock::operations) {
            let root = match &op.kind {
                SemOpKind::LoadBorrow { place } => Root::Place(*place),
                SemOpKind::BeginBorrow { owner } => Root::Value(owner.value),
                SemOpKind::AggregateProjectBorrow {
                    aggregate: source, ..
                }
                | SemOpKind::VariantProjectBorrow { source, .. } => Root::Part(source.value),
                _ => continue,
            };
            sources.extend(op.results.iter().map(|result| (result.id, root)));
        }
        Self {
            function,
            blocks: function.blocks.iter().map(|b| (b.id, b)).collect(),
            sources,
        }
    }

    fn root(&self, value: ValueId) -> Root {
        let mut root = Root::Value(value);
        while let Root::Value(value) | Root::Part(value) = root {
            root = match (self.sources.get(&value), root) {
                (Some(&Root::Value(source)), Root::Part(_)) => Root::Part(source),
                (Some(&source), _) => source,
                (None, _) => break,
            };
        }
        root
    }

    /// Whether `outer` is `inner` or contains it.
    fn contains(&self, outer: crate::PlaceId, inner: crate::PlaceId) -> bool {
        let mut place = inner;
        while place != outer {
            match self.function.places[place.0 as usize].origin {
                crate::PlaceOrigin::Aggregate {
                    base: crate::PlaceBase::Place(parent),
                    ..
                } => place = parent,
                _ => return false,
            }
        }
        true
    }

    fn reads(&self, op: &crate::SemOp, root: Root) -> bool {
        let mut read = false;
        match root {
            Root::Place(place) => op.kind.visit_places(|other| {
                read |= self.contains(place, other) || self.contains(other, place);
            }),
            Root::Value(value) | Root::Part(value) => {
                // A number read from another part does not need this one.
                let other = matches!(root, Root::Part(_))
                    && !op.results.is_empty()
                    && op.results.iter().all(|result| result.own == OwnKind::None);
                if !other
                    && !matches!(
                        op.kind,
                        SemOpKind::DestroyValue { .. } | SemOpKind::EndBorrow { .. }
                    )
                {
                    op.visit_operands(|_, operand| read |= operand.value == value);
                }
            }
        }
        read
    }

    /// Whether nothing reads `root` after operation `index` of `block`.
    fn finished(&self, root: Root, block: &'a crate::SemBlock, index: usize) -> bool {
        let deferred = self
            .function
            .blocks
            .iter()
            .flat_map(crate::SemBlock::operations)
            .any(|op| matches!(op.kind, SemOpKind::RegisterDefer { .. }) && self.reads(op, root));
        if deferred {
            return false;
        }
        let mut seen = HashSet::new();
        let mut pending = vec![(block, index)];
        while let Some((block, start)) = pending.pop() {
            let mut replaced = false;
            for op in block.operations().skip(start) {
                replaced = match (&op.kind, root) {
                    (
                        SemOpKind::AllocPlace { place }
                        | SemOpKind::StoreInit { place, .. }
                        | SemOpKind::StoreAssign { place, .. }
                        | SemOpKind::EndLifetime { place },
                        Root::Place(root),
                    ) => self.contains(*place, root),
                    _ => false,
                };
                if replaced {
                    break;
                }
                if self.reads(op, root) {
                    return false;
                }
            }
            if replaced {
                continue;
            }
            let after_call = start > block.ops.len();
            if let (Root::Value(value) | Root::Part(value), false) = (root, after_call) {
                let mut read = false;
                block
                    .terminator
                    .visit_operands(|_, operand| read |= operand.value == value);
                if read {
                    return false;
                }
            }
            block.terminator.visit_successors(|edge| {
                if seen.insert(edge.target) {
                    pending.push((self.blocks[&edge.target], 0));
                }
            });
        }
        true
    }
}

impl Uses {
    /// Find the arguments that callers are finished with after a call. A
    /// caller's own borrowed parameter is only as finished as its argument.
    fn collect_given(
        &mut self,
        function: &SemFunction,
        borrowed: &HashSet<Slot>,
        rewritten: &HashSet<Slot>,
    ) {
        let params: HashMap<_, _> = function
            .params
            .iter()
            .enumerate()
            .map(|(index, param)| (param.value, (function.callable, index)))
            .filter(|(_, slot)| borrowed.contains(slot))
            .collect();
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
                    let root = uses.root(arg.operand.value);
                    if !uses.finished(root, block, after) {
                        continue;
                    }
                    let value = arg.operand.value;
                    self.finished
                        .insert((function.callable, value, (target, index)));
                    let source = match root {
                        Root::Value(value) | Root::Part(value) => params.get(&value),
                        Root::Place(_) => None,
                    };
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
    ) {
        let graph = ContentFlow::new(function);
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

    /// Own the parameters that a body rewrites and some caller gives up.
    ///
    /// Without such a caller each call would copy the part anyway, and owning
    /// would add a retain for every other part.
    fn own_rewritten(&mut self, functions: &[SemFunction], borrowed: &HashSet<Slot>) {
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
            self.collect_given(function, borrowed, &candidates);
        }
        // A body that needs its value after the call has to copy it there.
        let last =
            forwards(&|caller, value, target| self.finished.contains(&(caller, value, target)));
        let rewritten = reached(self.rewritten.drain(..), &last);
        let owned = reached(self.pending.iter().copied(), &self.forwards);
        let given = reached(
            owned.into_iter().chain(self.given.drain(..)),
            &self.given_forwards,
        );
        self.pending.extend(
            rewritten
                .into_iter()
                .filter(|slot| borrowed.contains(slot) && given.contains(slot)),
        );
    }

    fn collect(
        &mut self,
        function: &SemFunction,
        mut params: HashMap<ValueId, Slot>,
        implicit: usize,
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
        let mut forward = |target, args: &[BoundaryOperand]| {
            for (index, arg) in args.iter().enumerate() {
                if let Some(&source) = params.get(&arg.operand.value) {
                    self.forwards
                        .entry((target, index))
                        .or_default()
                        .push(source);
                }
            }
        };
        for block in &function.blocks {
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
                    SemOpKind::TaskInvoke {
                        callee: InvocationCallee::Direct(target),
                        args,
                        ..
                    } => forward(*target, args),
                    _ => {}
                }
            }
            if let SemTerminator::Call { callee, args, .. } = &block.terminator {
                forward(*callee, args);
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
        if plan.instances.is_empty() && !plan.has_private_slots {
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
        // Copying a parameter that is not silent could run a `Clone`.
        let mut silent = crate::element_loans::SilentTypes::new(
            self.checked_facts.rows(),
            &self.aggregate_shapes,
            &self.variant_shapes,
            &self.clone_impls,
        );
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
                if !self.ordinary(&arg.ty) {
                    continue;
                }
                let slot = (function.callable, index);
                if passing == SemParamPassing::Borrow {
                    params.insert(arg.value, slot);
                    borrowed.insert(slot);
                    if self.actor_sources.contains_key(&function.callable) {
                        // The mailbox gives a handler its arguments.
                        graph.given.push(slot);
                    }
                }
                if passing == SemParamPassing::Consume
                    || passing == SemParamPassing::Borrow && silent.contains(&arg.ty)
                {
                    held.push((arg.value, slot));
                }
            }
            graph.collect_rewrites(function, &held, &|ty| self.ordinary(ty));
            if !params.is_empty() {
                graph.collect(
                    function,
                    params,
                    usize::from(self.actor_sources.contains_key(&function.callable)),
                );
            }
        }
        graph.own_rewritten(&self.functions, &borrowed);
        // Propagate only new owning obligations. A recursive component
        // without an owning use remains borrowed.
        let mut plan = Plan {
            has_private_slots: graph.has_private_slots,
            ..Plan::default()
        };
        let mut seen = HashSet::new();
        while let Some(slot @ (id, index)) = graph.pending.pop() {
            if !seen.insert(slot) {
                continue;
            }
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
            graph
                .pending
                .extend(graph.forwards.remove(&slot).unwrap_or_default());
        }
        plan
    }

    pub(super) fn ordinary(&self, ty: &ResolvedTy) -> bool {
        self.checked_facts
            .rows()
            .get(&TypeInstanceKey(ty.clone()))
            .is_some_and(|row| {
                row.class == hew_types::ValueClass::CowValue
                    && row.clone != hew_types::CloneKind::None
            })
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
