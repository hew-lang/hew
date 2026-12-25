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
    content_forwards: HashMap<Slot, Vec<Slot>>,
}

/// Where the contents of a parameter can be held inside one body.
#[derive(Clone, Copy, PartialEq, Eq, Hash)]
enum Holder {
    Value(ValueId),
    Place(crate::PlaceId),
}

/// How contents move between the holders of one body.
#[derive(Default)]
struct ContentFlow {
    flows: HashMap<Holder, Vec<Holder>>,
    stores: HashMap<crate::PlaceId, usize>,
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
                // A projected place is initialized with its parent.
                graph.stores.insert(place.id, 1);
            }
        }
        let blocks: HashMap<_, _> = function.blocks.iter().map(|b| (b.id, b)).collect();
        for block in &function.blocks {
            for op in block.operations() {
                match &op.kind {
                    SemOpKind::StoreInit { place, value }
                    | SemOpKind::StoreAssign { place, value } => {
                        graph.flow(Holder::Value(value.value), Holder::Place(*place));
                        *graph.stores.entry(*place).or_default() += 1;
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

impl Uses {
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
                            self.content_forwards.entry(target).or_default().push(slot);
                        }
                    }
                    Holder::Place(place) => {
                        if graph.stores.get(&place).is_some_and(|&count| count > 1)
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

    /// A caller's value is rewritten when a callee rewrites what it is given.
    fn own_rewritten(&mut self, borrowed: &HashSet<Slot>) {
        let mut seen = HashSet::new();
        while let Some(slot) = self.rewritten.pop() {
            if seen.insert(slot) {
                if borrowed.contains(&slot) {
                    self.pending.push(slot);
                }
                self.rewritten
                    .extend(self.content_forwards.remove(&slot).unwrap_or_default());
            }
        }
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
                }
                if matches!(passing, SemParamPassing::Borrow | SemParamPassing::Consume) {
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
        graph.own_rewritten(&borrowed);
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
