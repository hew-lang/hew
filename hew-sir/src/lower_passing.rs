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
}

impl Uses {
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
        let mut authored_copies = HashSet::new();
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
            for (index, arg) in function.params.iter().enumerate() {
                if header.signature.params[index].passing != SemParamPassing::Borrow
                    || !self.copyable_value(&arg.ty)
                {
                    continue;
                }
                if authored_copies.contains(&arg.ty) || self.copy_runs_authored_clone(&arg.ty) {
                    authored_copies.insert(arg.ty.clone());
                    continue;
                }
                params.insert(arg.value, (function.callable, index));
            }
            if !params.is_empty() {
                graph.collect(
                    function,
                    params,
                    usize::from(self.actor_sources.contains_key(&function.callable)),
                );
            }
        }
        // Propagate only new owning obligations. A recursive component
        // without an owning use remains borrowed.
        let mut plan = Plan {
            has_private_slots: graph.has_private_slots,
            authored_copies,
            ..Plan::default()
        };
        let emptied = self.emptied_at_failures();
        plan.emptied_before_crash = self.by_actor_body(self.emptied_before_crash(&emptied));
        plan.emptied_state = self.by_actor_body(emptied);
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
        self.checked_facts
            .rows()
            .get(&TypeInstanceKey(ty.clone()))
            .is_some_and(|row| {
                row.class == hew_types::ValueClass::CowValue
                    && row.clone != hew_types::CloneKind::None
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
            let Some(row) = self.checked_facts.rows().get(&TypeInstanceKey(ty.clone())) else {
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
