//! Lexical cleanup elaboration. Deferred bodies use the enclosing places;
//! the verified schedule owns execution order and the fault parks.

use std::collections::{BTreeMap, BTreeSet};

use crate::{PlaceId, SirLoweringError};

use super::{
    BlockId, Builder, Edge, HirExpr, PlaceOrigin, Provenance, ResolvedTy, SemOpKind, SemTerminator,
    ValueId,
};

#[derive(Clone)]
pub(super) struct PendingDefer {
    pub(super) id: crate::DeferId,
    metadata: Option<super::BindingId>,
    scope: crate::DeferScopeId,
    pub(super) floor: usize,
    /// Shared: every fault exit's control snapshot holds the pending list.
    body: std::rc::Rc<HirExpr>,
    run_flags: Option<(ValueId, ValueId)>,
    /// The bindings in scope where the defer was registered, which are the
    /// only ones its body can name.
    pub(super) visible: std::rc::Rc<[super::BindingId]>,
}

#[derive(Clone)]
pub(super) struct BodyBoundary {
    floor: usize,
    finish: BlockId,
    preserved: BTreeMap<ValueId, ResolvedTy>,
    loop_depth: usize,
    loan_depth: usize,
    preserved_loans: BTreeSet<ValueId>,
    /// The seat state each fault exit inside the body carries to `finish`.
    fault_seats: Vec<SeatState>,
    /// The source construct that lets the body continue after a failure:
    /// a recovered scope's `handle` block or a deferred action. None for a
    /// compiler-made body.
    cause: Option<FaultBoundary>,
}

/// The source construct that continues after a failure.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub(super) struct FaultBoundary {
    kind: FaultBoundaryKind,
    span: StepSpan,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub(super) enum FaultBoundaryKind {
    Recovered,
    Deferred,
}

/// A step that can fail, with the construct that continued after it.
/// Ordered by the step, so the earliest names a refusal.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub(super) struct FaultSite {
    step: StepSpan,
    boundary: Option<FaultBoundary>,
}

/// Which places a path may have emptied, which of those it emptied on every
/// path, and which a fault path left unsettled. Actor-state fields, `var
/// self` receiver fields and locals are tracked alike: each one's storage
/// records whether it holds a value, so paths join by union.
#[derive(Debug, Clone, Default, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub(super) struct SeatState {
    /// Places a take may have emptied on some path here.
    pub(super) maybe_empty: BTreeSet<PlaceId>,
    /// The places in `maybe_empty` that every path here emptied. A store to
    /// one has no previous value to release.
    pub(super) empty: BTreeSet<PlaceId>,
    /// Places that a fault path left empty where the checked source sees
    /// them full, or full where it sees them empty: a step that can fail ran
    /// inside a deferred action or a recovered scope while they differed.
    /// Nothing may use them, since no single operation suits every path; a
    /// store refills one. Each records what the drain's no-fault
    /// alternative holds there, which its normal continuation resumes with.
    pub(super) unsettled: BTreeMap<PlaceId, Unsettled>,
    /// On a fault exit's state carried to a deferred action's finish or a
    /// recovered scope's handler, the step that can fail which took it.
    pub(super) fault_step: Option<FaultSite>,
}

/// A source span as an ordered pair, so seat states stay comparable.
pub(super) type StepSpan = (usize, usize);

/// An unsettled place: what the no-fault alternative holds there, and the
/// step that can fail which left it so, which a refusal of it names.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub(super) struct Unsettled {
    clean: CleanSeat,
    step: Option<FaultSite>,
}

/// What an unsettled place holds on a drain's no-fault alternative, where
/// every deferred action ran to completion.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub(super) enum CleanSeat {
    Taken,
    Full,
    /// The paths that met disagree, or none completed.
    Unknown,
}

/// How a refused step reaches an unsettled place.
#[derive(Debug, Clone, Copy)]
pub(super) enum UnsettledUse {
    Use,
    Return,
}

impl SeatState {
    /// What `place` holds on this path's no-fault alternative.
    fn holding(&self, place: PlaceId) -> CleanSeat {
        match self.unsettled.get(&place) {
            Some(unsettled) => unsettled.clean,
            None if self.maybe_empty.contains(&place) => CleanSeat::Taken,
            None => CleanSeat::Full,
        }
    }

    /// The places every one of `states` emptied, less those now unsettled.
    fn common_empty(
        states: &[SeatState],
        unsettled: &BTreeMap<PlaceId, Unsettled>,
    ) -> BTreeSet<PlaceId> {
        let mut empty = states
            .first()
            .map(|state| state.empty.clone())
            .unwrap_or_default();
        for state in &states[1..] {
            empty.retain(|place| state.empty.contains(place));
        }
        empty.retain(|place| !unsettled.contains_key(place));
        empty
    }

    /// The state where the paths in `states` meet at an ordinary join: a
    /// place any path emptied may be empty, and one any path left unsettled
    /// is unsettled. What the no-fault alternative holds there is known only
    /// where every path agrees.
    pub(super) fn meet(states: &[SeatState]) -> Result<SeatState, SirLoweringError> {
        if states.is_empty() {
            return Err("control-flow join has no predecessor".into());
        }
        let unsettled = states
            .iter()
            .flat_map(|state| state.unsettled.keys().copied())
            .collect::<BTreeSet<_>>()
            .into_iter()
            .map(|place| {
                let mut holdings = states.iter().map(|state| state.holding(place));
                let first = holdings.next().unwrap_or(CleanSeat::Unknown);
                let clean = if holdings.all(|clean| clean == first) {
                    first
                } else {
                    CleanSeat::Unknown
                };
                let step = Self::first_step(states, place, false);
                (place, Unsettled { clean, step })
            })
            .collect::<BTreeMap<_, _>>();
        Ok(SeatState {
            maybe_empty: states
                .iter()
                .flat_map(|state| state.maybe_empty.iter().copied())
                .collect(),
            empty: Self::common_empty(states, &unsettled),
            unsettled,
            fault_step: None,
        })
    }

    /// The state after the paths in `states` meet at a deferred action's
    /// finish. `clean` indexes the path the no-fault alternative takes, if
    /// any reaches the finish. A place that only a fault path emptied is
    /// unsettled: the checked source sees it full.
    pub(super) fn join(states: &[SeatState], clean: Option<usize>) -> Option<SeatState> {
        if states.is_empty() {
            return None;
        }
        let clean_path = clean.map(|index| &states[index]);
        let mut unsettled = states
            .iter()
            .flat_map(|state| state.unsettled.keys().copied())
            .collect::<BTreeSet<_>>();
        let mut emptied_by_fault = BTreeSet::new();
        for (index, state) in states.iter().enumerate() {
            if Some(index) != clean {
                emptied_by_fault.extend(state.maybe_empty.iter().copied().filter(|place| {
                    clean_path.is_none_or(|path| !path.maybe_empty.contains(place))
                }));
            }
        }
        unsettled.extend(&emptied_by_fault);
        let unsettled = unsettled
            .into_iter()
            .map(|place| {
                let clean = clean_path.map_or(CleanSeat::Unknown, |path| path.holding(place));
                let step = Self::first_step(states, place, emptied_by_fault.contains(&place));
                (place, Unsettled { clean, step })
            })
            .collect();
        Some(SeatState {
            maybe_empty: states
                .iter()
                .flat_map(|state| state.maybe_empty.iter().copied())
                .collect(),
            empty: Self::common_empty(states, &unsettled),
            unsettled,
            fault_step: None,
        })
    }

    /// The earliest step that can fail naming `place` among `states`: an
    /// unsettled entry's own step, or, when a fault path emptied it, the step
    /// of a fault path that had it empty.
    fn first_step(
        states: &[SeatState],
        place: PlaceId,
        emptied_by_fault: bool,
    ) -> Option<FaultSite> {
        states
            .iter()
            .filter_map(|state| match state.unsettled.get(&place) {
                Some(unsettled) => unsettled.step,
                None if emptied_by_fault && state.maybe_empty.contains(&place) => state.fault_step,
                None => None,
            })
            .min()
    }

    /// The no-fault alternative's state: every place whose holding it knows
    /// is settled.
    pub(super) fn settle_clean(&mut self) {
        let unsettled = std::mem::take(&mut self.unsettled);
        for (place, unsettled) in unsettled {
            match unsettled.clean {
                CleanSeat::Taken => {
                    self.maybe_empty.insert(place);
                    self.empty.insert(place);
                }
                CleanSeat::Full => {
                    self.maybe_empty.remove(&place);
                    self.empty.remove(&place);
                }
                CleanSeat::Unknown => {
                    self.unsettled.insert(place, unsettled);
                }
            }
        }
    }

    /// The state a recovered scope's handler starts from, entered from
    /// `faults` where the scope began in `self`. A place some fault path
    /// emptied or left unsettled is unsettled: no single operation suits
    /// every path into the handler.
    fn recovered(&mut self, faults: &[SeatState]) {
        for path in faults {
            let mut changed = path
                .maybe_empty
                .difference(&self.maybe_empty)
                .copied()
                .collect::<Vec<_>>();
            changed.extend(path.unsettled.keys().copied());
            self.maybe_empty.extend(path.maybe_empty.iter().copied());
            self.empty.retain(|place| path.empty.contains(place));
            for place in changed {
                self.empty.remove(&place);
                let step = path
                    .unsettled
                    .get(&place)
                    .map_or(path.fault_step, |unsettled| unsettled.step);
                let entry = self.unsettled.entry(place).or_insert(Unsettled {
                    clean: CleanSeat::Unknown,
                    step,
                });
                entry.clean = CleanSeat::Unknown;
                entry.step = earliest(entry.step, step);
            }
        }
    }

    /// Follow a take of `place`: it is empty on this path.
    fn note_take(&mut self, place: PlaceId) {
        self.maybe_empty.insert(place);
        self.empty.insert(place);
    }
}

/// The earlier of two optional steps.
fn earliest(left: Option<FaultSite>, right: Option<FaultSite>) -> Option<FaultSite> {
    match (left, right) {
        (Some(left), Some(right)) => Some(left.min(right)),
        (left, right) => left.or(right),
    }
}

/// How to keep a value full wherever a step can fail: a call that consumes
/// it can fail too, so the replacement goes in before the old value leaves.
fn refill_hint(name: Option<&str>) -> String {
    let name = name.unwrap_or("value");
    format!(
        "prepare the replacement first, then move `{name}` into a new binding and assign the \
         replacement straight away (`let next = ...; let old = {name}; {name} = next;`) before \
         passing `old` on"
    )
}

fn edge(target: BlockId) -> Edge {
    Edge {
        target,
        args: Vec::new(),
    }
}

impl Builder<'_, '_> {
    pub(super) fn finish_return_value(
        &mut self,
        value: Option<crate::BoundaryOperand>,
    ) -> Result<(), SirLoweringError> {
        self.finish_return_value_at(value, None)
    }

    pub(super) fn finish_return_value_at(
        &mut self,
        mut value: Option<crate::BoundaryOperand>,
        return_site: Option<hew_hir::SiteId>,
    ) -> Result<(), SirLoweringError> {
        let saved = self.control_state();
        let recovery = self.recovery_bodies.clone();
        // A `var self` method returns its result with the receiver. The
        // receiver goes back to its place while the body's deferred actions
        // run, so they see and update it, and leaves it as they do.
        let dual = match &mut value {
            Some(result) if self.callable.signature.hands_back_receiver() => {
                let ty = self.callable.signature.return_ty.clone();
                let shape = self.service.require_aggregate_shape(&ty)?;
                let fields = self.emit_destructure_value(
                    result.operand.value,
                    &ty,
                    shape,
                    Provenance::Synthesized,
                )?;
                if let Some(place) = self.receiver_seat {
                    // A forwarding adapter takes even a scalar receiver.
                    // Source bodies leave a scalar in its original slot.
                    if self.callable.signature.params[0].passing == crate::SemParamPassing::Consume
                        || self.service.direct_bodies.contains_key(&self.callable.id)
                    {
                        self.restore_taken_place(place, fields[1].id, Provenance::Synthesized)?;
                    }
                }
                result.operand.value = fields[0].id;
                Some((ty, shape))
            }
            _ => None,
        };
        let preserved = value
            .as_ref()
            .and_then(|result| {
                self.owned_live
                    .get(&result.operand.value)
                    .map(|ty| (result.operand.value, ty.clone()))
            })
            .into_iter()
            .collect();
        if self.terminal_linear_receiver().is_some() {
            self.emit_place_operation(SemOpKind::FinishLinearReceiver, Provenance::Synthesized)?;
        }
        self.finish_recovery_scopes_at(0, &preserved, return_site)?;
        self.finish_task_scopes_at(0, return_site)?;
        self.end_loans_before_drain(0)?;
        self.drain_exit_at(0, &preserved, return_site)?;
        // A seat the body owes back cannot be returned unsettled; a local's
        // storage has ended.
        if let Some(&seat) = self.seats.unsettled.keys().find(|&&place| {
            self.is_seat(place)
                && !self
                    .state_field(place)
                    .is_some_and(|field| self.crashed_without(field))
        }) {
            return Err(self.unsettled_error(seat, UnsettledUse::Return));
        }
        if let Some(seat) = self.seats.maybe_empty.iter().copied().find(|&place| {
            self.state_field(place)
                .is_some_and(|field| !self.crashed_without(field))
        }) {
            return Err(self.state_hole_error(seat));
        }
        let returned = self.returned_receiver.take();
        if let (Some(result), Some((ty, shape))) = (&mut value, dual) {
            let receiver = self.handed_back_receiver(returned)?;
            self.owned_live.remove(&result.operand.value);
            result.operand.value = self.emit_typed(
                Provenance::Synthesized,
                &ty,
                SemOpKind::AggregateMake {
                    shape,
                    fields: vec![result.operand.clone(), receiver.operand],
                },
            )?;
        }
        if let Some(result) = &value {
            self.owned_live.remove(&result.operand.value);
        }
        let provenance = return_site
            .or_else(|| self.scope_exit_sites.first().copied().flatten())
            .or(self.current_site)
            .map_or(Provenance::Synthesized, Provenance::Site);
        self.set_terminator_with_provenance(SemTerminator::Return { value }, provenance)?;
        let terminal = self.current;
        self.restore_control_state(&saved);
        self.recovery_bodies = recovery;
        self.current = terminal;
        Ok(())
    }

    /// Finish a recovery boundary before an exit starts draining outer work.
    /// Its handler stays active until this scope's own cleanup has succeeded.
    pub(super) fn finish_recovery_scopes_at(
        &mut self,
        floor: usize,
        preserved: &BTreeMap<ValueId, ResolvedTy>,
        exit_override: Option<hew_hir::SiteId>,
    ) -> Result<(), SirLoweringError> {
        while let Some(boundary) = self
            .recovery_bodies
            .last()
            .filter(|body| body.floor >= floor)
            .cloned()
        {
            self.finish_task_scopes_at(boundary.floor, exit_override)?;
            let mut keep = boundary.preserved;
            keep.extend(preserved.iter().map(|(value, ty)| (*value, ty.clone())));
            self.drain_exit_at(boundary.floor, &keep, exit_override)?;
            self.recovery_bodies.pop();
            while self.scopes.len() > boundary.floor {
                self.leave_scope();
            }
        }
        Ok(())
    }

    pub(super) fn register_defer(
        &mut self,
        body: &HirExpr,
        scope: u32,
        failure_only: bool,
    ) -> Result<(), SirLoweringError> {
        let run_flags = if failure_only {
            Some((
                self.emit_typed(
                    Provenance::Synthesized,
                    &ResolvedTy::Bool,
                    SemOpKind::ConstBool(false),
                )?,
                self.emit_typed(
                    Provenance::Synthesized,
                    &ResolvedTy::Bool,
                    SemOpKind::ConstBool(true),
                )?,
            ))
        } else {
            None
        };
        let id = crate::DeferId(self.ops);
        let scope = crate::DeferScopeId(scope);
        self.emit_place_operation(
            SemOpKind::RegisterDefer {
                defer: id,
                scope,
                dependencies: Vec::new(),
            },
            Provenance::Site(body.site),
        )?;
        let mut visible = self.bindings.keys().copied().collect::<Vec<_>>();
        visible.sort_unstable();
        self.defers.push(PendingDefer {
            metadata: self.metadata,
            id,
            scope,
            floor: self.scopes.len() - 1,
            body: std::rc::Rc::new(body.clone()),
            run_flags,
            visible: visible.into(),
        });
        Ok(())
    }

    pub(super) fn in_deferred_body(&self) -> bool {
        !self.defer_bodies.is_empty()
    }

    pub(super) fn require_task_boundary_outside_defer(
        &self,
        span: &hew_parser::ast::Span,
        operation: &str,
    ) -> Result<(), SirLoweringError> {
        if self.in_deferred_body() {
            return Err(SirLoweringError::Ownership {
                kind: crate::SirOwnershipError::DeferredSuspend,
                message: format!(
                    "a deferred body cannot suspend: {operation} requires a task scope"
                ),
                span: Some(span.clone()),
                detail: None,
            });
        }
        Ok(())
    }

    pub(super) fn seat_state(&self) -> SeatState {
        self.seats.clone()
    }

    pub(super) fn set_seat_state(&mut self, seats: SeatState) {
        self.seats = seats;
    }

    /// The unsettled place that `place` is, lies beneath, or contains, if
    /// any.
    fn unsettled_overlap(&self, place: PlaceId) -> Option<PlaceId> {
        self.seats
            .unsettled
            .keys()
            .copied()
            .find(|&seat| self.place_within(place, seat) || self.place_within(seat, place))
    }

    /// The place a take may have emptied that `place` is, lies beneath, or
    /// contains, if any.
    fn emptied_overlap(&self, place: PlaceId) -> Option<PlaceId> {
        self.seats
            .maybe_empty
            .iter()
            .copied()
            .find(|&emptied| self.place_within(place, emptied) || self.place_within(emptied, place))
    }

    /// Refuse a load of `place`, which an earlier step moved out.
    fn moved_use_error(&self, place: PlaceId) -> SirLoweringError {
        let name = self.place_name(place);
        let spelled = name
            .as_ref()
            .map_or_else(|| "a value".to_string(), |name| format!("`{name}`"));
        let ty = self.ty(&self.places[place.0 as usize].ty);
        let (message, span) = if self.in_deferred_body() {
            (
                format!(
                    "{spelled} is moved out when this step can fail, and the failure runs a \
                     deferred action that uses it; {}",
                    refill_hint(name.as_deref())
                ),
                self.failing_step.clone(),
            )
        } else if self
            .state_field(place)
            .is_some_and(|field| self.crashed_without(field))
        {
            (
                format!(
                    "{spelled} may be empty in this `#[on(crash)]` hook: a turn can fail after it \
                     moves {spelled} out. Assign it first, or hold it as an `Option` and move it \
                     out with `take()`"
                ),
                None,
            )
        } else if let Some(shared) = ty.shared_object_alternative() {
            (
                format!("{spelled} was moved. To keep two owners, use `{shared}`"),
                None,
            )
        } else if ty
            .head()
            .and_then(hew_types::TypeHead::builtin)
            .is_some_and(hew_types::BuiltinType::is_substrate_handle)
        {
            (
                format!(
                    "{spelled} is used after an earlier step moved it out. `{}` is a \
                     substrate handle. Use one consuming operation per binding.",
                    ty.user_facing()
                ),
                None,
            )
        } else if matches!(self.callable.instance, crate::CallableInstance::Generic(_))
            || self.service.module.defs.kind(self.callable.declaration)
                == hew_types::DeclarationKind::DefaultImplMethod
        {
            (
                format!(
                    "{spelled} is used after an earlier step moved it out: in this \
                     instantiation `{}` has no copy, so reading it moves it",
                    ty.user_facing()
                ),
                None,
            )
        } else {
            (
                format!("{spelled} is used after an earlier step moved it out"),
                None,
            )
        };
        SirLoweringError::Ownership {
            kind: crate::SirOwnershipError::UseAfterMove,
            message,
            span,
            detail: None,
        }
    }

    /// The storage `place` lies in, when that storage records whether it
    /// holds a value: a local, a `var self` receiver or an actor state field.
    pub(super) fn tracked_root(&self, place: PlaceId) -> Option<PlaceId> {
        let mut root = place;
        loop {
            match self.places[root.0 as usize].origin {
                PlaceOrigin::Aggregate {
                    base: crate::PlaceBase::Place(parent),
                    ..
                } => root = parent,
                PlaceOrigin::Local | PlaceOrigin::ActorState { .. } => return Some(root),
                _ => return None,
            }
        }
    }

    /// Whether `place` lies in a seat the body owes back, an actor state
    /// field or a `var self` receiver, rather than in a local whose storage
    /// ends with its scope.
    pub(super) fn is_seat(&self, place: PlaceId) -> bool {
        self.in_var_self_receiver(place) || self.state_field(place).is_some()
    }

    /// Follow one place operation through the places a take may have
    /// emptied and those a fault path left unsettled. A use of either is
    /// refused; a store refills one, since its storage records whether it
    /// holds a value.
    pub(super) fn track_place_operation(
        &mut self,
        kind: &SemOpKind,
    ) -> Result<(), SirLoweringError> {
        let refills = matches!(
            kind,
            SemOpKind::StoreInit { .. }
                | SemOpKind::StoreAssign { .. }
                | SemOpKind::EndLifetime { .. }
                | SemOpKind::AllocPlace { .. }
        );
        let mut refused = None;
        kind.visit_places(|place| {
            if refused.is_none() && !refills {
                refused = self.unsettled_overlap(place);
            }
        });
        if let Some(place) = refused {
            return Err(self.unsettled_error(place, UnsettledUse::Use));
        }
        if let SemOpKind::LoadCopy { place }
        | SemOpKind::LoadTake { place }
        | SemOpKind::LoadBorrow { place } = kind
        {
            if let Some(emptied) = self.emptied_overlap(*place) {
                return Err(self.moved_use_error(emptied));
            }
        }
        let place = match kind {
            SemOpKind::LoadTake { place }
            | SemOpKind::StoreInit { place, .. }
            | SemOpKind::StoreAssign { place, .. }
            | SemOpKind::EndLifetime { place }
            | SemOpKind::AllocPlace { place } => *place,
            _ => return Ok(()),
        };
        if self.tracked_root(place).is_none() {
            return Ok(());
        }
        let covered = self
            .seats
            .maybe_empty
            .iter()
            .chain(self.seats.unsettled.keys())
            .copied()
            .filter(|&emptied| self.place_within(emptied, place))
            .collect::<Vec<_>>();
        for emptied in covered {
            self.seats.maybe_empty.remove(&emptied);
            self.seats.empty.remove(&emptied);
            self.seats.unsettled.remove(&emptied);
        }
        if matches!(kind, SemOpKind::LoadTake { .. }) {
            self.seats.note_take(place);
        }
        Ok(())
    }

    /// Forget the locals in `seats` declared at or after `floor`: a region's
    /// own storage has ended wherever control leaves it.
    fn retain_outer_locals(&self, seats: &mut SeatState, floor: usize) {
        let outer = |place: &PlaceId| {
            self.is_seat(*place)
                || self
                    .tracked_root(*place)
                    .is_none_or(|root| (root.0 as usize) < floor)
        };
        seats.maybe_empty.retain(outer);
        seats.empty.retain(outer);
        seats.unsettled.retain(|place, _| outer(place));
    }

    /// The source spelling of `place` for a refusal: its binding, then each
    /// field selected beneath it.
    pub(super) fn place_name(&self, place: PlaceId) -> Option<String> {
        let mut root = place;
        let mut fields = Vec::new();
        while let PlaceOrigin::Aggregate {
            base: crate::PlaceBase::Place(parent),
            shape,
            field,
        } = self.places[root.0 as usize].origin
        {
            fields.push(match shape {
                crate::AggregateShapeRef::Record(id) => self
                    .service
                    .aggregate_shapes
                    .get(id.0 as usize)?
                    .fields
                    .get(field as usize)?
                    .name
                    .clone(),
                crate::AggregateShapeRef::Tuple => field.to_string(),
            });
            root = parent;
        }
        let mut name = self
            .source_bindings
            .iter()
            .find(|binding| binding.target == super::BindingTarget::Place(root))?
            .name
            .clone();
        for field in fields.iter().rev() {
            name.push('.');
            name.push_str(field);
        }
        Some(name)
    }

    /// Refuse a step that `use`s `place`, which a fault path left unsettled.
    /// A later use is the refused step, with a note at the step that can
    /// fail; a return has no step of its own, so it is refused at the step
    /// that can fail, with a note at the construct that continued after it.
    pub(super) fn unsettled_error(&self, place: PlaceId, use_: UnsettledUse) -> SirLoweringError {
        let name = self
            .place_name(place)
            .map_or_else(|| "a value".to_string(), |name| format!("`{name}`"));
        let site = self
            .seats
            .unsettled
            .get(&place)
            .and_then(|unsettled| unsettled.step);
        let boundary = site.and_then(|site| site.boundary);
        let continues = match boundary.map(|boundary| boundary.kind) {
            Some(FaultBoundaryKind::Recovered) => "the `handle` block",
            Some(FaultBoundaryKind::Deferred) => "a deferred action",
            None => "a `handle` block or a deferred action",
        };
        let kind = if self.is_seat(place) {
            crate::SirOwnershipError::UnsettledSeat
        } else {
            crate::SirOwnershipError::UnsettledLocal
        };
        let (span, step, refused) = match use_ {
            UnsettledUse::Use => (
                None,
                site.map(|site| crate::SirRefusalNote {
                    span: site.step.0..site.step.1,
                    message: format!("this step can fail while {name} is empty"),
                }),
                format!(
                    "{name} may be empty here: the step marked below can fail while it is \
                     empty, and {continues} continues after that failure"
                ),
            ),
            UnsettledUse::Return => {
                let ends = if matches!(self.callable.kind, crate::SemCallableKind::HewActor(_)) {
                    "end the turn"
                } else {
                    "return"
                };
                (
                    site.map(|site| site.step.0..site.step.1),
                    boundary.map(|boundary| crate::SirRefusalNote {
                        span: boundary.span.0..boundary.span.1,
                        message: match boundary.kind {
                            FaultBoundaryKind::Recovered => "the failure is recovered here",
                            FaultBoundaryKind::Deferred => {
                                "this deferred action runs after the failure"
                            }
                        }
                        .to_string(),
                    }),
                    format!(
                        "{name} is empty when this step fails, and {continues} lets the body \
                         {ends} without it"
                    ),
                )
            }
        };
        SirLoweringError::Ownership {
            kind,
            span,
            detail: step.map(|step| {
                Box::new(crate::SirRefusalDetail {
                    step: Some(step),
                    help: Vec::new(),
                    source: None,
                })
            }),
            message: format!(
                "{refused}; {}, assign it again in the `handle` block, or use {name} before \
                 that action runs",
                refill_hint(self.place_name(place).as_deref())
            ),
        }
    }

    /// A private actor method reads and writes the state fields it names.
    /// Refuse the call while one of them is moved out, is an unsettled
    /// seat, or holds one.
    pub(super) fn refuse_unavailable_method_fields(
        &self,
        actor: crate::ActorId,
        method: crate::CallableId,
    ) -> Result<(), SirLoweringError> {
        let Some(fields) = self.service.actors[actor.0 as usize]
            .method_fields
            .get(&method)
        else {
            return Ok(());
        };
        let names_field = |seat: PlaceId| {
            self.state_field(seat)
                .is_some_and(|field| fields.binary_search(&field).is_ok())
        };
        // An unsettled seat may also be empty; name what a fault path did.
        if let Some(&seat) = self.seats.unsettled.keys().find(|&&seat| names_field(seat)) {
            return Err(self.unsettled_error(seat, UnsettledUse::Use));
        }
        if let Some(&seat) = self
            .seats
            .maybe_empty
            .iter()
            .find(|&&seat| names_field(seat))
        {
            return Err(self.moved_use_error(seat));
        }
        Ok(())
    }

    /// Whether this is a crash hook that may have started with `field` empty.
    /// No message follows the hook, so it need not refill the field.
    fn crashed_without(&self, field: u32) -> bool {
        let crate::SemCallableKind::HewActor(actor) = self.callable.kind else {
            return false;
        };
        let actor = &self.service.actors[actor.0 as usize];
        actor.crash == Some(self.callable.id) && actor.emptied_before_crash.contains(&field)
    }

    /// Follow the failure of a call to `callee`, a body of this actor: each
    /// state field it may have left empty may be empty on this path.
    pub(super) fn note_state_emptied_by(&mut self, callee: crate::CallableId) {
        let crate::SemCallableKind::HewActor(actor) = self.callable.kind else {
            return;
        };
        let Some(fields) = self.service.actors[actor.0 as usize]
            .emptied_on_failure
            .get(&callee)
        else {
            return;
        };
        for place in &self.places {
            if matches!(place.origin, PlaceOrigin::ActorState { field, .. }
                if fields.binary_search(&field).is_ok())
            {
                self.seats.maybe_empty.insert(place.id);
            }
        }
    }

    /// The actor state field `place` is, or lies beneath.
    pub(super) fn state_field(&self, mut place: PlaceId) -> Option<u32> {
        while let PlaceOrigin::Aggregate {
            base: crate::PlaceBase::Place(parent),
            ..
        } = self.places[place.0 as usize].origin
        {
            place = parent;
        }
        match self.places[place.0 as usize].origin {
            PlaceOrigin::ActorState { field, .. } => Some(field),
            _ => None,
        }
    }

    /// Resume a drain's normal continuation: no deferred action failed, so
    /// each unsettled seat and local holds what the no-fault alternative
    /// left.
    pub(super) fn settle_clean_seats(&mut self) {
        let mut seats = self.seat_state();
        seats.settle_clean();
        self.set_seat_state(seats);
    }

    pub(super) fn place_within(&self, mut place: PlaceId, ancestor: PlaceId) -> bool {
        loop {
            if place == ancestor {
                return true;
            }
            match self.places[place.0 as usize].origin {
                PlaceOrigin::Aggregate {
                    base: crate::PlaceBase::Place(parent),
                    ..
                } => place = parent,
                _ => return false,
            }
        }
    }

    pub(super) fn check_deferred_loop_exit(
        &self,
        target_depth: usize,
    ) -> Result<(), SirLoweringError> {
        if self
            .defer_bodies
            .last()
            .is_some_and(|body| target_depth < body.loop_depth)
        {
            return Err("break or continue cannot escape a deferred body".into());
        }
        Ok(())
    }

    /// A temporary's asynchronous cleanup can fail between source expressions.
    /// Propagate that fault before evaluating the next ordinary expression.
    pub(super) fn dispatch_value_cleanup(&mut self) -> Result<(), SirLoweringError> {
        self.cleanup_may_fail = false;
        let normal = self.new_block(Vec::new());
        let fault = self.new_block(Vec::new());
        self.set_terminator(SemTerminator::CleanupDispatch {
            normal: edge(normal),
            fault: edge(fault),
        })?;
        let saved = self.control_state();
        self.current = fault;
        self.finish_fault_exit()?;
        self.restore_control_state(&saved);
        self.current = normal;
        Ok(())
    }

    /// Generate a fault successor without changing its sibling's lexical state.
    pub(super) fn finish_fault_exit(&mut self) -> Result<(), SirLoweringError> {
        let outer_step = std::mem::replace(&mut self.failing_step, self.current_span.clone());
        self.lower_fault_exit()?;
        self.failing_step = outer_step;
        Ok(())
    }

    fn lower_fault_exit(&mut self) -> Result<(), SirLoweringError> {
        let saved = self.control_state();
        while let Some((leaf, writeback)) = self.slot_recovery.pop() {
            self.recover_indexed_path(writeback, leaf)?;
        }
        self.drain = super::Drain::FaultPending;
        let boundary = self
            .defer_bodies
            .last()
            .into_iter()
            .chain(self.recovery_bodies.last())
            .max_by_key(|body| body.floor)
            .cloned();
        let floor = boundary.as_ref().map_or(0, |body| body.floor);
        let loan_floor = boundary.as_ref().map_or(0, |body| body.loan_depth);
        let preserved = boundary
            .as_ref()
            .map(|b| b.preserved.clone())
            .unwrap_or_default();
        self.hold_outliving_loans(loan_floor);
        let mut steps = self.plan_task_joins(floor, true);
        // A constructor can fail while its caller is still collecting local
        // argument loans. Those loans are live, but have no lexical cleanup
        // group yet. Preserve only loans from outside a recovery/defer body.
        steps.extend(
            self.live_loans
                .iter()
                .rev()
                .filter(|loan| {
                    !self.scope_loans.contains(loan)
                        && !self.argument_receiver_loans.contains(loan)
                        && !boundary
                            .as_ref()
                            .is_some_and(|body| body.preserved_loans.contains(loan))
                })
                .map(|&loan| super::cleanup::ExitStep::EndLoan(loan)),
        );
        steps.extend(self.plan_argument_loans(loan_floor));
        // The planned steps end these loans; no deferred body lowered on
        // this path may treat them as its own.
        self.argument_receiver_loans.truncate(loan_floor);
        // A prepared call may still hold an element out of its collection.
        // Join its scope and return the element before planning which owners
        // remain to destroy or which seats an enclosing handler can observe.
        if steps.iter().any(|step| {
            matches!(step, super::cleanup::ExitStep::EndLoan(loan) if self.indexed_receiver_loans.contains_key(loan))
        }) {
            for step in steps.drain(..) {
                self.emit_exit_step(&step, true, None)?;
            }
        }
        if self.callable.signature.hands_back_receiver() {
            // A `var self` method that fails hands its receiver, as last
            // written, back to the caller instead of releasing it. The drain
            // takes it after the deferred actions, so they see and update it;
            // each fault site keeps its own chain to carry it.
            let outer = self.returned_receiver;
            for step in &steps {
                self.emit_exit_step(step, true, None)?;
            }
            for step in self.plan_fault_drain(floor, &preserved, boundary.is_none())? {
                self.emit_exit_step(&step, true, None)?;
            }
            let handback = if boundary.is_none() {
                Some(self.handed_back_receiver(self.returned_receiver)?)
            } else {
                None
            };
            self.returned_receiver = outer;
            let seats = self.seat_state();
            self.note_body_fault_seats(boundary.as_ref(), seats);
            self.set_terminator(
                boundary.map_or(SemTerminator::ResumeUnwind { handback }, |body| {
                    SemTerminator::Goto(edge(body.finish))
                }),
            )?;
        } else {
            steps.extend(self.plan_fault_drain(floor, &preserved, boundary.is_none())?);
            let end = boundary
                .as_ref()
                .map_or(super::cleanup::ExitEnd::Unwind, |body| {
                    super::cleanup::ExitEnd::Finish(body.finish)
                });
            let landing = self.current;
            let (top, seats) = self.enter_cleanup_ladder(&steps, end)?;
            self.note_body_fault_seats(boundary.as_ref(), seats);
            self.current = landing;
            self.set_terminator(SemTerminator::Goto(edge(top)))?;
        }
        let terminal = self.current;
        self.restore_control_state(&saved);
        self.current = terminal;
        Ok(())
    }

    /// Whether `binding` is a `var self` receiver its method hands back to the
    /// caller, on return and when it fails.
    pub(super) fn is_handed_back_receiver(&self, binding: hew_hir::BindingId) -> bool {
        self.receiver_seat.is_some() && self.function.var_self_receiver == Some(binding)
    }

    /// Take a `var self` method's receiver out of `place` for the caller and
    /// end the place. The drain's deferred actions have run, so the caller
    /// gets the receiver as they left it.
    pub(super) fn take_receiver_for_caller(
        &mut self,
        place: PlaceId,
    ) -> Result<(), SirLoweringError> {
        if let Some(&seat) = self
            .seats
            .unsettled
            .keys()
            .find(|&&seat| self.in_var_self_receiver(seat))
        {
            return Err(self.unsettled_error(seat, UnsettledUse::Return));
        }
        if let Some(&seat) = self
            .seats
            .maybe_empty
            .iter()
            .find(|&&seat| self.in_var_self_receiver(seat))
        {
            return Err(self.receiver_hole_error(seat));
        }
        let ty = self.callable.signature.params[0].ty.clone();
        let value = self.emit_typed(Provenance::Synthesized, &ty, SemOpKind::LoadTake { place })?;
        self.owned_live.remove(&value);
        self.emit_place_operation(SemOpKind::EndLifetime { place }, Provenance::Synthesized)?;
        self.returned_receiver = Some(value);
        Ok(())
    }

    /// Refuse handing back a `var self` receiver with `place` moved out. On a
    /// fault exit the refused step is the one that can fail.
    fn receiver_hole_error(&self, place: PlaceId) -> SirLoweringError {
        let name = self.place_name(place).unwrap_or_else(|| "self".to_string());
        let when = if self.failing_step.is_some() {
            "while this step can fail"
        } else {
            "where the method returns"
        };
        SirLoweringError::Ownership {
            kind: crate::SirOwnershipError::ReceiverHole,
            message: format!(
                "`{name}` is moved out of the `var self` receiver {when}; a failing `var self` \
                 method hands its receiver back whole. Keep `{name}` in place and call its \
                 methods there, move it out with `take()` if it is an `Option`, or assign a \
                 replacement to `{name}` before anything that can fail"
            ),
            span: self.failing_step.clone(),
            detail: None,
        }
    }

    /// The receiver a `var self` method hands its caller, which an exit's
    /// drain took: moved when the method owns it, copied when it is plain.
    fn handed_back_receiver(
        &self,
        returned: Option<ValueId>,
    ) -> Result<crate::BoundaryOperand, SirLoweringError> {
        let value = returned.ok_or_else(|| {
            SirLoweringError::from("a `var self` exit left without taking its receiver")
        })?;
        Ok(crate::BoundaryOperand {
            operand: crate::Operand { value },
            decision: if self.callable.signature.params[0].passing
                == crate::SemParamPassing::Consume
            {
                crate::BoundaryDecision::Move
            } else {
                crate::BoundaryDecision::Copy
            },
        })
    }

    pub(super) fn finish_checked_fault(
        &mut self,
        kind: crate::TrapKind,
    ) -> Result<(), SirLoweringError> {
        let cleanup = self.new_block(Vec::new());
        self.set_terminator(SemTerminator::CheckedRaiseFault {
            kind,
            cleanup: edge(cleanup),
        })?;
        self.current = cleanup;
        self.finish_fault_exit()
    }

    /// A fault exit that ends at the innermost deferred body's finish, or
    /// at the innermost recovered scope's handler, carries `seats` there.
    fn note_body_fault_seats(&mut self, boundary: Option<&BodyBoundary>, mut seats: SeatState) {
        let Some(boundary) = boundary else {
            return;
        };
        seats.fault_step = self.failing_step.as_ref().map(|step| FaultSite {
            step: (step.start, step.end),
            boundary: boundary.cause,
        });
        if let Some(body) = self
            .defer_bodies
            .last_mut()
            .into_iter()
            .chain(self.recovery_bodies.last_mut())
            .find(|body| body.finish == boundary.finish)
        {
            body.fault_seats.push(seats);
        }
    }

    #[expect(
        clippy::too_many_lines,
        reason = "one deferred body preserves the shared cleanup and fault state"
    )]
    pub(super) fn emit_deferred_body(
        &mut self,
        action: &PendingDefer,
        failure: bool,
    ) -> Result<(), SirLoweringError> {
        let saved = self.control_state();
        let entry = self.seat_state();
        let park = self.scope_park(Some(action.scope));
        let dynamic = action.run_flags.filter(|_| !failure);
        if dynamic.is_some() && self.drain != super::Drain::FaultPending {
            // No step of this drain can have parked a fault yet, so the
            // failure-only body cannot run here.
            let parked =
                self.enter_parked_body(Some(action.id), park, saved.owned_live.clone(), None)?;
            let (open, _) = self.leave_parked_body(&parked)?;
            self.restore_control_state(&saved);
            debug_assert!(open.is_some(), "a skipped body continues to its finish");
            return self.finish_parked_body(parked, &[], None);
        }
        let run = if let Some((skip, run)) = dynamic {
            let argument = crate::BlockArg {
                value: self.fresh_value(),
                ty: ResolvedTy::Bool,
                own: crate::OwnKind::None,
            };
            let entry = self.new_block(vec![argument.clone()]);
            self.set_terminator(SemTerminator::CleanupDispatch {
                normal: Edge {
                    target: entry,
                    args: vec![crate::Operand { value: skip }],
                },
                fault: Edge {
                    target: entry,
                    args: vec![crate::Operand { value: run }],
                },
            })?;
            self.current = entry;
            Some(argument.value)
        } else {
            None
        };
        let place_floor = self.places.len();
        let block_floor = self.blocks.len();
        let cause = FaultBoundary {
            kind: FaultBoundaryKind::Deferred,
            span: (action.body.span.start, action.body.span.end),
        };
        let parked =
            self.enter_parked_body(Some(action.id), park, self.owned_live.clone(), Some(cause))?;
        if let Some(run) = run {
            let execute = self.new_block(Vec::new());
            self.set_terminator(SemTerminator::Branch {
                condition: crate::Operand { value: run },
                then_target: edge(execute),
                else_target: edge(parked.finish),
            })?;
            self.current = execute;
        }
        let previous_failure = self.failure_exit;
        self.failure_exit = false;
        let enclosing = std::mem::replace(&mut self.metadata, action.metadata);
        let outcome = self.lower_discarded_expr(&action.body);
        self.metadata = enclosing;
        self.failure_exit = previous_failure;
        outcome?;
        // A body that takes or restores actor state or receiver fields
        // changes what the cleanup after it finds in those seats. Its finish
        // joins the skip edge, the completed body and the body's fault exits.
        // A failure-only body runs only when a fault is parked, so the
        // no-fault alternative takes the skip edge; any other body completes
        // on it.
        let mut paths = Vec::new();
        let mut clean = None;
        if run.is_some() {
            clean = Some(paths.len());
            paths.push(entry);
        }
        if self.is_open() {
            self.destroy_live_since(&saved.owned_live)?;
        }
        let (open, fault_seats) = self.leave_parked_body(&parked)?;
        if let Some(seats) = open {
            if run.is_none() {
                clean = Some(paths.len());
            }
            paths.push(seats);
        }
        let body_faults = !fault_seats.is_empty();
        paths.extend(fault_seats);
        // The body's own locals ended on every path out of it.
        for path in &mut paths {
            self.retain_outer_locals(path, place_floor);
        }

        // Emitted operations provide the dependencies. The verifier independently
        // proves the body's exact free places and their availability at every exit.
        let mut used = BTreeSet::new();
        let mut body_values = BTreeSet::new();
        for block in &self.blocks[block_floor..] {
            body_values.extend(block.args.iter().map(|arg| arg.value));
            for operation in block.ops.iter().chain(
                block
                    .terminator
                    .as_ref()
                    .and_then(SemTerminator::materialization),
            ) {
                operation.kind.visit_places(|place| {
                    used.insert(place);
                });
                body_values.extend(operation.results.iter().map(|value| value.id));
            }
            if let Some(term) = &block.terminator {
                term.visit_results(|value| {
                    body_values.insert(value.id);
                });
            }
        }
        let mut dependencies = BTreeSet::new();
        for place in used {
            if matches!(
                self.places[place.0 as usize].origin,
                PlaceOrigin::Capture { .. } | PlaceOrigin::ActorState { .. }
            ) {
                dependencies.insert(place);
                continue;
            }
            let (root, _) = crate::projection::place_path(&self.places, place)?;
            match root {
                crate::OwnerRoot::Session(_) => {
                    dependencies.insert(place);
                }
                crate::OwnerRoot::Local(local) if (local.0 as usize) < place_floor => {
                    dependencies.insert(place);
                }
                crate::OwnerRoot::Value(value) if !body_values.contains(&value) => {
                    dependencies.insert(place);
                }
                _ => {}
            }
        }
        for block in &mut self.blocks {
            for operation in &mut block.ops {
                if let SemOpKind::RegisterDefer {
                    defer,
                    dependencies: declared,
                    ..
                } = &mut operation.kind
                {
                    if *defer == action.id {
                        *declared = dependencies.iter().copied().collect();
                    }
                }
            }
        }
        self.restore_control_state(&saved);
        if body_faults && self.drain == super::Drain::Clean {
            self.drain = super::Drain::FaultPending;
        }
        self.finish_parked_body(parked, &paths, clean)
    }

    /// Park the optional active fault and enter a bounded cleanup body. A
    /// fault exit inside it drains to the body's finish, keeping `preserved`
    /// for the code after the body.
    pub(super) fn enter_parked_body(
        &mut self,
        defer: Option<crate::DeferId>,
        park: crate::FaultParkId,
        preserved: BTreeMap<ValueId, ResolvedTy>,
        cause: Option<FaultBoundary>,
    ) -> Result<ParkedBody, SirLoweringError> {
        let body = self.new_block(Vec::new());
        let finish = self.new_block(Vec::new());
        self.set_terminator(SemTerminator::EnterDefer {
            defer,
            park,
            body: edge(body),
        })?;
        self.current = body;
        self.drain = super::Drain::Idle;
        self.cleanup_may_fail = false;
        self.defer_bodies.push(BodyBoundary {
            floor: self.scopes.len(),
            finish,
            preserved,
            loop_depth: self.loops.len(),
            loan_depth: self.argument_receiver_loans.len(),
            preserved_loans: self.live_loans.clone(),
            fault_seats: Vec::new(),
            cause,
        });
        Ok(ParkedBody {
            defer,
            park,
            finish,
        })
    }

    /// Leave a parked body: an open path continues to its finish. Returns the
    /// seat state of that path, if any, and of each fault exit in the body.
    pub(super) fn leave_parked_body(
        &mut self,
        parked: &ParkedBody,
    ) -> Result<(Option<SeatState>, Vec<SeatState>), SirLoweringError> {
        let open = if self.is_open() {
            self.set_terminator(SemTerminator::Goto(edge(parked.finish)))?;
            Some(self.seat_state())
        } else {
            None
        };
        let boundary = self.defer_bodies.pop().expect("active parked body");
        Ok((open, boundary.fault_seats))
    }

    /// Join the seat states that reach a parked body's finish, combine the
    /// parked fault there, and continue after it.
    pub(super) fn finish_parked_body(
        &mut self,
        parked: ParkedBody,
        paths: &[SeatState],
        clean: Option<usize>,
    ) -> Result<(), SirLoweringError> {
        if let Some(seats) = SeatState::join(paths, clean) {
            self.set_seat_state(seats);
        }
        self.current = parked.finish;
        let next = self.new_block(Vec::new());
        self.set_terminator(SemTerminator::FinishDefer {
            defer: parked.defer,
            park: parked.park,
            next: edge(next),
        })?;
        self.current = next;
        Ok(())
    }
}

/// A bounded cleanup body entered with its fault park.
#[derive(Clone, Copy)]
pub(super) struct ParkedBody {
    defer: Option<crate::DeferId>,
    park: crate::FaultParkId,
    finish: BlockId,
}

impl Builder<'_, '_> {
    #[expect(
        clippy::too_many_lines,
        reason = "one recovery boundary owns its scope and cleanup state"
    )]
    pub(super) fn lower_scope_recovery(
        &mut self,
        whole: &HirExpr,
        scope: &HirExpr,
        error: &hew_hir::HirBinding,
        handler: &HirExpr,
    ) -> Result<Option<ValueId>, SirLoweringError> {
        let inherited = self.control_state();
        let place_floor = self.places.len();
        let catch = self.new_block(Vec::new());
        self.recovery_bodies.push(BodyBoundary {
            floor: self.scopes.len(),
            finish: catch,
            preserved: self.owned_live.clone(),
            loop_depth: self.loops.len(),
            loan_depth: self.argument_receiver_loans.len(),
            preserved_loans: self.live_loans.clone(),
            fault_seats: Vec::new(),
            cause: Some(FaultBoundary {
                kind: FaultBoundaryKind::Recovered,
                span: (handler.span.start, handler.span.end),
            }),
        });
        let result_ty = self.ty(&whole.ty);
        let result = match &scope.kind {
            hew_hir::HirExprKind::Scope {
                body,
                result_lifetime,
            } => self.lower_task_scope(body, *result_lifetime, true)?,
            hew_hir::HirExprKind::ScopeDeadline {
                body,
                duration,
                result_lifetime,
            } => {
                self.lower_task_scope_with_deadline(body, Some(duration), *result_lifetime, true)?
            }
            _ => return Err("scope recovery requires a checked lexical scope".into()),
        };
        let boundary = self.recovery_bodies.pop().expect("active recovery body");
        let mut exits = Vec::new();
        if self.is_open() {
            if let Some(value) = result {
                self.owned_live.remove(&value);
            }
            exits.push(super::MatchExit {
                state: self.control_state(),
                result: result
                    .filter(|_| result_ty != ResolvedTy::Unit)
                    .map(|value| crate::Operand { value }),
            });
        }
        // The handler starts from whichever fault path reached it.
        let mut caught = inherited.clone();
        let mut seats = inherited.seats.clone();
        // The scope's own locals ended on every fault path out of it.
        let mut faults = boundary.fault_seats;
        for path in &mut faults {
            self.retain_outer_locals(path, place_floor);
        }
        seats.recovered(&faults);
        caught.seats = seats;
        self.restore_control_state(&caught);
        self.current = catch;
        let failure_ty = self.ty(&error.ty);
        let shape = self.service.require_variant_shape(&failure_ty)?;
        let variants = &self.service.variant_shapes[shape.0 as usize].variants;
        let tag = |name: &str| -> Result<u32, SirLoweringError> {
            variants
                .iter()
                .position(|variant| variant.name == name)
                .and_then(|index| u32::try_from(index).ok())
                .ok_or_else(|| {
                    SirLoweringError::from(format!("scope failure has no {name} variant"))
                })
        };
        let (deadline_variant, fault_variant) = (tag("Deadline")?, tag("Fault")?);
        let produced_failure = self.fresh_value();
        let failure = self.fresh_value();
        let normal = self.new_block(vec![crate::BlockArg {
            value: failure,
            ty: failure_ty.clone(),
            own: crate::OwnKind::Owned,
        }]);
        let unwind = self.new_block(Vec::new());
        self.set_terminator(SemTerminator::RecoverFault {
            result: crate::ValueDef {
                id: produced_failure,
                ty: failure_ty.clone(),
                own: crate::OwnKind::Owned,
            },
            deadline_variant,
            fault_variant,
            normal: Edge {
                target: normal,
                args: vec![crate::Operand {
                    value: produced_failure,
                }],
            },
            unwind: edge(unwind),
        })?;
        self.current = unwind;
        self.finish_fault_exit()?;
        self.restore_control_state(&caught);
        self.current = normal;
        self.owned_live.insert(failure, failure_ty);
        let hew_hir::HirExprKind::Block(body) = &handler.kind else {
            return Err("scope recovery handler must be a lexical block".into());
        };
        let floor = self.scopes.len();
        let exit_site = body.exit.as_ref().map(|(site, _)| *site);
        self.open_scope_at(exit_site);
        self.bind_source_value(error, failure)?;
        let result = self.lower_block(body, super::OwnedBindingUse::ScopeResult)?;
        if self.is_open() {
            self.end_scopes(floor)?;
            self.leave_scope();
            // The handler's temporaries end before its path rejoins the
            // scope's. A failing release must also release the result.
            self.destroy_temporaries_since_at(caught.owned_live, result.as_ref(), exit_site)?;
        } else {
            self.leave_scope();
        }
        if self.is_open() {
            if let Some(result) = &result {
                self.owned_live.remove(&result.value);
            }
            exits.push(super::MatchExit {
                state: self.control_state(),
                result,
            });
        }
        self.merge_match_exits(exits, &result_ty)
    }
}

/// Registrations schedule elaborated cleanup, rather than source evaluation.
/// An action whose entire remaining scope diverges has no cleanup entry and
/// cannot run; do not leave an orphan scheduling operation in verified SIR.
pub(super) fn remove_unentered_registrations(function: &mut crate::SemFunction) {
    let entered: BTreeSet<_> = function
        .blocks
        .iter()
        .filter_map(|block| match block.terminator {
            SemTerminator::EnterDefer { defer, .. } => defer,
            _ => None,
        })
        .collect();
    for block in &mut function.blocks {
        block.ops.retain(|op| {
            !matches!(op.kind,
            SemOpKind::RegisterDefer { defer, .. } if !entered.contains(&defer))
        });
    }
}
